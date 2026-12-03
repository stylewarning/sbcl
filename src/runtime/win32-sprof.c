/* Windows statistical profiling. The Lisp sampler owns the state and protects
 * each target with its TLS lock. Capture runs WITHOUT-GCING; storage does not.
 * No allocation, Lisp call, or user-space lock is allowed while suspended. */
#include "thread.h"
#include "arch.h"
#include "gc.h"
#include "lispregs.h"
#include "sprof.h"
#include <winternl.h>
#ifdef LISP_FEATURE_X86_64
#include <dbghelp.h>

extern char call_into_lisp_return[], call_into_lisp_root_return[];
extern uword_t win64_seh_trampoline;

/* Stack reads are confined to [low, high): a copy of a suspended thread's
 * stack, or the live stack above the caller when a thread unwinds itself. */
struct stack_reader {
    struct thread* thread;
    uword_t low, high;
    char* copy;
    STACKFRAME64 frame;
    DWORD64 image;
    RUNTIME_FUNCTION function;
};

static int read_stack(struct stack_reader* reader, uword_t address,
                      uword_t* words, int count)
{
    uword_t bytes = count*N_WORD_BYTES;
    if ((address & 7) || address < reader->low || address > reader->high
        || bytes > reader->high - address) return 0;
    memcpy(words, reader->copy ? reader->copy + (address-reader->low) : (char*)address,
           bytes);
    return 1;
}

/* DbgHelp reads a copied stack only through this callback. */
static BOOL CALLBACK read_memory(HANDLE token, DWORD64 address, PVOID buffer,
                                 DWORD size, LPDWORD bytes_read)
{
    struct stack_reader* reader = (void*)token;
    *bytes_read = 0;
    if (address >= (uword_t)reader->thread->control_stack_start
        && address < (uword_t)reader->thread->control_stack_end) {
        if (address < reader->low || address > reader->high
            || size > reader->high - address) return FALSE;
        memcpy(buffer, reader->copy + (address-reader->low), size);
        *bytes_read = size;
        return TRUE;
    }
    SIZE_T count;
    BOOL ok = ReadProcessMemory(GetCurrentProcess(), (void*)address, buffer, size, &count);
    *bytes_read = count;
    return ok;
}

static int current_function_p(struct stack_reader* reader, DWORD64 pc)
{
    DWORD64 rva = pc - reader->image;
    return rva >= reader->function.BeginAddress && rva < reader->function.EndAddress;
}

static PVOID CALLBACK function_table(HANDLE token, DWORD64 pc)
{
    struct stack_reader* reader = (void*)token;
    if (current_function_p(reader, pc)) return &reader->function;
    DWORD64 base;
    return RtlLookupFunctionEntry(pc, &base, NULL);
}

static DWORD64 CALLBACK module_base(HANDLE token, DWORD64 pc)
{
    struct stack_reader* reader = (void*)token;
    if (current_function_p(reader, pc)) return reader->image;
    /* A registered function table's RVAs need not be relative to a PE
     * image (or even to the start of its VirtualAlloc reservation). */
    DWORD64 base;
    if (RtlLookupFunctionEntry(pc, &base, NULL)) return base;
    /* A native leaf in an image need not have a function table entry. */
    MEMORY_BASIC_INFORMATION info;
    return VirtualQuery((void*)pc, &info, sizeof info) && info.Type == MEM_IMAGE
        ? (DWORD64)info.AllocationBase : 0;
}

static int prepare_dbghelp_function(struct stack_reader* reader, DWORD64 image,
                                    PRUNTIME_FUNCTION entry)
{
    RUNTIME_FUNCTION* f = &reader->function;
    DWORD read;
    if (!read_memory((HANDLE)reader, (DWORD64)entry, f, sizeof *f, &read) || read != sizeof *f)
        return 0;
    reader->image = image;
    /* Server 2022 DbgHelp treats BeginAddress == 0 as a leaf, even with a
     * valid table entry. For plain unwind info all RVAs are in this record:
     * shift its base by one DWORD, keeping every absolute address unchanged.
     * Never rebase opaque or chained data containing additional RVAs. */
    const DWORD bias = sizeof(DWORD);
    BYTE version_flags;
    if (!f->BeginAddress && !(f->UnwindData & (bias-1)) && image >= bias
        && f->EndAddress <= UINT32_MAX-bias && f->UnwindData <= UINT32_MAX-bias
        && read_memory((HANDLE)reader, image + f->UnwindData, &version_flags, 1, &read)
        && read == 1 && (version_flags == 1 || version_flags == 2)) {
        reader->image -= bias;
        f->BeginAddress = bias;
        f->EndAddress += bias;
        f->UnwindData += bias;
        reader->frame.AddrPC.Offset = 0; /* Discard DbgHelp's prior lookahead. */
    }
    return 1;
}

/* call_into_lisp_ (x86-64-assem.S) saves the C caller's RBP, then its R15,
 * RBX, R12, R13 and R14, and calls Lisp with RSP 48 bytes below its RBP. */
static int call_into_lisp_step(struct stack_reader* reader, CONTEXT* registers)
{
    uword_t fp = registers->Rbp, saved[7];
    if (registers->Rsp != fp - 48 || !read_stack(reader, fp - 40, saved, 7)) return 0;
    registers->R14 = saved[0];
    registers->R13 = saved[1];
    registers->R12 = saved[2];
    registers->Rbx = saved[3];
    registers->R15 = saved[4];
    registers->Rbp = saved[5];
    registers->Rip = saved[6];
    registers->Rsp = fp + 16;
    return 1;
}

/* An alien callback wrapper (ALIEN-CALLBACK-ASSEMBLER-WRAPPER) is a static
 * vector of code which calls the C trampoline through the static symbol
 * CALLBACK-WRAPPER-TRAMPOLINE. Its frame size is saved just below RBP. */
static int callback_wrapper_return_p(uword_t pc)
{
    unsigned char* call = (unsigned char*)pc - 6; // CALL [RIP+disp32]
    return pc >= STATIC_SPACE_START + 6 && is_in_static_space((void*)pc)
        && call[0] == 0xff && call[1] == 0x15
        && pc + (int32_t)UNALIGNED_LOAD32(call+2) == (uword_t)&SYMBOL(CALLBACK_WRAPPER_TRAMPOLINE)->value;
}

static int callback_wrapper_step(struct stack_reader* reader, CONTEXT* registers)
{
    uword_t fp = registers->Rbp, saved[2], pc;
    /* Frame size, then 32 bytes of shadow space, then 32-byte alignment. */
    if (fp - registers->Rsp - 40 >= 32 || !read_stack(reader, fp - 8, saved, 2)
        || saved[0] > reader->high - fp || !read_stack(reader, fp + 8 + saved[0], &pc, 1))
        return 0;
    registers->Rbp = saved[1];
    registers->Rip = pc;
    registers->Rsp = fp + 16 + saved[0];
    return 1;
}

/* After a Lisp frame, only call_into_lisp_ restores the nonvolatile registers
 * which native unwinding needs. Only an interrupted function may be a leaf
 * function without unwind data, and it must return to known code. */
static int native_frame_step(struct stack_reader* reader, CONTEXT* registers,
                             int interrupted, int from_lisp)
{
    uword_t pc = registers->Rip, sp = registers->Rsp;
    if (pc == (uword_t)call_into_lisp_return) return call_into_lisp_step(reader, registers);
    if (from_lisp) return 0;
    if (callback_wrapper_return_p(pc)) return callback_wrapper_step(reader, registers);
    DWORD64 image;
    PRUNTIME_FUNCTION function = RtlLookupFunctionEntry(pc, &image, NULL);
    if (!function) {
        if (!interrupted || !read_stack(reader, sp, &pc, 1)
            || (!component_ptr_from_pc((void*)pc) && !RtlLookupFunctionEntry(pc, &image, NULL)))
            return 0;
        registers->Rip = pc;
        registers->Rsp = sp + N_WORD_BYTES;
    } else if (reader->copy) {
        /* There is only one timer thread. Allocators never enter DbgHelp. */
        if (!prepare_dbghelp_function(reader, image, function)) return 0;
        STACKFRAME64* frame = &reader->frame;
        /* Continue only at the exact cursor returned by StackWalk64. Any
         * intervening manual frame step has advanced RSP since then. */
        int first = frame->AddrPC.Offset != pc || frame->AddrStack.Offset != sp;
        if (first) {
            memset(frame, 0, sizeof *frame);
            frame->AddrPC.Offset = pc;
            frame->AddrStack.Offset = sp;
            frame->AddrFrame.Offset = registers->Rbp;
            frame->AddrPC.Mode = frame->AddrStack.Mode = frame->AddrFrame.Mode = AddrModeFlat;
        }
        for (;;) {
            if (!StackWalk64(IMAGE_FILE_MACHINE_AMD64, (HANDLE)reader,
                             (HANDLE)reader->thread->os_thread, frame, registers,
                             read_memory, function_table, module_base, NULL)) return 0;
            /* The first result can describe the interrupted frame itself.
             * Recursion can repeat its PC, but not its stack pointer. */
            if (!first || frame->AddrPC.Offset != pc || frame->AddrStack.Offset != sp) break;
            first = 0;
        }
        registers->Rip = frame->AddrPC.Offset;
        registers->Rsp = frame->AddrStack.Offset;
    } else {
        PVOID handler_data;
        DWORD64 establisher_frame;
        if (sp >= reader->high) return 0;
        RtlVirtualUnwind(UNW_FLAG_NHANDLER, image, pc, function, registers,
                         &handler_data, &establisher_frame, NULL);
    }
    return registers->Rsp > sp && registers->Rsp <= reader->high;
}

static int lisp_frame_step(struct stack_reader* reader, CONTEXT* registers)
{
    uword_t fp = registers->Rbp, words[2];
    if (fp < registers->Rsp || !read_stack(reader, fp, words, 2) || words[0] <= fp)
        return 0;
    registers->Rsp = fp + 16;
    registers->Rbp = words[0];
    registers->Rip = words[1];
    return 1;
}

/* Lisp frames are unwound by their frame pointers, native frames by their
 * Win64 unwind data. Lisp calls C through the SEH trampoline, which keeps the
 * Lisp return PC in R15, and C calls Lisp through call_into_lisp_, as from
 * an alien callback. Keep intervening native frames when we reach more Lisp
 * code. The first call into Lisp has its own return PC: nothing above it
 * can contribute a Lisp caller. Unwind a suspended thread only after resumption. */
int win32_sprof_unwind(struct thread* thread, os_context_t* context,
                       struct sprof_snapshot* snapshot, uword_t* pcs,
                       int limit, int allocation)
{
    CONTEXT registers = *context->win32_context;
    uword_t low = (uword_t)thread->control_stack_start;
    uword_t high = (uword_t)thread->control_stack_end;
    struct stack_reader reader = {.thread = thread, .low = registers.Rsp, .high = high};
    if (snapshot) {
        reader.low = snapshot->start;
        reader.high = snapshot->start + snapshot->size;
        reader.copy = snapshot->data;
    }
    if (reader.low < low || reader.low > reader.high || reader.high > high) return 0;
    int len = 0, lisp_len = 0, from_lisp = 0;
    for (int depth = 0; depth < 2*TRACE_BUFFER_LEN && len < limit; ++depth) {
        uword_t pc = registers.Rip;
        if (!pc || (sword_t)pc < 0 || (pc >= low && pc < high)) break;
        if (pc == (uword_t)call_into_lisp_root_return) break;
        if (component_ptr_from_pc((void*)pc)) {
            allocation = 0;
            pcs[len++] = pc;
            /* The SEH trampoline pops the Lisp return PC into R15 first */
            if (pc - win64_seh_trampoline < 8 && len < limit) {
                uword_t lisp_pc = registers.R15;
                if ((pc == win64_seh_trampoline && !read_stack(&reader, registers.Rsp, &lisp_pc, 1))
                    || !component_ptr_from_pc((void*)lisp_pc)) break;
                pcs[len++] = lisp_pc;
            }
            lisp_len = len;
            if (len == limit || !lisp_frame_step(&reader, &registers)) break;
            from_lisp = 1;
        } else {
            if (!allocation) pcs[len++] = pc;
            if (!native_frame_step(&reader, &registers, !depth, from_lisp)) {
                if (!lisp_len && len && len < limit) pcs[len++] = (uword_t)-1;
                break;
            }
            from_lisp = 0;
        }
    }
    return lisp_len ? lisp_len : len;
}
#endif

#define SNAPSHOT_BYTES (256*1024)
enum { ATTEMPTS, CAPTURE_FAILURES, SHORT_STACKS, MISSED_TICKS,
       STORE_FAILURES, IDLE_SAMPLES, MISSED_CPU_SAMPLES, UNWIND_FAILURES, N_COUNTERS };

typedef NTSTATUS (NTAPI *query_system_t)(SYSTEM_INFORMATION_CLASS, PVOID, ULONG, PULONG);
typedef NTSTATUS (NTAPI *query_thread_t)(HANDLE, ULONG, PVOID, ULONG, PULONG);
#define PROCESS_INFO_BYTES (8*1024*1024)

struct win32_sprof {
    HANDLE timer, stop;
    uword_t random;
    uword_t epoch;
    uint64_t interval, next_poll;
    LARGE_INTEGER frequency, deadline;
    query_system_t query_system;
    query_thread_t query_thread;
    char* process_info;
    int cpu;
    uint64_t counters[N_COUNTERS];
    CONTEXT context;
    struct trace trace;
    struct sprof_snapshot snapshot;
    char stack[SNAPSHOT_BYTES];
};

static uword_t next_epoch;

static uword_t random_word(struct win32_sprof* state)
{
    uword_t x = state->random;
    x ^= x << 13;
    x ^= x >> 17;
    x ^= x << 5;
    return state->random = x;
}

/* GetThreadTimes is accounted in system clock ticks, even though its unit is
 * 100ns. Expose the actual resolution instead of manufacturing extra samples. */
double win32_sprof_interval(double requested, int cpu)
{
    DWORD adjustment, increment;
    BOOL disabled;
    if (cpu && GetSystemTimeAdjustment(&adjustment, &increment, &disabled)
        && requested < increment / 10000000.0)
        return increment / 10000000.0;
    return requested;
}

void win32_sprof_destroy(struct win32_sprof* state)
{
    if (state->timer) CloseHandle(state->timer);
    if (state->stop) CloseHandle(state->stop);
    if (state->process_info) VirtualFree(state->process_info, 0, MEM_RELEASE);
    VirtualFree(state, 0, MEM_RELEASE);
}

void* win32_sprof_create(uint64_t interval, int cpu)
{
    if (!interval) return NULL;
    struct win32_sprof* state = VirtualAlloc(NULL, sizeof *state,
                                            MEM_RESERVE|MEM_COMMIT, PAGE_READWRITE);
    if (!state) return NULL;
    typedef HANDLE (WINAPI *create_timer_t)(LPSECURITY_ATTRIBUTES, LPCWSTR, DWORD, DWORD);
    create_timer_t create_timer = (create_timer_t)GetProcAddress(
        GetModuleHandleW(L"kernel32.dll"), "CreateWaitableTimerExW");
    if (create_timer)
        state->timer = create_timer(NULL, NULL, 2 /* HIGH_RESOLUTION */, TIMER_ALL_ACCESS);
    if (!state->timer) state->timer = CreateWaitableTimer(NULL, FALSE, NULL);
    state->stop = CreateEvent(NULL, TRUE, FALSE, NULL);
    if (!state->timer || !state->stop) {
        win32_sprof_destroy(state);
        return NULL;
    }
    state->query_system = (query_system_t)GetProcAddress(
        GetModuleHandleW(L"ntdll.dll"), "NtQuerySystemInformation");
    state->query_thread = (query_thread_t)GetProcAddress(
        GetModuleHandleW(L"ntdll.dll"), "NtQueryInformationThread");
    /* ThreadSystemThreadInformation (40), available since Windows 10, avoids
     * enumerating every process and thread for each accounting deadline.
     * Probe the information class rather than assuming an OS version. */
    SYSTEM_THREAD_INFORMATION info;
    if (state->query_thread
        && state->query_thread(GetCurrentThread(), 40, &info, sizeof info, NULL) < 0)
        state->query_thread = NULL;
    if (cpu && !state->query_thread)
        state->process_info = VirtualAlloc(NULL, PROCESS_INFO_BYTES,
                                               MEM_RESERVE|MEM_COMMIT, PAGE_READWRITE);
    if (cpu && !state->query_thread && (!state->query_system || !state->process_info)) {
        win32_sprof_destroy(state);
        return NULL;
    }
    QueryPerformanceFrequency(&state->frequency);
    if (interval * (double)state->frequency.QuadPart / 10000000.0 > (double)INT64_MAX/4) {
        win32_sprof_destroy(state);
        return NULL;
    }
    LARGE_INTEGER now;
    QueryPerformanceCounter(&now);
    state->random = (uword_t)now.QuadPart ^ (uword_t)state;
    if (!state->random) state->random = 1;
    state->epoch = __sync_add_and_fetch(&next_epoch, 1);
    state->interval = interval;
    state->cpu = cpu;
    state->snapshot.data = state->stack;
    return state;
}

/* Return 1 for a tick, 0 for shutdown, -1 for an OS error. One-shot timers
 * allow sub-millisecond intervals and do not accumulate a backlog of ticks. */
int win32_sprof_wait(struct win32_sprof* state)
{
    /* A normal-priority sampler can be starved by the very CPU-bound threads
     * it is measuring. Only this private worker gets a priority boost. It
     * blocks on the timer between scans; no realtime priority is required. */
    if (!state->deadline.QuadPart
        && !SetThreadPriority(GetCurrentThread(), THREAD_PRIORITY_ABOVE_NORMAL)) return -1;
    double interval = state->interval;
    if (state->cpu) {
        /* First scan immediately. Thereafter use the nearest CPU deadline,
         * but don't poll a sleeping thread faster and faster as it nears one. */
        interval = state->next_poll;
        if (state->deadline.QuadPart && interval < state->interval / 4)
            interval = state->interval / 4;
        interval *= 0.75 + (random_word(state) & 0xffff) / 262144.0;
        state->next_poll = state->interval;
    }
    LARGE_INTEGER now;
    QueryPerformanceCounter(&now);
    int64_t period = interval * state->frequency.QuadPart / 10000000.0;
    if (period < 1) period = 1;
    if (!state->deadline.QuadPart) state->deadline.QuadPart = now.QuadPart;
    state->deadline.QuadPart += period;
    if (state->deadline.QuadPart <= now.QuadPart) {
        int64_t missed = 1 + (now.QuadPart - state->deadline.QuadPart) / period;
        state->counters[MISSED_TICKS] += missed;
        state->deadline.QuadPart += missed * period;
    }
    LARGE_INTEGER due;
    due.QuadPart = -(int64_t)((state->deadline.QuadPart-now.QuadPart)
                              * (10000000.0/state->frequency.QuadPart));
    if (!due.QuadPart) due.QuadPart = -1;
    if (!SetWaitableTimer(state->timer, &due, 0, NULL, NULL, FALSE)) return -1;
    HANDLE handles[2] = {state->stop, state->timer};
    DWORD result = WaitForMultipleObjects(2, handles, FALSE, INFINITE);
    return result == WAIT_OBJECT_0 ? 0 : result == WAIT_OBJECT_0+1 ? 1 : -1;
}

void win32_sprof_stop(struct win32_sprof* state)
{
    SetEvent(state->stop);
}

uint64_t win32_sprof_counter(struct win32_sprof* state, int index)
{
    return index >= 0 && index < N_COUNTERS ? state->counters[index] : 0;
}

void win32_sprof_set_sampling(struct thread* thread, int enable)
{
    if (enable && !sprof_sampling_enabled(thread))
        thread_extra_data(thread)->sprof_epoch = 0;
    __atomic_store_n(&thread->sprof_enable, make_fixnum(enable), __ATOMIC_RELEASE);
}

static int thread_state(struct win32_sprof* state, struct thread* thread)
{
    if (state->query_thread) {
        SYSTEM_THREAD_INFORMATION info;
        if (state->query_thread((HANDLE)thread->os_thread, 40, &info, sizeof info, NULL) < 0)
            return -1;
        return info.ThreadState;
    }
    ULONG length;
    if (state->query_system(SystemProcessInformation, state->process_info,
                             PROCESS_INFO_BYTES, &length) < 0) return -1;
    ULONG offset = 0;
    struct thread_instance* instance = (void*)native_pointer(thread->lisp_thread);
#ifdef LISP_FEATURE_64_BIT
    uword_t tid = fixnum_value(instance->os_tid);
#else
    uword_t tid = instance->uw_os_tid;
#endif
    while (offset <= length && length-offset >= sizeof(SYSTEM_PROCESS_INFORMATION)) {
        SYSTEM_PROCESS_INFORMATION* process = (void*)(state->process_info+offset);
        if ((uword_t)process->UniqueProcessId == GetCurrentProcessId()) {
            SYSTEM_THREAD_INFORMATION* threads = (void*)(process+1);
            if (process->NumberOfThreads > (length-offset-sizeof *process)/sizeof *threads)
                return -1;
            for (ULONG i = 0; i < process->NumberOfThreads; ++i) {
                if ((uword_t)threads[i].ClientId.UniqueThread == tid) {
                    return threads[i].ThreadState;
                }
            }
            break;
        }
        if (!process->NextEntryOffset || process->NextEntryOffset > length-offset) break;
        offset += process->NextEntryOffset;
    }
    return 4; // terminated or absent
}

static int cpu_sample_due(struct win32_sprof* state, struct thread* thread)
{
    FILETIME creation, exit, kernel, user;
    if (!GetThreadTimes((HANDLE)thread->os_thread, &creation, &exit, &kernel, &user)) return -1;
    uint64_t now = (((uint64_t)kernel.dwHighDateTime << 32) | kernel.dwLowDateTime)
                 + (((uint64_t)user.dwHighDateTime << 32) | user.dwLowDateTime);
    struct extra_thread_data* extra = thread_extra_data(thread);
    if (extra->sprof_epoch != state->epoch) {
        extra->sprof_epoch = state->epoch;
        extra->sprof_cpu_deadline = now + 1 + random_word(state) % state->interval;
    }
    int due = now >= extra->sprof_cpu_deadline;
    if (due) {
        /* CPU time can become visible on entering a wait. Leave the sample
         * pending rather than charging the blocking call for that time. */
        int status = thread_state(state, thread);
        if (status < 0) return -1;
        if (!(status == 1 || status == 2 || status == 3 || status == 7)) {
            ++state->counters[IDLE_SAMPLES];
            return 0;
        }
        uint64_t missed = (now-extra->sprof_cpu_deadline) / state->interval;
        state->counters[MISSED_CPU_SAMPLES] += missed;
        extra->sprof_cpu_deadline += (missed+1) * state->interval;
    }
    uint64_t remaining = extra->sprof_cpu_deadline - now;
    if (remaining < state->next_poll) state->next_poll = remaining;
    return due;
}

/* The caller reports errors only after leaving WITHOUT-GCING. */
int win32_sprof_capture(struct win32_sprof* state, struct thread* thread)
{
    if (!sprof_sampling_enabled(thread) || thread == get_sb_vm_thread()) return 0;
    HANDLE handle = (HANDLE)thread->os_thread;
    if (state->cpu) {
        int due = cpu_sample_due(state, thread);
        if (!due) return 0;
        if (due < 0) return -2;
    }
    ++state->counters[ATTEMPTS];
    memset(&state->context, 0, sizeof state->context);
    state->context.ContextFlags = CONTEXT_CONTROL | CONTEXT_INTEGER;
    state->snapshot.size = 0;
    DWORD suspended = SuspendThread(handle);
    if (suspended == (DWORD)-1) goto failed;
    int captured = 0;
    if (suspended == 0 && GetThreadContext(handle, &state->context)) {
        os_context_t context = { .win32_context = &state->context };
        uword_t low = (uword_t)thread->control_stack_start;
        uword_t high = (uword_t)thread->control_stack_end;
        uword_t start, end;
#ifdef LISP_FEATURE_ARM64
        state->snapshot.foreignp = foreign_function_call_active_p(thread) != 0;
        state->snapshot.frame_pointer = state->snapshot.foreignp
            ? (uword_t)access_control_frame_pointer(thread)
            : *os_context_register_addr(&context, reg_CFP);
        end = state->snapshot.foreignp ? (uword_t)access_control_stack_pointer(thread)
            : *os_context_register_addr(&context, reg_CSP);
        /* Lisp may save CFP and LR at CSP before advancing it. Published
         * foreign-call bounds already include that frame. */
        if (!state->snapshot.foreignp && end >= low && end < high)
            end = high - end < 2*N_WORD_BYTES ? high : end + 2*N_WORD_BYTES;
        start = end >= low && end-low > SNAPSHOT_BYTES ? end-SNAPSHOT_BYTES : low;
#else
        start = *os_context_sp_addr(&context);
        end = high;
        if (start <= end && end-start > SNAPSHOT_BYTES) end = start+SNAPSHOT_BYTES;
#endif
        if (start >= low && end <= high && start < end) {
            SIZE_T copied = 0;
            state->snapshot.start = start;
            if (ReadProcessMemory(GetCurrentProcess(), (void*)start, state->stack,
                                  end-start, &copied) && copied == end-start) {
                state->snapshot.size = copied;
                captured = 1;
                if (copied == SNAPSHOT_BYTES) ++state->counters[SHORT_STACKS];
            }
        }
    }
    /* Balance exactly the suspension we acquired, including skipped targets. */
    if (ResumeThread(handle) == (DWORD)-1) return -1;
    if (captured == 1) {
        os_context_t context = { .win32_context = &state->context };
        int prepared = sprof_prepare_trace(thread, &context, &state->snapshot, &state->trace);
        if (!prepared) ++state->counters[UNWIND_FAILURES];
        return prepared;
    }
failed:
    ++state->counters[CAPTURE_FAILURES];
    return 0;
}

void win32_sprof_record(struct win32_sprof* state, struct thread* thread)
{
    if (sprof_store_prepared_trace(thread, &state->trace) != 1)
        ++state->counters[STORE_FAILURES];
}
