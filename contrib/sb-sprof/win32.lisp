;;;; Native Windows sampling backend.
;;;;
;;;; CPU and wallclock profiling share a Lisp sampler thread and a native
;;;; waitable timer in src/runtime/win32-sprof.c. Allocation profiling uses
;;;; the existing allocation-region overflow hooks. All three modes use the
;;;; recorder in src/runtime/sprof.c, including its trace representation,
;;;; deduplication, sample limits, and transfer to the Lisp reporting code.
;;;; Consequently call graphs and disassembly annotations need no separate
;;;; Windows implementation.
;;;;
;;;; CPU sampling is driven by each thread's accumulated user and kernel
;;;; time, with an interval no smaller than the Windows accounting tick.
;;;; Each thread starts with a random phase. The nearest CPU deadline sets
;;;; the next polling interval, with jitter. Scheduler state is queried before
;;;; suspension: waiting threads keep their deadline until they become runnable.
;;;; Missed deadlines are counted, never replaced by copies of a later stack.
;;;; Wallclock sampling visits the selected threads regardless of their state.
;;;;
;;;; Scheduler queries use NtQueryInformationThread's
;;;; ThreadSystemThreadInformation class when a startup probe succeeds, or
;;;; NtQuerySystemInformation with a buffer reserved at startup. The high
;;;; resolution waitable timer also has a fallback to an ordinary timer.
;;;; These APIs are resolved dynamically; no service or elevation is needed.
;;;;
;;;; For each target, the sampler first tries its THREAD-STORAGE-LOCK to
;;;; protect the native thread's lifetime. It then inhibits GC, suspends the
;;;; target, obtains its registers, and copies at most 256 KiB of stack.
;;;; While the target is suspended, capture must not allocate, call Lisp, or
;;;; acquire user-space locks: the target might hold those locks. Every
;;;; successful suspension is balanced, including an existing suspension
;;;; which causes capture to be skipped. Only the sampler changes its own
;;;; priority; sampling never overwrites a target's priority.
;;;;
;;;; Only after resumption does the sampler unwind the copied stack and
;;;; stabilize Lisp PCs as code serial numbers and offsets, still with GC
;;;; inhibited. Trace storage follows outside WITHOUT-GCING. On x86-64,
;;;; native unwind information leads back to Lisp frame chains, through
;;;; the SEH trampoline of foreign calls and the wrappers of callbacks.
;;;; Only the sampler uses DbgHelp; an allocating thread unwinds its own
;;;; stack with RtlVirtualUnwind, taking no lock.
;;;; x86 allocation traces account for registers spilled by the allocation
;;;; trampoline before it establishes EBP. ARM64 uses the Lisp frame chain
;;;; and the published stack state when a foreign call is active.
;;;;
;;;; A recursive control mutex serializes start, stop, reset, and graph
;;;; construction. Control operations release their lock before signaling a
;;;; start failure, warning about an aborted worker, or printing a report.
;;;; Interrupts are disabled only for state transitions, and while raw buffers
;;;; change hands: converted buffers are freed only once their traces are
;;;; stored, and an interrupted conversion leaves them with the run.
;;;; The worker never acquires that mutex and only tries target TLS locks,
;;;; so shutdown can join it while holding the control mutex. The join can
;;;; be interrupted, but native state is freed only after the worker has
;;;; exited, even when aborted, and a later stop completes the shutdown.
;;;; Shutdown also closes allocation admission and drains stores before
;;;; freezing counts. A late allocation unwind cannot publish into another
;;;; profiling run.
;;;; Allocation reports count failed unwinds and stores, not intentional skips.
;;;; Exiting threads publish detached buffers under their TLS lock. The save
;;;; hook stops profiling and releases native state and buffers; a restored
;;;; core starts with the profiler idle.
;;;;
;;;; Given an explicit :THREADS list, the worker also visits threads that
;;;; START-SAMPLING enables later, as allocation sampling would sample them.
;;;; New threads are still excluded by default, and exited ones are dropped.
;;;;
;;;; Accounting and capture are separate observations. Short CPU bursts and
;;;; scheduling transitions can bias attribution, and CPU contention can
;;;; cause missed deadlines. Longer runs and larger intervals help; the
;;;; report exposes capture failures, missed samples, and snapshot limits.
;;;; Bounded snapshots and missing native unwind information can truncate
;;;; traces. Older DbgHelp versions may also truncate zero-RVA JIT entries
;;;; with chained or language-specific unwind data.

(in-package #:sb-sprof)

(define-alien-routine "win32_sprof_create" system-area-pointer
  (interval (unsigned 64)) (cpu int))
(define-alien-routine "win32_sprof_interval" double-float
  (requested double-float) (cpu int))
(define-alien-routine "win32_sprof_destroy" void (state system-area-pointer))
(define-alien-routine "win32_sprof_wait" int (state system-area-pointer))
(define-alien-routine "win32_sprof_stop" void (state system-area-pointer))
(define-alien-routine "win32_sprof_capture" int
  (state system-area-pointer) (thread unsigned))
(define-alien-routine "win32_sprof_record" void
  (state system-area-pointer) (thread unsigned))
(define-alien-routine "win32_sprof_counter" (unsigned 64)
  (state system-area-pointer) (index int))
(define-alien-routine "win32_sprof_start_alloc" int)
(define-alien-routine "win32_sprof_stop_alloc" unsigned
  (store-failures unsigned :out))

(defstruct windows-profiler
  state thread failure)
(defvar *windows-profiler* nil)

(defun windows-stop-alloc-profiler ()
  (multiple-value-bind (unwind-failures store-failures) (win32-sprof-stop-alloc)
    (setf (samples-diagnostics *samples*)
          (list ':unwind-failures unwind-failures ':store-failures store-failures))))

(defun windows-sample-thread (state thread)
  ;; Acquire before WITHOUT-GCING. A contended target may be skipped, but may
  ;; never make the sampler wait for a thread which is stopped for collection.
  (sb-thread:with-mutex ((sb-thread::thread-storage-lock thread) :wait-p nil)
    (let ((c-thread (sb-thread::thread-primitive-thread thread)))
      (unless (zerop c-thread)
        (let ((captured (sb-sys:without-gcing
                          (win32-sprof-capture state c-thread))))
          (cond ((plusp captured) (win32-sprof-record state c-thread))
                ((= captured -1)
                 (error "SPROF could not resume sampled thread ~S" thread))
                ((= captured -2)
                 (error "SPROF could not query Windows CPU accounting or scheduler state"))))))))

;;; The threads to visit. The list is reused while none of them has exited.
(defun windows-selected-threads (selection)
  (loop (let* ((old (car selection))
               (live (live-threads old)))
          (when (or (eq live old) (eq old (cas (car selection) old live)))
            (return live)))))

(defun windows-profiler-loop (profiler selection)
  (handler-case
      (loop with state = (windows-profiler-state profiler)
            for tick = (win32-sprof-wait state)
            until (or (zerop tick) (>= trace-count trace-limit))
            do (when (minusp tick) (error "SPROF timer wait failed"))
               (let ((targets (if (eq selection :all)
                                  (sb-thread:list-all-threads)
                                  (windows-selected-threads selection))))
                 ;; Alternate traversal direction to spread scan latency.
                 (when (oddp (get-internal-real-time))
                   (setf targets (reverse targets)))
                 (dolist (thread targets)
                   (when (>= trace-count trace-limit) (return))
                   (unless (eq thread sb-thread:*current-thread*)
                     (windows-sample-thread state thread)))))
    ;; Never wait in the debugger: stopping the profiler reports this.
    (serious-condition (condition)
      (setf (windows-profiler-failure profiler) condition))))

(defun windows-start-profiler (mode interval)
  (let* ((ticks (ceiling (* interval 10000000)))
         (state (progn
                  (unless (< 0 ticks (ash 1 63))
                    (error "Profiling interval is outside the Windows timer range"))
                  (win32-sprof-create ticks (if (eq mode :cpu) 1 0))))
         (selection (or *sampling-selection* ':all)))
    (when (zerop (sap-int state)) (error "Could not create Windows profiler"))
    (let ((started nil))
      (unwind-protect
           (let ((profiler (make-windows-profiler :state state)))
             (setf (windows-profiler-thread profiler)
                   (sb-thread:make-thread
                    (lambda () (windows-profiler-loop profiler selection))
                    :name "SPROF timer"))
             (setf *windows-profiler* profiler started t))
        (unless started (win32-sprof-destroy state))))))

;;; Stop and join the worker, then free its native state. Return its failure,
;;; if this call freed the state, for the caller to report.
(defun windows-stop-profiler ()
  (sb-sys:without-interrupts
    (let ((profiler *windows-profiler*))
      (when profiler
        (let ((state (windows-profiler-state profiler))
              (thread (windows-profiler-thread profiler)))
          (win32-sprof-stop state)
          ;; The worker does not acquire *PROFILER-LOCK* and only tries TLS
          ;; locks. Even an aborted worker is joined only once it can no
          ;; longer use STATE. If the wait is interrupted and unwinds, STATE
          ;; is kept for a later stop.
          (let ((problem (nth-value 1 (sb-sys:with-local-interrupts
                                        (sb-thread:join-thread thread :default nil)))))
            (when (and problem (neq problem ':abort))
              (error 'sb-thread:join-thread-error :thread thread :problem problem))
            ;; Unless an interrupt during the join completed the stop
            (when (eq *windows-profiler* profiler)
              (unwind-protect
                   (let ((failure (or (windows-profiler-failure profiler)
                                      (when problem
                                        (make-condition 'sb-thread:join-thread-error
                                                        :thread thread :problem problem)))))
                     (setf (samples-diagnostics *samples*)
                           (nconc (loop for name in '(:attempts :capture-failures :stack-snapshot-limits
                                                      :missed-ticks :store-failures :idle-observations
                                                      :missed-cpu-samples :unwind-failures)
                                        for index from 0
                                        append (list name (win32-sprof-counter state index)))
                                  (when failure (list ':failure failure))))
                     failure)
                (win32-sprof-destroy state)
                (setf *windows-profiler* nil)))))))))
