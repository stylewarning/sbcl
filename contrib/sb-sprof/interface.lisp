;;;; User interface of the statistical profiler
;;;;
;;;; Copyright (C) 2003 Gerd Moellmann <gerd.moellmann@t-online.de>
;;;; All rights reserved.

(in-package #:sb-sprof)

(defvar *sample-interval* 0.01
  "Default number of seconds between samples.")
(declaim (type (real (0)) *sample-interval*))

(defvar *max-samples* 50000
  "Default maximum number of stack traces collected.")
(declaim (type sb-int:index *max-samples*))

(defvar *sampling-mode* :cpu
  "Default sampling mode. :CPU for cpu profiling, :ALLOC for allocation
profiling, and :TIME for wallclock profiling.")
(declaim (type sampling-mode *sampling-mode*))

(defmacro with-profiling ((&key (sample-interval '*sample-interval*)
                                alloc-interval
                                (max-samples '*max-samples*)
                                (reset nil)
                                (mode '*sampling-mode*)
                                (loop nil)
                                max-depth
                                show-progress
                                (threads :all)
                                (report nil report-p))
                          &body body)
  "Evaluate BODY with statistical profiling turned on. If LOOP is true,
loop around the BODY until a sufficient number of samples has been collected.
Returns the values from the last evaluation of BODY.

The following keyword args are recognized:

- :SAMPLE-INTERVAL `<n>`

    Take a sample every <n> seconds. Default is *SAMPLE-INTERVAL*.

- :MODE `<mode>`

    If :CPU, run the profiler in CPU profiling mode. If :ALLOC, run
    the profiler in allocation profiling mode. If :TIME, run the
    profiler in wallclock profiling mode.

- :MAX-SAMPLES `<max>`

    If :LOOP is NIL (the default), collect no more than `<max>`
    samples. If :LOOP is T, repeat evaluating body until `<max>`
    samples are taken. Default is *MAX-SAMPLES*.

- :REPORT `<type>`

    If specified, call REPORT with :TYPE `<type>` at the end.

- :RESET `<bool>`

    If true, call RESET at the beginning.

- :THREADS `<list-form>`

    Form that evaluates to the list threads to profile, or :ALL to
    indicate that all threads should be profiled. Defaults to all
    threads.

    :THREADS has no effect on call-counting at the moment.

    On some platforms (e.g. Darwin) the signals used by the profiler
    are not properly delivered to threads in proportion to their CPU
    usage when doing :CPU profiling. If you see empty call graphs, or
    are obviously missing several samples from certain threads, you
    may be falling afoul of this. In this case using :MODE :TIME is
    likely to work better.

- :LOOP `<bool>`

    If false (the default), evaluate BODY only once. If true
    repeatedly evaluate BODY."
  (declare (type report-type report))
  (check-type loop boolean)
  #-sb-thread (unless (eq threads :all) (warn ":THREADS is ignored"))
  (when alloc-interval (warn "ALLOC-INTERVAL is ignored"))
  (when max-depth (warn "MAX-DEPTH is ignored"))
  (let ((last-index '#:index)
        (values '#:values)
        (message "~@<No sampling progress; run too short, sampling frequency too low, ~
inappropriate set of sampled threads, or possibly a profiler bug.~:@>"))
    `(let ((*show-progress* ,show-progress))
       ,@(when reset '((reset)))
       ;; Produce report only if body returns normally
       (multiple-value-prog1
         (unwind-protect
              (progn
                (start-profiling :mode ,mode :max-samples ,max-samples
                                 :sample-interval ,sample-interval
                                 :threads ,threads)
                ,(if loop
                     `(let (,values)
                        (loop ; Uh, shouldn't this be a trailing test, not a leading test?
                          (when (>= trace-count trace-limit)
                            (return))
                          (show-progress "~&===> ~d of ~d samples taken.~%"
                                         trace-count trace-limit)
                          (let ((,last-index trace-count))
                            (setf ,values (multiple-value-list (progn ,@body)))
                            (when (= ,last-index trace-count)
                              (warn ,message)
                              (return))))
                        (values-list ,values))
                     `(let ((,last-index trace-count))
                        (multiple-value-prog1 (progn ,@body)
                          (when (= ,last-index trace-count)
                            (warn ,message))))))
           (stop-profiling))
         ,@(when report-p `((report :type ,report)))))))

;;; In wallclock mode, *TIMER* is an instance of either SB-THREAD:THREAD
;;; or SB-EXT:TIMER depending on whether thread support exists.
(defglobal *timer* nil)

(defun start-profiling (&key (max-samples *max-samples*)
                        (mode *sampling-mode*)
                        (sample-interval *sample-interval*)
                        alloc-interval
                        max-depth
                        (threads :all))
  "Start profiling statistically in the current thread if not already profiling.
The following keyword args are recognized:

- :SAMPLE-INTERVAL `<n>`

    Take a sample every `<n>` seconds. Default is *SAMPLE-INTERVAL*.

- :MODE `<mode>`

    If :CPU, run the profiler in CPU profiling mode. If :ALLOC, run
    the profiler in allocation profiling mode. If :TIME, run the
    profiler in wallclock profiling mode.

- :MAX-SAMPLES `<max>`

    Maximum number of stack traces to collect. Default is
    *MAX-SAMPLES*.

- :THREADS `<list>`

    List threads to profile, or :ALL to indicate that all threads
    should be profiled. Defaults to :ALL.

    :THREADS has no effect on call-counting at the moment.

    On some platforms (e.g. Darwin) the signals used by the profiler
    are not properly delivered to threads in proportion to their CPU
    usage when doing :CPU profiling. If you see empty call graphs, or
    are obviously missing several samples from certain threads, you
    may be falling afoul of this."
  ;; Starting the clock with an interval of zero or negative is meaningless.
  ;; If, by 0, you mean STOP-PROFILING then you should use STOP-PROFILING.
  (declare (type (real (0)) sample-interval))
  (check-type mode sampling-mode)
  (check-type max-samples (integer 0 #x7fffffff))
  #+sb-thread
  (unless (or (eq threads :all)
              (and (listp threads) (every #'sb-thread::thread-p threads)))
    (error "Invalid profiler thread selection: ~S" threads))
  (when alloc-interval (warn "ALLOC-INTERVAL is ignored"))
  (when max-depth (warn "MAX-DEPTH is ignored"))
  #-generational
  (when (eq mode :alloc)
    (error "Allocation profiling is only supported for builds using the generational garbage collector."))
  #-sb-thread (unless (eq threads :all) (warn ":THREADS is ignored"))
  (loop
    (when *profiling*
      (warn "START-PROFILING will STOP-PROFILING first before applying new parameters")
      (stop-profiling))
    ;; Signal a failure to start only after releasing the lock.
    (let ((result (with-profiler-lock
                    (without-interrupts
                      ;; Unless another thread started profiling meanwhile
                      (unless *profiling*
                        (handler-case
                            (%start-profiling mode max-samples sample-interval threads)
                          (serious-condition (condition) condition)))))))
      (cond ((typep result 'condition) (error result))
            (result (return result))))))

;;; Call with *PROFILER-LOCK* held, interrupts disabled and profiling stopped.
(defun %start-profiling (mode max-samples sample-interval threads)
  ;; I'm 99% sure that unconditionally assigning *SAMPLES* is a bug,
  ;; because doing it makes the RESET function (and the :RESET keyword
  ;; to WITH-PROFILING) meaningless - what's the difference between
  ;; resetting and not resetting if either way causes all previously
  ;; acquired traces to disappear? My intuition would have been that
  ;; start/stop/start/stop should leave *SAMPLES* holding a union of all
  ;; traces captured by both "on" periods, whereas with a RESET in between
  ;; it would not. But they behave identically, because this is a reset.
  #+win32 (discard-profile-buffers)
  #+win32
  (setf sample-interval (win32-sprof-interval (coerce sample-interval 'double-float)
                                             (if (eq mode :cpu) 1 0)))
  (free-raw-buffers *samples*)
  (setf *samples* (make-samples mode sample-interval))
  (setf trace-limit max-samples trace-count 0)
  (setf *profiling* mode)
  (let ((started nil))
    (unwind-protect
         (progn
           (enable-call-counting)
           ;; Before the per-thread flags, which START-SAMPLING could change
           ;; concurrently.
           #+win32
           (setf *sampling-selection*
                 (and (listp threads) (neq mode ':alloc) (list (remove-duplicates threads))))
           #+sb-thread
           (setf sb-thread::*profiled-threads*
                 ;; Windows only needs the default for new threads here.
                 #+win32 (and (eq threads ':all) ':all)
                 #-win32 threads)
           ;; Paired with publication in UPDATE-ALL-THREADS.
           #+win32 (sb-thread:barrier (:memory))
           ;; Each existing threads' sprof-enable slot needs to reflect the desired set.
           (sb-thread::avltree-filter
            (lambda (node &aux (thread (sb-thread::avlnode-data node)))
              (if (or (eq threads :all) (memq thread threads))
                  (start-sampling thread)
                  (stop-sampling thread)))
            sb-thread::*all-threads*)
           ;; The signal handler is entirely in C now. install_handler() uses the argument
           ;; as a boolean flag. -1 means "install", 0 means "uninstall" which we don't do.
           ;; Statistical allocation profiling is not signal-based- instead, whenever a C call
           ;; occurs to handle thread-local allocation region overflow, a trace is recorded.
           #+unix
           (unless (eq mode :alloc)
             (with-alien ((%sigaction (function void int signed) :extern "install_handler"))
               (alien-funcall %sigaction sb-unix:sigprof -1)))
           ;; Keep all code live no matter if apparently unreferenced
           (setf (extern-alien "sb_sprof_enabled" int) 1)
           (ecase mode
             (:alloc
              #+win32 (when (zerop (win32-sprof-start-alloc))
                        (error "Allocation profiler generation exhausted."))
              #-win32 (setq enable-alloc-profiler 1))
             (:cpu
              #+win32 (windows-start-profiler mode sample-interval)
              #-win32
              (multiple-value-bind (secs usecs)
                  (multiple-value-bind (secs rest) (truncate sample-interval)
                    (values secs (truncate (* rest 1000000))))
                (unix-setitimer :profile secs usecs secs usecs)))
             (:time
              #+win32 (windows-start-profiler mode sample-interval)
              #-win32
              (progn
                #+sb-thread
                (flet ((map-threads (function &aux (threads sb-thread::*profiled-threads*))
                         (if (listp threads)
                             (mapc function threads)
                             (named-let visit ((node sb-thread::*all-threads*))
                               (awhen (sb-thread::avlnode-left node) (visit it))
                               (awhen (sb-thread::avlnode-right node) (visit it))
                               (let ((thread (sb-thread::avlnode-data node)))
                                 (when (and (= (sb-thread::thread-%visible thread) 1)
                                            (neq thread *timer*))
                                   (funcall function thread)))))))
                  (sb-thread::start-thread
                     (setf *timer* (sb-thread::%make-thread "SPROF timer" nil (sb-thread:make-semaphore)))
                     (lambda ()
                       (loop (unless (eq *timer* sb-thread:*current-thread*) (return))
                             (sleep sample-interval)
                             (map-threads
                              (lambda (thread)
                                (sb-thread::with-tls-lock (thread c-thread)
                                  (unless (= c-thread 0)
                                    (sb-unix:pthread-kill (sb-thread::thread-os-thread thread)
                                                          sb-unix:sigprof)))))))
                     nil))
                #-sb-thread
                (schedule-timer (setf *timer* (make-timer (lambda () (unix-kill (unix-getpid) sb-unix:sigprof))
                                                          :name "SPROF timer"))
                                sample-interval :repeat-interval sample-interval))))
           (setf started t)
           mode)
      ;; No sampler thread was started, so there is no failure to report.
      (unless started (%reset)))))

;;; Call with *PROFILER-LOCK* held. Return a failure of the Windows sampler,
;;; for WARN-SAMPLER-FAILURE once the lock is released.
(defun %stop-profiling ()
  (without-interrupts
    (let ((profiling *profiling*) (samples *samples*) (failure nil))
      (when profiling
        (ecase profiling
          (:alloc
           #+win32 (windows-stop-alloc-profiler)
           #-win32 (setq enable-alloc-profiler 0))
          #+win32
          ((:cpu :time) (setf failure (allow-with-interrupts (windows-stop-profiler))))
          #-win32
          (:cpu (unix-setitimer :profile 0 0 0 0))
          #-win32
          (:time
           (let ((timer (shiftf *timer* nil)))
             #-sb-thread (when timer (unschedule-timer timer))
             #+sb-thread (when timer (with-local-interrupts (sb-thread:join-thread timer))))))
        ;; An interrupt during the join may have finished or replaced this run.
        (when (and *profiling* (eq *samples* samples))
          (disable-call-counting)
          ;; New threads should not mask SIGPROF by default
          #+sb-thread (setf sb-thread::*profiled-threads* ':all)
          #+win32 (setf *sampling-selection* nil)
          (aver samples)
          (setf (samples-trace-count samples) trace-count)
          (setf *profiling* nil)))
      failure)))

(defun stop-profiling ()
  "Stop profiling if profiling."
  (warn-sampler-failure (with-profiler-lock (%stop-profiling)))
  (values))

(defun %reset ()
  (without-interrupts
    (let ((samples *samples*) (failure (allow-with-interrupts (%stop-profiling))))
      ;; An interrupt may have both started and stopped a replacement.
      (when (and (eq samples *samples*) (not *profiling*))
        (free-raw-buffers samples)
        (setq *samples* nil)
        (setf trace-count 0)
        (discard-profile-buffers)
        (maybe-release-code-liveness))
      failure)))

(defun reset ()
  "Reset the profiler."
  (warn-sampler-failure (with-profiler-lock (%reset)))
  (values))

;;; A saved core cannot resume a conversion that owns native buffers.
(defun prepare-profiler-for-save ()
  (warn-sampler-failure
   (with-profiler-lock
     (when *conversions*
       (error "Cannot save a core during SB-SPROF report conversion."))
     #+win32
     (prog1 (%reset)
       (when *samples* (error "SB-SPROF was restarted while saving the core.")))
     #-win32
     (loop (%stop-profiling)
           (when (eq (store-raw-data) *samples*) (return))))))
(pushnew 'prepare-profiler-for-save sb-ext:*save-hooks*)
#+win32 (pushnew 'stop-profiling sb-ext:*exit-hooks*)
