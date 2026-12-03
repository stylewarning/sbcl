
;;; This exists outside of the unit test in sb-sprof so that you can execute
;;; it with parallel-exec specifying an arbitrarily huge --runs_per_test.
;;; It is uncharacteristically verbose in its output for my liking,
;;; but I need to try to see it behaving badly (if it does),
;;; and there's really no other way than to watch for bad output.

#+sparc (invoke-restart 'run-tests::skip-file)

(require :sb-sprof)

;;; silly examples

(defun test-0 (n &optional (depth 0))
  (declare (optimize (debug 3)))
  (when (< depth n)
    (dotimes (i n)
      (test-0 n (1+ depth))
      (test-0 n (1+ depth))))
  (values 'a 'b 'c))

(defun test ()
  (sb-sprof:with-profiling (:reset t :max-samples 1000 :report :graph)
    (test-0 6)))
(compile 'test-0)
(compile 'test)
(with-test (:name :with-profiling-return-value)
  (let ((answer
         ;; don't want to actually see the report
         (let ((*standard-output* (make-broadcast-stream)))
           (multiple-value-list (test)))))
    (assert (equal answer '(a b c)))  ))

(defun consalot ()
  (let ((junk '()))
    (loop repeat 10000 do
         (push (make-array 10) junk))
    junk))
(compile 'consalot)
(defun consing-test ()
  ;; This used to test that rapid consing didn't improperly interrupt pseudo-atomic.
  ;; But now that the profiling signal isn't deferrable, I don't really think
  ;; this tests anything.
  (sb-sprof:with-profiling (:reset t
                          ;; setitimer with small intervals
                          ;; is broken on FreeBSD 10.0
                          ;; And ARM targets are not fast in
                          ;; general, causing the profiling signal
                          ;; to be constantly delivered without
                          ;; making any progress.
                          #-(or freebsd arm) :sample-interval
                          #-(or freebsd arm) 0.0001
                          #+arm :sample-interval #+arm 0.1
                          :report :graph)
    (loop with target = (+ (get-universal-time) 2)
          while (< (get-universal-time) target)
          do (consalot))))
(compile 'consing-test)
(with-test (:name :sprof-consing-test)
  ;; again don't want to actually see the report
  (let ((*standard-output* (make-broadcast-stream)))
    (consing-test))
  ;; For debugging purposes, print output for visual inspection to see where
  ;; the allocation sequence gets hit.
  ;; It can be interrupted even inside pseudo-atomic now.
  (disassemble #'consalot :stream *error-output*))

(load "../contrib/sb-sprof/test.lisp")

(with-test (:name :sprof)
  (with-scratch-file (f "fasl")
    (setq sb-sprof-test::*compiler-input* "../contrib/sb-sprof/graph.lisp"
          sb-sprof-test::*compiler-output* f
          ;; It was supposed to be 100 before I decreased it.
          ;; surely more samples is better, right?
          sb-sprof-test::*sprof-loop-test-max-samples* 100)
    (sb-sprof-test:run-tests)))

#+arm64
(progn
  ;; Hold the normal return sequence between MOV CSP,CFP and the load of
  ;; (CFP, LR). Both saved words are above the published stack extent here.
  (sb-vm::define-vop (sprof-hold-epilogue)
    (:temporary (:sc sb-vm::non-descriptor-reg) old-csp)
    (:temporary (:sc sb-vm::non-descriptor-reg) count)
    (:generator 1
      (sb-assem:assemble ()
        (sb-assem:inst mov old-csp sb-vm::csp-tn)
        (sb-assem:inst mov sb-vm::csp-tn sb-vm::cfp-tn)
        (sb-assem:inst movz count #x800 16)
        again
        (sb-assem:inst sub count count 1)
        (sb-assem:inst cbnz count again)
        (sb-assem:inst mov sb-vm::csp-tn old-csp))))
  (defun sprof-epilogue () (sb-sys:%primitive sprof-hold-epilogue))
  (declaim (notinline sprof-arm64-frames))
  (defun sprof-arm64-frames (n leaf)
    (cond ((zerop n) (funcall leaf) 0)
          (t (1+ (sprof-arm64-frames (1- n) leaf)))))
  (compile 'sprof-epilogue)
  (compile 'sprof-arm64-frames)
  (with-test (:name :arm64-sprof-frames)
    (dolist (mode '(:time :alloc))
      (let ((leaf (if (eq mode ':time) 'sprof-epilogue 'consalot)))
        (sb-sprof:with-profiling (:reset t :mode mode :max-samples 20 :sample-interval .002
                                  :threads (list sb-thread:*current-thread*))
          (sb-sys:without-gcing (sprof-arm64-frames 100 leaf)))
        (let* ((graph (sb-sprof:report :type nil))
               (nodes (sb-sprof::graph-vertices graph))
               (caller (find 'sprof-arm64-frames nodes :key #'sb-sprof::node-name)))
          (assert (find leaf nodes :key #'sb-sprof::node-name))
          (assert (find 'sb-sprof::unavailable-frames nodes :key #'sb-sprof::node-name))
          (assert (and caller (> (sb-sprof::node-accrued-count caller)
                                 (/ (sb-sprof::call-graph-nsamples graph) 2)))))))))

;;; Windows sampling and lifetime regressions.
#+win32
(progn
  (sb-alien:define-alien-routine ("GetThreadPriority" sprof-thread-priority) sb-alien:int
    (handle sb-alien:unsigned))
  (declaim (notinline sprof-work sprof-busy sprof-allocate sprof-wait))
  (defun sprof-work (n)
    (declare (fixnum n) (optimize (speed 3) (safety 0) (debug 2)))
    (loop with x of-type fixnum = 17
          for i of-type fixnum below n
          do (setf x (logand most-positive-fixnum (+ x (logxor x i))))
          finally (return x)))

  (defun sprof-busy (seconds)
    (loop with end = (+ (get-internal-real-time)
                       (round (* seconds internal-time-units-per-second)))
          while (< (get-internal-real-time) end)
          do (sprof-work 1000000)))

  (defun sprof-wait (seconds) (sleep seconds) (values))
  (defun sprof-allocate () (loop repeat 10000 collect (make-array 100)))

  (declaim (notinline sprof-deep))
  (defun sprof-deep (depth mode)
    (if (zerop depth)
        (progn (if (eq mode :alloc) (sprof-allocate) (sprof-busy .3)) 0)
        (1+ (sprof-deep (1- depth) mode))))

  (defun sprof-result ()
    (let ((graph (sb-sprof:report :type nil)) (count 0))
      (sb-sprof::map-traces (lambda (thread trace)
                             (declare (ignore thread trace)) (incf count))
                           sb-sprof::*samples*)
      (assert (= count (sb-sprof::call-graph-nsamples graph)
                      sb-sprof::trace-count))
      (assert (null sb-sprof::*windows-profiler*))
      graph))

  (defun sprof-node (graph name)
    (find name (sb-sprof::graph-vertices graph) :key #'sb-sprof::node-name :test #'equal))

  (with-test (:name :windows-sprof-all-modes)
    (dolist (mode '(:cpu :time :alloc))
      (sb-sprof:reset)
      (unwind-protect
           (progn
             (sb-sprof:start-profiling :mode mode :max-samples 40
                                       :sample-interval .002
                                       :threads (list sb-thread:*current-thread*))
             (if (eq mode :alloc) (sprof-allocate) (sprof-busy .8))
             (sb-sprof:stop-profiling)
             (let* ((count sb-sprof::trace-count) (graph (sprof-result)))
               (assert (< 0 count 41))
               (when (eq mode ':alloc)
                 (assert (eql 0 (getf (sb-sprof::call-graph-diagnostics graph) ':store-failures))))
               (assert (sprof-node graph (if (eq mode :alloc) 'sprof-allocate 'sprof-busy)))
               (sb-sprof::map-all-pc-locs
                (lambda (info offset)
                  (assert (integerp (sb-sprof:sample-pc info offset)))))
               (sprof-allocate)
               (sleep .03)
               (assert (= count sb-sprof::trace-count))
               (dolist (type '(:flat :graph))
                 (assert (search "samples"
                                 (with-output-to-string (stream)
                                   (sb-sprof:report :call-graph graph :type type :stream stream)))))
               (assert (search " samples"
                               (with-output-to-string (stream)
                                 (disassemble (if (eq mode :alloc)
                                                  #'sprof-allocate #'sprof-work)
                                              :stream stream))))))
        (sb-sprof:reset))))

  (with-test (:name :windows-sprof-without-interrupts)
    (dolist (mode '(:cpu :time))
      (sb-sprof:reset)
      (unwind-protect
           (progn
             (sb-sprof:start-profiling :mode mode :sample-interval .002
                                       :threads (list sb-thread:*current-thread*))
             (sb-sys:without-interrupts (sprof-busy .4))
             (sb-sprof:stop-profiling)
             (assert (sprof-node (sprof-result) 'sprof-work)))
        (sb-sprof:reset))))

  (with-test (:name :windows-sprof-deep-traces)
    (dolist (mode '(:cpu :time :alloc))
      (unwind-protect
           (progn
             (sb-sprof:start-profiling :mode mode :max-samples 20 :sample-interval .002
                                       :threads (list sb-thread:*current-thread*))
             (sprof-deep 400 mode)
             (sb-sprof:stop-profiling)
             (sb-ext:gc :full t)
             (let ((graph (sprof-result)))
               (assert (sprof-node graph 'sprof-deep))
               (assert (sprof-node graph 'sb-sprof::unavailable-frames))))
        (sb-sprof:reset))))

  (with-test (:name :windows-sprof-empty-and-invalid-inputs)
    (dolist (interval '(0 -1))
      (assert (handler-case (progn (sb-sprof:start-profiling :sample-interval interval) nil)
                (type-error () t))))
    (dolist (mode '(:cpu :time :alloc))
      (unwind-protect
           (progn
             (sb-sprof:start-profiling :mode mode :threads nil)
             (sprof-allocate)
             (sprof-busy .04)
             (sb-sprof:stop-profiling)
             (assert (zerop (sb-sprof::call-graph-nsamples (sprof-result)))))
        (sb-sprof:reset))))

  (with-test (:name :windows-sprof-cpu-versus-time)
    (let ((counts nil))
      (dolist (mode '(:cpu :time))
        (sb-sprof:reset)
        (unwind-protect
             (progn
               (sb-sprof:start-profiling :mode mode :sample-interval .005
                                         :threads (list sb-thread:*current-thread*))
               (sprof-wait .4)
               (sb-sprof:stop-profiling)
               (push (sb-sprof::call-graph-nsamples (sprof-result)) counts))
          (sb-sprof:reset)))
      (destructuring-bind (wall cpu) counts
        (assert (> wall 20))
        (assert (< cpu (max 2 (/ wall 10)))))))

  (with-test (:name :windows-sprof-sampling-controls)
    (dolist (mode '(:cpu :time :alloc))
      (sb-sprof:reset)
      (unwind-protect
           (progn
             (sb-sprof:start-profiling :mode mode :sample-interval .002
                                       :threads (list sb-thread:*current-thread*))
             (sb-sprof:with-sampling (nil)
               (let ((before sb-sprof::trace-count))
                 (if (eq mode :alloc) (sprof-allocate) (sprof-busy .1))
                 (assert (= before sb-sprof::trace-count))))
             (cond ((eq mode ':alloc) (sprof-allocate))
                   (t (loop with end = (+ (get-internal-real-time)
                                          (round internal-time-units-per-second 3))
                            while (< (get-internal-real-time) end)
                            do (sb-sprof:start-sampling)
                               (sprof-work 100000))))
             (sb-sprof:stop-profiling)
             (assert (plusp (sb-sprof::call-graph-nsamples (sprof-result)))))
        (sb-sprof:reset))))

  (with-test (:name :windows-sprof-sampling-excluded-threads)
    ;; In every mode, enabling sampling includes a thread which :THREADS
    ;; excluded. A thread created later remains excluded.
    (dolist (mode '(:cpu :time :alloc))
      (let* ((ready (sb-thread:make-semaphore))
             (go (sb-thread:make-semaphore))
             (burn (lambda () (if (eq mode ':alloc) (sprof-allocate) (sprof-busy .3))))
             (enabled (sb-thread:make-thread
                       (lambda ()
                         (sb-thread:signal-semaphore ready)
                         (sb-thread:wait-on-semaphore go)
                         (sb-sprof:with-sampling () (funcall burn)))))
             (threads (list enabled (sb-thread:make-thread
                                     (lambda ()
                                       (sb-thread:signal-semaphore ready)
                                       (sb-thread:wait-on-semaphore go)
                                       (funcall burn))))))
        (unwind-protect
             (progn
               (sb-thread:wait-on-semaphore ready :n 2)
               (sb-sprof:start-profiling :mode mode :sample-interval .002 :threads nil)
               (push (sb-thread:make-thread (lambda ()
                                              (sb-thread:wait-on-semaphore go)
                                              (funcall burn)))
                     threads)
               (sb-thread:signal-semaphore go 3)
               (mapc #'sb-thread:join-thread threads)
               (sb-sprof:stop-profiling)
               (assert (equal (mapcar #'car (sb-sprof::call-graph-sampled-threads (sprof-result)))
                              (list enabled))))
          (sb-thread:signal-semaphore go 3)
          (dolist (thread threads) (sb-thread:join-thread thread :default nil))
          (sb-sprof:reset)))))

  (with-test (:name :windows-sprof-sampling-before-thread-entry)
    (let ((ready (sb-thread:make-semaphore)) (go (sb-thread:make-semaphore))
          (thread nil))
      (sb-int:encapsulate 'sb-thread::run 'delay-entry
        (lambda (run)
          (when (equal (sb-thread:thread-name sb-thread:*current-thread*) "delayed sprof worker")
            (sb-thread:signal-semaphore ready)
            (sb-thread:wait-on-semaphore go))
          (funcall run)))
      (unwind-protect
           (progn
             (sb-sprof:start-profiling :mode ':alloc)
             (setf thread (sb-thread:make-thread (lambda () sb-thread::*sprof-enable*)
                                                 :name "delayed sprof worker"))
             (assert (sb-thread:wait-on-semaphore ready :timeout 10))
             (sb-sprof:stop-sampling thread)
             (sb-thread:signal-semaphore go)
             (assert (zerop (sb-thread:join-thread thread))))
        (sb-thread:signal-semaphore go)
        (when thread (sb-thread:join-thread thread :default nil))
        (sb-int:unencapsulate 'sb-thread::run 'delay-entry)
        (sb-sprof:reset))))

  (with-test (:name :windows-sprof-selected-thread-visits)
    ;; A thread is visited once per scan, even if selected twice and enabled
    ;; again. An unchanged selection is reused, and a thread which enabled
    ;; itself and exited is forgotten.
    (let ((scans 0) (visits 0) (self sb-thread:*current-thread*))
      (sb-int:encapsulate 'sb-sprof::win32-sprof-wait 'count
                          (lambda (wait state)
                            (let ((tick (funcall wait state)))
                              (when (eql tick 1) (incf scans))
                              tick)))
      (sb-int:encapsulate 'sb-sprof::windows-sample-thread 'count
                          (lambda (sample state thread)
                            (when (eq thread self) (incf visits))
                            (funcall sample state thread)))
      (unwind-protect
           (progn
             (sb-sprof:start-profiling :mode ':time :sample-interval .002 :threads (list self self))
             (sb-sprof:start-sampling)
             (let ((selected (car sb-sprof::*sampling-selection*)))
               (sprof-busy .1)
               (assert (eq selected (car sb-sprof::*sampling-selection*))))
             (sb-thread:join-thread (sb-thread:make-thread #'sb-sprof:start-sampling))
             (sprof-busy .1)
             (assert (equal (car sb-sprof::*sampling-selection*) (list self)))
             (sb-sprof:stop-profiling)
             (assert (<= 1 visits scans)))
        (sb-int:unencapsulate 'sb-sprof::win32-sprof-wait 'count)
        (sb-int:unencapsulate 'sb-sprof::windows-sample-thread 'count)
        (sb-sprof:reset))))

  (with-test (:name :windows-sprof-new-and-exited-threads)
    (dolist (mode '(:cpu :time :alloc))
      (sb-sprof:reset)
      (unwind-protect
           (progn
             (sb-sprof:start-profiling :mode mode :sample-interval .002 :threads :all)
             (let ((thread (sb-thread:make-thread
                            (lambda ()
                              (if (eq mode :alloc) (sprof-allocate) (sprof-busy .25)))
                            :name "profiled worker")))
               (sb-thread:join-thread thread)
               (sb-sprof:stop-profiling)
               (assert (assoc thread (sb-sprof::call-graph-sampled-threads (sprof-result))))))
        (sb-sprof:reset))))

  (with-test (:name :windows-sprof-explicit-thread-selection)
    (let* ((start (sb-thread:make-semaphore))
           (thread (sb-thread:make-thread (lambda ()
                                            (sb-thread:wait-on-semaphore start)
                                            (sprof-busy .25)))))
      (unwind-protect
           (progn
             (sb-sprof:reset)
             (sb-sprof:start-profiling :mode :time :sample-interval .002
                                       :threads (list thread))
             (sb-thread:signal-semaphore start)
             (sprof-busy .3)
             (sb-thread:join-thread thread)
             (sb-sprof:stop-profiling)
             (assert (equal (mapcar #'car (sb-sprof::call-graph-sampled-threads (sprof-result)))
                            (list thread))))
        (sb-thread:signal-semaphore start)
        (sb-thread:join-thread thread)
        (sb-sprof:reset))))

  (with-test (:name :windows-sprof-gc-and-concurrent-stop)
    (dolist (mode '(:cpu :time :alloc))
      (sb-sprof:reset)
      (unwind-protect
           (progn
             (sb-sprof:start-profiling :mode mode :sample-interval .001 :max-samples 100)
             (let ((workers (loop repeat 3 collect
                                  (sb-thread:make-thread
                                   (lambda () (dotimes (i 5) (sprof-allocate) (sb-ext:gc)))))))
               (sleep .03)
               (sb-sprof:stop-profiling)
               (let ((count sb-sprof::trace-count))
                 (mapc #'sb-thread:join-thread workers)
                 (assert (= count sb-sprof::trace-count))
                 (assert (<= count 100))
                 (sprof-result))))
        (sb-sprof:reset))))

  (with-test (:name :windows-sprof-allocation-restart)
    (let* ((done (sb-thread:make-semaphore))
           (worker (sb-thread:make-thread
                    (lambda ()
                      (loop until (sb-thread:try-semaphore done)
                            do (sprof-deep 180 ':alloc))))))
      (unwind-protect
           (dotimes (i 50)
             (sb-sprof:start-profiling :mode ':alloc :threads (list worker))
             (sleep .003)
             (sb-sprof:stop-profiling)
             ;; An allocation already unwinding in WORKER belongs to the old run.
             (sb-sprof:start-profiling :mode ':alloc :threads nil)
             (sleep .002)
             (sb-sprof:stop-profiling)
             (assert (zerop sb-sprof::trace-count)))
        (sb-thread:signal-semaphore done)
        (sb-thread:join-thread worker)
        (sb-sprof:reset))))

  (with-test (:name :windows-sprof-call-counting-and-errors)
    (sb-sprof:profile-call-counts 'sprof-work)
    (unwind-protect
         (progn
           (assert (handler-case
                       (sb-sprof:with-profiling (:mode :time :reset t)
                         (dotimes (i 7) (sprof-work 100))
                         (error "unwind profiling"))
                     (error () t)))
           (assert (null sb-sprof::*profiling*))
           (assert (null sb-sprof::*windows-profiler*))
           (assert (= 7 (car (gethash 'sprof-work sb-sprof::*encapsulations*)))))
      (sb-sprof:unprofile-call-counts)
      (sb-sprof:reset)))

  (with-test (:name :windows-sprof-repeated-start-stop)
    (dotimes (i 20)
      (sb-sprof:start-profiling :mode :time :max-samples (mod i 2) :sample-interval .001)
      (sleep .003)
      (sb-sprof:stop-profiling)
      (sprof-result)
      (sb-sprof:reset))
    (assert (null sb-sprof::*samples*))
    (assert (zerop sb-sprof::trace-count))
    (assert (zerop (sb-alien:extern-alien "sb_sprof_enabled" sb-alien:int)))
    (assert (notany (lambda (thread) (equal "SPROF timer" (sb-thread:thread-name thread)))
                    (sb-thread:list-all-threads))))

  (with-test (:name :windows-sprof-wallclock-overrun)
    (let* ((ticks 0) (resumed (sb-thread:make-semaphore))
           (ready (sb-thread:make-semaphore)) (park (sb-thread:make-semaphore))
           (workers (loop repeat 16 collect
                          (sb-thread:make-thread
                           (lambda ()
                             (sb-thread:signal-semaphore ready)
                             (sb-thread:wait-on-semaphore park))))))
      (sb-int:encapsulate 'sb-sprof::win32-sprof-wait 'slow-scan
                          (lambda (wait state)
                            (prog1 (funcall wait state)
                              (case (incf ticks)
                                (1 (sleep .08))
                                (2 (sb-thread:signal-semaphore resumed))))))
      (unwind-protect
           (progn
             (dotimes (i (length workers)) (sb-thread:wait-on-semaphore ready))
             (sb-sprof:with-profiling (:reset t :mode ':time :sample-interval .005
                                       :threads workers :max-samples (* 2 (length workers)))
               (assert (sb-thread:wait-on-semaphore resumed :timeout 10)))
             (let ((graph (sprof-result)))
               (assert (= (length workers) (length (sb-sprof::call-graph-sampled-threads graph))))
               (assert (>= (getf (sb-sprof::call-graph-diagnostics graph) ':missed-ticks) 10))))
        (sb-int:unencapsulate 'sb-sprof::win32-sprof-wait 'slow-scan)
        (sb-thread:signal-semaphore park (length workers))
        (mapc #'sb-thread:join-thread workers)
        (sb-sprof:reset))))

  (with-test (:name :windows-sprof-cpu-polling)
    (let ((polls 0))
      (sb-int:encapsulate 'sb-sprof::windows-sample-thread 'poll-count
                          (lambda (fun state thread) (incf polls) (funcall fun state thread)))
      (unwind-protect
           (let ((start (get-internal-real-time)))
             (sb-sprof:start-profiling :mode ':cpu :sample-interval 1
                                       :threads (list sb-thread:*current-thread*))
             (sleep .4)
             (sb-sprof:stop-profiling)
             (let ((elapsed (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
               (assert (< 0 polls (+ 3 (* 10 elapsed))))))
        (sb-sprof:reset)
        (sb-int:unencapsulate 'sb-sprof::windows-sample-thread 'poll-count))))

  (defclass sprof-report-stream (sb-gray:fundamental-character-output-stream) ())
  (defmethod sb-gray:stream-write-char ((stream sprof-report-stream) char)
    (assert (not (sb-thread:holding-mutex-p sb-sprof::*profiler-lock*)))
    char)

  (with-test (:name :windows-sprof-report-stream)
    (let ((*standard-output* (make-instance 'sprof-report-stream)))
      (unwind-protect
           (progn (sb-sprof:start-profiling :mode ':alloc :threads nil)
                  (sb-sprof:report :type ':flat :show-progress t))
        (sb-sprof:reset))))

  (with-test (:name :windows-sprof-report-without-samples)
    (sb-sprof:reset)
    (let ((output (with-output-to-string (*standard-output*)
                    (assert (null (sb-sprof:report :show-progress t))))))
      (assert (search "No samples" output))
      (assert (not (search "Computing call graph" output)))))

  (with-test (:name :windows-sprof-handles-and-priority)
    (sb-ext:gc :full t)
    (let ((handles (test-util:process-handle-count))
          (priority (sprof-thread-priority (- sb-ext:most-positive-word 1))))
      (dotimes (i 30)
        (sb-sprof:start-profiling :mode :time :threads (list sb-thread:*current-thread*)
                                  :sample-interval .001)
        (sprof-busy .01)
        (sb-sprof:reset))
      (sb-ext:gc :full t)
      (assert (= priority (sprof-thread-priority (- sb-ext:most-positive-word 1))))
      ;; Allow unrelated runtime handles, but detect leaking a timer/event or
      ;; profiling semaphore on every start/stop cycle.
      (assert (<= (test-util:process-handle-count) (+ handles 6)))))

  (with-test (:name :windows-sprof-startup-failure)
    (let ((create (symbol-function 'sb-sprof::win32-sprof-create))
          (signaled nil))
      (unwind-protect
           (progn
             (setf (symbol-function 'sb-sprof::win32-sprof-create)
                   (lambda (interval cpu)
                     (declare (ignore interval cpu))
                     (sb-sys:int-sap 0)))
             (assert (handler-case
                         (handler-bind ((error (lambda (c)
                                                 (declare (ignore c))
                                                 (push (list (sb-thread:holding-mutex-p
                                                              sb-sprof::*profiler-lock*)
                                                             sb-sys:*interrupts-enabled*)
                                                       signaled))))
                           (sb-sprof:start-profiling :mode :cpu)
                           nil)
                       (error () t)))
             ;; Only after rolling back and releasing the lock
             (assert (equal signaled '((nil t))))
             (assert (null sb-sprof::*profiling*))
             (assert (null sb-sprof::*windows-profiler*))
             (assert (null sb-sprof::*samples*))
             (assert (zerop (sb-alien:extern-alien "sb_sprof_enabled" sb-alien:int))))
        (setf (symbol-function 'sb-sprof::win32-sprof-create) create)
        (sb-sprof:reset))))

  (with-test (:name :windows-sprof-aborted-sampler)
    ;; Whichever operation stops a run after its sampler thread was terminated
    ;; frees the sampler and warns why, after releasing the control lock.
    (sb-ext:gc :full t)
    (let ((handles (test-util:process-handle-count)))
      (dolist (mode '(:cpu :time))
        (dolist (stop (list #'sb-sprof:stop-profiling #'sb-sprof:reset
                            (lambda () (sb-sprof:report :type nil))
                            (lambda () (sb-sprof:start-profiling :mode ':alloc :threads nil))))
          (sb-sprof:start-profiling :mode mode :threads (list sb-thread:*current-thread*))
          (let ((timer (sb-sprof::windows-profiler-thread sb-sprof::*windows-profiler*))
                (warned '()))
            (sb-thread:terminate-thread timer)
            (sb-thread:join-thread timer :default nil)
            (handler-bind ((warning
                             (lambda (warning)
                               (when (and (typep warning 'simple-warning)
                                          (find-if (lambda (x) (typep x 'sb-thread:join-thread-error))
                                                   (simple-condition-format-arguments warning)))
                                 (push (list (sb-thread:holding-mutex-p sb-sprof::*profiler-lock*)
                                             sb-sys:*interrupts-enabled*)
                                       warned))
                               (muffle-warning warning))))
              (funcall stop))
            (assert (equal warned '((nil t))))
            (assert (null sb-sprof::*windows-profiler*))
            (let ((samples sb-sprof::*samples*))
              (when (and samples (eq mode (sb-sprof::samples-mode samples)))
                (assert (typep (getf (sb-sprof::samples-diagnostics samples) ':failure)
                               'sb-thread:join-thread-error))))
            (sb-sprof:reset)
            (assert (null sb-sprof::*profiling*)))))
      (sb-ext:gc :full t)
      (assert (<= (test-util:process-handle-count) (+ handles 6)))))

  (with-test (:name :windows-sprof-interrupted-stop)
    ;; Unwinding while waiting for the sampler keeps its state for a later stop.
    (sb-int:encapsulate 'sb-sprof::win32-sprof-wait 'linger
                        (lambda (wait state)
                          (let ((tick (funcall wait state)))
                            (when (eql tick 0) (sleep .5))
                            tick)))
    (unwind-protect
         (progn
           (sb-sprof:start-profiling :mode ':time :sample-interval .002
                                     :threads (list sb-thread:*current-thread*))
           (let ((profiler sb-sprof::*windows-profiler*))
             (assert (typep (handler-case (sb-sys:with-deadline (:seconds .05)
                                            (sb-sprof:stop-profiling))
                              (sb-sys:deadline-timeout (condition) condition))
                            'sb-sys:deadline-timeout))
             (assert (eq profiler sb-sprof::*windows-profiler*))
             (assert (eq ':time sb-sprof::*profiling*)))
           (sb-sprof:stop-profiling)
           (assert (null sb-sprof::*windows-profiler*))
           (sprof-result))
      (sb-int:unencapsulate 'sb-sprof::win32-sprof-wait 'linger)
      (sb-sprof:reset)))

  (with-test (:name :windows-sprof-cancelled-conversion)
    ;; Unwinding out of the conversion keeps the raw data of the run which owns
    ;; it, but never passes it to a run which an interrupt started meanwhile.
    (dolist (action '(:retry :reset :replace))
      (sb-sprof:start-profiling :mode ':alloc :threads (list sb-thread:*current-thread*))
      (sprof-allocate)
      (sb-sprof:stop-profiling)
      (let ((count sb-sprof::trace-count) (calls 0))
        (sb-int:encapsulate 'sb-sprof::extract-traces 'cancel
                            (lambda (extract &rest args)
                              (when (= (incf calls) 1)
                                (ecase action
                                  (:retry)
                                  (:reset (sb-sprof:reset))
                                  (:replace (sb-sprof:start-profiling :mode ':alloc :threads nil)
                                            (sb-sprof:stop-profiling)))
                                (throw 'cancel nil))
                              (apply extract args)))
        (unwind-protect
             (progn
               (assert (plusp count))
               (catch 'cancel (sb-sprof:report :type nil))
               (assert (= calls 1))
               (ecase action
                 (:retry
                  (assert (sb-sprof::samples-raw-buffers sb-sprof::*samples*))
                  (assert (= count (sb-sprof::call-graph-nsamples (sprof-result))))
                  (assert (null (sb-sprof::samples-raw-buffers sb-sprof::*samples*))))
                 (:reset (assert (null (sb-sprof:report :type nil))))
                 (:replace
                  ;; The replacement still needs code kept alive for its raw data.
                  (assert (= 1 (sb-alien:extern-alien "sb_sprof_enabled" sb-alien:int)))
                  (assert (zerop (sb-sprof::call-graph-nsamples (sprof-result))))))
               (assert (null sb-thread::*sprof-data*)))
          (sb-int:unencapsulate 'sb-sprof::extract-traces 'cancel)
          (sb-sprof:reset)))))

  (with-test (:name :windows-sprof-reentrant-report)
    ;; A run which an interrupt starts after REPORT stopped profiling is
    ;; stopped and reported as well. Reporting samples whose conversion is
    ;; in progress signals an error, and leaves that conversion intact.
    (let ((restarted nil))
      (sb-int:encapsulate 'sb-sprof::%stop-profiling 'restart
                          (lambda (stop)
                            (prog1 (funcall stop)
                              (unless restarted
                                (setf restarted t)
                                (sb-sprof:start-profiling :mode ':alloc :threads nil)))))
      (unwind-protect
           (progn
             (sb-sprof:start-profiling :mode ':alloc :threads (list sb-thread:*current-thread*))
             (sprof-allocate)
             (assert (zerop (sb-sprof::call-graph-nsamples (sprof-result))))
             (assert restarted))
        (sb-int:unencapsulate 'sb-sprof::%stop-profiling 'restart)
        (sb-sprof:reset)))
    (let ((nested nil))
      (sb-int:encapsulate 'sb-sprof::convert-raw-data 'nest
                          (lambda (convert buffers)
                            (unless nested
                              (setf nested (handler-case (sb-sprof:report :type nil)
                                             (error (condition) condition)))
                              (assert-error (sb-sprof::prepare-profiler-for-save))
                              (assert (= 1 (sb-alien:extern-alien "sb_sprof_enabled" sb-alien:int))))
                            (funcall convert buffers)))
      (unwind-protect
           (progn
             (sb-sprof:start-profiling :mode ':alloc :threads (list sb-thread:*current-thread*))
             (sprof-allocate)
             (sb-sprof:stop-profiling)
             (assert (plusp (sb-sprof::call-graph-nsamples (sprof-result))))
             (assert (typep nested 'error)))
        (sb-int:unencapsulate 'sb-sprof::convert-raw-data 'nest)
        (sb-sprof:reset))))

  ;; Reuse the foreign-thread fixture to exercise attachment, sampling, and
  ;; retirement of a fresh Lisp thread object on each callback.
  (compile-so "fcb-threads.c" "sprof-fcb-threads.so")
  (sb-alien:define-alien-callable sprof-callback sb-alien:int ()
    (sprof-allocate)
    (sprof-busy .05)
    0)

  #+x86-64
  (progn
    (defun sprof-some-trace (predicate)
      (sb-sprof:map-traces
       (lambda (thread trace)
         (declare (ignore thread))
         (let (frames)
           (sb-sprof::map-trace-pc-locs
            (lambda (info pc)
              (push (if (typep info 'sb-di:debug-fun)
                        (sb-di:debug-fun-name info)
                        pc)
                    frames))
            trace)
           (when (funcall predicate frames) (return-from sprof-some-trace t))))
       sb-sprof::*samples*))

    (defun sprof-through-c ()
      (sb-alien:with-alien ((call (function sb-alien:int sb-alien:system-area-pointer sb-alien:int)
                                  :extern "sprof_call_callback"))
        (assert (= 7 (sb-alien:alien-funcall
                      call (sb-alien:alien-sap (sb-alien:alien-callable-function 'sprof-callback))
                      6)))))

    (with-test (:name :windows-sprof-mixed-stack)
      (dolist (mode '(:cpu :time :alloc))
        (sb-sprof:with-profiling (:reset t :mode mode :sample-interval .002
                                  :threads (list sb-thread:*current-thread*))
          (dotimes (i (if (eq mode ':cpu) 6 1)) (sprof-through-c)))
        (sprof-result)
        (assert
         (sprof-some-trace
          (lambda (frames)
            (let* ((inner (member (if (eq mode ':alloc) 'sprof-allocate 'sprof-work) frames))
                   (outer (position 'sprof-through-c inner)))
              (and outer
                   ;; All six recursive native callers have the same return PC.
                   (loop for pc in inner repeat outer
                         thereis (and (integerp pc) (= 6 (count pc inner :end outer)))))))))))

    (sb-alien:define-alien-routine "sprof_make_counter" sb-alien:system-area-pointer)
    (sb-alien:define-alien-routine "sprof_free_counter" sb-alien:int
      (code sb-alien:system-area-pointer))
    (defun sprof-run-counter (code)
      (assert (zerop (sb-alien:alien-funcall
                      (sb-alien:sap-alien code (function sb-alien:int sb-alien:int)) 100000000))))

    (with-test (:name :windows-sprof-dynamic-function-table)
      (let* ((code (sprof-make-counter)) (base (sb-sys:sap-int code)))
        (assert (plusp base))
        (unwind-protect
             (progn
               (sb-sprof:with-profiling (:reset t :mode :time :sample-interval .002
                                         :threads (list sb-thread:*current-thread*))
                 (dotimes (i 4) (sprof-run-counter code)))
               (sprof-result)
               (let (jit-trace)
                 (assert (sprof-some-trace
                          (lambda (frames)
                            (when (and (integerp (car frames)) (<= base (car frames) (+ base 15)))
                              (setf jit-trace frames)
                              (member 'sprof-run-counter (cdr frames)))))
                         () "No JIT sample with SPROF-RUN-COUNTER: entry #x~X, ~D samples, ~
                             example JIT trace (innermost first): ~S"
                         base sb-sprof::trace-count
                         (subseq jit-trace 0 (min 8 (length jit-trace))))))
          (assert (= 1 (sprof-free-counter code)))))))

  (with-test (:name :windows-sprof-concurrent-allocation)
    (flet ((measure (parallel)
             (sb-sprof:with-profiling (:reset t :mode ':alloc
                                       :threads (if parallel ':all (list sb-thread:*current-thread*)))
               (cond (parallel
                      (let* ((go (sb-thread:make-semaphore))
                             (workers (loop repeat 4 collect
                                            (sb-thread:make-thread
                                             (lambda ()
                                               (sb-thread:wait-on-semaphore go)
                                               (sprof-allocate)
                                               (values))))))
                        (sb-thread:signal-semaphore go 4)
                        (mapc #'sb-thread:join-thread workers)))
                     (t (dotimes (i 4) (sprof-allocate)))))
             sb-sprof::trace-count))
      (let ((serial (measure nil)))
        (assert (< 0 (* 3/4 serial) (measure t))))))

  (with-test (:name :windows-sprof-foreign-callbacks)
    (dolist (mode '(:cpu :time :alloc))
      (sb-sprof:reset)
      (unwind-protect
           (progn
             (sb-sprof:start-profiling :mode mode :sample-interval .002 :threads :all)
             (sb-alien:with-alien ((call-foreign-thread
                                   (function sb-alien:int sb-alien:system-area-pointer sb-alien:int)
                                   :extern "minimal_perftest"))
               (sb-alien:alien-funcall call-foreign-thread
                                      (sb-alien:alien-sap
                                       (sb-alien:alien-callable-function 'sprof-callback))
                                      5))
             (sb-sprof:stop-profiling)
             (let ((graph (sprof-result)))
               (assert (some (lambda (entry) (typep (car entry) 'sb-thread:foreign-thread))
                             (sb-sprof::call-graph-sampled-threads graph)))
               (assert (sprof-node graph (if (eq mode :alloc) 'sprof-allocate 'sprof-busy)))))
        (sb-sprof:reset)))))

;;; This test _nearly_ always failed without the corresponding fix to target-thread.
;;; It doesn't definitely fail, but it's better than the 1-in-100 failure rate that
;;; arena.impure had. And amusingly it fails less often under parallel-exec
;; new-arena doesn't exist maybe
#+(and sb-thread arena-allocator (not (or interpreter gc-stress)))
(test-util:with-test (:name :sprof-thread-exit-in-arena)
  (setf (extern-alien "pre_verify_gen_0" int) 1) ; stays until EOF and I intend that
  (let ((arena (sb-vm:new-arena 65536)))
    (unwind-protect
         (progn
           (sb-sprof:reset)
           (sb-sprof:start-profiling :sample-interval 0.001)
           ;; Close the main thread's TLAB and promote *SAMPLES* so the child
           ;; THREAD lands on a fresh nursery page with no caller stack roots.
           (sb-ext:gc)
           (flet ((run-kid ()
                    (let ((th (sb-vm:with-arena (arena)
                                (sb-thread:make-thread
                                 (lambda ()
                                   ;; If we don't get a SIGPROF in 10 million iterations,
                                   ;; just give up trying.
                                   (loop repeat 10000000
                                         while (zerop
                                                (sb-sys:sap-int
                                                 (sb-vm::current-thread-offset-sap
                                                  sb-vm:thread-sprof-data-slot)))))))))
                      (sb-thread:join-thread th)
                      nil)))
             (declare (notinline run-kid))
             (run-kid))
           (sb-sprof:stop-profiling)
           ;; Try to limit ambiguous stack refs that pin things under test
           (sb-sys:scrub-control-stack)
           ;; Rewinding resets freeptr -> allocator_base so GC won't scavenge
           ;; ARENA, while keeping the memory mapped.
           (sb-vm:rewind-arena arena)
           (sb-ext:gc)
           ;; Change (make-broadcast-stream) to *standard-output* if you also
           ;; want to see #<SB-KERNEL:INSTANCE {120...}> or other garbage printed
           ;; from sb-sprof's "Sampled threads:"
           (sb-sprof:report :type :flat :stream (make-broadcast-stream))
           (sb-ext:gc :full t)
           (sb-sprof:reset))
      (sb-vm:destroy-arena arena))))
