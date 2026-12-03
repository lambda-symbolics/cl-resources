(in-package #:cl-resources)

;;;; -- Optional SBCL cancellation ownership diagnostic --

#+sbcl
(defun test-stage-handoff-reproduce (mode)
  "Interrupt the return of a prepared handle to the staging journal."
  (let* ((backend    (test-backend-make "async-handoff"))
         (resource   (test-backend-resource backend))
         (stage      (callback-resource--stage resource))
         (ready      (bordeaux-threads:make-semaphore))
         (release    (bordeaux-threads:make-semaphore))
         (request    (test-request backend))
         (outcome    nil)
         (discards   nil)
         (retained-p nil)
         (in-scope-p nil)
         (thread     nil))
    (setf (slot-value resource 'stage)
          (lambda (resource context &key base-revision operations)
            (let ((change (funcall stage resource context :base-revision base-revision
                                                          :operations    operations)))
              (bordeaux-threads:signal-semaphore ready)
              (test-wait release)
              change)))
    (unwind-protect
         (progn
           (setf thread
                 (test-thread
                  (lambda ()
                    (let ((set nil))
                      (unwind-protect
                           (setf outcome
                                 (catch 'handoff-cancelled
                                   (ecase mode
                                     (:unprotected
                                      (setf set (change-set-stage (list request) ':allowed)))
                                     (:application
                                      (sb-sys:without-interrupts
                                        (setf set (change-set-stage (list request) ':allowed))))
                                     (:scoped
                                      (call-with-staged-change-set
                                       (list request) ':allowed
                                       (lambda (staged)
                                         (declare (ignore staged))
                                         ;; Keep the callback active until the interrupt exits it.
                                         (test-wait release)))))))
                        (setf retained-p (not (null set)))
                        (when set (change-set-abort set))
                        (setf discards (count ':discard *test-events* :key #'second)))))))
           (test-wait ready)
           (bordeaux-threads:interrupt-thread
            thread (lambda ()
                     (setf in-scope-p (not (null *test-scopes*)))
                     (throw 'handoff-cancelled ':cancelled)))
           (unless (eq mode ':unprotected)
             (bordeaux-threads:signal-semaphore release))
           (let ((result (bordeaux-threads:join-thread thread)))
             (setf thread nil)
             (unless (eq result ':success) (error result)))
           (list :outcome outcome :retained-set retained-p :discards discards
                 :interrupted-in-scope in-scope-p))
      (bordeaux-threads:signal-semaphore release)
      (when thread (bordeaux-threads:join-thread thread)))))

#+sbcl
(defun test-scoped-asynchronous-stage-handoff ()
  "Test that a pending interrupt leaves one prepared handle for automatic abort."
  (let ((result (test-stage-handoff-reproduce ':scoped)))
    (test-check (eq (getf result :outcome) ':cancelled))
    (test-check (not (getf result :interrupted-in-scope))
                "the interrupt runs after staging leaves backend scopes")
    (test-check (= (getf result :discards) 1)
                "automatic abort releases the prepared handle once")
    result))

#+sbcl
(defun reproduce-asynchronous-stage-handoff ()
  "Compare raw staging, caller-owned deferral and scoped staging under interruption."
  (let ((unprotected (test-stage-handoff-reproduce ':unprotected))
        (protected   (test-stage-handoff-reproduce ':application)))
    (test-check (eq (getf protected :outcome) ':cancelled))
    (test-check (getf protected :retained-set)
                "application captures the set before deferred cancellation")
    (test-check (= (getf protected :discards) 1)
                "the retained set owns and releases its prepared handle")
    (list :unprotected unprotected :application-deferral protected
          :scoped (test-scoped-asynchronous-stage-handoff))))
