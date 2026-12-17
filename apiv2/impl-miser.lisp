;;;; -*- indent-tabs-mode: nil -*-

(in-package :bordeaux-threads-2)

;; Load MISER-THREAD at compile and load time so standalone compiled bundles
;; work even without evaluating bordeaux-threads.asd.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require "miser-thread"))

;;;
;;; Threads
;;;

(deftype native-thread ()
  'miser-thread:thread)

(defun %make-thread (function name)
  (miser-thread:make-thread function :name name))

(defun %current-thread ()
  miser-thread:*current-thread*)

(defun %thread-name (thread)
  (let ((name (miser-thread:thread-name thread)))
    (cond ((stringp name) name)
          (name (princ-to-string name))
          (t "Anonymous thread"))))

(defun %join-thread (thread)
  (miser-thread:join-thread thread :default nil))

(defun %thread-yield ()
  (miser-thread:thread-yield))

;;;
;;; Introspection/debugging
;;;

(defun %all-threads ()
  (miser-thread:list-all-threads))

(defun %interrupt-thread (thread function)
  (miser-thread:interrupt-thread thread function))

(defun %destroy-thread (thread)
  (handler-case (miser-thread:terminate-thread thread)
    (miser-thread:interrupt-thread-error ()
      (bt-error "Cannot destroy thread because it already exited: ~S."
                thread))))

(defun %thread-alive-p (thread)
  (miser-thread:thread-alive-p thread))


;;;
;;; Non-recursive locks
;;;

(deftype native-lock ()
  'miser-thread:mutex)

(defun %make-lock (name)
  (miser-thread:make-mutex :name name))

(defun %acquire-lock (lock waitp timeout)
  (check-type lock miser-thread:mutex)
  (miser-thread:without-interrupts
    (miser-thread:allow-with-interrupts
      (miser-thread:grab-mutex lock :waitp waitp :timeout timeout))))

(defun %release-lock (lock)
  (check-type lock miser-thread:mutex)
  (miser-thread:without-interrupts
    (miser-thread:release-mutex lock :if-not-owner ':error)))

(defun %call-with-lock (function lock timeout)
  (check-type lock miser-thread:mutex)
  (check-type timeout (or null (real 0)))
  (miser-thread:with-mutex (lock :timeout timeout)
    (funcall function)))

(defmacro %with-lock ((place timeout) &body body)
  `(%call-with-lock (lambda () ,@body) ,place ,timeout))

;;;
;;; Recursive locks
;;;

(defstruct (%recursive-lock
            (:constructor %make-recursive-lock-internal (mutex))
            (:copier nil))
  (mutex nil :read-only t)
  (depth 0 :type fixnum))

(deftype native-recursive-lock ()
  '%recursive-lock)

(defun %make-recursive-lock (name)
  (%make-recursive-lock-internal (miser-thread:make-mutex :name name)))

(defun %grab-recursive-lock (lock waitp timeout)
  (let ((mutex (%recursive-lock-mutex lock)))
    (cond ((miser-thread:holding-mutex-p mutex)
           (incf (%recursive-lock-depth lock))
           t)
          ((miser-thread:grab-mutex mutex :waitp waitp :timeout timeout)
           (setf (%recursive-lock-depth lock) 1)
           t)
          (t nil))))

(defun %acquire-recursive-lock (lock waitp timeout)
  (check-type lock %recursive-lock)
  (miser-thread:without-interrupts
    (miser-thread:allow-with-interrupts
      (%grab-recursive-lock lock waitp timeout))))

(defun %release-recursive-lock (lock)
  (check-type lock %recursive-lock)
  (let ((mutex (%recursive-lock-mutex lock)))
    (miser-thread:without-interrupts
      (unless (miser-thread:holding-mutex-p mutex)
        (miser-thread:release-mutex mutex :if-not-owner ':error))
      (when (zerop (decf (%recursive-lock-depth lock)))
        (miser-thread:release-mutex mutex :if-not-owner ':error)))))

(defun %call-with-recursive-lock (function lock timeout)
  (check-type lock %recursive-lock)
  (check-type timeout (or null (real 0)))
  (let ((taken nil))
    (miser-thread:without-interrupts
      (unwind-protect
           (when (setq taken (miser-thread:allow-with-interrupts
                               (%grab-recursive-lock lock t timeout)))
             (miser-thread:with-local-interrupts (funcall function)))
        (when taken
          (%release-recursive-lock lock))))))

(defmacro %with-recursive-lock ((place timeout) &body body)
  `(%call-with-recursive-lock (lambda () ,@body) ,place ,timeout))


;;;
;;; Semaphores
;;;

(deftype semaphore ()
  'miser-thread:semaphore)

;; Miser limits semaphore counts to MOST-POSITIVE-FIXNUM.
(defun %make-semaphore (name count)
  (miser-thread:make-semaphore :name name :count count))

(defun %signal-semaphore (semaphore count)
  (miser-thread:signal-semaphore semaphore count))

(defun %wait-on-semaphore (semaphore timeout)
  (check-type timeout (or null (real 0)))
  (cond ((and timeout (zerop timeout))
         (and (miser-thread:try-semaphore semaphore) t))
        (t (and (miser-thread:wait-on-semaphore semaphore :timeout timeout) t))))


;;;
;;; Condition variables
;;;

(defstruct (condition-variable
            (:constructor %make-condition-variable (name))
            (:predicate nil)
            (:copier nil))
  name
  (lock (miser-thread:make-mutex) :read-only t)
  (waiters nil))

;; Miser's native condition-notify broadcasts. Give each waiter its own
;; semaphore and keep it on the list until it consumes the notification.
(defstruct (condition-waiter (:copier nil))
  (semaphore (miser-thread:make-semaphore) :read-only t)
  (notified-p nil))

(defun %notify-waiters (waiters &key all)
  (dolist (waiter waiters)
    (unless (condition-waiter-notified-p waiter)
      (setf (condition-waiter-notified-p waiter) t)
      (miser-thread:signal-semaphore (condition-waiter-semaphore waiter))
      (unless all (return)))))

(defun %condition-wait (cv lock timeout)
  (check-type cv condition-variable)
  (check-type lock miser-thread:mutex)
  (unless (miser-thread:holding-mutex-p lock)
    (bt-error "The lock ~S is not held by the current thread." lock))
  (let ((waiter (make-condition-waiter))
        (notified nil))
    (miser-thread:without-interrupts
      (miser-thread:with-mutex ((condition-variable-lock cv))
        (push waiter (condition-variable-waiters cv))
        (miser-thread:release-mutex lock :if-not-owner ':error))
      (unwind-protect
           (setf notified
                 (miser-thread:with-local-interrupts
                   (%wait-on-semaphore (condition-waiter-semaphore waiter) timeout)))
        (miser-thread:with-mutex ((condition-variable-lock cv))
          (let ((waiters (condition-variable-waiters cv)))
            ;; Pass a cancelled notification only to an older waiter, never
            ;; to one that arrived after the notification.
            (when (and (not notified) (condition-waiter-notified-p waiter))
              (%notify-waiters (cdr (member waiter waiters))))
            (setf (condition-variable-waiters cv) (delete waiter waiters :count 1))))
        (miser-thread:grab-mutex lock)))))

(defun %condition-notify (cv)
  (check-type cv condition-variable)
  (miser-thread:without-interrupts
    (miser-thread:with-mutex ((condition-variable-lock cv))
      (%notify-waiters (condition-variable-waiters cv)))))

(defun %condition-broadcast (cv)
  (check-type cv condition-variable)
  (miser-thread:without-interrupts
    (miser-thread:with-mutex ((condition-variable-lock cv))
      (%notify-waiters (shiftf (condition-variable-waiters cv) nil) :all t))))


;;;
;;; Timeouts
;;;

(defmacro with-timeout ((timeout) &body body)
  `(miser-thread:with-timeout ,timeout
     ,@body))
