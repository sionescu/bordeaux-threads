;;;; -*- indent-tabs-mode: nil -*-

(in-package :bordeaux-threads-2)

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
  (or (miser-thread:thread-name thread) "Anonymous thread"))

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

(deftype native-recursive-lock ()
  'miser-thread:recursive-lock)

(defun %make-recursive-lock (name)
  (miser-thread:make-recursive-lock :name name))

(defun %acquire-recursive-lock (lock waitp timeout)
  (check-type lock miser-thread:recursive-lock)
  (miser-thread:grab-recursive-lock lock :waitp waitp :timeout timeout))

(defun %release-recursive-lock (lock)
  (check-type lock miser-thread:recursive-lock)
  (miser-thread:release-recursive-lock lock))

(defun %call-with-recursive-lock (function lock timeout)
  (check-type lock miser-thread:recursive-lock)
  (check-type timeout (or null (real 0)))
  (miser-thread:with-recursive-lock (lock :timeout timeout)
    (funcall function)))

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

(deftype condition-variable ()
  'miser-thread:waitqueue)

(defun %make-condition-variable (name)
  (miser-thread:make-waitqueue :name name))

(defun %condition-wait (cv lock timeout)
  (check-type cv condition-variable)
  (check-type lock miser-thread:mutex)
  (unless (miser-thread:holding-mutex-p lock)
    (bt-error "The lock ~S is not held by the current thread." lock))
  (miser-thread:condition-wait cv lock :timeout timeout :reacquire-on-timeout t))

(defun %condition-notify (cv)
  (check-type cv condition-variable)
  (miser-thread:condition-notify cv))

(defun %condition-broadcast (cv)
  (check-type cv condition-variable)
  (miser-thread:condition-broadcast cv))


;;;
;;; Timeouts
;;;

(defmacro with-timeout ((timeout) &body body)
  `(miser-thread:with-timeout ,timeout
     ,@body))
