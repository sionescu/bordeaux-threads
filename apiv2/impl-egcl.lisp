;;;; -*- indent-tabs-mode: nil -*-

;;;; EGCL backend for bordeaux-threads API v2.

(in-package :bordeaux-threads-2)

;;;
;;; Threads
;;;

(deftype native-thread ()
  'egcl-thread:thread)

(defun %make-thread (function name)
  (egcl-thread:make-thread function :name name))

(defun %current-thread ()
  (egcl-thread:current-thread))

(defun %thread-name (thread)
  (egcl-thread:thread-name thread))

(defun %join-thread (thread)
  (egcl-thread:join-thread thread :default nil))

(defun %thread-yield ()
  (egcl-thread:thread-yield))

;;;
;;; Introspection/debugging
;;;

(defun %all-threads ()
  (egcl-thread:all-threads))

(defun %interrupt-thread (thread function)
  (egcl-thread:interrupt-thread thread function))

(defun %destroy-thread (thread)
  (egcl-thread:terminate-thread thread))

(defun %thread-alive-p (thread)
  (egcl-thread:thread-alive-p thread))


;;;
;;; Non-recursive locks
;;;

(deftype native-lock ()
  'egcl-thread:mutex)

(defun %make-lock (name)
  (egcl-thread:make-mutex :name name))

(defun %acquire-lock (lock waitp timeout)
  (egcl-thread:grab-mutex lock :waitp waitp :timeout timeout))

(defun %release-lock (lock)
  (egcl-thread:release-mutex lock))

(defmacro %with-lock ((place timeout) &body body)
  `(egcl-thread:with-mutex (,place :timeout ,timeout) ,@body))


;;;
;;; Recursive locks
;;;

(deftype native-recursive-lock ()
  'egcl-thread:mutex)

(defun %make-recursive-lock (name)
  (egcl-thread:make-mutex :name name :recursive t))

(defun %acquire-recursive-lock (lock waitp timeout)
  (egcl-thread:grab-mutex lock :waitp waitp :timeout timeout))

(defun %release-recursive-lock (lock)
  (egcl-thread:release-mutex lock))

(defmacro %with-recursive-lock ((place timeout) &body body)
  `(egcl-thread:with-mutex (,place :timeout ,timeout) ,@body))


;;;
;;; Condition variables
;;;

(deftype condition-variable ()
  'egcl-thread:condition-variable)

(defun %make-condition-variable (name)
  (egcl-thread:make-condition-variable :name name))

(defun %condition-wait (cv lock timeout)
  ;; The lock is held again on return, also after a timeout.
  (egcl-thread:condition-wait cv lock :timeout timeout))

(defun %condition-notify (cv)
  (egcl-thread:condition-notify cv))

(defun %condition-broadcast (cv)
  (egcl-thread:condition-broadcast cv))
