;;;; -*- indent-tabs-mode: nil -*-

#|
Copyright 2006, 2007 Greg Pfeil
Copyright 2026 Miser contributors

Distributed under the MIT license (see LICENSE file)
|#

(in-package #:bordeaux-threads)

;; Load MISER-THREAD at compile and load time so standalone compiled bundles
;; work even without evaluating bordeaux-threads.asd.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require "miser-thread"))

;;; Thread Creation

(deftype thread ()
  'miser-thread:thread)

(defun %make-thread (function name)
  (miser-thread:make-thread function :name name))

(defun current-thread ()
  miser-thread:*current-thread*)

(defun threadp (object)
  (miser-thread:threadp object))

(defun thread-name (thread)
  (miser-thread:thread-name thread))

;;; Resource contention: locks and recursive locks

(deftype lock () 'miser-thread:mutex)

(defun lock-p (object)
  (miser-thread:mutexp object))

(defun make-lock (&optional name)
  (miser-thread:make-mutex :name (or name "Anonymous lock")))

(defun acquire-lock (lock &optional (wait-p t))
  (miser-thread:grab-mutex lock :waitp wait-p))

(defun release-lock (lock)
  (miser-thread:release-mutex lock :if-not-owner ':error))

(defmacro with-lock-held ((place) &body body)
  `(miser-thread:with-mutex (,place) ,@body))

(defstruct (recursive-lock
            (:constructor %make-recursive-lock (mutex))
            (:predicate recursive-lock-p)
            (:copier nil))
  (mutex nil :read-only t)
  (depth 0 :type fixnum))

(defun make-recursive-lock (&optional name)
  (%make-recursive-lock
   (miser-thread:make-mutex :name (or name "Anonymous recursive lock"))))

(defun %grab-recursive-lock (lock wait-p timeout)
  (let ((mutex (recursive-lock-mutex lock)))
    (cond ((miser-thread:holding-mutex-p mutex)
           (incf (recursive-lock-depth lock))
           t)
          ((miser-thread:grab-mutex mutex :waitp wait-p :timeout timeout)
           (setf (recursive-lock-depth lock) 1)
           t)
          (t nil))))

(defun acquire-recursive-lock (lock &optional (wait-p t))
  (check-type lock recursive-lock)
  (miser-thread:without-interrupts
    (miser-thread:allow-with-interrupts
      (%grab-recursive-lock lock wait-p nil))))

(defun release-recursive-lock (lock)
  (check-type lock recursive-lock)
  (let ((mutex (recursive-lock-mutex lock)))
    (miser-thread:without-interrupts
      (unless (miser-thread:holding-mutex-p mutex)
        (miser-thread:release-mutex mutex :if-not-owner ':error))
      (when (zerop (decf (recursive-lock-depth lock)))
        (miser-thread:release-mutex mutex :if-not-owner ':error))))
  (values))

(defun %call-with-recursive-lock-held (function lock timeout)
  (check-type lock recursive-lock)
  (check-type timeout (or null (real 0)))
  (let ((taken nil))
    (miser-thread:without-interrupts
      (unwind-protect
           (when (setq taken (miser-thread:allow-with-interrupts
                               (%grab-recursive-lock lock t timeout)))
             (miser-thread:with-local-interrupts (funcall function)))
        (when taken
          (release-recursive-lock lock))))))

(defmacro with-recursive-lock-held ((place &key timeout) &body body)
  `(%call-with-recursive-lock-held (lambda () ,@body) ,place ,timeout))

;;; Resource contention: condition variables

(defun make-condition-variable (&key name)
  (miser-thread:make-waitqueue :name (or name "Anonymous condition variable")))

(defun condition-wait (condition-variable lock &key timeout)
  (let ((success (miser-thread:condition-wait condition-variable lock :timeout timeout)))
    (unless success
      (miser-thread:without-interrupts
        (miser-thread:grab-mutex lock :waitp t)))
    success))

(defun condition-notify (condition-variable)
  (miser-thread:condition-notify condition-variable))

(defun thread-yield ()
  (miser-thread:thread-yield))

;;; Timeouts

(deftype timeout ()
  'miser-thread:timeout)

(defmacro with-timeout ((timeout) &body body)
  `(miser-thread:with-timeout ,timeout
     ,@body))

;;; Semaphores

(deftype semaphore ()
  'miser-thread:semaphore)

;; Miser limits semaphore counts to MOST-POSITIVE-FIXNUM.
(defun make-semaphore (&key name (count 0))
  (miser-thread:make-semaphore :name name :count count))

(defun signal-semaphore (semaphore &key (count 1))
  (miser-thread:signal-semaphore semaphore count))

(defun wait-on-semaphore (semaphore &key timeout)
  (cond ((and timeout (zerop timeout))
         (and (miser-thread:try-semaphore semaphore) t))
        (t (and (miser-thread:wait-on-semaphore semaphore :timeout timeout) t))))

;;; Introspection/debugging

(defun all-threads ()
  (miser-thread:list-all-threads))

(defun interrupt-thread (thread function &rest args)
  (flet ((apply-function ()
           (cond (args (named-lambda %interrupt-thread-wrapper ()
                         (apply function args)))
                 (t function))))
    (declare (dynamic-extent #'apply-function))
    (miser-thread:interrupt-thread thread (apply-function))))

(defun destroy-thread (thread)
  (signal-error-if-current-thread thread)
  (miser-thread:terminate-thread thread))

(defun thread-alive-p (thread)
  (miser-thread:thread-alive-p thread))

(defun join-thread (thread)
  (miser-thread:join-thread thread))

(mark-supported)
