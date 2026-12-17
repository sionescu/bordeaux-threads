;;;; -*- Mode: LISP; Syntax: ANSI-Common-lisp; Base: 10; Package: BORDEAUX-THREADS-2 -*-
;;;; The above modeline is required for Genera. Do not change.

(in-package :bordeaux-threads-2)

(defmacro atomic-cas (place old new)
  (declare (ignorable place old new))
  #+allegro `(excl:atomic-conditional-setf ,place ,new ,old)
  #+ccl `(ccl::conditional-store ,place ,old ,new)
  #+clasp `(mp:cas ,place ,old ,new)
  #+cmu (with-gensyms (tmp-old tmp-new)
          `(let ((,tmp-old ,old)
                 (,tmp-new ,new))
             (mp:without-scheduling ()
               (if (eql ,tmp-old ,place)
                   (progn
                     (setf ,place ,tmp-new)
                     t)
                   nil))))
  #+ecl (with-gensyms (tmp)
          `(let ((,tmp ,old))
             (eql ,tmp (mp:compare-and-swap ,place ,tmp ,new))))
  #+genera `(sys:store-conditional (scl:locf ,place) ,old ,new)
  #+lispworks `(system:compare-and-swap ,place ,old ,new)
  #+miser (with-gensyms (tmp-old tmp-new cur)
            `(let ((,tmp-old ,old)
                   (,tmp-new ,new))
               (cond ((and (typep ,tmp-old 'fixnum) (typep ,tmp-new 'fixnum))
                      (eq ,tmp-old
                          (miser-thread:compare-and-swap ,place ,tmp-old ,tmp-new)))
                     (t
                      ;; Miser's CAS compares by EQ. For equal but distinct
                      ;; bignums, retry with the exact object read from PLACE.
                      (loop
                        (let ((,cur ,place))
                          (unless (= ,cur ,tmp-old)
                            (return nil))
                          (when (eq (miser-thread:compare-and-swap ,place ,cur ,tmp-new)
                                    ,cur)
                            (return t))))))))
  #+sbcl (with-gensyms (tmp)
           `(let ((,tmp ,old))
              (eql ,tmp (sb-ext:compare-and-swap ,place ,old ,new))))
  #-(or allegro ccl clasp cmu ecl genera lispworks miser sbcl)
  (signal-not-implemented 'atomic-cas))

#+miser
(defmacro %atomic-add (place delta)
  ;; Miser's native atomic arithmetic wraps at fixnum width. Retry the
  ;; unsigned 64-bit update if another thread changes PLACE before the swap.
  (with-gensyms (amount old sum new)
    `(let ((,amount ,delta))
       (loop
         (let* ((,old ,place)
                (,sum (+ ,old ,amount))
                (,new (if (and (typep ,sum 'fixnum) (>= ,sum 0))
                          ,sum
                          (logand ,sum #xFFFFFFFFFFFFFFFF))))
           (when (eq (miser-thread:compare-and-swap ,place ,old ,new) ,old)
             (return ,new)))))))

(defmacro atomic-decf (place &optional (delta 1))
  (declare (ignorable place delta))
  #+allegro `(excl:decf-atomic ,place ,delta)
  #+ccl `(ccl::atomic-incf-decf ,place (- ,delta))
  #+clasp `(mp:atomic-decf ,place ,delta)
  #+cmu `(mp:atomic-decf ,place ,delta)
  #+ecl `(- (mp:atomic-decf ,place ,delta) ,delta)
  #+genera `(process:atomic-decf ,place ,delta)
  #+lispworks `(system:atomic-decf ,place ,delta)
  #+miser `(%atomic-add ,place (- ,delta))
  #+sbcl `(- (sb-ext:atomic-decf ,place ,delta) ,delta)
  #-(or allegro ccl clasp cmu ecl genera lispworks miser sbcl)
  (signal-not-implemented 'atomic-decf))

(defmacro atomic-incf (place &optional (delta 1))
  (declare (ignorable place delta))
  #+allegro `(excl:incf-atomic ,place ,delta)
  #+ccl `(ccl::atomic-incf-decf ,place ,delta)
  #+clasp `(mp:atomic-incf ,place ,delta)
  #+cmu `(mp:atomic-incf ,place ,delta)
  #+ecl `(+ (mp:atomic-incf ,place ,delta) ,delta)
  #+genera `(process:atomic-incf ,place ,delta)
  #+lispworks `(system:atomic-incf ,place ,delta)
  #+miser `(%atomic-add ,place ,delta)
  #+sbcl `(+ (sb-ext:atomic-incf ,place ,delta) ,delta)
  #-(or allegro ccl clasp cmu ecl genera lispworks miser sbcl)
  (signal-not-implemented 'atomic-incf))

(deftype %atomic-integer-value ()
  #+32-bit '(unsigned-byte 32)
  #+64-bit '(unsigned-byte 64))

(defstruct (atomic-integer
             (:constructor %make-atomic-integer ())
             #+ecl (:atomic-accessors t))
  "Wrapper for an UNSIGNED-BYTE that allows atomic
increment, decrement and swap.
The counter is a machine word: 32/64 bits depending on CPU."

  #+(or allegro ccl clasp ecl genera lispworks miser)
  (cell (make-array 1 :element-type t))
  #+(or amilisp clisp cmu sbcl)
  (cell 0 :type %atomic-integer-value)
  #+(or amilisp clisp)
  (%lock (%make-lock nil) :type native-lock))

(defmethod print-object ((aint atomic-integer) stream)
  (print-unreadable-object (aint stream :type t :identity t)
    (format stream "~S" (atomic-integer-value aint))))

#-(or allegro ccl clasp cmu amilisp clisp ecl genera lispworks miser sbcl)
(mark-not-implemented 'make-atomic-integer)
(defun make-atomic-integer (&key (value 0))
  "Create an `ATOMIC-INTEGER` with initial value `VALUE`"
  (check-type value %atomic-integer-value)
  #+(or allegro ccl clasp amilisp clisp cmu ecl genera lispworks miser sbcl)
  (let ((aint (%make-atomic-integer)))
    (setf (atomic-integer-value aint) value)
    aint)
  #-(or allegro ccl clasp amilisp clisp cmu ecl genera lispworks miser sbcl)
  (signal-not-implemented 'make-atomic-integer))

(defun atomic-integer-compare-and-swap (atomic-integer old new)
  "If the current value of `ATOMIC-INTEGER` is equal to `OLD`, replace
it with `NEW`.

Returns T if the replacement was successful, otherwise NIL."
  (declare (type atomic-integer atomic-integer)
           (type %atomic-integer-value old new)
           (optimize (safety 0) (speed 3)))
  #-(or amilisp clisp)
  (atomic-cas #-(or cmu sbcl) (svref (atomic-integer-cell atomic-integer) 0)
              #+(or cmu sbcl) (atomic-integer-cell atomic-integer)
              old new)
  #+(or amilisp clisp)
  (%with-lock ((atomic-integer-%lock atomic-integer) nil)
    (cond
      ((= old (slot-value atomic-integer 'cell))
       (setf (slot-value atomic-integer 'cell) new)
       t)
      (t nil))))

(defun atomic-integer-decf (atomic-integer &optional (delta 1))
  "Decrements the value of `ATOMIC-INTEGER` by `DELTA`.

Returns the new value of `ATOMIC-INTEGER`."
  (declare (type atomic-integer atomic-integer)
           (type %atomic-integer-value delta)
           (optimize (safety 0) (speed 3)))
  #-(or amilisp clisp)
  (atomic-decf #-(or cmu sbcl) (svref (atomic-integer-cell atomic-integer) 0)
               #+(or cmu sbcl) (atomic-integer-cell atomic-integer)
               delta)
  #+(or amilisp clisp)
  (%with-lock ((atomic-integer-%lock atomic-integer) nil)
    (decf (atomic-integer-cell atomic-integer) delta)))

(defun atomic-integer-incf (atomic-integer &optional (delta 1))
  "Increments the value of `ATOMIC-INTEGER` by `DELTA`.

Returns the new value of `ATOMIC-INTEGER`."
  (declare (type atomic-integer atomic-integer)
           (type %atomic-integer-value delta)
           (optimize (safety 0) (speed 3)))
  #-(or amilisp clisp)
  (atomic-incf #-(or cmu sbcl) (svref (atomic-integer-cell atomic-integer) 0)
               #+(or cmu sbcl) (atomic-integer-cell atomic-integer)
               delta)
  #+(or amilisp clisp)
  (%with-lock ((atomic-integer-%lock atomic-integer) nil)
    (incf (atomic-integer-cell atomic-integer) delta)))

(defun atomic-integer-value (atomic-integer)
  "Returns the current value of `ATOMIC-INTEGER`."
  (declare (type atomic-integer atomic-integer)
           (optimize (safety 0) (speed 3)))
  #-(or amilisp clisp)
  (progn
    #-(or cmu sbcl) (svref (atomic-integer-cell atomic-integer) 0)
    #+(or cmu sbcl) (atomic-integer-cell atomic-integer))
  #+(or amilisp clisp)
  (%with-lock ((atomic-integer-%lock atomic-integer) nil)
    (atomic-integer-cell atomic-integer)))

(defun (setf atomic-integer-value) (newval atomic-integer)
  (declare (type atomic-integer atomic-integer)
           (type %atomic-integer-value newval)
           (optimize (safety 0) (speed 3)))
  #-(or amilisp clisp)
  (setf #-(or cmu sbcl) (svref (atomic-integer-cell atomic-integer) 0)
        #+(or cmu sbcl) (atomic-integer-cell atomic-integer)
        newval)
  #+(or amilisp clisp)
  (%with-lock ((atomic-integer-%lock atomic-integer) nil)
    (setf (atomic-integer-cell atomic-integer) newval)))
