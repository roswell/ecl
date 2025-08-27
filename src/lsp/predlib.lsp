;;;; -*- Mode: Lisp; Syntax: Common-Lisp; indent-tabs-mode: nil; Package: SYSTEM -*-
;;;; vim: set filetype=lisp tabstop=8 shiftwidth=2 expandtab:

;;;;
;;;;  Copyright (c) 1984, Taiichi Yuasa and Masami Hagiya.
;;;;  Copyright (c) 1990, Giuseppe Attardi.
;;;;  Copyright (c) 2001, Juan Jose Garcia Ripoll.
;;;;
;;;;    See file 'LICENSE' for the copyright details.

;;;; Predicate routines.

(in-package "SYSTEM")

(defun constantly-t (&rest foo)
  (declare (ignore foo))
  t)

(defun constantly-nil (&rest foo)
  (declare (ignore foo))
  nil)

(defun constantly (n)
  "Args: (n)
Builds a new function which accepts any number of arguments but always outputs N."
  (case n
    ((nil) #'constantly-nil)
    ((t) #'constantly-t)
    (t #'(lambda (&rest x) (declare (ignore x)) n))))

(defparameter *subtypep-cache* (si:make-vector t 256 nil nil nil 0))

(defparameter *upgraded-array-element-type-cache* (si:make-vector t 128 nil nil nil 0))

(defun subtypep-clear-cache ()
  (ext:fill-array-with-elt *subtypep-cache* nil 0 nil)
  (ext:fill-array-with-elt *upgraded-array-element-type-cache* nil 0 nil))

;;; FIXME implement file-local global compiler environment for BCMP compiler and
;;; unify compiler environment functions with CCMP.
(defun proclaim-class (name class &optional env)
  "Add a class definition to the global compiler environment."
  (declare (ignore env))
  ;; Default implementation for the bytecodes compiler which doesn't have a
  ;; separate file-local compiler environment.
  (si:create-type-name name)
  (or (find-class name nil)
      (setf (find-class name) class)))

(defun create-type-name (name)
  (when (member name *alien-declarations*)
    (error "Symbol ~s is a declaration specifier and cannot be used to name a new type" name)))

(defun do-deftype (name form function)
  (unless (symbolp name)
    (error-type-specifier name))
  (create-type-name name)
  (put-sysprop name 'DEFTYPE-FORM form)
  (put-sysprop name 'DEFTYPE-DEFINITION
               (if (functionp function) function (constantly function)))
  (subtypep-clear-cache)
  name)

;;; DEFTYPE macro.
(defmacro deftype (name lambda-list &rest body &environment env)
  "Syntax: (deftype name macro-lambda-list {decl | doc}* {form}*)
Defines a new type-specifier abbreviation in terms of an 'expansion'
function

        (lambda (whole) {DECL}* {FORM}*)

where WHOLE is identical to MACRO-LAMBDA-LIST except that all optional
parameters with no default value specified in LAMBDA-LIST defaults to
the symbol '*', but not to NIL. When the type system of ECL encounters
a type specifier (NAME arg1 ... argn), it calls the expansion function
with the argument (ARG1 ... ARGn), and uses the returned value instead
of the original type specifier.  When the symbol NAME is used as a
type specifier, the expansion function is called with no argument.
The doc-string DOC, if supplied, is saved as a TYPE doc and can be
retrieved by (documentation 'NAME 'type)."
  (labels ((set-default (list*)
             "Sets default value for optional arguments to *. Doesn't
              modify arguments which happen to be in lambda-list
              keywords."
             (if (consp list*)
                 (let ((variable (car list*)))
                   (cons
                    (if (and (symbolp variable)
                             (not (member variable lambda-list-keywords)))
                        `(,variable '*)
                        variable)
                    (set-default (cdr list*))))
                 list*))
           (verify-tree (elt)
             "Vefrifies if ELT is the list containing optional arg."
             (and (consp elt)
                  (member (car elt)
                          '(&key &optional))))
           (maptree (function tree test)
             "Applies FUNCTION to branches for which TEST resolves to
              true. MAPTREE doesn't traverse this branch further. It
              is correct in this context, because we can't create
              nested lambda-list after both &key and &optional, since
              it would be considered as default value or an error."
             (cond ((funcall test tree)
                    (funcall function tree))
                   ((consp tree)
                    (cons
                     (maptree function (car tree) test)
                     (maptree function (cdr tree) test)))
                   (T tree))))
    (setf lambda-list
          (maptree #'set-default lambda-list #'verify-tree)))
  (multiple-value-bind (function ppn documentation)
      (expand-defmacro name lambda-list body 'deftype)
    (declare (ignore ppn))
    (when (and (null lambda-list)
               (consp body)
               (null (rest body)))
      (let ((form (first body)))
        (when (constantp form env)
          (setf function (ext:maybe-quote (ext:constant-form-value form env))))))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       ,@(si::expand-set-documentation name 'type documentation)
       (do-deftype ',name '(DEFTYPE ,name ,lambda-list ,@body)
                   ,function))))

;;; Some DEFTYPE definitions.
(deftype boolean ()
  "A BOOLEAN is an object which is either NIL or T."
  '(member nil t))

(deftype index ()
  '(INTEGER 0 #.array-dimension-limit))

(deftype radix ()
  "A RADIX is an integer between 2 and 36, that is supported integer base."
  '(INTEGER 2 36))

(deftype fixnum ()
  "A FIXNUM is an integer between MOST-NEGATIVE-FIXNUM and
MOST-POSITIVE-FIXNUM inclusive.  Other integers are bignums."
  '(INTEGER #.most-negative-fixnum #.most-positive-fixnum))

(deftype bignum ()
  '(OR (INTEGER * (#.most-negative-fixnum)) (INTEGER (#.most-positive-fixnum) *)))

(deftype ext:byte8 () '(INTEGER 0 255))
(deftype ext:integer8 () '(INTEGER -128 127))
(deftype ext:byte16 () '(INTEGER 0 #xFFFF))
(deftype ext:integer16 () '(INTEGER #x-8000 #x7FFF))
(deftype ext:byte32 () '(INTEGER 0 #xFFFFFFFF))
(deftype ext:integer32 () '(INTEGER #x-80000000 #x7FFFFFFF))
(deftype ext:byte64 () '(INTEGER 0 #xFFFFFFFFFFFFFFFF))
(deftype ext:integer64 () '(INTEGER #x-8000000000000000 #x7FFFFFFFFFFFFFFF))
(deftype ext:cl-fixnum () '(SIGNED-BYTE #.CL-FIXNUM-BITS))
(deftype ext:cl-index () '(UNSIGNED-BYTE #.CL-FIXNUM-BITS))

(deftype real (&optional (start '* start-p) (end '*))
  (if start-p
      (let (rat-start
            real-start
            rat-end
            real-end)
        (cond ((consp start)
               (setf start (first start)
                     rat-start (list (rational start))
                     real-start (list (float start))))
              ((numberp start)
               (setf rat-start (rational start)
                     real-start (float start)))
              (t
               (setf rat-start start
                     real-start start)))
        (cond ((consp end)
               (setf end (first end)
                     rat-end (list (rational end))
                     real-end (list (float end))))
              ((numberp end)
               (setf rat-end (rational end)
                     real-end (float end)))
              (t
               (setf rat-end end
                     real-end end)))
        `(OR (RATIONAL ,rat-start ,rat-end) (FLOAT ,real-start ,real-end)))
      '(OR RATIONAL FLOAT)))

#-short-float
(deftype short-float (&rest args)
  (if args
      `(single-float ,@args)
      'single-float))

(deftype bit ()
  "A BIT is either integer 0 or 1."
  '(INTEGER 0 1))

(deftype mod (n)
  `(INTEGER 0 ,(1- n)))

(deftype signed-byte (&optional s)
  "As a type specifier, (SIGNED-BYTE n) specifies those integers that can be
represented with N bits in 2's complement representation."
  (if (or (null s) (eq s '*))
      '(INTEGER * *)
      `(INTEGER ,(- (expt 2 (1- s))) ,(1- (expt 2 (1- s))))))

(deftype unsigned-byte (&optional s)
  "As a type specifier, (UNSIGNED-BYTE n) specifies non-negative integers that
can be represented with N bits."
  (if (or (null s) (eq s '*))
      '(INTEGER 0 *)
      `(INTEGER 0 ,(1- (expt 2 s)))))

(deftype null ()
  "The type to which only NIL belongs."
  '(MEMBER NIL))

(deftype sequence ()
  "A sequence is either a list or a vector."
  '(OR CONS NULL (ARRAY * (*))))

(deftype list ()
  "As a type specifier, LIST is used to specify the type consisting of NIL and
cons objects.  In our ordinary life with Lisp, however, a list is either NIL
or a cons whose cdr is a list, and is notated by its elements surrounded with
parentheses.
The backquote macro is sometimes useful to construct a complicated list
structure.  When evaluating `(...)
        ,form embeds the value of FORM,
        ,@form and ,.form embed all elements of the list value of FORM,
        and other things embed itself
into the structure at their position.  For example,
        `(a b ,c d e) expands to (list* 'a 'b c '(d e))
        `(a b ,@c d e) expands to (list* 'a 'b (append c '(d e)))
        `(a b ,.c d e) expands to (list* 'a 'b (nconc c '(d e)))"
  '(OR CONS NULL))

(deftype proper-list ()
  '(OR (CONS T PROPER-LIST) NULL))

(deftype property-list ()
  '(OR (CONS T (CONS T PROPERTY-LIST)) NULL))

(deftype atom ()
  "An ATOM is an object that is not a CONS."
  '(NOT CONS))
;(deftype null () '(MEMBER NIL))

(deftype vector (&optional (element-type '*) (size '*))
  "A vector is a one-dimensional array.  Strings and bit-vectors are kinds of
vectors.  Other vectors are called general vectors and are notated as
        #(elem ... elem)
Some vectors may be displaced to another array, may have a fill-pointer, or
may be adjustable.  Other vectors are called simple-vectors."
  `(array ,element-type (,size)))

(deftype extended-char ()
  "A character which is not of type BASE-CHAR."
  '(and character (not base-char)))

(deftype string (&optional size)
  "A string is a vector of characters.  A string is notated by surrounding the
characters with double quotes.  Some strings may be displaced to another
string, may have a fill-pointer, or may be adjustable.  Other strings are
called simple-strings."
  #-unicode
  (if (eq size '*)
      '(array character (*))
      `(array character (,size)))
  #+unicode
  (if (eq size '*)
      '(or (array base-char (*)) (array character (*)))
      `(or (array base-char (,size))
           (array character (,size)))))

(deftype base-string (&optional (size '*))
  "A string which is made of BASE-CHAR."
  (if (eq size '*) '(array base-char (*)) `(array base-char (,size))))

(deftype extended-string (&optional (size '*))
  "A string which is nt a base string"
  #-unicode
  NIL
  #+unicode
  (if (eq size '*) '(array character (*)) `(array character (,size))))

(deftype bit-vector (&optional (size '*))
  "A bit-vector is a vector of bits.  A bit-vector is notated by '#*' followed
by its elements (0 or 1).  Bit-vectors may be displaced to another array, may
have a fill-pointer, or may be adjustable.  Other bit-vectors are called
simple-bit-vectors.  Only simple-bit-vectors can be input in the above format
using '#*'."
  (if (eq size '*) '(array bit (*)) `(array bit (,size))))

(deftype simple-vector (&optional (size '*))
  "A simple-vector is a vector that is not displaced to another array, has no
fill-pointer, and is not adjustable."
  (if (eq size '*) '(simple-array t (*)) `(simple-array t (,size))))

(deftype simple-string (&optional size)
  "A simple-string is a string that is not displaced to another array, has no
fill-pointer, and is not adjustable."
  #-unicode
  (if size
    `(simple-array character (,size))
    '(simple-array character (*)))
  #+unicode
  (if size
      `(or (simple-array base-char (,size))
           (simple-array character (,size)))
      '(or (simple-array base-char (*)) (simple-array character (*)))))

(deftype simple-base-string (&optional size)
  "A base-string which cannot be adjusted nor displaced."
  (if size `(simple-array base-char (,size)) '(simple-array base-char (*))))

(deftype simple-bit-vector (&optional size)
  "A bit-vector that is not displaced to another array, has no fill-pointer,
and is not adjustable."
  (if size `(simple-array bit (,size)) '(simple-array bit (*))))

(deftype array-index ()
  '(integer 0 #.(1- array-dimension-limit)))

(deftype ext:virtual-stream ()
  '(or string-stream
    #+clos-streams gray:fundamental-stream))

;;; ----------------------------------------------------------------------------
;;; TYPEP
;;; ----------------------------------------------------------------------------

(defun simple-array-p (x)
  (and (arrayp x)
       (not (adjustable-array-p x))
       (not (array-has-fill-pointer-p x))
       (not (array-displacement x))))

(defun complex-array-p (x)
  (and (arrayp x)
       (or (adjustable-array-p x)
           (array-has-fill-pointer-p x)
           (array-displacement x))))

(defun ratiop (x)
  #-ecl-min
  (ffi::c-inline (x) (t) :bool "ecl_t_of(#0) == t_ratio" :one-liner t)
  #+ecl-min
  (and (rationalp x) (not (integerp x))))

#+short-float
(defun short-float-p (x)
  #-ecl-min
  (ffi::c-inline (x) (t) :bool "ecl_t_of(#0) == t_shortfloat" :one-liner t)
  #+ecl-min
  (eq (type-of x) 'short-float))

#-short-float
(defun short-float-p (x)
  #-ecl-min
  (ffi::c-inline (x) (t) :bool "ecl_t_of(#0) == t_singlefloat" :one-liner t)
  #+ecl-min
  (eq (type-of x) 'single-float))

(defun single-float-p (x)
  #-ecl-min
  (ffi::c-inline (x) (t) :bool "ecl_t_of(#0) == t_singlefloat" :one-liner t)
  #+ecl-min
  (eq (type-of x) 'single-float))

(defun double-float-p (x)
  #-ecl-min
  (ffi::c-inline (x) (t) :bool "ecl_t_of(#0) == t_doublefloat" :one-liner t)
  #+ecl-min
  (eq (type-of x) 'double-float))

(defun long-float-p (x)
  #-ecl-min
  (ffi::c-inline (x) (t) :bool "ecl_t_of(#0) == t_longfloat" :one-liner t)
  #+ecl-min
  (eq (type-of x) 'long-float))

#+complex-float
(defun complex-single-float-p (x)
  #-ecl-min
  (ffi::c-inline (x) (t) :bool "ecl_t_of(#0) == t_csfloat" :one-liner t)
  #+ecl-min
  (equal (type-of x) '(complex single-float)))

#+complex-float
(defun complex-double-float-p (x)
  #-ecl-min
  (ffi::c-inline (x) (t) :bool "ecl_t_of(#0) == t_cdfloat" :one-liner t)
  #+ecl-min
  (equal (type-of x) '(complex double-float)))

#+complex-float
(defun complex-long-float-p (x)
  #-ecl-min
  (ffi::c-inline (x) (t) :bool "ecl_t_of(#0) == t_clfloat" :one-liner t)
  #+ecl-min
  (equal (type-of x) '(complex long-float)))


(eval-when (:execute :load-toplevel :compile-toplevel)
  (defconstant +known-typep-predicates+
    '((ARRAY . ARRAYP)
      (ATOM . ATOM)
      #-unicode
      (EXTENDED-CHAR . CONSTANTLY-NIL)
      (BASE-CHAR . BASE-CHAR-P)
      (BASE-STRING . BASE-STRING-P)
      (BIT-VECTOR . BIT-VECTOR-P)
      (CHARACTER . CHARACTERP)
      (COMPILED-FUNCTION . COMPILED-FUNCTION-P)
      (COMPLEX . COMPLEXP)
      #+complex-float(SI:COMPLEX-SINGLE-FLOAT . COMPLEX-SINGLE-FLOAT-P)
      #+complex-float(SI:COMPLEX-DOUBLE-FLOAT . COMPLEX-DOUBLE-FLOAT-P)
      #+complex-float(SI:COMPLEX-LONG-FLOAT . COMPLEX-LONG-FLOAT-P)
      (COMPLEX-ARRAY . COMPLEX-ARRAY-P)
      (CONS . CONSP)
      (DOUBLE-FLOAT . SI:DOUBLE-FLOAT-P)
      (FLOAT . FLOATP)
      (SI:FOREIGN-DATA . SI:FOREIGN-DATA-P)
      (FUNCTION . FUNCTIONP)
      (HASH-TABLE . HASH-TABLE-P)
      (INTEGER . INTEGERP)
      (FIXNUM . SI::FIXNUMP)
      (KEYWORD . KEYWORDP)
      (LIST . LISTP)
      (LOGICAL-PATHNAME . LOGICAL-PATHNAME-P)
      (LONG-FLOAT . SI:LONG-FLOAT-P)
      (NIL . CONSTANTLY-NIL)
      (NULL . NULL)
      (NUMBER . NUMBERP)
      (PACKAGE . PACKAGEP)
      (RATIO . SI:RATIOP)
      (RANDOM-STATE . RANDOM-STATE-P)
      (RATIONAL . RATIONALP)
      (PATHNAME . PATHNAMEP)
      (READTABLE . READTABLEP)
      (REAL . REALP)
      (SHORT-FLOAT . SI:SHORT-FLOAT-P)
      (SIMPLE-ARRAY . SIMPLE-ARRAY-P)
      (SIMPLE-STRING . SIMPLE-STRING-P)
      (SIMPLE-VECTOR . SIMPLE-VECTOR-P)
      (SINGLE-FLOAT . SI:SINGLE-FLOAT-P)
      (STREAM . STREAMP)
      (STRING . STRINGP)
      (STRUCTURE . SYS:STRUCTUREP)
      (SYMBOL . SYMBOLP)
      #+sse2 (EXT:SSE-PACK . EXT:SSE-PACK-P)
      #+sse2 (EXT:INT-SSE-PACK . EXT:SSE-PACK-P)
      #+sse2 (EXT:FLOAT-SSE-PACK . EXT:SSE-PACK-P)
      #+sse2 (EXT:DOUBLE-SSE-PACK . EXT:SSE-PACK-P)
      (T . CONSTANTLY-T)
      (VECTOR . VECTORP))))

(dolist (l +known-typep-predicates+)
  (put-sysprop (car l) 'TYPE-PREDICATE (cdr l)))

(defconstant +upgraded-array-element-types+
  '#.(append '(NIL BASE-CHAR #+unicode CHARACTER BIT EXT:BYTE8 EXT:INTEGER8)
             #+:uint16-t '(EXT:BYTE16 EXT:INTEGER16)
             #+:uint32-t '(EXT:BYTE32 EXT:INTEGER32)
             (when (< 32 cl-fixnum-bits 64)
               '(EXT::CL-INDEX FIXNUM))
             #+:uint64-t '(EXT:BYTE64 EXT:INTEGER64)
             (when (< 64 cl-fixnum-bits)
               '(EXT::CL-INDEX FIXNUM))
             '(SINGLE-FLOAT DOUBLE-FLOAT LONG-FLOAT)
             #+complex-float '(si:complex-single-float
                               si:complex-double-float
                               si:complex-long-float)
             '(t)))

(defun upgraded-array-element-type (element-type &optional env)
  (let* ((hash (logand 127 (si:hash-eql element-type)))
         (record (aref *upgraded-array-element-type-cache* hash)))
    (declare (type (integer 0 127) hash))
    (if (and record (eq (car record) element-type))
        (cdr record)
        (let ((answer (if (member element-type +upgraded-array-element-types+
                                  :test #'eq)
                          element-type
                          (dolist (v +upgraded-array-element-types+ 'T)
                            (when (subtypep element-type v env)
                              (return v))))))
          (setf (aref *upgraded-array-element-type-cache* hash)
                (cons element-type answer))
          answer))))

(defun upgraded-complex-part-type (real-type &optional env)
  (if (complex-float-feature env)
      (cond ((subtypep real-type 'null env)         nil)
            ((subtypep real-type 'rational env)     'rational)
            ((subtypep real-type 'single-float env) 'single-float)
            ((subtypep real-type 'double-float env) 'double-float)
            ((subtypep real-type 'long-float env)   'long-float)
            ((subtypep real-type 'float env)        'float)
            ((subtypep real-type 'real env)         'real)
            (t (error "~S is not a valid part type for a complex." real-type)))
      (cond ((subtypep real-type 'null env) nil)
            ((subtypep real-type 'real env) 'real)
            (t (error "~S is not a valid part type for a complex." real-type)))))

(defun in-interval-p (x interval)
  (declare (si::c-local))
  (let* (low high)
    (if (endp interval)
        (setq low '* high '*)
        (if (endp (cdr interval))
            (setq low (car interval) high '*)
            (setq low (car interval) high (second interval))))
    (cond ((eq low '*))
          ((consp low)
           (when (<= x (car low)) (return-from in-interval-p nil)))
          ((when (< x low) (return-from in-interval-p nil))))
    (cond ((eq high '*))
          ((consp high)
           (when (>= x (car high)) (return-from in-interval-p nil)))
          ((when (> x high) (return-from in-interval-p nil))))
    (return-from in-interval-p t)))

(defun error-type-specifier (type)
  (declare (si::c-local))
  (error "~S is not a valid type specifier." type))

(defun match-dimensions (array pat)
  (declare (si::c-local))
  (or (eq pat '*)
      (let ((rank (array-rank array)))
        (cond ((numberp pat) (= rank pat))
              ((listp pat)
               (dotimes (i rank (null pat))
                 (unless (and (consp pat)
                              (or (eq (car pat) '*)
                                  (eql (array-dimension array i) (car pat))))
                   (return nil))
                 (setq pat (cdr pat))))
              ((atom pat)
               (error "~S does not describe array dimensions." pat))))))

(defun typep (object type &optional env &aux tp i c)
  "Args: (object type)
Returns T if X belongs to TYPE; NIL otherwise."
  (when env
    (setf type (search-type-in-env type env)))
  (cond ((symbolp type)
         (let ((f (get-sysprop type 'TYPE-PREDICATE)))
           (if f
               (return-from typep (funcall f object))
               (setq tp type i nil))))
        ((consp type)
         (setq tp (car type) i (cdr type)))
        ((sys:instancep type)
         (return-from typep (si::subclassp (class-of object) type)))
        (t
         (error-type-specifier type)))
  (case tp
    ((EQL MEMBER) (and (member object i) t))
    (NOT (not (typep object (car i) env)))
    (OR (dolist (e i)
          (when (typep object e env) (return t))))
    (AND (dolist (e i t)
           (unless (typep object e env) (return nil))))
    (SATISFIES (funcall (car i) object))
    ((T *) t)
    ((NIL) nil)
    (BIGNUM (and (integerp object) (not (si::fixnump object))))
    (STANDARD-CHAR
     (and (characterp object) (standard-char-p object)))
    (INTEGER
     (and (integerp object) (in-interval-p object i)))
    (RATIO
     (and (ratiop object) (in-interval-p object i)))
    (RATIONAL
     (and (rationalp object) (in-interval-p object i)))
    (FLOAT
     (and (floatp object) (in-interval-p object i)))
    (REAL
     (and (or (rationalp object) (floatp object)) (in-interval-p object i)))
    (SHORT-FLOAT
     (and (si:short-float-p object) (in-interval-p object i)))
    (SINGLE-FLOAT
     (and (si:single-float-p object) (in-interval-p object i)))
    (DOUBLE-FLOAT
     (and (si:double-float-p object) (in-interval-p object i)))
    (LONG-FLOAT
     (and (si:long-float-p object) (in-interval-p object i)))
    (COMPLEX
     (and (complexp object)
          (or (null i)
              ;; type specifier may be i.e (complex integer) so we
              ;; should check both real and imag part (disregarding
              ;; the fact that both have the same upgraded type).
              (and (typep (realpart object) (car i) env)
                   (typep (imagpart object) (car i) env)))
           ))
    (SEQUENCE (or (listp object) (vectorp object)))
    (CONS (and (consp object)
               (or (endp i)
                   (let ((car-type (first i)))
                     (or (eq car-type '*) (typep (car object) car-type env))))
               (or (endp (cdr i))
                   (let ((cdr-type (second i)))
                     (or (eq cdr-type '*) (typep (cdr object) cdr-type env))))))
    (BASE-STRING
     (and (base-string-p object)
          (or (null i) (match-dimensions object i))))
    (STRING
     (and (stringp object)
          (or (null i) (match-dimensions object i))))
    (BIT-VECTOR
     (and (bit-vector-p object)
          (or (null i) (match-dimensions object i))))
    (SIMPLE-BASE-STRING
     (and (base-string-p object)
          (simple-string-p object)
          (or (null i) (match-dimensions object i))))
    (SIMPLE-STRING
     (and (simple-string-p object)
          (or (null i) (match-dimensions object i))))
    (SIMPLE-BIT-VECTOR
     (and (simple-bit-vector-p object)
          (or (null i) (match-dimensions object i))))
    (SIMPLE-VECTOR
     (and (simple-vector-p object)
          (or (null i) (match-dimensions object i))))
    (COMPLEX-ARRAY
     (and (complex-array-p object)
          (or (endp i) (eq (car i) '*)
              ;; (car i) needs expansion
              (eq (array-element-type object)
                  (upgraded-array-element-type (car i))))
          (or (endp (cdr i)) (match-dimensions object (second i)))))
    (SIMPLE-ARRAY
     (and (simple-array-p object)
          (or (endp i) (eq (car i) '*)
              ;; (car i) needs expansion
              (eq (array-element-type object)
                  (upgraded-array-element-type (car i))))
          (or (endp (cdr i)) (match-dimensions object (second i)))))
    (ARRAY
     (and (arrayp object)
          (or (endp i) (eq (car i) '*)
              ;; Or the element type of object should be EQUAL to (car i).
              ;; Is this too strict?
              (eq (array-element-type object)
                  (upgraded-array-element-type (car i))))
          (or (endp (cdr i)) (match-dimensions object (second i)))))
    (t
     (cond ((get-sysprop tp 'DEFTYPE-DEFINITION)
            (typep object (funcall (get-sysprop tp 'DEFTYPE-DEFINITION) (cons tp i) env)))
           ((consp i)
            (error-type-specifier type))
           ((setq c (find-class type nil))
            ;; Follow the inheritance chain
            (si::subclassp (class-of object) c))
           (t
            (error-type-specifier type))))))

(defun subclassp (low high)
  (or (eq low high)
      (member high (sys:instance-ref low clos::+class-precedence-list-ndx+)
              :test #'eq))) ; (class-precedence-list low)

(defun of-class-p (object class)
  (declare (optimize (speed 3) (safety 0)))
  (macrolet ((class-precedence-list (x)
               `(si::instance-ref ,x clos::+class-precedence-list-ndx+))
             (class-name (x)
               `(si::instance-ref ,x clos::+class-name-ndx+)))
    (let* ((x-class (class-of object)))
      (declare (class x-class))
      (if (eq x-class class)
          t
          (let ((x-cpl (class-precedence-list x-class)))
            (if (instancep class)
                (member class x-cpl :test #'eq)
                (dolist (c x-cpl)
                  (declare (class c))
                  (when (eq (class-name c) class)
                    (return t)))))))))

#+(and clos ecl-min)
(defun clos::classp (foo)
  (declare (ignore foo))
  nil)

(defun flatten-function-types (type env)
  "Replace all compound function types by the atomic function type.
For example (flatten-function-types '(function (symbol) symbol)) ->
'function."
  (cond ((and (consp type) (eq (first type) 'FUNCTION))
         'FUNCTION)
        ((and (consp type) (member (first type) '(NOT OR AND CONS)))
         (list* (first type) (mapcar #'(lambda (tp) (flatten-function-types tp env))
                                     (rest type))))
        (t
         (let ((type-name (if (consp type) (first type) type))
               (type-args (if (consp type) (rest type) nil)))
           (ext:if-let ((fd (get-sysprop type-name 'DEFTYPE-DEFINITION)))
             ;; In the case of custom types, we expand the type
             ;; definition only if necessary.
             (let* ((type-alias (funcall fd (cons type-name type-args) env))
                    (flattened-type (flatten-function-types type-alias env)))
               (if (eq flattened-type type-alias)
                   type
                   flattened-type))
             type)))))

;;; ----------------------------------------------------------------------------
;;; NORMALIZE-TYPE
;;; ----------------------------------------------------------------------------
;;; NORMALIZE-TYPE normalizes the type using the DEFTYPE definitions.
;;; The result is a pair of values
;;;  VALUE-1 = normalized type name or object
;;;  VALUE-2 = normalized type arguments or nil
(defun normalize-type (type env &aux tp i fd)
  ;; Loops until the car of type has no DEFTYPE definition.
  (cond ((symbolp type)
         (if (setq fd (get-sysprop type 'DEFTYPE-DEFINITION))
             (normalize-type (funcall fd (list type) env) env)
             (values type nil)))
        ((clos::classp type) (values type nil))
        ((atom type)
         (error-type-specifier type))
        ((progn
           (setq tp (car type) i (cdr type))
           (setq fd (get-sysprop tp 'DEFTYPE-DEFINITION)))
         (normalize-type (funcall fd type env) env))
        ((and (eq tp 'INTEGER) (consp (cadr i)))
         (values tp (list (car i) (1- (caadr i)))))
        (t (values tp i))))

(defun expand-deftype (type env)
  (let (base args)
    (if (atom type)
        (setf base type
              args nil)
        (setf base (car type)
              args (cdr type)))
    (let ((fn (get-sysprop base 'DEFTYPE-DEFINITION)))
      (if fn
          (expand-deftype (funcall fn (cons base args) env) env)
          type))))

;;; ----------------------------------------------------------------------------
;;; COERCE
;;; ----------------------------------------------------------------------------

(defun coerce (object type &aux aux)
  "Args: (x type)
Coerces X to an object of the specified type, if possible.  Signals an error
if not possible."
  (when (typep object type)
    ;; Just return as it is.
    (return-from coerce object))
  (flet ((fail ()
           (error "Cannot coerce ~S to type ~S." object type)))
    (let ((type (expand-deftype type nil)))
      (cond ((atom type)
             (case type
               ((T) object)
               (LIST
                (do ((io (make-seq-iterator object) (seq-iterator-next object io))
                     (l nil (cons (seq-iterator-ref object io) l)))
                    ((null io) l)))
               ((CHARACTER BASE-CHAR) (character object))
               (FLOAT (float object))
               (SHORT-FLOAT (float object 0.0S0))
               (SINGLE-FLOAT (float object 0.0F0))
               (DOUBLE-FLOAT (float object 0.0D0))
               (LONG-FLOAT (float object 0.0L0))
               (COMPLEX (complex (realpart object) (imagpart object)))
               #+complex-float
               (si:complex-single-float
                (complex (coerce (realpart object) 'single-float)
                         (coerce (imagpart object) 'single-float)))
               #+complex-float
               (si:complex-double-float
                (complex (coerce (realpart object) 'double-float)
                         (coerce (imagpart object) 'double-float)))
               #+complex-float
               (si:complex-long-float
                (complex (coerce (realpart object) 'long-float)
                         (coerce (imagpart object) 'long-float)))
               (FUNCTION (coerce-to-function object))
               ((VECTOR SIMPLE-VECTOR #+unicode SIMPLE-BASE-STRING SIMPLE-STRING
                        #+unicode BASE-STRING STRING BIT-VECTOR SIMPLE-BIT-VECTOR)
                (concatenate type object))
               (t
                (if (or (listp object) (vectorp object))
                    (concatenate type object)
                    (fail)))))
            ((eq (setq aux (first type)) 'COMPLEX)
             (if type
                 (complex (coerce (realpart object) (second type))
                          (coerce (imagpart object) (second type)))
                 (complex (realpart object) (imagpart object))))
            ((member aux '(SHORT-FLOAT SINGLE-FLOAT DOUBLE-FLOAT LONG-FLOAT FLOAT))
             (setq aux (coerce object aux))
             (unless (typep aux type)
               (fail))
             aux)
            ((eq aux 'AND)
             (dolist (type (rest type))
               (setq aux (coerce aux type)))
             (unless (typep aux type)
               (fail))
             aux)
            ((or (listp object) (vectorp object))
             (concatenate type object))
            (t
             (fail))))))

;;; ----------------------------------------------------------------------------
;;; SUBTYPEP
;;; ----------------------------------------------------------------------------
;;;
;;; TYPES LATTICE
;;;
;;; Following the paper written by Henry G. Baker: "A Decision Procedure for
;;; Common Lisp's SUBTYPEP Predicate".
;;;
;;; The algorithm works as follows. Types are identified with sets. Some sets
;;; are elementary, in the sense that other types may be expressed as
;;; combination of them. We partition these sets into FAMILIES (kingdoms):
;;;
;;;     Built-in objects --- Hash tables, etc
;;;     Intervals        --- (INTEGER a b), (REAL a b), etc
;;;     Arrays           --- (ARRAY * (2)), etc
;;;     Classes
;;;
;;; When passed a type specifier, ECL canonicalizes it: it decomposes the type
;;; into the most elementary sets, assigns a unique bit pattern (TAG) to each
;;; of these sets, and builds a composite tag for the type by LOGIOR.
;;; Operations between these sets reduce to logical operations between these
;;; bit patterns. Given types T1, T2 and a function which produces tags f(T)
;;;
;;;     f((AND T1 T2)) = (LOGIAND f(T1) f(T2))
;;;     f((OR T1 T2))  = (LOGIOR  f(T1) f(T2))
;;;     f((NOT T1))    = (LOGNOT  f(T1))
;;;
;;; However, tags are not permanent: whenever a new type is registered, the
;;; tag associated to a type may be changed (for instance, because new
;;; elementary sets are discovered, which also belong to existing types).
;;; ----------------------------------------------------------------------------

(defparameter *save-types-database* nil)

(defparameter *highest-type-tag*
  #+ecl-min #B1
  #-ecl-min '#.*highest-type-tag*)

;;; Built-in tags for the top and the bottom types.
(defconstant +built-in-tag-t+ -1)
(defconstant +built-in-tag-nil+ 0)
(defparameter *intervals-mask* #B1)

(defparameter *member-types*
  #+ecl-min NIL
  #-ecl-min '#.*member-types*)

(defparameter *elementary-types*
  #+ecl-min
  '()
  #-ecl-min
  '#.*elementary-types*)

;;; The definition is commented out because DEFSTRUCT is not available yet
;;; during the bootstrap procedure, so we open-code the definition below.
#+ (or)
(defstruct (member-type (:type list))
  (object (error "Argument :OBJECT is required.") :read-only t)
  (tag (error "Argument :TAG is required.") :type integer))

(defun make-member-type (&key object tag)
  (list object tag))

(defun find-member-type (object)
  (assoc object *member-types*))

(setf (fdefinition 'member-type-object) #'first)

(setf (fdefinition 'member-type-tag) #'second)
(defsetf member-type-tag (mtype) (new-tag)
  `(rplaca (cdr ,mtype) ,new-tag))

;;; The definition is commented out because DEFSTRUCT is not available yet
;;; during the bootstrap procedure, so we open-code the definition below.
#+ (or)
(defstruct (elementary-type (:type list))
  (spec (error "Argument :SPEC is required.") :read-only t)
  (tag  (error "Argument :TAG is required.") :type integer)
  (dome (error "Argument :DOME is required."))
  (eqls (error "Argument :EQLS is required.")))

(defun make-elementary-type (&key spec tag dome eqls)
  (list spec tag dome eqls))

(defun find-elementary-type (spec test)
  (declare (si::c-local))
  (find spec *elementary-types* :key #'elementary-type-spec :test test))

(setf (fdefinition 'elementary-type-spec) #'first)

(setf (fdefinition 'elementary-type-tag) #'second)
(defsetf elementary-type-tag (etype) (new-tag)
  `(rplaca (cdr ,etype) ,new-tag))

(setf (fdefinition 'elementary-type-dome) #'third)
(defsetf elementary-type-dome (etype) (new-dome)
  `(rplaca (cddr ,etype) ,new-dome))

(setf (fdefinition 'elementary-type-eqls) #'fourth)
(defsetf elementary-type-eqls (etype) (new-eqls)
  `(rplaca (cdddr ,etype) ,new-eqls))

;;; INV The function MAYBE-SAVE-TYPES ensures that we operate on fresh conses
;;; instead of modifying *MEMBER-TYPES* and *ELEMENTARY-TYPES*.
(defmacro with-type-database (() &body body)
  `(let ((*highest-type-tag* *highest-type-tag*)
         (*save-types-database* t)
         (*member-types* *member-types*)
         (*elementary-types* *elementary-types*))
     ,@body))

(defun new-type-tag ()
  (declare (si::c-local))
  (prog1 *highest-type-tag*
    (setq *highest-type-tag* (ash *highest-type-tag* 1))))

(defun push-new-type (type tag)
  (declare (si::c-local)
           (ext:assume-no-errors))
  (dolist (i *member-types*)
    (declare (cons i))
    (when (typep (member-type-object i) type)
      (setq tag (logior tag (member-type-tag i)))))
  (push (make-elementary-type :spec type :tag tag) *elementary-types*)
  tag)

;; Find out the tag for a certain type, if it has been already registered.
;;
(defun find-registered-tag (type &optional (test #'equal))
  (declare (si::c-local))
  (when-let ((etype (find-elementary-type type test)))
    (elementary-type-tag etype)))

;;; Make and register a new tag for a certain type.
(defun make-registered-tag (type same-kingdom-p type-<=)
  (multiple-value-bind (tag-super tag-sub)
      (find-type-bounds type same-kingdom-p type-<=)
    (if (null tag-super)
        (push-new-type type tag-sub)
        (let ((tag (new-type-tag)))
          (update-types tag-super tag)
          (setf tag (logior tag tag-sub))
          (push-new-type type tag)))))

;; We are going to make changes in the types database. Save a copy if this
;; will cause trouble.
;;
(defun maybe-save-types ()
  (declare (si::c-local))
  (when *save-types-database*
    (setf *save-types-database* nil
          *elementary-types* (copy-tree *elementary-types*)
          *member-types* (copy-tree *member-types*))))

;; We have created and tagged a new type (NEW-TAG). However, there are
;; composite and synonym types registered around which are supertypes of
;; this type and need to be tagged. TYPE-MASK is a bit pattern which helps
;; us in recognizing these supertypes.
;;
(defun update-types (type-mask new-tag)
  (declare (ext:assume-no-errors))
  (maybe-save-types)
  (dolist (i *elementary-types*)
    (unless (zerop (logand (elementary-type-tag i) type-mask))
      (setf (elementary-type-tag i)
            (logior new-tag (elementary-type-tag i))))))

;;; FIND-TYPE-BOUNDS => (VALUES TAG-SUPER TAG-SUB)
;;;
;;; This function computes two tags:
;;;
;;; TAG-SUPER is the union-type which is a supertype of the supplied one within
;;; its own kingdom. To achieve that we compute the union of all supertypes and
;;; then remove from it unions of all subtypes and all disjoint types.
;;;
;;; TAG-SUB is the union-type which is a subtype of the supplied one within its
;;; own kingdom.
;;;
;;; If the function finds an equivalent type with a different name, then it
;;; returns (VALUES NIL EQUIVALENT-TYPE-TAG). This is a clue that there is no
;;; need to extend the type's bit-vector.
;;;
;;; All types in the family must be disjoint (sub-family wise) or have a total
;;; order to avoid aliasing problem in the binary vector.
(defun find-type-bounds (type in-our-family-p type-<=)
  (declare (si::c-local)
           (optimize (safety 0))
           (function in-our-family-p type-<=)) 
  (let ((subtype-tag +built-in-tag-nil+)
        (disjoint-tag +built-in-tag-nil+)
        (supertype-tag +built-in-tag-nil+))
    (dolist (i *elementary-types*)
      (declare (cons i))
      (let ((other-type (elementary-type-spec i))
            (other-tag (elementary-type-tag i)))
        (when (funcall in-our-family-p other-type)
          (let ((other-sup-p (funcall type-<= type other-type))
                (other-sub-p (funcall type-<= other-type type)))
            (cond ((and other-sup-p other-sub-p)
                   (return-from find-type-bounds
                     (values nil other-tag)))
                  (other-sup-p
                   (setq supertype-tag (logior other-tag supertype-tag)))
                  (other-sub-p
                   (setq subtype-tag (logior other-tag subtype-tag)))
                  (t
                   (setq disjoint-tag (logior disjoint-tag other-tag))))))))
    (unless (logand disjoint-tag subtype-tag)
      (error "Some types in the family does not have a strict total order."))
    (values (logandc2 supertype-tag (logior disjoint-tag subtype-tag))
            subtype-tag)))

;;; A new type is to be registered, which is not simply a composition of
;;; previous types. A new tag has to be created, and all supertypes are to be
;;; tagged. Here we have to distinguish two possibilities: first, a supertype
;;; may belong to the same family (intervals, arrays, etc); second, some
;;; supertypes may be basic types (NUMBER is a supertype for (INTEGER 0 2),
;;; for instance). The first possibility is detected with the comparison
;;; procedure, TYPE-<=; the second possibility is detected by means of tags.
;;;
(defun register-type (type in-our-family-p type-<=)
  (declare (si::c-local)
           (optimize (safety 0))
           (function in-our-family-p type-<=))
  (or (find-registered-tag type)
      (make-registered-tag type in-our-family-p type-<=)))

;;; ----------------------------------------------------------------------------
;;; MEMBER types.
;;;
;;; We register this object in a separate list, *MEMBER-TYPES*, and tag all
;;; types to which it belongs. We need to treat these cases separately:
;;;
;;; 1. Recursive types, via CONS-MEMBER-TYPE, register CAR and CDR of the object
;;;    in the appropriate dukedom.
;;;
;;; 2. Ordinary types, via SIMPLE-MEMBER-TYPE, check the objects against all
;;;    pre-registered types, adding their tags.
;;;
;;; 3. Numeric types (bar signed zeros), are translated into intervals.
;;;
;;; 4. Floating point zeros, have to be treated separately. This
;;;    is done by assigning a special tag to -0.0 and translating
;;;
;;;        (MEMBER 0.0) = (AND (float-type 0.0 0.0) (NOT (MEMBER -0.0)))
;;;
(defun canonical-member-type (type env)
  (let ((tag 0))
    (dolist (object (rest type) tag)
      (setf tag (logior tag (register-member-type object env))))))

(defun register-member-type (object env)
  (declare (si::c-local)
           (ext:assume-no-errors))
  (let ((mtype (find-member-type object)))
    (cond (mtype
           (member-type-tag mtype))
          ((consp object)
           (cons-member-type object env))
          ((not (realp object))
           (simple-member-type object))
          ((and (floatp object) (zerop object))
           #.(if (eql (- 0.0) 0.0)
                 '(number-member-type object)
                 '(if (minusp (float-sign object))
                      (simple-member-type object)
                      (logandc2 (number-member-type object)
                                (register-member-type (- object) env)))))
          (t
           (number-member-type object)))))

;;; To register a member that is CONS we add its parts recursively to CONS type.
;;; We need to be wary of circular lists. We define a maximal recursion now, but
;;; extending the procedure with infinitely recursive types would be cool(!).
(defvar *cons-member-type-max-depth* 128)
(defun cons-member-type (object env)
  (declare (si::c-local)
           (ext:assume-no-errors))
  (if (zerop *cons-member-type-max-depth*)
      (throw '+canonical-type-failure+ 'CONS)
      (let ((*cons-member-type-max-depth* (1- *cons-member-type-max-depth*)))
        (destructuring-bind (object-car . object-cdr) object
          (logior (register-cons-car-compound `(eql ,object-car) env)
                  (register-cons-cdr-compound `(eql ,object-cdr) env))))))

(defun simple-member-type (object)
  (declare (si::c-local)
           (ext:assume-no-errors))
  (let ((tag (new-type-tag)))
    (maybe-save-types)
    (push (make-member-type :object object :tag tag) *member-types*)
    (dolist (i *elementary-types*)
      (let ((type (elementary-type-spec i)))
        (when (typep object type)
          (setf (elementary-type-tag i)
                (logior tag (elementary-type-tag i))))))
    tag))

;;; We convert number into intervals, so that (AND INTEGER (NOT (EQL 10))) is
;;; detected as a subtype of (OR (INTEGER * 9) (INTEGER 11 *)).
(defun number-member-type (object)
  (let* ((base-type (if (integerp object) 'INTEGER (type-of object)))
         (type (list base-type object object)))
    (or (find-registered-tag type)
        (canonical-interval-type type))))

;;; ----------------------------------------------------------------------------
;;; SATISFIES types. Here we should signal some error which is caught somewhere
;;; up, to denote failure of the decision procedure.
;;;
(defun register-satisfies-type (type)
  (declare (si::c-local)
           (ignore type))
  (throw '+canonical-type-failure+ 'satisfies))

;;; ----------------------------------------------------------------------------
;;; CLOS classes and structures.
;;;
(defun register-class (class env)
  (declare (si::c-local)
           (notinline class-name))
  (or (find-registered-tag class)
      ;; We do not need to register classes which belong to the core type
      ;; system of LISP (ARRAY, NUMBER, etc).
      (let ((name (class-name class)))
        (and name
             (eq class (find-class name 'nil))
             (or (find-registered-tag name)
                 (find-built-in-tag name env))))
      (and (not (clos::class-finalized-p class))
           (throw '+canonical-type-failure+ nil))
      (register-type class
                     #'(lambda (c)
                         (or (si::instancep c)
                             (symbolp c)))
                     #'(lambda (c1 c2)
                         (when (symbolp c1)
                           (setq c1 (find-class c1 nil)))
                         (when (symbolp c2)
                           (setq c2 (find-class c2 nil)))
                         (and c1 c2 (si::subclassp c1 c2))))))

;;; ----------------------------------------------------------------------------
;;; ARRAY types.
;;;
(defun register-array-type (type env)
  (declare (si::c-local))
  (multiple-value-bind (array-class elt-type dimensions)
      (parse-array-type type env)
    (cond ((eq elt-type '*)
           (canonical-type `(OR ,@(mapcar #'(lambda (type)
                                              `(,array-class ,type ,dimensions))
                                          +upgraded-array-element-types+))
                           env))
          ((find-registered-tag (setq type (list array-class elt-type dimensions))))
          (t
           #+ (or)
           (when (and (consp dimensions) (> (count-if #'numberp dimensions) 1))
             (dotimes (i (length dimensions))
               (when (numberp (elt dimensions i))
                 (let ((dims (make-list (length dimensions) :initial-element '*)))
                   (setf (elt dims i) (elt dimensions i))
                   (register-type (list array-class elt-type dims)
                                  #'array-type-p #'array-type-<=)))))
           (register-type type #'array-type-p #'array-type-<=)))))

;;;
;;; We look for the most specialized type which is capable of containing this
;;; object. LIST always contains 'T, so that this procedure never fails. It is
;;; faster than UPGRADED-... because we use the tags of types that have been
;;; already registered.
;;;
(defun fast-upgraded-array-element-type (type env)
  (declare (si::c-local))
  (cond ((eql type '*) '*)
        ((member type +upgraded-array-element-types+ :test #'eq)
         type)
        (t
         (dolist (other-type +upgraded-array-element-types+ 'T)
           (when (fast-subtypep type other-type env)
             (return other-type))))))

;;;
;;; This canonicalizes the array type into the form
;;;
;;;      ({COMPLEX-ARRAY | SIMPLE-ARRAY} {elt-type | '*} {'* | (['*]*)})
;;;
;;; ELT-TYPE is the upgraded element type of the input.
;;;
(defun parse-array-type (input env)
  (declare (si::c-local))
  (let* ((type input)
         (name (pop type))
         (elt-type (fast-upgraded-array-element-type (if type (pop type) '*) env))
         (dims (if type (pop type) '*)))
    (when type
      (error "Wrong array type designator ~S." input))
    (cond ((numberp dims)
           (unless (< -1 dims array-rank-limit)
             (error "Wrong rank size array type ~S." input))
           (setq dims (nthcdr (- array-rank-limit dims)
                              '#.(make-list array-rank-limit :initial-element '*))))
          ((consp dims)
           (dolist (i dims)
             (unless (or (eq i '*)
                         (and (integerp i) (< -1 i array-dimension-limit)))
               (error "Wrong dimension size in array type ~S." input)))))
    (values name elt-type dims)))

;;;
;;; This function checks whether the array type T1 is a subtype of the array
;;; type T2.
;;;
(defun array-type-<= (t1 t2)
  (unless (and (eq (first t1) (first t2))
               (eq (second t1) (second t2)))
    (return-from array-type-<= nil))
  (let ((dim (third t1))
        (pat (third t2)))
    (cond ((eq pat '*) t)
          ((eq dim '*) nil)
          (t (do ((a dim (cdr a))
                  (b pat (cdr b)))
                 ((or (endp a)
                      (endp b)
                      (not (or (eq (car b) '*)
                               (eql (car b) (car a)))))
                  (and (null a) (null b)))
               )))))

(defun array-type-p (type)
  (and (consp type)
       (member (first type) '(COMPLEX-ARRAY SIMPLE-ARRAY))))

;;; ----------------------------------------------------------------------------
;;; INTERVALS:
;;;
;;; Arbitrary intervals may be defined as the union or intersection of intervals
;;; that are semi-infinite, of the form (NUMBER-TYPE B *), where B is either a
;;; real number, a list with one real number or a symbol *.
;;;
;;; Any other interval, may be defined using these. For instance:
;;;
;;;  (INTEGER 0 2) = (AND (INTEGER 0 *) (NOT (INTEGER (2) *)))
;;;  (SHORT-FLOAT (0.2) (2)) = (AND (SHORT-FLOAT (0.2) *) (NOT (SHORT-FLOAT 2 *)))
;;;

(defun numeric-range-p (type)
  (and (consp type)
       (member (car type)
               '(integer ratio short-float single-float double-float long-float))
       (or (null (cddr type))
           (error "NUMERIC-RANGE-P: ~s is not in the canonical form (TYPE B)." type))))

;;; Numeric ranges are decided separately depending on the type actual type.
;;; When ranges belong to different sub-families, then they are disjoint and
;;; can't be ordered.
(defun numeric-range-<= (i1 i2)
  (and (eq (first i1) (first i2))
       (bounds-<= (second i2) (second i1))))

(defun canonical-interval-type (interval)
  (declare (si::c-local))
  (destructuring-bind (type &optional (low '*) (high '*)) interval
    (let ((tag-high
            (cond ((eq high '*)
                   +built-in-tag-nil+)
                  ((eq type 'INTEGER)
                   (setq high (if (consp high)
                                  (ceiling (first high))
                                  (floor (1+ high))))
                   (register-interval-type type high))
                  ((consp high)
                   (register-interval-type type (first high)))
                  (t
                   (register-interval-type type (list high)))))
          (tag-low
            (cond ((eq low '*)
                   (register-interval-type type low))
                  ((eq type 'INTEGER)
                   (setq low (if (consp low)
                                 (floor (1+ (first low)))
                                 (ceiling low)))
                   (register-interval-type type low))
                  (t
                   (register-interval-type type low)))))
      (logandc2 tag-low tag-high))))

(defun register-interval-type (type b)
  (declare (si::c-local))
  (setq type (list type b))
  (or (find-registered-tag type #'equalp)
      (make-registered-tag type #'numeric-range-p #'numeric-range-<=)))

;;; All comparisons between intervals operations may be defined in terms of
;;;
;;;      (BOUNDS-<= b1 b2)
;;;
;;; that checks whether (REAL b2 *) is contained in (REAL b1 *).
(defun bounds-<= (b1 b2)
  (cond ((eq b1 '*) t)
        ((eq b2 '*) nil)
        ((consp b1)
         (if (consp b2)
             (<= (first b1) (first b2))
             (< (first b1) b2)))
        ((consp b2)
         (<= b1 (first b2)))
        (t
         (<= b1 b2))))

;;; ----------------------------------------------------------------------------
;;; COMPLEX types.
;;;
;;; We do not need to register anything, because all possibilities have been
;;; covered by the definitions above. We only have to bring the type to
;;; canonical form, which is a union of all specialized complex types that can
;;; store an element of the corresponding type.
;;;
;;; Don't be tempted to do "better" than that. CANONICAL-COMPLEX-TYPE yields
;;; results for use of SUBTYPEP which has clearly specified to return true when:
;;; T1 is a subtype of T2 or when the upgraded type specifiers refer to the same
;;; sets of objects. TYPEP has a different specification and TYPECASE should use
;;; it. -- jd 2019-04-19
;;;
(defun canonical-complex-type (complex-type env)
  (declare (si::c-local))
  ;; UPGRADE-COMPLEX-PART-TYPE signals condition when REAL-TYPE is not a
  ;; subtype of REAL.
  (destructuring-bind (&optional (real-type 'real)) (rest complex-type)
    (when (eq real-type '*)
      (setq real-type 'real))
    (let* ((upgraded-real (upgraded-complex-part-type real-type env))
           (upgraded-type `(complex ,upgraded-real)))
      (or (find-registered-tag upgraded-type)
          (and (complex-float-feature env)
               (case upgraded-real
                 (real
                  (logior (canonical-complex-type '(complex single-float) env)
                          (canonical-complex-type '(complex double-float) env)
                          (canonical-complex-type '(complex long-float) env)
                          (canonical-complex-type '(complex rational) env)))
                 (float
                  (logior (canonical-complex-type '(complex single-float) env)
                          (canonical-complex-type '(complex double-float) env)
                          (canonical-complex-type '(complex long-float) env)))))
          (register-complex-type upgraded-type)))))

(defun register-complex-type (upgraded-type)
  (declare (si::c-local))
  (let ((tag (new-type-tag)))
    (push-new-type upgraded-type tag)))

(defun complex-float-feature (env)
  (declare (si::c-local))
  (dolist (record (car env))
    (when (and (consp record)
               (eq (first record) :declare)
               (eq (second record) :feature)
               (eq (third record) :complex-float))
      (return-from complex-float-feature (fourth record))))
  #+complex-float t
  #-complex-float nil)

;;; ----------------------------------------------------------------------------
;;; CONS types.
;;;
;;; (CONS T1 T2) may contain arbitrary type specifiers including recursive
;;; definitions. To ensure that boolean algebra holds we convert the type to its
;;; canonical form:
;;;
;;; (CONS T1 T2) --> (OR (CONS-CAR T1) (CONS-CDR T2))
;;;
;;; Each part defines its own dukedom, that is a separate namespace for types.
;;; This means that the same TYPE in *ELEMENTARY-TYPES* and a dukedom will have
;;; separate tags. For example (CONS (CONS A B) (CONS C D)) would require 6
;;; dukedoms (and the top-level namespace):
;;;
;;; T
;;;  CONS-CAR
;;;   (CONS-CAR CONS-CAR)
;;;   (CONS-CAR CONS-CDR)
;;;  CONS-CDR
;;;   (CONS-CDR CONS-CAR)
;;;   (CONS-CDR CONS-CDR)
;;;
;;; This may seem like an uncontrolled exponential explosion in space, but in
;;; practice nested cons type specifiers rarely exceed two levels, and we always
;;; add only referenced types. Note that the bitvector space is shared by all
;;; dukedoms - it is only about the type namespace.

(defun cons-car-p (type)
  (and (consp type)
       (eq (first type) 'CONS)
       (null (third type))
       (second type)))

(defun cons-cdr-p (type)
  (and (consp type)
       (eq (first type) 'CONS)
       (null (second type))
       (third type)))

(defun cons-type-<= (i1 i2)
  (declare (ignore i1 i2))
  (error "There can't be two elements of the same CONS compound."))

(defun canonical-cons-type (type env)
  (destructuring-bind (&optional (car-type '*) (cdr-type '*)) (rest type)
    (when (or (subtypep car-type nil)
              (subtypep cdr-type nil))
      (return-from canonical-cons-type
        +built-in-tag-nil+))
    (register-cons-type type env)))

(defun register-cons-type (type env)
  (destructuring-bind (&optional (car-type '*) (cdr-type '*)) (rest type)
    (logior (register-cons-car-compound car-type env)
            (register-cons-cdr-compound cdr-type env))))

(defun register-cons-car-compound (type env)
  (register-cons-compound '(cons t nil) type #'cons-car-p env))

(defun register-cons-cdr-compound (type env)
  (register-cons-compound '(cons nil t) type #'cons-cdr-p env))

(defun register-cons-compound (dome-type component-type same-kingdom-p env)
  (let ((dome-tag (register-type dome-type same-kingdom-p #'cons-type-<=)))
    (case component-type
      ((* t) (return-from register-cons-compound dome-tag))
      ((nil) (return-from register-cons-compound +built-in-tag-nil+)))
    (let* ((etype (find-elementary-type dome-type #'equal))
           (*elementary-types* (elementary-type-dome etype))
           (*member-types* (elementary-type-eqls etype)))
      (prog1 (canonical-type component-type env)
        ;; Propagate new tags to the component superclass.
        (dolist (i *elementary-types*)
          (setf dome-tag (logior dome-tag (elementary-type-tag i))))
        (dolist (i *member-types*)
          (setf dome-tag (logior dome-tag (member-type-tag i))))
        ;; Save the updated dukedom and the new tag.
        (setf (elementary-type-tag etype) dome-tag
              (elementary-type-dome etype) *elementary-types*
              (elementary-type-eqls etype) *member-types*)))))

;;; ----------------------------------------------------------------------------
;;; FIND-BUILT-IN-TAG
;;;
;;; This function computes the tags for all builtin types. We used to do this
;;; computation and save it. However, for most cases it seems faster if we just
;;; repeat it every time we need it, because the list of *elementary-types* is
;;; kept smaller and *highest-type-tag* may be just a fixnum.
;;;
;;; Note 1: There is some redundancy between this and the built-in classes
;;; definitions. REGISTER-CLASS knows this and calls FIND-BUILT-IN-TAG, which
;;; has priority. This is because some built-in classes are also interpreted as
;;; intervals, arrays, etc.
;;;
;;; Note 2: All built in types listed here have to be symbols.
;;;
;;; Note 3: Each element of +BUILT-IN-TYPE-LIST+ is:
;;;
;;;     (TYPE-NAME &optional ALIAS-TO SUPERTYPE)
;;;
;;; Note 4: The function FIND-BUILT-IN-TAG is always called _after_ the function
;;; FIND-REGISTERED-TAG. This invariant implies that FIND-BUILT-IN-TAG won't add
;;; the same TYPE twice to *ELEMENTARY-TYPES*.
;;;
#+ecl-min
(defconstant +built-in-type-list+
             '((SYMBOL)
               (KEYWORD NIL SYMBOL)
               (PACKAGE)
               (COMPILED-FUNCTION)
               (FUNCTION (OR COMPILED-FUNCTION CLOS:FUNCALLABLE-STANDARD-OBJECT))

               (INTEGER (INTEGER * *))
               (FIXNUM (INTEGER #.most-negative-fixnum #.most-positive-fixnum))
               (BIGNUM (OR (INTEGER * (#.most-negative-fixnum))
                           (INTEGER (#.most-positive-fixnum) *)))
               #+short-float (SHORT-FLOAT (SHORT-FLOAT * *))
               (SINGLE-FLOAT (SINGLE-FLOAT * *))
               (DOUBLE-FLOAT (DOUBLE-FLOAT * *))
               (LONG-FLOAT (LONG-FLOAT * *))
               (RATIO (RATIO * *))

               (RATIONAL (OR INTEGER RATIO))
               (FLOAT (OR #+short-float SHORT-FLOAT
                          SINGLE-FLOAT
                          DOUBLE-FLOAT
                          LONG-FLOAT))

               (REAL (OR RATIONAL FLOAT))

               #+complex-float(SI:COMPLEX-SINGLE-FLOAT (COMPLEX SINGLE-FLOAT))
               #+complex-float(SI:COMPLEX-DOUBLE-FLOAT (COMPLEX DOUBLE-FLOAT))
               #+complex-float(SI:COMPLEX-LONG-FLOAT (COMPLEX LONG-FLOAT))
               #+complex-float(SI:COMPLEX-FLOAT (COMPLEX FLOAT))

               (COMPLEX (COMPLEX *))
               (NUMBER (OR REAL COMPLEX))

               (CHARACTER)
               #-unicode
               (BASE-CHAR CHARACTER)
               #+unicode
               (BASE-CHAR NIL CHARACTER)
               (STANDARD-CHAR NIL BASE-CHAR)

               (CONS (CONS * *))
               (NULL (MEMBER NIL))
               (LIST (OR (CONS * *) (MEMBER NIL)))

               (ARRAY (ARRAY * *))
               (SIMPLE-ARRAY (SIMPLE-ARRAY * *))
               (SIMPLE-VECTOR (SIMPLE-ARRAY T (*)))
               (SIMPLE-BIT-VECTOR (SIMPLE-ARRAY BIT (*)))
               (VECTOR (ARRAY * (*)))
               #-unicode (STRING (ARRAY CHARACTER (*)))
               #+unicode (STRING (OR (ARRAY CHARACTER (*)) (ARRAY BASE-CHAR (*))))
               #+unicode (BASE-STRING (ARRAY BASE-CHAR (*)))
               (SIMPLE-STRING (SIMPLE-ARRAY CHARACTER (*)))
               #+unicode (SIMPLE-BASE-STRING (SIMPLE-ARRAY BASE-CHAR (*)))
               (BIT-VECTOR (ARRAY BIT (*)))

               (SEQUENCE (OR (CONS * *) (MEMBER NIL) (ARRAY * (*))))

               (HASH-TABLE)
               (PATHNAME)
               (LOGICAL-PATHNAME NIL PATHNAME)

               (BROADCAST-STREAM)
               (CONCATENATED-STREAM)
               (ECHO-STREAM)
               (FILE-STREAM)
               (STRING-STREAM)
               (SYNONYM-STREAM)
               (TWO-WAY-STREAM)
               (EXT:SEQUENCE-STREAM)
               (EXT:ANSI-STREAM (OR BROADCAST-STREAM CONCATENATED-STREAM ECHO-STREAM
                                 FILE-STREAM STRING-STREAM SYNONYM-STREAM TWO-WAY-STREAM
                                 EXT:SEQUENCE-STREAM))
               (STREAM (OR EXT:ANSI-STREAM #+clos-streams GRAY:FUNDAMENTAL-STREAM))
               (EXT:VIRTUAL-STREAM (OR STRING-STREAM #+clos-streams GRAY:FUNDAMENTAL-STREAM))

               (READTABLE)
               #+threads (MP::PROCESS)
               #+threads (MP::LOCK)
               #+threads (MP::RWLOCK)
               #+threads (MP::CONDITION-VARIABLE)
               #+threads (MP::SEMAPHORE)
               #+threads (MP::BARRIER)
               #+threads (MP::MAILBOX)
               #+ffi (FOREIGN-DATA)
               #+sse2 (EXT:SSE-PACK (OR EXT:INT-SSE-PACK
                                     EXT:FLOAT-SSE-PACK
                                     EXT:DOUBLE-SSE-PACK))
               #+sse2 (EXT:INT-SSE-PACK)
               #+sse2 (EXT:FLOAT-SSE-PACK)
               #+sse2 (EXT:DOUBLE-SSE-PACK)
               (CODE-BLOCK)
               ))

(defconstant +built-in-types+
  (ext:hash-table-fill
     (make-hash-table :test 'eq :size 128)
     '#.+built-in-type-list+))

(defun find-built-in-tag (name env)
  (declare (si::c-local))
  ;(assert (null (find-registered-tag name)))
  (cond
    ((eq name 'T) +built-in-tag-t+)
    ((eq name 'NIL) +built-in-tag-nil+)
    ((multiple-value-bind (record foundp)
         (gethash name +built-in-types+)
       (when (null foundp)
         (return-from find-built-in-tag))
       (ext:if-let ((alias (pop record)))
         (canonical-type alias env)
         (let* ((strict-supertype (or (first record) 'T))
                (strict-supertype-tag (canonical-type strict-supertype env))
                (new-type-tag (new-type-tag)))
           (unless (eq strict-supertype 't)
             (extend-type-tag new-type-tag strict-supertype-tag))
           (push-new-type name new-type-tag)))))))

(defun extend-type-tag (tag minimal-supertype-tag)
  (declare (si::c-local)
           (ext:assume-no-errors))
  (dolist (type *elementary-types*)
    (let ((other-tag (elementary-type-tag type)))
      (when (zerop (logandc2 minimal-supertype-tag other-tag))
        (setf (elementary-type-tag type)
              (logior tag other-tag))))))

;;; ----------------------------------------------------------------------------
;;; CANONICALIZE (removed)
;;;
;;; This function takes a type tag and produces a more or less human
;;; readable representation of the type in terms of elementary types,
;;; intervals, arrays and classes.
;;;
#+ (or)
(defun canonicalize (type env)
  (with-type-database ()
    (let ((tag (canonical-type type env))
          (out))
      (setq tag (canonical-type type env))
      ;;(print-types-database *elementary-types*)
      ;;(print-types-database *member-types*)
      (dolist (i *member-types*)
        (unless (zerop (logand (member-type-tag i) tag))
          (push (member-type-object i) out)))
      (when out
        (setq out `((MEMBER ,@out))))
      (dolist (i *elementary-types*)
        (unless (zerop (logand (elementary-type-tag i) tag))
          ;;(print (list tag (elementary-type-tag i) (logand tag (elementary-type-tag i))))
          (push (elementary-type-spec i) out)))
        (values tag `(OR ,@out)))))

;;; ----------------------------------------------------------------------------
;;; (CANONICAL-TYPE TYPE)
;;;
;;; This function registers all types mentioned in the given expression, and
;;; outputs a code corresponding to the represented type. This function has side
;;; effects: it destructively modifies the content of *ELEMENTARY-TYPES* and
;;; *MEMBER-TYPES*.
;;;
(defun canonical-type (type env)
  (declare (notinline clos::classp))
  (when env
    (setf type (search-type-in-env type env)))
  (cond ((find-registered-tag type))
        ((eq type 'T) +built-in-tag-t+)
        ((eq type 'NIL) +built-in-tag-nil+)
        ((symbolp type)
         (let ((expander (get-sysprop type 'DEFTYPE-DEFINITION)))
           (cond (expander
                  (canonical-type (funcall expander (list type) env) env))
                 ((find-built-in-tag type env))
                 (t (let ((class (find-class type nil)))
                      (if class
                          (register-class class env)
                          (throw '+canonical-type-failure+ nil)))))))
        ((consp type)
         (case (first type)
           (AND (apply #'logand (mapcar #'(lambda (tp) (canonical-type tp env)) (rest type))))
           (OR (apply #'logior (mapcar #'(lambda (tp) (canonical-type tp env)) (rest type))))
           (NOT (lognot (canonical-type (second type) env)))
           ((EQL MEMBER) (canonical-member-type type env))
           (SATISFIES (register-satisfies-type type))
           ((INTEGER RATIO
             #+short-float SHORT-FLOAT SINGLE-FLOAT DOUBLE-FLOAT LONG-FLOAT)
            (canonical-interval-type type))
           ((FLOAT)
            (canonical-type `(OR #+short-float
                                 (SHORT-FLOAT ,@(rest type))
                                 (SINGLE-FLOAT ,@(rest type))
                                 (DOUBLE-FLOAT ,@(rest type))
                                 (LONG-FLOAT ,@(rest type)))
                            env))
           ((REAL)
            (canonical-type `(OR (INTEGER ,@(rest type))
                                 (RATIO ,@(rest type))
                                 #+short-float
                                 (SHORT-FLOAT ,@(rest type))
                                 (SINGLE-FLOAT ,@(rest type))
                                 (DOUBLE-FLOAT ,@(rest type))
                                 (LONG-FLOAT ,@(rest type)))
                            env))
           ((RATIONAL)
            (canonical-type `(OR (INTEGER ,@(rest type))
                                 (RATIO ,@(rest type)))
                            env))
           (COMPLEX
            (canonical-complex-type type env))
           (CONS
            (canonical-cons-type type env))
           (ARRAY (logior (register-array-type `(COMPLEX-ARRAY ,@(rest type)) env)
                          (register-array-type `(SIMPLE-ARRAY ,@(rest type)) env)))
           ((COMPLEX-ARRAY SIMPLE-ARRAY) (register-array-type type env))
           ;;(FUNCTION (register-function-type type))
           ;;(VALUES (register-values-type type))
           (FUNCTION (canonical-type 'FUNCTION env))
           (t
            (ext:if-let ((expander (get-sysprop (first type) 'DEFTYPE-DEFINITION)))
              (canonical-type (funcall expander type env) env)
              (or (find-registered-tag (first type) #'eql)
                  (throw '+canonical-type-failure+ nil))))))
        ((clos::classp type)
         (register-class type env))
        ((and (fboundp 'function-type-p) (function-type-p type))
         (register-function-type type))
        ((and (fboundp 'values-type-p) (values-type-p type))
         (register-values-type type))
        (t
         (error-type-specifier type))))

(defun safe-canonical-type (type env)
  (catch '+canonical-type-failure+
    (canonical-type type env)))

(defun fast-subtypep (t1 t2 env)
  (declare (si::c-local))
  (when (eq t1 t2)
    (return-from fast-subtypep (values t t)))
  (let* ((tag1 (safe-canonical-type t1 env))
         (tag2 (safe-canonical-type t2 env)))
    (when (and (numberp tag1) (numberp tag2))
      ;; We must call safe-canonical-type again because one of
      ;; the calls above could have called UPDATE-TYPES.
      (setf tag1 (safe-canonical-type t1 env)
            tag2 (safe-canonical-type t2 env)))
    (cond ((and (numberp tag1) (numberp tag2))
           (values (zerop (logandc2 tag1 tag2)) t))
          #+nil
          ((null tag1)
           (error "Unknown type specifier ~S." t1))
          #+nil
          ((null tag2)
           (error "Unknown type specifier ~S." t2))
          (t
           (values nil nil)))))

(defun subtypep (t1 t2 &optional env)
  ;; One easy case: types are equal
  (when (eq t1 t2)
    (return-from subtypep (values t t)))
  ;; Another easy case: types are classes.
  (when (and (instancep t1) (instancep t2)
             (clos::classp t1) (clos::classp t2))
    (return-from subtypep (values (subclassp t1 t2) t)))
  ;; Finally, cached results.
  (let* ((cache *subtypep-cache*)
         (hash (truly-the (integer 0 255) (logand (hash-eql t1 t2) 255)))
         (elt (aref cache hash)))
    (when (and elt (eq (caar elt) t1) (eq (cdar elt) t2))
      (setf elt (cdr elt))
      (return-from subtypep (values (car elt) (cdr elt))))
    (with-type-database ()
      (multiple-value-bind (test confident)
          (fast-subtypep t1 t2 env)
        (setf (aref cache hash) (cons (cons t1 t2) (cons test confident)))
        (values test confident)))))

(defun fast-type= (t1 t2 env)
  (declare (si::c-local))
  (when (eq t1 t2)
    (return-from fast-type= (values t t)))
  (let ((tag1 (safe-canonical-type t1 env))
        (tag2 (safe-canonical-type t2 env))
        (tag3 (safe-canonical-type 'complex env)))
    ;; FAST-TYPE= can't rely on the CANONICAL-TYPE in case of complex
    ;; numbers which have an exceptional behavior define for TYPEP not
    ;; being consistent with SUBTYPEP. -- jd 2019-04-19
    (when (and (numberp tag1) (numberp tag2) (/= tag2 tag3))
      ;; We must call safe-canonical-type again because one of
      ;; the calls above could have called UPDATE-TYPES.
      (setf tag1 (safe-canonical-type t1 env)
            tag2 (safe-canonical-type t2 env)))
    (cond ((and (numberp tag1) (numberp tag2) (/= tag2 tag3))
           (values (= tag1 tag2) t))
          #+nil
          ((null tag1)
           (error "Unknown type specifier ~S." t1))
          #+nil
          ((null tag2)
           (error "Unknown type specifier ~S." t2))
          (t
           (values nil nil)))))

(defun type= (t1 t2 &optional env)
  (with-type-database ()
    (fast-type= t1 t2 env)))

(defun search-type-in-env (type env)
  (let ((type-name type)
        (type-args nil))
    (when (consp type)
      (setf type-name (first type)
            type-args (rest type)))
    (dolist (record (car env))
      (when (and (consp record)
                 (eq (first record) :type)
                 (eq (second record) type-name))
        (return-from search-type-in-env
          (if (typep (third record) 'function)
              (funcall (third record) (cons type-name type-args) env)
              (third record))))))
  type)
