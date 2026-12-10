
;;; Global variables, flag definitions and utilities.

(in-package "COMPILER")

;;; *inline-blocks* holds the number of C blocks opened for declaring temps for
;;; intermediate results of the evaluation of inlined function calls.

(defvar *inline-blocks* 0)
(defvar *opened-c-braces* 0)

(defvar *inline-information* nil)

(defconfig *c-compatible-variadic-dispatch*
    #+c-compatible-variadic-dispatch t
    #-c-compatible-variadic-dispatch nil)

(defconfig *complex-float*
    #+complex-float t
    #-complex-float nil)

;;; Compiled code uses the following kinds of variables:
;;; 1. Pi, declared in the function header, always of type object
;;; 2. Vi, declared explicitely, either unboxed or not (*lcl*, next-lcl)
;;; 3. Ti, declared collectively, of type object, may be reused (*temp*, next-temp)
;;; 4. lexi[j], for lexical variables in local functions
;;; 5. CLVi, for lexical variables in closures

(defvar *par*)               ; number of explicit parameters
(defvar *lcl*)               ; number of local variables
(defvar *all-lcl*)           ; a list of all ECLs in the current context
(defvar *temp*)              ; number of temporary variables
(defvar *max-temp*)          ; maximum *temp* reached
(defvar *level*)             ; nesting level for local functions
(defvar *lex*)               ; number of lexical variables in local functions
(defvar *max-lex*)           ; maximum *lex* reached
(defvar *env*)               ; number of variables in current form
(defvar *max-env*)           ; maximum *env* in whole function
(defvar *env-lvl*)           ; number of levels of environments
(defvar *max-env-lvl*)       ; maximal number of levels of environments

(defvar *aux-closure*)       ; stack allocated closure needed for indirect calls
(defvar *ihs-used-p*)        ; function must be registered in IHS?

;;; FIXME this variable is used (contrary to its name) in the first pass.
(defvar *next-cfun*)         ; holds the last cfun used.

;;; *tail-recursion-info* holds NIL, if tail recursion is impossible.
;;; If possible, *tail-recursion-info* holds
;;;     ( c1-lambda-form required-arg .... required-arg ),
;;; where each required-arg is a var-object.
(defvar *tail-recursion-info* nil)
(defvar *tail-recursion-mark* nil)

;;; --cmpexit.lsp--
;;;
;;; *exit* holds an 'exit', which is
;;      LABEL instance or LEAVE.
;;; *unwind-exit* holds a list consisting of:
;;      LABEL instance, LEAVE, FRAME, JUMP, BDS-BIND (each pushed for a single
;;      special binding), or a LCL (which holds the bind stack pointer used to
;;      unbind).
;;;

(defvar *exit*)
(defvar *unwind-exit*)

;;; Destination of output of different forms.
;;;
;;; Valid *DESTINATION* locations are:
;;;
;;;     var-object                      Variable
;;;     loc-object                      VV Location
;;;     TRASH                           Value may be thrown away.
;;;     LEAVE                           Object returned from current function.
;;;     VALUEZ                          Values vector.
;;;     VALUE0
;;;     ( VALUE i )                     Nth value
;;;     ( BIND var alternative )        Alternative is optional
;;;     ( JUMP-TRUE label )
;;;     ( JUMP-FALSE label )

(defvar *destination*)

(defun tmp-destination (loc)
  (case loc
    (VALUEZ 'VALUEZ)
    (TRASH 'TRASH)
    (T 'LEAVE)))

;;; C forms to find out (SETF fname) locations
(defvar *setf-definitions*)             ; holds { name fun-vv name-vv  }*
(defvar *global-cfuns-array*)           ; holds { fun-vv fname-loc fun }*

;;; T/NIL flag to determine whether one may generate lisp constant values as C
;;; structs.
(defvar *use-static-constants-p*
  #+ecl-min t #-ecl-min nil)

;;; Constants that can be built as C values.
(defvar *static-constants*)          ; holds { ( object c-variable constant ) }*

;;; Pairs for inlining constants.
(defvar *optimizable-constants*)        ; holds { (value . c1form) }*


;;; Permanent objects are stored in VV[] that is available for the whole module
;;; during the whole lifetime of the FASL. Temporary objects are stored in
;;; VVtemp[] that is allocated in the initialization function and released after
;;; the FASL is initialized.

(defvar *permanent-objects*)            ; holds { vv-record }*
(defvar *temporary-objects*)            ; holds { vv-record }*

;;; ----------------------------------------------------------------------
;;; CONVENIENCE FUNCTIONS / MACROS
;;;

(defmacro with-cxx-env (() &body body)
  `(let ((*opened-c-braces* 0)
         (*inline-blocks* 0)
         (*inline-information*
           (ext:if-let ((r (machine-inline-information *machine*)))
             (si:copy-hash-table r)
             (make-inline-information *machine*)))
         (*setf-definitions* nil)
         (*global-cfuns-array* nil)
         (*static-constants* nil)
         (*optimizable-constants* (make-optimizable-constants *machine*))
         (*permanent-objects* (make-array 128 :adjustable t :fill-pointer 0))
         (*temporary-objects* (make-array 128 :adjustable t :fill-pointer 0))
         (*compiler-declared-globals* (make-hash-table)))
     ,@body))

;;; Block IR creation environment.
;;; FIXME Still mixed with CXX bits. Clean this up while separating the backend.
(defmacro with-bir-env ((&key env level volatile) &body body)
  `(let* (;; Mixed 2nd and 3rd pass bits.
          (*level* ,level)
          (*volatile* ,volatile)
          (*ihs-used-p* nil)
          (*aux-closure* nil)
          ;; Variable counters (assigning locations and emitting prologue)
          (*par* 0)
          (*lcl* 0)
          (*all-lcl* (make-hash-table))
          (*temp* 0)
          (*max-temp* 0)
          (*lex* 0)
          (*max-lex* 0)
          (*env-lvl* 0)
          (*max-env-lvl* 0)
          (*env* ,env)
          (*max-env* *env*)
          ;; Truly 2nd pass bits.
          (*last-label* 0)
          (*exit* 'LEAVE)
          (*unwind-exit* '(LEAVE))
          (*destination* *exit*)
          (*bir* (make-bir)))
     (setf *last-bir* *bir*)
     (bir-embark *bir*)
     ,@body
     (setf (bir-cvars *bir*)
           (list *volatile* *level* *ihs-used-p* *aux-closure*
                 ;; vars
                 *par* *lcl* *all-lcl*
                 *temp* *max-temp*
                 *lex* *max-lex*
                 *env-lvl* *max-env-lvl*
                 *env* *max-env*))
     (bir-finish *bir*)))

(defun-cached env-var-name (n) eql
  (format nil "env~D" n))

(defun-cached lex-env-var-name (n) eql
  (format nil "lex~D" n))

;;; LCL variables are hoisted in the function prologue. That does not change the
;;; local variable retention, because even unhoisted locals do not disappear
;;; from the stack. To avoid increasing the frame size, we reuse locals.

(defun next-lcl (var)
  (unless (local-var-p var)
    (baboon :format-control "next-lcl: allocating LCL for variable ~s (~s)."
            :format-arguments (list (var-name var) (var-kind var))))
  (let ((loc (list 'LCL (incf *lcl*) var)))
    (push loc (gethash (var-host-type var) *all-lcl*))
    loc))

;;; Parameters are declared in the function header. Otherwise they are no
;;; different from local variables.
(defun next-par (var)
  (unless (eq (local-var-p var) :object)
    (baboon :format-control "next-par: allocating PAR for variable ~s (~s)."
            :format-arguments (list (var-name var) (var-kind var))))
  (list 'PAR (incf *par*) var))

(defun next-temp ()
  (prog1 *temp*
         (incf *temp*)
         (setq *max-temp* (max *temp* *max-temp*))))

(defun next-lex ()
  (prog1 (cons *level* *lex*)
         (incf *lex*)
         (setq *max-lex* (max *lex* *max-lex*))))

(defun next-env ()
  (prog1 *env*
    (incf *env*)
    (setq *max-env* (max *env* *max-env*))))

(defun next-env-lvl ()
  (prog1 (incf *env-lvl*)
    (setq *max-env-lvl* (max *max-env-lvl* *env-lvl*))))

(defun env-grows (possibily)
  ;; if additional closure variables are introduced and this is not
  ;; last form, we must use a new env.
  (and possibily
       (plusp *env*)
       (dolist (exit *unwind-exit*)
         (case exit
           (LEAVE (return NIL))
           (BDS-BIND)
           (t (return T))))))

(defun next-cfun (&optional (prefix "L~D~A") (lisp-name nil))
  (let ((code (incf *next-cfun*)))
    (format nil prefix code (lisp-to-c-name lisp-name))))

;;; The macro WITH-LEXICAL-SCOPE is used by callers to estabilish a scope where
;;; newly created can be reused after the block ends.
(defmacro with-lexical-scope (() &body body)
  `(let ((*temp* *temp*)
         (*env-lvl* *env-lvl*)
         (*env* *env*)
         (*lex* *lex*))
     ,@body))

;;; The macro WITH-INLINE-BLOCKS is used by callers who may optionally need to
;;; introduce inner lexical scope to create variables. Most notably it is used
;;; for temporary variables that are bound to local evaluation results.
(defmacro with-inline-blocks (() &body body)
  `(let ((*inline-blocks* 0)
         (*temp* *temp*))
     ,@body
     (close-inline-blocks)))


;;; *LAST-LABEL* holds the label# of the last used label. This is used by the
;;; code generator to avoid duplicated labels in the same scope.

(defvar *last-label* 0)

;;; IBLOCK represents a destination label for a possible control transfer. An
;;; unique ID is assigned to ensure that there are no two labels of the same
;;; name. DENV captures the dynamic environment of the label, so when we jump to
;;; the label we may unwind the dynamic state (see the exit manager). USED-P is
;;; a flag is set to T when the code "jumps" to the label. -- jd 2023-11-25

(defun labelp (label)
  (typep label 'iblock))

(defun next-label (&optional name)
  (make-instance 'iblock :name name
                         :denv *unwind-exit*
                         :id (incf *last-label*)))

;;; This macro binds VAR to a point before the body unfolds. Used by TCO.
(defmacro with-loop-label ((var) &body body)
  `(let ((,var (next-label)))
     (bir-insert *bir* ,var)
     (let ((*unwind-exit* (list* ,var *unwind-exit*)))
       (wt-label ,var)
       ,@body)))

;;; This macro binds VAR to a label where forms may exit or jump.
;;; LABEL may be supplied to reuse a label when it exists.
(defmacro with-exit-label ((var &optional exit) &body body)
  (ext:with-gensyms (reuse label)
    `(let* ((,label ,exit)
            (,reuse (labelp ,label))
            (,var (if ,reuse ,label (next-label)))
            (*unwind-exit* (adjoin ,var *unwind-exit*)))
       ,@body
       ;; Fall-through. This will need to be explicit when we start moving
       ;; blocks.
       #+ (or) (wt-nl-go ,var)
       (unless ,reuse
         (bir-rewind *bir* ,var)
         (wt-label ,var)))))

(defun call-with-if-branch (test true-fun else-fun)
  (let (ue1 ue2)
    (apply #'wt-nl "if (" test) (wt ") ")
    (wt-open-brace)
    (let ((*unwind-exit* *unwind-exit*))
      (funcall true-fun)
      (setf ue1 *unwind-exit*))
    (wt-nl-close-brace)
    (wt-nl " else ")
    (wt-open-brace)
    (let ((*unwind-exit* *unwind-exit*))
      (funcall else-fun)
      (setf ue2 *unwind-exit*))
    (wt-nl-close-brace)
    (unless (equal ue1 ue2)
      (baboon :format-control "Unexpected *UNWIND-EXIT* divergence (~s ~s)."
              :format-arguments (list ue1 ue2)))
    (setf *unwind-exit* ue1)))

(defmacro with-if-branch (test true-form else-form)
  `(call-with-if-branch (list ,@test)
                        (lambda () ,true-form)
                        (lambda () ,else-form)))


;;; This macro estabilishes a frame to handle dynamic escapes like GO, THROW and
;;; RETURN-FROM to intercept the control and eval UNWIND-PROTECT cleanup forms.
;;; ecl_frs_pop is emited by the exit manager or the caller. -- jd 2023-11-19
(defmacro with-unwind-frame ((tag) handler-form &body body)
  `(let ((*unwind-exit* (list* 'FRAME *unwind-exit*)))
     (open-inline-block)
     (wt-nl "ecl_frs_push(cl_env_copy," ,tag ");")
     (wt-nl "if (__ecl_frs_push_result!=0) {")
     ,handler-form
     ,@(when body
         `((wt-nl "} else {")
           ,@body))
     (wt-nl "}")
     (close-inline-block)))

(defmacro with-stack-frame ((var) &body body)
  (ext:with-gensyms (hlp)
    `(progn
       (open-inline-block)
       (let* ((,var "_ecl_inner_frame")
              (,hlp "_ecl_inner_frame_aux")
              (*unwind-exit* (list* (list 'STACK ,var) *unwind-exit*)))
         (wt-nl "ecl_object " ,hlp ";")
         (wt-nl *volatile* "cl_object " ,var
                "=ecl_stack_frame_open(cl_env_copy,(cl_object)&" ,hlp ",0);")
         ,@body)
       (close-inline-block))))


;;; Local variable debugging support. Shared by C2LET and C2LAMBDA-EXPR.

(defun locative-type-from-var-kind (kind)
  (cdr (assoc kind
              '((:object . "_ecl_object_loc")
                (:fixnum . "_ecl_fixnum_loc")
                (:char . "_ecl_base_char_loc")
                (:float . "_ecl_float_loc")
                (:double . "_ecl_double_loc")
                (:long-double . "_ecl_long_double_loc")
                (:csfloat . "_ecl_csfloat_loc")
                (:cdfloat . "_ecl_cdfloat_loc")
                (:clfloat . "_ecl_clfloat_loc")
                #+sse2 (:int-sse-pack . "_ecl_int_sse_pack_loc")
                #+sse2 (:float-sse-pack . "_ecl_float_sse_pack_loc")
                #+sse2 (:double-sse-pack . "_ecl_double_sse_pack_loc")
                ((special global closure lexical) . NIL)))))

(defun debug-lexical-env-vars (vars)
  ;; Filter out variables that we know how to store in the debug information
  ;; table. This excludes among other things closures and special variables.
  (and (policy-debug-variable-bindings)
       (remove-if-not #'locative-type-from-var-kind vars)))
