;;;;
;;;;  Copyright (c) 1984, Taiichi Yuasa and Masami Hagiya
;;;;  Copyright (c) 1990, Giuseppe Attardi
;;;;  Copyright (c) 2010, Juan Jose Garcia-Ripoll
;;;;  Copyright (c) 2021, Daniel Kochmański
;;;;
;;;;    See file 'LICENSE' for the copyright details.
;;;;

(in-package #:compiler)

(defun c2locals (c1form funs body labels ;; labels is T when deriving from labels
                 &aux
                   (*env* *env*)
                   (*env-lvl* *env-lvl*))
  (declare (ignore c1form labels))
  (let ((vars (loop for fun in funs
                    for var = (fun-var fun)
                    when (useful-var-p var)
                      do (vlet var)
                      and collect var)))
    ;; Update local functions and register them for emitting.
    (map nil #'update-function-env funs)
    ;; Ensure variables where we will store functions.
    (push-instruction :let-vars vars)
    ;; Assign local functions to variables.
    (push-instruction :locals funs)
    (c2expr body)
    (push-instruction :let-exit)))

(defun update-function-env (fun)
  (declare (type fun fun))
  (case (fun-closure fun)
    (CLOSURE
     (setf (fun-level fun) 0
           (fun-env fun) *env*))
    (LEXICAL
     ;; Only increase the lexical level if there have been some
     ;; new variables created. This way, the same lexical environment
     ;; can be propagated through nested FLET/LABELS.
     (setf (fun-level fun) (if (plusp *lex*) (1+ *level*) *level*)
           (fun-env fun) 0))
    (otherwise
     (setf (fun-level fun) 0
           (fun-env fun) 0)))
  (register-function fun))

#| Steps:
 1. defun creates declarations for requireds + va_alist
 2. c2lambda-expr adds declarations for:
        unboxed requireds
        lexical optionals (+ supplied-p), rest, keywords (+ supplied-p)
    Lexical optionals and keywords can be unboxed if:
        a. there is more then one reference in the body
        b. they are not referenced in closures
 3. binding is performed for:
        special or unboxed requireds
        optionals, rest, keywords
 4. the function name is optionally pushed onto the IHS when
    the caller asks for it.
|#

(defun c2lambda-expr
    (fun lambda-list body cfun fname description use-narg required-lcls closure-type
     optional-type-check-forms keyword-type-check-forms
     c-compatible-variadic-signature
     &aux (requireds (first lambda-list))
       (optionals (second lambda-list))
       (rest (third lambda-list)) rest-loc
       (key-flag (fourth lambda-list))
       (keywords (fifth lambda-list))
       (allow-other-keys (sixth lambda-list))
       (nreq (length requireds))
       (nopt (/ (length optionals) 3))
       (nkey (/ (length keywords) 4))
       (varargs (or optionals rest key-flag allow-other-keys
                    (and c-compatible-variadic-signature requireds)))
       (fname-in-ihs-p (or (policy-debug-variable-bindings)
                           (and (policy-debug-ihs-frame)
                                (or description fname))))
       simple-varargs
       (*permanent-data* t)
       (*unwind-exit* *unwind-exit*)
       (*env* *env*)
       (*inline-blocks* 0)
       (last-arg))
  (declare (fixnum nreq nkey))

  (if (and fname ;; named function
           ;; no required appears in closure,
           (dolist (var requireds t)
             (declare (type var var))
             (when (var-ref-ccb var) (return nil)))
           (null optionals)  ;; no optionals,
           (null rest)       ;; no rest parameter, and
           (null key-flag))  ;; no keywords.
    (setf *tail-recursion-info* (cons *tail-recursion-info* requireds))
    (setf *tail-recursion-info* nil))

  ;; check number of arguments
  (wt-maybe-check-num-arguments use-narg
                                nreq
                                (if (or rest key-flag allow-other-keys)
                                    nil
                                    (+ nreq nopt))
                                fname)

  ;; If the number of required arguments exceeds the number of variables we
  ;; want to pass on the C stack, we pass some of the arguments to the list
  ;; of optionals, which will eventually get passed in the lisp stack.
  (when (> nreq si::c-arguments-limit)
    (setf nopt (+ nopt (- nreq si::c-arguments-limit))
          nreq si::c-arguments-limit)
    (setf optionals (nconc (loop for var in (subseq requireds si::c-arguments-limit)
                                 nconc (list var (c1nil) NIL))
                           optionals)
          requireds (subseq requireds 0 si::c-arguments-limit)
          varargs t))

  ;; Even when C-COMPATIBLE-VARIADIC-SIGNATURE is true T3FUNCTION-HEADER assigns
  ;; FUN-REQUIRED-LCLS. When we allocate local required vars in this function,
  ;; we rely on the arity being correct.
  (unless (= nreq (length required-lcls))
    (baboon "REQUIRED arguments and REQUIRED-LCLS should have the same length."))

  ;; Dont create rest or varargs if not used.
  (when (and rest (< (var-ref rest) 1)
             (not (eq (var-kind rest) 'SPECIAL)))
    (setq rest nil
          varargs (or varargs optionals key-flag allow-other-keys)))

  ;(do)

  ;; Allocate variables (compiler bookkeeping).
  (flet ((vlet (var &optional loc)
           (when (local-var-p var)
             (vlet var loc))))
    ;; Allocate vars
    (loop for var in requireds
          for lcl in required-lcls
          if (or (unboxed-var-p var) c-compatible-variadic-signature)
            do (vlet var)
          else
            do (vlet var lcl))
    (loop for (var nil v-p) on optionals by #'cdddr
          do (vlet var)
             (when v-p (vlet v-p)))
    (when rest
      (setq rest-loc (next-lcl (var-name rest))))
    (loop for (nil var nil v-p) on keywords by #'cddddr
          do (vlet var)
             (when v-p (vlet v-p))))

  ;; Declare variables (emit C code).
  (flet ((wt-decl* (var &optional (loc (var-loc var)))
           (when (and (consp loc) (eql (car loc) 'LCL))
             (wt-nl)
             (wt (host-type->c-name (var-host-type var)) " " *volatile* loc ";"))))
    (loop for var in requireds
          ;; Don't declare args already in the function signature.
          when (or (unboxed-var-p var) c-compatible-variadic-signature)
            do (wt-decl* var))
    (loop for (var nil v-p) on optionals by #'cdddr
          do (wt-decl* var)
             (when v-p (wt-decl* v-p)))
    (when rest
      (wt-decl* rest rest-loc))
    (loop for (nil var nil v-p) on keywords by #'cddddr
          do (wt-decl* var)
             (when v-p (wt-decl* v-p))))

  ;; Declare closure and and lexical variables.
  (dolist (var (fun-local-vars fun))
    (unless (local-var-p var)
      (vlet var)))

  ;; Declare and assign the variable arguments pointer.
  (when varargs
    (flet ((last-variable ()
             (cond ((and required-lcls (not c-compatible-variadic-signature))
                    (first (last required-lcls)))
                   ((eq closure-type 'LEXICAL)
                    (format nil "lex~D" (1- *level*)))
                   (t "narg"))))
      (if (setq simple-varargs (and (not (or rest key-flag allow-other-keys))
                                    (<= (+ nreq nopt) si::c-arguments-limit)))
          (wt-nl "va_list args; va_start(args,"
                 (last-variable)
                 ");")
          (wt-nl "ecl_va_list args; ecl_va_start(args,"
                 (last-variable) ",narg,"
                 (if c-compatible-variadic-signature
                     0
                     nreq)
                 ");"))))

  ;; Bind required arguments (must go after all declarations):
  ;; - for c-compatible-variadic-signature bind locals to varargs
  ;; - for unboxed arguments produce cl_object -> unboxed cast
  (if (and varargs c-compatible-variadic-signature)
      (loop with loc = (if simple-varargs 'VA-ARG 'CL-VA-ARG)
            for req in requireds
            do (c2bind-loc req loc))
      (loop for loc in required-lcls
            for req in requireds
            do (c2bind-loc req loc)))

  (when fname-in-ihs-p
    (setf *ihs-used-p* t)
    (push 'IHS *unwind-exit*)
    (let ((fname-obj (get-object (or description fname) :test #'equal)))
      (if (policy-debug-variable-bindings)
          (push-instruction :build-debug-funenv (reverse requireds) fname-obj)
          (push-instruction :build-debug-funenv nil fname-obj))))

  ;; When binding optional and keyword parameters, we have duplicate calls to
  ;; BIND to assign default value when the argument is not present, i.e:
  ;;
  ;;   if(i>=narg) BIND
  ;;   else        BIND
  ;;
  ;; that may result in duplicate 'BDS-BIND entries in *UNWIND-EXIT* and in too
  ;; many calls bds_unwind1(). To avoid that we rebind *UNWIND-EXIT* in one
  ;; branch and discard erroneous entries.

  ;; Bind optional parameters as long as there remain arguments.
  (when optionals
    (let ((va-arg-loc (if simple-varargs 'VA-ARG 'CL-VA-ARG)))
      ;; counter for optionals
      (with-inline-blocks ()
        (open-inline-block)
        (wt-nl "int i = " nreq ";")
        (do ((opt optionals (cdddr opt))
             (type-check optional-type-check-forms (cdr type-check)))
            ((endp opt))
          (let ((var (first opt))
                (init (second opt))
                (flag (third opt)))
            (wt-nl "if (i >= narg) {")
            (let ((*opened-c-braces* (1+ *opened-c-braces*)))
              (c2bind-init var init)
              (when flag
                (c2bind-loc flag *vv-nil*)))
            (wt-nl "} else {")
            (let ((*opened-c-braces* (1+ *opened-c-braces*))
                  (*unwind-exit* *unwind-exit*))
              (wt-nl "i++;")
              (c2bind-loc var va-arg-loc)
              (when (car type-check)
                (c2expr* (car type-check)))
              (when flag
                (c2bind-loc flag *vv-t*)))
            (wt-nl "}"))))))

  (when (or rest key-flag allow-other-keys)
    (cond ((not (or key-flag allow-other-keys))
           (wt-nl rest-loc " = cl_grab_rest_args(args);"))
          (t
           (cond (keywords
                  (wt-nl-open-brace) ;; Brace [1]
                  (wt-nl "cl_object keyvars[" (* 2 nkey) "];")
                  (wt-nl "cl_parse_key(args," nkey "," cfun "keys,keyvars"))
                 (t
                  (wt-nl "cl_parse_key(args,0,NULL,NULL")))
           ;; This explicit coercion is required to remove the "volatile"
           ;; declaration on some variables.
           (if rest
               (wt ",(cl_object*)&" rest-loc)
               (wt ",NULL"))
           (if allow-other-keys
               (wt ",TRUE);")
               (wt ",FALSE);"))))
    (when rest
      (if (local-var-p rest)
          (vlet rest rest-loc)
          (c2bind-loc rest rest-loc))))

  (when varargs
    (wt-nl (if simple-varargs "va_end(args);" "ecl_va_end(args);")))

  ;;; Bind keywords.
  ;;; Keys are bound from a variable assigned while binding &rest parameters.
  (do ((kwd keywords (cddddr kwd))
       (all-kwd nil)
       (KEYVARS[i] `(KEYVARS 0))
       (i 0 (1+ i))
       (type-check keyword-type-check-forms (cdr type-check)))
      ((endp kwd)
       (when all-kwd
         (wt-nl-h "#define " cfun "keys (&" (add-keywords (nreverse all-kwd)) ")")
         (wt-nl-close-brace))) ;; Matches [1]
    (declare (fixnum i))
    (push (first kwd) all-kwd)
    (let ((key (first kwd))
          (var (second kwd))
          (init (third kwd))
          (flag (fourth kwd)))
      (cond ((and (eq (c1form-name init) 'LOCATION)
                  (eq (c1form-arg 0 init) *vv-nil*))
             ;; no initform
             ;; ECL_NIL has been set in keyvars if keyword parameter is not supplied.
             (setf (second KEYVARS[i]) i)
             (c2bind-loc var KEYVARS[i])
             (when (car type-check)
               (c2expr* (car type-check))))
            (t
             ;; with initform
             (setf (second KEYVARS[i]) (+ nkey i))
             (wt-nl "if (Null(") (wt-loc KEYVARS[i]) (wt ")) {")
             (let ((*unwind-exit* *unwind-exit*)
                   (*opened-c-braces* (1+ *opened-c-braces*)))
               (c2bind-init var init))
             (wt-nl "} else {")
             (let ((*opened-c-braces* (1+ *opened-c-braces*)))
               (setf (second KEYVARS[i]) i)
               (c2bind-loc var KEYVARS[i])
               (when (car type-check)
                 (c2expr* (car type-check))))
             (wt-nl "}")))
      (when flag
        (setf (second KEYVARS[i]) (+ nkey i))
        (c2bind-loc flag KEYVARS[i]))))
  (when *tail-recursion-info*
    (setf *tail-recursion-mark* (next-label t))
    (push *tail-recursion-mark* *unwind-exit*)
    (wt-label *tail-recursion-mark*))
  ;;; Now the parameters are ready, after all!
  (c2expr body)
  (close-inline-blocks))
