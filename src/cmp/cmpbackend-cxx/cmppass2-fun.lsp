;;;;
;;;;  Copyright (c) 1984, Taiichi Yuasa and Masami Hagiya
;;;;  Copyright (c) 1990, Giuseppe Attardi
;;;;  Copyright (c) 2010, Juan Jose Garcia-Ripoll
;;;;  Copyright (c) 2021, Daniel Kochmański
;;;;
;;;;    See file 'LICENSE' for the copyright details.
;;;;

(in-package #:compiler)

(defun c2locals (c1form funs body labelsp
                 &aux (*inline-blocks* 0))
  (declare (ignore c1form labelsp))
  (with-lexical-scope ()
    ;; create location for each function which is returned, either in lexical:
    (loop with env-grows = nil
          with closed-vars = '()
          for fun in funs
          for var = (fun-var fun)
          when (plusp (var-ref var))
            do (case (var-kind var)
                 ((lexical closure)
                  (push var closed-vars)
                  (unless env-grows
                    (setq env-grows (var-ref-ccb var))))
                 (otherwise
                  (c2bind-loc var (next-lcl var))))
          finally
             ;; if we have closed variables
             (when (env-grows env-grows)
               (wt-grow-env (next-env-lvl)))
             ;; bind closed locations because of possible circularities
             (loop for var in closed-vars
                   do (c2bind-loc var *vv-nil*)))
    ;; create the functions:
    (map nil #'update-function-env funs)
    ;; - then assign to it
    (loop for fun in funs
          for var = (fun-var fun)
          when (plusp (var-ref var))
            do (set-loc var (list 'MAKE-CCLOSURE fun)))
    (c2expr body))
  (close-inline-blocks))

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

;;; C2LAMBDA-EXPR is responsible for generating IR for binding arguments from
;;; the lambda list: parse-required-args, parse-optional-args, parse-remainder
;;; and parse-keyword-args. Instructions are devised so that it is possible to
;;; expand to both BCMP and CCMP. IR The result looks something like this:
;;;
;;; ---- Required arguments --------------------------------
;;;
;;; ir-check-narg min max
;;; ir-req var 0
;;; ir-req var 1
;;; (...)
;;;
;;; ---- Optional arguments --------------------------------
;;;
;;; ir-parse-opt flag idx LSUP LDEF
;;;    LSUP: ir-opt var idx
;;;    LDEF: c2bind var init
;;; join
;;; c2test var test
;;; (...)
;;;
;;; ---- Remaining arguments (bind rest, fill keys[]) ------
;;;
;;; ir-parse-remainder rest allow-other-keys
;;;
;;; ---- Keyword arguments ---------------------------------
;;;
;;; ir-parse-key flag idx LSUP LDEF
;;;    LSUP: ir-key var idx
;;;    LDEF: c2bind var init
;;; join
;;; c2test var test
;;; (...)
;;;
;;; --------------------------------------------------------
;;; c2lambda-body body
;;;

(defun c2lambda-expr (fun lambda-list body
                      &aux
                        ;; function properties
                        (cfun (fun-cfun fun))
                        (required-lcls (fun-required-lcls fun))
                        (c-compatible-variadic-signature (fun-c-compatible-variadic-signature fun))
                        ;; destructured lambda list
                        (requireds (first lambda-list))
                        (optionals (second lambda-list))
                        (rest (third lambda-list))
                        (key-flag (fourth lambda-list))
                        (keywords (fifth lambda-list))
                        (allow-other-keys (sixth lambda-list))
                        ;; handler variables and flags
                        (nreq (length requireds))
                        (nopt (/ (length optionals) 3))
                        (nkey (/ (length keywords) 4))
                        (varargs (or optionals rest key-flag allow-other-keys
                                     (and c-compatible-variadic-signature requireds)))
                        simple-varargs
                        rest-aux
                        ;; compiler state
                        (*permanent-data* t)
                        (*unwind-exit* *unwind-exit*)
                        (*env* *env*)
                        (*inline-blocks* 0)
                        (arg-idx 0))
  (declare (fixnum nreq nkey))

  (when (and (policy-check-nargs)
             (fun-needs-narg fun))
    (if (or rest key-flag allow-other-keys)
        (ir-check-narg fun nreq nil)
        (ir-check-narg fun nreq (+ nreq nopt))))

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

  ;; Dont create REST when not used.
  (when (and rest (< (var-ref rest) 1)
             (not (eq (var-kind rest) 'SPECIAL)))
    (setq rest nil))

  ;; Create a local &rest variable when necessary.
  (when rest
    (if (local-var-p rest)
        (progn
          (setf (var-loc rest) (next-lcl rest))
          (setf rest-aux rest))
        (setf rest-aux (make-lcl-var))))

  ;; FIXME opening frame and seeting :VA-CONVENTION belongs to T3FUNCTION.
  ;; Declare and assign the variable arguments pointer
  (when varargs
    (let ((last-variable (cond ((and required-lcls (not c-compatible-variadic-signature))
                                (first (last required-lcls)))
                               ((eq (fun-closure fun) 'LEXICAL)
                                (format nil "lex~D" (1- *level*)))
                               (t "narg")))
          (nreq* (if c-compatible-variadic-signature 0 nreq)))
      (if (setq simple-varargs (and (not (or rest key-flag allow-other-keys))
                                    (<= (+ nreq nopt) si:c-arguments-limit)))
          (wt-nl "va_list args; va_start(args," last-variable ");")
          (wt-nl "ecl_va_list args; ecl_va_start(args," last-variable ",narg," nreq* ");"))))
  ;; This is used by IR-REQ and IR-OPT.
  (set-bir-parameter *bir* :va-convention (if simple-varargs :va-arg :cl-arg))

  ;; Bind required arguments.
  (loop for req in requireds
        do (ir-req req arg-idx)
           (incf arg-idx))

  ;; Bind optional parameters as long as there remain arguments.
  (loop with lcl = (if simple-varargs 'VA-ARG 'CL-VA-ARG)
        with supplied-p-var = (make-temp-var)
        with idx = (make-lcl-var :host-type :int)
        with type-check-forms = (fun-optional-type-check-forms fun)
          initially (set-loc idx nreq)
        for (var init flag) on optionals by #'cdddr
        for test = (pop type-check-forms)
        do (wt-nl supplied-p-var " = ((" idx "++)< narg) ? ECL_T : ECL_NIL;")
           (with-if-branch ("Null(" supplied-p-var ")")
             (c2bind-init var init)
             (c2bind-loc var lcl))
           (when test (c2expr* test))
           (when flag (c2bind-loc flag supplied-p-var)))

  ;; Parse REST args (binds REST and assigns KEYVARS[]).
  (when (or rest key-flag allow-other-keys)
    (cond ((not (or key-flag allow-other-keys))
           (wt-nl rest-aux " = cl_grab_rest_args(args);"))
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
               (wt ",(cl_object*)&" rest-aux)
               (wt ",NULL"))
           (if allow-other-keys
               (wt ",TRUE);")
               (wt ",FALSE);"))))
    (when rest
      (c2bind-loc rest rest-aux)))

  (when varargs
    (wt-nl (if simple-varargs "va_end(args);" "ecl_va_end(args);")))

  ;; Bind keywords.
  ;; Keys are bound from a variable assigned while binding &rest parameters.
  (loop with type-check-forms = (fun-keyword-type-check-forms fun)
        with supplied-p-var = (make-temp-var)
        for i from 0
        for (key var init flag) on keywords by #'cddddr
        for test = (pop type-check-forms)
        collect key into all-kwd
        do (wt-nl supplied-p-var "=" `(KEYVARS ,(+ nkey i)) ";")
           (if (and (eq (c1form-name init) 'LOCATION)
                    (eq (c1form-arg 0 init) *vv-nil*))
               ;; keyvars[i] is ECL_NIL when parameter is not supplied.
               (c2bind-loc var `(KEYVARS ,i))
               (with-if-branch ("Null(" supplied-p-var ")")
                 (c2bind-init var init)
                 (c2bind-loc var `(KEYVARS ,i))))
           (when test (c2expr* test))
           (when flag (c2bind-loc flag supplied-p-var))
        finally
           (when all-kwd
             (wt-nl-h "#define " cfun "keys (&" (add-keywords all-kwd) ")")
             (wt-nl-close-brace)))

  ;; Now the parameters are ready, after all!

  (let* ((fdesc (or (fun-description fun)
                    (fun-name fun)))
         (fname-in-ihs-p (or (policy-debug-variable-bindings)
                             (and (policy-debug-ihs-frame)
                                  fdesc))))

    (when fname-in-ihs-p
      (setf *ihs-used-p* t)
      (push 'IHS *unwind-exit*)
      (ir-push-fun-ihs (get-object fdesc :test #'equal)
                       (debug-lexical-env-vars (reverse requireds))))


    (if *tail-recursion-info*
        (with-loop-label (*tail-recursion-mark*)
          (c2expr body))
        (c2expr body))

    (when fname-in-ihs-p
      (ir-pop-fun-ihs fdesc)))

  (close-inline-blocks))
