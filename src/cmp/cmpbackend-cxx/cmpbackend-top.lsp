(in-package  "COMPILER")

(defun compiler-pass/generate-cxx (c-stream h-stream data-stream init-name source)
  (let ((*compiler-output1* c-stream)
        (*compiler-output2* h-stream))
    (with-cxx-env ()
      ;; After this step we still can add new objects, but objects that are
      ;; already stored in VV or VVtemp must not change the location.
      (optimize-cxx-data)
      ;; Construct CFG.
      (setq *compiler-phase* 't2)
      (t2entry-fun)
      (loop with functions = (functions *module*)
            for i from 0
            ;; Compiling the function can extend the vector with new funtions
            ;; that are local (FLET, LABELS and LAMBDA).
            until (= i (length functions))
            do (t2function (aref functions i)))
      ;; Print CXX src.
      (setq *compiler-phase* 't3)
      (emit-cxx c-stream h-stream data-stream init-name source))))

;;; FIXME the entry function should have an instance of the structure FUN or
;;; something variation of it.
(defun t2entry-fun ()
  (with-bir-env (:env 0 :level 0 :volatile "volatile ")
    (setf (entry-bir *module*) *bir*)
    (let ((*opened-c-braces* 2))
      (setf (bir-cbody *bir*)
            (with-output-to-string (*compiler-output1*)
              (terpri *compiler-output1*)
              (wt-comment-nl "MAKE-LOAD-FORMs")
              (map-make-load-nodes #'t2expr)
              (wt-comment-nl "TOP-LEVEL-FORMs")
              (map-top-level-nodes #'t2expr))))))

(defun t2function (fun)
  (declare (type fun fun))
  (with-c1form-env (lambda-expr (fun-lambda fun))
    (with-bir-env (:env (fun-env fun)
                   :level (fun-lexical-levels fun)
                   :volatile (c1form-volatile* lambda-expr))
      (setf (fun-bir fun) *bir*)
      (if (fun-c-compatible-variadic-signature fun)
          (setf (fun-required-lcls fun) nil)
          (setf (fun-required-lcls fun) (allocate-required-lcls fun)))
      (setf (bir-cbody *bir*)
            (with-output-to-string (*compiler-output1*)
              (let* ((lambda-expr (fun-lambda fun))
                     (lambda-list (c1form-arg 0 lambda-expr))
                     (lambda-body (c1form-arg 2 lambda-expr))
                     (*tail-recursion-info* (compute-tail-recursion-info fun lambda-list))
                     (*tail-recursion-mark* nil))
                (c2lambda-expr fun lambda-list lambda-body)))))))

(defun allocate-required-lcls (fun)
  ;; Required LCLs are parameters that are declared in the function signature.
  ;; When the variable type agrees, then we can set its location directly to the
  ;; parameter, otherwise the parameter is a separate variable that is coerced
  ;; to the unboxed type.
  (loop with lambda-list = (c1form-arg 0 (fun-lambda fun))
        repeat si::c-arguments-limit
        for arg in (car lambda-list)
        if (eq (local-var-p arg) :object)
          ;; Variable directly bound to the parameter.
          collect (setf (var-loc arg) (next-par arg))
        else
          ;; Variable is bound to (COERCE parameter).
          collect (var-loc (make-par-var))))

(defun compute-tail-recursion-info (fun lambda-list)
  (destructuring-bind (requireds optionals rest key-flag keywords allow-other-keys)
      lambda-list
    (declare (ignore keywords allow-other-keys))
    (if (or (some #'var-ref-ccb requireds) ;no requireds in closure
            (not (null optionals))         ;no optional parameters
            (not (null rest))              ;no rest parameter
            (not (null key-flag)))         ;no keywords
        nil
        (list* fun requireds))))

(defun fun-c-compatible-variadic-signature (fun)
  ;; Returns true if we need to generate a signature of the form
  ;; `cl_object f(cl_narg narg, ...)`
  (and *c-compatible-variadic-dispatch*
       (fun-needs-narg fun)
       ;; local functions or lexical closures are never called via a
       ;; function pointer
       (not (eq (fun-closure fun) 'LEXICAL))
       (not (fun-no-entry fun))
       ;; exported functions need to keep their signature to not break
       ;; the external API
       (not (fun-exported fun))))


(defun emit-cxx (c-stream h-stream data-stream init-name source)
  (declare (si::c-local))
  (wt-print-header source)
  (wt-nl1 "#include " *cmpinclude*)
  (ctop-write init-name (pathname h-stream) (pathname data-stream))
  (terpri *compiler-output1*)
  (terpri *compiler-output2*)
  (data-c-dump data-stream))

;;; Helpers

(defun fun-closure-variables (fun)
  (sort (remove-if
         #'(lambda (x)
             (or
              ;; non closure variable
              (not (ref-ref-ccb x))
              ;; special variable
              (eq (var-kind x) 'special)
              ;; not actually referenced
              (and (not (var-referenced-in-form x (fun-lambda fun)))
                   (not (var-changed-in-form x (fun-lambda fun))))
              ;; parameter of this closure
              ;; (not yet bound, therefore var-loc is OBJECT)
              (eq (var-loc x) 'OBJECT)))
         (fun-referenced-vars fun))
        #'>
        :key #'var-loc))

(defun fun-lexical-levels (fun)
  (if (eq (fun-closure fun) 'LEXICAL)
      (fun-level fun)
      0))

;;; Number of fixed arguments for fun. If both variadic and ordinary entrypoints
;;; exist, return the number of fixed arguments for the variadic entrypoint.
;;; This may differ from the number of required parameters of the corresponding
;;; Lisp function if we are generating a C compatible variadic signature.
(defun fun-fixed-narg-main-entrypoint (fun)
  (when (and *c-compatible-variadic-dispatch*
             (or (fun-variadic-entrypoint fun) (fun-c-compatible-variadic-signature fun)))
    (return-from fun-fixed-narg-main-entrypoint 0))
  (min (fun-minarg fun) si:c-arguments-limit))

;;; Emitters
(defun ctop-write (init-name h-pathname data-pathname &aux top-output-string)
  (wt-nl "#include \"" (brief-namestring h-pathname) "\"")
  (wt-nl-h "#ifdef __cplusplus")
  (wt-nl-h "extern \"C\" {")
  (wt-nl-h "#endif")
  ;; Emit functions.
  (map nil #'t3function (functions *module*))
  ;; Declarations in h-file.
  (wt-nl-h "static cl_object Cblock;")
  (let ((num-objects (data-size)))
    (if (zerop num-objects)
        (progn
          (wt-nl-h "#undef ECL_DYNAMIC_VV")
          (wt-nl-h "#define compiler_data_text 0")
          (wt-nl-h "#define VM 0")
          (wt-nl-h "#define VMtemp 0")
          (wt-nl-h "#define VV NULL"))
        (progn
          (wt-nl-h "#define VM " (data-permanent-storage-size))
          (wt-nl-h "#define VMtemp "  (data-temporary-storage-size))
          ;; VV might be needed by functions in CLINES.
          (wt-nl-h "# ifdef ECL_DYNAMIC_VV")
          (wt-nl-h "static cl_object *VV;")
          (wt-nl-h "# else")
          (wt-nl-h "static cl_object VV[VM];")
          (wt-nl-h "# endif"))))
  ;;
  (wt-nl-h "#define ECL_DEFINE_SETF_FUNCTIONS ")
  (loop for (name setf-vv name-vv) in *setf-definitions*
        do (wt-h #\\ #\Newline setf-vv "=ecl_setf_definition(" name-vv ",ECL_T);"))

  (wt-nl-h "#ifdef __cplusplus")
  (wt-nl-h "}")
  (wt-nl-h "#endif")

  (unless (null *static-constants*)
    (wt-nl-h "/*")
    (wt-nl-h " * Statically defined constants")
    (wt-nl-h " */")
    (loop for (value vv builder) in (reverse *static-constants*)
          do (terpri *compiler-output2*)
          do (funcall builder (vv-location vv) value *compiler-output2*)))

  (output-cfuns *compiler-output2*)
  (output-clines *compiler-output2*)

  ;;; Callbacks
  (ext:when-let ((callbacks (callbacks *module*)))
    (wt-nl-h "#include <ecl/internal.h>")
    (map nil #'t3callback callbacks))

  (wt-nl "#include \"" (brief-namestring data-pathname) "\"")
  (wt-nl "#ifdef __cplusplus")
  (wt-nl "extern \"C\"")
  (wt-nl "#endif")
  ;; Emit the initialization function.
  (wt-comment-nl "Initialiation function")
  (t3entry-fun init-name))

(defun output-cfuns (stream)
  (let ((n-cfuns (length *global-cfuns-array*)))
    (wt-nl-h "/*")
    (wt-nl-h " * Exported Lisp functions")
    (wt-nl-h " */")
    (wt-nl-h "#define compiler_cfuns_size " n-cfuns)
    (if (zerop n-cfuns)
        (wt-nl-h "#define compiler_cfuns NULL")
        (progn
          (format stream "~%static const struct ecl_cfunfixed compiler_cfuns[] = {~
~%~t/*t,m,narg,padding,name=function-location,block=name-location,entry,entry_fixed,file,file_position*/")
          (loop for (loc fname-loc fun) in (nreverse *global-cfuns-array*)
                do (let* ((variadic-entrypoint (fun-variadic-entrypoint-cfun fun))
                          (cfun (or variadic-entrypoint (fun-cfun fun)))
                          (needs-narg (or variadic-entrypoint (fun-needs-narg fun)))
                          (narg (fun-fixed-narg-main-entrypoint fun)))
                     (format stream "~%{~A,0,~D,0,ecl_make_fixnum(~D),ecl_make_fixnum(~D),(cl_objectfn)~A,NULL,ECL_NIL,ecl_make_fixnum(~D)},"
                             (if needs-narg "t_cfun" "t_cfunfixed")
                             narg
                             (vv-location loc)
                             (vv-location fname-loc)
                             cfun
                             (fun-file-position fun))))
          (format stream "~%};")))))

(defun wt-print-header (source)
  (wt-comment-nl "Compiler: ~A ~A" (lisp-implementation-type) (lisp-implementation-version))
  #-ecl-min
  (multiple-value-bind (second minute hour day month year)
      (get-decoded-time)
    (declare (ignore second))
    (wt-comment-nl "Date: ~D/~D/~D ~2,'0D:~2,'0D (yyyy/mm/dd)" year month day hour minute)
    (wt-comment-nl "Machine: ~A ~A ~A" (software-type) (software-version) (machine-type)))
  (wt-comment-nl "Source: ~A" source))

(defun wt-install-function (fname fun macro-p)
  (with-inline-blocks ()
    (let ((loc (data-empty-loc*)))
      (push (list loc fname fun) *global-cfuns-array*)
      ;; FIXME! Look at C2LOCALS!
      (update-function-env fun)
      (if macro-p
          (wt-nl "ecl_cmp_defmacro(" loc ");")
          (wt-nl "ecl_cmp_defun(" loc ");"))
      (wt-comment (loc-immediate-value fname)))))

(defun wt-function-locals (fun)
  ;; FIXME! Are we careful enough with temporary variables that
  ;; we need not make them volatile?
  (when (plusp *max-temp*)
    (wt-nl "cl_object ")
    (dotimes (i *max-temp*)
      (wt "T" i)
      (unless (= (1+ i) *max-temp*) (wt ", ")))
    (wt ";"))

  (maphash (lambda (ctype locs)
             (wt-nl (host-type->c-name ctype) " " *volatile*)
             (loop for loc in locs
                   for comma = "" then ", "
                   do (wt comma loc)
                   finally (wt ";")))
           *all-lcl*)

  (when *ihs-used-p*
    (wt-nl "struct ecl_ihs_frame ihs;")
    (wt-nl "const cl_object _ecl_debug_env = ECL_NIL;"))

  ;; There should be no need to mark lex as volatile, since we
  ;; are going to pass pointers of this array around and the compiler
  ;; should definitely keep this in memory.
  (when (plusp *max-lex*)
    (wt-nl "volatile cl_object lex" *level* "[" *max-lex* "];"))

  (unless (and fun (eq (fun-closure fun) 'CLOSURE))
    (wt-nl "cl_object " *volatile* "env0 = ECL_NIL;"))

  (when (plusp *max-env-lvl*)
    (loop for i from 1 upto *max-env-lvl*
          do (wt "cl_object " *volatile* "env" i ";")))

  (when (plusp *max-env*)
    ;; Closure structure has to be marked volatile or else GCC may
    ;; optimize away writes into it because it does not know it shared
    ;; with the rest of the world.
    (when *aux-closure*
      (wt-nl "volatile struct ecl_cclosure aux_closure;"))

    (wt-nl "cl_object " *volatile*)
    (loop for i from 0 below *max-env*
          for comma = "" then ", "
          do (wt comma "CLV" i)
          finally (wt ";"))))

(defun wt-function-closure-scan (fun)
  (let ((clv-used (fun-closure-variables fun)))
    (wt-nl "/* Scanning closure data ... */")
    (do ((n (1- (fun-env fun)) (1- n))
         (bs clv-used)
         (first t nil))
        ((or (minusp n) (null bs)))
      (if first
          (wt-nl "CLV" n " = env0;")
          (wt-nl "CLV" n " = _ecl_cdr(CLV" (1+ n) ");"))
      (when (= n (var-loc (first bs)))
        (wt-comment (var-name (first clv-used)))
        (pop clv-used)))
    (wt-nl-open-brace)
    (wt " /* ... closure scanning finished */")))

(defun wt-function-prologue (fun)
  (wt-function-locals fun)
  (wt-nl "const cl_env_ptr cl_env_copy = ecl_process_env();")
  (when (eq (fun-closure fun) 'CLOSURE)
    (wt-nl "cl_object " *volatile* "env0 = cl_env_copy->function->cclosure.env;"))
  (wt-nl "cl_object " *volatile* "value0;")
  (when (policy-check-stack-overflow)
    (wt-nl "ecl_cs_check(cl_env_copy,value0);"))
  (wt-function-closure-scan fun))

;;; Entry function
(defun t3entry-fun (name)
  (let* ((bir (entry-bir *module*))
         (cbody (bir-cbody bir)))
    (destructuring-bind (*volatile* *level* *ihs-used-p* *aux-closure*
                         *par* *lcl* *all-lcl*
                         *temp* *max-temp*
                         *lex* *max-lex*
                         *env-lvl* *max-env-lvl*
                         *env* *max-env*)
        (bir-cvars bir)
      (wt-nl "ECL_DLLEXPORT void " name "(cl_object flag)")
      (wt-nl-open-brace)
      (wt-nl "const cl_env_ptr cl_env_copy = ecl_process_env();")
      (wt-nl "cl_object value0;")
      (wt-nl "cl_object *VVtemp;")

      (wt-nl "if (flag != OBJNULL){")
      (wt-nl "Cblock = flag;")
      (wt-nl "#ifndef ECL_DYNAMIC_VV")
      (wt-nl "flag->cblock.data = VV;")
      (wt-nl "#endif")
      (when *self-destructing-fasl*
        (wt-nl "flag->cblock.self_destruct=1;"))
      (wt-nl "flag->cblock.data_size = VM;")
      (wt-nl "flag->cblock.temp_data_size = VMtemp;")
      (wt-nl "flag->cblock.data_text = compiler_data_text;")
      (wt-nl "flag->cblock.cfuns_size = compiler_cfuns_size;")
      (wt-nl "flag->cblock.cfuns = compiler_cfuns;")
      (when ext:*source-location*
        (wt-nl "flag->cblock.source = ecl_make_constant_base_string(\""
               (namestring (car ext:*source-location*)) "\",-1);"))
      (wt-nl "return;}")
      (wt-nl "#ifdef ECL_DYNAMIC_VV")
      (wt-nl "VV = Cblock->cblock.data;")
      (wt-nl "#endif")
      ;; With this we ensure creating a constant with the tag
      ;; and the initialization function
      (wt-nl "Cblock->cblock.data_text = (const cl_object *)\"" (init-name-tag name) "\";")
      (wt-nl "VVtemp = Cblock->cblock.temp_data;")
      (wt-nl "ECL_DEFINE_SETF_FUNCTIONS")
      ;; We save the C body of the statement, indented, just in case we need to
      ;; add a {} section with the environment variables.
      (if (or (plusp *max-lex*)
              (plusp *max-temp*)
              (plusp *max-env*)
              (plusp *lcl*)
              *ihs-used-p*)
          (with-inline-blocks ()
            (open-inline-block)
            (wt-function-locals nil)
            (write-sequence cbody *compiler-output1*))
          (write-sequence cbody *compiler-output1*))
      ;; We process top-level forms before functions to update their
      ;; environments. Then we emit functions before top level forms.
      (wt-nl-close-many-braces 0))))

;;; Functions
(defun t3function (fun)
  (declare (type fun fun))
  ;; Compiler note about compiling this function
  (when *compile-print*
    (ext:when-let ((name (or (fun-name fun) (fun-description fun))))
      (format t "~&;;; Emitting code for ~s.~%" name)))
  (let* ((bir (fun-bir fun))
         (cbody (bir-cbody bir)))
    (destructuring-bind (*volatile* *level* *ihs-used-p* *aux-closure*
                         *par* *lcl* *all-lcl*
                         *temp* *max-temp*
                         *lex* *max-lex*
                         *env-lvl* *max-env-lvl*
                         *env* *max-env*)
        (bir-cvars bir)
      (t3function-declaration fun)
      (wt-nl-open-brace)
      (wt-function-prologue fun)
      (write-sequence cbody *compiler-output1*)
      (wt-nl-close-many-braces 0)
      (when (fun-variadic-entrypoint fun)
        (t3function-variadic-entrypoint fun)))))

(defun t3function-declaration (fun)
  (declare (type fun fun))
  (wt-comment-nl (cond ((fun-global fun) "function definition for ~a")
                       ((eq (fun-closure fun) 'CLOSURE) "closure ~a")
                       (t "local function ~a"))
                 (or (fun-name fun) (fun-description fun) 'CLOSURE))
  (let* ((lambda-expr (fun-lambda fun))
         (cmp-env (c1form-env lambda-expr)))
    (wt-comment-nl "optimize speed ~D, debug ~D, space ~D, safety ~D "
                   (cmp-env-optimization 'speed cmp-env)
                   (cmp-env-optimization 'debug cmp-env)
                   (cmp-env-optimization 'space cmp-env)
                   (cmp-env-optimization 'safety cmp-env))
    (t3function-header fun (fun-cfun fun) (fun-needs-narg fun)
                       (fun-required-lcls fun)))
  t)

(defun t3function-header (fun cfun needs-narg required-lcls)
  (let* ((comma ""))
    (cond ((fun-exported fun)
           (wt-nl-h "ECL_DLLEXPORT cl_object " cfun "(")
           (wt-nl "cl_object " cfun "("))
          (t
           (wt-nl-h "static cl_object " cfun "(")
           (wt-nl "static cl_object " cfun "(")))
    (when needs-narg
      (wt-h *volatile* "cl_narg")
      (wt *volatile* "cl_narg narg")
      (setf comma ", "))
    (dotimes (n (fun-lexical-levels fun))
      (wt-h comma "volatile cl_object  *")
      (wt comma "volatile cl_object *lex" n)
      (setf comma ", "))
    (dolist (lcl required-lcls)
      (wt-h comma "cl_object " *volatile*)
      (wt comma "cl_object " *volatile* lcl)
      (setf comma ", "))
    (when needs-narg
      (wt-h ", ...")
      (wt ", ..."))
    (wt-h ");")
    (wt ")")))

;;; Callbacks
(defun t3callback (cbk)
  (with-bir-env (:env 0 :level 0 :volatile "volatile ")
    (setf (cbk-bir cbk) *bir*)
    (let ((lisp-name (cbk-name cbk))
          (c-name (cbk-c-name cbk))
          (c-name-constant (cbk-c-name-constant cbk))
          (return-type (cbk-return-type cbk))
          (return-type-code (cbk-return-type-code cbk))
          (arg-types (cbk-arg-types cbk))
          (arg-type-constants (cbk-arg-type-constants cbk))
          (call-type (cbk-call-type cbk))
          (return-p t))
      (declare (ignore lisp-name))
      (when (eql return-type :void)
        (setf return-p nil))
      (let ((return-type-name (host-type->c-name (ffi::%convert-to-arg-type return-type)))
            (vars (loop for n from 0 below (length arg-types)
                        collect (format nil "var~d" n)))
            (fmod (case call-type
                    ((:cdecl :default) "")
                    (:stdcall "__stdcall ")
                    (t (cmperr "DEFCALLBACK does not support ~A as calling convention"
                               call-type)))))
        (wt-nl-h "static " return-type-name " " fmod c-name "(")
        (wt-nl1  "static " return-type-name " " fmod c-name "(")
        (loop with comma = ""
              for var in vars
              for type in arg-types
              for arg-type-name = (host-type->c-name (ffi::%convert-to-arg-type type))
              do (wt-h comma arg-type-name " " var)
                 (wt   comma arg-type-name " " var)
                 (setf comma ","))
        (wt ")")
        (wt-h ");")
        (with-inline-blocks ()
          (open-inline-block)
          (when return-p
            (wt-nl return-type-name " output;"))
          (wt-nl "const cl_env_ptr cl_env_copy = ecl_process_env();")
          (wt-nl "cl_object aux;")
          (with-stack-frame (frame)
            (loop for var in vars
                  and type in arg-types
                  and ct in arg-type-constants
                  do (wt-nl "ecl_stack_frame_push(" frame "," `(ffi-data-ref ,var ,ct) ");"))
            (wt-nl "aux = ecl_apply_from_stack_frame(" frame ","
                   "ecl_fdefinition(" c-name-constant "));")
            ;; No UNWIND-EXIT, so we must close the frame manually.
            (wt-nl "ecl_stack_frame_close(" frame ");"))
          (when return-p
            (set-loc `(ffi-data-ref "output" ,return-type-code) "aux")
            (wt-nl "return output;")))))))

;;; Variadic entrypoints
;;;
;;; For functions which only take required arguments, we can generate
;;; an entrypoint with variadic signature and narg parameter. This
;;; entrypoint checks the number of arguments and then calls the
;;; entrypoint without narg parameter. Callers using direct C calls
;;; can then skip the check for the number of parameters. If no direct
;;; C calls exist, the C compiler will usually inline the fixed
;;; entrypoint and thus optimize away the overhead that this method
;;; incurs over only generating a variadic entrypoint.
;;;
(defun fun-variadic-entrypoint (fun)
  (let ((result (fun-variadic-entrypoint-cfun fun)))
    (if (not (eq result :unknown))
        result
        (setf (fun-variadic-entrypoint-cfun fun)
              (and (policy-inline-nargs-check)
                   (not (fun-no-entry fun))
                   (not (fun-needs-narg fun))
                   ;; lexical closures will never be called via a
                   ;; variadic entrypoint, no need to create one
                   (not (eq (fun-closure fun) 'lexical))
                   (concatenate 'string (fun-cfun fun) "_va"))))))

(defun t3function-variadic-entrypoint (fun &aux (required-lcls '()))
  (unless *c-compatible-variadic-dispatch*
    (setf required-lcls (allocate-required-lcls fun)))
  (flet ((wt-return (args)
           (wt-nl "return ")
           (wt-call (fun-cfun fun) args)
           (wt ";")
           (wt-nl-close-many-braces 0)))
    (let ((*volatile* ""))
      (t3function-header fun (fun-variadic-entrypoint-cfun fun) t required-lcls))
    (wt-nl-open-brace)
    (wt-maybe-check-num-arguments t
                                  (fun-minarg fun)
                                  (fun-maxarg fun)
                                  (fun-name fun))
    (if (not *c-compatible-variadic-dispatch*)
        (wt-return required-lcls)
        (let ((maxargs (min (fun-maxarg fun) (1+ si:c-arguments-limit))))
          (when (plusp maxargs)
            (wt-nl "cl_object x[" maxargs "];")
            (wt-nl "va_list args; va_start(args,narg);")
            (loop for i below maxargs
                  do (wt-nl "x[" i "] = ") (wt-coerce-loc :object 'VA-ARG) (wt ";"))
            (wt-nl "va_end(args);"))
          (let ((args (loop for i below maxargs
                            collect (concatenate 'string "x[" (write-to-string i) "]"))))
            (wt-return args))))))
