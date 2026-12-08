
;;; 
;;; CMPBIND binding manager
;;; 
;;; The binding manager is responsible for assigning variables locations and for
;;; associating values with variables.
;;;

(in-package "COMPILER")

;;; bind must be called for each variable in a lambda or let, once the value
;;; to be bound has been placed in loc.
;;; bind takes care of setting var-loc.

(defun bind (loc var)
  ;; LOC can be either (PAR n), (LCL n), 'VA-ARGS, (KEYVARS n), (CAR n), a
  ;; constant, or (VAR var) from a let binding. ; ccb
  (declare (type var var))
  (case (var-kind var)
    ((SPECIAL GLOBAL)
     ;; Optimize the case (let ((*special-var* *special-var*)) ...)
     (cond ((and (var-p loc)
                 (member (var-kind loc) '(global special))
                 (eq (var-name loc) (var-name var)))
            (wt-nl "ecl_bds_push(cl_env_copy," (var-loc var) ");"))
           (t
            (wt-nl "ecl_bds_bind(cl_env_copy," (var-loc var) ","
                   (coerce-loc :object loc) ");")))
     (push 'BDS-BIND *unwind-exit*)
     (wt-comment (var-name var)))
    (CLOSURE
     (let ((var-loc (var-loc var)))
       (unless (typep var-loc 'fixnum)
         ;; first binding: assign location
         (setq var-loc (next-env))
         (setf (var-loc var) var-loc))
       (when (zerop var-loc)
         (wt-nl "env" *env-lvl* " = ECL_NIL;"))
       (wt-nl "CLV" var-loc " = env" *env-lvl*
              " = CONS(" (coerce-loc :object loc) ",env" *env-lvl* ");")
       (wt-comment (var-name var))))
    (LEXICAL
     (let ((var-loc (var-loc var)))
       (unless (consp var-loc)
         ;; first binding: assign location
         (setq var-loc (next-lex))
         (setf (var-loc var) var-loc))
       (wt-nl) (wt-lex var-loc) (wt " = " (coerce-loc :object loc) ";"))
     (wt-comment (var-name var)))
    (t
     (cond ((not (eq (var-loc var) 'OBJECT))
            ;; already has location (e.g. optional in lambda list)
            ;; check they are not the same
            (unless (equal (var-loc var) loc)
              (wt-nl var " = " (coerce-loc (var-host-type var) loc) ";")))
           ((and (consp loc) (member (car loc) '(LCL PAR)))
            ;; set location for lambda list requireds
            (setf (var-loc var) loc))
           (t
            (baboon :format-control "bind: unexpected var-kind (~s) and loc (~s)."
                    :format-arguments (list (var-kind var) loc)))))))

;;; The operator BIND is used by SET-LOC and that implies the reversed argument
;;; order. For now we write a wrapper.
(defun c2bind-loc (var loc)
  (bind loc var))

;;; Used by let*, defmacro and lambda's &aux, &optional, &rest, &keyword
(defun c2bind-init (var form)
  (case (c1form-name form)
    (LOCATION (bind (c1form-arg 0 form) var))
    (VARIABLE (bind (c1form-arg 0 form) var))
    (t (let ((kind (var-kind var)))
         (if (member kind '(CLOSURE LEXICAL SPECIAL GLOBAL))
             ;; Binding these variables is complicated and involves lexical
             ;; environments, global environments, etc. If we use `(BIND var)
             ;; as destination, BIND might receive the wrong environment.
             (let ((*destination* (make-temp-var)))
               (c2expr* form)
               (bind *destination* var))
             ;; The simple case of a variable which is local to a function.
             (let ((*destination* `(BIND ,var)))
               (c2expr* form)))))))
