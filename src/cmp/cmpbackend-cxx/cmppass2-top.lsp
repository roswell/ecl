(in-package  "COMPILER")

;;;;  CMPTOP  --  Compiler top-level.

(defun t2expr (form)
  (check-type form c1form)
  (with-c1form-env (form form)
    (let* ((name (c1form-name form))
           (args (c1form-args form))
           (dispatch (gethash name *t2-dispatch-table*)))
      (if dispatch
          (apply dispatch form args)
          (cmperr "Unhandled T2FORM found at the toplevel:~%~4I~A" form)))))

(defun t2compiler-let (c1form symbols values body)
  (declare (ignore c1form))
  (progv symbols values (c2expr body)))

(defun t2progn (c1form args)
  (declare (ignore c1form))
  (mapc #'t2expr args))

(defun t2ordinary (c1form form)
  (declare (ignore c1form))
  (with-exit-label (*exit*)
    (let ((*destination* 'TRASH))
      (c2expr form))))

(defun t2load-time-value (c1form vv-loc form)
  (declare (ignore c1form))
  (with-exit-label (*exit*)
    (let ((*destination* vv-loc))
      (c2expr form))))

(defun t2make-form (c1form vv-loc form)
  (declare (ignore c1form))
  (with-exit-label (*exit*)
    (let ((*destination* vv-loc))
      (c2expr form))))

(defun t2init-form (c1form vv-loc form)
  (declare (ignore c1form vv-loc))
  (with-exit-label (*exit*)
    (let ((*destination* 'TRASH))
      (c2expr form))))

(defun t2fset (c1form &rest args)
  (declare (ignore args))
  (t2ordinary c1form c1form))

(defun c2fset (c1form fun fname macro-p pprint c1forms)
  (declare (ignore pprint))
  (when (fun-no-entry fun)
    (wt-nl "(void)0; " (format nil "/* No entry created for ~A */" (fun-name fun)))
    ;; FIXME! Look at C2LOCALS!
    (update-function-env fun)
    (return-from c2fset))
  (if (and (not (fun-closure fun))
           (eq *destination* 'TRASH))
      (wt-install-function fname fun macro-p)
      (c2call-global c1form 'SI:FSET c1forms)))
