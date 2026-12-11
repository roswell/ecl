;;;
;;; CMPC-IR  Internal Representation
;;;
;;; This is the dumping place of the new IR. In the first phase we define
;;; instructions along with the C expansion, later we will separate them.
;;;
;;; The compiler operates on various types of objects. From the perspective of
;;; the internal representation we need to distinguish the following:

;;; Locations are readable entities handled in *WT-LOC-DISPATCH-TABLE*.
;;; They are dispatched by the function WT-LOC. For example:
;;;
;;;   (LCL n) returns a value of a local variable
;;;   FRAME++ returns a fresh frame id
;;;
;;; FIXME we don't want side-effects in locations (like FRAME++). That should be
;;; made an instruction. Double-check each supported location.

;;; Destinations are writeable entities handled in *SET-LOC-DISPATCH-TABLE*.
;;; They are dispatched by the function SET-LOC. For example:
;;;
;;;   (LCL n) writes to a local variable
;;;   VALUE0  writes to a designated variable standing for the first value
;;;   VALUEZ  writes values to env->values[0]
;;;
;;; Destinations and locations may overlap (i.e a variable is both). The current
;;; destination is stored in a dynamic variable *DESTINATION*.

;;; Labels are jump (goto) tagets. The current target is stored in the variable
;;; *EXIT*. A label instance contains the ID, dynamic environment and IR block.

;;; The current dynamic environment is stored in a variable *UNWIND-EXIT*.
;;; Represents things that are pushed onto various stacks (bds, frs etc). When
;;; unwinding from A to B, we c an compute a difference between these stacks to
;;; determine what needs to be unwound.

;;; In the description of instructions we will use the folowing notation:
;;;
;;;     L - [L]ocation
;;;     D - [D]estination
;;;     B - [B]lock (jump target, label)
;;;     U - [U]nwind exit value
;;;     C - [C]ompiler flag / constant
;;;
;;; Instructions have a prefix IR- for greppability and to distinguish them from
;;; (and mirror with) WT- operations.

(in-package "COMPILER")

(defmacro defir (name args ccmp bcmp)
  (declare (ignore bcmp))
  (let ((op-name (intern (symbol-name name) "KEYWORD")))
    `(defun ,name ,args
       (push-instruction ,op-name ,@args)
       (if t
           (progn ,@(cdr ccmp))
           (progn ,@(cdr bcmp))))))

;;; Control
;;;
;;; IR-JMP B - jump to label

(defir ir-jmp (B)
  (:ccmp (wt-nl-go B))
  (:bcmp (bt :op-jmp B)))

#+ (or)
(defun ir-branch (test true-label else-label)
  (push-instruction :ir-branch test true-label else-label)
  (wt-nl "if (") (apply #'wt test) (wt ") ")
  (wt-go true-label)
  (wt-nl "else ")
  (wt-go else-label))

;;; Parsing lambda lists.
(defir ir-check-narg (fun minarg maxarg)
  (:ccmp (wt-check-narg fun minarg maxarg))
  (:bcmp (bt :op-nop)))

(defir ir-req (var idx)
  (:ccmp
   (let ((fun (get-bir-parameter *bir* :ir-function)))
     (if (not (fun-c-compatible-variadic-signature fun))
         (bind (elt (fun-required-lcls fun) idx) var)
         (ecase (get-bir-parameter *bir* :va-convention)
           (:va-arg (bind 'VA-ARG var))
           (:cl-arg (bind 'CL-VA-ARG var))))))
  (:bcmp
   (bt :op-popreq)
   (if (global-var-p)
       (bt :op-binds var)
       (bt :op-bind  var))))

(defir ir-parse-opt (flag idx lsup ldef)
  (:ccmp
   (let* ((*temp* *temp*)
          (tmp (make-temp-var)))
     (wt-nl temp " = (" idx " < narg) ? ECL_T : ECL_NIL;")
     (when flag
       (bind temp flag))
     (wt-nl "if (" temp " == ECL_T) ")
     (wt-go lsup)
     (wt-nl "else ")
     (wt-go ldef)))
  (:bcmp
   (bt :op-popopt)                      ; [] -> [val], reg0 = supplied-p
   (if (global-var-p flag)
       (bt :op-binds flag)
       (bt :op-bind flag))
   (bt :op-jt lsup)                     ; jt === (when reg0 jump)
   (bt :op-jnil ldef)))                 ; ditto (but reverso uno)

;;; Debug support

(defun push-fun-debug-lexical-env (vars)
  (declare (si::c-local))
  ;; Generate two tables, a static one with information about the variables,
  ;; including name and type, and dynamic one, which is a vector of pointer to
  ;; the variables.
  (progn ;; ecl_descriptors[]
    (wt-nl "static const struct ecl_var_debug_info _ecl_descriptors[]={")
    (loop for var in vars
          for i from 0 do
            (let ((name (let ((*package* (find-package "KEYWORD")))
                          (format nil "\"~S\"" (var-name var))))
                  (code (locative-type-from-var-kind (var-kind var))))
              (wt-nl (if (zerop i) "{" ",{") name "," code "}")))
    (wt "};"))
  (progn ;; _ecl_debug_info_raw[]
    (wt-nl "const cl_index _ecl_debug_info_raw[]={")
    (wt-nl "(cl_index)(ECL_NIL),(cl_index)(_ecl_descriptors)")
    (loop for var in vars
          do (wt ",(cl_index)(&" (var-loc var) ")"))
    (wt "};"))
  ;; _ecl_debug_env
  (wt-nl "ecl_def_ct_vector(_ecl_debug_env,ecl_aet_index,_ecl_debug_info_raw,"
         (+ 2 (length vars)) ",,);"))

(defun ir-push-fun-ihs (fdesc vars)
  (push-instruction :ir-push-fun-ihs fdesc vars)
  (open-inline-block)
  (when vars
    (push-fun-debug-lexical-env debug-vars))
  (wt-nl "ecl_ihs_push(cl_env_copy,&ihs," fdesc ",ECL_NIL,_ecl_debug_env);"))

(defun ir-pop-fun-ihs (fdesc)
  (push-instruction :ir-pop-fun-ihs fdesc)
  (close-inline-block))


;;; Bytecodes support (preliminary)
(defun bt-start ()
  (let ((array (make-array 0
                           :element-type '(signed-integer 16)
                           :fill-pointer t
                           :adjustable t)))
    (set-bir-property *bir* :bytecodes array)))

(defun bt (op)
  (let ((array (get-bir-property *bir* :bytecodes)))
    (case op
      (:op-jmp
       (vector-push-extend :op-jmp array)
       (prog1 (fill-pointer array)
                (vector-push-extend :op-jmp :label)))
      (otherwise
       (vector-push-extend op array)))))

;;; Labels in bytecodes need to be patched because often the jump destination is
;;; not known when the instruction :OP-JMP (and similar) are emitted.
(defun bt-fix-labels ()
  )
