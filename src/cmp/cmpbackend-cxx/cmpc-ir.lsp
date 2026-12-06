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
