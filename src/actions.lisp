;;;; actions.lisp
;;;; The lowering of the actions of a machine into machine operations.
;;;;
;;;; Copyright (c) 2027 The EigenLisp Contributors. MIT License.
;;;;
;;;; The native back end of EigenLisp Core lowers a primitive of its SSA form
;;;; from the actions of the instructions of the VLM that the bytecode back end
;;;; emits for it, so that its native code and its bytecode have one definition
;;;; (design-specification, native back end draft 0, section 3.2). This file
;;;; lowers each action, once, when Core is built, into the machine operations
;;;; of the selector (selector.lisp) over virtual operands. The values that an
;;;; action reads from the object stack are its inputs, named by their depth at
;;;; the start of the action; the values it pushes are its outputs. An action
;;;; that this lowering does not admit is recorded with the reason, and the
;;;; functions that use its instruction fall back to templates.

(in-package #:eigl-metamachine)

(define-condition action-not-lowered (error)
  ((reason :initarg :reason :reader action-not-lowered-reason
           :documentation "Why the action is not lowered, a string."))
  (:report (lambda (condition stream)
             (format stream "The action is not lowered: ~A" (action-not-lowered-reason condition))))
  (:documentation "Signaled when an action uses what the lowering does not admit."))

(defun %not-lowered (control &rest arguments)
  "Signals ACTION-NOT-LOWERED with the reason made of CONTROL and ARGUMENTS."
  (error 'action-not-lowered :reason (apply #'format nil control arguments)))

(defclass action-lowering ()
  ((operations :initform '() :accessor lowering-operations
               :documentation "The machine operations emitted, last first.")
   (virtuals :initform 0 :accessor lowering-virtuals
             :documentation "The number of virtual operands made.")
   (labels :initform 0 :accessor lowering-labels
           :documentation "The number of local labels made.")
   (pops :initform 0 :accessor lowering-pops
         :documentation "The number of values popped so far on the current path.")
   (slots :initform '() :accessor lowering-slots
          :documentation "An alist from the depth of each slot of the stack read to its
virtual operand.")
   (outputs :initform '() :accessor lowering-outputs
            :documentation "An alist from the position of each output to its virtual
operand.")
   (immediates :initarg :immediates :reader lowering-immediates
               :documentation "The names of the operands of the instruction, as strings.")
   (end :initform nil :accessor lowering-end
        :documentation "The label of the end of the action.")
   (trap-pops :initform '() :accessor lowering-trap-pops
              :documentation "The number of values popped before each trap."))
  (:documentation "The state of the lowering of one action."))

(defun %head-name (form)
  "The name of the head of FORM, a list, as a string, or NIL."
  (and (consp form) (symbolp (first form)) (symbol-name (first form))))

(defun %emit-operation (lowering operation)
  "Adds OPERATION to the operations of LOWERING."
  (push operation (lowering-operations lowering)))

(defun %new-virtual (lowering)
  "A new virtual operand of LOWERING, (:V N)."
  (list :v (prog1 (lowering-virtuals lowering) (incf (lowering-virtuals lowering)))))

(defun %new-label (lowering)
  "A new local label of LOWERING, (:LABEL N)."
  (list :label (prog1 (lowering-labels lowering) (incf (lowering-labels lowering)))))

(defun %slot (lowering depth)
  "The virtual operand of the slot of the stack at DEPTH at the start of the action."
  (or (cdr (assoc depth (lowering-slots lowering)))
      (let ((virtual (%new-virtual lowering)))
        (push (cons depth virtual) (lowering-slots lowering))
        virtual)))

(defun %output (lowering position)
  "The virtual operand of the output at POSITION."
  (or (cdr (assoc position (lowering-outputs lowering)))
      (let ((virtual (%new-virtual lowering)))
        (push (cons position virtual) (lowering-outputs lowering))
        virtual)))

(defun %constant-form-p (form)
  "True when FORM is (constant width integer)."
  (and (equal (%head-name form) "CONSTANT") (integerp (third form))))

(defun %immediate-p (lowering form)
  "True when FORM names an operand of the instruction."
  (and (symbolp form) (member (symbol-name form) (lowering-immediates lowering) :test #'string=)))

(defun %in-register (lowering operand)
  "OPERAND as a virtual operand: a constant (:CONSTANT K) or an immediate
(:IMMEDIATE NAME) is moved into a new one."
  (if (eq (first operand) :v)
      operand
      (let ((virtual (%new-virtual lowering)))
        (%emit-operation lowering (list :constant virtual operand))
        virtual)))

(defun %constant-fits-p (operand class)
  "True when OPERAND, a constant (:CONSTANT K), is of CLASS. An immediate is
never taken as fitting, since its value is known only when Core compiles."
  (and (eq (first operand) :constant)
       (let ((k (second operand)))
         (ecase class
           (:imm8 (<= 0 k 63))
           (:imm32 (<= (- (expt 2 31)) k (1- (expt 2 31))))))))

(defparameter *lowered-binary-operators*
  (mapcar #'symbol-name *binary-operators*)
  "The names of the binary operators of the machine operations.")

(defparameter *lowered-unary-operators*
  (mapcar #'symbol-name *unary-operators*)
  "The names of the unary operators of the machine operations.")

(defun %operation-name (name &optional suffix)
  "The keyword naming a machine operation: NAME, with SUFFIX."
  (intern (if suffix (format nil "~A-~A" name suffix) name) :keyword))

(defun %address-operands (lowering form)
  "The base, a virtual operand, and the offset, an integer, of the address
FORM: (add w64 base (constant k)) and (sub w64 base (constant k)) with K of 32
bits give an offset, and any other address the offset 0."
  (let ((head (%head-name form)))
    (if (and (member head '("ADD" "SUB") :test #'equal) (%constant-form-p (fourth form))
             (%constant-fits-p (list :constant (third (fourth form))) :imm32))
        (values (%in-register lowering (%lower-value lowering (third form)))
                (if (equal head "ADD") (third (fourth form)) (- (third (fourth form)))))
        (values (%in-register lowering (%lower-value lowering form)) 0))))

(defun %lower-value (lowering form)
  "Lowers FORM, an expression that yields a value, and returns its operand: a
virtual operand, a constant (:CONSTANT K) or an immediate (:IMMEDIATE NAME)."
  (let ((head (%head-name form)))
    (cond ((integerp form) (list :constant form))
          ((equal head "OPERAND") (second form))
          ((%constant-form-p form) (list :constant (third form)))
          ((and (symbolp form) (%immediate-p lowering form)) (list :immediate (symbol-name form)))
          ((symbolp form) (%not-lowered "it reads the storage ~(~A~)" form))
          ((equal head "POP")
           (prog1 (%slot lowering (lowering-pops lowering))
             (incf (lowering-pops lowering))))
          ((equal head "PEEK")
           (unless (integerp (third form)) (%not-lowered "it peeks at a depth that is not a constant"))
           (%slot lowering (+ (lowering-pops lowering) (third form))))
          ((member head *lowered-binary-operators* :test #'equal)
           (let* ((a (%in-register lowering (%lower-value lowering (third form))))
                  (b (%lower-value lowering (fourth form)))
                  (class (second (assoc head *constant-operators* :test #'string= :key #'symbol-name)))
                  (result (%new-virtual lowering)))
             (if (and class (%constant-fits-p b class))
                 (%emit-operation lowering (list (%operation-name head "CONSTANT") result a b))
                 (%emit-operation lowering (list (%operation-name head) result a (%in-register lowering b))))
             result))
          ((member head *lowered-unary-operators* :test #'equal)
           (let ((a (%in-register lowering (%lower-value lowering (third form))))
                 (result (%new-virtual lowering)))
             (%emit-operation lowering (list (%operation-name head) result a))
             result))
          ((member head '("SEXT" "ZEXT") :test #'equal)
           (let ((a (%in-register lowering (%lower-value lowering (fourth form))))
                 (result (%new-virtual lowering))
                 (width (subseq (symbol-name (third form)) 1)))
             (%emit-operation lowering (list (%operation-name head width) result a))
             result))
          ((equal head "LOAD")
           (let ((width (symbol-name (second form)))
                 (result (%new-virtual lowering)))
             (if (string= width "W64")
                 (multiple-value-bind (base offset) (%address-operands lowering (third form))
                   (%emit-operation lowering (list :load-offset result base (list :constant offset))))
                 (%emit-operation lowering (list (%operation-name "LOAD" width) result
                                                 (%in-register lowering (%lower-value lowering (third form))))))
             result))
          ((equal head "ADDRESS")
           (let ((result (%new-virtual lowering)))
             (%emit-operation lowering (list :address result (string-downcase (symbol-name (second form)))))
             result))
          ((equal head "CALL")
           (%lower-call lowering form t))
          (t (%not-lowered "it uses ~(~A~) as a value" (or head form))))))

(defun %lower-call (lowering form value)
  "Lowers (call routine argument ...): the allocator becomes (:ALLOCATE RESULT
SIZE), and another routine (:CALL RESULT NAME ARGUMENT ...). Returns the
result when VALUE is true."
  (let ((name (string-downcase (symbol-name (second form))))
        (arguments (mapcar (lambda (argument) (%in-register lowering (%lower-value lowering argument)))
                           (cddr form)))
        (result (and value (%new-virtual lowering))))
    (cond ((string= name "trap") (%not-lowered "it calls TRAP without then dispatching"))
          ((string= name "allocate")
           (unless result (%not-lowered "it allocates without using the memory"))
           (%emit-operation lowering (list :allocate result (first arguments))))
          (t (%emit-operation lowering (list* :call result name arguments))))
    result))

(defun %trap-form-p (form)
  "True when FORM is (seq (call trap code object length) (dispatch))."
  (and (equal (%head-name form) "SEQ")
       (= (length form) 3)
       (equal (%head-name (second form)) "CALL")
       (string-equal (symbol-name (second (second form))) "TRAP")
       (equal (%head-name (third form)) "DISPATCH")))

(defun %lower-effect (lowering form pushes)
  "Lowers FORM, an expression whose value is not used, on a path that has
pushed PUSHES values. Returns the number of values pushed after it, and true
as a second value when the path ends in it."
  (let ((head (%head-name form)))
    (cond ((null form) (values pushes nil))
          ((%trap-form-p form)
           (destructuring-bind (code object length) (cddr (second form))
             (declare (ignore length))
             (let ((code (%in-register lowering (%lower-value lowering code)))
                   (object (%in-register lowering (%lower-value lowering object))))
               (unless (= pushes 0)
                 (%not-lowered "it traps after pushing a value"))
               (push (lowering-pops lowering) (lowering-trap-pops lowering))
               (%emit-operation lowering (list :native-trap (%output lowering 0) code object))
               (%emit-operation lowering (list :jump (lowering-end lowering)))
               (values 1 t))))
          ((equal head "SEQ")
           (let ((ended nil))
             (dolist (part (rest form))
               (when ended (%not-lowered "it has forms after the end of a path"))
               (multiple-value-setq (pushes ended) (%lower-effect lowering part pushes)))
             (values pushes ended)))
          ((equal head "LET")
           ;; The bindings of LET are made in order, each seeing those before it.
           (let ((names '()))
             (dolist (binding (second form))
               (push (cons (symbol-name (first binding))
                           (%in-register lowering (%lower-value lowering (%substitute-locals (second binding) names))))
                     names))
             (%lower-effect lowering (%substitute-locals (cons 'seq (cddr form)) names) pushes)))
          ((equal head "PUSH")
           (let ((value (%in-register lowering (%lower-value lowering (third form)))))
             (%emit-operation lowering (list :move (%output lowering pushes) value))
             (values (1+ pushes) nil)))
          ((equal head "STORE")
           (let ((value (%in-register lowering (%lower-value lowering (fourth form))))
                 (width (symbol-name (second form))))
             (if (string= width "W64")
                 (multiple-value-bind (base offset) (%address-operands lowering (third form))
                   (%emit-operation lowering (list :store-offset base (list :constant offset) value)))
                 (%emit-operation lowering (list (%operation-name "STORE" width)
                                                 (%in-register lowering (%lower-value lowering (third form)))
                                                 value)))
             (values pushes nil)))
          ((equal head "IF")
           (let ((condition (%in-register lowering (%lower-value lowering (second form))))
                 (else (%new-label lowering))
                 (join (%new-label lowering))
                 (pops (lowering-pops lowering)))
             (%emit-operation lowering (list :branch-zero condition else))
             (multiple-value-bind (then-pushes then-ended) (%lower-effect lowering (third form) pushes)
               (let ((then-pops (lowering-pops lowering)))
                 (%emit-operation lowering (list :jump join))
                 (%emit-operation lowering (list :label else))
                 (setf (lowering-pops lowering) pops)
                 (multiple-value-bind (else-pushes else-ended) (%lower-effect lowering (fourth form) pushes)
                   (%emit-operation lowering (list :label join))
                   (cond ((and then-ended else-ended) (values then-pushes t))
                         (then-ended (values else-pushes nil))
                         (else-ended (setf (lowering-pops lowering) then-pops) (values then-pushes nil))
                         ((and (= then-pushes else-pushes) (= then-pops (lowering-pops lowering)))
                          (values then-pushes nil))
                         (t (%not-lowered "its branches leave different stacks"))))))))
          ((equal head "SET")
           (unless (equal (%head-name (second form)) "OPERAND")
             (%not-lowered "it sets the storage ~(~A~)" (second form)))
           (let ((value (%lower-value lowering (third form))))
             (%emit-operation lowering (if (eq (first value) :v)
                                           (list :move (second (second form)) value)
                                           (list :constant (second (second form)) value)))
             (values pushes nil)))
          ((equal head "NEXT")
           (%emit-operation lowering (list :jump (lowering-end lowering)))
           (values pushes t))
          ((equal head "CALL")
           (%lower-call lowering form nil)
           (values pushes nil))
          (t (%not-lowered "it uses ~(~A~)" (or head form))))))

(defun %substitute-locals (form names)
  "FORM with each reference to a local named in NAMES, an alist from names to
operands, replaced by (:OPERAND operand). The head of a form names an
operator, not a local. A LET binds in order, and its names shadow those of
NAMES from the binding that makes them."
  (cond ((and (symbolp form) form (assoc (symbol-name form) names :test #'string=))
         (list :operand (cdr (assoc (symbol-name form) names :test #'string=))))
        ((equal (%head-name form) "LET")
         (let ((visible names)
               (bindings '()))
           (dolist (binding (second form))
             (push (list (first binding) (%substitute-locals (second binding) visible)) bindings)
             (setf visible (remove (symbol-name (first binding)) visible :key #'car :test #'string=)))
           (list* (first form) (nreverse bindings)
                  (mapcar (lambda (part) (%substitute-locals part visible)) (cddr form)))))
        ((consp form)
         (cons (first form) (mapcar (lambda (part) (%substitute-locals part names)) (rest form))))
        (t form)))

(defun lower-action (instruction)
  "The lowering of the action of INSTRUCTION (design-specification, native back
end draft 0, section 3.2): a list (NAME :POPS P :INPUTS INPUTS :OUTPUTS
OUTPUTS :VIRTUALS V :OPERATIONS OPERATIONS), where INPUTS lists the virtual
operands of the slots of the stack read, by depth, OUTPUTS those of the values
pushed, in order, and OPERATIONS the machine operations, or (NAME
:NOT-LOWERED REASON) when the action is not admitted. NAME is a keyword."
  (let ((name (intern (symbol-name (instruction-name instruction)) :keyword))
        (lowering (make-instance 'action-lowering
                                 :immediates (mapcar (lambda (parameter) (symbol-name (first parameter)))
                                                     (instruction-parameters instruction)))))
    (setf (lowering-end lowering) (%new-label lowering))
    (handler-case
        (let ((pushes (%lower-effect lowering (instruction-action instruction) 0)))
          (%emit-operation lowering (list :label (lowering-end lowering)))
          (when (lowering-trap-pops lowering)
            (unless (= pushes 1)
              (%not-lowered "it traps but pushes ~D values" pushes))
            (unless (every (lambda (pops) (= pops (lowering-pops lowering))) (lowering-trap-pops lowering))
              (%not-lowered "it traps before popping all its operands")))
          (let ((slots (sort (copy-list (lowering-slots lowering)) #'< :key #'car)))
            (unless (equal (mapcar #'car slots) (loop for depth below (length slots) collect depth))
              (%not-lowered "it reads the stack below a slot it does not read"))
            (list name
                  :pops (lowering-pops lowering)
                  :inputs (mapcar #'cdr slots)
                  :outputs (loop for position below pushes collect (%output lowering position))
                  :virtuals (lowering-virtuals lowering)
                  :operations (reverse (lowering-operations lowering)))))
      (action-not-lowered (condition)
        (list name :not-lowered (action-not-lowered-reason condition))))))

(defun lower-actions (machine)
  "The lowering of the action of each instruction of MACHINE, in the order of
their opcodes."
  (mapcar #'lower-action
          (sort (copy-list (machine-instructions machine)) #'< :key #'instruction-opcode)))

(defun write-lowered-actions (pathname machine)
  "Writes to PATHNAME the lowering of the actions of the instructions of
MACHINE (LOWER-ACTIONS), as a form that sets *NATIVE-LOWERED-ACTIONS*, a hash
table from the name of each instruction, a keyword, to its lowering, in the
syntax of WRITE-NATIVE-SELECTOR: the same, octet for octet, whichever
implementation writes it."
  (with-open-file (stream pathname :direction :output :if-exists :supersede :external-format :utf-8)
    (format stream ";;;; Generated by the EigenLisp Metamachine from ~(~A~). Do not edit.~%~%"
            (description-name (machine-description machine)))
    (%write-form '(defvar *native-lowered-actions* (make-hash-table :test (function eq))
                   "From the name of each instruction, a keyword, to the lowering of its action.")
                 stream)
    (terpri stream) (terpri stream)
    (dolist (lowering (lower-actions machine))
      (%write-form `(setf (gethash ,(first lowering) *native-lowered-actions*) (quote ,(rest lowering))) stream)
      (terpri stream)))
  pathname)
