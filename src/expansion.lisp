;;;; expansion.lisp
;;;; Expansion of a machine description into a finite set of instructions.
;;;;
;;;; Copyright (c) 2026 The EigenLisp Contributors. MIT License.

(in-package #:eigl-metamachine)

(defclass instruction ()
  ((name :initarg :name :reader instruction-name
         :documentation "The name of the instruction, a symbol.")
   (opcode :initarg :opcode :reader instruction-opcode
           :documentation "The value of the opcode field, an integer.")
   (parameters :initarg :parameters :reader instruction-parameters
               :documentation "A list of (name type) for each operand.")
   (syntax :initarg :syntax :reader instruction-syntax
           :documentation "The operands in the order of the assembler form.")
   (image :initarg :image :reader instruction-image
          :documentation "The encoding: a list of (field width value) for a
constant field, or (parameter width nil) for an operand.")
   (action :initarg :action :reader instruction-action
           :documentation "The semantic expression of the instruction.")
   (native-action :initarg :native-action :initform nil :reader instruction-native-action
                  :documentation "The semantic expression of the instruction in native
code, or NIL when its action serves.")
   (length :initarg :length :reader instruction-length
           :documentation "The length of the encoding, in bytes."))
  (:documentation "One instruction of an expanded machine: a rule with every affix
substituted."))

(defmethod print-object ((instruction instruction) stream)
  (print-unreadable-object (instruction stream :type t)
    (format stream "~(~A~) #x~2,'0X" (instruction-name instruction)
            (instruction-opcode instruction))))

(defclass routine ()
  ((name :initarg :name :reader routine-name
         :documentation "The name of the routine, a symbol.")
   (parameters :initarg :parameters :reader routine-parameters
               :documentation "A list of (name mode) for each argument.")
   (action :initarg :action :reader routine-action
           :documentation "The semantic expression of the routine.")
   (inline :initarg :inline :initform nil :reader routine-inline
           :documentation "True when calls of the routine are expanded in place
where its form permits (see LOWER-INLINE-CALL)."))
  (:documentation "A routine of a machine: a part of the kernel that is not an
instruction."))

(defclass machine ()
  ((description :initarg :description :reader machine-description
                :documentation "The description from which the machine was expanded.")
   (types :initarg :types :reader machine-types
          :documentation "An alist from type names to type specifications.")
   (affixes :initarg :affixes :reader machine-affixes
            :documentation "An alist from affix names to their lists of values.")
   (storage :initarg :storage :reader machine-storage
            :documentation "A list of (name kind mode) for each storage element.")
   (fields :initarg :fields :reader machine-fields
           :documentation "An alist from field names to widths in bits.")
   (instructions :initarg :instructions :reader machine-instructions
                 :documentation "The instructions, in order of opcode.")
   (routines :initarg :routines :reader machine-routines
             :documentation "The routines of the machine.")
   (entries :initarg :entries :initform '() :reader machine-entries
            :documentation "The entries of the machine: routines without a frame
of their own, which share the frame of the interpreter, and which native code
calls.")
   (native :initarg :native :initform '() :reader machine-native
           :documentation "The property list of the form NATIVE of the description:
:PROGRAM-COUNTER, the expression that stands for the program counter in
native code, and :REWRITE, a list of (pattern replacement) applied to the
expressions of actions in native code.")
   (data :initarg :data :reader machine-data
         :documentation "A list of (name kind value) for each item of static data:
(name :bytes string) or (name :reserve size)."))
  (:documentation "A machine expanded from its description: a finite set of
instructions together with the storage, routines and data they use."))

(defun %forms-of-kind (description kind)
  "Return the forms of DESCRIPTION whose kind is the keyword KIND."
  (remove-if-not (lambda (form) (eq (form-kind form) kind))
                 (description-forms description)))

(defun affix-variable-p (object)
  "True when OBJECT is an affix variable: a symbol whose name begins with ?."
  (and (symbolp object)
       (plusp (length (symbol-name object)))
       (char= #\? (char (symbol-name object) 0))))

(defun substitute-affixes (tree bindings)
  "Return a copy of TREE in which every affix variable bound in the alist
BINDINGS is replaced by its value, consistently at every occurrence."
  (cond ((affix-variable-p tree)
         (let ((binding (assoc (symbol-name tree) bindings
                               :key #'symbol-name :test #'string=)))
           (if binding (cdr binding) tree)))
        ((consp tree)
         (cons (substitute-affixes (car tree) bindings)
               (substitute-affixes (cdr tree) bindings)))
        (t tree)))

(defun affix-combinations (clauses affixes form)
  "Return the list of every alist that binds each variable of the :FOR CLAUSES
of FORM to one value of its affix in the alist AFFIXES."
  (if (null clauses)
      (list nil)
      (destructuring-bind (variable affix-name) (first clauses)
        (let ((values (cdr (assoc (symbol-name affix-name) affixes
                                  :key #'symbol-name :test #'string-equal))))
          (unless values
            (%fail form "The affix ~A is not defined." affix-name))
          (loop for value in values
                nconc (mapcar (lambda (rest) (acons variable value rest))
                              (affix-combinations (rest clauses) affixes form)))))))

(defun %rule-name (name)
  "Return the symbol naming a rule from NAME, a symbol or, after substitution, a
list of symbols that are joined by hyphens."
  (if (symbolp name)
      name
      (intern (format nil "~{~A~^-~}" (mapcar #'symbol-name name))
              '#:eigl-description)))

(defun evaluate-image-constant (expression affixes form)
  "Evaluate EXPRESSION, a constant of an image: an integer, (+ expression ...),
or (position value affix), the index of a value in its affix."
  (cond ((integerp expression) expression)
        ((and (consp expression) (named-p (first expression) "+"))
         (reduce #'+ (mapcar (lambda (argument)
                               (evaluate-image-constant argument affixes form))
                             (rest expression))))
        ((and (consp expression) (named-p (first expression) "POSITION"))
         (destructuring-bind (value affix-name) (rest expression)
           (let* ((values (cdr (assoc (symbol-name affix-name) affixes
                                      :key #'symbol-name :test #'string-equal)))
                  (index (position (symbol-name value) values
                                   :key #'princ-to-string :test #'string-equal)))
             (or index
                 (%fail form "~A is not a value of the affix ~A." value affix-name)))))
        (t (%fail form "~S is not a constant of an image." expression))))

(defun %type-width (type-name types form)
  "Return the width in bits of the type named TYPE-NAME."
  (let ((spec (cdr (assoc (symbol-name type-name) types
                          :key #'symbol-name :test #'string-equal))))
    (unless spec
      (%fail form "The type ~A is not defined." type-name))
    (second spec)))

(defun %expand-image (image parameters fields types affixes form)
  "Expand the IMAGE of a rule into a list of (name width constant-or-nil), and
check that every parameter is encoded once."
  (let ((entries
          (loop for (name value) in image
                for parameter = (find (symbol-name name) parameters
                                      :key (lambda (p) (symbol-name (first p)))
                                      :test #'string=)
                for field = (assoc (symbol-name name) fields
                                   :key #'symbol-name :test #'string-equal)
                collect (cond (parameter
                               (unless (integerp value)
                                 (%fail form "The width of operand ~A must be an integer."
                                        name))
                               (unless (= value (%type-width (second parameter) types form))
                                 (%fail form "The width of operand ~A differs from its type."
                                        name))
                               (list name value nil))
                              (field
                               (list name (cdr field)
                                     (evaluate-image-constant value affixes form)))
                              (t
                               (%fail form "~A is neither a field nor an operand." name))))))
    (dolist (parameter parameters)
      (unless (find (symbol-name (first parameter)) entries
                    :key (lambda (entry) (symbol-name (first entry))) :test #'string=)
        (%fail form "The operand ~A is not encoded in the image." (first parameter))))
    (unless (zerop (mod (reduce #'+ entries :key #'second) 8))
      (%fail form "The image is not a whole number of bytes."))
    entries))

(defun %expand-rule (form types affixes fields)
  "Expand the rule FORM into one instruction for each combination of the values
of its affixes."
  (destructuring-bind (name parameters &key for syntax image action native) (rest form)
    (loop for bindings in (affix-combinations for affixes form)
          collect (let* ((substituted (substitute-affixes
                                       (list name parameters syntax image action native)
                                       bindings))
                         (entries (%expand-image (fourth substituted)
                                                 (second substituted)
                                                 fields types affixes form)))
                    (make-instance 'instruction
                                   :name (%rule-name (first substituted))
                                   :opcode (third (first entries))
                                   :parameters (second substituted)
                                   :syntax (or (third substituted)
                                               (mapcar #'first (second substituted)))
                                   :image entries
                                   :action (fifth substituted)
                                   :native-action (sixth substituted)
                                   :length (/ (reduce #'+ entries :key #'second) 8))))))

(defun %check-alternatives (forms names)
  "Check that every member of every alternatives form among FORMS names a rule in
NAMES or another alternatives form, and that the alternatives are acyclic."
  (let ((graph (mapcar (lambda (form) (cons (second form) (third form))) forms)))
    (labels ((visit (name path)
               (when (member name path :test #'string-equal)
                 (%fail nil "The alternatives are cyclic through ~A." name))
               (let ((members (cdr (assoc name graph :test #'string-equal))))
                 (dolist (member members)
                   (let ((member-name (%rule-name member)))
                     (unless (or (member member-name names :test #'string-equal)
                                 (assoc member-name graph :test #'string-equal))
                       (%fail nil "~A in the alternatives ~A is not defined."
                              member-name name))
                     (visit member-name (cons name path)))))))
      (dolist (entry graph)
        (visit (car entry) nil)))))

(defun expand-machine (description)
  "Expand the machine DESCRIPTION into a MACHINE, checking that it is finite and
consistent: affixes over finite domains, acyclic alternatives, distinct opcodes."
  (unless (eq (description-kind description) :machine)
    (%fail nil "~A is not a machine description." (description-name description)))
  (let* ((types (mapcar (lambda (form) (cons (second form) (third form)))
                        (%forms-of-kind description :type)))
         (affixes (mapcar (lambda (form)
                            (unless (and (listp (third form)) (third form))
                              (%fail form "An affix must list its values."))
                            (cons (second form) (third form)))
                          (%forms-of-kind description :affix)))
         (fields (mapcar (lambda (form) (cons (second form) (third form)))
                         (%forms-of-kind description :field)))
         (instructions (loop for form in (%forms-of-kind description :rule)
                             nconc (%expand-rule form types affixes fields))))
    (let ((opcodes (make-hash-table)))
      (dolist (instruction instructions)
        (let ((other (gethash (instruction-opcode instruction) opcodes)))
          (when other
            (%fail nil "The instructions ~A and ~A have the same opcode."
                   (instruction-name other) (instruction-name instruction)))
          (setf (gethash (instruction-opcode instruction) opcodes) instruction))))
    (%check-alternatives (%forms-of-kind description :alternatives)
                         (mapcar #'instruction-name instructions))
    (make-instance 'machine
                   :description description
                   :types types
                   :affixes affixes
                   :storage (mapcar (lambda (form)
                                      (list (second form)
                                            (getf (cddr form) :kind)
                                            (getf (cddr form) :mode)))
                                    (%forms-of-kind description :storage))
                   :fields fields
                   :instructions (sort instructions #'< :key #'instruction-opcode)
                   :routines (mapcar (lambda (form)
                                       (make-instance 'routine
                                                      :name (second form)
                                                      :parameters (third form)
                                                      :action (getf (cdddr form) :action)
                                                      :inline (getf (cdddr form) :inline)))
                                     (%forms-of-kind description :routine))
                   :entries (mapcar (lambda (form)
                                      (make-instance 'routine
                                                     :name (second form)
                                                     :parameters '()
                                                     :action (getf (cddr form) :action)))
                                    (%forms-of-kind description :entry))
                   :native (loop for form in (%forms-of-kind description :native)
                                 append (rest form))
                   :data (mapcar #'rest (%forms-of-kind description :data)))))

(defun find-instruction (machine name)
  "Return the instruction of MACHINE named NAME, compared by name, or NIL."
  (find (string name) (machine-instructions machine)
        :key (lambda (instruction) (symbol-name (instruction-name instruction)))
        :test #'string-equal))
