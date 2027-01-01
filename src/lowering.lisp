;;;; lowering.lisp
;;;; Translation of semantic expressions into the assembly language of a target,
;;;; by the templates of the target's description.
;;;;
;;;; Copyright (c) 2026 The EigenLisp Contributors. MIT License.

(in-package #:eigl-metamachine)

;;; Targets

(defclass target ()
  ((description :initarg :description :reader target-description
                :documentation "The description from which the target was expanded.")
   (registers :initarg :registers :reader target-registers
              :documentation "An alist from register names (strings, such as \"rsi\")
to the property lists of their declarations.")
   (conventions :initarg :conventions :reader target-conventions
                :documentation "An alist from convention keywords to their values.")
   (named-templates :initarg :named-templates :reader target-named-templates
                    :documentation "An alist from keywords to the property lists of
the templates named by them.")
   (pattern-templates :initarg :pattern-templates :reader target-pattern-templates
                      :documentation "A list of (pattern . properties) for each template
of a semantic expression, in the order given."))
  (:documentation "A target expanded from its description: its registers,
conventions and templates."))

(defun expand-target (description)
  "Expand the target DESCRIPTION into a TARGET."
  (unless (eq (description-kind description) :target)
    (%fail nil "~A is not a target description." (description-name description)))
  (let ((registers '()) (conventions '()) (named '()) (patterns '()))
    (dolist (form (description-forms description))
      (ecase (form-kind form)
        (:register (push (cons (string-downcase (symbol-name (second form))) (cddr form))
                         registers))
        (:convention (push (cons (second form) (third form)) conventions))
        (:template (if (keywordp (second form))
                       (push (cons (second form) (cddr form)) named)
                       (push (cons (second form) (cddr form)) patterns)))))
    (make-instance 'target
                   :description description
                   :registers (nreverse registers)
                   :conventions (nreverse conventions)
                   :named-templates (nreverse named)
                   :pattern-templates (nreverse patterns))))

(defun convention (target key)
  "Return the value of the convention KEY of TARGET."
  (let ((entry (assoc key (target-conventions target))))
    (unless entry
      (error "The target has no convention ~S." key))
    (cdr entry)))

(defun register-operand (name)
  "Return the assembler operand of the register named NAME, such as \"%rsi\"."
  (format nil "%~(~A~)" name))

(defun register-operand-p (target operand)
  "True when OPERAND, the text of an operand, names a register of TARGET."
  (and (stringp operand)
       (assoc (string-left-trim "%" operand) (target-registers target) :test #'string=)
       t))

(defun %sub-register (target operand key)
  "Return the name of the part KEY (:LOW32, :LOW16 or :LOW8) of the register
whose operand is OPERAND."
  (let ((entry (assoc (string-left-trim "%" operand) (target-registers target)
                      :test #'string=)))
    (or (getf (cdr entry) key)
        (error "~A has no part ~S." operand key))))

;;; The state of a translation

(defclass emitter ()
  ((target :initarg :target :reader emitter-target
           :documentation "The target of the translation.")
   (machine :initarg :machine :reader emitter-machine
            :documentation "The machine whose expressions are translated.")
   (storage :initarg :storage :reader emitter-storage
            :documentation "An alist from storage names (strings) to register operands.")
   (lines :initform '() :accessor emitter-lines
          :documentation "The lines emitted so far, most recent first.")
   (free :initarg :free :accessor emitter-free
         :documentation "The scratch registers not in use.")
   (live :initform '() :accessor emitter-live
         :documentation "The scratch registers in use, most recently allocated first.")
   (locals :initform '() :accessor emitter-locals
           :documentation "An alist from local names to their slots.")
   (slot-count :initform 0 :accessor emitter-slot-count
               :documentation "The number of slots of the frame used so far.")
   (arguments :initform '() :accessor emitter-arguments
              :documentation "An alist from the names of the arguments of a routine
to their positions.")
   (instruction :initform nil :accessor emitter-instruction
                :documentation "The instruction whose action is translated, or NIL.")
   (exits :initform '() :accessor emitter-exits
          :documentation "The labels that end the loops being translated, innermost first.")
   (return-label :initform nil :accessor emitter-return-label
                 :documentation "The label of the epilogue of the routine being
translated, or NIL outside a routine.")
   (native :initform nil :accessor emitter-native
           :documentation "True while the action of an instruction is translated
for native code (see TRANSLATE-NATIVE).")
   (native-end :initform nil :accessor emitter-native-end
               :documentation "The label of the end of the native code of the
instruction being translated for native code.")
   (holes :initform '() :accessor emitter-holes
          :documentation "An alist from the sentinel values loaded in native code
to the holes they stand for: the name of an operand, or :POSITION.")
   (placements :initarg :placements :initform '() :reader emitter-placements
               :documentation "An alist from the names of values (strings) to the
operands, registers or slots, in which an allocator has placed them (see
LOWER-PLACED).")
   (used :initform '() :accessor emitter-used
         :documentation "The scratch registers allocated so far, each once.")
   (calls :initform nil :accessor emitter-calls
          :documentation "True once a template of a call has been emitted."))
  (:documentation "The state of the translation of the semantic expressions of a
machine into the assembly language of a target."))

(defvar *label-counter* 0
  "The number of labels generated so far, for unique local labels.")

(defun new-label ()
  "Return a new local label of the assembler."
  (format nil ".L~D" (incf *label-counter*)))

(defun mangle (prefix name)
  "Return a label of the assembler for NAME, a symbol or string, with PREFIX."
  (with-output-to-string (stream)
    (write-string prefix stream)
    (loop for character across (string-downcase (string name))
          do (write-char (if (alphanumericp character) character #\_) stream))))

(defun make-emitter (target machine &key (scratch (convention target :scratch)) placements)
  "Return an EMITTER for MACHINE on TARGET, with the storage of MACHINE assigned
to the storage registers of TARGET in order. SCRATCH names the registers that
the emitter may allocate as temporaries, by default the convention :SCRATCH of
TARGET. PLACEMENTS is an alist from the names of values to their operands."
  (let ((registers (convention target :storage-registers))
        (storage '()))
    (dolist (entry (machine-storage machine))
      (when (null registers)
        (error "The target has too few registers for the storage of the machine."))
      (push (cons (symbol-name (first entry)) (register-operand (pop registers)))
            storage))
    (make-instance 'emitter
                   :target target :machine machine :storage (nreverse storage)
                   :free (mapcar #'register-operand scratch)
                   :placements placements)))

(defun emit-line (emitter line)
  "Add LINE to the output of EMITTER."
  (push line (emitter-lines emitter)))

;;; Rendering templates

(defun %literal-value (form bindings)
  "Evaluate FORM, a literal of a template: an integer, a variable bound to an
integer, or (+ ...), (- ...) or (* ...) of literals."
  (cond ((integerp form) form)
        ((affix-variable-p form)
         (let ((value (cdr (assoc (symbol-name form) bindings :test #'string-equal))))
           (unless (integerp value)
             (error "~A is not bound to an integer." form))
           value))
        ((and (consp form) (symbolp (first form)) (member (symbol-name (first form)) '("+" "-" "*") :test #'string=))
         (apply (intern (symbol-name (first form)) '#:common-lisp)
                (mapcar (lambda (argument) (%literal-value argument bindings)) (rest form))))
        (t (error "~S is not a literal of a template." form))))

(defun %render-operand (emitter form bindings)
  "Return the text of the operand FORM of a template under BINDINGS."
  (cond ((stringp form) form)
        ((integerp form) (princ-to-string form))
        ((affix-variable-p form)
         (let ((binding (assoc (symbol-name form) bindings :test #'string-equal)))
           (unless binding
             (error "The variable ~A of a template is not bound." form))
           (let ((value (cdr binding)))
             (if (stringp value) value (princ-to-string value)))))
        ((and (consp form) (keywordp (first form)))
         (%sub-register (emitter-target emitter)
                        (%render-operand emitter (second form) bindings)
                        (first form)))
        ((and (consp form) (symbolp (first form)) (member (symbol-name (first form)) '("+" "-" "*") :test #'string=))
         (princ-to-string (%literal-value form bindings)))
        ((consp form)
         (apply #'concatenate 'string
                (mapcar (lambda (part) (%render-operand emitter part bindings)) form)))
        (t (error "~S is not an operand of a template." form))))

(defun %render-instruction (emitter form bindings)
  "Return the line of assembler for the instruction FORM of a template."
  (if (eq (first form) :label)
      (format nil "~A:" (%render-operand emitter (second form) bindings))
      (format nil "~8T~A~@[~8T~{~A~^, ~}~]"
              (first form)
              (mapcar (lambda (operand) (%render-operand emitter operand bindings))
                      (rest form)))))

(defun named-template (emitter key)
  "Return the properties of the template named KEY of the target of EMITTER."
  (or (cdr (assoc key (target-named-templates (emitter-target emitter))))
      (error "The target has no template ~S." key)))

(defun %pc-binding (emitter)
  "Return the binding of ?PC: the register of the program counter."
  (let ((entry (find :program-counter (machine-storage (emitter-machine emitter))
                     :key #'second)))
    (and entry
         (cons "?PC" (cdr (assoc (symbol-name (first entry)) (emitter-storage emitter)
                                 :test #'string=))))))

(defparameter +call-templates+
  '(:call :call-address :system-call :system-call-block :host-call)
  "The named templates that call code which may change any register other than
the storage of the machine.")

(defun emit-named (emitter key &rest bindings)
  "Emit the template named KEY with BINDINGS, a property list of variable names
(strings such as \"?VALUE\") and values."
  (let ((alist (loop for (name value) on bindings by #'cddr collect (cons name value)))
        (pc (%pc-binding emitter)))
    (when pc (push pc alist))
    (when (member key +call-templates+)
      (setf (emitter-calls emitter) t))
    (dolist (form (getf (named-template emitter key) :emit))
      (emit-line emitter (%render-instruction emitter form alist)))))

(defun render-named-operand (emitter key &rest bindings)
  "Return the operand given by the template named KEY with BINDINGS; the
template's :EMIT holds a single operand form."
  (let ((alist (loop for (name value) on bindings by #'cddr collect (cons name value))))
    (%render-operand emitter (first (getf (named-template emitter key) :emit)) alist)))

(defun emit-move (emitter source destination)
  "Emit a copy of the operand SOURCE to the operand DESTINATION: nothing when
they are the same, the template :MOVE when either is a register, and the
template :MOVE-MEMORY, which passes through a fixed scratch register, when
both are in memory."
  (let ((target (emitter-target emitter)))
    (unless (equal source destination)
      (emit-named emitter
                  (if (or (register-operand-p target source)
                          (register-operand-p target destination))
                      :move
                      :move-memory)
                  "?SOURCE" source "?DESTINATION" destination))))

;;; Temporaries

(defun allocate-temporary (emitter)
  "Allocate a scratch register of EMITTER and return its operand."
  (let ((register (pop (emitter-free emitter))))
    (unless register
      (error "The expression needs more scratch registers than the target has."))
    (push register (emitter-live emitter))
    (pushnew register (emitter-used emitter) :test #'string=)
    register))

(defun free-temporary (emitter register)
  "Return the scratch REGISTER to EMITTER. Other operands are ignored."
  (when (member register (emitter-live emitter) :test #'string=)
    (setf (emitter-live emitter) (remove register (emitter-live emitter) :test #'string=))
    (push register (emitter-free emitter))))

(defun %temporary-p (emitter operand)
  "True when OPERAND is a scratch register in use."
  (member operand (emitter-live emitter) :test #'string=))

;;; Pattern matching

(defun %match (pattern expression bindings)
  "Match EXPRESSION against PATTERN, extending the alist BINDINGS. A variable
binds an integer or a subexpression. Return the bindings and true, or NIL and
false."
  (cond ((affix-variable-p pattern)
         (values (acons (symbol-name pattern) expression bindings) t))
        ((symbolp pattern)
         (if (and (symbolp expression) (string-equal (symbol-name pattern) (symbol-name expression)))
             (values bindings t)
             (values nil nil)))
        ((integerp pattern)
         (if (eql pattern expression) (values bindings t) (values nil nil)))
        ((and (consp pattern) (consp expression) (= (length pattern) (length expression)))
         (loop for p in pattern
               for e in expression
               do (multiple-value-bind (extended matched) (%match p e bindings)
                    (unless matched (return (values nil nil)))
                    (setf bindings extended))
               finally (return (values bindings t))))
        (t (values nil nil))))

(defun %constraint-holds-p (constraint value)
  "True when the integer VALUE satisfies the constraint keyword CONSTRAINT."
  (and (integerp value)
       (ecase constraint
         (:imm32 (<= (- (expt 2 31)) value (1- (expt 2 31))))
         (:imm8 (<= 0 value 63)))))

(defun find-pattern-template (emitter expression)
  "Return the first template of the target of EMITTER whose pattern matches
EXPRESSION and whose constraints hold, with the bindings of the match."
  (dolist (entry (target-pattern-templates (emitter-target emitter)) (values nil nil))
    (multiple-value-bind (bindings matched) (%match (car entry) expression '())
      (when (and matched
                 (every (lambda (where)
                          (%constraint-holds-p
                           (second where)
                           (cdr (assoc (symbol-name (first where)) bindings :test #'string=))))
                        (getf (cdr entry) :where)))
        (return (values (cdr entry) bindings))))))

;;; Names

(defun %storage-operand (emitter name)
  "Return the register operand of the storage NAME, or NIL."
  (and (symbolp name)
       (cdr (assoc (symbol-name name) (emitter-storage emitter) :test #'string-equal))))

(defun %placed-operand (emitter name)
  "Return the operand in which the value NAME was placed, or NIL."
  (and (symbolp name)
       (cdr (assoc (symbol-name name) (emitter-placements emitter) :test #'string-equal))))

(defun %placed-register (emitter name)
  "Return the register in which the value NAME was placed, or NIL when it was
not placed or was placed in a slot."
  (let ((operand (%placed-operand emitter name)))
    (and operand (register-operand-p (emitter-target emitter) operand) operand)))

(defun %local-operand (emitter name)
  "Return the frame operand of the local or argument NAME, or NIL."
  (and (symbolp name)
       (let ((local (assoc (symbol-name name) (emitter-locals emitter) :test #'string-equal))
             (argument (assoc (symbol-name name) (emitter-arguments emitter)
                              :test #'string-equal)))
         (cond (local (render-named-operand emitter :local "?N" (cdr local)))
               (argument (render-named-operand emitter :argument "?N" (cdr argument)))))))

(defun %operand-expression (emitter name)
  "Return (operand width signedness offset) for the operand NAME of the
instruction being translated, or NIL."
  (let ((instruction (emitter-instruction emitter)))
    (when (and instruction (symbolp name))
      (when (emitter-native emitter)
        (return-from %operand-expression
          (and (find (symbol-name name) (instruction-parameters instruction)
                     :key (lambda (parameter) (symbol-name (first parameter))) :test #'string=)
               (list 'hole (intern (symbol-name name) :keyword)))))
      (loop with offset = 0
            for (field width constant) in (instruction-image instruction)
            when (and (null constant) (string= (symbol-name field) (symbol-name name)))
              return (list 'operand width
                           (if (%signed-type-p (emitter-machine emitter)
                                               (%parameter-type instruction field))
                               :signed :unsigned)
                           offset)
            do (incf offset (/ width 8))))))

(defun %head (expression)
  "Return the name of the operator of EXPRESSION, upcased, or NIL."
  (and (consp expression) (symbolp (first expression)) (string-upcase (symbol-name (first expression)))))


;;; Native code

(defparameter +sentinel-base+ #x7E5A1E0000000000
  "The base of the sentinel values that stand for the holes of native code: the
value of hole I is this plus I. No other constant of an action is expected to
take these values; TRANSLATE-NATIVE checks that each is found once.")

(defun %hole-value (emitter hole)
  "The sentinel value that stands for HOLE, an operand name or :POSITION, in the
native code being translated by EMITTER, allocated on first use."
  (let ((entry (find hole (emitter-holes emitter) :key #'cdr :test #'equal)))
    (if entry
        (car entry)
        (let ((value (+ +sentinel-base+ (length (emitter-holes emitter)))))
          (push (cons value hole) (emitter-holes emitter))
          value))))

(defun %native-rewrite (emitter expression)
  "EXPRESSION rewritten by the first rule of the :REWRITE of the machine that
matches it, while translating for native code, or EXPRESSION itself."
  (if (not (emitter-native emitter))
      expression
      (dolist (rule (getf (machine-native (emitter-machine emitter)) :rewrite) expression)
        (multiple-value-bind (bindings matched) (%match (first rule) expression '())
          (when matched
            (return (substitute-affixes (second rule)
                                        (mapcar (lambda (binding)
                                                  (cons (intern (car binding) '#:eigl-description)
                                                        (cdr binding)))
                                                bindings))))))))

(defun %program-counter-p (emitter name)
  "True when NAME names the program counter of the machine of EMITTER."
  (let ((entry (find :program-counter (machine-storage (emitter-machine emitter)) :key #'second)))
    (and entry (symbolp name) (string-equal (symbol-name (first entry)) (symbol-name name)))))

;;; Values

(defun move-to-temporary (emitter source)
  "Copy the operand SOURCE into a new temporary and return it."
  (let ((register (allocate-temporary emitter)))
    (emit-move emitter source register)
    register))

(defun lower-value (emitter expression)
  "Emit code that computes the value of EXPRESSION, and return the operand of a
new temporary that holds it. The caller frees the temporary."
  (setf expression (%native-rewrite emitter expression))
  (let ((head (%head expression)))
    (cond ((stringp expression)
           ;; An operand already computed into a temporary: its ownership
           ;; passes to the caller.
           expression)
          ((integerp expression)
           (lower-value emitter (list (quote constant) (quote w64) expression)))
          ((and (symbolp expression) (emitter-native emitter) (%program-counter-p emitter expression))
           (lower-value emitter (or (getf (machine-native (emitter-machine emitter)) :program-counter)
                                    (error "The machine gives no :PROGRAM-COUNTER for native code."))))
          ((symbolp expression)
           (let ((operand (or (%storage-operand emitter expression)
                              (%local-operand emitter expression)
                              (%placed-operand emitter expression))))
             (cond (operand (move-to-temporary emitter operand))
                   ((%operand-expression emitter expression)
                    (lower-value emitter (%operand-expression emitter expression)))
                   (t (error "~A is not storage, a local or an operand." expression)))))
          ((equal head "ADDRESS")
           (let ((register (allocate-temporary emitter)))
             (emit-named emitter :address "?LABEL" (mangle "data_" (second expression))
                         "?RESULT" register)
             register))
          ((equal head "HOLE")
           (let ((register (allocate-temporary emitter)))
             (emit-named emitter :load-constant "?N" (%hole-value emitter (second expression)) "?RESULT" register)
             register))
          ((equal head "POSITION")
           (unless (emitter-native emitter) (error "(position) outside native code."))
           (lower-value emitter (list 'hole :position)))
          ((equal head "JUMP-TARGET")
           ;; The address of the native code of the instruction that the operand
           ;; OFFSET reaches: a hole that the translation fills, as for a jump.
           (unless (emitter-native emitter) (error "(jump-target) outside native code."))
           (let ((register (allocate-temporary emitter)))
             (emit-named emitter :address "?LABEL" "hole_jump" "?RESULT" register)
             register))
          ((equal head "HOST-STACK")
           (let ((register (allocate-temporary emitter)))
             (emit-named emitter :host-stack "?RESULT" register)
             register))
          ((equal head "CALL-ENTRY") (lower-call-entry emitter expression))
          ((equal head "ENTRY-STACK")
           ;; Only in the routine START: the stack pointer at the entry of the
           ;; kernel, where the operating system leaves its arguments.
           (let ((register (allocate-temporary emitter)))
             (emit-named emitter :entry-stack "?RESULT" register)
             register))
          ((equal head "CALL") (or (lower-inline-call emitter expression :value)
                                   (lower-call emitter expression)))
          ((equal head "TRAP") (lower-call emitter (cons 'call (rest expression))))
          ((equal head "SYSTEM-CALL") (lower-system-call emitter expression))
          ((equal head "SYSTEM-CALL-BLOCK") (lower-system-call-block emitter expression))
          ((equal head "HOST-CALL") (lower-host-call emitter expression))
          ((equal head "CALL-ADDRESS") (lower-call-address emitter expression))
          ((equal head "POP")
           (let* ((stack (second expression))
                  (register (lower-value emitter (list 'load 'w64 stack))))
             (lower-effect emitter (list 'set stack
                                         (list 'add 'w64 stack (list 'constant 'w64 8))))
             register))
          ((equal head "PEEK")
           ;; The depth is a literal, or an expression counting words.
           (let ((depth (third expression)))
             (lower-value emitter
                          (list 'load 'w64
                                (list 'add 'w64 (second expression)
                                      (if (integerp depth)
                                          (list 'constant 'w64 (* 8 depth))
                                          (list 'shl 'w64 depth (list 'constant 'w64 3))))))))
          (t (lower-by-template emitter expression)))))

(defparameter +impure-heads+
  '("CALL" "CALL-ADDRESS" "CALL-ENTRY" "TRAP" "SYSTEM-CALL" "SYSTEM-CALL-BLOCK"
    "HOST-CALL" "POP")
  "The operators of expressions that may change the storage of the machine.")

(defun %pure-p (expression)
  "True when EXPRESSION cannot change the storage of the machine."
  (or (atom expression)
      (and (not (member (%head expression) +impure-heads+ :test #'equal))
           (every #'%pure-p (rest expression)))))

(defun %direct-storage (emitter variable value result-variable bindings)
  "The register of the storage that VALUE names, when the template's variable
VARIABLE may be that register itself: VARIABLE is not the template's result,
which the template changes, and no other operand can change the storage before
the template reads it. Otherwise NIL."
  (and (symbolp value)
       (not (and result-variable (string= variable (symbol-name result-variable))))
       (not (and (emitter-native emitter) (%program-counter-p emitter value)))
       (every (lambda (binding) (%pure-p (cdr binding))) bindings)
       (or (%storage-operand emitter value)
           (and (null (%local-operand emitter value)) (%placed-register emitter value)))))

(defun lower-by-template (emitter expression &optional preset)
  "Translate EXPRESSION by the first template whose pattern matches it, and
return the operand of its result, or NIL when the template has no result.
PRESET is an alist from variables of the template to operands that they take
as they are, without being computed into temporaries."
  (multiple-value-bind (template bindings) (find-pattern-template emitter expression)
    (cond (template
           (let* ((result-variable (getf template :result))
                  (operands
                    (loop for (name . value) in (reverse bindings)
                          collect (cons name
                                        (cond ((or (integerp value) (keywordp value)) value)
                                              ((cdr (assoc name preset :test #'string=)))
                                              ((%direct-storage emitter name value
                                                                result-variable bindings))
                                              (t (lower-value emitter value))))))
                  (result (and result-variable
                               (cdr (assoc (symbol-name result-variable) operands
                                           :test #'string=))))
                  (pc (%pc-binding emitter)))
             (when (and (null result)
                        (find-if (lambda (part)
                                   (and (affix-variable-p part)
                                        (string-equal (symbol-name part) "?RESULT")))
                                 (%flatten (getf template :emit))))
               (setf result (allocate-temporary emitter))
               (push (cons "?RESULT" result) operands))
             (when pc (push pc operands))
             (dolist (form (getf template :emit))
               (emit-line emitter (%render-instruction emitter form operands)))
             (loop for (nil . value) in operands
                   when (and (stringp value) (not (equal value result)))
                     do (free-temporary emitter value))
             result))
          ((equal (%head expression) "CONSTANT")
           (let ((register (allocate-temporary emitter)))
             (emit-named emitter :load-constant "?N" (third expression) "?RESULT" register)
             register))
          (t (error "No template of the target matches ~S." expression)))))

(defun %flatten (tree)
  "Return the atoms of TREE in order."
  (cond ((null tree) nil)
        ((atom tree) (list tree))
        (t (append (%flatten (car tree)) (%flatten (cdr tree))))))

;;; Inline routines

(defvar *inlining* '()
  "The names of the routines being expanded in place, innermost first, so that a
routine that calls itself is not expanded without end.")

(defun %inline-routine (emitter name)
  "The routine of the machine of EMITTER named NAME when it is inline and is
not already being expanded, or NIL."
  (let ((routine (find (string name) (machine-routines (emitter-machine emitter))
                       :key (lambda (routine) (symbol-name (routine-name routine)))
                       :test #'string-equal)))
    (and routine
         (routine-inline routine)
         (not (member (symbol-name (routine-name routine)) *inlining* :test #'string=))
         routine)))

(defun %occurrences (name tree)
  "The number of occurrences in TREE of symbols named NAME."
  (cond ((symbolp tree) (if (and tree (string-equal (symbol-name tree) name)) 1 0))
        ((consp tree) (+ (%occurrences name (car tree)) (%occurrences name (cdr tree))))
        (t 0)))

(defun %replace-symbols (tree alist)
  "TREE with each symbol whose name is a key of ALIST, a string, replaced by
the value of that key."
  (cond ((and (symbolp tree) tree)
         (let ((entry (assoc (symbol-name tree) alist :test #'string-equal)))
           (if entry (cdr entry) tree)))
        ((consp tree) (cons (%replace-symbols (car tree) alist)
                            (%replace-symbols (cdr tree) alist)))
        (t tree)))

(defun %contains-return-p (tree)
  "True when TREE contains a (return ...) form."
  (and (consp tree)
       (or (equal (%head tree) "RETURN")
           (some #'%contains-return-p tree))))

(defun %strip-final-return (form)
  "FORM, the action of a routine, without its final (return value), as an
effect: the value, when it is not a constant, is kept as an effect. Returns
the form and true, or NIL and false when a return occurs elsewhere."
  (let ((head (%head form)))
    (cond ((equal head "RETURN")
           (let ((value (second form)))
             (values (if (or (null value) (equal (%head value) "CONSTANT")) '(seq) value) t)))
          ((member head '("SEQ" "LET") :test #'equal)
           (let* ((prefix (if (equal head "LET") 2 1))
                  (body (nthcdr prefix form)))
             (if (or (null body) (some #'%contains-return-p (butlast body)))
                 (values nil nil)
                 (multiple-value-bind (last ok) (%strip-final-return (car (last body)))
                   (if ok
                       (values (append (subseq form 0 prefix) (butlast body) (list last)) t)
                       (values nil nil))))))
          ((%contains-return-p form) (values nil nil))
          (t (values form t)))))

(defun lower-inline-call (emitter expression mode)
  "Expand (call routine argument ...) in place when ROUTINE is inline. With
MODE :VALUE, the action of the routine must be (return value), and each
parameter occur in it at most once or receive a symbol or a constant; the
arguments are then substituted into the value, and the operand of a new
temporary holding it is returned. With MODE :EFFECT, the routine's only return
must be its last form; the arguments are bound to fresh locals, and the action
is performed for its effect, returning T. Returns NIL, emitting nothing, when
the call cannot be expanded."
  (let* ((routine (%inline-routine emitter (second expression)))
         (action (and routine (routine-action routine)))
         (parameters (and routine (mapcar (lambda (parameter) (symbol-name (first parameter)))
                                          (routine-parameters routine))))
         (arguments (cddr expression)))
    (when (and routine (= (length parameters) (length arguments)))
      (let ((*inlining* (cons (symbol-name (routine-name routine)) *inlining*)))
        (ecase mode
          (:value
           (when (and (equal (%head action) "RETURN")
                      (second action)
                      (every (lambda (name argument)
                               (or (<= (%occurrences name (second action)) 1)
                                   (atom argument)
                                   (equal (%head argument) "CONSTANT")))
                             parameters arguments))
             (lower-value emitter
                          (%replace-symbols (second action) (mapcar #'cons parameters arguments)))))
          (:effect
           (multiple-value-bind (body ok) (%strip-final-return action)
             (when ok
               (let* ((fresh (mapcar (lambda (name) (make-symbol (format nil "~A/~A" (new-label) name)))
                                     parameters))
                      (renamed (%replace-symbols body (mapcar #'cons parameters fresh))))
                 (lower-effect emitter
                               (if parameters
                                   (list 'let (mapcar #'list fresh arguments) renamed)
                                   renamed))
                 t)))))))))

(defun lower-call (emitter expression)
  "Emit a call of the routine named by (call routine argument ...) and return a
new temporary holding its result. Temporaries in use other than the arguments
are saved around the call, since the routine may change any scratch register."
  (let* ((temporaries (mapcar (lambda (argument) (lower-value emitter argument))
                              (cddr expression)))
         (saved (remove-if (lambda (register)
                             (member register temporaries :test #'equal))
                           (reverse (emitter-live emitter)))))
    (dolist (register saved)
      (emit-named emitter :save "?VALUE" register))
    (dolist (temporary (reverse temporaries))
      (emit-named emitter :push-argument "?VALUE" temporary))
    (emit-named emitter :call "?ROUTINE" (mangle "routine_" (second expression)))
    (when temporaries
      (emit-named emitter :drop-arguments "?N" (length temporaries)))
    (dolist (register (reverse saved))
      (emit-named emitter :restore "?VALUE" register))
    (mapc (lambda (temporary) (free-temporary emitter temporary)) temporaries)
    (move-to-temporary emitter (register-operand (convention (emitter-target emitter) :result)))))

(defun lower-call-address (emitter expression)
  "Emit a call of the native code at the address that (call-address address)
computes, which follows the convention of a routine without arguments: it
may change any scratch register, uses the storage of the machine as routines
do, and returns its result in the register of results. Return a new temporary
holding the result. Temporaries in use are saved around the call."
  (let* ((address (lower-value emitter (second expression)))
         (saved (remove address (reverse (emitter-live emitter)) :test #'equal)))
    (dolist (register saved)
      (emit-named emitter :save "?VALUE" register))
    (emit-named emitter :call-address "?ADDRESS" address)
    (dolist (register (reverse saved))
      (emit-named emitter :restore "?VALUE" register))
    (free-temporary emitter address)
    (move-to-temporary emitter (register-operand (convention (emitter-target emitter) :result)))))

(defun lower-call-entry (emitter expression)
  "Emit a call of the entry named by (call-entry name), which shares the frame
of the interpreter, and return a new temporary holding its result. Temporaries
in use are saved around the call."
  (let ((saved (reverse (emitter-live emitter))))
    (dolist (register saved)
      (emit-named emitter :save "?VALUE" register))
    (emit-named emitter :call "?ROUTINE" (mangle "entry_" (second expression)))
    (dolist (register (reverse saved))
      (emit-named emitter :restore "?VALUE" register))
    (move-to-temporary emitter (register-operand (convention (emitter-target emitter) :result)))))

(defun lower-system-call (emitter expression)
  "Emit a call of the operating system for (system-call number argument ...)
and return a new temporary holding its result. Temporaries in use are saved
around the call, which may change any scratch register."
  (let* ((target (emitter-target emitter))
         (temporaries (mapcar (lambda (argument) (lower-value emitter argument))
                              (cddr expression)))
         (saved (reverse (emitter-live emitter)))
         (count (length saved)))
    (dolist (register saved)
      (emit-named emitter :save "?VALUE" register))
    (loop for temporary in temporaries
          for argument in (convention target :system-call-arguments)
          for index = (position temporary saved :test #'string=)
          do (emit-move emitter
                        (render-named-operand emitter :saved "?N" (- count index 1))
                        (register-operand argument)))
    (emit-named emitter :load-constant "?N" (second expression)
                "?RESULT" (register-operand (convention target :result)))
    (emit-named emitter :system-call)
    (dolist (register (reverse saved))
      (emit-named emitter :restore "?VALUE" register))
    (mapc (lambda (temporary) (free-temporary emitter temporary)) temporaries)
    (move-to-temporary emitter (register-operand (convention target :result)))))

(defun lower-system-call-block (emitter expression)
  "Emit a call of the operating system for (system-call-block number block),
whose number is a value and whose arguments are the words at the address
BLOCK, as many as the target passes in registers. Return a new temporary
holding its result. Temporaries in use are saved around the call."
  (let* ((target (emitter-target emitter))
         (number (lower-value emitter (second expression)))
         (block (lower-value emitter (third expression)))
         (saved (reverse (emitter-live emitter))))
    (dolist (register saved)
      (emit-named emitter :save "?VALUE" register))
    (emit-named emitter :system-call-block "?NUMBER" number "?BLOCK" block)
    (dolist (register (reverse saved))
      (emit-named emitter :restore "?VALUE" register))
    (free-temporary emitter number)
    (free-temporary emitter block)
    (move-to-temporary emitter (register-operand (convention target :result)))))

(defun lower-host-call (emitter expression)
  "Emit a call of the function of the host named by (host-call name argument
...), through the calling convention of the host, and return a new temporary
holding its result. The arguments are evaluated one at a time into an area of
the machine stack, aligned as the convention requires, so that a call may take
more arguments than there are scratch registers. Temporaries in use are saved
around the call."
  (let* ((target (emitter-target emitter))
         (arguments (cddr expression))
         (area (* 8 (max 4 (length arguments))))
         ;; The area, then a word for the stack pointer before the call, in a
         ;; multiple of 16 octets.
         (frame (* 16 (ceiling (+ area 8) 16)))
         (saved (reverse (emitter-live emitter))))
    (dolist (register saved)
      (emit-named emitter :save "?VALUE" register))
    (emit-named emitter :host-frame "?FRAME" frame)
    (loop for argument in arguments
          for index from 0
          do (let ((value (lower-value emitter argument)))
               (emit-named emitter :host-argument "?VALUE" value "?N" index)
               (free-temporary emitter value)))
    (emit-named emitter :host-call "?FUNCTION" (second expression) "?FRAME" frame)
    (dolist (register (reverse saved))
      (emit-named emitter :restore "?VALUE" register))
    (move-to-temporary emitter (register-operand (convention target :result)))))

;;; Effects

(defun %lower-in-place (emitter place destination value)
  "When VALUE, an expression to be stored in the storage PLACE whose register
is DESTINATION, matches a template whose result is the operand PLACE itself,
as (sub w64 stack (constant w64 8)) does, emit that template on DESTINATION
and return DESTINATION. Otherwise emit nothing and return NIL."
  (and (%storage-operand emitter place)
       (not (and (emitter-native emitter) (%program-counter-p emitter place)))
       (%pure-p value)
       (multiple-value-bind (template bindings) (find-pattern-template emitter value)
         (let* ((result-variable (and template (getf template :result)))
                (operand (and result-variable
                              (cdr (assoc (symbol-name result-variable) bindings
                                          :test #'string=)))))
           (and (symbolp operand)
                (string-equal (symbol-name operand) (symbol-name place))
                (lower-by-template emitter value
                                   (list (cons (symbol-name result-variable) destination))))))))

(defun %control-transfer-p (expression)
  "True when EXPRESSION ends the action of an instruction by transferring control."
  (member (%head expression) '("NEXT" "JUMP" "DISPATCH" "HOST-RETURN" "JUMP-ADDRESS" "INTERPRET") :test #'equal))

(defun lower-effect (emitter expression)
  "Emit code that performs EXPRESSION for its effect."
  (setf expression (%native-rewrite emitter expression))
  (let ((head (%head expression)))
    (cond
      ((equal head "SEQ")
       (dolist (form (rest expression)) (lower-effect emitter form)))
      ((equal head "LET")
       (let ((saved (emitter-locals emitter)))
         (dolist (binding (second expression))
           (let ((register (lower-value emitter (second binding)))
                 (slot (emitter-slot-count emitter)))
             (incf (emitter-slot-count emitter))
             (push (cons (symbol-name (first binding)) slot) (emitter-locals emitter))
             (emit-move emitter register (render-named-operand emitter :local "?N" slot))
             (free-temporary emitter register)))
         (dolist (form (cddr expression)) (lower-effect emitter form))
         (setf (emitter-locals emitter) saved)))
      ((equal head "SET")
       (let* ((place (second expression))
              (destination (or (%storage-operand emitter place)
                               (%local-operand emitter place)
                               (%placed-operand emitter place)
                               (error "~A is not storage, a local or a placed value." place)))
              (value (third expression))
              ;; Storage copied to a place needs no temporary.
              (register (or (and (symbolp value)
                                 (not (and (emitter-native emitter) (%program-counter-p emitter value)))
                                 (%storage-operand emitter value))
                            (%lower-in-place emitter place destination value)
                            (lower-value emitter value))))
         (emit-move emitter register destination)
         (free-temporary emitter register)))
      ((equal head "PUSH")
       ;; The value is computed before the stack pointer changes, since it may
       ;; refer to the stack.
       (let* ((stack (second expression))
              (register (lower-value emitter (third expression))))
         (lower-effect emitter (list 'set stack (list 'sub 'w64 stack (list 'constant 'w64 8))))
         (lower-by-template emitter (list 'store 'w64 stack register))))
      ((equal head "IF")
       (let ((else-label (new-label))
             (end-label (new-label))
             (condition (lower-value emitter (second expression))))
         (emit-named emitter :branch-zero "?VALUE" condition "?LABEL" else-label)
         (free-temporary emitter condition)
         (lower-effect emitter (third expression))
         (emit-named emitter :jump "?LABEL" end-label)
         (emit-named emitter :label "?LABEL" else-label)
         (when (fourth expression) (lower-effect emitter (fourth expression)))
         (emit-named emitter :label "?LABEL" end-label)))
      ((equal head "LOOP")
       (let ((start (new-label)) (end (new-label)))
         (emit-named emitter :label "?LABEL" start)
         (push end (emitter-exits emitter))
         (dolist (form (rest expression)) (lower-effect emitter form))
         (pop (emitter-exits emitter))
         (emit-named emitter :jump "?LABEL" start)
         (emit-named emitter :label "?LABEL" end)))
      ((equal head "EXIT")
       (unless (emitter-exits emitter) (error "(exit) outside a loop."))
       (emit-named emitter :jump "?LABEL" (first (emitter-exits emitter))))
      ((equal head "RETURN")
       (when (second expression)
         (let ((register (lower-value emitter (second expression))))
           (emit-move emitter register
                      (register-operand (convention (emitter-target emitter) :result)))
           (free-temporary emitter register)))
       (emit-named emitter :jump "?LABEL" (or (emitter-return-label emitter)
                                              (error "(return) outside a routine."))))
      ((and (emitter-native emitter) (member head '("NEXT" "DISPATCH") :test #'equal))
       ;; In native code, the next instruction follows; a dispatch, after a
       ;; trap, also continues there.
       (emit-named emitter :jump "?LABEL" (emitter-native-end emitter)))
      ((and (emitter-native emitter) (equal head "JUMP"))
       ;; The target is the native code of the instruction that the operand
       ;; reaches, a hole that the translation fills.
       (unless (and (symbolp (second expression)) (%operand-expression emitter (second expression)))
         (error "In native code, (jump ...) takes an operand: ~S." expression))
       (emit-named emitter :jump "?LABEL" "hole_jump"))
      ((member head '("SAVE-NATIVE-REGISTERS" "RESTORE-NATIVE-REGISTERS") :test #'equal)
       ;; The operand names the item of data that holds the head of the chain
       ;; of save records; only the kernel's entries use these effects.
       (when (emitter-native emitter)
         (error "~S in native code." expression))
       (emit-named emitter (if (equal head "SAVE-NATIVE-REGISTERS") :save-native :restore-native)
                   "?HEAD" (mangle "data_" (second expression))))
      ((equal head "SET-HOST-STACK")
       (let ((register (lower-value emitter (second expression))))
         (emit-named emitter :set-host-stack "?VALUE" register)
         (free-temporary emitter register)))
      ((equal head "INTERPRET")
       ;; Dispatches the instruction at the program counter, in native code too:
       ;; native code enters the interpreter so.
       (emit-named emitter :dispatch))
      ((equal head "HOST-RETURN")
       (emit-named emitter :host-return))
      ((equal head "JUMP-ADDRESS")
       (let ((register (lower-value emitter (second expression))))
         (emit-named emitter :jump-address "?ADDRESS" register)
         (free-temporary emitter register)))
      ((equal head "NEXT")
       (emit-named emitter :advance "?N" (instruction-length (emitter-instruction emitter)))
       (emit-named emitter :dispatch))
      ((equal head "JUMP")
       (let ((register (lower-value emitter (second expression))))
         (when (emitter-instruction emitter)
           (emit-named emitter :advance "?N" (instruction-length (emitter-instruction emitter))))
         (emit-named emitter :advance-by "?VALUE" register)
         (free-temporary emitter register)
         (emit-named emitter :dispatch)))
      ((equal head "DISPATCH")
       (emit-named emitter :dispatch))
      ((member head '("STORE") :test #'equal)
       (lower-by-template emitter expression))
      ((and (equal head "CALL") (lower-inline-call emitter expression :effect)))
      (t
       (let ((register (lower-value emitter expression)))
         (when register (free-temporary emitter register)))))))

(defun lower-expression (target machine expression)
  "Return the lines of assembler that perform EXPRESSION, a semantic expression
of MACHINE, on TARGET. Intended for tests and inspection."
  (let ((emitter (make-emitter target machine)))
    (lower-effect emitter expression)
    (reverse (emitter-lines emitter))))

(defun %register-names (target)
  "An alist from the names of the registers of TARGET and of their parts, as
operands (such as \"%eax\"), to the operands of the whole registers."
  (loop for (name . properties) in (target-registers target)
        for whole = (register-operand name)
        collect (cons whole whole)
        append (loop for key in '(:low32 :low16 :low8)
                     for part = (getf properties key)
                     when part collect (cons part whole))))

(defun %registers-in (target lines)
  "The whole registers of TARGET named in LINES, or changed by an instruction of
LINES without being named (the convention :IMPLICIT-CHANGES of TARGET), each
once, in the order of the registers of TARGET."
  (let ((names (%register-names target))
        (implicit (let ((entry (assoc :implicit-changes (target-conventions target))))
                    (and entry (cdr entry))))
        (found '()))
    (dolist (line lines)
      (let* ((text (string-left-trim '(#\Space #\Tab) line))
             (mnemonic (subseq text 0 (or (position-if (lambda (c) (member c '(#\Space #\Tab))) text)
                                          (length text))))
             (entry (assoc mnemonic implicit :test #'string-equal)))
        (dolist (register (rest entry))
          (pushnew (register-operand register) found :test #'string=))))
    (dolist (line lines)
      (loop with start = 0
            for position = (position #\% line :start start)
            while position
            do (let* ((end (or (position-if-not #'alphanumericp line :start (1+ position))
                               (length line)))
                      (entry (assoc (subseq line position end) names :test #'string=)))
                 (when entry (pushnew (cdr entry) found :test #'string=))
                 (setf start end))))
    (remove-if-not (lambda (whole) (member whole found :test #'string=))
                   (mapcar (lambda (entry) (register-operand (car entry))) (target-registers target)))))

(defun lower-placed (target machine expression placements &key (scratch (convention target :scratch)))
  "Return the lines of assembler that perform EXPRESSION, a semantic expression
of MACHINE, on TARGET, with the values that EXPRESSION names placed by an
allocator, and as a second value the registers that the lines may change.

PLACEMENTS is an alist from the names of the values, symbols or strings, to
their operands: registers, such as \"%rsi\", or slots, such as \"16(%r13)\". A
value is read from its operand, and (set name value) stores into it. Locals
bound by LET shadow placements; the storage of MACHINE may not be placed.
SCRATCH names the registers that the lowering may use as temporaries, by
default the convention :SCRATCH of TARGET; none of them may hold a placement.

The registers changed are those that the lines name, or that their
instructions change without naming them (the convention :IMPLICIT-CHANGES of
TARGET, such as RDX for CQTO), other than the storage of MACHINE and the
registers of PLACEMENTS: the temporaries, and the registers that templates use
by name, such as RCX for a shift. When the lines call code, a routine of the
kernel, native code or the host, they are every register of TARGET other than
the storage of MACHINE. A register of PLACEMENTS changes only when EXPRESSION sets
its value."
  (let* ((placements (mapcar (lambda (entry) (cons (string (car entry)) (cdr entry))) placements))
         (emitter (make-emitter target machine :scratch scratch :placements placements))
         (storage (mapcar #'cdr (emitter-storage emitter)))
         (placed (remove-if-not (lambda (operand) (register-operand-p target operand))
                                (mapcar #'cdr placements))))
    (dolist (entry placements)
      (when (%storage-operand emitter (intern (car entry) :keyword))
        (error "~A is storage of the machine and cannot be placed." (car entry))))
    (dolist (register scratch)
      (when (member (register-operand register) placed :test #'string=)
        (error "The scratch register ~A holds a placement." register)))
    (lower-effect emitter expression)
    (let ((lines (reverse (emitter-lines emitter))))
      (values lines
              (remove-if (lambda (register)
                           (or (member register storage :test #'string=)
                               (member register placed :test #'string=)))
                         (if (emitter-calls emitter)
                             (mapcar (lambda (entry) (register-operand (car entry)))
                                     (target-registers target))
                             (%registers-in target lines)))))))
