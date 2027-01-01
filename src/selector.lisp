;;;; selector.lisp
;;;; The generator of the native selector of EigenLisp Core.
;;;;
;;;; Copyright (c) 2027 The EigenLisp Contributors. MIT License.
;;;;
;;;; The native back end of Core selects and encodes the instructions of each
;;;; machine operation from patterns and encoders that this generator writes,
;;;; once, when Core is built (design-specification, native back end draft 0,
;;;; section 3.1). A pattern is the lowering of one machine operation, by
;;;; LOWER-PLACED, with its operands placed in registers and slots chosen here,
;;;; whose registers, displacements, constants and labels become holes. The
;;;; file written holds the patterns, an encoder for each encoding of the
;;;; instruction set that they use, and the functions that fill a pattern and
;;;; assemble a function, so that Core needs nothing else of the Metamachine.

(in-package #:eigl-metamachine)

;;; The machine operations

(defparameter *binary-operators*
  '(add sub mul and or xor shl shr sar div-s rem-s div-u rem-u
    eq ne lt-s le-s lt-u le-u add-overflow-p sub-overflow-p mul-overflow-p
    fadd fsub fmul fdiv flt fle feq)
  "The operators of the description notation that the machine operations
apply to two operands of 64 bits.")

(defparameter *unary-operators* '(not neg fsqrt float truncate-float)
  "The operators that the machine operations apply to one operand of 64 bits.")

(defparameter *constant-operators* '((add :imm32) (sub :imm32) (shl :imm8) (shr :imm8) (sar :imm8))
  "The binary operators whose second operand may be a constant, with the class
of the constants that their templates admit.")

(defun machine-operations ()
  "The machine operations of the native back end, each a list (NAME FORM
ROLES): FORM is an expression of the description notation whose operands are
the symbols A and B, read, D, set, K, a constant, and L, a label; ROLES is an
alist from each operand to the classes of its locations, :REGISTER and :SLOT,
or the class of its constants, :IMM8 (a count of 0 to 63), :IMM32 or :IMM64,
or :LABEL."
  (let ((value '(:register :slot)))
    (append
     `((move (set d a) ((a . ,value) (d . ,value)))
       (constant (set d (constant w64 k)) ((k :imm64) (d . ,value))))
     (loop for operator in *binary-operators*
           collect `(,operator (set d (,operator w64 a b)) ((a . ,value) (b . ,value) (d . ,value))))
     (loop for (operator class) in *constant-operators*
           collect `(,(intern (format nil "~A-CONSTANT" operator) '#:eigl-metamachine)
                     (set d (,operator w64 a (constant w64 k)))
                     ((a . ,value) (k ,class) (d . ,value))))
     (loop for operator in *unary-operators*
           collect `(,operator (set d (,operator w64 a)) ((a . ,value) (d . ,value))))
     (loop for (name extension width) in '((sext-32 sext w32) (sext-16 sext w16) (sext-8 sext w8)
                                          (zext-32 zext w32) (zext-16 zext w16) (zext-8 zext w8))
           collect `(,name (set d (,extension w64 ,width a)) ((a . ,value) (d . ,value))))
     `((load-offset (set d (load w64 (add w64 a (constant w64 k))))
                    ((a :register) (k :imm32) (d . ,value)))
       (store-offset (store w64 (add w64 a (constant w64 k)) b)
                     ((a :register) (k :imm32) (b . ,value))))
     (loop for width in '(w64 w32 w16 w8)
           collect `(,(intern (format nil "LOAD-~A" width) '#:eigl-metamachine)
                     (set d (load ,width a)) ((a :register) (d . ,value)))
           collect `(,(intern (format nil "STORE-~A" width) '#:eigl-metamachine)
                     (store ,width a b) ((a :register) (b . ,value))))
     `((branch-zero (:branch-zero a l) ((a . ,value) (l :label)))
       (jump (:jump l) ((l :label)))))))

;;; Placements: the registers, slots and constants that stand for the operands
;;; while a pattern is lowered.

(defparameter *hole-registers* '((a . rsi) (b . rdi) (d . r8))
  "The registers that hold the operands placed in registers.")

(defparameter *hole-temporaries* '(r9 r10 r11)
  "The registers that the lowering of a pattern takes as its temporaries, in
order; each becomes the hole :T0, :T1 or :T2.")

(defparameter *hole-displacements* '((a . 8152) (b . 8160) (d . 8168))
  "The displacements, from the frame register, of the slots that hold the
operands placed in slots.")

(defparameter *hole-constants* '((:imm8 . 37) (:imm32 . 94765989) (:imm64 . 6510615555426900570))
  "The constant that stands for an operand K of each class. Each admits its
class as the templates' constraints define it (LOWER-PLACED): :IMM8 a count of
0 to 63, :IMM32 a signed number of 32 bits, :IMM64 any of 64 bits.")

(defparameter *hole-label* "native_selector_hole"
  "The label that stands for an operand L.")

(defun %frame-register (target)
  "The name of the register that holds the frame of the VLM: the fourth storage
register of TARGET, as the storage of the VLM is assigned in order (pc,
stack, frame, function)."
  (string-downcase (string (nth 2 (convention target :storage-registers)))))

(defun %placement (target role class)
  "The operand, as text, in which the operand ROLE of class CLASS is placed."
  (ecase class
    (:register (register-operand (cdr (assoc role *hole-registers*))))
    (:slot (format nil "~D(%~A)" (cdr (assoc role *hole-displacements*)) (%frame-register target)))))

(defun %instance (form role-classes)
  "FORM with its constant and label operands replaced by those that stand for
them, given ROLE-CLASSES, an alist from each operand to its class."
  (cond ((and (consp form) (eq (first form) 'constant) (eq (third form) 'k))
         (list 'constant (second form) (cdr (assoc (cdr (assoc 'k role-classes)) *hole-constants*))))
        ((consp form) (mapcar (lambda (part) (%instance part role-classes)) form))
        (t form)))

(defun %combinations (roles)
  "Every alist from the operands of ROLES to one of their classes."
  (if (null roles)
      (list '())
      (destructuring-bind ((role . classes) . rest) roles
        (loop for class in classes
              append (mapcar (lambda (tail) (acons role class tail)) (%combinations rest))))))

(defun %lower-control (target machine form placements)
  "The lines of the control operation FORM, (:BRANCH-ZERO A L) or (:JUMP L),
from the named templates of TARGET, with the operand A at its placement."
  (let ((emitter (make-emitter target machine :scratch *hole-temporaries* :placements placements)))
    (ecase (first form)
      (:branch-zero
       (let ((register (lower-value emitter (second form))))
         (emit-named emitter :branch-zero "?VALUE" register "?LABEL" *hole-label*)
         (free-temporary emitter register)))
      (:jump (emit-named emitter :jump "?LABEL" *hole-label*)))
    (values (reverse (emitter-lines emitter))
            (remove-if (lambda (register)
                         (member register (mapcar #'cdr placements) :test #'string=))
                       (%registers-in target (emitter-lines emitter))))))

;;; Holes

(defun %hole-operand (set target operand role-classes)
  "The operand of a pattern for OPERAND, parsed from the lowering: a register
of a placed operand or a temporary becomes (:REGISTER HOLE CLASS), a slot
(:SLOT HOLE), the constant of K (:CONSTANT K), the label of L (:LABEL L), a
label of the lowering itself (:LOCAL NAME), and any other operand stays as it
is."
  (let ((register (%register set operand))
        (slots (loop for (role . class) in role-classes
                     when (eq class :slot) collect (cons (cdr (assoc role *hole-displacements*)) role))))
    (cond ((and register (member (second register) '(:r64 :r32 :r16 :r8)))
           (let* ((number (first register))
                  (role (car (find number *hole-registers*
                                   :key (lambda (entry) (%register-number set (string-downcase (string (cdr entry))))))))
                  (temporary (position number *hole-temporaries*
                                       :key (lambda (name) (%register-number set (string-downcase (string name)))))))
             (cond ((and role (eq (cdr (assoc role role-classes)) :register))
                    (list :register (intern (string role) :keyword) (second register)))
                   (temporary (list :register (intern (format nil "T~D" temporary) :keyword) (second register)))
                   (t operand))))
          ((and (consp operand) (eq (first operand) :mem))
           (destructuring-bind (base &optional (displacement 0) index scale) (rest operand)
             (let ((slot (and (string-equal base (%frame-register target)) (null index)
                              (cdr (assoc displacement slots)))))
               (cond (slot (list :slot (intern (string slot) :keyword)))
                     (index (error "A pattern may not use an index register: ~S." operand))
                     (t (list :mem (%hole-operand set target base role-classes)
                              (%hole-operand set target displacement role-classes)))))))
          ((and (consp operand) (eq (first operand) :rip))
           (error "A pattern may not address relative to RIP: ~S." operand))
          ((and (integerp operand) (assoc 'k role-classes)
                (eql operand (cdr (assoc (cdr (assoc 'k role-classes)) *hole-constants*))))
           (list :constant :k))
          ((and (consp operand) (eq (first operand) :label))
           (if (string= (second operand) *hole-label*)
               (list :label :l)
               (list :local (second operand))))
          (t operand))))

(defun %hole-instruction (set target line role-classes)
  "The instruction or local label of a pattern for LINE of the lowering."
  (let ((parsed (parse-assembly-line line)))
    (cond ((null parsed) nil)
          ((stringp parsed) (list :local-label parsed))
          (t (cons (string-downcase (first parsed))
                   (mapcar (lambda (operand) (%hole-operand set target operand role-classes))
                           (rest parsed)))))))

(defun %mentions-p (form hole)
  "True when FORM, an instruction of a pattern, names HOLE."
  (cond ((eq form hole) t)
        ((consp form) (or (%mentions-p (car form) hole) (%mentions-p (cdr form) hole)))
        (t nil)))

(defun make-pattern (set target machine operation role-classes)
  "The pattern of OPERATION, an element of MACHINE-OPERATIONS, for the classes
ROLE-CLASSES of its operands: a list (KEY INSTRUCTIONS CHANGED TEMPORARIES).
KEY is (NAME CLASS ...), where NAME is a keyword, with the classes in the order of the roles of
OPERATION; INSTRUCTIONS the instructions and local labels with holes; CHANGED
the names of the registers, other than holes, that they change; TEMPORARIES
the number of temporaries. Signals an error when the destination is written
before the last instruction, so that the destination may be the register of
an operand read."
  (destructuring-bind (name form roles) operation
    (let* ((placements (loop for (role . class) in role-classes
                             when (member class '(:register :slot))
                               collect (cons (string role) (%placement target role class))))
           (instance (%instance form role-classes))
           (lines nil) (changed nil))
      (if (keywordp (first form))
          (multiple-value-setq (lines changed) (%lower-control target machine instance placements))
          (multiple-value-setq (lines changed)
            (lower-placed target machine instance placements :scratch *hole-temporaries*)))
      (let* ((instructions (remove nil (mapcar (lambda (line) (%hole-instruction set target line role-classes))
                                               lines)))
             (temporaries (loop for index from 0 below (length *hole-temporaries*)
                                count (%mentions-p instructions (intern (format nil "T~D" index) :keyword))))
             (fixed (remove-if (lambda (register)
                                 (member (string-left-trim "%" register)
                                         (mapcar (lambda (name) (string-downcase (string name))) *hole-temporaries*)
                                         :test #'string=))
                               changed)))
        (when (and (assoc 'k role-classes) (not (%mentions-p instructions :k)))
          (error "The pattern of ~S does not use its constant as an immediate: a template's
constraint rejects the constant that stands for it." name))
        (when (and (assoc 'd role-classes)
                   (some (lambda (instruction) (%mentions-p instruction :d)) (butlast instructions)))
          (error "The pattern of ~S writes or reads its destination before its last instruction." name))
        (let ((allocatable (mapcar (lambda (register) (%register-number set (string-downcase (string register))))
                                   (convention target :allocatable))))
          (labels ((check (form)
                     (cond ((stringp form)
                            (let ((register (%register set form)))
                              (when (and register (member (second register) '(:r64 :r32 :r16 :r8))
                                         (member (first register) allocatable))
                                (error "The pattern of ~S names the allocatable register ~A." name form))))
                           ((consp form) (check (car form)) (check (cdr form))))))
            (check instructions)))
        (list (cons (intern (symbol-name name) :keyword)
                    (mapcar (lambda (role) (cdr (assoc role role-classes))) (mapcar #'first roles)))
              instructions
              (mapcar (lambda (register) (string-left-trim "%" register)) fixed)
              temporaries)))))

(defun make-patterns (set target machine)
  "The patterns of every machine operation and every combination of the
classes of its operands, in a fixed order."
  (loop for operation in (machine-operations)
        append (loop for role-classes in (%combinations (third operation))
                     collect (make-pattern set target machine operation role-classes))))

;;; Encoders

(defun %operand-kind (set operand)
  "The kind of an operand of a pattern, for choosing among encodings: a
register class, :M, :IMMEDIATE (a constant hole), an integer, or :LABEL."
  (cond ((and (consp operand) (eq (first operand) :register)) (third operand))
        ((and (consp operand) (member (first operand) '(:slot :mem))) :m)
        ((and (consp operand) (eq (first operand) :constant)) :immediate)
        ((and (consp operand) (member (first operand) '(:label :local))) :label)
        ((integerp operand) operand)
        (t (let ((register (%register set operand)))
             (if register (second register) (error "Unknown operand ~S." operand))))))

(defun %class-admits-kind-p (set class kind operand)
  "True when the operand class CLASS may admit an operand of KIND."
  (case kind
    ((:r64 :r32 :r16 :r8 :xmm)
     (if (stringp class)
         (and (stringp operand) (string-equal class operand))
         (eq class kind)))
    (:m (eq class :m))
    (:immediate (member class '(:imm8 :imm32 :imm64 :count :one)))
    (:label (member class '(:rel8 :rel32)))
    (t (%class-admits-p set class kind))))

(defun instruction-forms (set patterns)
  "The forms of the instructions of PATTERNS, each (MNEMONIC KIND ...), each
once, in order of first use, with the encodings of SET that may admit them."
  (let ((forms '()))
    (dolist (pattern patterns)
      (dolist (instruction (second pattern))
        (unless (eq (first instruction) :local-label)
          (let ((form (cons (first instruction)
                            (mapcar (lambda (operand) (%operand-kind set operand)) (rest instruction)))))
            (unless (assoc form forms :test #'equal)
              (let ((encodings (remove-if-not
                                (lambda (encoding)
                                  (and (= (length (encoding-classes encoding)) (length (rest instruction)))
                                       (every (lambda (class kind operand) (%class-admits-kind-p set class kind operand))
                                              (encoding-classes encoding) (rest form) (rest instruction))))
                                (gethash (first instruction) (instruction-set-encodings set)))))
                (unless encodings
                  (error "No encoding admits the instruction ~S." instruction))
                (push (cons form encodings) forms)))))))
    (nreverse forms)))

(defun %encoder-body (encoding)
  "The forms of Lisp that push the octets of ENCODING onto OCTETS and its
fixups onto FIXUPS, from the operands in the list OPERANDS."
  (loop for element in (encoding-image encoding)
        collect (cond ((integerp element) `(push ,element octets))
                      ((not (consp element)) (error "~S is not an element of an encoding." element))
                      (t (let ((kind (symbol-name (first element))))
                           (cond ((string-equal kind "REX")
                                  (destructuring-bind (&key (w 0) reg rm) (rest element)
                                    `(let ((rex (native-rex ,w ,(and reg `(nth ,reg operands))
                                                            ,(and rm `(nth ,rm operands)) operands)))
                                       (when rex (push rex octets)))))
                                 ((string-equal kind "MODRM")
                                  (destructuring-bind (&key reg extension rm) (rest element)
                                    `(dolist (octet (native-modrm ,(if reg `(logand (car (nth ,reg operands)) 7) extension)
                                                                  (nth ,rm operands)))
                                       (push octet octets))))
                                 ((string-equal kind "OPCODE+REGISTER")
                                  `(push (+ ,(second element) (logand (car (nth ,(third element) operands)) 7)) octets))
                                 ((string-equal kind "IMMEDIATE")
                                  `(dolist (octet (native-octets-of (nth ,(third element) operands) ,(second element)))
                                     (push octet octets)))
                                 ((string-equal kind "RELATIVE")
                                  `(progn (push (list (length octets) ,(second element) (nth ,(third element) operands))
                                                fixups)
                                          (dotimes (index ,(/ (second element) 8)) (push 0 octets))))
                                 (t (error "~S is not an element of an encoding." element))))))))

;;; Writing

(defun %write-form (form stream)
  "Writes FORM to STREAM in a syntax that every conforming implementation
reads alike and that this function writes alike on every implementation:
lists, integers, strings of the standard characters, keywords, and other
symbols by their names in lower case, read in the package of the reader."
  (cond ((null form) (write-string "nil" stream))
        ((eq form t) (write-string "t" stream))
        ((consp form)
         (write-char #\( stream)
         (loop for (element . rest) on form
               do (%write-form element stream)
                  (cond ((null rest))
                        ((consp rest) (write-char #\Space stream))
                        (t (write-string " . " stream) (%write-form rest stream) (loop-finish))))
         (write-char #\) stream))
        ((integerp form) (format stream "~D" form))
        ((stringp form)
         (write-char #\" stream)
         (loop for character across form
               do (when (member character '(#\" #\\)) (write-char #\\ stream))
                  (write-char character stream))
         (write-char #\" stream))
        ((keywordp form) (format stream ":~(~A~)" (symbol-name form)))
        ((symbolp form) (format stream "~(~A~)" (symbol-name form)))
        (t (error "Cannot write ~S." form))))

(defparameter *selector-support*
  '((defun native-fits-signed (value bits)
      "True when the integer VALUE fits in BITS bits as a signed number."
      (and (integerp value) (<= (- (expt 2 (- bits 1))) value (- (expt 2 (- bits 1)) 1))))
    (defun native-octets-of (value bits)
      "The octets of the integer VALUE in BITS bits, least significant first."
      (loop for index below (floor bits 8) collect (ldb (byte 8 (* 8 index)) value)))
    (defun native-rex (w reg rm operands)
      "The prefix REX for the operands REG and RM, registers (NUMBER . CLASS) or
an operand in memory (:MEM BASE DISPLACEMENT), with W, or NIL when none is
needed: it is needed when W is 1, a register numbered 8 or more is named, or an
operand is SPL, BPL, SIL or DIL."
      (let ((r (if reg (ldb (byte 1 3) (car reg)) 0))
            (b (cond ((null rm) 0)
                     ((eq (car rm) :mem) (ldb (byte 1 3) (second rm)))
                     (t (ldb (byte 1 3) (car rm)))))
            (byte-register (some (lambda (operand)
                                   (and (consp operand) (integerp (car operand))
                                        (eq (cdr operand) :r8) (<= 4 (car operand) 7)))
                                 operands)))
        (when (or (= w 1) (= r 1) (= b 1) byte-register)
          (logior 64 (ash w 3) (ash r 2) b))))
    (defun native-modrm (field operand)
      "The octets of ModRM, SIB and displacement for the register field FIELD and
OPERAND, a register (NUMBER . CLASS) or an operand in memory (:MEM BASE
DISPLACEMENT)."
      (if (integerp (car operand))
          (list (logior 192 (ash field 3) (logand (car operand) 7)))
          (let* ((base (logand (second operand) 7))
                 (displacement (third operand))
                 (mode (cond ((and (zerop displacement) (/= base 5)) 0)
                             ((native-fits-signed displacement 8) 1)
                             (t 2))))
            (append (list (logior (ash mode 6) (ash field 3) (if (= base 4) 4 base)))
                    (and (= base 4) (list 36))
                    (case mode
                      (1 (native-octets-of displacement 8))
                      (2 (native-octets-of displacement 32)))))))
    (defun native-admits-p (class operand)
      "True when the operand class CLASS admits the concrete OPERAND."
      (case class
        ((:r64 :r32 :r16 :r8 :xmm) (and (consp operand) (integerp (car operand)) (eq (cdr operand) class)))
        (:m (and (consp operand) (eq (car operand) :mem)))
        (:imm8 (native-fits-signed operand 8))
        (:imm32 (native-fits-signed operand 32))
        (:imm64 (and (integerp operand) (<= (- (expt 2 63)) operand (- (expt 2 64) 1))))
        (:count (and (integerp operand) (<= 0 operand 255)))
        (:one (eql operand 1))
        ((:rel8 :rel32) (and (consp operand) (eq (car operand) :label)))
        (t (and (consp operand) (integerp (car operand)) (eql (car operand) (car class))
                (eq (cdr operand) (cdr class))))))
    (defun native-pattern (key)
      "The pattern of KEY, (OPERATION CLASS ...), where OPERATION is a keyword, or
NIL."
      (gethash key *native-pattern-table*))
    (defun native-fill (pattern bindings labels)
      "The instructions of PATTERN with its holes filled: BINDINGS is an alist
from each hole, :A, :B, :D, :T0 to :T2, :K and :L, to its value: the number of
a register, the displacement of a slot from the frame register, a constant or
a label. LABELS is a function that gives a fresh label for the name of a label
of the pattern itself. Returns a list of instructions (FORM . OPERANDS) and
labels, with concrete operands."
      (let ((locals '()))
        (flet ((local (name)
                 (or (cdr (assoc name locals :test #'equal))
                     (let ((label (funcall labels name)))
                       (push (cons name label) locals)
                       label))))
          (labels ((operand (operand)
                     (cond ((and (consp operand) (eq (car operand) :register))
                            (cons (cdr (assoc (second operand) bindings)) (third operand)))
                           ((and (consp operand) (eq (car operand) :slot))
                            (list :mem *native-frame-register* (cdr (assoc (second operand) bindings))))
                           ((and (consp operand) (eq (car operand) :mem))
                            (list :mem (car (operand (second operand))) (operand (third operand))))
                           ((and (consp operand) (eq (car operand) :constant))
                            (cdr (assoc :k bindings)))
                           ((and (consp operand) (eq (car operand) :label))
                            (list :label (cdr (assoc :l bindings))))
                           ((and (consp operand) (eq (car operand) :local))
                            (list :label (local (second operand))))
                           ((stringp operand) (or (gethash operand *native-fixed-registers*)
                                                  (error "Unknown register ~S." operand)))
                           (t operand))))
            (loop for instruction in (second pattern)
                  collect (if (eq (car instruction) :local-label)
                              (local (second instruction))
                              (cons (car instruction) (mapcar #'operand (cdr instruction)))))))))
    (defun native-encode (instruction long)
      "The octets and fixups of INSTRUCTION, (MNEMONIC . OPERANDS) with concrete
operands, by the first encoding that admits its operands: the first that
reaches a label with 32 bits when LONG is true. A fixup is (POSITION BITS
LABEL)."
      (let ((candidates (gethash (car instruction) *native-encodings*)))
        (dolist (candidate candidates (error "No encoding admits ~S." instruction))
          (destructuring-bind (classes . encoder) candidate
            (when (and (= (length classes) (length (cdr instruction)))
                       (every #'native-admits-p classes (cdr instruction))
                       (or (not long) (not (member :rel8 classes))))
              (multiple-value-bind (octets fixups) (funcall encoder (cdr instruction))
                (return (values (reverse octets) (reverse fixups)))))))))
    (defun native-assemble (program)
      "Assembles PROGRAM, a list of instructions with concrete operands and of
labels, strings. A jump to a label takes a displacement of 8 bits where the
label is within reach, and of 32 bits otherwise; a label that PROGRAM does not
define is reached with 32 bits. Returns the octets, a vector; the relocations,
a list (POSITION LABEL END) for each field of 32 bits that reaches a label that
PROGRAM does not define; and a hash table from the labels to their positions."
      (let ((long (make-hash-table :test #'eq))
            (labels (make-hash-table :test #'equal))
            (layout nil))
        (dolist (item program)
          (when (stringp item) (setf (gethash item labels) 0)))
        (dolist (item program)
          (when (consp item)
            (dolist (operand (cdr item))
              (when (and (consp operand) (eq (car operand) :label)
                         (not (nth-value 1 (gethash (second operand) labels))))
                (setf (gethash item long) t)))))
        (loop
          (let ((position 0) (changed nil))
            (setf layout '())
            (dolist (item program)
              (if (stringp item)
                  (setf (gethash item labels) position)
                  (multiple-value-bind (octets fixups) (native-encode item (gethash item long))
                    (push (list item position octets fixups) layout)
                    (incf position (length octets)))))
            (setf layout (nreverse layout))
            (dolist (entry layout)
              (destructuring-bind (item start octets fixups) entry
                (dolist (fixup fixups)
                  (destructuring-bind (field bits label) fixup
                    (declare (ignore field))
                    (when (= bits 8)
                      (let ((target (gethash (second label) labels)))
                        (unless (native-fits-signed (- target (+ start (length octets))) 8)
                          (setf (gethash item long) t changed t))))))))
            (unless changed
              (let ((output (make-array position :element-type '(unsigned-byte 8)))
                    (relocations '()))
                (dolist (entry layout)
                  (destructuring-bind (item start octets fixups) entry
                    (declare (ignore item))
                    (replace output octets :start1 start)
                    (let ((end (+ start (length octets))))
                      (dolist (fixup fixups)
                        (destructuring-bind (field bits label) fixup
                          (multiple-value-bind (target found) (gethash (second label) labels)
                            (if found
                                (replace output (native-octets-of (- target end) bits) :start1 (+ start field))
                                (push (list (+ start field) (second label) end) relocations))))))))
                (return (values output (nreverse relocations) labels)))))))))
  "The functions that the file of the selector defines beside its tables.")

(defun write-native-selector (pathname target machine set)
  "Writes to PATHNAME the native selector of MACHINE on TARGET, whose
instructions are those of the instruction set SET: the patterns of the machine
operations, an encoder for each encoding that they use, and the functions that
fill patterns, encode and assemble (design-specification, native back end
draft 0, section 3.1). The file is the same, octet for octet, whichever
implementation writes it."
  (let* ((patterns (make-patterns set target machine))
         (forms (instruction-forms set patterns))
         (encodings '())
         (fixed '()))
    ;; Each encoding used, once, with its number.
    (dolist (form forms)
      (dolist (encoding (rest form))
        (unless (member encoding encodings) (setf encodings (append encodings (list encoding))))))
    ;; The registers named in patterns without holes.
    (dolist (pattern patterns)
      (dolist (instruction (second pattern))
        (labels ((note (operand)
                   (cond ((stringp operand)
                          (let ((register (%register set operand)))
                            (when register (pushnew (cons (string-downcase operand) register) fixed :test #'equal))))
                         ((consp operand) (mapc #'note (rest operand))))))
          (mapc #'note (rest instruction)))))
    (setf fixed (sort fixed #'string< :key #'car))
    (with-open-file (stream pathname :direction :output :if-exists :supersede :external-format :utf-8)
      (flet ((form (form) (%write-form form stream) (terpri stream) (terpri stream)))
        (format stream ";;;; Generated by the EigenLisp Metamachine from ~(~A~) for ~(~A~). Do not edit.~%~%"
                (description-name (machine-description machine))
                (description-name (target-description target)))
        (form `(defvar *native-frame-register*
                 ,(%register-number set (%frame-register target))
                 "The number of the register that holds the frame."))
        (form `(defvar *native-fixed-registers* (make-hash-table :test #'equal)
                 "The registers that patterns name, from their names to (NUMBER . CLASS)."))
        (form `(dolist (entry ',(mapcar (lambda (entry) (list (car entry) (second entry) (third entry))) fixed))
                 (setf (gethash (first entry) *native-fixed-registers*) (cons (second entry) (third entry)))))
        (loop for encoding in encodings
              for index from 0
              do (form `(defun ,(intern (format nil "NATIVE-ENCODE-~D" index) '#:eigl-metamachine) (operands)
                          ,(format nil "Encodes ~A with the operand classes ~(~{~A~^ ~}~)."
                                   (encoding-mnemonic encoding)
                                   (mapcar (lambda (class) (if (stringp class) class (symbol-name class)))
                                           (encoding-classes encoding)))
                          (declare (ignorable operands))
                          (let ((octets '()) (fixups '()))
                            ,@(%encoder-body encoding)
                            (values octets fixups)))))
        (form `(defvar *native-encodings* (make-hash-table :test #'equal)
                 "From each mnemonic to its encodings, (CLASSES . ENCODER), in the order of the description."))
        (dolist (mnemonic (remove-duplicates (mapcar #'encoding-mnemonic encodings) :test #'string= :from-end t))
          (form `(setf (gethash ,mnemonic *native-encodings*)
                       (list ,@(loop for encoding in encodings
                                     for index from 0
                                     when (string= (encoding-mnemonic encoding) mnemonic)
                                       collect `(cons ',(mapcar (lambda (class)
                                                                   (if (stringp class)
                                                                       (let ((register (%register set class)))
                                                                         (cons (first register) (second register)))
                                                                       class))
                                                                 (encoding-classes encoding))
                                                      (function ,(intern (format nil "NATIVE-ENCODE-~D" index)
                                                                         '#:eigl-metamachine))))))))
        (form `(defvar *native-pattern-table* (make-hash-table :test #'equal)
                 "From the key of each pattern, (OPERATION CLASS ...), to the pattern."))
        (dolist (pattern patterns)
          (form `(setf (gethash ',(first pattern) *native-pattern-table*) ',pattern)))
        (dolist (definition *selector-support*) (form definition))))
    pathname))
