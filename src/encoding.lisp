;;;; encoding.lisp
;;;; The encoder of native instructions generated from the encodings of an
;;;; instruction set, and an assembler of native code built on it, with the
;;;; choice of short and long displacements and relocations for labels that a
;;;; program does not define.
;;;;
;;;; Copyright (c) 2026 The EigenLisp Contributors. MIT License.

(in-package #:eigl-metamachine)

;;; Instruction sets

(defclass instruction-set ()
  ((description :initarg :description :reader instruction-set-description
                :documentation "The description from which the instruction set was
expanded.")
   (registers :initarg :registers :reader instruction-set-registers
              :documentation "A hash table from the name of each register and part
of a register, a lowercase string, to a list (number class), where class is
one of R64, R32, R16, R8 and XMM, as keywords.")
   (encodings :initarg :encodings :reader instruction-set-encodings
              :documentation "A hash table from each mnemonic, a lowercase string,
to the list of its encodings, in the order of the description."))
  (:documentation "An instruction set expanded from its description: its registers
and the encodings of its instructions."))

(defclass encoding ()
  ((mnemonic :initarg :mnemonic :reader encoding-mnemonic
             :documentation "The mnemonic, a lowercase string.")
   (classes :initarg :classes :reader encoding-classes
            :documentation "The classes of the operands, keywords or lowercase
strings naming a register, in the order of the syntax.")
   (image :initarg :image :reader encoding-image
          :documentation "The elements of the encoding, after substitution."))
  (:documentation "One encoding of an instruction: a mnemonic, the classes of the
operands it admits and the elements of its image."))

(defmethod print-object ((encoding encoding) stream)
  (print-unreadable-object (encoding stream :type t)
    (format stream "~A ~{~(~A~)~^ ~}" (encoding-mnemonic encoding) (encoding-classes encoding))))

(defparameter +operand-classes+ '(:r64 :r32 :r16 :r8 :xmm :m :imm8 :imm32 :imm64 :count :one :rel8 :rel32)
  "The classes of operands that an encoding may name, besides single registers.")

(defun %class-of-name (name registers)
  "The class that the symbol NAME of a description denotes: a keyword of
+OPERAND-CLASSES+, or the lowercase name of a register of REGISTERS."
  (let ((keyword (intern (string-upcase (symbol-name name)) :keyword))
        (lower (string-downcase (symbol-name name))))
    (cond ((member keyword +operand-classes+) keyword)
          ((gethash lower registers) lower)
          (t (%fail name "~A is not a class of operands." name)))))

(defun %substitute (form bindings)
  "FORM with each variable of BINDINGS, an alist from names to values, replaced
by its value."
  (cond ((and (symbolp form) (assoc (symbol-name form) bindings :test #'string=))
         (cdr (assoc (symbol-name form) bindings :test #'string=)))
        ((consp form) (cons (%substitute (car form) bindings) (%substitute (cdr form) bindings)))
        (t form)))

(defun %for-bindings (for affixes form)
  "Each list of bindings that the clause FOR gives, from the AFFIXES, an alist
from names to their lists of values. A binding (variables affix) binds the
variables, a list, to the elements of each value of the affix in turn; a
binding (variable affix) binds the variable to each value."
  (if (null for)
      (list '())
      (destructuring-bind (variables affix-name) (first for)
        (let ((values (or (cdr (assoc (symbol-name affix-name) affixes :test #'string-equal))
                          (%fail form "The affix ~A is not defined." affix-name)))
              (rest (%for-bindings (rest for) affixes form)))
          (loop for value in values
                for own = (if (listp variables)
                              (progn (unless (and (listp value) (= (length value) (length variables)))
                                       (%fail form "A value of ~A does not match ~S." affix-name variables))
                                     (mapcar (lambda (variable element) (cons (symbol-name variable) element))
                                             variables value))
                              (list (cons (symbol-name variables) value)))
                nconc (mapcar (lambda (more) (append own more)) rest))))))

(defun expand-instruction-set (description)
  "Expand the instruction-set DESCRIPTION into an INSTRUCTION-SET."
  (unless (eq (description-kind description) :instruction-set)
    (%fail nil "~A is not an instruction-set description." (description-name description)))
  (let ((registers (make-hash-table :test #'equal))
        (encodings (make-hash-table :test #'equal))
        (affixes '())
        (order '()))
    (dolist (form (description-forms description))
      (ecase (form-kind form)
        (:register
         (destructuring-bind (name number &key r32 r16 r8 class) (rest form)
           (let ((lower (string-downcase (symbol-name name))))
             (if class
                 (setf (gethash lower registers) (list number :xmm))
                 (progn (setf (gethash lower registers) (list number :r64))
                        (when r32 (setf (gethash (string-downcase (symbol-name r32)) registers) (list number :r32)))
                        (when r16 (setf (gethash (string-downcase (symbol-name r16)) registers) (list number :r16)))
                        (when r8 (setf (gethash (string-downcase (symbol-name r8)) registers) (list number :r8))))))))
        (:affix (push (cons (symbol-name (second form)) (third form)) affixes))
        (:encoding
         (destructuring-bind (mnemonic classes &key image for) (rest form)
           (dolist (bindings (%for-bindings for affixes form))
             (let ((mnemonic (%substitute mnemonic bindings)))
               (unless (stringp mnemonic)
                 (%fail form "The mnemonic of an encoding must be a string."))
               (let ((encoding (make-instance 'encoding
                                              :mnemonic (string-downcase mnemonic)
                                              :classes (mapcar (lambda (class) (%class-of-name class registers)) classes)
                                              :image (%substitute image bindings))))
                 (push encoding order))))))))
    (dolist (encoding (nreverse order))
      (setf (gethash (encoding-mnemonic encoding) encodings)
            (append (gethash (encoding-mnemonic encoding) encodings) (list encoding))))
    (make-instance 'instruction-set :description description :registers registers :encodings encodings)))

(defun read-instruction-set (pathname)
  "Read and expand the instruction-set description in the file at PATHNAME."
  (expand-instruction-set (read-description pathname)))

;;; Operands
;;;
;;; An operand of a native instruction is a register, named by a string or a
;;; symbol; an integer, an immediate; (:mem base displacement [index scale]),
;;; an operand in memory at the sum of the register BASE, the integer
;;; DISPLACEMENT and, when given, the register INDEX multiplied by SCALE, 1, 2,
;;; 4 or 8; (:rip label [addend]), an operand in memory at the label, plus
;;; ADDEND, addressed relative to the end of the instruction; or (:label
;;; name), a label that a jump or call reaches.

(defun %register (set operand)
  "The (number class) of the register OPERAND of SET, or NIL when OPERAND does
not name a register."
  (and (or (stringp operand) (symbolp operand))
       (not (null operand))
       (gethash (string-downcase (string operand)) (instruction-set-registers set))))

(defun %label-name (label)
  "The name of LABEL, a string or a symbol, as a string."
  (if (symbolp label) (symbol-name label) label))

(defun %memory-operand-p (operand)
  "True when OPERAND is an operand in memory."
  (and (consp operand) (member (first operand) '(:mem :rip))))

(defun %fits-signed (value bits)
  "True when the integer VALUE fits in BITS bits as a signed number."
  (and (integerp value) (<= (- (expt 2 (1- bits))) value (1- (expt 2 (1- bits))))))

(defun %class-admits-p (set class operand)
  "True when the operand class CLASS admits OPERAND."
  (let ((register (%register set operand)))
    (case class
      ((:r64 :r32 :r16 :r8 :xmm) (and register (eq (second register) class)))
      (:m (%memory-operand-p operand))
      (:imm8 (%fits-signed operand 8))
      (:imm32 (%fits-signed operand 32))
      (:imm64 (and (integerp operand) (<= (- (expt 2 63)) operand (1- (expt 2 64)))))
      (:count (and (integerp operand) (<= 0 operand 255)))
      (:one (eql operand 1))
      ((:rel8 :rel32) (and (consp operand) (eq (first operand) :label)))
      (t (and register (stringp class) (string= class (string-downcase (string operand))))))))

(defun %candidates (set mnemonic operands)
  "The encodings of MNEMONIC in SET whose classes admit OPERANDS, in order."
  (let ((encodings (gethash (string-downcase mnemonic) (instruction-set-encodings set))))
    (unless encodings
      (error "~A is not an instruction of the instruction set." mnemonic))
    (remove-if-not (lambda (encoding)
                     (and (= (length (encoding-classes encoding)) (length operands))
                          (every (lambda (class operand) (%class-admits-p set class operand))
                                 (encoding-classes encoding) operands)))
                   encodings)))

;;; Encoding

(defun %octets-of (value bits)
  "The octets of the integer VALUE in BITS bits, least significant first."
  (loop for index below (/ bits 8) collect (ldb (byte 8 (* 8 index)) value)))

(defun %register-number (set operand)
  "The number of the register OPERAND."
  (first (or (%register set operand) (error "~S is not a register." operand))))

(defun %rex-octet (set operands element)
  "The prefix REX that ELEMENT, (rex [:w w] [:reg i] [:rm j]), gives for
OPERANDS, or NIL when none is needed. A prefix is needed when W is 1, when a
register numbered 8 or more is named, or when an operand is SPL, BPL, SIL or
DIL."
  (destructuring-bind (&key (w 0) reg rm) (rest element)
    (let ((r 0) (x 0) (b 0))
      (when reg
        (setf r (ldb (byte 1 3) (%register-number set (nth reg operands)))))
      (when rm
        (let ((operand (nth rm operands)))
          (cond ((and (consp operand) (eq (first operand) :mem))
                 (destructuring-bind (base &optional displacement index scale) (rest operand)
                   (declare (ignore displacement scale))
                   (when base (setf b (ldb (byte 1 3) (%register-number set base))))
                   (when index (setf x (ldb (byte 1 3) (%register-number set index))))))
                ((%register set operand)
                 (setf b (ldb (byte 1 3) (%register-number set operand)))))))
      (let ((byte-register (some (lambda (operand)
                                   (let ((register (%register set operand)))
                                     (and register (eq (second register) :r8) (<= 4 (first register) 7))))
                                 operands)))
        (when (or (= w 1) (= r 1) (= x 1) (= b 1) byte-register)
          (logior #x40 (ash w 3) (ash r 2) (ash x 1) b))))))

(defun %modrm-octets (set operands element)
  "The octets of ModRM, SIB and displacement that ELEMENT, (modrm :reg i :rm j)
or (modrm :extension n :rm j), gives for OPERANDS, and the fixup of a
displacement relative to the end of the instruction, (position label addend),
with the position of the field within these octets, or NIL."
  (destructuring-bind (&key reg extension rm) (rest element)
    (let ((field (cond (reg (ldb (byte 3 0) (%register-number set (nth reg operands))))
                       (extension extension)
                       (t (error "~S names neither :REG nor :EXTENSION." element))))
          (operand (nth (or rm (error "~S names no :RM." element)) operands)))
      (cond ((%register set operand)
             (values (list (logior #xC0 (ash field 3) (ldb (byte 3 0) (%register-number set operand)))) nil))
            ((eq (first operand) :rip)
             (destructuring-bind (label &optional (addend 0)) (rest operand)
               (values (list (logior #x05 (ash field 3)) 0 0 0 0) (list 1 label addend))))
            (t
             (destructuring-bind (base &optional (displacement 0) index (scale 1)) (rest operand)
               (unless base (error "An operand in memory needs a base register: ~S." operand))
               (let* ((base-low (ldb (byte 3 0) (%register-number set base)))
                      (mode (cond ((and (zerop displacement) (/= base-low 5)) 0)
                                  ((%fits-signed displacement 8) 1)
                                  (t 2)))
                      (sib (cond (index
                                  (let ((index-number (%register-number set index)))
                                    (when (= index-number 4) (error "RSP cannot be an index: ~S." operand))
                                    (logior (ash (ecase scale (1 0) (2 1) (4 2) (8 3)) 6)
                                            (ash (ldb (byte 3 0) index-number) 3) base-low)))
                                 ((= base-low 4) #x24)))
                      (rm-field (if sib 4 base-low)))
                 (values (append (list (logior (ash mode 6) (ash field 3) rm-field))
                                 (and sib (list sib))
                                 (case mode
                                   (1 (%octets-of displacement 8))
                                   (2 (%octets-of displacement 32))))
                         nil))))))))

(defun %element-octet (element)
  "The octet that ELEMENT stands for when it is a constant, or NIL."
  (and (integerp element) element))

(defun encode-native (set encoding operands)
  "Encode the instruction of ENCODING with OPERANDS. Return the octets, a
vector, with zeros in the fields of displacements to labels, and a list of the
fixups of those fields, each (position bits label addend): the position of the
field in the octets, its width, and the label and addend that it reaches,
relative to the end of the instruction."
  (let ((octets '()) (fixups '()))
    (flet ((add (list) (dolist (octet list) (push octet octets))))
      (dolist (element (encoding-image encoding))
        (cond ((%element-octet element) (add (list element)))
              ((not (consp element)) (error "~S is not an element of an encoding." element))
              (t (let ((kind (symbol-name (first element))))
                   (cond ((string-equal kind "REX")
                          (let ((rex (%rex-octet set operands element)))
                            (when rex (add (list rex)))))
                         ((string-equal kind "MODRM")
                          (multiple-value-bind (list fixup) (%modrm-octets set operands element)
                            (when fixup
                              (destructuring-bind (position label addend) fixup
                                (push (list (+ (length octets) position) 32 label addend) fixups)))
                            (add list)))
                         ((string-equal kind "OPCODE+REGISTER")
                          (destructuring-bind (octet index) (rest element)
                            (add (list (+ octet (ldb (byte 3 0) (%register-number set (nth index operands))))))))
                         ((string-equal kind "IMMEDIATE")
                          (destructuring-bind (bits index) (rest element)
                            (add (%octets-of (nth index operands) bits))))
                         ((string-equal kind "RELATIVE")
                          (destructuring-bind (bits index) (rest element)
                            (push (list (length octets) bits (second (nth index operands)) 0) fixups)
                            (add (make-list (/ bits 8) :initial-element 0))))
                         (t (error "~S is not an element of an encoding." element))))))))
    (values (coerce (nreverse octets) '(vector (unsigned-byte 8))) (nreverse fixups))))

;;; Assembly

(defun %short-capable-p (candidates)
  "True when the first of CANDIDATES reaches a label with a displacement of 8
bits, and a later one with 32 bits."
  (and (member :rel8 (encoding-classes (first candidates)))
       (some (lambda (encoding) (member :rel32 (encoding-classes encoding))) (rest candidates))))

(defun %choose (candidates long)
  "The encoding chosen from CANDIDATES: the first, or, when LONG, the first that
reaches a label with 32 bits."
  (if long
      (find-if (lambda (encoding) (member :rel32 (encoding-classes encoding))) candidates)
      (first candidates)))

(defun assemble-native (set program)
  "Assemble PROGRAM for the instruction set SET. PROGRAM is a list whose
elements are labels, strings or symbols, and instructions, lists (mnemonic
operand ...). A jump to a label takes a displacement of 8 bits where the label
is within reach and one of 32 bits otherwise; displacements to labels that
PROGRAM does not define are of 32 bits. Return three values: the octets, a
vector; the relocations, a list of (position label end) for each field of 32
bits that reaches a label that PROGRAM does not define, where END is the
position of the end of its instruction and the field is to hold the address
of the label, plus the addend given in the operand, less that of END; and a
hash table from the names of the labels defined to their positions."
  (let* ((items (mapcar (lambda (element)
                          (if (consp element)
                              (let ((candidates (%candidates set (first element) (rest element))))
                                (unless candidates
                                  (error "No encoding of ~A admits the operands ~S." (first element) (rest element)))
                                (list :instruction element candidates nil))
                              (list :label (%label-name element))))
                        program))
         (labels (make-hash-table :test #'equal))
         (encoded nil))
    ;; Undefined labels are reached with 32 bits from the start.
    (dolist (item items)
      (when (eq (first item) :label) (setf (gethash (second item) labels) 0)))
    (dolist (item items)
      (when (and (eq (first item) :instruction) (%short-capable-p (third item)))
        (let ((label (find-if (lambda (operand) (and (consp operand) (eq (first operand) :label))) (rest (second item)))))
          (unless (nth-value 1 (gethash (%label-name (second label)) labels))
            (setf (fourth item) t)))))
    ;; Lengthen the jumps that do not reach until none changes.
    (loop
      (let ((position 0) (layout '()))
        (dolist (item items)
          (if (eq (first item) :label)
              (setf (gethash (second item) labels) position)
              (multiple-value-bind (octets fixups)
                  (encode-native set (%choose (third item) (fourth item)) (rest (second item)))
                (push (list item position octets fixups) layout)
                (incf position (length octets)))))
        (setf layout (nreverse layout))
        (let ((changed nil))
          (dolist (entry layout)
            (destructuring-bind (item start octets fixups) entry
              (dolist (fixup fixups)
                (destructuring-bind (field bits label addend) fixup
                  (declare (ignore field))
                  (when (= bits 8)
                    (let ((target (gethash (%label-name label) labels)))
                      (unless (%fits-signed (- (+ target addend) (+ start (length octets))) 8)
                        (setf (fourth item) t changed t))))))))
          (unless changed
            (setf encoded (cons position layout))
            (return)))))
    (destructuring-bind (length . layout) encoded
      (let ((output (make-array length :element-type '(unsigned-byte 8)))
            (relocations '()))
        (dolist (entry layout)
          (destructuring-bind (item start octets fixups) entry
            (declare (ignore item))
            (replace output octets :start1 start)
            (let ((end (+ start (length octets))))
              (dolist (fixup fixups)
                (destructuring-bind (field bits label addend) fixup
                  (multiple-value-bind (target found) (gethash (%label-name label) labels)
                    (if found
                        (let ((value (- (+ target addend) end)))
                          (unless (%fits-signed value bits)
                            (error "The displacement to ~A does not fit in ~D bits." label bits))
                          (replace output (%octets-of value bits) :start1 (+ start field)))
                        (push (list (+ start field) (%label-name label) end) relocations))))))))
        (values output (nreverse relocations) labels)))))

;;; The syntax of the GNU assembler

(defun %trim (text)
  "TEXT without leading and trailing whitespace."
  (string-trim '(#\Space #\Tab) text))

(defun %split-operands (text)
  "The operands of TEXT, separated by commas outside parentheses."
  (let ((parts '()) (depth 0) (start 0))
    (dotimes (index (length text))
      (case (char text index)
        (#\( (incf depth))
        (#\) (decf depth))
        (#\, (when (zerop depth)
               (push (%trim (subseq text start index)) parts)
               (setf start (1+ index))))))
    (when (plusp (length (%trim text)))
      (push (%trim (subseq text start)) parts))
    (nreverse parts)))

(defun %parse-integer-text (text)
  "The integer written as TEXT, in decimal or with the prefix 0x."
  (let ((negative (and (plusp (length text)) (char= (char text 0) #\-))))
    (let* ((digits (if negative (subseq text 1) text))
           (value (if (and (> (length digits) 2) (string-equal (subseq digits 0 2) "0x"))
                      (parse-integer digits :start 2 :radix 16)
                      (parse-integer digits))))
      (if negative (- value) value))))

(defun %parse-operand (text)
  "The operand written as TEXT in the syntax of the GNU assembler."
  (let ((text (%trim (if (and (plusp (length text)) (char= (char text 0) #\*)) (subseq text 1) text))))
    (cond ((char= (char text 0) #\%) (subseq text 1))
          ((char= (char text 0) #\$) (%parse-integer-text (subseq text 1)))
          ((find #\( text)
           (let* ((open (position #\( text))
                  (prefix (subseq text 0 open))
                  (inside (%split-operands (subseq text (1+ open) (position #\) text))))
                  (registers (mapcar (lambda (part) (if (plusp (length part)) (subseq part 1) nil)) inside)))
             (if (string-equal (first registers) "rip")
                 (list :rip prefix 0)
                 (list* :mem (first registers)
                        (if (plusp (length prefix)) (%parse-integer-text prefix) 0)
                        (when (second registers)
                          (list (second registers) (if (third inside) (parse-integer (third inside)) 1)))))))
          (t (list :label text)))))

(defun parse-assembly-line (line)
  "Parse LINE of a program in the syntax of the GNU assembler, as the
Metamachine writes it: a label, NAME:, an instruction, MNEMONIC OPERAND, ...,
in which a label to jump to or call is written alone, or a blank line or a
comment. Return a string for a label, a list (mnemonic operand ...) for an
instruction, and NIL otherwise. The operands of an instruction are in the
order of the syntax."
  (let* ((comment (position #\# line))
         (text (%trim (if comment (subseq line 0 comment) line))))
    (cond ((zerop (length text)) nil)
          ((char= (char text (1- (length text))) #\:) (subseq text 0 (1- (length text))))
          (t (let ((space (position-if (lambda (c) (member c '(#\Space #\Tab))) text)))
               (if space
                   (cons (subseq text 0 space) (mapcar #'%parse-operand (%split-operands (subseq text space))))
                   (list text)))))))
