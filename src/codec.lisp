;;;; codec.lisp
;;;; The assembler and disassembler generated from an expanded machine.
;;;;
;;;; Copyright (c) 2026 The EigenLisp Contributors. MIT License.

(in-package #:eigl-metamachine)

(defun %signed-type-p (machine type-name)
  "True when the type named TYPE-NAME of MACHINE is signed, (int n)."
  (let ((spec (cdr (assoc (symbol-name type-name) (machine-types machine)
                          :key #'symbol-name :test #'string-equal))))
    (named-p (first spec) "INT")))

(defun %parameter-type (instruction name)
  "Return the name of the type of the operand NAME of INSTRUCTION."
  (second (find (symbol-name name) (instruction-parameters instruction)
                :key (lambda (parameter) (symbol-name (first parameter)))
                :test #'string=)))

(defun %check-range (value width signed name)
  "Signal an error unless VALUE fits in WIDTH bits, signed when SIGNED."
  (let ((low (if signed (- (expt 2 (1- width))) 0))
        (high (if signed (1- (expt 2 (1- width))) (1- (expt 2 width)))))
    (unless (and (integerp value) (<= low value high))
      (error "The value ~S of ~A does not fit in ~D ~:[unsigned~;signed~] bits."
             value name width signed))))

(defun encode-instruction (machine name operands)
  "Return the encoding of the instruction of MACHINE named NAME with the list of
OPERANDS, in the order of its syntax, as a vector of octets. Each field is
stored in whole octets, least significant octet first."
  (let ((instruction (or (find-instruction machine name)
                         (error "~A is not an instruction of the machine." name))))
    (unless (= (length operands) (length (instruction-syntax instruction)))
      (error "~A takes ~D operand~:P, not ~D." name
             (length (instruction-syntax instruction)) (length operands)))
    (let ((values (mapcar #'cons
                          (mapcar #'symbol-name (instruction-syntax instruction))
                          operands))
          (octets (make-array (instruction-length instruction)
                              :element-type '(unsigned-byte 8)))
          (position 0))
      (loop for (field width constant) in (instruction-image instruction)
            for signed = (and (null constant)
                              (%signed-type-p machine
                                              (%parameter-type instruction field)))
            for value = (or constant
                            (cdr (assoc (symbol-name field) values :test #'string=)))
            do (%check-range value width signed field)
               (loop for index below (/ width 8)
                     for unsigned = (ldb (byte width 0) value)
                     do (setf (aref octets position) (ldb (byte 8 (* 8 index)) unsigned))
                        (incf position)))
      octets)))

(defun decode-instruction (machine octets &optional (start 0))
  "Decode the instruction of MACHINE at START in the vector OCTETS. Return two
values: a list (name operand ...) in the order of its syntax, and the length of
the instruction in octets."
  (let* ((opcode (aref octets start))
         (instruction (or (find opcode (machine-instructions machine)
                                :key #'instruction-opcode)
                          (error "No instruction has the opcode #x~2,'0X." opcode)))
         (values '())
         (position start))
    (loop for (field width constant) in (instruction-image instruction)
          for octet-count = (/ width 8)
          for raw = (loop for index below octet-count
                          sum (ash (aref octets (+ position index)) (* 8 index)))
          do (incf position octet-count)
             (unless constant
               (push (cons (symbol-name field)
                           (if (and (%signed-type-p machine
                                                    (%parameter-type instruction field))
                                    (logbitp (1- width) raw))
                               (- raw (expt 2 width))
                               raw))
                     values)))
    (values (cons (instruction-name instruction)
                  (mapcar (lambda (operand)
                            (cdr (assoc (symbol-name operand) values :test #'string=)))
                          (instruction-syntax instruction)))
            (instruction-length instruction))))

(defun %data-octets (element)
  "Return the octets of the data ELEMENT (:octets . contents), where contents
are strings, whose characters are taken as octets, and integers."
  (let ((octets '()))
    (dolist (part (rest element))
      (if (stringp part)
          (loop for character across part
                do (push (char-code character) octets))
          (push part octets)))
    (coerce (nreverse octets) '(vector (unsigned-byte 8)))))

(defun %data-element-p (element)
  "True when ELEMENT of a program is data, (:octets . contents)."
  (and (consp element) (eq (first element) :octets)))

(defun assemble (machine program)
  "Assemble PROGRAM for MACHINE and return a vector of octets. PROGRAM is a list
whose elements are labels, symbols, data, (:octets . contents), or
instructions, lists (name operand ...). An operand that is a label stands for
the offset from the end of its instruction to the label."
  (let ((labels (make-hash-table :test #'equal))
        (position 0))
    (dolist (element program)
      (cond ((symbolp element)
             (setf (gethash (symbol-name element) labels) position))
            ((%data-element-p element)
             (incf position (length (%data-octets element))))
            (t
             (let ((instruction (or (find-instruction machine (first element))
                                    (error "~A is not an instruction of the machine."
                                           (first element)))))
               (incf position (instruction-length instruction))))))
    (let ((output (make-array position :element-type '(unsigned-byte 8)))
          (position 0))
      (dolist (element program)
        (when (%data-element-p element)
          (let ((octets (%data-octets element)))
            (replace output octets :start1 position)
            (incf position (length octets))))
        (unless (or (symbolp element) (%data-element-p element))
          (let* ((instruction (find-instruction machine (first element)))
                 (end (+ position (instruction-length instruction)))
                 (operands (mapcar (lambda (operand)
                                     (if (symbolp operand)
                                         (- (or (gethash (symbol-name operand) labels)
                                                (error "The label ~A is not defined."
                                                       operand))
                                            end)
                                         operand))
                                   (rest element)))
                 (octets (encode-instruction machine (first element) operands)))
            (replace output octets :start1 position)
            (setf position end))))
      output)))

(defun disassemble-bytes (machine octets)
  "Disassemble the vector OCTETS for MACHINE. Return a list of (offset name
operand ...) for each instruction."
  (loop with position = 0
        while (< position (length octets))
        collect (multiple-value-bind (decoded length)
                    (decode-instruction machine octets position)
                  (prog1 (cons position decoded)
                    (incf position length)))))
