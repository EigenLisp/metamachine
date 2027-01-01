;;;; tests.lisp
;;;; Tests of the EigenLisp Metamachine.
;;;;
;;;; Copyright (c) 2026 The EigenLisp Contributors. MIT License.

(in-package #:eigl-metamachine-test)

(defun toy-machine ()
  "Return the expanded test machine."
  (expand-machine (read-description (resource "test/toy.description"))))

(defun x86-64-target ()
  "Return the expanded x86-64 Linux target."
  (expand-target (read-description (resource "targets/x86-64-linux.description"))))

(defun parse-text (text)
  "Parse the description TEXT."
  (with-input-from-string (stream text)
    (parse-description (eigl-metamachine::read-forms stream))))

(defun test-reading ()
  "Descriptions are read as data."
  (let ((description (read-description (resource "test/toy.description"))))
    (check "the name is read" (string-equal (description-name description) "TOY"))
    (check "the kind is read" (eq (description-kind description) :machine))
    (check "the word size is read" (= (description-word-size description) 64)))
  (check-error "#. is not evaluated"
               (lambda () (parse-text "(description d :kind :machine :word-size 64) #.(error \"x\")")))
  (check "a layer is read"
         (eq (description-kind (parse-text "(description l :kind :layer :word-size 64) (data d :reserve 8)"))
             :layer))
  (check-error "an unknown kind is refused"
               (lambda () (parse-text "(description d :kind :other :word-size 64)")))
  (check-error "a missing header is refused"
               (lambda () (parse-text "(type x (card 8))"))))
(register-test 'test-reading)

(defun test-expansion ()
  "Affixes expand consistently, and invalid descriptions are refused."
  (let ((machine (toy-machine)))
    (check "eight instructions" (= 8 (length (machine-instructions machine))))
    (check "the affix expands to add, sub and mul"
           (and (find-instruction machine "add") (find-instruction machine "sub")
                (find-instruction machine "mul")))
    (check "opcodes follow the position in the affix"
           (= #x12 (instruction-opcode (find-instruction machine "mul"))))
    (check "the affix is substituted in the action"
           (search "MUL" (format nil "~S" (instruction-action (find-instruction machine "mul")))))
    (check "lengths follow the image" (= 3 (instruction-length (find-instruction machine "push-constant")))))
  (check-error "duplicate opcodes are refused"
               (lambda ()
                 (expand-machine
                  (parse-text "(description d :kind :machine :word-size 64)
                               (field opcode 8)
                               (rule a () :image ((opcode 1)) :action (next))
                               (rule b () :image ((opcode 1)) :action (next))"))))
  (check-error "undefined affixes are refused"
               (lambda ()
                 (expand-machine
                  (parse-text "(description d :kind :machine :word-size 64)
                               (field opcode 8)
                               (rule (?x) () :for ((?x nothing)) :image ((opcode 1)) :action (next))"))))
  (check-error "cyclic alternatives are refused"
               (lambda ()
                 (expand-machine
                  (parse-text "(description d :kind :machine :word-size 64)
                               (field opcode 8)
                               (rule a () :image ((opcode 1)) :action (next))
                               (alternatives p (a q))
                               (alternatives q (p))")))))
(register-test 'test-expansion)

(defparameter *program*
  '((push-constant 6) (push-constant 7) (mul) (print)
    (push-constant 3)
    top
    (dup) (print)
    (push-constant 1) (sub)
    (dup) (jump-if-zero done)
    (push-constant 0) (jump-if-zero top)
    done
    (push-constant 7) (halt))
  "A program of the test machine. It prints 42, then 3, 2 and 1, and exits
with status 7.")

(defun test-codec ()
  "The generated assembler and disassembler are inverse."
  (let* ((machine (toy-machine))
         (octets (assemble machine *program*)))
    (check "push-constant encodes little-endian"
           (equalp (encode-instruction machine "push-constant" '(258))
                   #(1 2 1)))
    (check "a negative offset encodes in two's complement"
           (equalp (encode-instruction machine "jump-if-zero" '(-2)) #(#x30 #xfe #xff)))
    (check "decoding inverts encoding"
           (equal (mapcar #'string-downcase
                          (mapcar #'princ-to-string
                                  (first (multiple-value-list
                                          (decode-instruction machine #(#x30 #xfe #xff))))))
                  '("jump-if-zero" "-2")))
    (check "the program disassembles to its instructions"
           (= 15 (length (disassemble-bytes machine octets))))
    (check-error "an operand out of range is refused"
                 (lambda () (encode-instruction machine "push-constant" '(70000))))))
(register-test 'test-codec)

(defun test-lowering ()
  "Expressions lower through the target's templates."
  (let* ((target (x86-64-target))
         (machine (toy-machine))
         (lines (lower-expression target machine
                                  '(set acc (add w64 acc (constant w64 5))))))
    (check "an immediate addition uses addq $5"
           (find-if (lambda (line) (search "addq" line)) lines))
    (check "the result is stored in the storage register"
           (find-if (lambda (line) (search "%rbx" line)) lines))))
(register-test 'test-lowering)

(defun test-lower-placed ()
  "LOWER-PLACED reads and sets values in the operands where an allocator placed
them, and reports the registers that the lines may change."
  (let ((target (x86-64-target))
        (machine (toy-machine)))
    (multiple-value-bind (lines changed)
        (lower-placed target machine '(set acc (add w64 v (constant w64 5))) '((v . "%r14")))
      (check "a placed value is read from its register"
             (find-if (lambda (line) (search "%r14" line)) lines))
      (check "the placed register is not reported as changed"
             (not (member "%r14" changed :test #'string=)))
      (check "the storage of the machine is not reported as changed"
             (not (member "%rbx" changed :test #'string=)))
      (check "the temporary is reported as changed"
             (equal changed '("%rsi"))))
    (multiple-value-bind (lines changed)
        (lower-placed target machine '(set w (shl w64 v n))
                      '((v . "%r14") (n . "%r15") (w . "%r9")) :scratch '(rdi r8))
      (check "a set stores into the placed register"
             (search "%r9" (car (last lines))))
      (check "a register that a template uses by name is reported"
             (member "%rcx" changed :test #'string=))
      (check "temporaries come only from the scratch registers given"
             (notany (lambda (register) (member register changed :test #'string=))
                     '("%rsi" "%r10" "%r11")))
      (check "a set placed register is not reported as changed"
             (not (member "%r9" changed :test #'string=))))
    (let ((changed (nth-value 1 (lower-placed target machine '(set w (load w64 v))
                                              '((v . "8(%r12)") (w . "%r14"))))))
      (check "a value placed in a slot is read from it" (equal changed '("%rsi"))))
    (let ((changed (nth-value 1 (lower-placed target machine
                                              '(set acc (call-address (load w64 (address heap))))
                                              '((v . "%r14"))))))
      (check "a call changes every register but storage and placements"
             (and (member "%rax" changed :test #'string=)
                  (member "%r11" changed :test #'string=)
                  (not (member "%r14" changed :test #'string=))
                  (not (member "%r12" changed :test #'string=)))))
    (check "lower-expression is unchanged"
           (equal (lower-expression target machine '(set acc (add w64 acc (constant w64 5))))
                  (lower-placed target machine '(set acc (add w64 acc (constant w64 5))) '())))
    (check-error "storage of the machine cannot be placed"
                 (lambda () (lower-placed target machine '(set acc v) '((acc . "%r14")))))
    (check-error "a scratch register cannot hold a placement"
                 (lambda () (lower-placed target machine '(set acc v) '((v . "%rsi")))))))
(register-test 'test-lower-placed)

(defun test-inline-routines ()
  "Calls of inline routines are expanded in place where their form permits."
  (let ((target (x86-64-target))
        (machine (toy-machine)))
    (flet ((calls-p (expression routine)
             (find-if (lambda (line) (and (search "call" line)
                                          (search (format nil "routine_~A" routine) line)))
                      (lower-expression target machine expression))))
      (check "an inline routine used as a value is expanded"
             (not (calls-p '(set acc (call twice acc)) "twice")))
      (check "an inline routine used as an effect is expanded"
             (not (calls-p '(call bump (constant w64 3)) "bump")))
      (check "a parameter used twice, given an expression, keeps the call"
             (calls-p '(set acc (call twice (add w64 acc (constant w64 1)))) "twice")))))
(register-test 'test-inline-routines)

(defun %save-record-program (save restore)
  "The text of a program for x86-64 Linux that sets the allocatable registers and
R14, calls a routine that saves them by the lines SAVE, checks its record,
updates the saved RSI as a collector would, changes every register, restores
them by the lines RESTORE and returns 55 in RAX; the program then exits with
status 0 when every register, the head of the chain and RAX are as expected,
and otherwise with the number of the first check that failed."
  (with-output-to-string (stream)
    (flet ((line (control &rest arguments)
             (format stream "~8T~?~%" control arguments))
           (check (number operand value)
             (format stream "~8Tmovq $~D, %r12~%~8Tcmpq $~D, ~A~%~8Tjne fail~%"
                     number value operand)))
      (format stream "~8T.text~%~8T.globl _start~%_start:~%")
      (loop for register in '("%rsi" "%rdi" "%r8" "%r9" "%r10" "%r11" "%rbx" "%r15" "%r14")
            for value from 1
            do (line "movq $~D, ~A" value register))
      (line "call routine")
      (loop for (register value) in '(("%rsi" 100) ("%rdi" 2) ("%r8" 3) ("%r9" 4) ("%r10" 5)
                                      ("%r11" 6) ("%rbx" 7) ("%r15" 8) ("%r14" 9) ("%rax" 55))
            for number from 1
            do (check number register value))
      (line "movq $11, %r12")
      (line "cmpq $0, data_chain(%rip)")
      (line "jne fail")
      (line "xorq %r12, %r12")
      (format stream "fail:~%")
      (line "movq %r12, %rdi")
      (line "movq $60, %rax")
      (line "syscall")
      (format stream "routine:~%")
      (dolist (text save) (write-line text stream))
      ;; The head of the chain is the record; the record holds the return
      ;; address; then the collector's update of RSI.
      (line "movq $12, %r12")
      (line "cmpq %rsp, data_chain(%rip)")
      (line "jne fail")
      (line "movq $13, %r12")
      (line "movq 8(%rsp), %rcx")
      (line "cmpq %rcx, 88(%rsp)")
      (line "jne fail")
      (line "movq $100, 24(%rsp)")
      (dolist (register '("%rsi" "%rdi" "%r8" "%r9" "%r10" "%r11" "%rbx" "%r15" "%r14"))
        (line "movq $-1, ~A" register))
      (line "movq $55, %rax")
      (dolist (text restore) (write-line text stream))
      (line "ret")
      (format stream "~8T.data~%data_chain:~%~8T.quad 0~%~8T.section .note.GNU-stack,\"\",@progbits~%"))))

(defun test-save-records ()
  "The templates :SAVE-NATIVE and :RESTORE-NATIVE push and pop a save record of
the layout of the native back end, draft 0, section 5, item 2, in the order of
the convention :ALLOCATABLE, and the registers restored are those of the
record, as the collector left them."
  (dolist (target (list (x86-64-target) (x86-64-windows-target)))
    (check "the allocatable registers are those of the native back end, in order"
           (equal (mapcar #'string-downcase (mapcar #'string (eigl-metamachine::convention target :allocatable)))
                  '("rsi" "rdi" "r8" "r9" "r10" "r11" "rbx" "r15"))))
  (let* ((target (x86-64-target))
         (machine (toy-machine))
         (save (lower-expression target machine '(save-native-registers chain)))
         (restore (lower-expression target machine '(restore-native-registers chain))))
    (check "saving changes no register but RCX before the record is pushed"
           (notany (lambda (line) (search "%rax" line)) save))
    (check "restoring keeps RAX, which may hold the result"
           (notany (lambda (line) (search "%rax" line)) restore))
    (check "the registers are pushed in the reverse of the convention's order"
           (equal (subseq (mapcar (lambda (line) (string-trim '(#\Space #\Tab) line)) save) 0 8)
                  (mapcar (lambda (register) (format nil "pushq %~(~A~)" register))
                          (reverse (eigl-metamachine::convention target :allocatable)))))
    (if (not (%program-available-p "as"))
        (format t "~&;; The GNU assembler is absent: the save record is not run.~%")
        (let* ((directory (uiop:ensure-directory-pathname
                           (merge-pathnames "eigl-metamachine-test/" (uiop:temporary-directory))))
               (source (merge-pathnames "save-record.s" directory))
               (object (merge-pathnames "save-record.o" directory))
               (program (merge-pathnames "save-record" directory)))
          (ensure-directories-exist source)
          (with-open-file (stream source :direction :output :if-exists :supersede)
            (write-string (%save-record-program save restore) stream))
          (uiop:run-program (list "as" "-o" (namestring object) (namestring source)))
          (uiop:run-program (list "ld" "-o" (namestring program) (namestring object)))
          (check "registers saved, updated in the record and restored are as expected"
                 (zerop (nth-value 2 (uiop:run-program (list (namestring program))
                                                       :ignore-error-status t))))))))
(register-test 'test-save-records)

(defun %selector-random (state limit)
  "A number below LIMIT from STATE, a cons holding a state of 64 bits of
xorshift, which it advances, so that the test draws the same instances on
every implementation."
  (let ((x (car state)))
    (setf x (logand (logxor x (ash x 13)) #xFFFFFFFFFFFFFFFF))
    (setf x (logxor x (ash x -7)))
    (setf x (logand (logxor x (ash x 17)) #xFFFFFFFFFFFFFFFF))
    (setf (car state) x)
    (mod x limit)))

(defun %selector-instance (set target role-classes temporaries state)
  "Random concrete operands for ROLE-CLASSES and TEMPORARIES temporaries: the
bindings of the holes, the placements for LOWER-PLACED, the scratch registers
and the expression's constant."
  (let* ((pool (copy-list (eigl-metamachine::convention target :allocatable)))
         (bindings '()) (placements '()) (constant nil))
    (flet ((take ()
             (let ((register (nth (%selector-random state (length pool)) pool)))
               (setf pool (remove register pool))
               register)))
      (loop for (role . class) in role-classes
            do (ecase class
                 (:register
                  (let ((register (take)))
                    (push (cons (intern (string role) :keyword)
                                (eigl-metamachine::%register-number set (string-downcase (string register))))
                          bindings)
                    (push (cons (string role) (format nil "%~(~A~)" register)) placements)))
                 (:slot
                  (let ((displacement (* 8 (- (%selector-random state 4000) 2000))))
                    (push (cons (intern (string role) :keyword) displacement) bindings)
                    (push (cons (string role) (format nil "~D(%r13)" displacement)) placements)))
                 (:imm8 (setf constant (%selector-random state 64)))
                 (:imm32 (setf constant (- (%selector-random state (expt 2 32)) (expt 2 31))))
                 (:imm64 (setf constant (%selector-random state (expt 2 64))))
                 (:label nil)))
      (when constant (push (cons :k constant) bindings))
      (push (cons :l "far_label") bindings)
      (let ((scratch (loop repeat temporaries collect (take))))
        (loop for register in scratch
              for index from 0
              do (push (cons (intern (format nil "T~D" index) :keyword)
                             (eigl-metamachine::%register-number set (string-downcase (string register))))
                       bindings))
        (values bindings placements scratch constant)))))

(defun test-native-selector ()
  "The generated selector fills each pattern and assembles it, by its
generated encoders, into the octets and relocations that LOWER-PLACED and the
interpreted encoder give for the same operands, on random instances; the
file is the same when written again."
  (let* ((set (read-instruction-set (resource "targets/x86-64.description")))
         (target (x86-64-target))
         (machine (toy-machine))
         (directory (uiop:ensure-directory-pathname
                     (merge-pathnames "eigl-metamachine-test/" (uiop:temporary-directory))))
         (file (merge-pathnames "selector.lisp" directory))
         (again (merge-pathnames "selector-again.lisp" directory))
         (package (or (find-package "EIGL-SELECTOR-TEST") (make-package "EIGL-SELECTOR-TEST" :use '("COMMON-LISP"))))
         (state (list 88172645463325252))
         (failures '())
         (instances 0))
    (ensure-directories-exist file)
    (write-native-selector file target machine set)
    (write-native-selector again target machine set)
    (check "the selector is written the same way twice"
           (equalp (%octets file) (%octets again)))
    (let ((*package* package)) (load file))
    (flet ((call (name &rest arguments) (apply (find-symbol name package) arguments)))
      (dolist (operation (machine-operations))
        (dolist (role-classes (eigl-metamachine::%combinations (third operation)))
          (let* ((key (cons (intern (symbol-name (first operation)) :keyword) (mapcar (lambda (role) (cdr (assoc role role-classes)))
                                                       (mapcar #'first (third operation)))))
                 (pattern (call "NATIVE-PATTERN" key)))
            (if (null pattern)
                (push (list key :missing) failures)
                (dotimes (trial 6)
                  (multiple-value-bind (bindings placements scratch constant)
                      (%selector-instance set target role-classes (fourth pattern) state)
                    (incf instances)
                    (let* ((form (second operation))
                           (instance (subst-if (list (find-symbol "CONSTANT" :eigl-metamachine) (find-symbol "W64" :eigl-metamachine) constant)
                                               (lambda (part) (and (consp part) (symbolp (first part)) (string= (symbol-name (first part)) "CONSTANT")))
                                               form))
                           (lines (if (keywordp (first form))
                                      (let ((emitter (eigl-metamachine::make-emitter target machine :scratch scratch
                                                                                     :placements placements)))
                                        (if (eq (first form) :jump)
                                            (eigl-metamachine::emit-named emitter :jump "?LABEL" "far_label")
                                            (let ((register (eigl-metamachine::lower-value emitter 'a)))
                                              (eigl-metamachine::emit-named emitter :branch-zero "?VALUE" register
                                                                            "?LABEL" "far_label")))
                                        (reverse (eigl-metamachine::emitter-lines emitter)))
                                      (lower-placed target machine instance placements :scratch scratch)))
                           (counter 0))
                      (multiple-value-bind (expected expected-relocations)
                          (assemble-native set (remove nil (mapcar #'parse-assembly-line lines)))
                        (multiple-value-bind (octets relocations)
                            (call "NATIVE-ASSEMBLE"
                                  (call "NATIVE-FILL" pattern bindings
                                        (lambda (name) (format nil "~A_~D" name (incf counter)))))
                          (unless (and (equalp octets expected) (equal relocations expected-relocations))
                            (push (list key lines octets expected) failures)))))))))))
    (check (format nil "every pattern of ~D random instances assembles as the Metamachine does" instances)
           (null failures))
    (when failures
      (format t "~&;; first failures: ~S~%" (subseq failures 0 (min 3 (length failures))))))))
(register-test 'test-native-selector)

(defun %word (value)
  "VALUE as a word of 64 bits, unsigned."
  (ldb (byte 64 0) value))

(defun %signed-word (value)
  "The word VALUE read as a signed number."
  (if (logbitp 63 value) (- value (expt 2 64)) value))

(defun %operator (name)
  "The function of words that the operator NAME, a string, computes, for the
evaluators of actions and of their lowering, which must share it."
  (flet ((truth (boolean) (if boolean 1 0)))
    (cond ((string= name "ADD") (lambda (a b) (%word (+ a b))))
          ((string= name "SUB") (lambda (a b) (%word (- a b))))
          ((string= name "MUL") (lambda (a b) (%word (* a b))))
          ((string= name "AND") #'logand)
          ((string= name "OR") #'logior)
          ((string= name "XOR") #'logxor)
          ((string= name "SHL") (lambda (a b) (%word (ash a (mod b 64)))))
          ((string= name "SHR") (lambda (a b) (ash a (- (mod b 64)))))
          ((string= name "SAR") (lambda (a b) (%word (ash (%signed-word a) (- (mod b 64))))))
          ((string= name "EQ") (lambda (a b) (truth (= a b))))
          ((string= name "NE") (lambda (a b) (truth (/= a b))))
          ((string= name "LT-S") (lambda (a b) (truth (< (%signed-word a) (%signed-word b)))))
          ((string= name "LE-S") (lambda (a b) (truth (<= (%signed-word a) (%signed-word b)))))
          ((string= name "LT-U") (lambda (a b) (truth (< a b))))
          ((string= name "LE-U") (lambda (a b) (truth (<= a b))))
          (t (error "No operator ~A in the evaluators." name)))))

(defun %memory-word (memory address width)
  "The word of WIDTH bits at ADDRESS in MEMORY, a hash table of the stores, or
one made from ADDRESS where nothing was stored."
  (ldb (byte width 0) (or (gethash address memory) (%word (* (+ address 7) 2654435761)))))

(defun %call-result (name arguments)
  "The value that a routine NAME returns for ARGUMENTS, in the evaluators."
  (%word (reduce (lambda (a b) (+ (* a 31) b)) arguments :initial-value (sxhash (string-downcase name)))))

(defun %width (symbol)
  "The number of bits of the width SYMBOL, W8 to W64."
  (parse-integer (symbol-name symbol) :start 1))

(defun %evaluate-action (action stack immediates)
  "Evaluates the action ACTION of the description notation on STACK, a list
with its top first, with the operands of the instruction IMMEDIATES, an alist
from names to values. Returns the stack after it and the stores, a list of
(address width value)."
  (let ((stack (copy-list stack)) (memory (make-hash-table)) (stores '()) (allocated #x10000))
    (labels ((name (form) (and (consp form) (symbolp (first form)) (symbol-name (first form))))
             (value (form env)
               (let ((head (name form)))
                 (cond ((integerp form) (%word form))
                       ((symbolp form)
                        (let ((entry (or (assoc (symbol-name form) env :test #'string=)
                                         (assoc (symbol-name form) immediates :test #'string=))))
                          (if entry (cdr entry) (error "Unbound ~S." form))))
                       ((string= head "CONSTANT") (%word (third form)))
                       ((string= head "POP") (pop stack))
                       ((string= head "PEEK") (nth (third form) stack))
                       ((string= head "ADDRESS") (%word (sxhash (symbol-name (second form)))))
                       ((string= head "LOAD")
                        (%memory-word memory (value (third form) env) (%width (second form))))
                       ((member head '("SEXT" "ZEXT") :test #'string=)
                        (let ((bits (%width (third form))) (v (value (fourth form) env)))
                          (if (and (string= head "SEXT") (logbitp (1- bits) v))
                              (%word (- v (expt 2 bits)))
                              (ldb (byte bits 0) v))))
                       ((string= head "CALL")
                        (let ((arguments (mapcar (lambda (a) (value a env)) (cddr form))))
                          (if (string-equal (symbol-name (second form)) "ALLOCATE")
                              (prog1 allocated (incf allocated 16))
                              (%call-result (symbol-name (second form)) arguments))))
                       (t (funcall (%operator head) (value (third form) env) (value (fourth form) env))))))
             (effect (form env)
               (let ((head (name form)))
                 (cond ((null form) env)
                       ((and (string= head "SEQ") (= (length form) 3) (string= (name (second form)) "CALL")
                             (string-equal (symbol-name (second (second form))) "TRAP"))
                        (let ((code (value (third (second form)) env)) (object (value (fourth (second form)) env)))
                          (push (%call-result "handler" (list code object)) stack)
                          (throw 'end nil)))
                       ((string= head "SEQ") (dolist (part (rest form) env) (setf env (effect part env))))
                       ((string= head "LET")
                        (let ((inner env))
                          (dolist (binding (second form)) (push (cons (symbol-name (first binding)) (value (second binding) inner)) inner))
                          (setf inner (effect (cons (quote seq) (cddr form)) inner))
                          ;; Sets of outer locals persist.
                          (mapcar (lambda (entry) (or (assoc (car entry) inner :test #'string=) entry)) env)))
                       ((string= head "SET")
                        (let ((v (value (third form) env)))
                          (setf (cdr (assoc (symbol-name (second form)) env :test #'string=)) v)
                          env))
                       ((string= head "PUSH") (push (value (third form) env) stack) env)
                       ((string= head "STORE")
                        (let* ((address (value (third form) env)) (v (value (fourth form) env))
                               (bits (%width (second form))))
                          (setf (gethash address memory) (ldb (byte bits 0) v))
                          (push (list address bits (ldb (byte bits 0) v)) stores)
                          env))
                       ((string= head "IF")
                        (if (/= 0 (value (second form) env)) (effect (third form) env) (effect (fourth form) env)))
                       ((string= head "NEXT") (throw 'end nil))
                       ((string= head "CALL") (value form env) env)
                       (t (error "No effect ~A in the evaluator." head))))))
      (catch 'end (effect action '())))
    (values stack (reverse stores))))

(defun %evaluate-lowering (lowering stack immediates)
  "Evaluates LOWERING, as LOWER-ACTION returns it, on STACK with IMMEDIATES, as
%EVALUATE-ACTION does its action."
  (destructuring-bind (&key pops inputs outputs operations &allow-other-keys) lowering
    (let ((registers (make-hash-table :test #'equal)) (memory (make-hash-table)) (stores '())
          (allocated #x10000) (program (coerce operations 'vector)))
      (loop for input in inputs for depth from 0 do (setf (gethash input registers) (nth depth stack)))
      (labels ((read-operand (operand)
                 (ecase (first operand)
                   (:v (gethash operand registers))
                   (:constant (%word (second operand)))
                   (:immediate (%word (cdr (assoc (second operand) immediates :test #'string=))))))
               (put (operand value) (setf (gethash operand registers) (%word value)))
               (jump (label) (position (list :label label) program :test #'equal)))
        (let ((index 0))
          (loop while (< index (length program))
                do (let* ((operation (aref program index)) (kind (symbol-name (first operation))))
                     (incf index)
                     (cond ((string= kind "LABEL"))
                           ((string= kind "JUMP") (setf index (jump (second operation))))
                           ((string= kind "BRANCH-ZERO")
                            (when (zerop (read-operand (second operation))) (setf index (jump (third operation)))))
                           ((member kind '("MOVE" "CONSTANT") :test #'string=) (put (second operation) (read-operand (third operation))))
                           ((string= kind "ADDRESS") (put (second operation) (sxhash (string-upcase (third operation)))))
                           ((string= kind "ALLOCATE") (put (second operation) allocated) (incf allocated 16))
                           ((string= kind "CALL")
                            (let ((result (%call-result (third operation) (mapcar #'read-operand (cdddr operation)))))
                              (when (second operation) (put (second operation) result))))
                           ((string= kind "NATIVE-TRAP")
                            (put (second operation) (%call-result "handler" (list (read-operand (third operation)) (read-operand (fourth operation))))))
                           ((string= kind "LOAD-OFFSET")
                            (put (second operation) (%memory-word memory (%word (+ (read-operand (third operation)) (read-operand (fourth operation)))) 64)))
                           ((string= kind "STORE-OFFSET")
                            (let ((address (%word (+ (read-operand (second operation)) (read-operand (third operation)))))
                                  (v (read-operand (fourth operation))))
                              (setf (gethash address memory) v)
                              (push (list address 64 v) stores)))
                           ((and (> (length kind) 5) (string= (subseq kind 0 5) "LOAD-"))
                            (put (second operation) (%memory-word memory (read-operand (third operation)) (parse-integer kind :start 6))))
                           ((and (> (length kind) 6) (string= (subseq kind 0 6) "STORE-"))
                            (let ((bits (parse-integer kind :start 7)) (v (read-operand (third operation))))
                              (setf (gethash (read-operand (second operation)) memory) (ldb (byte bits 0) v))
                              (push (list (read-operand (second operation)) bits (ldb (byte bits 0) v)) stores)))
                           ((and (> (length kind) 5) (member (subseq kind 0 5) '("SEXT-" "ZEXT-") :test #'string=))
                            (let ((bits (parse-integer kind :start 5)) (v (read-operand (third operation))))
                              (put (second operation)
                                   (if (and (string= (subseq kind 0 4) "SEXT") (logbitp (1- bits) v))
                                       (- v (expt 2 bits))
                                       (ldb (byte bits 0) v)))))
                           ((and (> (length kind) 9) (string= (subseq kind (- (length kind) 9)) "-CONSTANT"))
                            (put (second operation) (funcall (%operator (subseq kind 0 (- (length kind) 9)))
                                                             (read-operand (third operation)) (read-operand (fourth operation)))))
                           (t (put (second operation) (funcall (%operator kind) (read-operand (third operation)) (read-operand (fourth operation)))))))))
        (values (append (reverse (mapcar #'read-operand outputs)) (nthcdr pops stack)) (reverse stores))))))

(defun test-lowered-actions ()
  "Each action of the machine of test/actions.description that the lowering
admits gives, lowered, the same stack and the same stores as the action itself
on random stacks and operands; the others are not lowered, with the reason;
and the lowering is written the same way twice."
  (let* ((machine (expand-machine (read-description (resource "test/actions.description"))))
         (lowerings (lower-actions machine))
         (state (list 1442695040888963407))
         (failures '())
         (trials 0))
    (check "the actions that use a jump, a loop or the program counter are not lowered"
           (equal (loop for lowering in lowerings
                        when (eq (second lowering) :not-lowered) collect (first lowering))
                  '(:branch :count-down :where)))
    (dolist (instruction (machine-instructions machine))
      (let ((lowering (find (intern (symbol-name (instruction-name instruction)) :keyword) lowerings :key #'first)))
        (unless (eq (second lowering) :not-lowered)
          (dotimes (trial 200)
            (let* ((stack (loop repeat 4
                                collect (let ((choice (%selector-random state 6)))
                                          (case choice
                                            (0 0) (1 (+ 3 (* 16 (%selector-random state 1000))))
                                            (2 (* 2 (%selector-random state 1000)))
                                            (3 (%word (sxhash "NIL-OBJECT")))
                                            (4 (+ 9 (%word (sxhash "NIL-OBJECT"))))
                                            (t (%selector-random state (expt 2 64)))))))
                   (immediates (mapcar (lambda (parameter) (cons (symbol-name (first parameter)) (%selector-random state 8)))
                                       (instruction-parameters instruction))))
              (incf trials)
              (multiple-value-bind (expected expected-stores) (%evaluate-action (instruction-action instruction) stack immediates)
                (multiple-value-bind (got got-stores) (%evaluate-lowering (rest lowering) stack immediates)
                  (unless (and (equal expected got) (equal expected-stores got-stores))
                    (push (list (first lowering) stack immediates expected got) failures)))))))))
    (check (format nil "~D evaluations of the lowered actions agree with the actions" trials)
           (null failures))
    (when failures (format t "~&;; first failures: ~S~%" (subseq failures 0 (min 3 (length failures))))))
  (let* ((directory (uiop:ensure-directory-pathname
                     (merge-pathnames "eigl-metamachine-test/" (uiop:temporary-directory))))
         (machine (expand-machine (read-description (resource "test/actions.description"))))
         (first (write-lowered-actions (merge-pathnames "actions-1.lisp" directory) machine))
         (second (write-lowered-actions (merge-pathnames "actions-2.lisp" directory) machine)))
    (check "the lowered actions are written the same way twice" (equalp (%octets first) (%octets second)))))
(register-test 'test-lowered-actions)

(defun %octets (pathname)
  "The octets of the file PATHNAME."
  (with-open-file (stream pathname :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence octets stream)
      octets)))

(defun %little-endian (octets start count)
  "The unsigned integer in the COUNT octets of OCTETS from START, least
significant first."
  (loop for index from 0 below count
        sum (ash (aref octets (+ start index)) (* 8 index))))

(defun %elf-stack-flags (pathname)
  "The flags of the PT_GNU_STACK program header of the 64-bit ELF executable
PATHNAME, or NIL when it has none."
  (let* ((octets (%octets pathname))
         (offset (%little-endian octets 32 8))
         (size (%little-endian octets 54 2))
         (count (%little-endian octets 56 2)))
    (loop for index from 0 below count
          for header = (+ offset (* index size))
          when (= (%little-endian octets header 4) #x6474E551)
            return (%little-endian octets (+ header 4) 4))))

(defun %pe-dll-characteristics (pathname)
  "The DllCharacteristics of the PE32+ executable PATHNAME."
  (let* ((octets (%octets pathname))
         (optional-header (+ (%little-endian octets #x3C 4) 24)))
    (%little-endian octets (+ optional-header 70) 2)))

(defun test-kernel ()
  "The generated kernel assembles, links and runs the test program."
  (let* ((machine (toy-machine))
         (target (x86-64-target))
         (directory (uiop:ensure-directory-pathname
                     (merge-pathnames "eigl-metamachine-test/" (uiop:temporary-directory))))
         (kernel (build-kernel machine target directory :name "toy"))
         (program (merge-pathnames "program.bin" directory)))
    (with-open-file (stream program :direction :output :if-exists :supersede
                                    :element-type '(unsigned-byte 8))
      (write-sequence (assemble machine *program*) stream))
    (multiple-value-bind (output error-output status)
        (uiop:run-program (list (namestring kernel))
                          :input program :output :string :error-output :string
                          :ignore-error-status t)
      (declare (ignore error-output))
      (check "the kernel prints 42, 3, 2 and 1"
             (string= output (format nil "42~%3~%2~%1~%")))
      (check "the kernel exits with status 7" (= status 7)))
    (let ((flags (%elf-stack-flags kernel)))
      (check "the kernel marks its stack as not executable"
             (and flags (zerop (logand flags 1)))))
    (check "the kernel reads its argument count from the entry stack"
           (= 13 (nth-value 2 (uiop:run-program (list (namestring kernel) "a" "b")
                                                :ignore-error-status t))))))
(register-test 'test-kernel)

(defun x86-64-windows-target ()
  "Return the expanded x86-64 Windows target."
  (expand-target (read-description (resource "targets/x86-64-windows.description"))))

(defun %program-available-p (name)
  "True when the program NAME is on the path of the host."
  (zerop (nth-value 2 (uiop:run-program (list "sh" "-c" (format nil "command -v ~A" name))
                                        :ignore-error-status t))))

(defun test-windows-kernel ()
  "A kernel for x86-64 Windows calls functions of the host. It is built when the
MinGW-w64 binutils are present, and run when Wine is: the command in the
environment variable EIGL_WINE, or wine."
  (if (not (%program-available-p "x86_64-w64-mingw32-as"))
      (format t "~&;; The MinGW-w64 binutils are absent: the Windows kernel is not built.~%")
      (let* ((machine (expand-machine (read-description (resource "test/host.description"))))
             (directory (uiop:ensure-directory-pathname
                         (merge-pathnames "eigl-metamachine-test/" (uiop:temporary-directory))))
             (kernel (build-kernel machine (x86-64-windows-target) directory :name "host"))
             (wine (or (uiop:getenv "EIGL_WINE") "wine")))
        (check "the Windows kernel is named with .exe"
               (string= "exe" (pathname-type kernel)))
        (check "the Windows kernel is compatible with data execution prevention"
               (logtest #x100 (%pe-dll-characteristics kernel)))
        (if (not (%program-available-p wine))
            (format t "~&;; Wine is absent: the Windows kernel is not run.~%")
            (multiple-value-bind (output error-output status)
                (uiop:run-program (list wine (namestring kernel))
                                  :output :string :error-output :string :ignore-error-status t)
              (declare (ignore error-output))
              (check "the Windows kernel writes hello" (string= output "hello"))
              (check "the Windows kernel passes six arguments and keeps its temporaries"
                     (= status 25)))))))
(register-test 'test-windows-kernel)

;;; The encoder of native instructions

(defun x86-64-instruction-set ()
  "Return the expanded instruction set of x86-64."
  (read-instruction-set (resource "targets/x86-64.description")))

(defun %object-text (object)
  "The octets of the section .text of the object file OBJECT, as objcopy writes
them."
  (uiop:with-temporary-file (:pathname binary)
    (uiop:run-program (list "objcopy" "-O" "binary" "--only-section=.text"
                            (namestring object) (namestring binary)))
    (with-open-file (in binary :element-type '(unsigned-byte 8))
      (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
        (read-sequence octets in)
        octets))))

(defun %gnu-text (source &optional (assembler "as"))
  "The octets of the section .text that ASSEMBLER makes of the assembly
SOURCE, a string."
  (uiop:with-temporary-file (:pathname input :type "s" :stream stream :direction :output)
    (write-string source stream)
    (close stream)
    (uiop:with-temporary-file (:pathname object :type "o")
      (uiop:run-program (list assembler "-o" (namestring object) (namestring input)) :error-output :string)
      (%object-text object))))

(defun %same-text-p (ours theirs relocations)
  "True when the octets OURS agree with THEIRS outside the fields of the
RELOCATIONS, and THEIRS only add NOPs, #x90, that align the end of the
section."
  (let ((masked (make-hash-table)))
    (dolist (relocation relocations)
      (loop for index from (first relocation) below (+ 4 (first relocation))
            do (setf (gethash index masked) t)))
    (and (<= (length ours) (length theirs))
         (loop for index from (length ours) below (length theirs)
               always (= (aref theirs index) #x90))
         (loop for index below (length ours)
               always (or (gethash index masked) (= (aref ours index) (aref theirs index)))))))

(defun %kernel-text-agrees-p (source assembler)
  "True when the encoder assembles the section .text of the kernel SOURCE, a
string, to the octets that ASSEMBLER makes of it."
  (let ((program '()))
    (with-input-from-string (stream source)
      (loop for line = (read-line stream nil)
            while line
            until (or (search ".section" line) (search ".data" line))
            do (let ((text (string-trim '(#\Space #\Tab) line)))
                 (unless (and (plusp (length text)) (char= (char text 0) #\.) (not (find #\: text)))
                   (let ((item (parse-assembly-line line)))
                     (when item (push item program)))))))
    (multiple-value-bind (octets relocations) (assemble-native (x86-64-instruction-set) (nreverse program))
      (%same-text-p octets (%gnu-text source assembler) relocations))))

(defun test-native-kernel-text ()
  "The encoder assembles the kernels of x86-64 Linux, and of x86-64 Windows
when the MinGW-w64 binutils are present, as the GNU assembler does."
  (let ((machine (expand-machine (read-description (resource "test/host.description")))))
    (check "the kernel of x86-64 Linux"
           (%kernel-text-agrees-p (generate-kernel (toy-machine) (x86-64-target)) "as"))
    (if (%program-available-p "x86_64-w64-mingw32-as")
        (check "the kernel of x86-64 Windows"
               (%kernel-text-agrees-p (generate-kernel machine (x86-64-windows-target))
                                      "x86_64-w64-mingw32-as"))
        (format t "~&;; The MinGW-w64 binutils are absent: the Windows kernel is not compared.~%"))))
(register-test 'test-native-kernel-text)

(defparameter +sample-registers+
  '((:r64 "rax" "rcx" "rdx" "rbx" "rsp" "rbp" "rsi" "rdi" "r8" "r9" "r10" "r11" "r12" "r13" "r14" "r15")
    (:r32 "eax" "ecx" "esp" "ebp" "esi" "edi" "r8d" "r12d" "r13d" "r15d")
    (:r16 "ax" "cx" "sp" "bp" "si" "r8w" "r12w" "r15w")
    (:r8 "al" "cl" "dl" "bl" "spl" "bpl" "sil" "dil" "r8b" "r12b" "r13b" "r15b")
    (:xmm "xmm0" "xmm1" "xmm4" "xmm5" "xmm7" "xmm8" "xmm12" "xmm13" "xmm15"))
  "Registers with which each class of registers is tested.")

(defun %sample-memory ()
  "Operands in memory with which the class M is tested: every base with
displacements of each size, indexed forms, and a label relative to RIP."
  (append (loop for base in (cdr (assoc :r64 +sample-registers+))
                nconc (loop for displacement in '(0 8 -8 127 128 -129 1000000)
                            collect (list :mem base displacement)))
          (loop for base in '("rax" "rsp" "rbp" "r12" "r13")
                nconc (loop for (index scale displacement) in '(("rcx" 1 0) ("r9" 2 16) ("r13" 4 -4) ("rbp" 8 1024))
                            collect (list :mem base displacement index scale)))
          (list (list :rip "external_data" 0))))

(defun %samples (class)
  "The operands with which CLASS is tested."
  (case class
    ((:r64 :r32 :r16 :r8 :xmm) (cdr (assoc class +sample-registers+)))
    (:m (%sample-memory))
    (:imm8 '(-128 -1 0 1 127))
    (:imm32 '(-2147483648 -129 128 1000 2147483647))
    (:imm64 '(0 -1 4294967296 9223372036854775807 18446744073709551615))
    (:count '(0 2 63 255))
    (:one '(1))
    ((:rel8 :rel32) '((:label "near") (:label "external_code")))
    (t (list class))))

(defun %gnu-operand (operand)
  "OPERAND written in the syntax of the GNU assembler."
  (cond ((integerp operand) (format nil "$~D" operand))
        ((stringp operand) (format nil "%~A" operand))
        ((eq (first operand) :label) (second operand))
        ((eq (first operand) :rip) (format nil "~A(%rip)" (second operand)))
        (t (destructuring-bind (base displacement &optional index scale) (rest operand)
             (format nil "~D(%~A~@[,%~A~]~@[,~D~])" displacement base index scale)))))

(defun %gnu-instruction (mnemonic operands)
  "The instruction MNEMONIC with OPERANDS in the syntax of the GNU assembler,
with * before the operand of an indirect jump or call."
  (format nil "~8T~A ~{~A~^, ~}" mnemonic
          (mapcar (lambda (operand)
                    (if (and (member mnemonic '("jmp" "call") :test #'string=)
                             (not (and (consp operand) (eq (first operand) :label))))
                        (concatenate 'string "*" (%gnu-operand operand))
                        (%gnu-operand operand)))
                  operands)))

(defun %product (lists)
  "Every list of one element from each of LISTS."
  (if (null lists)
      (list '())
      (loop for element in (first lists)
            nconc (mapcar (lambda (rest) (cons element rest)) (%product (rest lists))))))

(defun test-native-encodings ()
  "Every encoding of x86-64 agrees with the GNU assembler on operands of every
class, and a jump takes a displacement of 8 bits only when its label is
within reach."
  (let* ((set (x86-64-instruction-set))
         (program (list "near"))
         (lines (list "near:")))
    (maphash (lambda (mnemonic encodings)
               (dolist (encoding encodings)
                 (dolist (operands (%product (mapcar #'%samples (eigl-metamachine::encoding-classes encoding))))
                   (push (cons mnemonic operands) program)
                   (push (%gnu-instruction mnemonic operands) lines))))
             (eigl-metamachine::instruction-set-encodings set))
    ;; A jump over a block too long for 8 bits, and one over a short block.
    (dolist (item '(("jmp" (:label "far")) ("jz" (:label "short"))))
      (push item program)
      (push (%gnu-instruction (first item) (rest item)) lines))
    (push "short" program)
    (push "short:" lines)
    (dotimes (index 20)
      (push (list "movabsq" index "rax") program)
      (push (%gnu-instruction "movabsq" (list index "rax")) lines))
    (push "far" program)
    (push "far:" lines)
    (multiple-value-bind (octets relocations) (assemble-native set (reverse program))
      (check (format nil "~D instructions agree with the GNU assembler" (count-if #'consp program))
             (%same-text-p octets
                           (%gnu-text (format nil "~8T.text~%~{~A~%~}" (reverse lines)))
                           relocations)))
    (check "a jump within reach is short"
           (equalp (assemble-native set '(("jmp" (:label "here")) "here")) #(#xEB 0)))
    (check "a jump to an undefined label is long, with a relocation"
           (multiple-value-bind (octets relocations) (assemble-native set '(("jmp" (:label "away"))))
             (and (equalp octets #(#xE9 0 0 0 0)) (equal relocations '((1 "away" 5))))))
    (check-error "an operand no encoding admits is refused"
                 (lambda () (assemble-native set '(("movq" 1 2)))))))
(register-test 'test-native-encodings)

(defun test-native-calls-and-linkage ()
  "CALL-ADDRESS calls native code indirectly, and an item of data of the kind
:LINKAGE holds the addresses of the routines and data of the kernel."
  (let ((lines (lower-expression (x86-64-target) (toy-machine)
                                 '(set acc (call-address (load w64 (address heap)))))))
    (check "an indirect call is written with *"
           (find-if (lambda (line) (search "call *%" line)) lines)))
  (let* ((machine (expand-machine
                   (parse-text "(description d :kind :machine :word-size 64)
                                (storage pc :kind :program-counter :mode w64)
                                (field opcode 8)
                                (data cell :reserve 8)
                                (data links :linkage t)
                                (routine start () :action (seq (call helper) (system-call 60 (constant w64 0))))
                                (routine helper () :action (return (constant w64 0)))
                                (rule halt () :image ((opcode 0)) :action (system-call 60 (constant w64 0)))")))
         (source (generate-kernel machine (x86-64-target))))
    (check "the linkage table lists the routines but START, the table of dispatch, then the data"
           (equal (kernel-linkage machine)
                  '((:routine "helper") (:table "dispatch-table") (:data "cell") (:data "links"))))
    (check "the kernel holds the addresses of the linkage table"
           (and (search "data_links:" source) (search ".quad routine_helper" source)
                (search ".quad data_cell" source)))))
(register-test 'test-native-calls-and-linkage)

(defun test-native-templates ()
  "The native code of each instruction is encoded with holes for its operands,
and NEXT continues with the native code that follows."
  (let* ((templates (native-templates (toy-machine) (x86-64-target) (x86-64-instruction-set)))
         (push-constant (find "push-constant" templates :key (lambda (template) (getf template :name))
                              :test #'string=)))
    (check "every instruction has native code"
           (= (length templates) (length (machine-instructions (toy-machine)))))
    (check "an operand is a hole of 64 bits in the native code"
           (let ((hole (first (getf push-constant :holes))))
             (and (string= (first hole) "k")
                  (<= (+ (second hole) 8) (length (getf push-constant :octets))))))
    (check "the native code does not dispatch"
           (null (getf push-constant :relocations)))))
(register-test 'test-native-templates)
