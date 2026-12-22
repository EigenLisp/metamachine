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
