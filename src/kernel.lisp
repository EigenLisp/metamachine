;;;; kernel.lisp
;;;; Generation of a kernel: an interpreter of a machine's instructions, in the
;;;; assembly language of a target.
;;;;
;;;; Copyright (c) 2026 The EigenLisp Contributors. MIT License.

(in-package #:eigl-metamachine)

(defun %find-routine (machine name)
  "Return the routine of MACHINE named NAME, or NIL."
  (find name (machine-routines machine)
        :key (lambda (routine) (symbol-name (routine-name routine)))
        :test #'string-equal))

(defun %reset-frame (emitter)
  "Clear the per-body state of EMITTER before translating another body."
  (setf (emitter-locals emitter) '()
        (emitter-arguments emitter) '()
        (emitter-instruction emitter) nil
        (emitter-exits emitter) '()
        (emitter-return-label emitter) nil))

(defun %translate-handler (emitter instruction)
  "Emit the handler of INSTRUCTION. Its locals share the frame of the entry. An
action that does not end by transferring control is followed by (next)."
  (%reset-frame emitter)
  (setf (emitter-instruction emitter) instruction)
  (emit-line emitter "")
  (emit-named emitter :label "?LABEL" (mangle "op_" (instruction-name instruction)))
  (let ((action (instruction-action instruction)))
    (lower-effect emitter action)
    (unless (or (%control-transfer-p action)
                (and (equal (%head action) "SEQ")
                     (%control-transfer-p (car (last action)))))
      (lower-effect emitter '(next)))))

(defun %translate-routine (emitter routine)
  "Emit ROUTINE as a subroutine with its own frame. Its body is translated
first, so that the prologue can reserve the slots its locals need."
  (%reset-frame emitter)
  (setf (emitter-slot-count emitter) 0
        (emitter-return-label emitter) (new-label)
        (emitter-arguments emitter)
        (loop for (name) in (routine-parameters routine)
              for index from 0
              collect (cons (symbol-name name) index)))
  (let ((outer (emitter-lines emitter)))
    (setf (emitter-lines emitter) '())
    (lower-effect emitter (routine-action routine))
    (emit-named emitter :label "?LABEL" (emitter-return-label emitter))
    (emit-named emitter :epilogue)
    (let ((body (emitter-lines emitter)))
      (setf (emitter-lines emitter) outer)
      (emit-line emitter "")
      (emit-named emitter :label "?LABEL" (mangle "routine_" (routine-name routine)))
      (emit-named emitter :prologue "?FRAME" (* 8 (emitter-slot-count emitter)))
      (setf (emitter-lines emitter) (append body (emitter-lines emitter))))))

(defun kernel-linkage (machine)
  "The entries of the linkage table of the kernel of MACHINE, in order: a list
of (:routine name) for each routine but START, (:entry name) for each entry,
(:table \"dispatch-table\") for the table of dispatch of the interpreter, then
(:data name) for each item of static data, the linkage table included, with
the names as lowercase strings. An item of data of the kind :LINKAGE holds the
address of each entry, one word each, so that code made while the kernel runs
can reach the kernel."
  (append (loop for routine in (machine-routines machine)
                unless (string-equal (routine-name routine) "START")
                  collect (list :routine (string-downcase (string (routine-name routine)))))
          (loop for entry in (machine-entries machine)
                collect (list :entry (string-downcase (string (routine-name entry)))))
          (list (list :table "dispatch-table"))
          (loop for (name) in (machine-data machine)
                collect (list :data (string-downcase (string name))))))

(defun %data-lines (machine)
  "Return the lines of assembler that define the static data of MACHINE. An item
of the kind :LINKAGE holds the linkage table (see KERNEL-LINKAGE)."
  (let ((lines '()))
    (flet ((add (control &rest arguments)
             (push (apply #'format nil control arguments) lines)))
      (add "~8T.data")
      (dolist (item (machine-data machine))
        (destructuring-bind (name kind value) item
          (when (eq kind :bytes)
            (add "~8T.balign 8")
            (add "~A:" (mangle "data_" name))
            (add "~8T.byte ~{~D~^, ~}" (map 'list #'char-code value)))))
      (dolist (item (machine-data machine))
        (destructuring-bind (name kind value) item
          (declare (ignore value))
          (when (eq kind :linkage)
            (add "~8T.balign 8")
            (add "~A:" (mangle "data_" name))
            (loop for (entry-kind entry-name) in (kernel-linkage machine)
                  do (add "~8T.quad ~A" (mangle (ecase entry-kind (:routine "routine_") (:entry "entry_") (:table "") (:data "data_")) entry-name))))))
      (add "~8T.bss")
      (dolist (item (machine-data machine))
        (destructuring-bind (name kind value) item
          (when (eq kind :reserve)
            (add "~8T.balign 16")
            (add "~A:" (mangle "data_" name))
            (add "~8T.zero ~D" value)))))
    (nreverse lines)))

(defun generate-kernel (machine target)
  "Return the source of the kernel of MACHINE on TARGET, a string in the
target's assembly language. The kernel begins with the machine's routine named
START, translated in the frame of the entry, which ends by dispatching the
first instruction. Each handler ends by dispatching the next instruction
through a table of 256 entries indexed by the first octet of the instruction."
  (let* ((*label-counter* 0)
         (emitter (make-emitter target machine))
         (start (or (%find-routine machine "START")
                    (error "The machine has no routine START.")))
         (handler-lines '())
         (entry-label (convention target :entry)))
    ;; Handlers and the start routine share the frame of the entry; translate
    ;; them first to learn its size.
    (setf (emitter-slot-count emitter) 0)
    (dolist (instruction (machine-instructions machine))
      (%translate-handler emitter instruction))
    (%reset-frame emitter)
    (emit-line emitter "")
    (emit-named emitter :label "?LABEL" "op_invalid")
    (lower-effect emitter (if (%find-routine machine "INVALID-INSTRUCTION")
                              '(call invalid-instruction)
                              '(system-call 60 (constant w64 127))))
    (dolist (entry (machine-entries machine))
      (%translate-entry emitter entry))
    (setf handler-lines (emitter-lines emitter)
          (emitter-lines emitter) '())
    ;; The native code of the instructions uses slots of the same frame.
    (%lower-native-bodies emitter machine)
    (%reset-frame emitter)
    (lower-effect emitter (routine-action start))
    (let ((start-lines (emitter-lines emitter))
          (frame (* 8 (emitter-slot-count emitter))))
      (setf (emitter-lines emitter) '())
      (dolist (routine (machine-routines machine))
        (unless (eq routine start)
          (%translate-routine emitter routine)))
      (let ((routine-lines (emitter-lines emitter)))
        (setf (emitter-lines emitter) '())
        (emit-named emitter :entry-frame "?FRAME" frame)
        (let ((entry-lines (emitter-lines emitter)))
          (with-output-to-string (stream)
            (format stream "# Generated by the EigenLisp Metamachine from ~(~A~) for ~(~A~).~%"
                    (description-name (machine-description machine))
                    (description-name (target-description target)))
            (format stream "~8T.text~%~8T.globl ~A~%~A:~%" entry-label entry-label)
            (dolist (line (reverse entry-lines)) (write-line line stream))
            (dolist (line (reverse start-lines)) (write-line line stream))
            (dolist (line (reverse handler-lines)) (write-line line stream))
            (dolist (line (reverse routine-lines)) (write-line line stream))
            (format stream "~%~8T.section .rodata~%~8T.balign 8~%dispatch_table:~%")
            (dotimes (opcode 256)
              (let ((instruction (find opcode (machine-instructions machine)
                                       :key #'instruction-opcode)))
                (format stream "~8T.quad ~A~%"
                        (if instruction
                            (mangle "op_" (instruction-name instruction))
                            "op_invalid"))))
            (dolist (line (%data-lines machine)) (write-line line stream))
            ;; Directives that end the file, such as the marking of the stack
            ;; as not executable on Linux.
            (dolist (line (%tool-convention target :assembly-trailer '()))
              (format stream "~8T~A~%" line))))))))

(defun %tool-convention (target key default)
  "Return the convention KEY of TARGET, or DEFAULT when TARGET has none."
  (let ((entry (assoc key (target-conventions target))))
    (if entry (cdr entry) default)))

(defun build-kernel (machine target directory &key (name "kernel"))
  "Generate the kernel of MACHINE on TARGET into DIRECTORY, assemble and link it
with the commands of the conventions :ASSEMBLER and :LINKER of TARGET, by
default the GNU assembler and linker of the host, and return the pathname of
the executable. The convention :EXECUTABLE-SUFFIX, by default empty, ends the
name of the executable."
  (let* ((directory (uiop:ensure-directory-pathname directory))
         (source (merge-pathnames (format nil "~A.s" name) directory))
         (object (merge-pathnames (format nil "~A.o" name) directory))
         (executable (merge-pathnames
                      (concatenate 'string name (%tool-convention target :executable-suffix ""))
                      directory)))
    (ensure-directories-exist source)
    (with-open-file (stream source :direction :output :if-exists :supersede
                                   :external-format :utf-8)
      (write-string (generate-kernel machine target) stream))
    (uiop:run-program (append (%tool-convention target :assembler '("as"))
                              (list "-o" (namestring object) (namestring source)))
                      :error-output :string)
    (uiop:run-program (append (%tool-convention target :linker '("ld"))
                              (list "-o" (namestring executable) (namestring object))
                              (%tool-convention target :libraries '()))
                      :error-output :string)
    executable))

(defun %translate-entry (emitter entry)
  "Emit ENTRY, a routine without a frame of its own: like a handler, it shares
the frame of the interpreter, and its action ends by transferring control."
  (%reset-frame emitter)
  (emit-line emitter "")
  (emit-named emitter :label "?LABEL" (mangle "entry_" (routine-name entry)))
  (lower-effect emitter (routine-action entry)))

(defun %lower-native-bodies (emitter machine)
  "Translate the action of each instruction of MACHINE for native code, in the
frame of the interpreter, and return a list of (instruction lines holes) for
each: the lines of assembler, ending with the label of their end, and the alist
of the sentinel values of their holes. The lines are not added to the output
of EMITTER."
  (let ((outer (emitter-lines emitter))
        (bodies '()))
    (dolist (instruction (machine-instructions machine))
      (%reset-frame emitter)
      (setf (emitter-instruction emitter) instruction
            (emitter-native emitter) t
            (emitter-holes emitter) '()
            (emitter-native-end emitter) (new-label)
            (emitter-lines emitter) '())
      (lower-effect emitter (or (instruction-native-action instruction)
                                (instruction-action instruction)))
      (emit-named emitter :label "?LABEL" (emitter-native-end emitter))
      (push (list instruction (reverse (emitter-lines emitter)) (emitter-holes emitter)) bodies))
    (setf (emitter-native emitter) nil
          (emitter-lines emitter) outer)
    (nreverse bodies)))

(defun %octets-position (octets value)
  "The positions in OCTETS at which the 64-bit little-endian VALUE is found."
  (loop for start from 0 to (- (length octets) 8)
        when (loop for index below 8
                   always (= (aref octets (+ start index)) (ldb (byte 8 (* 8 index)) value)))
          collect start))

(defun native-templates (machine target instruction-set)
  "The native code of each instruction of MACHINE on TARGET, encoded by
INSTRUCTION-SET, for a translation of bytecode into native code by copying and
filling holes. Return a list with one property list for each instruction:
:NAME, its name as a lowercase string; :OPCODE; :LENGTH, of its bytecode;
:OCTETS, a vector; :HOLES, a list of (hole position), where HOLE is the name of
an operand, a lowercase string, or :POSITION, the position of the instruction in
its bytecode, and POSITION that of a field of 64 bits to fill with it; :JUMPS,
a list of (position end) for each field of 32 bits to fill with the
displacement, from END, to the native code of the instruction that the operand
OFFSET of a jump reaches; and :RELOCATIONS, a list of (1 position index end)
against the linkage table (see KERNEL-LINKAGE), as INSTALL-CODE applies them.
The translation of the interpreter is repeated first, so that the slots of the
frame are those of the kernel that GENERATE-KERNEL makes."
  (let* ((*label-counter* 0)
         (emitter (make-emitter target machine))
         (linkage (loop for (kind name) in (kernel-linkage machine)
                        for index from 0
                        collect (cons (mangle (ecase kind (:routine "routine_") (:entry "entry_") (:table "") (:data "data_")) name)
                                      index))))
    (setf (emitter-slot-count emitter) 0)
    (dolist (instruction (machine-instructions machine))
      (%translate-handler emitter instruction))
    (%reset-frame emitter)
    (emit-named emitter :label "?LABEL" "op_invalid")
    (lower-effect emitter (if (%find-routine machine "INVALID-INSTRUCTION")
                              '(call invalid-instruction)
                              '(system-call 60 (constant w64 127))))
    (dolist (entry (machine-entries machine))
      (%translate-entry emitter entry))
    (setf (emitter-lines emitter) '())
    (loop for (instruction lines holes) in (%lower-native-bodies emitter machine)
          collect (let ((program (remove nil (mapcar #'parse-assembly-line lines))))
                    (multiple-value-bind (octets relocations) (assemble-native instruction-set program)
                      (let ((jumps '()) (linked '()))
                        (dolist (relocation relocations)
                          (destructuring-bind (position label end) relocation
                            (if (string= label "hole_jump")
                                (push (list position end) jumps)
                                (push (list 1 position
                                            (or (cdr (assoc label linkage :test #'string=))
                                                (error "~A, in the native code of ~A, is not in the linkage table: ~S."
                                                       label (instruction-name instruction) label))
                                            end)
                                      linked))))
                        (list :name (string-downcase (symbol-name (instruction-name instruction)))
                              :opcode (instruction-opcode instruction)
                              :length (instruction-length instruction)
                              :octets octets
                              :holes (loop for (value . hole) in holes
                                           nconc (let ((positions (%octets-position octets value)))
                                                   (when (null positions)
                                                     (error "A hole of ~A is not in its native code." (instruction-name instruction)))
                                                   (mapcar (lambda (position)
                                                             (list (if (eq hole :position) :position (string-downcase (symbol-name hole)))
                                                                   position))
                                                           positions)))
                              :jumps (nreverse jumps)
                              :relocations (nreverse linked))))))))
