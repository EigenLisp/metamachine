;;;; package.lisp
;;;; The package of the EigenLisp Metamachine.
;;;;
;;;; Copyright (c) 2026 The EigenLisp Contributors. MIT License.

(defpackage #:eigl-metamachine
  (:use #:common-lisp)
  (:export
   ;; Descriptions
   #:description
   #:description-name
   #:description-kind
   #:description-word-size
   #:description-forms
   #:read-description
   #:parse-description
   #:description-error
   ;; Expansion
   #:machine
   #:machine-description
   #:machine-instructions
   #:machine-routines
   #:machine-storage
   #:expand-machine
   #:instruction
   #:instruction-name
   #:instruction-opcode
   #:instruction-parameters
   #:instruction-syntax
   #:instruction-image
   #:instruction-action
   #:instruction-length
   #:find-instruction
   ;; Encoding
   #:encode-instruction
   #:decode-instruction
   #:assemble
   #:disassemble-bytes
   ;; Native code
   #:instruction-set
   #:expand-instruction-set
   #:read-instruction-set
   #:encode-native
   #:assemble-native
   #:parse-assembly-line
   ;; Generation
   #:target
   #:expand-target
   #:lower-expression
   #:lower-placed
   #:machine-operations
   #:make-patterns
   #:write-native-selector
   #:lower-action
   #:lower-actions
   #:write-lowered-actions
   #:generate-kernel
   #:kernel-linkage
   #:native-templates
   #:build-kernel)
  (:documentation "The EigenLisp Metamachine reads a description of a machine and
a description of a target architecture, expands them into finite sets of
instructions and templates, and generates from them an assembler, a
disassembler and a kernel that interprets the machine's instructions on the
target."))
