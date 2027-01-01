# EigenLisp Metamachine

This repository contains the source code of the EigenLisp Metamachine, which generates the EigenLisp Virtual Lisp Machine for a target architecture from descriptions of the machine and of the target.

The design and specification of EigenLisp are kept in [EigenLisp/design-specification](https://github.com/EigenLisp/design-specification). The notation of descriptions is specified in [description-notation-v0.md](https://github.com/EigenLisp/design-specification/blob/main/specification/description-notation-v0.md).

## Status

The proof of concept is complete (see [Decisions](https://github.com/EigenLisp/design-specification/blob/main/plan/02-decisions.md), 2.8), and the versions since are recorded in [CHANGELOG.md](CHANGELOG.md), one for each merged pull request. From a machine description and a target description, the Metamachine generates:

1. an assembler and a disassembler of the machine's instructions;
2. a kernel that interprets the machine's instructions, in the target's assembly language, with the layers of the machine (such as an operating-system layer) and a linkage table; routines marked `:inline t` are expanded at their call sites;
3. the native code of each instruction, for the copy-and-patch backend of EigenLisp Core (`native-templates`).

From a description of the kind `:instruction-set`, it generates an encoder of native instructions (`encode-native`, `assemble-native`), tested against the GNU assembler.

## Targets

| Description | Target |
|---|---|
| [targets/x86-64-linux.description](targets/x86-64-linux.description) | x86-64 Linux, with the GNU assembler and linker |
| [targets/x86-64-windows.description](targets/x86-64-windows.description) | x86-64 Windows, with the MinGW-w64 binutils |
| [targets/x86-64.description](targets/x86-64.description) | The encodings of the x86-64 instructions that the kernels use |

## Use

```lisp
(require "asdf")
(asdf:load-system "eigl-metamachine")

(let ((machine (eigl-metamachine:expand-machine
                (eigl-metamachine:read-description "machine.description")))
      (target (eigl-metamachine:expand-target
               (eigl-metamachine:read-description "targets/x86-64-linux.description"))))
  (eigl-metamachine:build-kernel machine target "build/"))
```

`build-kernel` assembles and links the kernel with the commands of the target's conventions: the GNU assembler and linker on Linux, and the MinGW-w64 binutils for Windows. On both, the kernel maps no data executable: on Linux its stack is marked as not executable, and on Windows it is marked compatible with data execution prevention.

`lower-placed` translates one semantic expression for a compiler's back end, whose register allocator has already placed the values that the expression names. It returns the lines of assembler and the registers that they may change, so that the allocator can keep values out of them:

```lisp
(eigl-metamachine:lower-placed target machine
                               '(set w (shl w64 v n))
                               '((v . "%r14") (n . "%r15") (w . "%r9"))
                               :scratch '(rdi r8))
;; => the lines, and the registers changed, among them %rcx, which the shift uses
```

`write-native-selector` writes, once, a file of Lisp from which EigenLisp Core selects and encodes native code without the Metamachine: a pattern for each machine operation and each class of its operands, lowered by `lower-placed` with its registers, slots, constants and labels made holes, and an encoder for each encoding of the instruction set that the patterns use:

```lisp
(eigl-metamachine:write-native-selector #p"selector.lisp" target machine
                                        (eigl-metamachine:read-instruction-set #p"targets/x86-64.description"))
```

`write-lowered-actions` writes the actions of a machine's instructions lowered into those machine operations, over virtual operands, so that the back end makes the native code of a primitive from the same definition as its bytecode. An action that the lowering does not admit is recorded with the reason.

## Tests

```lisp
(asdf:test-system "eigl-metamachine")
```

The tests read and expand a small stack machine ([test/toy.description](test/toy.description)), assemble and disassemble a program for it, generate its kernel for x86-64 Linux, and run the program on the kernel. They check the lowering of the templates, the inline routines, the encoder of native instructions against the GNU assembler, and the native code of instructions, calls and the linkage table. A kernel for x86-64 Windows that calls functions of the host ([test/host.description](test/host.description)) is built when the MinGW-w64 binutils are present, and run when Wine is: the command in the environment variable `EIGL_WINE`, or `wine`.

## About

The Metamachine was written by Claude (Anthropic), under the direction of the maintainer, "the Phoeron" Colin J.E. Lupton.

## License

The contents of this repository are distributed under the MIT License. See [LICENSE](LICENSE).
