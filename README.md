# EigenLisp Metamachine

This repository contains the source code of the EigenLisp Metamachine, which generates the EigenLisp Virtual Lisp Machine for a target architecture from descriptions of the machine and of the target.

The design and specification of EigenLisp are kept in [EigenLisp/design-specification](https://github.com/EigenLisp/design-specification). The notation of descriptions is specified in [description-notation-v0.md](https://github.com/EigenLisp/design-specification/blob/main/specification/description-notation-v0.md).

## Status

Version 0.1.0 is the proof of concept (see [Decisions](https://github.com/EigenLisp/design-specification/blob/main/plan/02-decisions.md), 2.8). From a machine description and a target description it generates:

1. an assembler and a disassembler of the machine's instructions;
2. a kernel that interprets the machine's instructions, in the target's assembly language.

The target provided is x86-64 Linux, in GNU assembler syntax ([targets/x86-64-linux.description](targets/x86-64-linux.description)).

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

`build-kernel` requires the GNU assembler and linker.

## Tests

```lisp
(asdf:test-system "eigl-metamachine")
```

The tests expand a small stack machine ([test/toy.description](test/toy.description)), assemble a program for it, generate its kernel for x86-64 Linux, and run the program on the kernel.

## About

The Metamachine was written by Claude (Anthropic), under the direction of the maintainer, "the Phoeron" Colin J.E. Lupton.

## License

The contents of this repository are distributed under the MIT License. See [LICENSE](LICENSE).
