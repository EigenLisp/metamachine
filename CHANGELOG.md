# Changelog

The versions of the EigenLisp Metamachine. The format follows [Keep a Changelog 1.1.0](https://keepachangelog.com/en/1.1.0/), and the versions follow [Semantic Versioning 2.0.0](https://semver.org/spec/v2.0.0.html), by the rule of the [plan](https://github.com/EigenLisp/design-specification/blob/main/plan/02-decisions.md), decision 2.4, item 7: each merged pull request that changes the Metamachine gives it a new version. The versions up to 0.8.0 were assigned on 2026-12-29 by that rule, and may differ from those that `eigl-metamachine.asd` stated at the time.

## [0.13.0] - 2027-01-01

[#16](https://github.com/EigenLisp/metamachine/pull/16)

### Added

- The lowering of the actions of a machine into machine operations, for the native back end of EigenLisp Core (design-specification, native back end draft 0, section 3.2), in `src/actions.lisp`:
  - `lower-action` lowers the action of an instruction into the machine operations of the selector over virtual operands. Its inputs are the slots of the stack it reads, by depth, and its outputs the values it pushes.
  - `lower-actions` lowers every instruction of a machine, and `write-lowered-actions` writes the result for Core, in the reproducible syntax of the selector.
  - A trap that ends a path, `(seq (call trap code object length) (dispatch))`, becomes a call of `native-trap`. It is admitted only after every operand is popped, and only in an instruction that pushes one value. The allocator becomes `:allocate`, another routine `:call`, and `(address name)` becomes `:address`.
  - An action that uses a jump, a loop, or the storage of the machine other than through `pop` and `peek` is recorded as not lowered, with the reason.
  - Of the 140 instructions of the VLM, 99 are lowered with virtual-lisp-machine 0.14.1.
- The test machine `test/actions.description` and `test-lowered-actions`, which checks each lowered action against its action by evaluating both on random stacks and operands.

## [0.12.0] - 2027-01-01

[#15](https://github.com/EigenLisp/metamachine/pull/15)

### Added

- The generator of the native selector of EigenLisp Core, `write-native-selector` (design-specification, native back end draft 0, section 3.1), in `src/selector.lisp`. It writes one file of Lisp for a target, which Core loads in its boot so that it never runs the Metamachine when it compiles:
  - **Patterns.** One pattern for each machine operation (`machine-operations`) and each combination of the classes of its operands. A pattern is the lowering of the operation by `lower-placed`, with the placed registers, slots, constants, temporaries and labels made holes, plus the registers it changes. The generator rejects a pattern that uses its destination before its last instruction, names an allocatable register, uses an index register or RIP, or does not use its constant as an immediate.
  - **Encoders.** A function of Lisp for each encoding of the instruction set that the patterns use, with the helpers they call.
  - **Use.** The functions that fill a pattern's holes (`native-fill`), encode an instruction (`native-encode`) and assemble a function (`native-assemble`).
  - The file is written in a syntax that every implementation writes and reads alike, so it is the same whichever implementation writes it.
- The register forms of `movzwq`, `movsbq` and `movswq` in the instruction-set description of x86-64, which the patterns of sign and zero extension need.
- The XMM registers in the target descriptions of x86-64, and the convention `:implicit-changes` (RAX and RDX for `cqto`, `idivq` and `divq`).

### Fixed

- `lower-placed` reported neither the registers that an instruction changes without naming them, such as RDX for `cqto` and `idivq`, nor the XMM registers that templates name, such as XMM0 and XMM1 for `fadd`. It now reports both. None of these is allocatable, so no code was affected.

## [0.11.0] - 2027-01-01

[#14](https://github.com/EigenLisp/metamachine/pull/14)

### Added

- The save records of native code (design-specification, native back end draft 0, section 5, item 2). The effects `(save-native-registers head)` and `(restore-native-registers head)`, for the kernel's entries that native code calls, where HEAD names the item of data that holds the head of the chain of save records. They are lowered by the new named templates `:save-native` and `:restore-native` of each target: the first pushes a record (the previous head, a copy of the return address, R14 and the allocatable registers) and makes it the head of the chain; the second unlinks it and restores the registers, which the collector may have updated. Both change only RCX, so the first can precede any use of the registers and the second keeps RAX.
- The convention `:allocatable` of the x86-64 targets: RSI, RDI, R8 to R11, RBX and R15, in the order of the save records.

## [0.10.0] - 2027-01-01

[#13](https://github.com/EigenLisp/metamachine/pull/13)

### Added

- The convention `:assembly-trailer` of a target: lines of assembler that end the generated kernel.

### Security

- The kernel for x86-64 Linux marks its stack as not executable, by a `.note.GNU-stack` section given as the trailer of the target. Without it, the linker wrote no `PT_GNU_STACK` header, and a Linux kernel older than 5.8 then makes every readable mapping of the process executable, the dynamic space included. The kernel for x86-64 Windows is linked with `--nxcompat`, the default of recent binutils, so that its compatibility with data execution prevention does not depend on the version of the linker. Tests check both headers of the executables.

## [0.9.0] - 2026-12-31

[#12](https://github.com/EigenLisp/metamachine/pull/12)

### Added

- The function `lower-placed`, for the native back end of EigenLisp Core (design-specification, native back end draft 0, section 3, *Changes to the Metamachine*). It translates a semantic expression whose values an allocator has placed in registers or slots, reading them from there and storing into them by `set`, and returns as a second value the registers that the lines may change: the temporaries, the registers that templates use by name, such as RCX for a shift, and, when the lines call code, every register but the storage of the machine. The keyword `:scratch` names the registers that it may use as temporaries.
- `make-emitter` takes the keywords `:scratch` and `:placements`, with defaults that keep its former behaviour.

## [0.8.0] - 2026-12-29

[#9](https://github.com/EigenLisp/metamachine/pull/9)

### Added

- Routines marked `:inline t` are expanded at their call sites: as a value when the action is `(return value)`, and as an effect when the only `return` is the last form. Other calls stay ordinary calls.

## [0.7.0] - 2026-12-29

[#8](https://github.com/EigenLisp/metamachine/pull/8)

### Changed

- Routines no longer save the temporary registers in their prologues; each call saves those live across it.
- A copy is one move when either operand is a register. Target descriptions must give the new template `:move-memory`, for a copy from memory to memory.
- An update of a storage register by a constant, as for a push, is made in place, and a storage register that a template only reads is used directly.
- Loads and stores at a constant offset use the displacement of the instruction.

## [0.6.0] - 2026-12-29

[#7](https://github.com/EigenLisp/metamachine/pull/7)

### Added

- The native code of instructions, for a copy-and-patch backend: a rule's `:native` action, entries of the kernel (`entry`), the form `native`, and `native-templates`.
- The expressions `host-stack`, `set-host-stack`, `host-return`, `jump-address`, `call-entry` and `interpret`, and, in native code, `position` and `jump-target`.

## [0.5.0] - 2026-12-29

[#6](https://github.com/EigenLisp/metamachine/pull/6)

### Added

- The expression `call-address`, and the template `:call-address` of the targets.
- The linkage table of a kernel, `(data name :linkage t)`, and the function `kernel-linkage`.

## [0.4.0] - 2026-12-29

[#5](https://github.com/EigenLisp/metamachine/pull/5)

### Added

- Descriptions of the kind `:instruction-set`, and `targets/x86-64.description`, the encodings of the x86-64 instructions that the kernels use.
- An encoder generated from them: `encode-native`, `assemble-native` and `parse-assembly-line`, tested against the GNU assembler.

## [0.3.0] - 2026-12-23

[#4](https://github.com/EigenLisp/metamachine/pull/4)

### Added

- The Windows target links bcrypt, for the entropy of the system.

## [0.2.0] - 2026-12-23

[#3](https://github.com/EigenLisp/metamachine/pull/3)

### Added

- The expressions `system-call-block` and `host-call`.
- Descriptions of the kind `:layer`, added to a machine description.
- The conventions `:assembler`, `:linker`, `:libraries` and `:executable-suffix`.
- The target x86-64 Windows, built with the MinGW-w64 binutils.

## [0.1.0] - 2026-12-22

[#2](https://github.com/EigenLisp/metamachine/pull/2)

### Added

- The Metamachine of the proof-of-concept pass: descriptions in the provisional notation, the expansion of affixes, an assembler and a disassembler, and a threaded interpreter kernel in x86-64 assembly, generated through the templates of the target.

[0.13.0]: https://github.com/EigenLisp/metamachine/pull/16
[0.12.0]: https://github.com/EigenLisp/metamachine/pull/15
[0.11.0]: https://github.com/EigenLisp/metamachine/pull/14
[0.10.0]: https://github.com/EigenLisp/metamachine/pull/13
[0.9.0]: https://github.com/EigenLisp/metamachine/pull/12
[0.8.0]: https://github.com/EigenLisp/metamachine/pull/9
[0.7.0]: https://github.com/EigenLisp/metamachine/pull/8
[0.6.0]: https://github.com/EigenLisp/metamachine/pull/7
[0.5.0]: https://github.com/EigenLisp/metamachine/pull/6
[0.4.0]: https://github.com/EigenLisp/metamachine/pull/5
[0.3.0]: https://github.com/EigenLisp/metamachine/pull/4
[0.2.0]: https://github.com/EigenLisp/metamachine/pull/3
[0.1.0]: https://github.com/EigenLisp/metamachine/pull/2
