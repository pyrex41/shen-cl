# Change Log

This log starts from the code copied over from legacy projects [Shen-Language/shen-clisp](https://github.com/Shen-Language/shen-clisp) and [Shen-Language/shen-sbcl](https://github.com/Shen-Language/shen-sbcl).

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](http://keepachangelog.com/).

## [Unreleased]

## [3.4.0] - 2026-11-30

### Changed

- Kernel: community ShenOSKernel 43.7 (Shen-Language/shen-sources release
  `shen-43.7`, commit `7b1d1305a4acab575cffda344c6048b14b0e37c7`) is now the
  default. 43.4 remains supported: select it with `SHEN_KERNEL=43.4`. Each
  kernel is extracted into `kernel/<version>/`, and `make fetch` verifies its
  archive's SHA-256.
- An existing checkout must run `make fetch` and `make precompile` again: the
  build targets refuse `compiled/` output that was not precompiled for the
  selected kernel.
- With 43.7: namespaces gain `export`, `import` and `shadow`; long
  `let`, `do`, `@p`, `@v`, `append`, `and`, `or`, `+` and `*` forms expand in
  one pass; list patterns compile inside custom patterns; the standard library
  adds `read-data` and `eval-data`.
- With 43.7, every standard library export is a system function, including `to`,
  `stop`, `done`, `array`, `errout`, `nthhd` and `=r`, so unqualified programs
  can no longer define these names.
- The Nix shell on Apple Silicon builds SBCL with the generational GC. The
  mark-region GC that nixpkgs selects there can crash while saving the image.

## [3.3.0] - 2026-11-09

### Known issues

- No Windows archive in this release. The 64MB control stack default does not
  take effect on Windows, so deep non-tail recursion that fits on the other
  platforms exhausts the stack there, and `make test-cli` fails.

### Changed

- Kernel: community ShenOSKernel 43.4 (Shen-Language/shen-sources release
  `shen-43.4`, commit `f34b307b490880eedcfe1f5e5d3cc24ca3d2602e`). The kernel
  and stlib are regenerated together. `make fetch` downloads
  `ShenOSKernel-43.4.tar.gz` and verifies SHA-256
  `15e7972e6bf0cd65d37c2eba85750b8839d2dbadda41027eae0c88e5017a2756`.
  `(version)` is now `"43.4"`.
- The REPL now ends the session at stdin EOF through its own read (the first
  byte of a line), as Shen/JIT does, instead of exiting from inside
  `read-byte` and `read-unit-string`. A program evaluated at the REPL that
  reads `(stinput)` now sees what any program sees: `read-byte` returns -1,
  and `read` and `lineread` raise "empty stream" (which `trap-error` can
  catch). Previously each of these ended the REPL.

### Fixed

- Raise a catchable error when an explicit `cond` has no matching clause.
  Reported by @pyrex41.
- Restrict quoted-data identity comparisons to symbols and the empty list;
  retain structural equality for other quoted values.
  Reported by @pyrex41.

## [3.2.1] - 2026-11-05

### Known issues

- No Windows archive in this release. The 64MB control stack default does not
  take effect on Windows, so deep non-tail recursion that fits on the other
  platforms exhausts the stack there, and `make test-cli` fails.

### Changed

- Kernel: community ShenOSKernel 43.2 (Shen-Language/shen-sources release
  `shen-43.2`, commit `e6947f507ebc`). `shen.by-hypothesis` and
  `shen.search-user-datatypes` now guard an empty list via the new helpers
  `shen.by-hypothesis-h` and `shen.search-user-datatypes-h`. `make fetch`
  downloads `ShenOSKernel-43.2.tar.gz` from the upstream release and verifies
  SHA-256 `23c71508f0de24785e1f127ea4fab440081904d81c463090bc642ee840417f32`.
  `(version)` is now `"43.2"`. This is the kernel Yggdrasil v0.1.0 requires
  of a stage-1 host.

### Fixed

- SBCL: build with a 64MB control stack and a 4GB heap instead of SBCL's
  2MB and 1GB defaults, so deep non-tail recursion, deep typechecks and
  large list literals no longer abort with an uncatchable
  `Control stack exhausted`. The binary accepts `--control-stack-size` and
  `--dynamic-space-size` to override both (#25).
- SBCL: a toplevel form or function too large for SBCL's arm64 assembler
  (over about 1MiB of machine code; `The value -262145 is not of type
  (SIGNED-BYTE 19)`) now runs in SBCL's interpreter instead of aborting.
  `eval-kl` compiles a form before running any of it, so the fallback never
  repeats side effects or hides runtime errors (#26).
- SBCL: `eval-kl` no longer prints SBCL compiler notes (such as "deleting
  unreachable code" on constant-foldable forms) to stderr after a successful
  compile.

## [3.2.0] - 2026-10-16

### Changed

- Upgrade to the community ShenOSKernel 43.1 kernel and its standard library
  and extensions, preserving the unmodified kernel archive and hash checks.
- Expose `char-stream?`, `read-unit-string`, and `write-string` under their
  public S43.1 names. Reuse native character stream detection and Unicode I/O,
  retaining the reader's EOF and final-input handling.
- Bootstrap CI and release builds from the published Shen/CL release, with
  matching instructions for local builds.

## [3.1.0]

### Changed

- Upgrade to the unmodified community ShenOSKernel 42.2 release, including
  its standard library, namespaces, programmable patterns, and type annotations.
  Kernel downloads verify the pinned SHA-256; a local archive supports offline
  builds. Integrate pyrex41/shen-cl through `d59bf13`.
- Share the standard library and initialization sequence across SBCL, CLISP,
  and ECL. Keep global function bindings and interactive redefinition.
- Improve SBCL code generation for predicates, literal equality, checked
  arithmetic, Boolean expressions, and global assignments. Retain general
  numeric behavior, overflow handling, and runtime checks.
- Reduce overhead and allocation in equality, dictionary lookup, tuple and
  Prolog-variable construction, string primitives, symbol classification,
  stream dispatch, and reader operations. Dictionary keys use Shen structural
  equality, including case-sensitive strings and equal numeric representations;
  the public kernel `hash` function is unchanged.
- Cache repeated pattern accessors in ordinary compilation and generated
  kernel Lisp, invalidating cached values across mutation, unknown calls,
  lexical scopes, and control-flow joins. Share pattern fallbacks instead of
  duplicating generated code. The default factorisation policy is unchanged.

### Fixed

- Preserve guard evaluation order, exception behavior, and tail positions
  when factorising patterns. Large patterns compile without exponential
  duplication or repeated accessor chains.
- Keep literal numeric comparisons followed by Prolog-variable tests correct
  on SBCL 2.2.9, avoiding its incorrect propagation of `eql` type constraints.
- Update native macro expansion to the 42.2 source-form handler protocol;
  derive the port compiler's callable metadata from its definitions.
- Preserve `(fn input+)`, recognize the Shen variable `T` in `atom?`, correctly
  name the native `shen.pvar?` override, and accept integral floats in
  `integer?` without narrowing bignums.
- Initialize raw vectors with the fail sentinel and preserve checked string
  and vector errors. Keep Shen vector bounds errors and native SBCL
  unbound-variable conditions efficient and catchable.
- Parse final input without a trailing newline and exit cleanly at stdin EOF.
  Preserve quiet-mode file writes and quote the fail symbol correctly during
  bootstrapping.
- Restore CLISP builds under C/POSIX locales, suppress ECL compiler output at
  startup, and preserve host overrides when compiling on ECL.
- Include documentation and optional extensions in source archives, and omit
  macOS archive metadata. Release automation validates the port version and
  publishes the precompiled source archive alongside platform binaries,
  including a tested Windows x64 ZIP distribution.

### Added

- Explicitly loaded SHA-256 host extension under `extensions/sha256/`, with
  separate documentation, feature registration, and tests.
- Optional Nix development environment, plus SBCL `thread` and `terminate`
  primitives for the kernel concurrency library.
- Regression coverage for the kernel upgrade, compiler, primitives, reader,
  streams, dictionaries, patterns, accessors, extensions, and command line.
- [SBCL optimization guide](docs/SBCL-PERFORMANCE.md) describing the retained
  optimizations, their correctness constraints, and further opportunities.
  Runtime and allocation investigations were validated on SBCL 2.6.9.

## [3.0.3] - 2019-12-07

### Fixed

- Fixed override for `shen.dict-fold` that was not properly calling the curried function, which also broke `shen.dict-keys` and `shen.dict-values`.

## [3.0.2] - 2019-10-13

### Changed

- Overrides for `symbol?` and `variable?`. This speeds up the time it takes for `eval` to compile expressions considerably.

## [3.0.1] - 2019-10-13

### Changed

- `@p` and `vector` constructors are now overriden by better performing native implementations.
- `read-file-as-bytelist`, `shen.read-file-as-charlist` and `shen.read-file-as-charlist` are also overriden by native implementations.

## [3.0.0] - 2019-10-12

**Updated to Shen Open Source Kernel 22.2**

### Changed

- New compiler imported from Shen/Scheme. Generates code that performs better and allocates less memory.
- Common Lisp's read-table case rules are not modified anymore.
- Bootstraping from scratch requires a working Shen implementation to precompile the compiler code and kernel.

## [2.7.0] - 2019-10-03

**Updated to Shen Open Source Kernel 22.1**

### Changed

- Reintroduced backend written in Shen.
- Moved everything in the compiler from the `shen` namespace to `shen-cl`.
- Command-line handling has been replaced by the "launcher" kernel extension.
- `do` expressions now get compiled into `PROGN` expression, making them tail-call optimization friendly.

### Added

- Integrated "features" kernel extension.
- Integrated "launcher" kernel extension.
- Integrated "factorise-defun" kernel extension optimization.
- Source release which includes a pre-compiled `backend.lsp` file.
- `shen-cl.lisp-true?` to convert from CL to Shen booleans (counterpart to `shen-cl.true?`).

## [2.6.1] - 2019-09-17

**Updated to Shen Open Source Kernel 21.2**

### Changed

- `*port*` is now a string with a `major.minor.patch` format.
- Errors raised when evaluating `--load` and `--eval` arguments now print error and exit with code 1.

## [2.6.0] - 2019-09-04

### Added

- `-s`/`--set` sets global symbols, removing use case for `*argv*`.
- Automated binary builds for Linux, Windows and OSX through Travis.

### Changed

- `*argv*` has been removed.
- `-r` gets run in left-to-right order like other options.
- `-v`, `-h` don't exit immediately after.
- Unrecognized options cause exit with code `-1` instead of getting skipped.
- REPL only starts by default if no command line options specified.
- Amended `shen.credits` to explain exit command.
- Improved help (`-h`) message.

## [2.5.0] - 2019-08-01

### Added

- `shen-cl.load-lisp`, `shen-cl.eval-lisp` that load and evals Lisp code in string form from Shen.
- `LOAD-SHEN` that loads Shen code from Lisp.
- `:SHEN` package where Shen code is defined by default.
- `-r`/`--repl` option to force running REPL even if other options would prevent REPL from running.
- `cl.exit` (cf. `shen-cl.exit`) as it is CL-specific function and not shen-cl-specific function.

### Changed

- `absvector?` no longer returns `true` for strings.
- `CF-VECTORS` can now compare empty absvectors.
- Shen code now gets defined in `:SHEN` package instead of `:COMMON-LISP` package.
- Makefile uses `curl` instead of `wget` on macOS.

## [2.4.0] - 2018-10-08

**Updated to Shen Open Source Kernel 21.1**

## [2.3.0] - 2018-06-01

**Updated to Shen Open Source Kernel 21.0**

### Added

- `make release` command that creates os-specific archive of compiled binaries.
- `dict.kl` to list of KL imports.
- `lisp.` form to embed literal Common Lisp code.

### Changed

- `cond` now raises an error when no condition is true, instead of returning `[]`.
- Reimplemented `lisp.` prefixed native calls in the compiler.

### Renamed

- `exit` -> `shen-cl.exit`.
- `read-char-code` -> `shen.read-char-code`

### Removed

- `command-line` - use `(value *argv*)` instead.

## [2.2.0] - 2017-08-23

### Added

- Support for ECL (Embeddable Common Lisp).
- `-q`|`--quiet` flag that sets `*hush*` to true, disabling most output.

### Changed

- Refactored Makefile. Now `make fetch` must always be run before anything else.
- Moved most `*.lsp` and `*.shen` files under src/ directory.
- Changed build output directory from `native` to `bin`.

## [2.1.0] - 2017-05-22

**Updated to Shen Open Source Kernel 20.1**

### Added

- Support for CCL (Clozure Common Lisp).
- Makefile.
- CHANGELOG.
- Travis-CI build script.

### Changed

- Made built process dependent on pre-built KL from https://github.com/Shen-Language/shen-sources/releases.
- Script arguments are now preceded by `-l`, all args go in `*argv*`.
- Made CLisp build output an executable like CCL and SBCL do.
- Cleaned up `backend.lsp`, as `backend.shen` was removed.
- Expanded README.

[Unreleased]: https://github.com/pyrex41/shen-cl/compare/v3.4.0...HEAD
[3.4.0]: https://github.com/pyrex41/shen-cl/compare/v3.3.0...v3.4.0
[3.3.0]: https://github.com/pyrex41/shen-cl/compare/v3.2.1...v3.3.0
[3.2.1]: https://github.com/pyrex41/shen-cl/compare/v3.0.4...v3.2.1
[3.2.0]: https://github.com/Shen-Language/shen-cl/compare/v3.1.0...v3.2.0
[3.1.0]: https://github.com/Shen-Language/shen-cl/compare/v3.0.3...v3.1.0
[3.0.3]: https://github.com/Shen-Language/shen-cl/compare/v3.0.2...v3.0.3
[3.0.2]: https://github.com/Shen-Language/shen-cl/compare/v3.0.1...v3.0.2
[3.0.1]: https://github.com/Shen-Language/shen-cl/compare/v3.0.0...v3.0.1
[3.0.0]: https://github.com/Shen-Language/shen-cl/compare/v2.7.0...v3.0.0
[2.7.0]: https://github.com/Shen-Language/shen-cl/compare/v2.6.1...v2.7.0
[2.6.1]: https://github.com/Shen-Language/shen-cl/compare/v2.6.0...v2.6.1
[2.6.0]: https://github.com/Shen-Language/shen-cl/compare/v2.5.0...v2.6.0
[2.5.0]: https://github.com/Shen-Language/shen-cl/compare/v2.4.0...v2.5.0
[2.4.0]: https://github.com/Shen-Language/shen-cl/compare/v2.3.0...v2.4.0
[2.3.0]: https://github.com/Shen-Language/shen-cl/compare/v2.2.0...v2.3.0
[2.2.0]: https://github.com/Shen-Language/shen-cl/compare/v2.1.0...v2.2.0
[2.1.0]: https://github.com/Shen-Language/shen-cl/compare/031d8f2a4bcdf95987dc074985875c24d6caa2f3...v2.1.0
