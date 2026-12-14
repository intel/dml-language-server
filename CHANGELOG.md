<!--
  © 2024 Intel Corporation
  SPDX-License-Identifier: Apache-2.0 and MIT
-->
# Change Log

## 0.9.24
- The server will no longer discard overly-long analysises if they are relevant to a file directly opened by a client
- Improved the servers handling of files opened under symbolic links

## 0.9.23
- The DLS now supports most type-level semantics and lookups
  - Goto-functionality from, and to, typedefs work
  - You can goto-type-def on `implement` definitions or references to find their interface typedef
  - Lookups to, and from, structure type members types (including interface types) work
  - Lookups through pointers and arrays types work (only on type level)
  - Lookup to type definitions from locals and method argument symbols and references to the same, generally work
  - Some conservative type-checking semantics are implemented, offering a minimum of feedback for assignment and overrides
  - Unknown types are reported, unless they are considered builtin
  - Various smaller semantics/errors are implemented, related to `bitfield` constructs, templates-as-types, and initializers
- Fixed a case where the DLS would repeatedly cancel its own in-flight analysis when no import paths could be resolved
- Fixed a parser crash when using utf-16 wide characters in documentation strings
- Improved server handling of invalid character literals
- Fixed bug in template cycle detection that could cause crashes when an object
  instantiated a template involved in a cycle
- Fixed bug in parser that could cause hangs when parsing broken 'layout' types
- Adjusted range for error report related to mismatching `memoized` methods
- The DLS will now report an error when a method override mismatches `startup` or `independent` qualifiers
- Adjusted range for error report related to overriding non-default methods
- The DLS will now report an error if it cannot determine a most-overriding method in an object
- The DLS will now report ambiguous parameter overrides, even if these are hidden below a valid override
- The DLS will now report an error if you declare multiple index variables of the same non-'_' name in a declaration
- The DLS will now report `error` objects using their error message, mimicking DMLC reports more closely
- Fixed the lookup of various symbols in nested scopes, including in method, switch, `#if`, and `after` scopes
- Reserved keywords are now correctly allowed as identifiers for several declarations
- The DLS will no longer report `error` objects in dead code
- Made the DocumentSymbol request wait for available isolated analysis, removing some cases where clients could cache an empty result
- Fixed some cases where you would not get the full sets of definitions of a composite object when you goto-def/ref/impl/decl to it

## 0.9.22
- Fixed an issue in server logging where the large allocations could be made by debug prints even at lower debug levels
- Fixed false parameter self-conflicts in cases where a parameter could be instantiated through different `#if` clauses
- Allowed repeated extern declarations without checking type equivalence

## 0.9.21
- The DLS will now properly not report conflicts between statements in a `#if` and its corresponding `#else` branch
- The DLS will now consider all `#if` branches on conditions directly based on `dml_1_2` and `dml_1_4` dead or alive appropriately
- Made error reporting for name collisions more stable
- Name collisions will now report all combinations of conflicts
- The DLS will now correctly report `param` declarations directly below a `#if` or `#else` block
- The server will no longer send an LSP warning if dml-builtins is not found, instead relying on the client to perform this task
- Fixed incorrect handling of explicit in-object constructs, correcting ranges of some error reports and detection of some linting errors
- Fixed an issue where the server would sometimes report `progress end` too early
- Fixed reference-matching for `extern` declarations, goto-functionality around these declarations will now work correctly

## 0.9.20
- Made GetKnownContexts custom request not wait for analysis results by default, reducing the chances of overfilling workpool capacity while analysises are running.
- Fix issue where the server would internally format URIs incorrectly in some cases
- The language server logs will now be in local time of whatever machine they are running on, rather than UTC.

## 0.9.19
- Added configuration option to control the max cache size while resolving references in semantic analysis, defaulting to 500MB
- Added environment variable to control max per-log output length for most logging from the DLS, defaulting to 1000 bytes
- Fixed a bug in method-local variable lookups which caused inconsistent results when looking up variables within overridden methods
- Fixed the reporting range for duplicate template names
- Fixed a bug that caused intermittent failures around instantiated templates
- Added the ability to goto-definition on imports to find the file that was imported
- Allowed empty `-> ()` type specifier for method returns
- Replace provisional `explicit_object_decls` with `explicit_object_extensions`

## 0.9.18
- Fixed a rare case where the DLS would crash when reporting device contexts
- Fixed issue where the DLS may fail to parse files with unended cblock headers
  or footers
- The DLS will no longer fail to parse files with unicode characters in cblock
  header or footers, or in multiline comments
- The DLS will now report when an ambiguous default call is made
- Improvements and clarifications to connections between symbols and references,
  for details, see [USAGE.md](USAGE.md).
  - Method declared in unrelated templates in an allowed way will now have their
   references correctly resolved.
  - Goto-reference on default calls will now go to the methods that may be called.
  - Goto-implementations on templates will now go to all places where they are
   instantiated.
  - Goto-implementations on objects will now go to all the 'in each' declarations
   which apply to that object.
- Added parser support for provisional 'explicit\_method\_decls', note that it has no semantic effect.
- The DLS will now correctly report missing template names in 'in each' constructs
- Fixed error where the DLS would fail to match references from within in a template
  to symbols defined in parents of objects instantiating the template
- Fixed an issue where the DLS document and workspace symbol request would
  double-report symbols that contain other symbols (methods, templates, objects)
- The DLS will now index templates declared inside incorrect contexts (objects, methods, etc.). This avoids internal errors in some cases and allows for slightly-better feedback in broken-syntax contexts.
- Added parsing support for provisional 'explicit\_object\_decls', note that it has no semantic effect.

## 0.9.17
- Fixed linter wrongly throwing an error on space after `defined` keyword
- Fixed relative import resolution ("../" and "./")

## 0.9.16
- DLS will no longer incorrectly warn about the compile_commands not being under
  a workspace root when it in fact is

## 0.9.15
- Added support for line length and breaking rules regarding line-breaks after opening parentheses, method output arguments, conditional expressions and binary operands.
- Added support for indendation rule indent\_continuation\_line.
- Optimizations in how the server resolves file paths, should reduce
  time-to-ready for the server when first starting by about 50%, depending
  on the complexity of the include tree.
- Improved feedback to user when attempting to obtain symbol information on
  a symbol inside an unused template.

## 0.9.14
- Slight optimization to the memory usage of device-level analysis which
  should improve runtimes and reduce the chance of the DLS running out
  of memory on larger devices.
- Optimizations to reference matching, which should greatly speed up semantic
  analysis speed of larger devices.
- Corrected range of error reporting of unknown templates
- Fixed instances of the language server crashing when tracked files were
  removed while it was running.
- The DLS will now interrupt ongoing work when it would be redundant
  (in some cases), resulting in performance improvements.
- The DLS will now try to stop ongoing work when asked to shut down,
  which should make it exit faster.
- Adjusted error message in DFA when unable to open DLS binary
- The DLS will now update the internal log-level when after a configuration
  update

## 0.9.13
- Corrected the name of "explicit\_param\_decls" provisional. Note that it still
  has no semantic effect.
- The parameter declaration patterns ":=" and ": \<type\> = \<val\>" are now
  correctly parsed.
- You can now annotate dml source to disable reporting of specific lints for specific files or lines,
  see [USAGE.md](USAGE.md) for instructions on how to use it
- Disabled the invariant check for the parameter 'size' to be set on register
  objects. Will be re-enabled when constant-folding is added to the DLS.
- Fixed issue where statements under top-level in-eachs were not correctly tracked.
- Moved storage of reference->symbol mapping to on-demand timing, should significantly speed
  up device analysises
- Unknown fields in the lint configuration file are now detected and reported as errors, helping users identify and correct typos or unsupported configuration options.
- CLI tool DFA now uses default one-indexed line count for reporting warnings on analyzed files.
  `--zero-indexed` flag can be set to `true` when executing DFA for using zero-indexed counting if required.
- Added support for spacing linting rules SpReserved, SpBinop, SpTernary, SpPtrDecl and NspPtrDecl.
- Fixed inability to goto definition/reference on template references in 'in each' and 'for each' constructs
- Fixed incorrect parsing of comments at the last line of a file

## 0.9.12
- Added 'simics\_util\_vect' as a known provisional (with no DLS semantics)
- Diagnostics sent from the server will now indicate their source as 'dml' or 'dml-lint'
- Linting warnings can now annotate their messages with which linting rule enforces it. You can turn this off by setting 'annotate_lints' to 'false' in your lint config file
- Minor fixes to the description of linting messages
- Fixed an issue where diagnostics would sometime be reported within the wrong file
- Corrected incorrect parsing around tuple-declared 'local' variables in for-loops
- Added the ability to declare 'saved' or 'session' variables in for-loops
- Added functionality for goto-def/decl/ref to or from variables declared
  within a function scope.

## 0.9.11
- Fixed deadlock when a configuration update happens

## 0.9.10
- Added indentation-style rules to the lint module with configurable indent size as specified in [example_lint_cfg.json](./example_files/example_lint_cfg.README)
- Added "explicit\_param\_decl" as a know provisional (NOTE: the provisionals
  actual functionality is not implemented)
- Configuration changes are now correctly tracked with the pull-model, and the
  server should correctly update most settings without a restart on config
  change.
- Fixed issue where server could crash in rare cases when opening a file

## 0.9.9
- Fixed an issue that could cause analysis thread crash when an object was declared both
  as an array and not one
- Added LSP protocol extension notification "changeActiveContexts" and request
  "getKnownContexts" which together can be used to determine and control the active
  device contexts for the server.
- Moved warning feedback when syntactic/semantic analysis is not available to
  server output from server message
- Goto-definition/declaration/implementation/references will now try to wait
  for ongoing device analysis on the file before responding.
- The DLS warning message setting 'once' will now warn once per file-warning
  combination, rather than once per warning.
- The DLS will no longer multi-report 'WorkDoneProgressEnd'.
- Added a configuration option, "lint\_direct\_only", that disables lint reports
  for files not directly opened in the editor. Defaults to true.

## 0.9.8
- Added "warning" as a valid log statement type.
- Added warning feedback through LSP messages when analysis might be unavailable
  or only partially complete
-- When isolated/device (also known as syntactic/semantic) analysis is not available
-- When requesting symbol information about types
-- When requesting symbol or reference information about symbols or references from
   inside an uninstantiated template
- Fine-grained the 'showWarnings' setting, can now be set to 'once', 'always',
  or 'never'
- Fixed error where server did not correctly handle unicode-encoded paths received from client
- Server will no longer message on start.
- Correct behavior of DFA "-t" flag

## 0.9.7
- Fixed DLS crash that occured when an object was declarated both with array dimensions and without

## 0.9.6
- Added DFA command-line-option "--suppress-imports" which makes the server not recurse analysis into imported files

## 0.9.5
- Fixed parse error when encountering "default" method calls while parsing switch statements
- Fixed range comparison operation that would occasionally break sorting invariants
