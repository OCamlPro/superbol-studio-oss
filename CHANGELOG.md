# Changelog

## [_] Next release

### Added
- Support for `GLOBAL` data items and files: names used in nested programs are resolved to the items of the programs that contain them, notably for hover, completion, and lookups of definitions and references [#779](https://github.com/OCamlPro/superbol-studio-oss/pull/779)
- Support for nested programs in diagnostics, code lenses, hover, and lookups of definitions and references [#778](https://github.com/OCamlPro/superbol-studio-oss/pull/778)
- Count of the COBOL programs of the workspace that the symbol search (`#cobolSymbol`) and problems (`#cobolProblems`) tools for AI agents cover, so that agents can tell when results may be incomplete because some files have not been analyzed yet [#768](https://github.com/OCamlPro/superbol-studio-oss/pull/768)
- Tools for AI agents in VS Code (e.g. Copilot in agent mode): outline of COBOL programs (`#cobolOutline`), symbol search (`#cobolSymbol`), problems (`#cobolProblems`), and project settings (`#cobolSettings`) [#763](https://github.com/OCamlPro/superbol-studio-oss/pull/763)
- Proposal of a file name based on the `PROGRAM-ID` when saving an untitled COBOL document [#747](https://github.com/OCamlPro/superbol-studio-oss/pull/747)
- Support for comment toggling, sensitive to source format [#746](https://github.com/OCamlPro/superbol-studio-oss/pull/746)
- Reporting of REDEFINES clauses that do not immediately follow the data-name, according to the support of the dialect for this feature [#742](https://github.com/OCamlPro/superbol-studio-oss/pull/742)
- Support for data items with `USAGE COMP-X` or `COMP-N` [#737](https://github.com/OCamlPro/superbol-studio-oss/pull/737)
- Support for Micro Focus-style comment lines [#734](https://github.com/OCamlPro/superbol-studio-oss/pull/734)
- Byte order of binary data items (`BINARY`, `COMP`, `COMP-5`, `BINARY-*`), decided by the typechecker from the `binary-byteorder` option and the byte order of the target
- `SuperBOL Caches` view in the explorer, and status bar item, for keeping an eye on how much room the caches of the language server take, seeing what they hold, and pruning them [#725](https://github.com/OCamlPro/superbol-studio-oss/pull/725)
- Option `--no-lsp-artifacts` of `superbol cache analyze`, for analyzing files without computing or caching what only the LSP server needs [#720](https://github.com/OCamlPro/superbol-studio-oss/pull/720)
- Sub-command `superbol parallel`, for running any sub-command on batches of files in parallel processes [#720](https://github.com/OCamlPro/superbol-studio-oss/pull/720)
- Option `--color` of every `superbol` command, and environment variable `SUPERBOL_COLOR`, for forcing or disabling colors in outputs [#720](https://github.com/OCamlPro/superbol-studio-oss/pull/720)
- Options `--jobs` and `--batch-size` of `superbol cache analyze`, for analyzing batches of files in parallel processes [#720](https://github.com/OCamlPro/superbol-studio-oss/pull/720)
- Support for files that are not UTF-8 in the workspace analysis, according to the `files.encoding` setting of VS Code [#719](https://github.com/OCamlPro/superbol-studio-oss/pull/719)
- Reporting of the diagnostics of workspace files found in the caches of the language server whenever it starts, so that those of files analyzed in earlier sessions show up again (setting `superbol.workspaceAnalysis.publishCachedDiagnosticsOnStartup`, enabled by default) [#717](https://github.com/OCamlPro/superbol-studio-oss/pull/717)
- Reporting of diagnostics about loading dialect configuration files given in the settings (e.g. `dialect.conf`), that are now published on these files instead of being silently dropped [#717](https://github.com/OCamlPro/superbol-studio-oss/pull/717)
- Settings `superbol.cache.sizeLimit` (20G by default) and `superbol.cache.maxAge`, for pruning the caches of the LSP server [#717](https://github.com/OCamlPro/superbol-studio-oss/pull/717)
- Support for workspace symbols lookup in the LSP server, for open documents and for documents whose analysis is cached [#717](https://github.com/OCamlPro/superbol-studio-oss/pull/717)
- Smaller cache entries [#715](https://github.com/OCamlPro/superbol-studio-oss/pull/715)
- New manifest-based cache [#709](https://github.com/OCamlPro/superbol-studio-oss/pull/709) [#711](https://github.com/OCamlPro/superbol-studio-oss/pull/711) [#712](https://github.com/OCamlPro/superbol-studio-oss/pull/712)

### Removed
- Support for VS Code versions older than 1.101 (June 2025) [#763](https://github.com/OCamlPro/superbol-studio-oss/pull/763)
- The `superbol.lspPath` setting, and with it the support for connecting to the LSP server remotely (`tcp://` values) [#717](https://github.com/OCamlPro/superbol-studio-oss/pull/717)

### Improved
- Memory usage of the LSP server [#714](https://github.com/OCamlPro/superbol-studio-oss/pull/714)
- Workspace analyzis for every COBOL file, that now runs in parallel sub-processes, and reports diagnostics of files that are not open [#717](https://github.com/OCamlPro/superbol-studio-oss/pull/717)

### Fixed
- Missing diagnostics about data items and procedure names in files with several programs, where only those of the last program were reported [#773](https://github.com/OCamlPro/superbol-studio-oss/pull/773)
- Size of groups and position of the items that follow a REDEFINES larger than the item it redefines, and reporting of such redefinitions, according to the support of the dialect for this feature [#770](https://github.com/OCamlPro/superbol-studio-oss/pull/770)
- Invalid `superbol.toml` files, that were not reported anymore after a restart, with previous settings being used instead [#771](https://github.com/OCamlPro/superbol-studio-oss/pull/771)
- Settings `superbol.cobol.*` given in the `.vscode/settings.json` of a folder in multi-root workspaces, that VS Code ignored [#767](https://github.com/OCamlPro/superbol-studio-oss/pull/767)
- Sizes and offsets of edited data items (e.g. `PIC ZZ9.99`), and of data items with scaling positions (`P`) in their PICTURE, in hover information [#761](https://github.com/OCamlPro/superbol-studio-oss/pull/761)
- Handling of program names with dashes by the debugger [#760](https://github.com/OCamlPro/superbol-studio-oss/pull/760) (fix for [issue #757](https://github.com/OCamlPro/superbol-studio-oss/issues/757))
- Resolution of condition-names (level 88) of items with an `OCCURS` clause [#722](https://github.com/OCamlPro/superbol-studio-oss/pull/722)
- Analysis of programs that stopped at `EXEC SQL` blocks with characters unknown to the SQL parser, ignoring everything after them [#743](https://github.com/OCamlPro/superbol-studio-oss/pull/743)
- Navigation (definitions, references, hover) from COBOL variables in `EXEC SQL` blocks, that did not work in documents whose analysis was restored from the caches of the language server [#743](https://github.com/OCamlPro/superbol-studio-oss/pull/743)
- Analysis of programs that copy a library that cannot be read, which now reports the error on the `COPY` statement instead of aborting [#741](https://github.com/OCamlPro/superbol-studio-oss/pull/741)
- Missing diagnostics about the clauses of data items with a REDEFINES clause, such as duplicate clauses [#738](https://github.com/OCamlPro/superbol-studio-oss/pull/738)
- Spurious errors about ambiguous data-names on qualifiers (e.g. `B` in `A IN B`) when the qualified name itself is not ambiguous, and navigation (definitions, references, hover, renaming) from such qualifiers [#735](https://github.com/OCamlPro/superbol-studio-oss/pull/735)
- Stack overflows of the LSP server compiled to JavaScript (shipped in universal VSIXs) on very large programs, slow code lenses on programs with many data items or paragraphs, and slow analysis with high memory usage on deeply nested statements (e.g. `IF`s) [#727](https://github.com/OCamlPro/superbol-studio-oss/pull/727)
- Stepping and breakpoints in programs built by debug build tasks, with GnuCOBOL configured to optimize C code (e.g. with `--enable-hardening`) [#718](https://github.com/OCamlPro/superbol-studio-oss/pull/718)
- Handling of dialects given as configuration files whose path holds uppercase letters (e.g. `Dialects/My.conf`), that were looked up with a lowercased path [#717](https://github.com/OCamlPro/superbol-studio-oss/pull/717)
- Lookup of files included by a configuration file given with `--conf`, that are now looked up next to that file first, even when it is found in the search path [#717](https://github.com/OCamlPro/superbol-studio-oss/pull/717)
- Handling of dialects given as configuration files (e.g. `dialect.conf`) in build tasks [#716](https://github.com/OCamlPro/superbol-studio-oss/pull/716)
- Internal errors of the LSP server that may occur on some (rare) corner cases [#702](https://github.com/OCamlPro/superbol-studio-oss/pull/702)
- Fatal error on ambiguous qualified names appearing in abbreviated relation conditions [#701](https://github.com/OCamlPro/superbol-studio-oss/pull/701)
- Wrong "missing PICTURE" error on group items with a `USAGE` clause [#700](https://github.com/OCamlPro/superbol-studio-oss/pull/700)
- Wrong error on PICTURE strings like `Z(9).99`, with repeated `Z` or `*` before the decimal point [#700](https://github.com/OCamlPro/superbol-studio-oss/pull/700)


## [1.1.0] Second stable release (2026-10-16)

### Added
- Built-in `SuperBOL: build module (debug)` task; built-in build tasks are renamed to `SuperBOL: build module`, `SuperBOL: build module (debug)`, `SuperBOL: build executable`, and `SuperBOL: build executable (debug)` [#683](https://github.com/OCamlPro/superbol-studio-oss/pull/683) (fix for [issue #539](https://github.com/OCamlPro/superbol-studio-oss/issues/539))
- Add typechecking errors for abbreviated conditions without a valid expansion [#673](https://github.com/OCamlPro/superbol-studio-oss/pull/673)
- Accept relaxed MF syntaxes for EVALUATE statements [#667](https://github.com/OCamlPro/superbol-studio-oss/pull/667)
- Display of the size and offset of data items on hover [#665](https://github.com/OCamlPro/superbol-studio-oss/pull/665) [#690](https://github.com/OCamlPro/superbol-studio-oss/pull/690) [#693](https://github.com/OCamlPro/superbol-studio-oss/pull/693)
- Display of `REDEFINES` relations on hover, with the size of the redefinition and the size of the item it redefines [#669](https://github.com/OCamlPro/superbol-studio-oss/pull/669)
- Allow spaces and 78-level constants in PICTURE string symbol occurences [#587](https://github.com/OCamlPro/superbol-studio-oss/pull/587)
- Support tabs in source file [#591](https://github.com/OCamlPro/superbol-studio-oss/pull/591)
- Unified internal representation of binary data items [#656](https://github.com/OCamlPro/superbol-studio-oss/pull/656) [#672](https://github.com/OCamlPro/superbol-studio-oss/pull/672) [#680](https://github.com/OCamlPro/superbol-studio-oss/pull/680)
- Command to retrieve the directories that contain copybooks into the workspace settings [#654](https://github.com/OCamlPro/superbol-studio-oss/pull/654)
- Command to analyze every COBOL file of the workspace [#653](https://github.com/OCamlPro/superbol-studio-oss/pull/653)
- Detection of preprocessor variables that are of category numeric [#651](https://github.com/OCamlPro/superbol-studio-oss/pull/651)
- Warning on ignored `VALUE` clause for items with `REDEFINES` clause [#650](https://github.com/OCamlPro/superbol-studio-oss/pull/650)
- Handling of data item documentation that spans over several lines [#639](https://github.com/OCamlPro/superbol-studio-oss/pull/639)
- Display of documentation for data items defined in copybooks [#641](https://github.com/OCamlPro/superbol-studio-oss/pull/641)
- Parsing of abbreviated conditions in `EVALUATE WHEN` clauses [#638](https://github.com/OCamlPro/superbol-studio-oss/pull/638)
- Support for 78-level data items [#634](https://github.com/OCamlPro/superbol-studio-oss/pull/634)

### Fixed
- Bug in resolution of qualified names with partial suffix [#698](https://github.com/OCamlPro/superbol-studio-oss/pull/698)
- Add new silenced keywords to match those in GnuCOBOL config files [#694](https://github.com/OCamlPro/superbol-studio-oss/pull/694)
- Remove redundant count of references in hover, already shown by codelens [#689](https://github.com/OCamlPro/superbol-studio-oss/pull/689)
- Order and amount of semantic tokens emitted by the LSP server [#686](https://github.com/OCamlPro/superbol-studio-oss/pull/686)
- Keywords shown in some diagnostic messages [#676](https://github.com/OCamlPro/superbol-studio-oss/pull/676)
- Wrong edges in CFG visualization that occured in cases of homonym paragraphs [#599](https://github.com/OCamlPro/superbol-studio-oss/pull/599)
- Fix parsing and expansion of complex conditions [#673](https://github.com/OCamlPro/superbol-studio-oss/pull/673)
- Performances of the LSP server when many documents are opened and closed in a single session [#659](https://github.com/OCamlPro/superbol-studio-oss/pull/659)
- Internal type of `CALL` arguments [#655](https://github.com/OCamlPro/superbol-studio-oss/pull/655)
- Amount of references reported in codelens, that wrongly included declarations [#640](https://github.com/OCamlPro/superbol-studio-oss/pull/640)
- Wrong codelens appearing on `COPY`s [#642](https://github.com/OCamlPro/superbol-studio-oss/pull/642)
- Grammar rules for `VALUE OF` clause [#629](https://github.com/OCamlPro/superbol-studio-oss/pull/629) (fix for [Issue #625](https://github.com/OCamlPro/superbol-studio-oss/issues/625))


## [1.0.0] First stable release (2026-07-23)

### Added
- Improvements of the parsed AST for expressions and conditions [#615](https://github.com/OCamlPro/superbol-studio-oss/pull/615)
- Enforcement of Area A checks only when the source format is `COBOL85` [#555](https://github.com/OCamlPro/superbol-studio-oss/pull/555) [#556](https://github.com/OCamlPro/superbol-studio-oss/pull/556)
- Support for USAGE `COMP-5` and `COMP-6` [#548](https://github.com/OCamlPro/superbol-studio-oss/pull/548) [#606](https://github.com/OCamlPro/superbol-studio-oss/pull/606)
- Warnings on unsupported usage, where the reported data item size may be be wrong [#570](https://github.com/OCamlPro/superbol-studio-oss/pull/570)

### Fixed
- Handling of some operators in abbreviated combined relation conditions [#611](https://github.com/OCamlPro/superbol-studio-oss/issues/611)
- Misbehaviors of CFG visualization due to issues in underlying JS bindings [#596](https://github.com/OCamlPro/superbol-studio-oss/issues/596)
- Details shown on hover of data items with definition issues [#575](https://github.com/OCamlPro/superbol-studio-oss/pull/575)
- Handling of alphanumeric literals with UTF-8 characters in fixed-format COBOL code [#564](https://github.com/OCamlPro/superbol-studio-oss/pull/564)
- Handling of queries about `LINKAGE` items given in `USING` phrases [#561](https://github.com/OCamlPro/superbol-studio-oss/pull/561)
- Parsing of LSP CLI arguments, that notably prevented caching in global storage [#549](https://github.com/OCamlPro/superbol-studio-oss/pull/549) (fix for [Issue #547](https://github.com/OCamlPro/superbol-studio-oss/issues/547))
- Size reported for numeric items with `SIGN SEPARATE` clause [#545](https://github.com/OCamlPro/superbol-studio-oss/pull/545) [#552](https://github.com/OCamlPro/superbol-studio-oss/pull/552) [#553](https://github.com/OCamlPro/superbol-studio-oss/pull/553)
- Internal logic of the parser to limit the amount of text rescans [#544](https://github.com/OCamlPro/superbol-studio-oss/pull/544)
- Documentation and renaming to reduce confusion in the typed COBOL AST API [#576](https://github.com/OCamlPro/superbol-studio-oss/pull/576)

### Removed
- Remove deprecated `Cobol_data.OLD` and `Cobol_typeck.OLD` [#592](https://github.com/OCamlPro/superbol-studio-oss/pull/592)


## [0.3.0] Third release (2026-02-27)

### Added
- Per-extension source reference-format overrides, via VSCode and `superbol.toml` settings [#538](https://github.com/OCamlPro/superbol-studio-oss/pull/538)
- Support for multiple arguments in `SET` compiler directives [#536](https://github.com/OCamlPro/superbol-studio-oss/pull/536)
- Handle OSVS parentheses in abbreviated combined relation conditions [#532](https://github.com/OCamlPro/superbol-studio-oss/pull/532)
- Support STOP RUN RETURNING syntax with scalar argument [#529](https://github.com/OCamlPro/superbol-studio-oss/pull/529)
- Support INDEXED BY and sort direction in any order in OCCURS clause [#526](https://github.com/OCamlPro/superbol-studio-oss/pull/526)
- Support for debugging programs launched via custom COBOL runtimes [#522](https://github.com/OCamlPro/superbol-studio-oss/pull/522)
- Parse `OR` in inspect regions [#519](https://github.com/OCamlPro/superbol-studio-oss/pull/519)
- Support `NOT OPTIONAL` argument for `SELECT` [#517](https://github.com/OCamlPro/superbol-studio-oss/pull/517)
- Handle redundant periods in `DATA DIVISION` [#521](https://github.com/OCamlPro/superbol-studio-oss/pull/521)
- Support EXCLUSIVE lock mode [#514](https://github.com/OCamlPro/superbol-studio-oss/pull/514)
- Support more compiler directive syntaxes [#515](https://github.com/OCamlPro/superbol-studio-oss/pull/515)
- `CONFIGURATION SECTION` header is now optionnal [#513](https://github.com/OCamlPro/superbol-studio-oss/pull/513)
- Extend syntax of `ORGANIZATION` to allow `RECORD` and `BINARY` optional prefix [#511](https://github.com/OCamlPro/superbol-studio-oss/pull/511)
- Allow national literals to be used as arithmetic terms [#510](https://github.com/OCamlPro/superbol-studio-oss/pull/510)
- Syntactic support for `EXIT PROGRAM RETURNING` [#506](https://github.com/OCamlPro/superbol-studio-oss/pull/506)
- Support `OCCURS` with `COUNT IN` clause [#505](https://github.com/OCamlPro/superbol-studio-oss/pull/505)
- Support `$set sourceformat(fmt)` syntax [#509](https://github.com/OCamlPro/superbol-studio-oss/pull/509)
- Allow `LABEL RECORD` clause in `SD` entries [#508](https://github.com/OCamlPro/superbol-studio-oss/pull/508)
- Support for empty `IF`/`ELSE` branches [#504](https://github.com/OCamlPro/superbol-studio-oss/pull/504)
- Allow EQUAL as synonym of `=` in COMPUTE [#507](https://github.com/OCamlPro/superbol-studio-oss/pull/507)
- Various minor improvements to the COBOL grammar [#501](https://github.com/OCamlPro/superbol-studio-oss/pull/501)
- Support for `ADD` and `SUBTRACT` with `LENGTH OF` argument [#503](https://github.com/OCamlPro/superbol-studio-oss/pull/503)
- Syntactic support for file and device clauses on `SELECT` [#495](https://github.com/OCamlPro/superbol-studio-oss/pull/495)
- Support for `MOVE` with `LENGTH OF` sender [#494](https://github.com/OCamlPro/superbol-studio-oss/pull/494)
- Support for Hexadecimal literals using `H` and `h` prefix [#499](https://github.com/OCamlPro/superbol-studio-oss/pull/499)
- Support for `OCCURS N DEPENDING` syntax [#497](https://github.com/OCamlPro/superbol-studio-oss/pull/497)
- Allow arbitrary number of spaces before `$`-prefixed compiler directives in fixed-width source formats [#498](https://github.com/OCamlPro/superbol-studio-oss/pull/498), [#512](https://github.com/OCamlPro/superbol-studio-oss/pull/512)
- Support for extraneous periods at the end of `SET` or `SOURCE` compiler directives [#493](https://github.com/OCamlPro/superbol-studio-oss/pull/493)
- Display reference count in hover information for data items [#429](https://github.com/OCamlPro/superbol-studio-oss/pull/429) (fix for [Issue #354](https://github.com/OCamlPro/superbol-studio-oss/issues/354))
- Dedicated libraries for testing internal behaviors of the LSP server [#487](https://github.com/OCamlPro/superbol-studio-oss/pull/487)
- Syntactic support for `LINE SEQUENTIAL` file organization [#485](https://github.com/OCamlPro/superbol-studio-oss/pull/485)
- Dedicated library for the OCaml code of the extension [#478](https://github.com/OCamlPro/superbol-studio-oss/pull/478)
- Support for customized GnuCOBOL configuration file, via the `dialect` setting [#464](https://github.com/OCamlPro/superbol-studio-oss/pull/464)
- Global data items in the Variables panel during debug sessions [#466](https://github.com/OCamlPro/superbol-studio-oss/pull/466)
- Current COBOL statement in toplevel entry of stackframe summary [#466](https://github.com/OCamlPro/superbol-studio-oss/pull/466)
- Basic language definition for toggling line comments [#463](https://github.com/OCamlPro/superbol-studio-oss/pull/463)

### Fixed
- Issues with the debugger extension (*cf* latest changes [here](https://github.com/OCamlPro/superbol-vscode-debug/blob/5ff970d7d3ab905ce39f9ec267944615b05c9161/CHANGELOG.md))
- Handling of concatenation characters that are not followed by a separator space [#500](https://github.com/OCamlPro/superbol-studio-oss/pull/500)
- Name of VSIX file included in CI build artifacts [#480](https://github.com/OCamlPro/superbol-studio-oss/pull/480) (fix for [Issue #408](https://github.com/OCamlPro/superbol-studio-oss/issues/408))
- Fallback to extension settings when `cobcPath` is not provided in task definitions [#468](https://github.com/OCamlPro/superbol-studio-oss/pull/468) (fix for [Issue #467](https://github.com/OCamlPro/superbol-studio-oss/issues/467))
- Bug that made the extension hang when debugged programs displayed signed numbers [#466](https://github.com/OCamlPro/superbol-studio-oss/pull/466)
- Requirement for specifying `gdbpath` and `libcobpath` in launch configurations (these are actually provided in extension settings) [#466](https://github.com/OCamlPro/superbol-studio-oss/pull/466)
- Enforcement of a default `preLaunchTask` that is not available [#466](https://github.com/OCamlPro/superbol-studio-oss/pull/466)
- Support for showing control-flow graphs on Windows [#479](https://github.com/OCamlPro/superbol-studio-oss/pull/479) (fix for [Issue #423](https://github.com/OCamlPro/superbol-studio-oss/issues/423))


## [0.2.2] Second release (2025-11-17)

### Added
- Support for launching the debugger on COBOL code that is in a different directory than its intermediate compilation files [#460](https://github.com/OCamlPro/superbol-studio-oss/pull/460)
- Simpler default launch configurations [#460](https://github.com/OCamlPro/superbol-studio-oss/pull/460)
- Simpler launch configuration snippets [#458](https://github.com/OCamlPro/superbol-studio-oss/pull/458) [#459](https://github.com/OCamlPro/superbol-studio-oss/pull/459)
- Support for debuging programs with binaries and sources located in distinct directories [#458](https://github.com/OCamlPro/superbol-studio-oss/pull/458)
- Ability to debug modules via `cobcrun` [#458](https://github.com/OCamlPro/superbol-studio-oss/pull/458)
- Support for debugging dynamically loaded sub-modules (e.g, via CALL + literal) [#454](https://github.com/OCamlPro/superbol-studio-oss/pull/454)
- Ability to launch a debug session when only a single file is opened (without a workspace) [#453](https://github.com/OCamlPro/superbol-studio-oss/pull/453) (fix for [issue #355](https://github.com/OCamlPro/superbol-studio-oss/issues/355))

### Fixed
- Evaluation of expressions with binary-typed fields in the debugger [#459](https://github.com/OCamlPro/superbol-studio-oss/pull/459)
- Random errors shown when debugging large programs with many data shown or watched [#459](https://github.com/OCamlPro/superbol-studio-oss/pull/459)
- Forced prelaunch task on attach mode, along with other issues in the debugger [#458](https://github.com/OCamlPro/superbol-studio-oss/pull/458)
- Handling of nested subprograms by the debugger [#455](https://github.com/OCamlPro/superbol-studio-oss/pull/455) (fix for [issue #303](https://github.com/OCamlPro/superbol-studio-oss/issues/303))
- Handling of program names with dashes by the debugger [#453](https://github.com/OCamlPro/superbol-studio-oss/pull/453) (fix for [issue #451](https://github.com/OCamlPro/superbol-studio-oss/issues/451))


## [0.2.1] Bugfix release (2025-09-23)

### Fixed
- Lookup of task configuration settings [#425](https://github.com/OCamlPro/superbol-studio-oss/pull/425)
- Clarity of some log messages, and inclusion of version and platform info on startup [#442](https://github.com/OCamlPro/superbol-studio-oss/pull/442)
- Stack overflows on semantic tokens retrieval on large files [#441](https://github.com/OCamlPro/superbol-studio-oss/pull/441)


## [0.2.0] First release (2025-05-27)

### Added
- Improved support for `EXEC SQL` blocks, with detection of COBOL variables [#375](https://github.com/OCamlPro/superbol-studio-oss/pull/375)
- Information on how to get support for the extension and GnuCOBOL [#401](https://github.com/OCamlPro/superbol-studio-oss/pull/401)
- Universal VSIX, with LSP server transpiled into JavaScript [#93](https://github.com/OCamlPro/superbol-studio-oss/pull/93)

### Fixed
- Check for x86 binaries when on `darwin-arm64` [#385](https://github.com/OCamlPro/superbol-studio-oss/pull/385)
- Binaries included in VSIXs for Darwin [#383](https://github.com/OCamlPro/superbol-studio-oss/pull/383)
- Name of debugger, to avoid conflicts with the official "gdb" [#381](https://github.com/OCamlPro/superbol-studio-oss/pull/381)


## [0.1.4] Fifth α release (2024-10-25)

### Added
- CFG explorer for COBOL programs [#368](https://github.com/OCamlPro/superbol-studio-oss/pull/368)
- Detection of copybooks based on contents prefix and configured search path [#373](https://github.com/OCamlPro/superbol-studio-oss/pull/373)
- Support for connecting to the LSP server remotely (TCP only) [#102](https://github.com/OCamlPro/superbol-studio-oss/pull/102)
- Support for Symbol Renaming command [#351](https://github.com/OCamlPro/superbol-studio-oss/pull/351)
- Show documentation comments on hover information [#350](https://github.com/OCamlPro/superbol-studio-oss/pull/350)
- Completion for more grammar constructs [#322](https://github.com/OCamlPro/superbol-studio-oss/pull/322)
- Support for CodeLens [#349](https://github.com/OCamlPro/superbol-studio-oss/pull/349)
- Show display example of `NUMERIC-EDITED` data on hover [#337](https://github.com/OCamlPro/superbol-studio-oss/pull/337)
- Support for dump and listing files, along with a task attribute for outputting the latter [#347](https://github.com/OCamlPro/superbol-studio-oss/pull/347)
- Improved information shown on completion [#336](https://github.com/OCamlPro/superbol-studio-oss/pull/336)
- Configuration flag for caching in storage provided by Visual Studio Code [#167](https://github.com/OCamlPro/superbol-studio-oss/pull/167)
- Configuration setting for copybook filename extensions [#332](https://github.com/OCamlPro/superbol-studio-oss/pull/332), with updated JSON schema [#333](https://github.com/OCamlPro/superbol-studio-oss/pull/333)
- COBOL language configuration for highlighting matching brackets and auto-insertion of line numbers in fixed-format code [#330](https://github.com/OCamlPro/superbol-studio-oss/pull/330)

### Fixed
- Issues with completion requests in informational paragraphs [#374](https://github.com/OCamlPro/superbol-studio-oss/pull/374)
- Improvements to the grammar [#331](https://github.com/OCamlPro/superbol-studio-oss/pull/331), [#353](https://github.com/OCamlPro/superbol-studio-oss/pull/353)
- Word wrapping in presence of hyphens [#330](https://github.com/OCamlPro/superbol-studio-oss/pull/330)


## [0.1.3] Fourth α release (2024-07-24)

### Added
- Support for LSP request `textDocument/documentSymbol` [#317](https://github.com/OCamlPro/superbol-studio-oss/pull/317)
- Context-sensitive completion for keywords and user-defined words [#304](https://github.com/OCamlPro/superbol-studio-oss/pull/304), [#312](https://github.com/OCamlPro/superbol-studio-oss/pull/312), [#314](https://github.com/OCamlPro/superbol-studio-oss/pull/314)
- Internal support for inspecting the parser's state right before EOF [#302](https://github.com/OCamlPro/superbol-studio-oss/pull/302)
- Show data item information on hover [#293](https://github.com/OCamlPro/superbol-studio-oss/pull/293) [#305](https://github.com/OCamlPro/superbol-studio-oss/pull/305)
- Folding of `EXEC`/`END-EXEC` blocks [#291](https://github.com/OCamlPro/superbol-studio-oss/pull/291)
- Basic syntax highlighting for SQL statements embedded in `EXEC`/`END-EXEC` blocks [#290](https://github.com/OCamlPro/superbol-studio-oss/pull/290)

### Fixed
- Improvements to the grammar [#310](https://github.com/OCamlPro/superbol-studio-oss/pull/310), [#319](https://github.com/OCamlPro/superbol-studio-oss/pull/319)
- Internal mishandling of tokens when dealing with some `EXEC`/`END-EXEC` blocks [#301](https://github.com/OCamlPro/superbol-studio-oss/pull/301)
- Internal pretty-printing routine for `EXEC`/`END-EXEC` blocks [#300](https://github.com/OCamlPro/superbol-studio-oss/pull/300)
- Support for line continuations that start with a text word [#294](https://github.com/OCamlPro/superbol-studio-oss/pull/294)
- Bug when computing the size of `RENAMES` ranges [#295](https://github.com/OCamlPro/superbol-studio-oss/pull/295)
- Internal handling of diagnostics that may be issued when dealing with `EXEC`/`END-EXEC` blocks [#292](https://github.com/OCamlPro/superbol-studio-oss/pull/292)


## [0.1.2] Third α release (2024-05-17)

### Added
- Commands to show/hide/update coverage by highlighting the source code, using `gcov-viewer` [#285](https://github.com/OCamlPro/superbol-studio-oss/pull/285)
- Ability to build modules instead of executable programs [#284](https://github.com/OCamlPro/superbol-studio-oss/pull/284)

### Fixed
- Improvements to the grammar [#280](https://github.com/OCamlPro/superbol-studio-oss/pull/280)
- Internal representation of separator comma and semicolon for proper handling in `EXEC`/`END-EXEC` blocks [#279](https://github.com/OCamlPro/superbol-studio-oss/pull/213)


## [0.1.1] Second α release (2024-04-23)

### Added
- Configuration flag to force reporting of syntax diagnostics [#213](https://github.com/OCamlPro/superbol-studio-oss/pull/213)
- Lift requirement to have `cobc` 3.2+ installed [#212](https://github.com/OCamlPro/superbol-studio-oss/pull/212)
- Support dynamic addition and removal of workspace folders [#210](https://github.com/OCamlPro/superbol-studio-oss/pull/210)
- Restart of the LSP server upon changes to some configuration settings [#207](https://github.com/OCamlPro/superbol-studio-oss/pull/207)
- Remove hard dependency to `tamasfe.even-better-toml`, and provide the `superbol-studio-pack` extension pack [#206](https://github.com/OCamlPro/superbol-studio-oss/pull/206)
- Use of syntax files for colorization when semantic tokens are missing, *e.g,* in code excerpts, or in copybooks [#200](https://github.com/OCamlPro/superbol-studio-oss/pull/200)
- Use a statically linked LSP server binary on Linux [#199](https://github.com/OCamlPro/superbol-studio-oss/pull/199)

### Fixed
- Internal bug in parsing machinery [#266](https://github.com/OCamlPro/superbol-studio-oss/pull/266)
- Integration with the debugger [#186](https://github.com/OCamlPro/superbol-studio-oss/pull/186), [#263](https://github.com/OCamlPro/superbol-studio-oss/pull/263), [#264](https://github.com/OCamlPro/superbol-studio-oss/pull/264)
- Partial support for `EXEC`/`END-EXEC` blocks [#242](https://github.com/OCamlPro/superbol-studio-oss/pull/242), [#265](https://github.com/OCamlPro/superbol-studio-oss/pull/265)
- Support for (conditional) compilation directives, *e.g,* `>>IF` [#218](https://github.com/OCamlPro/superbol-studio-oss/pull/218), [#257](https://github.com/OCamlPro/superbol-studio-oss/pull/257)
- Many more improvements to the grammar [#177](https://github.com/OCamlPro/superbol-studio-oss/pull/177), [#221](https://github.com/OCamlPro/superbol-studio-oss/pull/221), [#222](https://github.com/OCamlPro/superbol-studio-oss/pull/222), [#225](https://github.com/OCamlPro/superbol-studio-oss/pull/225), [#228](https://github.com/OCamlPro/superbol-studio-oss/pull/228), [#229](https://github.com/OCamlPro/superbol-studio-oss/pull/229), [#230](https://github.com/OCamlPro/superbol-studio-oss/pull/230), [#231](https://github.com/OCamlPro/superbol-studio-oss/pull/231), [#232](https://github.com/OCamlPro/superbol-studio-oss/pull/232), [#233](https://github.com/OCamlPro/superbol-studio-oss/pull/233), [#234](https://github.com/OCamlPro/superbol-studio-oss/pull/234), [#235](https://github.com/OCamlPro/superbol-studio-oss/pull/235), [#236](https://github.com/OCamlPro/superbol-studio-oss/pull/236), [#237](https://github.com/OCamlPro/superbol-studio-oss/pull/237), [#238](https://github.com/OCamlPro/superbol-studio-oss/pull/238), [#239](https://github.com/OCamlPro/superbol-studio-oss/pull/239), [#240](https://github.com/OCamlPro/superbol-studio-oss/pull/240), [#241](https://github.com/OCamlPro/superbol-studio-oss/pull/241), [#245](https://github.com/OCamlPro/superbol-studio-oss/pull/245), [#247](https://github.com/OCamlPro/superbol-studio-oss/pull/247), [#248](https://github.com/OCamlPro/superbol-studio-oss/pull/248), [#249](https://github.com/OCamlPro/superbol-studio-oss/pull/249), [#250](https://github.com/OCamlPro/superbol-studio-oss/pull/250), [#251](https://github.com/OCamlPro/superbol-studio-oss/pull/251), [#253](https://github.com/OCamlPro/superbol-studio-oss/pull/253), [#254](https://github.com/OCamlPro/superbol-studio-oss/pull/254), [#256](https://github.com/OCamlPro/superbol-studio-oss/pull/256), [#258](https://github.com/OCamlPro/superbol-studio-oss/pull/258), [#262](https://github.com/OCamlPro/superbol-studio-oss/pull/262), [#268](https://github.com/OCamlPro/superbol-studio-oss/pull/268), [#270](https://github.com/OCamlPro/superbol-studio-oss/pull/270)
- Case-sensitivity of exact pseudo-text matching in `COPY`/`REPLACE` statements [#224](https://github.com/OCamlPro/superbol-studio-oss/pull/224)
- Missing comments in auto-generated `superbol.toml` [#223](https://github.com/OCamlPro/superbol-studio-oss/pull/223)
- Maximum line length for X/Open free-form source format [#214](https://github.com/OCamlPro/superbol-studio-oss/pull/214)
- Preliminary support for copybook documents [#204](https://github.com/OCamlPro/superbol-studio-oss/pull/204)
- Parsing of TOML without terminating newline [#189](https://github.com/OCamlPro/superbol-studio-oss/pull/189)


## [0.1.0] Initial α release (2024-03-05)
- Activation of the extension for folders that contain at least one file with extension `.cob`, `.cbl`, `.cpy`, or `.cbx`
- Build tasks with `cobc`
- Preliminary support for debugging with `gdb`
- Support for optional project configuration files (`superbol.toml`)
- Syntax highlighting with semantic tokens
- Syntax diagnostics (filtered out by default for dialects other than `COBOL85`)
- Basic indenter for free source-format
- Hover to show copybooks
- Hover to show source text replacements
- Go to and peek definition for `WORKING-STORAGE`, `LOCAL-STORAGE`, and `LINKAGE` sections
- Find references for `WORKING-STORAGE`, `LOCAL-STORAGE`, and `LINKAGE` sections
- Partial support for workspace folders
- Partial support for copybook documents (per filename extension)
