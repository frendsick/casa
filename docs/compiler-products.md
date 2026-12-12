# Compiler request products

`compiler/products.casa` provides three request operations. The CLI requests
assembly, the LSP and workspace request analysis snapshots, and the formatter
requests syntax:

| Operation | Input | Result |
| --- | --- | --- |
| `syntax` | One `SourceUnit` | Tokens, optional structural facts, and a report |
| `analyze` | `CompilationInput` | An independent analysis snapshot with a report and editor index |
| `analyze_cached` | `CompilationInput` and a borrowed `AnalysisCache` | The same snapshot as `analyze` |
| `assembly` | `CompilationInput` and `Target` | `Produced(report, source)` or `Rejected(report)` |

`assembly_with_progress` accepts the same input and target plus a borrowed
`fn[str]` callback. It calls the callback synchronously when each compiler phase
starts. The caller owns progress output and timing. `assembly` and `analyze`
produce no progress output.

Each operation returns `std::Result` with `CompilerFailure` as its error type. Source errors
return ordinary products. Rejected syntax has no structural facts, and rejected
assembly has no assembly text. Assembly requests return parser and import errors
before typechecking. Analysis still checks available source to retain partial editor facts.
`CompilerFailure` retains the accumulated report,
phase, message, and optional location. Current failures cover invalid request
bases, conflicting normalized override keys, and internal checking and backend
failures. Process termination and allocation failure are excluded.

`CompilationInput` owns root text, its file identity, an absolute base directory,
ordered library paths, and source overrides. Relative file identities, library
paths, and override keys resolve against that base without changing the process
directory. Root text takes precedence over overrides for the root file. Import overrides take
precedence over disk text. Existing files use absolute identities with symlinks
resolved. Missing files use normalized absolute identities. Override keys for the
same non-root file, including symlink aliases, must have identical text. Root
overrides are ignored. Casa's path-style and module-style search rules apply.

Reports expose shared borrows through `get_diagnostics` and `get_sources`, with
diagnostics in front-end order and exact root and loaded import text, including
rejected sources. `SourceStore::get_bytes` returns an owned byte copy even for
imports rejected as invalid UTF-8, for which text lookup returns no value.
Completed analysis and assembly reports omit unused overrides. Requests own source stores and
compiler state, so retained results cannot affect other requests.

Source locations retain immutable file-path backing and store byte spans as
`Copy` values. Tokens from one lexer share the file-path backing. Clones and
adjusted ranges retain that backing independently of the lexer and source store.

Analysis first builds an import analysis: it parses, checks, and indexes the
modules the root imports, without the root's declarations. It then checks the
root over a copy of that state and adds the imported-file facts to the index.
`analyze_cached` keeps the import analysis in a caller-owned `AnalysisCache`.
A later request reuses it when the root identity, base directory, library
paths, imported file text, import resolution, and root import order are
unchanged. Imported text is read again from overrides or disk for this check.
Imports with diagnostics are checked together with the root, and the cache
stays empty. Assembly always checks the root and its imports together, so its
diagnostic order can differ from analysis.
See [ADR-0179](adr/0179-analysis-reuses-a-verified-import-analysis.md).

`AnalysisSnapshot::is_current` borrows a `CompilationInput` and tells whether
analyzing it would produce the same snapshot. The input must pass validation
and have the same root identity, root text, and library paths. Each import must
resolve to the same file, or still to no file. Each resolved file must have the
same text, read again from its override or from disk. A resolved file without
text, such as a missing path-style import, must still have no override and no
readable file.

`AssemblySource` exposes a shared borrow of its text and identifies its target,
`Target::LinuxX86_64`. The caller writes and builds assembly and launches binaries.
Native failures do not consume or change the report.

## Native builds

`compiler/build.casa` provides `NativeDriver::compile_binary`, which borrows an
`AssemblySource`, an output path, and ordered native library names. The default
driver is `/usr/bin/cc`. One invocation assembles and links with `-nostdlib`,
`-no-pie`, `-Wl,-e,_start`, and `-Wl,-z,noexecstack`. Tool diagnostics inherit
the caller's stderr. The adapter returns `Result[std::Unit BuildFailure]` with
`std::Unit::Value` on success. Write, launch, wait, nonzero exit, and signal
failures return to the caller. Only the forked child exits after an unsuccessful
`execve`.

The fixed Linux runtime code and data are embedded from `compiler/runtime.casa`.
Program-specific pools and bodies remain generated. Installed compilers need no
runtime asset from the checkout. `keep_asm` retains the complete `<output>.s` on
success and native failure, replacing an existing file at that explicit output
path. Ordinary builds leave `<output>.s` unchanged. Each ordinary build atomically
creates a private directory beside the output, writes its assembly there, and
removes the assembly and directory on write or native failure and on success.
The adapter writes directly from the borrowed assembly text without making a
complete copy of its contents.
Concurrent ordinary builds use separate assembly files, even with the same binary
output path. The compiler creates no intermediate object file.

The CLI passes the assembly product to the native driver and retains its report
until diagnostics have been presented. It does not coordinate compiler phases.

## Generated source attribution

Assembly includes ELF function types and sizes, plus DWARF line tables from
`.file` and `.loc` directives. The native binary retains these tables without
`--keep-asm`. For example, `addr2line -e program 0xADDRESS` resolves an instruction
address, and `objdump -d -l program` displays source lines with disassembly.

Casa function symbols start with `fn_` and static closure records start with
`closure_`. Both use the same encoding of the function's identity. ASCII
letters, digits, and underscores remain unchanged. Other characters use
`.DECIMAL.`, where `DECIMAL` is the Unicode code point. For example,
`Thing::say` becomes `fn_Thing.58..58.say` and `Thing__say` becomes
`fn_Thing__say`. If either symbol would conflict with a called extern function,
the backend adds `.internal_` after both prefixes and keeps the extern name.

Specialized function symbols start with `fn_.specialized_` and encode the complete
semantic identity, including the declaration name and type and constant bindings.
For example, `T=3:i64` becomes `T.61.3.58.i64`. This encoding is reversible.

The backend borrows the compilation's source store to convert byte offsets to
one-based lines and byte columns. File numbers follow deterministic first-use
order. Source markers become a parallel location table before instruction
selection, so they do not affect leaf eligibility or peephole matching. Expanded
leaf instructions retain their declaration's source, and subsequent caller
instructions restore the call site's source. A fused instruction uses the source
of its first input instruction. Operations that emit no instructions, including
those removed by optimization, have no line record.

Generated helpers without a source location and the fixed runtime use the
synthetic file `<casa-generated>`. Line tables map addresses to source locations.
They do not describe local variable storage. Return addresses and locals live on
`%rsp`, and generated functions and called runtime helpers carry call frame
information, so debuggers and profilers can unwind Casa frames. Values live
behind `%rbx`, which unwinders do not need.

Eligible Casa calls transfer up to four arguments and results through
`%r8` through `%r11`. Named calls and typed function-value calls share the
signature rule. Hidden aggregate result storage and larger signatures retain
the value-stack memory convention. Extern calls keep their platform ABI. See
[ADR-0180](adr/0180-native-call-frames-use-a-register-value-stack.md) for the
calling convention and its consequences.

## Source construction and semantic checking

`SourceProgram` owns declaration metadata and structured source bodies. Function
records contain signatures, variables, captures, and linkage metadata. Source
resolution elaborates names and declarations without checking function bodies.
Pending source and checked recipes belong to private work registries. Active
resolution, checking, and specialization frames own each body until they publish
the completed result. Recursive calls can read a reserved signature while the
body remains private to its frame.

Shared syntax retains unresolved struct, enum, trait, function, and
implementation-block headers, including member types, generic parameters,
derives, and signatures. It also retains body terms such as names, assignments,
closures, control forms, match arms, and f-string parts. Source construction
consumes these facts after constant elaboration. It resolves names and types,
checks duplicates, and creates field accessors. It lowers body terms into
operations in source order. A braced name becomes a struct literal when its
target is a struct. Otherwise it is a call followed by a closure. Trait default
bodies use the same body lowering and specialization paths.

`constant_eval.casa` executes complete parsed initializers and validates the
final stack and value type. It stops at the first failed term and resolves
references in encounter order through a source-builder callback. Source
construction owns annotation lookup, source-order visibility, declaration
commit, and failed constant identities. Evaluation reports diagnostics and
returns either a validated value or `None`, so the caller needs no execution
stack or diagnostic-count comparison.

Checking consumes structured source and produces semantic branches, loops,
match arms, and operations. Generic recipes and concrete instances share the
semantic vocabulary. Specialization substitutes types, ownership actions, and
call targets without checking source again. Pattern and loop bindings retain
source names for diagnostics and separate checked storage identities for layout.
Closure signatures receive the concrete argument and result types established
by checking.

Source construction lowers `for` to a loop that consumes each `next` result
through an `Option` match. This avoids a separate option binding and `unwrap`
call per element. The source-only yield assignment retains the payload's borrow
capability and updates an existing outer binding when present. Checking lowers
it to an ordinary assignment before specialization and backend planning.

`CheckedProgram` can be constructed only after all reachable bodies, signatures,
local and capture types, storage references, and dispatch targets are complete.
It also owns the selected copy behavior, value categories, and concrete drop
hooks for each used type. The backend consumes these facts without trait queries.
Commit moves reachable function declarations, root storage, and recursively
required struct and enum declarations into fresh maps. It releases source-name
and module lookup tables, visibility sets, trait indexes, semantic caches, and
unused declarations before backend emission. Shared layout queries still use
the `SymbolStore` type, with checking-only collections empty. Reports retain
the exact source text independently of this store.
Drop declarations needed by field layout survive even when no reachable cleanup
needs their bodies. Signature-only types retain their layout declarations without
computing unused semantic facts.
Rejected source retains diagnostics and editor facts but cannot produce backend input. Unreachable source still receives
type and structural checks. It retains source occurrences for editor queries,
without executable operands or ownership actions.

`body_builder.casa` keeps private checking work structured while literal types
and ownership moves are pending. Finalization transfers each branch, loop,
match arm, and nested literal directly into its semantic node. Flat
checked-operation views remain available through compatibility APIs used by
tests.

## Backend planning and emission

Scalar and aggregate programs use one backend entry. Physical instructions,
function plans, pools, selection, and spelling helpers are private to
`backend.casa`. A deterministic worklist
plans each reachable function from its structured body. Leaf planning consumes
typed semantic actions and their facts directly. Each function plan fixes
storage actions, frame size, ownership flags, cleanup, and concrete call targets
before instruction selection. Native calls share one request-owned ABI plan per
concrete extern function. Recursive calls refer to reserved identities.

Source checking validates extern declaration forms, `Copy` requirements, and
[unsafe](functions-and-lambdas.md#unsafe-boundaries) calls without ABI classification. The checked program retains concrete
extern signatures and declaration locations. Before lowering functions, the
Linux x86-64 planner classifies these signatures and fixes native argument and
result placement. Unsupported layouts return `Rejected` with diagnostics and
retained source context. Internal failures remain `CompilerFailure`, and neither
outcome publishes partial assembly. Analysis requires no native target.

Each completed function plan contains finalized frame and storage actions.
Selection validates local labels, storage slots, captures, calls, and literal
references, then renders the plan directly into private assembly text. It does
not retain a second buffer of rendered lines. Bounded leaf templates, native-call
plans, and symbol identities live until the request ends. Publication also checks
completed function definitions and static pool references. Final rendering consumes
static array and struct payloads after reference validation.
An invariant failure discards the private output. It never retries another backend.

## Verified source facts

Operation handlers record dependencies from the selected target and receiver
used to check the stack. `semantic_body.casa` owns source occurrences with
operation kinds, source payloads, and type hints. `document.casa` classifies
these occurrences and formats hover text while building the editor index.
The editor projection retains only source occurrences and presentation facts.
It traverses completed semantic bodies directly and releases all compiler
bodies before returning the index. Verified operation
identities are settled after literal checks and recursive call obligations.
A failed operation withholds facts that depend on its recovered stack. An
independent sibling branch, match arm, or function can still contribute verified
facts. Match arms start from the established subject facts. A failed arm withholds
facts after the join without suppressing independent sibling arms.
A return-signature error rejects assembly without erasing established calls.

## Ownership and callable summaries

Ownership checking keeps typed places with a resolved binding name and field
components. Origins distinguish access to a place from dependencies on an
input's ordinary or cleanup-observed origins. Each binding keeps both origin
sets and its diagnostic location in one record. Continuing branch completion
transfers results before checking LIFO cleanup and leaving the scope. Returns
attach cleanup to the exit and do not contribute to the continuing join.

Loop back-edges and `continue` validate stack shape, capability, origins,
callable targets, and binding ownership against the loop header. False conditions
and reachable `break` paths contribute to the exit join. Root block bindings
follow the same lexical cleanup rules as function locals. Match joins retain the
merged origins and callable targets even when their stack types do not change.

Each explicit return checks its declared stack effect. Both early returns and
fallthrough validate borrowed origins and restore owned captures for repeatable
closures. A payload-free enum variant establishes an empty origin set. Recursive
borrowed callable results retain conservative input origins when a recursive
summary is still active. Recursive callable returns retain dependencies and
symbolic callable arguments during source checking. Once the participating
functions publish their return equations, the checker unions possible targets
until the summaries stop growing. Each return position keeps its own target
set. Calls substitute their callable arguments into the stable summary.

Executing a callable whose recursive targets are pending leaves the owning body
provisional. Callable dependencies remain in the return-summary equations. The
checker repeats the affected component's symbolic checks as callable targets or
mutation summaries grow. Execution can add recursive call dependencies to that
component. Its bodies are accepted only after ownership checks pass against
stable summaries. Function diagnostics stay
separate from nested checks, and rechecking replaces provisional diagnostics and
dependent editor facts. Other callable-target completion preserves checked bodies
without checking their source again. Recursive borrowed results and explicit
function contracts retain conservative input origins.

Outermost publication releases callable return equations with the saved recheck
inputs. Resolved targets remain available for checked facts and later callers.
Nested components retain equations until their enclosing traversal finishes.
Callable reference identities do not depend on the number of retained equations.

Independent function-analysis queries create their own source snapshots. Session
consumers request completed declarations and borrow checked bodies without
managing body phase transitions.

Semantic operations own their assignment, move, and cleanup actions. Operations
that need none omit them. Specialization substitutes cleanup types within the
body, and backend lowering reads the actions directly. Pending moves from stack values remain private to the body checker
until it attaches them to their source operations. There is no ownership table
in `SymbolStore`.

## Editor queries

`AnalysisSnapshot::get_index` borrows the source index. Point queries use a
retained absolute file identity and byte offset. `find_semantic_tokens` takes
only the file identity and returns tokens for the whole file. Hover and definition
return `PointAnswer`: `Known`, `Absent`, or `Unavailable`. Completion and semantic
tokens return `ListAnswer`: `Complete`, `Incomplete`, or `Unavailable`.
References use the same availability variants in
`ReferenceAnswer`. Completion items retain candidate presentation, insertion
text, and the identifier replacement range. Reference results retain ranges,
the declaration identity, covered files, and whether rename requires workspace
coverage.

`find_candidates` also takes a trigger string for completion scopes.
`find_symbol_identity` returns the declaration identity at a file and byte offset.

An empty reference list can be complete. Invalid files and offsets are
unavailable. Returned values own their text and locations and survive snapshot
release. Convert locations with the originating report's retained sources.

Queries read retained source facts only. Named parameters retain their written
name ranges from parsing, including method receivers. Type substitution preserves
this attribution.
Parameter queries use these retained ranges, and generated parameters have no
source declaration. Established parameter declarations survive independent body
errors. Semantic checking retains each local binding's declaration range,
verified type, and lexical visibility while its scope is open. Resolved uses and
closure captures retain that declaration identity. The editor projects these
facts into definition, reference, hover, and completion results without matching
assignments or replaying scope markers. Root bindings, branches, loops, and
patterns use the same facts. Rejected operations withhold dependent bindings,
while independent verified declarations remain available.
Imported-file facts come from the import analysis, so completion there does not
offer the root's declarations.
References cover this compilation's root and loaded imports,
with sorted, deduplicated ranges and explicit declaration inclusion. Tokens are
sorted, non-overlapping, and restricted to the requested file. Source failures
preserve independent verified facts. Point availability tracks affected source
regions. Tokens track requested-file coverage. References conservatively report
compilation coverage for top-level symbols and body coverage for local bindings.
A damaged construct cannot contribute an invented operation fact. Lexical token
categories remain available after syntax rejection.

Parsing retains each written struct or enum name with the declaration it
resolved to. This covers signature, field, variant payload, receiver, binding, and
type-argument annotations, struct literals and patterns, and enum variant patterns.
A generic parameter that shadows a type name resolves to the parameter and adds no
type reference. These names answer definition and references without hover text.
An enum variant pattern, including the pattern of an `is` check, also retains its
variant name. That name answers definition, references, and the same
`Enum::Variant` hover as a variant expression.
Reference ranges exclude borrow sigils, module prefixes, and type arguments. A
qualified body name splits at its last `::`, so `Point` is the type in
`shapes::Point::norm`. In an associated name with explicit type arguments, such
as `Boxed[Item]::new`, lowering retains the member token location on the operation.
The type reference retains the receiver location separately. Projection uses
these recorded ranges for references and highlighting, including when comments
or newlines separate the arguments and member.
Type references use the same coverage and rename validation as other top-level symbols.

Trait names use the same type references. They cover trait bounds, supertraits,
`impl` headers, `derives` clauses, and trait-qualified calls such as `Tagged::tag`,
`Plain::Tagged::tag`, `Convert[i64]::convert`, and `&Token::Convert[i64]::convert`.
A checked generic call keeps no trait name, so resolution retains the written trait
segment of `Tagged::tag`. A qualified call resolves to a name such as
`Plain::Tagged::tag` whether its source spells `Plain::tag`, `Tagged::tag`, or
`Plain::Tagged::tag`. Projection selects the receiver or trait whose source name
matches the written segment before the member. When a call spells both, as in
`Plain::Tagged::tag`, the receiver segment has no type reference. Trait references
use the same coverage and rename validation as struct and enum references. Rename
also rejects a new type name that spells a builtin type, because trait positions
accept it.

`workspace.casa` aggregates owned answers across fresh snapshots, retains exact
source revisions, and validates proposed rename bindings through reanalysis.
Workspace discovery and LSP document versions stay outside the compiler products.
The LSP stores `AnalysisSnapshot` values and one `AnalysisCache` per open
document. Local queries use the stored snapshot while `is_current` holds.
Position-based queries convert through
the snapshot's retained sources and return owned answers. The caller must check
document versions before applying results to newer text.

See [the product tests](../tests/compiler/test_products.casa) for independent
requests, source rejection, retained reports, and native output.
