# Casa

Casa is a self-hosted programming language and compiler. Its glossary captures project-specific terms that prevent documentation drift.

## Standard library

**Borrowed sequence view**:
A `Slice[T]` that provides shared access to a checked runtime-length range of
contiguous elements. Arrays and lists provide `Slice[T]`, and `Bytes` provides
`Slice[u8]`. The view retains the source owner's lifetime and owns no elements.
_Avoid_: List slice, owned slice

**Unit**:
A value with one possible state, constructed with `std::Unit::Value`. A
`Result[std::Unit E]` represents a fallible operation without a success payload.
An `Option[std::Unit]` reports whether an operation without a success payload
applies, such as swapping two valid list indices.
Unit is an ordinary value and remains distinct from an empty output stack.
_Avoid_: Void, empty result, zero-sized value

**Shared value**:
One immutable heap value owned by every `Shared[T]` handle that refers to it.
Cloning a handle shares the value without cloning `T`, and the last handle
destroys it. Comparison, hashing, and display use the shared value.
_Avoid_: Shared borrow, Rc, shared pointer

**OS byte value**:
An owned `Bytes` value from a Linux interface that does not guarantee UTF-8. It
preserves the exact bytes until code validates them as text or borrows them as a
**C string view**.
_Avoid_: OS string, native string, OsString

**C string view**:
A `$cstr` is a non-owning, lifetime-bound view of NUL-terminated bytes for
foreign calls and Linux system calls. It makes no UTF-8 claim.
_Avoid_: C text, owned C string

**Linux path argument**:
A **C string view** supplied to a filesystem operation. Validated text and
NUL-free **OS byte values** can both provide the view.
_Avoid_: Path, OsString, raw path

**IoError**:
The error enum used by checked file and directory operations. It maps errno values to named variants (`NotFound`, `PermissionDenied`, `AlreadyExists`, `IsDirectory`, `NotDirectory`, `BadFd`, `NotEmpty`, `Other(i64)`).
_Avoid_: FileError, DirError, OsError

**os module**:
The standard-library module (`lib/os.casa`) for file I/O, directory operations, environment lookup, text path utilities, and file metadata (`FileStat`).
_Avoid_: assuming every OS wrapper belongs to this module

**FileStat**:
A struct returned by `os::file::stat` containing file metadata fields (`size`, `mode`, `mtime`, `atime`, `ctime` as raw integers) with helper methods for type checks (`is_dir`, `is_file`, `is_symlink`) and owner mode-bit checks (`is_owner_readable`, `is_owner_writable`, `is_owner_executable`). The owner checks do not report whether the current process has access.
_Avoid_: stat buffer, metadata tuple

## Language

### Design identity

**Composition-first programming**:
Casa programs are built primarily by composing small, statically typed functions through the value stack. New features should strengthen that style without sacrificing a minimal language or fast compilation.
_Avoid_: General-purpose feature parity, syntax-first design

**Root-owned runtime state**:
Application state constructed during root-body execution and held by an
ordinary owner. Named functions receive it through explicit parameters, while
root closures may capture it.
_Avoid_: Runtime global, program-lifetime singleton

**Named constant**:
A declaration that names a compile-time value, distinct from a runtime binding
or a symbolic generic constant parameter.
_Avoid_: Immutable global, compile-time variable

**Constant block**:
A bounded postfix expression that produces one named constant value using
primitive operators and stack intrinsics without executing user functions.
_Avoid_: Compile-time function, arbitrary compile-time code

**Constant parameter**:
A generic parameter whose argument is an integer, boolean, or character value
and contributes to the identity of an instantiation. It remains symbolic in
generic code until concrete specialization.
_Avoid_: Named constant declaration, type variable

### Control flow

**Early-exit conditional**:
An `if condition else body fi` form without `then`. The `else` body must end
the path, and the condition bindings remain available until the end of the
enclosing body.
_Avoid_: Guard, guard let, let-else

### Compiler architecture

**Functional compiler pass**:
A compiler phase that takes its context as explicit input and returns its output, diagnostics, and updated context explicitly while keeping mutation local to phase-internal builders.
_Avoid_: Pure compiler rewrite, immutable compiler

**Typecheck result**:
The owned output of typechecking: symbols, checked root and function bodies, diagnostics, verified-operation facts, and the global stack effect.
_Avoid_: Hidden typechecker side effects, global typechecker state

**Operation semantics**:
The phase-independent meaning of a resolved operation: its typed-stack transition, canonical rewrite or dispatch target, and declaration, type, or trait dependencies.
_Avoid_: Typechecker-only operation meaning, selective-import simulation

**Lex result**:
The explicit output of lexing: a structurally usable token stream plus any recoverable lexical diagnostics.
_Avoid_: File read result, generic token pass result

**Pass result**:
A phase-specific compiler output struct used only when a phase has multiple meaningful outputs.
_Avoid_: Generic pass wrapper, single-field result

**Compiler dependency**:
An explicit state value returned from a compiler pass when later passes need that state, instead of passing a phase-owned object across boundaries.
_Avoid_: Leaking parser object, omnibus context

**Compiler source store**:
The compiler dependency mapping file paths to the exact source text used by a compilation, including imported files and in-memory document overrides.
_Avoid_: global source cache, diagnostics cache

**Compilation snapshot**:
The exact source contents and compiler results owned by one syntax, analysis, or assembly request.
_Avoid_: Shared compiler session, mutable document cache

**Checked program**:
A complete semantic representation whose source checking, ownership validation, concrete specialization, and trait dispatch have finished. Physical storage and native-call planning belong to the backend.
_Avoid_: Partial analysis product, backend layout

**Editor index**:
The source-oriented facts of one compilation used to answer editor queries.
_Avoid_: Checked operations, declaration-store snapshot

**Parse-and-resolve boundary**:
The private compiler boundary that keeps parser state internal and returns a source program plus diagnostics for semantic checking. It also returns the import resolutions it used.
_Avoid_: Parser result, resolver-owned parser

**Compiler diagnostics schema**:
The data-only representation and flow for compiler diagnostics across lexer, parser, typechecker, and later phases. Each phase owns recovery. Callers decide whether usable output permits the next phase.
_Avoid_: Typechecker-only diagnostics refactor, phase-local error schema

**Analysis snapshot**:
The independent result of one analysis request. It owns a report with exact source text and diagnostics, plus an editor index with verified source facts. Its import resolutions let a caller check that it is still current.
_Avoid_: Shared compiler session, analysis result, global compiler result

**Import analysis**:
The parsed, checked, and indexed state of the modules one root imports, built without the root's declarations. Analysis checks the root over a copy of it.
_Avoid_: Import closure, module cache

**Analysis cache**:
A caller-owned value that keeps one import analysis for later analyses of the same root. Reuse requires unchanged inputs and never changes a published snapshot.
_Avoid_: Shared compiler session, document cache

**Array literal**:
A bracket-delimited list of values (`[1, 2, 3]`, `["a", "b"]`, `[[1], [2]]`, `[&my_fn]`) that produces an independent owned `array[T N]`, where the element count `N` is part of the type. Elements may be primitive literals, enum variants, nested array literals, function references, lambda expressions, or struct literals. Storage placement and behavior-preserving sharing remain compiler decisions.
_Avoid_: Static array, const array, inline array

**Text view**:
A `str` value that provides immutable UTF-8 access without owning or freeing its storage. String literals are static text views. `String.as_str` borrows owned text as a text view without allocation.
_Avoid_: Immutable string, owned str

**Owned text**:
A non-`Copy` `String` value that owns growable UTF-8 storage, moves by default, and releases dynamic storage during destruction.
_Avoid_: StringBuilder, growable str

### Type representation

**Type AST**:
The compiler-owned structural representation of a Casa type after parsing.
_Avoid_: Type string, source type text

**Source type syntax**:
The user-written type expression before the parser converts it into the **Type AST**.
_Avoid_: Type annotation metadata, internal type string

**Fully parameterized type**:
A generic type where all type parameters are specified, either as concrete types or as declared type variables. `Option[i64]` and `Option[T]` (where `T` is declared) are fully parameterized. Bare `Option` is not.
_Avoid_: Raw type, unparameterized generic

**Unresolved type variable**:
A `Type::TypeVar` node in the **Type AST** that has not yet been bound to a concrete type during type inference. The type unifier treats types containing unresolved type variables as flexible. Fully resolved types must match structurally.
_Avoid_: Unknown type, type placeholder

**Type placeholder**:
A `Type::Placeholder` represents an input or value whose type the checker must infer, or a value supplied during error recovery. Both `Type::Placeholder` and `Type::Unknown` match any type during unification. The compiler uses `Type::Unknown` for declarations without an assigned type and for invalid source types. A stack underflow produces `Type::Missing`, which does not match arbitrary types.

**Extern struct**:
An aggregate declared with `extern struct` whose field order, alignment, padding,
and size follow the x86-64 System V C ABI. It can cross an extern call by value.
Parameters require `Copy`, and returns are owned values.
_Avoid_: repr(C) struct, ordinary struct, packed struct

**Ordinary struct**:
An aggregate declared with `struct`. Its layout and storage are compiler-owned
and can change between compiler versions. A physical match with a C declaration
in one build is not an ABI contract.
_Avoid_: native struct, internal struct, C-layout struct

### Documentation terminology

**Documentation glossary**:
The project-specific vocabulary in this file for concepts whose names must stay stable across docs, code review, and issues.
_Avoid_: Language keyword reference, complete syntax catalog

**Operand order**:
The Casa rule that maps consumed stack values to operation operands. Binary symbolic operators use source order, with the topmost value as the right operand. Named functions and receiver methods take their first argument from the top.
_Avoid_: Evaluation order, precedence

**Stack effect**:
The type-only input and output shape of the Casa value stack for a function, operator, intrinsic, or expression.
_Avoid_: Function signature, operator signature

**Function type**:
The `fn[...]` type form whose brackets contain a **Stack effect**.
_Avoid_: Function signature

**Function signature**:
The written `fn` header that gives a function's name, type variables, parameter names and types, and return types without its body.
_Avoid_: Function declaration

**Method signature**:
The written `fn` header inside an `impl` or `trait` block that gives a method's name, type variables, parameter names and types, and return types without its body.
_Avoid_: Method declaration

**Function definition**:
A **Function signature** together with its body.
_Avoid_: Function signature

**Method definition**:
A **Method signature** together with its body.
_Avoid_: Method signature

### Traits

**Trait method requirement**:
A bodyless `fn` line in a `trait` block that an implementing type must satisfy.
_Avoid_: Required method signature

**Default method definition**:
A method body in a `trait` block that is available when a type implements trait and does not provide its own **Method definition**.
_Avoid_: Default method signature

**Implements trait**:
A type explicitly implements a trait with `impl Type: Trait`, and its available methods satisfy every required **Stack effect**.
_Avoid_: Accidental implementation from matching method names

**Language trait method**:
A method that a reserved language-integrated trait must provide with a compiler-validated **Stack effect**. Name its role directly, such as operator method or formatting method.

**Trait implementation rules**:
The rules that control where a trait implementation may be declared and reject duplicate or overlapping implementations.

**Derived trait implementation**:
A complete compiler-recorded conformance requested with `derives Clone`,
`Copy`, `Eq`, `Ord`, or `Hashable`. It uses structural operation kinds and
cannot merge with an overlapping explicit implementation.
_Avoid_: Synthetic derive function, partial derived fallback

**Borrowed value**:
The live `T` accessed through a shared `$T` or exclusive `mut$T` borrow.

**Safety comment**:
A `# SAFETY:` comment immediately before an [unsafe](docs/functions-and-lambdas.md#unsafe-boundaries) block or `unsafe fn`. A
block comment states the concrete invariants that make its unchecked operations
valid. A function comment states the caller contract.
_Avoid_: Operation description, generic `unsafe` warning

**Compiler-called cleanup method**:
The reserved inherent `drop` method that the compiler calls during destruction and source code cannot call directly.

### Bootstrap

**Stable Casa release**:
An official, non-prerelease Casa version that distributes the `casac` compiler for general use.
_Avoid_: Bootstrap release, Stable bootstrap compiler (as a release identity)

**Bootstrap compiler**:
The `casac` binary used to compile the compiler source on a branch. This is a CI role, normally filled by a **Stable Casa release**.
_Avoid_: Temporary compiler, release compiler

**Branch compiler**:
The `casac` binary built from the current branch by the **Bootstrap compiler**.
_Avoid_: Stage compiler

**Fixed point**:
The state where recompiling the compiler with itself produces equivalent assembly output.
_Avoid_: Idempotence

**Temporary compiler release**:
An exceptional prerelease `casac` asset used only to unblock CI during staged bootstrap repair.
_Avoid_: CI bootstrap path, normal release

**Staged bootstrap repair**:
A sequence of changes that restores compatibility with the latest stable **Bootstrap compiler** after a branch crosses the compatibility line.
_Avoid_: Permanent temporary release

**Bootstrap override**:
An explicit CI exception that permits a **Temporary compiler release** during **Staged bootstrap repair**.
_Avoid_: Hidden fallback, alternate bootstrap path

**bootstrap-override label**:
The pull request label that makes a **Bootstrap override** visible and intentional.
_Avoid_: Override flag, magic branch

**casa-release.env**:
The tracked environment file that names the stable Casa release used as the **Bootstrap compiler**.
_Avoid_: Duplicated workflow tag, repository variable

**Bootstrap policy check**:
The CI check that rejects prerelease or temporary **Bootstrap compiler** tags unless a **Bootstrap override** is present.
_Avoid_: Release lint, tag lint

## Relationships

- An **OS byte value** becomes owned text only through explicit UTF-8 validation and copying.
- Filesystem operations accept one **Linux path argument** representation. Text
  and byte storage lend that **C string view** only after interior-NUL validation.
- **Source type syntax** is parsed into the **Type AST** before compiler analysis.
- Compiler analysis should operate on the **Type AST**, not reparsed or reformatted type strings.
- Generic types must be **Fully parameterized types** at all compiler boundaries. Bare generic names are not valid type expressions.
- The type unifier treats types containing **Unresolved type variables** as flexible. Fully resolved types must match structurally.
- Whether a type is "still flexible" is determined by the presence of `Type::TypeVar` nodes, not by checking whether the base name is a known enum or struct.
- A **Functional compiler pass** may use local mutation internally, but pass boundaries should make compiler context and diagnostics explicit.
- Within a **Functional compiler pass**, diagnostics collection belongs to the phase-owned implementation. Nested helpers report through that owner instead of compiler-global state.
- A **Pass result** should be introduced only when the compiler phase returns more than one meaningful output. Single-output phases should return the value directly.
- A **Pass result** names its phase outputs directly. A generic result abstraction requires repeated identical pass semantics that reduce caller knowledge.
- A **Lex result** always contains tokens. File loading remains a separate fallible OS operation returning **IoError**.
- A **Compiler dependency** should be returned as its own value only when a later boundary uses it now. Unused phase-private state should stay private until needed.
- The **Compiler source store** is separate from the **Compiler diagnostics schema**. Diagnostics carry locations, while reporting adapters use the store to resolve source text.
- Each evaluation of an **Array literal** has independent owned-value semantics. The compiler may share or statically emit backing data when mutation and destruction still behave independently. Raw address equality is a representation detail.
- **Root-owned runtime state** follows ordinary move, borrow, and LIFO destruction rules. Imports do not construct it.
- A **Text view** never releases storage. An **Owned text** value releases its storage exactly once.
- Converting **Owned text** to a **Text view** borrows without allocation. Converting a **Text view** to **Owned text** allocates and copies.
- The **Documentation glossary** names project concepts that prevent drift. Language keywords and ordinary programming concepts belong in reference docs.
- Function and method headers use **Function signature** and **Method signature**. **Stack effect** describes the type-only stack contract. **Operand order** explains how stack values map to operands.
- Method references use a **Method signature** with named parameters and outputs. Operators and function values use **Stack effect** notation when names are not needed.
- **Stack effect** contains types and optional type bounds only. Semantic operand names belong in concise prose only when they add information not derivable from the types.
- In **Stack effect** notation, input types are listed from topmost consumed value downward. Output types are listed in push order, so the last output type becomes topmost after the operation.
- `i64 str -> bool char` means `i64` is consumed from the top of the stack, `str` is consumed below it, `bool` is pushed first, and `char` is pushed last/topmost.
- `None` in **Stack effect** notation means no stack values, not a Casa type and not `Option::None`.
- **Stack effect** notation should write `None -> T` for no inputs and `T -> None` for no outputs.
- Generic bounds appear before the **Stack effect**, such as `[T: Display] T -> None`. Bounds are constraints, not stack values.
- Multiple bounds on one type variable use `+`, such as `[T: Copy + Display]`. Every listed bound is required and their order has no semantic meaning.
- An owned binding is definitely available at a control-flow join only when every continuing incoming path owns or reinitialized it. Terminating paths do not participate.
- Patterns compose recursively in enum payloads and struct fields. Match arm alternatives use `|`, bind the same names and types, and share one guard and body. Coverage tracks nested combinations across unguarded alternatives.
- Pattern payload bindings follow the subject capability. A successful `if … is` conditionally moves non-`Copy` payloads from an owned subject, while shared and exclusive subjects produce matching borrows. Failed checks retain the complete subject, and `Copy` payload bindings do not consume it.
- An **Early-exit conditional** keeps the same payload ownership rules. Its bindings are unavailable in the `else` body, and the owned subject stays available there.
- `ptr` is a nullable, non-owning, `Copy` raw address. Existing load/store intrinsics and pointer arithmetic require [unsafe](docs/functions-and-lambdas.md#unsafe-boundaries). Only explicit `ptr::as_ref[T]` and `ptr::as_mut[T]` form typed borrows.
- An inherent method wins over defaults from explicitly implemented traits. Without one, more than one applicable default-method declaration is a compile-time ambiguity rather than a declaration-order choice.
- A trait implementation may be declared only by the module defining the type or the trait. Duplicate and overlapping implementations are rejected without specialization.
- First-class function values are monomorphic. A generic named function reference supplies all type arguments explicitly, such as `&id[i64]`. Direct generic calls still infer them.
- Every closure is repeatable. Invoking it may consume explicit arguments but may not leave a captured non-`Copy` owner consumed. Casa has no single-use function type.
- Standard `Copy` is a methodless marker extending Clone. It may be used implicitly and never allocates or calls user code. A user-defined aggregate can implement it only with `derives Copy`. The compiler validates its raw value representation, fields or payloads, borrows, owned indirection, and destruction, then supplies structural Clone behavior. Compiler-provided implementations for eligible built-in types remain unchanged.
- A type with custom duplication implements Clone and remains non-Copy. A non-Copy type may use `derives Clone` for structural duplication. Generated aggregate Clone calls field Clone methods and preserves stored shared borrows with their origins, while implicit Copy remains allocation-free.
- Reserved language-integrated traits use minimum compiler-validated **Language trait method** contracts while allowing additional default methods and supertraits. Primitive arithmetic and comparison operators remain available without importing those declarations.
- `!=` lowers to the active equality trait's `ne` operator method. The standard default negates `eq`. Overrides must preserve that semantic inverse.
- PartialEq owns the shared `eq` and `ne` operator methods. Eq extends PartialEq to declare lawful total equality. The compiler validates Eq's effective inherited shape, and `derives Eq` implements both traits.
- PartialOrd owns `partial_cmp` and the `lt`, `le`, `gt`, and `ge` operator methods. Ord extends PartialOrd and Eq, adds `cmp`, and provides the inherited `partial_cmp` default. The compiler validates the complete effective inherited shape.
- `Clone` is an explicit, infallible trait operation that may allocate or run user code. Allocation failure terminates. Stack operations and implicit reuse never invoke it.
- `Clone` is declared in `std`, not injected by the compiler. The compiler recognizes its canonical identity for explicit `derives Clone` generation and for the structural Clone behavior required by canonical standard `Copy`. It generates no other Clone bodies.
- `array[T N]` owns exactly `N` elements, stores no length word, implements `Copy` when `T: Copy`, and implements `Clone` when `T: Clone`. A runtime-length range is a separate borrowed view, and `List[T]` remains the growable sequence.
- Standard value owners implement `Clone` when their owned contents do. Identity-bearing resources and exclusive borrows do not receive automatic implementations.
- Structs and enums may request a **Derived trait implementation** for Clone, Copy, Eq, Ord, and Hashable. Derivation is conditional on the requirements of stored fields and payloads. Derived Clone never implies Copy.
- A **Derived trait implementation** is complete. An explicit implementation cannot overlap any conformance or method that the derive request supplies, including one concrete specialization of a conditional generic derive. Casa does not merge or specialize derived implementations.
- Custom equality, ordering, hashing, or duplication uses complete explicit implementations for the affected traits. Standard trait default methods remain available.
- A lawful Hashable implementation gives equal values the same hash and returns the same hash while equality-relevant state is unchanged. Unequal values may collide, and exact hash values have no stability guarantee across processes, builds, releases, or targets.
- Map and Set preserve correctness under hash collisions by comparing keys with Eq. Their traversal order is unspecified, and the unkeyed standard hashes do not provide adversarial collision resistance.
- Finite recursive owned types may derive Clone. Trait implementation checking resolves recursive obligations as one dependency cycle. Runtime cloning traverses and may allocate for the complete structure.
- Finite recursive owned types may also derive Eq, Ord, and Hashable through cycle-aware trait implementation checking. Generated operations recursively traverse finite payloads.
- Recursive destruction, including ownership through closure captures, uses bounded return-stack space at any depth and preserves the order of the **Compiler-called cleanup method** and reverse-field destruction. Recursion through a user-written cleanup method, including a standard collection that holds the children, stays on the return stack.
- `Ordering` is the ordinary standard enum `Less`, `Equal`, `Greater`. It is compiler-validated only when generated Ord behavior needs it. Option remains ordinary library code.
- Standard Ordering initially derives Eq and Copy, but not Ord or Hashable.
- A subtrait may provide a matching default body for an inherited bodyless requirement. Ord uses this to adapt `cmp` into PartialOrd's `partial_cmp` without compiler knowledge of Option.
- Trait inheritance must be acyclic. Direct and indirect cycles are rejected before inherited methods or trait satisfaction is computed.
- Diamond inheritance deduplicates a shared ancestor's methods by declaration identity. Only distinct competing defaults are ambiguous.
- Implementing a subtrait satisfies every transitive supertrait once inherited requirements are met. An explicit supertrait implementation is reused rather than duplicated.
- A trait declaration is rejected when distinct inherited methods share a name but have incompatible stack effects. Casa does not overload methods.
- One inherited default method satisfies every compatible bodyless requirement. Zero bodies require an implementation and multiple distinct bodies require an override.
- A type may implement multiple distinct instantiations of one generic trait. The **Trait implementation rules** identify implementations by receiver type and fully instantiated trait.
- Ambiguous trait implementation method calls use postfix trait qualification such as `token Convert[i64]::convert`. Return types never drive overload resolution.
- Ambiguous trait implementation method pointers fully qualify receiver and trait, such as `&Token::Convert[i64]::convert`. Unambiguous pointers retain `&Token::method`.
- Inside a trait default, an unqualified call to one of that trait's methods resolves within the same instantiated trait implementation. Another trait requires explicit qualification.
- Borrow checking distinguishes statically disjoint named struct fields, while dynamic indexes and other unproven projections conservatively overlap.
- A `self:mut$T` receiver exclusively borrows the complete object according to its public stack effect. Method bodies do not produce narrower inferred field effects.
- A safe function may return multiple exclusive borrows when its body proves them disjoint. Callers may rely on that non-aliasing contract.
- Borrows returned through an opaque function keep each complete source input loaned until all derived outputs expire. Body-derived field paths are not part of public function types.
- An available `mut$T` implicitly reborrows as `$T` in any shared typed context, suspending exclusive use until the shared reborrow expires. The reverse conversion is forbidden.
- A shared `$T` borrow permits no safe mutation of its reachable owned storage. Casa initially has no interior-mutability container or exception.
- `unsafe` raw access must preserve all live borrow invariants. Violating lifetime, validity, or aliasing requirements is undefined behavior and receives no runtime check.
- A typed borrow formed from `ptr` may escape only when tied conservatively to existing borrowed inputs. Raw pointers never invent an originless returned lifetime.
- An escaping `mut$T` formed from `ptr` requires an exclusive `mut$` input origin. `unsafe` code cannot upgrade a shared input into mutable access.
- An owner cannot move, be replaced, or be destroyed while any derived borrow remains live. Casa does not automatically pin owners or transfer loans across moves.
- Safe code cannot construct an owner containing a borrow into itself. Use offsets or on-demand views instead of pinning and staged initialization.
- `$T` and `mut$T` are always non-null live references. Absence uses ordinary enums such as stdlib `Option`, without compiler special-casing.
- Equality, ordering, hashing, and display on a borrow use the **Borrowed value**'s traits rather than observing its address. Raw `ptr` equality remains address equality.
- Shared `$T` can be duplicated with `dup` and `over`, but it does not satisfy `Copy` or `Clone`. When `T: Clone`, `$T.clone` calls the **Borrowed value** implementation and returns an owned `T`.
- Method availability follows receiver capability uniformly: `self:T` requires ownership, `self:$T` accepts owned/shared/exclusive access, and `self:mut$T` accepts owned/exclusive access.
- `mut$T` is affine and not Copy. When `T: Clone`, `mut$T.clone` calls the **Borrowed value** implementation through a temporary shared reborrow and returns an owned `T`.
- `ptr::from_ref` safely obtains `ptr` from `$T`. Owned and exclusive values may reborrow, and no separate `from_mut` exists because raw pointers have no mutability.
- Standalone structs and payload enums of at most 4096 bytes use automatic storage across calls, including affine owners. Larger affine bodies retain heap storage. Results use caller-owned destinations. Recursive edges, indirect owned fields, closure captures, and raw-owner escapes retain independent heap storage.
- `unsafe` `ptr::into_raw` transfers a heap-indirect owner to an independently owned allocation, and `ptr::from_raw[T]` reconstructs that owner when the caller proves the address is the complete live allocation and has no other owner. Automatic aggregates move out of the allocation and release its backing without destroying their fields.
- `unsafe` `ptr::read[T]` moves ownership out of initialized typed storage and leaves it uninitialized. `ptr::write[T]` moves ownership into uninitialized typed storage. Their caller maintains validity and initialization state.
- `unsafe` raw storage uses `u64 alloc -> ptr` and `ptr free -> None`. `free` releases bytes only and never replaces typed destruction.
- `0 alloc` returns `ptr::null`, `ptr::null free` is a no-op, and every positive allocation returns non-null or terminates.
- Casa targets only x86-64 and has no `usize` or `isize`. In-memory sizes and indexes use `u64`, while signed offsets use `i64`.
- `size_of[T] -> u64` is a safe compile-time query for padded inline storage size, enabling dense generic containers without compiler-known collection layouts.
- Ordinary aggregate layout has no stable ABI or persistence contract. `size_of[T]` describes only the current compiler's x86-64 layout.
- `size_of[T]` is the only initial layout query. Casa has no `align_of`, `offset_of`, packed-layout, or explicit-alignment surface without a concrete need.
- Every inhabited concrete type has `size_of[T] >= 1`. Empty structs occupy one byte so generic storage has no zero-sized-value exceptions.
- Enum declarations require at least one variant. Empty enums are rejected rather than acting as an implicit `Never` type.
- `unsafe` raw pointer `+` and `-` use `u64` byte offsets within one live allocation or its one-past address. Casa has no pointer-pointer subtraction.
- Raw `load8` through `load64` and matching stores use their exact unsigned integer widths. Other typed values use `unsafe` `ptr::read[T]` and `ptr::write[T]`.
- Fixed-width raw integer loads and stores allow unaligned addresses on x86-64 but still require every accessed byte to be valid. Typed raw operations retain natural alignment.
- Multibyte raw integer loads and stores use explicit x86-64 little-endian byte order. Other protocol orders require library conversion.
- `memcpy` remains an ordinary `unsafe` stdlib function for non-overlapping initialized byte regions. Typed ownership moves do not use raw byte copying.
- The compiler intrinsic `copy` has `[T: Copy] $T -> T`, materializing an owned allocation-free copy of the **Borrowed value** without invoking Clone.
- Aggregate padding is unspecified and may be uninitialized. Safe operations use fields, and `size_of[T]` does not make padding readable byte data.
- `unsafe` `ptr::read[T]` requires an already valid initialized `T`. Invalid booleans, Unicode scalars, enum tags, borrows, or owners cause undefined behavior rather than runtime validation.
- Character conversion uses safe `character.codepoint` and stdlib `char::from_codepoint -> Option[char]`. Only the validating wrapper knows `Option`, while the compiler supplies narrow lossless and `unsafe` unchecked code-point primitives.
- Floating-point types use the canonical names `f32` and `f64`. `float` is removed without an alias, and both widths retain IEEE NaN, infinity, and partial-comparison semantics.
- Floating-point literals are context-typed as `f32` or `f64`, default to `f64`, round directly to their target width, and have no suffix syntax initially.
- `f32` and `f64` expose safe, allocation-free `from_bits` and `to_bits` primitives using width-matched unsigned integers. These preserve representation and are not numeric casts.
- Numeric conversion names expose their loss contract: `from` is universally exact, `try_from` succeeds only for an exactly representable value, `round_from` permits IEEE floating-point rounding, and integer-only `wrapping_from` keeps low bits.
- Float `+`, `-`, `*`, and `/` require equal widths and retain that width. Division follows IEEE behavior, mixed widths are rejected, and `%` remains integer-only.
- Floating-point execution fixes rounding to nearest with ties-to-even, preserves subnormals and signed zero, and initially forbids reassociation, silent fused operations, ambient rounding modes, and fast-math assumptions.
- Floating-point literals use decimal-point or exponent notation, require digits on both sides of a decimal point, and add no hexadecimal, suffix, NaN, or infinity syntax.
- Safe `Target::trunc_from` converts floats to integers by truncating toward zero and terminates on invalid or out-of-range inputs. Stdlib validation builds exact `try_from -> Option[Target]` without compiler knowledge of Option.
- Initial stdlib floats expose special values, classification, absolute value, and basic rounding only.
- Float parsing is locale-independent and returns ordinary Option. Formatting emits shortest same-width round-trippable decimal text, preserves negative zero, and canonicalizes special-value spellings without preserving NaN payloads.
- Custom destruction is the reserved inherent `drop` method, not a trait implementation. It is compiler-invoked, cannot be called directly, and makes the type non-`Copy`.
- Borrow types use prefix sigils: `T` is owned, `$T` is shared, and `mut$T` is exclusive. Receivers use `self:T`, `self:$T`, and `self:mut$T` respectively.
- Each returned borrow uses the sources inferred for that output from the checked body. Named calls and inferred function values retain these summaries. Explicit `fn[...]` contracts and abstract trait requirements use all compatible inputs. Casa exposes no named lifetime syntax.
- Only constrained type variables appear in the bounds prefix. Unbounded type variables that appear in stack types are not repeated there.
- Unbounded type variables should not use a bracket prefix in **Stack effect** notation. Write `T -> T T`, not `[T] T -> T T`.
- A **Function type** contains a **Stack effect** inside `fn[...]`. The whole `fn[...]` form is not called a signature.
- Lambda docs should use **Function type** for the lambda's type and **Stack effect** for what the lambda consumes and produces.
- Existing diagnostic names such as `SIGNATURE_MISMATCH` may remain until an internal rename, but explanatory prose should describe declared and inferred **Stack effects**.
- In normal calls, the topmost stack value maps to the first argument. Avoid describing this as "rightmost" because stack values may have existed before the immediate call expression.
- Binary symbolic operators use the same **Stack effect** notation as other operations. Their **Operand order** maps the topmost consumed value to the right operand. `a b <` means `a < b`, and `a b -` means `a - b`.
- Comparison operators dispatch with the left operand as the receiver. `a b <` calls `lt` with `a` as `self` and `b` as `other`. Named method calls retain topmost-first parameter consumption.
- A **Function signature** excludes the body. A **Function definition** includes the body.
- A **Method signature** excludes the body. A **Method definition** includes the body.
- A **Trait method requirement** is satisfied by a matching method name and **Stack effect** on a type that explicitly implements the trait.
- A **Default method definition** belongs to the trait and is available to types that implement trait while omitting their own **Method definition**.
- A type implements a user-defined trait only through `impl Type: Trait`. Matching methods alone do not declare an implementation.
- A **Function signature** describes written source only, not compiler-injected hidden parameters.
- A **Stable Casa release** may provide the `casac` binary that serves as the **Bootstrap compiler**. The role does not define the release.
- A **Bootstrap compiler** builds exactly one **Branch compiler** at the start of CI.
- A **Branch compiler** must self-compile and reach a **Fixed point** before the branch is considered releasable.
- A **Temporary compiler release** must not replace the **Bootstrap compiler** as the normal PR CI input.
- A **Temporary compiler release** is valid only as part of **Staged bootstrap repair** with explicit cleanup back to a stable **Bootstrap compiler**.
- A **Bootstrap override** must be visible in CI and must not be enabled by default.
- A **bootstrap-override label** is the only normal way to enable a **Bootstrap override** on a pull request.
- **casa-release.env** is the single tracked source for the **Bootstrap compiler** release tag used by CI.
- The **Bootstrap policy check** validates both the **casa-release.env** tag name and GitHub release metadata.
- The **os module** provides filesystem and environment APIs. The `std` module also provides process and output syscall wrappers.
- Checked file and directory operations return `Result[T IoError]`. Low-level file wrappers return raw syscall results.
- **FileStat** is returned by `os::file::stat` and provides both raw metadata fields and convenience query methods.
- `os::env::get` returns `Option[Bytes]`, not `Result`. A missing environment variable represents absence rather than an error. A present Linux value is not guaranteed to be UTF-8.
