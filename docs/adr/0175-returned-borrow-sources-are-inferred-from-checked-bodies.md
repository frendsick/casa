# Returned-borrow sources are inferred from checked bodies

Casa infers a source summary for each output from the checked function body.
The summary includes every returning path, including early returns. An aggregate
output keeps the union of the dependencies of its contents. Separate outputs
have separate summaries. This amends
[ADR-0013](0013-affine-ownership-with-automatic-storage.md),
[ADR-0046](0046-returned-borrows-use-all-compatible-inputs.md), and
[ADR-0052](0052-borrow-origins-propagate-through-all-aggregates.md).

Named calls and function values with inferred types retain these summaries.
Moving a function value or selecting between function values preserves every
possible source. The relationship does not depend on optimization or inlining.
Generic bodies are checked symbolically. Calls substitute input origin and
cleanup dependencies into the cached summary. A bare type parameter preserves
an inferred borrow type as well as its origins.
Copied borrow payloads retain their stored sources. Borrowing an owned field,
including a function field, also retains the storage that contains it. Borrowed
pattern bindings keep the original source owners when their local scope ends.

A general, explicitly written `fn[...]` contract erases this precision. Calls
through that contract use all compatible inputs, including borrowed payloads
and capture dependencies. A known target does not recover the erased summary.
Calls checked only against a trait requirement use its conservative contract.
A known concrete implementation can use its checked body. Inference through
arbitrary higher-order contracts is outside this decision.

Recursive call cycles retain conservative sources. This avoids making a
borrowing contract depend on which declaration the checker visits first.
Narrower recursive relationships require a separate proof mechanism before
callers can rely on them. Loops that change symbolic input or cleanup
dependencies also retain the full contract, including possible callback captures.

Source inference selects complete input owners. It does not expose fields or
regions across a call, so [ADR-0108](0108-opaque-returned-borrows-keep-the-complete-input-loaned.md)
still applies. Local-owner escape and exclusive results supported only by
shared inputs remain errors. Unsafe operations contribute the origins that
the checker proves. Inference cannot discard them. A library can narrow a raw
conversion through a receiver-only projection function whose unsafe contract
requires a valid address within the receiver's storage.

The inferred summary is part of the public borrowing contract. A body change
that introduces another possible source can break callers without changing the
written signature. Editor hovers expose inferred input sources, and borrow
conflicts identify the owners that remain loaned.

## Stored borrows

Checked bodies also summarize writes through mutable inputs and borrowed
captures. A call transfers each stored source to the destination owner's loan
state. The summary follows nested exclusive borrows, raw payload operations,
and generic wrappers. Raw owners retain a conservative input payload contract
when their representation hides the stored value, including `Shared[T]`.
Stores cannot let local-owner loans escape through a destination that outlives
the call.

A definite assignment to one known struct field replaces that field's
borrow sources after cleanup of the old value. This applies both to direct
access and to an exclusive alias that identifies the same field. Keeping the
old source would prevent the caller from reusing an owner the field can no
longer reach. Removing it from the entire struct could invalidate a sibling
that still borrows the same owner.

Each field, saved value, and cleanup retains the sources it can observe.
At a join, each field keeps the possible sources from every continuing path.
A write with several possible targets adds the new sources to each candidate.
It cannot prove which previous borrow ended. Calls that return a complete
exclusive input unchanged can preserve its storage identity. A call summary
that only identifies possible inputs still keeps their combined sources.

A callable cannot retain invocation-input loans in its captures. Explicit
mutable arguments can retain them because the call exposes those destinations.
Capture writes from an unknown callable use its captured sources. Inferred
callback targets can prove that an invocation leaves captured loans unchanged.
An erased callable retains the conservative rule.

Callable targets and mutation summaries for a recursive component grow to a
fixed point before an outside caller uses them. The checker repeats symbolic
checks from the original declarations, source, and callable context when either
summary grows. Execution can expose more call dependencies, so newly discovered
members join the component before it settles. These checks also validate moves,
cleanup, and local escapes affected by newly discovered writes.

An execution whose targets are pending marks its body provisional and uses the
declared stack effect for structural checking. Callable dependencies remain in
the return-summary equations. The checker must validate ownership against
established targets before accepting that body.
An in-progress empty target set is distinct from a stable empty set.

Return equations are released at outermost publication, after active function
checks and recursive settlement finish. Nested components retain their equations
until that boundary. Resolved target sets remain available to checked facts and
later callers. Reference identities increase independently of collection sizes,
so removing equations cannot reuse an existing identity.

Each function keeps its diagnostics separate from nested function checks.
Rechecking replaces provisional diagnostics and dependent editor facts. Independent
source errors remain available, and a failed final ownership check cannot produce
a checked program. Source binding identities and lexical visibility remain stable
across passes. Recursive return summaries and explicit function contracts remain
conservative.

This extends the recursive-mutation exception to the single symbolic check in
[ADR-0170](0170-generics-specialize-after-symbolic-checking.md) and the callable
completion rules in
[ADR-0173](0173-semantic-checking-owns-source-obligations.md). Specialization
still uses the checked recipe and does not check the source again.

## Rationale

Temporary map and JSON lookup keys must be reusable while a result belonging
to the collection remains live. Requiring explicit source annotations would
add syntax to ordinary composition. Body inference supplies that relationship
while keeping explicit function types and abstract trait requirements usable
without a higher-order lifetime system.
