# Stage 1 review

Scope includes all of liskk.el, liskk-polyfill.el, liskk-rule.el and tests/liskk-test.el at the baseline revision. Findings require independent verification before changes.

All 36 Cort cases contain cl-assert checks (97 sites). The fixture returns t after the body, but failed assertions signal before that return. No unconditional pass or purge candidate identified. The broad error handler at tests/liskk-test.el:462-464 can accept unrelated errors, so verify the encoding diagnostic separately.

No fixed sleeps or victim processes. The optional ov API is documented for external callers. Undefined symbol outputs are intentional and covered by tests/liskk-test.el:172-176.

## S1 Deleting an unfinished okuri leaves its key active

`liskk.el:535-545` (bug)

With dictionaries disabled, type KaK DEL a. Emacs 30.1 reports reading かあ, key かk and suffix あ, triggering lookup for the deleted consonant. The prefix branch clears Roman state only. Check that deleting the last pending suffix key restores ordinary reading input while partial deletion retains the boundary.

## S2 The backslash command is shadowed

`liskk-rule.el:182,197` (dead rule)

The literal backslash precedes the command for the same key. Reverse traversal at liskk.el:593 and terminal replacement at 569-572 leave a literal string in slot 3 of root child 92, confirmed in batch Emacs. Preserve literal typing when resolving the duplicate.

## S3 Fallback and flush implement the same rule resolution

`liskk.el:343-360` (duplication)

Both capture the pending spelling, clear state and dispatch on slot 1. Check reuse of liskk--flush-roman for nonempty prefixes while keeping the retry through liskk--input-key specific to fallback.

## S4 Terminal replacement repeats the same child search

`liskk.el:565-573` (redundant work)

The matching branch runs assoc five times and assigns the search key back to the matching key slot. A single child binding suffices. Verify custom overrides and preserved descendants.

## S5 Overlay argument is checked twice

`liskk-polyfill.el:55-58` (redundant guard)

The outer when already establishes a non-nil target. Only properties can fail the inner conjunction. Keep the nil-target no-op and missing-properties error distinct.

## S6 Fixed-arity overlay calls build temporary argument lists

`liskk-polyfill.el:92-104` (wrapper)

The make, move and clear helpers use apply with fixed argument counts. Direct calls can preserve optional buffer and shrink behavior. Retain the public helpers and lazy ov loading.

## S7 Single-letter labels repeat the rule keys

`liskk-rule.el:152-155` (comment)

The n and z headings repeat the immediately following prefixes. If retained, explain the ambiguous n terminal or the symbol shortcuts.
