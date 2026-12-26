# Stage 2 independent review

Reviewed `7951f83772e6d445d22714c779aead2682b26280`.

**2 survived, 2 disproved, 3 vetoed.** Counts cover the seven audit.json findings. The two supplemental leads are assessed separately.

All 36 test bodies passed under an in-memory assertion harness in Emacs 30.1 using the original fixtures without the Cort runner. The broad handler at tests/liskk-test.el:462-464 could accept unrelated errors. A separate EUC-JP fixture probe signaled exactly 'The personal dictionary encoding cannot represent this word'. No sleeps, timeout victims or cancellation children were found. Preserve all public symbols, generated hooks, aliases and exposed rule data. External callers cannot be ruled out.

## Audit findings

### S1 Deleted okuri consonant (survived)

`liskk.el:451-474,535-545`

KaK DEL a and Kaa both leave かあ. Only the edited path retains key かk and suffix あ. With the shared fixture at tests/liskk-test.el:85 the active keymap offered 書 and 描. The prefix branch clears only Roman state. Clear both okuri fields when deletion empties the prefix at the boundary. Preserve KaKy DEL u, which matches KaKu (かく, key かk), and KaKk DEL a, where っ already belongs to the suffix.

### S2 Backslash rule (vetoed)

`liskk-rule.el:176-197, liskk.el:145-160,583-595`

Root child 92 has literal backslash output as claimed. Reverse traversal gives the first base entry precedence. Both entries remain observable through the public base list and base alist. A consumer filtering literal mappings could expose the command. Removing it changes exported data and removing the literal changes typing. The X@ test at tests/liskk-test.el:172-176 does not cover backslash. Preserve both.

### S3 Fallback equivalence (disproved)

`liskk.el:333-360,376-391,477-516`

Fallback checks the public current node, flush skips empty spelling. With a pending n node and empty spelling only fallback dispatches ん. Normal prefixes share a short dispatch, but fallback also retries the key through potentially changed modes (tests/liskk-test.el:374-382,416-436). No incorrect normal input or measured gain warrants merging them.

### S4 Repeated terminal search (survived)

`liskk.el:557-595`

On a match the condition and four slot writes search the same siblings five times. The key is a character and already equal. Reuse the matched child and update only slots 1 through 3 in place. Preserve child identity, slot 4, insertion order, recursion and the public function return value. A custom n override retained na, nn and nya in batch Emacs, consistent with tests/liskk-test.el:199-208. This is redundant code with no speed claim.

### S5 Nested overlay guard (vetoed)

`liskk-polyfill.el:52-60`

The target check is redundant within when. A nil call returned nil without loading ov. A real target requires ov before missing properties raise an error. Dropping a single conjunct has no demonstrated user benefit. Leave this documented compatibility API alone (README.org:29).

### S6 Overlay wrappers (vetoed)

`liskk-polyfill.el:91-104`

Fixed argument counts are real. The alias, optional buffer, lazy require and shrink-dependent endpoint are public behavior. No in-tree hot caller or qualifying measurement supports rewriting these wrappers. The nearby variadic helper also needs its property list.

### S7 Rule headings (disproved)

`liskk-rule.el:152-178`

The labels separate the n terminal and its extensions from the z shortcut block and the following punctuation group. They serve the same navigation purpose as the others heading. No misleading comment found.

## Supplemental leads

### 10wh Repeated dictionary hits (survived)

`liskk.el:376-385,763-835`

Reran the 10wh.md prototype on byte-compiled Emacs 30.1. All ten paired ordered-result assertions passed. Geometric mean 7.394x, lower 95% paired log-t endpoint 5.640x. This covers 16 late keys repeated eight times in one static 100000-row buffer with nil okuri. Unique queries get no hits. No production cache is established. Require bounded retention, independent mutable results, key and okuri separation, ordered live buffer identity, edits, reload and learning invalidation. See tests/liskk-test.el:221,291-319,350.

### CI Deterministic CI saving (disproved)

`.github/workflows/test.yml:2-32`

Seven different Emacs versions run tests and only 31.1 runs lint. No overlapping PR runs means zero cancellation savings. The local median cannot establish hosted overlap or a deterministic reduction. All four uses match actions.lock. Leave both files unchanged.

Raw paired timings in nanoseconds are in disproof.json, uncached first. No workflow or actions lock change is needed.
