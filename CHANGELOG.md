# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/),
and this project adheres to [Semantic Versioning](https://semver.org/).
Style inspired by [ripgrep's CHANGELOG](https://github.com/BurntSushi/ripgrep/blob/master/CHANGELOG.md).

## [Unreleased]

### Changed
- Synced Go upstream through e824611
- A `cidr` pattern matches against the event address in one canonical form, through a separate trie per field, instead of an automaton over the address text. `10.0.0.0/8` takes 4 states (was 1,986), and CIDRs that share a prefix share its states

### Fixed
- An event number like `1.`, `1.e2`, `1e+` or `23z` fails with `QuaminaError::InvalidJson` (ported from Go 3655ec9)
- `[">", 0, "<", 100]` does not match `0`. Some ranges with `>` matched the lower bound (#285)
- An IPv6 `cidr` pattern matches every form of an address: `2001:db8::1`, `2001:0db8:0:0:0:0:0:1`, `2001:DB8:0:0:0:0:0:1`, and a dotted IPv4 tail like `::ffff:10.1.2.3`. Before, an address with `::` or a dotted tail never matched, and the groups that the prefix fixes had to be lowercase without leading zeros (#286)
- An exact value does not match other values when its field also has an `anything-but`, `prefix`, `numeric`, `equals-ignore-case` or `regexp` pattern. Before, if you added `{"x": [{"anything-but": ["a"]}]}` and then `{"x": ["b"]}`, the second pattern also matched `"c"`
- `rebuild` and `clone` do not panic when `arena_byte_budget` is small. A pattern that `add_pattern` accepted could go over the budget when they added it again

## [0.8.1] — 2026-12-05

### Changed
- NFA traversal reads per-state data from a dense array. On the `pathological_epsilon` workload, matching uses about 5% fewer instructions and has about 17% fewer L1 data-cache misses (#149)
- `Quamina::arena_stats().max_closure_len` is a `u32` (was `u16`). A closure can have more than 65,535 states. If your code keeps this value in a `u16`, convert it
- quamina does not use `parking_lot`. Its locks use `std::sync::Mutex`, so the build has six fewer crates

### Fixed
- In `BuiltForSpeed` mode, `matches_for_event` does not fail with `QuaminaError::Panicked` when a DFA state has more than 255 matching patterns. For example: the event value `aaa…` with the patterns `a*`, `aa*`, `aaa*`, …
- docs.rs builds the documentation. Two bad doc links stopped the 0.8.0 build

## [0.8.0] — 2026-12-02

### Added
- `SharedQuamina`: many threads match while one thread changes patterns; matches read a published snapshot without a lock, and `update(|q| ...)` changes patterns through a `&mut Quamina` and publishes once (#227)
- `add_pattern` and `matches_for_event` catch a panic and return `QuaminaError::Panicked`, as Go's `AddPattern` and `MatchesForEvent` do; after a panic in `add_pattern`, call `rebuild()` to drop the partial pattern, and a panic in a custom flattener still unwinds to you

### Changed
- A match after an add refreezes only the matchers that the add changed, not the full automaton; with 2,000 patterns, an add followed by a match is about 20x faster
- A regexp character class with many multi-byte characters, like `[^a]` or `~S`, shares its UTF-8 continuation states, so it builds hundreds of times faster and stays well inside the arena byte budget
- The arena byte budget applies while a regexp automaton builds, not only when it is complete; `((a{99}){99}){99}` fails near the budget instead of after it builds 150 MB, and a long alternation whose build goes over the budget fails even if the complete automaton would fit
- `max_pattern_depth` defaults to 10000, Go's JSON nesting limit (was 256)
- `Cargo.lock` is in the repository, so local builds, CI and audits use the same dependency versions (#195)
- Synced Go upstream through e827e87

### Fixed
- A pattern field name with a `.`, like `{"a.b": ["x"]}`, matches that field; before, the dot was read as a path separator and the pattern matched nothing (#231)
- An event whose field names or matched string values contain invalid UTF-8 fails with `QuaminaError::InvalidUtf8`; before, `.*` skipped a stray byte that `a.*` stopped on, so the two gave different results
- A `\u` escape for an unpaired UTF-16 surrogate fails with `QuaminaError::InvalidUtf8`; before, a low half became invalid UTF-8 and a high half was dropped, sometimes with the escape after it; Go keeps unpaired surrogates
- Deeply nested patterns, regexps and events do not overflow the stack; regexp groups nest without limit, patterns to `max_pattern_depth`, and events to any depth (ported from Go a4e063e)
- `-0` matches as zero, so `[0]` matches an event's `-0` and `[-0]` matches `0` (ported from Go 5806547)
- Reading a regexp's characters takes linear time; before, each character validated the rest of the string again
- A lookbehind whose repeats overflow its fixed length fails instead of panicking in debug builds
- Debug output of a deeply nested regexp or `SegmentsTree` does not overflow the stack; it stops after 64 levels
- A pattern field under an empty top-level name, like `{"": {"x": [1]}}`, matches that path, as in Go; before, it matched the top-level `x`
- A regexp `{1,100}` is not read as `+`, or `{0,100}` as `*`, and `{n,}` matches more than 100 repetitions (ported from Go 797e711)
- An event with a literal that runs on, like `trueish`, fails; before, it was read as `true` (ported from Go 74ba31b)
- `[^a-[b]]` means what XSD says: everything outside `a`, minus `b`
- A regexp that ends partway through an atom, like `~p{L` or `[~p{L`, fails; before, the incomplete atom was dropped
- A word boundary next to a group that matches once, like `.*~b(~w+)~b`, is accepted; before, it was rejected as impossible
- A `[^x]+` loop does not skip characters that the rest of the regexp needs, so `[^x]+x` matches `ax` and `[^x]+ax` matches `bax`
- `~p{..}` and `~P{..}` cover every code point of their Unicode 17.0 general category; before, `~p{Lu}` missed letters such as `Ā`, and `~p{Cn}` matched nothing

### Breaking
- `QuaminaError` is `#[non_exhaustive]`, so a `match` on it needs a wildcard arm
- `regexp::QuantifiedAtom::subtree` is an `Option<RegexpSubtree>` (was `Option<RegexpRoot>`); it derefs to the root and drops it without recursion
- `Quamina::pruner_stats` is not a `const fn`

## [0.7.0] — 2026-08-03

### Added
- `Quamina::matcher_stats()`: states, bytes, fanouts, and max fanout for the built matcher (ported from Go's `GetMatcherStats`) (#152)
- `set_matcher_build_mode` / `matcher_build_mode` on `Quamina`, with the `MatcherBuildMode` enum (`BuiltForComfort`, `BuiltForSpeed`), trading `add_pattern` cost against `matches_for_event` speed for wildcard and regexp patterns (ported from Go) (#178)

### Changed
- Default to `BuiltForComfort`, keeping wildcard and regexp matchers as NFAs; the NFA→DFA conversion now runs only under `BuiltForSpeed`, matching Go upstream's default (#178)
- `matcher_stats()` measures the frozen matcher, so it reflects the build mode you chose (#178)
- Merge each added pattern by appending to the live automaton and compacting at freeze, instead of rebuilding the whole arena on every add (#162)
- Precompute epsilon closures incrementally and reuse the scratch buffers across adds (~20% faster adding many shellstyle patterns) (#173, #177)
- Store self-only epsilon closures as an implicit sentinel, saving a `StateId` per state in the common case (#173)
- Build regexp alternations by byte-merging branches instead of a Thompson epsilon hub, shrinking alternation automata (#154)
- Merge two patterns on one field a byte range at a time instead of all 256 bytes per state, ~3x faster to add many prefix or shellstyle patterns to one field (#190)
- Word boundary expansion rejects a pattern whose boundaries expand past 1024 alternatives instead of building an automaton for each one (#190)
- Synced Go upstream through 81f5b73 (#152–#183)

### Fixed
- Lookaround regexps now match against the value itself, not just their assertions; `foo(?!bar)baz` no longer matches unrelated values, and `(?=.*foo).*bar.*` matches `foobar` (#182–#184)
- `BuiltForSpeed` now holds its freeze-time DFA to the arena byte budget, and applies to lookaround regexps instead of leaving them as NFAs (#186, #188)
- `matcher_stats()` and `arena_stats()` count the lazy DFA cache, which no longer allocates a transition table for states it declines to cache (#185, #186)
- A rejected `add_pattern` no longer leaves partial build state behind; transition registrations, consumed singletons, and arena inserts all roll back (#163, #164)
- `delete_patterns` drops the pattern's stored definitions, so adding the same id again no longer brings the deleted ones back (#180)
- `rebuild` now rebuilds the field-segments index, reclaims the states of rejected patterns, and replays patterns in the order they were added (#178, #180, #181)
- Regexps no longer over-match when one unbounded quantifier nests inside another, e.g. `(.+c)*` or `(a*)*b` (#156)
- Long single-chain patterns no longer overflow the stack; the arena walks that build, fold, clone and merge a chain carry their own stack instead of recursing per state (#190)
- A `{0}` quantifier beside a word boundary (`xa{0}~b `) no longer panics `add_pattern`, and an atom matching zero characters hands the boundary to its neighbour, so `xa?~b ` matches `x ` (#190)

### Breaking
- Removed the runtime memory-budget API (`get_memory_budget`/`set_memory_budget`), matching Go upstream dropping it; the build-time `QuaminaBuilder::with_arena_byte_budget` cap remains (#152)

## [0.6.0] — 2026-06-11

### Added
- (Beta) Ability to adjust the memory cap at runtime (ported from Go PR #516) (#101)
- NFA→DFA subset construction with a lazy DFA fallback for patterns over budget, giving 2~3x improvement in some cases (`regexp_plus_long`: 1259 ns → 501 ns, `pathological_epsilon`: 6.1 µs → 2.0 µs) (#90)
- memchr acceleration for self-loop states like `[^x]+` for more performance. (#90)
- Mutation-testing gate on PRs, plus `just mutants-local` for full sweeps (#147, #148)

### Changed
- Removed `SmallTable.default`. The smaller state struct speeds up epsilon traversal (#128)
- Tightened strict clippy lints and added `# Errors` docs to public fallible APIs (#95–#99)
- Expanded mutation test coverage across all modules (#83–#145)
- Synced Go upstream through d951751
- Declared minimum supported Rust version: 1.88

### Fixed
- Range quantifiers (`{n,m}`) now reject counts above 100 at parse time; huge counts previously built multi-gigabyte arenas or panicked (#150)

### Breaking
- Pattern parsing rejects unknown JSON escapes like `\z`, matching Go upstream (#122)

## [0.5.0] — 2026-03-23

### Changed
- Upgrade to Rust edition 2024: `let` chains, stricter `unsafe_op_in_unsafe_fn`, implicit binding modes
- Rename `gen` variable to `generation` (reserved keyword in edition 2024)
- Synced Go upstream through PR #510 (853e760)

## [0.4.4] — 2026-03-18

### Fixed
- Numeric range patterns (`>`, `<`, `>=`, `<=`) no longer produce false positives on string values. Added `Q_NUMBER_PREFIX` (0x80) tag byte to Q-number encodings for namespace separation from raw ASCII bytes (#72)

### Added
- Expanded mutation test coverage across thread_safe, mutable_matcher, json, flatten_json, regexp/nfa, and regexp/parser modules (#71)

## [0.4.3] — 2026-03-14

### Changed
- Flatten NFA traversal hot path: replace per-state SmallVec epsilon closures with contiguous arena buffer, add 256-entry DFA lookup table, flatten field transition pointers (~40% faster `pathological_epsilon`: 9.8 µs → 6.0 µs) (#60)
- Generation-counter dedup for NFA traversal, preventing exponential blowup on nested quantifiers (ported from Go 3d6886a) (#59)
- Binary search for `exists:false` field lookup (#68)
- Skip `dfa_lookup` validation under Miri (~3 min CI saving) (#62)

### Added
- `ArenaStats` diagnostics: state counts, table sizes, epsilon/closure statistics, flattened buffer usage (#65)
- Upstream syncs: Go ed38658..8f78c5e (#65, #66, #67)
- Pathological correctness test (ported from Go 336e69c) (#61)
- Heavy-pattern stress test (ported from Go 3157c6d, 7b6eb7d) (#64)
- `cargo-mutants` config and mutation test coverage across automaton, regexp, numbits, segments_tree, flattener, and core modules (#52–#58)

## [0.4.2] — 2026-02-26

### Changed
- Fuse SegmentsTree `fields`/`nodes` into single map, eliminating redundant hash lookups in flattener hot path (~19% faster flattening, 3–9% end-to-end)
- Rewrite shellstyle/wildcard FA construction to reduce NFA state transitions by ~48% (#44)
- Eliminate `Arc::clone` from NFA/DFA traversal hot path
- Fast-path single-element epsilon closures in NFA traversal (#44)
- Encode spinout loopback in transition table, removing a per-byte branch from NFA traversal (#44)
- Avoid redundant `String` clone in `MatchSet::add` for duplicate entries (#43)

### Added
- Overlapping shellstyle nesting tests ported from Go upstream (5b74bd7, 7cb59fa)
- Miri-friendly variants for long-running NFA tests
- `justfile` for common development tasks (#30)

## [0.4.1] — 2026-02-20

### Fixed
- Singleton short-circuit skipping lookaround matching (#40)

### Changed
- Replace `Vec` with custom `Transitions` enum in `transition_on()` for fewer allocations (#37)
- Only mark regexp FAs as NFA when actually nondeterministic (#33)

### Added
- Doctests and improved API docs for rebuild/pruner methods (#35)
- `deny(missing_docs)` lint and error variant documentation (#36)
- CodeQL workflow, synced upstream to dd6b17c (#34)
- Upstream sync tracking via `.go-upstream-sync` and `just upstream` / `just upstream-sync` (#31)

## [0.4.0] — 2026-02-12

### Added
- Word boundary assertions (`~b` / `~B`) for regexp patterns
- Character class subtraction syntax for regexp patterns

### Fixed
- Vec capacity bug in NFA traversal hot loop

### Changed
- Reversed DFA trie for suffix matching (110x speedup)

## [0.3.0] — 2026-02-10

### Added
- Pattern complexity limits (`max_states_per_pattern`) to prevent OOM from adversarial input
- Lifecycle fuzz target for continuous fuzzing
- Fast DFA traversal path for pure DFA patterns
- FA shell caching for Unicode property and XML name char patterns

### Changed
- Precompute epsilon closures at build time (ported from Go PR #482)
- Flatten epsilon targets during arena NFA merges
- SmallVec and SparseSet memory layout optimizations
- Replace HashSet with FxHashSet for faster hashing
- Close early-field-match performance gap (420ns to 275ns, 35% faster)

### Fixed
- Arena budget bypass in pattern limits
- String/number type distinction in value matching

## [0.2.0] — 2026-02-03

### Changed
- Arena-based NFA/DFA allocation for all pattern types
- Full arena FA migration replacing boxed allocations

## [0.1.0] — 2026-01-28

### Added
- Core matching operators: exact, prefix, suffix, wildcard, shellstyle, anything-but, equals-ignore-case, numeric ranges, CIDR, regexp
- Custom NFA/DFA engine with Thompson construction
- JSON flattener for nested object/array events
- Thread-safe API with `Clone` support for snapshots
- `has_matches` / `count_matches` convenience methods
- WASM playground
- Benchmarks with criterion
