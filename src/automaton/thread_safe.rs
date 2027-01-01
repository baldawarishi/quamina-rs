//! Thread-safe pattern matching components.
//!
//! This module contains thread-safe (Send + Sync) matchers for concurrent use:
//! - `FrozenFieldMatcher`: Immutable field matcher for concurrent reads
//! - `FrozenValueMatcher`: Immutable value matcher for concurrent reads
//! - `ThreadSafeCoreMatcher`: Thread-safe wrapper with lock-free matching
//! - `ValueMatcher`: A working value matcher that uses automata
//!
//! # Safety
//! This module contains unsafe Send/Sync implementations. FrozenFieldMatcher and
//! FrozenValueMatcher need them because MultiConditionNfa contains raw pointers
//! (*const FieldMatcher) used as identity keys. BuildState needs Send because it
//! wraps Rc behind a Mutex. All verified by Miri threading tests in CI.
#![allow(unsafe_code)]

use std::cell::RefCell;
use std::hash::Hash;
use std::rc::Rc;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicU8, Ordering};

use rustc_hash::{FxHashMap, FxHashSet};

use arc_swap::ArcSwap;

use crate::sync::Mutex;

use super::arena::{
    LazyDfa, NfaBuffers as ArenaNfaBuffers, StateArena, StateId, Stats as ArenaStats,
    append_merge_arena_nfas, clone_arena_subset, make_prefix_arena_fa, make_shellstyle_arena_fa,
    make_string_arena_fa, traverse_arena_dfa, traverse_arena_dfa_backward, traverse_arena_nfa,
    traverse_lazy_dfa,
};
use super::cidr::CidrTrie;
use super::mutable_matcher::{
    EventField, EventFieldRef, InsertBudget, MultiConditionNfa, MutableFieldMatcher,
    MutableValueMatcher, traverse_lookaround_arena,
};
use super::small_table::{FieldMatcher, NfaBuffers, TL_MATCH_BUFS};
use crate::MatcherBuildMode;

// =============================================================================
// NFA→DFA conversion budget constants
// =============================================================================

/// Multiplier for eager DFA budget relative to NFA state count.
/// A typical NFA-to-DFA expansion is well under 8x for real-world patterns.
#[cfg(not(miri))]
const EAGER_DFA_BUDGET_MULTIPLIER: usize = 8;

/// Hard cap on eager DFA states. Prevents excessive freeze-time latency for
/// pathological patterns (e.g. deeply nested quantifiers).
#[cfg(not(miri))]
const EAGER_DFA_BUDGET_CAP: usize = 10_000;

/// Multiplier for lazy DFA budget relative to the eager budget.
/// Gives the lazy tier 10× more DFA state budget than the eager tier,
/// covering patterns whose DFA is too large for eager but still finite.
#[cfg(not(miri))]
const LAZY_DFA_BUDGET_MULTIPLIER: usize = 10;

/// Hard cap on lazy DFA cached states. Matches the eager DFA cap so that
/// large-NFA patterns (where eager_budget already hits EAGER_DFA_BUDGET_CAP)
/// get the same ceiling. Empirically, all real-world patterns saturate at
/// ≤ 32 hot-path states; 10 000 is conservative headroom.
#[cfg(not(miri))]
const LAZY_DFA_BUDGET_CAP: usize = 10_000;

/// Returns true when the value matcher should produce a Q-number encoding for
/// the incoming value.
const fn should_q_encode(has_numbers: bool, is_number: bool) -> bool {
    has_numbers && is_number
}

/// Returns true when an arena is small enough that the lazy DFA cache is worth
/// building (`LazyDfa::new` runs in O(nfa_states) per cached state, so very
/// large NFAs would spend seconds on initialisation with no match-time win).
#[cfg(not(miri))]
const fn should_build_lazy_dfa(arena_len: usize) -> bool {
    arena_len <= EAGER_DFA_BUDGET_CAP
}

/// Compact collection for `transition_on` results, optimized for the common cases.
///
/// Most calls return 0 or 1 elements. This enum avoids both heap allocation (unlike Vec)
/// and the SmallVec discriminant/copy overhead on the empty path. Size: 16 bytes
/// (same as `Option<Arc<T>>` thanks to niche optimization on the `One` variant).
pub enum Transitions<T> {
    Empty,
    One(T),
    Many(Vec<T>),
}

impl<T> Transitions<T> {
    #[inline(always)]
    fn iter(&self) -> TransitionsIter<'_, T> {
        match self {
            Self::Empty => TransitionsIter::Empty,
            Self::One(val) => TransitionsIter::One(std::iter::once(val)),
            Self::Many(vec) => TransitionsIter::Many(vec.iter()),
        }
    }

    #[inline(always)]
    fn push(&mut self, val: T) {
        *self = match std::mem::replace(self, Self::Empty) {
            Self::Empty => Self::One(val),
            Self::One(first) => Self::Many(vec![first, val]),
            Self::Many(mut vec) => {
                vec.push(val);
                Self::Many(vec)
            }
        };
    }
}

enum TransitionsIter<'a, T> {
    Empty,
    One(std::iter::Once<&'a T>),
    Many(std::slice::Iter<'a, T>),
}

impl<'a, T> Iterator for TransitionsIter<'a, T> {
    type Item = &'a T;

    #[inline(always)]
    fn next(&mut self) -> Option<&'a T> {
        match self {
            TransitionsIter::Empty => None,
            TransitionsIter::One(iter) => iter.next(),
            TransitionsIter::Many(iter) => iter.next(),
        }
    }
}

/// Check if two array trails have no conflicts (using flatten_json::ArrayPos)
fn no_array_trail_conflict_ref(
    from: &[crate::flatten_json::ArrayPos],
    to: &[crate::flatten_json::ArrayPos],
) -> bool {
    for from_pos in from {
        for to_pos in to {
            if from_pos.array == to_pos.array && from_pos.pos != to_pos.pos {
                return false;
            }
        }
    }
    true
}

/// Check if two array trails have no conflicts
fn no_array_trail_conflict(from: &[crate::json::ArrayPos], to: &[crate::json::ArrayPos]) -> bool {
    for from_pos in from {
        for to_pos in to {
            if from_pos.array == to_pos.array && from_pos.pos != to_pos.pos {
                return false;
            }
        }
    }
    true
}

/// Frozen (immutable) field matcher - Send + Sync
///
/// This is the immutable counterpart to MutableFieldMatcher.
/// Once created, it cannot be modified, making it safe for concurrent access.
#[derive(Clone, Default)]
pub struct FrozenFieldMatcher<X: Clone + Eq + Hash> {
    /// Map from field paths to value matchers
    pub transitions: FxHashMap<String, Arc<FrozenValueMatcher<X>>>,
    /// Pattern identifiers that match when arriving at this state
    pub matches: Vec<X>,
    /// exists:true patterns - map from field path to next field matcher
    pub exists_true: FxHashMap<String, Arc<Self>>,
    /// exists:false patterns - map from field path to next field matcher
    pub exists_false: FxHashMap<String, Arc<Self>>,
}

// SAFETY: FrozenFieldMatcher itself only contains Arc, FxHashMap, and Vec (all Send+Sync),
// but it transitively references FrozenValueMatcher (via Arc) which contains raw pointers
// in MultiConditionNfa. Those pointers are stable identity keys, never dereferenced across
// threads.
unsafe impl<X: Clone + Eq + Hash + Send + Sync> Send for FrozenFieldMatcher<X> {}
// SAFETY: FrozenFieldMatcher has no interior mutability; &Self is safe to share
// across threads for the same reason Send is safe above.
unsafe impl<X: Clone + Eq + Hash + Send + Sync> Sync for FrozenFieldMatcher<X> {}

impl<X: Clone + Eq + Hash> FrozenFieldMatcher<X> {
    #[must_use]
    pub fn new() -> Self {
        Self {
            transitions: FxHashMap::default(),
            matches: Vec::new(),
            exists_true: FxHashMap::default(),
            exists_false: FxHashMap::default(),
        }
    }

    /// Transition on a field value during matching
    pub(crate) fn transition_on(
        &self,
        path: &str,
        value: &[u8],
        is_number: bool,
        bufs: &mut NfaBuffers,
    ) -> Transitions<Arc<Self>> {
        if let Some(vm) = self.transitions.get(path) {
            vm.transition_on(value, is_number, bufs)
        } else {
            Transitions::Empty
        }
    }

    /// Match an event's fields, sorted by path, with this matcher as the root.
    pub(crate) fn matches_for_fields(
        self: &Arc<Self>,
        fields: &[crate::flatten_json::Field<'_>],
        bufs: &mut NfaBuffers,
    ) -> Vec<X> {
        if fields.is_empty() {
            return self
                .exists_false
                .values()
                .flat_map(|exists_trans| exists_trans.matches.iter().cloned())
                .collect();
        }

        let mut matches = FrozenMatchSet::new();
        bufs.clear();

        for i in 0..fields.len() {
            Self::try_to_match_direct(fields, i, self, &mut matches, bufs);
        }

        matches.into_vec()
    }

    fn try_to_match_direct(
        fields: &[crate::flatten_json::Field<'_>],
        index: usize,
        state: &Arc<Self>,
        matches: &mut FrozenMatchSet<X>,
        bufs: &mut NfaBuffers,
    ) {
        let field = &fields[index];
        let path = field.path_str();
        let value = field.value_bytes();
        let array_trail = field.array_trail_slice();

        if let Some(exists_trans) = state.exists_true.get(path) {
            for m in &exists_trans.matches {
                matches.add(m.clone());
            }
            for next_idx in (index + 1)..fields.len() {
                if no_array_trail_conflict_ref(array_trail, fields[next_idx].array_trail_slice()) {
                    Self::try_to_match_direct(fields, next_idx, exists_trans, matches, bufs);
                }
            }
            Self::check_exists_false_direct(state, fields, index, matches, bufs);
        }

        Self::check_exists_false_direct(state, fields, index, matches, bufs);

        let next_states = state.transition_on(path, value, field.is_number, bufs);

        for next_state in next_states.iter() {
            for m in &next_state.matches {
                matches.add(m.clone());
            }

            for next_idx in (index + 1)..fields.len() {
                if no_array_trail_conflict_ref(array_trail, fields[next_idx].array_trail_slice()) {
                    Self::try_to_match_direct(fields, next_idx, next_state, matches, bufs);
                }
            }

            Self::check_exists_false_direct(next_state, fields, index, matches, bufs);
        }
    }

    fn check_exists_false_direct(
        state: &Arc<Self>,
        fields: &[crate::flatten_json::Field<'_>],
        index: usize,
        matches: &mut FrozenMatchSet<X>,
        bufs: &mut NfaBuffers,
    ) {
        for (path, exists_trans) in &state.exists_false {
            let field_exists = fields
                .binary_search_by(|f| f.path.as_ref().cmp(path.as_bytes()))
                .is_ok();

            if !field_exists {
                for m in &exists_trans.matches {
                    matches.add(m.clone());
                }
                Self::try_to_match_direct(fields, index, exists_trans, matches, bufs);
            }
        }
    }
}

/// Frozen (immutable) value matcher - Send + Sync
///
/// This is the immutable counterpart to MutableValueMatcher.
/// Not Clone because `lazy_dfa` contains a `Mutex<LazyDfa>`.
/// Always accessed through `Arc<FrozenValueMatcher>`, so Clone is not needed.
#[derive(Default)]
pub struct FrozenValueMatcher<X: Clone + Eq + Hash> {
    /// Optimization: for single exact match, store it directly
    singleton_match: Option<Vec<u8>>,
    /// Transition for singleton match
    singleton_transition: Option<Arc<FrozenFieldMatcher<X>>>,
    /// Whether this matcher has numeric patterns (for Q-number conversion)
    has_numbers: bool,
    /// Whether two matchers can lead to the same next state
    has_alternatives: bool,
    /// Mapping from FieldMatcher pointer (as usize) to FrozenFieldMatcher
    /// Uses FxHashMap for fast integer key lookup
    transition_map: FxHashMap<usize, Arc<FrozenFieldMatcher<X>>>,
    /// Multi-condition NFAs for lookaround patterns with condition verification
    multi_condition_nfas: Vec<MultiConditionNfa>,
    /// Unified arena-based FA for all pattern types
    main_arena: Option<(StateArena, StateId)>,
    /// Whether main_arena contains NFA states (epsilon transitions or spinout states).
    /// When false, the fast traverse_arena_dfa path is used.
    main_arena_is_nfa: bool,
    /// Lazy DFA cache for NFA arenas that exceeded the eager DFA budget.
    /// Tier 2 of the three-tier strategy: eager DFA → lazy DFA → NFA fallback.
    /// Protected by a Mutex since lazy DFA states are built on-demand during matching.
    /// Boxed to keep FrozenValueMatcher small (208 bytes inline → 8 byte pointer).
    lazy_dfa: Option<Box<Mutex<LazyDfa>>>,
    auxiliary_arenas: Option<Box<FrozenAuxiliaryArenas>>,
}

/// Suffix and CIDR share one presence check in the ordinary matching path.
struct FrozenAuxiliaryArenas {
    suffix_arena: Option<(StateArena, StateId)>,
    cidr_trie: CidrTrie,
}

// SAFETY: All fields are Send+Sync when X is, except `multi_condition_nfas` which contains
// raw pointers (*const FieldMatcher) used as stable identity keys (never dereferenced across
// threads). Mutex<LazyDfa> provides Sync for on-demand DFA state caching.
unsafe impl<X: Clone + Eq + Hash + Send + Sync> Send for FrozenValueMatcher<X> {}
// SAFETY: Same reasoning as Send above.
unsafe impl<X: Clone + Eq + Hash + Send + Sync> Sync for FrozenValueMatcher<X> {}

impl<X: Clone + Eq + Hash> FrozenValueMatcher<X> {
    #[must_use]
    pub fn new() -> Self {
        Self {
            singleton_match: None,
            singleton_transition: None,
            has_numbers: false,
            has_alternatives: false,
            transition_map: FxHashMap::default(),
            multi_condition_nfas: Vec::new(),
            main_arena: None,
            main_arena_is_nfa: false,
            lazy_dfa: None,
            auxiliary_arenas: None,
        }
    }

    // Keep IP parsing and backward traversal out of the ordinary DFA loop.
    #[inline(never)]
    fn collect_auxiliary_transitions(
        &self,
        arenas: &FrozenAuxiliaryArenas,
        value: &[u8],
        bufs: &mut NfaBuffers,
        result: &mut Transitions<Arc<FrozenFieldMatcher<X>>>,
    ) {
        let transitions = &mut bufs.arena_bufs.transitions;
        transitions.clear();
        if let Some((arena, start)) = &arenas.suffix_arena {
            traverse_arena_dfa_backward(arena, *start, value, transitions);
        }

        arenas.cidr_trie.collect_transitions(value, transitions);
        for &ptr in transitions.iter() {
            if let Some(fm) = self.transition_map.get(&ptr) {
                result.push(fm.clone());
            }
        }
    }

    /// Transition on a value during matching
    #[inline]
    #[allow(clippy::too_many_lines)] // frozen-path hot loop; splitting hides the DFA fast-path from the inliner
    pub(crate) fn transition_on(
        &self,
        value: &[u8],
        is_number: bool,
        bufs: &mut NfaBuffers,
    ) -> Transitions<Arc<FrozenFieldMatcher<X>>> {
        // Singleton fast path: when no multi-condition NFAs coexist with singleton,
        // we can short-circuit without touching transition_map.
        if self.multi_condition_nfas.is_empty()
            && let Some(ref singleton_val) = self.singleton_match
        {
            if singleton_val == value
                && let Some(ref trans) = self.singleton_transition
            {
                return Transitions::One(trans.clone());
            }
            return Transitions::Empty;
        }

        let mut result = Transitions::Empty;

        // Check singleton match (when multi-condition NFAs coexist with singleton,
        // we couldn't use the fast path above)
        let has_singleton = if let Some(ref singleton_val) = self.singleton_match {
            if singleton_val == value
                && let Some(ref trans) = self.singleton_transition
            {
                result.push(trans.clone());
            }
            true
        } else {
            false
        };

        // Try with Q-number conversion if this matcher has numbers and value is numeric
        // Use stack-allocated QNumberStack to avoid heap allocation
        let q_num_storage: Option<crate::numbits::QNumberStack> =
            if should_q_encode(self.has_numbers, is_number) {
                // Try to parse as f64 using fast-float (faster than std parse)
                fast_float2::parse(value)
                    .ok()
                    .map(crate::numbits::q_num_stack)
            } else {
                None
            };
        let value_to_match: &[u8] = match &q_num_storage {
            Some(q) => q.as_slice(),
            None => value,
        };

        // When singleton is active, the arenas are empty — skip them.
        if !has_singleton {
            // Traverse main_arena (unified arena for all pattern types)
            if let Some((ref arena, start)) = self.main_arena {
                if self.main_arena_is_nfa {
                    if let Some(ref lazy_dfa_mutex) = self.lazy_dfa {
                        // Tier 2: Lazy DFA — on-demand DFA state caching
                        bufs.arena_bufs.transitions.clear();
                        let mut lazy_dfa = lazy_dfa_mutex.lock();
                        traverse_lazy_dfa(
                            &mut lazy_dfa,
                            value_to_match,
                            &mut bufs.arena_bufs.transitions,
                        );
                    } else {
                        // Tier 3: NFA path — handles epsilon transitions and spinout states
                        bufs.arena_bufs.clear();
                        traverse_arena_nfa(arena, start, value_to_match, &mut bufs.arena_bufs);
                    }
                } else {
                    // Tier 1: DFA fast path — tight loop, no buffer management overhead
                    bufs.arena_bufs.transitions.clear();
                    traverse_arena_dfa(
                        arena,
                        start,
                        value_to_match,
                        &mut bufs.arena_bufs.transitions,
                    );
                }

                for &ptr in &bufs.arena_bufs.transitions {
                    if let Some(frozen_fm) = self.transition_map.get(&ptr) {
                        result.push(frozen_fm.clone());
                    }
                }
            }

            if let Some(arenas) = &self.auxiliary_arenas {
                self.collect_auxiliary_transitions(arenas, value, bufs, &mut result);
            }
        }

        // Traverse multi-condition NFAs (for lookaround patterns)
        // For lookaround patterns, we check conditions directly on the full value.
        // The conditions contain the combined patterns that capture full matching semantics:
        // - PositiveLookahead("foobar"): "foobar" must match full value
        // - NegativeLookahead("foobar"): "foobar" must NOT match full value
        // - Lookbehind conditions are pre-combined with primary during build
        if !self.multi_condition_nfas.is_empty() {
            for mc_nfa in &self.multi_condition_nfas {
                // The assertions qualify a match, they don't stand in for one.
                traverse_lookaround_arena(
                    &mc_nfa.primary_arena,
                    mc_nfa.primary_start,
                    mc_nfa.primary_is_nfa,
                    value_to_match,
                    &mut bufs.arena_bufs,
                );
                if bufs.arena_bufs.transitions.is_empty() {
                    continue;
                }

                // Verify all conditions against the full value
                let mut all_conditions_pass = true;

                for condition in &mc_nfa.conditions {
                    // Traverse the condition automaton on the full value
                    traverse_lookaround_arena(
                        &condition.arena,
                        condition.start,
                        condition.is_nfa,
                        value_to_match,
                        &mut bufs.arena_bufs,
                    );

                    let condition_matched = !bufs.arena_bufs.transitions.is_empty();

                    // Check if condition passes:
                    // - Positive condition: must match
                    // - Negative condition: must NOT match
                    let condition_passes = if condition.is_negative {
                        !condition_matched
                    } else {
                        condition_matched
                    };

                    if !condition_passes {
                        all_conditions_pass = false;
                        break; // Fast-fail: one condition failed, no need to check others
                    }
                }

                // Only add transitions if all conditions pass
                if all_conditions_pass {
                    let ptr = mc_nfa.field_matcher_ptr as usize;
                    if let Some(frozen_fm) = self.transition_map.get(&ptr) {
                        // Avoid duplicates
                        if !result.iter().any(|r| Arc::ptr_eq(r, frozen_fm)) {
                            result.push(frozen_fm.clone());
                        }
                    }
                }
            }
        }

        if self.has_alternatives
            && let Transitions::Many(states) = &mut result
        {
            bufs.arena_bufs.dedup_states(states, Arc::as_ptr);
        }
        result
    }
}

/// The last frozen form of a mutable matcher, and the build mode of that
/// freeze. A freeze uses it again if the matcher did not change.
///
/// A frozen matcher contains the frozen forms of its children. Thus a cache is
/// correct only if no matcher below it changed. Two rules keep this true:
/// - Each method that changes a matcher clears the cache of that matcher.
/// - An add gets to a matcher only from the root, through all its ancestors,
///   and it changes (and thus clears) each of them.
pub struct FrozenCache<T>(RefCell<Option<(MatcherBuildMode, Arc<T>)>>);

impl<T> Default for FrozenCache<T> {
    fn default() -> Self {
        Self(RefCell::new(None))
    }
}

impl<T> FrozenCache<T> {
    pub fn clear(&self) {
        self.0.borrow_mut().take();
    }

    fn get(&self, mode: MatcherBuildMode) -> Option<Arc<T>> {
        match &*self.0.borrow() {
            Some((frozen_mode, frozen)) if *frozen_mode == mode => Some(frozen.clone()),
            _ => None,
        }
    }

    fn set(&self, mode: MatcherBuildMode, frozen: &Arc<T>) {
        *self.0.borrow_mut() = Some((mode, frozen.clone()));
    }
}

/// Internal state for building patterns (protected by mutex)
struct BuildState<X: Clone + Eq + Hash> {
    /// The mutable root for building
    root: Rc<MutableFieldMatcher<X>>,
}

// SAFETY: BuildState is only ever accessed through a Mutex lock in ThreadSafeCoreMatcher.
// The Rc<MutableFieldMatcher> is never shared between threads - it's always accessed
// while holding the mutex lock. This makes it safe to implement Send.
unsafe impl<X: Clone + Eq + Hash + Send> Send for BuildState<X> {}

impl<X: Clone + Eq + Hash> BuildState<X> {
    fn new() -> Self {
        Self {
            root: Rc::new(MutableFieldMatcher::new()),
        }
    }
}

/// Thread-safe core matcher using automaton-based matching.
///
/// This matcher is `Send + Sync`, allowing concurrent access from multiple threads.
/// Pattern addition is serialized via a mutex. Matching is lock-free in steady state
/// but lazily freezes the mutable structures on the first match after pattern additions,
/// so a batch of adds causes one freeze. A freeze does again only the matchers
/// that changed since the last freeze.
///
/// See `tests::test_thread_safe_core_matcher_basic` for usage example.
pub struct ThreadSafeCoreMatcher<X: Clone + Eq + Hash + Send + Sync> {
    /// The frozen root - atomically swappable, lock-free reads
    root: ArcSwap<FrozenFieldMatcher<X>>,
    /// Mutex protecting pattern building
    build_lock: Mutex<BuildState<X>>,
    /// Flag indicating that patterns were added since the last freeze.
    /// When true, the next match operation will freeze before reading.
    /// This avoids O(n²) cost from freezing after every add_pattern.
    needs_freeze: AtomicBool,
    /// Cap on any single value matcher's arena byte size — the binding
    /// constraint for complex regexps (0 = unlimited). Fixed for the matcher's
    /// lifetime.
    arena_byte_budget: usize,
    /// Maximum field-matcher states during add_pattern (prevents 2^N blowup)
    max_states_per_pattern: usize,
    /// Current [`MatcherBuildMode`] discriminant. Read at freeze time to decide
    /// whether wildcard/regexp NFAs are converted to DFAs. Stored as a `u8` so
    /// it can live in an atomic and be updated without the build lock.
    build_mode: AtomicU8,
}

// ThreadSafeCoreMatcher is Send + Sync because:
// - ArcSwap<T> is Send + Sync when T is Send + Sync
// - Mutex<T> is Send + Sync when T is Send
// - FrozenFieldMatcher is Send + Sync when X is
// - BuildState contains Rc which is !Send, but it's behind a Mutex which makes
//   the ThreadSafeCoreMatcher itself Send + Sync

impl<X: Clone + Eq + Hash + Send + Sync> ThreadSafeCoreMatcher<X> {
    /// Create a new ThreadSafeCoreMatcher with default limits.
    #[must_use]
    pub fn new() -> Self {
        let defaults = crate::PatternLimits::default();
        Self::with_limits(defaults.arena_byte_budget, defaults.max_states_per_pattern)
    }

    /// Create a new ThreadSafeCoreMatcher with custom limits.
    #[must_use]
    pub fn with_limits(arena_byte_budget: usize, max_states_per_pattern: usize) -> Self {
        Self {
            root: ArcSwap::from_pointee(FrozenFieldMatcher::new()),
            build_lock: Mutex::new(BuildState::new()),
            needs_freeze: AtomicBool::new(false),
            arena_byte_budget,
            max_states_per_pattern,
            build_mode: AtomicU8::new(MatcherBuildMode::BuiltForComfort as u8),
        }
    }

    /// Set the build mode. The next freeze — triggered by the following match —
    /// rebuilds the frozen snapshot under the new mode.
    pub fn set_build_mode(&self, mode: MatcherBuildMode) {
        // Hold the build lock. Without it, a freeze that runs now can clear the
        // flag after it froze in the old mode.
        let _build_state = self.build_lock.lock();
        self.build_mode.store(mode as u8, Ordering::Release);
        self.needs_freeze.store(true, Ordering::Release);
    }

    /// Return the current build mode.
    #[must_use]
    pub fn build_mode(&self) -> MatcherBuildMode {
        if self.build_mode.load(Ordering::Acquire) == MatcherBuildMode::BuiltForSpeed as u8 {
            MatcherBuildMode::BuiltForSpeed
        } else {
            MatcherBuildMode::BuiltForComfort
        }
    }

    /// Walk the frozen matcher DAG and accumulate resource-consumption
    /// statistics for every distinct automaton. Because it measures the
    /// materialized matcher (the structures matching actually traverses), the
    /// result reflects the current [`MatcherBuildMode`]: `BuiltForSpeed` reports
    /// the converted DFAs. The DAG is deduplicated by frozen-matcher identity so
    /// arenas reachable via multiple field paths are only counted once. Value
    /// matchers in singleton mode (a stored comparison buffer, no automaton)
    /// contribute the buffer's capacity to the byte estimate.
    ///
    /// Freezes the mutable structures first if patterns were added since the
    /// last match, so this may briefly acquire `build_lock`.
    #[must_use]
    pub fn matcher_stats(&self) -> crate::MatcherStats {
        self.ensure_frozen();
        let root = self.root.load();
        let mut stats = crate::MatcherStats::default();
        Self::for_each_value_matcher(&root, |vm| {
            if let Some(singleton) = vm.singleton_match.as_ref() {
                stats.bytes += singleton.capacity();
            }
            if let Some((ref arena, _)) = vm.main_arena {
                arena.accumulate_matcher_stats(&mut stats);
            }
            if let Some(arenas) = &vm.auxiliary_arenas {
                if let Some((arena, _)) = &arenas.suffix_arena {
                    arena.accumulate_matcher_stats(&mut stats);
                }
                arenas
                    .cidr_trie
                    .arena()
                    .accumulate_matcher_stats(&mut stats);
            }
            for mc in &vm.multi_condition_nfas {
                mc.primary_arena.accumulate_matcher_stats(&mut stats);
                for cond in &mc.conditions {
                    cond.arena.accumulate_matcher_stats(&mut stats);
                }
            }
            if let Some(ref lazy_dfa) = vm.lazy_dfa {
                lazy_dfa.lock().accumulate_matcher_stats(&mut stats);
            }
        });
        stats
    }

    /// Empty every lazy DFA cache reachable from `root`, as if just frozen.
    ///
    /// Matching fills these caches as it goes, so a panic part way through a
    /// match can leave one inconsistent; a caught match panic calls this.
    pub(crate) fn reset_lazy_dfas(root: &FrozenFieldMatcher<X>) {
        Self::for_each_value_matcher(root, |vm| {
            if let Some(ref lazy_dfa) = vm.lazy_dfa {
                lazy_dfa.lock().reset();
            }
        });
    }

    /// Call `visit` once for every distinct value matcher reachable from
    /// `root`, deduplicated by identity since matchers are shared between
    /// field paths.
    fn for_each_value_matcher(
        root: &FrozenFieldMatcher<X>,
        mut visit: impl FnMut(&FrozenValueMatcher<X>),
    ) {
        let mut field_seen: FxHashSet<usize> = FxHashSet::default();
        let mut value_seen: FxHashSet<usize> = FxHashSet::default();
        Self::walk_field_matcher(root, &mut field_seen, &mut value_seen, &mut visit);
    }

    fn walk_field_matcher(
        fm: &FrozenFieldMatcher<X>,
        field_seen: &mut FxHashSet<usize>,
        value_seen: &mut FxHashSet<usize>,
        visit: &mut impl FnMut(&FrozenValueMatcher<X>),
    ) {
        if !field_seen.insert(std::ptr::from_ref(fm) as usize) {
            return;
        }
        for vm in fm.transitions.values() {
            Self::walk_value_matcher(vm, field_seen, value_seen, visit);
        }
        for next in fm.exists_true.values() {
            Self::walk_field_matcher(next, field_seen, value_seen, visit);
        }
        for next in fm.exists_false.values() {
            Self::walk_field_matcher(next, field_seen, value_seen, visit);
        }
    }

    fn walk_value_matcher(
        vm: &FrozenValueMatcher<X>,
        field_seen: &mut FxHashSet<usize>,
        value_seen: &mut FxHashSet<usize>,
        visit: &mut impl FnMut(&FrozenValueMatcher<X>),
    ) {
        if !value_seen.insert(std::ptr::from_ref(vm) as usize) {
            return;
        }
        visit(vm);
        for next in vm.transition_map.values() {
            Self::walk_field_matcher(next, field_seen, value_seen, visit);
        }
        if let Some(ref next) = vm.singleton_transition {
            Self::walk_field_matcher(next, field_seen, value_seen, visit);
        }
    }

    /// The frozen matcher for all patterns added until now. Freezes first if
    /// necessary.
    pub(crate) fn frozen_root(&self) -> arc_swap::Guard<Arc<FrozenFieldMatcher<X>>> {
        self.ensure_frozen();
        self.root.load()
    }

    /// Freeze if patterns were added since the last freeze.
    fn ensure_frozen(&self) {
        if self.needs_freeze.load(Ordering::Acquire) {
            let build_state = self.build_lock.lock();
            // Double-check under lock: another thread may have frozen already
            if self.needs_freeze.load(Ordering::Relaxed) {
                let mode = self.build_mode();
                self.root
                    .store(self.freeze_field_matcher(&build_state.root, mode));
                self.needs_freeze.store(false, Ordering::Release);
            }
        }
    }

    /// Add a pattern with the given identifier.
    ///
    /// This method is thread-safe but serialized - only one pattern can be added at a time.
    /// The pattern is not frozen immediately; the frozen snapshot is updated lazily on
    /// the next match operation, amortizing the freeze cost across batches of adds.
    /// The pattern_fields should be a list of (path, matchers) tuples.
    pub fn add_pattern(
        &self,
        x: X,
        pattern_fields: &[(String, Vec<crate::json::Matcher>)],
    ) -> Result<(), crate::QuaminaError> {
        self.add_pattern_with_budget(
            x,
            pattern_fields,
            InsertBudget::Enforce(self.arena_byte_budget),
        )
    }

    pub(crate) fn replay_pattern(
        &self,
        x: X,
        pattern_fields: &[(String, Vec<crate::json::Matcher>)],
    ) -> Result<(), crate::QuaminaError> {
        self.add_pattern_with_budget(
            x,
            pattern_fields,
            InsertBudget::Replay(self.arena_byte_budget),
        )
    }

    fn add_pattern_with_budget(
        &self,
        x: X,
        pattern_fields: &[(String, Vec<crate::json::Matcher>)],
        budget: InsertBudget,
    ) -> Result<(), crate::QuaminaError> {
        let build_state = self.build_lock.lock();

        // Sort fields lexically by path (like Go)
        let mut sorted_fields: Vec<_> = pattern_fields.to_vec();
        sorted_fields.sort_by(|a, b| a.0.cmp(&b.0));

        // Build using mutable structures
        let mut states: Vec<Rc<MutableFieldMatcher<X>>> = vec![build_state.root.clone()];

        for (path, matchers) in &sorted_fields {
            if matchers.is_empty() {
                continue;
            }

            let mut next_states = Vec::new();

            for state in &states {
                let first_matcher = &matchers[0];
                match first_matcher {
                    crate::json::Matcher::Exists(true) => {
                        let next = state.add_exists(true, path);
                        next_states.push(next);
                    }
                    crate::json::Matcher::Exists(false) => {
                        let next = state.add_exists(false, path);
                        next_states.push(next);
                    }
                    _ => {
                        let nexts = state.add_transition_with_budget(path, matchers, budget)?;
                        next_states.extend(nexts);
                    }
                }
            }

            if next_states.len() > self.max_states_per_pattern {
                return Err(crate::QuaminaError::PatternTooComplex(format!(
                    "field-matcher state count {} exceeds maximum of {}",
                    next_states.len(),
                    self.max_states_per_pattern
                )));
            }
            states = next_states;
        }

        // Mark terminal states with the pattern identifier
        for state in states {
            state.add_match(x.clone());
        }

        // Mark that frozen snapshot needs updating.
        // Freeze is deferred to the next match operation (ensure_frozen),
        // avoiding O(n²) cost from cloning the growing arena after every add.
        self.needs_freeze.store(true, Ordering::Release);
        Ok(())
    }

    /// Collect aggregate arena statistics from all frozen value matchers.
    ///
    /// Ensures the frozen snapshot is up-to-date, then walks the frozen tree
    /// summing stats from every arena (main + suffix + CIDR + multi-condition).
    pub fn arena_stats(&self) -> ArenaStats {
        self.ensure_frozen();
        let root = self.root.load();
        let mut stats = ArenaStats::default();
        let mut field_seen: FxHashSet<usize> = FxHashSet::default();
        let mut value_seen: FxHashSet<usize> = FxHashSet::default();
        Self::collect_fm_stats(&root, &mut stats, &mut field_seen, &mut value_seen);
        stats
    }

    fn collect_fm_stats(
        fm: &FrozenFieldMatcher<X>,
        stats: &mut ArenaStats,
        field_seen: &mut FxHashSet<usize>,
        value_seen: &mut FxHashSet<usize>,
    ) {
        let ptr = std::ptr::from_ref(fm) as usize;
        if !field_seen.insert(ptr) {
            return;
        }
        for vm in fm.transitions.values() {
            Self::collect_vm_stats(vm, stats, field_seen, value_seen);
        }
        for fm_next in fm.exists_true.values() {
            Self::collect_fm_stats(fm_next, stats, field_seen, value_seen);
        }
        for fm_next in fm.exists_false.values() {
            Self::collect_fm_stats(fm_next, stats, field_seen, value_seen);
        }
    }

    fn collect_vm_stats(
        vm: &FrozenValueMatcher<X>,
        stats: &mut ArenaStats,
        field_seen: &mut FxHashSet<usize>,
        value_seen: &mut FxHashSet<usize>,
    ) {
        let ptr = std::ptr::from_ref(vm) as usize;
        if !value_seen.insert(ptr) {
            return;
        }
        if let Some((ref arena, _)) = vm.main_arena {
            stats.add(&arena.stats());
        }
        if let Some(arenas) = &vm.auxiliary_arenas {
            if let Some((arena, _)) = &arenas.suffix_arena {
                stats.add(&arena.stats());
            }
            stats.add(&arenas.cidr_trie.arena().stats());
        }
        for mc in &vm.multi_condition_nfas {
            stats.add(&mc.primary_arena.stats());
            for cond in &mc.conditions {
                stats.add(&cond.arena.stats());
            }
        }
        if let Some(ref lazy_dfa) = vm.lazy_dfa {
            stats.add(&lazy_dfa.lock().nfa_arena_stats());
        }
        // Walk transition_map to reach nested FrozenFieldMatchers
        for fm_next in vm.transition_map.values() {
            Self::collect_fm_stats(fm_next, stats, field_seen, value_seen);
        }
        if let Some(ref fm_next) = vm.singleton_transition {
            Self::collect_fm_stats(fm_next, stats, field_seen, value_seen);
        }
    }

    /// Freeze `mutable` in `mode`. Use the cached frozen form of each matcher
    /// that did not change since it was frozen in that mode.
    fn freeze_field_matcher(
        &self,
        mutable: &MutableFieldMatcher<X>,
        mode: MatcherBuildMode,
    ) -> Arc<FrozenFieldMatcher<X>> {
        if let Some(frozen) = mutable.frozen.get(mode) {
            return frozen;
        }
        let freeze_all = |map: &RefCell<FxHashMap<String, Rc<MutableFieldMatcher<X>>>>| {
            map.borrow()
                .iter()
                .map(|(path, fm)| (path.clone(), self.freeze_field_matcher(fm, mode)))
                .collect()
        };
        let frozen = Arc::new(FrozenFieldMatcher {
            transitions: mutable
                .transitions
                .borrow()
                .iter()
                .map(|(path, vm)| (path.clone(), self.freeze_value_matcher(vm, mode)))
                .collect(),
            matches: mutable.matches.borrow().clone(),
            exists_true: freeze_all(&mutable.exists_true),
            exists_false: freeze_all(&mutable.exists_false),
        });
        mutable.frozen.set(mode, &frozen);
        frozen
    }

    /// Freeze `mutable` in `mode`, as [`Self::freeze_field_matcher`] does.
    fn freeze_value_matcher(
        &self,
        mutable: &MutableValueMatcher<X>,
        mode: MatcherBuildMode,
    ) -> Arc<FrozenValueMatcher<X>> {
        if let Some(frozen) = mutable.frozen.get(mode) {
            return frozen;
        }
        let frozen = Arc::new(self.freeze_value_matcher_contents(mutable, mode));
        mutable.frozen.set(mode, &frozen);
        frozen
    }

    fn freeze_value_matcher_contents(
        &self,
        mutable: &MutableValueMatcher<X>,
        mode: MatcherBuildMode,
    ) -> FrozenValueMatcher<X> {
        // Handle singleton optimization
        let singleton_match = mutable.singleton_match.borrow().clone();
        let singleton_transition = mutable
            .singleton_transition
            .borrow()
            .as_ref()
            .map(|fm| self.freeze_field_matcher(fm, mode));

        // Build transition map for automaton-based matching
        // Use the pointer address as the key - matches what arena traversal returns
        let transition_map = mutable
            .transition_map
            .borrow()
            .iter()
            .map(|(ptr, fm)| (*ptr as usize, self.freeze_field_matcher(fm, mode)))
            .collect();

        // Copy the multi-condition NFAs (for lookaround patterns). Under
        // BuiltForSpeed each of a pattern's automata converts the same way the
        // main arena does, subject to the same state cap and byte budget.
        let mut multi_condition_nfas = mutable.multi_condition_nfas.borrow().clone();
        #[cfg(not(miri))]
        if mode == MatcherBuildMode::BuiltForSpeed {
            for mc in &mut multi_condition_nfas {
                if mc.primary_is_nfa
                    && let Some((arena, start)) =
                        self.converted_dfa(&mc.primary_arena, mc.primary_start)
                {
                    mc.primary_arena = arena;
                    mc.primary_start = start;
                    mc.primary_is_nfa = false;
                }
                for condition in &mut mc.conditions {
                    if condition.is_nfa
                        && let Some((arena, start)) =
                            self.converted_dfa(&condition.arena, condition.start)
                    {
                        condition.arena = arena;
                        condition.start = start;
                        condition.is_nfa = false;
                    }
                }
            }
        }

        // Copy the main_arena (unified arena for all pattern types).
        // Re-freeze table buffers to pick up any in-place modifications
        // (e.g. arena::insert_string) since the last precompute.
        //
        // Three-tier strategy:
        //   Tier 1: Eager DFA — subset construction at freeze time (fast matching)
        //   Tier 2: Lazy DFA — on-demand DFA state caching during matching
        // Tier 3: NFA — full NFA traversal with epsilon closure expansion
        let mut main_arena_is_nfa = *mutable.main_arena_is_nfa.borrow();
        let mut lazy_dfa: Option<Box<Mutex<LazyDfa>>> = None;

        let main_arena = mutable.main_arena.borrow().as_ref().map(|(arena, start)| {
            // Append-merge leaves unreachable history behind the live start, so
            // freeze the compacted reachable subset rather than the build arena.
            let (mut arena, start) = clone_arena_subset(arena, *start);

            // DFA conversion only runs in BuiltForSpeed mode; BuiltForComfort
            // (the default) keeps the NFA and falls straight to Tier 3.
            // Under Miri, skip DFA conversion regardless of mode (FxHashMap/Mutex
            // are ~200× slower under interpretation).
            #[cfg(not(miri))]
            if main_arena_is_nfa && mode == MatcherBuildMode::BuiltForSpeed {
                // Tier 1: Attempt eager NFA→DFA conversion.
                let eager_budget =
                    (arena.len() * EAGER_DFA_BUDGET_MULTIPLIER).min(EAGER_DFA_BUDGET_CAP);
                // The pattern was admitted on the size of its NFA, so whatever
                // replaces that arena answers to the same cap. Falling back a
                // tier costs match speed and nothing else.
                if let Some((dfa_arena, dfa_start)) = arena.nfa_to_dfa(start, eager_budget)
                    && self.within_arena_budget(dfa_arena.byte_size())
                {
                    arena = dfa_arena;
                    main_arena_is_nfa = false;
                    arena.flatten_tables();
                    return (arena, dfa_start);
                }

                // Tier 2: Eager DFA budget exceeded — cache DFA states lazily
                // instead, for as many states as this NFA and the byte budget
                // between them allow. None means Tier 3 (NFA traversal).
                let lazy_budget = self.lazy_dfa_state_budget(eager_budget, &arena);
                if lazy_budget > 0 {
                    lazy_dfa = Some(Box::new(Mutex::new(LazyDfa::new(
                        arena.clone(),
                        start,
                        lazy_budget,
                    ))));
                }
            }

            arena.flatten_tables();
            (arena, start)
        });

        // Copy the suffix_arena (reversed DFA trie for suffix patterns).
        // Freeze tables for the suffix arena too (it skips precompute during build).
        let suffix_arena = mutable
            .suffix_arena
            .borrow()
            .clone()
            .map(|(mut arena, start)| {
                arena.precompute_epsilon_closures();
                arena.flatten_tables();
                (arena, start)
            });

        let cidr_trie = mutable.cidr_trie.borrow();
        let auxiliary_arenas = (suffix_arena.is_some() || !cidr_trie.is_empty()).then(|| {
            Box::new(FrozenAuxiliaryArenas {
                suffix_arena,
                cidr_trie: cidr_trie.to_frozen(),
            })
        });

        FrozenValueMatcher {
            singleton_match,
            singleton_transition,
            has_numbers: mutable.has_numbers.get(),
            has_alternatives: mutable.has_alternatives.get(),
            transition_map,
            multi_condition_nfas,
            main_arena,
            main_arena_is_nfa,
            lazy_dfa,
            auxiliary_arenas,
        }
    }

    /// Whether an arena of `bytes` fits the matcher's cap (0 = unlimited).
    #[cfg(not(miri))]
    const fn within_arena_budget(&self, bytes: usize) -> bool {
        self.arena_byte_budget == 0 || bytes <= self.arena_byte_budget
    }

    /// Convert an NFA arena to a DFA, ready to be traversed in its place.
    ///
    /// `None` when the subset construction runs past its state cap or the
    /// result past the byte budget, leaving the caller on the NFA.
    #[cfg(not(miri))]
    fn converted_dfa(&self, arena: &StateArena, start: StateId) -> Option<(StateArena, StateId)> {
        let state_budget = (arena.len() * EAGER_DFA_BUDGET_MULTIPLIER).min(EAGER_DFA_BUDGET_CAP);
        let (mut dfa_arena, dfa_start) = arena.nfa_to_dfa(start, state_budget)?;
        if !self.within_arena_budget(dfa_arena.byte_size()) {
            return None;
        }
        dfa_arena.flatten_tables();
        Some((dfa_arena, dfa_start))
    }

    /// How many states a lazy DFA cache over `nfa` may hold; zero means the
    /// value matcher is better off staying on NFA traversal.
    ///
    /// An NFA too large to cache cheaply gets none at all, per
    /// [`should_build_lazy_dfa`]. Otherwise the cache keeps its own copy of the
    /// NFA plus a transition table per state, so the byte budget has to cover
    /// the copy first and buys states out of what is left.
    #[cfg(not(miri))]
    fn lazy_dfa_state_budget(&self, eager_budget: usize, nfa: &StateArena) -> usize {
        if !should_build_lazy_dfa(nfa.len()) {
            return 0;
        }

        let states = eager_budget
            .saturating_mul(LAZY_DFA_BUDGET_MULTIPLIER)
            .min(LAZY_DFA_BUDGET_CAP);

        if self.arena_byte_budget == 0 {
            return states;
        }

        let spare = self.arena_byte_budget.saturating_sub(nfa.byte_size());
        states.min(LazyDfa::states_within_bytes(spare))
    }

    /// Match fields against patterns and return matching pattern identifiers.
    ///
    /// Can be called concurrently from multiple threads. Lock-free in steady state;
    /// briefly acquires the build lock on the first call after pattern additions
    /// to freeze the mutable structures into an immutable snapshot.
    pub fn matches_for_fields(&self, fields: &[EventField]) -> Vec<X> {
        self.ensure_frozen();
        let root = self.root.load();

        if fields.is_empty() {
            return Self::collect_exists_false_matches(&root);
        }

        let mut matches = FrozenMatchSet::new();
        TL_MATCH_BUFS.with(|bufs_cell| {
            let mut bufs = bufs_cell.borrow_mut();
            bufs.clear(); // Reset buffers for reuse

            // For each field, try to match from the start state
            for i in 0..fields.len() {
                self.try_to_match(fields, i, &root, &mut matches, &mut bufs);
            }
        });

        matches.into_vec()
    }

    fn try_to_match(
        &self,
        fields: &[EventField],
        index: usize,
        state: &Arc<FrozenFieldMatcher<X>>,
        matches: &mut FrozenMatchSet<X>,
        bufs: &mut NfaBuffers,
    ) {
        let field = &fields[index];

        // Check exists:true transition
        if let Some(exists_trans) = state.exists_true.get(&field.path) {
            for m in &exists_trans.matches {
                matches.add(m.clone());
            }
            for next_idx in (index + 1)..fields.len() {
                if no_array_trail_conflict(&field.array_trail, &fields[next_idx].array_trail) {
                    self.try_to_match(fields, next_idx, exists_trans, matches, bufs);
                }
            }
            self.check_exists_false(state, fields, index, matches, bufs);
        }

        // Check exists:false
        self.check_exists_false(state, fields, index, matches, bufs);

        // Try value transitions
        let next_states =
            state.transition_on(&field.path, field.value.as_bytes(), field.is_number, bufs);

        for next_state in next_states.iter() {
            for m in &next_state.matches {
                matches.add(m.clone());
            }

            for next_idx in (index + 1)..fields.len() {
                if no_array_trail_conflict(&field.array_trail, &fields[next_idx].array_trail) {
                    self.try_to_match(fields, next_idx, next_state, matches, bufs);
                }
            }

            self.check_exists_false(next_state, fields, index, matches, bufs);
        }
    }

    fn check_exists_false(
        &self,
        state: &Arc<FrozenFieldMatcher<X>>,
        fields: &[EventField],
        index: usize,
        matches: &mut FrozenMatchSet<X>,
        bufs: &mut NfaBuffers,
    ) {
        for (path, exists_trans) in &state.exists_false {
            let field_exists = fields
                .binary_search_by(|f| f.path.as_str().cmp(path.as_str()))
                .is_ok();

            if !field_exists {
                for m in &exists_trans.matches {
                    matches.add(m.clone());
                }
                self.try_to_match(fields, index, exists_trans, matches, bufs);
            }
        }
    }

    fn collect_exists_false_matches(state: &Arc<FrozenFieldMatcher<X>>) -> Vec<X> {
        let mut result = Vec::new();
        for exists_trans in state.exists_false.values() {
            result.extend(exists_trans.matches.iter().cloned());
        }
        result
    }

    /// Match fields using zero-copy field references.
    ///
    /// Can be called concurrently from multiple threads. Lock-free in steady state;
    /// briefly acquires the build lock on the first call after pattern additions.
    /// The `bufs` parameter should be a reusable NfaBuffers instance for reduced allocations.
    pub fn matches_for_fields_ref(
        &self,
        fields: &[EventFieldRef<'_>],
        bufs: &mut NfaBuffers,
    ) -> Vec<X> {
        self.ensure_frozen();
        let root = self.root.load();

        if fields.is_empty() {
            return Self::collect_exists_false_matches(&root);
        }

        let mut matches = FrozenMatchSet::new();
        bufs.clear(); // Reset buffers for reuse

        for i in 0..fields.len() {
            self.try_to_match_ref(fields, i, &root, &mut matches, bufs);
        }

        matches.into_vec()
    }

    fn try_to_match_ref(
        &self,
        fields: &[EventFieldRef<'_>],
        index: usize,
        state: &Arc<FrozenFieldMatcher<X>>,
        matches: &mut FrozenMatchSet<X>,
        bufs: &mut NfaBuffers,
    ) {
        let field = &fields[index];

        // Check exists:true transition
        if let Some(exists_trans) = state.exists_true.get(field.path) {
            for m in &exists_trans.matches {
                matches.add(m.clone());
            }
            for next_idx in (index + 1)..fields.len() {
                if no_array_trail_conflict_ref(field.array_trail, fields[next_idx].array_trail) {
                    self.try_to_match_ref(fields, next_idx, exists_trans, matches, bufs);
                }
            }
            self.check_exists_false_ref(state, fields, index, matches, bufs);
        }

        // Check exists:false
        self.check_exists_false_ref(state, fields, index, matches, bufs);

        // Try value transitions
        let next_states = state.transition_on(field.path, field.value, field.is_number, bufs);

        for next_state in next_states.iter() {
            for m in &next_state.matches {
                matches.add(m.clone());
            }

            for next_idx in (index + 1)..fields.len() {
                if no_array_trail_conflict_ref(field.array_trail, fields[next_idx].array_trail) {
                    self.try_to_match_ref(fields, next_idx, next_state, matches, bufs);
                }
            }

            self.check_exists_false_ref(next_state, fields, index, matches, bufs);
        }
    }

    fn check_exists_false_ref(
        &self,
        state: &Arc<FrozenFieldMatcher<X>>,
        fields: &[EventFieldRef<'_>],
        index: usize,
        matches: &mut FrozenMatchSet<X>,
        bufs: &mut NfaBuffers,
    ) {
        for (path, exists_trans) in &state.exists_false {
            let field_exists = fields
                .binary_search_by(|f| f.path.cmp(path.as_str()))
                .is_ok();

            if !field_exists {
                for m in &exists_trans.matches {
                    matches.add(m.clone());
                }
                self.try_to_match_ref(fields, index, exists_trans, matches, bufs);
            }
        }
    }
}

impl<X: Clone + Eq + Hash + Send + Sync> Default for ThreadSafeCoreMatcher<X> {
    fn default() -> Self {
        Self::new()
    }
}

/// A set of matches (deduplicated) for frozen matcher.
///
/// Uses linear dedup on a Vec instead of a HashSet. This is faster for the
/// common case of few matches (0-10) because it avoids hash table allocation
/// and hashing overhead. Pattern matching typically produces few results.
struct FrozenMatchSet<X: Clone + Eq> {
    matches: Vec<X>,
}

impl<X: Clone + Eq> FrozenMatchSet<X> {
    const fn new() -> Self {
        Self {
            matches: Vec::new(),
        }
    }

    fn add(&mut self, x: X) {
        if !self.matches.contains(&x) {
            self.matches.push(x);
        }
    }

    fn into_vec(self) -> Vec<X> {
        self.matches
    }
}

/// A working value matcher that uses automata for matching
///
/// This demonstrates how automaton-based value matching works.
/// Values are matched by traversing the automaton on the value bytes.
#[derive(Clone, Default)]
pub struct ValueMatcher<X: Clone + Eq + std::hash::Hash> {
    /// The arena-based automaton (arena, start_state)
    arena: Option<(StateArena, StateId)>,
    /// Map from match ID to pattern identifiers
    /// Uses match_id stored in FieldMatcher, which survives FA merging
    pattern_map: FxHashMap<u64, X>,
    /// Counter for generating unique match IDs
    next_match_id: u64,
}

impl<X: Clone + Eq + std::hash::Hash> ValueMatcher<X> {
    /// Create a new empty value matcher
    #[must_use]
    pub fn new() -> Self {
        Self {
            arena: None,
            pattern_map: FxHashMap::default(),
            next_match_id: 1,
        }
    }

    /// Add a string match pattern
    pub fn add_string_match(&mut self, value: &[u8], x: X) {
        let match_id = self.next_match_id;
        self.next_match_id += 1;
        self.pattern_map.insert(match_id, x);

        let next_field = Arc::new(FieldMatcher::with_match_id(match_id));
        let (new_arena, new_start) = make_string_arena_fa(value, next_field);

        self.merge_arena(new_arena, new_start);
    }

    /// Add a prefix match pattern
    pub fn add_prefix_match(&mut self, prefix: &[u8], x: X) {
        let match_id = self.next_match_id;
        self.next_match_id += 1;
        self.pattern_map.insert(match_id, x);

        let next_field = Arc::new(FieldMatcher::with_match_id(match_id));
        let (new_arena, new_start) = make_prefix_arena_fa(prefix, next_field);

        self.merge_arena(new_arena, new_start);
    }

    /// Add a shellstyle pattern
    pub fn add_shellstyle_match(&mut self, pattern: &[u8], x: X) {
        let match_id = self.next_match_id;
        self.next_match_id += 1;
        self.pattern_map.insert(match_id, x);

        let next_field = Arc::new(FieldMatcher::with_match_id(match_id));
        let (new_arena, new_start) = make_shellstyle_arena_fa(pattern, next_field);

        self.merge_arena(new_arena, new_start);
    }

    /// Helper to merge a new arena into the existing one
    fn merge_arena(&mut self, new_arena: StateArena, new_start: StateId) {
        match self.arena.as_mut() {
            Some((existing_arena, existing_start)) => {
                let merged_start =
                    append_merge_arena_nfas(existing_arena, *existing_start, &new_arena, new_start);
                existing_arena.precompute_epsilon_closures();
                *existing_start = merged_start;
            }
            None => {
                self.arena = Some((new_arena, new_start));
            }
        }
    }

    /// Match a value against all patterns
    #[must_use]
    pub fn match_value(&self, value: &[u8]) -> Vec<X> {
        let (arena, start) = match &self.arena {
            Some((a, s)) => (a, *s),
            None => return vec![],
        };

        let mut bufs = ArenaNfaBuffers::new();
        traverse_arena_nfa(arena, start, value, &mut bufs);

        // Map transitions back to pattern identifiers using match_id.
        let mut matches = Vec::new();
        let mut seen_ids = FxHashSet::default();
        for &ptr in &bufs.transitions {
            // SAFETY: Each pointer in bufs.transitions was obtained from Arc::as_ptr()
            // on an Arc<FieldMatcher> stored in the arena's field_transitions. The arena
            // is borrowed immutably for this entire scope (via &self.arena), so the
            // pointed-to FieldMatcher is guaranteed to be alive and immutable.
            let fm = unsafe { &*(ptr as *const FieldMatcher) };
            if let Some(match_id) = fm.match_id
                && seen_ids.insert(match_id)
                && let Some(x) = self.pattern_map.get(&match_id)
            {
                matches.push(x.clone());
            }
        }

        matches
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::json::Matcher;

    #[test]
    fn overlapping_alternatives_visit_each_destination_once() {
        let matcher = ThreadSafeCoreMatcher::new();
        let alternatives = vec![
            Matcher::Exact(r#""bz""#.into()),
            Matcher::Prefix("b".into()),
            Matcher::Suffix("z".into()),
        ];
        let mut bufs = NfaBuffers::new();
        for count in 1..=2 {
            matcher
                .add_pattern(count, &[("x".into(), alternatives.clone())])
                .unwrap();
            let mutable = matcher
                .build_lock
                .lock()
                .root
                .transition_on("x", br#""bz""#, false, &mut bufs);
            assert_eq!(mutable.len(), count);
            let frozen = matcher
                .frozen_root()
                .transition_on("x", br#""bz""#, false, &mut bufs);
            assert_eq!(frozen.iter().count(), count);
        }
    }

    #[test]
    fn test_should_q_encode_truth_table() {
        // Exhaustively covers the `has_numbers && is_number` truth table so every
        // mutation on the guard (`&&`→`||`, body→true/false) flips at least one
        // case and fails the test.
        assert!(should_q_encode(true, true));
        assert!(!should_q_encode(true, false));
        assert!(!should_q_encode(false, true));
        assert!(!should_q_encode(false, false));
    }

    #[cfg(not(miri))]
    #[test]
    fn test_should_build_lazy_dfa_boundary() {
        // Boundary check on `arena_len <= EAGER_DFA_BUDGET_CAP`. Tests above,
        // at, and below the boundary so every comparison-operator mutation
        // (`<=`→`<`, `==`, `>`, `>=`, body→true/false) breaks at least one case.
        assert!(should_build_lazy_dfa(0));
        assert!(should_build_lazy_dfa(EAGER_DFA_BUDGET_CAP - 1));
        assert!(should_build_lazy_dfa(EAGER_DFA_BUDGET_CAP));
        assert!(!should_build_lazy_dfa(EAGER_DFA_BUDGET_CAP + 1));
        assert!(!should_build_lazy_dfa(usize::MAX));
    }

    /// A shellstyle pattern compiles to a nondeterministic arena. In the default
    /// `BuiltForComfort` mode the frozen matcher keeps that NFA; in
    /// `BuiltForSpeed` it is converted to a DFA at freeze time. Skipped under
    /// Miri, which never runs the DFA-conversion path.
    #[cfg(not(miri))]
    #[test]
    fn test_build_mode_controls_freeze_dfa_conversion() {
        fn frozen_main_arena_is_nfa(mode: MatcherBuildMode) -> bool {
            let matcher: ThreadSafeCoreMatcher<String> = ThreadSafeCoreMatcher::new();
            matcher.set_build_mode(mode);
            matcher
                .add_pattern(
                    "p".to_string(),
                    &[("x".to_string(), vec![Matcher::Shellstyle("*z".to_string())])],
                )
                .unwrap();
            // Trigger the lazy freeze so the tier decision is recorded.
            let _ = matcher.matches_for_fields(&[EventField {
                path: "x".to_string(),
                value: "\"az\"".to_string(),
                array_trail: vec![],
                is_number: false,
            }]);
            let root = matcher.root.load();
            let vm = root
                .transitions
                .get("x")
                .expect("value matcher for field x");
            vm.main_arena_is_nfa
        }

        assert!(
            frozen_main_arena_is_nfa(MatcherBuildMode::BuiltForComfort),
            "BuiltForComfort must keep the NFA"
        );
        assert!(
            !frozen_main_arena_is_nfa(MatcherBuildMode::BuiltForSpeed),
            "BuiltForSpeed must convert the NFA to a DFA at freeze time"
        );
    }

    /// Guard against replacing Transitions with a larger type (e.g. SmallVec<[...; 4]> = 48 bytes).
    /// A larger return type from transition_on causes a measurable no-match regression because
    /// try_to_match is recursive and the return value is constructed on every call, even when empty.
    /// See docs/plans/investigate-no-match-regression.md for the full analysis.
    #[test]
    fn transitions_size_must_stay_compact() {
        let size = std::mem::size_of::<Transitions<Arc<FrozenFieldMatcher<String>>>>();
        assert!(
            size <= 24,
            "Transitions<Arc<...>> is {size} bytes, must be <= 24 (Vec size). \
             Larger types cause no-match benchmark regressions in recursive try_to_match."
        );
    }

    #[test]
    fn test_thread_safe_core_matcher_basic() {
        let matcher: ThreadSafeCoreMatcher<String> = ThreadSafeCoreMatcher::new();

        // Add patterns (thread-safe, serialized)
        matcher
            .add_pattern(
                "p1".to_string(),
                &[(
                    "status".to_string(),
                    vec![Matcher::Exact("active".to_string())],
                )],
            )
            .unwrap();

        // Match events (thread-safe, concurrent)
        let fields = vec![EventField {
            path: "status".to_string(),
            value: "active".to_string(),
            array_trail: vec![],
            is_number: false,
        }];
        let pattern_ids = matcher.matches_for_fields(&fields);

        assert_eq!(pattern_ids, vec!["p1".to_string()]);
    }

    /// Test that `matches_for_fields` correctly detects array trail conflicts.
    /// Two fields from the same array but different positions should NOT both
    /// contribute to a multi-field pattern match.
    #[test]
    fn test_matches_for_fields_array_trail_conflict() {
        use crate::json::ArrayPos;

        let matcher: ThreadSafeCoreMatcher<String> = ThreadSafeCoreMatcher::new();

        // Pattern: status == "active" AND level == "high"
        matcher
            .add_pattern(
                "p1".to_string(),
                &[
                    (
                        "level".to_string(),
                        vec![Matcher::Exact("high".to_string())],
                    ),
                    (
                        "status".to_string(),
                        vec![Matcher::Exact("active".to_string())],
                    ),
                ],
            )
            .unwrap();

        // Fields from different positions in the same array → conflict → no match
        let conflicting = vec![
            EventField {
                path: "level".to_string(),
                value: "high".to_string(),
                array_trail: vec![ArrayPos { array: 1, pos: 0 }],
                is_number: false,
            },
            EventField {
                path: "status".to_string(),
                value: "active".to_string(),
                array_trail: vec![ArrayPos { array: 1, pos: 1 }],
                is_number: false,
            },
        ];
        let pattern_ids = matcher.matches_for_fields(&conflicting);
        assert!(
            pattern_ids.is_empty(),
            "Fields from different array positions should conflict: {pattern_ids:?}"
        );

        // Fields from the same position in the same array → no conflict → match
        let compatible = vec![
            EventField {
                path: "level".to_string(),
                value: "high".to_string(),
                array_trail: vec![ArrayPos { array: 1, pos: 0 }],
                is_number: false,
            },
            EventField {
                path: "status".to_string(),
                value: "active".to_string(),
                array_trail: vec![ArrayPos { array: 1, pos: 0 }],
                is_number: false,
            },
        ];
        let pattern_ids = matcher.matches_for_fields(&compatible);
        assert_eq!(pattern_ids, vec!["p1".to_string()]);

        // Fields from different arrays → no conflict → match
        let different_arrays = vec![
            EventField {
                path: "level".to_string(),
                value: "high".to_string(),
                array_trail: vec![ArrayPos { array: 1, pos: 0 }],
                is_number: false,
            },
            EventField {
                path: "status".to_string(),
                value: "active".to_string(),
                array_trail: vec![ArrayPos { array: 2, pos: 1 }],
                is_number: false,
            },
        ];
        let pattern_ids = matcher.matches_for_fields(&different_arrays);
        assert_eq!(pattern_ids, vec!["p1".to_string()]);
    }

    /// Test that `matches_for_fields_ref` correctly handles exists:false patterns.
    #[test]
    fn test_matches_for_fields_ref_exists_false() {
        let matcher: ThreadSafeCoreMatcher<String> = ThreadSafeCoreMatcher::new();

        // Pattern: field "gone" must NOT exist
        matcher
            .add_pattern(
                "p1".to_string(),
                &[("gone".to_string(), vec![Matcher::Exists(false)])],
            )
            .unwrap();

        let mut bufs = NfaBuffers::new();

        // Event without the field → should match
        let fields_without = vec![EventFieldRef {
            path: "other",
            value: b"123",
            array_trail: &[],
            is_number: false,
        }];
        let pattern_ids = matcher.matches_for_fields_ref(&fields_without, &mut bufs);
        assert_eq!(
            pattern_ids,
            vec!["p1".to_string()],
            "exists:false should match when field is absent"
        );

        // Event with the field present → should NOT match
        let fields_with = vec![EventFieldRef {
            path: "gone",
            value: b"here",
            array_trail: &[],
            is_number: false,
        }];
        let pattern_ids = matcher.matches_for_fields_ref(&fields_with, &mut bufs);
        assert!(
            pattern_ids.is_empty(),
            "exists:false should not match when field is present: {pattern_ids:?}"
        );
    }

    /// Test exists:false combined with a value match via the _ref path.
    #[test]
    fn test_matches_for_fields_ref_exists_false_with_value() {
        let matcher: ThreadSafeCoreMatcher<String> = ThreadSafeCoreMatcher::new();

        // Pattern: status == "active" AND "gone" must not exist
        matcher
            .add_pattern(
                "p1".to_string(),
                &[
                    ("gone".to_string(), vec![Matcher::Exists(false)]),
                    (
                        "status".to_string(),
                        vec![Matcher::Exact("active".to_string())],
                    ),
                ],
            )
            .unwrap();

        let mut bufs = NfaBuffers::new();

        // status=active, "gone" absent → match
        let fields_match = vec![EventFieldRef {
            path: "status",
            value: b"active",
            array_trail: &[],
            is_number: false,
        }];
        let pattern_ids = matcher.matches_for_fields_ref(&fields_match, &mut bufs);
        assert_eq!(pattern_ids, vec!["p1".to_string()]);

        // status=active, "gone" present → no match
        let fields_no_match = vec![
            EventFieldRef {
                path: "gone",
                value: b"oops",
                array_trail: &[],
                is_number: false,
            },
            EventFieldRef {
                path: "status",
                value: b"active",
                array_trail: &[],
                is_number: false,
            },
        ];
        let pattern_ids = matcher.matches_for_fields_ref(&fields_no_match, &mut bufs);
        assert_eq!(pattern_ids, Vec::<String>::new());
    }

    // =========================================================================
    // Mutation coverage: try_to_match*, add_pattern, ValueMatcher,
    // ensure_frozen, collect_fm_stats / collect_vm_stats
    // =========================================================================

    /// Helper: TSM with a two-field pattern (level=high AND status=active).
    fn tsm_two_field() -> ThreadSafeCoreMatcher<String> {
        let m: ThreadSafeCoreMatcher<String> = ThreadSafeCoreMatcher::new();
        m.add_pattern(
            "p1".to_string(),
            &[
                (
                    "level".to_string(),
                    vec![Matcher::Exact("high".to_string())],
                ),
                (
                    "status".to_string(),
                    vec![Matcher::Exact("active".to_string())],
                ),
            ],
        )
        .unwrap();
        m
    }

    /// Helper: TSM with a pattern requiring two occurrences of the same field.
    fn tsm_same_field_twice() -> ThreadSafeCoreMatcher<String> {
        let m: ThreadSafeCoreMatcher<String> = ThreadSafeCoreMatcher::new();
        m.add_pattern(
            "p1".to_string(),
            &[
                ("a".to_string(), vec![Matcher::Exact("1".to_string())]),
                ("a".to_string(), vec![Matcher::Exact("1".to_string())]),
            ],
        )
        .unwrap();
        m
    }

    /// Helper: TSM with pattern `exists:true(a) AND a=1`.
    fn tsm_exists_true_then_value() -> ThreadSafeCoreMatcher<String> {
        let m: ThreadSafeCoreMatcher<String> = ThreadSafeCoreMatcher::new();
        m.add_pattern(
            "p1".to_string(),
            &[
                ("a".to_string(), vec![Matcher::Exists(true)]),
                ("a".to_string(), vec![Matcher::Exact("1".to_string())]),
            ],
        )
        .unwrap();
        m
    }

    // -- matches_for_fields (owned EventField) --

    #[test]
    fn test_tsm_multi_field_owned() {
        let m = tsm_two_field();

        // Both fields present → match
        let fields = vec![
            EventField {
                path: "level".to_string(),
                value: "high".to_string(),
                array_trail: vec![],
                is_number: false,
            },
            EventField {
                path: "status".to_string(),
                value: "active".to_string(),
                array_trail: vec![],
                is_number: false,
            },
        ];
        assert_eq!(m.matches_for_fields(&fields), vec!["p1".to_string()]);

        // Only one field → no match (catches index + 1 → index * 1 and replace with ())
        let single = vec![EventField {
            path: "status".to_string(),
            value: "active".to_string(),
            array_trail: vec![],
            is_number: false,
        }];
        assert_eq!(m.matches_for_fields(&single), Vec::<String>::new());
    }

    #[test]
    fn test_tsm_no_self_match_owned() {
        let m = tsm_same_field_twice();

        // Single a=1 must NOT satisfy the pattern (no self-matching)
        let single = vec![EventField {
            path: "a".to_string(),
            value: "1".to_string(),
            array_trail: vec![],
            is_number: false,
        }];
        assert!(
            m.matches_for_fields(&single).is_empty(),
            "single field must not self-match a two-occurrence pattern"
        );

        // Two a=1 fields should match
        let two = vec![
            EventField {
                path: "a".to_string(),
                value: "1".to_string(),
                array_trail: vec![],
                is_number: false,
            },
            EventField {
                path: "a".to_string(),
                value: "1".to_string(),
                array_trail: vec![],
                is_number: false,
            },
        ];
        assert_eq!(m.matches_for_fields(&two), vec!["p1".to_string()]);
    }

    #[test]
    fn test_tsm_exists_true_no_self_match_owned() {
        let m = tsm_exists_true_then_value();

        // Single a=1 must NOT match (exists:true fires, no second field for value check)
        let single = vec![EventField {
            path: "a".to_string(),
            value: "1".to_string(),
            array_trail: vec![],
            is_number: false,
        }];
        assert!(
            m.matches_for_fields(&single).is_empty(),
            "single field must not satisfy exists:true AND value on the same field"
        );

        // Two a=1 fields should match
        let two = vec![
            EventField {
                path: "a".to_string(),
                value: "1".to_string(),
                array_trail: vec![],
                is_number: false,
            },
            EventField {
                path: "a".to_string(),
                value: "1".to_string(),
                array_trail: vec![],
                is_number: false,
            },
        ];
        assert_eq!(m.matches_for_fields(&two), vec!["p1".to_string()]);
    }

    // -- matches_for_fields_ref (borrowed EventFieldRef) --

    #[test]
    fn test_tsm_multi_field_ref() {
        let m = tsm_two_field();
        let mut bufs = NfaBuffers::new();

        let fields = vec![
            EventFieldRef {
                path: "level",
                value: b"high",
                array_trail: &[],
                is_number: false,
            },
            EventFieldRef {
                path: "status",
                value: b"active",
                array_trail: &[],
                is_number: false,
            },
        ];
        assert_eq!(
            m.matches_for_fields_ref(&fields, &mut bufs),
            vec!["p1".to_string()]
        );

        // Only one field → no match
        let single = vec![EventFieldRef {
            path: "status",
            value: b"active",
            array_trail: &[],
            is_number: false,
        }];
        assert_eq!(
            m.matches_for_fields_ref(&single, &mut bufs),
            Vec::<String>::new()
        );
    }

    #[test]
    fn test_tsm_no_self_match_ref() {
        let m = tsm_same_field_twice();
        let mut bufs = NfaBuffers::new();

        let single = vec![EventFieldRef {
            path: "a",
            value: b"1",
            array_trail: &[],
            is_number: false,
        }];
        assert!(
            m.matches_for_fields_ref(&single, &mut bufs).is_empty(),
            "single field must not self-match"
        );

        let two = vec![
            EventFieldRef {
                path: "a",
                value: b"1",
                array_trail: &[],
                is_number: false,
            },
            EventFieldRef {
                path: "a",
                value: b"1",
                array_trail: &[],
                is_number: false,
            },
        ];
        assert_eq!(
            m.matches_for_fields_ref(&two, &mut bufs),
            vec!["p1".to_string()]
        );
    }

    #[test]
    fn test_tsm_exists_true_no_self_match_ref() {
        let m = tsm_exists_true_then_value();
        let mut bufs = NfaBuffers::new();

        let single = vec![EventFieldRef {
            path: "a",
            value: b"1",
            array_trail: &[],
            is_number: false,
        }];
        assert!(
            m.matches_for_fields_ref(&single, &mut bufs).is_empty(),
            "single field must not satisfy exists:true AND value"
        );

        let two = vec![
            EventFieldRef {
                path: "a",
                value: b"1",
                array_trail: &[],
                is_number: false,
            },
            EventFieldRef {
                path: "a",
                value: b"1",
                array_trail: &[],
                is_number: false,
            },
        ];
        assert_eq!(
            m.matches_for_fields_ref(&two, &mut bufs),
            vec!["p1".to_string()]
        );
    }

    // -- matches_for_fields_direct (flatten_json::Field) --

    #[test]
    fn test_tsm_multi_field_direct() {
        use std::sync::Arc;
        let m = tsm_two_field();
        let mut bufs = NfaBuffers::new();

        let fields = vec![
            crate::flatten_json::Field {
                path: Arc::from(b"level".as_slice()),
                val: crate::flatten_json::FieldValue::Borrowed(b"high"),
                array_trail: [].as_slice().into(),
                is_number: false,
            },
            crate::flatten_json::Field {
                path: Arc::from(b"status".as_slice()),
                val: crate::flatten_json::FieldValue::Borrowed(b"active"),
                array_trail: [].as_slice().into(),
                is_number: false,
            },
        ];
        assert_eq!(
            m.frozen_root().matches_for_fields(&fields, &mut bufs),
            vec!["p1".to_string()]
        );

        // Only one field → no match
        let single = vec![crate::flatten_json::Field {
            path: Arc::from(b"status".as_slice()),
            val: crate::flatten_json::FieldValue::Borrowed(b"active"),
            array_trail: [].as_slice().into(),
            is_number: false,
        }];
        assert_eq!(
            m.frozen_root().matches_for_fields(&single, &mut bufs),
            Vec::<String>::new()
        );
    }

    #[test]
    fn test_tsm_no_self_match_direct() {
        use std::sync::Arc;
        let m = tsm_same_field_twice();
        let mut bufs = NfaBuffers::new();

        let single = vec![crate::flatten_json::Field {
            path: Arc::from(b"a".as_slice()),
            val: crate::flatten_json::FieldValue::Borrowed(b"1"),
            array_trail: [].as_slice().into(),
            is_number: false,
        }];
        assert!(
            m.frozen_root()
                .matches_for_fields(&single, &mut bufs)
                .is_empty(),
            "single field must not self-match"
        );

        let two = vec![
            crate::flatten_json::Field {
                path: Arc::from(b"a".as_slice()),
                val: crate::flatten_json::FieldValue::Borrowed(b"1"),
                array_trail: [].as_slice().into(),
                is_number: false,
            },
            crate::flatten_json::Field {
                path: Arc::from(b"a".as_slice()),
                val: crate::flatten_json::FieldValue::Borrowed(b"1"),
                array_trail: [].as_slice().into(),
                is_number: false,
            },
        ];
        assert_eq!(
            m.frozen_root().matches_for_fields(&two, &mut bufs),
            vec!["p1".to_string()]
        );
    }

    #[test]
    fn test_tsm_exists_true_no_self_match_direct() {
        use std::sync::Arc;
        let m = tsm_exists_true_then_value();
        let mut bufs = NfaBuffers::new();

        let single = vec![crate::flatten_json::Field {
            path: Arc::from(b"a".as_slice()),
            val: crate::flatten_json::FieldValue::Borrowed(b"1"),
            array_trail: [].as_slice().into(),
            is_number: false,
        }];
        assert!(
            m.frozen_root()
                .matches_for_fields(&single, &mut bufs)
                .is_empty(),
            "single field must not satisfy exists:true AND value on same field"
        );

        let two = vec![
            crate::flatten_json::Field {
                path: Arc::from(b"a".as_slice()),
                val: crate::flatten_json::FieldValue::Borrowed(b"1"),
                array_trail: [].as_slice().into(),
                is_number: false,
            },
            crate::flatten_json::Field {
                path: Arc::from(b"a".as_slice()),
                val: crate::flatten_json::FieldValue::Borrowed(b"1"),
                array_trail: [].as_slice().into(),
                is_number: false,
            },
        ];
        assert_eq!(
            m.frozen_root().matches_for_fields(&two, &mut bufs),
            vec!["p1".to_string()]
        );
    }

    #[test]
    fn test_tsm_exists_false_direct() {
        use std::sync::Arc;
        let m: ThreadSafeCoreMatcher<String> = ThreadSafeCoreMatcher::new();
        m.add_pattern(
            "p1".to_string(),
            &[("gone".to_string(), vec![Matcher::Exists(false)])],
        )
        .unwrap();
        let mut bufs = NfaBuffers::new();

        // Field "gone" absent → match
        let without = vec![crate::flatten_json::Field {
            path: Arc::from(b"other".as_slice()),
            val: crate::flatten_json::FieldValue::Borrowed(b"123"),
            array_trail: [].as_slice().into(),
            is_number: false,
        }];
        assert_eq!(
            m.frozen_root().matches_for_fields(&without, &mut bufs),
            vec!["p1".to_string()],
            "exists:false should match when field is absent"
        );

        // Field "gone" present → no match
        let with_field = vec![crate::flatten_json::Field {
            path: Arc::from(b"gone".as_slice()),
            val: crate::flatten_json::FieldValue::Borrowed(b"here"),
            array_trail: [].as_slice().into(),
            is_number: false,
        }];
        assert!(
            m.frozen_root()
                .matches_for_fields(&with_field, &mut bufs)
                .is_empty(),
            "exists:false should not match when field is present"
        );
    }

    // -- add_pattern: exists:true and max_states_per_pattern limit --

    #[test]
    fn test_add_pattern_exists_true() {
        let m: ThreadSafeCoreMatcher<String> = ThreadSafeCoreMatcher::new();
        m.add_pattern(
            "p1".to_string(),
            &[("field".to_string(), vec![Matcher::Exists(true)])],
        )
        .unwrap();

        // Field present → match
        let fields = vec![EventField {
            path: "field".to_string(),
            value: "anything".to_string(),
            array_trail: vec![],
            is_number: false,
        }];
        assert_eq!(
            m.matches_for_fields(&fields),
            vec!["p1".to_string()],
            "exists:true should match when field is present"
        );

        // No fields → no match
        assert!(
            m.matches_for_fields(&[]).is_empty(),
            "exists:true should not match when no fields present"
        );
    }

    #[test]
    fn test_add_pattern_max_states_limit() {
        // limit=0: any field with ≥1 matcher creates 1 state (1 > 0) → error
        let m: ThreadSafeCoreMatcher<String> = ThreadSafeCoreMatcher::with_limits(1024 * 1024, 0);
        let result = m.add_pattern(
            "p1".to_string(),
            &[("f".to_string(), vec![Matcher::Exact("v".to_string())])],
        );
        assert!(
            result.is_err(),
            "should fail when state count exceeds max_states_per_pattern"
        );

        // limit=1: single exact matcher creates exactly 1 state (1 > 1 is false) → ok
        let m2: ThreadSafeCoreMatcher<String> = ThreadSafeCoreMatcher::with_limits(1024 * 1024, 1);
        assert!(
            m2.add_pattern(
                "p1".to_string(),
                &[("f".to_string(), vec![Matcher::Exact("v".to_string())])],
            )
            .is_ok(),
            "should succeed when state count equals max_states_per_pattern"
        );
    }

    // -- ValueMatcher --

    #[test]
    fn test_automaton_value_matcher_string_match() {
        let mut avm: ValueMatcher<String> = ValueMatcher::new();
        avm.add_string_match(b"hello", "p1".to_string());
        avm.add_string_match(b"world", "p2".to_string());

        assert_eq!(avm.match_value(b"hello"), vec!["p1".to_string()]);
        assert_eq!(avm.match_value(b"world"), vec!["p2".to_string()]);
        assert_eq!(avm.match_value(b"other"), Vec::<String>::new());
    }

    #[test]
    fn test_automaton_value_matcher_prefix_match() {
        let mut avm: ValueMatcher<String> = ValueMatcher::new();
        avm.add_prefix_match(b"foo", "p1".to_string());
        avm.add_prefix_match(b"bar", "p2".to_string());

        assert_eq!(avm.match_value(b"foobar"), vec!["p1".to_string()]);
        assert_eq!(avm.match_value(b"barbaz"), vec!["p2".to_string()]);
        assert_eq!(avm.match_value(b"baz"), Vec::<String>::new());
    }

    #[test]
    fn test_automaton_value_matcher_shellstyle_match() {
        // Two shellstyle patterns exercise add_shellstyle_match mutations:
        // - replace with (): match_value returns empty
        // - += → *=: both patterns get ID=1, second overwrites first → wrong match
        // - += → -=: second call attempts 0-1 which panics in debug mode
        let mut avm: ValueMatcher<String> = ValueMatcher::new();
        avm.add_shellstyle_match(b"hello", "p1".to_string());
        avm.add_shellstyle_match(b"world", "p2".to_string());

        assert_eq!(avm.match_value(b"hello"), vec!["p1".to_string()]);
        assert_eq!(avm.match_value(b"world"), vec!["p2".to_string()]);
        assert_eq!(avm.match_value(b"other"), Vec::<String>::new());
    }

    #[test]
    fn test_automaton_value_matcher_multi_count() {
        // Three patterns exercise `next_match_id += 1`.
        // With `+= → *=` all IDs stay at 1 (pattern_map last-wins → wrong pattern_ids).
        // With `+= → -=` the second call wraps usize::MAX and panics in debug.
        let mut avm: ValueMatcher<u32> = ValueMatcher::new();
        avm.add_string_match(b"x", 10);
        avm.add_string_match(b"y", 20);
        avm.add_string_match(b"z", 30);

        assert_eq!(avm.match_value(b"x"), vec![10]);
        assert_eq!(avm.match_value(b"y"), vec![20]);
        assert_eq!(avm.match_value(b"z"), vec![30]);
        assert_eq!(avm.match_value(b"w"), []);
    }

    // -- ensure_frozen + collect_fm_stats / collect_vm_stats dedup --

    #[test]
    fn test_arena_stats_non_zero() {
        // Prefix pattern creates an arena with multiple states.
        // If collect_vm_stats has its `!` guard deleted, every state returns
        // immediately before adding stats → state_count stays 0.
        let m: ThreadSafeCoreMatcher<String> = ThreadSafeCoreMatcher::new();
        m.add_pattern(
            "p1".to_string(),
            &[(
                "status".to_string(),
                vec![Matcher::Prefix("act".to_string())],
            )],
        )
        .unwrap();

        let stats = m.arena_stats();
        assert!(
            stats.state_count > 0,
            "arena should have states after adding a prefix pattern; got {stats:?}"
        );
    }

    #[test]
    fn test_freeze_value_matcher_compacts_unreachable_main_arena_states() {
        let matcher: ThreadSafeCoreMatcher<String> = ThreadSafeCoreMatcher::new();
        let vm = Rc::new(MutableValueMatcher::new());
        let (mut arena, start) = make_prefix_arena_fa(b"live", Arc::new(FieldMatcher::new()));
        let reachable_len = clone_arena_subset(&arena, start).0.len();

        let dead = arena.alloc();
        arena[dead]
            .field_transitions
            .push(Arc::new(FieldMatcher::new()));
        let build_len = arena.len();
        assert!(
            build_len > reachable_len,
            "test setup must include unreachable build states"
        );

        *vm.main_arena.borrow_mut() = Some((arena, start));

        let frozen = matcher.freeze_value_matcher(&vm, MatcherBuildMode::BuiltForComfort);
        let (frozen_arena, _) = frozen
            .main_arena
            .as_ref()
            .expect("main arena should freeze");

        assert_eq!(
            frozen_arena.len(),
            reachable_len,
            "freeze should clone only the live reachable subset"
        );
        assert!(
            frozen_arena.len() < build_len,
            "frozen arena must drop unreachable build history"
        );
    }
}
