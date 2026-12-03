//! A [`Quamina`] that threads can match against while another updates it.

use crate::automaton::FrozenFieldMatcher;
use crate::sync::Mutex;
use crate::{MatchContext, Quamina, QuaminaError};
use arc_swap::ArcSwap;
use std::hash::Hash;
use std::sync::Arc;

/// A [`Quamina`] that threads can match against while another updates it.
///
/// Matches read the last published snapshot of the patterns. They do not take
/// the lock that updates hold, so they do not wait for an update. (A custom
/// flattener and lazy DFA caches have their own locks, as in `Quamina`.)
/// [`update`](Self::update) changes the patterns through a `&mut Quamina`, one
/// update at a time, and then publishes a new snapshot. A match that runs
/// during an update sees the patterns from before or after that update.
///
/// Compared with a `RwLock<Quamina>`, matches continue while patterns change,
/// and the update, not the next match, freezes the new patterns.
///
/// ```
/// use quamina::{Quamina, SharedQuamina};
/// use std::sync::Arc;
///
/// # fn main() -> Result<(), quamina::QuaminaError> {
/// let shared = Arc::new(SharedQuamina::new(Quamina::new()));
/// shared.update(|q| q.add_pattern("p1", r#"{"status": ["active"]}"#))?;
///
/// let reader = Arc::clone(&shared);
/// let matcher = std::thread::spawn(move || reader.matches_for_event(br#"{"status":"active"}"#));
/// shared.update(|q| q.delete_patterns(&"p1"))?;
///
/// // Depending on timing, the match ran before or after the delete.
/// let hits = matcher.join().unwrap()?;
/// assert!(hits == ["p1"] || hits.is_empty());
/// assert!(shared.matches_for_event(br#"{"status":"active"}"#)?.is_empty());
/// # Ok(())
/// # }
/// ```
pub struct SharedQuamina<X: Clone + Eq + Hash + Send + Sync = String> {
    snapshot: ArcSwap<Snapshot<X>>,
    writer: Mutex<Quamina<X>>,
}

/// All that a match reads, published together. Thus a match never uses the
/// automaton of one update with the deleted patterns of a different update.
struct Snapshot<X: Clone + Eq + Hash> {
    root: Arc<FrozenFieldMatcher<X>>,
    matching: MatchContext<X>,
}

impl<X: Clone + Eq + Hash + Send + Sync> Snapshot<X> {
    fn of(q: &Quamina<X>) -> Self {
        Self {
            root: Arc::clone(&q.automaton.frozen_root()),
            matching: q.matching.clone(),
        }
    }
}

impl<X: Clone + Eq + Hash + Send + Sync> SharedQuamina<X> {
    /// Share `q`, with its patterns and settings.
    pub fn new(q: Quamina<X>) -> Self {
        Self {
            snapshot: ArcSwap::from_pointee(Snapshot::of(&q)),
            writer: Mutex::new(q),
        }
    }

    /// Find the patterns that match `event`, as
    /// [`Quamina::matches_for_event`] does.
    ///
    /// # Errors
    ///
    /// The same as [`Quamina::matches_for_event`].
    pub fn matches_for_event(&self, event: &[u8]) -> Result<Vec<X>, QuaminaError> {
        let snapshot = self.snapshot.load();
        snapshot
            .matching
            .matches_for_event(|| &snapshot.root, event)
    }

    /// Run `f` on the patterns, then publish them to later matches.
    ///
    /// Each update freezes the changes that `f` made. Thus one update with many
    /// changes costs less than many updates with one change each.
    ///
    /// An update is not a transaction. When `f` returns, its changes are
    /// published, whatever it returns: if a batch stops at an `Err`, the
    /// changes before the error are published. If `f` panics, the next update
    /// publishes its changes.
    ///
    /// Calling `update` from inside `f` causes a deadlock. To replace a
    /// pattern, see [`Quamina::delete_patterns`].
    ///
    /// ```
    /// # use quamina::{Quamina, SharedQuamina};
    /// let shared = SharedQuamina::new(Quamina::new());
    /// shared.update(|q| {
    ///     q.add_pattern("a", r#"{"x": [1]}"#)?;
    ///     q.add_pattern("b", r#"{"x": [2]}"#)
    /// }).unwrap();
    /// assert_eq!(shared.update(|q| q.pattern_count()), 2);
    /// ```
    pub fn update<R>(&self, f: impl FnOnce(&mut Quamina<X>) -> R) -> R {
        let mut q = self.writer.lock();
        let result = f(&mut q);
        self.snapshot.store(Arc::new(Snapshot::of(&q)));
        result
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{JsonFlattener, QuaminaBuilder};

    fn sorted(mut hits: Vec<String>) -> Vec<String> {
        hits.sort();
        hits
    }

    #[test]
    fn updates_are_visible_to_later_matches() {
        let shared = SharedQuamina::new(Quamina::<String>::new());
        let event = br#"{"a": "x", "b": "y"}"#;
        assert_eq!(shared.matches_for_event(event).unwrap(), [] as [String; 0]);

        shared
            .update(|q| {
                q.add_pattern("pa".into(), r#"{"a": ["x"]}"#)?;
                q.add_pattern("pb".into(), r#"{"b": ["y"]}"#)
            })
            .unwrap();
        assert_eq!(
            sorted(shared.matches_for_event(event).unwrap()),
            ["pa", "pb"]
        );

        shared.update(|q| q.delete_patterns(&"pa".into())).unwrap();
        assert_eq!(shared.matches_for_event(event).unwrap(), ["pb"]);

        assert_eq!(shared.update(Quamina::rebuild), 1);
        assert_eq!(shared.matches_for_event(event).unwrap(), ["pb"]);
    }

    #[test]
    fn matches_during_an_update_see_the_patterns_before_it() {
        let shared = SharedQuamina::new(Quamina::<String>::new());
        let event = br#"{"a": "x"}"#;
        shared
            .update(|q| {
                q.add_pattern("new".into(), r#"{"a": ["x"]}"#)?;
                // Matching doesn't take the lock this update holds.
                assert_eq!(shared.matches_for_event(event)?, [] as [String; 0]);
                Ok::<_, QuaminaError>(())
            })
            .unwrap();
        assert_eq!(shared.matches_for_event(event).unwrap(), ["new"]);
    }

    #[test]
    fn an_update_that_fails_part_way_publishes_what_it_changed() {
        let shared = SharedQuamina::new(Quamina::<String>::new());
        let result = shared.update(|q| {
            q.add_pattern("good".into(), r#"{"a": ["x"]}"#)?;
            q.add_pattern("bad".into(), "not json")
        });
        assert!(result.is_err());
        assert_eq!(
            shared.matches_for_event(br#"{"a": "x"}"#).unwrap(),
            ["good"]
        );
    }

    #[test]
    fn keeps_the_patterns_and_flattener_it_was_given() {
        let mut q = QuaminaBuilder::<String>::new()
            .with_flattener(Box::new(JsonFlattener::new()))
            .unwrap()
            .build()
            .unwrap();
        q.add_pattern("p".into(), r#"{"a": ["x"]}"#).unwrap();
        let shared = SharedQuamina::new(q);
        assert_eq!(shared.matches_for_event(br#"{"a": "x"}"#).unwrap(), ["p"]);
    }

    #[test]
    fn maybe_rebuild_counts_shared_matches() {
        // Delete the odd ids. Small `u32` ids keep this test fast under Miri.
        let shared = SharedQuamina::new(Quamina::<u32>::new());
        shared
            .update(|q| {
                for id in 0..20 {
                    q.add_pattern(id, r#"{"a": ["x"]}"#)?;
                    if id % 2 == 1 {
                        q.delete_patterns(&id)?;
                    }
                }
                Ok::<_, QuaminaError>(())
            })
            .unwrap();
        assert_eq!(shared.update(Quamina::maybe_rebuild), 0);

        // Each match emits 10 ids and filters 10: past both thresholds.
        for _ in 0..50 {
            shared.matches_for_event(br#"{"a": "x"}"#).unwrap();
        }
        assert_eq!(shared.update(Quamina::maybe_rebuild), 10);
        assert_eq!(shared.update(|q| q.pruner_stats().filtered()), 0);
    }

    #[test]
    fn matches_on_an_older_snapshot_miss_the_rebuilt_counts() {
        let shared = SharedQuamina::new(Quamina::<u32>::new());
        shared
            .update(|q| {
                q.add_pattern(0, r#"{"a": ["x"]}"#)?;
                q.delete_patterns(&0)
            })
            .unwrap();
        let old = shared.snapshot.load_full();
        shared.update(Quamina::rebuild);

        // This match uses the old snapshot and ends after the rebuild.
        old.matching
            .matches_for_event(|| &old.root, br#"{"a": "x"}"#)
            .unwrap();
        assert_eq!(shared.update(|q| q.pruner_stats().filtered()), 0);
    }

    #[test]
    fn an_update_shares_what_it_left_unchanged() {
        let shared = SharedQuamina::new(Quamina::<String>::new());
        shared
            .update(|q| {
                q.add_pattern("a".into(), r#"{"a": ["x"]}"#)?;
                q.delete_patterns(&"a".into())
            })
            .unwrap();
        let deleted = || Arc::clone(&shared.snapshot.load().matching.deleted_patterns);
        let before = deleted();
        shared
            .update(|q| q.add_pattern("b".into(), r#"{"b": ["y"]}"#))
            .unwrap();
        assert!(Arc::ptr_eq(&before, &deleted()));
    }

    #[test]
    fn matches_never_see_a_half_applied_update() {
        let shared = SharedQuamina::new(Quamina::<String>::new());
        shared
            .update(|q| q.add_pattern("stable".into(), r#"{"a": ["x"]}"#))
            .unwrap();
        let event = br#"{"a": "x", "b": "y"}"#;
        let done = std::sync::atomic::AtomicBool::new(false);
        std::thread::scope(|s| {
            for _ in 0..2 {
                s.spawn(|| {
                    while !done.load(std::sync::atomic::Ordering::Relaxed) {
                        // "one" and "two" come and go together.
                        let hits = sorted(shared.matches_for_event(event).unwrap());
                        assert!(
                            hits == ["stable"] || hits == ["one", "stable", "two"],
                            "{hits:?}"
                        );
                    }
                });
            }
            // Miri is slow, and the readers spin during each round.
            let rounds = if cfg!(miri) { 3 } else { 200 };
            for i in 0..rounds {
                shared
                    .update(|q| {
                        q.add_pattern("one".into(), r#"{"a": ["x"]}"#)?;
                        q.add_pattern("two".into(), r#"{"b": ["y"]}"#)
                    })
                    .unwrap();
                shared
                    .update(|q| {
                        q.delete_patterns(&"one".into())?;
                        q.delete_patterns(&"two".into())?;
                        if i % 2 == 0 {
                            q.rebuild();
                        }
                        Ok::<_, QuaminaError>(())
                    })
                    .unwrap();
            }
            done.store(true, std::sync::atomic::Ordering::Relaxed);
        });
    }

    /// As `update` documents: the changes of a panicking update are not
    /// published, and the next update publishes them.
    #[test]
    fn the_next_update_publishes_the_changes_of_a_panicking_update() {
        let shared = SharedQuamina::new(Quamina::<String>::new());
        let event = br#"{"a": "x"}"#;
        let panicked = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            shared.update(|q| {
                q.add_pattern("before".into(), r#"{"a": ["x"]}"#).unwrap();
                panic!("panic in update");
            });
        }));
        assert!(panicked.is_err());
        assert_eq!(shared.matches_for_event(event).unwrap(), [] as [String; 0]);

        shared
            .update(|q| q.add_pattern("after".into(), r#"{"a": ["x"]}"#))
            .unwrap();
        assert_eq!(
            sorted(shared.matches_for_event(event).unwrap()),
            ["after", "before"]
        );
    }
}
