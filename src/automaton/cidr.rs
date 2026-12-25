//! A trie for the `cidr` patterns of one field.
//!
//! An IP address has many text forms. Matching parses the event value one time
//! and changes it to a key: a tag for the address family, then the address as
//! nibbles. A CIDR is the start of a key, so it is a path in the trie.

use std::net::{Ipv4Addr, Ipv6Addr};
use std::ops::RangeInclusive;
use std::sync::Arc;

use super::arena::{
    ArenaInsertRollback, StateArena, StateId, check_byte_budget, traverse_arena_dfa,
};
use super::small_table::FieldMatcher;
use crate::QuaminaError;
use crate::json::CidrPattern;

const V4_TAG: u8 = b'4';
const V6_TAG: u8 = b'6';

const START: StateId = StateId::from_index(0);

/// The arena has no states until the first insert.
#[derive(Clone, Default)]
pub struct CidrTrie {
    arena: StateArena,
}

impl CidrTrie {
    pub const fn is_empty(&self) -> bool {
        self.arena.is_empty()
    }

    /// For statistics.
    pub const fn arena(&self) -> &StateArena {
        &self.arena
    }

    /// Add `cidr`, with a transition to `next`. If the trie goes over `budget`
    /// bytes (0 = no limit), return an error and do not change the trie.
    pub fn insert(
        &mut self,
        cidr: &CidrPattern,
        next: Arc<FieldMatcher>,
        budget: usize,
    ) -> Result<(), QuaminaError> {
        let mut rollback = ArenaInsertRollback::begin(&self.arena);
        if self.is_empty() {
            self.arena.alloc();
        }

        let (path, ends) = cidr_path(cidr);
        let mut state = START;
        for byte in path {
            state = self.child(state, byte, &mut rollback);
        }
        for byte in ends {
            let end = self.child(state, byte, &mut rollback);
            rollback.record(&self.arena, end);
            self.arena[end].field_transitions.push(next.clone());
        }

        check_byte_budget(self.arena.estimated_byte_size(), budget)
            .inspect_err(|_| rollback.rollback(&mut self.arena))
    }

    /// The child of `state` on `byte`. Make it if it does not exist.
    fn child(&mut self, state: StateId, byte: u8, rollback: &mut ArenaInsertRollback) -> StateId {
        let existing = self.arena[state].table.dstep(byte);
        if !existing.is_none() {
            return existing;
        }
        let child = self.arena.alloc();
        rollback.record(&self.arena, state);
        self.arena[state].table.set_transition(byte, child);
        child
    }

    /// Append the transitions of each CIDR that contains `value`, a JSON value.
    /// A value that is not a string with an IP address has none.
    pub fn collect_transitions(&self, value: &[u8], transitions: &mut Vec<usize>) {
        if !self.is_empty()
            && let Some(key) = Key::parse(value)
        {
            traverse_arena_dfa(&self.arena, START, key.as_slice(), transitions);
        }
    }

    /// A copy with the lookup tables that make matching fast.
    pub fn to_frozen(&self) -> Self {
        let mut frozen = self.clone();
        frozen.arena.precompute_epsilon_closures();
        frozen.arena.flatten_tables();
        frozen
    }
}

/// An address as a path in the trie: a tag, then one byte for each nibble.
struct Key {
    bytes: [u8; 33],
    len: usize,
}

impl Key {
    fn new(tag: u8, address: &[u8]) -> Self {
        let mut bytes = [tag; 33];
        for (i, byte) in address.iter().enumerate() {
            bytes[1 + 2 * i] = byte >> 4;
            bytes[2 + 2 * i] = byte & 0x0f;
        }
        Self {
            bytes,
            len: 1 + 2 * address.len(),
        }
    }

    fn parse(value: &[u8]) -> Option<Self> {
        let text = value.strip_prefix(b"\"")?.strip_suffix(b"\"")?;
        let text = std::str::from_utf8(text).ok()?;
        if text.contains(':') {
            let address: Ipv6Addr = text.parse().ok()?;
            Some(Self::new(V6_TAG, &address.octets()))
        } else {
            let address: Ipv4Addr = text.parse().ok()?;
            Some(Self::new(V4_TAG, &address.octets()))
        }
    }

    fn as_slice(&self) -> &[u8] {
        &self.bytes[..self.len]
    }
}

/// The path of `cidr`: the bytes before the last step, then the bytes that the
/// last step accepts. A prefix that ends in a nibble accepts more than one.
fn cidr_path(cidr: &CidrPattern) -> (Vec<u8>, RangeInclusive<u8>) {
    let (key, prefix_len) = match cidr {
        CidrPattern::V4 {
            network,
            prefix_len,
        } => (Key::new(V4_TAG, network), *prefix_len),
        CidrPattern::V6 {
            network,
            prefix_len,
        } => (Key::new(V6_TAG, network), *prefix_len),
    };
    let bytes = key.as_slice();
    let last = usize::from(prefix_len.div_ceil(4));
    let host_mask = match prefix_len % 4 {
        0 => 0,
        fixed_bits => 0x0f >> fixed_bits,
    };
    let ends = bytes[last]..=bytes[last] + host_mask;
    (bytes[..last].to_vec(), ends)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn insert(trie: &mut CidrTrie, cidr: &str, budget: usize) -> Result<(), QuaminaError> {
        let cidr = CidrPattern::parse(cidr).expect("valid CIDR");
        trie.insert(&cidr, Arc::new(FieldMatcher::new()), budget)
    }

    fn trie(cidrs: &[&str]) -> CidrTrie {
        let mut trie = CidrTrie::default();
        for cidr in cidrs {
            insert(&mut trie, cidr, 0).unwrap();
        }
        trie
    }

    fn hits(trie: &CidrTrie, address: &str) -> usize {
        let mut transitions = Vec::new();
        trie.collect_transitions(format!("\"{address}\"").as_bytes(), &mut transitions);
        transitions.len()
    }

    #[test]
    fn test_address_forms() {
        let trie = trie(&["2001:db8::1/128", "10.0.0.1/32"]);
        for address in [
            "2001:db8::1",
            "2001:0DB8:0000:0000:0000:0000:0000:0001",
            "2001:db8::0.0.0.1",
            "10.0.0.1",
        ] {
            assert_eq!(hits(&trie, address), 1, "{address}");
        }
        for text in [
            "2001:db8:::1",
            "2001:db8::1%eth0",
            "::ffff:10.0.0.1",
            "010.0.0.1",
            "hello",
            "",
        ] {
            assert_eq!(hits(&trie, text), 0, "{text}");
        }
        let mut transitions = Vec::new();
        trie.collect_transitions(b"10.0.0.1", &mut transitions);
        assert!(
            transitions.is_empty(),
            "a value without quotes is no string"
        );
    }

    /// Check the first and last address of each prefix length, and the
    /// addresses immediately outside.
    fn check_bounds(bits: u32, address: u128, text: impl Fn(u128) -> String) {
        let max = u128::MAX >> (128 - bits);
        for prefix_len in 0..=bits {
            let host_mask = max.checked_shr(prefix_len).unwrap_or(0);
            let first = address & !host_mask;
            let last = address | host_mask;
            let trie = trie(&[&format!("{}/{prefix_len}", text(address))]);
            assert_eq!(hits(&trie, &text(first)), 1, "/{prefix_len} first");
            assert_eq!(hits(&trie, &text(last)), 1, "/{prefix_len} last");
            if first > 0 {
                assert_eq!(hits(&trie, &text(first - 1)), 0, "/{prefix_len} below");
            }
            if last < max {
                assert_eq!(hits(&trie, &text(last + 1)), 0, "/{prefix_len} above");
            }
        }
    }

    // MIRI SKIP RATIONALE: 162 tries. The other tests here use the same code.
    #[test]
    #[cfg_attr(miri, ignore)]
    fn test_bounds_of_each_prefix_length() {
        check_bounds(32, 0xa5c3_3c96, |bits| {
            Ipv4Addr::from(u32::try_from(bits).unwrap()).to_string()
        });
        check_bounds(128, 0xa5c3_3c96_0f1e_2d4b_8778_1001_fe01_5aa5, |bits| {
            Ipv6Addr::from(bits).to_string()
        });
    }

    #[test]
    fn test_nested_cidrs() {
        let trie = trie(&["::/0", "2001:db8::/32", "2001:db8:8::/45", "0.0.0.0/0"]);
        assert_eq!(hits(&trie, "2001:db8:f::"), 3);
        assert_eq!(hits(&trie, "2001:db8:7::"), 2);
        assert_eq!(hits(&trie, "2001:db9::"), 1);
        assert_eq!(hits(&trie, "10.0.0.1"), 1);
    }

    #[test]
    fn test_refused_insert_changes_nothing() {
        // The refused path starts at a new state, or at states that exist.
        for (existing, refused) in [
            (&[][..], "::1/128"),
            (&["2001:db8::/32"], "2001:db8:1::/63"),
            (&["2001:db8:1::/64"], "2001:db8:1::/62"),
        ] {
            let mut trie = trie(existing);
            let state = |trie: &CidrTrie| {
                (
                    trie.arena.len(),
                    trie.arena.estimated_byte_size(),
                    ["::1", "2001:db8:1::", "2001:db8:1:1::"].map(|a| hits(trie, a)),
                )
            };
            let before = state(&trie);
            assert!(insert(&mut trie, refused, 1).is_err());
            assert_eq!(state(&trie), before, "{refused}");
            insert(&mut trie, refused, 0).unwrap();
            assert_ne!(state(&trie), before, "{refused}");
        }
    }
}
