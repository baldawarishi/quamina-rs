//! CIDR matching on a canonical form of the event's IP address.
//!
//! An address can be written many ways (`2001:db8::1`, `2001:0DB8:0:0:0:0:0:1`,
//! `::ffff:192.0.2.1`, ...). Rather than build an automaton that accepts every
//! spelling, matching parses the event value once with the standard library and
//! rewrites it into one canonical form: a family tag followed by the address
//! as nibbles, most significant first.
//!
//! - IPv4: `b'4'` + 8 nibbles
//! - IPv6: `b'6'` + 32 nibbles
//!
//! Each nibble is a byte `0x00..=0x0f`. A CIDR is then a path through a
//! deterministic trie: the tag, then the nibbles its prefix fixes, with the
//! pattern's field transition on the state where the prefix ends. When the
//! prefix ends inside a nibble, the transition goes on each child state whose
//! nibble the prefix allows. The trie never shares a state between two paths,
//! so in-place inserts stay correct, and CIDRs that share a prefix share its
//! states.

use std::net::{Ipv4Addr, Ipv6Addr};
use std::sync::Arc;

use super::arena::{ArenaInsertRollback, StateArena, StateId, arena_insert_rollback};
use super::small_table::FieldMatcher;
use crate::json::CidrPattern;

const V4_TAG: u8 = b'4';
const V6_TAG: u8 = b'6';

/// An address in canonical form, kept on the stack.
pub struct CanonicalIp {
    bytes: [u8; 33],
    len: usize,
}

impl CanonicalIp {
    pub fn as_slice(&self) -> &[u8] {
        &self.bytes[..self.len]
    }

    fn new(tag: u8, address: &[u8]) -> Self {
        let mut bytes = [0u8; 33];
        bytes[0] = tag;
        for (i, byte) in address.iter().enumerate() {
            bytes[1 + 2 * i] = byte >> 4;
            bytes[2 + 2 * i] = byte & 0x0f;
        }
        Self {
            bytes,
            len: 1 + 2 * address.len(),
        }
    }
}

/// The canonical form of a JSON string value (with its quotes) that holds an
/// IPv4 or IPv6 address, or `None` for any other value.
///
/// An address is any text the standard library parses: for IPv4, dotted
/// decimal without leading zeros; for IPv6, every form RFC 4291 section 2.2
/// allows. A value with JSON escapes is not decoded, so it is not an address.
pub fn canonical_ip(value: &[u8]) -> Option<CanonicalIp> {
    let text = value.strip_prefix(b"\"")?.strip_suffix(b"\"")?;
    let text = std::str::from_utf8(text).ok()?;
    if text.contains(':') {
        let address: Ipv6Addr = text.parse().ok()?;
        Some(CanonicalIp::new(V6_TAG, &address.octets()))
    } else {
        let address: Ipv4Addr = text.parse().ok()?;
        Some(CanonicalIp::new(V4_TAG, &address.octets()))
    }
}

/// A new, empty CIDR trie and its start state.
pub fn new_cidr_trie() -> (StateArena, StateId) {
    let mut arena = StateArena::new();
    let start = arena.alloc();
    (arena, start)
}

/// The trie path for `cidr`: the bytes its prefix fixes, and, when the prefix
/// ends inside a nibble, the range of values that nibble may take.
fn cidr_path(cidr: &CidrPattern) -> (Vec<u8>, Option<(u8, u8)>) {
    let (tag, network, prefix_len): (u8, &[u8], u8) = match cidr {
        CidrPattern::V4 {
            network,
            prefix_len,
        } => (V4_TAG, network, *prefix_len),
        CidrPattern::V6 {
            network,
            prefix_len,
        } => (V6_TAG, network, *prefix_len),
    };
    let canonical = CanonicalIp::new(tag, network);
    let nibbles = &canonical.as_slice()[1..];
    let full = usize::from(prefix_len / 4);
    let mut path = Vec::with_capacity(1 + full);
    path.push(tag);
    path.extend_from_slice(&nibbles[..full]);
    let partial_bits = prefix_len % 4;
    let last = (partial_bits > 0).then(|| {
        let host_mask = 0x0f >> partial_bits;
        let base = nibbles[full] & !host_mask & 0x0f;
        (base, base + host_mask)
    });
    (path, last)
}

/// Insert `cidr` into the trie at `start`, with `field_matcher` as its field
/// transition. Returns what undoes the insert, to apply in order.
pub fn insert_cidr(
    arena: &mut StateArena,
    start: StateId,
    cidr: &CidrPattern,
    field_matcher: &Arc<FieldMatcher>,
) -> Vec<ArenaInsertRollback> {
    let old_len = arena.len();
    let mut rollbacks = Vec::new();
    let (path, last) = cidr_path(cidr);

    // `fresh` is whether the insert created `current`. A fresh state needs
    // no rollback record: undoing the insert truncates it away, and a record
    // for it would index past the truncated arena.
    let mut current = start;
    let mut fresh = false;
    for &byte in &path {
        (current, fresh) = child(arena, current, fresh, byte, old_len, &mut rollbacks);
    }
    let ends: Vec<(StateId, bool)> = match last {
        None => vec![(current, fresh)],
        Some((low, high)) => (low..=high)
            .map(|nibble| child(arena, current, fresh, nibble, old_len, &mut rollbacks))
            .collect(),
    };
    for (end, end_fresh) in ends {
        if !end_fresh {
            rollbacks.push(arena_insert_rollback(arena, old_len, end));
        }
        arena[end].field_transitions.push(field_matcher.clone());
    }
    rollbacks.reverse();
    rollbacks
}

/// The child of `state` on `byte`, created if it does not exist yet, and
/// whether the insert created it.
fn child(
    arena: &mut StateArena,
    state: StateId,
    fresh: bool,
    byte: u8,
    old_len: usize,
    rollbacks: &mut Vec<ArenaInsertRollback>,
) -> (StateId, bool) {
    let next = arena[state].table.dstep(byte);
    if !next.is_none() {
        return (next, fresh);
    }
    if !fresh {
        rollbacks.push(arena_insert_rollback(arena, old_len, state));
    }
    let next = arena.alloc();
    arena[state].table.set_transition(byte, next);
    (next, true)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::automaton::arena::traverse_arena_dfa;

    fn hits(arena: &StateArena, start: StateId, value: &str) -> usize {
        let Some(canonical) = canonical_ip(format!("\"{value}\"").as_bytes()) else {
            return 0;
        };
        let mut transitions = Vec::new();
        traverse_arena_dfa(arena, start, canonical.as_slice(), &mut transitions);
        transitions.len()
    }

    fn trie(cidrs: &[&str]) -> (StateArena, StateId) {
        let (mut arena, start) = new_cidr_trie();
        for text in cidrs {
            let cidr = CidrPattern::parse(text).expect("valid CIDR");
            let fm = Arc::new(FieldMatcher::with_match_id(1));
            insert_cidr(&mut arena, start, &cidr, &fm);
        }
        arena.precompute_epsilon_closures();
        (arena, start)
    }

    #[test]
    fn test_canonical_ip_forms() {
        let expanded = canonical_ip(b"\"2001:db8:0:0:0:0:0:1\"").unwrap();
        for form in [
            "2001:db8::1",
            "2001:0DB8:0000:0000:0000:0000:0000:0001",
            "2001:db8::0.0.0.1",
        ] {
            let quoted = format!("\"{form}\"");
            let canonical = canonical_ip(quoted.as_bytes()).unwrap();
            assert_eq!(canonical.as_slice(), expanded.as_slice(), "{form}");
        }
        assert_eq!(
            canonical_ip(b"\"10.0.0.1\"").unwrap().as_slice(),
            [V4_TAG, 0, 0xa, 0, 0, 0, 0, 0, 1]
        );
        for not_ip in [
            "\"2001:db8:::1\"",
            "\"010.0.0.1\"",
            "\"hello\"",
            "\"\"",
            "2001:db8::1",
            "\"2001:db8::\\u0031\"",
            "\"fe80::1%eth0\"",
        ] {
            assert!(canonical_ip(not_ip.as_bytes()).is_none(), "{not_ip}");
        }
    }

    #[test]
    fn test_cidr_trie_matches_prefixes() {
        let (arena, start) = trie(&["2001:db8::/32", "10.0.0.0/8", "2001:db8:abcd:ef08::/61"]);
        assert_eq!(hits(&arena, start, "2001:db8::1"), 1);
        assert_eq!(hits(&arena, start, "2001:DB8:ffff::"), 1);
        assert_eq!(hits(&arena, start, "2001:db9::1"), 0);
        assert_eq!(hits(&arena, start, "10.255.0.1"), 1);
        assert_eq!(hits(&arena, start, "11.0.0.1"), 0);
        // /61 fixes the top bit of the 16th nibble: 0xef08..=0xef0f
        assert_eq!(hits(&arena, start, "2001:db8:abcd:ef0f::"), 2);
        assert_eq!(hits(&arena, start, "2001:db8:abcd:ef07::"), 1);
        // IPv4 and IPv6 stay separate families.
        assert_eq!(hits(&arena, start, "::ffff:10.0.0.1"), 0);
    }

    #[test]
    fn test_cidr_trie_zero_and_full_prefixes() {
        let (arena, start) = trie(&["::/0", "0.0.0.0/0", "::1/128", "1.2.3.4/32"]);
        assert_eq!(hits(&arena, start, "::1"), 2);
        assert_eq!(hits(&arena, start, "::2"), 1);
        assert_eq!(hits(&arena, start, "1.2.3.4"), 2);
        assert_eq!(hits(&arena, start, "1.2.3.5"), 1);
    }

    #[test]
    fn test_insert_cidr_rollback_restores_trie() {
        // (existing CIDR, CIDR to add then undo, addresses to check).
        // In the first case the new path leaves the trie above the partial
        // nibble; in the second the partial nibble's parent and one of its
        // children already exist.
        let cases = [
            (
                "2001:db8::/32",
                "2001:db8:1::/63",
                ["2001:db8:1::", "2001:db8:1:1::"],
            ),
            (
                "2001:db8:1::/64",
                "2001:db8:1::/62",
                ["2001:db8:1::", "2001:db8:1:1::"],
            ),
        ];
        for (existing, added, addresses) in cases {
            let (mut arena, start) = trie(&[existing]);
            let expected: Vec<usize> = addresses.iter().map(|a| hits(&arena, start, a)).collect();
            let before = arena.len();
            let cidr = CidrPattern::parse(added).unwrap();
            let fm = Arc::new(FieldMatcher::with_match_id(2));
            let rollbacks = insert_cidr(&mut arena, start, &cidr, &fm);
            arena.precompute_epsilon_closures();
            let with_added: Vec<usize> = addresses.iter().map(|a| hits(&arena, start, a)).collect();
            assert_ne!(with_added, expected, "{added} must change some match");
            for rollback in rollbacks {
                rollback.rollback(&mut arena);
            }
            arena.precompute_epsilon_closures();
            assert_eq!(arena.len(), before, "{added}");
            let after: Vec<usize> = addresses.iter().map(|a| hits(&arena, start, a)).collect();
            assert_eq!(after, expected, "undoing {added}");
        }
    }
}
