//! Match throughput and latency while one thread keeps changing patterns.
//!
//! Compares `RwLock<Quamina>` with `SharedQuamina`. The writer deletes and
//! re-adds a pattern each cycle and rebuilds every `REBUILD_EVERY` cycles,
//! either flat out ("hot"), once a millisecond ("paced"), or not at all.
//!
//! Run: `cargo bench --bench concurrent_update`
//! Env: `QUAMINA_BENCH_SECS` (default 2) seconds per configuration.

use parking_lot::RwLock;
use quamina::{Quamina, SharedQuamina};
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::time::{Duration, Instant};

const PATTERNS: usize = 2000;
const FIELDS: usize = 20;
const EVENTS: usize = 256;
const REBUILD_EVERY: usize = 100;

fn pattern(i: usize) -> String {
    let field = i % FIELDS;
    match i % 10 {
        8 => format!(r#"{{"f{field}": [{{"prefix": "v{i}"}}]}}"#),
        9 => format!(r#"{{"f{field}": [{{"shellstyle": "v*{i}"}}]}}"#),
        _ => format!(r#"{{"f{field}": ["v{i}"]}}"#),
    }
}

fn events() -> Vec<Vec<u8>> {
    (0..EVENTS)
        .map(|e| {
            let fields: Vec<String> = (0..FIELDS)
                .map(|f| {
                    let i = (e * 37 + f * 101) % PATTERNS;
                    // Land on a pattern for this field about half the time.
                    let i = if e % 2 == 0 { i - i % FIELDS + f } else { i };
                    format!(r#""f{f}": "v{i}""#)
                })
                .collect();
            format!("{{{}}}", fields.join(", ")).into_bytes()
        })
        .collect()
}

fn build() -> Quamina<String> {
    let mut q = Quamina::new();
    for i in 0..PATTERNS {
        q.add_pattern(format!("p{i}"), &pattern(i)).unwrap();
    }
    q
}

/// Delete and re-add pattern `id`, then rebuild if `rebuild`.
fn churn(q: &mut Quamina<String>, id: usize, rebuild: bool) {
    let key = format!("p{id}");
    q.delete_patterns(&key).unwrap();
    q.add_pattern(key, &pattern(id)).unwrap();
    if rebuild {
        q.rebuild();
    }
}

trait Target: Sync {
    fn matches(&self, event: &[u8]) -> usize;
    fn churn(&self, id: usize, rebuild: bool);
}

impl Target for RwLock<Quamina<String>> {
    fn matches(&self, event: &[u8]) -> usize {
        self.read().matches_for_event(event).unwrap().len()
    }
    fn churn(&self, id: usize, rebuild: bool) {
        churn(&mut self.write(), id, rebuild);
    }
}

impl Target for SharedQuamina<String> {
    fn matches(&self, event: &[u8]) -> usize {
        self.matches_for_event(event).unwrap().len()
    }
    fn churn(&self, id: usize, rebuild: bool) {
        self.update(|q| churn(q, id, rebuild));
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Writer {
    None,
    Paced,
    Hot,
}

/// Reads and writer cycles per second, and read latency percentiles in ns.
fn run(target: &dyn Target, readers: usize, writer: Writer, dur: Duration) -> [u64; 5] {
    let events = events();
    let stop = AtomicBool::new(false);
    let reads = AtomicUsize::new(0);
    let cycles_done = AtomicUsize::new(0);
    let mut latencies: Vec<u64> = Vec::new();

    std::thread::scope(|s| {
        let handles: Vec<_> = (0..readers)
            .map(|r| {
                let (events, stop, reads) = (&events, &stop, &reads);
                s.spawn(move || {
                    let mut latencies = Vec::new();
                    let mut n = 0;
                    while !stop.load(Ordering::Relaxed) {
                        let event = &events[(n + r * 17) % events.len()];
                        let t = Instant::now();
                        std::hint::black_box(target.matches(event));
                        if n % 8 == 0 {
                            latencies.push(u64::try_from(t.elapsed().as_nanos()).unwrap());
                        }
                        n += 1;
                    }
                    reads.fetch_add(n, Ordering::Relaxed);
                    latencies
                })
            })
            .collect();

        if writer != Writer::None {
            let (stop, cycles_done) = (&stop, &cycles_done);
            s.spawn(move || {
                let mut cycle = 0;
                while !stop.load(Ordering::Relaxed) {
                    cycle += 1;
                    target.churn((cycle * 7919) % PATTERNS, cycle % REBUILD_EVERY == 0);
                    if writer == Writer::Paced {
                        std::thread::sleep(Duration::from_millis(1));
                    }
                }
                cycles_done.store(cycle, Ordering::Relaxed);
            });
        }

        std::thread::sleep(dur);
        stop.store(true, Ordering::Relaxed);
        for h in handles {
            latencies.extend(h.join().unwrap());
        }
    });

    latencies.sort_unstable();
    let pct = |p: usize| latencies[(latencies.len() - 1) * p / 100];
    let per_sec = |n: &AtomicUsize| {
        u64::try_from(n.load(Ordering::Relaxed) as u128 * 1000 / dur.as_millis()).unwrap()
    };
    [
        per_sec(&reads),
        pct(50),
        pct(99),
        *latencies.last().unwrap(),
        per_sec(&cycles_done),
    ]
}

fn main() {
    let secs: f64 = std::env::var("QUAMINA_BENCH_SECS")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(2.0);
    let dur = Duration::from_secs_f64(secs);

    println!(
        "{:<7} {:>7} {:<6} {:>10} {:>8} {:>8} {:>10} {:>8}",
        "target", "readers", "writer", "reads/s", "p50 ns", "p99 ns", "max ns", "writes/s"
    );
    for readers in [1, 3] {
        for writer in [Writer::None, Writer::Paced, Writer::Hot] {
            let rwlock = RwLock::new(build());
            let shared = SharedQuamina::new(build());
            let targets: [(&str, &dyn Target); 2] = [("rwlock", &rwlock), ("shared", &shared)];
            for (name, target) in targets {
                let [reads, p50, p99, max, cycles_done] = run(target, readers, writer, dur);
                println!(
                    "{name:<7} {readers:>7} {:<6} {reads:>10} {p50:>8} {p99:>8} {max:>10} {cycles_done:>8}",
                    format!("{writer:?}").to_lowercase(),
                );
            }
        }
    }
}
