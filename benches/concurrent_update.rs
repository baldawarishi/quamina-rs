//! Match throughput and latency while one thread keeps changing patterns.
//!
//! Compares `RwLock<Quamina>` with `SharedQuamina`. In each cycle, the writer
//! deletes a pattern and adds it again. Every `REBUILD_EVERY` cycles, it also
//! rebuilds. The writer runs without pause ("hot"), once each millisecond
//! ("paced"), or not at all. The patterns use 20 fields, or only one field: then
//! each update freezes the full value matcher of that field again.
//!
//! Run: `cargo bench --bench concurrent_update`
//! Env: `QUAMINA_BENCH_SECS` (default 2) seconds per configuration.

use quamina::{Quamina, SharedQuamina};
use std::sync::RwLock;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::time::{Duration, Instant};

const PATTERNS: usize = 2000;
const EVENTS: usize = 256;
const REBUILD_EVERY: usize = 100;

fn pattern(i: usize, fields: usize) -> String {
    let field = i % fields;
    match i % 10 {
        8 => format!(r#"{{"f{field}": [{{"prefix": "v{i}"}}]}}"#),
        9 => format!(r#"{{"f{field}": [{{"shellstyle": "v*{i}"}}]}}"#),
        _ => format!(r#"{{"f{field}": ["v{i}"]}}"#),
    }
}

fn events(fields: usize) -> Vec<Vec<u8>> {
    (0..EVENTS)
        .map(|e| {
            let members: Vec<String> = (0..fields)
                .map(|f| {
                    let i = (e * 37 + f * 101) % PATTERNS;
                    // About half of the values match a pattern on this field.
                    let i = if e % 2 == 0 { i - i % fields + f } else { i };
                    format!(r#""f{f}": "v{i}""#)
                })
                .collect();
            format!("{{{}}}", members.join(", ")).into_bytes()
        })
        .collect()
}

fn build(fields: usize) -> Quamina<String> {
    let mut q = Quamina::new();
    for i in 0..PATTERNS {
        q.add_pattern(format!("p{i}"), &pattern(i, fields)).unwrap();
    }
    q
}

/// Delete and re-add pattern `id`, then rebuild if `rebuild`.
fn churn(q: &mut Quamina<String>, id: usize, fields: usize, rebuild: bool) {
    let key = format!("p{id}");
    q.delete_patterns(&key).unwrap();
    q.add_pattern(key, &pattern(id, fields)).unwrap();
    if rebuild {
        q.rebuild();
    }
}

trait Target: Sync {
    fn matches(&self, event: &[u8]) -> usize;
    fn churn(&self, id: usize, fields: usize, rebuild: bool);
}

impl Target for RwLock<Quamina<String>> {
    fn matches(&self, event: &[u8]) -> usize {
        self.read().unwrap().matches_for_event(event).unwrap().len()
    }
    fn churn(&self, id: usize, fields: usize, rebuild: bool) {
        churn(&mut self.write().unwrap(), id, fields, rebuild);
    }
}

impl Target for SharedQuamina<String> {
    fn matches(&self, event: &[u8]) -> usize {
        self.matches_for_event(event).unwrap().len()
    }
    fn churn(&self, id: usize, fields: usize, rebuild: bool) {
        self.update(|q| churn(q, id, fields, rebuild));
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Writer {
    None,
    Paced,
    Hot,
}

/// Reads per second, read latency p50, p99 and max in ns, and write latency
/// p50 and p99 in µs.
fn run(
    target: &dyn Target,
    fields: usize,
    readers: usize,
    writer: Writer,
    dur: Duration,
) -> [u64; 6] {
    let events = events(fields);
    let stop = AtomicBool::new(false);
    let reads = AtomicUsize::new(0);
    let mut latencies: Vec<u64> = Vec::new();
    let mut write_latencies: Vec<u64> = vec![0];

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

        let writer = (writer != Writer::None).then(|| {
            let stop = &stop;
            s.spawn(move || {
                let mut latencies = Vec::new();
                let mut cycle = 0;
                while !stop.load(Ordering::Relaxed) {
                    cycle += 1;
                    let t = Instant::now();
                    let id = (cycle * 7919) % PATTERNS;
                    target.churn(id, fields, cycle % REBUILD_EVERY == 0);
                    latencies.push(u64::try_from(t.elapsed().as_micros()).unwrap());
                    if writer == Writer::Paced {
                        std::thread::sleep(Duration::from_millis(1));
                    }
                }
                latencies
            })
        });

        std::thread::sleep(dur);
        stop.store(true, Ordering::Relaxed);
        for h in handles {
            latencies.extend(h.join().unwrap());
        }
        if let Some(h) = writer {
            write_latencies = h.join().unwrap();
        }
    });

    let pct = |latencies: &mut Vec<u64>, p: usize| {
        latencies.sort_unstable();
        latencies[(latencies.len() - 1) * p / 100]
    };
    let reads = u64::try_from(reads.load(Ordering::Relaxed) as u128 * 1000 / dur.as_millis());
    [
        reads.unwrap(),
        pct(&mut latencies, 50),
        pct(&mut latencies, 99),
        pct(&mut latencies, 100),
        pct(&mut write_latencies, 50),
        pct(&mut write_latencies, 99),
    ]
}

fn main() {
    let secs: f64 = std::env::var("QUAMINA_BENCH_SECS")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(2.0);
    let dur = Duration::from_secs_f64(secs);

    println!(
        "{:<7} {:>6} {:>7} {:<6} {:>10} {:>8} {:>8} {:>10} {:>9} {:>9}",
        "target",
        "fields",
        "readers",
        "writer",
        "reads/s",
        "p50 ns",
        "p99 ns",
        "max ns",
        "write p50",
        "write p99"
    );
    for fields in [20, 1] {
        for readers in [1, 3] {
            for writer in [Writer::None, Writer::Paced, Writer::Hot] {
                let rwlock = RwLock::new(build(fields));
                let shared = SharedQuamina::new(build(fields));
                let targets: [(&str, &dyn Target); 2] = [("rwlock", &rwlock), ("shared", &shared)];
                for (name, target) in targets {
                    let [reads, p50, p99, max, w50, w99] =
                        run(target, fields, readers, writer, dur);
                    println!(
                        "{name:<7} {fields:>6} {readers:>7} {:<6} {reads:>10} {p50:>8} {p99:>8} {max:>10} {:>9} {:>9}",
                        format!("{writer:?}").to_lowercase(),
                        format!("{w50}µs"),
                        format!("{w99}µs"),
                    );
                }
            }
        }
    }
}
