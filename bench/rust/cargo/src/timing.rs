//! The timing of the rows measured in their own process, shared by the Rust
//! harnesses (`bench/rust/cargo` and `bench/apps/cargo`). It does exactly
//! what `Bench_lib.measure` does on the OCaml side.

use std::cell::Cell;
use std::fmt::Display;
use std::hint::black_box;
use std::time::Instant;

/// The rows a harness runs, from its optional FILTER argument, as
/// `Bench_lib.filter` reads it: every row without one, only the row named
/// exactly FILTER with one, and no row for `--list`, which prints each row's
/// name instead, one per line.
pub enum Filter {
    All,
    List,
    Row { name: String, matched: Cell<bool> },
}

impl Filter {
    pub fn new(arg: Option<&str>) -> Filter {
        match arg {
            None => Filter::All,
            Some("--list") => Filter::List,
            Some(name) => Filter::Row { name: name.to_string(), matched: Cell::new(false) },
        }
    }

    // Whether the row `name` runs; under `List`, prints `name`.
    fn selects(&self, name: &str) -> bool {
        match self {
            Filter::All => true,
            Filter::List => {
                println!("{name}");
                false
            }
            Filter::Row { name: n, matched } => {
                let m = n == name;
                if m {
                    matched.set(true);
                }
                m
            }
        }
    }

    /// Exits with status 1, naming the row on stderr, when the filter names
    /// a row that no `measure` call had.
    pub fn finish(&self) {
        if let Filter::Row { name, matched } = self {
            if !matched.get() {
                eprintln!("no row is named {name:?}");
                std::process::exit(1);
            }
        }
    }
}

// Process CPU time, user and system, in seconds: `getrusage`, as OCaml's
// `Unix.times` reads it.
fn cpu_time() -> f64 {
    let mut ru = std::mem::MaybeUninit::<libc::rusage>::uninit();
    // SAFETY: getrusage fills the whole struct when it returns 0.
    let ru = unsafe {
        assert_eq!(libc::getrusage(libc::RUSAGE_SELF, ru.as_mut_ptr()), 0);
        ru.assume_init()
    };
    let secs = |t: libc::timeval| t.tv_sec as f64 + t.tv_usec as f64 / 1e6;
    secs(ru.ru_utime) + secs(ru.ru_stime)
}

// Best, 10th percentile, median and 90th percentile.
fn quantiles(mut times: Vec<f64>) -> [f64; 4] {
    times.sort_by(|a, b| a.partial_cmp(b).unwrap());
    let pct = |p: usize| times[(times.len() - 1) * p / 100];
    [times[0], pct(10), pct(50), pct(90)]
}

/// One warm-up pass, which also gives the row's result, then `runs` timed
/// passes of `items` items each. Each pass reads the wall clock and the
/// process CPU time (user and system) around the call; CPU time leaves out
/// the time the process spends descheduled. Prints one `RESULT <corpus>
/// <name> <cpu best> <cpu p10> <cpu median> <cpu p90> <wall best> <wall p10>
/// <wall median> <wall p90> <result>` line, in ns per item. Only the rows
/// `filter` selects run, so a process can be measured whole for one row.
pub fn measure<R: Display>(corpus: &str, name: &str, filter: &Filter, items: usize, runs: usize, mut f: impl FnMut() -> R) {
    if !filter.selects(name) {
        return;
    }
    let result = f();
    let times = passes(items, runs, || {
        black_box(f());
    });
    print_result(corpus, name, times, result);
}

/// `measure` for a pass `f` over a state `s` that leaves its result there,
/// each pass rebuilding the same: `result(s)`, read once after the timed
/// passes and not timed, is the row's result, as `Bench_lib.measure_state`
/// reads it.
#[allow(clippy::too_many_arguments)]
pub fn measure_state<S, R: Display>(corpus: &str, name: &str, filter: &Filter, items: usize, runs: usize, s: &mut S, mut f: impl FnMut(&mut S), result: impl FnOnce(&S) -> R) {
    if !filter.selects(name) {
        return;
    }
    f(s);
    let times = passes(items, runs, || f(s));
    print_result(corpus, name, times, result(s));
}

/// `measure_state` for a pass `pass` over `s`, then one more pass,
/// `stamped(s, samples)`, which writes the nanoseconds each of its items
/// takes in `samples`, `items` long, and answers how many it wrote, as
/// `Bench_lib.measure_latency` measures. Prints the `RESULT` line of the timed
/// passes, then `LATENCY <corpus> <name> <median> <p99> <p99.9> <max> <mean>
/// <floor> <result>`, in ns per item, `floor` the median of two reads of the
/// clock with nothing between them, which every item's time includes. Only
/// `bench/apps` has latency rows.
#[allow(dead_code, clippy::too_many_arguments)]
pub fn measure_latency<S, R: Display>(
    corpus: &str,
    name: &str,
    filter: &Filter,
    items: usize,
    runs: usize,
    s: &mut S,
    mut pass: impl FnMut(&mut S),
    mut stamped: impl FnMut(&mut S, &mut [u64]) -> usize,
    result: impl Fn(&S) -> R,
) {
    // The `p`-th per-mille of the first `n` samples, sorted.
    fn permille(a: &[u64], n: usize, p: usize) -> u64 {
        a[(n - 1) * p / 1000]
    }
    if !filter.selects(name) {
        return;
    }
    pass(s);
    let times = passes(items, runs, || pass(s));
    print_result(corpus, name, times, result(s));
    let mut samples = vec![0u64; items];
    for x in samples.iter_mut() {
        let t0 = Instant::now();
        *x = t0.elapsed().as_nanos() as u64;
    }
    samples.sort_unstable();
    let floor = permille(&samples, items, 500);
    let n = stamped(s, &mut samples);
    assert!(n > 0, "{name}: no message stamped");
    let a = &mut samples[..n];
    a.sort_unstable();
    let mean = a.iter().sum::<u64>() as f64 / n as f64;
    println!(
        "LATENCY\t{corpus}\t{name}\t{}\t{}\t{}\t{}\t{mean:.2}\t{floor}\t{}",
        permille(a, n, 500),
        permille(a, n, 990),
        permille(a, n, 999),
        a[n - 1],
        result(s)
    );
}

// The CPU and wall times of `runs` passes of `f`, per item.
fn passes(items: usize, runs: usize, mut f: impl FnMut()) -> (Vec<f64>, Vec<f64>) {
    let items = items as f64;
    let mut cpu = Vec::with_capacity(runs);
    let mut wall = Vec::with_capacity(runs);
    for _ in 0..runs {
        let w0 = Instant::now();
        let c0 = cpu_time();
        f();
        let c1 = cpu_time();
        wall.push(w0.elapsed().as_nanos() as f64 / items);
        cpu.push((c1 - c0) * 1e9 / items);
    }
    (cpu, wall)
}

fn print_result<R: Display>(corpus: &str, name: &str, (cpu, wall): (Vec<f64>, Vec<f64>), result: R) {
    let [c0, c1, c2, c3] = quantiles(cpu);
    let [w0, w1, w2, w3] = quantiles(wall);
    println!("RESULT\t{corpus}\t{name}\t{c0:.2}\t{c1:.2}\t{c2:.2}\t{c3:.2}\t{w0:.2}\t{w1:.2}\t{w2:.2}\t{w3:.2}\t{result}");
}
