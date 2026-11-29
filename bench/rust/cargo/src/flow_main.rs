//! `wire-bench-flow FILE RUNS [ROW | --list]`: the flow classifier of
//! `flow.rs` on a capture. A binary of its own, apart from the packet-stack
//! rows of `wire-bench-rust` and the parse rows of `wire-bench-flow-parse`,
//! so that no crate function a row calls has more callers than in a binary
//! of that row's benchmark alone: with the classifier in `wire-bench-rust`,
//! LLVM left smoltcp's `next_header` out of line in its packet-stack row.

// The flow rows use `timing::measure_state` only.
#[allow(dead_code)]
mod timing;

#[path = "gen/eth.rs"]
mod eth;
#[path = "gen/ipv4.rs"]
mod ipv4;
#[path = "gen/ipv6.rs"]
mod ipv6;
#[path = "gen/tcp.rs"]
mod tcp;
#[path = "gen/udp.rs"]
mod udp;
#[path = "gen/flow.rs"]
mod flow_scan;

// This binary runs `flow::main` only.
#[allow(dead_code)]
mod flow;

fn main() {
    let args: Vec<String> = std::env::args().collect();
    flow::main(&args[1..]);
}
