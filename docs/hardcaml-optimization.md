# Timing design of the Hardcaml streaming core

Not shipped: the `wire_hardcaml` library has no `public_name`, so
`opam install wire` does not install it. It builds only with
`BUILD_HARDCAML=1`.

The streaming core validates a frame as it arrives in 64-byte beats and
publishes one metadata record per frame three cycles after its last beat. Its
target clock is the 250 MHz main clock of the F2 shell
([hardcaml-production.md](hardcaml-production.md)). This page states how the
core is built to meet it, why each part has its shape, and how a change to it
is accepted.

## Measurement

The acceptance metric is the timing of the registered core on the pinned F2
part under Vivado, measured out of context (OOC). That measurement runs on an
x86 Vivado host with no FPGA, and this page reports no result of it.

The default OOC top registers every non-clock input and every output. This
makes result-bank selection, rejection masks and length saturation part of
register-to-register timing. The SDE adapter is a separate OOC configuration
with explicit external delays. The fixture is timing-only: it is not an
elastic transport adapter and is never substituted into the HDK deployment.

Reports after synthesis, placement and routing identify each endpoint class,
its worst path, logic levels, slack and worst-path fanout. A missing anchor is
reported as incomplete coverage. The shared selectors, the 4 ns planning
allocations, the local XCUP structural results and the pinned published
profile are in [TIMING.md](../bench/hardcaml-stream/TIMING.md). Those local
mapped depths are conservative structural counts, not Vivado delays or Fmax.

The oracle is frozen independently of the RTL. The corpus, the native
reference executable, the case, the maximum and the framing format determine
its cache key. Replay verifies the receipt and record digest and does not run
or rebuild EverParse.

The ECP5 figures below are out-of-context estimates on an ECP5-85F/CABGA381,
speed grade 8, with a requested 250 MHz clock and placement seeds 1 to 3,
excluding physical I/O. They serve as diagnostics only, and are not repeated
on the current lowering from `Wire_ocaml.Plan`. On them the
core reaches 120.67, 125.91 and 124.64 MHz, a mean of 123.74 MHz, in 6,328
logic cells and 4,009 flip-flops.

## The datapath

The core uses the checked plan the software generators use, so the hardware
makes the codec's checks in the codec's order. It captures the 94-byte read
prefix the packet-stack plan proves into a 128-byte capture, through fixed
capture lanes for each full beat that is not the last one, and counts the
whole frame. A frame of up to 65,549 bytes therefore needs no register as
wide as its payload.

The bytes of a beat are counted by a balanced population-count tree over
KEEP. Cursors and lengths are as narrow as the plan allows: for the packet
stack, every cursor or length addition and subtraction uses at most 18 bits
after Yosys `wreduce`. A comparator may keep 63-bit ports with only 6 to 18
distinct bits in its operands, which maps to no wide carry chain. The frame
ID stays 64 bits, since a 32-bit ID wraps in about 43 seconds at 100 million
frames a second.

A bounds check is `pos <= limit && size <= limit - pos` at the cursor's
width, with a native-width equality check that refuses a negative or
truncated size. The exact single subtraction at `cursor_width + 2` bits is
equivalent, as SAT shows for widths 1 to 21, but it maps to a longer path on
ECP5, so the two comparisons stay.

A final beat's KEEP is valid when its mask is contiguous from the low byte:
no adjacent pair of bits has a one above a zero. This tests every pair in
parallel instead of incrementing the mask. SAT proves it equivalent to the
test through `TKEEP + 1` for widths 1 to 64 and 128, and it maps the 64-bit
predicate to a tree one cell shallower.

## The length counter

The worst path of a design that saturates the length where it counts runs
from the raw length register, through the next-byte sum, the overflow
comparison and the saturation select, to the reported length. About 60% of
that path is routing. The core therefore keeps raw values in its feedback
registers and applies every saturation and mask after a register:

- the counter adds each beat's bytes with no saturation, and freezes once
  its raw value exceeds the maximum, so the increment and the overflow
  comparison are independent;
- the raw register holds the first overshoot, `maximum + beat_bytes`, and the
  EOF snapshot one more beat, `maximum + 2 * beat_bytes`, so a small maximum
  with a wide beat cannot wrap before the late check;
- the reported length is clamped after the last register, and the consumed
  value of a rejected frame is masked to zero after its register;
- two sticky input and mask error bits stay, and the final scope supplies
  the aligned overflow flag, so the live length and error views reflect an
  overflow right after the beat that causes it.

The counter keeps the actual byte count of each beat, so a malformed mask on
a rejected frame is still counted. A focused 131-byte frame test with a
maximum of three and 64-byte beats checks the EOF carry bit: with that
snapshot one bit narrower, the core accepts the oversized frame.

The result mask and the length clamp lie on output paths, so a
register-to-register estimate does not cover them. The F2 build includes the
adapter and its external delay constraints before the system clock is
accepted.

## The output queue

Valid, error, data and ID move through three aligned stages, tested with
stalls and reset. The output holds four result slots. One is reserved at
each accepted EOF and released on an output handshake, and registered
credits control ingress, so the two decoder-valid stages advance
independently of the sink. Four snapshot banks hold the results, and the
first result still appears three cycles after the last beat.

The combinational cone of output-ready reaches eight flip-flops, where an
unbuffered output reaches all of the core's registers. The banks and their
read mux cost about 1,400 logic cells and 1,500 registers. When all four
credits are taken, resuming output leaves a one-cycle ingress bubble; steady
unstalled operation accepts one complete frame per cycle.

The read mux is an explicit balanced binary tree of two-way muxes. Hardcaml
v0.17.1 writes a four-way mux with nonblocking assignments in combinational
Verilog, and the tree keeps strict Verilator checks on with no waiver and no
rewrite of the generated Verilog.

The three-cycle latency is a property of this design, not of the
architecture. Validation can be split by its dependencies, with individual
failure bits registered before the acceptance reduction; target timing and
area decide whether that pays.

## Checks

The temporal proofs observe the occupied slots and the snapshots in flight,
and check their IDs, framing, bounds and count against an independent EOF
queue. These observer views add no register or exported port: the emitted
RTL and manifest are the same with them. Both packing profiles close
induction at step three for the small elaborated configuration. A bounded
pipeline equivalence proof, the C-backed transport tests, the 19 structured
cases at 1,000 repeats in the bounded and streaming differential tests, and
the replay of 15,512 shared packet-stack fixtures and a 163-record
sample and overflow corpus on the emitted RTL all pass. The proofs cover
their elaborated configurations, not every codec or configuration.

## Not measured

Alternative field-selection muxes, one-hot dispatch and further internal
pipeline cuts are not measured, and each must keep absent-field and
malformed-input behaviour and the alignment of every snapshot. Several
packet lanes need ingress and egress bandwidth and explicit ordering. Vivado
strategy, floorplan, SLR and primitive selection are not measured on F2, and
no published parser of matched coverage, fields, device and constraints is
compared.

A wider bus needs several frame boundaries and result slots per beat to raise
the packet rate of small frames. AMD's
[100G example](https://github.com/Xilinx/xup_vitis_network_example/blob/master/Ethernet/README.md)
runs a 512-bit CMAC interface at 322.265625 MHz, which is a hardened MAC and
says nothing of a soft parser.

## References

The design follows the official Hardcaml sections on
[combinational logic and widths](https://docs.hardcaml.org/hardcaml-docs/designing-circuits/combinational_logic/),
[registers, pipelines and memories](https://docs.hardcaml.org/hardcaml-docs/designing-circuits/sequential_logic/),
[multiplexers](https://docs.hardcaml.org/hardcaml-docs/designing-circuits/mux4/),
[signal naming](https://docs.hardcaml.org/hardcaml-docs/more-on-circuit-design/naming/)
and [hierarchy](https://docs.hardcaml.org/hardcaml-docs/using-interfaces/module_hierarchies/),
checked against the installed v0.17.1. Jane Street's
[ZPrize implementation notes](https://zprize.hardcaml.com/msm-implementation-details.html)
describe implementation-strategy experiments and placement across SLRs, where
automatic retiming made their design slower. AMD's
[high-fanout guide](https://docs.amd.com/r/en-US/ug949-vivado-design-methodology/Optimizing-High-Fanout-Nets)
explains register replication and placement, which need routing evidence to
pay.

## Acceptance of a change

Use identical tool versions, device, constraints and corpus for each A/B.
Record area, timing endpoints and routing and logic delay, then check more
placement seeds before treating a small timing change as real. Keep the
codec rules, malformed-mask handling, overflow scope, consumption, scalar
values, frame IDs, backpressure and reset behaviour unchanged.

Run the C-backed differential tests, the transport tests, the small-instance
temporal proofs and the emitted-RTL capture verifier. The temporal proofs
cover their elaborated configurations, and EverParse's proof of the C does
not prove the RTL. No change may omit a check to improve a benchmark.

The hardware CI job installs OCaml 5.4.1 and Hardcaml v0.17.1, uses the
pinned EverParse installer, and names both differential suites and the
transport tests explicitly. It also runs the mask, streaming-control, bounded
padding and bounded-pipeline proofs and keeps their logs.
