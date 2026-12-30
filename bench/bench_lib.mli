(** Shared benchmark framework.

    Every benchmark compares up to three tiers from the same Wire DSL
    definition:
    - EverParse C: the generated verified C validator in a C loop
    - OCaml->C FFI: the EverParse C validator called from OCaml
    - Pure OCaml: {!Wire.View} check, then get or set of a field in place

    A row reports its time per operation, its allocation in words, its ratio to
    the C tier and its throughput. *)

(** {1 Timing primitives} *)

val time_ns : ?now:(unit -> float) -> int -> (unit -> unit) -> float
(** [time_ns n f] runs [f ()] and returns elapsed nanoseconds per iteration.
    [now] defaults to {!Unix.gettimeofday}; it can be supplied when a stable
    measurement source is required. *)

val alloc_words : int -> (unit -> unit) -> float
(** [alloc_words n f] runs [f] [n] times and returns minor words allocated per
    call. *)

(** {1 Benchmark specifications} *)

type t
(** A benchmark spec with up to 3 tiers. *)

val make : string -> size:int -> ?reset:(unit -> unit) -> (unit -> unit) -> t
(** [make label ~size ?reset ocaml] creates a benchmark with the OCaml tier
    only. [reset] is called before each tier-check and each measurement phase to
    reinitialize mutable state (cycling indexes, counters, etc.). *)

val with_c : (bytes -> int -> int -> int) -> bytes -> t -> t
(** [with_c c_loop buf t] adds the EverParse C tier. *)

val with_ffi : (bytes -> unit) -> bytes -> t -> t
(** [with_ffi ffi_fn buf t] adds the OCaml->C FFI tier. *)

val with_verify : (unit -> unit) -> t -> t
(** [with_verify f t] adds a verification callback that runs during {!check}.
    Raises on failure. See also {!with_expect} for typed comparisons. *)

val with_expect :
  ?ffi:(unit -> 'a) ->
  ?c:(unit -> 'a) ->
  equal:('a -> 'a -> bool) ->
  pp:'a Fmt.t ->
  (unit -> 'a) ->
  t ->
  t
(** [with_expect ?ffi ?c ~equal ~pp ocaml_result t] is {!with_verify} with a
    typed result check: [ocaml_result ()] is compared against optional FFI/C
    result thunks using [equal], with mismatches formatted by [pp]. *)

val cycling :
  data:bytes ->
  n_items:int ->
  size:int ->
  (bytes -> int -> unit) ->
  (unit -> unit) * (unit -> unit)
(** [cycling ~data ~n_items ~size read_fn] builds a cycling reader over
    [n_items] packed items of [size] bytes in [data]. Returns [(fn, reset)]
    where [fn ()] applies [read_fn] to the next item and [reset ()] rewinds the
    index to 0. *)

(** {1 Running and reporting} *)

val check : t -> unit
(** [check t] verifies all tiers agree on the test data: OCaml read succeeds,
    FFI validation succeeds, and C loop accepts the buffer. [reset] runs before
    each tier so stateful closures see the same starting point. Raises on
    mismatch. Called automatically by {!run_table} before timing unless its
    [prechecked] argument is [true]. *)

val run_table :
  title:string -> n:int -> ?unit:string -> ?prechecked:bool -> t list -> unit
(** [run_table ~title ~n specs] runs all specs and prints a table. [~unit] sets
    the throughput column header (default ["op"] -> ["Mop/s"]; ["pkt"] ->
    ["Mpkt/s"]). When [prechecked] is [true], the caller promises it has already
    called {!check}; this is useful for keeping verification outside a profiling
    capture. *)

(** {1 Utilities} *)

val section : string -> unit
(** Print a section divider. *)

val pack : bytes array -> size:int -> bytes * int
(** [pack arr ~size] packs an array of byte buffers into one contiguous buffer.
    Returns the buffer and the number of items. *)

(** {1 Rows measured in their own process}

    The cross-language benchmarks run each implementation in a process of its
    own, OCaml, OxCaml and Rust, which prints one [RESULT] line per row;
    {!report} reads them back. A line is tab-separated:
    [RESULT corpus name cpu-best cpu-p10 cpu-median cpu-p90 wall-best wall-p10
     wall-median wall-p90 result], times in nanoseconds per item. *)

val oxcaml : bool
(** [oxcaml] is [true] when this was built by an OxCaml compiler. *)

val compiler : string
(** [compiler] is ["OCaml <version>"], ["OCaml <version> flambda"] when this was
    built by an OCaml compiler with flambda, or ["OxCaml <version>"] when it was
    built by an OxCaml compiler. *)

val read_file : string -> bytes
(** [read_file file] is the contents of [file]. *)

type filter
(** The rows a harness runs, from its optional FILTER argument. *)

val filter : string option -> filter
(** [filter arg] runs every row when [arg] is [None] and only the row named
    exactly [s] for [Some s]; [Some "--list"] runs no row and prints each row's
    name instead, one per line, so that a caller can run each row in a process
    of its own. *)

val finish : filter -> unit
(** [finish filter] exits with status 1, naming the row on stderr, when [filter]
    names a row that no {!measure} call since {!filter} had. *)

val measure :
  corpus:string ->
  filter:filter ->
  name:string ->
  items:int ->
  runs:int ->
  pp:'a Fmt.t ->
  (unit -> 'a) ->
  unit
(** [measure ~corpus ~filter ~name ~items ~runs ~pp f] runs [f] once to warm up,
    which gives the row's result, then [runs] timed passes of [f], [items] items
    each, and prints the [RESULT] line of the row [name (compiler)] on [corpus],
    with the best, 10th percentile, median and 90th percentile of the process
    CPU time (user and system) and of the wall time per item, and the result
    printed by [pp]. It does nothing unless [filter] selects [name]. *)

val measure_state :
  corpus:string ->
  filter:filter ->
  name:string ->
  items:int ->
  runs:int ->
  pp:'a Fmt.t ->
  result:(unit -> 'a) ->
  (unit -> unit) ->
  unit
(** [measure_state ~corpus ~filter ~name ~items ~runs ~pp ~result f] is
    {!measure} for a pass [f] that leaves its result in a state every pass
    rebuilds the same: [result ()], read once after the timed passes and not
    timed, is the row's result. *)

external clock_ns : unit -> (int[@untagged])
  = "bench_clock_ns_byte" "bench_clock_ns"
[@@noalloc]
(** [clock_ns ()] is the monotonic clock in nanoseconds, read as Rust's
    [std::time::Instant] reads it: [CLOCK_UPTIME_RAW] on macOS,
    [CLOCK_MONOTONIC] elsewhere. It allocates nothing. *)

val measure_latency :
  corpus:string ->
  filter:filter ->
  name:string ->
  items:int ->
  runs:int ->
  pp:'a Fmt.t ->
  result:(unit -> 'a) ->
  pass:(unit -> unit) ->
  stamped:(int array -> int) ->
  unit
(** [measure_latency ~corpus ~filter ~name ~items ~runs ~pp ~result ~pass
     ~stamped] is {!measure_state} for [pass], then one more pass, [stamped a],
    which writes the {!clock_ns} nanoseconds each of its items takes in [a],
    [items] long, and answers how many it wrote. It prints the [RESULT] line of
    the timed passes, then a [LATENCY] line:
    [LATENCY corpus name median p99 p99.9 max mean floor result], in ns per
    item, [floor] the median of two reads of the clock with nothing between
    them, which every item's time includes. *)

val report : unit:(string -> string) -> string list -> unit
(** [report ~unit files] prints the [RESULT] lines of [files]: a table per
    corpus ranked by best CPU time per [unit corpus], then the best CPU time of
    every row on every corpus, then a table of the [LATENCY] lines of each
    corpus that has some. A corpus [<family>-<order>] belongs to [<family>];
    every row on a family must give the same result, or [report] lists the
    results and exits with status 1. Raises [Failure] when [files] hold no
    [RESULT] line. *)
