(** The step module of a codec typed again with the [int] of the host that loads
    it, of 31, 32 or 63 bits: each name of [WireGen.OCaml] and [WireGen.Runtime]
    whose meaning depends on that width as its name in [WireGen.Narrow] and
    [WireGen.NarrowRuntime]. *)

val of_step : step:string -> m:string -> string -> string
(** [of_step ~step ~m text] is the F* module [m] of the step module [step],
    whose text is [text]: its functions with an [int] of the host's width, a
    buffer of that host and each bound on a buffer's length stated from
    [WireGen.Narrow.max_string_length]. *)
