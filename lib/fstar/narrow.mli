(** The step module of a codec typed again with the [int] of the host that loads
    it, of 31, 32 or 63 bits: each name of [WireGen.OCaml] and [WireGen.Runtime]
    whose meaning depends on that width as its name in [WireGen.Narrow] and
    [WireGen.NarrowRuntime]. *)

val of_step : step:string -> m:string -> string -> string
(** [of_step ~step ~m text] is the F* module [m] of the step module [step],
    whose text is [text]: its functions with an [int] of the host's width, a
    buffer of that host and each bound on a buffer's length stated from
    [WireGen.Narrow.max_string_length]. *)

val steps :
  codec:string ->
  wide:bool ->
  step:string ->
  string * (m:string -> string) ->
  (string * string) list
(** [steps ~codec ~wide ~step (path, text)] is the step module [step] of
    [codec], [text ~m] the text of one named [m], in the file [path], and after
    it unless [wide] its narrow module, {!of_step} of that text. A module that
    holds an integer of more than 31 bits refuses to load on an [int] of 32 bits
    or fewer, so its [int] is WireGen.OCaml's. *)

val name : string -> string
(** [name m] is the module stated at the width of the module [m] of a codec:
    [NarrowStepProof] of [StepProof], [OxNarrowFold] of [OxFold]. *)

val of_proof : codec:string -> string -> string
(** [of_proof ~codec text] is the proof module [text] of [codec] stated of its
    narrow step module: each module of the codec it names, its own included, as
    the one {!name} gives, and each name the width decides as its name in
    [WireGen.Narrow] and [WireGen.NarrowRuntime]. *)

val names : wide:bool -> string list -> string list
(** [names ~wide ms] is the modules [ms], each followed by the module
    {!val-name} gives unless [wide]. *)

val file : codec:string -> string * string -> string * string
(** [file ~codec (path, text)] is the proof module [text] of [codec], in the
    file [path], stated of its narrow step module: {!of_proof} of [text], in the
    file of the module {!val-name} gives. *)

val proofs :
  codec:string -> wide:bool -> (string * string) list -> (string * string) list
(** [proofs ~codec ~wide files] is [files], the proofs of a step module of
    [codec], followed by {!file} of each unless [wide]: a module that holds an
    integer of more than 31 bits loads on one width of [int]. *)
