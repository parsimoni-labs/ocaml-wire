(** The F* proof of a module's code tree: each function printed as calls into
    [WireGen.OCaml] ([P.add], [P.u16be]), each guard as the refinement of the
    window it binds, each [requires] a refinement of its parameter, a
    {!Wire_gen.Ir.constructor-While} and a self-jumping
    {!Wire_gen.Ir.constructor-Join} as a [let rec] with its measure, the lemma
    of each value a walk loads read off the tree, and the flat reading of the
    struct's 3D layout they are proved against. Internal to {!Wire_fstar}. *)

val files :
  codec:string ->
  Wire.Private.Types.struct_ ->
  (Wire_gen.Target.t * Wire_gen.Ir.modl) list ->
  ((string * string) list, string) result
(** [files ~codec s modules] is each F* file, by name, of the proof that the
    walks of [modules] (OCaml as [Step], OxCaml as [OxStep]) answer what
    3d.exe's parser for [s], the module [codec], answers, and of the type of
    every other function of [modules] F* has a model for. Of those, each writer,
    a function that stores into a window its caller says holds the record, is
    proved in [<codec>.WriteProof] to leave a record the fold reads as the one
    before with the outputs it set replaced by the values it wrote; each check
    and decoder, a function of a buffer and an offset that answers a result, in
    [<codec>.CheckProof] to accept exactly what the fold accepts, a decoder's
    value the outputs the fold hands out. A member with a node F* has no model
    for (a {!Wire_gen.Ir.constructor-Lane}) is left out and named in
    [<codec>.Step]; the error names such a node in the fold or a walk of a
    frame, or a target other than OCaml and OxCaml. *)

(** What the proof covers of a member: it is printed, F* checks its type, and
    these modules state its theorems; or it is refused, why. *)
type status = Proved of string list | Refused of string

val coverage :
  Wire.Private.Types.struct_ ->
  (Wire_gen.Target.t * Wire_gen.Ir.modl) list ->
  (string * (string * status) list) list
(** [coverage s modules] is, for each target, each function of its module and
    what the proof covers of it. *)
