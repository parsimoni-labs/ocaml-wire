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
    every other function of [modules] F* has a model for. A member with a node
    F* has no model for (a {!Wire_gen.Ir.constructor-Store}, a
    {!Wire_gen.Ir.constructor-Lane}) is left out and named in [<codec>.Step];
    the error names such a node in the fold or a walk of a frame, or a target
    other than OCaml and OxCaml. *)
