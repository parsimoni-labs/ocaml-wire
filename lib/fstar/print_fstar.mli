(** The F* proof of a module's code tree: the walks printed as calls into
    [WireGen.OCaml] ([P.add], [P.u16be]), each [requires] a refinement of its
    parameter, the lemma of each {!Wire_gen.Ir.Load} read off the tree, and the
    flat reading of the struct's 3D layout they are proved against. Internal to
    {!Wire_fstar}. *)

val files :
  codec:string ->
  Wire.Private.Types.struct_ ->
  (Wire_gen.Target.t * Wire_gen.Ir.modl) list ->
  ((string * string) list, string) result
(** [files ~codec s modules] is each F* file, by name, of the proof that the
    walks of [modules] (OCaml as [Step], OxCaml as [OxStep]) answer what
    3d.exe's parser for [s], the module [codec], answers. The error names a node
    F* has no model for: a {!Wire_gen.Ir.Mut}, a
    {!Wire_gen.Ir.constructor-While}. *)
