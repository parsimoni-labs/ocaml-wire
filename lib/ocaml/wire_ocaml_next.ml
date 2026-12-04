type target = [ `OCaml | `OxCaml ]

let target = function
  | Some `OxCaml -> Wire_gen.Target.oxcaml
  | Some `OCaml -> Wire_gen.Target.ocaml
  | None -> (
      match Sys.ocaml_release.extra with
      | Some (_, "ox") -> Wire_gen.Target.oxcaml
      | _ -> Wire_gen.Target.ocaml)

let to_ml ?target:t m =
  let target = target t in
  Print_ocaml.ml target (Wire_gen.ir target m)

let to_mli ?target:t m =
  let target = target t in
  Print_ocaml.mli target (Wire_gen.ir target m)

let main ?target:_ _ = invalid_arg "Wire_ocaml_next.main: not written"

module type RECORD = sig
  type t
  type record

  val size : record -> int
  val pp : Format.formatter -> record -> unit
end

module type S = sig
  include RECORD

  val min_size : int
  val validate : bytes -> off:int -> (unit, Wire.Error.t) result
  val decode : bytes -> off:int -> (record, Wire.Error.t) result
  val encode : record -> bytes -> off:int -> unit
end

module type FIXED = sig
  include S

  val check : bytes -> off:int -> (t, Wire.Error.t) result
end

module type VARIABLE = sig
  include S

  val check : ?len:int -> bytes -> off:int -> (t, Wire.Error.t) result
end

module type FOLD = sig
  type 'r visitor

  val fold :
    ?stride:int ->
    ?offs:int array ->
    ?lens:int array ->
    ?invalid:('acc -> 'acc) ->
    bytes ->
    init:'acc ->
    f:('acc -> 'acc visitor) ->
    ('acc, Wire.Error.t * 'acc) result

  val iter :
    ?stride:int ->
    ?offs:int array ->
    ?lens:int array ->
    ?invalid:(unit -> unit) ->
    bytes ->
    f:unit visitor ->
    (unit, Wire.Error.t) result
end
