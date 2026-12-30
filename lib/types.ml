include Dsl
include Lower_3d
include Pp_3d
include Encode_guard
include Layout
include Seed

let wide_expr = Arith_3d.wide
let check_per_byte = Arith_3d.per_byte

(* The OCaml and 3D readings of [sizeof] agree only on a type of constant
   size: 3D reads a variable one as its fixed prefix, or as no constant. *)
let sizeof t =
  match field_wire_size t with
  | Some _ -> sizeof t
  | None -> invalid_arg "Wire.sizeof: the type has no constant size"
