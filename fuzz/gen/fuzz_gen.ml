(* The generator modules, each with one job, composed back into the one
   interface the fuzz executables use. *)

include Gen
include Leaves
include Wrappers
include Record
include Columns
include Compose
include Properties
include Cases
include Curated
include File_input
include Codec_sampler
include Invariants
include Api_checks
include Projection
include Entry_points

type 'r field =
  | Field : {
      name : string;
      field : ('a, 'r) Wire.Codec.field;
      proj : 'r -> 'a;
    }
      -> 'r field

let fields g =
  let a = addressed g in
  ( a.acodec,
    List.map
      (fun (Gen.Field_check f) ->
        Field { name = f.name; field = f.field; proj = f.proj })
      a.achecks )
