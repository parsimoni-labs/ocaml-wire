open Gen
open Compose
open Curated
open File_input
open Invariants

(* Every codec that builds must project to a 3D schema and pretty-print,
   without [3d.exe]. *)
let everparse_cases label g =
  [
    once_case (label ^ " projects+prints") (fun () ->
        match Wire.Everparse.project ~mode:`Ffi g.codec with
        | s ->
            ignore
              (Wire.Private.Everparse.Raw.to_3d
                 (Wire.Private.Everparse.module_ s)
                : string)
        | exception Invalid_argument msg ->
            Alcobar.failf "%s: 3D projection raised %s" label msg);
  ]

(* The same over a nested composition per sample. *)
let everparse_nested_cases label depth =
  let draw =
    Alcobar.map
      Alcobar.[ gen_any depth ]
      (fun (Any a) ->
        let comp = a.label and codec = a.g.codec in
        fun () ->
          match Wire.Everparse.project ~mode:`Ffi codec with
          | s ->
              ignore
                (Wire.Private.Everparse.Raw.to_3d
                   (Wire.Private.Everparse.module_ s)
                  : string)
          | exception Invalid_argument msg ->
              Alcobar.failf "%s [%s]: 3D projection raised %s" label comp msg)
  in
  [
    Alcobar.test_case
      (label ^ " projects+prints")
      Alcobar.[ draw ]
      (fun run -> run ());
  ]

let everparse_projectable (_, Pack g) =
  (* A rejected shape can raise [Invalid_argument] in [to_3d] (rendering a
     [field_pos] or an arithmetic constraint 3D cannot express) as well as in
     [schema], so both run before a codec enters the sweep. *)
  try
    let s = Wire.Everparse.project ~mode:`Ffi g.codec in
    ignore
      (Wire.Private.Everparse.Raw.to_3d (Wire.Private.Everparse.module_ s)
        : string);
    true
  with Invalid_argument _ -> false

(* Codecs whose projection is rejected at construction stay out of the sweep;
   [afl_everparse_excluded] names them, as [Diff_codecs.excluded] does. *)
let afl_everparse_registry, afl_everparse_excluded_pairs =
  List.partition everparse_projectable registry

let afl_everparse_excluded = List.map fst afl_everparse_excluded_pairs

let afl_everparse_cases ?max_len label =
  afl_contract_cases ?max_len label afl_everparse_registry
    ~check:(fun case (Pack g) _input ->
      match
        let s = Wire.Everparse.project ~mode:`Ffi g.codec in
        ignore
          (Wire.Private.Everparse.Raw.to_3d (Wire.Private.Everparse.module_ s)
            : string)
      with
      | () -> ()
      | exception Invalid_argument msg ->
          Alcobar.failf "%s: 3D projection raised %s" case msg)
