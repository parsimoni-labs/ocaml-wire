(* The reductions of the modules test/ocaml and bench/apps generate, lowered
   by Wire_gen.ir and printed by Print_ocaml after the module Wire_ocaml
   writes today, whose walks they call and whose reductions of the same name
   they shadow: [gen.exe [--oxcaml] FILE] writes [FILE], one of
   g_checked.ml, g_lanes.ml and g_tm_frame.ml. It fails unless Ir.wf holds
   of the code tree. With [--oxcaml] the modules are for OxCaml with
   [~simd:true], for a run on that compiler by hand. *)

let checked_paths = [ "version"; "ihl"; "length"; "ttl"; "proto" ]
let frame_loss = "frame_loss"

let modules ~simd =
  let target = if simd then `OxCaml else `OCaml in
  [
    ( "g_checked",
      Wire_ocaml.(
        v ~name:"g_checked" ~target
          ~folds:[ fold_paths checked_paths ]
          ~reduces:[ reduce ~name:"stats" Schemas.checked_stats ]
          Schemas.checked),
      Wire_gen.(
        v ~name:"g_checked"
          ~folds:[ fold_paths checked_paths ]
          ~reduces:[ reduce ~name:"stats" Schemas.checked_stats ]
          Schemas.checked),
      [ "stats" ] );
    ( "g_lanes",
      Wire_ocaml.(
        v ~name:"g_lanes" ~target ~simd
          ~reduces:
            [
              reduce ~name:"stats" Schemas.lanes_stats;
              reduce ~name:"byte" Schemas.lanes_byte;
              reduce ~name:"nibbles" Schemas.lanes_nibbles;
            ]
          Schemas.lanes),
      Wire_gen.(
        v ~name:"g_lanes" ~simd
          ~reduces:
            [
              reduce ~name:"stats" Schemas.lanes_stats;
              reduce ~name:"byte" Schemas.lanes_byte;
              reduce ~name:"nibbles" Schemas.lanes_nibbles;
            ]
          Schemas.lanes),
      [ "stats"; "byte"; "nibbles" ] );
    ( "g_tm_frame",
      Wire_ocaml.(
        v ~name:"g_tm_frame" ~target ~simd
          ~reduces:[ reduce ~name:frame_loss Space.frame_loss ]
          Space.tm_frame_codec),
      Wire_gen.(
        v ~name:"g_tm_frame" ~simd
          ~reduces:[ reduce ~name:frame_loss Space.frame_loss ]
          Space.tm_frame_codec),
      [ frame_loss ] );
  ]

(* The reductions [names] of [m] and its X4: its other members are today's. *)
let reductions (m : Wire_gen.Ir.modl) names =
  let mine : Wire_gen.Ir.item -> bool = function
    | Fn f -> List.mem f.name names
    | Sub (s, _) -> s = "X4"
    | Rec _ | Type _ | Record _ | Variant _ -> false
  in
  { m with items = List.filter mine m.items }

(* Today's X4 renamed, as a module cannot be defined twice. *)
let rename_x4 text =
  let x4 = "module X4 :" in
  let n = String.length x4 in
  let rec find i =
    if i + n > String.length text then None
    else if String.sub text i n = x4 then Some i
    else find (i + 1)
  in
  match find 0 with
  | None -> text
  | Some i ->
      String.sub text 0 i ^ "module X4_today :"
      ^ String.sub text (i + n) (String.length text - i - n)

let () =
  let ox, file =
    match Sys.argv with
    | [| _; "--oxcaml"; file |] -> (true, file)
    | [| _; file |] -> (false, file)
    | _ ->
        Fmt.epr "usage: gen.exe [--oxcaml] FILE@.";
        exit 2
  in
  let target = if ox then Wire_gen.Target.oxcaml else Wire_gen.Target.ocaml in
  let name = Filename.remove_extension (Filename.basename file) in
  match List.find_opt (fun (n, _, _, _) -> n = name) (modules ~simd:ox) with
  | None ->
      Fmt.epr "gen.exe: %s names no module@." file;
      exit 2
  | Some (_, today, next, names) -> (
      let modl = Wire_gen.ir target next in
      match Wire_gen.Ir.wf modl with
      | Error e ->
          Fmt.epr "gen.exe: %s: Ir.wf: %s@." name e;
          exit 1
      | Ok () ->
          let today = rename_x4 (Wire_ocaml.to_ml today) in
          let oc = open_out_bin file in
          output_string oc today;
          output_string oc "\n(* The next module's reductions. *)\n\n";
          output_string oc (Print_ocaml.ml target (reductions modl names));
          close_out oc)
