(* The F* Wire_fstar proves and the OCaml Wire_ocaml runs are printed from
   one code tree: the one {!Wire_gen.ir} lowers from the [Wire_gen.t] that
   [Wire_ocaml.v] holds, which [Wire_fstar.files] lowers too. Each codec of
   the corpus is lowered again from that [Wire_gen.t], for each target, and
   [Wire_ocaml.to_ml] must print that very tree: a module printed from
   anything else, or a lowering that answers another tree the second time,
   shows here. *)

type codec = Codec : string * 'a Wire.Codec.t -> codec

let corpus =
  List.map (fun (Proved.Codec (n, c)) -> Codec (n, c)) Proved.all
  @ [
      Codec ("Packet_stack.codec", Packet_stack.codec);
      Codec ("Headers.tcp", Headers.tcp);
      Codec ("Headers.udp", Headers.udp);
      Codec ("Space.packet", Space.packet_codec);
      Codec ("Space.full_packet", Space.full_packet_codec);
      Codec ("Space.tm_frame", Space.tm_frame_codec);
      Codec ("Space.tm_with_ocf", Space.tm_with_ocf_codec);
      Codec ("Space.inner_cmd", Space.inner_cmd_codec);
      Codec ("Space.outer_hdr", Space.outer_hdr_codec);
      Codec ("Schemas.ipv4", Schemas.ipv4);
      Codec ("Schemas.checked", Schemas.checked);
      Codec ("Schemas.mixed", Schemas.mixed);
      Codec ("Schemas.small", Schemas.small);
      Codec ("Schemas.lanes", Schemas.lanes);
      Codec ("Schemas.eth", Schemas.eth);
      Codec ("Schemas.wide", Schemas.wide);
      Codec ("Schemas.mapped", Schemas.mapped);
      Codec ("Schemas.signed", Schemas.signed);
      Codec ("Schemas.packed", Schemas.packed);
      Codec ("Schemas.refined", Schemas.refined);
      Codec ("Schemas.overflow", Schemas.overflow);
      Codec ("Schemas.sized", Schemas.sized);
      Codec ("Schemas.skipped", Schemas.skipped);
      Codec ("Schemas.huge", Schemas.huge);
      Codec ("Schemas.shared", Schemas.shared);
      Codec ("Schemas.stacked", Schemas.stacked);
    ]
  @ List.map
      (fun (label, Fuzz_gen.Pack g) ->
        Codec ("registry " ^ label, Fuzz_gen.codec g))
      Fuzz_gen.registry
  @ List.map
      (fun (label, Fuzz_gen.Pack g) ->
        Codec ("sample " ^ label, Fuzz_gen.codec g))
      Diff_codecs.included

(* The path of every integer field of [c], each under the records that hold
   it: the fields of a fold that reads them all. *)
let paths c =
  let rec go prefix (view : Wire_ocaml.Views.t) =
    List.concat_map
      (function
        | Wire_ocaml.Views.Int { name; _ } | Num { name; _ } ->
            [ prefix ^ name ]
        | Record { name; view; _ } -> go (prefix ^ name ^ ".") view
        | Bool _ | Bytes _ | Uint _ | Elements _ | Cases _ -> [])
      view.members
  in
  go "" (Wire_ocaml.Views.v c)

let lang = function
  | `OCaml -> Wire_gen.Target.ocaml
  | `OxCaml -> Wire_gen.Target.oxcaml

(* Whether [to_ml] of the module of [c] for [target] prints the tree its
   [Wire_gen.t] lowers to: [None] where Wire_ocaml refuses [c]. *)
let same_tree target c =
  match Wire_ocaml.(v ~target ~folds:[ Wire_gen.fold_paths (paths c) ] c) with
  | exception Invalid_argument _ -> None
  | m ->
      let tree = Wire_gen.ir (lang target) (Wire_ocaml.gen m) in
      Some
        (String.equal (Wire_ocaml.to_ml m)
           (Wire_ocaml.Print.ml (lang target) tree))

let test_corpus () =
  let compared =
    List.fold_left
      (fun n (Codec (name, c)) ->
        List.fold_left
          (fun n target ->
            match same_tree target c with
            | None -> n
            | Some true -> n + 1
            | Some false ->
                Alcotest.failf "%s: to_ml prints another tree than its own" name)
          n [ `OCaml; `OxCaml ])
      0 corpus
  in
  Fmt.pr "%d modules compared@." compared

let suite = ("tree", [ Alcotest.test_case "corpus" `Quick test_corpus ])
