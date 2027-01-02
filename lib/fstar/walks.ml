module Ir = Wire_gen.Ir
open Code

(* {1 The proof's modules} *)

type kind = Stock | Ox

let step_name = function Stock -> "Step" | Ox -> "OxStep"
let step_proof_name k = step_name k ^ "Proof"
let scanner_name = function Stock -> "scanner" | Ox -> "OxCaml scanner"
let frame_name = function Stock -> "FramesProof" | Ox -> "OxFramesProof"
let back_name = function Stock -> "BackProof" | Ox -> "OxBackProof"
let fold_name = function Stock -> "Fold" | Ox -> "OxFold"
let exit_name = function Stock -> "Exit" | Ox -> "OxExit"
let header = Flat.header

let fns_of (m : Ir.modl) =
  List.filter_map (function Ir.Fn f -> Some f | _ -> None) m.items

let fn_named m name =
  List.find_opt (fun (f : Ir.fn) -> f.name = name) (fns_of m)

(* The fold with a visitor and its walk of a window, [<fold>_within]. The
   module leaves out a fold no member calls, as where the loops call the
   walk itself: the proof is then of the walk alone. *)
let fold_of (m : Ir.modl) =
  let visits (f : Ir.fn) = List.exists (fun (_, v) -> is_fun v) f.params in
  match
    List.find_map
      (fun (f : Ir.fn) ->
        if visits f then
          Option.map (fun w -> (Some f, w)) (fn_named m (f.name ^ "_within"))
        else None)
      (fns_of m)
  with
  | Some _ as fw -> fw
  | None ->
      List.find_map
        (fun (w : Ir.fn) ->
          match String.ends_with ~suffix:"_within" w.name with
          | true when visits w ->
              let fold = String.sub w.name 0 (String.length w.name - 7) in
              if Option.is_none (fn_named m fold) then Some (None, w) else None
          | _ -> None)
        (fns_of m)

(* The fold of [fw] applied to the buffer [b], and its lemma: its walk at
   the buffer's length where the module leaves the fold out. *)
let fold_app ~ox fw b =
  match fw with
  | Some (f : Ir.fn), _ -> Fmt.str "%s %s" f.name b
  | None, (w : Ir.fn) ->
      Fmt.str "%s %s %s" w.name b
        (if ox then Fmt.str "(P.int64_of_int (P.length %s))" b
         else Fmt.str "(P.length %s)" b)

let fold_lemma ~ox fw b =
  match fw with
  | Some (f : Ir.fn), _ -> Fmt.str "%s_is_3d %s" f.name b
  | None, (w : Ir.fn) ->
      Fmt.str "%s_is_3d %s %s" w.name b
        (if ox then Fmt.str "(P.int64_of_int (P.length %s))" b
         else Fmt.str "(P.length %s)" b)

let ends_with ~suffix s = String.ends_with ~suffix s

let frame_walk m =
  List.find_opt
    (fun (f : Ir.fn) -> ends_with ~suffix:"_index_frame" f.name)
    (fns_of m)

(* The names of [f]'s parameters the theorem quantifies over: all but the
   visitor's. *)
let param_names (f : Ir.fn) =
  List.filter_map
    (fun (_, (v : Ir.var)) -> if is_fun v then None else Some (ident v.name))
    f.params

(* The length of [buf] as a walk holds it: an [int64_u] on OxCaml. *)
let length_of ~ox buf =
  if ox then Fmt.str "(P.int64_of_int (P.length %s))" buf
  else Fmt.str "(P.length %s)" buf

let opens ~codec ~runtime walk =
  Fmt.str
    "open %s.%s\n\
     module P = WireGen.OCaml\n\
     %smodule S = %s.Visitor\n\
     module Flat = %s.Flat\n\n"
    codec walk
    (if runtime then "module R = WireGen.Runtime\n" else "")
    codec codec

(* The functions of [sc] that [f] calls, itself or through them, each after
   those it calls. *)
let called sc (f : Ir.fn) =
  let rec go acc name =
    if List.exists (fun (g : Ir.fn) -> g.name = name) acc then acc
    else
      match Hashtbl.find_opt sc.sfns name with
      | None -> acc
      | Some g -> g :: List.fold_left go acc (Fn.callees g)
  in
  List.rev (List.fold_left go [] (Fn.callees f))
