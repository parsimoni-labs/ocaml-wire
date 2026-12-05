open Types
open Codec_repr

type place =
  | At of int
  | Walked of (Types.cursor -> int)
  | Locate of (runtime -> Input_end.t -> bytes -> int -> int)

type sub = {
  place : place;
  present : (runtime -> Input_end.t -> bytes -> int -> bool) option;
  sub_frame : int;
  region : (runtime -> Input_end.t -> bytes -> int -> int) option;
}

type sub_layer = One of sub | Chain of sub list

let[@inline] cursor buf r wend =
  { wbuf = buf; wbase = r; wpos = r; wend; wgates = 0 }

let region ~frame ~prefix (e : int expr) =
  match e with
  | Types.Int n -> Some (fun _ _ _ _ -> n)
  | e -> (
      match Codec_walk.size ~size:frame prefix e with
      | size -> Some (fun _ input_end buf r -> size (cursor buf r input_end))
      | exception Exit -> None)

(* The check of the enclosing record ran the layer's checks where it is
   present, so entering it tests only that its frame lies in the buffer: a
   view reads its fields there with no check of their own. A record whose
   bytes changed since may move the layer or raise in the reads that place
   it; it is then refused. *)
let[@inline] walked at buf r = at (cursor buf r (Input_end.of_bytes buf))

let[@inline never] enter_slow s buf r =
  let len = Bytes.length buf in
  let input_end = Input_end.of_bytes buf in
  match
    match (s.present, s.place) with
    | Some present, _ when not (present no_runtime input_end buf r) -> -1
    | _, At off -> r + off
    | _, Locate fn -> r + fn no_runtime input_end buf r
    | _, Walked at -> walked at buf r
  with
  | o -> if o >= 0 && o <= len - s.sub_frame then o else -1
  | exception Types.Unwalked -> -1
  | exception exn when Types.is_parse_error exn -> -1

(* A layer the walk places, which has no gate of its own: one call with no
   dispatch. *)
let[@inline never] enter_walked at buf r frame =
  match walked at buf r with
  | o -> if o >= 0 && o <= Bytes.length buf - frame then o else -1
  | exception Types.Unwalked -> -1
  | exception exn when Types.is_parse_error exn -> -1

let[@inline] enter s buf r =
  match (s.place, s.present) with
  | At off, None ->
      let o = r + off in
      if o <= Bytes.length buf - s.sub_frame then o else -1
  | Walked at, None -> enter_walked at buf r s.sub_frame
  | _ -> enter_slow s buf r

let rec enter_chain (subs : sub list) buf r =
  match subs with
  | [] -> r
  | s :: rest ->
      let o = enter s buf r in
      if o < 0 then -1 else enter_chain rest buf o

let[@inline] sub_bytes l buf r =
  match l with One s -> enter s buf r | Chain subs -> enter_chain subs buf r

let[@inline never] enter_window l input_end buf r =
  let rec go (subs : sub list) input_end r =
    match subs with
    | [] -> (r, input_end)
    | s :: rest ->
        let o = enter s buf r in
        if o < 0 then (-1, input_end)
        else
          let input_end =
            match s.region with
            | None -> input_end
            | Some size ->
                Input_end.narrow input_end (o + size no_runtime input_end buf r)
          in
          if o > Input_end.to_int input_end - s.sub_frame then (-1, input_end)
          else go rest input_end o
  in
  match go (match l with One s -> [ s ] | Chain subs -> subs) input_end r with
  | at -> at
  | exception Types.Unwalked -> (-1, input_end)
  | exception exn when Types.is_parse_error exn -> (-1, input_end)

let[@inline never] region_stop size input_end buf r o =
  match size no_runtime input_end buf r with
  | n -> Input_end.to_int (Input_end.narrow input_end (o + n))
  | exception Types.Unwalked -> -1
  | exception exn when Types.is_parse_error exn -> -1
