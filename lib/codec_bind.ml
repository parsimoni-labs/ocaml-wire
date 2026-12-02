open Types

(* A case body may be sized by the fields before its casetype, or by a
   parameter: an ITCH message's unclaimed types take the bytes its length
   field gives. The element handlers that read a body ([Codec_elem.read_elem],
   [elem_size_of], [elem_check], the encoder) take literal sizes, so each size,
   count or length of such a body is compiled once against the record, and the
   value it has in the record at hand is put in its place once the case is
   selected, before the body is read, checked or written. *)

type runtime = Codec_repr.runtime
type eval = runtime -> Input_end.t -> bytes -> int -> int
type 'a t = runtime -> Input_end.t -> bytes -> int -> at:int -> 'a typ

let negative_size input_end ~at n =
  if at < 0 then
    Fmt.invalid_arg "Codec.encode: a case body is sized %d by the record" n
  else raise_eof ~at ~expected:0 ~got:(Codec_leaf.bytes_from input_end at)

(* [e] as a literal in the record at hand: never below zero, as the 3D
   declaration of the body guards it. *)
let literal_of compile (e : int expr) =
  match e with
  | Int _ -> fun _runtime _input_end _buf _base ~at:_ -> e
  | e ->
      let f : eval = compile e in
      fun runtime input_end buf base ~at ->
        let n = f runtime input_end buf base in
        if n < 0 then negative_size input_end ~at n else Int n

let rec v : type a. (int expr -> eval) -> a typ -> a t option =
 fun compile t ->
  let sized (e : int expr) (k : int expr -> a typ) : a t option =
    match e with
    | Int _ -> None
    | e ->
        let e = literal_of compile e in
        Some
          (fun runtime input_end buf base ~at ->
            k (e runtime input_end buf base ~at))
  in
  let inner : type w. w t option -> (w typ -> a typ) -> a t option =
   fun b k ->
    Option.map
      (fun b runtime input_end buf base ~at ->
        k (b runtime input_end buf base ~at))
      b
  in
  (* A size and an element, either of which may read the record. *)
  let region : type w.
      int expr -> w typ -> (int expr -> w typ -> a typ) -> a t option =
   fun e elem k ->
    match (e, v compile elem) with
    | Int _, None -> None
    | _, b ->
        let e = literal_of compile e in
        let elem =
          match b with Some b -> b | None -> fun _ _ _ _ ~at:_ -> elem
        in
        Some
          (fun runtime input_end buf base ~at ->
            k
              (e runtime input_end buf base ~at)
              (elem runtime input_end buf base ~at))
  in
  match t with
  | Byte_array { size } -> sized size (fun size -> Byte_array { size })
  | Byte_slice { size } -> sized size (fun size -> Byte_slice { size })
  | Zeroterm_at_most { size } ->
      sized size (fun size -> Zeroterm_at_most { size })
  | Uint_var { size; endian } ->
      sized size (fun size -> Uint_var { size; endian })
  | Byte_array_where { size; elt_var; cond; test } ->
      sized size (fun size -> Byte_array_where { size; elt_var; cond; test })
  | Single_elem { size; elem; at_most } ->
      region size elem (fun size elem -> Single_elem { size; elem; at_most })
  | Array { len; elem; seq } ->
      region len elem (fun len elem -> Array { len; elem; seq })
  | Map { inner = i; decode; encode; kind; index_bound; map_id } ->
      inner (v compile i) (fun inner ->
          Map { inner; decode; encode; kind; index_bound; map_id })
  | Where { cond; inner = i } ->
      inner (v compile i) (fun inner -> Where { cond; inner })
  | Enum { name; cases; base; closed } ->
      inner (v compile base) (fun base -> Enum { name; cases; base; closed })
  | _ -> None

type ('a, 'k) case =
  | Case : {
      tag : 'k option;
      body : 'w typ;
      bind : 'w t option;
      inject : 'k -> 'w -> 'a;
      project : 'a -> ('k * 'w) option;
    }
      -> ('a, 'k) case

let case compile (Case_branch { cb_tag; cb_inner; cb_inject; cb_project }) =
  Case
    {
      tag = cb_tag;
      body = cb_inner;
      bind = v compile cb_inner;
      inject = cb_inject;
      project = cb_project;
    }

let binds cases =
  let compile _ : eval = fun _ _ _ _ -> 0 in
  List.exists
    (fun (Case_branch { cb_inner; _ }) -> Option.is_some (v compile cb_inner))
    cases

let rec select ~at tag_typ tag = function
  | [] ->
      raise_invalid_tag ~at (Option.value ~default:0 (Eval.int_of tag_typ tag))
  | (Case { tag = Some t; _ } as c) :: _ when t = tag -> c
  | (Case { tag = None; _ } as c) :: _ -> c
  | _ :: rest -> select ~at tag_typ tag rest
