open Types

type runtime = Codec_repr.runtime
type eval = runtime -> Input_end.t -> bytes -> int -> int
type 'a t = runtime -> Input_end.t -> bytes -> int -> at:int -> 'a typ

let unholdable_size input_end ~at n =
  if at < 0 then Fmt.invalid_arg "Codec.encode: the record gives a size of %d" n
  else raise_eof ~at ~expected:0 ~got:(Codec_leaf.bytes_from input_end at)

(* [e] as a literal in the record at hand: never below zero, as the 3D
   declaration guards it, nor above [most]. *)
let literal_of ?(most = max_int) compile (e : int expr) =
  match e with
  | Int _ -> fun _runtime _input_end _buf _base ~at:_ -> e
  | e ->
      let f : eval = compile e in
      fun runtime input_end buf base ~at ->
        let n = f runtime input_end buf base in
        if n < 0 || n > most then unholdable_size input_end ~at n else Int n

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
      ?most:int ->
      int expr ->
      w typ ->
      (int expr -> w typ -> a typ) ->
      a t option =
   fun ?most e elem k ->
    match (e, v compile elem) with
    | Int _, None -> None
    | _, b ->
        let e = literal_of ?most compile e in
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
      (* No more elements than a buffer can hold, as for a literal count. *)
      let most =
        Option.fold ~none:max_int
          ~some:(fun w -> Sys.max_string_length / max w 1)
          (field_wire_size elem)
      in
      region ~most len elem (fun len elem -> Array { len; elem; seq })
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
      label : case_label;
      body : 'w typ;
      bind : 'w t option;
      inject : 'k -> 'w -> 'a;
      project : 'a -> ('k * 'w) option;
    }
      -> ('a, 'k) case

let case compile
    (Case_branch { cb_tag; cb_label; cb_inner; cb_inject; cb_project }) =
  Case
    {
      tag = cb_tag;
      label = cb_label;
      body = cb_inner;
      bind = v compile cb_inner;
      inject = cb_inject;
      project = cb_project;
    }

let unread : int expr -> eval = fun _ _ _ _ _ -> 0
let sized_by_record t = Option.is_some (v unread t)

let binds cases =
  List.exists
    (fun (Case_branch { cb_inner; _ }) -> sized_by_record cb_inner)
    cases

(* The case of label [w], as [Codec_elem.case_of_label] selects it. *)
let rec select ~at w = function
  | [] -> raise_invalid_tag ~at (Int64.of_int w)
  | (Case { label = Label l; _ } as c) :: rest ->
      if l = w then c else select ~at w rest
  | (Case { label = Default; _ } as c) :: _ -> c
  | Case { label = Wide _; _ } :: rest -> select ~at w rest

let rec select_wide ~at w = function
  | [] -> raise_invalid_tag ~at w
  | (Case { label = Wide l; _ } as c) :: rest ->
      if Int64.equal l w then c else select_wide ~at w rest
  | (Case { label = Default; _ } as c) :: _ -> c
  | Case { label = Label _; _ } :: rest -> select_wide ~at w rest

let rec default ~at = function
  | [] -> raise_invalid_tag ~at 0L
  | (Case { label = Default; _ } as c) :: _ -> c
  | _ :: rest -> default ~at rest
