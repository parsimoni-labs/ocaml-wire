(* The cases of a union, staged when the codec is built. A union is a
   casetype whose tag is an earlier field: the tag comes from that field's
   reader as an integer and the union's bytes are the selected body alone, so
   decoding one is an integer lookup and a call. A tag the native int does not
   hold, of a 64-bit field, is its 64 bits: [union] refuses an index the native
   int does not hold, so no case claims it and it selects the default, as 3D's
   switch, which compares the 64 bits, does. *)

open Types
open Codec_leaf
open Codec_repr
open Codec_elem

type 'a union_case = {
  read : int -> runtime -> Input_end.t -> bytes -> int -> int -> 'a;
      (* Takes the tag too: a default branch hands it to its [inject]. The
         record's base comes before the body's offset, for a body sized by a
         field of the record. *)
  read_wide : int64 -> runtime -> Input_end.t -> bytes -> int -> int -> 'a;
      (* [read] of a tag the native int does not hold. *)
  size : runtime -> Input_end.t -> bytes -> int -> int -> int;
  check : runtime -> Input_end.t -> bytes -> int -> int -> unit;
  write : int -> runtime -> bytes -> int -> int -> 'a -> int;
      (* [-1] when the value is not this case's; otherwise the offset after the
         body, having checked the value's tag against the one on the wire. *)
  write_wide : int64 -> runtime -> bytes -> int -> int -> 'a -> int;
      (* [write] under a tag the native int does not hold. *)
}

(* How a tag selects its case. Small non-negative tags, the common shape of a
   type or version field, index a table; anything else is compared in turn. *)
type union_select =
  | Table of { index : int array; default : int }
  | Scan of { tags : int array; default : int }

let union_table_limit = 256

let union_select tags ~default =
  let fits t = t >= 0 && t < union_table_limit in
  if Array.for_all fits tags then begin
    let size = Array.fold_left (fun m t -> max m (t + 1)) 0 tags in
    let index = Array.make size default in
    (* Last to first, so the first case to claim a tag keeps it. *)
    for i = Array.length tags - 1 downto 0 do
      index.(tags.(i)) <- i
    done;
    Table { index; default }
  end
  else Scan { tags; default }

let rec scan_tags tags n i =
  if i = Array.length tags then -1
  else if tags.(i) = n then i
  else scan_tags tags n (i + 1)

(* The index of the case a tag selects, or [-1]. *)
let select_case select n =
  match select with
  | Table { index; default } ->
      if n >= 0 && n < Array.length index then Array.unsafe_get index n
      else default
  | Scan { tags; default } ->
      let i = scan_tags tags n 0 in
      if i < 0 then default else i

let union_tag_mismatch ~value ~field =
  Fmt.invalid_arg
    "Codec.encode: union value belongs to case %Ld but its tag field holds %Ld"
    value field

(* The default branch writes whatever tag its value carries. One an explicit
   case claims would decode as that case, with the default's body read as the
   other's, so the value is refused. *)
let union_default_claimed tag =
  Fmt.invalid_arg
    "Codec.encode: union value takes the default branch with tag %d, which a \
     case claims"
    tag

(* The write of a case: [-1] when the value is not its own, else its body
   written by [encode] once its tag is checked against the field's. *)
let union_write : type a k w.
    k typ ->
    claimed:int array ->
    is_default:bool ->
    (a -> (k * w) option) ->
    (w -> int) ->
    int ->
    a ->
    int =
 fun tag ~claimed ~is_default project encode expected v ->
  match project v with
  | None -> -1
  | Some (t, body) ->
      (match int_view ~fail:wide_value tag t with
      | value ->
          if value <> expected then
            union_tag_mismatch ~value:(Int64.of_int value)
              ~field:(Int64.of_int expected);
          if is_default && Array.mem value claimed then
            union_default_claimed value
      | exception Wide_value value ->
          union_tag_mismatch ~value ~field:(Int64.of_int expected));
      encode body

(* {!union_write} under a tag the native int does not hold, which no case
   claims. *)
let union_write_wide : type a k w.
    k typ -> (a -> (k * w) option) -> (w -> int) -> int64 -> a -> int =
 fun tag project encode expected v ->
  match project v with
  | None -> -1
  | Some (t, body) ->
      (match int_view ~fail:wide_value tag t with
      | value -> union_tag_mismatch ~value:(Int64.of_int value) ~field:expected
      | exception Wide_value value ->
          if not (Int64.equal value expected) then
            union_tag_mismatch ~value ~field:expected);
      encode body

(* A case whose body reads nothing of the record, staged once. *)
let union_case_plain : type a k w.
    k typ ->
    claimed:int array ->
    k option ->
    w typ ->
    (k -> w -> a) ->
    (a -> (k * w) option) ->
    a union_case =
 fun tag ~claimed cb_tag cb_inner cb_inject cb_project ->
  let encode = build_field_encoder_ctx cb_inner in
  let check = elem_check cb_inner in
  let is_default = Option.is_none cb_tag in
  (* [read_elem] reads where it is told, so the body is bounded first, as a
     bound case's is: bytes written after a check can select a case, or place
     the union, past their end. *)
  let body =
    match field_wire_size cb_inner with
    | Some sz ->
        fun runtime input_end buf off ->
          check_span_bounds input_end ~first:off ~sz;
          read_elem cb_inner runtime input_end buf off
    | None ->
        fun runtime input_end buf off ->
          check_span_bounds input_end ~first:off
            ~sz:(elem_size_of cb_inner runtime input_end buf off);
          read_elem cb_inner runtime input_end buf off
  in
  {
    read =
      (match cb_tag with
      | Some t ->
          fun _n runtime input_end buf _base off ->
            cb_inject t (body runtime input_end buf off)
      | None ->
          fun n runtime input_end buf _base off ->
            cb_inject (Types.of_int tag n) (body runtime input_end buf off));
    read_wide =
      (fun w runtime input_end buf _base off ->
        cb_inject (Types.of_int64 tag w) (body runtime input_end buf off));
    size =
      (fun runtime input_end buf _base off ->
        elem_size_of cb_inner runtime input_end buf off);
    check =
      (fun runtime input_end buf _base off -> check runtime input_end buf off);
    write =
      (fun expected runtime buf _base off v ->
        union_write tag ~claimed ~is_default cb_project
          (fun body -> encode runtime buf off body)
          expected v);
    write_wide =
      (fun expected runtime buf _base off v ->
        union_write_wide tag cb_project
          (fun body -> encode runtime buf off body)
          expected v);
  }

(* A case whose body the record sizes, bound to it each time. *)
let union_case_bound : type a k w.
    k typ ->
    claimed:int array ->
    k option ->
    w Codec_bind.t ->
    (k -> w -> a) ->
    (a -> (k * w) option) ->
    a union_case =
 fun tag ~claimed cb_tag bind cb_inject cb_project ->
  let is_default = Option.is_none cb_tag in
  let inject k =
    match cb_tag with Some t -> cb_inject t | None -> cb_inject k
  in
  let body runtime input_end buf base off =
    let t = bind runtime input_end buf base ~at:off in
    let sz = elem_size_of t runtime input_end buf off in
    check_span_bounds input_end ~first:off ~sz;
    read_elem t runtime input_end buf off
  in
  let encode runtime buf base off body =
    let t = bind runtime (Input_end.of_bytes buf) buf base ~at:(-1) in
    build_field_encoder_ctx t runtime buf off body
  in
  {
    read =
      (fun n runtime input_end buf base off ->
        inject (of_int tag n) (body runtime input_end buf base off));
    read_wide =
      (fun w runtime input_end buf base off ->
        inject (of_int64 tag w) (body runtime input_end buf base off));
    size =
      (fun runtime input_end buf base off ->
        elem_size_of
          (bind runtime input_end buf base ~at:off)
          runtime input_end buf off);
    check =
      (fun runtime input_end buf base off ->
        elem_check
          (bind runtime input_end buf base ~at:off)
          runtime input_end buf off);
    write =
      (fun expected runtime buf base off v ->
        union_write tag ~claimed ~is_default cb_project
          (encode runtime buf base off)
          expected v);
    write_wide =
      (fun expected runtime buf base off v ->
        union_write_wide tag cb_project (encode runtime buf base off) expected v);
  }

let union_case : type a k.
    compile:(int expr -> Codec_bind.eval) ->
    k typ ->
    claimed:int array ->
    (a, k) case_branch ->
    a union_case =
 fun ~compile tag ~claimed
     (Case_branch { cb_tag; cb_inner; cb_inject; cb_project; _ }) ->
  match Codec_bind.make compile cb_inner with
  | None -> union_case_plain tag ~claimed cb_tag cb_inner cb_inject cb_project
  | Some bind -> union_case_bound tag ~claimed cb_tag bind cb_inject cb_project

let rec write_union_case cases i expected runtime buf base off v =
  if i = Array.length cases then Types.raise_no_matching_case ()
  else
    let off' =
      (Array.unsafe_get cases i).write expected runtime buf base off v
    in
    if off' < 0 then
      write_union_case cases (i + 1) expected runtime buf base off v
    else off'

let rec write_union_case_wide cases i expected runtime buf base off v =
  if i = Array.length cases then Types.raise_no_matching_case ()
  else
    let off' =
      (Array.unsafe_get cases i).write_wide expected runtime buf base off v
    in
    if off' < 0 then
      write_union_case_wide cases (i + 1) expected runtime buf base off v
    else off'

(* Whether [w] is the integer view of a native int, signed or not. *)
let native_tag signed w =
  Int64.equal (Int64.of_int (Int64.to_int w)) w
  && (signed || Int64.compare w 0L >= 0)

(* A union's cases as an array and the selector into it: the explicit cases
   first, then the default if there is one, so a case's position is its tag's
   position among the tags. *)
let dispatch : type a k.
    compile:(int expr -> Codec_bind.eval) ->
    k typ ->
    (a, k) case_branch list ->
    a union_case array * union_select =
 fun ~compile tag branches ->
  let explicit, defaults =
    List.partition
      (fun (Case_branch { cb_tag; _ }) -> Option.is_some cb_tag)
      branches
  in
  let tags =
    Array.of_list
      (List.filter_map
         (fun (Case_branch { cb_label; _ }) ->
           match cb_label with
           | Label l -> Some l
           (* [union] refuses an index the native int does not hold. *)
           | Default | Wide _ -> None)
         explicit)
  in
  let default, last =
    match defaults with d :: _ -> (Array.length tags, [ d ]) | [] -> (-1, [])
  in
  let cases =
    Array.of_list
      (List.map (union_case ~compile tag ~claimed:tags) (explicit @ last))
  in
  (cases, union_select tags ~default)

(* Applied whole: across a module boundary that dune's dev profile makes
   opaque, an over-saturated application allocates. *)
let size c runtime input_end buf base first =
  c.size runtime input_end buf base first

let check c runtime input_end buf base first =
  c.check runtime input_end buf base first

type 'a t = {
  case_of : runtime -> Input_end.t -> bytes -> int -> 'a union_case;
  read : runtime -> Input_end.t -> bytes -> int -> int -> 'a;
  write : 'a -> runtime -> bytes -> int -> int -> int;
}

let case_of u = u.case_of
let read u = u.read
let write u = u.write

(* [case_of] of a tag the native int holds, its case, [Invalid_tag] at
   [tag_at] if none claims it. *)
let case_at cases select ~tag_at n runtime input_end buf base =
  let i = select_case select n in
  if i < 0 then
    raise_invalid_tag ~at:(tag_at runtime input_end buf base) (Int64.of_int n)
  else Array.unsafe_get cases i

(* [case_of] of a tag the native int does not hold, which no case claims. *)
let wide_case cases select ~tag_at w runtime input_end buf base =
  let default =
    match select with Table t -> t.default | Scan s -> s.default
  in
  if default < 0 then
    raise_invalid_tag ~at:(tag_at runtime input_end buf base) w
  else Array.unsafe_get cases default

let make ~compile ~tag_fn ~wide ~tag_at tag branches =
  let cases, select = dispatch ~compile tag branches in
  let case_at = case_at cases select ~tag_at
  and wide_case = wide_case cases select ~tag_at in
  match wide with
  | None ->
      {
        case_of =
          (fun runtime input_end buf base ->
            case_at
              (tag_fn runtime input_end buf base)
              runtime input_end buf base);
        read =
          (fun runtime input_end buf base first ->
            let n = tag_fn runtime input_end buf base in
            (case_at n runtime input_end buf base).read n runtime input_end buf
              base first);
        write =
          (fun v runtime buf base write_off ->
            let expected = tag_fn runtime (Input_end.of_bytes buf) buf base in
            write_union_case cases 0 expected runtime buf base write_off v);
      }
  | Some (signed, read) ->
      {
        case_of =
          (fun runtime input_end buf base ->
            let w = read runtime input_end buf base in
            if native_tag signed w then
              case_at (Int64.to_int w) runtime input_end buf base
            else wide_case w runtime input_end buf base);
        read =
          (fun runtime input_end buf base first ->
            let w = read runtime input_end buf base in
            if native_tag signed w then
              let n = Int64.to_int w in
              (case_at n runtime input_end buf base).read n runtime input_end
                buf base first
            else
              (wide_case w runtime input_end buf base).read_wide w runtime
                input_end buf base first);
        write =
          (fun v runtime buf base write_off ->
            let w = read runtime (Input_end.of_bytes buf) buf base in
            if native_tag signed w then
              write_union_case cases 0 (Int64.to_int w) runtime buf base
                write_off v
            else write_union_case_wide cases 0 w runtime buf base write_off v);
      }
