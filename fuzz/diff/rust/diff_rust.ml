type case = {
  id : int;
  outputs : string list;
  full : string list;
  selected : string list;
  checks : bool;
  fixed : bool;
  setters : string list;
  names : (string * string) list;
  reduce : bool;
}

(* The operations of [wire_rs_call], numbered as test/diff/gen_rust.ml
   numbers them, and its folds. *)
let op_validate = 0
let op_decode = 1
let op_encode = 2
let op_set = 3
let op_view = 4
let op_fold = 5
let op_frames = 6
let op_index = 7
let op_raw = 8
let op_reduce = 9
let op_back = 10

(* The folds' operations through [for_each] are theirs plus [each]. *)
let each = 10

external call : bytes -> bytes -> bytes -> bytes -> bytes -> int
  = "wire_rs_call_stub"
[@@noalloc]

let ints l =
  let b = Bytes.create (8 * List.length l) in
  List.iteri (fun i v -> Bytes.set_int64_le b (8 * i) (Int64.of_int v)) l;
  b

let txt = Bytes.create 4096
let r64 res i = Bytes.get_int64_le res (8 * i)
let r res i = Int64.to_int (r64 res i)

(* The slots [res] needs for [n] frames of [k] outputs, an error's included. *)
let slots ~n ~k = Bytes.create (8 * max 1024 (n * (k + 1)))

let run m ?(sel = 0) ?(off = 0) ?(len = 0) ?(extra = []) ~op
    ?(out = Bytes.empty) ?(res = slots ~n:1 ~k:0) buf =
  let args = ints ([ op; m.id; sel; off; len ] @ extra) in
  (call args buf out res txt, res)

(* The error [res] and [txt] hold. *)
let error res : Wire.Error.t =
  let kind : Wire.Error.kind =
    match r res 1 with
    | 1 -> Unexpected_eof { expected = r res 2; got = r res 3 }
    | 2 -> Trailing_bytes (r res 2)
    | 3 ->
        Invalid_enum
          {
            value = r res 2;
            valid = List.init (r res 3) (fun i -> r res (8 + i));
          }
    | 4 -> Invalid_tag (r64 res 2)
    | 5 -> Missing_terminator
    | 6 -> Non_zero_padding
    | 7 -> Value_out_of_range { value = r64 res 2 }
    | 8 -> Zero_divisor
    | 9 ->
        Constraint_failed
          {
            which =
              (match r res 2 with
              | 0 -> Where
              | 1 -> Field
              | 2 -> Action
              | _ -> Per_byte);
            value = (if r res 3 = 1 then Some (r64 res 4) else None);
          }
    | n -> Alcobar.failf "rust: an error of kind %d" n
  in
  let path =
    String.split_on_char '\000' (Bytes.sub_string txt 0 (r res 5))
    |> List.filter (fun s -> s <> "")
  in
  { at = r res 0; field = path; kind }

let validate m buf off =
  match run m ~op:op_validate ~off buf with
  | 0, _ -> Ok ()
  | 1, res -> Error (error res)
  | n, _ -> Alcobar.failf "rust validate: outcome %d" n

(* [decode], the record written back by [encode] in the bytes [size]
   measures. *)
let decode m buf off =
  let out = Bytes.create (Bytes.length buf + 16) in
  match run m ~op:op_decode ~off ~out buf with
  | 0, res -> Ok (Bytes.sub_string out 0 (r res 0))
  | 1, res -> Error (error res)
  | n, res when n > 100 ->
      Alcobar.failf "rust: encode refuses the record decode answers: %a"
        Wire.Error.pp (error res)
  | n, _ -> Alcobar.failf "rust decode: outcome %d" n

let named names res ~base =
  List.mapi (fun i name -> (name, r res (base + i))) names

(* The check at [off] in the [len] bytes there, then every output read
   through the accessors. *)
let view m buf off len =
  let res = slots ~n:1 ~k:(List.length m.outputs) in
  match run m ~op:op_view ~off ~len ~res buf with
  | 1, res -> Some (named m.outputs res ~base:0)
  | 0, _ -> None
  | n, _ -> Alcobar.failf "rust view: outcome %d" n

let fold_names m =
  [ ("full", m.full); ("selected", m.selected) ]
  @ if m.checks then [ ("checks", []) ] else []

let frames names res n =
  let k = List.length names in
  List.init n (fun i ->
      if r res (i * (k + 1)) = 1 then
        Some (named names res ~base:((i * (k + 1)) + 1))
      else None)

let fold_ops ?(for_each = false) ?reduce m sel (name, outputs) =
  let k = List.length outputs in
  let op_fold, op_frames, op_index, op_back =
    if for_each then
      (op_fold + each, op_frames + each, op_index + each, op_back + each)
    else (op_fold, op_frames, op_index, op_back)
  in
  let name = if for_each then "for_each " ^ name else name in
  let scan buf off len =
    match run m ~op:op_fold ~sel ~off ~len ~res:(slots ~n:1 ~k) buf with
    | 1, res -> Some (named outputs res ~base:1)
    | 0, _ -> None
    | n, _ -> Alcobar.failf "rust fold %s: outcome %d" name n
  in
  let batch buf off len stride =
    let n =
      if stride > 0 && len > 0 then (min len (Bytes.length buf) / stride) + 1
      else 1
    in
    match
      run m ~op:op_frames ~sel ~off ~len ~extra:[ stride ] ~res:(slots ~n ~k)
        buf
    with
    | -1, _ -> None
    | n, res -> Some (frames outputs res n)
  in
  let index buf offs lens =
    let n = Array.length offs in
    match
      run m ~op:op_index ~sel
        ~extra:((n :: Array.to_list offs) @ Array.to_list lens)
        ~res:(slots ~n ~k) buf
    with
    | -1, _ -> Alcobar.failf "rust %s over an index: refused" name
    | n, res -> frames outputs res n
  in
  (* At most one record per byte, then the error from the cell [tail]. *)
  let back buf =
    let len = Bytes.length buf in
    let tail = (len + 1) * (k + 1) in
    let res = Bytes.create (8 * (tail + 1024)) in
    match run m ~op:op_back ~sel ~len ~extra:[ tail ] ~res buf with
    | -1, _ -> Alcobar.failf "rust %s back to back: refused" name
    | n, res when n >= 0 -> (frames outputs res n, None)
    | n, res ->
        ( frames outputs res (-2 - n),
          Some (error (Bytes.sub res (8 * tail) (8 * 1024))) )
  in
  {
    Diff_ocaml.scan_name = "rust " ^ name;
    scan_fields = outputs;
    scan;
    scan_batch = Some batch;
    scan_index = Some index;
    scan_back = Some back;
    scan_reduce = reduce;
  }

(* The reduction [t] of [m] over the records of [buf], back to back or in the
   slots of [stride] bytes, in one part or in two from byte [split]: its leaves
   in the first cells, then the error that stops it, if any. *)
let reduce m t stride split buf =
  let n = Diff_ocaml.leaves t in
  let res = Bytes.create (8 * (n + 1024)) in
  let shown res = Diff_ocaml.show_cells t (List.init n (r res)) in
  match
    run m ~op:op_reduce
      ~off:(Option.value ~default:0 split)
      ~len:(if split = None then 0 else 1)
      ~extra:[ Option.value ~default:0 stride; n ]
      ~res buf
  with
  | 0, res -> Ok (shown res)
  | 1, res -> Error (error (Bytes.sub res (8 * n) (8 * 1024)), shown res)
  | k, _ -> Alcobar.failf "rust reduce: outcome %d" k

(* The folds of [m], the first of which also runs [reduce]. *)
let folds ?reduce m =
  List.mapi
    (fun sel f -> fold_ops ?reduce:(if sel = 0 then reduce else None) m sel f)
    (fold_names m)
  @ List.mapi (fold_ops ~for_each:true m) (fold_names m)

let full m = (fold_ops m 0 ("full", m.full)).scan

let views c m =
  Diff_ocaml.view_scan ~name:"rust views" ~codec:c ~fields:m.outputs
    ~full:(full m) (view m)

let values c m =
  Diff_ocaml.values_scan ~name:"rust values" ~codec:c ~fields:m.full
    ~full:(full m)
    { Diff_ocaml.decode = decode m; validate = validate m }

(* {1 The Rust form} *)

let err_error e = Fmt.kstr (fun s -> Error s) "%a" Wire.Error.pp e
let err_outcome n = Fmt.kstr (fun s -> Error s) "outcome %d" n

(* [op] of [m] writing into [out] at [off], from [src]. *)
let write m ~op src out off =
  match run m ~op ~off ~out src with
  | 0, _ -> Ok ()
  | 1, res -> err_error (error res)
  | n, _ -> err_outcome n

let encode m s out off = write m ~op:op_encode (Bytes.of_string s) out off
let set m s out off = write m ~op:op_set (Bytes.of_string s) out off

(* The outputs of the root's scalar fields the views read, each named as the
   codec names its field. *)
let check m b o =
  Option.map
    (List.filter_map (fun (n, v) ->
         Option.map
           (fun name -> (name, string_of_int v))
           (List.assoc_opt n m.names)))
    (view m b o (Bytes.length b - o))

type any = Any : 'a Wire.Codec.t -> any

(* The schemas of test/ocaml the index holds. *)
let schemas =
  [
    ("sized", Any Schemas.sized);
    ("overflow", Any Schemas.overflow);
    ("shared", Any Schemas.shared);
    ("skipped", Any Schemas.skipped);
    ("checked", Any Schemas.checked);
  ]

module type INDEX = sig
  val name : string
  val structured : (string * case) list
  val schemas : (string * case) list
  val sampled : (string * case) list
  val refused : (string * string) list
  val scan_refused : (string * string) list
end

(* Why a form refuses: the setters {!Wire_gen.Records.settable} documents, the
   borrow a Rust view holds, a codec the index lacks. *)
let no_setter = "no field a setter writes in place (Wire_gen.Records.settable)"
let no_view = "a Rust view borrows its bytes: none changes while it lives"
let no_raw = "only the schema checked has an unchecked reader"
let not_indexed = "not in the index"

module Backend (I : INDEX) = struct
  type t = { label : string; m : case option; codec : any option }

  let name = I.name
  let offsets = `Unsigned
  let refused = I.refused
  let scan_refused = I.scan_refused
  let scope = [ ("set", no_setter); ("view", no_view); ("raw", no_raw) ]

  let structured label =
    List.find_map
      (fun (Diff_codecs.Scan c) ->
        if c.label = label then Some (Any c.codec) else None)
      Diff_codecs.scan_cases

  let find label p =
    match p with
    | Some (Fuzz_gen.Pack g) ->
        {
          label;
          m = List.assoc_opt label I.sampled;
          codec = Some (Any (Fuzz_gen.codec g));
        }
    | None -> (
        match List.assoc_opt label I.structured with
        | Some m -> { label; m = Some m; codec = structured label }
        | None ->
            {
              label;
              m = List.assoc_opt label I.schemas;
              codec = List.assoc_opt label schemas;
            })

  let op f t =
    match t.m with
    | Some m -> Ok (f m)
    | None ->
        Error
          (Option.value ~default:not_indexed (List.assoc_opt t.label I.refused))

  let validate = op validate
  let decode = op decode
  let encode = op encode
  let check = op check
  let view _ = Error no_view

  let set t =
    Result.bind (op Fun.id t) (fun m ->
        if m.setters = [] then Error no_setter else Ok (m.setters, set m))

  (* The schema [checked] is the one whose records break its constraints. *)
  let raw t =
    match t.m with
    | Some m when t.label = "checked" ->
        Ok (fun src out off -> write m ~op:op_raw src out off)
    | Some _ -> Error no_raw
    | None -> Error not_indexed

  let scans t =
    match (t.m, t.codec) with
    | Some m, Some (Any c) ->
        let reducer =
          if m.reduce then Option.map (reduce m) (Diff_ocaml.reduction c)
          else None
        in
        Ok (folds ?reduce:reducer m @ [ views c m; values c m ])
    | Some m, None -> Ok (folds m)
    | None, _ ->
        Error
          (Option.value ~default:not_indexed
             (List.assoc_opt t.label I.scan_refused))
end
