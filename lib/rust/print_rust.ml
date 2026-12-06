(* A module's code tree as Rust: a guard is [split_first_chunk] on a slice,
   a checked operation is [checked_*], a mutable local is [let mut], or a
   [Cell] where a join reads it, slots are [chunks_exact] and frames a [zip]
   of their offsets and lengths, the error is the module's [Error] with its
   [Path] and [Kind], and the prelude is [Prelude]'s. The printer decides
   nothing: a guard's [fails] is lowering's test for the targets that cancel
   bounds, and Rust's slices make the split the test. *)

module Ir = Wire_gen.Ir

let refuse fmt = Fmt.invalid_arg ("Print_rust.rs: " ^^ fmt)

module Names = Wire.Private.Names
open Rust_ops
open Rust_tree

(* The name a field was given, from the OCaml label lowering names it by:
   [type_] is the field [type], escaped for OCaml. *)
let unlabel s =
  let n = String.length s in
  let stem = if n > 0 then String.sub s 0 (n - 1) else s in
  if
    n > 0
    && s.[n - 1] = '_'
    && Names.escapes (Names.ocaml_keywords @ Names.oxcaml_keywords) stem
  then stem
  else s

(* As Wire_rust documents: the field's name, escaped for Rust. *)
let ident s = Names.rust_ident (unlabel s)

(* The name of an accessor, which Records escapes where it is a value of the
   OCaml module: Rust's are methods, which no value shadows, and [size] is
   [size]. *)
let member s =
  let module Rc = Wire_gen.Records in
  let n = String.length s in
  let reserved = Rc.helper_names @ Rc.root_names @ Rc.sub_names in
  if n > 1 && s.[n - 1] = '_' && Names.escapes reserved (String.sub s 0 (n - 1))
  then ident (String.sub s 0 (n - 1))
  else ident s

(* {1 Literals and types} *)

let bytes_of : Ir.width -> int = function
  | W8 -> 1
  | W16 -> 2
  | W32 -> 4
  | W64 -> 8

let suffix : Ir.endian -> string = function Big -> "be" | Little -> "le"

(* As Walk.int_lit: a negative literal in parentheses. *)
let int_lit (rep : Ir.rep) n =
  match rep with
  | U64 -> Fmt.str "%Luu64" n
  | r when Int64.compare n 0L < 0 -> Fmt.str "(%Ld%s)" n (rep_ty r)
  | r -> Fmt.str "%Ld%s" n (rep_ty r)

(* As Walk.rust_string: Rust's strings are UTF-8. *)
let rust_string s =
  if not (String.is_valid_utf_8 s) then refuse "the string %S is not UTF-8" s;
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | c when Char.code c < 0x20 || Char.code c = 0x7f ->
          let hex = "0123456789abcdef" in
          Buffer.add_string b "\\x";
          Buffer.add_char b hex.[Char.code c lsr 4];
          Buffer.add_char b hex.[Char.code c land 0xf]
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

(* A path of the module, [A.b] as [a::b]: its last name is [last]'s. *)
let path ~last name =
  match List.rev (String.split_on_char '.' name) with
  | [] -> last name
  | x :: up -> String.concat "::" (List.rev_map ident up @ [ last x ])

(* A type of the module: a view, [t], is [View], as Wire_rust names it. *)
let type_ident = function "t" -> "View" | n -> String.capitalize_ascii n
let type_name n = path ~last:type_ident n

(* The [Check] of the view [n]: [ipv4.t] is [ipv4::Check]. *)
let check_name n = path ~last:(fun _ -> "Check") n

let helpers =
  [
    "pos";
    "fail";
    "eof_if";
    "sat";
    "refused";
    "is_eof";
    "within";
    "framed";
    "get";
    "rd";
    "span";
    "put";
    "zeros";
    "lsl";
    "lsr";
    "arr";
    "fix";
    "head";
  ]

(* A function of the module, named apart from the prelude's helpers: the
   walk's [refused] is [refused_] beside the prelude's [refused]. *)
let fn_ident n =
  if String.starts_with ~prefix:"set_" n then
    "set_" ^ member (String.sub n 4 (String.length n - 4))
  else ident (if List.mem n helpers then n ^ "_" else n)

let fn_name n = path ~last:fn_ident n

(* The name at the end of the path [n]. *)
let base n = List.hd (List.rev (String.split_on_char '.' n))

(* The key of a type of the module: its own name, without the path. *)
let type_key n = String.capitalize_ascii (base n)

(* A case of a variant in CamelCase, as Wire_rust names it: [Add_order] is
   [AddOrder], each name of [cases] made apart from the ones before. *)
let case_names cases =
  let camel c =
    let v =
      String.concat ""
        (List.map String.capitalize_ascii (String.split_on_char '_' c))
    in
    if v = "Self" then "Self_" else v
  in
  let rec go taken = function
    | [] -> []
    | c :: rest ->
        let rec unique v = if List.mem v taken then unique (v ^ "_") else v in
        let v = unique (camel c) in
        (c, v) :: go (v :: taken) rest
  in
  go [] cases

(* {1 The module}

   What the printer reads off the whole module: the functions by name, for
   their parameters and receivers; the fields of each record, for [Make]; the
   types that borrow a buffer, which take a lifetime; and the variables a
   function writes through, which are [mut]. *)

type m = {
  fns : (string, Ir.fn) Hashtbl.t;
  records : (string, (string * Ir.ty) list) Hashtbl.t;
      (** By the record's path from the module's top. *)
  variants : (string, (string * Ir.ty list) list) Hashtbl.t;
  borrows : (string, unit) Hashtbl.t;
  scope : string;  (** The path of the submodule printed, ending in a dot. *)
  writes : (int, unit) Hashtbl.t;  (** Windows stored into, and their bytes. *)
  sets : (int, unit) Hashtbl.t;  (** Variables assigned. *)
  cells : (int, unit) Hashtbl.t;
      (** The mutable locals a join reads or assigns, each a [Cell]: the closure
          of a join borrows what it reads, which would keep the code around it
          from assigning it. *)
  cell : string;
      (** The path of [Cell]: its name, which the module imports, unless one of
          its types takes it. *)
}

let rec fns_of items =
  List.concat_map
    (function
      | Ir.Fn f -> [ f ]
      | Rec fs -> fs
      | Sub (_, l) -> fns_of l
      | Type _ | Record _ | Variant _ -> [])
    items

(* The functions of [items], by their paths. *)
let rec paths_of ?(path = "") items =
  List.concat_map
    (function
      | Ir.Fn f -> [ (path ^ f.name, f) ]
      | Rec fs -> List.map (fun (f : Ir.fn) -> (path ^ f.name, f)) fs
      | Sub (n, l) -> paths_of ~path:(path ^ n ^ ".") l
      | Type _ | Record _ | Variant _ -> [])
    items

(* The records of [items], by their paths. *)
let rec records_of ?(path = "") items =
  List.concat_map
    (function
      | Ir.Record r -> [ (path ^ r.name, r.fields) ]
      | Sub (n, l) -> records_of ~path:(path ^ n ^ ".") l
      | Fn _ | Rec _ | Type _ | Variant _ -> [])
    items

let rec variants_of ?(path = "") items =
  List.concat_map
    (function
      | Ir.Variant v -> [ (path ^ v.name, v.cases) ]
      | Sub (n, l) -> variants_of ~path:(path ^ n ^ ".") l
      | Fn _ | Rec _ | Type _ | Record _ -> [])
    items

let rec types_of ?(path = "") items =
  List.concat_map
    (function
      | Ir.Type t -> [ (path ^ t.name, t.def) ]
      | Sub (n, l) -> types_of ~path:(path ^ n ^ ".") l
      | Fn _ | Rec _ | Record _ | Variant _ -> [])
    items

(* The key of the type [n] the submodule printed names: its own where it
   defines one, else by its path from the top. *)
let key m tbl n =
  if Hashtbl.mem tbl (m.scope ^ n) then m.scope ^ n
  else if type_key n = "Records" then "Records"
  else n

let find_record m n = Hashtbl.find_opt m.records (key m m.records n)
let find_variant m n = Hashtbl.find_opt m.variants (key m m.variants n)

(* The case [c] of the variant [v]. *)
let case m v c =
  match find_variant m v with
  | Some cases -> (
      match List.assoc_opt c (case_names (List.map fst cases)) with
      | Some c -> c
      | None -> c)
  | None -> c

(* The constructor [n] of a variant of the module, named by its type's path,
   [body.t.Add_order], as [body::View::AddOrder]. *)
let constructor m n =
  match List.rev (String.split_on_char '.' n) with
  | c :: t :: up when t <> "" && Char.lowercase_ascii t.[0] = t.[0] ->
      let v = String.concat "." (List.rev (t :: up)) in
      Some
        (String.concat "::"
           (List.rev_map ident up @ [ type_ident t; case m v c ]))
  | _ -> None

(* Whether the type [n] borrows: the submodule's own where it defines one,
   borrowing or not. *)
let borrowed m n =
  let own = m.scope ^ n in
  if Hashtbl.mem m.records own || Hashtbl.mem m.variants own then
    Hashtbl.mem m.borrows own
  else Hashtbl.mem m.borrows (key m m.borrows n)

(* The type [n] in a signature of the submodule printed: one of another
   submodule by its path from the top, as Wire_rust writes it. *)
let outer m n =
  let own =
    Hashtbl.mem m.records (m.scope ^ n) || Hashtbl.mem m.variants (m.scope ^ n)
  in
  if m.scope = "" || own || not (String.contains n '.') then type_name n
  else
    let depth = List.length (String.split_on_char '.' m.scope) - 1 in
    String.concat "" (List.init depth (fun _ -> "super::")) ^ type_name n

let rec borrows m (t : Ir.ty) =
  match t with
  | Slice | Window | Array _ -> true
  | Fixed (_, t) -> borrows m t
  | Named n -> borrowed m n
  | Option t | List t | Ref t -> borrows m t
  | Tuple l -> List.exists (borrows m) l
  | Result (a, b) -> borrows m a || borrows m b
  | Rep _ | Bool | Unit | Carrier _ | String | Poly _ | Fun _ | Lanes _ | Err ->
      false

(* The types that borrow a buffer: [Records], and those of the module that
   hold a slice or such a type. *)
let mark_borrows m items =
  Hashtbl.replace m.borrows "Records" ();
  let defs =
    List.map (fun (n, fs) -> (n, List.map snd fs)) (records_of items)
    @ List.map (fun (n, cs) -> (n, List.concat_map snd cs)) (variants_of items)
    @ List.map (fun (n, t) -> (n, [ t ])) (types_of items)
  in
  let changed = ref true in
  (* A type names the others from the top, or its own module's. *)
  let scope n =
    match String.rindex_opt n '.' with
    | Some i -> String.sub n 0 (i + 1)
    | None -> ""
  in
  while !changed do
    changed := false;
    List.iter
      (fun (n, tys) ->
        let k = n in
        let m = { m with scope = scope n } in
        if (not (Hashtbl.mem m.borrows k)) && List.exists (borrows m) tys then begin
          Hashtbl.replace m.borrows k ();
          changed := true
        end)
      defs
  done

(* The windows stored into, and every window, variable and argument their
   bytes come from: those are [&mut]. *)
let mark_writes m fns =
  let w = m.writes in
  let has (v : Ir.var) = Hashtbl.mem w v.id in
  let changed = ref true in
  let add (v : Ir.var) =
    if not (has v) then begin
      Hashtbl.replace w v.id ();
      changed := true
    end
  in
  let arg (callee : Ir.fn) i (_, (a : Ir.t)) =
    match (List.nth_opt callee.params i, a) with
    | Some (_, p), Var o when has p -> add o
    | _ -> ()
  in
  let step : Ir.t -> unit = function
    | Store { win; _ } -> add win
    | Guard { win; of_ = Var o; rest; _ }
      when has win || Option.fold ~none:false ~some:has rest ->
        add o
    | Within { win; of_ = Var o; _ } when has win -> add o
    | Rt ("put", (_, Var o) :: _) -> add o
    | Let (v, Var o, _) when has v -> add o
    | Each { vars; over = Chunks (o, _); _ } when List.exists has vars -> add o
    | Call (name, args) -> (
        match Hashtbl.find_opt m.fns name with
        | Some callee -> List.iteri (arg callee) args
        | None -> ())
    | _ -> ()
  in
  while !changed do
    changed := false;
    List.iter (fun (f : Ir.fn) -> iter step f.body) fns
  done;
  List.iter
    (fun (f : Ir.fn) ->
      iter
        (function Set (v, _) -> Hashtbl.replace m.sets v.id () | _ -> ())
        f.body)
    fns

(* The mutable locals a join reads or assigns, {!m.cells}; one a callee
   assigns is passed as [&mut] and stays one. *)
let mark_cells m fns =
  let muts = Hashtbl.create 16 in
  let mut : Ir.t -> unit = function
    | Mut (v, _, _) -> (
        match v.ty with Ref _ -> () | _ -> Hashtbl.replace muts v.id ())
    | _ -> ()
  in
  let used : Ir.t -> unit = function
    | (Var v | Set (v, _)) when Hashtbl.mem muts v.id ->
        Hashtbl.replace m.cells v.id ()
    | _ -> ()
  in
  List.iter (fun (f : Ir.fn) -> iter mut f.body) fns;
  List.iter
    (fun (f : Ir.fn) ->
      iter (function Ir.Join { body; _ } -> iter used body | _ -> ()) f.body)
    fns

let env (modl : Ir.modl) =
  let m =
    {
      fns = Hashtbl.create 64;
      records = Hashtbl.create 16;
      variants = Hashtbl.create 16;
      borrows = Hashtbl.create 16;
      scope = "";
      writes = Hashtbl.create 64;
      sets = Hashtbl.create 64;
      cells = Hashtbl.create 16;
      cell =
        (let key (n, _) = type_key n = "Cell" in
         if
           List.exists key (records_of modl.items)
           || List.exists key (variants_of modl.items)
           || List.exists key (types_of modl.items)
         then "core::cell::Cell"
         else "Cell");
    }
  in
  let fns = fns_of modl.items in
  List.iter (fun (f : Ir.fn) -> Hashtbl.replace m.fns f.name f) fns;
  List.iter (fun (n, f) -> Hashtbl.replace m.fns n f) (paths_of modl.items);
  List.iter
    (fun (n, fs) -> Hashtbl.replace m.records n fs)
    (records_of modl.items);
  List.iter
    (fun (n, cs) -> Hashtbl.replace m.variants n cs)
    (variants_of modl.items);
  mark_borrows m modl.items;
  mark_writes m fns;
  mark_cells m fns;
  m

(* {2 Types}

   A signature names its lifetime ['a], a local annotation ['_]. A function
   the caller passes is [impl FnMut] where it is a parameter, [&mut dyn FnMut]
   anywhere else, as [fold]'s [invalid] is. An array of positions holds
   [usize]s, as [Records::Frames] does. *)

let rec ty m ~lt ~top (t : Ir.ty) =
  let ty' = ty m ~lt ~top:false in
  match t with
  | Rep r -> rep_ty r
  | Bool -> "bool"
  | Unit -> "()"
  | Carrier c -> carrier_ty c
  | String -> "&'static str"
  | Slice | Window -> Fmt.str "&%s [u8]" lt
  | Fixed (n, String) -> Fmt.str "[u8; %d]" n
  | Fixed (n, _) -> Fmt.str "&%s [u8; %d]" lt n
  | Array (Rep Int) -> Fmt.str "&%s [usize]" lt
  | Array t -> Fmt.str "&%s [%s]" lt (ty' t)
  | Ref t -> Fmt.str "&mut %s" (ty' t)
  | Option t -> Fmt.str "Option<%s>" (ty' t)
  | List t -> Fmt.str "Vec<%s>" (ty' t)
  | Tuple [] -> "()"
  | Tuple [ t ] -> ty' t
  | Tuple l -> Fmt.str "(%s)" (String.concat ", " (List.map ty' l))
  | Result (a, b) -> Fmt.str "Result<%s, %s>" (ty' a) (ty' b)
  | Named n when borrowed m n -> Fmt.str "%s<%s>" (outer m n) lt
  | Named n -> outer m n
  | Poly s -> String.uppercase_ascii s
  | Fun (args, r) ->
      let args = String.concat ", " (List.map (fun (_, t) -> ty' t) args) in
      let r = match r with Unit -> "" | r -> " -> " ^ ty' r in
      if top then Fmt.str "impl FnMut(%s)%s" args r
      else Fmt.str "&mut dyn FnMut(%s)%s" args r
  | Lanes (n, _) -> refuse "a type of %d lanes: Rust has no SIMD lanes" n
  | Err -> "Error"

let rec polys (t : Ir.ty) =
  match t with
  | Poly s -> [ String.uppercase_ascii s ]
  | Array t | Ref t | Option t | List t -> polys t
  | Tuple l -> List.concat_map polys l
  | Result (a, b) -> polys a @ polys b
  | Fun (args, r) -> List.concat_map (fun (_, t) -> polys t) args @ polys r
  | Rep _ | Bool | Unit | Carrier _ | String | Slice | Fixed _ | Window
  | Named _ | Lanes _ | Err ->
      []

let is_fun : Ir.ty -> bool = function
  | Fun _ | Option (Fun _) -> true
  | _ -> false

(* {1 Functions}

   A function's variables keep their names where they are unique, and take a
   suffix where two share one. A window is a slice or an array its variable
   names, the array of bytes [rd] copies out where a test outside proved
   them ({!Ir.Within}), or, where it is written, the buffer and offset
   [put] writes at. *)

type win = Slice | Copy | Pair of { buf : string; at : string }

(* The inline records of {!Ir.t}'s nodes, which a function takes whole. *)
type guard = {
  win : Ir.var;
  of_ : Ir.t;
  at : Ir.t;
  len : Ir.t;
  rest : Ir.var option;
  ok : Ir.t;
  fail : Ir.t;
}

type within = { w : Ir.var; w_of : Ir.t; w_at : Ir.t; known : int; in_ : Ir.t }
type join = { j : string; params : Ir.var list; j_body : Ir.t; j_in : Ir.t }
type catch = { c_body : Ir.t; err : Ir.var; eof : bool; handler : Ir.t }

type each = {
  vars : Ir.var list;
  over : Ir.over;
  e_body : Ir.t;
  collect : bool;
}

(* Where a failure leaves to: the [Catch] block of that label, the function
   with [None] or with [Err], or nowhere, inside a closure. *)
type exit = Label of string | None_ | Err_ | Closure of string

(* What becomes of a block's last value: the block's, a statement's, or an
   element of the list [Each] collects. *)
type tail = Value | Discard | Push of string

(* A value is discarded with [let _], which Rust's lints ask of an unused
   value; an effect ends with [;]. *)
let finish tail ~statement s =
  match tail with
  | Value -> s
  | Discard when statement -> s ^ ";"
  | Discard -> "let _ = " ^ s ^ ";"
  | Push out -> Fmt.str "%s.push(%s);" out s

let is_effect : Ir.t -> bool = function
  | Set _ | Store _ | While _ | Each _ | Fail _ | Return _ | Invalid_arg _
  | If _ | Switch _ | Match _ | Call _ | Rt _ | Apply _ | Jump _ | Seq _
  | Tuple [] ->
      true
  | _ -> false

type cx = {
  m : m;
  names : (int, string) Hashtbl.t;
  used : (string, unit) Hashtbl.t;
  wins : (int, win) Hashtbl.t;
  joins : (string, string) Hashtbl.t;
  self : int option;
  exit : exit;
  in_join : bool;
  ind : int;
  want : Ir.ty option;
      (** The type the value printed takes, where it holds bytes of a constant
          size: a tail of the function, a [let], an element. *)
  ret : Ir.ty;  (** The function's. *)
  tails : (string, unit) Hashtbl.t;
      (** The joins whose value is the function's: each other exit of the code
          after one returns. *)
}

let fresh cx base =
  let base = ident base in
  let rec go k =
    let n = if k = 0 then base else Fmt.str "%s_%d" base k in
    if Hashtbl.mem cx.used n then go (k + 1)
    else begin
      Hashtbl.replace cx.used n ();
      n
    end
  in
  go 0

let name cx (v : Ir.var) =
  match Hashtbl.find_opt cx.names v.id with
  | Some n -> n
  | None ->
      let n = fresh cx v.name in
      Hashtbl.replace cx.names v.id n;
      n

let writes cx (v : Ir.var) = Hashtbl.mem cx.m.writes v.id
let mut_ cx v = if writes cx v then "_mut" else ""
let indent n = String.make (4 * n) ' '
let deeper cx = { cx with ind = cx.ind + 1 }

let line cx b fmt =
  Fmt.kstr
    (fun s ->
      Buffer.add_string b (indent cx.ind);
      Buffer.add_string b s;
      Buffer.add_char b '\n')
    fmt

(* A local's annotation: the scalars', so a literal takes its type. *)
let annot cx (v : Ir.var) =
  match v.ty with
  | Rep _ | Bool | Carrier _ | Fixed _ ->
      ": " ^ ty cx.m ~lt:"'_" ~top:false v.ty
  | _ -> ""

let var cx (v : Ir.var) =
  if cx.self = Some v.id then "(*self)"
  else
    match (Hashtbl.find_opt cx.wins v.id, v.ty) with
    | Some Copy, _ -> Fmt.str "(&%s[..])" (name cx v)
    | Some (Pair _), _ ->
        refuse "the window %s, which a Within binds to write, is no value"
          v.name
    | _, Ref _ -> Fmt.str "(*%s)" (name cx v)
    | _ when Hashtbl.mem cx.m.cells v.id -> Fmt.str "%s.get()" (name cx v)
    | _ -> name cx v

let const : Ir.t -> int64 option = function Int (_, n) -> Some n | _ -> None

let rec diverges : Ir.t -> bool = function
  | Fail _ | Return _ | Invalid_arg _ -> true
  | Seq l -> ( match List.rev l with x :: _ -> diverges x | [] -> false)
  | Let (_, _, b) | Mut (_, _, b) | Let_tuple (_, _, b) -> diverges b
  | If (_, a, b) -> diverges a && diverges b
  | _ -> false

let is_block : Ir.t -> bool = function
  | Let _ | Mut _ | Let_tuple _ | Guard _ | Within _ | Join _ | Catch _ -> true
  | Seq (_ :: _ :: _) -> true
  | _ -> false

(* {2 Bytes}

   As Walk.load: a load at a constant offset of an array indexes it, and
   builds the integer from those bytes. *)

let load_bytes w k n endian t =
  if n = 1 then Fmt.str "%s[%d]" w k
  else
    Fmt.str "%s::from_%s_bytes([%s])" t (suffix endian)
      (String.concat ", " (List.init n (fun i -> Fmt.str "%s[%d]" w (k + i))))

(* The Rust type a load of [width] bytes reads, before it widens. *)
let loaded width (sign : Ir.sign) =
  Fmt.str "%s%d" (if sign = Signed then "i" else "u") (8 * bytes_of width)

(* The integer a load reads, in {!loaded}'s type. *)
let raw_load cx ~(win : Ir.var) ~at ~width ~endian ~(sign : Ir.sign) =
  let n = bytes_of width in
  let t = loaded width sign in
  let raw =
    match Hashtbl.find_opt cx.wins win.id with
    | Some (Pair { buf; at = a }) when n = 1 ->
        Fmt.str "rd::<1>(%s, %s + %d)[0]" buf a at
    | Some (Pair { buf; at = a }) ->
        Fmt.str "%s::from_%s_bytes(rd::<%d>(%s, %s + %d))" t (suffix endian) n
          buf a at
    | _ -> load_bytes (name cx win) at n endian t
  in
  if n = 1 && sign = Signed then Fmt.str "(%s as i8)" raw else raw

let load cx ~win ~at ~width ~endian ~sign ~into =
  Fmt.str "(%s as %s)" (raw_load cx ~win ~at ~width ~endian ~sign) (rep_ty into)

(* As Rust_module's [encode]: [put] where the window is a buffer and an
   offset, an array's bytes copied where it is an array. *)
let store cx ~(win : Ir.var) ~at ~width ~endian v =
  let n = bytes_of width in
  let bytes =
    if n = 1 then Fmt.str "[%s as u8]" (atom v)
    else Fmt.str "(%s as u%d).to_%s_bytes()" v (8 * n) (suffix endian)
  in
  match Hashtbl.find_opt cx.wins win.id with
  | Some (Pair { buf; at = a }) ->
      Fmt.str "put(%s, %s + %d, &%s)" buf a at bytes
  | _ when n = 1 -> Fmt.str "%s[%d] = %s as u8" (name cx win) at (atom v)
  | _ ->
      Fmt.str "%s[%d..%d].copy_from_slice(&%s)" (name cx win) at (at + n) bytes

(* {2 Errors} *)

let predicate : Wire.Error.predicate -> string = function
  | Where -> "Where"
  | Field -> "Field"
  | Action -> "Action"
  | Per_byte -> "PerByte"

let i64s l =
  String.concat ", " (List.map (fun n -> int_lit Int (Int64.of_int n)) l)

let static_kind : Wire.Error.kind -> string = function
  | Unexpected_eof { expected; got } ->
      Fmt.str "Kind::UnexpectedEof { expected: %d, got: %d }" expected got
  | Trailing_bytes n -> Fmt.str "Kind::TrailingBytes(%d)" n
  | Invalid_enum { value; valid } ->
      Fmt.str "Kind::InvalidEnum { value: %s, valid: &[%s] }"
        (int_lit Int (Int64.of_int value))
        (i64s valid)
  | Invalid_tag n ->
      Fmt.str "Kind::InvalidTag(%s)" (int_lit Int (Int64.of_int n))
  | Missing_terminator -> "Kind::MissingTerminator"
  | Non_zero_padding -> "Kind::NonZeroPadding"
  | Value_out_of_range { value } ->
      Fmt.str "Kind::ValueOutOfRange { value: %s }" (int_lit Int value)
  | Zero_divisor -> "Kind::ZeroDivisor"
  | Constraint_failed { which; value } ->
      Fmt.str "Kind::ConstraintFailed { which: Predicate::%s, value: %s }"
        (predicate which)
        (match value with
        | None -> "None"
        | Some v -> Fmt.str "Some(%s)" (int_lit Int v))
  | Encoding_rule r -> refuse "the encoding rule %S: Rust's Kind has none" r

(* As Records.path_push: the field's names pushed on the root. *)
let path_of field =
  List.fold_left
    (fun p n -> if n = "" then p else Fmt.str "%s.push(%s)" p (rust_string n))
    "Path::ROOT" field

(* {2 Terms} *)

let alias cx (v : Ir.var) (a : Ir.t) =
  match a with
  | Var o -> (
      match Hashtbl.find_opt cx.wins o.id with
      | Some w -> Hashtbl.replace cx.wins v.id w
      | None -> ())
  | _ -> ()

let tuple_pat cx = function
  | [] -> "()"
  | [ v ] -> name cx v
  | vs -> Fmt.str "(%s)" (String.concat ", " (List.map (name cx) vs))

(* Whether a value of [t] is [Copy]. *)
let rec copyable m (t : Ir.ty) =
  match t with
  | List _ | Ref _ | Fun _ -> false
  | Option t -> copyable m t
  | Tuple l -> List.for_all (copyable m) l
  | Result (a, c) -> copyable m a && copyable m c
  | Named n -> (
      match (find_record m n, find_variant m n) with
      | Some fs, _ -> List.for_all (fun (_, t) -> copyable m t) fs
      | None, Some cs ->
          List.for_all (fun (_, ts) -> List.for_all (copyable m) ts) cs
      | None, None -> true)
  | _ -> true

(* Whether the value of [v] moves where it is passed or matched: a record, a
   list or a variant that is not [Copy]. OCaml's values do not move, so the
   printer clones it. *)
let moves m (v : Ir.var) =
  match v.ty with
  | Named _ | List _ | Option (Named _ | List _) -> not (copyable m v.ty)
  | _ -> false

(* Whether [n] is a view of a record, which a check answers. *)
let is_view m n = base n = "t" && Option.is_some (find_record m n)

let rec returns : Ir.t -> bool = function
  | Return _ | Fail _ -> true
  | Lambda _ -> false
  | e -> List.exists returns (children e)

(* The signature a public function shows, as Wire_rust documents it, where
   it is not the tree's: positions and sizes are [usize]s, a record is
   borrowed, and an optional view is the [Check] of its record, which
   answers the record's [View]. [`Ret] is the type the function shows and
   how its body's value becomes one. *)
let shown m (f : Ir.fn) =
  match f.ret with
  | Option (Named n) when is_view m n ->
      Some (Fmt.str "%s<'a>" (check_name n), Fmt.str "%s(%s)" (check_name n))
  | Result (Rep Int, Err) when not (List.mem Ir.Method f.attrs) ->
      Some ("Result<usize, Error>", Fmt.str "%s.map(|n| n as usize)")
  | _ -> None

let plain cx = { cx with want = None }

let has_fixed t =
  let rec go (t : Ir.ty) =
    match t with
    | Fixed _ -> true
    | Array t | Ref t | Option t | List t -> go t
    | Tuple l -> List.exists go l
    | Result (a, c) -> go a || go c
    | _ -> false
  in
  go t

(* The [n] bytes [s] starts with, a copy or borrowed as [k] says. *)
let array n (k : Ir.ty) s =
  match k with
  | String -> Fmt.str "arr::<%d>(&(%s)[..])" n s
  | _ -> Fmt.str "fix::<%d>(&(%s)[..])" n s

(* The type of [e] where the module states it. *)
let rec ty_of cx (e : Ir.t) : Ir.ty option =
  match e with
  | Var v -> Some v.ty
  | Call (f, _) ->
      Option.map (fun (c : Ir.fn) -> c.ret) (Hashtbl.find_opt cx.m.fns f)
  | Get (a, f) -> (
      match ty_of cx a with
      | Some (Named n) -> Option.bind (find_record cx.m n) (List.assoc_opt f)
      | _ -> None)
  | _ -> None

let rec expr cx (e : Ir.t) =
  match e with
  | _ when is_block e -> block cx e
  | If _ | Switch _ | Match _ | Each _ -> control cx e
  | _ when Option.is_some cx.want -> expr { cx with want = None } e
  | Var v -> var cx v
  | Int (r, n) -> int_lit r n
  | Bool b -> string_of_bool b
  | Op (r, o, a, b) -> op r o (expr cx a) (expr cx b) ~count:(const b)
  | Checked (r, o, a, b, d) -> checked cx r o a b d
  | Cmp (r, s, c, a, b) -> cmp r s c (expr cx a) (expr cx b)
  | Not a -> Fmt.str "(!%s)" (atom (expr cx a))
  | And (a, b) -> Fmt.str "(%s && %s)" (expr cx a) (expr cx b)
  | Or
      ( Cmp (((Int | I64) as r), Signed, Lt, Var x, Int (_, lo)),
        Cmp (r', Signed, Gt, Var x', Int (_, hi)) )
    when r = r' && x.id = x'.id && Int64.compare lo hi <= 0 ->
      (* A value outside [lo, hi] as one unsigned comparison: LLVM keeps the
         two tests of [x < lo || x > hi] on a byte as a range of the byte,
         which costs a mask more. *)
      Fmt.str "((%s.wrapping_sub(%s) as u64) > %Luu64)" (var cx x)
        (int_lit r lo) (Int64.sub hi lo)
  | Or (a, b) -> Fmt.str "(%s || %s)" (expr cx a) (expr cx b)
  | Conv { from; into; sign; e } -> conv ~from ~into sign (expr cx e)
  | Wrap (c, Load { win; at; width; endian; sign; into = _ })
    when carrier_ty c = loaded width sign ->
      (* A field read in its own type, not widened into the walk's and
         narrowed back: LLVM then loses that an IPv4 frame's [ether_type],
         tested against 0x0800 on the raw bytes, is 0x0800. *)
      raw_load cx ~win ~at ~width ~endian ~sign
  | Wrap (c, a) -> wrap c (expr cx a)
  | Unwrap (c, a) -> unwrap c (expr cx a)
  | Length v -> Fmt.str "(%s.len() as i64)" (atom (var cx v))
  | Index (v, i) -> index cx v i
  | Load { win; at; width; endian; sign; into } ->
      load cx ~win ~at ~width ~endian ~sign ~into
  | Store { win; at; width; endian; value } ->
      store cx ~win ~at ~width ~endian (expr cx value)
  | Set (({ ty = Ref _; _ } as v), a) ->
      Fmt.str "*%s = %s" (name cx v) (expr cx a)
  | Set (v, a) when Hashtbl.mem cx.m.cells v.id ->
      Fmt.str "%s.set(%s)" (name cx v) (expr cx a)
  | Set (v, a) -> Fmt.str "%s = %s" (var cx v) (expr cx a)
  | Seq [] | Tuple [] -> "()"
  | Seq [ a ] | Tuple [ a ] -> expr cx a
  | Tuple l -> Fmt.str "(%s)" (String.concat ", " (List.map (expr cx) l))
  | _ -> control cx e

and control cx (e : Ir.t) =
  match e with
  | If (c, a, b) ->
      Fmt.str "if %s %s else %s" (expr (plain cx) c) (block cx a) (block cx b)
  | Switch (t, cases, d) ->
      arms cx
        (expr (plain cx) t)
        (List.map (fun (k, e) -> (string_of_int k, e)) cases @ [ ("_", d) ])
  | Match (t, cases) -> match_ cx t cases
  | While (c, body) ->
      Fmt.str "while %s %s" (expr cx c) (converted cx [] body ~k:Discard)
  | Each { vars; over; body; collect } ->
      each cx { vars; over; e_body = body; collect }
  | Jump (j, args) -> (
      match Hashtbl.find_opt cx.joins j with
      | Some n -> Fmt.str "%s(%s)" n (args_of cx args)
      | None -> refuse "the jump to %s, which no join binds" j)
  | Lambda (params, body) -> lambda cx params body
  | Call (f, args) -> call cx f args
  | Rt (f, args) -> rt cx f args
  | Extern p -> refuse "the extern map %s: Rust cannot call OCaml" p
  | Apply (f, args) ->
      let params =
        match f with
        | Var { ty = Fun (ps, _) | Option (Fun (ps, _)); _ } -> List.map snd ps
        | _ -> []
      in
      let arg i (_, a) =
        match List.nth_opt params i with
        | Some t -> coerce cx t a
        | None -> expr cx a
      in
      Fmt.str "%s(%s)"
        (atom (expr cx f))
        (String.concat ", " (List.mapi arg args))
  | Make (n, args) -> construct cx n args
  | Get (a, f) -> Fmt.str "%s.%s" (atom (expr cx a)) (ident f)
  | Err { at; field; error } -> err cx at field error
  | Fail a -> leave cx a
  | Return a when cx.in_join -> refuse "Return inside a join: %s" (expr cx a)
  | Return a -> Fmt.str "return %s" (coerce cx cx.ret a)
  | Invalid_arg s -> Fmt.str "panic!(\"{}\", %s)" (rust_string s)
  | Str s -> rust_string s
  | Lane _ -> refuse "a lane operation: Rust has no SIMD lanes"
  | _ -> block cx e

and args_of cx l = String.concat ", " (List.map (expr cx) l)

(* A block: [{ e }] on one line where [e] is one, its statements below
   otherwise. *)
and block cx e =
  let b = Buffer.create 256 in
  stmts (deeper cx) b e ~k:Value;
  let s = Buffer.contents b in
  let inner = String.trim s in
  if inner = "" then "{}"
  else if not (String.contains inner '\n') then Fmt.str "{ %s }" inner
  else Fmt.str "{\n%s%s}" s (indent cx.ind)

(* The statements of [e], its value [k] of the last. *)
and stmts cx b ~k (e : Ir.t) =
  let cx = if k = Discard then plain cx else cx in
  match e with
  | Let (v, a, body) ->
      let x = coerce cx v.ty a in
      alias cx v a;
      line cx b "let %s%s = %s;" (name cx v) (annot cx v) x;
      stmts cx b ~k body
  | Mut (v, a, body) when Hashtbl.mem cx.m.cells v.id ->
      let x = coerce cx v.ty a in
      line cx b "let %s = %s::new(%s);" (name cx v) cx.m.cell x;
      stmts cx b ~k body
  | Mut (v, a, body) ->
      let x = coerce cx v.ty a in
      line cx b "let mut %s%s = %s;" (name cx v) (annot cx v) x;
      stmts cx b ~k body
  | Let_tuple (vs, a, body) ->
      let x = expr (plain cx) a in
      line cx b "let %s = %s;" (tuple_pat cx vs) x;
      stmts cx b ~k body
  | Seq [] -> ()
  | Seq l ->
      let rec go = function
        | [] -> ()
        | [ x ] -> stmts cx b ~k x
        | x :: rest ->
            stmts cx b ~k:Discard x;
            go rest
      in
      go l
  | Guard { win; of_; at; len; rest; ok; fail; fails = _ } ->
      guard cx b ~k { win; of_; at; len; rest; ok; fail }
  | Within { win; of_; at; known; in_ } ->
      within cx b ~k { w = win; w_of = of_; w_at = at; known; in_ }
  | Join { name; params; body; in_ } ->
      join cx b ~k { j = name; params; j_body = body; j_in = in_ }
  | Catch { body; err; eof; handler } ->
      catch cx b ~k { c_body = body; err; eof; handler }
  | e ->
      let x =
        match cx.want with Some t -> coerce cx t e | None -> expr cx e
      in
      line cx b "%s" (finish k ~statement:(is_effect e) x)

(* [e] as a value of [t]: where [t] holds bytes of a constant size, the
   arrays the module's functions answer and its records hold, made of the
   slices that lowering reads them as. A branch of [e] takes the type
   itself. *)
and coerce cx (t : Ir.ty) (e : Ir.t) =
  let x () = expr (plain cx) e in
  if (not (has_fixed t)) || ty_of cx e = Some t then x ()
  else
    match (t, e) with
    | _, (If _ | Switch _ | Match _ | Each _) ->
        expr { cx with want = Some t } e
    | _, _ when is_block e -> expr { cx with want = Some t } e
    | Fixed (n, String), Make ("[]", []) -> Fmt.str "[0u8; %d]" n
    | Fixed (n, _), Make ("[]", []) -> Fmt.str "&[0u8; %d]" n
    | Fixed (n, k), _ -> array n k (x ())
    | Option t', Make ("Some", [ a ]) -> Fmt.str "Some(%s)" (coerce cx t' a)
    | Option _, Make ("None", []) -> "None"
    | Option (Fixed (n, k)), _ ->
        Fmt.str "(%s).map(|a| %s)" (x ()) (array n k "a")
    | Result (a, _), Make ("Ok", [ v ]) -> Fmt.str "Ok(%s)" (coerce cx a v)
    | Result (_, c), Make ("Err", [ v ]) -> Fmt.str "Err(%s)" (coerce cx c v)
    | Tuple ts, Tuple es when List.length ts = List.length es ->
        Fmt.str "(%s)" (String.concat ", " (List.map2 (coerce cx) ts es))
    | _ -> x ()

(* The arms of a [match] on [scrut]. *)
and arms cx scrut cases =
  let inner = deeper cx in
  let arm (p, e) =
    Fmt.str "%s%s => %s,\n" (indent inner.ind) p (block inner e)
  in
  Fmt.str "match %s {\n%s%s}" scrut
    (String.concat "" (List.map arm cases))
    (indent cx.ind)

(* A [match] on a constructor. A function the caller may pass is matched
   through [as_mut], as [fold]'s [invalid] is, so a loop can call it again;
   the positions of [Records] are [usize]s, made the walk's ints. *)
and match_ cx t cases =
  let scrut =
    match t with
    | Var ({ ty = Option (Fun _); _ } as v) -> Fmt.str "%s.as_mut()" (var cx v)
    | Var v when moves cx.m v -> Fmt.str "%s.clone()" (var cx v)
    | _ -> expr (plain cx) t
  in
  let enum =
    match t with Var { ty = Named n; _ } -> Some (n, type_name n) | _ -> None
  in
  let case (c, vs, body) =
    let ctor =
      match (c, enum, constructor cx.m c) with
      | _, _, Some c -> c
      | ("Some" | "None" | "Ok" | "Err"), _, _ | _, None, _ -> c
      | _, Some (n, e), _ -> Fmt.str "%s::%s" e (case cx.m n c)
    in
    let usize = Option.map snd enum = Some "Records" in
    let bind (v : Ir.var) =
      match v.ty with
      | Rep Int when usize ->
          let u = fresh cx (v.name ^ "_u") in
          (u, Some (v, u))
      | _ -> (name cx v, None)
    in
    let bound = List.map bind vs in
    let conv = List.filter_map snd bound in
    let pat =
      match bound with
      | [] -> ctor
      | l -> Fmt.str "%s(%s)" ctor (String.concat ", " (List.map fst l))
    in
    (pat, conv, body)
  in
  let cases = List.map case cases in
  let inner = deeper cx in
  let arm (p, conv, e) =
    Fmt.str "%s%s => %s,\n" (indent inner.ind) p
      (if conv = [] then block inner e else converted inner conv e ~k:Value)
  in
  Fmt.str "match %s {\n%s%s}" scrut
    (String.concat "" (List.map arm cases))
    (indent cx.ind)

(* A block that first makes each [usize] it binds the walk's int. *)
and converted cx conv e ~k =
  let b = Buffer.create 256 in
  let inner = deeper cx in
  List.iter
    (fun ((v : Ir.var), u) ->
      line inner b "let %s: i64 = %s as i64;" (name inner v) u)
    conv;
  stmts inner b ~k e;
  Fmt.str "{\n%s%s}" (Buffer.contents b) (indent cx.ind)

(* As Fold: slots are [chunks_exact] of the stride, frames the [zip] of
   their offsets and lengths, the elements of a list a copy of each;
   [collect] pushes each value on a [Vec]. *)
and each cx { vars; over; e_body = body; collect } =
  let cx =
    match (collect, cx.want) with
    | true, Some (List t) -> { cx with want = Some t }
    | _ -> plain cx
  in
  let size (n : Ir.t) =
    match n with
    | Int (_, n) -> Int64.to_string n
    | n -> Fmt.str "(%s as usize)" (expr cx n)
  in
  let window (v : Ir.var) = Hashtbl.replace cx.wins v.id Slice in
  let head, conv =
    match (over, vars) with
    | Chunks (w, n), [ f ] ->
        window f;
        ( Fmt.str "for %s in %s.chunks_exact%s(%s)" (name cx f)
            (atom (var cx w))
            (mut_ cx f) (size n),
          [] )
    | Chunks (w, n), [ i; f ] ->
        window f;
        let u = fresh cx (i.name ^ "_u") in
        ( Fmt.str "for (%s, %s) in %s.chunks_exact%s(%s).enumerate()" u
            (name cx f)
            (atom (var cx w))
            (mut_ cx f) (size n),
          [ (i, u) ] )
    | Pairs (offs, lens), [ o; l ] ->
        let ou = fresh cx (o.name ^ "_u") and lu = fresh cx (l.name ^ "_u") in
        ( Fmt.str "for (&%s, &%s) in %s.iter().zip(%s.iter())" ou lu
            (var cx offs) (var cx lens),
          [ (o, ou); (l, lu) ] )
    | Items l, [ x ] ->
        ( Fmt.str "for %s in %s.iter().cloned()" (name cx x) (atom (var cx l)),
          [] )
    | Items l, [ i; x ] ->
        let u = fresh cx (i.name ^ "_u") in
        ( Fmt.str "for (%s, %s) in %s.iter().cloned().enumerate()" u (name cx x)
            (atom (var cx l)),
          [ (i, u) ] )
    | Items _, _ ->
        refuse "Each over a list binds its element, or an index and it"
    | Chunks _, _ -> refuse "Each over chunks binds a frame, or an index and it"
    | Pairs _, _ -> refuse "Each over pairs binds an offset and a length"
  in
  if collect then begin
    let out = fresh cx "out" in
    let inner = deeper cx in
    Fmt.str "{\n%slet mut %s = Vec::new();\n%s%s %s\n%s%s\n%s}"
      (indent inner.ind) out (indent inner.ind) head
      (converted inner conv body ~k:(Push out))
      (indent inner.ind) out (indent cx.ind)
  end
  else Fmt.str "%s %s" head (converted cx conv body ~k:Discard)

and index cx v i =
  let x = Fmt.str "%s[%s as usize]" (var cx v) (atom (expr cx i)) in
  match v.ty with Array (Rep Int) -> Fmt.str "(%s as i64)" x | _ -> x

(* As Walk.expr's division: [checked_*], whose [None] is the last term, [?]
   where that leaves with [None]. *)
and checked cx rep (o : Ir.op) a b d =
  match o with
  | And | Or | Xor | Min | Max -> op rep o (expr cx a) (expr cx b) ~count:None
  | Shl | Shr | Sar ->
      refuse "Checked %s: Rust's checked shifts test the count, not the value"
        (op_sym o)
  | Add | Sub | Mul | Div | Rem -> (
      let name =
        match o with
        | Add -> "add"
        | Sub -> "sub"
        | Mul -> "mul"
        | Div -> "div"
        | _ -> "rem"
      in
      let call =
        Fmt.str "%s.checked_%s(%s)" (atom (expr cx a)) name (expr cx b)
      in
      match d with
      | Return (Make ("None", [])) -> call ^ "?"
      | Fail _ when cx.exit = None_ -> call ^ "?"
      | Var _ | Int _ | Bool _ -> Fmt.str "%s.unwrap_or(%s)" call (expr cx d)
      | d ->
          let x = fresh cx "x" in
          Fmt.str "match %s { Some(%s) => %s, None => %s }" call x x
            (block cx d))

and lambda cx params body =
  let cx = { cx with exit = Closure "a closure"; in_join = false } in
  let p (_, (v : Ir.var)) =
    Fmt.str "%s: %s" (name cx v) (ty cx.m ~lt:"'_" ~top:false v.ty)
  in
  Fmt.str "&mut |%s| %s"
    (String.concat ", " (List.map p params))
    (block cx body)

(* A call of a function of the module: a method on its receiver, a mutable
   local by [&mut] where the callee takes a [Ref]. *)
and call cx f args =
  (* The function [f] names: a method of its receiver's module, else the
     module printed's own, else the one of that path from the top. *)
  let callee =
    let find k = Hashtbl.find_opt cx.m.fns k in
    let scope n =
      let own = cx.m.scope ^ n in
      let n =
        if Hashtbl.mem cx.m.records own || not (String.contains n '.') then own
        else n
      in
      match String.rindex_opt n '.' with
      | Some i -> String.sub n 0 (i + 1)
      | None -> ""
    in
    let meth =
      match args with
      | (_, Ir.Var { ty = Named n; _ }) :: _ -> (
          match find (scope n ^ f) with
          | Some c when List.mem Ir.Method c.attrs -> Some c
          | _ -> None)
      | _ -> None
    in
    match meth with
    | Some _ -> meth
    | None -> (
        match find (cx.m.scope ^ f) with Some c -> Some c | None -> find f)
  in
  let param i =
    Option.bind callee (fun (c : Ir.fn) -> List.nth_opt c.params i)
  in
  let arg i (_, a) =
    match param i with
    | Some (_, { ty = Ref _; _ }) -> "&mut " ^ expr cx a
    | Some (_, p) when has_fixed p.ty -> coerce cx p.ty a
    | _ -> (
        match a with
        | Var v when moves cx.m v -> expr cx a ^ ".clone()"
        | _ -> expr cx a)
  in
  let args = List.mapi arg args in
  (* A public function takes and answers what {!shown} says: the tree's
     values go in and come back. *)
  let args, back =
    match callee with
    | Some c when Option.is_some c.doc ->
        let meth = List.mem Ir.Method c.attrs in
        let shown_arg i a =
          match List.nth_opt c.params i with
          | _ when meth -> a
          | Some (_, { ty = Rep Int; _ }) -> Fmt.str "((%s) as usize)" a
          | Some (_, { ty = Named r; _ }) when base r = "record" -> "&" ^ atom a
          | _ -> a
        in
        let back =
          match shown cx.m c with
          | Some (t, _) when String.length t > 5 && String.sub t 0 6 = "Result"
            ->
              Fmt.str "%s.map(|n| n as i64)"
          | Some _ -> Fmt.str "%s.0"
          | None -> Fun.id
        in
        (List.mapi shown_arg args, back)
    | _ -> (args, Fun.id)
  in
  let p = fn_name f in
  back
  @@
  match (callee, args) with
  | Some { body = Int _; params = []; _ }, [] when base f = "min_size" ->
      Fmt.str "(%sMIN_SIZE as i64)"
        (String.sub p 0 (String.length p - String.length "min_size"))
  | Some c, recv :: rest when List.mem Ir.Method c.attrs ->
      Fmt.str "%s.%s(%s)" (atom recv) (member c.name) (String.concat ", " rest)
  | _ -> Fmt.str "%s(%s)" (fn_name f) (String.concat ", " args)

and rt cx f args =
  match (base f, args) with
  | "put", [ (_, Var w); (_, at); (_, v) ] -> (
      (* [put] into a window that is a buffer and an offset. *)
      match Hashtbl.find_opt cx.wins w.id with
      | Some (Pair { buf; at = a }) ->
          Fmt.str "put(%s, %s + %s, %s)" buf a (expr cx at) (bytes cx v)
      | _ -> Fmt.str "put(%s, %s, %s)" (var cx w) (expr cx at) (bytes cx v))
  | "zeros", [ (_, (Var { ty = Window; _ } as w)); (_, n) ]
    when f = "Unchecked.zeros" ->
      (* Whether the [n] first bytes of a window are zero. *)
      Fmt.str "%s.get(..pos(%s)).map_or(false, |s| s.iter().all(|&b| b == 0))"
        (expr cx w) (expr cx n)
  | "nul_end", [ (_, (Var { ty = Window; _ } as w)); (_, n) ] ->
      (* How many of the [n] first bytes of a window the first zero byte
         ends, or -1. *)
      Fmt.str
        "%s.get(..pos(%s)).and_then(|s| s.iter().position(|&b| b == \
         0)).map_or(-1, |i| i as i64 + 1)"
        (expr cx w) (expr cx n)
  | _ -> rt_helper cx f args

(* Bytes as a slice: an array of a record is one [put] writes. *)
and bytes cx v =
  match ty_of cx v with
  | Some (Fixed (_, String)) -> Fmt.str "&%s[..]" (atom (expr cx v))
  | _ -> expr cx v

and rt_helper cx f args =
  if List.mem (base f) helpers then
    Fmt.str "%s(%s)" (base f) (args_of cx (List.map snd args))
  else refuse "the runtime function %s, which the Rust prelude has not" f

and construct cx n args =
  match (n, args) with
  | ("Some" | "Ok" | "Err"), [ a ] -> Fmt.str "%s(%s)" n (expr cx a)
  | "None", [] -> "None"
  | "[]", [] -> "Default::default()"
  | _ when Option.is_some (constructor cx.m n) -> (
      let c = Option.get (constructor cx.m n) in
      let tys =
        match String.rindex_opt n '.' with
        | None -> []
        | Some i -> (
            let v = String.sub n 0 i
            and ctor = String.sub n (i + 1) (String.length n - i - 1) in
            match Option.bind (find_variant cx.m v) (List.assoc_opt ctor) with
            | Some tys when List.length tys = List.length args -> tys
            | _ -> [])
      in
      let arg i a =
        match List.nth_opt tys i with
        | Some t -> coerce cx t a
        | None -> expr cx a
      in
      match args with
      | [] -> c
      | args -> Fmt.str "%s(%s)" c (String.concat ", " (List.mapi arg args)))
  | _ -> (
      (* A view that holds its head is made of its buffer and offset, and
         the head is that of the buffer at the offset. *)
      let field (f, t) a = Fmt.str "%s: %s" (ident f) (coerce cx t a) in
      let literal l =
        Fmt.str "%s { %s }" (type_name n) (String.concat ", " l)
      in
      match (find_record cx.m n, args) with
      | Some fields, _ when List.length fields = List.length args ->
          literal (List.map2 field fields args)
      | Some (b :: o :: ("head", _) :: fields), buf :: off :: rest
        when List.length fields = List.length rest ->
          literal
            (field b buf :: field o off
            :: Fmt.str "head: head(%s, %s)" (expr cx buf) (expr cx off)
            :: List.map2 field fields rest)
      | Some fields, _ ->
          refuse "Make %s of %d values: the record has %d fields" n
            (List.length args) (List.length fields)
      | None, [] -> type_name n
      | None, _ -> Fmt.str "%s(%s)" (type_name n) (args_of cx args))

(* As Errors: the module's [fail] at the field's path, why as [Kind]. *)
and err cx at field (error : Ir.error) =
  let kind =
    match error with
    | Eof { expected; got } ->
        Fmt.str "Kind::UnexpectedEof { expected: pos(%s), got: pos(%s) }"
          (expr cx expected) (expr cx got)
    | Enum (v, valid) ->
        Fmt.str "Kind::InvalidEnum { value: %s, valid: &[%s] }" (expr cx v)
          (i64s valid)
    | Tag v -> Fmt.str "Kind::InvalidTag(%s)" (expr cx v)
    | Range v -> Fmt.str "Kind::ValueOutOfRange { value: %s }" (expr cx v)
    | Constraint (p, v) ->
        Fmt.str "Kind::ConstraintFailed { which: Predicate::%s, value: %s }"
          (predicate p)
          (match v with
          | None -> "None"
          | Some v -> Fmt.str "Some(%s)" (expr cx v))
    | Static k -> static_kind k
  in
  Fmt.str "fail(%s, %s, %s)" (expr cx at) (path_of field) kind

(* Leaving with the error [a]: out of the [Catch] block, or the function
   with [Err], or with [None], which a check answers. *)
and leave cx a =
  match cx.exit with
  | Label l -> Fmt.str "break %s Err(%s)" l (expr cx a)
  | Err_ -> Fmt.str "return Err(%s)" (expr cx a)
  | None_ -> "return None"
  | Closure what -> refuse "Fail inside %s" what

(* As Walk.scan_prefix: a window of constant size is [split_first_chunk] of
   the slice, its loads an array's at constant offsets. A window at an
   offset is the slice's tail there first. *)
and guard cx b ~k (g : guard) =
  Hashtbl.replace cx.wins g.win.id Slice;
  Option.iter (fun (r : Ir.var) -> Hashtbl.replace cx.wins r.id Slice) g.rest;
  let m =
    if writes cx g.win || Option.fold ~none:false ~some:(writes cx) g.rest then
      "_mut"
    else ""
  in
  let of_ = atom (expr cx g.of_) in
  let w = name cx g.win in
  let r = Option.fold ~none:"_" ~some:(name cx) g.rest in
  let at0 = const g.at = Some 0L in
  let tail () =
    let k = fresh cx "k" in
    Fmt.str
      "(match usize::try_from(%s) { Ok(%s) => %s.get%s(%s..), Err(_) => None })"
      (expr cx g.at) k of_ m k
  in
  match (const g.len, at0, g.rest) with
  | Some n, true, None ->
      split cx b ~k g
        (Fmt.str "%s.first_chunk%s::<%Ld>()" of_ m n)
        ("Some(" ^ w ^ ")")
  | Some n, true, Some _ ->
      split cx b ~k g
        (Fmt.str "%s.split_first_chunk%s::<%Ld>()" of_ m n)
        (Fmt.str "Some((%s, %s))" w r)
  | Some n, false, None when m = "" ->
      split cx b ~k g
        (Fmt.str "get::<%Ld>(%s, %s)" n of_ (expr cx g.at))
        ("Some(" ^ w ^ ")")
  | Some n, false, None ->
      let s = fresh cx "s" in
      split cx b ~k g
        (Fmt.str "%s.and_then(|%s| %s.first_chunk%s::<%Ld>())" (tail ()) s s m n)
        ("Some(" ^ w ^ ")")
  | Some n, false, Some _ ->
      let s = fresh cx "s" in
      split cx b ~k g
        (Fmt.str "%s.and_then(|%s| %s.split_first_chunk%s::<%Ld>())" (tail ()) s
           s m n)
        (Fmt.str "Some((%s, %s))" w r)
  | None, true, _ -> sized cx b ~k g ~of_ ~cut:(w, r, m)
  | None, false, _ ->
      let n = fresh cx "n" and s = fresh cx "s" and u = fresh cx "u" in
      line cx b "let %s: i64 = %s;" n (expr cx g.len);
      split cx b ~k g
        (Fmt.str
           "%s.and_then(|%s| match usize::try_from(%s) { Ok(%s) => \
            %s.split_at%s_checked(%s), Err(_) => None })"
           (tail ()) s n u s m u)
        (Fmt.str "Some((%s, %s))" w r)

(* As Walk.scan_size: a size computed is compared as [u64] with the
   slice's length, which also rejects a negative one, then [split_at]. *)
and sized cx b ~k (g : guard) ~of_ ~cut:(w, r, m) =
  let n = fresh cx "n" in
  line cx b "let %s: i64 = %s;" n (expr cx g.len);
  let test = Fmt.str "(%s as u64) > (%s.len() as u64)" n of_ in
  let cut = Fmt.str "let (%s, %s) = %s.split_at%s(%s as usize);" w r of_ m n in
  if diverges g.fail then begin
    line cx b "if %s %s" test (block cx g.fail);
    line cx b "%s" cut;
    stmts cx b ~k g.ok
  end
  else begin
    let ok = Buffer.create 256 in
    let inner = deeper cx in
    line inner ok "%s" cut;
    stmts inner ok ~k:Value g.ok;
    line cx b "%s"
      (finish k ~statement:true
         (Fmt.str "if %s %s else {\n%s%s}" test (block cx g.fail)
            (Buffer.contents ok) (indent cx.ind)))
  end

(* [ok] where [scrut] matches [pat], [fail] otherwise: a [let]-[else] where
   [fail] leaves, a [match] where it has a value. *)
and split cx b ~k (g : guard) scrut pat =
  if diverges g.fail then begin
    line cx b "let %s = %s else %s;" pat scrut (block cx g.fail);
    stmts cx b ~k g.ok
  end
  else
    line cx b "%s"
      (finish k ~statement:true (arms cx scrut [ (pat, g.ok); ("_", g.fail) ]))

(* The head of the view [v] where [w] is the [known] bytes at its offset
   and the view holds them apart: their bounds are tested where the view is
   made, which its check dominates, and not again at each read. *)
and view_head cx (w : within) =
  match (w.w_of, w.w_at) with
  | Get ((Var v as e), "buf"), Get (Var v', "off") when v.id = v'.id -> (
      match ty_of cx e with
      | Some (Named n) -> (
          match Option.bind (find_record cx.m n) (List.assoc_opt "head") with
          | Some (Fixed (h, _)) when h >= w.known ->
              Some (h, expr cx (Get (e, "head")))
          | _ -> None)
      | _ -> None)
  | _ -> None

(* As Rust_module's views: bytes a test outside proved are the view's head,
   or [rd]'s, which reads zeros past the end, so no path panics; a window
   written is [put]'s buffer and offset. *)
and within cx b ~k (w : within) =
  let wn = name cx w.w in
  if writes cx w.w then begin
    let buf =
      match w.w_of with
      | Var v -> var cx v
      | e ->
          let n = fresh cx (wn ^ "_buf") in
          line cx b "let %s = %s;" n (expr cx e);
          n
    in
    let at = fresh cx (wn ^ "_at") in
    line cx b "let %s: i64 = %s;" at (expr cx w.w_at);
    Hashtbl.replace cx.wins w.w.id (Pair { buf; at })
  end
  else if w.known = 0 then begin
    (* No byte proved: the rest of the window from [at], which the guards
       inside test, empty where [at] is not in it. *)
    line cx b
      "let %s: &[u8] = match usize::try_from(%s) { Ok(k) => \
       %s.get(k..).unwrap_or(&[]), Err(_) => &[] };"
      wn (expr cx w.w_at)
      (atom (expr cx w.w_of));
    Hashtbl.replace cx.wins w.w.id Slice
  end
  else begin
    (match view_head cx w with
    | Some (h, head) -> line cx b "let %s: &[u8; %d] = %s;" wn h head
    | None ->
        line cx b "let %s: [u8; %d] = rd::<%d>(%s, %s);" wn w.known w.known
          (expr cx w.w_of) (expr cx w.w_at));
    Hashtbl.replace cx.wins w.w.id Copy
  end;
  stmts cx b ~k w.in_

(* A join whose value is the function's, and whose jumps are all exits of
   the code after it, binds its parameters to that code: a block in which
   each jump is the tuple of its arguments and each other exit returns, as
   Wire_rust bound the outputs of a dispatch. LLVM merges the paths into the
   one copy of the join's body, where it keeps a closure the cases call
   apart. Any other join, and one with a join inside that is a closure an
   exit would return from, is that closure. A Rust closure cannot call
   itself, so a join whose body jumps to it, a loop, is refused: lowering
   writes that loop as a [While] for Rust. *)
and join cx b ~k (j : join) =
  let rec jumps = function
    | Ir.Jump (n, _) when n = j.j -> true
    | e -> List.exists jumps (children e)
  in
  if jumps j.j_body then
    refuse "the join %s jumps to itself: a Rust closure cannot call itself" j.j;
  let params : Ir.ty = Tuple (List.map (fun (v : Ir.var) -> v.ty) j.params) in
  let returns = function
    | Ir.Join x -> exists (function Ir.Return _ -> true | _ -> false) x.body
    | _ -> false
  in
  let tail =
    k = Value && (not cx.in_join) && Hashtbl.mem cx.tails j.j
    && match cx.exit with Closure _ -> false | _ -> true
  in
  let bound =
    if not tail then None
    else
      match
        results j.j j.j_in
          ~jump:(fun args -> Ir.Tuple args)
          ~exit:(fun e -> Ir.Return e)
      with
      | Some in_ when not (exists returns in_) -> Some in_
      | _ -> None
  in
  match bound with
  | Some in_ ->
      line cx b "let %s: %s = %s;" (tuple_pat cx j.params)
        (ty cx.m ~lt:"'_" ~top:false params)
        (block (plain cx) in_);
      stmts cx b ~k j.j_body
  | None -> closure cx b ~k j

and closure cx b ~k (j : join) =
  let n = fresh cx j.j in
  let inner = { cx with exit = Closure ("the join " ^ j.j); in_join = true } in
  let p (v : Ir.var) =
    Fmt.str "%s: %s" (name cx v) (ty cx.m ~lt:"'_" ~top:false v.ty)
  in
  line cx b "let mut %s = |%s| %s;" n
    (String.concat ", " (List.map p j.params))
    (block inner j.j_body);
  Hashtbl.replace cx.joins j.j n;
  stmts cx b ~k j.j_in

(* The body in a labelled block, which a failure inside it breaks with its
   error; the handler takes the error, only the end of input with [eof]. *)
and catch cx b ~k (c : catch) =
  let l = "'" ^ fresh cx "catch" in
  let r = fresh cx "r" in
  let body = expr { cx with exit = Label l } c.c_body in
  let breaks =
    let n = String.length l + 7 in
    let rec go i =
      i + n <= String.length body
      && (String.sub body i n = "break " ^ l ^ " " || go (i + 1))
    in
    go 0
  in
  line cx b "let %s = %s{ Ok::<_, Error>(%s) };" r
    (if breaks then l ^ ": " else "")
    body;
  let e = name cx c.err in
  let x = fresh cx "x" in
  let inner = deeper cx in
  let arm p v = Fmt.str "%s%s => %s,\n" (indent inner.ind) p v in
  let handler = block inner c.handler in
  let errs =
    if c.eof then
      arm
        (Fmt.str "Err(%s) if matches!(%s.kind, Kind::UnexpectedEof { .. })" e e)
        handler
      ^ arm (Fmt.str "Err(%s)" e) (leave cx (Var c.err))
    else arm (Fmt.str "Err(%s)" e) handler
  in
  line cx b "%s"
    (finish k ~statement:true
       (Fmt.str "match %s {\n%s%s%s}" r
          (arm (Fmt.str "Ok(%s)" x) x)
          errs (indent cx.ind)))

(* {1 Items} *)

let out b ind fmt =
  Fmt.kstr
    (fun s ->
      Buffer.add_string b (indent ind);
      Buffer.add_string b s;
      Buffer.add_char b '\n')
    fmt

let doc b ind ~prefix d =
  if d <> "" then
    List.iter
      (fun l ->
        if l = "" then out b ind "%s" prefix else out b ind "%s %s" prefix l)
      (String.split_on_char '\n' d)

let attr : Ir.attr -> string option = function
  | Inline -> Some "#[inline]"
  | Inline_always -> Some "#[inline(always)]"
  | Inline_never -> Some "#[inline(never)]"
  | Zero_alloc | Zero_alloc_assume_error | Local _ | Brand _ | Method -> None

let exit_of (f : Ir.fn) =
  match f.ret with
  | Option _ -> None_
  | Result _ -> Err_
  | _ ->
      Fmt.kstr
        (fun s -> Closure s)
        "%s, which answers neither an option nor a result" f.name

(* The type of the receiver of a method. *)
let receiver (f : Ir.fn) =
  match f.params with
  | (_, ({ ty = Named n; _ } : Ir.var)) :: _ -> n
  | _ ->
      refuse "the method %s takes no value of the module's types first" f.name

let is_method (f : Ir.fn) = List.mem Ir.Method f.attrs

(* [s] with each [sub] made [by]. *)
let replace sub by s =
  let n = String.length sub and b = Buffer.create (String.length s) in
  let rec go i =
    if i >= String.length s then ()
    else if i + n <= String.length s && String.sub s i n = sub then begin
      Buffer.add_string b by;
      go (i + n)
    end
    else begin
      Buffer.add_char b s.[i];
      go (i + 1)
    end
  in
  go 0;
  Buffer.contents b

let uniq l =
  List.fold_left (fun acc x -> if List.mem x acc then acc else x :: acc) [] l
  |> List.rev

(* A function: [pub] where the interface shows it, [pub(crate)] where it
   hides it, so the module's other functions still call it. In an [impl] of
   a type that borrows, the lifetime is the [impl]'s. A public function
   takes the values {!shown} says and makes them the tree's first. A closure
   the caller passes is a type parameter, as Rust's iterators take one. *)
(* The context of the body of [f], indented once more than [ind]. *)
let fn_cx m ind (f : Ir.fn) ~self =
  let cx =
    {
      m;
      names = Hashtbl.create 32;
      used = Hashtbl.create 32;
      wins = Hashtbl.create 16;
      joins = Hashtbl.create 4;
      self;
      exit = exit_of f;
      in_join = false;
      ind = ind + 1;
      want = (if has_fixed f.ret then Some f.ret else None);
      ret = f.ret;
      tails =
        (if Option.is_none (shown m f) then tail_joins f.body
         else Hashtbl.create 0);
    }
  in
  Hashtbl.replace cx.used "self" ();
  cx

(* The parameter [v] of [f] as Rust declares it: a public function takes an
   offset as [usize] and a record by reference, which [prologue] binds back;
   a closure is a generic, which [closures] names. *)
let fn_param cx (f : Ir.fn) ~public ~prologue ~closures (_, (v : Ir.var)) =
  let m = cx.m in
  let set =
    Hashtbl.mem m.sets v.id && match v.ty with Ref _ -> false | _ -> true
  in
  let mut_ = if set then "mut " else "" in
  if cx.self = Some v.id then if set then "&mut self" else "&self"
  else
    let n = name cx v in
    match v.ty with
    | Rep Int when public && not (is_method f) ->
        prologue := Fmt.str "let %s%s: i64 = %s as i64;" mut_ n n :: !prologue;
        Fmt.str "%s: usize" n
    | Named r when public && base r = "record" ->
        let copy = if copyable m v.ty then "*" ^ n else n ^ ".clone()" in
        prologue := Fmt.str "let %s%s = %s;" mut_ n copy :: !prologue;
        Fmt.str "%s: &%s" n (ty m ~lt:"'_" ~top:false v.ty)
    | Named r when type_key r = "Records" -> Fmt.str "%s: Records<'_>" n
    | Fun _ as t ->
        let g =
          String.make 1 (Char.chr (Char.code 'F' + List.length !closures))
        in
        closures := (g, ty m ~lt:"'a" ~top:true t) :: !closures;
        Fmt.str "mut %s: %s" n g
    | t ->
        let t =
          match t with
          | (Window | Slice) when writes cx v -> "&'a mut [u8]"
          | t -> ty m ~lt:"'a" ~top:true t
        in
        Fmt.str "%s%s: %s" (if set || is_fun v.ty then "mut " else "") n t

let mentions_a s =
  let rec go i =
    i + 2 <= String.length s && (String.sub s i 2 = "'a" || go (i + 1))
  in
  go 0

(* Whether the signature takes ['a], and the signature with it elided where
   it borrows one parameter, as Rust writes it: a closure that takes what it
   borrows takes it for any lifetime, unless the function answers it too. *)
let elided ~impl_lt params ret closures =
  let lt = (not impl_lt) && List.exists mentions_a (ret :: params) in
  let elide =
    lt
    && List.length (List.filter mentions_a params) = 1
    && not (mentions_a ret && List.exists (fun (_, t) -> mentions_a t) closures)
  in
  if not elide then (lt, params, ret, closures)
  else
    let drop s = replace "'a" "'_" (replace "&'a " "&" s) in
    ( false,
      List.map drop params,
      drop ret,
      List.map (fun (g, t) -> (g, drop t)) closures )

(* The head of a function: on one line, or with each closure's bound in a
   [where] clause, as rustfmt lays it out. *)
let fn_head b ind head params ret = function
  | [] -> out b ind "%s(%s)%s {" head (String.concat ", " params) ret
  | l ->
      out b ind "%s(" head;
      List.iter (out b (ind + 1) "%s,") params;
      out b ind ")%s" ret;
      out b ind "where";
      List.iter
        (fun (g, t) ->
          (* [impl FnMut(..)] as a bound. *)
          out b (ind + 1) "%s: %s," g (String.sub t 5 (String.length t - 5)))
        l;
      out b ind "{"

let fn_ m b ind ~impl_lt (f : Ir.fn) =
  let self = if is_method f then Some (snd (List.hd f.params)).id else None in
  let public = Option.is_some f.doc in
  let cx = fn_cx m ind f ~self in
  let prologue = ref [] and closures = ref [] in
  let params = List.map (fn_param cx f ~public ~prologue ~closures) f.params in
  let shown = if public then shown m f else None in
  let ret =
    match (shown, f.ret) with
    | Some (t, _), _ -> " -> " ^ t
    | None, Unit -> ""
    | None, r -> " -> " ^ ty m ~lt:"'a" ~top:false r
  in
  let others =
    List.filter_map
      (fun (_, (v : Ir.var)) -> if self = Some v.id then None else Some v.ty)
      f.params
  in
  let lt, params, ret, closures =
    elided ~impl_lt params ret (List.rev !closures)
  in
  let generics =
    (if lt then [ "'a" ] else [])
    @ uniq (List.concat_map polys (f.ret :: others))
    @ List.map fst closures
  in
  Option.iter (doc b ind ~prefix:"///") f.doc;
  List.iter (fun a -> Option.iter (out b ind "%s") (attr a)) f.attrs;
  let head =
    Fmt.str "%sfn %s%s"
      (if public then "pub " else "pub(crate) ")
      (if is_method f then member f.name else fn_ident f.name)
      (match generics with [] -> "" | g -> "<" ^ String.concat ", " g ^ ">")
  in
  fn_head b ind head params ret closures;
  List.iter (line cx b "%s") (List.rev !prologue);
  (match shown with
  | None -> stmts cx b ~k:Value f.body
  | Some (_, wrap) ->
      let body =
        if returns f.body then
          Fmt.str "(|| -> %s %s)()"
            (ty m ~lt:"'a" ~top:false f.ret)
            (block cx f.body)
        else block cx f.body
      in
      line cx b "%s" (wrap body));
  out b ind "}"

let rec floats m (t : Ir.ty) =
  match t with
  | Carrier (F32 | F64) -> true
  | Option t | List t | Array t -> floats m t
  | Tuple l -> List.exists (floats m) l
  | Result (a, c) -> floats m a || floats m c
  | Named n -> (
      match (find_record m n, find_variant m n) with
      | Some fs, _ -> List.exists (fun (_, t) -> floats m t) fs
      | None, Some cs ->
          List.exists (fun (_, ts) -> List.exists (floats m) ts) cs
      | None, None -> false)
  | _ -> false

let lifetime m n = if borrowed m n then "<'a>" else ""

(* As Rust_module's records: [Copy] but where a field is a list, [Eq] and
   [Hash] but where one is a float. The fields of an [abstract] record are
   private to the crate, where the views of other modules make it. *)
let record m b ind ~name ~fields ~abstract ~doc:d =
  let t = Ir.Named name in
  doc b ind ~prefix:"///" d;
  if is_view m name then out b ind "#[derive(Clone, Copy, Debug)]"
  else
    out b ind "#[derive(Clone%s, Debug, PartialEq%s)]"
      (if copyable m t then ", Copy" else "")
      (if floats m t then "" else ", Eq, Hash");
  out b ind "pub struct %s%s {" (type_name name) (lifetime m name);
  List.iter
    (fun (f, t) ->
      out b (ind + 1) "%s%s: %s,"
        (if abstract then "pub(crate) " else "pub ")
        (ident f)
        (ty m ~lt:"'a" ~top:false t))
    fields;
  out b ind "}"

(* The [Check] of the view [name], which [check] and the accessor of a
   record a field holds answer, and the [offset] of a view, which the
   setters take. *)
let check m b ind ~name ~fields =
  let lt = lifetime m name and v = type_name name in
  List.iter
    (fun l -> if l = "" then Buffer.add_char b '\n' else out b ind "%s" l)
    (String.split_on_char '\n' (String.trim Prelude.check));
  if List.mem_assoc "off" fields then
    List.iter (out b ind "%s")
      [
        "";
        "/// The offset in its buffer of the record `v`, which the setters \
         take.";
        "#[inline(always)]";
        Fmt.str "pub fn offset(v: &%s%s) -> usize {" v
          (if lt = "" then "" else "<'_>");
        "    v.off as usize";
        "}";
      ]

(* A sum type, an [enum] with the traits [record] derives. *)
let variant m b ind ~name ~cases ~doc:d =
  let t = Ir.Named name in
  doc b ind ~prefix:"///" d;
  (* A view is compared by its accessors' values, not its buffer. *)
  if base name = "t" then out b ind "#[derive(Clone, Copy, Debug)]"
  else
    out b ind "#[derive(Clone%s, Debug, PartialEq%s)]"
      (if copyable m t then ", Copy" else "")
      (if floats m t then "" else ", Eq, Hash");
  out b ind "pub enum %s%s {" (type_name name) (lifetime m name);
  let names = case_names (List.map fst cases) in
  List.iter
    (fun (c, tys) ->
      let c = List.assoc c names in
      match tys with
      | [] -> out b (ind + 1) "%s," c
      | tys ->
          out b (ind + 1) "%s(%s)," c
            (String.concat ", " (List.map (ty m ~lt:"'a" ~top:false) tys)))
    cases;
  out b ind "}"

let rec items m b ind = function
  | [] -> ()
  | Ir.Fn f :: _ as l when is_method f ->
      let n = receiver f in
      let rec group acc = function
        | Ir.Fn g :: rest when is_method g && receiver g = n ->
            group (g :: acc) rest
        | rest -> (List.rev acc, rest)
      in
      let fs, rest = group [] l in
      let lt = lifetime m n in
      out b ind "impl%s %s%s {" lt (type_name n) lt;
      List.iteri
        (fun i g ->
          if i > 0 then Buffer.add_char b '\n';
          fn_ m b (ind + 1) ~impl_lt:(lt <> "") g)
        fs;
      out b ind "}";
      Buffer.add_char b '\n';
      items m b ind rest
  | i :: rest ->
      item m b ind i;
      Buffer.add_char b '\n';
      items m b ind rest

and item m b ind = function
  | Fn { name = "min_size"; params = []; body = Int (_, n); _ } ->
      List.iter
        (fun l -> if l = "" then () else out b ind "%s" l)
        (Prelude.min_size (Int64.to_int n))
  | Fn f -> fn_ m b ind ~impl_lt:false f
  | Rec fs ->
      List.iteri
        (fun i f ->
          if i > 0 then Buffer.add_char b '\n';
          fn_ m b ind ~impl_lt:false f)
        fs
  | Type { name; def; abstract = _; doc = d } ->
      doc b ind ~prefix:"///" d;
      out b ind "pub type %s%s = %s;" (type_name name) (lifetime m name)
        (ty m ~lt:"'a" ~top:false def)
  | Record { name; fields; pp = _; abstract; doc = d } ->
      record m b ind ~name ~fields ~abstract ~doc:d;
      if is_view m name then check m b ind ~name ~fields
  | Variant { name; cases; doc = d } -> variant m b ind ~name ~cases ~doc:d
  | Sub (n, l) ->
      out b ind "pub mod %s {" (ident n);
      out b (ind + 1) "use super::*;";
      Buffer.add_char b '\n';
      items { m with scope = m.scope ^ n ^ "." } b (ind + 1) l;
      out b ind "}"

(* {1 The module} *)

let rec mentions p (t : Ir.ty) =
  p t
  ||
  match t with
  | Array t | Ref t | Option t | List t -> mentions p t
  | Tuple l -> List.exists (mentions p) l
  | Result (a, c) -> mentions p a || mentions p c
  | Fun (args, r) ->
      List.exists (fun (_, t) -> mentions p t) args || mentions p r
  | _ -> false

(* What the header and the prelude need: whether a term [p] holds is in the
   module, whether a type [q] holds is, the longest path of an error. A path
   an error is named [within] a field holds one more name, and an error
   passes each [within] of the module at most once, on its way from the
   record it is found in, through the records that hold it, to the root. *)
let survey (modl : Ir.modl) =
  let fns = fns_of modl.items in
  let terms = ref [] and tys = ref [] in
  let depth = ref 1 and within = ref 0 in
  let see (e : Ir.t) =
    terms := e :: !terms;
    match e with
    | Var v -> tys := v.ty :: !tys
    | Err { field; _ } -> depth := max !depth (List.length field)
    | Rt (f, _) when base f = "within" -> incr within
    | _ -> ()
  in
  List.iter
    (fun (f : Ir.fn) ->
      tys := (f.ret :: List.map (fun (_, (v : Ir.var)) -> v.ty) f.params) @ !tys;
      iter see f.body)
    fns;
  List.iter
    (fun (_, fs) -> tys := List.map snd fs @ !tys)
    (records_of modl.items);
  List.iter (fun (_, t) -> tys := t :: !tys) (types_of modl.items);
  let term p = List.exists p !terms in
  let ty q = List.exists (mentions q) !tys in
  (term, ty, !depth + !within)

let rs (modl : Ir.modl) =
  let m = env modl in
  let term, ty, depth = survey modl in
  let vec =
    term (function Each { collect = true; _ } -> true | _ -> false)
    || ty (function List _ -> true | _ -> false)
  in
  let slots = term (function Mut _ | Join _ -> true | _ -> false) in
  let words =
    term (function Cmp (_, Unsigned, _, _, _) -> true | _ -> false)
  in
  let records =
    ty (function Named n -> type_key n = "Records" | _ -> false)
  in
  let b = Buffer.create 65536 in
  if modl.doc <> "" then begin
    doc b 0 ~prefix:"//!" modl.doc;
    out b 0 "//!"
  end;
  List.iter (out b 0 "%s") (Prelude.header ~codec:modl.name ~vec ~slots ~words);
  if Hashtbl.length m.cells > 0 && m.cell = "Cell" then
    out b 0 "use core::cell::Cell;";
  out b 0 "";
  out b 0 "/// The most field names on the path to a field.";
  out b 0 "const DEPTH: usize = %d;" depth;
  out b 0 "";
  Buffer.add_string b Prelude.error;
  Buffer.add_char b '\n';
  Buffer.add_string b Prelude.shifts;
  Buffer.add_char b '\n';
  if
    term (function
      | Rt (f, _) -> List.mem (base f) [ "is_eof"; "within"; "framed" ]
      | _ -> false)
  then Buffer.add_string b Prelude.held;
  if records then Buffer.add_string b Prelude.records;
  if ty (function Fixed _ -> true | _ -> false) then
    Buffer.add_string b Prelude.arrays;
  items m b 0 modl.items;
  Buffer.contents b
