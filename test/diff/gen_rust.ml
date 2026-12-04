(* Writes the Rust backend of the differential fuzzer into the directory given
   as the first argument: the modules [Wire_rust.v] generates for each codec
   it compares, one with a fold of every integer field, one of every other
   field and, for a structured case, one of none ({!Fold_paths}); and
   [lib.rs], which compiles them into one [no_std] static library whose C
   entry point, [wire_rs_call], runs one operation of one codec's modules.
   Writes [rust_index.ml] in the current directory: each codec's number,
   outputs and shape, and the codecs refused with the reason.

   The codecs are those of {!Diff_backend.codecs}: the sampled shapes of
   [Diff_ocaml.scan_codecs], the structured cases of
   [Diff_codecs.scan_cases], and schemas of test/ocaml whose arithmetic
   overflows the native int, whose decision tree shares a subtree, or whose
   [where] clause a record can break. *)

module P = Wire_ocaml.Plan
module V = Wire_gen.Records

let write file s =
  let oc = open_out_bin file in
  output_string oc s;
  close_out oc

let ident = Wire.Private.Names.rust_ident

(* The codec name of the field of [r] whose OCaml label is [label]. *)
let name_of (r : V.record) label =
  List.find_map
    (fun (Wire.Private.Types.Field f) ->
      match f.field_name with
      | Some n when Wire.Private.Names.ocaml_label n = label -> Some n
      | _ -> None)
    r.struct_.fields
  |> Option.get

(* The Rust accessor of [m], named after its field as {!Wire_rust} documents:
   [ident n] for the field [n], [ident (n ^ "_present")] for its presence. *)
let accessor (r : V.record) (m : V.member) =
  match m with
  | Scalar { field; _ } -> ident field.name
  | Bytes { label; _ } | Elements { label; _ } -> ident (name_of r label)
  | Sub { sub; _ } -> ident (name_of r (List.hd (Option.get sub.path)))
  | Present { presence; _ } ->
      let l = Filename.chop_suffix presence.name "_present" in
      ident (name_of r l ^ "_present")
  | Choice { switch; _ } -> ident (name_of r (List.hd (Option.get switch.path)))
  | Result { field; _ } -> ident field.name

(* The Rust variant of each case of a casetype or a union, as {!Wire_rust}
   names it: the constructor in CamelCase. *)
let variants (arms : (P.arm * V.body) list) =
  let camel c =
    let v =
      String.concat ""
        (List.map String.capitalize_ascii (String.split_on_char '_' c))
    in
    if v = "Self" then "Self_" else v
  in
  let rec go taken = function
    | [] -> []
    | ((a : P.arm), _) :: rest ->
        let rec unique v = if List.mem v taken then unique (v ^ "_") else v in
        let v = unique (camel a.ctor) in
        (a.presence.id, v) :: go (v :: taken) rest
  in
  go [] arms

type case = {
  group : string;  (** Its list in the index. *)
  label : string;
  id : int;
  srcs : (string * string) list;  (** Each module's name and source. *)
  outputs : string list;  (** The outputs the views read. *)
  full : string list;
  selected : string list;
  folds : (string * Fold_paths.leaf list) list;
      (** The module of each fold, [full], [selected], then [checks], and the
          fields it hands out. *)
  checks : bool;
  fixed : bool;
  settable : (string * string) list;
      (** Each root field a setter writes: its accessor and its setter. *)
  setters : string list;  (** The codec's names of the fields of [settable]. *)
  names : (string * string) list;
      (** Each scalar field of the root: its output and its name in the codec.
      *)
  view : string;  (** The glue that reads the views into [res]. *)
}

(* The outputs of a record's views, named as [Wire_ocaml.outputs] names them,
   each read through the accessors into [res] by its index in [full]: an
   absent record reads 0 for each of its outputs, and a mandatory one whose
   check fails a value no reference states. *)
let tail_names g = [ g ^ "_len"; g ^ "_sum" ]

(* An integer field's value, in its accessor's Rust type, as an [i64]. *)
let is_int (f : P.field) =
  match f.store with Int _ | Bits _ -> true | Bytes _ | Num _ -> false

(* The [i64] of the element [x] of [e], as [Diff_codecs.elements_outputs]
   takes it: an integer's value, and for a record the mix of its integer
   fields; [None] for any other element. *)
let element_int (all : V.t) (e : P.elems) x =
  match (e.elem, e.body) with
  | Some sub, _ ->
      let sr =
        List.find (fun (r : V.record) -> r.id = sub.codec_id) all.records
      in
      let ints =
        List.filter_map
          (function
            | V.Scalar { field; _ } when is_int field ->
                Fmt.kstr Option.some "%s.%s() as i64" x (ident field.name)
            | _ -> None)
          sr.members
      in
      if ints = [] then None
      else
        Fmt.kstr Option.some
          "[%s].iter().fold(0i64, |a, &y| (a * 31 + y) & 0x3fff_ffff)"
          (String.concat ", " ints)
  | None, P.Prefix ([ f ], _) :: _ when is_int f ->
      Fmt.kstr Option.some "(*%s as i64)" x
  | None, _ -> None

(* The outputs of the fields of [r], and of the records it holds, that take
   the rest of their bytes or end at a zero byte, of its arrays and repeats of
   integers or records, and of its output parameters. *)
let rec tails (all : V.t) prefix (r : V.record) =
  let global name = if prefix = "" then name else prefix ^ "_" ^ name in
  List.concat_map
    (function
      | V.Bytes { label; at = Sized (P.Tail _); _ } -> tail_names (global label)
      | V.Elements { label; node = P.Elems e; _ }
        when Option.is_some (element_int all e "x") ->
          tail_names (global label)
      | V.Result { field; _ } -> [ Diff_codecs.param_output field.name ]
      | V.Sub { sub; _ } ->
          tails all
            (global (String.concat "_" (Option.get sub.path)))
            (List.find (fun (r : V.record) -> r.id = sub.codec_id) all.records)
      | _ -> [])
    r.members

let view_glue (all : V.t) full =
  let b = Buffer.create 1024 in
  let pr fmt =
    Fmt.kstr
      (fun s ->
        Buffer.add_string b s;
        Buffer.add_char b '\n')
      fmt
  in
  let idx name =
    let rec go i = function
      | [] -> Fmt.failwith "gen_rust: no output %s" name
      | x :: _ when x = name -> i
      | _ :: rest -> go (i + 1) rest
    in
    go 0 full
  in
  let global prefix name = if prefix = "" then name else prefix ^ "_" ^ name in
  let record_of id = List.find (fun (r : V.record) -> r.id = id) all.records in
  let n = ref 0 in
  let fresh () =
    incr n;
    Fmt.str "v%d" !n
  in
  let rec outputs prefix (r : V.record) =
    List.concat_map
      (function
        | V.Scalar { field; _ } ->
            [ global prefix (Option.get field.output).name ]
        | V.Present { presence; _ } -> [ global prefix presence.name ]
        | V.Bytes { label; at = Sized (P.Tail _); _ } ->
            tail_names (global prefix label)
        | V.Elements { label; node = P.Elems e; _ }
          when Option.is_some (element_int all e "x") ->
            tail_names (global prefix label)
        | V.Bytes _ | V.Elements _ | V.Result _ -> []
        | V.Sub { sub; presence; _ } ->
            Option.fold ~none:[]
              ~some:(fun (o : P.output) -> [ global prefix o.name ])
              presence
            @ outputs
                (global prefix (String.concat "_" (Option.get sub.path)))
                (record_of sub.codec_id)
        | V.Choice { arms; _ } -> List.concat_map (case_outputs prefix) arms)
      r.members
  and case_outputs prefix ((a : P.arm), body) =
    global prefix a.presence.name
    ::
    (match body with
    | V.Nothing | V.Span_bytes _ -> []
    | V.Value f -> [ global prefix (Option.get f.output).name ]
    | V.Held sub ->
        outputs
          (global prefix (String.concat "_" (Option.get sub.path)))
          (record_of sub.codec_id))
  in
  let rec view ~var ~path prefix (r : V.record) =
    List.iter
      (function
        | V.Scalar { field; _ } as m ->
            pr "res[%d] = Out::out(%s.%s());"
              (idx (global prefix (Option.get field.output).name))
              var (accessor r m)
        | V.Present { presence; _ } as m ->
            pr "res[%d] = %s.%s() as i64;"
              (idx (global prefix presence.name))
              var (accessor r m)
        | V.Bytes { label; at = Sized (P.Tail _); _ } as m ->
            (* What [Diff_ocaml.tail_outputs] states for its bytes. *)
            let g = global prefix label in
            pr "let t = %s.%s();" var (accessor r m);
            pr "res[%d] = t.len() as i64;" (idx (g ^ "_len"));
            pr
              "res[%d] = t.iter().fold(0i64, |a, &b| (a * 31 + b as i64) & \
               0x3fff_ffff);"
              (idx (g ^ "_sum"))
        | V.Elements { label; node = P.Elems e; _ } as m -> (
            (* What [Diff_codecs.elements_outputs] states for its elements. *)
            match element_int all e "x" with
            | None -> ()
            | Some int ->
                let g = global prefix label in
                pr "let t = %s.%s();" var (accessor r m);
                pr "res[%d] = t.len() as i64;" (idx (g ^ "_len"));
                pr
                  "res[%d] = t.iter().fold(0i64, |a, x| (a * 31 + %s) & \
                   0x3fff_ffff);"
                  (idx (g ^ "_sum"))
                  int)
        | V.Result { field; _ } as m ->
            pr "res[%d] = Out::out(%s.%s());"
              (idx (Diff_codecs.param_output field.name))
              var (accessor r m)
        | V.Bytes _ | V.Elements _ -> ()
        | V.Sub { sub; presence; _ } as m ->
            let sr = record_of sub.codec_id in
            let prefix' =
              global prefix (String.concat "_" (Option.get sub.path))
            in
            let v = fresh () in
            let present k =
              Option.iter
                (fun (o : P.output) ->
                  pr "res[%d] = %d;" (idx (global prefix o.name)) k)
                presence
            in
            pr "let k = %s.%s();" var (accessor r m);
            pr "if k.is_ok() {";
            pr "let %s = k.get();" v;
            present 1;
            view ~var:v
              ~path:
                (path ^ "::"
                ^ String.lowercase_ascii (Option.get sr.module_name))
              prefix' sr;
            pr "} else {";
            present 0;
            List.iter
              (fun o ->
                pr "res[%d] = %s;" (idx o)
                  (if Option.is_none presence then "ABSENT" else "0"))
              (outputs prefix' sr);
            pr "}"
        | V.Choice { module_name; arms; _ } as m ->
            (* The case its tag selects hands out its presence and its body,
               each other case 0 for both. *)
            let md = path ^ "::" ^ ident (String.lowercase_ascii module_name) in
            let vs = variants arms in
            pr "match %s.%s() {" var (accessor r m);
            List.iter
              (fun (((a : P.arm), body) as arm) ->
                let x = fresh () in
                let tag = if Option.is_none a.tag then "_, " else "" in
                let args =
                  match body with
                  | V.Nothing -> if Option.is_none a.tag then "(_)" else ""
                  | V.Span_bytes _ -> Fmt.str "(%s_)" tag
                  | _ -> Fmt.str "(%s%s)" tag x
                in
                pr "Some(%s::View::%s%s) => {" md
                  (List.assoc a.presence.id vs)
                  args;
                List.iter
                  (fun arm' ->
                    if arm' != arm then
                      List.iter
                        (fun o -> pr "res[%d] = 0;" (idx o))
                        (case_outputs prefix arm'))
                  arms;
                pr "res[%d] = 1;" (idx (global prefix a.presence.name));
                (match body with
                | V.Nothing | V.Span_bytes _ -> ()
                | V.Value f ->
                    pr "res[%d] = Out::out(%s);"
                      (idx (global prefix (Option.get f.output).name))
                      x
                | V.Held sub ->
                    let sr = record_of sub.codec_id in
                    view ~var:x
                      ~path:
                        (path ^ "::"
                        ^ String.lowercase_ascii (Option.get sr.module_name))
                      (global prefix (String.concat "_" (Option.get sub.path)))
                      sr);
                pr "}")
              arms;
            pr "None => {";
            List.iter
              (fun arm ->
                List.iter
                  (fun o -> pr "res[%d] = 0;" (idx o))
                  (case_outputs prefix arm))
              arms;
            pr "}";
            pr "}")
      r.members
  in
  view ~var:"v" ~path:"m" "" all.root;
  Buffer.contents b

(* The module [name] of [c] with a fold of [ls], each kept where the
   generator takes it. *)
let module_of ~name c ls =
  let make fold = Wire_rust.v ~name ~fold c in
  let ls = Fold_paths.accepted make ls in
  (ls, make (List.map (fun (l : Fold_paths.leaf) -> l.path) ls))

(* Each codec [Wire_rust.v] takes, as case [id], or its refusal. *)
let case ~group ~structured ~id label c =
  let all = V.v c in
  let outputs = List.map fst (Wire_ocaml.outputs c) @ tails all "" all.root in
  let leaves = Fold_paths.leaves c in
  let name = Fmt.str "c%d" id in
  let modules =
    [
      ("full", name, leaves);
      ("selected", name ^ "_s", Fold_paths.every_other leaves);
    ]
    @ if structured then [ ("checks", name ^ "_c", []) ] else []
  in
  let modules =
    List.map
      (fun (fold, name, ls) ->
        let ls, m = module_of ~name c ls in
        (fold, name, ls, m))
      modules
  in
  let fold_outputs fold =
    List.find_map
      (fun (f, _, ls, _) ->
        if f = fold then Some (Fold_paths.outputs ls) else None)
      modules
    |> Option.get
  in
  let settable =
    List.map
      (fun (_, (f : P.field)) -> (ident f.name, "set_" ^ ident f.name))
      (V.settable all.root)
  in
  let fixed = Option.is_some (Wire.Codec.fixed_size c) in
  {
    group;
    label;
    id;
    srcs = List.map (fun (_, name, _, m) -> (name, Wire_rust.to_rs m)) modules;
    outputs;
    full = fold_outputs "full";
    selected = fold_outputs "selected";
    folds = List.map (fun (_, name, ls, _) -> (name, ls)) modules;
    checks = structured;
    fixed;
    settable;
    setters = List.map (fun (_, (f : P.field)) -> f.name) (V.settable all.root);
    names =
      List.filter_map
        (function
          | V.Scalar { name; field } -> Some (name, field.name) | _ -> None)
        all.root.members;
    view = view_glue all outputs;
  }

let contains s sub =
  let n = String.length sub in
  let rec go i =
    i + n <= String.length s
    && (String.equal (String.sub s i n) sub || go (i + 1))
  in
  go 0

(* A codec Rust refuses: one the OCaml scanner refuses too, or else only
   for names Rust alone spells alike, once its keywords are escaped, or that
   are not UTF-8. *)
let rust_only label c msg =
  match Wire_ocaml.outputs c with
  | exception Invalid_argument _ -> ()
  | _ ->
      if not (contains msg " define" || contains msg "UTF-8") then
        Fmt.failwith
          "gen_rust: the Rust module refuses %s, which the OCaml one accepts: \
           %s"
          label msg

let prelude =
  {|// Generated by test/diff/gen_rust.exe. The C entry point of the Rust
// backend of the differential fuzzer.

#![no_std]
#![allow(unused_variables, unused_mut, unused_imports, unreachable_patterns, non_snake_case, non_camel_case_types)]

extern "C" {
    fn abort() -> !;
    fn malloc(size: usize) -> *mut u8;
    fn posix_memalign(out: *mut *mut u8, align: usize, size: usize) -> i32;
    fn free(p: *mut u8);
}

// The lists of arrays and repeats are [Vec]s, allocated by the C library.
struct Malloc;

unsafe impl core::alloc::GlobalAlloc for Malloc {
    unsafe fn alloc(&self, l: core::alloc::Layout) -> *mut u8 {
        if l.align() <= 16 {
            malloc(l.size())
        } else {
            let mut p = core::ptr::null_mut();
            if posix_memalign(&mut p, l.align(), l.size()) == 0 { p } else { core::ptr::null_mut() }
        }
    }

    unsafe fn dealloc(&self, p: *mut u8, _: core::alloc::Layout) {
        free(p)
    }
}

#[global_allocator]
static ALLOCATOR: Malloc = Malloc;

#[panic_handler]
fn panic(_: &core::panic::PanicInfo) -> ! {
    unsafe { abort() }
}

// The prebuilt [core] unwinds, so it names a personality routine; with
// panics that abort, nothing ever calls it.
#[no_mangle]
extern "C" fn rust_eh_personality() {}

// What a mandatory record's output reads where its check fails: OCaml's
// min_int, which no reference states.
const ABSENT: i64 = -(1i64 << 62);

// A field a fold hands out as the outputs read it: an integer as itself, a
// presence as 0 or 1, and an absent field, [None] at any depth, as 0.
trait Out {
    fn out(self) -> i64;
}

macro_rules! out {
    ($($t:ty),*) => { $(impl Out for $t { fn out(self) -> i64 { self as i64 } })* };
}

out!(u8, u16, u32, u64, i8, i16, i32, i64);

impl Out for bool {
    fn out(self) -> i64 {
        self as i64
    }
}

// A float is its bits, as the references read it.
impl Out for f32 {
    fn out(self) -> i64 {
        self.to_bits() as i64
    }
}

impl Out for f64 {
    fn out(self) -> i64 {
        self.to_bits() as i64
    }
}

impl<T: Out> Out for Option<T> {
    fn out(self) -> i64 {
        match self {
            Some(x) => x.out(),
            None => 0,
        }
    }
}

// An error in [res] and [txt]: its offset, its kind and the kind's values,
// and its path, the names each followed by a NUL.
macro_rules! errors {
    ($m:ident) => {
        fn err(e: $m::Error, res: &mut [i64], txt: &mut [u8]) -> i32 {
            res[0] = e.at as i64;
            let (code, a, b, c) = match e.kind {
                $m::Kind::UnexpectedEof { expected, got } => (1, expected as i64, got as i64, 0),
                $m::Kind::TrailingBytes(n) => (2, n as i64, 0, 0),
                $m::Kind::InvalidEnum { value, valid } => {
                    for (i, v) in valid.iter().enumerate() {
                        if 8 + i < res.len() {
                            res[8 + i] = *v;
                        }
                    }
                    (3, value, valid.len() as i64, 0)
                }
                $m::Kind::InvalidTag(t) => (4, t, 0, 0),
                $m::Kind::MissingTerminator => (5, 0, 0, 0),
                $m::Kind::NonZeroPadding => (6, 0, 0, 0),
                $m::Kind::ValueOutOfRange { value } => (7, value, 0, 0),
                $m::Kind::ZeroDivisor => (8, 0, 0, 0),
                $m::Kind::ConstraintFailed { which, value } => {
                    let w = match which {
                        $m::Predicate::Where => 0,
                        $m::Predicate::Field => 1,
                        $m::Predicate::Action => 2,
                        $m::Predicate::PerByte => 3,
                    };
                    (9, w, value.is_some() as i64, value.unwrap_or(0))
                }
            };
            res[1] = code;
            res[2] = a;
            res[3] = b;
            res[4] = c;
            let mut k = 0;
            for n in e.field.names() {
                let b = n.as_bytes();
                if k + b.len() + 1 > txt.len() {
                    break;
                }
                txt[k..k + b.len()].copy_from_slice(b);
                txt[k + b.len()] = 0;
                k += b.len() + 1;
            }
            res[5] = k as i64;
            1
        }
    };
}
|}

(* The closure of a fold of [ls], writing each record's flag and outputs in
   the cells from the slot [k]: each field, then its own presence where it
   has one. With [each], the closure of [for_each], which takes [k] from the
   cell [count] and puts [k + 1] back. *)
let pp_closure ?(each = false) ppf (ls : Fold_paths.leaf list) =
  let w = List.length (Fold_paths.outputs ls) + 1 in
  let xs = List.mapi (fun i l -> (l, Fmt.str "x%d" i)) ls in
  let xs_text = List.map snd xs in
  if each then
    Fmt.pf ppf "|%s| {@\n                        let k = count.get();@\n"
      (String.concat ", " xs_text)
  else
    Fmt.pf ppf "|k%s| {@\n"
      (String.concat "" (List.map (fun x -> ", " ^ x) xs_text));
  Fmt.pf ppf
    "                        let b = k * %d;@\n\
    \                        if b + %d <= cells.len() {@\n\
    \                            cells[b].set(1);@\n"
    w w;
  let i = ref 1 in
  List.iter
    (fun ((l : Fold_paths.leaf), x) ->
      let present =
        Option.map
          (fun _ ->
            if l.layered then
              Fmt.str "match &%s { Some(Some(_)) => 1, _ => 0 }" x
            else Fmt.str "match &%s { Some(_) => 1, None => 0 }" x)
          l.own
      in
      let at = !i in
      incr i;
      Option.iter
        (fun p ->
          Fmt.pf ppf "                            cells[b + %d].set(%s);@\n" !i
            p;
          incr i)
        present;
      Fmt.pf ppf
        "                            cells[b + %d].set(Out::out(%s));@\n" at x)
    xs;
  Fmt.pf ppf
    "                        }@\n\
    \                        %s@\n\
    \                    }"
    (if each then "count.set(k + 1);" else "k + 1")

(* The fold of the module [name], the [i]-th of its codec, handing out [ls]:
   operation 5 on the frame of [len] bytes at [off], 6 over the slots of a
   stride of those bytes, 7 over the index of the arguments, 10 over the
   records back to back in those bytes. Each writes a record's flag and its
   outputs, or 0 for a refused one, and answers the records it folded, or -1
   for bounds or a stride it refuses; 10 answers [-2 - k] for an error after
   [k] records, which it writes from the cell [a[5]] with the [err] of the
   module [name], since each module has its own [Error].
   Operations 15, 16, 17 and 20 are the same through [for_each], its count
   in a cell. *)
let pp_fold_call ppf i (name, ls) =
  let w = List.length (Fold_paths.outputs ls) + 1 in
  Fmt.pf ppf
    "            %d => {@\n\
    \                let each = op >= 15;@\n\
    \                let op = if each { op - 10 } else { op };@\n\
    \                let cells = \
     core::cell::Cell::from_mut(res).as_slice_of_cells();@\n\
    \                let mut invalid = |k: usize| -> usize {@\n\
    \                    let b = k * %d;@\n\
    \                    if b + %d <= cells.len() { cells[b].set(0); }@\n\
    \                    k + 1@\n\
    \                };@\n\
    \                let (buf, records) = match op {@\n\
    \                    5 => {@\n\
    \                        if neg { return 0; }@\n\
    \                        (buf, \
     super::%s::Records::Frames(core::slice::from_ref(&off), \
     core::slice::from_ref(&len)))@\n\
    \                    }@\n\
    \                    6 | 10 => {@\n\
    \                        if neg || a[5] <= 0 { return -1; }@\n\
    \                        match off.checked_add(len).and_then(|e| \
     buf.get(off..e)) {@\n\
    \                            Some(frame) if op == 10 => (frame, \
     super::%s::Records::BackToBack),@\n\
    \                            Some(frame) => (frame, \
     super::%s::Records::Slots(a[5] as usize)),@\n\
    \                            None => return -1,@\n\
    \                        }@\n\
    \                    }@\n\
    \                    _ => {@\n\
    \                        let n = a[5] as usize;@\n\
    \                        (buf, \
     super::%s::Records::Frames(super::usizes(&a[6..6 + n]), \
     super::usizes(&a[6 + n..6 + 2 * n])))@\n\
    \                    }@\n\
    \                };@\n\
    \                if each {@\n\
    \                    let count = core::cell::Cell::new(0usize);@\n\
    \                    let mut skip = || count.set(invalid(count.get()));@\n\
    \                    let skip: Option<&mut dyn FnMut()> = if op == 10 { \
     None } else { Some(&mut skip) };@\n\
    \                    let r = super::%s::for_each(buf, records, skip, %a);@\n\
    \                    return match r {@\n\
    \                        Ok(()) => if op == 5 { cells[0].get() as i32 } \
     else { count.get() as i32 },@\n\
    \                        Err(e) if op == 10 => {@\n\
    \                            use super::%s as n;@\n\
    \                            errors!(n);@\n\
    \                            err(e, &mut res[a[5] as usize..], txt);@\n\
    \                            -2 - count.get() as i32@\n\
    \                        }@\n\
    \                        Err(_) => -1,@\n\
    \                    };@\n\
    \                }@\n\
    \                let invalid: Option<&mut dyn FnMut(usize) -> usize> = if \
     op == 10 { None } else { Some(&mut invalid) };@\n\
    \                match super::%s::fold(buf, records, 0usize, invalid, %a) {@\n\
    \                    Ok(k) => if op == 5 { cells[0].get() as i32 } else { \
     k as i32 },@\n\
    \                    Err((e, k)) if op == 10 => {@\n\
    \                        use super::%s as n;@\n\
    \                        errors!(n);@\n\
    \                        err(e, &mut res[a[5] as usize..], txt);@\n\
    \                        -2 - k as i32@\n\
    \                    }@\n\
    \                    Err(_) => -1,@\n\
    \                }@\n\
    \            }@\n"
    i w w name name name name name (pp_closure ~each:true) ls name name
    (pp_closure ~each:false) ls name

let pp_case ppf c =
  let m = Fmt.str "c%d" c.id in
  List.iter
    (fun (name, _) ->
      Fmt.pf ppf "#[path = \"%s.rs\"]@\nmod %s;@\n@\n" name name)
    c.srcs;
  Fmt.pf ppf
    "mod g%d {@\n    use super::%s as m;@\n    use super::{Out, ABSENT};@\n@\n"
    c.id m;
  Fmt.pf ppf "    errors!(m);@\n@\n";
  let check =
    if c.fixed then
      "match off.checked_add(len).and_then(|e| buf.get(off..e)) { Some(f) => \
       m::check(f, 0), None => return 0 }"
    else "m::check(buf, off, len)"
  in
  Fmt.pf ppf
    "    pub fn call(a: &[i64], buf: &[u8], out: &mut [u8], res: &mut [i64], \
     txt: &mut [u8]) -> i32 {@\n\
    \        let (op, sel) = (a[0], a[2]);@\n\
    \        let off = a[3] as usize;@\n\
    \        let len = a[4] as usize;@\n\
    \        let neg = a[3] < 0 || a[4] < 0;@\n\
    \        match op {@\n\
    \            0 => match m::validate(buf, off) { Ok(()) => 0, Err(e) => \
     err(e, res, txt) },@\n\
    \            1 => match m::decode(buf, off) {@\n\
    \                Ok(r) => match m::size(&r) {@\n\
    \                    Ok(n) if n <= out.len() => match m::encode(&r, &mut \
     out[..n], 0) {@\n\
    \                        Ok(()) => { res[0] = n as i64; 0 }@\n\
    \                        Err(e) => 100 + err(e, res, txt),@\n\
    \                    },@\n\
    \                    Ok(_) => -2,@\n\
    \                    Err(e) => 100 + err(e, res, txt),@\n\
    \                },@\n\
    \                Err(e) => err(e, res, txt),@\n\
    \            },@\n\
    \            2 => match m::decode(buf, 0) {@\n\
    \                Ok(r) => match m::encode(&r, out, off) { Ok(()) => 0, \
     Err(e) => err(e, res, txt) },@\n\
    \                Err(e) => 200 + err(e, res, txt),@\n\
    \            },@\n\
    \            3 => match m::decode(buf, 0) {@\n\
    \                Ok(_) => {@\n\
    \                    let k = m::check(buf, 0%s);@\n\
    \                    if k.is_ok() {@\n\
    \                        let v = k.get();@\n"
    (if c.fixed then "" else ", buf.len()");
  List.iter
    (fun (acc, set) ->
      Fmt.pf ppf
        "                        if let Err(e) = m::%s(out, off, v.%s()) { \
         return err(e, res, txt); }@\n"
        set acc)
    c.settable;
  Fmt.pf ppf
    "                        0@\n\
    \                    } else {@\n\
    \                        -3@\n\
    \                    }@\n\
    \                }@\n\
    \                Err(e) => 200 + err(e, res, txt),@\n\
    \            },@\n\
    \            8 => {@\n\
    \                let k = m::at(buf, 0);@\n\
    \                match if k.is_ok() { m::of_view(k.get()) } else { None } {@\n\
    \                    Some(r) => match m::encode(&r, out, off) { Ok(()) => \
     0, Err(e) => err(e, res, txt) },@\n\
    \                    None => -4,@\n\
    \                }@\n\
    \            }@\n\
    \            4 => {@\n\
    \                if neg { return 0; }@\n\
    \                let c = %s;@\n\
    \                if c.is_ok() {@\n\
    \                    let v = c.get();@\n\
     %s                    1@\n\
    \                } else {@\n\
    \                    0@\n\
    \                }@\n\
    \            }@\n"
    check c.view;
  Fmt.pf ppf "            _ => match sel {@\n";
  List.iteri (pp_fold_call ppf) c.folds;
  Fmt.pf ppf
    "                _ => -1,@\n            },@\n        }@\n    }@\n}@\n@\n"

let pp_dispatch ppf cases =
  Fmt.pf ppf
    "// The offsets and lengths of an index, as the [usize]s their bits are.@\n\
     fn usizes(a: &[i64]) -> &[usize] {@\n\
    \    unsafe { core::slice::from_raw_parts(a.as_ptr() as *const usize, \
     a.len()) }@\n\
     }@\n\
     @\n\
     /// Runs operation [args[0]] of case [args[1]].@\n\
     ///@\n\
     /// # Safety@\n\
     ///@\n\
     /// Each pointer points to as many valid bytes or [i64]s as its length \
     says.@\n\
     #[no_mangle]@\n\
     pub unsafe extern \"C\" fn wire_rs_call(args: *const i64, nargs: usize, \
     buf: *const u8, len: usize, out: *mut u8, out_len: usize, res: *mut i64, \
     nres: usize, txt: *mut u8, txt_len: usize) -> i32 {@\n\
    \    let a = core::slice::from_raw_parts(args, nargs);@\n\
    \    let buf = core::slice::from_raw_parts(buf, len);@\n\
    \    let out = core::slice::from_raw_parts_mut(out, out_len);@\n\
    \    let res = core::slice::from_raw_parts_mut(res, nres);@\n\
    \    let txt = core::slice::from_raw_parts_mut(txt, txt_len);@\n\
    \    match a[1] {@\n";
  List.iter
    (fun c ->
      Fmt.pf ppf "        %d => g%d::call(a, buf, out, res, txt),@\n" c.id c.id)
    cases;
  Fmt.pf ppf "        _ => -1,@\n    }@\n}@\n"

let strings ppf l =
  Fmt.pf ppf "[ %a ]" Fmt.(list ~sep:(any "; ") (fun ppf -> pf ppf "%S")) l

let pp_index ppf ~cases ~refused ~scan_refused =
  Fmt.pf ppf
    "(* Generated by test/diff/gen_rust.exe. *)@\n@\nlet name = \"rust\"@\n@\n";
  List.iter
    (fun group ->
      Fmt.pf ppf "let %s : (string * Diff_rust.case) list =@\n  [@\n" group;
      List.iter
        (fun c ->
          if c.group = group then
            Fmt.pf ppf
              "    (%S, { Diff_rust.id = %d; outputs = %a; full = %a; selected \
               = %a; checks = %b; fixed = %b; setters = %a; names = %a });@\n"
              c.label c.id strings c.outputs strings c.full strings c.selected
              c.checks c.fixed strings c.setters
              Fmt.(
                brackets
                  (list ~sep:(any "; ") (fun ppf (a, b) ->
                       pf ppf "(%S, %S)" a b)))
              c.names)
        cases;
      Fmt.pf ppf "  ]@\n@\n")
    [ "structured"; "schemas"; "sampled" ];
  let msgs name l =
    Fmt.pf ppf "let %s : (string * string) list =@\n  [@\n" name;
    List.iter (fun (label, msg) -> Fmt.pf ppf "    (%S, %S);@\n" label msg) l;
    Fmt.pf ppf "  ]@\n@\n"
  in
  msgs "refused" refused;
  msgs "scan_refused" scan_refused

type source =
  | Source : {
      group : string;
      label : string;
      structured : bool;
      codec : 'a Wire.Codec.t;
    }
      -> source

let () =
  let dir = Sys.argv.(1) in
  if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
  let structured =
    List.map
      (fun (Diff_codecs.Scan c) ->
        Source
          {
            group = "structured";
            label = c.label;
            structured = true;
            codec = c.codec;
          })
      Diff_codecs.scan_cases
  and schemas =
    let schema label codec =
      Source { group = "schemas"; label; structured = true; codec }
    in
    [
      schema "sized" Schemas.sized;
      schema "overflow" Schemas.overflow;
      schema "shared" Schemas.shared;
      schema "skipped" Schemas.skipped;
      schema "checked" Schemas.checked;
    ]
  and sampled =
    List.map
      (fun (label, Fuzz_gen.Pack g) ->
        Source
          {
            group = "sampled";
            label;
            structured = false;
            codec = Fuzz_gen.codec g;
          })
      Diff_ocaml.scan_codecs
  in
  let id = ref 0 in
  let cases, refused =
    List.partition_map
      (fun (Source s) ->
        match
          case ~group:s.group ~structured:s.structured ~id:!id s.label s.codec
        with
        | c ->
            incr id;
            Left c
        | exception Invalid_argument msg ->
            if s.structured then
              Fmt.failwith "gen_rust: the Rust module refuses %s: %s" s.label
                msg;
            rust_only s.label s.codec msg;
            Right (s.label, msg))
      (structured @ schemas @ sampled)
  in
  (* The codecs of [Diff_ocaml.scan_codecs] the generator refuses. *)
  let fixed_refused =
    List.filter_map
      (fun (label, Fuzz_gen.Pack g) ->
        if List.exists (fun c -> c.group = "sampled" && c.label = label) cases
        then None
        else
          match Wire_rust.v (Fuzz_gen.codec g) with
          | _ -> None
          | exception Invalid_argument msg -> Some (label, msg))
      Diff_ocaml.scan_codecs
  in
  List.iter
    (fun c ->
      List.iter
        (fun (name, src) -> write (Filename.concat dir (name ^ ".rs")) src)
        c.srcs)
    cases;
  let lib = Buffer.create 65536 in
  let ppf = Format.formatter_of_buffer lib in
  Fmt.pf ppf "%s@\n" prelude;
  List.iter (pp_case ppf) cases;
  pp_dispatch ppf cases;
  Fmt.flush ppf ();
  write (Filename.concat dir "lib.rs") (Buffer.contents lib);
  let idx = Buffer.create 65536 in
  let ppf = Format.formatter_of_buffer idx in
  pp_index ppf ~cases ~refused:fixed_refused ~scan_refused:refused;
  Fmt.flush ppf ();
  write "rust_index.ml" (Buffer.contents idx)
