(* The glue between a module a generator writes and [Diff_ocaml], written as
   OCaml text: the visitor and the scanner of a fold, the fields a fold
   takes, the operations of its records, and the shards the glue is split
   into. test/diff/gen_ocaml.ml writes it for the modules of [Wire_ocaml],
   test/next/gen.ml for those of [Wire_ocaml_next], which have only the walk
   of each fold, and each operation only where they hold the members it
   calls. *)

(* The value of [l], bound to [x], as the outputs it gives. *)
let leaf_outputs (l : Fold_paths.leaf) x =
  let conv = l.conv in
  let some v = Fmt.str "(%S, %s %s)" l.output conv v
  and zero = Fmt.str "(%S, 0)" l.output in
  let present n = Option.map (fun p -> Fmt.str "(%S, %d)" p n) l.own in
  let list xs = "[ " ^ String.concat "; " xs ^ " ]" in
  let yes = list (some "x" :: Option.to_list (present 1))
  and no = list (zero :: Option.to_list (present 0)) in
  match (Option.is_some l.own, l.layered) with
  | false, false -> list [ some x ]
  | true, false | false, true ->
      Fmt.str "(match %s with Some x -> %s | None -> %s)" x yes no
  | true, true ->
      Fmt.str "(match %s with Some (Some x) -> %s | _ -> %s)" x yes no

(* The visitor of the fold of [ls]: it conses each record's outputs onto the
   accumulator. *)
let pp_visitor ppf ls =
  let xs = List.mapi (fun i l -> (l, Fmt.str "x%d" i)) ls in
  Fmt.pf ppf "(fun acc%s -> Some (List.concat [ %s ]) :: acc)"
    (String.concat ""
       (List.map
          (fun ((l : Fold_paths.leaf), x) -> Fmt.str " ~%s:%s" l.label x)
          xs))
    (String.concat "; " (List.map (fun (l, x) -> leaf_outputs l x) xs))

(* The scanner of the module [m], whose fold hands out [ls]: one frame of an
   index, the slots of a stride over a frame, and an index. With [step], a
   module that has only the walk [step] of its fold: one frame, which [step]
   walks from its offset and length. *)
let pp_backend ?reduce ?step ppf ~m ls =
  match step with
  | Some step ->
      Fmt.pf ppf
        "(let f = %a and invalid acc = None :: acc in@\n\
         { Diff_ocaml.scan_name = %S; scan_fields = [%a];@\n\
         scan = (fun b o n -> match %s.%s b o n ~init:[] ~f ~invalid with [ v \
         ] -> v | _ -> failwith \"%s\");@\n\
         scan_batch = None; scan_index = None; scan_back = None; scan_reduce = \
         None });@\n"
        pp_visitor ls
        (m ^ " " ^ step)
        Fmt.(list ~sep:(any "; ") (fun ppf n -> pf ppf "%S" n))
        (Fold_paths.outputs ls) m step step
  | None ->
      let reduce =
        match reduce with
        | None -> "None"
        | Some show ->
            Fmt.str
              "Some (fun stride b -> match %s.reduce ?stride b with Ok v -> Ok \
               (%s v) | Error (e, v) -> Error (e, %s v))"
              m show show
      in
      Fmt.pf ppf
        "(let f = %a and invalid acc = None :: acc in@\n\
         { Diff_ocaml.scan_name = %S; scan_fields = [%a];@\n\
         scan = (fun b o n -> match %s.fold b ~offs:[| o |] ~lens:[| n |] \
         ~invalid ~init:[] ~f with Ok [ v ] -> v | _ -> failwith \"fold\");@\n\
         scan_batch = Some (fun b o n stride -> if o < 0 || n < 0 || o > \
         Bytes.length b - n || stride <= 0 then None else match %s.fold \
         (Bytes.sub b o n) ~stride ~invalid ~init:[] ~f with Ok l -> Some \
         (List.rev l) | Error _ -> None);@\n\
         scan_index = Some (fun b offs lens -> match %s.fold b ~offs ~lens \
         ~invalid ~init:[] ~f with Ok l -> List.rev l | Error _ -> failwith \
         \"index\");@\n\
         scan_back = Some (fun b -> match %s.fold b ~init:[] ~f with Ok l -> \
         (List.rev l, None) | Error (e, l) -> (List.rev l, Some e));@\n\
         scan_reduce = %s });@\n"
        pp_visitor ls m
        Fmt.(list ~sep:(any "; ") (fun ppf n -> pf ppf "%S" n))
        (Fold_paths.outputs ls) m m m m reduce

(* The fields of [c] the module for [target] folds: every one, or those of
   the paths [selected], each kept where the generator takes it. *)
let fold_leaves target c selected =
  let all = Fold_paths.leaves c in
  let wanted =
    match selected with
    | None -> all
    | Some paths ->
        List.filter (fun (l : Fold_paths.leaf) -> List.mem l.path paths) all
  in
  Fold_paths.accepted
    (fun paths -> Wire_ocaml.(v ~target ~folds:[ fold_paths paths ] c))
    wanted

type def = { name : string; src : string }

(* The shard of each of [defs], out of [n]: the largest first, each to the
   lightest shard so far. *)
let assign n defs =
  let load = Array.make n 0 in
  let owner = Hashtbl.create 64 in
  let lightest () =
    let k = ref 0 in
    Array.iteri (fun i l -> if l < load.(!k) then k := i) load;
    !k
  in
  let size d = String.length d.src in
  List.stable_sort (fun a b -> Int.compare (size b) (size a)) defs
  |> List.iter (fun d ->
      let k = lightest () in
      load.(k) <- load.(k) + size d;
      Hashtbl.replace owner d.name k);
  Hashtbl.find owner

let module_name file =
  String.capitalize_ascii (Filename.remove_extension (Filename.basename file))

(* The shard [file] of [defs], after [header]: each case binds its module
   locally and uses only part of it, so the [warnings] that would report it
   are off. *)
let write_shard ~header ~warnings file defs =
  Out_channel.with_open_text file (fun oc ->
      output_string oc header;
      output_string oc
        "(* Each case binds its module locally and uses only part of it: some \
         of its\n\
        \   values, types and record fields go unused. *)\n";
      output_string oc ("[@@@warning \"" ^ warnings ^ "\"]\n\n");
      List.iter (fun d -> output_string oc d.src) defs)

(* The list [name] of [entries], each value [qualify]'d, of type [typ]. *)
let pp_entries ~typ ~qualify ppf (list, entries) =
  Fmt.pf ppf "let %s : (string * %s) list =@\n  [@\n" list typ;
  List.iter
    (fun (label, v) -> Fmt.pf ppf "    (%S, %s);@\n" label (qualify v))
    entries;
  Fmt.pf ppf "  ]@\n@\n"

type any = Any : 'a Wire.Codec.t -> any

(* The scanned schemas of test/ocaml that {!Diff_backend.codecs} names, and
   the expression of each. *)
let schemas =
  [
    ("sized", Any Schemas.sized, "Schemas.sized");
    ("overflow", Any Schemas.overflow, "Schemas.overflow");
    ("shared", Any Schemas.shared, "Schemas.shared");
    ("skipped", Any Schemas.skipped, "Schemas.skipped");
  ]

(* {1 Records}

   The glue of the records of a module bound to [M]: its decoder, validator
   and encoder, its check with an accessor per field, its views and its
   setters, each written from the accessor of the same field of another
   record. *)

module Record = struct
  module T = Wire.Private.Types

  type field = {
    name : string;
    plain : string option;
        (** The show of its value, where the glue can show its type. *)
    acc : string;  (** Its accessor in the module's views. *)
  }

  (* The accessors of the views of [c], one per field of its fixed record, in
   the order of its fields. *)
  let accessors c =
    List.map
      (function
        | Wire_ocaml.Views.Int { name; _ }
        | Num { name; _ }
        | Bool { name; _ }
        | Record { name; _ }
        | Bytes { name; _ }
        | Uint { name }
        | Elements { name }
        | Cases { name; _ } ->
            name)
      (Wire_ocaml.Views.v c).members

  (* The show of a case's body, as {!Diff_ocaml.show} shows the codec's. *)
  let body_show = function
    | None -> Some "(fun () -> \"()\")"
    | Some (Wire_ocaml.Views.Int { carrier = Some "Bool"; _ }) ->
        Some "string_of_bool"
    | Some (Int { carrier; _ }) ->
        Fmt.kstr Option.some "(fun x -> string_of_int (%s x))"
          (match carrier with Some m -> m ^ ".to_int" | None -> "Fun.id")
    | Some (Num { bits; _ }) ->
        Fmt.kstr Option.some "(fun x -> string_of_int (Int64.to_int (%s x)))"
          bits
    | Some _ -> None

  (* The show of the variant a casetype's or a union's accessor answers, of the
   module [md], as {!Diff_ocaml.show} shows the codec's value: its tag and
   its body. *)
  let cases_show ~md ~tag (arms : Wire_ocaml.Views.case list) =
    let arm (a : Wire_ocaml.Views.case) =
      let ctor = Fmt.str "M.%s.%s" md a.ctor in
      let shown tag x =
        Fmt.str "%s ^ \":\" ^ %s %s" tag (Option.get (body_show a.body)) x
      in
      match (body_show a.body, a.tag, a.body) with
      | None, _, _ -> None
      | Some _, Some k, None ->
          Some
            ("Some " ^ ctor ^ " -> "
            ^ shown (Fmt.str "%S" (string_of_int k)) "()")
      | Some _, Some k, Some _ ->
          Some
            ("Some (" ^ ctor ^ " x) -> "
            ^ shown (Fmt.str "%S" (string_of_int k)) "x")
      | Some _, None, None ->
          Some ("Some (" ^ ctor ^ " t) -> " ^ shown (tag ^ " t") "()")
      | Some _, None, Some _ ->
          Some ("Some (" ^ ctor ^ " (t, x)) -> " ^ shown (tag ^ " t") "x")
    in
    let arms = List.map arm arms in
    if List.exists Option.is_none arms then None
    else
      Fmt.kstr Option.some "(function %s | None -> \"none\")"
        (String.concat " | " (List.map Option.get arms))

  (* The fields of [c] with an accessor of their own, each with its show where
   the glue can show its type: a field it cannot show is read by the view
   and left out of the check's outputs. *)
  let fields c =
    let accs = accessors c in
    let cases =
      List.filter_map
        (function
          | Wire_ocaml.Views.Cases { name; module_name; arms } ->
              Some (name, (module_name, arms))
          | _ -> None)
        (Wire_ocaml.Views.v c).members
    in
    List.concat
      (List.mapi
         (fun i (T.Field f) ->
           let name = Option.get f.field_name in
           match List.nth_opt accs i with
           | Some acc when acc = name || acc = name ^ "_" ->
               let tag_show : type k. k T.typ -> string option =
                fun tag -> Diff_ocaml.show_code tag
               in
               let plain =
                 match (List.assoc_opt acc cases, f.field_typ) with
                 | Some (md, arms), T.Casetype { tag; _ } ->
                     Option.bind (tag_show tag) (fun tag ->
                         cases_show ~md ~tag arms)
                 | Some (md, arms), T.Union { tag; _ } ->
                     Option.bind (tag_show tag) (fun tag ->
                         cases_show ~md ~tag arms)
                 | _ -> Diff_ocaml.show_code f.field_typ
               in
               [ { name; plain; acc } ]
           | _ -> [])
         (Wire.Private.Gen.to_struct c).fields)

  (* A read of the view [v] through the module's accessor of [f], shown. *)
  let pp_access ppf f = Fmt.pf ppf "%s (M.%s v)" (Option.get f.plain) f.acc

  (* A read of the view [v] through the module's accessor of [f]. *)
  let pp_read ppf f = Fmt.pf ppf "ignore (M.%s v);@ " f.acc

  (* The fields of [c] the root's setters write, each with its accessor. *)
  let setters c =
    List.map
      (fun (acc, (f : Wire_gen.Plan.field)) -> (f.name, acc))
      (Wire_gen.Records.settable (Wire_gen.Records.v c).root)

  type t = { fields : field list; setters : (string * string) list }

  let v c = { fields = fields c; setters = setters c }

  type op = Validate | Decode | Encode | Check | View | Set

  let ops = [ Validate; Decode; Encode; Check; View; Set ]

  let op_name = function
    | Validate -> "validate"
    | Decode -> "decode"
    | Encode -> "encode"
    | Check -> "check"
    | View -> "view"
    | Set -> "set"

  let shown r = List.filter (fun f -> Option.is_some f.plain) r.fields

  let calls r = function
    | Validate -> [ "validate" ]
    | Decode -> [ "decode"; "encode"; "size" ]
    | Encode -> [ "decode"; "encode" ]
    | Check -> "check" :: List.map (fun f -> f.acc) (shown r)
    | View -> "check" :: List.map (fun f -> f.acc) r.fields
    | Set ->
        "check"
        :: List.concat_map (fun (_, acc) -> [ "set_" ^ acc; acc ]) r.setters

  let pp_names = Fmt.(list ~sep:(any "; ") (fun ppf n -> pf ppf "%S" n))

  (* The view [v] bound where [l] reads it. *)
  let bind l = if l = [] then "_" else "v"

  let pp_op r ppf = function
    | Validate -> Fmt.pf ppf "(fun b o -> M.validate b ~off:o)"
    | Decode ->
        Fmt.pf ppf
          "(fun b o ->@\n\
          \  Result.map (fun r ->@\n\
          \      let out = Bytes.create (M.size r) in@\n\
          \      M.encode r out ~off:0;@\n\
          \      Bytes.to_string out)@\n\
          \    (M.decode b ~off:o))"
    | Encode ->
        Fmt.pf ppf
          "(fun s b o ->@\n\
          \  let r = Result.get_ok (M.decode (Bytes.of_string s) ~off:0) in@\n\
          \  M.encode r b ~off:o)"
    | Check ->
        let shown = shown r in
        Fmt.pf ppf
          "([ %a ],@\n\
          \ fun b o ->@\n\
          \  match M.check b ~off:o with@\n\
          \  | Ok %s -> (true, [ %a ])@\n\
          \  | Error _ -> (false, []))"
          pp_names
          (List.map (fun f -> f.name) shown)
          (bind shown)
          Fmt.(list ~sep:(any "; ") pp_access)
          shown
    | View ->
        Fmt.pf ppf
          "(fun b o ->@\n\
          \  match M.check b ~off:o with@\n\
          \  | Ok %s -> Some (fun () -> %a ())@\n\
          \  | Error _ -> None)"
          (bind r.fields)
          Fmt.(list ~sep:nop pp_read)
          r.fields
    | Set ->
        Fmt.pf ppf
          "([ %a ],@\n\
          \ fun s b o ->@\n\
          \  match (M.check (Bytes.of_string s) ~off:0, M.check b ~off:o) with@\n\
          \  | Error e, _ | _, Error e -> raise (Diff_ocaml.Refused e)@\n\
          \  | Ok src, Ok v -> %a ignore (src, v))"
          pp_names (List.map fst r.setters)
          Fmt.(
            list ~sep:nop (fun ppf (_, acc) ->
                pf ppf "M.set_%s v (M.%s src);@ " acc acc))
          r.setters

  let pp ppf r =
    Fmt.pf ppf
      "(let reads, checked = %a@\n\
       and setters, set = %a in@\n\
       {@\n\
      \  Diff_ocaml.decode = %a;@\n\
      \  validate = %a;@\n\
      \  encode = %a;@\n\
      \  reads;@\n\
      \  checked;@\n\
      \  view = %a;@\n\
      \  setters;@\n\
      \  set;@\n\
       })"
      (pp_op r) Check (pp_op r) Set (pp_op r) Decode (pp_op r) Validate
      (pp_op r) Encode (pp_op r) View
end

(* {1 Rust}

   The crate of a Rust form: its C library, the [Out] of a field and the
   [errors!] of a module, then [wire_rs_call], which runs one operation of one
   case [g<id>::call]. *)

let rust_prelude =
  {|// Generated by test/diff/gen_rust.exe or test/next/gen.exe. The C entry
// point of a Rust form of the differential fuzzer.

#![no_std]
#![allow(dead_code, unused_variables, unused_mut, unused_imports, unreachable_patterns, non_snake_case, non_camel_case_types)]

extern "C" {
    fn abort() -> !;
    fn write(fd: i32, buf: *const u8, n: usize) -> isize;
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

// The call [wire_rs_call] runs: its arguments and its input, which a panic
// names.
static ARGS: core::sync::atomic::AtomicPtr<i64> = core::sync::atomic::AtomicPtr::new(core::ptr::null_mut());
static NARGS: core::sync::atomic::AtomicUsize = core::sync::atomic::AtomicUsize::new(0);
static INPUT: core::sync::atomic::AtomicPtr<u8> = core::sync::atomic::AtomicPtr::new(core::ptr::null_mut());
static LEN: core::sync::atomic::AtomicUsize = core::sync::atomic::AtomicUsize::new(0);

struct Stderr;

impl core::fmt::Write for Stderr {
    fn write_str(&mut self, s: &str) -> core::fmt::Result {
        unsafe { write(2, s.as_ptr(), s.len()) };
        Ok(())
    }
}

// A module that panics fails the test: the crate cannot unwind, so the
// panic names the codec, the operation and the input on stderr, as a
// mismatch does, then aborts.
#[panic_handler]
fn panic(info: &core::panic::PanicInfo) -> ! {
    use core::fmt::Write;
    use core::sync::atomic::Ordering::Relaxed;
    let mut e = Stderr;
    let (args, nargs) = (ARGS.load(Relaxed), NARGS.load(Relaxed));
    if !args.is_null() && nargs >= 4 {
        let a = unsafe { core::slice::from_raw_parts(args, nargs) };
        let input = unsafe { core::slice::from_raw_parts(INPUT.load(Relaxed), LEN.load(Relaxed)) };
        let op = match a[0] {
            0 => "validate",
            1 => "decode",
            2 => "encode",
            3 => "set",
            4 => "check",
            _ => "fold",
        };
        let _ = write!(e, "{}: {} (operation {}) at offset {} panics on \"", label(a[1]), op, a[0], a[3]);
        for b in input {
            let _ = write!(e, "\\x{:02x}", b);
        }
        let _ = writeln!(e, "\"");
    }
    let _ = writeln!(e, "{}", info);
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

(* The fold of the module [super::<name>], the [i]-th of its codec, handing
   out [ls]: operation 5 on the frame of [len] bytes at [off], 6 over the
   slots of a stride of those bytes, 7 over the index of the arguments, 10
   over the records back to back in those bytes. Each writes a record's flag
   and its outputs, or 0 for a refused one, and answers the records it
   folded, or -1 for bounds or a stride it refuses; 10 answers [-2 - k] for
   an error after [k] records, which it writes from the cell [a[5]] with the
   [err] of the module [name], since a module of today's form has its own
   [Error]. Operations 15, 16, 17 and 20 are the same through [for_each], its
   count in a cell. *)
let pp_rust_fold ppf i (name, ls) =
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

let pp_rust_dispatch ppf cases =
  let rust_string l =
    String.concat ""
      (List.map
         (function
           | ('"' | '\\') as c -> Fmt.str "\\%c" c
           | c when c < ' ' || c > '~' -> Fmt.str "\\x%02x" (Char.code c)
           | c -> String.make 1 c)
         (List.of_seq (String.to_seq l)))
  in
  Fmt.pf ppf "// The label of each case, which a panic names.@\n";
  Fmt.pf ppf "fn label(id: i64) -> &'static str {@\n    match id {@\n";
  List.iter
    (fun (id, l) -> Fmt.pf ppf "        %d => \"%s\",@\n" id (rust_string l))
    cases;
  Fmt.pf ppf "        _ => \"no case\",@\n    }@\n}@\n@\n";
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
    \    use core::sync::atomic::Ordering::Relaxed;@\n\
    \    ARGS.store(args as *mut i64, Relaxed);@\n\
    \    NARGS.store(nargs, Relaxed);@\n\
    \    INPUT.store(buf as *mut u8, Relaxed);@\n\
    \    LEN.store(len, Relaxed);@\n\
    \    let a = core::slice::from_raw_parts(args, nargs);@\n\
    \    let buf = core::slice::from_raw_parts(buf, len);@\n\
    \    let out = core::slice::from_raw_parts_mut(out, out_len);@\n\
    \    let res = core::slice::from_raw_parts_mut(res, nres);@\n\
    \    let txt = core::slice::from_raw_parts_mut(txt, txt_len);@\n\
    \    match a[1] {@\n";
  List.iter
    (fun (id, _) ->
      Fmt.pf ppf "        %d => g%d::call(a, buf, out, res, txt),@\n" id id)
    cases;
  Fmt.pf ppf "        _ => -1,@\n    }@\n}@\n"
