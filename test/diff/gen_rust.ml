(* Writes the Rust backend of the differential fuzzer into the directory named
   first: the modules [Wire_rust.make] generates for each codec of
   [Diff_backend.codecs], and [lib.rs], which builds them into one [no_std]
   static library whose C entry point [wire_rs_call] runs one operation of one
   codec's modules. Writes [rust_index.ml] in the current directory: each
   codec's number, outputs and shape, and the refused codecs with their
   reasons. *)

module P = Wire_ocaml.Plan
module V = Wire_gen.Records

let write file s =
  let oc = open_out_bin file in
  output_string oc s;
  close_out oc

let ident = Wire.Private.Names.rust_ident

(* Each field name of [r] with its label, {!Wire.Private.Names.labels}. *)
let labels (r : V.record) =
  let names =
    List.map (fun (Wire.Private.Types.Field f) -> f.field_name) r.struct_.fields
  in
  List.filter_map
    (function Some n, Some l -> Some (n, l) | _ -> None)
    (List.combine names (Wire.Private.Names.labels names))

(* The codec name of the field of [r] whose OCaml label is [label]. *)
let name_of r label =
  List.find_map (fun (n, l) -> if l = label then Some n else None) (labels r)
  |> Option.get

(* The Rust name of the field [n] of [r], as {!Wire_rust} documents: [ident n],
   or [ident] of its label where an earlier field's name lower-cases alike. *)
let rust_name r n =
  match List.assoc_opt n (labels r) with
  | Some l when l <> Wire.Private.Names.ocaml_label n -> ident l
  | _ -> ident n

(* The Rust accessor of [m], named after its field as {!Wire_rust} documents:
   [rust_name r n] for the field [n]. *)
let accessor (r : V.record) (m : V.member) =
  match m with
  | Scalar { field; _ } -> rust_name r field.name
  | Bytes { label; _ } | Elements { label; _ } -> rust_name r (name_of r label)
  | Sub { sub; _ } -> rust_name r (name_of r (List.hd (Option.get sub.path)))
  | Choice { switch; _ } ->
      rust_name r (name_of r (List.hd (Option.get switch.path)))
  | Result { field; _ } -> ident field.name

(* The Rust accessor of the view a record field holds, the method the Rust
   module names the OCaml [sub_<name>]. *)
let sub_accessor (m : V.member) =
  match m with
  | Sub { name; _ } -> V.rust_member (V.sub_name name)
  | _ -> invalid_arg "sub_accessor: not a record field"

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
  reduce : bool;
      (** Its module of every field has the function [reduce] of
          [Diff_ocaml.reduction]. *)
}

(* The outputs of the bytes or the elements [g]: their length and sum. *)
let tail_names g = [ g ^ "_len"; g ^ "_sum" ]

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
            | V.Scalar { field; presence = None; _ } when is_int field ->
                Fmt.kstr Option.some "%s.%s() as i64" x
                  (rust_name sr field.name)
            | V.Scalar { field; presence = Some _; _ } when is_int field ->
                Fmt.kstr Option.some "%s.%s().map_or(0, |y| y as i64)" x
                  (rust_name sr field.name)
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

(* The outputs of a record's views, named as [Wire_ocaml.outputs] names them,
   each read through the accessors into [res] by its index in [full]: an
   absent record reads 0 for each of its outputs, and a mandatory one whose
   check fails a value no reference states. *)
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
  let present prefix =
    Option.fold ~none:[] ~some:(fun (o : P.output) -> [ global prefix o.name ])
  in
  let rec outputs prefix (r : V.record) =
    List.concat_map
      (function
        | V.Scalar { field; presence; _ } ->
            present prefix presence
            @ [ global prefix (Option.get field.output).name ]
        | V.Bytes { label; at = Sized (P.Tail _); presence; _ } ->
            present prefix presence @ tail_names (global prefix label)
        | V.Elements { label; node = P.Elems e; presence; _ }
          when Option.is_some (element_int all e "x") ->
            present prefix presence @ tail_names (global prefix label)
        | V.Bytes { presence; _ } | V.Elements { presence; _ } ->
            present prefix presence
        | V.Result _ -> []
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
  (* The length and the sum [sum] of [t], the value [x] of the bytes or the
     elements [g], or 0 for both where an optional field's [x] is [None]. *)
  let optional ~prefix ~presence ~g x sum =
    let set () =
      pr "res[%d] = t.len() as i64;" (idx (g ^ "_len"));
      pr "res[%d] = %s;" (idx (g ^ "_sum")) sum
    in
    match presence with
    | None ->
        pr "let t = %s;" x;
        set ()
    | Some (p : P.output) ->
        let p = idx (global prefix p.name) in
        pr "match %s {" x;
        pr "Some(t) => {";
        pr "res[%d] = 1;" p;
        set ();
        pr "}";
        pr "None => { res[%d] = 0; res[%d] = 0; res[%d] = 0; }" p
          (idx (g ^ "_len"))
          (idx (g ^ "_sum"));
        pr "}"
  in
  (* The presence of the optional field [m] whose value no output states. *)
  let is_some ~prefix ~var r m =
    Option.iter (fun (p : P.output) ->
        pr "res[%d] = %s.%s().is_some() as i64;"
          (idx (global prefix p.name))
          var (accessor r m))
  in
  let rec view ~var ~path prefix (r : V.record) =
    List.iter
      (function
        | V.Scalar { field; presence = None; _ } as m ->
            pr "res[%d] = Out::out(%s.%s());"
              (idx (global prefix (Option.get field.output).name))
              var (accessor r m)
        | V.Scalar { field; presence = Some p; _ } as m ->
            (* The option [View.get] answers: its presence and its value, 0
               where it is absent. *)
            let o = idx (global prefix (Option.get field.output).name)
            and p = idx (global prefix p.name) in
            pr "match %s.%s() {" var (accessor r m);
            pr "Some(x) => { res[%d] = 1; res[%d] = Out::out(x); }" p o;
            pr "None => { res[%d] = 0; res[%d] = 0; }" p o;
            pr "}"
        | V.Bytes { label; at = Sized (P.Tail _); presence; _ } as m ->
            (* What [Diff_ocaml.tail_outputs] states for its bytes. *)
            let g = global prefix label in
            optional ~prefix ~presence ~g
              (Fmt.str "%s.%s()" var (accessor r m))
              "t.iter().fold(0i64, |a, &b| (a * 31 + b as i64) & 0x3fff_ffff)"
        | V.Elements { label; node = P.Elems e; presence; _ } as m -> (
            (* What [Diff_codecs.elements_outputs] states for its elements. *)
            match element_int all e "x" with
            | None -> is_some ~prefix ~var r m presence
            | Some int ->
                let g = global prefix label in
                optional ~prefix ~presence ~g
                  (Fmt.str "%s.%s()" var (accessor r m))
                  (Fmt.str
                     "t.iter().fold(0i64, |a, x| (a * 31 + %s) & 0x3fff_ffff)"
                     int))
        | V.Result { field; _ } as m ->
            pr "res[%d] = Out::out(%s.%s());"
              (idx (Diff_codecs.param_output field.name))
              var (accessor r m)
        | (V.Bytes { presence; _ } | V.Elements { presence; _ }) as m ->
            is_some ~prefix ~var r m presence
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
            pr "let k = %s.%s();" var (sub_accessor m);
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
   generator takes it, and with the function [reduce] of [reduction] where the
   generator takes it. *)
let module_of ?reduction ~name c ls =
  let make reduces paths =
    Wire_rust.make ~name ~folds:[ Wire_gen.fold_paths paths ] ~reduces c
  in
  let ls = Fold_paths.accepted (make []) ls in
  let paths = List.map (fun (l : Fold_paths.leaf) -> l.path) ls in
  match reduction with
  | None -> (ls, make [] paths, false)
  | Some tree -> (
      let (Diff_ocaml.R (r, _)) = Diff_ocaml.reduction_of tree in
      match make [ Wire_gen.reduce r ] paths with
      | m -> (ls, m, true)
      | exception Invalid_argument _ -> (ls, make [] paths, false))

(* Each codec [Wire_rust.make] takes, as case [id], or its refusal. *)
let case ~group ~structured ~id label c =
  let all = V.make c in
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
        let reduction =
          if fold = "full" then Diff_ocaml.reduction c else None
        in
        let ls, m, reduce = module_of ?reduction ~name c ls in
        (fold, name, ls, m, reduce))
      modules
  in
  let fold_outputs fold =
    List.find_map
      (fun (f, _, ls, _, _) ->
        if f = fold then Some (Fold_paths.outputs ls) else None)
      modules
    |> Option.get
  in
  let settable =
    List.map
      (fun (_, (f : P.field)) ->
        let n = rust_name all.root f.name in
        (n, "set_" ^ n))
      (V.settable all.root)
  in
  let fixed = Option.is_some (Wire.Codec.fixed_size c) in
  {
    group;
    label;
    id;
    srcs =
      List.map (fun (_, name, _, m, _) -> (name, Wire_rust.to_rs m)) modules;
    outputs;
    full = fold_outputs "full";
    selected = fold_outputs "selected";
    folds = List.map (fun (_, name, ls, _, _) -> (name, ls)) modules;
    checks = structured;
    fixed;
    settable;
    setters = List.map (fun (_, (f : P.field)) -> f.name) (V.settable all.root);
    names =
      List.filter_map
        (function
          | V.Scalar { name; field; _ } -> Some (name, field.name) | _ -> None)
        all.root.members;
    view = view_glue all outputs;
    reduce = List.exists (fun (_, _, _, _, reduce) -> reduce) modules;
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

(* Op 8, of [Schemas.checked] alone, whose records break its constraints:
   the record its accessors read with no check, from a view the crate
   builds, its head the bytes [buf] starts with or zeros, then encoded. *)
let raw c =
  if c.label <> "checked" then ""
  else
    let fields =
      List.map (fun (_, n) -> Fmt.str "%s: v.%s()" (ident n) (ident n)) c.names
    in
    Fmt.str
      "            8 => {\n\
      \                let v = m::View { buf, off: 0, head: \
       buf.first_chunk().unwrap_or(&[0; _]) };\n\
      \                let r = m::Record { %s };\n\
      \                match m::encode(&r, out, off) { Ok(()) => 0, Err(e) => \
       err(e, res, txt) }\n\
      \            }\n"
      (String.concat ", " fields)

(* Op 9, of a case whose module of every field has a reduction: the
   reduction of the records of [buf], back to back or in the slots of [a[5]]
   bytes, its leaves in the first cells and the error that stops it from the
   cell [a[6]]. Where [a[4]] is 1, it goes on at byte [a[3]] from the value of
   the bytes before. *)
let reduce c =
  if not c.reduce then ""
  else
    "            9 => {\n\
    \                let records = || if a[5] == 0 { m::Records::BackToBack } \
     else { m::Records::Slots(a[5] as usize) };\n\
    \                let r = if a[4] == 0 { m::reduce(buf, records(), None) } \
     else {\n\
    \                    let n = a[3] as usize;\n\
    \                    match m::reduce(&buf[..n], records(), None) {\n\
    \                        Ok(v) => m::reduce(&buf[n..], records(), Some(v))\n\
    \                            .map_err(|(mut e, v)| { e.at += n; (e, v) }),\n\
    \                        refused => refused,\n\
    \                    }\n\
    \                };\n\
    \                let tail = a[6] as usize;\n\
    \                match r {\n\
    \                    Ok(v) => { v.flat(res, 0); 0 }\n\
    \                    Err((e, v)) => { v.flat(res, 0); err(e, &mut \
     res[tail..], txt) }\n\
    \                }\n\
    \            }\n"

let pp_case ppf c =
  let raw = raw c ^ reduce c in
  let m = Fmt.str "c%d" c.id in
  List.iter
    (fun (name, _) ->
      Fmt.pf ppf "#[path = \"%s.rs\"]@\nmod %s;@\n@\n" name name)
    c.srcs;
  Fmt.pf ppf
    "mod g%d {@\n\
    \    use super::%s as m;@\n\
    \    use super::{Flat, Out, ABSENT};@\n\
     @\n"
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
    \            0 => match m::validate(buf, off%s) { Ok(()) => 0, Err(e) => \
     err(e, res, txt) },@\n\
    \            1 => match m::decode(buf, off%s) {@\n\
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
    \            2 => match m::decode(buf, 0%s) {@\n\
    \                Ok(r) => match m::encode(&r, out, off) { Ok(()) => 0, \
     Err(e) => err(e, res, txt) },@\n\
    \                Err(e) => 200 + err(e, res, txt),@\n\
    \            },@\n\
    \            3 => match m::decode(buf, 0%s) {@\n\
    \                Ok(_) => {@\n\
    \                    let k = m::check(buf, 0%s);@\n\
    \                    if k.is_ok() {@\n\
    \                        let v = k.get();@\n"
    (if c.fixed then "" else ", buf.len().saturating_sub(off)")
    (if c.fixed then "" else ", buf.len().saturating_sub(off)")
    (if c.fixed then "" else ", buf.len()")
    (if c.fixed then "" else ", buf.len()")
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
     %s            4 => {@\n\
    \                if neg { return 0; }@\n\
    \                let c = %s;@\n\
    \                if c.is_ok() {@\n\
    \                    let v = c.get();@\n\
     %s                    1@\n\
    \                } else {@\n\
    \                    0@\n\
    \                }@\n\
    \            }@\n"
    raw check c.view;
  Fmt.pf ppf "            _ => match sel {@\n";
  List.iteri (Diff_glue.pp_rust_fold ppf) c.folds;
  Fmt.pf ppf
    "                _ => -1,@\n            },@\n        }@\n    }@\n}@\n@\n"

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
               = %a; checks = %b; fixed = %b; setters = %a; names = %a; reduce \
               = %b });@\n"
              c.label c.id strings c.outputs strings c.full strings c.selected
              c.checks c.fixed strings c.setters
              Fmt.(
                brackets
                  (list ~sep:(any "; ") (fun ppf (a, b) ->
                       pf ppf "(%S, %S)" a b)))
              c.names c.reduce)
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
          match Wire_rust.make (Fuzz_gen.codec g) with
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
  Fmt.pf ppf "%s@\n" Diff_glue.rust_prelude;
  List.iter (pp_case ppf) cases;
  Diff_glue.pp_rust_dispatch ppf (List.map (fun c -> (c.id, c.label)) cases);
  Fmt.flush ppf ();
  write (Filename.concat dir "lib.rs") (Buffer.contents lib);
  let idx = Buffer.create 65536 in
  let ppf = Format.formatter_of_buffer idx in
  pp_index ppf ~cases ~refused:fixed_refused ~scan_refused:refused;
  Fmt.flush ppf ();
  write "rust_index.ml" (Buffer.contents idx)
