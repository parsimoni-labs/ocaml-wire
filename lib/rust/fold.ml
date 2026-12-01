open Wire.Private
module T = Types
module P = Wire_ocaml.Plan
open Walk

(* {2 The fold}

   A path names a field by the accessor names from the codec down, as
   [Wire_ocaml] reads it. The fold hands [f] its value, an option where the
   field is optional, and one option more through a layer, [None] where the
   innermost optional layer of the path is absent. *)

type arg = {
  value : P.output;
  bit : bool;
  default : string option;
  own : P.output option;
  layered : bool;
  layer : P.output option;
}

(* Each output of [nodes] with the presences of the optional fields around
   it, outermost first. *)
let rec placed around = function
  | [] -> []
  | P.Gate (_, p, _, body) :: rest ->
      placed (around @ [ p ]) body @ placed around rest
  | P.Region (_, _, body) :: rest -> placed around body @ placed around rest
  | P.Prefix (fields, _) :: rest ->
      List.filter_map
        (fun (f : P.field) ->
          Option.map (fun (o : P.output) -> (o.name, (o, f, around))) f.output)
        fields
      @ placed around rest
  | (P.Span _ | P.Test _ | P.Tail _ | P.Elems _ | P.Act _) :: rest ->
      placed around rest

(* A step of a path names a member by its accessor, which [Wire_ocaml] may
   have suffixed with ['_'] for a name of its own module. *)
let unescaped n =
  let k = ref (String.length n) in
  while !k > 0 && n.[!k - 1] = '_' do
    decr k
  done;
  String.sub n 0 !k

(* The output of the scalar body of the case of the casetype or union [m] a
   step of [path] names, by its constructor lower-cased. *)
let case_output ~codec ~path m leaf =
  let arms = match m with Some (P.Choice { arms; _ }) -> arms | _ -> [] in
  match
    List.find_map
      (function
        | (a : P.arm), P.Value { output = Some o; _ }
          when String.lowercase_ascii a.ctor = leaf ->
            Some o.name
        | _ -> None)
      arms
  with
  | Some o -> o
  | None ->
      Fmt.kstr (refuse ~codec)
        "the fold path %S names no case %S with a scalar body" path leaf

let arg ~codec plan (all : P.records) path =
  let refuse fmt = Fmt.kstr (refuse ~codec) fmt in
  let global prefix n = if prefix = "" then n else prefix ^ "_" ^ n in
  let member (r : P.record) step =
    match List.find_opt (fun m -> member_name m = step) r.members with
    | Some m -> Some m
    | None ->
        List.find_opt
          (fun m -> unescaped (member_name m) = unescaped step)
          r.members
  in
  let cased = ref false in
  let rec go prefix (r : P.record) layers = function
    | [] -> refuse "the fold path %S names no field" path
    | [ step; leaf ]
      when match member r step with Some (P.Choice _) -> true | _ -> false ->
        cased := true;
        (global prefix (case_output ~codec ~path (member r step) leaf), layers)
    | [ leaf ] -> (
        match member r leaf with
        | Some (P.Scalar { field = { output = Some o; _ }; _ }) ->
            (global prefix o.name, layers)
        | Some _ -> refuse "the fold path %S names a field no fold reads" path
        | None -> refuse "the fold path %S names no field %S" path leaf)
    | step :: rest -> (
        match member r step with
        | Some (P.Sub { sub = { path = Some p; _ } as sub; presence; _ }) ->
            let layer =
              Option.map (fun (o : P.output) -> global prefix o.name) presence
            in
            go
              (global prefix (String.concat "_" p))
              (record_of_id all sub.codec_id)
              (Option.to_list layer @ layers)
              rest
        | Some _ ->
            refuse "the fold path %S goes through %S, which holds no record"
              path step
        | None -> refuse "the fold path %S names no field %S" path step)
  in
  let steps = String.split_on_char '.' path in
  let name, layers = go "" all.root [] steps in
  let o, f, around =
    match List.assoc_opt name (placed [] (P.nodes plan)) with
    | Some x -> x
    | None -> refuse "the fold path %S names a field no fold reads" path
  in
  let is_layer (g : P.output) = List.mem g.name layers in
  let own =
    match (f.chosen, List.rev around) with
    | Some (_, p), _ -> Some p
    | None, g :: _ when not (is_layer g) -> Some g
    | None, _ -> None
  in
  {
    value = o;
    bit = f.bit;
    default =
      (match (own, f.default) with
      | Some _, Some _ -> Some (field_zero f)
      | _ -> None);
    own;
    layered = (List.length steps > if !cased then 2 else 1);
    layer = List.find_opt is_layer (List.rev around);
  }

let arg_type a =
  let t = if a.bit then "bool" else output_type a.value in
  let t =
    if Option.is_some a.own && Option.is_none a.default then
      Fmt.str "Option<%s>" t
    else t
  in
  if a.layered then Fmt.str "Option<%s>" t else t

let arg_value a =
  let opt p v =
    match p with
    | None -> Fmt.str "Some(%s)" v
    | Some (p : P.output) -> Fmt.str "if %s { Some(%s) } else { None }" p.id v
  in
  let v =
    if a.bit then Fmt.str "(%s != 0)" a.value.id
    else Fmt.str "(%s)" (output_value a.value)
  in
  let v =
    match (a.default, a.own) with
    | Some d, Some (p : P.output) -> Fmt.str "if %s { %s } else { %s }" p.id v d
    | _ -> if Option.is_some a.own then opt a.own v else v
  in
  if a.layered then opt a.layer v else v

(* The outputs the walk of the fold binds: each field's and the presences
   that make it an option, in the plan's order. *)
let outputs plan args =
  let used =
    List.concat_map
      (fun a -> (a.value :: Option.to_list a.own) @ Option.to_list a.layer)
      args
  in
  List.filter
    (fun (o : P.output) -> List.exists (fun (u : P.output) -> u.id = o.id) used)
    (P.outputs plan)

let tuple = function
  | [] -> "()"
  | [ x ] -> Fmt.str "(%s,)" x
  | xs -> Fmt.str "(%s)" (String.concat ", " xs)

(* [fold]: [fold_frame], the walk of one record that answers the fields its
   [f] takes, and the loop over the records as [records] places them, with
   [window_error] the error [validate] answers on a record's window alone.
   A record of constant [size] back to back is one slot of that size each. *)
(* The loop of [fold] over records back to back, a record of [size] bytes or
   one [end_at] ends, each frame's fields bound by [bind] and folded by
   [call]. *)
let back ~size ~bind ~call =
  match size with
  | Some 0 ->
      "            panic!(\"fold: records of no bytes back to back\");\n"
  | Some n ->
      Fmt.str
        "            let mut records = buf.chunks_exact(%d);\n\
        \            for (i, frame) in (&mut records).enumerate() {\n\
        \                match fold_frame(frame) {\n\
        \                    Some(t) => {\n\
        \                        %s\n\
        \                        acc = %s;\n\
        \                    }\n\
        \                    None => return Err((window_error(buf, i * %d, \
         buf.len() - i * %d), acc)),\n\
        \                }\n\
        \            }\n\
        \            let rest = records.remainder().len();\n\
        \            if rest > 0 {\n\
        \                let off = buf.len() - rest;\n\
        \                return Err((window_error(buf, off, rest), acc));\n\
        \            }\n\
        \            Ok(acc)\n"
        n bind call n n
  | None ->
      Fmt.str
        "            let mut off = 0usize;\n\
        \            while off < buf.len() {\n\
        \                match fold_frame(&buf[off..]) {\n\
        \                    Some(t) => {\n\
        \                        %s\n\
        \                        acc = %s;\n\
        \                    }\n\
        \                    None => return Err((window_error(buf, off, \
         buf.len() - off), acc)),\n\
        \                }\n\
        \                match end_at(buf, off as i64).and_then(|e| \
         usize::try_from(e).ok()) {\n\
        \                    Some(next) if next > off => off = next,\n\
        \                    _ => return Ok(acc),\n\
        \                }\n\
        \            }\n\
        \            Ok(acc)\n"
        bind call

(* What a refused frame of [len] bytes at [at] does to the fold: [invalid],
   or the error of its window. *)
let refused_at at len =
  Fmt.str
    "match invalid.as_mut() {\n\
    \                        Some(g) => acc = g(acc),\n\
    \                        None => return Err((window_error(buf, %s, %s), \
     acc)),\n\
    \                    }"
    at len

(* [fold_frame], which checks a frame and answers its fields, of [types], as
   [code] reads them; the error of a refused window; and [Records]. *)
let pp_fold_frame ppf ~types ~code =
  Fmt.pf ppf
    "#[inline(always)]\nfn fold_frame(frame: &[u8]) -> Option<%s> {\n%s}\n\n"
    (tuple types) code

(* The error of a refused window, which a fold and a reduction answer. *)
let pp_window_error ppf =
  Fmt.pf ppf
    "/// The error [`validate`] answers on the `len` bytes at `off` of `buf`\n\
     /// alone, at its offset in `buf`.\n\
     #[cold]\n\
     #[inline(never)]\n\
     fn window_error(buf: &[u8], off: usize, len: usize) -> Error {\n\
    \    if off > buf.len() {\n\
    \        return Error { at: off, field: Path::ROOT, kind: \
     Kind::UnexpectedEof { expected: MIN_SIZE, got: 0 } };\n\
    \    }\n\
    \    let first = off.min(buf.len());\n\
    \    let stop = first.saturating_add(len).min(buf.len());\n\
    \    match validate(&buf[first..stop], 0) {\n\
    \        Err(e) => Error { at: e.at.saturating_add(first), ..e },\n\
    \        Ok(()) => Error { at: off, field: Path::ROOT, kind: \
     Kind::ConstraintFailed { which: Predicate::Where, value: None } },\n\
    \    }\n\
     }\n\n\
     /// Where the records of a [`fold`] or a reduction lie in its buffer.\n\
     #[derive(Clone, Copy, Debug)]\n\
     pub enum Records<'r> {\n\
    \    /// Back to back from offset 0, each where the one before ends, up to\n\
    \    /// the end of the buffer.\n\
    \    BackToBack,\n\
    \    /// In slots of this many bytes, the `i`-th at `i * stride`, over the\n\
    \    /// whole slots of the buffer.\n\
    \    Slots(usize),\n\
    \    /// In frames, the `i`-th the `lens[i]` bytes at `offs[i]`.\n\
    \    Frames(&'r [usize], &'r [usize]),\n\
     }\n\n"

(* The documentation of [fold], over the fields [paths_doc]. *)
let pp_fold_doc ppf paths_doc =
  Fmt.pf ppf
    "/// Checks each record of `buf`, as [`check`] does, and folds `f` over\n\
     /// those that pass, from `init`: `f(acc, x1, ..., xn)`, the fields %s of\n\
     /// the record, read during its check, a field under a layer `None` where\n\
     /// the layer is absent. A record in a slot or a frame is checked in its\n\
     /// window alone.\n\
     ///\n\
     /// A refused record stops the fold with `Err((e, acc))`, `e` the error\n\
     /// [`validate`] answers on its window and `acc` the fold of the records\n\
     /// before it; in slots or frames, with `invalid`, `invalid(acc)` is the\n\
     /// accumulator after a refused record and the fold goes on.\n\
     ///\n\
     /// # Panics\n\
     ///\n\
     /// If the stride of [`Records::Slots`] is 0, if the slices of\n\
     /// [`Records::Frames`] differ in length, and if `invalid` is given with\n\
     /// [`Records::BackToBack`].\n"
    paths_doc

(* The body of the loop over slots or frames: the frame [frame] folded, its
   fields bound by [bind] and folded by [call], or refused as [refused]. *)
let step ~frame ~bind ~call ~refused =
  Fmt.str
    "                match %s {\n\
    \                    Some(t) => {\n\
    \                        %s\n\
    \                        acc = %s;\n\
    \                    }\n\
    \                    None => %s\n\
    \                }\n"
    frame bind call refused

(* [fold], its [f] given the fields [paths_doc] of [types] by [bind] and
   [call], records back to back read by [back]. *)
let pp_fold_fn ppf ~paths_doc ~types ~back ~bind ~call =
  pp_fold_doc ppf paths_doc;
  Fmt.pf ppf
    "#[inline]\n\
     pub fn fold<A, F>(\n\
    \    buf: &[u8],\n\
    \    records: Records<'_>,\n\
    \    init: A,\n\
    \    mut invalid: Option<&mut dyn FnMut(A) -> A>,\n\
    \    mut f: F,\n\
     ) -> Result<A, (Error, A)>\n\
     where\n\
    \    F: FnMut(%s) -> A,\n\
     {\n\
    \    let mut acc = init;\n\
    \    match records {\n\
    \        Records::BackToBack => {\n\
    \            assert!(invalid.is_none(), \"fold: invalid with records back \
     to back\");\n\
     %s        }\n\
    \        Records::Slots(stride) => {\n\
    \            assert!(stride > 0, \"fold: a stride of 0\");\n\
    \            for (i, frame) in buf.chunks_exact(stride).enumerate() {\n\
     %s            }\n\
    \            Ok(acc)\n\
    \        }\n\
    \        Records::Frames(offs, lens) => {\n\
    \            assert!(offs.len() == lens.len(), \"fold: offs and lens \
     differ in length\");\n\
    \            for (&off, &len) in offs.iter().zip(lens) {\n\
     %s            }\n\
    \            Ok(acc)\n\
    \        }\n\
    \    }\n\
     }\n\n"
    (String.concat ", " ("A" :: types))
    back
    (step ~frame:"fold_frame(frame)" ~bind ~call
       ~refused:(refused_at "i * stride" "stride"))
    (step
       ~frame:
         "off.checked_add(len).and_then(|end| \
          buf.get(off..end)).and_then(fold_frame)"
       ~bind ~call ~refused:(refused_at "off" "len"))

(* [for_each], [fold] of [()] whose [f] passes the fields [types] on to the
   caller's: the name of [Iterator::for_each], which calls a closure on each
   item, where an [iter] returns an iterator. Both run the same loops. *)
let pp_for_each ppf ~paths_doc ~types =
  let xs = List.mapi (fun i _ -> Fmt.str "x%d" i) types in
  Fmt.pf ppf
    "/// Checks each record of `buf` as [`fold`] does and calls `f(x1, ..., xn)`\n\
     /// on those that pass, the fields %s of the record: [`fold`] with no\n\
     /// accumulator, through the same loops.\n\
     ///\n\
     /// A refused record stops it with `Err(e)`, `e` the error of [`fold`]; in\n\
     /// slots or frames, with `invalid`, `invalid()` is called for a refused\n\
     /// record and it goes on.\n\
     ///\n\
     /// # Panics\n\
     ///\n\
     /// As [`fold`] does.\n\
     #[inline]\n\
     pub fn for_each<F>(\n\
    \    buf: &[u8],\n\
    \    records: Records<'_>,\n\
    \    invalid: Option<&mut dyn FnMut()>,\n\
    \    mut f: F,\n\
     ) -> Result<(), Error>\n\
     where\n\
    \    F: FnMut(%s),\n\
     {\n\
    \    let mut skip = invalid.map(|g| move |_: ()| g());\n\
    \    let invalid: Option<&mut dyn FnMut(())> = match skip.as_mut() {\n\
    \        Some(g) => Some(g),\n\
    \        None => None,\n\
    \    };\n\
    \    fold(buf, records, (), invalid, |()%s| f(%s)).map_err(|(e, ())| e)\n\
     }\n\n"
    paths_doc (String.concat ", " types)
    (String.concat "" (List.map (( ^ ) ", ") xs))
    (String.concat ", " xs)

let pp_fold ppf ~codec ~size plan all paths =
  let args = List.map (arg ~codec plan all) paths in
  let outputs = outputs plan args in
  let code, _ =
    body ~depth:1 plan outputs ~frame:"frame"
      ~finish:[ Fmt.str "Some(%s)" (tuple (List.map arg_value args)) ]
  in
  let types = List.map arg_type args in
  let xs = List.mapi (fun i _ -> Fmt.str "x%d" i) args in
  let call = Fmt.str "f(%s)" (String.concat ", " ("acc" :: xs)) in
  let bind = Fmt.str "let %s = t;" (tuple xs) in
  let paths_doc =
    match paths with
    | [] -> "no field"
    | ps -> String.concat ", " (List.map (Fmt.str "`%s`") ps)
  in
  pp_fold_frame ppf ~types ~code;
  pp_fold_fn ppf ~paths_doc ~types ~bind ~call ~back:(back ~size ~bind ~call);
  pp_for_each ppf ~paths_doc ~types
