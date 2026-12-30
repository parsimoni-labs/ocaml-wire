(* Writes the generated module of every codec of [Diff_ocaml.scan_codecs]
   that [Wire_ocaml] takes, wrapped in the glue that hands it to [Diff_ocaml],
   the refused codecs with their reasons, then the scanners. The first file
   named is the index and the others are the shards, each compiled on its own.
   [--oxcaml] targets OxCaml, and [--simd] with it gives each scanner the SIMD
   lanes of its reduction where the generator takes them. *)

open Wire.Private
module T = Types
module P = Wire_ocaml.Plan
module V = Wire_gen.Records

let target =
  if Array.exists (String.equal "--oxcaml") Sys.argv then `OxCaml else `OCaml

let simd = target = `OxCaml && Array.exists (String.equal "--simd") Sys.argv

(* The module generated from [c] under its interface. *)
let pp_case ppf (label, c, (src, intf)) =
  Fmt.pf ppf
    "let %s : Fuzz_gen.packed -> Diff_ocaml.t = function@\n\
    \  | Fuzz_gen.Pack _ ->@\n\
    \  let module M : sig@\n\
     %s@\n\
    \  end = struct@\n\
     %s@\n\
    \  end in@\n\
    \  %a@\n\
     @\n"
    label intf src Diff_glue.Record.pp (Diff_glue.Record.make c)

open Diff_glue

(* {1 Scanners}

   A scanner is a module generated with a fold of some of the codec's integer
   fields, handed to [Diff_ocaml] through that fold. *)

(* The function [iter] of [ls] calls: it conses each record's outputs onto
   the reference [acc], as the visitor of the fold does onto its
   accumulator. *)
let pp_iterator ppf ls =
  let xs = List.mapi (fun i l -> (l, Fmt.str "x%d" i)) ls in
  Fmt.pf ppf "(fun%s -> acc := Some (List.concat [ %s ]) :: !acc)"
    (String.concat ""
       (List.map
          (fun ((l : Fold_paths.leaf), x) -> Fmt.str " ~%s:%s" l.label x)
          xs))
    (String.concat "; " (List.map (fun (l, x) -> leaf_outputs l x) xs))

(* The scanner of the module [m] through its [iter], which hands out [ls]:
   the records the fold walks, collected in a reference. The iter of no field
   calls [f] on no record, so the records come from the fold, and its result
   must be the fold's, its error included. *)
let pp_iter_backend ppf ~m ls =
  let run =
    match ls with
    | [] ->
        Fmt.str
          "(fun k j -> match k ~f:() ~invalid:(fun () -> ()), j ~f:(fun acc -> \
           Some [] :: acc) ~invalid:(fun acc -> None :: acc) with Ok (), Ok l \
           -> (Ok (), List.rev l) | Error e, Error (e', l) when \
           Wire.Error.equal e e' -> (Error e, List.rev l) | _ -> failwith \
           \"%s.iter: not the fold's answer\")"
          m
    | _ ->
        Fmt.str
          "(fun k _ -> let acc = ref [] in let f = %a and invalid () = acc := \
           None :: !acc in let r = k ~f ~invalid in (r, List.rev !acc))"
          pp_iterator ls
  in
  let call how = Fmt.str "%s.iter %s ~invalid ~f" m how
  and fold how = Fmt.str "%s.fold %s ~invalid ~init:[] ~f" m how in
  let both how =
    Fmt.str "(fun ~f ~invalid -> %s) (fun ~f ~invalid -> %s)" (call how)
      (fold how)
  in
  Fmt.pf ppf
    "(let run = %s in@\n\
     { Diff_ocaml.scan_name = %S; scan_fields = [%a];@\n\
     scan = (fun b o n -> match run %s with Ok (), [ v ] -> v | _ -> failwith \
     \"iter\");@\n\
     scan_batch = Some (fun b o n stride -> if o < 0 || n < 0 || o > \
     Bytes.length b - n || stride <= 0 then None else match run %s with Ok (), \
     l -> Some l | Error _, _ -> None);@\n\
     scan_index = Some (fun b offs lens -> match run %s with Ok (), l -> l | \
     Error _, _ -> failwith \"index\");@\n\
     scan_back = Some (fun b -> match run (fun ~f ~invalid:_ -> %s.iter b ~f) \
     (fun ~f ~invalid:_ -> %s.fold b ~init:[] ~f) with Ok (), l -> (l, None) | \
     Error e, l -> (l, Some e));@\n\
     scan_reduce = None });@\n"
    run (m ^ " iter")
    Fmt.(list ~sep:(any "; ") (fun ppf n -> pf ppf "%S" n))
    (Fold_paths.outputs ls)
    (both "b ~offs:[| o |] ~lens:[| n |]")
    (both "(Bytes.sub b o n) ~stride")
    (both "b ~offs ~lens") m m

(* [fold] of the module [m] of [ls] on one frame, its outputs. *)
let pp_full ~m ppf ls =
  Fmt.pf ppf
    "(fun b o n -> match %s.fold b ~offs:[| o |] ~lens:[| n |] ~invalid:(fun \
     acc -> None :: acc) ~init:[] ~f:%a with Ok [ v ] -> v | _ -> failwith \
     \"fold\")"
    m pp_visitor ls

(* The outputs of [view], each [fill]. *)
let rec view_zeros ~fill (view : Wire_ocaml.Views.t) =
  Fmt.str "List.concat [%s]"
    (String.concat "; "
       (List.map
          (function
            | Wire_ocaml.Views.Int { output; presence; _ }
            | Num { output; presence; _ } ->
                Fmt.str "[ %s ]"
                  (String.concat "; "
                     (List.map
                        (fun o -> Fmt.str "(%S, %s)" o fill)
                        (Option.to_list presence @ [ output ])))
            | Bytes { presence; _ }
            | Uint { presence; _ }
            | Elements { presence; _ } ->
                Option.fold ~none:"[]"
                  ~some:(fun p -> Fmt.str "[ (%S, %s) ]" p fill)
                  presence
            | Record { presence; view; _ } ->
                (match presence with
                  | Some p -> Fmt.str "[ (%S, %s) ]" p fill ^ " @ "
                  | None -> "")
                ^ view_zeros ~fill view
            | Cases { arms; _ } ->
                Fmt.str "List.concat [%s]"
                  (String.concat "; " (List.map (case_zeros ~fill) arms)))
          view.members))

(* The outputs of the case [a], each [fill]. *)
and case_zeros ~fill (a : Wire_ocaml.Views.case) =
  Fmt.str "([ (%S, %s) ] @@ %s)" a.present fill
    (match a.body with
    | None -> "[]"
    | Some m ->
        view_zeros ~fill
          { Wire_ocaml.Views.module_name = None; members = [ m ] })

(* The outputs of the scalar accessor [name] in the module [path], [conv]
   its value: an optional field's option, as [View.get] answers it, gives its
   presence and its value, 0 where it is absent. *)
let scalar_outputs ~path ~name ~output ~presence conv =
  match presence with
  | None -> Fmt.str "[ (%S, %s (%s.%s v)) ]" output conv path name
  | Some p ->
      Fmt.str
        "(match %s.%s v with Some x -> [ (%S, 1); (%S, %s x) ] | None -> [ \
         (%S, 0); (%S, 0) ])"
        path name p output conv p output

(* The outputs the views of [view] hand out, in the module [path] of the
   scanner [m], from the view [v]: a record that is absent hands out 0 for
   each of its outputs, and a mandatory one that is not placed [min_int],
   which no reference states. *)
let rec view_outputs ~m ~path (view : Wire_ocaml.Views.t) =
  Fmt.str "(List.concat [%s])"
    (String.concat "; " (List.map (view_member ~m ~path) view.members))

and view_member ~m ~path = function
  | Wire_ocaml.Views.Int { name; output; carrier; presence } ->
      scalar_outputs ~path ~name ~output ~presence
        (match carrier with Some m -> m ^ ".to_int" | None -> "Fun.id")
  | Num { name; output; bits; presence } ->
      Fmt.kstr
        (scalar_outputs ~path ~name ~output ~presence)
        "(fun x -> Int64.to_int (%s x))" bits
  | Bytes { name; presence; _ }
  | Uint { name; presence }
  | Elements { name; presence } ->
      Option.fold ~none:"[]"
        ~some:(fun p ->
          Fmt.str "[ (%S, Bool.to_int (Option.is_some (%s.%s v))) ]" p path name)
        presence
  | Cases { name; module_name = md; arms } ->
      (* The case the tag selects hands out its presence and its body, each
         other case 0 for both. *)
      let arm (a : Wire_ocaml.Views.case) =
        let others =
          List.filter_map
            (fun (b : Wire_ocaml.Views.case) ->
              if b.ctor = a.ctor then None else Some (case_zeros ~fill:"0" b))
            arms
        in
        let tag = if Option.is_none a.tag then "_, " else "" in
        let pat, own =
          match a.body with
          | None -> ((if a.tag = None then "_" else ""), "[]")
          | Some (Wire_ocaml.Views.Record { view; _ }) ->
              ( tag ^ "v",
                view_outputs ~m
                  ~path:(m ^ "." ^ Option.get view.module_name)
                  view )
          | Some (Wire_ocaml.Views.Int { output; carrier; _ }) ->
              ( tag ^ "x",
                Fmt.str "[ (%S, %s x) ]" output
                  (match carrier with
                  | Some "Bool" -> "Bool.to_int"
                  | Some c -> c ^ ".to_int"
                  | None -> "Fun.id") )
          | Some (Num { output; bits; _ }) ->
              (tag ^ "x", Fmt.str "[ (%S, Int64.to_int (%s x)) ]" output bits)
          | Some _ -> (tag ^ "_", "[]")
        in
        let pat = if pat = "" then "" else "(" ^ pat ^ ")" in
        Fmt.str "| Some (%s.%s.%s%s) -> List.concat [ [ (%S, 1) ]; %s; %s ]" m
          md a.ctor
          (if pat = "" then "" else " " ^ pat)
          a.present own
          (String.concat "; " ("[]" :: others))
      in
      Fmt.str "(match %s.%s v with %s | None -> List.concat [%s])" path name
        (String.concat " " (List.map arm arms))
        (String.concat "; " (List.map (case_zeros ~fill:"0") arms))
  | Record { name; presence; view } ->
      let sub = m ^ "." ^ Option.get view.module_name in
      let presence_is n =
        match presence with
        | Some p -> Fmt.str "[ (%S, %d) ]" p n ^ " @ "
        | None -> ""
      in
      let fill = if Option.is_none presence then "min_int" else "0" in
      (* A record of fields of bytes alone hands out nothing of its view. *)
      let read =
        List.exists
          (function
            | Wire_ocaml.Views.Bytes { presence; _ }
            | Uint { presence; _ }
            | Elements { presence; _ } ->
                Option.is_some presence
            | Int _ | Num _ | Record _ | Cases _ -> true)
          view.members
      in
      Fmt.str "(match %s.sub_%s v with Some %s -> %s%s | None -> %s%s)" path
        name
        (if read then "v" else "_")
        (presence_is 1)
        (view_outputs ~m ~path:sub view)
        (presence_is 0) (view_zeros ~fill view)

(* The function from the value of the integer field [f], as its accessor
   answers it, to its [int]; [None] for any other field. *)
let int_of (f : P.field) =
  match f.store with
  | Int { width = (8 | 16) as w; signed; _ } ->
      Fmt.kstr Option.some "Wire_runtime.%sInt%d.to_int"
        (if signed then "S" else "U")
        w
  | Int { signed; _ } ->
      Fmt.kstr Option.some "Wire_runtime.%sInt32.to_int"
        (if signed then "S" else "U")
  | Bits _ -> Some "Fun.id"
  | Bytes _ | Num _ -> None

(* The [int] of an element of [e], in the scanner [m], as
   {!Diff_codecs.elements_outputs} takes it: an integer's value, and for a
   record those of its integer fields mixed; [None] for any other element. *)
let element_int ~m ~all (e : P.elems) =
  match (e.elem, e.body) with
  | Some sub, _ ->
      let sr = List.find (fun (r : V.record) -> r.id = sub.codec_id) all in
      let md = m ^ "." ^ Option.get sr.module_name in
      let ints =
        List.filter_map
          (function
            | V.Scalar { name; field; presence } ->
                Option.map
                  (fun conv ->
                    match presence with
                    | None -> Fmt.str "%s (%s.%s x)" conv md name
                    | Some _ ->
                        Fmt.str "Option.fold ~none:0 ~some:%s (%s.%s x)" conv md
                          name)
                  (int_of field)
            | _ -> None)
          sr.members
      in
      if ints = [] then None
      else
        Fmt.kstr Option.some "(fun x -> Diff_codecs.mix [ %s ])"
          (String.concat "; " ints)
  | None, P.Prefix ([ f ], _) :: _ -> int_of f
  | None, _ -> None

(* The outputs [read] gives of the value [x] of the bytes or the elements
   [g], none of them where an optional field's [x] is [None]. *)
let optional_outputs g presence x read =
  match presence with
  | None -> Fmt.str "(%s (%s))" read x
  | Some _ ->
      Fmt.str "(match %s with Some x -> %s x | None -> [ (%S, 0); (%S, 0) ])" x
        read (g ^ "_len") (g ^ "_sum")

(* The outputs of [r]'s fields that take the rest of their bytes or end at a
   zero byte, of its arrays and repeats, of the records it holds and of its
   output parameters, named as [Diff_ocaml.tail_outputs] and [Diff_codecs]
   name them, each read from the view [v] in the module [path]. *)
let rec view_tails ~m ~path ~all prefix (r : V.record) =
  let global name = if prefix = "" then name else prefix ^ "_" ^ name in
  let parts =
    List.filter_map
      (function
        | V.Bytes { name; label; at = Sized (P.Tail _); presence; _ } ->
            let g = global label in
            Some
              ( [ g ^ "_len"; g ^ "_sum" ],
                optional_outputs g presence
                  (Fmt.str "%s.%s v" path name)
                  (Fmt.str "Diff_ocaml.tail_outputs %S" g) )
        | V.Elements { name; label; node = P.Elems e; presence; _ } ->
            let g = global label in
            Option.map
              (fun conv ->
                ( [ g ^ "_len"; g ^ "_sum" ],
                  optional_outputs g presence
                    (Fmt.str "%s.%s v" path name)
                    (Fmt.str
                       "(fun l -> Diff_codecs.elements_outputs %S (List.map %s \
                        l))"
                       g conv) ))
              (element_int ~m ~all e)
        | V.Result { name; field } ->
            let g = Diff_codecs.param_output field.name in
            Some
              ( [ g ],
                Fmt.str "[ (%S, %s (%s.%s v)) ]" g
                  (Option.get (int_of field))
                  path name )
        | V.Sub { name; sub; presence } -> (
            let sr =
              List.find (fun (r : V.record) -> r.id = sub.codec_id) all
            in
            let sub_path = m ^ "." ^ Option.get sr.module_name in
            match
              view_tails ~m ~path:sub_path ~all
                (global (String.concat "_" (Option.get sub.path)))
                sr
            with
            | [], _ -> None
            | names, read ->
                let fill = if Option.is_none presence then "min_int" else "0" in
                Some
                  ( names,
                    Fmt.str
                      "(match %s.sub_%s v with Some v -> %s | None -> [%s])"
                      path name read
                      (String.concat "; "
                         (List.map (fun n -> Fmt.str "(%S, %s)" n fill) names))
                  ))
        | _ -> None)
      r.members
  in
  ( List.concat_map fst parts,
    Fmt.str "(List.concat [%s])" (String.concat "; " (List.map snd parts)) )

(* The backend of the views of the module [m], which hands out every output,
   checked against [m]'s fold of [ls] and against the codec [codec]. *)
let pp_view_backend ppf ~m ~codec ~ls c =
  let records = V.make c in
  let tails, read_tails =
    view_tails ~m ~path:m ~all:records.records "" records.root
  in
  let fields = List.map fst (Wire_ocaml.outputs c) @ tails in
  let wrap, codec = codec in
  (* A codec of constant size is checked at an offset, as View.check checks
     it: on the frame's own bytes. *)
  let frame, check =
    match Wire.Codec.fixed_size c with
    | None -> ("", Fmt.str "%s.check b ~off:o ~len:n" m)
    | Some _ ->
        ( "if o < 0 || n < 0 || n > Bytes.length b - o then None else let b = \
           Bytes.sub b o n in ",
          Fmt.str "%s.check b ~off:0" m )
  in
  Fmt.pf ppf
    "%s Diff_ocaml.view_scan ~name:%S ~codec:%s ~fields:[%a] ~full:%a (fun b o \
     n -> %smatch %s with Ok %s -> Some %s | Error _ -> None));@\n"
    wrap (m ^ " views") codec
    Fmt.(list ~sep:(any "; ") (fun ppf n -> pf ppf "%S" n))
    fields (pp_full ~m) ls frame check
    (if
       tails = []
       && List.for_all
            (function
              | Wire_ocaml.Views.Bytes { presence = None; _ }
              | Elements { presence = None; _ } ->
                  true
              | _ -> false)
            (Wire_ocaml.Views.make c).members
     then "_"
     else "v")
    (if tails = [] then view_outputs ~m ~path:m (Wire_ocaml.Views.make c)
     else
       Fmt.str "(%s @@ %s)"
         (view_outputs ~m ~path:m (Wire_ocaml.Views.make c))
         read_tails)

(* Whether the module holds a fixed record's members, which the record
   glue reads: its [encode] is its [write]. Without them its values go through
   the walk. *)
let has_record src =
  let sub = " ~off = write buf ~off " in
  let n = String.length sub in
  let rec go i =
    i + n <= String.length src
    && (String.equal (String.sub src i n) sub || go (i + 1))
  in
  go 0

(* The test, from the record [r] the module [m] decodes at [o] in [b], that
   the accessor of each field of [c] that holds a record copies the record
   [decode] gives it, as [View.get] copies the one [Codec.decode] gives. *)
let held_copies ~m c =
  let held = function
    | V.Sub { name; sub = { path = Some [ l ]; _ }; presence } ->
        Fmt.kstr Option.some
          "(match %s.check b ~off:o with Ok v when compare (%s.%s v) (%s) <> 0 \
           -> failwith %S | _ -> ()); "
          m m name
          (if Option.is_none presence then "Some r." ^ l else "r." ^ l)
          (Fmt.str "%s.%s: not the record decode gives" m name)
    | _ -> None
  in
  String.concat "" (List.filter_map held (V.make c).root.members)

(* The backend of the values of the module [m], when its codec's record holds
   more than named scalars at constant offsets. *)
let pp_values_backend ppf ~m ~codec ~ls c =
  if not (has_record Wire_ocaml.(to_ml (make ~target:`OCaml c))) then begin
    let wrap, codec = codec in
    Fmt.pf ppf
      "%s Diff_ocaml.values_scan ~name:%S ~codec:%s ~fields:[%a] ~full:%a { \
       Diff_ocaml.decode = (fun b o -> match %s.decode b ~off:o with Error e \
       -> Error e | Ok r -> %slet out = Bytes.create (%s.size r) in %s.encode \
       r out ~off:0; Ok (Bytes.to_string out)); validate = (fun b o -> \
       Result.map ignore (%s.check b ~off:o)) });@\n"
      wrap (m ^ " values") codec
      Fmt.(list ~sep:(any "; ") (fun ppf n -> pf ppf "%S" n))
      (Fold_paths.outputs ls) (pp_full ~m) ls m (held_copies ~m c) m m m
  end

(* Each module [(name, target, selected)] over [c] as its name suffix, whether
   its backends read [codec], the expression that spells [c], and the printer
   of the module and its backends; only the module of every field reads it. *)
let scanners ~codec c modules =
  List.map
    (fun (m, t, selected) ->
      let ls = fold_leaves t c selected in
      let folds =
        [
          Wire_gen.fold_paths
            (List.map (fun (l : Fold_paths.leaf) -> l.path) ls);
        ]
      in
      (* The reduction of the codec, where the generator takes it. *)
      let g, reduce =
        match Diff_ocaml.reduction c with
        | None -> (Wire_ocaml.make ~target:t ~folds c, None)
        | Some tree -> (
            let (Diff_ocaml.R (r, _)) = Diff_ocaml.reduction_of tree in
            let reduces = [ Wire_gen.reduce r ] in
            let lanes () =
              if simd && t = `OxCaml then
                try Some (Wire_ocaml.make ~target:t ~simd ~folds ~reduces c)
                with Invalid_argument _ -> None
              else None
            in
            match
              match lanes () with
              | Some g -> g
              | None -> Wire_ocaml.make ~target:t ~folds ~reduces c
            with
            | g -> (g, Some (Diff_ocaml.show_reduction tree))
            | exception Invalid_argument _ ->
                (Wire_ocaml.make ~target:t ~folds c, None))
      in
      let pp ppf () =
        Fmt.pf ppf
          "let module %s : sig@\n%s@\nend = struct@\n%s@\nend in@\n[@\n" m
          (Wire_ocaml.to_mli g) (Wire_ocaml.to_ml g);
        pp_backend ?reduce ppf ~m ls;
        pp_iter_backend ppf ~m ls;
        if selected = None then begin
          pp_view_backend ppf ~m ~codec ~ls c;
          pp_values_backend ppf ~m ~codec ~ls c
        end;
        Fmt.pf ppf "]@\n"
      in
      (String.lowercase_ascii m, selected = None, pp))
    modules

let every_other c =
  List.map
    (fun (l : Fold_paths.leaf) -> l.path)
    (Fold_paths.every_other (Fold_paths.leaves c))

(* {1 Shards}

   Each case and each scanner module is a top-level value of a shard, and the
   shards are balanced by size. A scanner's modules are separate values since
   the compiler's peak heap follows its largest function, which a shard
   cannot split, more than the size of the file. *)

(* The definition of each scanner module of [c], named after [prefix] and the
   module, whose head is [head]: told whether the module's backends read
   [codec]. *)
let scanner_defs ~prefix ~head ~codec c modules =
  List.map
    (fun (suffix, reads_codec, pp) ->
      let name = Fmt.str "%s_%s" prefix suffix in
      let src = Fmt.str "%a%a@\n" head (name, reads_codec) pp () in
      { name; src })
    (scanners ~codec c modules)

let scan_cases () =
  List.mapi
    (fun i (Diff_codecs.Scan c) ->
      let modules =
        [
          ("Full", target, None);
          ("Selected", target, Some (every_other c.codec));
          ("Checks", target, Some []);
        ]
        @ if target = `OxCaml then [ ("Stock", `OCaml, None) ] else []
      in
      ( c.label,
        scanner_defs ~prefix:(Fmt.str "scan_case_%d" i)
          ~head:(fun ppf (name, _) ->
            Fmt.pf ppf "let %s () : Diff_ocaml.scan_ops list =@\n" name)
          ~codec:
            ( Fmt.str
                "(match List.nth Diff_codecs.scan_cases %d with \
                 Diff_codecs.Scan sc ->"
                i,
              "sc.codec" )
          c.codec modules ))
    Diff_codecs.scan_cases
  @ List.mapi
      (fun i (label, Any c, expr) ->
        ( label,
          scanner_defs ~prefix:(Fmt.str "schema_%d" i)
            ~head:(fun ppf (name, _) ->
              Fmt.pf ppf "let %s () : Diff_ocaml.scan_ops list =@\n" name)
            ~codec:("(", expr) c
            [
              ("Full", target, None);
              ("Selected", target, Some (every_other c));
              ("Checks", target, Some []);
            ] ))
      schemas

let sampled_scanners () =
  let accepted, refused =
    List.partition_map
      (fun (label, (Fuzz_gen.Pack g as p)) ->
        let c = Fuzz_gen.codec g in
        match Wire_ocaml.outputs c with
        | _ -> Left (label, p)
        | exception Invalid_argument msg -> Right (label, msg))
      Diff_ocaml.scan_codecs
  in
  let accepted =
    List.mapi
      (fun i (label, Fuzz_gen.Pack g) ->
        let c = Fuzz_gen.codec g in
        ( label,
          scanner_defs ~prefix:(Fmt.str "sampled_%d" i)
            ~head:(fun ppf (name, reads_codec) ->
              Fmt.pf ppf
                "let %s : Fuzz_gen.packed -> Diff_ocaml.scan_ops list = \
                 function@\n\
                \  | Fuzz_gen.Pack %s ->@\n"
                name
                (if reads_codec then "g" else "_"))
            ~codec:("(", "(Fuzz_gen.codec g)")
            c
            [
              ("Full", target, None); ("Selected", target, Some (every_other c));
            ] ))
      accepted
  in
  (accepted, refused)

let cases () =
  let accepted, refused =
    List.partition_map
      (fun (label, Fuzz_gen.Pack g) ->
        let c = Fuzz_gen.codec g in
        match Wire_ocaml.to_ml (Wire_ocaml.make ~target c) with
        | src ->
            let intf = Wire_ocaml.to_mli (Wire_ocaml.make ~target c) in
            Left (label, Fuzz_gen.Pack g, (src, intf))
        | exception Invalid_argument msg -> Right (label, msg))
      Diff_ocaml.scan_codecs
  in
  let accepted =
    List.mapi
      (fun i (label, Fuzz_gen.Pack g, src) ->
        let name = Fmt.str "case_%d" i in
        let src = Fmt.str "%a" pp_case (name, Fuzz_gen.codec g, src) in
        (label, { name; src }))
      accepted
  in
  (accepted, refused)

let header =
  "(* Generated by test/diff/gen_ocaml.exe from the codecs of \
   Diff_ocaml.scan_codecs. *)\n\n"

(* A scanner's modules, in [qualify]'d names, as one function of [arg]. *)
let joined ~qualify ~arg defs =
  Fmt.str "(fun %s -> List.concat [ %s ])" arg
    (String.concat "; " (List.map (fun d -> qualify d ^ " " ^ arg) defs))

let write_index file ~qualify ~cases ~refused ~scans ~sampled ~scan_refused =
  Out_channel.with_open_text file (fun oc ->
      let ppf = Format.formatter_of_out_channel oc in
      let msgs = pp_entries ~qualify:(Fmt.str "%S") ~typ:"string" in
      Fmt.pf ppf "%slet name = %S@\n@\n" header
        (match target with `OCaml -> "ocaml" | `OxCaml -> "oxcaml");
      pp_entries ~qualify ~typ:"(Fuzz_gen.packed -> Diff_ocaml.t)" ppf
        ("covered", cases);
      msgs ppf ("refused", refused);
      pp_entries
        ~qualify:(joined ~qualify ~arg:"()")
        ~typ:"(unit -> Diff_ocaml.scan_ops list)" ppf ("scanners", scans);
      pp_entries ~qualify:(joined ~qualify ~arg:"p")
        ~typ:"(Fuzz_gen.packed -> Diff_ocaml.scan_ops list)" ppf
        ("sampled_scanners", sampled);
      msgs ppf ("scan_refused", scan_refused);
      Format.pp_print_flush ppf ())

let usage () =
  Fmt.epr "usage: %s [--oxcaml [--simd]] INDEX.ml SHARD.ml...@." Sys.argv.(0);
  exit 2

(* Writes the index to the first file and the shards to the others. *)
let () =
  let flag a = a = "--oxcaml" || a = "--simd" in
  match
    List.filter (fun a -> not (flag a)) (List.tl (Array.to_list Sys.argv))
  with
  | [] | [ _ ] -> usage ()
  | index :: shards ->
      let cases, refused = cases () in
      let scans = scan_cases () in
      let sampled, scan_refused = sampled_scanners () in
      let all = List.map snd cases @ List.concat_map snd (scans @ sampled) in
      let shards = Array.of_list shards in
      let owner = assign (Array.length shards) all in
      Array.iteri
        (fun k file ->
          write_shard ~header ~warnings:"-32-34-69" file
            (List.filter (fun d -> owner d.name = k) all))
        shards;
      let qualify d = module_name shards.(owner d.name) ^ "." ^ d.name in
      write_index index ~qualify ~cases ~refused ~scans ~sampled ~scan_refused
