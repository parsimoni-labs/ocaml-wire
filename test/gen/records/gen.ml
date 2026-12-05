(* The modules of the differential test of the record members Lower writes:
   for each codec, today's module ([o_<name>], by Wire_ocaml) and the next
   one ([n_<name>], printed from Wire_gen.ir), and the test that compares
   them on the same bytes, and both with the interpreted codec.

   The next module's [check], [check'] and [refused] are the walk's, not the
   record members': where the walk does not write one, it stands in here by
   the [validate] of today's module.

   [gen.exe old NAME FILE], [gen.exe next NAME FILE] write the module NAME's
   .ml or .mli as FILE's extension says; [gen.exe test] writes the test;
   [gen.exe wf] checks Ir.wf of every next module. *)

module Ir = Wire_gen.Ir

type entry =
  | E : {
      name : string;
      expr : string;  (** The codec, as OCaml. *)
      codec : 'r Wire.Codec.t;
      maps : (Wire_ocaml.map list * Wire_gen.map list) option;
    }
      -> entry

let e ?maps name expr codec = E { name; expr; codec; maps }

let mapped =
  let m path typ w = (Wire_ocaml.map path ~typ w, Wire_gen.map path ~typ w) in
  List.split
    [
      m "Schemas.u16be_int" "int" Schemas.u16be_int;
      m "Schemas.i32be_int" "int32" Schemas.i32be_int;
      m "Schemas.proto_lookup" "[ `Icmp | `Tcp | `Udp ]" Schemas.proto_lookup;
      m "Schemas.flag_bit" "bool" Schemas.flag_bit;
    ]

let entries =
  [
    e "space_packet" "Space.packet_codec" Space.packet_codec;
    e "clcw" "Space.clcw_codec" Space.clcw_codec;
    e "tm_frame" "Space.tm_frame_codec" Space.tm_frame_codec;
    e "inner_cmd" "Space.inner_cmd_codec" Space.inner_cmd_codec;
    e "checked" "Schemas.checked" Schemas.checked;
    e "where_bits" "Schemas.where_bits" Schemas.where_bits;
    e "mixed" "Schemas.mixed" Schemas.mixed;
    e "small" "Schemas.small" Schemas.small;
    e "lanes" "Schemas.lanes" Schemas.lanes;
    e "wide" "Schemas.wide" Schemas.wide;
    e "signed" "Schemas.signed" Schemas.signed;
    e "packed" "Schemas.packed" Schemas.packed;
    e "refined" "Schemas.refined" Schemas.refined;
    e "ipv4" "Schemas.ipv4" Schemas.ipv4;
    e ~maps:mapped "mapped" "Schemas.mapped" Schemas.mapped;
    e "shared" "Schemas.shared" Schemas.shared;
    e "defaults" "Schemas.defaults" Schemas.defaults;
  ]

let get name =
  match List.find_opt (fun (E e) -> e.name = name) entries with
  | Some e -> e
  | None -> Fmt.failwith "no codec %s" name

let target =
  match Sys.ocaml_release.extra with
  | Some (_, "ox") -> Wire_gen.Target.oxcaml
  | _ -> Wire_gen.Target.ocaml

(* {1 The stand-ins of the walk's members} *)

let var = Ir.var
let int n : Ir.t = Int (Int, Int64.of_int n)

let fn ?(attrs = []) name params ret body =
  Ir.Fn { name; params; requires = []; ret; attrs; body; doc = None }

(* [validate] of today's module [o], matched. *)
let validated o buf off ~ok ~error : Ir.t =
  let u = var "u" Unit and e = var "e" Err in
  Match
    ( Apply (Extern (o ^ ".validate"), [ (Pos, Var buf); (Lab "off", Var off) ]),
      [ ("Ok", [ u ], ok); ("Error", [ e ], error e) ] )

let stand_ins o =
  (* [validate] allocates its error, so the stand-in is assumed to
     allocate nothing, as the walk's [check'] does. *)
  let check' =
    let buf = var "buf" Window and len = var "length" (Rep Int) in
    let off = var "off" (Rep Int) in
    fn
      ~attrs:[ Zero_alloc_assume_error ]
      "check'"
      [ (Pos, buf); (Pos, len); (Lab "off", off) ]
      (Rep Int)
      (validated o buf off ~ok:(Var off) ~error:(fun _ -> int (-1)))
  in
  let refused =
    let buf = var "buf" Window and off = var "off" (Rep Int) in
    fn "refused"
      [ (Pos, buf); (Pos, off) ]
      Err
      (validated o buf off ~ok:(Invalid_arg "refused: no error")
         ~error:(fun e -> Var e))
  in
  let check =
    let buf = var "buf" Window and off = var "off" (Rep Int) in
    let doc = "[check buf ~off] is the view of the record at [off]." in
    Ir.Fn
      {
        name = "check";
        params = [ (Pos, buf); (Lab "off", off) ];
        requires = [];
        ret = Result (Named "t", Err);
        attrs = [];
        body =
          validated o buf off
            ~ok:(Make ("Ok", [ Make ("t", [ Var buf; Var off ]) ]))
            ~error:(fun e -> Make ("Error", [ Var e ]));
        doc = Some doc;
      }
  in
  (check', refused, check)

(* The next module of [e]: Lower's items, with the stand-ins of the members
   it lacks after the type of the views. *)
let next (E e) =
  let d =
    match e.maps with
    | None -> Wire_gen.v ~name:e.name e.codec
    | Some (_, maps) -> Wire_gen.v ~name:e.name ~maps e.codec
  in
  let m = Wire_gen.ir target d in
  let check', refused, check = stand_ins ("O_" ^ e.name) in
  (* [write] calls [check'] and [refused] where the record has checks. *)
  let calls name =
    List.exists
      (function
        | Ir.Fn f ->
            let rec go (e : Ir.t) =
              match e with
              | Call (g, _) when g = name -> true
              | Let (_, a, b) -> go a || go b
              | If (a, b, c) -> go a || go b || go c
              | Seq l -> List.exists go l
              | Guard { ok; fail; _ } -> go ok || go fail
              | Cmp (_, _, _, a, b) -> go a || go b
              | Rt (_, l) | Call (_, l) -> List.exists (fun (_, a) -> go a) l
              | _ -> false
            in
            go f.body
        | _ -> false)
      m.items
  in
  let held name =
    List.exists (function Ir.Fn f -> f.name = name | _ -> false) m.items
  in
  let stand_in name f = if held name then [] else [ f ] in
  let stand_ins =
    (if calls "check'" then stand_in "check'" check' else [])
    @ (if calls "refused" then stand_in "refused" refused else [])
    @ stand_in "check" check
  in
  let rec insert = function
    | (Ir.Record { name = "t"; _ } as t) :: rest -> (t :: stand_ins) @ rest
    | i :: rest -> i :: insert rest
    | [] -> Fmt.failwith "%s: no type of views" e.name
  in
  { m with items = insert m.items }

let old (E e) =
  match e.maps with
  | None -> Wire_ocaml.v ~name:("o_" ^ e.name) e.codec
  | Some (maps, _) -> Wire_ocaml.v ~name:("o_" ^ e.name) ~maps e.codec

(* {1 The test} *)

let fns (m : Ir.modl) =
  List.filter_map (function Ir.Fn f -> Some f | _ -> None) m.items

(* The accessors of the views: a method of [t] alone. *)
let accessors m =
  List.filter_map
    (fun (f : Ir.fn) ->
      match f.params with
      | [ (Pos, { ty = Named "t"; _ }) ] when List.mem Ir.Method f.attrs ->
          Some f.name
      | _ -> None)
    (fns m)

let setters m =
  List.filter_map
    (fun (f : Ir.fn) ->
      match f.params with
      | [ (Pos, { ty = Named "t"; _ }); (Pos, x) ]
        when String.starts_with ~prefix:"set_" f.name ->
          Some (f.name, x.ty)
      | _ -> None)
    (fns m)

let record m =
  List.find_map
    (function
      | Ir.Record { name = "record"; fields; _ } -> Some fields | _ -> None)
    m.Ir.items

(* The values a probe tries for a field of type [ty]: each power of two, and
   [-1], for an [int]; each value of an 8-bit carrier, and some of a 16-bit
   one, which an enum may not hold. *)
let probes : Ir.ty -> string option = function
  | Rep Int | Named "int" -> Some "int_probes"
  | Carrier U8 -> Some "u8_probes"
  | Carrier U16 -> Some "u16_probes"
  | _ -> None

let test_of (E e as entry) =
  let m = next entry in
  let o = "O_" ^ e.name and n = "N_" ^ e.name in
  let b = Buffer.create 4096 in
  let pr fmt = Fmt.kstr (fun s -> Buffer.add_string b s) fmt in
  let fields = Option.value ~default:[] (record m) in
  pr "let test_%s () =\n" e.name;
  pr "  Alcotest.(check int) \"min_size\" %s.min_size %s.min_size;\n" o n;
  pr "  let size = %s.min_size in\n" o;
  pr "  let st = Random.State.make [| %d |] in\n" (Hashtbl.hash e.name);
  pr "  let accepted = ref 0 in\n";
  pr "  for i = 0 to 399 do\n";
  pr "    let off = i mod 3 in\n";
  pr "    let n = size + off + (i mod 2) in\n";
  pr "    let buf =\n";
  pr "      if i mod 2 = 0 then random st n\n";
  pr "      else random_ok st n (fun b -> Result.is_ok (%s.check b ~off))\n" o;
  pr "    in\n";
  pr "    match (%s.check buf ~off, %s.check buf ~off) with\n" o n;
  pr "    | Error _, Error _ -> ()\n";
  pr "    | Ok _, Error _ | Error _, Ok _ -> Alcotest.fail \"check\"\n";
  pr "    | Ok v, Ok w ->\n";
  pr "      incr accepted;\n";
  List.iter
    (fun a -> pr "      same %S (%s.%s v) (%s.%s w);\n" a o a n a)
    (accessors m);
  if fields <> [] then begin
    pr "      let r = Result.get_ok (%s.decode buf ~off) in\n" o;
    pr "      let r' = { %s } in\n"
      (String.concat "; "
         (List.map (fun (l, _) -> Fmt.str "%s.%s = r.%s.%s" n l o l) fields));
    pr "      Alcotest.(check int) \"size\" (%s.size r) (%s.size r');\n" o n;
    pr "      let b1 = Bytes.make (Bytes.length buf) '\\x00' in\n";
    pr "      let b2 = Bytes.make (Bytes.length buf) '\\x00' in\n";
    pr "      outcomes \"encode\" (fun () -> %s.encode r b1 ~off)\n" o;
    pr "        (fun () -> %s.encode r' b2 ~off);\n" n;
    pr "      Alcotest.(check string) \"encode\" (Bytes.to_string b1)\n";
    pr "        (Bytes.to_string b2);\n";
    pr "      interpreted %s b2 ~off buf;\n" e.expr;
    pr "      let short = Bytes.make (size - 1) '\\x00' in\n";
    pr "      outcomes \"short\" (fun () -> %s.encode r short ~off:0)\n" o;
    pr "        (fun () -> %s.encode r' short ~off:0);\n" n;
    pr "      outcomes \"negative\" (fun () -> %s.encode r b1 ~off:(-1))\n" o;
    pr "        (fun () -> %s.encode r' b2 ~off:(-1));\n" n;
    List.iter
      (fun (l, ty) ->
        match probes ty with
        | None -> ()
        | Some ps ->
            pr "      List.iter (fun x ->\n";
            pr "        let b1 = Bytes.copy buf and b2 = Bytes.copy buf in\n";
            pr "        outcomes \"write %s\"\n" l;
            pr "          (fun () -> %s.encode { r with %s.%s = x } b1 ~off)\n"
              o o l;
            pr
              "          (fun () -> %s.encode { r' with %s.%s = x } b2 ~off);\n"
              n n l;
            pr
              "        Alcotest.(check string) \"write %s\" (Bytes.to_string b1)\n"
              l;
            pr "          (Bytes.to_string b2);\n";
            pr "        outcomes \"write %s short\"\n" l;
            pr
              "          (fun () -> %s.encode { r with %s.%s = x } short ~off:0)\n"
              o o l;
            pr
              "          (fun () -> %s.encode { r' with %s.%s = x } short \
               ~off:0)) %s;\n"
              n n l
              (Fmt.str "(probes i %s)" ps))
      fields
  end;
  if setters m <> [] then begin
    pr "      let other = random st (size + off) in\n";
    pr "      (match (%s.check other ~off, %s.check other ~off) with\n" o n;
    pr "      | Ok v2, Ok _ ->\n";
    List.iter
      (fun (s, ty) ->
        let a = String.sub s 4 (String.length s - 4) in
        let values =
          match probes ty with
          | Some ps -> Fmt.str "(%s.%s v2 :: probes i %s)" o a ps
          | None -> Fmt.str "[ %s.%s v2 ]" o a
        in
        pr "        List.iter (fun x ->\n";
        pr "          let c1 = Bytes.copy buf and c2 = Bytes.copy buf in\n";
        pr "          let v1 = Result.get_ok (%s.check c1 ~off) in\n" o;
        pr "          let w1 = Result.get_ok (%s.check c2 ~off) in\n" n;
        pr
          "          outcomes %S (fun () -> %s.%s v1 x) (fun () -> %s.%s w1 x);\n"
          s o s n s;
        pr "          Alcotest.(check string) %S (Bytes.to_string c1)\n" s;
        pr "            (Bytes.to_string c2)) %s;\n" values)
      (setters m);
    pr "        ()\n";
    pr "      | _ -> ())\n"
  end
  else pr "      ()\n";
  pr "  done;\n";
  pr "  if !accepted = 0 then Alcotest.fail \"no record accepted\"\n\n";
  Buffer.contents b

let test () =
  print_string
    "(* Generated by gen.exe test: today's module of each codec against the \
     next one, and both against the codec. *)\n\n\
     let random st n = Bytes.init n (fun _ -> Char.chr (Random.State.int st \
     256))\n\n\
     (* Random bytes the check accepts, of 2,000 tries. *)\n\
     let random_ok st n ok =\n\
    \  let rec go k =\n\
    \    let b = random st n in\n\
    \    if k = 0 || ok b then b else go (k - 1)\n\
    \  in\n\
    \  go 2000\n\n\
     let same name a b =\n\
    \  if compare a b <> 0 then Alcotest.failf \"%s: the accessors differ\" \
     name\n\n\
     let outcome f =\n\
    \  match f () with\n\
    \  | () -> \"ok\"\n\
    \  | exception Invalid_argument m -> \"Invalid_argument \" ^ m\n\
    \  | exception e -> Printexc.to_string e\n\n\
     let outcomes name f g =\n\
    \  Alcotest.(check string) name (outcome f) (outcome g)\n\n\
     let int_probes = -1 :: List.init 40 (fun i -> 1 lsl i)\n\n\
     let u8_probes = List.init 37 (fun i -> Wire_runtime.UInt8.v (i * 7))\n\n\
     let u16_probes = List.init 64 (fun i -> Wire_runtime.UInt16.v (i * 1031))\n\n\
     (* The probes of one record in sixteen, one the check accepts. *)\n\
     let probes i l = if i mod 16 = 1 then l else []\n\n\
     (* What the next [encode] wrote is what the codec writes of what it\n\
    \   decodes. *)\n\
     let interpreted codec b ~off buf =\n\
    \  match Wire.Codec.decode codec buf ~off with\n\
    \  | Error _ -> ()\n\
    \  | Ok r ->\n\
    \      let b3 = Bytes.make (Bytes.length b) '\\x00' in\n\
    \      Wire.Codec.encode codec r b3 ~off;\n\
    \      Alcotest.(check string) \"interpreted\" (Bytes.to_string b3)\n\
    \        (Bytes.to_string b)\n\n";
  List.iter (fun e -> print_string (test_of e)) entries;
  print_string "let suite =\n  ( \"records\",\n    [\n";
  List.iter
    (fun (E e) ->
      Fmt.pr "      Alcotest.test_case %S `Quick test_%s;\n" e.name e.name)
    entries;
  print_string "    ] )\n"

let wf () =
  List.iter
    (fun (E e as entry) ->
      match Ir.wf (next entry) with
      | Ok () -> Fmt.pr "%s: wf\n" e.name
      | Error why -> Fmt.pr "%s: %s\n" e.name why
      | exception Invalid_argument why -> Fmt.pr "%s: %s\n" e.name why)
    entries

(* The Rust of each codec but one under a map, which Rust does not call:
   [dir/<name>.rs] and the crate's [dir/lib.rs]. A write checks what it
   wrote with the walk's [check'] and [refused]: where the walk does not
   write them, they stand in here as an acceptance, so that the crate
   compiles. *)
let rs dir =
  let rec calls name (e : Ir.t) =
    match e with
    | Call (g, l) -> g = name || List.exists (fun (_, a) -> calls name a) l
    | Let (_, a, b) -> calls name a || calls name b
    | If (a, b, c) -> calls name a || calls name b || calls name c
    | Seq l -> List.exists (calls name) l
    | Guard { ok; fail; _ } -> calls name ok || calls name fail
    | Cmp (_, _, _, a, b) -> calls name a || calls name b
    | Fail a -> calls name a
    | _ -> false
  in
  let stand_ins (m : Ir.modl) =
    let reads name =
      List.exists (function Ir.Fn f -> calls name f.body | _ -> false) m.items
      && not
           (List.exists
              (function Ir.Fn f -> f.name = name | _ -> false)
              m.items)
    in
    let buf = var "buf" Window and off = var "off" (Rep Int) in
    let length = var "length" (Rep Int) in
    let check' =
      fn "check'"
        [ (Pos, buf); (Pos, length); (Lab "off", off) ]
        (Rep Int) (Var off)
    in
    let buf' = var "buf" Window and off' = var "off" (Rep Int) in
    let refused =
      fn "refused"
        [ (Pos, buf'); (Pos, off') ]
        Err
        (Err
           {
             at = Var off';
             field = [];
             error = Eof { expected = int 0; got = Length buf' };
           })
    in
    (if reads "check'" then [ check' ] else [])
    @ if reads "refused" then [ refused ] else []
  in
  let names =
    List.filter_map
      (fun (E e) ->
        if Option.is_some e.maps then None
        else
          let m =
            Wire_gen.ir Wire_gen.Target.rust (Wire_gen.v ~name:e.name e.codec)
          in
          let oc = open_out_bin (Filename.concat dir (e.name ^ ".rs")) in
          output_string oc
            (Wire_rust_next.print { m with items = m.items @ stand_ins m });
          close_out oc;
          Some e.name)
      entries
  in
  let oc = open_out_bin (Filename.concat dir "lib.rs") in
  output_string oc "#![no_std]\n";
  List.iter (fun n -> output_string oc ("pub mod " ^ n ^ ";\n")) names;
  close_out oc

let write_module ~next:is_next name file =
  let entry = get name in
  let ml = Filename.check_suffix file ".ml" in
  let text =
    if is_next then
      (if ml then Print_ocaml.ml else Print_ocaml.mli) target (next entry)
    else (if ml then Wire_ocaml.to_ml else Wire_ocaml.to_mli) (old entry)
  in
  let oc = open_out_bin file in
  output_string oc text;
  close_out oc

let () =
  match Array.to_list Sys.argv with
  | [ _; "old"; name; file ] -> write_module ~next:false name file
  | [ _; "next"; name; file ] -> write_module ~next:true name file
  | [ _; "test" ] -> test ()
  | [ _; "wf" ] -> wf ()
  | [ _; "rs"; dir ] -> rs dir
  | _ ->
      prerr_endline "usage: gen.exe (old | next) NAME FILE | test | wf | rs DIR";
      exit 2
