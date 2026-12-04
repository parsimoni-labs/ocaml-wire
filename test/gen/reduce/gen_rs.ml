(* The reductions Wire_gen lowers for Rust, printed by Wire_rust_next after
   the module Wire_rust writes today, whose frame walks they call:
   [gen_rs.exe DIR] writes in [DIR] a module a reduction's codec, today's
   items then [pub mod next] with the next ones, a [main.rs] that runs each
   next reduction on the cases of [cases.txt], the inputs of those cases,
   and [expected.txt], what {!Wire.View.reduce} answers on each, in the
   format [main.rs] prints. It fails unless Ir.wf holds of each code tree. *)

open Wire
module R = Wire.Private.Reduce

(* A reduction's value as Rust's [Debug] prints its tuple. *)
let rec value : type a. a R.t -> a -> string =
 fun r v ->
  match (r, v) with
  | R.Pair (a, b), (x, y) -> Fmt.str "(%s, %s)" (value a x) (value b y)
  | R.Sum _, n -> string_of_int n
  | R.Min _, n -> string_of_int n
  | R.Max _, n -> string_of_int n
  | R.Count _, n -> string_of_int n
  | R.Any _, b -> string_of_bool b
  | R.All _, b -> string_of_bool b

type places = Back | Slots of int | Frames of int list * int list

let places_line = function
  | Back -> "back"
  | Slots n -> Fmt.str "slots %d" n
  | Frames (offs, lens) ->
      let ints l = String.concat "," (List.map string_of_int l) in
      Fmt.str "frames %s %s" (ints offs) (ints lens)

type case =
  | Case : {
      modl : string;
      fn : string;
      codec : 'r Codec.t;
      reduction : 'a Reduce.t;
      input : string;
      places : places;
    }
      -> case

let answer (Case c) buf =
  let r = R.v c.reduction in
  let reduce =
    match c.places with
    | Back -> View.reduce c.codec c.reduction buf
    | Slots stride -> View.reduce ~stride c.codec c.reduction buf
    | Frames (offs, lens) ->
        View.reduce ~offs:(Array.of_list offs) ~lens:(Array.of_list lens)
          c.codec c.reduction buf
  in
  match reduce with
  | Ok v -> "Ok " ^ value r v
  | Error (e, v) -> Fmt.str "Err %d %s" e.Error.at (value r v)

(* A record [Schemas.checked] accepts, from [i], as test_reduce.ml writes
   it. *)
let checked_record buf off i =
  let ihl = 5 + (i mod 11) in
  Bytes.set_uint8 buf off ((4 lsl 4) lor ihl);
  Bytes.set_uint16_be buf (off + 1) ((ihl lsl 2) + (i * 7 mod 300));
  Bytes.set_uint8 buf (off + 3) (1 + ((i + (i / 13)) mod 255));
  Bytes.set_uint8 buf (off + 4) (if i mod 5 = 0 then 17 else 6)

(* The sizes of the buffers of lanes records test_reduce.ml reduces: groups
   and their tails, more groups than one block of byte lanes counts. *)
let lanes_sizes =
  [
    0;
    3;
    4;
    15;
    16;
    17;
    31;
    64;
    4 * 101;
    (4 * 4 * 257) + 5;
    (4 * 16 * 2) + 12;
    (4 * 16 * 255) + (4 * 16 * 3) + 7;
    (64 * 16 * 256) + 64;
  ]

let inputs () =
  let rnd = Random.State.make [| 642 |] in
  let size = Codec.min_size Schemas.checked in
  let checked n =
    let b = Bytes.create (n * size) in
    for i = 0 to n - 1 do
      checked_record b (i * size) (Random.State.int rnd 1000 + i)
    done;
    b
  in
  let refused = checked 40 in
  Bytes.set_uint8 refused (size * 20) 0x55;
  let frames, _ = Gateway_workload.generate_frames 2100 in
  (* A master channel frame count that jumps by 7. *)
  let lost = Bytes.copy frames in
  let mc = (Gateway_workload.cadu_size * 1500) + 2 in
  Bytes.set_uint8 lost mc ((Bytes.get_uint8 lost mc + 7) land 0xFF);
  [
    ("checked_0", checked 0);
    ("checked_57", checked 57);
    ("checked_refused", refused);
    ("checked_ragged", Bytes.cat (checked 9) (Bytes.make 3 '\004'));
    ("frames", frames);
    ("frames_lost", lost);
  ]
  @ List.map
      (fun n ->
        ( Fmt.str "lanes_%d" n,
          Bytes.init n (fun _ -> Char.chr (Random.State.int rnd 256)) ))
      lanes_sizes

let cases () =
  let size = Codec.min_size Schemas.checked in
  let checked input places =
    Case
      {
        modl = "checked";
        fn = "stats";
        codec = Schemas.checked;
        reduction = Schemas.checked_stats;
        input;
        places;
      }
  in
  let lanes fn reduction input places =
    Case { modl = "lanes"; fn; codec = Schemas.lanes; reduction; input; places }
  in
  let tm input places =
    Case
      {
        modl = "tm_frame";
        fn = "frame_loss";
        codec = Space.tm_frame_codec;
        reduction = Space.frame_loss;
        input;
        places;
      }
  in
  List.concat_map
    (fun input ->
      List.map (checked input)
        [
          Back;
          Slots size;
          Slots (size + 2);
          Frames ([ 10; 0; 5 ], [ size; size; size ]);
          Frames ([ 0 ], [ size - 1 ]);
        ])
    [ "checked_0"; "checked_57"; "checked_refused"; "checked_ragged" ]
  @ List.concat_map
      (fun n ->
        let input = Fmt.str "lanes_%d" n in
        let places = [ Back; Slots 3; Slots 4; Slots 5; Slots 64 ] in
        List.map (lanes "stats" Schemas.lanes_stats input) places
        @ List.map (lanes "byte" Schemas.lanes_byte input) places
        @ List.map (lanes "nibbles" Schemas.lanes_nibbles input) places)
      lanes_sizes
  @ List.concat_map
      (fun input ->
        List.map (tm input)
          [
            Slots Gateway_workload.cadu_size;
            Slots (Gateway_workload.cadu_size + 1);
          ])
      [ "frames"; "frames_lost" ]

let frame_loss = Wire_ocaml.reduce ~name:"frame_loss" Space.frame_loss

let modules =
  [
    ( "checked",
      [ (Wire_gen.Parts.R (R.v Schemas.checked_stats), "stats") ],
      Wire_rust.v ~name:"checked"
        ~reduces:[ Wire_ocaml.reduce ~name:"stats" Schemas.checked_stats ]
        Schemas.checked,
      Wire_gen.(
        v ~name:"checked"
          ~reduces:[ reduce ~name:"stats" Schemas.checked_stats ]
          Schemas.checked) );
    ( "lanes",
      [
        (Wire_gen.Parts.R (R.v Schemas.lanes_stats), "stats");
        (Wire_gen.Parts.R (R.v Schemas.lanes_byte), "byte");
        (Wire_gen.Parts.R (R.v Schemas.lanes_nibbles), "nibbles");
      ],
      Wire_rust.v ~name:"lanes"
        ~reduces:
          [
            Wire_ocaml.reduce ~name:"stats" Schemas.lanes_stats;
            Wire_ocaml.reduce ~name:"byte" Schemas.lanes_byte;
            Wire_ocaml.reduce ~name:"nibbles" Schemas.lanes_nibbles;
          ]
        Schemas.lanes,
      Wire_gen.(
        v ~name:"lanes"
          ~reduces:
            [
              reduce ~name:"stats" Schemas.lanes_stats;
              reduce ~name:"byte" Schemas.lanes_byte;
              reduce ~name:"nibbles" Schemas.lanes_nibbles;
            ]
          Schemas.lanes) );
    ( "tm_frame",
      [ (Wire_gen.Parts.R (R.v Space.frame_loss), "frame_loss") ],
      Wire_rust.v ~name:"tm_frame" ~reduces:[ frame_loss ] Space.tm_frame_codec,
      Wire_gen.(
        v ~name:"tm_frame"
          ~reduces:[ reduce ~name:"frame_loss" Space.frame_loss ]
          Space.tm_frame_codec) );
  ]

(* The next module's items, after the prelude Wire_rust_next writes before
   them, which today's module holds. *)
let items text =
  let marker = "/// The reduction `" in
  let n = String.length marker in
  let rec find i =
    if i + n > String.length text then
      Fmt.failwith "gen_rs: no reduction in the printed module"
    else if String.sub text i n = marker then i
    else find (i + 1)
  in
  let i = find 0 in
  String.sub text i (String.length text - i)

(* The walks as the next module calls them: [window_error] on the walk's
   ints, and the frame of a reduction of one field answering it, not a tuple
   of one. *)
let glue reduces =
  "    fn window_error(buf: &[u8], off: i64, len: i64) -> Error {\n\
  \        super::window_error(buf, off as usize, len as usize)\n\
  \    }\n"
  ^ String.concat ""
      (List.filter_map
         (fun (Wire_gen.Parts.R r, name) ->
           if List.length (R.reads r) <> 1 then None
           else
             Fmt.kstr Option.some
               "\n\
               \    fn %s_frame(frame: &[u8]) -> Option<i64> {\n\
               \        super::%s_frame(frame).map(|(x,)| x)\n\
               \    }\n"
               name name)
         reduces)

let write file s =
  let oc = open_out_bin file in
  output_string oc s;
  close_out oc

let main_rs cases =
  let fns =
    List.sort_uniq compare (List.map (fun (Case c) -> (c.modl, c.fn)) cases)
  in
  let arm (m, f) =
    Fmt.str
      "        (\"%s\", \"%s\") => {\n\
      \            let records = match &places {\n\
      \                Places::Back => %s::Records::BackToBack,\n\
      \                Places::Slots(n) => %s::Records::Slots(*n),\n\
      \                Places::Frames(o, l) => %s::Records::Frames(o, l),\n\
      \            };\n\
      \            match %s::next::%s(&buf, records) {\n\
      \                Ok(v) => format!(\"Ok {:?}\", v),\n\
      \                Err((e, v)) => format!(\"Err {} {:?}\", e.at, v),\n\
      \            }\n\
      \        }\n"
      m f m m m m f
  in
  Fmt.str
    "mod checked;\n\
     mod lanes;\n\
     mod tm_frame;\n\n\
     enum Places {\n\
    \    Back,\n\
    \    Slots(usize),\n\
    \    Frames(Vec<usize>, Vec<usize>),\n\
     }\n\n\
     fn ints(s: &str) -> Vec<usize> {\n\
    \    s.split(',').filter(|x| !x.is_empty()).map(|x| \
     x.parse().unwrap()).collect()\n\
     }\n\n\
     fn main() {\n\
    \    let dir = std::env::args().nth(1).unwrap();\n\
    \    let cases = std::fs::read_to_string(format!(\"{}/cases.txt\", \
     dir)).unwrap();\n\
    \    for line in cases.lines() {\n\
    \        let w: Vec<&str> = line.split_whitespace().collect();\n\
    \        let buf = std::fs::read(format!(\"{}/{}.bin\", dir, \
     w[2])).unwrap();\n\
    \        let places = match w[3] {\n\
    \            \"back\" => Places::Back,\n\
    \            \"slots\" => Places::Slots(w[4].parse().unwrap()),\n\
    \            _ => Places::Frames(ints(w[4]), ints(w[5])),\n\
    \        };\n\
    \        let got = match (w[0], w[1]) {\n\
     %s            _ => panic!(\"no reduction {} {}\", w[0], w[1]),\n\
    \        };\n\
    \        println!(\"{}: {}\", line, got);\n\
    \    }\n\
     }\n"
    (String.concat "" (List.map arm fns))

let () =
  let dir =
    match Sys.argv with
    | [| _; dir |] -> dir
    | _ ->
        Fmt.epr "usage: gen_rs.exe DIR@.";
        exit 2
  in
  if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
  let path f = Filename.concat dir f in
  List.iter
    (fun (name, reduces, today, next) ->
      let modl = Wire_gen.ir Wire_gen.Target.rust next in
      (match Wire_gen.Ir.wf modl with
      | Ok () -> ()
      | Error e ->
          Fmt.epr "gen_rs.exe: %s: Ir.wf: %s@." name e;
          exit 1);
      write
        (path (name ^ ".rs"))
        (Wire_rust.to_rs today ^ "\npub mod next {\n    use super::*;\n\n"
       ^ glue reduces ^ "\n"
        ^ items (Wire_rust_next.print modl)
        ^ "}\n"))
    modules;
  let inputs = inputs () in
  List.iter (fun (n, b) -> write (path (n ^ ".bin")) (Bytes.to_string b)) inputs;
  let cases = cases () in
  let line (Case c) =
    Fmt.str "%s %s %s %s" c.modl c.fn c.input (places_line c.places)
  in
  write (path "cases.txt")
    (String.concat "" (List.map (fun c -> line c ^ "\n") cases));
  write (path "expected.txt")
    (String.concat ""
       (List.map
          (fun c ->
            let (Case k) = c in
            Fmt.str "%s: %s\n" (line c) (answer c (List.assoc k.input inputs)))
          cases));
  write (path "main.rs") (main_rs cases)
