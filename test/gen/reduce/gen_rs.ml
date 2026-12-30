(* [gen_rs.exe DIR] writes in [DIR] the Rust module of each reduction's codec,
   a [main.rs] that runs each reduction on its cases, and [expected.txt], what
   {!Wire.View.reduce} answers on each. It fails unless [Ir.wf] holds of each
   code tree. *)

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
  | R.Fold _, n -> string_of_int n

type places =
  | Back
  | Slots of int
  | Frames of int list * int list
  | Split of int  (** Back to back, the bytes from there on after the others. *)

let places_line = function
  | Back -> "back"
  | Slots n -> Fmt.str "slots %d" n
  | Split n -> Fmt.str "split %d" n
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
  let r = R.of_reduce c.reduction in
  let reduce =
    match c.places with
    | Back -> View.reduce c.codec c.reduction buf
    | Slots stride -> View.reduce ~stride c.codec c.reduction buf
    | Split off -> (
        match View.reduce c.codec c.reduction ~len:off buf with
        | Ok init -> View.reduce c.codec c.reduction ~off ~init buf
        | Error _ as e -> e)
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
  let checked fn reduction input places =
    Case
      {
        modl = "checked";
        fn;
        codec = Schemas.checked;
        reduction;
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
      let places =
        [
          Back;
          Slots size;
          Slots (size + 2);
          Frames ([ 10; 0; 5 ], [ size; size; size ]);
          Frames ([ 0 ], [ size - 1 ]);
        ]
      in
      let places =
        if input = "checked_0" then places else Split (7 * size) :: places
      in
      List.map (checked "stats" Schemas.checked_stats input) places
      @ List.map (checked "hash" Schemas.checked_hash input) places)
    [ "checked_0"; "checked_57"; "checked_refused"; "checked_ragged" ]
  @ List.concat_map
      (fun n ->
        let input = Fmt.str "lanes_%d" n in
        let places = [ Back; Slots 3; Slots 4; Slots 5; Slots 64 ] in
        List.map (lanes "stats" Schemas.lanes_stats input) places
        @ List.map (lanes "byte" Schemas.lanes_byte input) places
        @ List.map (lanes "nibbles" Schemas.lanes_nibbles input) places
        @ List.map (lanes "wraps" Schemas.lanes_wraps input) places
        @ List.map (lanes "hash" Schemas.lanes_hash input) places)
      lanes_sizes
  @ List.concat_map
      (fun input ->
        List.map (tm input)
          [
            Slots Gateway_workload.cadu_size;
            Slots (Gateway_workload.cadu_size + 1);
          ])
      [ "frames"; "frames_lost" ]

(* Each module: its name, and the declaration Wire_rust prints. *)
let modules =
  Wire_gen.
    [
      ( "checked",
        make ~name:"checked"
          ~reduces:
            [
              reduce ~name:"stats" Schemas.checked_stats;
              reduce ~name:"hash" Schemas.checked_hash;
            ]
          Schemas.checked );
      ( "lanes",
        make ~name:"lanes"
          ~reduces:
            [
              reduce ~name:"stats" Schemas.lanes_stats;
              reduce ~name:"byte" Schemas.lanes_byte;
              reduce ~name:"nibbles" Schemas.lanes_nibbles;
              reduce ~name:"wraps" Schemas.lanes_wraps;
              reduce ~name:"hash" Schemas.lanes_hash;
            ]
          Schemas.lanes );
      ( "tm_frame",
        make ~name:"tm_frame"
          ~reduces:[ reduce ~name:"frame_loss" Space.frame_loss ]
          Space.tm_frame_codec );
    ]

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
      \            let got = match &places {\n\
      \                Places::Back => %s::%s(&buf, %s::Records::BackToBack, \
       None),\n\
      \                Places::Slots(n) => %s::%s(&buf, \
       %s::Records::Slots(*n), None),\n\
      \                Places::Frames(o, l) => %s::%s(&buf, \
       %s::Records::Frames(o, l), None),\n\
      \                Places::Split(n) => match %s::%s(&buf[..*n], \
       %s::Records::BackToBack, None) {\n\
      \                    Ok(v) => %s::%s(&buf[*n..], \
       %s::Records::BackToBack, Some(v))\n\
      \                        .map_err(|(mut e, v)| { e.at += *n; (e, v) }),\n\
      \                    refused => refused,\n\
      \                },\n\
      \            };\n\
      \            match got {\n\
      \                Ok(v) => format!(\"Ok {:?}\", v),\n\
      \                Err((e, v)) => format!(\"Err {} {:?}\", e.at, v),\n\
      \            }\n\
      \        }\n"
      m f m f m m f m m f m m f m m f m
  in
  Fmt.str
    "mod checked;\n\
     mod lanes;\n\
     mod tm_frame;\n\n\
     enum Places {\n\
    \    Back,\n\
    \    Slots(usize),\n\
    \    Split(usize),\n\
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
    \            \"split\" => Places::Split(w[4].parse().unwrap()),\n\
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
    (fun (name, gen) ->
      let modl = Wire_gen.ir Wire_gen.Target.rust gen in
      (match Wire_gen.Ir.wf modl with
      | Ok () -> ()
      | Error e ->
          Fmt.epr "gen_rs.exe: %s: Ir.wf: %s@." name e;
          exit 1);
      write (path (name ^ ".rs")) (Wire_rust.print modl))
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
