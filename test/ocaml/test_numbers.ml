(* The numbers of the generated module: the carrier each field is read in,
   and the integer literals of its source, which narrow-int targets bound. *)

open Wire

let contains s sub =
  let n = String.length sub in
  let rec go i =
    i + n <= String.length s
    && (String.equal (String.sub s i n) sub || go (i + 1))
  in
  go 0

let ml ?(target = `OCaml) c = Wire_ocaml.(to_ml (make ~target c))
let mli c = Wire_ocaml.(to_mli (make ~target:`OCaml c))

(* A 64-bit integer, a float and an integer of [n] bytes are read in the
   carrier the codec decodes them to, which [wire.runtime] holds: one load for
   a field of 8 bytes, the loads of 4, 2 and 1 bytes that make an integer of
   [n] bytes. A constraint over a field of 64 bits is tested on its 64 bits,
   unsigned. *)
let test_numbers () =
  let one : type a. string -> a typ -> string * string =
   fun name typ ->
    let c =
      Codec.make name
        (fun n x -> (n, x))
        Codec.[ Field.make "n" uint8 $ fst; Field.make "x" typ $ snd ]
    in
    (ml c, mli c)
  in
  let has what src needle =
    if not (contains src needle) then
      Alcotest.failf "%s: %S is not in the module" what needle
  in
  let accessor what typ carrier load =
    let src, intf = one what typ in
    has (what ^ ": the record") src (Fmt.str "x : %s;" carrier);
    has (what ^ ": the accessor") intf (Fmt.str "val x : t -> %s" carrier);
    has (what ^ ": the setter") intf
      (Fmt.str "val set_x : t -> %s -> unit" carrier);
    has (what ^ ": the load") src load
  in
  accessor "uint64be" uint64be "Wire_runtime.UInt64.t"
    "(Wire_runtime.UInt64.of_int64 (Wire_runtime.Unchecked.i64be buf (w + 1)))";
  accessor "int64" int64 "int64" "(Wire_runtime.Unchecked.i64le buf (w + 1))";
  accessor "float64be" float64be "float"
    "(Int64.float_of_bits (Wire_runtime.Unchecked.i64be buf (w + 1)))";
  accessor "float32" float32 "float"
    "(Wire_runtime.Float32.of_bits (Wire_runtime.Unchecked.i32le buf (w + 1)))";
  accessor "uint 3" (uint 3) "Wire_runtime.UInt63.t"
    "(Wire_runtime.UInt63.unsafe_of_int (((Wire_runtime.Unchecked.u16be buf (w \
     + 1)) lsl 8) lor (Wire_runtime.Unchecked.u8 buf (w + 3))))";
  accessor "uint 7, little-endian" (uint ~endian:Little 7)
    "Wire_runtime.UInt63.t"
    "(Wire_runtime.UInt63.unsafe_of_int (((Int32.to_int \
     (Wire_runtime.Unchecked.i32le buf (w + 1)) land mask32) lor \
     ((Wire_runtime.Unchecked.u16le buf (w + 5)) lsl 32)) lor \
     ((Wire_runtime.Unchecked.u8 buf (w + 7)) lsl 48)))";
  let bounded =
    Codec.make "Bounded"
      (fun x -> x)
      Codec.
        [
          ( Field.make "x" uint64be ~where:(fun x ->
                Expr.(Field.ref x <= int 1000))
          $ fun x -> x );
        ]
  in
  has "a constraint over 64 bits" (ml bounded)
    "(Int64.unsigned_compare f1_x 1000L <= 0)";
  let sized =
    Codec.make "Sized"
      (fun n x -> (n, x))
      Codec.
        [
          Field.make "n" uint8 $ fst;
          Field.make "x" (uint_var (Field.ref (Field.make "n" uint8))) $ snd;
        ]
  in
  has "a uint_var sized by a field" (mli sized)
    "val x : t -> Wire_runtime.UInt63.t"

(* The integer literals of OCaml source, outside strings and comments: a
   token that starts with a digit and is not an [int32], [int64] or
   [nativeint] literal. *)
let int_literals src =
  let n = String.length src in
  let is_tok c =
    match c with
    | '0' .. '9' | 'a' .. 'z' | 'A' .. 'Z' | '_' -> true
    | _ -> false
  in
  let rec go i depth acc =
    if i >= n then List.rev acc
    else
      match src.[i] with
      | '(' when i + 1 < n && src.[i + 1] = '*' -> go (i + 2) (depth + 1) acc
      | '*' when depth > 0 && i + 1 < n && src.[i + 1] = ')' ->
          go (i + 2) (depth - 1) acc
      | _ when depth > 0 -> go (i + 1) depth acc
      | '"' ->
          let rec close j =
            if j >= n then j
            else if src.[j] = '\\' then close (j + 2)
            else if src.[j] = '"' then j + 1
            else close (j + 1)
          in
          go (close (i + 1)) depth acc
      | '0' .. '9' when i = 0 || not (is_tok src.[i - 1]) ->
          let j = ref i in
          while !j < n && is_tok src.[!j] do
            incr j
          done;
          let tok = String.sub src i (!j - i) in
          let acc =
            match tok.[String.length tok - 1] with
            | 'l' | 'L' | 'n' -> acc
            | _ -> tok :: acc
          in
          go !j depth acc
      | _ -> go (i + 1) depth acc
  in
  go 0 0 []

(* js_of_ocaml has 32-bit ints and wasm_of_ocaml 31-bit ones, and the code is
   compiled for its target, not on the host that generates it: no literal
   may need more than 31 bits, and code that reads a 32-bit field into an
   [int] refuses to load on such a target. *)
let test_narrow_ints () =
  let max31 = (1 lsl 30) - 1 in
  List.iter
    (fun (name, src) ->
      List.iter
        (fun tok ->
          match int_of_string_opt tok with
          | Some v when abs v <= max31 -> ()
          | _ ->
              Alcotest.failf "%s: the literal %s needs more than 31 bits" name
                tok)
        (int_literals src);
      Alcotest.(check bool)
        (name ^ ": checks the int size")
        true
        (contains src "Sys.int_size"))
    [
      ("ipv4", ml Schemas.ipv4);
      ("mixed", ml Schemas.mixed);
      ("wide", ml Schemas.wide);
      ("wide OxCaml", ml ~target:`OxCaml Schemas.wide);
    ]

let suite =
  ( "numbers",
    [
      Alcotest.test_case "numbers" `Quick test_numbers;
      Alcotest.test_case "no literal needs more than 31 bits" `Quick
        test_narrow_ints;
    ] )
