(* The writes of a fixed record from its puts: the staged rows, and the word
   of a record of at most 7 bytes. *)

open Codec_repr

let encode_too_short name size buf off =
  Errors.encode_too_short ~name ~size ~len:(Bytes.length buf) off

let encode_rejected name e = Errors.encode_rejected ~name e

(* The words the bitfields are or-ed into, zeroed before the writes. *)
let bitfield_words puts =
  let words =
    List.filter_map
      (function
        | Put { scalar = Bits8 { off; _ }; _ } -> Some (off, 1)
        | Put { scalar = Bits16le { off; _ } | Bits16be { off; _ }; _ } ->
            Some (off, 2)
        | Bits32 { at; _ } -> Some (at, 4)
        | Put _ | Blit _ -> None)
      puts
  in
  List.sort_uniq compare words

(* Frame, then one write per field. The frame covers every write, so none is
   checked; a codec with constraints and no actions runs [validate]'s pass over
   what it wrote. *)
(* A field the encoder writes from an int: its getter, the proof its value is
   an int, and where and how to store it. [kind] picks the store: a byte, a
   16-bit or 32-bit word in either order, or a bitfield or-ed into a byte, a
   16-bit word or a big-endian 32-bit word. *)
type 'r wput = {
  get : 'r -> int;
  kind : int;
  at : int;
  shift : int;
  mask : int;
}

(* The getter of an int-valued field, retyped as one: the proof makes it the
   same closure. *)
let int_getter : type a r. (a, int) Type.eq -> (r -> a) -> r -> int =
 fun Type.Equal get -> get

let wput_of : type r. r put -> r wput option = function
  | Blit _ -> None
  | Bits32 { get; at; shift; mask } -> Some { get; kind = 8; at; shift; mask }
  | Put { get; scalar } -> (
      let w eq kind at ~shift ~mask =
        Some { get = int_getter eq get; kind; at; shift; mask }
      in
      let opt eq f = match eq with Some eq -> f eq | None -> None in
      match scalar with
      | Byte at -> w UInt8.int_eq 0 at ~shift:0 ~mask:0
      | Sbyte at -> w SInt8.int_eq 0 at ~shift:0 ~mask:0
      | U16be at -> w UInt16.int_eq 1 at ~shift:0 ~mask:0
      | I16be at -> w SInt16.int_eq 1 at ~shift:0 ~mask:0
      | U16le at -> w UInt16.int_eq 2 at ~shift:0 ~mask:0
      | I16le at -> w SInt16.int_eq 2 at ~shift:0 ~mask:0
      | U32be at -> opt UInt32.int_eq (fun eq -> w eq 3 at ~shift:0 ~mask:0)
      | I32be at -> opt SInt32.int_eq (fun eq -> w eq 3 at ~shift:0 ~mask:0)
      | U32le at -> opt UInt32.int_eq (fun eq -> w eq 4 at ~shift:0 ~mask:0)
      | I32le at -> opt SInt32.int_eq (fun eq -> w eq 4 at ~shift:0 ~mask:0)
      | Bits8 { off; shift; mask } -> w Type.Equal 5 off ~shift ~mask
      | Bits16be { off; shift; mask } -> w Type.Equal 6 off ~shift ~mask
      | Bits16le { off; shift; mask } -> w Type.Equal 7 off ~shift ~mask)

(* One store, chosen in place, and [bad] with the bits of a bitfield value
   wider than its field: an int, not raised and not boxed, so the row makes no
   call but the getters and allocates nothing. *)
let[@inline] put_word buf off kind at shift mask x bad =
  let p = off + at in
  if kind = 0 then (
    Unchecked.set_u8 buf p x;
    bad)
  else if kind = 1 then (
    Unchecked.set_u16be buf p x;
    bad)
  else if kind = 2 then (
    Unchecked.set_u16le buf p x;
    bad)
  else if kind = 3 then (
    Unchecked.set_i32be buf p (Int32.of_int x);
    bad)
  else if kind = 4 then (
    Unchecked.set_i32le buf p (Int32.of_int x);
    bad)
  else begin
    if kind = 5 then
      Unchecked.set_u8 buf p (Unchecked.u8 buf p lor (x lsl shift))
    else if kind = 6 then
      Unchecked.set_u16be buf p (Unchecked.u16be buf p lor (x lsl shift))
    else if kind = 7 then
      Unchecked.set_u16le buf p (Unchecked.u16le buf p lor (x lsl shift))
    else
      Unchecked.set_i32be buf p
        (Int32.logor (Unchecked.i32be buf p)
           (Int32.shift_left (Int32.of_int x) shift));
    bad lor (x land lnot mask)
  end

(* The writes of a fixed record of int fields, staged four to a row. A row
   calls its getters, stores their values in place and hands the bits that did
   not fit their bitfield to the row after it. After the last, [finish] runs
   the check pass on what was written, or [slow], the general encoder, reports
   the bitfield value too wide for its field. *)
let rec stage_rows : type r.
    r wput list ->
    slow:(r -> bytes -> int -> unit) ->
    finish:(bytes -> int -> unit) ->
    r ->
    bytes ->
    int ->
    int ->
    unit =
 fun puts ~slow ~finish ->
  let[@inline] last v buf off bad =
    if bad <> 0 then slow v buf off else finish buf off
  in
  match puts with
  | [] -> fun v buf off bad -> last v buf off bad
  | [ p1 ] ->
      let { get = g1; kind = k1; at = a1; shift = s1; mask = m1 } = p1 in
      fun v buf off bad ->
        let bad = put_word buf off k1 a1 s1 m1 (g1 v) bad in
        last v buf off bad
  | [ p1; p2 ] ->
      let { get = g1; kind = k1; at = a1; shift = s1; mask = m1 } = p1 in
      let { get = g2; kind = k2; at = a2; shift = s2; mask = m2 } = p2 in
      fun v buf off bad ->
        let bad = put_word buf off k1 a1 s1 m1 (g1 v) bad in
        let bad = put_word buf off k2 a2 s2 m2 (g2 v) bad in
        last v buf off bad
  | [ p1; p2; p3 ] ->
      let { get = g1; kind = k1; at = a1; shift = s1; mask = m1 } = p1 in
      let { get = g2; kind = k2; at = a2; shift = s2; mask = m2 } = p2 in
      let { get = g3; kind = k3; at = a3; shift = s3; mask = m3 } = p3 in
      fun v buf off bad ->
        let bad = put_word buf off k1 a1 s1 m1 (g1 v) bad in
        let bad = put_word buf off k2 a2 s2 m2 (g2 v) bad in
        let bad = put_word buf off k3 a3 s3 m3 (g3 v) bad in
        last v buf off bad
  | p1 :: p2 :: p3 :: p4 :: rest ->
      let { get = g1; kind = k1; at = a1; shift = s1; mask = m1 } = p1 in
      let { get = g2; kind = k2; at = a2; shift = s2; mask = m2 } = p2 in
      let { get = g3; kind = k3; at = a3; shift = s3; mask = m3 } = p3 in
      let { get = g4; kind = k4; at = a4; shift = s4; mask = m4 } = p4 in
      let rest = stage_rows rest ~slow ~finish in
      fun v buf off bad ->
        let bad = put_word buf off k1 a1 s1 m1 (g1 v) bad in
        let bad = put_word buf off k2 a2 s2 m2 (g2 v) bad in
        let bad = put_word buf off k3 a3 s3 m3 (g3 v) bad in
        let bad = put_word buf off k4 a4 s4 m4 (g4 v) bad in
        rest v buf off bad

let zero_words words buf off =
  for i = 0 to Array.length words - 1 do
    let w, bytes = Array.unsafe_get words i in
    if bytes = 4 then Unchecked.set_i32le buf (off + w) 0l
    else if bytes = 2 then Unchecked.set_u16le buf (off + w) 0
    else Unchecked.set_u8 buf (off + w) 0
  done

(* The byte arrays of a record, each getter called once and its string copied
   in when it has the field's length; [false] at the first that does not, for
   the general encoder to write the whole record again. *)
let blit_all blits v buf off =
  let rec go i =
    i >= Array.length blits
    ||
    match Array.unsafe_get blits i with
    | Blit { get; at; len } ->
        let s = get v in
        String.length s = len
        && begin
          Unchecked.blit_string s buf (off + at);
          go (i + 1)
        end
    | Put _ | Bits32 _ -> go (i + 1)
  in
  go 0

(* A field of a record of at most 7 bytes on a target whose [int] holds 63
   bits, put together with the others in one [int] stored once: its getter,
   the bit of the record's big-endian bytes its lowest bit lands on, the mask
   of its bits, and the bits its value must not carry: those past a
   bitfield's width, and none for an integer, whose carrier holds only the
   values of its field. A little-endian field has no place in that word. *)
type 'r wword = { wget : 'r -> int; wpos : int; wmask : int; wbad : int }

let wword_of : type r. n:int -> r put -> r wword option =
 fun ~n -> function
  | Blit _ -> None
  | Bits32 { get; at; shift; mask } ->
      Some
        {
          wget = get;
          wpos = (8 * (n - at - 4)) + shift;
          wmask = mask;
          wbad = lnot mask;
        }
  | Put { get; scalar } -> (
      let w eq at bytes ~shift ~mask ~bits =
        Some
          {
            wget = int_getter eq get;
            wpos = (8 * (n - at - bytes)) + shift;
            wmask = mask;
            wbad = (if bits then lnot mask else 0);
          }
      in
      let opt eq f = match eq with Some eq -> f eq | None -> None in
      let m32 = (1 lsl 32) - 1 in
      match scalar with
      | Byte at -> w UInt8.int_eq at 1 ~shift:0 ~mask:0xFF ~bits:false
      | Sbyte at -> w SInt8.int_eq at 1 ~shift:0 ~mask:0xFF ~bits:false
      | U16be at -> w UInt16.int_eq at 2 ~shift:0 ~mask:0xFFFF ~bits:false
      | I16be at -> w SInt16.int_eq at 2 ~shift:0 ~mask:0xFFFF ~bits:false
      | U32be at ->
          opt UInt32.int_eq (fun eq -> w eq at 4 ~shift:0 ~mask:m32 ~bits:false)
      | I32be at ->
          opt SInt32.int_eq (fun eq -> w eq at 4 ~shift:0 ~mask:m32 ~bits:false)
      | Bits8 { off; shift; mask } -> w Type.Equal off 1 ~shift ~mask ~bits:true
      | Bits16be { off; shift; mask } ->
          w Type.Equal off 2 ~shift ~mask ~bits:true
      | U16le _ | I16le _ | U32le _ | I32le _ | Bits16le _ -> None)

(* The fields of a record of [n] bytes as one word, when each has its place
   in it. *)
let word_puts ~n puts =
  if Sys.int_size < 63 || n < 1 || n > 7 || List.is_empty puts then None
  else
    let ws = List.filter_map (wword_of ~n) puts in
    if List.compare_lengths ws puts = 0 then Some ws else None

(* The [n] bytes of [w] at [off], big-endian. *)
let store_word n buf off w =
  if n = 4 then Unchecked.set_i32be buf off (Int32.of_int w)
  else if n = 6 then begin
    Unchecked.set_u16be buf off ((w lsr 32) land 0xFFFF);
    Unchecked.set_i32be buf (off + 2) (Int32.of_int w)
  end
  else
    for i = 0 to n - 1 do
      Unchecked.set_u8 buf (off + i) (w lsr (8 * (n - 1 - i)))
    done

(* The write of one put, with its own checks, as the general encoder writes
   it. *)
let write_put v buf off = function
  | Put { get; scalar } -> write_scalar scalar buf off (get v)
  | Bits32 { get; at; shift; mask } ->
      write_bits32 buf off ~at ~shift ~mask (get v)
  | Blit { get; at; len } ->
      ignore (Codec_leaf.blit_string_exact len buf (off + at) (get v))

(* A field put into the word [acc] holds so far: [-1], which no record's word
   is and which every later field keeps, for a value too wide for its
   bitfield. *)
let[@inline] wput g p m b v acc =
  let x = g v in
  if x land b = 0 then acc lor ((x land m) lsl p) else -1

(* The word of a record from its fields, staged four to a row as
   [stage_rows] stages its writes: a getter call and a few operations a
   field, with no dispatch. A row calls the next with one argument, which
   needs no [caml_apply], and or-s its bits in. *)
let rec word_rows : type r. r wword list -> r -> int = function
  | [] -> fun _ -> 0
  | [ w1 ] ->
      let { wget = g1; wpos = p1; wmask = m1; wbad = b1 } = w1 in
      fun v -> wput g1 p1 m1 b1 v 0
  | [ w1; w2 ] ->
      let { wget = g1; wpos = p1; wmask = m1; wbad = b1 } = w1 in
      let { wget = g2; wpos = p2; wmask = m2; wbad = b2 } = w2 in
      fun v -> wput g2 p2 m2 b2 v (wput g1 p1 m1 b1 v 0)
  | [ w1; w2; w3 ] ->
      let { wget = g1; wpos = p1; wmask = m1; wbad = b1 } = w1 in
      let { wget = g2; wpos = p2; wmask = m2; wbad = b2 } = w2 in
      let { wget = g3; wpos = p3; wmask = m3; wbad = b3 } = w3 in
      fun v ->
        let acc = wput g1 p1 m1 b1 v 0 in
        let acc = wput g2 p2 m2 b2 v acc in
        wput g3 p3 m3 b3 v acc
  | w1 :: w2 :: w3 :: w4 :: rest ->
      let { wget = g1; wpos = p1; wmask = m1; wbad = b1 } = w1 in
      let { wget = g2; wpos = p2; wmask = m2; wbad = b2 } = w2 in
      let { wget = g3; wpos = p3; wmask = m3; wbad = b3 } = w3 in
      let { wget = g4; wpos = p4; wmask = m4; wbad = b4 } = w4 in
      let rest = word_rows rest in
      fun v ->
        let acc = wput g1 p1 m1 b1 v 0 in
        let acc = wput g2 p2 m2 b2 v acc in
        let acc = wput g3 p3 m3 b3 v acc in
        wput g4 p4 m4 b4 v acc lor rest v

(* The fields put together in one word, then one store: a value too wide for
   its bitfield hands the record to [slow], the general encoder, which
   reports it, before any byte is written. *)
let word_encode name n words ~slow ~check ~finish =
  let row = word_rows words in
  match check with
  | No_checks ->
      fun v buf off ->
        if off < 0 || off > Bytes.length buf - n then
          encode_too_short name n buf off
        else
          let w = row v in
          if w < 0 then slow v buf off else store_word n buf off w
  | _ ->
      fun v buf off ->
        if off < 0 || off > Bytes.length buf - n then
          encode_too_short name n buf off
        else
          let w = row v in
          if w < 0 then slow v buf off
          else begin
            store_word n buf off w;
            finish buf off
          end

(* A span put down as it is: its width was tested before. *)
let rec span : type a. a Types.typ -> (bytes -> int -> a -> unit) option =
  let string buf at v = Bytes.blit_string v 0 buf at (String.length v) in
  function
  | Byte_array _ -> Some string
  | All_bytes -> Some string
  | All_zeros -> Some string
  | Byte_slice _ ->
      let module Slice = Bytesrw.Bytes.Slice in
      Some
        (fun buf at v ->
          Bytes.blit (Slice.bytes v) (Slice.first v) buf at (Slice.length v))
  | Map { inner; encode; _ } ->
      Option.map (fun b buf at v -> b buf at (encode v)) (span inner)
  | _ -> None
