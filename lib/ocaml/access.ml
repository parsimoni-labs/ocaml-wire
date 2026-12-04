open Wire.Private
open Layout
module T = Types
open Wire_gen.Plan
open Legacy_planner
open Num

type num = Num.t = Tagged | Boxed | Unboxed | Fstar | Fstar64 | Fstar_u

(* {1 Access}

   The buffer the generated code reads, what a walk writes, and how it
   loads a field there: the words, the bitfields and the numbers of a
   record, held as the walk holds integers. *)

(* The buffer the generated code reads: its type, its unchecked accessors, its
   length, the module of its bounds-checked loads and string copies, the
   runtime module that names a buffer of that type, and the parameter that binds it. *)
type src = {
  typ : string;
  u : string;
  len : string;
  checked : string;
  brand : string;
  buf : string;
  unboxed : bool;
      (* Its 32-bit and 64-bit loads give [int32_u] and [int64_u], as on
         OxCaml, where a boxed one would allocate across a module boundary. *)
}

(* The [n] bytes at [pos] of [buf]: a slice of it, or a copy. *)
let bytes_text src ~slice pos n =
  if slice then
    Fmt.str "Bytesrw.Bytes.Slice.make_or_eod buf ~first:%s ~length:%s" pos n
  else Fmt.str "%s.sub_string buf %s %s" src.checked pos n

(* The modules of the 32-bit and 64-bit values [src] loads. *)
let i32 src = if src.unboxed then "Int32_u" else "Int32"
let i64 src = if src.unboxed then "Int64_u" else "Int64"
let rt = "Wire_runtime"
let errors = rt ^ ".Errors"
let error = rt ^ ".Error"

(* The word [x] of a field of 64 bits as an [int64]. Code that holds
   integers as [num] holds the word as its buffer loads it: an [int64], or an
   [int64_u] where it holds integers unboxed or reads its buffer so. *)
let word64 ?(num = Tagged) ~src x =
  match num with
  | Unboxed -> Fmt.str "(U.to_int64 %s)" x
  | Tagged when src.unboxed -> Fmt.str "(Int64_u.to_int64 %s)" x
  | _ -> x

let bytes_src =
  {
    typ = "bytes";
    u = rt ^ ".Unchecked";
    len = "Bytes.length";
    checked = "Bytes";
    brand = rt ^ ".Buf";
    buf = "buf";
    unboxed = false;
  }

(* An F* walk reads a sequence of bytes through the primitives of [P]. *)
let fstar_src =
  {
    typ = "P.buf";
    u = "P";
    len = "P.length";
    checked = "P";
    brand = "P";
    buf = "buf";
    unboxed = false;
  }

(* On OxCaml a function that reads or writes [buf] without keeping it takes it
   [local], so a caller may pass a buffer on its stack. *)
let local_bytes_src =
  {
    bytes_src with
    u = rt ^ ".Target.Local";
    checked = rt ^ ".Target.Local";
    buf = "(buf @ local)";
    unboxed = true;
  }

(* Where a walk failed: a bound, a field's check, or a where clause. *)
type failure = Bounds | Check of field * check | Where | Action of field
type pos = Decision.pos = { var : string option; at : int }

(* What an F* walk states of the code it writes, in bytes of the buffer:
   a binding and, when it reads bytes, the value it holds, or a fact a test
   relies on and the value it is about. Each value is written out down to
   the positions it reads at. *)
type note =
  | Let of { var : string; value : string; holds : string option }
  | Holds of { fact : string; about : string }

(* The [n] bytes at [k] from [o], read big-endian, as F* states them. *)
let window_bytes ~o ~k n =
  if k = 0 then Fmt.str "be buf %s %d" o n
  else Fmt.str "be buf (%s + %d) %d" o k n

type mode = {
  num : num;
  src : src;
  ox : bool;
      (* A 16-bit field is read through a 32-bit load: flambda2 keeps the
         [int32] unboxed, where the stock compiler would box it. *)
  raw32 : bool; (* A 32-bit field is bound as its [int32] too. *)
  ranged : bool;
      (* Whether two bitfields of a word may be tested as one range of the
         word. Only a walk that names no failed field may. *)
  live : Sset.t; (* The variables the walk binds. *)
  exported : Sset.t; (* The outputs the walk hands out. *)
  slots : Sset.t; (* Those of them that are slots. *)
  ahead : Sset.t;
      (* The variables of fields the caller loaded before the walk, which the
         walk reads instead of loading them. *)
  fail : failure -> string;
  decide : Decision.t -> unit;
  note : note -> unit;
}

(* {2 Loads} *)

let endian_suffix = function T.Big -> "be" | T.Little -> "le"
let bit_endian = function T.U8 -> T.Big | T.U16 e | T.U32 e -> e

(* The address [o + k]. *)
let addr num o k =
  if k = 0 then o
  else
    match num with
    | Tagged | Boxed -> Fmt.str "(%s + %d)" o k
    | Unboxed -> Fmt.str "(U.add %s #%dL)" o k
    | Fstar | Fstar64 -> binop Fstar "+" o (string_of_int k)
    | Fstar_u -> binop Fstar_u "+" o (lit Fstar_u k)

(* A load at [o + k]. An [int64_u] position is the offset of the wider loads
   as it is: the address is the buffer plus the position, with the distance
   [k] in the load itself, so a block's loads share one addition. A byte is
   read at the position narrowed to an [int]. *)
let load m ~o ~k ~bytes ~endian =
  let e = endian_suffix endian in
  match (m.num, bytes) with
  | Tagged, (2 | 4 | 8) when m.src.unboxed && m.src.typ = "bytes" -> (
      (* An OxCaml record read untags its offset once and puts the field's
         distance in the load, as the scanner's reads do. *)
      let at =
        if k = 0 then Fmt.str "(Int64_u.of_int %s)" o
        else Fmt.str "(Int64_u.add (Int64_u.of_int %s) #%dL)" o k
      in
      match bytes with
      | 2 -> Fmt.str "(%s.u16%s_at buf %s)" m.src.u e at
      | 4 -> Fmt.str "(%s.i32%s_at buf %s)" m.src.u e at
      | _ -> Fmt.str "(%s.i64%s_at buf %s)" m.src.u e at)
  | (Fstar | Fstar64), (2 | 4) when endian = T.Little ->
      fail_unsupported "the F* rendering of a little-endian load"
  | (Tagged | Boxed | Fstar | Fstar64), _ | (Unboxed | Fstar_u), 1 -> (
      let at =
        match m.num with
        | Tagged | Boxed -> addr Tagged o k
        | Fstar | Fstar64 -> addr Fstar o k
        | Unboxed when k = 0 -> Fmt.str "(B.offset %s)" o
        | Unboxed -> Fmt.str "(B.offset %s + %d)" o k
        | Fstar_u when k = 0 -> Fmt.str "(P.offset %s)" o
        | Fstar_u ->
            binop Fstar "+" (Fmt.str "(P.offset %s)" o) (string_of_int k)
      in
      match bytes with
      | 1 -> Fmt.str "(%s.u8 buf %s)" m.src.u at
      | 2 -> Fmt.str "(%s.u16%s buf %s)" m.src.u e at
      | 4 -> Fmt.str "(%s.i32%s buf %s)" m.src.u e at
      | _ -> Fmt.str "(%s.i64%s buf %s)" m.src.u e at)
  | (Unboxed | Fstar_u), _ -> (
      let at = addr m.num o k in
      match bytes with
      | 2 -> Fmt.str "(%s.u16%s_at buf %s)" m.src.u e at
      | 4 -> Fmt.str "(%s.i32%s_at buf %s)" m.src.u e at
      | _ -> Fmt.str "(%s.i64%s_at buf %s)" m.src.u e at)

(* A 16-bit field read through the 32-bit load that ends or starts on it, when
   that load stays in a prefix of [size] bytes: one load and one byte swap,
   with none of the 16-bit sign and zero extensions a 16-bit swap costs. Only
   OxCaml reads so, into an [int] of 63 bits or an [int64_u]. The high half of
   a [raw] [int] read is shifted on the [int], where the caller's mask makes
   the [int32]'s sign irrelevant, so the word needs no zero extension first;
   otherwise the shift is on the [int32], which zero-extends and needs no
   mask. *)
let u16_in_word m ~lo ~size ~raw ~o ~k ~endian =
  let i32 = i32 m.src in
  let low, high =
    match m.num with
    | Tagged | Boxed | Fstar | Fstar64 ->
        let mask v =
          if raw then Fmt.str "(%s)" v else Fmt.str "(%s land 0xffff)" v
        in
        ( (fun i -> Fmt.kstr mask "%s.to_int %s" i32 i),
          fun i ->
            if raw then Fmt.str "(%s.to_int %s lsr 16)" i32 i
            else
              Fmt.str "(%s.to_int (%s.shift_right_logical %s 16) land 0xffff)"
                i32 i32 i )
    | Unboxed | Fstar_u ->
        let mask v =
          if raw then v else binop m.num "land" v (lit64 m.num "0xffff")
        in
        let of_int32 = int64_of m.num "int32" and u = i64_ops m.num in
        ( (fun i -> Fmt.kstr mask "(%s %s)" of_int32 i),
          fun i ->
            Fmt.kstr mask "(%s.shift_right_logical (%s %s) 16)" u of_int32 i )
  in
  let at k = load m ~o ~k ~bytes:4 ~endian in
  match (m.ox || rep m.num = Unboxed, size, endian) with
  | false, _, _ | _, None, _ -> None
  | _, Some _, T.Big when k >= lo + 2 -> Some (low (at (k - 2)))
  | _, Some size, T.Big when k + 4 <= size -> Some (high (at k))
  | _, Some size, T.Little when k + 4 <= size -> Some (low (at k))
  | _, Some _, T.Little when k >= lo + 2 -> Some (high (at (k - 2)))
  | _ -> None

(* An unsigned value of [bytes] bytes at [k] from [o], from a word when one
   holds it; [size] bounds the bytes a wider load may read and [lo] is the
   first byte a narrower one may. With [raw], the
   value may keep whatever its [int] holds above its [bytes], for a caller that
   masks below them: that mask would cost an instruction the compiler does not
   remove. *)
(* {!unsigned} with integers held as [int64_u], from [word] when a shared
   word holds the value. *)
let unsigned_u m ?size ~lo ~raw ~o ~words ~k ~bytes ~endian word =
  match word with
  | Some a when bytes > 1 && endian = T.Big ->
      let u = i64_ops m.num in
      let shift = 8 * (a + 8 - k - bytes) in
      let shifted =
        if shift = 0 then Fmt.str "w%d" a
        else Fmt.str "(%s.shift_right_logical w%d %d)" u a shift
      in
      if a = k then shifted
      else if shift = 0 then
        binop m.num "land" shifted
          (lit64 m.num
             (Int64.to_string (Int64.pred (Int64.shift_left 1L (8 * bytes)))))
      else
        (* A field inside the word: two shifts, where a shift and a mask may
           cost the compiler a register to hold the mask. *)
        Fmt.str "(%s.shift_right_logical (%s.shift_left w%d %d) %d)" u u a
          (8 * (k - a))
          (64 - (8 * bytes))
  | _ when bytes = 1 && List.mem k words ->
      (* The top byte of a word loaded anyway: one shift. *)
      Fmt.str "(%s.shift_right_logical w%d 56)" (i64_ops m.num) k
  | _ when bytes = 1 ->
      (* A byte from the 16-bit load that ends on it, or else the one that
         starts on it, inside the prefix: no swap, and not at the address of
         a word, which the compiler would share instead of putting the
         distance in the load. *)
      let of_int = int64_of m.num "int" in
      let le16 k =
        Fmt.str "(%s %s)" of_int (load m ~o ~k ~bytes:2 ~endian:T.Little)
      in
      let starts = match size with Some s -> k + 2 <= s | None -> false in
      let ends = Option.is_some size && k >= lo + 1 in
      if ends && not (starts && List.mem (k - 1) words) then
        Fmt.str "(%s.shift_right_logical %s 8)" (i64_ops m.num) (le16 (k - 1))
      else if starts then binop m.num "land" (le16 k) (lit64 m.num "255")
      else Fmt.str "(%s %s)" of_int (load m ~o ~k ~bytes ~endian)
  | _ when bytes = 4 && raw ->
      Fmt.str "(%s %s)" (int64_of m.num "int32") (load m ~o ~k ~bytes ~endian)
  | _ when bytes = 4 ->
      binop m.num "land"
        (Fmt.str "(%s %s)" (int64_of m.num "int32")
           (load m ~o ~k ~bytes ~endian))
        (lit64 m.num "0xffffffff")
  | _ when bytes = 2 -> (
      match u16_in_word m ~lo ~size ~raw ~o ~k ~endian with
      | Some v -> v
      | None ->
          Fmt.str "(%s %s)" (int64_of m.num "int") (load m ~o ~k ~bytes ~endian)
      )
  | _ -> Fmt.str "(%s %s)" (int64_of m.num "int") (load m ~o ~k ~bytes ~endian)

let unsigned m ?size ?(lo = 0) ?(raw = false) ~o ~words ~k ~bytes ~endian () =
  let mask32 v = if raw then v else Fmt.str "(%s land mask32)" v in
  let word = List.find_opt (fun a -> a <= k && k + bytes <= a + 8) words in
  match (m.num, word) with
  | Fstar, Some a when bytes = 1 || endian = T.Big ->
      let shift = 8 * (a + 8 - k - bytes) in
      let v =
        if shift = 0 then Fmt.str "(P.to_int w%d)" a
        else Fmt.str "(P.to_int (P.shift_right_logical w%d %d))" a shift
      in
      if a = k || raw then v
      else if bytes = 4 then binop Fstar "land" v "mask32"
      else binop Fstar "land" v (Fmt.str "0x%x" ((1 lsl (8 * bytes)) - 1))
  | Fstar, _ when bytes = 4 ->
      let v = Fmt.str "(P.int32_to_int %s)" (load m ~o ~k ~bytes ~endian) in
      if raw then v else binop Fstar "land" v "mask32"
  | Fstar, _ -> load m ~o ~k ~bytes ~endian
  | Tagged, Some a when bytes = 1 || endian = T.Big ->
      let i64 = i64 m.src and shift = 8 * (a + 8 - k - bytes) in
      let v =
        if shift = 0 then Fmt.str "%s.to_int w%d" i64 a
        else Fmt.str "%s.to_int (%s.shift_right_logical w%d %d)" i64 i64 a shift
      in
      if a = k || raw then Fmt.str "(%s)" v
      else if bytes = 4 then mask32 v
      else Fmt.str "(%s land 0x%x)" v ((1 lsl (8 * bytes)) - 1)
  | (Unboxed | Fstar_u), _ ->
      unsigned_u m ?size ~lo ~raw ~o ~words ~k ~bytes ~endian word
  | (Boxed | Fstar64), Some a when bytes = 1 || endian = T.Big ->
      let shift = 8 * (a + 8 - k - bytes) in
      let shifted =
        if shift = 0 then Fmt.str "w%d" a
        else Fmt.str "(%s.shift_right_logical w%d %d)" (i64_ops m.num) a shift
      in
      if a = k || raw then shifted
      else
        binop m.num "land" shifted
          (lit64 m.num
             (Int64.to_string (Int64.pred (Int64.shift_left 1L (8 * bytes)))))
  | (Boxed | Fstar64), _ when bytes = 4 ->
      let v =
        Fmt.str "(%s %s)" (int64_of m.num "int32") (load m ~o ~k ~bytes ~endian)
      in
      if raw then v else binop m.num "land" v (lit64 m.num "0xffffffff")
  | (Boxed | Fstar64), _ ->
      Fmt.str "(%s %s)" (int64_of m.num "int") (load m ~o ~k ~bytes ~endian)
  | Tagged, _ when bytes = 4 ->
      Fmt.kstr mask32 "%s.to_int %s" (i32 m.src) (load m ~o ~k ~bytes ~endian)
  | Tagged, _ when bytes = 2 -> (
      match u16_in_word m ~lo ~size ~raw ~o ~k ~endian with
      | Some v -> v
      | None -> load m ~o ~k ~bytes ~endian)
  | Tagged, _ -> load m ~o ~k ~bytes ~endian

(* The unsigned integer of [bytes] bytes at [k] from [o], 1 to 7 of them, as
   the loads of 4, 2 and 1 bytes that make it. *)
let uint m ~o ~k ~bytes ~endian =
  let piece (at, n, shift) =
    let v = unsigned m ~o ~words:[] ~k:(k + at) ~bytes:n ~endian () in
    if shift = 0 then v
    else
      match rep m.num with
      | Tagged -> Fmt.str "(%s lsl %d)" v shift
      | _ -> Fmt.str "(%s.shift_left %s %d)" (i64_ops m.num) v shift
  in
  match List.map piece (uint_chunks ~bytes ~endian) with
  | [] -> lit m.num 0
  | v :: vs -> List.fold_left (fun acc v -> binop m.num "lor" acc v) v vs

(* A field's plain value, at [k] from [o]: from the variable [bitword] of a
   bitfield's word when it has one. A field of 64 bits is the word its load
   gives, an [int64], or an [int64_u] on OxCaml. *)
let value m ?size ?lo ?bitword ~o ~words ~k f =
  let sign v width =
    match m.num with
    | Fstar | Fstar64 | Fstar_u ->
        fail_unsupported "the F* rendering of a signed field"
    | Tagged ->
        Fmt.str "((%s lsl (Sys.int_size - %d)) asr (Sys.int_size - %d))" v width
          width
    | Boxed | Unboxed ->
        let u = i64_ops m.num in
        Fmt.str "(%s.shift_right (%s.shift_left %s %d) %d)" u u v (64 - width)
          (64 - width)
  in
  match f.store with
  | Bits { base; shift; width } -> (
      let whole = shift + width = 8 * Bitfield.byte_size base in
      let word =
        match bitword with
        | Some v -> v
        | None ->
            unsigned m ?size ?lo ~raw:(not whole) ~o ~words ~k:(k + f.offset)
              ~bytes:(Bitfield.byte_size base) ~endian:(bit_endian base) ()
      in
      match m.num with
      | Tagged ->
          let v =
            if shift = 0 then word else Fmt.str "(%s lsr %d)" word shift
          in
          if whole then v else Fmt.str "(%s land %s)" v (mask width)
      | Fstar ->
          let v =
            if shift = 0 then word
            else binop Fstar "lsr" word (string_of_int shift)
          in
          let mask =
            if width <= 30 then mask width
            else binop Fstar "lsr" "mask32" (string_of_int (32 - width))
          in
          if whole then v else binop Fstar "land" v mask
      | Boxed | Unboxed | Fstar64 | Fstar_u ->
          let u = i64_ops m.num in
          let v =
            if shift = 0 then word
            else Fmt.str "(%s.shift_right_logical %s %d)" u word shift
          in
          if whole then v
          else
            binop m.num "land" v
              (lit64 m.num
                 (Int64.to_string (Int64.pred (Int64.shift_left 1L width)))))
  | Int { width = 32; signed = true; endian } when m.num = Tagged ->
      Fmt.str "(%s.to_int %s)" (i32 m.src)
        (load m ~o ~k:(k + f.offset) ~bytes:4 ~endian)
  | Int { width; signed; endian } ->
      (* The sign extension drops what an [int64] holds above the field. *)
      let raw = signed && rep m.num = Boxed in
      let v =
        unsigned m ?size ?lo ~raw ~o ~words ~k:(k + f.offset) ~bytes:(width / 8)
          ~endian ()
      in
      if signed then sign v width else v
  | Num _ when is_fstar m.num ->
      fail_unsupported
        "the F* rendering of a 64-bit integer, a float or a uint field"
  | Num { bytes = 8; endian; _ } -> load m ~o ~k:(k + f.offset) ~bytes:8 ~endian
  | Num { bytes; endian; _ } -> uint m ~o ~k:(k + f.offset) ~bytes ~endian
  | Bytes _ when is_fstar m.num ->
      fail_unsupported "the F* rendering of a byte string"
  | Bytes n ->
      Fmt.str "(%s.sub_string buf %s %d)" m.src.checked
        (addr Tagged o (k + f.offset))
        n
