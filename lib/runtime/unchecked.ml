(* Reads with no bounds check, for a caller that has already checked the span
   it reads from: [Codec.decode] reads a record's fixed fields this way after
   checking the record's extent. The [paranoid] profile checks them anyway. *)

open Prims

let checked = Paranoid.enabled

let[@inline] u8 buf off =
  if Paranoid.enabled then Bytes.get_uint8 buf off
  else Char.code (Bytes.unsafe_get buf off)

let[@inline] u16le buf off =
  if Paranoid.enabled then Bytes.get_uint16_le buf off
  else if Sys.big_endian then swap16 (get16 buf off)
  else get16 buf off

let[@inline] u16be buf off =
  if Paranoid.enabled then Bytes.get_uint16_be buf off
  else if Sys.big_endian then get16 buf off
  else swap16 (get16 buf off)

let[@inline] i32le buf off =
  if Paranoid.enabled then Bytes.get_int32_le buf off
  else if Sys.big_endian then swap32 (get32 buf off)
  else get32 buf off

let[@inline] i32be buf off =
  if Paranoid.enabled then Bytes.get_int32_be buf off
  else if Sys.big_endian then get32 buf off
  else swap32 (get32 buf off)

let[@inline] set_u8 buf off v =
  if Paranoid.enabled then Bytes.set_uint8 buf off v
  else Bytes.unsafe_set buf off (Char.unsafe_chr (v land 0xff))

let[@inline] set_u16le buf off v =
  if Paranoid.enabled then Bytes.set_uint16_le buf off v
  else if Sys.big_endian then set16 buf off (swap16 v)
  else set16 buf off v

let[@inline] set_u16be buf off v =
  if Paranoid.enabled then Bytes.set_uint16_be buf off v
  else if Sys.big_endian then set16 buf off v
  else set16 buf off (swap16 v)

let[@inline] set_i32le buf off v =
  if Paranoid.enabled then Bytes.set_int32_le buf off v
  else if Sys.big_endian then set32 buf off (swap32 v)
  else set32 buf off v

let[@inline] set_i32be buf off v =
  if Paranoid.enabled then Bytes.set_int32_be buf off v
  else if Sys.big_endian then set32 buf off v
  else set32 buf off (swap32 v)

let[@inline] i64le buf off =
  if Paranoid.enabled then Bytes.get_int64_le buf off
  else if Sys.big_endian then swap64 (get64 buf off)
  else get64 buf off

let[@inline] i64be buf off =
  if Paranoid.enabled then Bytes.get_int64_be buf off
  else if Sys.big_endian then get64 buf off
  else swap64 (get64 buf off)

let[@inline] set_i64le buf off v =
  if Paranoid.enabled then Bytes.set_int64_le buf off v
  else if Sys.big_endian then set64 buf off (swap64 v)
  else set64 buf off v

let[@inline] set_i64be buf off v =
  if Paranoid.enabled then Bytes.set_int64_be buf off v
  else if Sys.big_endian then set64 buf off v
  else set64 buf off (swap64 v)

(* A word has a zero byte exactly when this is not zero (Mycroft's test):
   the scans below step over 8 bytes that hold none with one load. *)
let[@inline] holds_zero w =
  not
    (Int64.equal
       (Int64.logand
          (Int64.logand (Int64.sub w 0x0101010101010101L) (Int64.lognot w))
          0x8080808080808080L)
       0L)

let rec zero_bytes buf i stop =
  i >= stop || (u8 buf i = 0 && zero_bytes buf (i + 1) stop)

let rec zero_words buf i stop =
  if i > stop - 8 then zero_bytes buf i stop
  else Int64.equal (i64le buf i) 0L && zero_words buf (i + 8) stop

let zeros buf first n = zero_words buf first (first + n)

let rec nul_byte buf first i stop =
  if i >= stop then -1
  else if u8 buf i = 0 then i + 1 - first
  else nul_byte buf first (i + 1) stop

let rec nul_word buf first i stop =
  if i > stop - 8 || holds_zero (i64le buf i) then nul_byte buf first i stop
  else nul_word buf first (i + 8) stop

let nul_end buf first n = nul_word buf first first (first + n)

let[@inline] blit_string s buf off =
  let len = String.length s in
  if Paranoid.enabled then Bytes.blit_string s 0 buf off len
  else Bytes.unsafe_blit_string s 0 buf off len

let[@inline] sub_string buf off n = Bytes.sub_string buf off n
