module Int64_u = Stdlib_upstream_compatible.Int64_u
module Int32_u = Stdlib_upstream_compatible.Int32_u

type cell = { mutable cell : int64_u }

external swap16 : int -> int @@ portable = "%bswap16"
external swap32 : int32 -> int32 @@ portable = "%bswap_int32"
external swap64 : int64 -> int64 @@ portable = "%bswap_int64"

(* The paranoid profile checks that [off] fits an [int] before narrowing it,
   so an offset that would wrap raises instead. *)
let[@inline always] offset off =
  let o = Int64_u.to_int off in
  if Paranoid.enabled && Int64_u.compare (Int64_u.of_int o) off <> 0 then
    invalid_arg "index out of bounds";
  o

external unsigned_compare : int64_u -> int64_u -> int @@ portable
  = "%int64#_unsigned_compare"

(* [Float32.to_bits] on unboxed integers, so that a write calls nothing that
   boxes: a signalling NaN keeps the top 23 bits of its payload. *)
let[@inline always] float32_bits x =
  let d = Int64_u.bits_of_float x in
  let payload =
    Int64_u.to_int
      (Int64_u.shift_right_logical
         (Int64_u.logand d #0x000F_FFFF_FFFF_FFFFL)
         29)
  in
  if
    Int64_u.equal
      (Int64_u.logand d #0x7FF8_0000_0000_0000L)
      #0x7FF0_0000_0000_0000L
    && payload <> 0
  then
    Int32_u.of_int
      ((Int64_u.to_int (Int64_u.shift_right_logical d 63) lsl 31)
      lor 0x7F80_0000 lor payload)
  else Int32_u.bits_of_float x

module Local = struct
  external get8 : bytes @ local -> int -> char @@ portable = "%bytes_unsafe_get"
  external set8 : bytes @ local -> int -> char -> unit @@ portable = "%bytes_unsafe_set"
  external safe_get8 : bytes @ local -> int -> char @@ portable = "%bytes_safe_get"
  external safe_set8 : bytes @ local -> int -> char -> unit @@ portable = "%bytes_safe_set"
  external get16 : bytes @ local -> int -> int @@ portable = "%caml_bytes_get16u"
  external get32 : bytes @ local -> int -> int32 @@ portable = "%caml_bytes_get32u"
  external get64 : bytes @ local -> int -> int64 @@ portable = "%caml_bytes_get64u"
  external safe_get16 : bytes @ local -> int -> int @@ portable = "%caml_bytes_get16"
  external safe_get32 : bytes @ local -> int -> int32 @@ portable = "%caml_bytes_get32"
  external safe_get64 : bytes @ local -> int -> int64 @@ portable = "%caml_bytes_get64"
  external set16 : bytes @ local -> int -> int -> unit @@ portable = "%caml_bytes_set16u"
  external set32 : bytes @ local -> int -> int32 -> unit @@ portable = "%caml_bytes_set32u"
  external set64 : bytes @ local -> int -> int64 -> unit @@ portable = "%caml_bytes_set64u"

  external safe_set16 : bytes @ local -> int -> int -> unit @@ portable
    = "%caml_bytes_set16"

  external safe_set32 : bytes @ local -> int -> int32 -> unit @@ portable
    = "%caml_bytes_set32"

  external safe_set64 : bytes @ local -> int -> int64 -> unit @@ portable
    = "%caml_bytes_set64"

  let[@inline always] g16 b o =
    if Paranoid.enabled then safe_get16 b o else get16 b o

  let[@inline always] g32 b o =
    if Paranoid.enabled then safe_get32 b o else get32 b o

  let[@inline always] g64 b o =
    if Paranoid.enabled then safe_get64 b o else get64 b o

  let[@inline always] s16 b o v =
    if Paranoid.enabled then safe_set16 b o v else set16 b o v

  let[@inline always] s32 b o v =
    if Paranoid.enabled then safe_set32 b o v else set32 b o v

  let[@inline always] s64 b o v =
    if Paranoid.enabled then safe_set64 b o v else set64 b o v

  let[@inline always] be16 v = if Sys.big_endian then v else swap16 v
  let[@inline always] le16 v = if Sys.big_endian then swap16 v else v
  let[@inline always] be32 v = if Sys.big_endian then v else swap32 v
  let[@inline always] le32 v = if Sys.big_endian then swap32 v else v
  let[@inline always] be64 v = if Sys.big_endian then v else swap64 v
  let[@inline always] le64 v = if Sys.big_endian then swap64 v else v

  let[@inline always] u8 b o =
    Char.code (if Paranoid.enabled then safe_get8 b o else get8 b o)

  let[@inline always] u16be b o = be16 (g16 b o)
  let[@inline always] u16le b o = le16 (g16 b o)
  let[@inline always] i32be b o = Int32_u.of_int32 (be32 (g32 b o))
  let[@inline always] i32le b o = Int32_u.of_int32 (le32 (g32 b o))
  let[@inline always] i64be b o = Int64_u.of_int64 (be64 (g64 b o))
  let[@inline always] i64le b o = Int64_u.of_int64 (le64 (g64 b o))

  (* The same reads at an [int64_u] offset: the address is the buffer plus the
     offset, with no tagging, so the compiler adds a constant distance in the
     load itself. The paranoid profile narrows the offset and checks the read
     as the [int] reads do. *)
  external get16_at : bytes @ local -> int64_u -> int @@ portable
    = "%caml_bytes_get16u_indexed_by_int64#"

  external get32_at : bytes @ local -> int64_u -> int32 @@ portable
    = "%caml_bytes_get32u_indexed_by_int64#"

  external get64_at : bytes @ local -> int64_u -> int64 @@ portable
    = "%caml_bytes_get64u_indexed_by_int64#"

  let[@inline always] u16be_at b o =
    if Paranoid.enabled then u16be b (offset o) else be16 (get16_at b o)

  let[@inline always] u16le_at b o =
    if Paranoid.enabled then u16le b (offset o) else le16 (get16_at b o)

  let[@inline always] i32be_at b o =
    if Paranoid.enabled then i32be b (offset o)
    else Int32_u.of_int32 (be32 (get32_at b o))

  let[@inline always] i32le_at b o =
    if Paranoid.enabled then i32le b (offset o)
    else Int32_u.of_int32 (le32 (get32_at b o))

  let[@inline always] i64be_at b o =
    if Paranoid.enabled then i64be b (offset o)
    else Int64_u.of_int64 (be64 (get64_at b o))

  let[@inline always] i64le_at b o =
    if Paranoid.enabled then i64le b (offset o)
    else Int64_u.of_int64 (le64 (get64_at b o))

  let[@inline always] set_u8 b o v =
    let c = Char.unsafe_chr (v land 0xff) in
    if Paranoid.enabled then safe_set8 b o c else set8 b o c

  let[@inline always] set_u16be b o v = s16 b o (be16 v)
  let[@inline always] set_u16le b o v = s16 b o (le16 v)
  let[@inline always] set_i32be b o v = s32 b o (be32 (Int32_u.to_int32 v))
  let[@inline always] set_i32le b o v = s32 b o (le32 (Int32_u.to_int32 v))

  (* The low 32 bits of an [int64_u], swapped as 64 bits: an [int32] swap
     sign-extends its result, which the store then drops. *)
  let[@inline always] w32 big v =
    let v = Int64_u.to_int64 v in
    Int64.to_int32
      (if big = Sys.big_endian then v
       else Int64.shift_right_logical (swap64 v) 32)

  let[@inline always] set_u32be b o v = s32 b o (w32 true v)
  let[@inline always] set_u32le b o v = s32 b o (w32 false v)
  (* OxCaml fences every 64-bit store to memory on arm64 and no narrower one,
     so a 64-bit value goes out as two 32-bit stores. *)
  let[@inline always] set_i64be b o v =
    let v = Int64_u.to_int64 v in
    if Sys.big_endian then s64 b o v
    else begin
      s32 b o (be32 (Int64.to_int32 (Int64.shift_right_logical v 32)));
      s32 b (o + 4) (be32 (Int64.to_int32 v))
    end

  let[@inline always] set_i64le b o v =
    let v = Int64_u.to_int64 v in
    if Sys.big_endian then s64 b o (swap64 v)
    else begin
      s32 b o (Int64.to_int32 v);
      s32 b (o + 4) (Int64.to_int32 (Int64.shift_right_logical v 32))
    end

  (* The checked reads test the span against the length themselves, as one
     comparison the compiler shares with the caller's own use of the length,
     and raise what [Bytes]' do. *)
  let[@inline never] out_of_bounds () = invalid_arg "index out of bounds"

  let[@inline always] check b o n =
    if o < 0 || o > Bytes.length b - n then out_of_bounds ()

  (* The same writes at an [int64_u] offset, as the [_at] reads: the store
     adds a constant distance itself. The paranoid profile narrows the offset
     and checks the write as the [int] writes do. *)
  external set16_at : bytes @ local -> int64_u -> int -> unit @@ portable
    = "%caml_bytes_set16u_indexed_by_int64#"

  external set32_at : bytes @ local -> int64_u -> int32 -> unit @@ portable
    = "%caml_bytes_set32u_indexed_by_int64#"

  external set64_at : bytes @ local -> int64_u -> int64 -> unit @@ portable
    = "%caml_bytes_set64u_indexed_by_int64#"

  let[@inline always] set_u16be_at b o v =
    if Paranoid.enabled then set_u16be b (offset o) v
    else set16_at b o (be16 v)

  let[@inline always] set_u16le_at b o v =
    if Paranoid.enabled then set_u16le b (offset o) v
    else set16_at b o (le16 v)

  let[@inline always] set_i32be_at b o v =
    if Paranoid.enabled then set_i32be b (offset o) v
    else set32_at b o (be32 (Int32_u.to_int32 v))

  let[@inline always] set_i32le_at b o v =
    if Paranoid.enabled then set_i32le b (offset o) v
    else set32_at b o (le32 (Int32_u.to_int32 v))

  let[@inline always] set_u32be_at b o v =
    if Paranoid.enabled then set_u32be b (offset o) v
    else set32_at b o (w32 true v)

  let[@inline always] set_u32le_at b o v =
    if Paranoid.enabled then set_u32le b (offset o) v
    else set32_at b o (w32 false v)

  let[@inline always] set_i64be_at b o v =
    if Paranoid.enabled then set_i64be b (offset o) v
    else
      let w = Int64_u.to_int64 v in
      if Sys.big_endian then set64_at b o w
      else begin
        set32_at b o (be32 (Int64.to_int32 (Int64.shift_right_logical w 32)));
        set32_at b (Int64_u.add o #4L) (be32 (Int64.to_int32 w))
      end

  let[@inline always] set_i64le_at b o v =
    if Paranoid.enabled then set_i64le b (offset o) v
    else
      let w = Int64_u.to_int64 v in
      if Sys.big_endian then set64_at b o (swap64 w)
      else begin
        set32_at b o (Int64.to_int32 w);
        set32_at b (Int64_u.add o #4L)
          (Int64.to_int32 (Int64.shift_right_logical w 32))
      end

  let[@inline always] get_uint8 b o =
    check b o 1;
    Char.code (get8 b o)

  let[@inline always] get_uint16_be b o =
    check b o 2;
    be16 (get16 b o)

  let[@inline always] get_uint16_le b o =
    check b o 2;
    le16 (get16 b o)

  let[@inline always] get_int32_be b o =
    check b o 4;
    Int32_u.of_int32 (be32 (get32 b o))

  let[@inline always] get_int32_le b o =
    check b o 4;
    Int32_u.of_int32 (le32 (get32 b o))

  let[@inline always] get_int64_be b o =
    check b o 8;
    Int64_u.of_int64 (be64 (get64 b o))

  let[@inline always] get_int64_le b o =
    check b o 8;
    Int64_u.of_int64 (le64 (get64 b o))

  (* A word has a zero byte exactly when this is not zero (Mycroft's test):
     the scans below step over 8 bytes that hold none with one load. *)
  let[@inline always] holds_zero w =
    not
      (Int64.equal
         (Int64.logand
            (Int64.logand (Int64.sub w 0x0101010101010101L) (Int64.lognot w))
            0x8080808080808080L)
         0L)

  let rec zero_bytes (b @ local) i stop =
    i >= stop || (u8 b i = 0 && zero_bytes b (i + 1) stop)

  let rec zero_words (b @ local) i stop =
    if i > stop - 8 then zero_bytes b i stop
    else Int64.equal (g64 b i) 0L && zero_words b (i + 8) stop

  let zeros b first n = zero_words b first (first + n)

  let rec nul_byte (b @ local) first i stop =
    if i >= stop then -1
    else if u8 b i = 0 then i + 1 - first
    else nul_byte b first (i + 1) stop

  let rec nul_word (b @ local) first i stop =
    if i > stop - 8 || holds_zero (g64 b i) then nul_byte b first i stop
    else nul_word b first (i + 8) stop

  let nul_end b first n = nul_word b first first (first + n)

  let sub_string b o n =
    if o < 0 || n < 0 || o > Bytes.length b - n then
      invalid_arg "String.sub / Bytes.sub";
    let r = Bytes.create n in
    for i = 0 to n - 1 do
      Bytes.unsafe_set r i (get8 b (o + i))
    done;
    Bytes.unsafe_to_string r

  let[@inline] unsafe_blit_string s so b o n =
    Bytes.unsafe_blit_string s so b o n

  let[@inline] blit_string s b o =
    let n = String.length s in
    if Paranoid.enabled then Bytes.blit_string s 0 b o n
    else Bytes.unsafe_blit_string s 0 b o n
end
