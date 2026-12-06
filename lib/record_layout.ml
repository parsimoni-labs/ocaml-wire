module T = Types

type num = Uint | Uint64 | Sint64 | Float

type store =
  | Int of { width : int; endian : T.endian; signed : bool }
  | Bits of { base : T.bitfield_base; shift : int; width : int }
  | Bytes of int
  | Num of { bytes : int; endian : T.endian; kind : num }

let leaf : type a. a T.typ -> store option = function
  | T.Uint8 -> Some (Int { width = 8; endian = T.Big; signed = false })
  | T.Int8 -> Some (Int { width = 8; endian = T.Big; signed = true })
  | T.Uint16 endian -> Some (Int { width = 16; endian; signed = false })
  | T.Int16 endian -> Some (Int { width = 16; endian; signed = true })
  | T.Uint32 endian -> Some (Int { width = 32; endian; signed = false })
  | T.Int32 endian -> Some (Int { width = 32; endian; signed = true })
  | T.Uint64 endian -> Some (Num { bytes = 8; endian; kind = Uint64 })
  | T.Int64 endian -> Some (Num { bytes = 8; endian; kind = Sint64 })
  | T.Float32 endian -> Some (Num { bytes = 4; endian; kind = Float })
  | T.Float64 endian -> Some (Num { bytes = 8; endian; kind = Float })
  | T.Uint_var { size = T.Int bytes; endian } when bytes >= 1 && bytes <= 7 ->
      Some (Num { bytes; endian; kind = Uint })
  | T.Byte_array { size = T.Int n } when n >= 0 -> Some (Bytes n)
  | _ -> None

let width_bytes = function
  | Int { width; _ } -> width / 8
  | Bits { base; _ } -> Bitfield.byte_size base
  | Bytes n -> n
  | Num { bytes; _ } -> bytes

let is_word = function Num { bytes = 8; _ } -> true | _ -> false

type word = {
  base : T.bitfield_base;
  order : T.bit_order;
  at : int;
  used : int;
}

let place_bits ~off ~word ~base ~order ~width =
  let total = Bitfield.total_bits base in
  let w =
    match word with
    | Some w
      when Bitfield.equal w.base base && w.order = order
           && w.used + width <= total ->
        w
    | _ -> { base; order; at = off; used = 0 }
  in
  let shift = Bitfield.shift ~bit_order:order ~total ~bits_used:w.used ~width in
  let next = if w.used = 0 then off + Bitfield.byte_size base else off in
  (w, shift, next)

let uint_chunks ~bytes ~endian =
  let rec go at left =
    if left = 0 then []
    else
      let n = if left >= 4 then 4 else if left >= 2 then 2 else 1 in
      let shift =
        8 * match endian with T.Big -> bytes - at - n | T.Little -> at
      in
      (at, n, shift) :: go (at + n) (left - n)
  in
  go 0 bytes
