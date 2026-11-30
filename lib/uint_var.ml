let read endian buf off size =
  match (endian : Types.endian) with
  | Big -> UInt63.be buf off ~size
  | Little -> UInt63.le buf off ~size

let write endian buf off size v =
  match (endian : Types.endian) with
  | Big -> UInt63.set_be buf off ~size v
  | Little -> UInt63.set_le buf off ~size v
