type t = int

let of_bytes = Bytes.length
let narrow t n = Int.max 0 (Int.min t n)
let to_int t = t
let pp = Fmt.int
