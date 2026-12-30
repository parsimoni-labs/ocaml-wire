(* Codecs covering what the generator specialises, and one it hands back to
   the codec. Each constructor is a top-level function, so the generated code
   calls it by name. *)

open Wire

type ipv4 =
  UInt8.t
  * UInt8.t
  * UInt16.t
  * UInt16.t
  * UInt16.t
  * UInt8.t
  * UInt8.t
  * UInt16.t
  * SInt32.t
  * UInt32.t

type checked = int * int * UInt16.t * UInt8.t * UInt8.t

type mixed =
  UInt16.t * SInt16.t * SInt8.t * SInt16.t * UInt32.t * SInt32.t * int * int

let ipv4_make vihl tos len id ff ttl proto sum src dst =
  (vihl, tos, len, id, ff, ttl, proto, sum, src, dst)

let ipv4_frag =
  Codec.(Field.make "Frag" uint16be $ fun (_, _, _, _, x, _, _, _, _, _) -> x)

let ipv4_proto =
  Codec.(Field.make "Proto" uint8 $ fun (_, _, _, _, _, _, x, _, _, _) -> x)

let ipv4_src =
  Codec.(Field.make "Src" int32be $ fun (_, _, _, _, _, _, _, _, x, _) -> x)

let ipv4_dst =
  Codec.(Field.make "Dst" uint32be $ fun (_, _, _, _, _, _, _, _, _, x) -> x)

let ipv4 =
  Codec.make "IPv4" ipv4_make
    Codec.
      [
        (Field.make "VersionIHL" uint8 $ fun (x, _, _, _, _, _, _, _, _, _) -> x);
        (Field.make "TOS" uint8 $ fun (_, x, _, _, _, _, _, _, _, _) -> x);
        (Field.make "Length" uint16be $ fun (_, _, x, _, _, _, _, _, _, _) -> x);
        (Field.make "Id" uint16be $ fun (_, _, _, x, _, _, _, _, _, _) -> x);
        ipv4_frag;
        (Field.make "TTL" uint8 $ fun (_, _, _, _, _, x, _, _, _, _) -> x);
        ipv4_proto;
        (Field.make "Sum" uint16be $ fun (_, _, _, _, _, _, _, x, _, _) -> x);
        ipv4_src;
        ipv4_dst;
      ]

let checked_make version ihl len ttl proto = (version, ihl, len, ttl, proto)

let checked_proto =
  Codec.(
    Field.make "Proto"
      (enum "Proto" [ ("icmp", 1); ("tcp", 6); ("udp", 17) ] uint8)
    $ fun (_, _, _, _, x) -> x)

let checked_ihl = Field.make "IHL" (bits ~width:4 U8)

let checked_len =
  Field.make "Length" uint16be ~where:(fun len ->
      Expr.(Field.ref len >= Field.ref checked_ihl lsl int 2))

let checked_ttl =
  Field.make "TTL" uint8 ~where:(fun self -> Expr.(Field.ref self > int 0))

let checked =
  Codec.make "Checked" checked_make
    Codec.
      [
        ( Field.make "Version" (bits ~width:4 U8) ~where:(fun self ->
              Expr.(Field.ref self = int 4))
        $ fun (x, _, _, _, _) -> x );
        (checked_ihl $ fun (_, x, _, _, _) -> x);
        (checked_len $ fun (_, _, x, _, _) -> x);
        (checked_ttl $ fun (_, _, _, x, _) -> x);
        checked_proto;
      ]

let checked_stats =
  let ttl = Field.ref checked_ttl and ihl = Field.ref checked_ihl in
  let len = Field.ref checked_len in
  Reduce.(
    pair
      (count Expr.(ttl <> (previous ~first:(int 63) ttl + int 1) land int 0xFF))
      (pair
         (pair (sum Expr.(len - (ihl lsl int 2))) (min ttl))
         (pair
            (max (Expr.previous ~first:(int 0) len))
            (pair (any Expr.(ttl = int 64)) (all Expr.(ihl >= int 5))))))

let checked_hash =
  let ttl = Field.ref checked_ttl and ihl = Field.ref checked_ihl in
  let len = Field.ref checked_len in
  let prime = int (Int64.to_int 0x100000001b3L) in
  let fnv acc = Expr.(acc lxor len * prime lxor ttl * prime) in
  let mixed acc =
    let before = Expr.(previous ~first:(int 9) ttl) in
    Expr.(
      if_then_else
        (ihl > int 9)
        (before - (acc lsl int 7))
        ((acc land int 0xFFFF_FFF) + (len * before) + (int 3 lor acc)))
  in
  Reduce.(
    pair
      (fold ~init:(Int64.to_int 0xcbf29ce484222325L) fnv)
      (pair
         (count Expr.(ttl <> previous ~first:(int 63) ttl + int 1))
         (fold ~init:(-1) mixed)))

type where_bits = int * int * UInt16.t

let where_bits =
  let a =
    Field.make "A" (bits ~width:4 U8) ~where:(fun a ->
        Expr.(Field.ref a <= int 3))
  in
  Codec.make "WhereBits"
    (fun a b c -> (a, b, c))
    Codec.
      [
        (a $ fun (x, _, _) -> x);
        ( Field.make "B" (bits ~width:4 U8) ~where:(fun self ->
              Expr.(Field.ref self <= int 3))
        $ fun (_, x, _) -> x );
        (Field.make "C" uint16be $ fun (_, _, x) -> x);
      ]

type cut_sub = UInt16.t * UInt16.t * UInt16.t

let cut_sub =
  Codec.make "CutSub"
    (fun a b c -> (a, b, c))
    Codec.
      [
        (Field.make "A" uint16be $ fun (x, _, _) -> x);
        ( Field.make "B" uint16be ~where:(fun self ->
              Expr.(Field.ref self >= int 8))
        $ fun (_, x, _) -> x );
        (Field.make "C" uint16be $ fun (_, _, x) -> x);
      ]

type 'a cut = UInt8.t * string * 'a

let cut name sub =
  let n = Field.make "N" uint8 in
  Codec.make name
    (fun n s x -> (n, s, x))
    Codec.
      [
        (n $ fun (x, _, _) -> x);
        (Field.make "S" (byte_array ~size:(Field.ref n)) $ fun (_, x, _) -> x);
        (sub n $ fun (_, _, x) -> x);
      ]

let cut_plain = cut "CutPlain" (fun _ -> Field.make "X" (codec cut_sub))

let cut_gated =
  cut "CutGated" (fun n ->
      Field.optional "X" ~present:Expr.(Field.ref n = int 0) (codec cut_sub))

let cut_region =
  cut "CutRegion" (fun n ->
      Field.make "X"
        (nested_at_most ~size:Expr.(Field.ref n + int 4) (codec cut_sub)))

let mixed_make a b c d e f g h = (a, b, c, d, e, f, g, h)
let mixed_b = Codec.(Field.make "B" int16 $ fun (_, x, _, _, _, _, _, _) -> x)
let mixed_e = Codec.(Field.make "E" uint32 $ fun (_, _, _, _, x, _, _, _) -> x)
let mixed_f = Codec.(Field.make "F" int32 $ fun (_, _, _, _, _, x, _, _) -> x)

let mixed_h =
  Codec.(
    Field.make "H" (bits ~width:11 U16) $ fun (_, _, _, _, _, _, _, x) -> x)

let mixed =
  Codec.make "Mixed" mixed_make
    Codec.
      [
        (Field.make "A" uint16 $ fun (x, _, _, _, _, _, _, _) -> x);
        mixed_b;
        (Field.make "C" int8 $ fun (_, _, x, _, _, _, _, _) -> x);
        (Field.make "D" int16be $ fun (_, _, _, x, _, _, _, _) -> x);
        mixed_e;
        mixed_f;
        (Field.make "G" (bits ~width:5 U16) $ fun (_, _, _, _, _, _, x, _) -> x);
        mixed_h;
      ]

type small = UInt8.t * UInt16.t

let small_make a b = (a, b)

let small =
  Codec.make "Small" small_make
    Codec.
      [
        (Field.make "Type" uint8 $ fun (x, _) -> x);
        (Field.make "local_" uint16be $ fun (_, x) -> x);
      ]

type tail = UInt8.t * UInt8.t * UInt8.t * UInt8.t * UInt32.t * UInt8.t * UInt8.t

let tail_make a b c d e f g = (a, b, c, d, e, f, g)
let tail_code = enum "TailCode" [ ("Low", 1); ("High", 2) ] uint8

let tail =
  Codec.make "Tail" tail_make
    Codec.
      [
        (Field.make "a" uint8 $ fun (x, _, _, _, _, _, _) -> x);
        (Field.make "b" uint8 $ fun (_, x, _, _, _, _, _) -> x);
        (Field.make "c" tail_code $ fun (_, _, x, _, _, _, _) -> x);
        (Field.make "d" tail_code $ fun (_, _, _, x, _, _, _) -> x);
        (Field.make "e" uint32be $ fun (_, _, _, _, x, _, _) -> x);
        (Field.make "f" uint8 $ fun (_, _, _, _, _, x, _) -> x);
        (Field.make "g" uint8 $ fun (_, _, _, _, _, _, x) -> x);
      ]

type lanes = int * int * UInt8.t * int * int * int * int

let lanes_make a b c d e f g = (a, b, c, d, e, f, g)
let lanes_a = Field.make "A" (bits ~width:4 U8)
let lanes_c = Field.make "C" uint8
let lanes_b = Field.make "B" (bits ~width:4 U8)
let lanes_e = Field.make "E" (bits ~width:5 U16be)

let lanes =
  Codec.make "Lanes" lanes_make
    Codec.
      [
        (lanes_a $ fun (x, _, _, _, _, _, _) -> x);
        (lanes_b $ fun (_, x, _, _, _, _, _) -> x);
        (lanes_c $ fun (_, _, x, _, _, _, _) -> x);
        (Field.make "D" (bits ~width:3 U16be) $ fun (_, _, _, x, _, _, _) -> x);
        (lanes_e $ fun (_, _, _, _, x, _, _) -> x);
        (Field.make "F" (bits ~width:6 U16be) $ fun (_, _, _, _, _, x, _) -> x);
        (Field.make "G" (bits ~width:2 U16be) $ fun (_, _, _, _, _, _, x) -> x);
      ]

let lanes_stats =
  let a = Field.ref lanes_a and c = Field.ref lanes_c in
  let e = Field.ref lanes_e in
  Reduce.(
    pair
      (count Expr.(c <> (previous ~first:(int 255) c + int 1) land int 0xFF))
      (pair
         (pair (sum Expr.(a + e)) (min Expr.(c lxor a)))
         (pair
            (max (Expr.previous ~first:(int 7) e))
            (pair (any Expr.(e > a)) (all Expr.(c >= a))))))

let lanes_byte =
  let c = Field.ref lanes_c in
  Reduce.(
    pair
      (count Expr.(c <> (previous ~first:(int 255) c + int 1) land int 0xFF))
      (pair
         (pair
            (min Expr.((c lsr int 1) lxor int 0x55))
            (max (Expr.previous ~first:(int 7) c)))
         (pair
            (any Expr.(c > int 100))
            (all Expr.((c lsl int 1) land int 0xFF <> int 2)))))

let lanes_nibbles =
  let a = Field.ref lanes_a and b = Field.ref lanes_b in
  Reduce.(
    pair
      (count Expr.(a = b))
      (pair
         (min Expr.((a + int 300 - b) land int 0xF))
         (pair
            (max Expr.((a lsl int 2) + b))
            (any Expr.(previous ~first:(int 0) (a + b) > int 20)))))

let lanes_hash =
  let prime = int (Int64.to_int 0x100000001b3L) in
  Reduce.fold
    ~init:(Int64.to_int 0xcbf29ce484222325L)
    Expr.(fun acc -> acc lxor Field.ref lanes_c * prime)

(* A sum past the 63-bit int after four records of a high [lanes_c]. *)
let lanes_wraps = Reduce.sum Expr.(Field.ref lanes_c lsl int 52)

type eth = string * string * UInt16.t

let eth_make dst src ty = (dst, src, ty)

let eth_src =
  Codec.(Field.make "Src" (byte_array ~size:(int 6)) $ fun (_, x, _) -> x)

let eth =
  Codec.make "Eth" eth_make
    Codec.
      [
        (Field.make "Dst" (byte_array ~size:(int 6)) $ fun (x, _, _) -> x);
        eth_src;
        (Field.make "Type" uint16be $ fun (_, _, x) -> x);
      ]

let variable_make n rest = (n, rest)

let variable =
  let n = Field.make "N" uint8 in
  Codec.make "Variable" variable_make
    Codec.
      [
        (n $ fun (x, _) -> x);
        (Field.make "Rest" (byte_array ~size:(Field.ref n)) $ fun (_, x) -> x);
      ]

type wide = int * int * int * int * int * int

let wide_make a b c d e f = (a, b, c, d, e, f)

let wide =
  Codec.make "Wide" wide_make
    Codec.
      [
        (Field.make "A" (bits ~width:1 U32be) $ fun (x, _, _, _, _, _) -> x);
        (Field.make "B" (bits ~width:8 U32be) $ fun (_, x, _, _, _, _) -> x);
        (Field.make "C" (bits ~width:23 U32be) $ fun (_, _, x, _, _, _) -> x);
        (Field.make "D" (bits ~width:3 U32) $ fun (_, _, _, x, _, _) -> x);
        (Field.make "E" (bits ~width:29 U32) $ fun (_, _, _, _, x, _) -> x);
        (Field.make "F" (bits ~width:31 U32be) $ fun (_, _, _, _, _, x) -> x);
      ]

let u16be_int = map ~decode:UInt16.to_int ~encode:UInt16.of_int uint16be
let i32be_int = map ~decode:SInt32.to_int32 ~encode:SInt32.of_int32 int32be
let proto_lookup = lookup [ `Icmp; `Tcp; `Udp ] uint8

let flag_bit =
  map
    ~decode:(fun x -> x = 1)
    ~encode:(fun b -> if b then 1 else 0)
    (bits ~width:1 U8)

type mapped = int * int32 * [ `Icmp | `Tcp | `Udp ] * bool * int

let mapped_make len addr proto flag rest = (len, addr, proto, flag, rest)
let mapped_len = Codec.(Field.make "Len" u16be_int $ fun (x, _, _, _, _) -> x)

let mapped_proto =
  Codec.(Field.make "Proto" proto_lookup $ fun (_, _, x, _, _) -> x)

let mapped_rest =
  Codec.(Field.make "Rest" (bits ~width:7 U8) $ fun (_, _, _, _, x) -> x)

let mapped =
  Codec.make "Mapped" mapped_make
    Codec.
      [
        mapped_len;
        (Field.make "Addr" i32be_int $ fun (_, x, _, _, _) -> x);
        mapped_proto;
        (Field.make "Flag" flag_bit $ fun (_, _, _, x, _) -> x);
        mapped_rest;
      ]

let raising_kind =
  map
    ~decode:(fun x ->
      match UInt8.to_int x with
      | 0xff -> failwith "Schemas.raising_kind: 0xff"
      | n -> n)
    ~encode:UInt8.of_int uint8

type kind_sized = {
  kind : int;
  body : string;
  proto : [ `Icmp | `Tcp | `Udp ];
  addr : int32;
  port : int;
}

let kind_sized =
  let len = Field.make "Len" uint8 in
  Codec.make "KindSized"
    (fun kind _ body proto addr port -> { kind; body; proto; addr; port })
    Codec.
      [
        (Field.make "Kind" raising_kind $ fun r -> r.kind);
        (len $ fun r -> UInt8.of_int (String.length r.body));
        (Field.make "Body" (byte_array ~size:(Field.ref len)) $ fun r -> r.body);
        (Field.make "Proto" proto_lookup $ fun r -> r.proto);
        (Field.make "Addr" i32be_int $ fun r -> r.addr);
        (Field.make "Port" u16be_int $ fun r -> r.port);
      ]

type mapped_inner = { code : [ `Icmp | `Tcp | `Udp ]; port : int }

let mapped_inner =
  Codec.make "MappedInner"
    (fun code port -> { code; port })
    Codec.
      [
        (Field.make "Code" proto_lookup $ fun r -> r.code);
        (Field.make "Port" u16be_int $ fun r -> r.port);
      ]

type mapped_held = { on : UInt8.t; opt : int option; inner : mapped_inner }

let mapped_held =
  let on = Field.make "On" uint8 in
  Codec.make "MappedHeld"
    (fun on opt inner -> { on; opt; inner })
    Codec.
      [
        (on $ fun r -> r.on);
        ( Field.optional "Opt" ~present:Expr.(Field.ref on = int 1) raising_kind
        $ fun r -> r.opt );
        (Field.make "Inner" (codec mapped_inner) $ fun r -> r.inner);
      ]

type msg =
  [ `Port of int
  | `Addr of int32
  | `Proto of [ `Icmp | `Tcp | `Udp ]
  | `Other of UInt8.t * int ]

type mapped_cases = { tag : UInt8.t; msg : msg; rest : string }

let msg_cases =
  [
    case ~index:(UInt8.of_int 1) u16be_int
      ~inject:(fun n -> `Port n)
      ~project:(function `Port n -> Some n | _ -> None);
    case ~index:(UInt8.of_int 2) i32be_int
      ~inject:(fun a -> `Addr a)
      ~project:(function `Addr a -> Some a | _ -> None);
    case ~index:(UInt8.of_int 3) proto_lookup
      ~inject:(fun p -> `Proto p)
      ~project:(function `Proto p -> Some p | _ -> None);
    default raising_kind
      ~inject:(fun t k -> `Other (t, k))
      ~project:(function `Other (t, k) -> Some (t, k) | _ -> None);
  ]

let mapped_cases =
  let tag = Field.make "Tag" uint8 and len = Field.make "Len" uint8 in
  Codec.make "MappedCases"
    (fun tag msg _ rest -> { tag; msg; rest })
    Codec.
      [
        (tag $ fun r -> r.tag);
        (Field.union "Msg" ~on:tag ~casetype:"Msg" msg_cases $ fun r -> r.msg);
        (len $ fun r -> UInt8.of_int (String.length r.rest));
        (Field.make "Rest" (byte_array ~size:(Field.ref len)) $ fun r -> r.rest);
      ]

let shifted =
  map
    ~decode:(fun x -> UInt8.to_int x + 100)
    ~encode:(fun n -> UInt8.of_int (n - 100))
    uint8

type tagged = [ `A of UInt8.t | `D of int * int ]
type mapped_tags = { kind : int; alt : tagged; own : tagged }

let tagged_cases default =
  [
    case ~index:101 uint8
      ~inject:(fun x -> `A x)
      ~project:(function `A x -> Some x | _ -> None);
    default;
  ]

let mapped_tags =
  let kind = Field.make "Kind" shifted in
  Codec.make "MappedTags"
    (fun kind alt own -> { kind; alt; own })
    Codec.
      [
        (kind $ fun r -> r.kind);
        ( Field.union "Alt" ~on:kind ~casetype:"Alt"
            (tagged_cases
               (default raising_kind
                  ~inject:(fun t n -> `D (t, n))
                  ~project:(function `D (t, n) -> Some (t, n) | _ -> None)))
        $ fun r -> r.alt );
        ( Field.make "Own"
            (casetype "Own" shifted
               (tagged_cases
                  (default u16be_int
                     ~inject:(fun t n -> `D (t, n))
                     ~project:(function `D (t, n) -> Some (t, n) | _ -> None))))
        $ fun r -> r.own );
      ]

let folded =
  map
    ~decode:(fun x ->
      match UInt8.to_int x with
      | 0xff -> failwith "Schemas.folded: 0xff"
      | 2 -> 1
      | n -> n)
    ~encode:UInt8.of_int uint8

type by_length = [ `S of string | `T of int * string ]
type folded_tags = { opened : tagged; closed : tagged; sized : by_length }

let folded_tags =
  let n = Field.make "N" uint8 in
  Codec.make "FoldedTags"
    (fun opened closed _ sized -> { opened; closed; sized })
    Codec.
      [
        ( Field.make "Opened"
            (casetype "Opened" folded
               [
                 case ~index:1 uint8
                   ~inject:(fun x -> `A x)
                   ~project:(function `A x -> Some x | _ -> None);
                 default u16be_int
                   ~inject:(fun t n -> `D (t, n))
                   ~project:(function `D (t, n) -> Some (t, n) | _ -> None);
               ])
        $ fun r -> r.opened );
        ( Field.make "Closed"
            (casetype "Closed" folded
               [
                 case ~index:1 uint8
                   ~inject:(fun x -> `A x)
                   ~project:(function `A x -> Some x | _ -> None);
                 case ~index:3 u16be_int
                   ~inject:(fun n -> `D (3, n))
                   ~project:(function `D (3, n) -> Some n | _ -> None);
               ])
        $ fun r -> r.closed );
        ( n $ fun r ->
          match r.sized with
          | `S s | `T (_, s) -> UInt8.of_int (String.length s) );
        ( Field.make "Sized"
            (casetype "Sized" folded
               [
                 case ~index:1
                   (byte_array ~size:(Field.ref n))
                   ~inject:(fun s -> `S s)
                   ~project:(function `S s -> Some s | _ -> None);
                 default
                   (byte_array ~size:(Field.ref n))
                   ~inject:(fun t s -> `T (t, s))
                   ~project:(function `T (t, s) -> Some (t, s) | _ -> None);
               ])
        $ fun r -> r.sized );
      ]

type wide_tag =
  | Hi of UInt8.t
  | Lo of UInt16.t
  | Unclaimed of UInt64.t * UInt8.t

type signed_tag = Least of UInt8.t | Minus_one of UInt16.t | Seven
type wide_tags = { wide : wide_tag; signed : signed_tag; last : UInt8.t }

let wide_tags =
  Codec.make "WideTags"
    (fun signed wide last -> { wide; signed; last })
    Codec.
      [
        ( Field.make "Signed"
            (casetype "Signed" int64
               [
                 case ~index:Int64.min_int uint8
                   ~inject:(fun x -> Least x)
                   ~project:(function Least x -> Some x | _ -> None);
                 case ~index:(-1L) uint16be
                   ~inject:(fun x -> Minus_one x)
                   ~project:(function Minus_one x -> Some x | _ -> None);
                 case ~index:7L empty
                   ~inject:(fun () -> Seven)
                   ~project:(function Seven -> Some () | _ -> None);
               ])
        $ fun r -> r.signed );
        ( Field.make "Wide"
            (casetype "Wide" uint64be
               [
                 case
                   ~index:(UInt64.of_int64 0x8000_0000_0000_0001L)
                   uint8
                   ~inject:(fun x -> Hi x)
                   ~project:(function Hi x -> Some x | _ -> None);
                 case ~index:(UInt64.of_int 1) uint16be
                   ~inject:(fun x -> Lo x)
                   ~project:(function Lo x -> Some x | _ -> None);
                 default uint8
                   ~inject:(fun t x -> Unclaimed (t, x))
                   ~project:(function
                     | Unclaimed (t, x) -> Some (t, x) | _ -> None);
               ])
        $ fun r -> r.wide );
        (Field.make "Last" uint8 $ fun r -> r.last);
      ]

type mapped_elems_inner = { ports : int list }

let mapped_elems_inner =
  let count = Field.make "Count" uint8 in
  Codec.make "MappedElemsInner"
    (fun _ ports -> { ports })
    Codec.
      [
        (count $ fun r -> UInt8.of_int (List.length r.ports));
        ( Field.make "Ports" (array ~len:(Field.ref count) u16be_int) $ fun r ->
          r.ports );
      ]

type mapped_elems = {
  addrs : int32 list;
  protos : [ `Icmp | `Tcp | `Udp ] list;
  kinds : int list;
  inner : mapped_elems_inner;
}

let mapped_elems =
  let n = Field.make "N" uint8 in
  Codec.make "MappedElems"
    (fun _ addrs protos kinds inner -> { addrs; protos; kinds; inner })
    Codec.
      [
        (n $ fun r -> UInt8.of_int (List.length r.addrs));
        ( Field.make "Addrs" (array ~len:(Field.ref n) i32be_int) $ fun r ->
          r.addrs );
        ( Field.make "Protos" (array ~len:(Field.ref n) proto_lookup) $ fun r ->
          r.protos );
        ( Field.repeat "Kinds" ~size:(Field.ref n) raising_kind $ fun r ->
          r.kinds );
        (Field.make "Inner" (codec mapped_elems_inner) $ fun r -> r.inner);
      ]

type flags = {
  ack : bool;
  syn : bool;
  kind : [ `A | `B | `C ];
  on : bool;
  wide : bool;
  code : char;
}

let flags_ack =
  Codec.(Field.make "Ack" (bit (bits ~width:1 U8)) $ fun r -> r.ack)

let flags_kind =
  Codec.(
    Field.make "Kind"
      (variants "Kind" [ ("A", `A); ("B", `B); ("C", `C) ] uint8)
    $ fun r -> r.kind)

let flags_code =
  Codec.(Field.make "Code" (lookup [ 'a'; 'b'; 'c' ] uint8) $ fun r -> r.code)

let flags =
  Codec.make "Flags"
    (fun ack syn kind on wide code -> { ack; syn; kind; on; wide; code })
    Codec.
      [
        flags_ack;
        (Field.make "Syn" (bit (bits ~width:7 U8)) $ fun r -> r.syn);
        flags_kind;
        (Field.make "On" (bit uint8) $ fun r -> r.on);
        (Field.make "Wide" (bit int16be) $ fun r -> r.wide);
        flags_code;
      ]

type defaults = { kind : UInt8.t; small : UInt8.t; wide : UInt16.t; on : bool }

let defaults_kind = Field.make "Kind" uint8

let defaults =
  Codec.make "Defaults"
    (fun kind small wide on -> { kind; small; wide; on })
    Codec.
      [
        (defaults_kind $ fun r -> r.kind);
        ( Field.optional_or "Small" ~present:(Expr.bool true)
            ~default:(UInt8.of_int 42) uint8
        $ fun r -> r.small );
        ( Field.optional_or "Wide"
            ~present:Expr.(Field.ref defaults_kind land int 2 <> int 0)
            ~default:(UInt16.of_int 0xCAFE) uint16be
        $ fun r -> r.wide );
        ( Field.optional_or "On" ~present:(Expr.bool true) ~default:false
            (bit uint8)
        $ fun r -> r.on );
      ]

type signed = SInt8.t * SInt16.t

let signed_make s t = (s, t)

let signed =
  Codec.make "Signed" signed_make
    Codec.
      [
        Field.make "S" int8 ~where:(fun self ->
            Expr.(Field.ref self >= int (-5)))
        $ fst;
        Field.make "T" int16be ~where:(fun self ->
            Expr.(Field.ref self <> int (-1)))
        $ snd;
      ]

type packed = {
  a : SInt8.t;
  b : UInt8.t;
  c : SInt16.t;
  d : UInt16.t;
  e : int;
  f : SInt32.t;
  g : SInt8.t;
  h : UInt8.t;
  i : SInt16.t;
  j : UInt16.t;
  k : SInt8.t;
  l : UInt8.t;
}

let packed_make a b c d e f g h i j k l = { a; b; c; d; e; f; g; h; i; j; k; l }

let packed =
  Codec.make "Packed" packed_make
    Codec.
      [
        (Field.make "A" int8 $ fun r -> r.a);
        (Field.make "B" uint8 $ fun r -> r.b);
        (Field.make "C" int16 $ fun r -> r.c);
        (Field.make "D" uint16 $ fun r -> r.d);
        (Field.make "E" (bits ~width:9 U16) $ fun r -> r.e);
        (Field.make "F" int32be $ fun r -> r.f);
        (Field.make "G" int8 $ fun r -> r.g);
        (Field.make "H" uint8 $ fun r -> r.h);
        (Field.make "I" int16be $ fun r -> r.i);
        (Field.make "J" uint16be $ fun r -> r.j);
        (Field.make "K" int8 $ fun r -> r.k);
        (Field.make "L" uint8 $ fun r -> r.l);
      ]

type refined = int * int * UInt8.t * UInt8.t

let refined_make hi lo kind code = (hi, lo, kind, code)

(* Checks that can fail together, so the error says which the codec runs
   first: an enum and a refinement of one field, and a bitfield after the first
   of its word. *)
let refined =
  Codec.make "Refined" refined_make
    Codec.
      [
        (Field.make "Hi" (bits ~width:4 U8) $ fun (x, _, _, _) -> x);
        ( Field.make "Lo" (bits ~width:4 U8) ~where:(fun self ->
              Expr.(Field.ref self <> int 0))
        $ fun (_, x, _, _) -> x );
        ( Field.make "Kind"
            (enum "K" [ ("a", 1); ("b", 2); ("e", 5) ] uint8)
            ~where:(fun self ->
              Expr.(Field.ref self < int 3 && Field.ref self <> int 1))
        $ fun (_, _, x, _) -> x );
        ( Field.make "Code"
            (enum "C" [ ("x", 10); ("y", 20); ("z", 30) ] uint8)
            ~where:(fun self -> Expr.(Field.ref self > int 15))
        $ fun (_, _, _, x) -> x );
      ]

type overflow = UInt32.t * int * int * UInt32.t * UInt32.t

let overflow_make a hi lo b c = (a, hi, lo, b, c)

(* Arithmetic past the top of the native int, which is computed on 64 bits:
   the sums pass [max_int] for any [A] or [Lo] above 5, and only 5 reaches it
   exactly. *)
let overflow =
  let near_max = max_int - 5 in
  let overflows self = Expr.(self + int near_max <> int max_int) in
  let b = Field.make "B" uint32be in
  let c = Field.make "C" uint32be in
  Codec.make "Overflow" overflow_make
    Codec.
      [
        ( Field.make "A" uint32be ~where:(fun f -> overflows (Field.ref f))
        $ fun (x, _, _, _, _) -> x );
        (Field.make "Hi" (bits ~width:4 U8) $ fun (_, x, _, _, _) -> x);
        ( Field.make "Lo" (bits ~width:4 U8) ~where:(fun f ->
              overflows (Field.ref f))
        $ fun (_, _, x, _, _) -> x );
        (b $ fun (_, _, _, x, _) -> x);
        (c $ fun (_, _, _, _, x) -> x);
      ]

type remainder = UInt16.t * UInt32.t * int * int

let remainder_make even word lo hi = (even, word, lo, hi)

(* Remainders by constants: of a field, of a sum past the native int, which is
   computed on 64 bits, and of a sum over two bitfields of one word. *)
let remainder =
  let near_max = max_int - 5 in
  let lo = Field.make "Lo" (bits ~width:4 U8) in
  Codec.make "Remainder" remainder_make
    Codec.
      [
        ( Field.make "Even" uint16be ~where:(fun self ->
              Expr.(Field.ref self mod int 2 = int 0))
        $ fun (x, _, _, _) -> x );
        ( Field.make "Word" uint32be ~where:(fun self ->
              Expr.((Field.ref self + int near_max) mod int 7 <> int 3))
        $ fun (_, x, _, _) -> x );
        (lo $ fun (_, _, x, _) -> x);
        ( Field.make "Hi" (bits ~width:4 U8) ~where:(fun self ->
              Expr.(
                ((Field.ref lo * int 3) + Field.ref self) mod int 5 <> int 4))
        $ fun (_, _, _, x) -> x );
      ]

type sized = UInt32.t * Bytesrw.Bytes.Slice.t option * UInt8.t

(* The high half of [n], whose square needs the 32 bits of [n]'s own type. *)
let high n = Expr.(Field.ref n lsr int 16)
let sized_n = Field.make "n" uint32be

let sized_body =
  Codec.(
    Field.optional "body"
      ~present:Expr.(high sized_n * high sized_n <> int 1)
      (byte_slice ~size:Expr.(high sized_n * high sized_n))
    $ fun (_, b, _) -> b)

let sized =
  Codec.make "Sized"
    (fun n body tail -> (n, body, tail))
    Codec.
      [
        (sized_n $ fun (n, _, _) -> n);
        sized_body;
        (Field.make "tail" uint8 $ fun (_, _, t) -> t);
      ]

type skipped = UInt32.t * UInt8.t * UInt8.t option * UInt8.t option

let skipped_n = Field.make "n" uint32be
let skipped_x = Field.make "x" uint8

let skipped_a =
  Codec.(
    Field.optional "a" ~present:Expr.(Field.ref skipped_x = int 4) uint8
    $ fun (_, _, a, _) -> a)

let skipped_b =
  Codec.(
    Field.optional "b"
      ~present:
        Expr.(
          Field.ref skipped_n * Field.ref skipped_n > int max_int
          && Field.ref skipped_x = int 3)
      uint8
    $ fun (_, _, _, b) -> b)

let skipped =
  Codec.make "Skipped"
    (fun n x a b -> (n, x, a, b))
    Codec.
      [
        (skipped_n $ fun (n, _, _, _) -> n);
        (skipped_x $ fun (_, x, _, _) -> x);
        skipped_a;
        skipped_b;
      ]

type huge = UInt8.t * Bytesrw.Bytes.Slice.t * UInt8.t

let huge =
  let span = 0xFFFF_FFFF - 8 in
  Codec.make "Huge"
    (fun flag body tail -> (flag, body, tail))
    Codec.
      [
        (Field.make "Flag" uint8 $ fun (f, _, _) -> f);
        (Field.make "Body" (byte_slice ~size:(int span)) $ fun (_, b, _) -> b);
        (Field.make "Tail" uint8 $ fun (_, _, t) -> t);
      ]

type deep = { inner : deep option; big : Bytesrw.Bytes.Slice.t }
type deep_top = { body : deep; tail : UInt8.t }

let deep depth big =
  let rec level k : deep Codec.t =
    let slice = Field.make "big" (byte_slice ~size:(int big)) in
    if k = 0 then
      let len = Field.make "len" uint8 in
      let data = Field.make "data" (byte_slice ~size:(Field.ref len)) in
      Codec.make "L0"
        (fun _ _ big -> { inner = None; big })
        Codec.
          [
            (len $ fun _ -> UInt8.of_int 0);
            (data $ fun r -> r.big);
            (slice $ fun r -> r.big);
          ]
    else
      let inner = Field.make "inner" (codec (level (k - 1))) in
      Codec.make
        ("L" ^ string_of_int k)
        (fun inner big -> { inner = Some inner; big })
        Codec.
          [ (inner $ fun r -> Option.get r.inner); (slice $ fun r -> r.big) ]
  in
  let body = Field.make "body" (codec (level depth)) in
  let tail = Field.make "tail" uint8 in
  Codec.make "Top"
    (fun body tail -> { body; tail })
    Codec.[ (body $ fun r -> r.body); (tail $ fun r -> r.tail) ]

let rec gated n =
  let tag = Field.make "tag" uint8 in
  let value =
    Field.optional "value" ~present:Expr.(Field.ref tag = int 1) uint16be
  in
  let tag = Codec.(tag $ fun () -> UInt8.of_int 0)
  and value = Codec.(value $ fun () -> None) in
  if n <= 1 then Codec.make "Gated" (fun _ _ -> ()) Codec.[ tag; value ]
  else
    let rest =
      Codec.(Field.make "rest" (codec (gated (n - 1))) $ fun () -> ())
    in
    Codec.make
      ("Gated" ^ string_of_int n)
      (fun _ _ _ -> ())
      Codec.[ tag; value; rest ]

let rec nested n =
  let tag = Field.make "tag" uint8 in
  let tag_f = Codec.(tag $ fun () -> UInt8.of_int 0)
  and after = Codec.(Field.make "after" uint8 $ fun () -> UInt8.of_int 0) in
  if n <= 1 then Codec.make "Nested" (fun _ _ -> ()) Codec.[ tag_f; after ]
  else
    let inner =
      Codec.(
        Field.optional "inner"
          ~present:Expr.(Field.ref tag = int 1)
          (codec (nested (n - 1)))
        $ fun () -> None)
    in
    Codec.make
      ("Nested" ^ string_of_int n)
      (fun _ _ _ -> ())
      Codec.[ tag_f; inner; after ]

type shared = {
  a : UInt8.t;
  b : UInt8.t;
  c : UInt8.t;
  x : UInt8.t option;
  y : UInt8.t option;
  z : UInt8.t option;
}

let shared =
  let a = Field.make "a" uint8 and b = Field.make "b" uint8 in
  let c = Field.make "c" uint8 in
  let is f v = Expr.(Field.ref f = int v) in
  let opt name present = Field.optional name ~present uint8 in
  Codec.make "Shared"
    (fun a b c x y z -> { a; b; c; x; y; z })
    Codec.
      [
        (a $ fun r -> r.a);
        (b $ fun r -> r.b);
        (c $ fun r -> r.c);
        (opt "x" Expr.(is a 1 && is b 1) $ fun r -> r.x);
        (opt "y" Expr.(is a 2 && is b 1) $ fun r -> r.y);
        (opt "z" Expr.(is c 1 && is b 2) $ fun r -> r.z);
      ]

type stacked = UInt16.t * UInt16.t * checked option

let stacked =
  let kind = Field.make "kind" uint16be in
  Codec.make "Stacked"
    (fun kind flags inner -> (kind, flags, inner))
    Codec.
      [
        (kind $ fun (x, _, _) -> x);
        (Field.make "flags" uint16be $ fun (_, x, _) -> x);
        ( Field.optional "inner"
            ~present:Expr.(Field.ref kind = int 0x0800)
            (codec checked)
        $ fun (_, _, x) -> x );
      ]

type tails_body = UInt8.t * string

type tails = {
  tag : UInt8.t;
  size : UInt8.t;
  name : string;
  body : tails_body;
  note : string option;
  pad : string;
}

let tails_rest = Codec.(Field.make "rest" all_bytes $ snd)

let tails_body =
  Codec.make "TailsBody"
    (fun kind rest -> (kind, rest))
    Codec.[ Field.make "kind" uint8 $ fst; tails_rest ]

let tails_text = Codec.(Field.make "text" zeroterm $ Fun.id)
let tails_note = Codec.make "TailsNote" Fun.id Codec.[ tails_text ]

let tails_name =
  Codec.(Field.make "name" (zeroterm_at_most ~size:(int 4)) $ fun r -> r.name)

let tails_pad = Codec.(Field.make "pad" all_zeros $ fun r -> r.pad)
let tails_tag = Field.make "tag" uint8
let tails_len = Field.make "len" uint8

let tails_body_field =
  Codec.(
    Field.make "body"
      (Wire.nested ~size:(Field.ref tails_len) (codec tails_body))
    $ fun r -> r.body)

let tails_note_field =
  Codec.(
    Field.optional "note"
      ~present:Expr.(Field.ref tails_tag land int 1 <> int 0)
      (codec tails_note)
    $ fun r -> r.note)

let tails =
  let tag = tails_tag and len = tails_len in
  Codec.make "Tails"
    (fun tag size name body note pad -> { tag; size; name; body; note; pad })
    Codec.
      [
        (tag $ fun r -> r.tag);
        (len $ fun r -> r.size);
        tails_name;
        tails_body_field;
        tails_note_field;
        tails_pad;
      ]

type elems_point = UInt8.t * UInt16.t

type elems = {
  count : UInt8.t;
  pairs : UInt8.t;
  words : UInt16.t list;
  colours : UInt8.t list;
  points : elems_point list;
  levels : UInt8.t list;
  last : UInt8.t;
}

let elems_point =
  Codec.make "ElemsPoint"
    (fun x y -> (x, y))
    Codec.
      [
        Field.make "x" uint8 $ fst;
        Field.make "y" uint16be ~where:(fun y -> Expr.(Field.ref y < int 1000))
        $ snd;
      ]

let elems_level =
  Codec.make "ElemsLevel" Fun.id
    Codec.
      [
        Field.make "v" uint8 ~where:(fun v ->
            Expr.(Field.ref v >= int 10 && Field.ref v <= int 100))
        $ Fun.id;
      ]

let elems_colour =
  enum "ElemsColour" [ ("Red", 1); ("Green", 2); ("Blue", 3) ] uint8

let elems_count = Field.make "count" uint8
let elems_pairs = Field.make "pairs" uint8

let elems_words =
  Codec.(Field.make "words" (array ~len:(int 3) uint16be) $ fun r -> r.words)

let elems_colours =
  Codec.(
    Field.repeat "colours" ~size:(Field.ref elems_count) elems_colour $ fun r ->
    r.colours)

let elems_points =
  Codec.(
    Field.repeat "points" ~size:(Field.ref elems_pairs) (codec elems_point)
    $ fun r -> r.points)

let elems_levels =
  Codec.(
    Field.make "levels" (array ~len:(int 2) (codec elems_level)) $ fun r ->
    r.levels)

let elems =
  Codec.make "Elems"
    (fun count pairs words colours points levels last ->
      { count; pairs; words; colours; points; levels; last })
    Codec.
      [
        (elems_count $ fun r -> r.count);
        (elems_pairs $ fun r -> r.pairs);
        elems_words;
        elems_colours;
        elems_points;
        elems_levels;
        (Field.make "last" uint8 $ fun r -> r.last);
      ]

type elems_name = UInt8.t * string

type elems_where = {
  named : UInt8.t;
  names : elems_name list;
  more : elems_name list;
  closing : UInt8.t;
}

let elems_name =
  Codec.make "ElemsName"
    (fun name id -> (id, name))
    Codec.
      [
        Field.make "name"
          (byte_array_where ~size:(int 3) ~per_byte:(fun b ->
               Expr.(b >= int 32 && b <= int 126)))
        $ snd;
        Field.make "id" uint8 $ fst;
      ]

let elems_where_named = Field.make "named" uint8

let elems_where_names =
  Codec.(
    Field.make "names" (array ~len:(int 2) (codec elems_name)) $ fun r ->
    r.names)

let elems_where_more =
  Codec.(
    Field.repeat "more" ~size:(Field.ref elems_where_named) (codec elems_name)
    $ fun r -> r.more)

let elems_where =
  Codec.make "ElemsWhere"
    (fun named names more closing -> { named; names; more; closing })
    Codec.
      [
        (elems_where_named $ fun r -> r.named);
        elems_where_names;
        elems_where_more;
        (Field.make "closing" uint8 $ fun r -> r.closing);
      ]

type elems_row = {
  tag : UInt8.t;
  levels : UInt8.t list;
  hues : UInt8.t list;
  spots : elems_point list;
}

type elems_nested = {
  rowed : UInt8.t;
  rows : elems_row list;
  extra : elems_row list;
  final : UInt8.t;
}

let elems_row_levels =
  Codec.(
    Field.make "levels" (array ~len:(int 2) (codec elems_level)) $ fun r ->
    r.levels)

let elems_row =
  Codec.make "ElemsRow"
    (fun tag levels hues spots -> { tag; levels; hues; spots })
    Codec.
      [
        (Field.make "tag" uint8 $ fun r -> r.tag);
        elems_row_levels;
        (Field.make "hues" (array ~len:(int 2) elems_colour) $ fun r -> r.hues);
        ( Field.make "spots" (array ~len:(int 1) (codec elems_point)) $ fun r ->
          r.spots );
      ]

let elems_nested_rowed = Field.make "rowed" uint8

let elems_nested_rows =
  Codec.(
    Field.make "rows" (array ~len:(int 2) (codec elems_row)) $ fun r -> r.rows)

let elems_nested_extra =
  Codec.(
    Field.repeat "extra" ~size:(Field.ref elems_nested_rowed) (codec elems_row)
    $ fun r -> r.extra)

let elems_nested =
  Codec.make "ElemsNested"
    (fun rowed rows extra final -> { rowed; rows; extra; final })
    Codec.
      [
        (elems_nested_rowed $ fun r -> r.rowed);
        elems_nested_rows;
        elems_nested_extra;
        (Field.make "final" uint8 $ fun r -> r.final);
      ]

type cases_body =
  | Short of UInt16.t
  | Point of elems_point
  | Stop
  | Other of UInt8.t * UInt8.t

type cases_mode = Off of UInt8.t | On of UInt16.t

type cases_extra =
  | Small of UInt8.t
  | Wide of UInt16.t
  | Unknown of UInt8.t * UInt32.t

type cases = {
  kind : UInt8.t;
  body : cases_body;
  mode : cases_mode;
  extra : cases_extra;
  last : UInt8.t;
}

let cases_mode_kind =
  enum "CasesModeKind" [ ("Off", 0); ("On", 1); ("Auto", 2) ] uint8

let cases_kind = Field.make "kind" uint8

let cases_body =
  Codec.(
    Field.make "body"
      (casetype "CasesBody" uint8
         [
           case ~index:(UInt8.of_int 1) uint16be
             ~inject:(fun v -> Short v)
             ~project:(function Short v -> Some v | _ -> None);
           case ~index:(UInt8.of_int 2) (codec elems_point)
             ~inject:(fun p -> Point p)
             ~project:(function Point p -> Some p | _ -> None);
           case ~index:(UInt8.of_int 3) empty
             ~inject:(fun () -> Stop)
             ~project:(function Stop -> Some () | _ -> None);
           default uint8
             ~inject:(fun t v -> Other (t, v))
             ~project:(function Other (t, v) -> Some (t, v) | _ -> None);
         ])
    $ fun r -> r.body)

let cases_mode =
  Codec.(
    Field.make "mode"
      (casetype "CasesMode" cases_mode_kind
         [
           case ~index:(UInt8.of_int 0) uint8
             ~inject:(fun v -> Off v)
             ~project:(function Off v -> Some v | _ -> None);
           case ~index:(UInt8.of_int 1) uint16be
             ~inject:(fun v -> On v)
             ~project:(function On v -> Some v | _ -> None);
         ])
    $ fun r -> r.mode)

let cases_extra =
  Codec.(
    Field.union "extra" ~on:cases_kind ~casetype:"_cases_extra"
      [
        case ~index:(UInt8.of_int 1) uint8
          ~inject:(fun v -> Small v)
          ~project:(function Small v -> Some v | _ -> None);
        case ~index:(UInt8.of_int 2) uint16be
          ~inject:(fun v -> Wide v)
          ~project:(function Wide v -> Some v | _ -> None);
        default uint32be
          ~inject:(fun t v -> Unknown (t, v))
          ~project:(function Unknown (t, v) -> Some (t, v) | _ -> None);
      ]
    $ fun r -> r.extra)

let cases =
  Codec.make "Cases"
    (fun kind body mode extra last -> { kind; body; mode; extra; last })
    Codec.
      [
        (cases_kind $ fun r -> r.kind);
        cases_body;
        cases_mode;
        cases_extra;
        (Field.make "last" uint8 $ fun r -> r.last);
      ]

type late_body =
  | Word of UInt16.t
  | Spot of elems_point
  | Duo of string
  | Spare of UInt8.t * UInt8.t

type late_extra = Byte of UInt8.t | Remains of UInt8.t * UInt16.t

type late = {
  length : UInt8.t;
  data : string;
  body : late_body;
  extra : late_extra;
  last : UInt8.t;
}

let late_len = Field.make "len" uint8

let late_body =
  Codec.(
    Field.make "body"
      (casetype "LateBody" uint8
         [
           case ~index:(UInt8.of_int 1) uint16be
             ~inject:(fun v -> Word v)
             ~project:(function Word v -> Some v | _ -> None);
           case ~index:(UInt8.of_int 2) (codec elems_point)
             ~inject:(fun p -> Spot p)
             ~project:(function Spot p -> Some p | _ -> None);
           case ~index:(UInt8.of_int 3)
             (byte_array ~size:(int 2))
             ~inject:(fun s -> Duo s)
             ~project:(function Duo s -> Some s | _ -> None);
           default uint8
             ~inject:(fun t v -> Spare (t, v))
             ~project:(function Spare (t, v) -> Some (t, v) | _ -> None);
         ])
    $ fun r -> r.body)

let late_extra =
  Codec.(
    Field.union "extra" ~on:late_len ~casetype:"LateExtra"
      [
        case ~index:(UInt8.of_int 1) uint8
          ~inject:(fun v -> Byte v)
          ~project:(function Byte v -> Some v | _ -> None);
        default uint16be
          ~inject:(fun t v -> Remains (t, v))
          ~project:(function Remains (t, v) -> Some (t, v) | _ -> None);
      ]
    $ fun r -> r.extra)

let late_last = Codec.(Field.make "last" uint8 $ fun (r : late) -> r.last)

let late =
  Codec.make "Late"
    (fun length data body extra last -> { length; data; body; extra; last })
    Codec.
      [
        (late_len $ fun r -> r.length);
        ( Field.make "data" (byte_array ~size:(Field.ref late_len)) $ fun r ->
          r.data );
        late_body;
        late_extra;
        late_last;
      ]

type params = { kind : UInt8.t; data : string; tail : string }

let params_n = Param.input "n" uint8
let params_total = Param.input "total" uint16be
let params_score = Param.output "score" uint16be

(* An action reads its own field, and its locals, by name. *)
let params_kind_ref = Field.ref (Field.make "kind" uint8)
let params_twice = Field.ref (Field.make "twice" uint8)

let params_action =
  Action.on_success
    [
      Action.var "twice" Expr.(params_kind_ref * int 2);
      Action.if_ Expr.(params_kind_ref = int 0) [ Action.abort ];
      Action.assign params_score Expr.(params_twice + Param.expr params_n);
      Action.if_
        Expr.(params_kind_ref > int 200)
        [ Action.return_bool (Expr.bool false) ]
        ~else_:[ Action.assign params_score Expr.(params_twice + int 1) ];
      Action.return_bool Expr.(params_kind_ref <> int 7);
    ]

let params =
  Codec.make "Params"
    (fun kind data tail -> { kind; data; tail })
    Codec.
      [
        (Field.make "kind" uint8 ~action:params_action $ fun r -> r.kind);
        ( Field.make "data" (byte_array ~size:(Param.expr params_n)) $ fun r ->
          r.data );
        (Field.make "tail" (rest_bytes params_total) $ fun r -> r.tail);
      ]

type slice = Raw of Bytesrw.Bytes.Slice.t | Pair of UInt16.t
type slices = { slice_len : UInt8.t; slice : slice; stop : UInt8.t }

let slice_len = Field.make "n" uint8

let slice_body =
  Codec.(
    Field.make "body"
      (casetype "SliceBody" uint8
         [
           case ~index:(UInt8.of_int 1)
             (byte_slice ~size:Expr.(Field.ref slice_len - int 2))
             ~inject:(fun s -> Raw s)
             ~project:(function Raw s -> Some s | _ -> None);
           case ~index:(UInt8.of_int 2) uint16be
             ~inject:(fun x -> Pair x)
             ~project:(function Pair x -> Some x | _ -> None);
         ])
    $ fun r -> r.slice)

let slice_stop = Codec.(Field.make "last" uint8 $ fun r -> r.stop)

let slices =
  Codec.make "Slices"
    (fun slice_len slice stop -> { slice_len; slice; stop })
    Codec.[ (slice_len $ fun r -> r.slice_len); slice_body; slice_stop ]

type framed_short = { x : UInt16.t }
type framed_long = { y : UInt32.t; z : UInt8.t }

type framed_body =
  | Tiny of framed_short
  | Big of framed_long
  | Unclaimed of UInt8.t

type framed = { size : UInt8.t; kind : UInt8.t; body : framed_body }

let framed_short =
  Codec.make "FramedShort"
    (fun x -> { x })
    Codec.[ (Field.make "x" uint16be $ fun r -> r.x) ]

let framed_long =
  Codec.make "FramedLong"
    (fun y z -> { y; z })
    Codec.
      [
        (Field.make "y" uint32be $ fun r -> r.y);
        (Field.make "z" uint8 $ fun r -> r.z);
      ]

let framed_size = Field.make "size" uint8

(* The length of each kind's body, as ITCH frames its messages. *)
let framed_kind =
  Field.make "kind"
    ~where:(fun k ->
      Expr.(
        Field.ref framed_size
        = if_then_else
            (Field.ref k = int 1)
            (int 2)
            (if_then_else (Field.ref k = int 2) (int 5) (int 0))))
    uint8

let framed_body =
  Codec.(
    Field.union "body" ~on:framed_kind ~casetype:"FramedBody"
      [
        case ~index:(UInt8.of_int 1) (codec framed_short)
          ~inject:(fun v -> Tiny v)
          ~project:(function Tiny v -> Some v | _ -> None);
        case ~index:(UInt8.of_int 2) (codec framed_long)
          ~inject:(fun v -> Big v)
          ~project:(function Big v -> Some v | _ -> None);
        default empty
          ~inject:(fun t () -> Unclaimed t)
          ~project:(function Unclaimed t -> Some (t, ()) | _ -> None);
      ]
    $ fun r -> r.body)

let framed =
  Codec.make "Framed"
    (fun size kind body -> { size; kind; body })
    Codec.
      [
        (framed_size $ fun r -> r.size);
        (framed_kind $ fun r -> r.kind);
        framed_body;
      ]

type text = Known of string | Other of UInt8.t * string

type texts = {
  text_len : UInt8.t;
  text_kind : UInt8.t;
  text : text;
  end_ : UInt8.t;
}

let text_len = Field.make "len" uint8
let text_kind = Field.make "kind" uint8

let text_body =
  Codec.(
    Field.union "body" ~on:text_kind ~casetype:"TextBody"
      [
        case ~index:(UInt8.of_int 1)
          (byte_array ~size:(Field.ref text_len))
          ~inject:(fun s -> Known s)
          ~project:(function Known s -> Some s | _ -> None);
        default
          (byte_array ~size:Expr.(Field.ref text_len - int 1))
          ~inject:(fun t s -> Other (t, s))
          ~project:(function Other (t, s) -> Some (t, s) | _ -> None);
      ]
    $ fun r -> r.text)

let text_end = Codec.(Field.make "last" uint8 $ fun r -> r.end_)

let texts =
  Codec.make "Texts"
    (fun text_len text_kind text end_ -> { text_len; text_kind; text; end_ })
    Codec.
      [
        (text_len $ fun r -> r.text_len);
        (text_kind $ fun r -> r.text_kind);
        text_body;
        text_end;
      ]

type literal =
  | Code of string
  | Ref of Bytesrw.Bytes.Slice.t
  | Fill of UInt8.t * string

type pad = Mark of Bytesrw.Bytes.Slice.t | Gap of UInt8.t * string

type literals = {
  literal_kind : UInt8.t;
  literal : literal;
  pad : pad;
  literal_end : UInt8.t;
}

let literal_kind = Field.make "kind" uint8

let literal_body =
  Codec.(
    Field.union "body" ~on:literal_kind ~casetype:"LiteralBody"
      [
        case ~index:(UInt8.of_int 1)
          (byte_array ~size:(int 3))
          ~inject:(fun s -> Code s)
          ~project:(function Code s -> Some s | _ -> None);
        case ~index:(UInt8.of_int 2)
          (byte_slice ~size:(int 2))
          ~inject:(fun s -> Ref s)
          ~project:(function Ref s -> Some s | _ -> None);
        default
          (byte_array ~size:(int 1))
          ~inject:(fun t s -> Fill (t, s))
          ~project:(function Fill (t, s) -> Some (t, s) | _ -> None);
      ]
    $ fun r -> r.literal)

let literal_pad =
  Codec.(
    Field.make "pad"
      (casetype "LiteralPad" uint8
         [
           case ~index:(UInt8.of_int 1)
             (byte_slice ~size:(int 4))
             ~inject:(fun s -> Mark s)
             ~project:(function Mark s -> Some s | _ -> None);
           default
             (byte_array ~size:(sizeof uint16be))
             ~inject:(fun t s -> Gap (t, s))
             ~project:(function Gap (t, s) -> Some (t, s) | _ -> None);
         ])
    $ fun r -> r.pad)

let literal_end = Codec.(Field.make "last" uint8 $ fun r -> r.literal_end)

let literals =
  Codec.make "Literals"
    (fun literal_kind literal pad literal_end ->
      { literal_kind; literal; pad; literal_end })
    Codec.
      [
        (literal_kind $ fun r -> r.literal_kind);
        literal_body;
        literal_pad;
        literal_end;
      ]

type sized_by = Exact of string | Rest of UInt8.t * Bytesrw.Bytes.Slice.t

let sized_by_n = Param.input "n" uint8

let sized_by_body =
  Codec.(
    Field.make "body"
      (casetype "SizedByBody" uint8
         [
           case ~index:(UInt8.of_int 1)
             (byte_array ~size:(Param.expr sized_by_n))
             ~inject:(fun s -> Exact s)
             ~project:(function Exact s -> Some s | _ -> None);
           default
             (byte_slice ~size:Expr.(Param.expr sized_by_n - int 1))
             ~inject:(fun t s -> Rest (t, s))
             ~project:(function Rest (t, s) -> Some (t, s) | _ -> None);
         ])
    $ fst)

let sized_by =
  Codec.make "SizedBy"
    (fun body last -> (body, last))
    Codec.[ sized_by_body; Field.make "last" uint8 $ snd ]
