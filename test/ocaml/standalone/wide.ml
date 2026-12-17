(* The modules that read 32-bit fields into an [int]: 64-bit targets only. *)

open Expect

(* On OxCaml a generated function takes its buffer [local], which the types of
   [Expect], shared with OCaml, cannot state: each is passed eta-expanded. *)

let run () =
  round_trip "ipv4" ~size:S_ipv4.fixed_size
    ~decode:(fun b o -> S_ipv4.decode b ~off:o)
    ~encode:(fun t b o -> S_ipv4.encode t b ~off:o)
    (List.init 20 (fun i -> 255 - (i * 11)));
  round_trip "mixed" ~size:S_mixed.fixed_size
    ~decode:(fun b o -> S_mixed.decode b ~off:o)
    ~encode:(fun t b o -> S_mixed.encode t b ~off:o)
    (List.init S_mixed.fixed_size (fun i -> i * 29 land 0xff));
  round_trip "wide" ~size:S_wide.fixed_size
    ~decode:(fun b o -> S_wide.decode b ~off:o)
    ~encode:(fun t b o -> S_wide.encode t b ~off:o)
    (List.init S_wide.fixed_size (fun i -> 0xff - i))
