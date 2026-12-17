(** The fuzz runner of the wire library, under Alcobar or AFL. *)

let () =
  Alcobar.run "wire"
    [ Fuzz_wire.suite; Fuzz_param.suite; Fuzz_asn1.suite; Fuzz_cbor.suite ]
