let not_written fn f =
  Alcotest.check_raises fn
    (Invalid_argument (fn ^ ": not written"))
    (fun () -> ignore (f ()))

let test_stubs () =
  not_written "Decl.v" (fun () -> Wire_gen.v Schemas.ipv4);
  not_written "Decl.fold" (fun () ->
      Wire_gen.fold Wire.Codec.[ Schemas.ipv4_proto ]);
  not_written "Decl.fold_paths" (fun () -> Wire_gen.fold_paths [ "proto" ]);
  not_written "Decl.map" (fun () -> Wire_gen.map "M.m" ~typ:"int" Wire.uint8)

let suite = ("decl", [ Alcotest.test_case "stubs raise" `Quick test_stubs ])
