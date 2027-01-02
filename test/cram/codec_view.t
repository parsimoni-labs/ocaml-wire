A checked view of a codec: [View.check] answers a view or the error of the
bytes, without raising on the buffer, the offset or the window. The probes
grep the compiler's messages, so the build prints them without colour codes:

  $ unset CLICOLOR_FORCE FORCE_COLOR OCAML_COLOR

  $ cat > dune-project << 'EOF'
  > (lang dune 3.0)
  > EOF

  $ cat > dune << 'EOF'
  > (executable (name probe) (libraries wire))
  > EOF

  $ cat > headers.ml << 'EOF'
  > open Wire
  > type ip = { version : int; ttl : UInt8.t }
  > let version =
  >   Field.make "version" ~where:(fun v -> Expr.(Field.ref v = int 4))
  >     (bits ~width:4 U8)
  > let ttl = Field.make "ttl" uint8
  > let ip_ttl = Codec.(ttl $ fun h -> h.ttl)
  > let ip =
  >   Codec.make "Ip"
  >     (fun version ttl -> { version; ttl })
  >     Codec.[ (version $ fun h -> h.version); ip_ttl ]
  > let lookalike_ttl = Codec.(Field.make "ttl" uint8 $ fun h -> h.ttl)
  > EOF

  $ cat > probe.ml << 'EOF'
  > open Wire
  > open Headers
  > let pr = Printf.printf
  > let answer name buf off =
  >   match View.check ip (Bytes.of_string buf) ~off with
  >   | Ok v -> pr "%s: ttl %d\n" name (UInt8.to_int (View.get v ip_ttl))
  >   | Error e -> Format.printf "%s: %a@." name Error.pp e
  >   | exception Invalid_argument _ -> pr "%s: raised\n" name
  > let () =
  >   answer "good" "\x40\x07" 0;
  >   answer "bad version" "\x50\x07" 0;
  >   answer "short buffer" "\x40" 0;
  >   answer "off = -1" "\x40\x07" (-1);
  >   answer "off past the end" "\x40\x07" 3;
  >   match View.check ip (Bytes.of_string "\x40\x07") ~off:0 with
  >   | Error _ -> pr "refused\n"
  >   | Ok v -> (
  >       match View.get v lookalike_ttl with
  >       | _ -> pr "a lookalike field read\n"
  >       | exception Invalid_argument _ -> pr "a lookalike field refused\n")
  > EOF
  $ dune build probe.exe 2>&1
  $ ./_build/default/probe.exe
  good: ttl 7
  bad version: version@0: field constraint violated (value 5)
  short buffer: @0: unexpected EOF: expected 2 bytes, got 1
  off = -1: @-1: unexpected EOF: expected 2 bytes, got 0
  off past the end: @3: unexpected EOF: expected 2 bytes, got 0
  a lookalike field refused

A view finds a field by the [Field.t] it binds, so the same field bound in
another codec of the same record type reads its place in the codec of the
view:

  $ cat > probe.ml << 'EOF'
  > open Wire
  > open Headers
  > let padded_ttl = Codec.(ttl $ fun h -> h.ttl)
  > let _padded =
  >   Codec.make "Padded"
  >     (fun _ ttl -> { version = 4; ttl })
  >     Codec.[ (Field.make "pad" (byte_array ~size:(int 4)) $ fun _ -> "\000\000\000\000"); padded_ttl ]
  > let () =
  >   match View.check ip (Bytes.of_string "\x40\x07") ~off:0 with
  >   | Ok v -> Printf.printf "ttl %d\n" (UInt8.to_int (View.get v padded_ttl))
  >   | Error e -> Format.printf "%a@." Error.pp e
  > EOF
  $ dune build probe.exe 2>&1
  $ ./_build/default/probe.exe
  ttl 7

A path names a field under a layer, and only a layer holds a record. Its
type is an option however deep the path:

  $ cat > layers.ml << 'EOF'
  > open Wire
  > type inner = { x : UInt8.t }
  > type mid = { gate : UInt8.t; inner : inner option }
  > type outer = { tag : UInt8.t; mid : mid option }
  > let x = Codec.(Field.make "x" uint8 $ fun i -> i.x)
  > let inner_c = Codec.make "Inner" (fun x -> { x }) Codec.[ x ]
  > let f_gate = Field.make "gate" uint8
  > let gate = Codec.(f_gate $ fun m -> m.gate)
  > let inner =
  >   Codec.(Field.optional "inner" ~present:Expr.(Field.ref f_gate <> int 0)
  >     (codec inner_c) $ fun m -> m.inner)
  > let mid_c = Codec.make "Mid" (fun gate inner -> { gate; inner }) Codec.[ gate; inner ]
  > let f_tag = Field.make "tag" uint8
  > let tag = Codec.(f_tag $ fun o -> o.tag)
  > let mid =
  >   Codec.(Field.optional "mid" ~present:Expr.(Field.ref f_tag <> int 0)
  >     (codec mid_c) $ fun o -> o.mid)
  > let outer_c = Codec.make "Outer" (fun tag mid -> { tag; mid }) Codec.[ tag; mid ]
  > EOF
  $ cat > probe.ml << 'EOF'
  > open Wire
  > open Layers
  > let path : (UInt8.t option, outer) Codec.field =
  >   Codec.(opt_layer mid // opt_layer inner / x)
  > let () =
  >   let count buf =
  >     View.fold outer_c Codec.[ path ] (Bytes.of_string buf) ~init:[]
  >       ~f:(fun acc x -> x :: acc)
  >   in
  >   List.iter
  >     (fun buf ->
  >       match count buf with
  >       | Ok [ Some x ] -> Printf.printf "x %d\n" (UInt8.to_int x)
  >       | Ok [ None ] -> print_endline "absent"
  >       | Ok _ -> print_endline "?"
  >       | Error (e, _) -> Format.printf "%a@." Error.pp e)
  >     [ "\x01\x01\x2a"; "\x01\x00"; "\x00" ]
  > EOF
  $ dune build probe.exe 2>&1
  $ ./_build/default/probe.exe
  x 42
  absent
  absent

A path through a field that holds no record is a type error:

  $ cat > probe.ml << 'EOF'
  > open Wire
  > open Layers
  > let bad = Codec.(layer tag / x)
  > EOF
  $ dune build probe.exe 2>&1 | grep -c 'Error:'
  1

and so is a path through a layer of another record:

  $ cat > probe.ml << 'EOF'
  > open Wire
  > open Layers
  > let bad = Codec.(opt_layer mid / tag)
  > EOF
  $ dune build probe.exe 2>&1 | grep -c 'Error:'
  1

A layer of a field that holds no record, and a path in the fields of a
codec, are refused where they are built:

  $ cat > probe.ml << 'EOF'
  > open Wire
  > open Layers
  > let () =
  >   (match Codec.layer tag with
  >   | _ -> print_endline "a layer of a byte"
  >   | exception Invalid_argument _ -> print_endline "a layer of a byte refused");
  >   match
  >     Codec.make "Bad"
  >       (fun _ -> { tag = UInt8.zero; mid = None })
  >       Codec.[ opt_layer mid // opt_layer inner / x ]
  >   with
  >   | _ -> print_endline "a codec of a path"
  >   | exception Invalid_argument _ -> print_endline "a codec of a path refused"
  > EOF
  $ dune build probe.exe 2>&1
  $ ./_build/default/probe.exe
  a layer of a byte refused
  a codec of a path refused
