(* Wire_cbor against a stand-in for everparse-cddl.exe: a script that records
   its arguments in [WIRE_FAKE_ARGS], writes the C of [--mname] in the
   directory of [--odir], and answers as [WIRE_FAKE_MODE] says. *)

open Wire

let discharged = "All verification conditions discharged"
let succeeded = "EverCDDL succeeded!"

let script =
  Fmt.str
    {|#!/bin/sh
printf '%%s\n' "$@" > "$WIRE_FAKE_ARGS"
while [ $# -gt 0 ]; do
  case $1 in
    --odir) odir=$2; shift ;;
    --mname) m=$2; shift ;;
  esac
  shift
done
[ "$WIRE_FAKE_MODE" = no-c ] || for e in c h; do echo "$m.$e" > "$odir/$m.$e"; done
case $WIRE_FAKE_MODE in
  refuse) echo "syntax error"; exit 3 ;;
  unverified) echo "%s" ;;
  uncompiled) echo "%s" ;;
  *) echo "%s"; echo "%s" ;;
esac
|}
    succeeded discharged discharged succeeded

let schema () = Cbor_modules.project "COSE_Key" Cbor_modules.cose_key
let read file = In_channel.with_open_bin file In_channel.input_all

(* [with_env vars f] runs [f] with each variable of [vars] set, then restores
   them; a variable that was unset is restored as empty, which Wire_cbor reads
   as unset. *)
let with_env vars f =
  let saved = List.map (fun (k, _) -> (k, Sys.getenv_opt k)) vars in
  List.iter (fun (k, v) -> Unix.putenv k v) vars;
  Fun.protect f ~finally:(fun () ->
      List.iter (fun (k, v) -> Unix.putenv k (Option.value v ~default:"")) saved)

(* A prefix [<tmp>/bin/everparse-cddl.exe] and an empty output directory. The
   stand-in is a shell script, which only a POSIX system runs. *)
let with_fake ?(home = "") mode f =
  if Sys.win32 then Alcotest.skip ();
  let prefix = Filename.temp_dir "wire-cbor" "" in
  let bin = Filename.concat prefix "bin" in
  Sys.mkdir bin 0o755;
  let exe = Filename.concat bin "everparse-cddl.exe" in
  Out_channel.with_open_bin exe (fun oc -> output_string oc script);
  Unix.chmod exe 0o755;
  let outdir = Filename.concat prefix "out" in
  Sys.mkdir outdir 0o755;
  let args = Filename.concat prefix "args" in
  with_env
    [
      ("PATH", bin ^ ":" ^ Sys.getenv "PATH");
      ("EVERPARSE_HOME", home);
      ("WIRE_FAKE_MODE", mode);
      ("WIRE_FAKE_ARGS", args);
    ]
    (fun () -> f ~prefix ~exe ~outdir ~args)

(* The run of a tool that must succeed. *)
let ok = function Ok () -> () | Error e -> Alcotest.fail e

let fails_with ~msgs f =
  match f () with
  | Ok () ->
      Alcotest.failf "expected an error mentioning %a"
        Fmt.(Dump.list string)
        msgs
  | Error m ->
      List.iter
        (fun msg ->
          if not (Re.execp (Re.compile (Re.str msg)) m) then
            Alcotest.failf "error %S does not mention %S" m msg)
        msgs

let lines file = String.split_on_char '\n' (String.trim (read file))

(* The value after [flag] in the recorded arguments. *)
let after flag l =
  let rec go = function
    | f :: v :: _ when f = flag -> v
    | _ :: r -> go r
    | [] -> Alcotest.failf "no %s among %a" flag Fmt.(Dump.list string) l
  in
  go l

let postlude home =
  List.fold_left Filename.concat home
    [ "lib"; "everparse"; "cddl"; "spec"; "postlude.cddl" ]

let test_tool () =
  with_fake "ok" (fun ~prefix:_ ~exe ~outdir:_ ~args:_ ->
      Alcotest.(check (option string)) "in PATH" (Some exe) (Wire_cbor.tool ()))

let test_tool_missing () =
  let empty = Filename.temp_dir "wire-cbor-empty" "" in
  with_env
    [ ("PATH", empty); ("HOME", empty); ("USERPROFILE", empty) ]
    (fun () ->
      Alcotest.(check (option string)) "nowhere" None (Wire_cbor.tool ());
      fails_with ~msgs:[ "everparse-cddl.exe" ] (fun () ->
          Wire_cbor.run ~outdir:empty [ schema () ]))

let test_run () =
  with_fake "ok" (fun ~prefix ~exe:_ ~outdir ~args ->
      ok (Wire_cbor.run ~outdir [ schema () ]);
      let l = lines args in
      Alcotest.(check string) "module name" "COSE_Key" (after "--mname" l);
      Alcotest.(check string)
        "the module, then the postlude of the tool's prefix" "COSE_Key.cddl"
        (Filename.basename (List.nth l (List.length l - 2)));
      Alcotest.(check string)
        "postlude" (postlude prefix)
        (List.nth l (List.length l - 1));
      Alcotest.(check string)
        "the module written"
        (Fmt.str "%a" Cbor.pp (schema ()))
        (read (Filename.concat outdir "COSE_Key.cddl"));
      List.iter
        (fun f ->
          Alcotest.(check string) f (f ^ "\n") (read (Filename.concat outdir f)))
        [ "COSE_Key.c"; "COSE_Key.h" ];
      let log = lines (Filename.concat outdir "COSE_Key.log") in
      Alcotest.(check bool)
        "the verdict last" true
        (String.starts_with ~prefix:"COSE_Key: verified in "
           (List.nth log (List.length log - 1))))

let test_home_set () =
  with_fake ~home:"/opt/everparse" "ok" (fun ~prefix:_ ~exe:_ ~outdir ~args ->
      ok (Wire_cbor.run ~outdir [ schema () ]);
      let l = lines args in
      Alcotest.(check string)
        "postlude of EVERPARSE_HOME"
        (postlude "/opt/everparse")
        (List.nth l (List.length l - 1)))

let test_unverified () =
  with_fake "unverified" (fun ~prefix:_ ~exe:_ ~outdir ~args:_ ->
      fails_with ~msgs:[ "COSE_Key"; "not verified" ] (fun () ->
          Wire_cbor.run ~outdir [ schema () ]))

let test_uncompiled () =
  with_fake "uncompiled" (fun ~prefix:_ ~exe:_ ~outdir ~args:_ ->
      fails_with ~msgs:[ "COSE_Key"; "not compiled" ] (fun () ->
          Wire_cbor.run ~outdir [ schema () ]))

(* A tool that reports success but writes no C fails the run: the C is what
   the run hands on. *)
let test_no_c () =
  with_fake "no-c" (fun ~prefix:_ ~exe:_ ~outdir ~args:_ ->
      fails_with ~msgs:[ "COSE_Key" ] (fun () ->
          Wire_cbor.run ~outdir [ schema () ]))

let test_refused () =
  with_fake "refuse" (fun ~prefix:_ ~exe:_ ~outdir ~args:_ ->
      fails_with ~msgs:[ "COSE_Key"; "refused with code 3" ] (fun () ->
          Wire_cbor.run ~outdir [ schema () ]))

let suite =
  ( "wire_cbor",
    [
      Alcotest.test_case "tool in PATH" `Quick test_tool;
      Alcotest.test_case "tool missing" `Quick test_tool_missing;
      Alcotest.test_case "run" `Quick test_run;
      Alcotest.test_case "EVERPARSE_HOME set" `Quick test_home_set;
      Alcotest.test_case "not verified" `Quick test_unverified;
      Alcotest.test_case "not compiled" `Quick test_uncompiled;
      Alcotest.test_case "no C written" `Quick test_no_c;
      Alcotest.test_case "refused" `Quick test_refused;
    ] )
