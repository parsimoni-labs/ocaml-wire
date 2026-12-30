(* Wire_asn1 against a stand-in for everparse-asn1.exe: a script that records
   its arguments and environment in [WIRE_FAKE_ARGS], writes F* modules, C
   and a file of another kind in the directory of [--odir], and answers as
   [WIRE_FAKE_MODE] says. *)

open Wire

let discharged = "All verification conditions discharged"

let script =
  Fmt.str
    {|#!/bin/sh
printf '%%s\n' "EVERPARSE_HOME=$EVERPARSE_HOME" "$@" > "$WIRE_FAKE_ARGS"
while [ $# -gt 0 ]; do
  case $1 in --odir) odir=$2; shift ;; esac
  shift
done
for f in Names.fst Names.c Names.h Names.o; do echo "$f" > "$odir/$f"; done
case $WIRE_FAKE_MODE in
  refuse) echo "syntax error"; exit 3 ;;
  once) echo "%s" ;;
  *) echo "%s"; echo "%s" ;;
esac
|}
    discharged discharged discharged

let schema () =
  let (Asn1_modules.Packed t) = Asn1_modules.names in
  Asn1.project "Names" (Asn1.codec t)

let read file = In_channel.with_open_bin file In_channel.input_all

(* [with_env vars f] runs [f] with each variable of [vars] set, then restores
   them; a variable that was unset is restored as empty, which Wire_asn1
   reads as unset. *)
let with_env vars f =
  let saved = List.map (fun (k, _) -> (k, Sys.getenv_opt k)) vars in
  List.iter (fun (k, v) -> Unix.putenv k v) vars;
  Fun.protect f ~finally:(fun () ->
      List.iter (fun (k, v) -> Unix.putenv k (Option.value v ~default:"")) saved)

(* A prefix [<tmp>/bin/everparse-asn1.exe] and an empty output directory. The
   stand-in is a shell script, which only a POSIX system runs. *)
let with_fake ?(home = "") mode f =
  if Sys.win32 then Alcotest.skip ();
  let prefix = Filename.temp_dir "wire-asn1" "" in
  let bin = Filename.concat prefix "bin" in
  Sys.mkdir bin 0o755;
  let exe = Filename.concat bin "everparse-asn1.exe" in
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

let test_tool () =
  with_fake "ok" (fun ~prefix:_ ~exe ~outdir:_ ~args:_ ->
      Alcotest.(check (option string)) "in PATH" (Some exe) (Wire_asn1.tool ()))

let test_tool_missing () =
  let empty = Filename.temp_dir "wire-asn1-empty" "" in
  with_env
    [ ("PATH", empty); ("HOME", empty); ("USERPROFILE", empty) ]
    (fun () ->
      Alcotest.(check (option string)) "nowhere" None (Wire_asn1.tool ());
      fails_with ~msgs:[ "everparse-asn1.exe" ] (fun () ->
          Wire_asn1.run ~outdir:empty [ schema () ]))

let test_run () =
  with_fake "ok" (fun ~prefix ~exe:_ ~outdir ~args ->
      ok (Wire_asn1.run ~outdir [ schema () ]);
      let l = lines args in
      Alcotest.(check string)
        "EVERPARSE_HOME is the tool's prefix"
        ("EVERPARSE_HOME=" ^ prefix)
        (List.hd l);
      Alcotest.(check string) "roots" "Names" (after "--root" l);
      Alcotest.(check bool)
        "no compilation" true
        (List.mem "--skip_compilation" l);
      Alcotest.(check string)
        "the module last" "Names.asn"
        (Filename.basename (List.nth l (List.length l - 1)));
      Alcotest.(check string)
        "the module written"
        (Fmt.str "%a" Asn1.pp (schema ()))
        (read (Filename.concat outdir "Names.asn"));
      List.iter
        (fun f ->
          Alcotest.(check string) f (f ^ "\n") (read (Filename.concat outdir f)))
        [ "Names.fst"; "Names.c"; "Names.h" ];
      Alcotest.(check bool)
        "an object file is not copied" false
        (Sys.file_exists (Filename.concat outdir "Names.o"));
      let log = lines (Filename.concat outdir "Names.log") in
      Alcotest.(check bool)
        "the verdict last" true
        (String.starts_with ~prefix:"Names: verified in "
           (List.nth log (List.length log - 1))))

let test_home_set () =
  with_fake ~home:"/opt/everparse" "ok" (fun ~prefix:_ ~exe:_ ~outdir ~args ->
      ok (Wire_asn1.run ~outdir [ schema () ]);
      Alcotest.(check string)
        "EVERPARSE_HOME as set" "EVERPARSE_HOME=/opt/everparse"
        (List.hd (lines args)))

(* everparse-asn1 runs F* on the specification and on the implementation: one
   module verified is not the schema verified. *)
let test_one_module () =
  with_fake "once" (fun ~prefix:_ ~exe:_ ~outdir ~args:_ ->
      fails_with ~msgs:[ "Names"; "not verified" ] (fun () ->
          Wire_asn1.run ~outdir [ schema () ]))

let test_refused () =
  with_fake "refuse" (fun ~prefix:_ ~exe:_ ~outdir ~args:_ ->
      fails_with ~msgs:[ "Names"; "refused with code 3" ] (fun () ->
          Wire_asn1.run ~outdir [ schema () ]))

let suite =
  ( "wire_asn1",
    [
      Alcotest.test_case "tool in PATH" `Quick test_tool;
      Alcotest.test_case "tool missing" `Quick test_tool_missing;
      Alcotest.test_case "run" `Quick test_run;
      Alcotest.test_case "EVERPARSE_HOME set" `Quick test_home_set;
      Alcotest.test_case "one module verified" `Quick test_one_module;
      Alcotest.test_case "refused" `Quick test_refused;
    ] )
