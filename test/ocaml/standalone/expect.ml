(* What the tests here check of a generated module. The generated modules
   link wire.runtime alone; these checks may also use fmt. *)

open Wire_runtime

let failures = ref 0

let check what ok =
  if not ok then begin
    incr failures;
    Fmt.pr "FAIL %s@." what
  end

let bytes_of l = Bytes.init (List.length l) (fun i -> Char.chr (List.nth l i))

(* [r] is an error of [kind] at [at], naming [field]. *)
let parse_error what ?(field = []) ~at kind = function
  | Ok _ -> check (what ^ ": no error") false
  | Error e ->
      check
        (Fmt.str "%s: %a" what Error.pp e)
        (Error.equal e { at; field; kind })

let invalid what f =
  match f () with
  | _ -> check (what ^ ": no error") false
  | exception Invalid_argument _ -> ()

(* The record of a decoder that accepts. *)
let ok what = function
  | Ok r -> r
  | Error e -> Fmt.failwith "%s: %a" what Error.pp e

(* A record decoded from [good] and encoded again gives back [good]; a buffer
   one byte short and a negative offset are the end of input. *)
let round_trip what ~size ~decode ~encode good =
  let buf = bytes_of good in
  let out = Bytes.make size '\000' in
  encode (ok what (decode buf 0)) out 0;
  check (what ^ ": round trip") (Bytes.equal buf out);
  parse_error (what ^ ": short") ~at:0
    (Unexpected_eof { expected = size; got = size - 1 })
    (decode (Bytes.sub buf 0 (size - 1)) 0);
  parse_error
    (what ^ ": negative offset")
    ~at:(-1)
    (Unexpected_eof { expected = size; got = 0 })
    (decode buf (-1))

(* The generated sources in the current directory name nothing of wire's but
   wire.runtime. *)
let sources () =
  Array.iter
    (fun f ->
      if Filename.check_suffix f ".ml" && String.starts_with ~prefix:"s_" f then begin
        let ic = open_in_bin f in
        let s = really_input_string ic (in_channel_length ic) in
        close_in ic;
        let rec mentions i =
          i + 5 <= String.length s
          && (String.sub s i 5 = "Wire." || mentions (i + 1))
        in
        check (f ^ " mentions Wire.") (not (mentions 0))
      end)
    (Sys.readdir ".")

let exit () = if !failures > 0 then exit 1 else print_endline "ok"
