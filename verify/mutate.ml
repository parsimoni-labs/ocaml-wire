(* mutate.exe FILE TEXT REPLACEMENT prints FILE with its one occurrence of
   TEXT replaced: a defect planted in a generated module. It fails when TEXT
   does not occur exactly once, so a mutant the generated code no longer
   holds fails the suite instead of checking the unmutated code. *)

let occurrences ~sub s =
  let n = String.length sub in
  let rec go i acc =
    if i + n > String.length s then List.rev acc
    else if String.sub s i n = sub then go (i + n) (i :: acc)
    else go (i + 1) acc
  in
  if n = 0 then [] else go 0 []

let () =
  match Sys.argv with
  | [| _; file; text; replacement |] -> (
      let src = In_channel.with_open_bin file In_channel.input_all in
      match occurrences ~sub:text src with
      | [ i ] ->
          print_string (String.sub src 0 i);
          print_string replacement;
          let j = i + String.length text in
          print_string (String.sub src j (String.length src - j))
      | is ->
          Fmt.epr "mutate: %s holds %S %d times, not once@." file text
            (List.length is);
          exit 1)
  | _ ->
      prerr_endline "usage: mutate.exe FILE TEXT REPLACEMENT";
      exit 2
