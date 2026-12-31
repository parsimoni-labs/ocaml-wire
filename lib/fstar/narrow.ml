(* The functions of a module that loads on every width of [int], typed again
   with the [int] of that width: the text of its step module with each name
   of [WireGen.OCaml] and [WireGen.Runtime] that depends on the width as its
   name in [WireGen.Narrow] and [WireGen.NarrowRuntime]. *)

(* The types and operations of [WireGen.OCaml] whose meaning depends on the
   width of an [int], each defined under the same name in [WireGen.Narrow]. *)
let ocaml =
  [
    "int";
    "buf";
    "array";
    "array_length";
    "unsafe_get";
    "fits";
    "add";
    "sub";
    "mul";
    "lsl";
    "lsr";
    "land";
    "lt";
    "le";
    "gt";
    "ge";
    "eq";
    "ne";
    "to_int";
    "int32_to_int";
    "int64_of_int";
    "offset";
  ]

(* The operators of [WireGen.Runtime] that answer an [int], or a result that
   holds one. Those [WireGen.NarrowRuntime] does not define are named there
   all the same, so that F* refuses a module that calls one. *)
let runtime =
  [
    "sub";
    "rem";
    "lor";
    "framed";
    "lxor";
    "div";
    "asr";
    "min";
    "max";
    "ult";
    "ule";
    "ugt";
    "uge";
    "window";
    "uint63";
  ]

let is_ident c =
  match c with
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' | '.' -> true
  | _ -> false

let is_digit c = match c with '0' .. '9' -> true | _ -> false

(* The bound of a buffer's length is [Sys.max_string_length] of the host
   that generates, and a position's the bytes its window holds fewer. *)
let near_length = 4096

let length_bound n =
  match int_of_string_opt n with
  | Some n when n <= Sys.max_string_length ->
      let k = Sys.max_string_length - n in
      if k = 0 then Some "N.max_string_length"
      else if k <= near_length then
        Fmt.kstr Option.some "(N.max_string_length - %d)" k
      else None
  | _ -> None

(* A name [P.x] or [R.x] the width decides, as its narrow name; any other
   word as it is. *)
let word w =
  let narrow alias names =
    let n = String.length w in
    if n > 2 && w.[1] = '.' then
      let x = String.sub w 2 (n - 2) in
      if List.mem x names then Some (alias ^ "." ^ x) else None
    else None
  in
  let found =
    if w = "" then None
    else if w.[0] = 'P' then narrow "N" ocaml
    else if w.[0] = 'R' then narrow "NR" runtime
    else if is_digit w.[0] && String.for_all is_digit w then length_bound w
    else None
  in
  Option.value ~default:w found

(* [text] with each of its words through {!word}. *)
let words text =
  let b = Buffer.create (String.length text) in
  let n = String.length text in
  let rec go i =
    if i < n then
      if is_ident text.[i] then begin
        let j = ref i in
        while !j < n && is_ident text.[!j] do
          incr j
        done;
        Buffer.add_string b (word (String.sub text i (!j - i)));
        go !j
      end
      else begin
        Buffer.add_char b text.[i];
        go (i + 1)
      end
  in
  go 0;
  Buffer.contents b

let note =
  "(* Each function of the step module again, an [int] one of the width of the \
   host\n\
  \   that loads the module, 31, 32 or 63 bits, and a buffer one of that host: \
   that\n\
  \   it is typable is the proof that no [+], [-], [*] or [lsl] wraps and no \
   load\n\
  \   leaves the buffer at any of the three. *)\n\n"

(* The narrow module [m] of the step module [step], whose text is [text]. *)
let of_step ~step ~m text =
  let replace ~sub ~by s =
    let n = String.length sub in
    let rec find i =
      if i + n > String.length s then None
      else if String.sub s i n = sub then Some i
      else find (i + 1)
    in
    match find 0 with
    | None -> s
    | Some i ->
        String.sub s 0 i ^ by ^ String.sub s (i + n) (String.length s - i - n)
  in
  let text = replace ~sub:("module " ^ step) ~by:("module " ^ m) text in
  let text = words text in
  let text =
    replace ~sub:"module P = WireGen.OCaml\n"
      ~by:"module P = WireGen.OCaml\nmodule N = WireGen.Narrow\n" text
  in
  let text =
    replace ~sub:"module R = WireGen.Runtime\n"
      ~by:"module R = WireGen.Runtime\nmodule NR = WireGen.NarrowRuntime\n" text
  in
  replace ~sub:"#set-options \"--z3refresh\"\n\n"
    ~by:("#set-options \"--z3refresh\"\n\n" ^ note)
    text
