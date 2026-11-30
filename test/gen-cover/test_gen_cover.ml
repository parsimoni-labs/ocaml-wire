(* The coverage matrix of the code generators.

   The shapes are those of {!Fuzz_gen.registry}, one codec per combinator
   family of the DSL, which the fuzzers keep in step with the Wire API. Each
   one {!Wire.Codec} accepts and projects to 3D, so each one the generators
   must write a module for. {!refused} lists the shapes they refuse today, by
   family: a shape leaves the list with the change that covers it, and the list
   is deleted with the last one. *)

(* Why a shape is refused: the family of the DSL a generator does not read. *)
type family =
  | Wide_integer  (** [uint64], [int64], and a float, read as its bits *)
  | Uint_var  (** [uint n] and [uint_var] *)
  | Unnamed_map  (** a map [~maps] does not name: [bit], [variants], [lookup] *)
  | Byte_array_where
  | Tail  (** [all_bytes], [all_zeros], [zeroterm], [zeroterm_at_most] *)
  | Optional_or
  | Union
  | Array
  | Repeat
  | Casetype
  | Parameters
      (** [Param.input], [Param.output] and the actions that set one *)
  | Expression  (** a division, [sizeof] *)

let family_name = function
  | Wide_integer -> "a 64-bit integer or a float"
  | Uint_var -> "uint n and uint_var"
  | Unnamed_map -> "a map ~maps does not name"
  | Byte_array_where -> "byte_array_where"
  | Tail -> "all_bytes, all_zeros and zeroterm"
  | Optional_or -> "optional_or"
  | Union -> "union"
  | Array -> "array"
  | Repeat -> "repeat"
  | Casetype -> "casetype"
  | Parameters -> "parameters and actions"
  | Expression -> "a division or sizeof"

(* The registry shapes the generators refuse today. *)
let refused =
  [
    ("uint64", Wide_integer);
    ("uint64be", Wide_integer);
    ("uint64(endian_edges)", Wide_integer);
    ("uint64be(endian_edges)", Wide_integer);
    ("int64", Wide_integer);
    ("int64be", Wide_integer);
    ("int64(endian_edges)", Wide_integer);
    ("int64be(endian_edges)", Wide_integer);
    ("float32", Wide_integer);
    ("float32be", Wide_integer);
    ("float64", Wide_integer);
    ("float64be", Wide_integer);
    ("self_int64", Wide_integer);
    ("finite_float64", Wide_integer);
    ("nan_float64", Wide_integer);
    ("uint_var(1,little)", Uint_var);
    ("uint_var(2,little)", Uint_var);
    ("uint_var(3,little)", Uint_var);
    ("uint_var(3,big)", Uint_var);
    ("uint_var(5,little)", Uint_var);
    ("uint_var(5,big)", Uint_var);
    ("uint_var(7,little)", Uint_var);
    ("uint_var(7,big)", Uint_var);
    ("uint_var(3,little_edges)", Uint_var);
    ("uint_var(3,big_edges)", Uint_var);
    ("uint_var(7,little_edges)", Uint_var);
    ("uint_var(7,big_edges)", Uint_var);
    ("bit(uint8)", Unnamed_map);
    ("bit(uint16)", Unnamed_map);
    ("bit(uint16be)", Unnamed_map);
    ("bit(int8)", Unnamed_map);
    ("bit(int16)", Unnamed_map);
    ("bit(int16be)", Unnamed_map);
    ("map(uint8)", Unnamed_map);
    ("variants", Unnamed_map);
    ("variants_u16be", Unnamed_map);
    ("lookup", Unnamed_map);
    ("byte_array_where(4)", Byte_array_where);
    ("nested(4,byte_array_where4)", Byte_array_where);
    ("all_bytes", Tail);
    ("all_zeros", Tail);
    ("zeroterm", Tail);
    ("zeroterm_at_most(1)", Tail);
    ("zeroterm_at_most(8)", Tail);
    ("optional_dyn_after_span", Tail);
    ("nested(8,zeroterm_at_most8)", Tail);
    ("subcodec_ztonly(zeroterm)", Tail);
    ("optional_or(uint8)", Optional_or);
    ("optional_or(false)", Optional_or);
    ("optional_or_dynamic", Optional_or);
    ("union_after_span", Union);
    ("array(0,uint8)", Array);
    ("array(3,uint16be)", Array);
    ("array_seq(3,uint16be)", Array);
    ("array_seq(0,uint8)", Array);
    ("array(2,record)", Array);
    ("array(3,bounded_u8)", Array);
    ("array(2,enum_u16be)", Array);
    ("repeat(6,enum)", Repeat);
    ("repeat(0,uint8)", Repeat);
    ("repeat(8,uint8)", Repeat);
    ("repeat(7,uint16be)", Repeat);
    ("repeat_seq(8,uint8)", Repeat);
    ("repeat_seq(7,uint16be)", Repeat);
    ("subcodec_var(repeat)", Repeat);
    ("casetype_u8", Casetype);
    ("casetype_u16be_default", Casetype);
    ("casetype_enum_tag", Casetype);
    ("casetype_lookup_tag", Casetype);
    ("casetype_where_tag", Casetype);
    ("casetype_u64_tag", Casetype);
    ("casetype_keyword_tag", Casetype);
    ("action", Parameters);
    ("action_on_act", Parameters);
    ("rest_bytes", Parameters);
    ("param_input", Parameters);
    ("param_size", Parameters);
    ("expr_ops", Expression);
    ("sizeof", Expression);
  ]

(* What each generator answers for a codec: [None] for a module, the refusal
   otherwise. *)
let generators c =
  let refusal f =
    match f () with () -> None | exception Invalid_argument why -> Some why
  in
  [
    ( "Wire_ocaml.v ~target:`OCaml",
      refusal (fun () -> ignore (Wire_ocaml.v ~target:`OCaml c)) );
    ( "Wire_ocaml.v ~target:`OxCaml",
      refusal (fun () -> ignore (Wire_ocaml.v ~target:`OxCaml c)) );
    ("Wire_rust.v", refusal (fun () -> ignore (Wire_rust.v c)));
  ]

(* A shape outside [refused] has a module from every generator; a shape in it
   is still refused by one, so that an entry cannot outlive its refusal. *)
let test_shape label (Fuzz_gen.Pack g) () =
  let c = Fuzz_gen.codec g in
  (match Wire.Everparse.project c with
  | _ -> ()
  | exception Invalid_argument why ->
      Alcotest.failf "%s does not project to 3D: %s" label why);
  let answers = generators c in
  match List.assoc_opt label refused with
  | None ->
      List.iter
        (fun (generator, refusal) ->
          Option.iter
            (fun why ->
              Alcotest.failf "%s refuses %s, which Wire.Codec accepts: %s"
                generator label why)
            refusal)
        answers
  | Some family ->
      if List.for_all (fun (_, refusal) -> Option.is_none refusal) answers then
        Alcotest.failf
          "every generator accepts %s: remove it from the shapes refused for %s"
          label (family_name family)

let test_refused_are_shapes () =
  List.iter
    (fun (label, _) ->
      if not (List.mem_assoc label Fuzz_gen.registry) then
        Alcotest.failf "%s is refused but is not a shape of the registry" label)
    refused

let suite =
  ( "gen_cover",
    Alcotest.test_case "the refused shapes are shapes" `Quick
      test_refused_are_shapes
    :: List.map
         (fun (label, p) ->
           Alcotest.test_case label `Quick (test_shape label p))
         Fuzz_gen.registry )
