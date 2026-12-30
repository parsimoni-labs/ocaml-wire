open Dsl
open Lower_3d

let inner_wire_size = inner_wire_size
let index_bound_elt = index_bound_elt

(* The names 3D rejects, the F* keywords that fail once EverParse writes a
   field as an F* binder, and [typeof], which KaRaMeL leaves as is in the C. *)
module Reserved_3d = Set.Make (String)

let reserved_3d =
  Reserved_3d.of_list
    (String.split_on_char ' '
       "typedef struct casetype switch case default enum extern mutable \
        entrypoint export output where if else return abort var unit bool true \
        false sizeof this int char void float double long short unsigned \
        signed static const volatile auto register union while for do break \
        continue goto type inline UINT8 UINT16 UINT16BE UINT32 UINT32BE UINT64 \
        UINT64BE Bool PUINT8 abstract and as assert assume attributes begin by \
        calc class decreases default downto effect eliminate ensures exception \
        exists forall friend fun function ghost include inline_for_extraction \
        instance introduce irreducible layered_effect let logic match module \
        new new_effect noeq noextract opaque_to_smt open polymonadic_bind \
        polymonadic_subcomp private range_of rec reflectable reifiable reify \
        requires restart_solver returns set_range_of sub_effect synth then tot \
        total try unfold unopteq val when with end in of opaque quote \
        unfoldable aligned all_bytes all_zeros field_pos field_ptr \
        field_ptr_after is_range_okay pointer probe refining specialize string \
        UINT8BE typeof")

(* KaRaMeL drops the trailing underscores of a C identifier, so a [typeof]
   escaped with one would reach the C as the keyword: it takes [3d] instead. *)
let c_unsafe = [ "typeof" ]

let escape_3d name =
  if Names.escapes ~suffix:"3d" c_unsafe name then name ^ "3d"
  else
    let rec reserved n =
      Reserved_3d.mem (String.sub name 0 n) reserved_3d
      || (n > 0 && name.[n - 1] = '_' && reserved (n - 1))
    in
    if reserved (String.length name) then name ^ "_" else name

(* 3D declares the constants of every enum of a module in one namespace, so
   each takes its enum's name: [A] of [E] is [E_A], and two enums naming the
   same case stay apart. *)
let enum_constant enum case = escape_3d (enum ^ "_" ^ case)
let struct_tag_name name = "Wire" ^ escape_3d name
let pp_endian ppf = function Little -> () | Big -> Fmt.string ppf "BE"

let pp_bitfield_base ppf = function
  | U8 -> Fmt.string ppf "UINT8"
  | U16 e -> Fmt.pf ppf "UINT16%a" pp_endian e
  | U32 e -> Fmt.pf ppf "UINT32%a" pp_endian e

let pp_cast_type ppf = function
  | `U8 -> Fmt.string ppf "UINT8"
  | `U16 -> Fmt.string ppf "UINT16"
  | `U32 -> Fmt.string ppf "UINT32"
  | `U64 -> Fmt.string ppf "UINT64"

let string_of_uint64 n =
  let ten = 10L in
  let rec loop n acc =
    let q = Int64.unsigned_div n ten in
    let r = Int64.unsigned_rem n ten |> Int64.to_int in
    let acc = Char.chr (Char.code '0' + r) :: acc in
    if q = 0L then acc else loop q acc
  in
  String.of_seq (List.to_seq (loop n []))

let rec pp_expr : type a. a expr Fmt.t =
 fun ppf expr ->
  match expr with
  | Int n when n < 0 ->
      Fmt.invalid_arg
        "Wire: negative integer literal %d has no 3D projection (EverParse has \
         no negative literals)"
        n
  | Int n -> Fmt.int ppf n
  | Int64 n -> Fmt.pf ppf "%suL" (string_of_uint64 n)
  | Bool true -> Fmt.string ppf "true"
  | Bool false -> Fmt.string ppf "false"
  | Ref (_, name) -> Fmt.string ppf (escape_3d name)
  | Param_ref p -> Fmt.string ppf (escape_3d p.name)
  | Sizeof t -> Fmt.pf ppf "sizeof (%a)" pp_typ t
  | Sizeof_this -> Fmt.string ppf "sizeof (this)"
  | Field_pos -> invalid_arg "Wire: field_pos has no 3D projection"
  | Add (a, b) -> Fmt.pf ppf "(%a + %a)" pp_expr a pp_expr b
  | Sub (a, b) -> Fmt.pf ppf "(%a - %a)" pp_expr a pp_expr b
  | Mul (a, b) -> Fmt.pf ppf "(%a * %a)" pp_expr a pp_expr b
  | Div (a, b) -> Fmt.pf ppf "(%a / %a)" pp_expr a pp_expr b
  | Mod (a, b) -> Fmt.pf ppf "(%a %% %a)" pp_expr a pp_expr b
  | Land (a, b) -> Fmt.pf ppf "(%a & %a)" pp_expr a pp_expr b
  | Land64 (a, b) -> Fmt.pf ppf "(%a & %a)" pp_expr a pp_expr b
  | Lsr64 (a, b) -> Fmt.pf ppf "(%a >> %a)" pp_expr a pp_expr b
  | Lor (a, b) -> Fmt.pf ppf "(%a | %a)" pp_expr a pp_expr b
  | Lxor (a, b) -> Fmt.pf ppf "(%a ^ %a)" pp_expr a pp_expr b
  | Lnot a -> Fmt.pf ppf "(~%a)" pp_expr a
  | Lsl (a, b) -> Fmt.pf ppf "(%a << %a)" pp_expr a pp_expr b
  | Lsr (a, b) -> Fmt.pf ppf "(%a >> %a)" pp_expr a pp_expr b
  | Eq (a, b) -> Fmt.pf ppf "(%a == %a)" pp_expr a pp_expr b
  | Ne (a, b) -> Fmt.pf ppf "(%a != %a)" pp_expr a pp_expr b
  | Lt (a, b) -> Fmt.pf ppf "(%a < %a)" pp_expr a pp_expr b
  | Le (a, b) -> Fmt.pf ppf "(%a <= %a)" pp_expr a pp_expr b
  | Gt (a, b) -> Fmt.pf ppf "(%a > %a)" pp_expr a pp_expr b
  | Ge (a, b) -> Fmt.pf ppf "(%a >= %a)" pp_expr a pp_expr b
  | And (a, b) -> Fmt.pf ppf "(%a && %a)" pp_expr a pp_expr b
  | Or (a, b) -> Fmt.pf ppf "(%a || %a)" pp_expr a pp_expr b
  | Not a -> Fmt.pf ppf "(!%a)" pp_expr a
  | Cast (t, (Sizeof _ as e)) ->
      Fmt.pf ppf "((%a) (%a))" pp_cast_type t pp_expr e
  | Cast (t, (Sizeof_this as e)) ->
      Fmt.pf ppf "((%a) (%a))" pp_cast_type t pp_expr e
  | Cast (t, e) -> Fmt.pf ppf "((%a) %a)" pp_cast_type t pp_expr e
  | If_then_else (c, t, e) ->
      Fmt.pf ppf "((%a) ? %a : %a)" pp_expr c pp_expr t pp_expr e
  | Previous _ -> previous_outside ()
  | Accumulator _ -> accumulator_outside ()

and pp_typ : type a. a typ Fmt.t =
 fun ppf typ ->
  match typ with
  | Uint8 -> Fmt.string ppf "UINT8"
  | Uint16 e -> Fmt.pf ppf "UINT16%a" pp_endian e
  | Uint32 e -> Fmt.pf ppf "UINT32%a" pp_endian e
  | Uint64 e -> Fmt.pf ppf "UINT64%a" pp_endian e
  (* 3D has no signed types: the OCaml decoder reads the bits as two's
     complement. *)
  | Int8 -> Fmt.string ppf "UINT8"
  | Int16 e -> Fmt.pf ppf "UINT16%a" pp_endian e
  | Int32 e -> Fmt.pf ppf "UINT32%a" pp_endian e
  | Int64 e -> Fmt.pf ppf "UINT64%a" pp_endian e
  (* 3D has no float types: [is_nan] and [is_finite] refine the bits. *)
  | Float32 e -> Fmt.pf ppf "UINT32%a" pp_endian e
  | Float64 e -> Fmt.pf ppf "UINT64%a" pp_endian e
  | Uint_var { size; endian } ->
      Fmt.pf ppf "UINT%a(%a)" pp_endian endian pp_expr size
  | Bits { base; _ } -> pp_bitfield_base ppf base
  | Unit -> Fmt.string ppf "unit"
  | All_bytes -> Fmt.string ppf "all_bytes"
  | All_zeros -> Fmt.string ppf "all_zeros"
  | Zeroterm -> Fmt.string ppf "UINT8[:zeroterm]"
  | Zeroterm_at_most { size } ->
      Fmt.pf ppf "UINT8[:zeroterm-byte-size-at-most %a]" pp_expr size
  | Where { cond; inner } -> Fmt.pf ppf "%a { %a }" pp_typ inner pp_expr cond
  | Array { len; elem; _ } -> Fmt.pf ppf "%a[%a]" pp_typ elem pp_expr len
  | Byte_array { size } | Byte_slice { size } ->
      Fmt.pf ppf "UINT8[:byte-size %a]" pp_expr size
  | Byte_array_where { size; cond; _ } ->
      Fmt.pf ppf "UINT8 { %a }[:byte-size %a]" pp_expr cond pp_expr size
  | Single_elem { size; elem; at_most = false } when byte_region elem ->
      pp_typ ppf (Byte_array { size })
  | Single_elem { size; elem; at_most = false } ->
      Fmt.pf ppf "%a[:byte-size-single-element-array %a]" pp_typ elem pp_expr
        size
  | Single_elem { size; elem; at_most = true } ->
      Fmt.pf ppf "%a[:byte-size-single-element-array-at-most %a]" pp_typ elem
        pp_expr size
  | Enum { name; _ } -> Fmt.string ppf (escape_3d name)
  (* A casetype whose bodies read the enclosing struct takes those values. *)
  | Casetype { name; cases; _ } -> (
      match case_args cases with
      | [] -> Fmt.string ppf name
      | args ->
          Fmt.pf ppf "%s(%a)" name Fmt.(list ~sep:comma pp_packed_expr) args)
  | Struct { name; _ } -> Fmt.string ppf name
  | Type_ref name -> Fmt.string ppf name
  | Qualified_ref { module_; name } -> Fmt.pf ppf "%s::%s" module_ name
  | Apply { typ; args } ->
      Fmt.pf ppf "%a(%a)" pp_typ typ Fmt.(list ~sep:comma pp_packed_expr) args
  | Map { inner; _ } -> pp_typ ppf inner
  (* The dispatch declaration takes the tag as its parameter, then the values
     its case bodies read from the enclosing struct. *)
  | Union { name; on; cases; _ } ->
      Fmt.pf ppf "%s(%a)" name
        Fmt.(list ~sep:comma pp_packed_expr)
        (Pack_expr on :: case_args cases)
  (* A sub-codec with parameters is a typedef with formals, which the enclosing
     codec passes under the same names. *)
  | Codec { codec_name; codec_struct; _ } -> (
      match codec_struct.params with
      | [] -> Fmt.string ppf codec_name
      | params ->
          Fmt.pf ppf "%s(%a)" codec_name
            Fmt.(list ~sep:comma string)
            (List.map (fun (p : param) -> p.param_name) params))
  (* A decoration is the whole type of a field, which [pp_field] prints; here
     only a constant gate, which erases it, is printed. *)
  | Optional { present = Bool true; inner } -> pp_typ ppf inner
  | Optional { present = Bool false; _ } -> Fmt.string ppf "UINT8"
  | Optional_or { present = Bool true; inner; _ } -> pp_typ ppf inner
  | Optional_or { present = Bool false; _ } -> Fmt.string ppf "UINT8"
  | Optional _ | Optional_or _ | Repeat _ -> assert false
  | Der _ -> invalid_arg "Wire: an ASN.1 component has no 3D projection"
  | Cbor _ -> invalid_arg "Wire: a CBOR member has no 3D projection"

and pp_packed_expr ppf (Pack_expr e) = pp_expr ppf e

(* 3D's [var x = a;] takes an atomic action, not an expression, so a [Var] is
   printed by substituting its expression in the statements after it. *)
let rec subst_expr : type a. (string * int expr) list -> a expr -> a expr =
 fun env e ->
  let r e = subst_expr env e in
  match e with
  | Int _ | Int64 _ | Bool _ | Param_ref _ | Sizeof _ | Sizeof_this | Field_pos
    ->
      e
  | Ref (I, name) -> ( try List.assoc name env with Not_found -> e)
  | Ref (I64, _) -> e
  | Add (a, b) -> Add (r a, r b)
  | Sub (a, b) -> Sub (r a, r b)
  | Mul (a, b) -> Mul (r a, r b)
  | Div (a, b) -> Div (r a, r b)
  | Mod (a, b) -> Mod (r a, r b)
  | Land (a, b) -> Land (r a, r b)
  | Land64 (a, b) -> Land64 (r a, r b)
  | Lsr64 (a, b) -> Lsr64 (r a, r b)
  | Lor (a, b) -> Lor (r a, r b)
  | Lxor (a, b) -> Lxor (r a, r b)
  | Lnot a -> Lnot (r a)
  | Lsl (a, b) -> Lsl (r a, r b)
  | Lsr (a, b) -> Lsr (r a, r b)
  | Eq (a, b) -> Eq (r a, r b)
  | Ne (a, b) -> Ne (r a, r b)
  | Lt (a, b) -> Lt (r a, r b)
  | Le (a, b) -> Le (r a, r b)
  | Gt (a, b) -> Gt (r a, r b)
  | Ge (a, b) -> Ge (r a, r b)
  | And (a, b) -> And (r a, r b)
  | Or (a, b) -> Or (r a, r b)
  | Not a -> Not (r a)
  | Cast (w, x) -> Cast (w, r x)
  | If_then_else (c, a, b) -> If_then_else (r c, r a, r b)
  | Previous (first, a) -> Previous (r first, r a)
  | Accumulator _ -> e

let pp_stmt env ppf stmt =
  let e a = subst_expr env a in
  match stmt with
  | Assign (p, x) -> Fmt.pf ppf "*%s = %a;" (escape_3d p.name) pp_expr (e x)
  | Extern_call (fn, args) -> Fmt.pf ppf "%s(%s);" fn (String.concat ", " args)
  | Return x -> Fmt.pf ppf "return %a;" pp_expr (e x)
  | Abort -> Fmt.string ppf "abort;"
  | Field_pos_32 v -> Fmt.pf ppf "var %s = field_pos_32;" v
  | If _ | Var _ ->
      (* [pp_stmts] prints these. *)
      assert false

let rec pp_stmts env ppf = function
  | [] -> ()
  | Var (name, x) :: rest -> pp_stmts ((name, subst_expr env x) :: env) ppf rest
  | If (cond, then_, else_opt) :: rest ->
      let cond = subst_expr env cond in
      (match else_opt with
      | None -> Fmt.pf ppf "if (%a) { %a }" pp_expr cond (pp_stmts env) then_
      | Some else_ ->
          Fmt.pf ppf "if (%a) { %a } else { %a }" pp_expr cond (pp_stmts env)
            then_ (pp_stmts env) else_);
      if rest <> [] then Fmt.sp ppf ();
      pp_stmts env ppf rest
  | stmt :: rest ->
      pp_stmt env ppf stmt;
      if rest <> [] then Fmt.sp ppf ();
      pp_stmts env ppf rest

(* 3D ends an action at an [if], each branch running to the end of the action,
   and at a [return]. The statements after an [if] are copied into both of its
   branches, and a branch ends at its first [return]. An [:on-success] action
   returns a Bool, so one that runs to its end returns [true], as in OCaml. *)
let rec terminal_ifs = function
  | [] -> []
  | (Return _ as s) :: _ -> [ s ]
  | If (c, t, e) :: (_ :: _ as rest) ->
      let branch b = terminal_ifs (b @ rest) in
      [ If (c, branch t, Some (branch (Option.value ~default:[] e))) ]
  | [ If (c, t, e) ] -> [ If (c, terminal_ifs t, Option.map terminal_ifs e) ]
  | s :: rest -> s :: terminal_ifs rest

let pp_action ppf = function
  | Success stmts ->
      Fmt.pf ppf "@[<h>{:on-success %a }@]" (pp_stmts [])
        (terminal_ifs (stmts @ [ Return (Bool true) ]))
  | Act stmts ->
      (* An [:act] block is unit, so its trailing [return] goes, as
         [Everparse.act_stmts] drops it where it adds the setters. *)
      let stmts =
        match List.rev stmts with
        | Return _ :: rest -> List.rev rest
        | _ -> stmts
      in
      Fmt.pf ppf "@[<h>{:act %a }@]" (pp_stmts []) (terminal_ifs stmts)

(* What 3D writes after a field's name. *)
type field_suffix =
  | No_suffix
  | Bitwidth of int
  | Byte_array of int expr
  | Single_elem of { size : int expr; at_most : bool }
  | Array of int expr
  | Zeroterm
  | Zeroterm_at_most of int expr

(* [inner_wire_size] as an expression, which also sizes a span or region whose
   size is an expression: the [byte-size] of an enclosing optional or array. *)
let rec inner_wire_size_expr : type a. a typ -> int expr option = function
  | Byte_array { size } | Byte_slice { size } | Byte_array_where { size; _ } ->
      Some size
  | Single_elem { size; _ } -> Some size
  | Zeroterm_at_most { size } -> Some size
  | Uint_var { size; _ } -> Some size
  | Array { len; elem; _ } -> (
      match inner_wire_size_expr elem with
      | Some s -> Some (Mul (len, s))
      | None -> None)
  | Apply { typ; _ } -> inner_wire_size_expr typ
  (* [is_array_element] looks through these, so they take the inner's size. *)
  | Where { inner; _ } -> inner_wire_size_expr inner
  | Map { inner; _ } -> inner_wire_size_expr inner
  | Enum { base; _ } -> inner_wire_size_expr base
  | t -> ( match inner_wire_size t with Some n -> Some (Int n) | None -> None)

(* A scalar or byte element prints as a [UINT], which is [nz]: only a named
   composite can be a list element that is not. *)
let rec renders_as_named_composite : type a. a typ -> bool = function
  | Codec _ | Casetype _ -> true
  | Map { inner; _ } -> renders_as_named_composite inner
  | Where { inner; _ } -> renders_as_named_composite inner
  | _ -> false

(* The printer of a byte-budget list element. EverParse rejects a list whose
   element may consume no bytes, so [v] refuses one. *)
module Nlist_elem : sig
  type t

  val v : 'a typ -> (Format.formatter -> unit) -> t
  val pp : t -> Format.formatter -> unit
end = struct
  type t = Format.formatter -> unit

  let v : type a. a typ -> (Format.formatter -> unit) -> t =
   fun elem pp ->
    if (not (renders_as_named_composite elem)) || nz elem then pp
    else
      Fmt.invalid_arg
        "Everparse: byte-budget list over %a, whose parser may consume zero \
         bytes; EverParse rejects a non-[nz] list element"
        pp_typ elem

  let pp t = t
end

let rec bit_width_of : type a. a typ -> int option = function
  | Bits { width; _ } -> Some width
  | Uint8 | Int8 -> Some 8
  | Uint16 _ | Int16 _ -> Some 16
  | Uint32 _ | Int32 _ -> Some 32
  | Uint64 _ | Int64 _ -> Some 64
  | Map { inner; _ } -> bit_width_of inner
  | Where { inner; _ } -> bit_width_of inner
  | Apply { typ; _ } -> bit_width_of typ
  | Enum { base; _ } -> bit_width_of base
  | _ -> None

(* When [nvariants = 2 ^ width] the bound [< nvariants] always holds and is
   not printed. [1 lsl width] overflows from [width = 62]. *)
let lookup_is_exhaustive ~nvariants ~width =
  width >= 1 && width < 62 && nvariants = 1 lsl width

(* The values a closed enum admits, which the projection states as a
   refinement so that the C rejects what the OCaml decoder rejects. *)
let rec enum_cases_of : type a. a typ -> int list option = function
  | Enum { cases; closed = true; _ } -> Some (List.map snd cases)
  | Enum { closed = false; _ } -> None
  | Map { inner; _ } -> enum_cases_of inner
  | Where { inner; _ } -> enum_cases_of inner
  | Apply { typ; _ } -> enum_cases_of typ
  | _ -> None

(* An open enum array element prints as its base: its 3D enum type would make
   the C reject a value the OCaml decoder accepts. *)
let rec open_enum_elem_base : type a. a typ -> (Format.formatter -> unit) option
    = function
  | Enum { closed = false; base; _ } -> Some (fun ppf -> pp_typ ppf base)
  | Map { inner; _ } -> open_enum_elem_base inner
  | Where { inner; _ } -> open_enum_elem_base inner
  | Apply { typ; _ } -> open_enum_elem_base typ
  | _ -> None

let rec optional_suffix : type a.
    bool expr -> a typ -> field_suffix * (Format.formatter -> unit) =
 fun present inner ->
  match if optional_region inner then None else inner_wire_size_expr inner with
  | Some s ->
      (* A region of [present ? s : 0] bytes, whose element prints without its
         own [byte-size]. A closed enum goes through its refined-element struct,
         which checks its membership. *)
      let pp_base =
        match closed_enum_elem inner with
        | Some (name, _, _ :: _) ->
            fun ppf -> Fmt.string ppf (enum_elem_struct_name name)
        | _ -> snd (field_suffix inner)
      in
      (Byte_array (If_then_else (present, s, Int 0)), pp_base)
  | None ->
      (* A self-delimiting inner: a casetype on [present ? 1 : 0] selects the
         absent case or the inner. *)
      let opt_name = optional_casetype_name inner in
      let arg = If_then_else (present, Int 1, Int 0) in
      ( No_suffix,
        fun ppf ->
          pp_typ ppf
            (Apply
               {
                 typ = Type_ref opt_name;
                 args = Pack_expr arg :: optional_casetype_args inner;
               }) )

and field_suffix : type a. a typ -> field_suffix * (Format.formatter -> unit) =
 fun typ ->
  match typ with
  | Bits { width; base; _ } ->
      (Bitwidth width, fun ppf -> pp_bitfield_base ppf base)
  | Uint_var { size; _ } -> (Byte_array size, fun ppf -> Fmt.string ppf "UINT8")
  | Byte_array { size } | Byte_slice { size } ->
      (Byte_array size, fun ppf -> Fmt.string ppf "UINT8")
  | Byte_array_where { size; elt_var; _ } ->
      let synth = synth_name_of_elt_var elt_var in
      (Byte_array size, fun ppf -> Fmt.string ppf synth)
  | Single_elem { size; elem; at_most = false } when byte_region elem ->
      field_suffix (Byte_array { size })
  | Single_elem { size; _ } when Option.is_some (primitive_region typ) ->
      ( No_suffix,
        fun ppf ->
          pp_typ ppf
            (Apply
               {
                 typ = Type_ref (primitive_region_name typ);
                 args = [ Pack_expr size ];
               }) )
  | Single_elem { size; elem; at_most } ->
      (* A wrapper-needing element goes through its synthesised struct, applied
         to the formals that struct lifted out of the enclosing scope; a bare
         scalar or named struct renders inline. *)
      let pp_elem ppf =
        match single_elem_struct elem with
        | Some name -> pp_typ ppf (synth_ref name (wrap_formals elem))
        | None -> pp_typ ppf elem
      in
      (Single_elem { size; at_most }, pp_elem)
  | Array { len; elem; _ } -> array_suffix len elem
  | Map { inner; _ } -> field_suffix inner
  | Enum { base; _ } -> field_suffix base
  | Optional { present = Bool true; inner } -> field_suffix inner
  | Optional { present = Bool false; _ } ->
      (Byte_array (Int 0), fun ppf -> Fmt.string ppf "UINT8")
  | Optional { present; inner } -> optional_suffix present inner
  | Optional_or { present = Bool true; inner; _ } -> field_suffix inner
  | Optional_or { present = Bool false; _ } ->
      (Byte_array (Int 0), fun ppf -> Fmt.string ppf "UINT8")
  | Optional_or { inner; _ } ->
      (* The inner is always on the wire: the gate only picks the decoded value
         or the default. *)
      field_suffix inner
  | Repeat { size; elem; _ } -> repeat_suffix size elem
  | Zeroterm -> (Zeroterm, fun ppf -> Fmt.string ppf "UINT8")
  | Zeroterm_at_most { size } ->
      (Zeroterm_at_most size, fun ppf -> Fmt.string ppf "UINT8")
  | _ -> (No_suffix, fun ppf -> pp_typ ppf typ)

(* 3D's [name[len]] takes byte elements only: wider elements go under a
   [byte-size] of [len] times their size. *)
and array_suffix : type a.
    int expr -> a typ -> field_suffix * (Format.formatter -> unit) =
 fun len elem ->
  match (inner_wire_size elem, inner_wire_size_expr elem) with
  | Some 1, _ -> (
      match index_bound_elt elem with
      | Some (elt_var, _) ->
          (* A lookup index prints as the refined byte of a
             [byte_array_where], which carries its [< n] bound. *)
          ( Byte_array len,
            fun ppf -> Fmt.string ppf (synth_name_of_elt_var elt_var) )
      | None ->
          let pp_elem ppf =
            match open_enum_elem_base elem with
            | Some pp -> pp ppf
            | None -> pp_typ ppf elem
          in
          (Array len, pp_elem))
  | _, Some s ->
      (* The element prints as its base without its own [byte-size]. A closed
         enum wider than a byte goes through its refined-element struct. *)
      let pp_elem =
        list_elem_pp elem
          ~fallback:
            (Nlist_elem.pp (Nlist_elem.v elem (snd (field_suffix elem))))
      in
      (Byte_array (Mul (len, s)), pp_elem)
  | _ ->
      (* [array] refuses a variable-size element. *)
      assert false

(* A self-delimiting element with no 3D name goes through its wrapper struct;
   any other prints as its base, without its own [byte-size], under the budget.
   A closed enum goes through its refined-element struct. *)
and repeat_suffix : type a.
    int expr -> a typ -> field_suffix * (Format.formatter -> unit) =
 fun size elem ->
  let pp_elem ppf =
    match index_bound_elt elem with
    | Some (elt_var, _) -> Fmt.string ppf (synth_name_of_elt_var elt_var)
    | None ->
        list_elem_pp elem
          ~fallback:(fun ppf ->
            match repeat_elem_struct elem with
            | Some name -> Fmt.string ppf name
            | None ->
                Nlist_elem.pp (Nlist_elem.v elem (snd (field_suffix elem))) ppf)
          ppf
  in
  (Byte_array size, pp_elem)

let anon_counter = Stdlib.ref 0

(* The documentation projection types an enum field as its 3D enum, which
   EverParse checks. The codegen projection keeps the base and a membership
   refinement, since its FFI reads the field as the base. Set by [to_3d]. *)
let render_enum_as_type = Stdlib.ref false

(* An enum over a bitfield, an open enum and an enum over a big-endian base
   have no 3D enum type: they print as their base. *)
let rec enum_type_name : type a. a typ -> string option = function
  | Enum { base = Bits _; _ } -> None
  | Enum { closed = false; _ } -> None
  | Enum { base; _ } when enum_base_is_be base -> None
  | Enum { name; _ } -> Some name
  | Map { inner; _ } -> enum_type_name inner
  | Where { inner; _ } -> enum_type_name inner
  | Apply { typ; _ } -> enum_type_name typ
  | _ -> None

let pp_field_suffix ppf = function
  | No_suffix -> ()
  | Bitwidth w -> Fmt.pf ppf " : %d" w
  | Byte_array size -> Fmt.pf ppf "[:byte-size %a]" pp_expr size
  | Single_elem { size; at_most = false } ->
      Fmt.pf ppf "[:byte-size-single-element-array %a]" pp_expr size
  | Single_elem { size; at_most = true } ->
      Fmt.pf ppf "[:byte-size-single-element-array-at-most %a]" pp_expr size
  | Zeroterm -> Fmt.pf ppf "[:zeroterm]"
  | Zeroterm_at_most size ->
      Fmt.pf ppf "[:zeroterm-byte-size-at-most %a]" pp_expr size
  | Array len -> Fmt.pf ppf "[%a]" pp_expr len

(* A [?doc] note, wrapped on words and aligned under [open_]: the .3d is read
   as protocol documentation. *)
let pp_wrapped_comment ppf ~open_ ~close text =
  let width = 72 in
  let words =
    String.split_on_char ' '
      (String.map (fun c -> if c = '\n' || c = '\t' then ' ' else c) text)
    |> List.filter (fun w -> w <> "")
  in
  let lines =
    let rec go acc cur = function
      | [] -> List.rev (if cur = "" then acc else cur :: acc)
      | w :: rest ->
          if cur = "" then go acc w rest
          else if String.length cur + 1 + String.length w <= width then
            go acc (cur ^ " " ^ w) rest
          else go (cur :: acc) w rest
    in
    go [] "" words
  in
  match lines with
  | [] -> Fmt.pf ppf "%s %s" open_ close
  | [ one ] -> Fmt.pf ppf "%s %s %s" open_ one close
  | first :: rest ->
      let indent = String.make (String.length open_ + 1) ' ' in
      let last = List.length rest - 1 in
      Fmt.pf ppf "%s %s" open_ first;
      List.iteri
        (fun i line ->
          if i = last then Fmt.pf ppf "@,%s%s %s" indent line close
          else Fmt.pf ppf "@,%s%s" indent line)
        rest

let pp_field_doc ppf d =
  Fmt.pf ppf "@,%t" (fun ppf ->
      pp_wrapped_comment ppf ~open_:"/*" ~close:"*/" d)

let lookup_bound_cond raw_name field_typ =
  match index_bound_of field_typ with
  | Some len
    when lookup_is_exhaustive ~nvariants:len
           ~width:(Option.value ~default:(-1) (bit_width_of field_typ)) ->
      None
  | Some len -> Some (Lt (Ref (I, raw_name), Int len))
  | None -> None

(* The base, suffix and refinement of a type where 3D declares it: a field or
   a casetype case body, which carry the same membership, index bound and
   [where]. *)
let render_typ_at : type a.
    name:string ->
    env:Arith_3d.env ->
    own:bool expr option ->
    a typ ->
    (Format.formatter -> unit) * field_suffix * bool expr option =
 fun ~name ~env ~own field_typ ->
  let where_cond, typ = extract_where_constraint field_typ in
  let bound_cond = lookup_bound_cond name field_typ in
  let doc_enum =
    if !render_enum_as_type then enum_type_name field_typ else None
  in
  let enum_cond =
    match (doc_enum, enum_cases_of field_typ) with
    | None, Some (v0 :: rest) ->
        Some
          (List.fold_left
             (fun acc v -> Or (acc, Eq (Ref (I, name), Int v)))
             (Eq (Ref (I, name), Int v0))
             rest)
    | _ -> None
  in
  let constraint_ =
    combine_constraints
      (combine_constraints (combine_constraints own where_cond) bound_cond)
      enum_cond
  in
  let constraint_ =
    Option.map (Arith_3d.refinement env ~name typ) constraint_
  in
  let suffix, pp_base = field_suffix typ in
  let pp_base =
    match doc_enum with
    | Some n -> fun ppf -> Fmt.string ppf (escape_3d n)
    | None -> pp_base
  in
  (pp_base, suffix, constraint_)

(* The 3D names of a struct's named fields, which an anonymous field's name
   must avoid. Set by [pp_struct] for the struct it prints. *)
let named_fields_3d : string list ref = Stdlib.ref []

(* 3D needs a name for an anonymous field too: the first [_anon_<n>] no named
   field of the struct already takes. *)
let rec fresh_anon_name () =
  let s = Fmt.str "_anon_%d" !anon_counter in
  incr anon_counter;
  if List.mem s !named_fields_3d then fresh_anon_name () else s

let pp_field env ppf (Field f) =
  let raw_name, name =
    match f.field_name with
    | Some name -> (name, escape_3d name)
    | None ->
        let s = fresh_anon_name () in
        (s, s)
  in
  let pp_base, suffix, constraint_ =
    render_typ_at ~name:raw_name ~env ~own:f.constraint_ f.field_typ
  in
  Option.iter (pp_field_doc ppf) f.field_doc;
  Fmt.pf ppf "@,%t %s%a" pp_base name pp_field_suffix suffix;
  Option.iter (Fmt.pf ppf " { %a }" pp_expr) constraint_;
  Option.iter (Fmt.pf ppf " %a" pp_action) f.action;
  Fmt.string ppf ";"

(* The scalar an enum projects to, for a position with no enum declaration to
   name. *)
let rec pp_scalar_of : type a. Format.formatter -> a typ -> unit =
 fun ppf t ->
  match t with
  | Enum { base; _ } -> pp_scalar_of ppf base
  | Map { inner; _ } -> pp_scalar_of ppf inner
  | Where { inner; _ } -> pp_scalar_of ppf inner
  | Apply { typ; _ } -> pp_scalar_of ppf typ
  | t -> pp_typ ppf t

(* A parameter's type follows a field's: its enum where the module declares
   enum types, else the scalar it projects to, with no refinement. *)
let pp_param_typ : type a. Format.formatter -> a typ -> unit =
 fun ppf t ->
  match if !render_enum_as_type then enum_type_name t else None with
  | Some n -> Fmt.string ppf (escape_3d n)
  | None -> pp_scalar_of ppf t

(* A casetype's discriminant may be its enum. A struct's formal is used in
   size and offset arithmetic, where EverParse requires an integer type. *)
let pp_param ~as_enum ppf p =
  let (Pack_typ t) = p.param_typ in
  let name = escape_3d p.param_name in
  let pp ppf t = if as_enum then pp_param_typ ppf t else pp_scalar_of ppf t in
  if p.mutable_ then Fmt.pf ppf "mutable %a *%s" pp t name
  else Fmt.pf ppf "%a %s" pp t name

let pp_params ?(as_enum = false) ppf params =
  if not (List.is_empty params) then
    Fmt.pf ppf "(%a)" Fmt.(list ~sep:comma (pp_param ~as_enum)) params

let conjoin_constraints constraints =
  List.fold_left
    (fun acc c ->
      match (acc, c) with
      | acc, None -> acc
      | None, Some c -> Some c
      | Some a, Some b -> Some (And (a, b)))
    None constraints

(* A reversed group parses a field before the ones it reads, so its
   constraints move onto the last field. They are predicates without effects,
   so the struct accepts the same bytes. *)
let collapse_constraints_into_last group =
  let constraints = List.map (fun (Field f) -> f.constraint_) group in
  let combined = conjoin_constraints constraints in
  let rec walk = function
    | [] -> []
    | [ Field f ] -> [ Field { f with constraint_ = combined } ]
    | Field f :: rest -> Field { f with constraint_ = None } :: walk rest
  in
  walk group

let rec unwrap_bits : type a. a typ -> (bitfield_base * bit_order * int) option
    = function
  | Bits { base; bit_order; width } -> Some (base, bit_order, width)
  | Map { inner; _ } -> unwrap_bits inner
  | Enum { base; _ } -> unwrap_bits base
  | Where { inner; _ } -> unwrap_bits inner
  | _ -> None

let is_same_bit_group base bit_order (Field f) =
  match unwrap_bits f.field_typ with
  | Some (b2, bo2, _) ->
      equal_bitfield_base b2 base && equal_bit_order bo2 bit_order
  | None -> false

let bit_width (Field f) =
  match unwrap_bits f.field_typ with Some (_, _, w) -> w | None -> 0

(* Greedy: collect consecutive Bits with the same (base, bit_order)
   that still fit in one base word. *)
let collect_bit_group base bit_order total f0 rest =
  let rec collect used group = function
    | f :: rest' when is_same_bit_group base bit_order f ->
        let w = bit_width f in
        if used + w <= total then collect (used + w) (f :: group) rest'
        else (used, List.rev group, f :: rest')
    | rest' -> (used, List.rev group, rest')
  in
  collect (bit_width f0) [ f0 ] rest

let pad_reversed_group total used base native reversed =
  let padding = total - used in
  if padding > 0 then
    let pad_typ = Bits { width = padding; base; bit_order = native } in
    Field
      {
        field_name = None;
        field_typ = pad_typ;
        constraint_ = None;
        action = None;
        field_doc = None;
      }
    :: reversed
  else reversed

let rec stmt_refs = function
  | Assign (_, e) | Var (_, e) -> collect_refs e
  | Return e -> collect_refs e
  | If (c, t, e) ->
      collect_refs c
      @ List.concat_map stmt_refs t
      @ Option.fold ~none:[] ~some:(List.concat_map stmt_refs) e
  | Extern_call _ | Field_pos_32 _ | Abort -> []

let action_refs = function Success l | Act l -> List.concat_map stmt_refs l

(* An action stays on its field, where 3D runs it, so in a reversed group it
   sees only the bitfields 3D declares before it: refuse one that reads a
   bitfield of the group the codec declares before it. *)
let rec check_reversed_actions = function
  | [] -> ()
  | Field f :: later ->
      (match f.action with
      | None -> ()
      | Some a ->
          let later_names =
            List.filter_map (fun (Field g) -> g.field_name) later
          in
          List.iter
            (fun n ->
              if List.mem n later_names then
                Fmt.invalid_arg
                  "the action of bitfield %S reads bitfield %S of the same \
                   word, which 3D declares after it: 3D lists a word's \
                   bitfields from its least significant bit, the reverse of \
                   their bit order here, and an action reads only the fields \
                   before its own"
                  (Option.value ~default:"_" f.field_name)
                  n)
            (action_refs a));
      check_reversed_actions later

(* 3d.exe refuses a word with an [on_success] action, which may fail, beside
   any other action on its bitfields. *)
let check_word_actions group =
  match List.filter (fun (Field f) -> Option.is_some f.action) group with
  | [] | [ _ ] -> ()
  | acted ->
      if
        List.exists
          (fun (Field f) ->
            match f.action with Some (Success _) -> true | _ -> false)
          acted
      then
        Fmt.invalid_arg
          "bitfields %s of one word carry actions, one of them on_success, \
           which can fail: 3d.exe supports no other action beside it on a \
           word's bitfields; use on_act"
          (String.concat ", "
             (List.map
                (fun (Field f) ->
                  Fmt.str "%S" (Option.value ~default:"_" f.field_name))
                acted))

let reorder_bit_group base bit_order f0 rest =
  let total = bitfield_base_bits base in
  let native = native_bit_order base in
  let used, group, rest' = collect_bit_group base bit_order total f0 rest in
  check_word_actions group;
  let emitted =
    if equal_bit_order bit_order native then group
    else
      let () = check_reversed_actions (List.rev group) in
      let reversed = collapse_constraints_into_last (List.rev group) in
      pad_reversed_group total used base native reversed
  in
  (emitted, rest')

(* EverParse packs a bit group LSB-first on a little-endian base and MSB-first
   on a big-endian one. A group in the other order is declared reversed, after
   [total - used] bits of padding, which gives the same bytes. *)
let reorder_bit_groups_for_3d fields =
  let rec go acc = function
    | [] -> List.rev acc
    | (Field f as f0) :: rest -> (
        match unwrap_bits f.field_typ with
        | Some (base, bit_order, _) ->
            let emitted, rest' = reorder_bit_group base bit_order f0 rest in
            go (List.rev_append emitted acc) rest'
        | None -> go (f0 :: acc) rest)
  in
  go [] fields

(* A struct's parameters and fields share one 3D scope, where a field [ctx]
   would shadow the [ctx] parameter of the FFI projection. *)
let check_3d_names (s : struct_) =
  let params =
    List.map
      (fun p -> (Fmt.str "parameter %S" p.param_name, escape_3d p.param_name))
      s.params
  in
  let fields =
    List.filter_map
      (fun (Field f) ->
        Option.map (fun n -> (Fmt.str "field %S" n, escape_3d n)) f.field_name)
      s.fields
  in
  List.iter
    (fun (what, id) ->
      if not (Names.is_identifier id) then
        Fmt.invalid_arg
          "Everparse: in %S, %s is not an identifier ([A-Za-z_][A-Za-z0-9_]*) \
           and has no 3D name; rename it"
          s.name what)
    (params @ fields);
  match Names.clash (params @ fields) with
  | None -> ()
  | Some (a, b, id) ->
      Fmt.invalid_arg
        "Everparse: in %S, %s and %s both project to the 3D name %S" s.name a b
        id

(* Conjoin [g] to a field's constraint. The constraint can already state it
   ([length >= 8] on a UDP length sizing [length - 8]), and two spans can need
   the same guard: a conjunct already there is not added again. *)
let add_guard g (Field f as field) =
  let rec states = function
    | And (a, b) -> states a || states b
    | c -> String.equal (Fmt.str "%a" pp_expr c) (Fmt.str "%a" pp_expr g)
  in
  match f.constraint_ with
  | Some c when states c -> field
  | None -> Field { f with constraint_ = Some g }
  | Some c -> Field { f with constraint_ = Some (And (c, g)) }

(* 3D must prove that a size [a - b] does not underflow. A size [f - k], [f]
   an unsigned field of at most 32 bits and [k >= 0], puts [f >= k] on [f]; a
   size [a - sizeof (this)] puts [a >= sizeof (this)] on the field before it. *)
let guard_subtraction_sizes fields =
  let unsigned name =
    List.exists
      (fun (Field f) ->
        f.field_name = Some name && widenable_unsigned f.field_typ)
      fields
  in
  let size_guard : type a. a typ -> (string * bool expr) option = function
    | Byte_array { size }
    | Byte_slice { size }
    | Byte_array_where { size; _ }
    | Uint_var { size; _ }
    | Single_elem { size; _ } -> (
        match size with
        | Sub ((Ref (I, name) as a), (Int n as b)) when n >= 0 && unsigned name
          ->
            Some (name, Ge (a, b))
        | _ -> None)
    | _ -> None
  in
  let guard_of : type a. a typ -> bool expr option = function
    | Byte_array { size = Sub (a, Sizeof_this) } -> Some (Ge (a, Sizeof_this))
    | _ -> None
  in
  let named =
    List.filter_map (fun (Field f) -> size_guard f.field_typ) fields
  in
  let rec go = function
    | f :: (Field nf :: _ as rest) ->
        let f =
          match guard_of nf.field_typ with Some g -> add_guard g f | None -> f
        in
        f :: go rest
    | fs -> fs
  in
  let on_size_field (Field f as field) =
    List.fold_left
      (fun field (name, g) ->
        if f.field_name = Some name then add_guard g field else field)
      field named
  in
  go (List.map on_size_field fields)

(* A struct's fields as 3D checks them, each with the environment its
   expressions are typed in, and its [where] once the fields it names have
   taken it: what [pp_struct] prints and what [Codec.make] refuses. *)
let field_envs ?(params = []) where fields =
  let fields = reorder_bit_groups_for_3d fields in
  let where, fields = lower_where_to_field_constraint where fields in
  let fields = guard_subtraction_sizes fields in
  let formals = List.map (fun (p : param) -> p.param_name) params in
  let outer, envs = Arith_3d.envs ~formals ?where fields in
  (outer, where, List.combine envs fields)

let projected_fields ?params where fields =
  let outer, where, fields = field_envs ?params where fields in
  ( Option.map (Arith_3d.condition outer) where,
    List.map (fun (env, f) -> (env, Arith_3d.field env f)) fields )

let bound_regions ?params where fields =
  let _, _, envs = field_envs ?params where fields in
  let env_of name =
    List.find_map
      (fun (env, Field f) ->
        if f.field_name = Some name then Some env else None)
      envs
  in
  List.map
    (fun (Field f as field) ->
      match Option.bind f.field_name env_of with
      | Some env -> Arith_3d.bounded env field
      | None -> field)
    fields

let pp_struct ppf (s : struct_) =
  check_3d_names s;
  anon_counter := 0;
  named_fields_3d :=
    List.filter_map
      (fun (Field f) -> Option.map escape_3d f.field_name)
      s.fields;
  let name = escape_3d s.name in
  let tag = struct_tag_name s.name in
  let where, fields = projected_fields ~params:s.params s.where s.fields in
  Fmt.pf ppf "typedef struct %s%a" tag (pp_params ?as_enum:None) s.params;
  Option.iter (Fmt.pf ppf "@,where (%a)" pp_expr) where;
  Fmt.pf ppf "@,{@[<v 2>";
  List.iter (fun (env, field) -> pp_field env ppf field) fields;
  Fmt.pf ppf "@]@,} %s" name

let check_fields where fields =
  if
    List.exists
      (fun (Field f) ->
        Option.is_some f.action && Option.is_some (unwrap_bits f.field_typ))
      fields
  then ignore (reorder_bit_groups_for_3d fields : field list);
  let _, fields = projected_fields where fields in
  List.iter
    (fun (env, Field f) ->
      let name = Option.value ~default:"_" f.field_name in
      ignore (render_typ_at ~name ~env ~own:f.constraint_ f.field_typ))
    fields

(* The integer type an enum declaration names. A [where] on the enum's base is
   a constraint on the field, which the field carries; 3D has no refined base
   for an [enum], and [UINT8 { e } enum E] is a syntax error. *)
let rec pp_enum_base : type a. Format.formatter -> a typ -> unit =
 fun ppf -> function
  | Where { inner; _ } -> pp_enum_base ppf inner
  | t -> pp_typ ppf t

(* A constant is the bit pattern of its value, as 3D reads a signed base. *)
let pp_enum_cases ppf ~enum ~base cases =
  List.iteri
    (fun i (cname, value) ->
      if not (Int.equal i 0) then Fmt.string ppf ",";
      Fmt.pf ppf "@,%s = %Lu" (enum_constant enum cname)
        (Lower_3d.bit_pattern base (Int64.of_int value)))
    cases

(* The enum a casetype's tag names, seen through the transparent wrappers,
   since it can sit behind a [lookup]'s map or a [where]. *)
let rec named_cases : type k. k typ -> (string * (string * int) list) option =
  function
  | Enum { name; cases; _ } -> Some (name, cases)
  | Map { inner; _ } -> named_cases inner
  | Where { inner; _ } -> named_cases inner
  | Apply { typ; _ } -> named_cases typ
  | _ -> None

(* EverParse labels the cases of a switch on an enum with its constants. A tag
   that prints as its base ([enum_type_name] is [None]) takes integers. *)
let enum_label : type k. k typ -> int -> string option =
 fun tag k ->
  if (not !render_enum_as_type) || Option.is_none (enum_type_name tag) then None
  else
    match named_cases tag with
    | Some (enum, ecases) ->
        List.find_map
          (fun (n, v) ->
            let v = Lower_3d.bit_pattern tag (Int64.of_int v) in
            if Int64.equal v (Int64.of_int k) then Some (enum_constant enum n)
            else None)
          ecases
    | None -> None

let pp_casetype_cases : type k.
    Format.formatter -> k typ -> decl_case list -> unit =
 fun ppf tag cases ->
  List.iteri
    (fun i (tag_opt, Pack_typ typ) ->
      let field_name = Fmt.str "v%d" i in
      let pp_base, suffix, constraint_ =
        render_typ_at ~name:field_name ~env:Arith_3d.empty ~own:None typ
      in
      let pp_body ppf () =
        Fmt.pf ppf "%t %s%a" pp_base field_name pp_field_suffix suffix;
        Option.iter (Fmt.pf ppf " { %a }" pp_expr) constraint_
      in
      match tag_opt with
      | None -> Fmt.pf ppf "@,default: %a;" pp_body ()
      | Some e -> (
          let label =
            match e with Pack_expr (Int k) -> enum_label tag k | _ -> None
          in
          match label with
          | Some name -> Fmt.pf ppf "@,case %s: %a;" name pp_body ()
          | None -> Fmt.pf ppf "@,case %a: %a;" pp_packed_expr e pp_body ()))
    cases

let pp_decl ppf = function
  | Typedef { entrypoint; export; output; extern_; doc; struct_ = st } ->
      Option.iter
        (fun d ->
          pp_wrapped_comment ppf ~open_:"/*++" ~close:"--*/" d;
          Fmt.pf ppf "@,")
        doc;
      if extern_ then
        (* The tag occupies C's distinct tag namespace; a readable [Wire]
           prefix keeps it separate from the public typedef name. *)
        let n = escape_3d st.name in
        Fmt.pf ppf "extern typedef struct %s %s@,@," (struct_tag_name st.name) n
      else begin
        if output then Fmt.pf ppf "output@,";
        if export then Fmt.pf ppf "export@,";
        if entrypoint then Fmt.pf ppf "entrypoint@,";
        Fmt.pf ppf "%a;@,@," pp_struct st
      end
  | Define { name; value } ->
      if value < 0 then Fmt.pf ppf "#define %s (%d)@," name value
      else Fmt.pf ppf "#define %s 0x%x@," name value
  | Extern_fn { name; params; ret = Pack_typ ret } ->
      Fmt.pf ppf "@[<h>extern %a %s(%a)@]@,@," pp_typ ret name
        Fmt.(list ~sep:comma (pp_param ~as_enum:false))
        params
  | Extern_probe { init; name } ->
      (* 3D's [EXTERN PROBE q? IDENT] rule has no terminator. *)
      if init then Fmt.pf ppf "extern probe (INIT) %s@,@," name
      else Fmt.pf ppf "extern probe %s@,@," name
  | Enum_decl { name; cases; base = Pack_typ base } ->
      Fmt.pf ppf "%a enum %s {@[<v 2>" pp_enum_base base (escape_3d name);
      pp_enum_cases ppf ~enum:name ~base cases;
      Fmt.pf ppf "@]@,}@,@,"
  | Casetype_decl { name; params; tag = Pack_typ tag; cases } ->
      let disc_name =
        match params with p :: _ -> p.param_name | [] -> "tag"
      in
      let internal_name, public_name =
        if String.length name > 0 && name.[0] = '_' then
          (name, String.sub name 1 (String.length name - 1))
        else ("_" ^ name, name)
      in
      Fmt.pf ppf "casetype %s%a {@[<v 2>@,switch (%s) {" internal_name
        (pp_params ~as_enum:true) params disc_name;
      pp_casetype_cases ppf tag cases;
      Fmt.pf ppf "@,}@]@,} %s;@,@," public_name

let pp_module ppf m =
  Option.iter
    (fun d ->
      pp_wrapped_comment ppf ~open_:"/*++" ~close:"--*/" d;
      Fmt.pf ppf "@,@,")
    m.doc;
  List.iter (pp_decl ppf) m.decls

(* 3D resolves a name to its first declaration, so two different
   declarations under one name are refused. They are compared by their text,
   since a [decl] holds closures. *)
let check_unique_decl_names decls =
  let seen = Hashtbl.create 16 in
  List.iter
    (fun d ->
      match decl_name d with
      | None -> ()
      | Some n -> (
          let text = Fmt.str "%a" pp_decl d in
          match Hashtbl.find_opt seen n with
          | None -> Hashtbl.add seen n text
          | Some first ->
              if not (String.equal first text) then
                Fmt.invalid_arg
                  "Wire: the schema declares %S twice with different \
                   definitions; every reference to it would resolve to the \
                   first, so rename one of them"
                  n))
    decls

(* 3D declares a module's types and enum constants in one namespace, where a
   struct [E_A] clashes with case [A] of the enum [E]. *)
let module_idents decls =
  List.concat_map
    (function
      | Typedef { struct_ = st; _ } ->
          let src = Fmt.str "struct %S" st.name in
          [ (src, escape_3d st.name); (src, struct_tag_name st.name) ]
      | Define { name; _ } -> [ (Fmt.str "constant %S" name, name) ]
      | Extern_fn { name; _ } -> [ (Fmt.str "extern %S" name, name) ]
      | Extern_probe { name; _ } -> [ (Fmt.str "probe %S" name, name) ]
      | Enum_decl { name; cases; _ } ->
          (Fmt.str "enum %S" name, escape_3d name)
          :: List.map
               (fun (c, _) ->
                 (Fmt.str "case %S of enum %S" c name, enum_constant name c))
               cases
      | Casetype_decl { name; _ } ->
          let src = Fmt.str "casetype %S" name in
          if String.length name > 0 && name.[0] = '_' then
            [ (src, name); (src, String.sub name 1 (String.length name - 1)) ]
          else [ (src, "_" ^ name); (src, name) ])
    decls

let check_module_names decls =
  match Names.clash (module_idents decls) with
  | None -> ()
  | Some (a, b, id) ->
      Fmt.invalid_arg "Everparse: %s and %s both declare the 3D name %S" a b id

let to_3d ?(enum_as_type = false) m =
  render_enum_as_type := enum_as_type;
  Fun.protect
    ~finally:(fun () -> render_enum_as_type := false)
    (fun () ->
      check_unique_decl_names m.decls;
      check_module_names m.decls;
      Fmt.str "@[<v>%a@]" pp_module m)

let to_3d_file ?(enum_as_type = false) path m =
  let oc = open_out path in
  Fun.protect
    ~finally:(fun () -> close_out oc)
    (fun () -> output_string oc (to_3d ~enum_as_type m ^ "\n"))
