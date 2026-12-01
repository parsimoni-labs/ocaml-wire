open Types
module Slice = Bytesrw.Bytes.Slice
open Codec_leaf
open Codec_repr
open Codec_elem
open Codec_seal
open Codec_fault
open Codec_access

(* The codec is built in phases, one module each, in dependency order:
   [Codec_leaf] (one field type at a fixed offset), [Codec_repr] (scratch,
   field access, builder and sealed types), [Codec_elem] (bitfield words and
   repeat elements), [Codec_compile] (per-field plans) and [Codec_seal] (frame,
   checks, decode and encode). [Codec_struct] holds the struct validator. This
   module holds the operations of the interface. *)

type ('a, 'r) field = ('a, 'r) Codec_repr.field
type 'r t = 'r Codec_repr.t

type 'r components = 'r Codec_repr.components = {
  find : 'a. ('a, 'r) field -> (bytes -> int -> ('a, Error.t) result) option;
}

let ( $ ) = ( $ )
let field_name (f : _ field) = f.name
let field_id (f : _ field) = f.id
let field_typ (f : _ field) = f.typ
let field_proj (f : _ field) = f.get
let zeroterm_nul_pos = zeroterm_nul_pos
let blit_string_exact = blit_string_exact
let blit_slice_exact = blit_slice_exact
let pp = pp

type validator = Codec_struct.t

let validator_of_struct = Codec_struct.v

let validate_struct v buf off =
  match Codec_struct.validate v buf off with
  | () -> Ok ()
  | exception exn when Types.is_parse_error exn ->
      let e = Types.parse_error_of exn in
      Error e

let struct_size_of = Codec_struct.size_of
let struct_min_size = Codec_struct.min_size
let wire_size_info_of_validator = Codec_struct.wire_size_info

(* Heterogeneous field list. [] seals the view; (::) adds a field.
   Tracks the constructor type: ('a -> 'b -> 'r, 'r) matches a
   constructor (fun a b -> ...). *)
type ('f, 'r) fields =
  | [] : ('r, 'r) fields
  | ( :: ) : ('a, 'r) field * ('f, 'r) fields -> ('a -> 'f, 'r) fields

(* The field refs of an action that [compile_stmt] resolves. *)
let rec iter_stmt_field_refs f = function
  | Types.Assign (_, e) | Types.Var (_, e) -> iter_refs ~param:ignore ~field:f e
  | Types.Return e -> iter_refs ~param:ignore ~field:f e
  | Types.If (c, then_, else_) ->
      iter_refs ~param:ignore ~field:f c;
      List.iter (iter_stmt_field_refs f) then_;
      Option.iter (List.iter (iter_stmt_field_refs f)) else_
  | Types.Field_assign _ | Types.Extern_call _ | Types.Field_pos_32 _
  | Types.Abort ->
      ()

(* The names a field adds to the scope of later fields and of the [where]
   clause, as [apply_compiled] adds them: an embedded sub-codec brings its own
   fields along. *)
let rec nested_names : type a. a typ -> string list = function
  | Codec { codec_field_readers; _ } -> List.map fst codec_field_readers
  | Map { inner; _ } -> nested_names inner
  | Enum { base; _ } -> nested_names base
  | Where { inner; _ } -> nested_names inner
  | _ -> []

(* A scope, newest first: each name with the field of this codec that brings
   it, [None] for the codec's own field and [Some f] for a field of the
   sub-codec in [f]. A codec's own field shadows a sub-codec's field of the
   same name, and the first sub-codec to bring a name keeps it, as in
   [Codec_elem.extend_scope]. *)
let extend_names name typ scope =
  let taken n = String.equal n name || List.mem_assoc n scope in
  let nested =
    List.filter_map
      (fun n -> if taken n then None else Some (n, Some name))
      (nested_names typ)
  in
  nested @ ((name, None) :: List.remove_assoc name scope)

(* 3D does not see a sub-codec's fields from the struct that embeds it, so an
   expression of the codec naming one has no projection. *)
let check_own codec scope ~user name =
  match List.assoc_opt name scope with
  | Some (Some sub) ->
      Fmt.invalid_arg
        "Codec.v %S: %s refers to %S, a field of the sub-codec in field %S; 3D \
         does not see a sub-codec's fields from the struct that embeds it"
        codec user name sub
  | Some None | None -> ()

(* A constraint or an action may only name the fields before it and its
   own, and none may name a field of an embedded sub-codec. Checking that
   here, with the scope and the error the compile uses, makes a bad name fail
   where the codec is built. *)
let check_field_refs : type f r. string -> (f, r) fields -> unit =
 fun codec flds ->
  let rec go : type g. (string * string option) list -> (g, r) fields -> unit =
   fun scope -> function
     | [] -> ()
     | fld :: rest ->
         let user = Fmt.str "field %S" fld.name in
         let stmts : Types.action_stmt list =
           match fld.action with
           | None -> []
           | Some (Types.Success stmts | Types.Act stmts) -> stmts
         in
         iter_typ_field_refs (check_own codec scope ~user) fld.typ;
         let conds = Option.to_list fld.constraint_ @ typ_where_conds fld.typ in
         if not (List.is_empty conds && List.is_empty stmts) then (
           let vars = List.fold_left action_vars [] stmts in
           let scope = extend_names fld.name Unit scope in
           let check name =
             if not (List.mem name vars) then
               if List.mem_assoc name scope then
                 check_own codec scope ~user name
               else unbound_check_ref name
           in
           List.iter (iter_refs ~param:ignore ~field:check) conds;
           List.iter (iter_stmt_field_refs check) stmts);
         go (extend_names fld.name fld.typ scope) rest
  in
  go [] flds

let v : type f r. string -> ?doc:string -> f -> (f, r) fields -> r t =
 fun name ?doc constructor flds ->
  let rec struct_fields : type g. (g, r) fields -> Types.field list = function
    | [] -> []
    | f :: rest -> struct_field f :: struct_fields rest
  in
  (* Check the description now, so a malformed codec fails where it is built.
     The compile waits for the first operation that needs it. *)
  check_field_refs name flds;
  let struct_fields = struct_fields flds in
  Shape.reject_invalid_codec_shape name struct_fields;
  Shape.reject_unread_sizes name struct_fields;
  let param_handles = collect_param_handles name struct_fields None in
  let compile name =
    let rec add : type g. (g, r) record -> (g, r) fields -> r compiled =
     fun r flds ->
      match flds with
      | [] -> seal ~struct_fields ~param_handles r
      | f :: rest -> add (add_field r f) rest
    in
    add (record_start ?doc name constructor) flds
  in
  {
    id = Atomic.fetch_and_add id_counter 1;
    name;
    struct_fields;
    n_params = List.length param_handles;
    param_handles;
    param_use = param_use struct_fields;
    where = None;
    doc;
    compiled = Atomic.make None;
    compile;
    components = None;
  }

(* A codec whose bytes another module reads: its one field stands for the
   whole record, the check and the read are the functions given, and the
   record has no field a binary path places. Nothing is shared with a pass of
   [Codec_seal]: no slots, no fast paths, no walk. *)
let opaque_compiled ~name ~min_size ~check ~read ~extent ~write ~size_of_value =
  let validate_ctx _ input_end buf off = check input_end buf off in
  let checked _ input_end buf off =
    check input_end buf off;
    read input_end buf off
  in
  let plain_validate buf off =
    if off < 0 then Errors.negative_offset off
    else check (Input_end.of_bytes buf) buf off
  in
  let plain_decode buf off =
    if off < 0 then Errors.negative_offset off
    else checked no_runtime (Input_end.of_bytes buf) buf off
  in
  let write v buf off =
    if off < 0 then
      Fmt.invalid_arg "Codec.encode %s: negative offset %d" name off;
    write v buf off
  in
  {
    size_of_value = (fun _ v -> size_of_value v);
    field_access = [];
    field_readers = [];
    fixed_prefix = Stdlib.ref 0 (* no field, so no expression reads it *);
    field_actions = [];
    decode = checked;
    read = (fun _ input_end buf off -> read input_end buf off);
    plain_decode = Some plain_decode;
    walk = None;
    places = [];
    encode = (fun v _ buf off -> write v buf off);
    wire_size =
      Variable
        {
          min_size;
          compute = (fun _ input_end buf off -> extent input_end buf off);
        };
    validate = (fun ?env_slots:_ buf off -> plain_validate buf off);
    plain_validate;
    plain_encode = Some (fun v buf off -> ignore (write v buf off : int));
    fixed_frame = -1;
    plain_pass = No_checks;
    faults = validate_ctx;
    validate_ctx;
    validate_sized =
      (fun rt input_end buf off _ -> validate_ctx rt input_end buf off);
    check_end = (fun _ _ _ -> -2);
    validate_arr =
      (fun _ rt input_end buf off -> validate_ctx rt input_end buf off);
    clear_scratch = ignore;
    populate = (fun _ _ _ _ _ -> ());
    n_array_slots = 0;
    has_checks = true;
    decode_scratch = (fun () -> { ints = [||]; int64s = [||] });
    param_base = 0;
    paths = [];
  }

let opaque ~name field ~min_size ~check ~read ~extent ~write ~size_of_value
    ~components =
  let compile _ =
    opaque_compiled ~name ~min_size ~check ~read ~extent ~write ~size_of_value
  in
  {
    id = Atomic.fetch_and_add id_counter 1;
    name;
    struct_fields = [ field ];
    n_params = 0;
    param_handles = [];
    param_use = Stable;
    where = None;
    doc = None;
    compiled = Atomic.make None;
    compile;
    components = Some components;
  }

(* Two domains may both compile a codec neither has used; the first to publish
   wins and the other's result is dropped. Compiling is pure, so the two are
   interchangeable. *)
let rec compile (t : 'r t) : 'r compiled =
  let c = t.compile t.name in
  if Atomic.compare_and_set t.compiled None (Some c) then c
  else match Atomic.get t.compiled with Some c -> c | None -> compile t

let[@inline] compiled (t : 'r t) : 'r compiled =
  match Atomic.get t.compiled with Some c -> c | None -> compile t

let size (t : _ t) =
  match (compiled t).wire_size with Fixed n -> Some n | Variable _ -> None

let min_size (t : _ t) =
  match (compiled t).wire_size with
  | Fixed n -> n
  | Variable { min_size; _ } -> min_size

let encoded_size_ctx (t : _ t) = (compiled t).size_of_value

let raw_decode (t : _ t) buf off =
  (compiled t).decode no_runtime (Input_end.of_bytes buf) buf off

(* Reject [encode] on a parametric codec without an env, and reject envs
   that left an input param unbound. Either case would silently resolve
   parametric sizes to 0 (the cell init value), producing zero-byte
   regions for byte_array / byte_slice / uint_var fields and writing the
   rest of the record at the wrong offsets. *)
let unbound_params (t : 'r t) (env : Param.env) : string list =
  List.mapi
    (fun i (Param.Pack p) ->
      if (not p.Types.mutable_) && not env.bound.(i) then Some p.name else None)
    t.param_handles
  |> List.filter_map Fun.id

(* Input params (read from the env) drive field sizes/offsets, so encoding or
   decoding without their values would resolve those to 0. Output params are
   written by decode-side actions and never read on encode, and on decode an
   absent env just means the caller does not want them back, so a codec whose
   only params are outputs needs no env. *)
let has_input_params (t : 'r t) =
  List.exists (fun (Param.Pack p) -> not p.Types.mutable_) t.param_handles

let check_env_owner ~op t (env : Param.env) =
  if env.codec_id <> t.id then
    Fmt.invalid_arg "%s: env was not created by Codec.env for %S" op t.name

let require_env ~op t = function
  | None when t.n_params = 0 || not (has_input_params t) -> ()
  | None ->
      Fmt.invalid_arg
        "%s: codec %s has input params; pass ?env (e.g. [Codec.env c |> \
         Param.bind p N])."
        op t.name
  | Some env -> (
      check_env_owner ~op t env;
      match unbound_params t env with
      | [] -> ()
      | missing ->
          Fmt.invalid_arg
            "%s: codec %s has unbound input params [%s]; bind every one before \
             use."
            op t.name
            (String.concat ", " missing))

(* The record's extent as the buffer describes it. A parametric span resolves
   through [env]: without one every [Param.expr] reads 0, so a param-sized field
   measures as empty and the answer comes back quietly short. That is not a
   smaller record, it is a different verdict about the same bytes, so a codec
   with input params refuses here exactly as it does on [decode] rather than
   answering. Bytes that hold no size are input, answered with their error; a
   negative offset is misuse. *)
let size_at ?env:e (t : _ t) buf off =
  require_env ~op:"Codec.size_at" t e;
  if off < 0 then Errors.negative_offset off
  else
    match (compiled t).wire_size with
    | Fixed n -> Ok n
    | Variable { compute; _ } -> (
        match compute (runtime ?env:e ()) (Input_end.of_bytes buf) buf off with
        | stop -> Ok (stop - off)
        | exception exn when Types.is_parse_error exn ->
            Error (Types.parse_error_of exn))

(* A parametric field size resolves through [env], as it does for {!encode}.
   Without one the size stays symbolic and a field measured by it refuses
   rather than reporting 0, which a caller would allocate from. *)
let encoded_size ?env:e (t : _ t) v =
  (* An env that is given must be this codec's and fully bound, as for encode.
     One that is absent is not an error: a caller legitimately asks for the size
     before it has a budget to bind, and every extent the value itself settles
     still answers. *)
  (match e with None -> () | Some _ -> require_env ~op:"Codec.size" t e);
  (compiled t).size_of_value (runtime ?env:e ()) v

let raw_encode ?env:e t v buf off =
  require_env ~op:"Codec.encode" t e;
  (compiled t).encode v (runtime ?env:e ()) buf off

let embed_encode_ctx (t : 'r t) v runtime buf off =
  (compiled t).encode v runtime buf off

let embed_encode (t : 'r t) v buf off = embed_encode_ctx t v no_runtime buf off

(* A sub-codec read inside the read phase of an enclosing decode builds its
   record and nothing else: the enclosing check pass has run this codec's
   checks where it sits, so checking again would check a record once per level
   it is nested under. Read anywhere else, it checks first and reads with the
   context marked, so the records under it are checked by this pass alone. *)
let embed_decode_ctx (t : 'r t) runtime input_end buf off =
  let c = compiled t in
  if Types.is_checked runtime then c.read runtime input_end buf off
  else
    match t.param_use with
    | Stable ->
        c.validate_ctx runtime input_end buf off;
        c.read (Types.checked_eval_ctx runtime) input_end buf off
    | Settled | Unsettled ->
        (* The check pass below writes its output parameters to [runtime],
           and it read them from there: read first, with the same values. *)
        let v = c.decode runtime input_end buf off in
        c.validate_ctx runtime input_end buf off;
        v

let embed_decode (t : 'r t) buf off =
  embed_decode_ctx t no_runtime (Input_end.of_bytes buf) buf off

(* [embed_decode_ctx] with the record construction dropped: the same bounds
   check and the same field pass, and nothing built. *)
let embed_validate_ctx (t : 'r t) runtime input_end buf off =
  (compiled t).validate_ctx runtime input_end buf off

let embed_validate_sized_ctx (t : 'r t) runtime input_end buf off end_off =
  (compiled t).validate_sized runtime input_end buf off end_off

let embed_check_end (t : 'r t) input_end buf off =
  (compiled t).check_end input_end buf off

let embed_walk (t : 'r t) = (compiled t).walk

type _ Types.codec_ref += Codec_ref : 'r t -> 'r Types.codec_ref

let embed_ref t = Codec_ref t

let wire_size_info_ctx (t : _ t) =
  match (compiled t).wire_size with
  | Fixed n -> `Fixed n
  | Variable { min_size; compute } ->
      (* A record measured inside another is framed first, as its check frames
         it: one that does not fit before [input_end] fails on its frame, not
         on the first length field the measure reads past it. *)
      `Variable
        (fun runtime input_end buf off ->
          check_min_bounds min_size input_end off;
          compute runtime input_end buf off - off)

let wire_size_info (t : _ t) =
  match (compiled t).wire_size with
  | Fixed n -> `Fixed n
  | Variable { compute; _ } ->
      `Variable
        (fun buf off ->
          compute no_runtime (Input_end.of_bytes buf) buf off - off)

let env (t : _ t) : Param.env =
  {
    Types.codec_id = t.id;
    names =
      Array.of_list
        (List.map (fun (Param.Pack p) -> p.Types.name) t.param_handles);
    slots = Array.make t.n_params 0;
    bound = Array.make t.n_params false;
    wide = params_wide t.param_handles;
    wides = Array.make t.n_params 0L;
  }

(* The params of a check pass, held in its slots as [validate] holds them:
   handle [i] at [param_base + i], so a sub-codec's check pass sets an output
   param in the slots that are written back, not in the env behind them. *)
let slots_runtime (t : _ t) (c : _ compiled) arr =
  if t.n_params = 0 then no_runtime
  else
    let find name =
      List.find_index
        (fun (Param.Pack p) -> String.equal p.Types.name name)
        t.param_handles
    in
    Types.eval_ctx
      ~set_param:(fun name value ->
        match find name with
        | Some i -> arr.ints.(c.param_base + i) <- value
        | None -> ())
      ~param64:(fun name ->
        match find name with
        | Some i -> arr.int64s.(c.param_base + i)
        | None -> 0L)
      ~set_param64:(fun name value ->
        match find name with
        | Some i -> arr.int64s.(c.param_base + i) <- value
        | None -> ())
      (fun name ->
        match find name with Some i -> arr.ints.(c.param_base + i) | None -> 0)

(* The params a check pass left in its slots, for the read of a [Settled]
   codec: each field that reads one was checked with these values. *)
let settled_runtime (t : _ t) (c : _ compiled) arr =
  let slots = Array.sub arr.ints c.param_base t.n_params in
  Types.eval_ctx (fun name ->
      match
        List.find_index
          (fun (Param.Pack p) -> String.equal p.Types.name name)
          t.param_handles
      with
      | Some i -> slots.(i)
      | None -> 0)

(* The decode of a codec with params, or of one with no plain decode: it checks
   the bounds and then runs the check pass with the params the env binds, as
   [validate] does, so it reports the same first failure; only then does it
   read, so a [map] decoder sees only a record that passed. Last, it writes the
   output params back. *)
let decode_params consume e t (c : _ compiled) buf off =
  let runtime = runtime ?env:e () in
  let input_end = Input_end.of_bytes buf in
  (* A codec with nothing to check and no parameters has only its bounds to
     check, and the read checks them. *)
  let arr =
    if (not c.has_checks) && t.n_params = 0 then None
    else begin
      let min_size =
        match c.wire_size with
        | Fixed n -> n
        | Variable { min_size; _ } -> min_size
      in
      check_frame ~faults:c.faults min_size runtime input_end buf off;
      let arr = c.decode_scratch () in
      c.clear_scratch arr;
      (match e with
      | Some (e : Param.env) when t.n_params > 0 ->
          Array.blit e.slots 0 arr.ints c.param_base t.n_params;
          Array.blit e.wides 0 arr.int64s c.param_base t.n_params
      | _ -> ());
      c.validate_arr arr (slots_runtime t c arr) input_end buf off;
      check_extent c.wire_size min_size runtime input_end buf off;
      Some arr
    end
  in
  let read_runtime =
    match (arr, t.param_use) with
    | Some _, Stable -> Types.checked_eval_ctx runtime
    | Some arr, Settled -> Types.checked_eval_ctx (settled_runtime t c arr)
    | Some _, Unsettled | None, _ -> runtime
  in
  let v =
    if Types.is_checked read_runtime then c.read read_runtime input_end buf off
    else c.decode read_runtime input_end buf off
  in
  let consumed =
    match c.wire_size with
    | Fixed n -> off + n
    | Variable { compute; _ } -> compute read_runtime input_end buf off
  in
  Types.check_consumption consume ~consumed
    ~available:(Input_end.to_int input_end);
  (match (e, arr) with
  | Some (e : Param.env), Some arr ->
      (* Array slot of [param_handles.(i)] is [param_base + i]; its env slot is
         [i]. Write decoded output params back into the environment. *)
      Array.blit arr.ints c.param_base e.slots 0 t.n_params;
      Array.blit arr.int64s c.param_base e.wides 0 t.n_params
  | _ -> ());
  v

let decode_slow consume e t (c : _ compiled) buf off =
  (* Require an env that binds every input param, as encode does: an unbound
     input param resolves a parametric size to 0, silently truncating the field
     and misaligning the rest of the record. This is a usage error, not malformed
     input, so it raises [Invalid_argument] rather than returning a parse error. *)
  require_env ~op:"Codec.decode" t e;
  match c.plain_decode with
  | Some decode ->
      (* No params: the plain decode checks before it reads, as [validate]
         does, and leaves only the consumption to check. *)
      let v = decode buf off in
      let consumed =
        match c.wire_size with
        | Fixed n -> off + n
        | Variable { compute; _ } ->
            compute no_runtime (Input_end.of_bytes buf) buf off
      in
      Types.check_consumption consume ~consumed ~available:(Bytes.length buf);
      v
  | None -> decode_params consume e t c buf off

(* The first decode of a codec compiles it. Kept out of [decode_exn] so nothing
   there is live across a call, and its arguments stay in registers. *)
let decode_first consume e t buf off =
  let c = compiled t in
  match (e, consume, c.plain_decode) with
  | None, `Prefix, Some decode -> decode buf off
  | _ -> decode_slow consume e t c buf off

let decode_general consume e t buf off =
  match Atomic.get t.compiled with
  | None -> decode_first consume e t buf off
  | Some c -> (
      match (e, consume, c.plain_decode) with
      | None, `Prefix, Some decode -> decode buf off
      | _ -> decode_slow consume e t c buf off)

(* The common call, no [consume] and no [env] on a compiled codec without
   params, is one test before its decoder runs. *)
let decode_exn ?consume ?env:e t buf off =
  match (consume, e, Atomic.get t.compiled) with
  | None, None, Some { plain_decode = Some decode; _ } -> decode buf off
  | _ -> decode_general (Option.value consume ~default:`Prefix) e t buf off

let decode ?consume ?env t buf off =
  match decode_exn ?consume ?env t buf off with
  | v -> Ok v
  | exception exn when Types.is_parse_error exn ->
      Error (Types.parse_error_of exn)

let encode_slow e t v buf off =
  if off < 0 then
    Fmt.invalid_arg "Codec.encode %s: negative offset %d" t.name off;
  require_env ~op:"Codec.encode" t e;
  let c = compiled t in
  let rt = runtime ?env:e () in
  let expected =
    match c.wire_size with Fixed n -> n | Variable _ -> c.size_of_value rt v
  in
  let actual = c.encode v rt buf off - off in
  (* Underrun = silent data corruption: the trailing bytes the caller
     allocated stay uninitialised and the decoder reads them as part
     of the value. Overrun is loud already. *)
  if actual < expected then
    Fmt.invalid_arg
      "Codec.encode %s: Codec.size reported %d bytes but the encoded form \
       spans %d -- writer wrote fewer bytes than promised"
      t.name expected actual

let encode ?env:e t v buf off =
  match e with
  | None when t.n_params = 0 -> (
      match Atomic.get t.compiled with
      | Some { plain_encode = Some f; _ } -> f v buf off
      | _ -> encode_slow e t v buf off)
  | _ -> encode_slow e t v buf off

let collect_params name (fields : Types.field list) where =
  collect_param_handles name fields where
  |> List.map (fun (Param.Pack p) ->
      { param_name = p.name; param_typ = p.packed_typ; mutable_ = p.mutable_ })

let to_struct t =
  let formals = collect_params t.name t.struct_fields t.where in
  let fields = bound_regions ~params:formals t.where t.struct_fields in
  match (formals, t.where) with
  | [], None -> struct' t.name fields
  | _ -> param_struct t.name formals ?where:t.where fields

let validate_first (t : _ t) buf off = (compiled t).plain_validate buf off

(* [valid] inlines this, so the error stays a call. *)
let validate_fixed ~faults min_size pass buf off =
  let input_end = Input_end.of_bytes buf in
  if off < 0 || off > Input_end.to_int input_end - min_size then
    short ~faults min_size buf off
  else
    match pass with
    | No_checks -> ()
    | Word { q; l; r; m; lo; hi; _ }
      when Codec_intervals.within buf off q l r m lo hi ->
        ()
    | Intervals { words = Some f; _ } when f buf off -> ()
    | _ -> run_plain_pass pass input_end buf off

let validate_exn ?env:e (t : _ t) buf off =
  match e with
  | None when t.n_params = 0 -> (
      match Atomic.get t.compiled with
      | Some c ->
          if c.fixed_frame >= 0 then
            validate_fixed ~faults:c.faults c.fixed_frame c.plain_pass buf off
          else c.plain_validate buf off
      | None -> validate_first t buf off)
  | _ ->
      require_env ~op:"Codec.validate" t e;
      let env_slots = Option.map (fun (env : Param.env) -> env.slots) e in
      (compiled t).validate ?env_slots buf off

let validate ?env t buf off =
  match validate_exn ?env t buf off with
  | () -> Ok ()
  | exception exn when Types.is_parse_error exn ->
      let e = Types.parse_error_of exn in
      Error e

let encode_fresh ~op ?env t v =
  let buf = Bytes.create (encoded_size ?env t v) in
  encode ?env t v buf 0;
  (try validate_exn ?env t buf 0
   with exn when Types.is_parse_error exn ->
     let e = Types.parse_error_of exn in
     Fmt.invalid_arg
       "Codec.%s %s: the encoded record is rejected by validation (%a)" op
       t.name Error.pp e);
  buf

let to_bytes ?env t v = encode_fresh ~op:"to_bytes" ?env t v

let to_string ?env t v =
  Bytes.unsafe_to_string (encode_fresh ~op:"to_string" ?env t v)

let field_access ~op (codec : _ t) (f : (_, _) field) =
  match List.assoc_opt f.name (compiled codec).field_access with
  | Some (id, access) when id = f.id -> access
  | Some _ | None ->
      Fmt.invalid_arg "%s: field %S does not belong to codec %S" op f.name
        codec.name

(* What a read of the field [name] answers: its value, or the error of the
   bytes it read, under the field's name. A negative offset is misuse. *)
let[@inline never] field_error name (e : parse_error) =
  Error { e with field = name :: e.field }

let[@inline never] field_eof name ~at ~width len =
  Error
    {
      at;
      field = [ name ];
      kind =
        Unexpected_eof
          { expected = width; got = (if at > len then 0 else len - at) };
    }

(* The reader of a field with an action: the action runs on the record's
   slots, its error placed at the field as [decode] places it. *)
let action_reader ?env (codec : _ t) (c : _ compiled) rt access act read name =
  (* Reuse the codec's own domain-local scratch rather than minting another
         [Domain.DLS] key here: [get c f] returns a reader, but a caller that
         makes it again instead of reusing it would leak a key per call. [decode_scratch]
         is sized [n_array_slots] and only ever touched by one operation at a
         time on a given domain, so sharing it with decode is safe. *)
  let get_arr = c.decode_scratch in
  let n = c.n_array_slots in
  let populate = c.populate in
  let n_params = codec.n_params in
  let min_size =
    match c.wire_size with Fixed n -> n | Variable { min_size; _ } -> min_size
  in
  let at = access_at access in
  let sync, blit_input =
    match env with
    | None -> ((fun _arr -> ()), fun _arr -> ())
    | Some (e : Param.env) ->
        let param_base = c.param_base in
        ( (fun arr ->
            Array.blit arr.ints param_base e.slots 0 n_params;
            Array.blit arr.int64s param_base e.wides 0 n_params),
          fun arr ->
            if n_params > 0 then begin
              Array.blit e.slots 0 arr.ints param_base n_params;
              Array.blit e.wides 0 arr.int64s param_base n_params
            end )
  in
  (* The action reads the record's other fields, so the record must fit;
         its error is the field's, as [decode] places it. *)
  let run buf off =
    let input_end = Input_end.of_bytes buf in
    let v = read rt input_end buf off in
    check_min_bounds min_size input_end off;
    let arr = get_arr () in
    clear_slots arr n;
    blit_input arr;
    populate arr rt input_end buf off;
    (try act arr
     with exn when Types.is_parse_error exn ->
       let e = Types.parse_error_of exn in
       relocate at rt input_end buf off e);
    sync arr;
    v
  in
  fun buf off ->
    if off < 0 then Errors.negative_offset off
    else
      match run buf off with
      | v -> Ok v
      | exception exn when Types.is_parse_error exn ->
          let e = Types.parse_error_of exn in
          field_error name e

(* A field of a codec whose bytes another module reads: that module's reader,
   which answers a negative offset as [get] does. *)
let component_get (codec : _ t) (c : _ components) (f : (_, _) field) =
  match c.find f with
  | None ->
      Fmt.invalid_arg
        "Gen.with_field_reader: field %S does not belong to codec %S" f.name
        codec.name
  | Some read ->
      fun buf off ->
        if off < 0 then Errors.negative_offset off else read buf off

let[@inline] binary_get (type a r) ?env (codec : r t) (f : (a, r) field) :
    bytes -> int -> (a, parse_error) result =
  (* A field's offset can be driven by an input param, and an unbound one reads
     0, which places a reader on the bytes in front of the field rather than
     onto the field. That is the same silent misread [decode] refuses, so it is
     refused here on the same terms. *)
  let op = "Gen.with_field_reader" in
  require_env ~op codec env;
  let access = field_access ~op codec f in
  let read = build_staged_reader f.typ access in
  let name = f.name in
  (* The context no longer carries the buffer, so [env] resolves once here
     instead of per staged call. *)
  let rt = runtime ?env () in
  let c = compiled codec in
  match List.assoc_opt f.name c.field_actions with
  | None -> (
      match
        ( build_immediate_get ~name f.typ access,
          build_immediate_staged_reader f.typ access,
          immediate_extent f.typ access )
      with
      | Some get, _, _ -> get
      | None, Some read, Some (off, width) -> (
          fun buf base ->
            let len = Bytes.length buf in
            if base < 0 then Errors.negative_offset base
            else if base > len - off - width then
              field_eof name ~at:(base + off) ~width len
            else
              match read buf base with
              | v -> Ok v
              | exception exn when Types.is_parse_error exn ->
                  let e = Types.parse_error_of exn in
                  field_error name e)
      | _ -> (
          fun buf base ->
            if base < 0 then Errors.negative_offset base
            else
              match read rt (Input_end.of_bytes buf) buf base with
              | v -> Ok v
              | exception exn when Types.is_parse_error exn ->
                  let e = Types.parse_error_of exn in
                  field_error name e))
  | Some act -> action_reader ?env codec c rt access act read name

let[@inline] get ?env (codec : _ t) f =
  match codec.components with
  | Some c -> component_get codec c f
  | None -> binary_get ?env codec f

(* {1 Definitions, layers and paths} *)

(* How a view reads and writes a field of a codec, resolved once per codec
   and field: [rd] reads with no parameter in the whole buffer, [rd_env] with
   the parameters of a view and in its window, for a field of a codec that
   has input parameters and for one whose bytes end where its window does,
   and [wr] writes a value and answers the error of the record it would
   make. *)
type ('a, 'r) rfield = {
  rd : 'a Codec_view.read;
  rd_env : (runtime -> Input_end.t -> bytes -> int -> 'a) option;
  wr : Param.env option -> int -> bytes -> int -> 'a -> (unit, Error.t) result;
}

(* A layer resolved in a codec: where its record starts in the record around
   it, and the frame its views read in. A field at a constant offset with no
   gate is [At] it; the walk of the record around it finds any other
   ([Walked], [-1] when it is absent); without a walk, [Locate] and the
   field's gate ([present]) evaluate it from the record's bytes. *)
type place =
  | At of int
  | Walked of (Types.cursor -> int)
  | Locate of (runtime -> Input_end.t -> bytes -> int -> int)

type sub = {
  place : place;
  present : (runtime -> Input_end.t -> bytes -> int -> bool) option;
  sub_frame : int;
  region : (runtime -> Input_end.t -> bytes -> int -> int) option;
      (** The size of the region that holds the record, read from the record
          around it, for a field sized by {!Types.Single_elem}. *)
}

type sub_layer = One of sub | Chain of sub list

(* The resolution of a definition or a layer in the codec that resolved it.
   Each definition keeps the last one, so a view resolves a field once per
   codec and not once per read; it is an atomic, so domains that resolve the
   same definition race only to store equal answers. *)
type ('a, 'r) entry = { ecodec : 'r t; erf : ('a, 'r) rfield }

type ('s, 'r) lentry = {
  lcodec : 'r t;
  lheld : 's t;
  lsub : sub_layer;
  lregion : bool;  (** A region holds one of the records of [lsub]. *)
}

(* A definition as the public API holds it: a field bound to a record, or a
   path to a field of a record a layer holds. *)
type ('a, 'r) def =
  | Def : ('a, 'r) field * ('a, 'r) entry option Atomic.t -> ('a, 'r) def
  | Path :
      ('s, 'r) layer * ('a, 's) def * ('a option, 'r) entry option Atomic.t
      -> ('a option, 'r) def

and ('s, 'r) layer = {
  shape : ('s, 'r) layer_shape;
  lslot : ('s, 'r) lentry option Atomic.t;
}

and ('s, 'r) layer_shape =
  | Layer : ('s, 'r) field -> ('s, 'r) layer_shape
  | Opt_layer : ('s option, 'r) field -> ('s, 'r) layer_shape
  | Under : ('s, 'r) layer * ('t, 's) layer -> ('t, 'r) layer_shape

let def f = Def (f, Atomic.make None)

let def_field : type a r. (a, r) def -> (a, r) field option = function
  | Def (f, _) -> Some f
  | Path _ -> None

let new_layer shape = { shape; lslot = Atomic.make None }

let rec layer_path : type s r. (s, r) layer -> string list =
 fun l ->
  match l.shape with
  | Layer f -> [ f.name ]
  | Opt_layer f -> [ f.name ]
  | Under (l, l') -> layer_path l @ layer_path l'

let rec def_path : type a r. (a, r) def -> string list = function
  | Def (f, _) -> [ f.name ]
  | Path (l, d, _) -> layer_path l @ def_path d

(* The codec a field of type [t] holds, when it holds one as a layer does. *)
let rec held : type s. s typ -> s t option = function
  | Codec { codec_ref = Codec_ref c; _ } -> Some c
  | Single_elem { elem; _ } -> held elem
  | Optional_or { inner; _ } -> held inner
  | _ -> None

let layer : type s r. (s, r) def -> (s, r) layer = function
  | Def (f, _) -> (
      match held f.typ with
      | Some _ -> new_layer (Layer f)
      | None ->
          Fmt.invalid_arg "Codec.layer: field %S does not hold a record" f.name)
  | Path _ -> invalid_arg "Codec.layer: a path is not a layer; use ( // )"

let opt_layer : type s r. (s option, r) def -> (s, r) layer = function
  | Def (({ typ = Optional { inner; _ }; _ } as f), _) -> (
      match held inner with
      | Some _ -> new_layer (Opt_layer f)
      | None ->
          Fmt.invalid_arg "Codec.opt_layer: field %S does not hold a record"
            f.name)
  | Def (f, _) ->
      Fmt.invalid_arg "Codec.opt_layer: field %S is not a Field.optional" f.name
  | Path _ -> invalid_arg "Codec.opt_layer: a path is not a layer; use ( // )"

let path l f = Path (l, f, Atomic.make None)
let under l l' = new_layer (Under (l, l'))

(* The definitions a fold hands its function, in order, as the constructor of
   [v] takes its fields: [[]] ends in the accumulator ['k]. *)
module Defs = struct
  type ('f, 'k, 'r) t =
    | [] : ('k, 'k, 'r) t
    | ( :: ) : ('a, 'r) def * ('f, 'k, 'r) t -> ('a -> 'f, 'k, 'r) t
end

(* The fields of [v] given as definitions; a path names no field of the
   record. *)
let rec fields_of_defs : type f r. (f, r, r) Defs.t -> (f, r) fields = function
  | Defs.[] -> []
  | Defs.(Def (f, _) :: rest) -> f :: fields_of_defs rest
  | Defs.(Path _ :: _) ->
      invalid_arg "Codec.v: a path names a field of a layer, not of the record"

(* {1 Checked views} *)

(* A pass made of more than interval tests, answered without its error. *)
let[@inline never] steps_pass pass input_end buf off =
  match run_plain_pass pass input_end buf off with
  | () -> true
  | exception exn when Types.is_parse_error exn -> false

let[@inline] passes pass input_end buf off =
  match pass with
  | No_checks -> true
  | Word { q; l; r; m; lo; hi; _ } ->
      Codec_intervals.within buf off q l r m lo hi
  | Intervals { words = Some f; _ } -> f buf off
  | Intervals { flat; tables; words = None; _ } ->
      Codec_intervals.scan_intervals flat tables buf off (Array.length flat) 0
      < 0
  | Steps _ -> steps_pass pass input_end buf off

module View = struct
  type 'r codec = 'r t

  (* What a view was checked with beyond its buffer: the parameters and the
     end of its window, when either is given. *)
  type ext = Whole | Ext of { env : Param.env option; stop : int }
  type 'r t = { codec : 'r codec; buf : bytes; off : int; ext : ext }

  let codec v = v.codec
  let buf v = v.buf
  let offset v = v.off
  let env_of v = match v.ext with Whole -> None | Ext { env; _ } -> env

  let stop_of v =
    match v.ext with Whole -> Bytes.length v.buf | Ext { stop; _ } -> stop

  (* A codec whose views read with no environment: its checks are the plain
     pass, or its walk, which no parameter changes. *)
  let[@inline] plain env (t : _ codec) =
    match env with None -> t.n_params = 0 | Some _ -> false

  let[@inline never] pass_slow pass buf off =
    passes pass (Input_end.of_bytes buf) buf off

  (* Whether the record at [off] passes [validate] in the bytes before [stop],
     without its error, [0 <= off <= stop <= Bytes.length buf]. A fixed-size
     codec runs its plain pass, a codec with a walk the walk, and any other
     [validate]'s checks. *)
  let accepts env (t : _ codec) buf off stop =
    let c = compiled t in
    let input_end = Input_end.narrow (Input_end.of_bytes buf) stop in
    if plain env t && c.fixed_frame >= 0 then
      off <= stop - c.fixed_frame && passes c.plain_pass input_end buf off
    else
      (* A whole buffer is checked by [validate]'s pass, which allocates no
         cursor; a window by the walk, which stops at its end. *)
      match c.walk with
      | Some w when plain env t && stop <> Bytes.length buf ->
          Codec_walk.accepts w buf off input_end
      | _ -> (
          match
            if stop = Bytes.length buf then validate_exn ?env t buf off
            else c.validate_ctx (runtime ?env ()) input_end buf off
          with
          | () -> true
          | exception exn when Types.is_parse_error exn -> false)

  (* The error [validate] answers for the record at [off] in the bytes of its
     window that [buf] holds, placed in [buf]. A window that does not start
     in [buf] is the end of input where the record starts. *)
  let eof (t : _ codec) ~at ~got : Error.t =
    { at; field = []; kind = Unexpected_eof { expected = min_size t; got } }

  let error env (t : _ codec) buf off len : Error.t =
    let length = Bytes.length buf in
    if off < 0 || off > length then eof t ~at:off ~got:0
    else
      let len = min (length - off) (max 0 len) in
      let result =
        if off + len = length then validate ?env t buf off
        else
          match validate ?env t (Bytes.sub buf off len) 0 with
          | Error e -> Error { e with at = e.at + off }
          | Ok () -> Ok ()
      in
      match result with
      | Error e -> e
      | Ok () ->
          (* The bytes at [off] hold a record of no bytes: back to back, it is
             not followed by another. *)
          { at = off; field = []; kind = Trailing_bytes (length - off) }

  (* [stop] is the end of the window: [len] bytes from [off], or the end of
     the buffer. A window the buffer does not hold is refused. *)
  let[@inline never] check_slow env len (t : _ codec) buf off =
    require_env ~op:"View.check" t env;
    let length = Bytes.length buf in
    let stop =
      match len with
      | None -> length
      | Some len -> if len < 0 || len > length - off then -1 else off + len
    in
    if off < 0 || off > length then Error (eof t ~at:off ~got:0)
    else if stop < 0 then Error (eof t ~at:off ~got:(length - off))
    else if accepts env t buf off stop then
      let ext =
        match (env, len) with None, None -> Whole | _ -> Ext { env; stop }
      in
      Ok { codec = t; buf; off; ext }
    else Error (error env t buf off (stop - off))

  let[@inline never] refused (t : _ codec) buf off =
    Error (error None t buf off (Bytes.length buf - off))

  (* The frame and a pass of one word test inline, a pass of word tests one
     closure call, any other pass, a window and any codec [validate] checks
     out of line. *)
  let[@inline] check ?env ?len (t : 'r codec) buf ~off =
    match (env, len, Atomic.get t.compiled) with
    | None, None, Some c when c.fixed_frame >= 0 && t.n_params = 0 ->
        if
          off >= 0
          && off <= Bytes.length buf - c.fixed_frame
          &&
          match c.plain_pass with
          | No_checks -> true
          | Word { q; l; r; m; lo; hi; _ } ->
              Codec_intervals.within buf off q l r m lo hi
          | Intervals { words = Some f; _ } -> f buf off
          | pass -> pass_slow pass buf off
        then Ok { codec = t; buf; off; ext = Whole }
        else refused t buf off
    | _ -> check_slow env len t buf off

  let frame_of (c : _ compiled) =
    match c.wire_size with Fixed n -> n | Variable { min_size; _ } -> min_size

  (* {2 Reads} *)

  let[@inline never] needs_env codec name =
    Fmt.invalid_arg
      "View.get: field %S of codec %S is read with the parameters of a view"
      name codec

  (* The read of a field with the parameters of the view, in the bytes its
     window has: its staged reader, or, for a shape with none, the projection
     of the record decoded with no check again. *)
  let read_env (type a r) (c : r compiled) (f : (a, r) Codec_repr.field) access
      =
    let zero = zero_of f.typ in
    let read =
      match build_staged_reader f.typ access with
      | read -> read
      | exception Invalid_argument _ ->
          fun rt input_end buf r ->
            f.get (c.read (Types.checked_eval_ctx rt) input_end buf r)
    in
    fun rt input_end buf r ->
      match read rt input_end buf r with
      | v -> v
      | exception exn when left_the_buffer exn -> (
          match zero with Some z -> z | None -> no_zero f.name)

  (* A field that no direct read takes: read with its staged reader, or, for a
     shape with none, as the projection of the record decoded with no check
     again. *)
  let general (type a r) (c : r compiled) (f : (a, r) Codec_repr.field) access :
      a Codec_view.read =
    let zero = zero_of f.typ in
    let read =
      match build_staged_reader f.typ access with
      | read -> fun buf r -> read no_runtime (Input_end.of_bytes buf) buf r
      | exception Invalid_argument _ ->
          fun buf r ->
            f.get (c.read checked_runtime (Input_end.of_bytes buf) buf r)
    in
    Get (or_zero f.name zero read)

  (* The read of a field of type [typ] at a constant place in a frame of
     [size] bytes, which no window changes. *)
  let leaf_read : type a.
      size:int -> string -> a typ -> field_access -> a Codec_view.read option =
   fun ~size name typ access ->
    match field_scalar ~min_wire_size:size access typ with
    | Some s -> (
        match
          Option.bind
            (Codec_view.bits_of_scalar s)
            (Codec_view.word_field ~size)
        with
        | Some f -> Some f
        | None -> Some (Codec_view.scalar s))
    | None -> (
        match (typ, access) with
        | Bits _, Bitfield { base = U32 Big; byte_off = o; shift; width }
          when o >= 0 && o <= size - 4 -> (
            match
              Codec_view.word_field ~size
                { o; n = 4; s = shift; w = width; eq = Equal }
            with
            | Some f -> Some f
            | None ->
                let read = build_bf_accessor_reader (U32 Big) o shift width in
                Some (Get (or_zero name (Some 0) read)))
        | Byte_slice { size = Int length }, Fixed off
          when off >= 0 && length >= 0 && off <= size - length ->
            Some (Bytes { off; length })
        | Byte_array { size = Int length }, Fixed off
          when off >= 0 && length >= 0 && off <= size - length ->
            Some
              (Get
                 (fun buf r ->
                   if r + off > Bytes.length buf - length then ""
                   else Bytes.sub_string buf (r + off) length))
        | _ -> None)

  (* As [leaf_read], through total maps whose decode answers for the zero a
     read answers past the buffer; [None] for any other field. *)
  let rec typ_read : type a.
      size:int -> string -> a typ -> field_access -> a Codec_view.read option =
   fun ~size name typ access ->
    let typ = read_as typ in
    match typ with
    | Map { inner; decode; index_bound = None; _ }
      when Option.is_some (zero_of typ) ->
        Option.map
          (fun g -> Codec_view.map g decode)
          (typ_read ~size name inner access)
    | _ -> leaf_read ~size name typ access

  (* {2 Writes} *)

  (* The names the checks of a codec read: its constraints, its sizes, its
     presences, its actions and its union tags. A field none of them reads
     is written with no check. *)
  let read_names (codec : _ codec) =
    let names = Hashtbl.create 16 in
    let add name = Hashtbl.replace names name () in
    List.iter
      (fun (Types.Field fld) ->
        iter_typ_field_refs add fld.field_typ;
        List.iter
          (iter_refs ~param:ignore ~field:add)
          (Option.to_list fld.constraint_ @ typ_where_conds fld.field_typ);
        match fld.action with
        | None -> ()
        | Some (Types.Success stmts | Types.Act stmts) ->
            List.iter (iter_stmt_field_refs add) stmts)
      codec.struct_fields;
    names

  let[@inline never] out_of_buffer name =
    Fmt.invalid_arg "View.set: field %S does not lie in the buffer" name

  let[@inline never] no_write codec name =
    Fmt.invalid_arg
      "View.set: field %S of codec %S has no bytes of its own: its lengths \
       move every later offset"
      name codec

  (* The one store of a field no check reads, at a constant place. *)
  let store (type a r) (f : (a, r) Codec_repr.field) access =
    match build_immediate_staged_writer f.typ access with
    | None -> None
    | Some write -> (
        let write =
          match length_check f.name f.typ with
          | None -> write
          | Some check ->
              fun buf r x ->
                check x;
                write buf r x
        in
        match immediate_extent f.typ access with
        | Some (off, width) ->
            Some
              (fun buf r x ->
                if r + off > Bytes.length buf - width then out_of_buffer f.name
                else write buf r x)
        | None -> None)

  (* The current value of a field, read with the parameters of the view. *)
  let current (type a r) (c : r compiled) (f : (a, r) Codec_repr.field) access =
    match build_staged_reader f.typ access with
    | read -> read
    | exception Invalid_argument _ ->
        fun rt input_end buf r ->
          f.get (c.read (Types.checked_eval_ctx rt) input_end buf r)

  (* The bytes a value takes: a span sized by the record holds as many bytes as
     its value, any other type as many as the encoder writes. *)
  let rec value_width : type a.
      field:(string -> int option) -> runtime -> a typ -> a -> int =
   fun ~field rt typ v ->
    match typ with
    | Byte_array { size = Int _ } | Byte_slice { size = Int _ } ->
        Types.size_of_typ_value ~field rt typ v
    | Byte_array _ -> String.length v
    | All_bytes -> String.length v
    | All_zeros -> String.length v
    | Byte_slice _ -> Slice.length v
    | Map { inner; encode; _ } -> value_width ~field rt inner (encode v)
    | _ -> Types.size_of_typ_value ~field rt typ v

  (* The write of a value whose width is the field's in the record: an
     optional field is present there exactly when the value is [Some]. *)
  let rec putter : type a. a typ -> runtime -> bytes -> int -> a -> unit =
   fun typ ->
    match (Codec_puts.span typ, typ) with
    | Some blit, _ -> fun _ buf at x -> blit buf at x
    | None, Optional { inner; _ } -> (
        let put = putter (write_as inner) in
        fun rt buf at -> function Some v -> put rt buf at v | None -> ())
    | None, Optional_or { inner; _ } -> putter (write_as inner)
    | None, Codec { codec_ref = Codec_ref c; _ } -> (
        let encode = build_field_encoder_ctx typ in
        fun rt buf at x ->
          (* The encoder refuses a record its own checks refuse once it has
             written it: the check of the record around it answers that
             error. Any other refusal is a value the type cannot hold. *)
          match encode rt buf at x with
          | (_ : int) -> ()
          | exception (Invalid_argument _ as e) -> (
              match validate_exn c buf at with
              | () -> raise e
              | exception exn when Types.is_parse_error exn -> ()))
    | None, _ ->
        let encode = build_field_encoder_ctx typ in
        fun rt buf at x -> ignore (encode rt buf at x : int)

  (* The write of a field that a check reads, or that lies where the record's
     bytes place it: the value is put down in the bytes the field takes, the
     record is checked again, and a record that fails gets its old bytes
     back and answers the check's error. A value that takes another number of
     bytes than the field has is refused before any write. *)
  let checked (type a r) (codec : r codec) (f : (a, r) Codec_repr.field) access
      =
    let c = compiled codec in
    let current = current c f access in
    let put : runtime -> bytes -> int -> int -> a -> unit =
      match access with
      | Bitfield _ ->
          let write = build_staged_writer (write_as f.typ) access in
          fun rt buf r _ x -> write rt buf r x
      | _ ->
          let put = putter (write_as f.typ) in
          fun rt buf _ at x -> put rt buf at x
    in
    (* The value of the field [name] of the record at [r], for a size that
       names it. *)
    let sibling rt input_end buf r name =
      List.find_map
        (fun (n, read) ->
          match n with
          | Some n when String.equal n name -> (
              match read rt input_end buf r with
              | v -> Some v
              | exception exn when Types.is_parse_error exn -> None)
          | _ -> None)
        c.field_readers
    in
    (* The bytes the value [x] takes and the bytes the field has in the record
       at [r]: an optional field absent from it has none. *)
    let width rt input_end buf r typ v =
      value_width ~field:(sibling rt input_end buf r) rt typ v
    in
    let widths : runtime -> Input_end.t -> bytes -> int -> a -> int * int =
      match (access, f.typ) with
      | Bitfield { base; _ }, _ ->
          let n = bf_base_byte_size base in
          fun _ _ _ _ _ -> (n, n)
      | _, Optional { inner; _ } ->
          let inner = write_as inner in
          fun rt input_end buf r x ->
            let size = function
              | None -> 0
              | Some v -> width rt input_end buf r inner v
            in
            (size x, size (current rt input_end buf r))
      | _, Optional_or { present; inner; _ } ->
          let inner = write_as inner in
          let present =
            compile_bool_expr ~sizeof_this:c.fixed_prefix c.field_readers
              present
          in
          fun rt input_end buf r x ->
            let w = width rt input_end buf r inner x in
            if present rt input_end buf r then
              (w, width rt input_end buf r inner (current rt input_end buf r))
            else (w, 0)
      | _ ->
          let typ = write_as f.typ in
          fun rt input_end buf r x ->
            ( width rt input_end buf r typ x,
              width rt input_end buf r typ (current rt input_end buf r) )
    in
    let length_check = length_check f.name f.typ in
    fun env stop buf r x ->
      Option.iter (fun check -> check x) length_check;
      let rt = runtime ?env () in
      let input_end = Input_end.narrow (Input_end.of_bytes buf) stop in
      match
        let at = access_at access rt input_end buf r in
        (at, widths rt input_end buf r x)
      with
      | exception exn when Types.is_parse_error exn ->
          Error (Types.parse_error_of exn)
      | at, (w, got) when w <> got ->
          Error
            {
              at;
              field = [ f.name ];
              kind = Unexpected_eof { expected = w; got };
            }
      | _, (0, _) -> Ok ()
      | at, (w, _) ->
          if at < 0 || at > Bytes.length buf - w then out_of_buffer f.name;
          let saved = Bytes.sub buf at w in
          let restore () = Bytes.blit saved 0 buf at w in
          (match put rt buf r at x with
          | () -> ()
          | exception e ->
              restore ();
              raise e);
          if accepts env codec buf r stop then Ok ()
          else
            let e = error env codec buf r (stop - r) in
            restore ();
            Error e

  let writer_now (type a r) (codec : r codec) (f : (a, r) Codec_repr.field)
      access =
    let fast =
      if
        has_input_params codec || Option.is_some f.action
        || (not (unchecked f.typ))
        || Hashtbl.mem (read_names codec) f.name
      then None
      else store f access
    in
    match fast with
    | Some store ->
        fun _ _ buf r x ->
          store buf r x;
          Ok ()
    | None -> checked codec f access

  (* Made by the first write, so a read never fails on a field with no writer;
     domains that make it at once store equal writers. *)
  let writer codec f access =
    let cell = Atomic.make None in
    fun env stop buf r x ->
      let w =
        match Atomic.get cell with
        | Some w -> w
        | None ->
            let w = writer_now codec f access in
            Atomic.set cell (Some w);
            w
      in
      w env stop buf r x

  (* {2 Resolution} *)

  let[@inline never] changed codec name =
    Fmt.invalid_arg
      "View.get: field %S of codec %S no longer decodes: its bytes changed \
       after the check"
      name codec

  (* A field of a codec whose bytes another module reads ([opaque]): that
     module's reader, which a check of the record let decode, and no write,
     since its lengths move every offset. *)
  let component (type a r) (codec : r codec) (c : r components)
      (f : (a, r) Codec_repr.field) : (a, r) rfield =
    match c.find f with
    | None ->
        Fmt.invalid_arg "View.get: codec %S has no field %S" codec.name f.name
    | Some read ->
        {
          rd =
            Get
              (fun buf r ->
                match read buf r with
                | Ok x -> x
                | Error _ -> changed codec.name f.name);
          rd_env = None;
          wr = (fun _ _ _ _ _ -> no_write codec.name f.name);
        }

  let resolve (type a r) (codec : r codec) (f : (a, r) Codec_repr.field) :
      (a, r) rfield =
    match codec.components with
    | Some c -> component codec c f
    | None ->
        let access = field_access ~op:"View.get" codec f in
        if has_input_params codec then
          let c = compiled codec in
          {
            rd = Get (fun _ _ -> needs_env codec.name f.name);
            rd_env = Some (read_env c f access);
            wr = writer codec f access;
          }
        else
          let rd, rd_env =
            match
              typ_read ~size:(frame_of (compiled codec)) f.name f.typ access
            with
            | Some rd -> (rd, None)
            | None ->
                let c = compiled codec in
                let rd_env =
                  match immediate_extent f.typ access with
                  | Some _ -> None
                  | None -> Some (read_env c f access)
                in
                (general c f access, rd_env)
          in
          { rd; rd_env; wr = writer codec f access }

  (* {2 Layers} *)

  let[@inline never] parametric_layer codec name =
    Fmt.invalid_arg
      "View.sub: field %S of codec %S lies where an input parameter places it"
      name codec

  (* The sub of the field [f] of [codec], which holds the records of [held],
     present where [gate] holds. *)
  let make_sub (type s r) (codec : r codec) (held : s codec)
      (f : (_, r) Codec_repr.field) gate =
    let op = "View.sub" in
    if held.n_params > 0 then
      Fmt.invalid_arg "%s: codec %S has input parameters" op held.name;
    let access = field_access ~op codec f in
    let c = compiled codec in
    let walk = if codec.n_params = 0 then c.walk else None in
    let place, present =
      match (access, gate, List.assoc_opt f.name c.places) with
      | (Fixed off | Variable { off; _ }), None, _ -> (At off, None)
      | _, _, Some at when Option.is_some walk -> (Walked at, None)
      | (Fixed off | Variable { off; _ }), present, _ -> (At off, present)
      | (Dynamic fn | Variable_dynamic { off_fn = fn; _ }), present, _ ->
          (Locate fn, present)
      | Bitfield _, _, _ ->
          Fmt.invalid_arg "%s: field %S does not hold a record" op f.name
    in
    (match (place, present) with
    | At _, None -> ()
    | _ -> if has_input_params codec then parametric_layer codec.name f.name);
    {
      place;
      present =
        Option.map
          (compile_bool_expr ~sizeof_this:c.fixed_prefix c.field_readers)
          present;
      sub_frame = frame_of (compiled held);
      region =
        Option.map
          (compile_expr ~sizeof_this:c.fixed_prefix c.field_readers)
          (region_size f.typ);
    }

  (* The gate of a field that holds a record: its own [Optional_or]'s. *)
  let rec gate : type s. s typ -> bool expr option = function
    | Optional_or { present; _ } -> Some present
    | Single_elem { elem; _ } -> gate elem
    | _ -> None

  let rec resolve_layer : type s r.
      r codec -> (s, r) layer -> s codec * sub list =
   fun codec l ->
    match l.shape with
    | Layer f -> (
        match held f.typ with
        | Some h -> (h, [ make_sub codec h f (gate f.typ) ])
        | None -> assert false)
    | Opt_layer ({ typ = Optional { present; inner }; _ } as f) -> (
        match held inner with
        | Some h -> (h, [ make_sub codec h f (Some present) ])
        | None -> assert false)
    | Opt_layer _ -> assert false
    | Under (l, l') ->
        let s, subs = resolve_layer codec l in
        let t, subs' = resolve_layer s l' in
        (t, subs @ subs')

  let[@inline never] layer_slow : type s r.
      r codec -> (s, r) layer -> (s, r) lentry =
   fun codec l ->
    let held, subs = resolve_layer codec l in
    let lsub = match subs with [ s ] -> One s | subs -> Chain subs in
    let lregion = List.exists (fun s -> Option.is_some s.region) subs in
    let e = { lcodec = codec; lheld = held; lsub; lregion } in
    Atomic.set l.lslot (Some e);
    e

  let[@inline] layer_entry codec l =
    match Atomic.get l.lslot with
    | Some e when e.lcodec == codec -> e
    | _ -> layer_slow codec l

  (* The check of the enclosing record ran the layer's checks where it is
     present, so entering it tests only that its frame lies in the buffer: a
     view reads its fields there with no check of their own. A record whose
     bytes changed since may move the layer or raise in the reads that place
     it; it is then refused. *)
  let[@inline] walked at buf r =
    at
      {
        wbuf = buf;
        wbase = r;
        wpos = r;
        wend = Input_end.of_bytes buf;
        wgates = 0;
      }

  let[@inline never] enter_slow s buf r =
    let len = Bytes.length buf in
    let input_end = Input_end.of_bytes buf in
    match
      match (s.present, s.place) with
      | Some present, _ when not (present no_runtime input_end buf r) -> -1
      | _, At off -> r + off
      | _, Locate fn -> r + fn no_runtime input_end buf r
      | _, Walked at -> walked at buf r
    with
    | o -> if o >= 0 && o <= len - s.sub_frame then o else -1
    | exception Types.Unwalked -> -1
    | exception exn when Types.is_parse_error exn -> -1

  (* A layer the walk places, which has no gate of its own: one call with no
     dispatch. *)
  let[@inline never] enter_walked at buf r frame =
    match walked at buf r with
    | o -> if o >= 0 && o <= Bytes.length buf - frame then o else -1
    | exception Types.Unwalked -> -1
    | exception exn when Types.is_parse_error exn -> -1

  let[@inline] enter s buf r =
    match (s.place, s.present) with
    | At off, None ->
        let o = r + off in
        if o <= Bytes.length buf - s.sub_frame then o else -1
    | Walked at, None -> enter_walked at buf r s.sub_frame
    | _ -> enter_slow s buf r

  let rec enter_chain (subs : sub list) buf r =
    match subs with
    | [] -> r
    | s :: rest ->
        let o = enter s buf r in
        if o < 0 then -1 else enter_chain rest buf o

  let[@inline] sub_bytes l buf r =
    match l with One s -> enter s buf r | Chain subs -> enter_chain subs buf r

  (* Where the records of [l] under the record at [r] start, and the end of
     the bytes the last one has: those its window [input_end] has, and no
     more than each region around it holds. [-1] where one is absent, or
     its frame does not lie in those bytes. *)
  let[@inline never] enter_window l input_end buf r =
    let rec go (subs : sub list) input_end r =
      match subs with
      | [] -> (r, input_end)
      | s :: rest ->
          let o = enter s buf r in
          if o < 0 then (-1, input_end)
          else
            let input_end =
              match s.region with
              | None -> input_end
              | Some size ->
                  Input_end.narrow input_end
                    (o + size no_runtime input_end buf r)
            in
            if o > Input_end.to_int input_end - s.sub_frame then (-1, input_end)
            else go rest input_end o
    in
    match
      go (match l with One s -> [ s ] | Chain subs -> subs) input_end r
    with
    | at -> at
    | exception Types.Unwalked -> (-1, input_end)
    | exception exn when Types.is_parse_error exn -> (-1, input_end)

  let[@inline] window v =
    Input_end.narrow (Input_end.of_bytes v.buf) (stop_of v)

  let[@inline never] sub_window v e =
    let o, input_end = enter_window e.lsub (window v) v.buf v.off in
    if o < 0 then None
    else
      let ext = Ext { env = None; stop = Input_end.to_int input_end } in
      Some { codec = e.lheld; buf = v.buf; off = o; ext }

  let sub v l =
    let e = layer_entry v.codec l in
    match v.ext with
    | Whole when not e.lregion ->
        let o = sub_bytes e.lsub v.buf v.off in
        if o < 0 then None
        else Some { codec = e.lheld; buf = v.buf; off = o; ext = Whole }
    | _ -> sub_window v e

  (* {2 Fields} *)

  (* A path reads its field in the record its layers hold, [None] where one
     is absent, and writes none. *)
  let rec field : type a r. r codec -> (a, r) def -> (a, r) rfield =
   fun codec -> function
    | Def (f, _) -> resolve codec f
    | Path (l, d, _) ->
        let e = layer_entry codec l in
        let inner = field e.lheld d in
        let l = e.lsub in
        let in_window _ input_end buf r =
          let o, input_end = enter_window l input_end buf r in
          if o < 0 then None
          else
            match inner.rd_env with
            | None -> Some (Codec_view.read inner.rd buf o)
            | Some rd -> Some (rd no_runtime input_end buf o)
        in
        {
          rd =
            Get
              (fun buf r ->
                let o = sub_bytes l buf r in
                if o < 0 then None else Some (Codec_view.read inner.rd buf o));
          rd_env =
            (if e.lregion || Option.is_some inner.rd_env then Some in_window
             else None);
          wr =
            (fun _ _ _ _ _ ->
              invalid_arg "View.set: a path is read, not written");
        }

  let slot : type a r. (a, r) def -> (a, r) entry option Atomic.t = function
    | Def (_, s) -> s
    | Path (_, _, s) -> s

  let[@inline never] resolved_slow codec d =
    let erf = field codec d in
    Atomic.set (slot d) (Some { ecodec = codec; erf });
    erf

  (* The resolution of [d] in [codec], made once and kept in [d]. *)
  let[@inline] resolved codec d =
    match Atomic.get (slot d) with
    | Some e when e.ecodec == codec -> e.erf
    | _ -> resolved_slow codec d

  let[@inline never] get_env rd v =
    match env_of v with
    | Some env -> rd (runtime ~env ()) (window v) v.buf v.off
    | None -> rd no_runtime (window v) v.buf v.off

  let[@inline] get v d =
    let rf = resolved v.codec d in
    match rf.rd_env with
    | None -> Codec_view.read rf.rd v.buf v.off
    | Some rd -> get_env rd v

  let set : type a r. r t -> (a, r) def -> a -> (unit, Error.t) result =
   fun v d x ->
    match d with
    | Path _ -> invalid_arg "View.set: a path is read, not written"
    | Def _ -> (resolved v.codec d).wr (env_of v) (stop_of v) v.buf v.off x

  (* {2 Folds} *)

  (* Whether a fold of [defs] reads a field in the window of its record. *)
  let rec windowed : type f k r. r codec -> (f, k, r) Defs.t -> bool =
   fun codec -> function
    | Defs.[] -> false
    | Defs.(d :: rest) ->
        Option.is_some (resolved codec d).rd_env || windowed codec rest

  (* The fields of such a fold, each read in the bytes of its record before
     [stop], with the parameters of the fold's environment. *)
  let rec apply_in : type f k r.
      Param.env option ->
      r codec ->
      (f, k, r) Defs.t ->
      bytes ->
      int ->
      int ->
      f ->
      k =
   fun env codec -> function
    | Defs.[] -> fun _ _ _ k -> k
    | Defs.(d :: rest) -> (
        let rf = resolved codec d and rest = apply_in env codec rest in
        match rf.rd_env with
        | None ->
            fun buf r stop k ->
              rest buf r stop (k (Codec_view.read rf.rd buf r))
        | Some rd ->
            let rt = runtime ?env () in
            fun buf r stop k ->
              let input_end = Input_end.narrow (Input_end.of_bytes buf) stop in
              rest buf r stop (k (rd rt input_end buf r)))

  (* The fields of a fold resolved, and handed to [f] in a saturated call for
     up to four of them. *)
  let rec apply : type f k r.
      Param.env option -> r codec -> (f, k, r) Defs.t -> bytes -> int -> f -> k
      =
   fun env codec defs ->
    let rd d = (resolved codec d).rd in
    match defs with
    | Defs.[] -> fun _ _ k -> k
    | Defs.[ a ] ->
        let a = rd a in
        fun buf r k -> k (Codec_view.read a buf r)
    | Defs.[ a; b ] ->
        let a = rd a and b = rd b in
        fun buf r k -> k (Codec_view.read a buf r) (Codec_view.read b buf r)
    | Defs.[ a; b; c ] ->
        let a = rd a and b = rd b and c = rd c in
        fun buf r k ->
          k (Codec_view.read a buf r) (Codec_view.read b buf r)
            (Codec_view.read c buf r)
    | Defs.[ a; b; c; d ] ->
        let a = rd a and b = rd b and c = rd c and d = rd d in
        fun buf r k ->
          k (Codec_view.read a buf r) (Codec_view.read b buf r)
            (Codec_view.read c buf r) (Codec_view.read d buf r)
    | Defs.(a :: rest) ->
        let a = rd a and rest = apply env codec rest in
        fun buf r k -> rest buf r (k (Codec_view.read a buf r))

  (* Where the record [accepts] took ends, measured from its bytes. *)
  let measured_end env (c : _ compiled) input_end buf off stop =
    match c.wire_size with
    | Fixed n -> off + n
    | Variable { compute; _ } -> (
        match compute (runtime ?env ()) input_end buf off with
        | e -> if e >= off && e <= stop then e else -1
        | exception exn when Types.is_parse_error exn -> -1)

  (* Where the record at [off] ends, when it passes its check in the bytes
     before [stop], [0 <= off <= stop <= Bytes.length buf]; [-1] otherwise. A
     codec with a walk checks and measures the record in one pass. *)
  let check_end env (t : _ codec) buf off stop =
    let c = compiled t in
    let input_end = Input_end.narrow (Input_end.of_bytes buf) stop in
    match c.walk with
    | _ when plain env t && c.fixed_frame >= 0 ->
        if off <= stop - c.fixed_frame && passes c.plain_pass input_end buf off
        then off + c.fixed_frame
        else -1
    | Some w when plain env t -> Codec_walk.end_of w buf off input_end
    | _ ->
        if accepts env t buf off stop then
          measured_end env c input_end buf off stop
        else -1

  (* The end of the window of [len] bytes at [off], or [-1] where [buf] does
     not hold it. *)
  let[@inline] window_end buf off len =
    if off < 0 || len < 0 || len > Bytes.length buf - off then -1 else off + len

  let fold ?env ?stride ?offs ?lens ?invalid (t : 'r codec) fields =
    let op = "View.fold" in
    require_env ~op t env;
    (match (stride, offs, lens, invalid) with
    | Some s, _, _, _ when s <= 0 ->
        Fmt.invalid_arg "%s: stride %d is not positive" op s
    | Some _, Some _, _, _ | Some _, _, Some _, _ ->
        Fmt.invalid_arg "%s: stride is given with offs" op
    | _, Some o, Some l, _ when Array.length o <> Array.length l ->
        Fmt.invalid_arg "%s: offs and lens differ in length" op
    | _, Some _, None, _ | _, None, Some _, _ ->
        Fmt.invalid_arg "%s: offs and lens are given together" op
    | None, None, None, Some _ ->
        Fmt.invalid_arg "%s: invalid is given with records back to back" op
    | _ -> ());
    (* The fields of the record at [off], whose window ends at [stop]. *)
    let windowed = windowed t fields in
    let plain = apply env t fields and in_window = apply_in env t fields in
    let[@inline] apply buf off stop k =
      if windowed then in_window buf off stop k else plain buf off k
    in
    fun buf ~init ~f ->
      let length = Bytes.length buf in
      match (stride, offs, lens) with
      | Some stride, _, _ ->
          let n = length / stride in
          let rec go acc i =
            if i = n then Ok acc
            else
              let off = i * stride in
              if check_end env t buf off (off + stride) >= 0 then
                go (apply buf off (off + stride) (f acc)) (i + 1)
              else
                match invalid with
                | Some invalid -> go (invalid acc) (i + 1)
                | None -> Error (error env t buf off stride, acc)
          in
          go init 0
      | None, Some offs, Some lens ->
          let n = Array.length offs in
          let rec go acc i =
            if i = n then Ok acc
            else
              let off = offs.(i) and len = lens.(i) in
              let stop = window_end buf off len in
              if stop >= 0 && check_end env t buf off stop >= 0 then
                go (apply buf off stop (f acc)) (i + 1)
              else
                match invalid with
                | Some invalid -> go (invalid acc) (i + 1)
                | None -> Error (error env t buf off len, acc)
          in
          go init 0
      | _ ->
          let rec go acc off =
            if off >= length then Ok acc
            else
              let e = check_end env t buf off length in
              if e <= off then Error (error env t buf off (length - off), acc)
              else go (apply buf off length (f acc)) e
          in
          go init 0
end

let name (t : _ t) = t.name
let id (t : _ t) = t.id

let rename new_name (t : _ t) =
  { t with name = new_name; compiled = Atomic.make None }

let doc (t : _ t) = t.doc

let field_readers_ctx (t : _ t) =
  List.filter_map
    (fun (name, read) -> Option.map (fun name -> (name, read)) name)
    (compiled t).field_readers

let field_readers t =
  List.map
    (fun (name, read) ->
      ( name,
        fun buf off ->
          match read no_runtime (Input_end.of_bytes buf) buf off with
          | v -> Ok v
          | exception exn when Types.is_parse_error exn ->
              let e = Types.parse_error_of exn in
              Error e ))
    (field_readers_ctx t)

let pp_value (t : _ t) ppf v =
  let ctx = Types.unbound_eval_ctx in
  let buf = Bytes.create (encoded_size_ctx t ctx v) in
  let _ : int = embed_encode_ctx t v ctx buf 0 in
  Fmt.pf ppf "@[<hv 2>%s {" t.name;
  List.iter
    (fun (name, reader) ->
      match reader buf 0 with
      | Ok n -> Fmt.pf ppf "@ %s = %d;" name n
      | Error e -> Fmt.pf ppf "@ %s = <%a>;" name Error.pp e)
    (field_readers t);
  Fmt.pf ppf "@ }@]"

(* -- Snapshot: batch bitfield access -- *)

(* The support generated code calls into: casts from an [int] it has read, and
   the cold paths, which hand the failing input to the codec itself so the error
   is the one [decode], [validate] or [encode] raises. *)
(* The field [name] of [c] of type [typ], found by its place rather than by
   its handle, or [None] when [c] has no field [name]. *)
let named_field (type a r) (c : r t) name (typ : a Types.typ) :
    (a, r) field option =
  match List.assoc_opt name (compiled c).field_access with
  | Some (id, _) ->
      Some
        {
          id;
          name;
          typ;
          constraint_ = None;
          action = None;
          doc = None;
          get =
            (fun _ ->
              Fmt.invalid_arg "%s.%s: a field found by place has no getter"
                c.name name);
        }
  | None -> None

module Testing = struct
  (* Every fast path off: the compiled record of [t] with the plain entry
     points dropped, so each operation takes its general path. *)
  let general (t : 'r t) : 'r t =
    let compile name =
      let c = t.compile name in
      {
        c with
        plain_decode = None;
        walk = None;
        places = [];
        plain_encode = None;
        fixed_frame = -1;
        plain_validate = (fun buf off -> c.validate buf off);
        paths = ([] : string list);
      }
    in
    { t with compiled = Atomic.make None; compile }

  let fresh (t : 'r t) : 'r t = { t with compiled = Atomic.make None }

  let read_paths (t : _ t) (c : _ compiled) : string list =
    let frame =
      match c.wire_size with
      | Fixed n -> n
      | Variable { min_size; _ } -> min_size
    in
    let scalar (Types.Field f) =
      match f.field_name with
      | None -> false
      | Some name -> (
          (not (List.mem_assoc name c.field_actions))
          &&
          match List.assoc_opt name c.field_access with
          | Some (_, access) ->
              Option.is_some
                (field_scalar ~min_wire_size:frame access f.field_typ)
          | None -> false)
    in
    if List.exists scalar t.struct_fields then [ "read.scalar" ] else []

  let paths t : string list =
    let c = compiled t in
    c.paths @ if t.n_params = 0 then read_paths t c else []

  let staged_intervals t buf off =
    match (compiled t).plain_pass with
    | Intervals { words = Some f; flat; tables; _ }
      when off >= 0 && off <= Bytes.length buf - min_size t ->
        let scan =
          Codec_intervals.scan_intervals flat tables buf off (Array.length flat)
            0
        in
        Some (f buf off, scan < 0)
    | _ -> None

  let all_paths : string list =
    [ "decode.fixed"; "decode.variable"; "decode.layout"; "decode.walk" ]
    @ List.concat_map
        (fun p ->
          [ p ^ ".none"; p ^ ".steps"; p ^ ".interval"; p ^ ".byte_table" ]
          (* The tests read words where an int holds one. *)
          @ if Sys.int_size >= 63 then [ p ^ ".words" ] else [])
        [ "pass"; "layout" ]
    @ List.init 4 (fun i -> Fmt.str "encode.staged.%d" (i + 1))
    @ ([ "encode.staged.rows"; "encode.plain"; "encode.blit"; "read.scalar" ]
        : string list)
    @ if Sys.int_size >= 63 then [ "encode.word" ] else []
end
