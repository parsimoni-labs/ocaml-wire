type input = Types.param_input
type output = Types.param_output
type ('a, 'k) t = ('a, 'k) Types.param_handle

let pp ppf (p : (_, _) t) = Fmt.string ppf p.Types.name
let id_counter = Atomic.make 0
let of_int = Types.of_int

(* A [uint] or [uint_var] renders as [UINTBE(n)], which is an array suffix rather
   than a type, so it cannot name a 3D formal. Rejected here for the same reason
   [Wire.casetype] rejects it as a tag: the position takes less than a field
   does. *)
let rec is_uint_var : type a. a Types.typ -> bool = function
  | Types.Uint_var _ -> true
  | Types.Enum { base; _ } -> is_uint_var base
  | Types.Map { inner; _ } -> is_uint_var inner
  | Types.Where { inner; _ } -> is_uint_var inner
  | _ -> false

let check_typ name typ =
  if not (Types.is_int_representable typ) then
    Fmt.invalid_arg "Param.%s: only integer-representable types are supported"
      name;
  if is_uint_var typ then
    Fmt.invalid_arg
      "Param.%s: a [uint] or [uint_var] has no 3D parameter type; use a \
       fixed-width integer"
      name

let input name typ =
  check_typ "input" typ;
  let id = Atomic.fetch_and_add id_counter 1 in
  { Types.id; name; typ; packed_typ = Types.Pack_typ typ; mutable_ = false }

let output name typ =
  check_typ "output" typ;
  let id = Atomic.fetch_and_add id_counter 1 in
  { Types.id; name; typ; packed_typ = Types.Pack_typ typ; mutable_ = true }

let decl (t : ('a, 'k) t) : Types.param =
  { param_name = t.name; param_typ = t.packed_typ; mutable_ = t.mutable_ }

let name (t : (_, _) t) = t.Types.name
let expr t : int Types.expr = Types.Param_ref t

(* -- Param.env -- *)

type env = Types.param_env

(* Slot of a handle within an env, by name. [-1] when the env's codec does not
   reference the param (e.g. binding a param the codec does not use). *)
let env_idx (env : env) name =
  let rec find i =
    if i >= Array.length env.Types.names then -1
    else if env.names.(i) = name then i
    else find (i + 1)
  in
  find 0

let bind (p : ('a, input) t) (v : 'a) (env : env) : env =
  (* The value as 3D reads the parameter: a negative [int64] is a [UINT64]
     over [max_int], which no native int holds. *)
  let iv =
    match Types.int_of p.Types.typ v with
    | Some value -> value
    | None ->
        Fmt.invalid_arg
          "Param.bind %S: value does not fit this platform's native int"
          p.Types.name
  in
  let i = env_idx env p.Types.name in
  if i < 0 then
    Fmt.invalid_arg
      "Param.bind: parameter %S does not belong to this environment"
      p.Types.name;
  let slots = Array.copy env.slots in
  let bound = Array.copy env.bound in
  let wides = Array.copy env.wides in
  slots.(i) <- iv;
  wides.(i) <- Int64.of_int iv;
  bound.(i) <- true;
  { env with Types.slots; bound; wides }

let bind_by_name name (iv : int) (env : env) : env =
  let i = env_idx env name in
  if i < 0 then env
  else begin
    let slots = Array.copy env.Types.slots in
    let bound = Array.copy env.bound in
    let wides = Array.copy env.wides in
    slots.(i) <- iv;
    wides.(i) <- Int64.of_int iv;
    bound.(i) <- true;
    { env with Types.slots; bound; wides }
  end

let get (env : env) (p : ('a, 'k) t) : 'a =
  let i = env_idx env p.Types.name in
  if i < 0 then
    Fmt.invalid_arg
      "Param.get: parameter %S does not belong to this environment" p.Types.name
  else if env.wide.(i) then Types.of_int64 p.typ env.wides.(i)
  else of_int p.typ env.slots.(i)

type packed = Pack : ('a, 'k) t -> packed
