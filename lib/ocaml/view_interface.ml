open Wire.Private
open Layout
open Wire_gen.Plan
open Wire_gen.Records
open Legacy_planner
open Emitter
open View_module

(* The interface of the views beside a scanner. *)

let pp_val ?(zero_alloc = false) ?(portable = true) ~target ppf name typ doc =
  let ox = target = `OxCaml in
  Fmt.pf ppf "val%s %s : %s%s@\n(** %s *)@\n@\n"
    (if ox && zero_alloc then "[@zero_alloc]" else "")
    name typ
    (if ox && portable then " @@ portable" else "")
    doc

let pp_view_type ?(inputs = false) ppf ~codec =
  Fmt.pf ppf
    "type t@\n\
     (** The type for the views of the records of [%s] that passed their \
     check: a buffer and the offset of a record in it%s. *)@\n\
     @\n"
    codec
    (if inputs then ", and the inputs it was checked with" else "")

(* The labelled arguments of the inputs of [r], in their carriers. *)
let inputs_types (r : record) =
  List.map (fun (f : field) -> f.label ^ ":" ^ carrier_type f) r.plan.inputs

(* What the documentation of a function says of the inputs of [r]. *)
let inputs_doc (r : record) =
  match r.plan.inputs with
  | [] -> ""
  | inputs ->
      Fmt.str " The input parameters %s are those [Param.bind] binds."
        (String.concat ", "
           (List.map (fun (f : field) -> Fmt.str "[~%s]" f.label) inputs))

(* [t -> ret], a view taken [local] on OxCaml. *)
let of_view ~target ret = Fmt.str "%s -> %s" (view_param target) ret

let moved =
  " If bytes of its buffer written since the check move it out of the buffer, \
   it is read as absent."

let pp_choice_val ~target ppf name md arms =
  (* As of a field of bytes: a case of a slice leaves none to state. *)
  let slice =
    List.exists
      (function _, Span_bytes { slice; _ } -> slice | _ -> false)
      arms
  in
  pp_val ~portable:(not slice) ~target ppf name
    (of_view ~target (md ^ ".t option"))
    (Fmt.str
       "[%s v] is the case of the field [%s] of the record [v] its tag \
        selects, with the view of its body, [None] where bytes of its buffer \
        written since the check select no case or move the body out of the \
        buffer."
       name name)

(* The accessor of the output parameter [f]. *)
let pp_result_val ~target ppf name (f : field) =
  pp_val ~zero_alloc:true ~target ppf name
    (of_view ~target (carrier_type f))
    (Fmt.str
       "[%s v] is the output parameter [%s] of the record [v], as [Param.get] \
        reads it once [Codec.decode] has set it: the actions of the record run \
        again from the fields they read and the inputs [v] holds. A value its \
        type does not hold keeps the bits of its width.%s"
       name f.name moved)

let pp_member_val ~target ~t ppf (r : record) = function
  | Result { name; field = f } -> pp_result_val ~target ppf name f
  | Scalar { name; field = f } ->
      let gated = gated r f in
      pp_val
        ~zero_alloc:(not (boxed f))
        ~target ppf name
        (of_view ~target (carrier_type f))
        (Fmt.str "[%s v] is the field [%s] of the record [v]%s.%s" name name
           (if not gated then ""
            else if Option.is_some f.default then
              Fmt.str ", [%s] when it is absent" (typed_zero f)
            else if f.bit then ", [false] when it is absent"
            else ", [0] when it is absent")
           (if direct r f then "" else moved))
  | Present { name; _ } ->
      pp_val ~zero_alloc:true ~target ppf name (of_view ~target "bool")
        (Fmt.str
           "[%s v] is [true] iff the optional field it names is present in the \
            record [v].%s"
           name moved)
  | Sub { name; sub; _ } ->
      let m = module_name t sub in
      pp_val ~target ppf name
        (of_view ~target (m ^ ".t option"))
        (Fmt.str
           "[%s v] is the view of the record [%s] of [v], [None] when it is \
            absent or its fixed bytes do not lie in the buffer. The check of \
            [v] made the record's checks and none runs again: if bytes of the \
            buffer were written since, a read may return a value they break, \
            never a byte outside the buffer."
           name name)
  | Bytes { name; uint = Some _; _ } ->
      pp_val ~target ppf name
        (of_view ~target "Wire_runtime.UInt63.t")
        (Fmt.str
           "[%s v] is the field [%s] of the record [v], the unsigned integer \
            its bytes hold.%s"
           name name moved)
  | Bytes { name; at = Sized (Tail (kind, _)); _ } ->
      pp_val ~target ppf name (of_view ~target "string")
        (Fmt.str "[%s v] is the field [%s] of the record [v], a copy of %s.%s"
           name name
           (match kind with
           | All ->
               "its bytes: those to the end of the window of [v], or of the \
                region of the record that holds the field"
           | Zeros ->
               "its bytes: the zeros to the end of the window of [v], or of \
                the region of the record that holds the field, and [\"\"] \
                where one of them is not zero"
           | Nul ->
               "its bytes: those before the first zero byte, and [\"\"] where \
                no byte is zero"
           | Each _ -> "its bytes, and [\"\"] where one breaks its condition")
           moved)
  | Bytes { name; slice; _ } ->
      (* Bytesrw states no portability, so a slice's accessor has none. *)
      pp_val ~portable:(not slice) ~target ppf name
        (of_view ~target (if slice then "Bytesrw.Bytes.Slice.t" else "string"))
        (Fmt.str "[%s v] is the field [%s] of the record [v], %s.%s" name name
           (if slice then "a slice of its buffer, with no byte copied"
            else "a copy of its bytes")
           moved)
  | Elements { name; node; slice; _ } ->
      let e = match node with Elems e -> e | _ -> assert false in
      let _, ty = element ~target ~t ~slice e "at" in
      pp_val ~portable:(not slice) ~target ppf name
        (of_view ~target (ty ^ " list"))
        (Fmt.str
           "[%s v] is the list of the elements of the field [%s] of the record \
            [v], in order%s, [[]] when it is absent.%s"
           name name
           (if Option.is_some e.elem then ", each the view of its record"
            else "")
           moved)
  | Choice { name; module_name = md; arms; _ } ->
      pp_choice_val ~target ppf name md arms

let pp_setter_val ~target ppf (name, (f : field)) =
  pp_val ~target ppf (setter_name name)
    (of_view ~target (carrier_type f ^ " -> unit"))
    (Fmt.str
       "[%s v x] writes [x] in place as the field {!val-%s} reads in the \
        record [v]. No constraint, enum, size or presence reads the field, so \
        the record still passes its check.%s"
       (setter_name name) name
       (match f.store with
       | _ when f.bit -> ""
       | Bits { width; _ } ->
           Fmt.str " Raises [Invalid_argument] if [x] does not fit in %s."
             (if width = 1 then "1 bit" else Fmt.str "%d bits" width)
       | Num { kind = Uint; bytes; _ } ->
           Fmt.str " Raises [Invalid_argument] if [x] does not fit in %s."
             (if bytes = 1 then "1 byte" else Fmt.str "%d bytes" bytes)
       | Int _ | Bytes _ | Num _ -> ""))

let pp_check_val ~target ppf t =
  let result = Fmt.str "(t, %s.Error.t) result" rt in
  let where =
    if target = `OxCaml then
      " Inlined where its answer is matched, the check allocates nothing on \
       the record it accepts: the view and its [Ok] are not built. The error \
       of a refused record is found out of line, on the heap."
    else ""
  in
  let ins = inputs_types t.root and where = inputs_doc t.root ^ where in
  match t.size with
  | None ->
      pp_val ~target ppf "check"
        (String.concat " -> "
           ([ "?len:int"; "bytes"; "off:int" ] @ ins @ [ result ]))
        (Fmt.str
           "[check ~len buf ~off] is the view of the record at [off] in the \
            [len] bytes there (defaults to the bytes from [off] to the end of \
            [buf]), as [View.check] makes it, or the codec's error on those \
            bytes. It never raises: a negative [off] or a window [buf] does \
            not hold is an [Unexpected_eof] at [off].%s"
           where)
  | Some size ->
      pp_val ~target ppf "check"
        (String.concat " -> " ([ "bytes"; "off:int" ] @ ins @ [ result ]))
        (Fmt.str
           "[check buf ~off] is the view of the record at [off] in [buf], \
            whose %d bytes must lie in [buf], as [View.check] makes it, or the \
            codec's error. It never raises: a negative [off] or a record [buf] \
            does not hold is an [Unexpected_eof] at [off].%s"
           size where)

let mli ?(values = fun _ _ -> ()) ppf ~target t =
  Fmt.pf ppf "(** {1:views Views} *)@\n@\n";
  List.iter
    (fun (r : record) ->
      Fmt.pf ppf "(** The views of the records of [%s]. *)@\nmodule %s : sig@\n"
        r.codec_name (Option.get r.module_name);
      pp_view_type ppf ~codec:r.codec_name;
      List.iter (pp_choice_types ppf ~t ~sig_:true) r.members;
      List.iter (pp_member_val ~target ~t ppf r) r.members;
      List.iter (pp_setter_val ~target ppf) (settable r);
      values ppf r;
      Fmt.pf ppf "end@\n@\n")
    t.records;
  pp_view_type ~inputs:(t.root.plan.inputs <> []) ppf ~codec:t.root.codec_name;
  List.iter (pp_choice_types ppf ~t ~sig_:true) t.root.members;
  pp_check_val ~target ppf t;
  List.iter (pp_member_val ~target ~t ppf t.root) t.root.members;
  List.iter (pp_setter_val ~target ppf) (settable t.root);
  values ppf t.root
