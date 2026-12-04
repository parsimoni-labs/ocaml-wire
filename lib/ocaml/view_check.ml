open Wire_gen.Plan
open Legacy_planner
module V = View_module

(* {1 The check}

   [check] is the walk's [check'], which answers the offset of the record it
   accepts or a negative [int], made a view of the buffer, or the codec's
   error. The error is found by [refused], out of line, from the buffer, the
   offset and the window only, and is a heap value on either target. Both
   answers are constructors [check] builds itself, so that flambda2, inlining
   [check] where its answer is matched, builds neither the view nor its [Ok]:
   an [Error] that a call answered would be a block it cannot see into. A
   record only its frame refuses has no [refused]: its [check] tests the
   frame and builds the end of input itself ([pp_frame_check]). *)

let eof ~expected ~got =
  Fmt.str
    "{ Wire_runtime.Error.at = off; field = []; kind = \
     Wire_runtime.Error.Unexpected_eof { expected = %s; got = %s } }"
    expected got

(* A record only its frame refuses: fields at constant offsets, none with a
   check, an enum or a map, so the walk reads nothing. *)
let frame_only (t : Wire_gen.Records.t) =
  let plain (f : field) = f.checks = [] && f.enum = None && f.map = None in
  Option.is_some t.size && t.root.plan.inputs = []
  &&
  match t.root.plan.nodes with
  | [] -> true
  | [ Prefix (fields, _) ] -> List.for_all plain fields
  | _ -> false

(* The check of a record only its frame refuses: one test, [off], the room
   for a record in the buffer and the room after it all non-negative, and
   the end of input [validate] answers, built in place. The room after the
   record cannot overflow once [off] and [length - size] are non-negative;
   without [length - size], an [off] near [max_int] in a buffer shorter than
   the record wraps it to a positive number. Neither answer is a call, so a
   caller that drops the error keeps nothing of it and saves no register
   around it. *)
let pp_frame_check ppf ~stop size =
  Fmt.pf ppf
    "let[@inline] check (buf : bytes) ~off =@\n\
     let length = Bytes.length buf in@\n\
     if off lor (length - %d) lor (length - %d - off) < 0 then@\n\
     Error %s@\n\
     else Ok { buf; off%s }@\n\
     @\n"
    size size
    (eof ~expected:(string_of_int size)
       ~got:"(if off < 0 || off > length then 0 else length - off)")
    (if stop then "; stop = length" else "")

let pp_check ppf (t : Wire_gen.Records.t) =
  let r = t.root in
  let args = V.inputs_args r and validate = V.validate_fn r in
  match t.size with
  | Some size when frame_only t ->
      pp_frame_check ppf ~stop:(Wire_gen.Records.carries_stop t r) size
  | Some size ->
      Fmt.pf ppf
        "let%s refused buf off%s =@\n\
         if off < 0 then %s@\n\
         else match %s buf ~off%s with Error e -> e | Ok () -> no_error ()@\n\
         @\n\
         let[@inline] check (buf : bytes) ~off%s =@\n\
         %slet c = check' buf (Bytes.length buf) ~off%s in@\n\
         if c >= 0 then Ok { buf; off = c%s%s } else Error (refused buf off%s)@\n\
         @\n"
        "[@inline never]" args
        (eof ~expected:(string_of_int size) ~got:"0")
        validate args (V.inputs_public r) (V.inputs_convert r) args
        (if Wire_gen.Records.carries_stop t r then "; stop = Bytes.length buf"
         else "")
        (V.inputs_fields r) args
  | None ->
      Fmt.pf ppf
        "let%s refused buf off len%s =@\n\
         let length = Bytes.length buf in@\n\
         if off < 0 || len < 0 || off > length - len then@\n\
         %s@\n\
         else if len = length - off then@\n\
         match %s buf ~off%s with Error e -> e | Ok () -> no_error ()@\n\
         else@\n\
         match %s (Bytes.sub buf off len) ~off:0%s with@\n\
         | Error e -> { e with Wire_runtime.Error.at = e.Wire_runtime.Error.at \
         + off }@\n\
         | Ok () -> no_error ()@\n\
         @\n\
         let[@inline] check ?len (buf : bytes) ~off%s =@\n\
         %slet len = match len with Some len -> len | None -> Bytes.length buf \
         - off in@\n\
         let c = check' buf (Bytes.length buf) ~off ~len%s in@\n\
         if c >= 0 then Ok { buf; off = c%s%s } else Error (refused buf off \
         len%s)@\n\
         @\n"
        "[@inline never]" args
        (eof ~expected:"(if len < 0 then min_size else len)"
           ~got:"(if off < 0 then 0 else max 0 (length - off))")
        validate args validate args (V.inputs_public r) (V.inputs_convert r)
        args
        (if Wire_gen.Records.carries_stop t r then "; stop = c + len" else "")
        (V.inputs_fields r) args
