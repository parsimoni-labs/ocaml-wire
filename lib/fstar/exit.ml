(* What the loops answer with a visitor that stops: laws on a predicate
   [stopped] of the accumulator, under which a loop stops exactly where the
   search of a refused window finds one. *)

let args tys = List.mapi (fun i _ -> Fmt.str "x%d" i) tys
let applied tys = String.concat "" (List.map (fun x -> " " ^ x) (args tys))

let binders tys =
  String.concat ""
    (List.map2 (fun x t -> Fmt.str " (%s:%s)" x t) (args tys) tys)

let laws tys =
  Fmt.str
    {|(* What a visitor that stops keeps: [invalid] stops, a stopped accumulator
   is answered as it is, and [valid] stops none. *)
let laws (stopped:S.t -> bool) : Type0 =
  (forall (a:S.t). {:pattern (S.invalid a)}
     stopped (S.invalid a) /\ (stopped a ==> S.invalid a == a)) /\
  (forall (a:S.t)%s. {:pattern (S.valid a%s)}
     (stopped a ==> S.valid a%s == a) /\
     (not (stopped a) ==> not (stopped (S.valid a%s))))

|}
    (binders tys) (applied tys) (applied tys) (applied tys)

(* The reading of the bytes [s] handed to the visitor, and whether it
   accepts them. *)
let read = "Flat.flat (fun () -> S.invalid acc) (SP.visit acc) s"

let accepts tys =
  let xs = match tys with [] -> "()" | tys -> String.concat " " (args tys) in
  Fmt.str "Flat.flat (fun () -> false) (fun %s -> true) s" xs

let frame tys =
  let ok = accepts tys in
  let by extra =
    Fmt.str
      "by (T.norm [delta_only [`%%Flat.flat; `%%SP.visit%s]; zeta; iota; \
       primops]; T.smt ())"
      extra
  in
  Fmt.str
    {|#push-options "--z3rlimit 100 --fuel 1 --ifuel 1"
(* The visitor on the bytes of a window: [invalid] of the accumulator where
   the reading refuses them, the accumulator where it is stopped, and none
   stopped otherwise. *)
let flat_exit (stopped:S.t -> bool) (acc:S.t) (s:bytes)
  : Lemma (requires laws stopped)
          (ensures (not (%s) ==> %s == S.invalid acc) /\
                   (stopped acc ==> %s == acc) /\
                   ((%s) /\ not (stopped acc) ==> not (stopped (%s))))
  = assert (not (%s) ==> %s == S.invalid acc)
      %s;
    assert (laws stopped ==> stopped acc ==> %s == acc)
      %s;
    assert (laws stopped ==> (%s) ==> not (stopped acc) ==> not (stopped (%s)))
      %s
#pop-options

#push-options "--z3rlimit 50 --fuel 0 --ifuel 1"
(* The walk of a window: [invalid] of the accumulator where [window_ok]
   refuses the window, the accumulator where it is stopped, and none stopped
   otherwise. *)
let frame_exit (stopped:S.t -> bool) (buf:P.buf) (acc:S.t) (off len:P.int)
  : Lemma (requires laws stopped)
          (ensures (not (window_ok buf off len) ==> F.frame buf acc off len == S.invalid acc) /\
                   (stopped acc ==> F.frame buf acc off len == acc) /\
                   (window_ok buf off len /\ not (stopped acc) ==>
                    not (stopped (F.frame buf acc off len))))
  = SP.fold_step_within_is_3d buf (P.length buf) off len acc;
    CP.window_ok_is_3d buf off len;
    if off < 0 || len < 0 || off + len > P.length buf then ()
    else begin
      Flat.flat_is_3d (fun () -> S.invalid acc) (SP.visit acc) (Seq.slice buf off (off + len));
      flat_exit stopped acc (Seq.slice buf off (off + len))
    end
#pop-options

|}
    ok read read ok read ok read (by "") read (by "; `%laws") ok read
    (by "; `%laws")

let slots =
  {|#push-options "--z3rlimit 50 --fuel 2 --ifuel 1"
(* A stopped accumulator is what the fold over slots answers. *)
let rec slots_kept (stopped:S.t -> bool) (buf:P.buf) (stride:pos) (stop cursor:int) (acc:S.t)
  : Lemma (requires laws stopped /\ stopped acc)
          (ensures F.slots buf stride stop cursor acc == acc)
          (decreases ((if cursor + stride <= stop then stop - cursor else 0) <: nat))
  = if 0 <= cursor && cursor + stride <= stop && stop <= P.length buf then begin
      frame_exit stopped buf acc cursor stride;
      slots_kept stopped buf stride stop (cursor + stride) (F.frame buf acc cursor stride)
    end
    else ()

let rec first_refused_slot_ge (buf:P.buf) (stride:P.int) (cursor:int)
  : Lemma (ensures first_refused_slot buf stride cursor >= cursor)
          (decreases ((if stride >= 1 && cursor <= P.length buf - stride then P.length buf - cursor else 0) <: nat))
  = if stride >= 1 && P.fits cursor && cursor <= P.length buf - stride && window_ok buf cursor stride
    then first_refused_slot_ge buf stride (cursor + stride)
    else ()

(* The fold over slots stops exactly where a slot that ends by [stop] is
   refused, and then answers [invalid] of the fold of the slots before the
   first one refused. *)
let rec slots_exit (stopped:S.t -> bool) (buf:P.buf) (stride:P.int{stride >= 1})
    (stop:int{stop <= P.length buf}) (cursor:int{0 <= cursor}) (acc:S.t)
  : Lemma (requires laws stopped /\ not (stopped acc))
          (ensures (let at = first_refused_slot buf stride cursor in
                    let r = F.slots buf stride stop cursor acc in
                    (stopped r <==> at + stride <= stop) /\
                    (stopped r ==> r == S.invalid (F.slots buf stride at cursor acc))))
          (decreases ((if cursor + stride <= stop then stop - cursor else 0) <: nat))
  = if cursor + stride <= stop then begin
      let next = F.frame buf acc cursor stride in
      frame_exit stopped buf acc cursor stride;
      if window_ok buf cursor stride then begin
        first_refused_slot_ge buf stride (cursor + stride);
        slots_exit stopped buf stride stop (cursor + stride) next
      end
      else slots_kept stopped buf stride stop (cursor + stride) next
    end
    else first_refused_slot_ge buf stride cursor
#pop-options

|}

let stride_exit ~error step =
  let error = if error then " /\\ F.slot_error_pre buf off stride" else "" in
  Fmt.str
    {|(* The loop over slots stops exactly where a slot is refused: it then
   answers [invalid] of the fold of the slots before the first one refused,
   which the search of a refused slot finds. *)
let %s_frames_exit (stopped:S.t -> bool) (buf:P.buf) (off len stride:P.int) (init:S.t)
  : Lemma (requires laws stopped /\ not (stopped init) /\
                    %s_frames_pre buf off len stride init)
          (ensures (let r = %s_frames buf off len stride init in
                    let at = first_refused_slot buf stride off in
                    (stopped r <==> at + stride <= off + len) /\
                    (stopped r ==> r == S.invalid (F.slots buf stride at off init)%s)))
  = F.%s_frames_is_3d buf off len stride init;
    slots_exit stopped buf stride (off + len) off init

|}
    step step step error step

let back_exit ~error (loop, size) =
  let error =
    if error then Fmt.str " /\\ F.slot_error_pre buf 0 %d" size else ""
  in
  Fmt.str
    {|(* The loop over records back to back stops exactly where a record is
   refused: it then answers [invalid] of the fold of the records before the
   first one refused, which the search of a refused slot finds. *)
let %s_exit (stopped:S.t -> bool) (buf:P.buf)
    (whole:P.int{0 <= whole /\ whole <= P.length buf}) (init:S.t)
  : Lemma (requires laws stopped /\ not (stopped init))
          (ensures (let r = %s buf whole init in
                    let at = first_refused_slot buf %d 0 in
                    (stopped r <==> at + %d <= whole) /\
                    (stopped r ==> r == S.invalid (F.slots buf %d at 0 init)%s)))
  = F.%s_is_3d buf whole init;
    slots_exit stopped buf %d whole 0 init

|}
    loop loop size size size error loop size

let frames =
  {|#push-options "--z3rlimit 50 --fuel 2 --ifuel 1"
(* A stopped accumulator is what the fold over the frames of an index
   answers. *)
let rec frames_kept (stopped:S.t -> bool) (buf:P.buf) (offs lens:P.array) (i:int) (acc:S.t)
  : Lemma (requires laws stopped /\ stopped acc)
          (ensures F.frames buf offs lens i acc == acc)
          (decreases ((if 0 <= i && i < P.array_length offs then P.array_length offs - i else 0) <: nat))
  = if 0 <= i && i < P.array_length offs && P.array_length offs <= P.array_length lens then begin
      frame_exit stopped buf acc (P.unsafe_get offs i) (P.unsafe_get lens i);
      frames_kept stopped buf offs lens (i + 1)
        (F.frame buf acc (P.unsafe_get offs i) (P.unsafe_get lens i))
    end
    else ()

(* The fold over the frames of an index stops exactly where one is refused. *)
let rec frames_exit (stopped:S.t -> bool) (buf:P.buf) (offs:P.array)
    (lens:P.array{P.array_length offs <= P.array_length lens}) (i:int{0 <= i}) (acc:S.t)
  : Lemma (requires laws stopped /\ not (stopped acc))
          (ensures (stopped (F.frames buf offs lens i acc) <==>
                    first_refused_frame buf offs lens (P.array_length offs) i < P.array_length offs))
          (decreases ((if i < P.array_length offs then P.array_length offs - i else 0) <: nat))
  = if i < P.array_length offs then begin
      let off = P.unsafe_get offs i in
      let len = P.unsafe_get lens i in
      frame_exit stopped buf acc off len;
      if window_ok buf off len
      then frames_exit stopped buf offs lens (i + 1) (F.frame buf acc off len)
      else frames_kept stopped buf offs lens (i + 1) (F.frame buf acc off len)
    end
    else ()
#pop-options

|}

let index_exit ~error step =
  let error =
    if error then
      " /\\\n\
      \                    (stopped r ==> F.frame_error_pre buf offs lens)"
    else ""
  in
  Fmt.str
    {|(* The loop over an index stops exactly where a frame is refused, which the
   search of a refused frame finds. *)
let %s_index_exit (stopped:S.t -> bool) (buf:P.buf) (offs lens:P.array) (init:S.t)
  : Lemma (requires laws stopped /\ not (stopped init) /\ %s_index_pre buf offs lens init)
          (ensures (let r = %s_index buf offs lens init in
                    (stopped r <==>
                     first_refused_frame buf offs lens (P.array_length offs) 0 < P.array_length offs)%s))
  = F.%s_index_is_3d buf offs lens init;
    frames_exit stopped buf offs lens 0 init
|}
    step step step error step

(* The loops over slots and the loop over an index a theorem is stated of,
   and whether the function that finds the error of each is printed. *)
let stated ~ox fns =
  let (l : Slots.loops) = Slots.loops ~ox fns in
  let slot_error = Hashtbl.mem fns "slot_error_pre" in
  let frame_error = Hashtbl.mem fns "frame_error_pre" in
  let stride = if l.slot_search then l.stride else None in
  let back = if l.slot_search then l.back else None in
  let index = if l.frame_search then l.index else None in
  (stride, back, index, slot_error, frame_error)

let members ~ox fns =
  let stride, back, index, slot_error, frame_error = stated ~ox fns in
  let over_slots =
    Option.to_list (Option.map (fun step -> step ^ "_frames") stride)
    @ Option.to_list (Option.map fst back)
  in
  over_slots
  @ (if slot_error && over_slots <> [] then [ "slot_error" ] else [])
  @
  match index with
  | Some step ->
      (step ^ "_index") :: (if frame_error then [ "frame_error" ] else [])
  | None -> []

let text ~ox ~tys fns =
  let stride, back, index, slot_error, frame_error = stated ~ox fns in
  let over_slots =
    Option.to_list (Option.map (stride_exit ~error:slot_error) stride)
    @ Option.to_list (Option.map (back_exit ~error:slot_error) back)
  in
  let over_index =
    match index with
    | Some step -> [ frames; index_exit ~error:frame_error step ]
    | None -> []
  in
  match (over_slots, over_index) with
  | [], [] -> None
  | _ ->
      Some
        (String.concat ""
           (laws tys :: frame tys
            :: (if over_slots = [] then [] else [ slots ])
           @ over_slots @ over_index))

(* What [fold] answers with no [~invalid]: the fold of every record where the
   search finds none refused, and otherwise an error with [invalid] of the
   fold of the records before the first one refused. *)
let fold_slots ~step fold =
  Fmt.str
    {|let %s_slots_exit (stopped:S.t -> bool) (stride:P.int{stride >= 1}) (buf:P.buf) (init:S.t)
  : Lemma (requires laws stopped /\ not (stopped init) /\
                    %s_pre (Some stride) None None None buf init)
          (ensures (let len = R.tdiv (P.length buf) stride * stride in
                    let at = first_refused_slot buf stride 0 in
                    match %s stopped (Some stride) None None None buf init with
                    | R.Ok r -> at + stride > len /\ r == F.slots buf stride len 0 init
                    | R.Error (_, r) ->
                        at + stride <= len /\ r == S.invalid (F.slots buf stride at 0 init)))
  = let len = P.mul (R.div (P.length buf) stride) stride in
    %s_frames_exit stopped buf 0 len stride init;
    F.%s_frames_is_3d buf 0 len stride init

|}
    fold fold fold step step

let fold_index ~step fold =
  Fmt.str
    {|let %s_index_exit (stopped:S.t -> bool) (offs lens:P.array) (buf:P.buf) (init:S.t)
  : Lemma (requires laws stopped /\ not (stopped init) /\
                    %s_pre None (Some offs) (Some lens) None buf init)
          (ensures (let n = P.array_length offs in
                    let at = first_refused_frame buf offs lens n 0 in
                    match %s stopped None (Some offs) (Some lens) None buf init with
                    | R.Ok r -> at >= n /\ r == F.frames buf offs lens 0 init
                    | R.Error _ -> at < n))
  = %s_index_exit stopped buf offs lens init;
    F.%s_index_is_3d buf offs lens init

|}
    fold fold fold step step

(* Records back to back: an error too where bytes are left after the last
   whole record, then with the fold of every record. *)
let fold_back ~pre (loop, size) fold =
  let pre =
    if pre then Fmt.str " /\\ %s_pre None None None None buf init" fold else ""
  in
  Fmt.str
    {|let %s_back_exit (stopped:S.t -> bool) (buf:P.buf) (init:S.t)
  : Lemma (requires laws stopped /\ not (stopped init)%s)
          (ensures (let whole = R.tdiv (P.length buf) %d * %d in
                    let at = first_refused_slot buf %d 0 in
                    match %s stopped None None None None buf init with
                    | R.Ok r ->
                        at + %d > whole /\ whole == P.length buf /\
                        r == F.slots buf %d whole 0 init
                    | R.Error (_, r) ->
                        if at + %d <= whole then r == S.invalid (F.slots buf %d at 0 init)
                        else whole <> P.length buf /\ r == F.slots buf %d whole 0 init))
  = let whole = P.mul (R.div (P.length buf) %d) %d in
    %s_exit stopped buf whole init;
    F.%s_is_3d buf whole init

|}
    fold pre size size size fold size size size size size size size loop loop

let is_fold (f : Wire_gen.Ir.fn) =
  match List.map (fun (_, (v : Wire_gen.Ir.var)) -> v.ty) f.params with
  | [
   Option (Rep Int);
   Option (Array _);
   Option (Array _);
   Option (Fun _);
   Window;
   Poly _;
   Fun _;
  ] ->
      true
  | _ -> false

let fold ~ox ~callees fns (f : Wire_gen.Ir.fn) =
  let stride, back, index, _, _ = stated ~ox fns in
  if not (is_fold f) then ""
  else
    let calls g = List.mem g callees in
    let pre = Hashtbl.mem fns (f.name ^ "_pre") in
    String.concat ""
      ([ "#push-options \"--z3rlimit 50 --fuel 0 --ifuel 1\"\n" ]
      @ (match stride with
        | Some step when pre && calls (step ^ "_frames") ->
            [ fold_slots ~step f.name ]
        | _ -> [])
      @ (match index with
        | Some step when pre && calls (step ^ "_index") ->
            [ fold_index ~step f.name ]
        | _ -> [])
      @ (match back with
        | Some (loop, size) when calls loop ->
            [ fold_back ~pre (loop, size) f.name ]
        | _ -> [])
      @ [ "#pop-options\n" ])
