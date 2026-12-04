(* The comparison of a fold or a reduction of today's module with the next
   one's, on the same inputs: records back to back, slots of many strides,
   with and without [invalid], and indexes of frames in and out of the
   buffer. The records are bytes drawn from a few values a header holds
   often, mutated, and kept where today's module accepts them as one record,
   so that the loops walk accepted records as well as refused ones. *)

type 'x run = {
  run :
    ?stride:int ->
    ?offs:int array ->
    ?lens:int array ->
    ?invalid:('x option list -> 'x option list) ->
    bytes ->
    ('x option list, Wire_runtime.Error.t * 'x option list) result;
}

let trials = 300
let compared = ref 0

let fail fmt =
  Fmt.kstr
    (fun s ->
      Fmt.epr "test/gen/loops: %s@." s;
      exit 1)
    fmt

(* [f ()], or the message of the [Invalid_argument] it raises. *)
let catch f =
  match f () with v -> Ok v | exception Invalid_argument m -> Error m

let same ~name ~what buf a b =
  incr compared;
  if compare a b <> 0 then
    fail "%s: %s differ on %d bytes %S" name what (Bytes.length buf)
      (Bytes.to_string buf)

(* {1 Inputs} *)

let common =
  [| 1; 2; 4; 5; 6; 8; 0x11; 0x40; 0x45; 0x60; 0x86; 0xdd; 0x80; 0xff |]

let byte rng =
  match Random.State.int rng 10 with
  | 0 | 1 | 2 | 3 -> 0
  | 4 | 5 -> Random.State.int rng 256
  | _ -> common.(Random.State.int rng (Array.length common))

let random rng n = Bytes.init n (fun _ -> Char.chr (byte rng))

let mutate rng r =
  let r = Bytes.copy r in
  if Bytes.length r > 0 then
    for _ = 0 to Random.State.int rng 3 do
      Bytes.set r (Random.State.int rng (Bytes.length r)) (Char.chr (byte rng))
    done;
  r

(* Up to 64 records [accepts] accepts, of [sizes] bytes or mutated from
   one found before. *)
let records rng ~sizes ~accepts =
  let pool = ref [] and n = ref 0 in
  let tries = ref 0 in
  while !n < 64 && !tries < 20_000 do
    incr tries;
    let r =
      if !n > 0 && Random.State.bool rng then
        mutate rng (List.nth !pool (Random.State.int rng !n))
      else random rng (sizes rng)
    in
    if accepts r then begin
      pool := r :: !pool;
      incr n
    end
  done;
  Array.of_list !pool

let pick rng pool = pool.(Random.State.int rng (Array.length pool))

(* Records of [pool] back to back, now and then a random one, and now and
   then bytes left over. *)
let back_to_back rng pool ~min_size =
  let b = Buffer.create 256 in
  for _ = 1 to Random.State.int rng 12 do
    if Array.length pool > 0 && Random.State.int rng 8 > 0 then
      Buffer.add_bytes b (pick rng pool)
    else Buffer.add_bytes b (random rng (min_size + Random.State.int rng 8))
  done;
  if Random.State.int rng 4 = 0 then
    Buffer.add_bytes b (random rng (Random.State.int rng (min_size + 2)));
  Buffer.to_bytes b

(* [n] slots of [stride] bytes, each a record of [pool] cut or padded to
   it, or random bytes, and now and then bytes left over. *)
let slots rng pool ~stride =
  let n = Random.State.int rng 14 in
  let b = Bytes.make ((n * stride) + Random.State.int rng 3) '\000' in
  for i = 0 to n - 1 do
    let r =
      if Array.length pool > 0 && Random.State.int rng 6 > 0 then pick rng pool
      else random rng stride
    in
    Bytes.blit r 0 b (i * stride) (min stride (Bytes.length r))
  done;
  b

let strides rng ~min_size =
  List.sort_uniq compare
    [
      1;
      max 1 (min_size - 1);
      max 1 min_size;
      min_size + 1;
      min_size + 7;
      (2 * min_size) + 3;
      1 + Random.State.int rng 96;
    ]

(* An index of [buf]: frames of records, and frames that leave it. *)
let index rng buf pool =
  let len = Bytes.length buf in
  let n = Random.State.int rng 11 in
  let frame _ =
    match Random.State.int rng 8 with
    | 0 -> (Random.State.int rng (len + 4) - 2, Random.State.int rng 40 - 4)
    | 1 -> (-1 - Random.State.int rng 3, Random.State.int rng 20)
    | 2 -> (len, Random.State.int rng 3)
    | _ when Array.length pool > 0 && len > 0 ->
        let r = Bytes.length (pick rng pool) in
        let off = Random.State.int rng len in
        (off, min r (len - off) + Random.State.int rng 2)
    | _ -> (0, len)
  in
  let frames = Array.init n frame in
  (Array.map fst frames, Array.map snd frames)

(* A buffer of [pool]'s records, written at the offsets an index gives. *)
let indexed rng pool ~min_size =
  let buf = back_to_back rng pool ~min_size in
  let offs, lens = index rng buf pool in
  (buf, offs, lens)

(* {1 Folds} *)

type 'e iter = {
  iter :
    ?stride:int ->
    ?offs:int array ->
    ?lens:int array ->
    ?invalid:(unit -> unit) ->
    bytes ->
    'e;
}

(* No record of more than [cap] bytes is drawn: a record a codec sizes
   beyond the buffers a test holds is only refused. *)
let cap = 512

let fold ~name ~min_size ~accepts ~today ~next ~(iter_today : _ iter)
    ~(iter_next : _ iter) =
  let min_size = min cap min_size in
  let rng = Random.State.make [| 0x5eed; Hashtbl.hash name |] in
  let sizes rng = min_size + Random.State.int rng 48 in
  let pool = records rng ~sizes ~accepts in
  let invalid acc = None :: acc in
  let skip () = () in
  let accepted = ref 0 in
  let count = function
    | Ok (Ok l) | Ok (Error (_, l)) ->
        accepted := !accepted + List.length (List.filter Option.is_some l)
    | Error _ -> ()
  in
  let both what buf a b =
    let a = catch a and b = catch b in
    count a;
    same ~name ~what buf a b
  in
  let iters what buf a b = same ~name ~what buf (catch a) (catch b) in
  for _ = 1 to trials do
    let buf = back_to_back rng pool ~min_size in
    both "back to back" buf (fun () -> today.run buf) (fun () -> next.run buf);
    iters "iter back to back" buf
      (fun () ->
        iter_today.iter ?stride:None ?offs:None ?lens:None ?invalid:None buf)
      (fun () ->
        iter_next.iter ?stride:None ?offs:None ?lens:None ?invalid:None buf);
    both "back to back, invalid" buf
      (fun () -> today.run ~invalid buf)
      (fun () -> next.run ~invalid buf);
    List.iter
      (fun stride ->
        let buf = slots rng pool ~stride in
        let what = Fmt.str "slots of %d" stride in
        both what buf
          (fun () -> today.run ~stride buf)
          (fun () -> next.run ~stride buf);
        both (what ^ ", invalid") buf
          (fun () -> today.run ~stride ~invalid buf)
          (fun () -> next.run ~stride ~invalid buf);
        iters ("iter " ^ what) buf
          (fun () ->
            iter_today.iter ~stride ?offs:None ?lens:None ~invalid:skip buf)
          (fun () ->
            iter_next.iter ~stride ?offs:None ?lens:None ~invalid:skip buf))
      (0 :: strides rng ~min_size);
    let buf, offs, lens = indexed rng pool ~min_size in
    both "index" buf
      (fun () -> today.run ~offs ~lens buf)
      (fun () -> next.run ~offs ~lens buf);
    both "index, invalid" buf
      (fun () -> today.run ~offs ~lens ~invalid buf)
      (fun () -> next.run ~offs ~lens ~invalid buf);
    iters "iter index" buf
      (fun () -> iter_today.iter ?stride:None ~offs ~lens ~invalid:skip buf)
      (fun () -> iter_next.iter ?stride:None ~offs ~lens ~invalid:skip buf);
    let short = Array.sub lens 0 (max 0 (Array.length lens - 1)) in
    both "index, lens shorter" buf
      (fun () -> today.run ~offs ~lens:short ~invalid buf)
      (fun () -> next.run ~offs ~lens:short ~invalid buf)
  done;
  Fmt.pr "%s: %d records, %d accepted@." name (Array.length pool) !accepted

(* {1 Reductions} *)

type 'r reduce = {
  reduce : ?stride:int -> ?offs:int array -> ?lens:int array -> bytes -> 'r;
}

let reduce ~name ~min_size ~accepts ~(today : _ reduce) ~(next : _ reduce) =
  let rng = Random.State.make [| 0x5eed; Hashtbl.hash name |] in
  let pool = records rng ~sizes:(fun _ -> min_size) ~accepts in
  let min_size = min cap min_size in
  let both what buf a b = same ~name ~what buf (catch a) (catch b) in
  for _ = 1 to trials do
    let buf = back_to_back rng pool ~min_size in
    both "back to back" buf
      (fun () -> today.reduce ?stride:None ?offs:None ?lens:None buf)
      (fun () -> next.reduce ?stride:None ?offs:None ?lens:None buf);
    List.iter
      (fun stride ->
        let buf = slots rng pool ~stride in
        both
          (Fmt.str "slots of %d" stride)
          buf
          (fun () -> today.reduce ~stride ?offs:None ?lens:None buf)
          (fun () -> next.reduce ~stride ?offs:None ?lens:None buf))
      (0 :: strides rng ~min_size);
    let buf, offs, lens = indexed rng pool ~min_size in
    both "index" buf
      (fun () -> today.reduce ?stride:None ~offs ~lens buf)
      (fun () -> next.reduce ?stride:None ~offs ~lens buf)
  done;
  Fmt.pr "%s: %d records@." name (Array.length pool)
