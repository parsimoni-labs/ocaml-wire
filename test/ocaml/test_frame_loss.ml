(* The reduction bench/apps declares, [frame_loss] of the TM frames, against
   [View.reduce]: on the frames bench/gateway generates, in their slots and
   back to back, whole, cut short and with a frame count that jumps. *)

open Wire

let error = Alcotest.testable Error.pp Error.equal
let result = Alcotest.(result int (pair error int))
let size = Gateway_workload.cadu_size

let buffers () =
  let frames, _ = Gateway_workload.generate_frames 2100 in
  (* A master channel frame count that jumps by 7. *)
  let lost = Bytes.copy frames in
  let mc = (size * 1500) + 2 in
  Bytes.set_uint8 lost mc ((Bytes.get_uint8 lost mc + 7) land 0xFF);
  [
    frames;
    Bytes.sub frames 0 (size * 17);
    Bytes.sub frames 0 ((size * 33) + 7);
    lost;
    Bytes.empty;
  ]

let test_slots () =
  List.iter
    (fun buf ->
      List.iter
        (fun stride ->
          Alcotest.check result
            (Fmt.str "%d bytes, slots of %d" (Bytes.length buf) stride)
            (View.reduce ~stride Space.tm_frame_codec Space.frame_loss buf)
            (G_tm_frame.frame_loss ~stride buf))
        [ size; size + 1 ])
    (buffers ())

let test_back_to_back () =
  let hdr = Codec.min_size Space.tm_frame_codec in
  List.iter
    (fun buf ->
      (* The headers alone, back to back. *)
      let n = Bytes.length buf / size in
      let heads = Bytes.create (n * hdr) in
      for i = 0 to n - 1 do
        Bytes.blit buf (i * size) heads (i * hdr) hdr
      done;
      Alcotest.check result (Fmt.str "%d headers" n)
        (View.reduce Space.tm_frame_codec Space.frame_loss heads)
        (G_tm_frame.frame_loss heads))
    (buffers ())

let suite =
  ( "frame_loss",
    [
      Alcotest.test_case "slots" `Quick test_slots;
      Alcotest.test_case "back to back" `Quick test_back_to_back;
    ] )
