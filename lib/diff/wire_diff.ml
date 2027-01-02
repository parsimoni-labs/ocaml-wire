type 'r harness =
  | Harness : {
      name : string;
      codec : 'r Wire.Codec.t;
      ocaml_read : string -> 'a option;
      read : string -> 'a option;
      write : 'a -> string option;
      project : 'r -> 'a;
      equal : 'a -> 'a -> bool;
    }
      -> 'r harness

type outcome =
  | Match
  | Both_failed
  | Value_mismatch of string
  | Only_c_ok of string
  | Only_ocaml_ok of string

let harness_min_size (Harness h) = Wire.Codec.min_size h.codec
let string_of_record codec v = Wire.Codec.to_string codec v

let record_of_string codec s =
  Wire.Codec.decode codec (Bytes.of_string s) ~off:0

let default_ocaml_read codec project buf =
  let buf_too_short = String.length buf < Wire.Codec.min_size codec in
  if String.length buf = 0 || buf_too_short then None
  else
    match record_of_string codec buf with
    | Ok r -> Some (project r)
    | Error _ -> None

let harness ~name ~codec ~read ~write ~project ~equal ?ocaml_read () =
  let ocaml_read =
    match ocaml_read with
    | Some read -> read
    | None -> default_ocaml_read codec project
  in
  Harness { name; codec; ocaml_read; read; write; project; equal }

let read_test (Harness h) buf =
  let c_result = h.read buf in
  let ocaml_result = h.ocaml_read buf in
  match (c_result, ocaml_result) with
  | Some c_value, Some ocaml_value ->
      if h.equal c_value ocaml_value then Match
      else Value_mismatch "values differ"
  | None, None -> Both_failed
  | Some _, None -> Only_c_ok "OCaml decode returned empty"
  | None, Some _ -> Only_ocaml_ok "External read failed"

let write_test (Harness h) value =
  let projected = h.project value in
  match h.write projected with
  | Some c_bytes -> (
      match h.ocaml_read c_bytes with
      | Some ocaml_value ->
          if h.equal projected ocaml_value then Match
          else Value_mismatch "values differ after external write"
      | None -> Only_c_ok "OCaml rejected external bytes")
  | None -> Only_ocaml_ok "External write failed"

let check_after_external_write ~ocaml_read ~equal c_value c_bytes =
  match ocaml_read c_bytes with
  | Some final ->
      if equal c_value final then Match
      else Value_mismatch "values differ after full roundtrip"
  | None -> Only_c_ok "OCaml rejected external bytes"

let roundtrip_after_external_read ~write ~ocaml_read ~equal c_value =
  match write c_value with
  | None -> Only_ocaml_ok "External write failed"
  | Some c_bytes ->
      check_after_external_write ~ocaml_read ~equal c_value c_bytes

let roundtrip_test (Harness h) value =
  let ocaml_bytes = string_of_record h.codec value in
  match (h.read ocaml_bytes, h.ocaml_read ocaml_bytes) with
  | None, Some _ -> Only_ocaml_ok "External read failed on OCaml-encoded bytes"
  | Some _, None -> Only_c_ok "OCaml rejected OCaml-encoded bytes"
  | None, None -> Both_failed
  | Some c_value, Some ocaml_value ->
      if not (h.equal c_value ocaml_value) then
        Value_mismatch "values differ during external read"
      else
        roundtrip_after_external_read ~write:h.write ~ocaml_read:h.ocaml_read
          ~equal:h.equal c_value

type t = {
  name : string;
  min_size : int;
  read : string -> outcome;
  write : string -> outcome;
  roundtrip : string -> outcome;
}

let name t = t.name
let read t = t.read
let write t = t.write
let roundtrip t = t.roundtrip
let pp ppf t = Fmt.pf ppf "%s(%d bytes)" t.name t.min_size

let make ~name ~codec ~read ~write ~project ~equal ?ocaml_read () =
  let h = harness ~name ~codec ~read ~write ~project ~equal ?ocaml_read () in
  let ws = harness_min_size h in
  let codec_inner = match h with Harness h -> h.codec in
  let decode_value buf =
    let padded =
      if String.length buf >= ws then String.sub buf 0 ws
      else
        let b = Bytes.make ws '\000' in
        Bytes.blit_string buf 0 b 0 (String.length buf);
        Bytes.to_string b
    in
    if String.length padded = 0 then None
    else
      match record_of_string codec_inner padded with
      | Ok r -> Some r
      | Error _ -> None
  in
  {
    name = (match h with Harness h -> h.name);
    min_size = ws;
    read = (fun buf -> read_test h buf);
    write =
      (fun buf ->
        match decode_value buf with
        | Some v -> write_test h v
        | None -> Both_failed);
    roundtrip =
      (fun buf ->
        match decode_value buf with
        | Some v -> roundtrip_test h v
        | None -> Both_failed);
  }

let min_size t = t.min_size
