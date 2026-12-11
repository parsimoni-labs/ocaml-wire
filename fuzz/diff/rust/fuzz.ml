(** Differential fuzzer: the Rust {!Wire_rust} generates from each codec of
    {!Diff_backend.codecs}, driven and compared with the codec as every other
    form is ({!Diff_backend.Make}). {!Rust_index} lists the module generated for
    each codec, all compiled into one [no_std] static library with overflow
    checks, so arithmetic that would wrap aborts the run. *)

module Fuzz = Diff_backend.Make (Diff_rust.Backend (Rust_index))

let () = Fuzz.run ()
