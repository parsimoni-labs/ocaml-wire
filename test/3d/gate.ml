(* A case that runs EverParse's 3D compiler is slow, so it runs only with
   [BUILD_EVERPARSE=1], as the other EverParse suites do. It is skipped
   otherwise, never reported as passed. *)
let needs_3d_exe () =
  if Sys.getenv_opt "BUILD_EVERPARSE" <> Some "1" then Alcotest.skip ()
  else if Option.is_none (Wire_3d.tool ()) then
    Alcotest.fail
      "BUILD_EVERPARSE=1 but no 3d.exe in PATH or ~/.local/everparse/bin"
