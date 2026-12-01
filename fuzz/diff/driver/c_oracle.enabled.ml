let enabled = true

let oracle label =
  let fields, scan, standalone =
    List.assoc label Diff_scan_c.Scan_oracle_index.covered
  in
  Diff_codecs.c_oracle fields scan standalone
