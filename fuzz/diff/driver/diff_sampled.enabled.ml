let enabled = true

let oracle label =
  match List.assoc_opt label Diff_sampled_c.Sampled_oracle_index.covered with
  | Some (fields, scan, standalone) ->
      Some (Diff_codecs.c_oracle fields scan standalone)
  | None -> Fuzz_gen.failf "%s: a scanned shape has no EverParse C oracle" label
