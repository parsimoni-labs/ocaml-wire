# mutates: Plan.Frames.fst
# fails: Plan.Frames.fst
#
# Not a past defect: the back-to-back loop of Scan_module.pp_back with the
# records left after its iterations walked from one record past where they
# stopped, so the first of them is never walked.
s|^  chunks 0 lastk s k `List.Tot.append` cursor (chunk_end 0 lastk s k) (whole - s) s$|  chunks 0 lastk s k `List.Tot.append` cursor (chunk_end 0 lastk s k + s) (whole - s) s|
