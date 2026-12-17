# mutates: Plan.Scan.fst
# fails: Plan.Proof.fst
#
# Not a past defect: a span's bound left to a tail after it, as if
# Lower_walk.checks_next answered true for one. A tail checks no bound: past
# the window, the room it scans is negative.
s/  | Span _ _ _ :: _ | Region _ _ _ _ _ :: _ -> true/  | Span _ _ _ :: _ | Region _ _ _ _ _ :: _ | Tail _ _ _ _ :: _ -> true/
