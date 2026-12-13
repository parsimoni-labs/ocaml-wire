# mutates: Plan.Expr.fst
# fails: Plan.Expr.fst
#
# Not a past defect: a remainder bounded by its divisor where the divisor
# may be zero. The code then answers 0 (Lower_walk_terms.unsigned_divide), which a divisor in
# [0, 0] would bound by -1.
s|if lo >= 0 \&\& lo' > 0 then both 0 (if hi < hi' - 1|if lo >= 0 \&\& lo' >= 0 then both 0 (if hi < hi' - 1|
