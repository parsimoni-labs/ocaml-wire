# mutates: Plan.Expr.fst
# fails: Plan.Expr.fst
#
# Not a past defect: the range of a quotient with each end of the dividend
# divided by the same end of the divisor. A quotient shrinks as its divisor
# grows, so [255 / 1] is past [255 / 256], and a span of that size left to
# the next check on that range would be bound to a wrong one.
s|then both (lo / hi') (hi / lo')|then both (lo / lo') (hi / hi')|
