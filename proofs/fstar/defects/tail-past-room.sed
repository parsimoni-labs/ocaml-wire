# mutates: Plan.Scan.fst
# fails: Plan.Scan.fst
#
# Not a past defect: a tail that ends one byte after the first zero byte, so
# takes a byte more than its window has left when that zero is its last.
# The code checks no bound of a tail, so its size must fit.
s/  else if rd a 1 = 0 then Some 1$/  else if rd a 1 = 0 then Some 2/
