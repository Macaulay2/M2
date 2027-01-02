R = frac(QQ[a])
size a
a  -- crashes on 1.5!!

R = ZZ/101[a..d]
f=1+a+b+c+d
assert(size f == 5)
S = R/a
assert(size promote(f,S) == 4)
