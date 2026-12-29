R = QQ[x,y]
S = QQ[e,f,SkewCommutative=>true]
T = QQ[a,d,WeylAlgebra=>{a=>d}]
Q = R/(x-y)
use R
scan({id_R,id_S,id_T,id_Q,map(Q,R)},p -> assert isWellDefined p)
scan({map(R,S,{x,y}), map(S,R,{e,f}), map(T,R,{a,d}), map(R,T,{x,y}), map(R,Q,{x,y})},p -> (
    assert not isWellDefined p;
    assert not isWellDefined map((target p)^1,(source p)^1,p,{{1_(target p)}})))
assert isWellDefined map(R,Q,{x,x})
assert isWellDefined map(S,R,{e,0_S})
assert isWellDefined map(T,T,{a,d+a})
K = GF(9)
A = K[t]
assert isWellDefined map(A,A,{t,promote(K_0^3,A)})
assert not isWellDefined map(A,A,{t,0_A})
assert not isWellDefined map((ZZ/3)[v],(ZZ/5)[w],{v})
assert not isWellDefined map((ZZ/3)[v],QQ[w],{v})

-- Exterior parity is independent of the assigned degrees. The middle term
-- in the second example has even parity despite both endpoints being odd.
E = QQ[r,s,h,k,Degrees=>{2,1,2,1},SkewCommutative=>true]
assert isWellDefined map(E,E,{r+s*h*k,s,h,k})
assert not isWellDefined map(E,E,{r+s*h+r*s*h,0_E,0_E,0_E})
-- Even products may satisfy all relations or just the square relations.
assert isWellDefined map(E,E,{r*s,s*h,0_E,0_E})
assert not isWellDefined map(E,E,{r*s,h*k,0_E,0_E})
U = E/(r*s)
assert not isWellDefined map(U,U,{U_0,U_2,U_1,U_3})

V = QQ[z_0..z_23,SkewCommutative=>true]
assert isWellDefined map(V,V,apply(24,i -> V_i+V_((i+1)%24)))
