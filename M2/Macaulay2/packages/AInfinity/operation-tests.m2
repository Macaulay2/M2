TEST ///
-- All seven positive terms are the same free module. Both higher
-- products land in degree seven, which never appears among their inputs.
Q = QQ[w]; F = Q^1
ops = hashTable{{1,2,3}=>map(F,F**F**F,1),{1,2,1,1}=>map(F,F**F**F**F,5)}
A = aInfAlg(Q,complex(toList(7:F),Base=>1),ops,map(F,F,0))
assert(isWellDefined A)
V = complex A; m = aInfOperation A
a = (V_1)_0; b = (V_2)_0; c = (V_3)_0; topGenerator = (V_7)_0
assert(class m === AInfOperations)
assert(m_3(a,b,c) == topGenerator and m_3(c,b,a) == 0)
assert(m_3(a,b,c) == aInfOperation(A,{1,2,3})*(a**b**c))
assert(m_3(a+a,w*b,c) == 2*w*topGenerator)
r = 4; f = m_r
assert(f(a,b,a,a) == 5*topGenerator and f(a,b,a,a) == aInfOperation(A,{1,2,1,1})*(a**b**a**a))
assert(m_3(m_2(3,a),b,c) == 3*topGenerator and m_2(m_3(a,b,c),w) == w*topGenerator)
assert(m_2(w,1_Q) == w*(V_0)_0 and m_1(1_Q) == 0)
assert(m_1(m_1(1_Q)) == 0 and m_2(m_1(1_Q),b) == 0*a)
assert(m_3(c,c,c) == 0)
-- The untagged module F occurs in eight degrees, counting the scalars.
assert(try(m_3(F_0,b,c);false) else true)
assert(m_3(1=>F_0,2=>F_0,3=>F_0) == topGenerator)
assert(try(m_3(2=>a,b,c);false) else true)
assert(try(m_1(1=>(Q^2)_0);false) else true)
P = QQ[u]
assert(try(m_2(u,a);false) else true)
assert(try(m_0;false) else true)
assert(try(m_"3";false) else true)
assert(try(m_3(a,b);false) else true)
assert(try(m_1(a,b);false) else true)
assert(try(m_2();false) else true)
-- Known zero above a genuine top is different from missing data.
T = aInfAlg(A,LengthLimit=>6); C = complex T; t = aInfOperation T
assert(try(t_3((C_1)_0,(C_2)_0,(C_3)_0);false) else true)
T = aInfAlg(A,TensorOrder=>3); C = complex T; t = aInfOperation T
assert(t_3((C_1)_0,(C_2)_0,(C_3)_0) == (C_7)_0)
assert(try(t_4((C_1)_0,(C_2)_0,(C_1)_0,(C_1)_0);false) else true)
///

TEST ///
-- Cancelable copies of a labeled module have the same presentation.
-- The inclusion of a summand must still land in its own complex term.
Q = QQ[w]; L = directSum {"e"=>Q^1,"f"=>Q^2}
A = aInfAlg(Q,complex({L,L},Base=>1),hashTable{{2}=>id_L},map(Q^1,L,0))
C = complex A; m = aInfOperation A
assert(indices C_2 === {"e","f"} and components C_2 === components L)
inc = (C_2)_["f"]; v = inc*(source inc)_0
assert(m_1(v) == (C_1)_1 and m_1(m_1(v)) == 0)
assert(try(m_1(L_1);false) else true)
///

TEST ///
-- Nested evaluations in the Koszul algebra have the degree of their
-- exterior product. The two degree-three bracketings agree.
Q = QQ[x,y,z]
A = aInfAlg koszulComplexDGA ideal vars Q
C = complex A; m = aInfOperation A
a = (C_1)_0; b = (C_1)_1; c = (C_1)_2
assert(m_1(a) == x*(C_0)_0 and m_2(m_1(a),b) == x*b)
ab = m_2(a,b); abc = m_2(ab,c)
assert(ab == -m_2(b,a) and abc != 0 and abc == m_2(a,m_2(b,c)))
assert(abc == aInfOperation(A,{2,1})*(ab**c))
assert(m_1(ab) == m_2(m_1(a),b)-m_2(a,m_1(b)))
assert(m_3(a,b,c) == 0)
assert(m_10(toSequence toList(10:a)) == 0)
///

TEST ///
-- The degree-two generator of the quotient is killed by x. Its square
-- is a nonzero class with the same relation in degree four.
Q = QQ[x]
D = freeDGAlgebra(Q,{{2,3}})
U = underlyingAlgebra D
D = setDiff(D,{0_U},InitializeComplex=>false,InitializeDegreeZeroHomology=>false)
A = aInfAlg(D/dgIdeal(D,{sub(x,U)*U_0}),LengthLimit=>4)
C = complex A; m = aInfOperation A
v = (C_2)_0; vv = m_2(v,v)
assert(vv == (C_4)_0 and vv != 0 and x*vv == 0)
assert(m_2(1,vv) == vv and m_2(x*v,v) == 0)
assert(try(m_2(vv,v);false) else true)
///

if DGAlgebras.Dictionary#?"taylorComplexDGA" then TEST ///
-- On the minimized Taylor complex for Avramov's ideal, the boundary
-- of this nonzero ternary value is exactly the associator.
Q = QQ[x,y,z,w]
A = aInfAlg taylorComplexDGA {x^2,x*y,y*z,z*w,w^2}
B = homotopyTransfer minimizingEquivalence A
V = complex B; m = aInfOperation B
a = (V_1)_0; b = (V_1)_2; c = (V_1)_4
h = m_3(a,b,c)
assert(h == -(V_4)_0 and h == aInfOperation(B,{1,1,1})*(a**b**c))
assert(m_1(h) != 0 and m_1(h) == m_2(a,m_2(b,c))-m_2(m_2(a,b),c))
///
