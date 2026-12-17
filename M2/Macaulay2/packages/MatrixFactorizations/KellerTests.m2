TEST ///
--direct sum testing
Q = QQ[x_1..x_3];
F = ZZdfactorization {x_1,x_2,x_3}
assert((id_F++id_F)==1)
assert((isdFactorization F)_0)
G = ZZdfactorization {Q^1,Q^2,Q^3}
assert((isdFactorization G)_0)
D = G++F
assert(isWellDefined D)
assert(not (isdFactorization D)_0)
assert(id_F++id_G == 1)
assert(id_G++id_F == 1)
assert(isWellDefined D^[1])
assert(isCommutative D^[1])
assert(kernel D_[1] == 0)
assert(prune coker D_[1] == G)
///


TEST ///
--playing around with 0 factorizations
Q = ZZ/101[x_1..x_3]
F = ZZdfactorization {Q^0,Q^0}
assert(F==0)
assert(0==F)
assert(id_F == 1)
assert(id_F == 0)
assert(ring F === Q)
assert(period F == 2)
assert(id_F == x_1)
G = ZZdfactorization toList(5:Q^0)
assert(G == 0)
assert(not(F==G))
///

TEST ///
--playing around with folding and unfolding
Q = QQ[x_1..x_3]
K = koszulComplex vars Q
KF = Fold(K,2)
assert(isWellDefined KF)
assert(isZZdComplex KF)
assert(isWellDefined unfold(KF,4))
f = x_1^2+x_2^2+x_3^2; 
Kt = koszulMF({x_1,x_2,x_3},f)
assert(isWellDefined Kt)
assert(isZZdComplex (Kt**Q/(f)))
assert(isWellDefined unfold(Kt**Q/(f),4))
assert(not isWellDefined unfold(Kt,4))
assert(source K.dd == K)
assert(target K.dd == K)
assert(degree K.dd == -1)
E = End(Kt)
assert(isWellDefined E)
assert(isZZdComplex E)
H = prune HH E
-- Normalizing the quadratic factorization twists odd Hom degree by one.
assert(H_0 ** Q^{-1} == H_1)

KF = Fold(K,4)
assert(K == unfold(KF,3))

idFold = Fold(id_K,2)
assert(isWellDefined idFold)
assert(coker idFold == 0)
assert(ker idFold == 0)
assert(image idFold == Fold(K,2))

///

TEST ///
--playing around with applying ring maps/tensoring with modules/rings
Q=ZZ/101[x_1..x_3]
S = ZZ/101[s,t]
phi = map(S,Q,{s^2,s*t,t^2}, DegreeMap => d -> 2*d)
assert isHomogeneous phi
f = x_1^2+x_2^2+x_3^2; 
Kt = koszulMF({x_1,x_2,x_3},f)
phiKt = phi(Kt)
assert(isWellDefined Kt)
assert(phiKt**phiKt == phi(Kt**Kt))
assert(End(phiKt)==phi(End(Kt)))
assert(phi**Kt==Kt**phi)
F = ZZdfactorization {Q^0,Q^0}
assert(isWellDefined phi(F))
assert(phi(F)==0)
assert(ring phi(F) === S)

Q=ZZ/101[x_1,x_2]
f = x_1^2-x_2^2
phi = map(S,Q,{s*t,s*t})
K = koszulMF({x_1,x_2},f)
phiK = phi(K)
assert(not isZZdComplex K)
assert(isZZdComplex phi(K))
H = prune HH phi(K)
assert(H_0 == H_1)
///


TEST ///
--playing around with pruning maps/cached data of pruning maps (pruning 0 maps)
S = ZZ/101[x,y,z,w];
F = koszulMF({x,y,z,w}, y*w - x*z);
E = Hom(F,F)
assert(potential E == 0)
assert(E.dd^2 == 0)
Ed = dual E
C = HH E
D = prune C
assert(isWellDefined D)
assert((isdFactorization D)_0)
assert(D.cache.?pruningMap)
g = D.cache.pruningMap
assert isWellDefined g
assert isFactorizationMorphism g
assert isWellDefined prune g
assert(prune g == id_D)
assert (target g == C)
assert (source g == D)
g^-1
assert(isWellDefined g^(-1))
assert(g*g^-1 == 1 and g^-1*g == 1)
///

TEST ///
--playing around with adjoining roots of unity
Q = QQ[x_1..x_3];
d = 3;
Qt = adjoinRoot(d, Q, t)
assert(Qt.?rootOfUnity) --stores the root of unity in the ring
{t, t^2, t^3}
Dt = ZZdfactorization {x_1*1_Qt,x_2*1_Qt,x_3*1_Qt}
assert(Dt.cache.?rootOfUnity)
S = QQ[x,y,z];
C = ZZdfactorization {x,y,z}
assert(not C.cache.?rootOfUnity)
Ct = adjoinRoot(C, t)
assert(Ct.cache.?rootOfUnity)
assert(Ct.cache.rootOfUnity^3 == 1)
St = adjoinRoot(3, S, t);
Ct' = C**St
assert(Ct'.cache.?rootOfUnity)
R = ZZ/3[x,y,z]
R.rootOfUnity = 1_R
Cx = ZZdfactorization {x,x,x}
Cy = ZZdfactorization {y,y,y}
Cz = ZZdfactorization {z,z,z}
Cxyz = Cx**Cy**Cz
assert(isWellDefined Cxyz)
assert(potential Cxyz == x^3+y^3+z^3)
Cxyz.dd
assert(Cxyz.dd^3 == (x^3+y^3+z^3)*id_(Cxyz))
///

TEST ///
--playing around with shifting
Q=ZZ/101[x_1..x_3]
f = x_1^2+x_2^2+x_3^2; 
Kt = koszulMF({x_1,x_2,x_3},f)
assert(potential Kt == f)
assert(isWellDefined (Kt[1]))
assert(potential(Kt[1]) == f)
assert(Kt[2]==Kt)
assert(isWellDefined dual Kt)
assert(potential dual Kt == -f)
assert(isWellDefined (Kt++Kt[1]))

///

--restart
--debug needsPackage "MatrixFactorizations"

TEST ///
-- cone f.  Trivial and strange cases
  f1 = map(ZZdfactorization {ZZ^1,ZZ^1}, ZZdfactorization {ZZ^0,ZZ^0}, 0)
  f2 = map(ZZdfactorization {ZZ^0,ZZ^0}, ZZdfactorization {ZZ^1,ZZ^1}, 0)
  cone f1
  assert(isWellDefined cone f1)
  assert(isZZdComplex cone f1)
  assert(HH cone f1 == cone f1)
  cone f2
  prune cone f1
  prune cone f2
///


TEST ///
--tests for composing maps (including the 0 maps!!)
  f1 = map(ZZdfactorization {ZZ^1,ZZ^1}, ZZdfactorization {ZZ^0,ZZ^0}, 0)
  f2 = map(ZZdfactorization {ZZ^0,ZZ^0}, ZZdfactorization {ZZ^1,ZZ^1}, 0)
  assert(f1*f2 == 0)
  assert(f2*f1 == 0)
  
  
///

TEST ///
--playing around with taking kernels/cokernels/images/etc
Q=ZZ/101[x_1..x_3]
F = ZZdfactorization {x_1,x_2}
assert(potential cone(x_1*id_F) == x_1*x_2)
assert(prune kernel (x_1*id_F) == 0)
f = x_1^2
Ker = prune(kernel (x_1*id_F**(Q/(f))))
assert(isWellDefined Ker)
assert(isZZdComplex Ker)

Shift = suspension(F)
pMap = Shift.cache.pruningMap
assert(isCommutative pMap)
assert(kernel pMap == 0)
assert(cokernel pMap == 0)
assert(isWellDefined pMap^(-1))
///


TEST ///
--tests for constructing random MF maps between random factorizations
needsPackage "Complexes"
  -- Hom(C,D) --> f : C --> D
  S = ZZ/101[a..e]
  I = ideal(a*b,c*d,a*e)
  J = ideal(a*b,c*d)
  D = freeResolution I
  C = freeResolution J
  E = Hom(C,D)

  KE = ker dd^E_0
  g = a^2**KE_{0} + b**KE_{1}
  assert isHomogeneous g
  f = homomorphism(0, g, E)
  assert isWellDefined f
  assert isComplexMorphism f
  assert isCommutative f
  assert isHomogeneous f
  assert(source f === C)
  assert(target f === D)

  f = randomComplexMap(D,C)
  assert isWellDefined f
  assert isHomogeneous f
  assert(degree f === 0)

  f = randomComplexMap(D,C,Degree=>-2)
  assert isWellDefined f
  assert isHomogeneous f
  assert(degree f === -2)

  f = randomComplexMap(D,C,Degree=>2)
  assert isWellDefined f
  assert isHomogeneous f
  assert(degree f === 2)
  assert(f == 0)

  f = randomComplexMap(D,C, Cycle=>true)
  assert isWellDefined f
  assert isComplexMorphism f
  assert isCommutative f
  assert isHomogeneous f

  f = randomComplexMap(D,C,InternalDegree=>-1)
  assert isWellDefined f
  assert isHomogeneous f

  f = randomComplexMap(D,C ** S^{-1})
  assert isWellDefined f
  assert isHomogeneous f

  f = randomComplexMap(D, C ** S^{-1}, Cycle=>true)
  assert isWellDefined f
  assert isComplexMorphism f
  assert isHomogeneous f

  f = randomComplexMap(D, C ** S^{-1}, Cycle=>true, InternalDegree=>1)
  assert isWellDefined f
  assert isComplexMorphism f
  assert isHomogeneous f

  f = randomComplexMap(D, C, Cycle=>true, InternalDegree=>1)
  assert isWellDefined f
  assert isComplexMorphism f
  assert isHomogeneous f

  C1 = C ** S^{-1}
  f = randomComplexMap(D, C1, Cycle=>true, Degree=>-1)
  assert isWellDefined f
  assert isCommutative f
  assert isHomogeneous f
  degree f
  f * dd^C1 + dd^D * f

  C1 = C ** S^{-1}
  f = randomComplexMap(D, C1, Cycle=>true, InternalDegree=>1, Degree=>-1)
  assert isWellDefined f
  assert isCommutative f
  assert isHomogeneous f
  degree f
  f * dd^C1 + dd^D * f
  assert(degree f_1 === {1})
  assert(degree f === -1)

  C1 = C ** S^{-1}
  f = randomComplexMap(D, C1, Boundary=>true)
  assert isNullHomotopic f
  h = nullHomotopy f
  assert isNullHomotopyOf(h,f)
  assert isWellDefined f
  assert isWellDefined h
  
  f2 = randomComplexMap(D, C1, Cycle=>true)
  assert not isNullHomotopic f2
  h2 = nullHomotopy f2
  assert not isNullHomotopyOf(h2,f2)
  assert isWellDefined f2
  assert isWellDefined h2
  assert not isCommutative h2

  E = Hom(C ** S^{-1}, D)
  B = basis(0,ker dd^E_0)
  mors = for i from 0 to numColumns B-1 list homomorphism(0, B_{i}, E)
  -- maps which are null-homotopic:
  bd = basis(0, image dd^E_(-1))
  bd = image dd^E_1
  -- I want the map: bd -->E_0, so I can compose: 
  map(E_0, bd, gens bd)
  bds = for i from 0 to numgens bd-1 list homomorphism(0, map(E_0, bd, gens bd) * bd_{i}, E)
  for f in mors do assert(isComplexMorphism f)
  for f in bds do assert(isComplexMorphism f)

  h = nullHomotopy bds_0
  isNullHomotopyOf(h, bds_0)

  isNullHomotopic bds_0

  for f in bds do (
      h := nullHomotopy f;
      assert(f == h * dd^(source h) + dd^(target h) * h)
      );
  for f in bds list (
      h := nullHomotopy f;
      assert isNullHomotopyOf(h, f)
      )
  
  assert(homomorphism(0, B_{0} + B_{5} + B_{6} + B_{7}, E) == mors_0 + mors_5 + mors_6 + mors_7)
  
  prune HH_0(E)
///

TEST ///
--using homomorphism and homomorphism' commands
-- Hom(C,D) --> f : C --> D
  S = ZZ/101[a..e]
  I = ideal(a*b,c*d,a*e)
  J = ideal(a*b,c*d)
  D = freeResolution I
  C = freeResolution J
  E = Hom(C,D)
  f = homomorphism(1,E_1_{2},E)
  assert isWellDefined f
  assert isWellDefined homomorphism(0, (E_0)_{7}, E)
  assert isWellDefined homomorphism(1, a * (E_1)_{6}, E)
  assert isWellDefined homomorphism(-1, a * (E_-1)_{1}, E)
  assert isHomogeneous f
  assert isHomogeneous homomorphism(0, (E_0)_{7}, E)
  --assert isHomogeneous homomorphism(1, a ** (E_1)_{6}, E)
  --assert isHomogeneous homomorphism(-1, a ** (E_-1)_{1}, E)

  fh = homomorphism' f
  isWellDefined fh

  -- ZZZ
  -- to do: 
  -- (1) cache tensor, check the signs in tensor products
  -- (2) TEST homomorphism'
  -- (3) now use this code to check signs for Hom
  h = E_1_{2}
  g = map(E, (complex source h)[-1], hashTable {1 => h})
  f1 = homomorphism g -- this should give a homomorphism f : C --> D of degree 1
  assert(f1 == f)

  assert(HH f1 == 0)
  assert isWellDefined HH f1
  prune HH f1 -- not yet
  
  E = Hom(C,D)
  -- the next test makes sure that Hom is being cached in the youngest complex (here that is C).
  homs = select(keys C.cache, x -> instance(x, Sequence) and first x === Hom)
  assert(#homs === 1 and homs#0 === (Hom, C, D))

  -- f|g, f||g
  f = homomorphism(1,E_1_{2},E)
  g = homomorphism(1,E_1_{3},E)
  target f === target g
  source f === source g

  h1 = f || g  
  assert not h1.cache.?isCommutative
  assert isWellDefined h1
  assert not isCommutative h1
  assert h1.cache.?isCommutative
  assert not h1.cache.isCommutative
  assert(source h1 === C)
  assert(target h1 == D ++ D)
  h1.cache.isCommutative = true;
  debugLevel = 1
  assert not isWellDefined h1
  debugLevel = 0
  h1.cache.isCommutative = false; -- set it back to be the correct value
  
  h2 = f | g
  assert isWellDefined h2
  assert not isCommutative h2
  assert(target h2 === D)
  assert(source h2 === C ++ C)

  KE = ker dd^E_0
  g = a^2**KE_{0} + b**KE_{1}
  assert isHomogeneous g
  f = homomorphism(0, g, E)
  assert isWellDefined f
  assert isComplexMorphism f
  assert isCommutative f
  assert isHomogeneous f
  assert(source f === C)
  assert(target f === D)
  f.cache.isCommutative = false
  debugLevel = 1
  assert not isWellDefined f
  debugLevel = 0
  f.cache.isCommutative = true
  assert isWellDefined HH f
  assert(HH f != 0)

  -- test map(Complex,Complex,Function)
  assert(map(target f, source f, i -> f_i)  == f)
  -- test of prune ComplexMap
  assert(prune f == f)
  g = canonicalMap(target f, image f)
  g' = prune g
  assert isWellDefined g'
  source g' == source f
  assert(target g' == target f)

  f1 = f | f
  assert isWellDefined f1
  assert isComplexMorphism f1
  assert isCommutative f1
  --assert isHomogeneous f1 -- fails, see github issue #607.
  assert(source f1 === C ++ C)
  assert(target f1 === D)
  degrees source f1_1
  degrees source f_1
  degrees target f1_1
  degrees target f_1
  degree f_1

  dual target f1 
  dual source f1
  Hom(f1, complex ring f1)
  f2 = Hom(f1, S^1)
  assert isWellDefined f2
  isWellDefined HH f2

  H' = Hom(dual D, dual C)
  f = homomorphism(1,H'_0_{7},H')
  isCommutative f  
  assert try (HH f; false) else true
  KH' = ker dd^H'_0
  g = homomorphism(0, c**KH'_{0},  H')
  assert(isWellDefined HH g)
  assert(HH g != 0)

  -- Test of tensor product with a ring  
  C
  R = S/(a*b)
  CR = C ** R
  assert isCommutative g
  assert isWellDefined CR
  gR = g ** R
  assert isWellDefined gR
  assert isCommutative gR
  
  -- now do ring maps
  phi = map(R,S)
  CR1 = phi C
  assert(isWellDefined CR1)
  assert(CR1 == CR)
  gR1 = phi g 
  assert isWellDefined gR1
  assert(gR1 == gR)
  
  -- ZZZ, should more tests in
///

TEST ///
--from tensor doc
S = ZZ/101[a..c]
      Ca = ZZdfactorization {a,a}
      Cb = ZZdfactorization {b,b}
      Cc = ZZdfactorization {c,c}
      Cab = Cb ** Ca
      diffs = dd^Cab
      diffs^2
      potential Ca
      potential Cb
      potential Cab
      Cabc = Cc ** Cab
      Cc ** Cb ** Ca
      diffs2 = dd^Cabc
      diffs2^2
      St = adjoinRoot(3,S,t)
      t^3
      St.rootOfUnity
      D1 = (ZZdfactorization {a,a,a})**St
      D2 = (ZZdfactorization {b,b,b})**St
      D12 = D1**D2
      diffs = D12.dd
      diffs^3
      potential D1
      potential D2
      potential D12
      indices Cabc_1
      components Cabc_1
      Cabc_1_[{1,0}]
      indices Cabc_2
      components Cabc_2
      indices D12_0
      indices D12_1
      indices D12_2
      K = koszulComplex vars S;
      KCa = K**Ca
      assert isWellDefined KCa
      assert(potential KCa == potential Ca)
///


TEST ///
--tests from Hom documentation
S = ZZ/101[a..c];
      f = a^3 + b^3 + c^3
      C = randomTailMF(f)
      D = Hom(C,C)
      assert(isZZdComplex D)
      Q = ZZ/101[x,y];
      F = randomLinearMF(2,Q)
      E = Hom(F,F)
      diffs = E.dd
      diffs^2
      E = Hom(C, S^2)
      assert( (isdFactorization E)_0 )
      S = ZZ/101[a..c];
      f = a^3 + b^3 + c^3
      C = randomTailMF(f)
      K = koszulComplex vars S
      D = Hom(K,C)
      assert(isWellDefined D)
      assert(potential D == -potential C)
///


TEST ///
--tests from dual documentation
      S = ZZ/101[a..d];
      f = a^2+b^2+c^2+d^2;
      R = S/(f)
      C1 = tailMF ideal vars R 
      C2 = dual C1
      assert( (isdFactorization C2)_0 )
      assert(potential C1 == - potential C2)
      Q = ZZ/101[a..c];
      f = a^3+b^3+c^3
      F = linearMF(f,t) --this syntax automatically adjoins a root
      Fd = dual F
      assert isWellDefined Fd.dd
      assert (potential F == - potential dual F)
      F' = ZZdfactorization {a,a,a} --no root of unity in this case
      Ft = adjoinRoot(F',t)
      assert isWellDefined dual Ft
      Fd' = dual(F', t) --this syntax adjoins the root for the user
      assert isWellDefined Fd'.dd
///


TEST ///
--tests arising from ringmap documentation
            R = QQ[x,y,z]
            S = QQ[s,t]
            phi = map(S, R, {s, s+t, t})
            Rf = R/(x^3+y^3+z^3)
            C = tailMF ideal vars Rf
            D = phi C
	    assert( (isdFactorization D)_0 )
	    assert(phi(potential C) == potential D)
            assert isWellDefined dd^D
	    R = ZZ/101[a..d]
            S = ZZ/101[s,t]
            phi = map(S, R, {s^4, s^3*t, s*t^3, t^4}, DegreeMap => i -> 4*i)
            C = koszulMF({a,b,c,d}, a^2+b^2+c^2+d^2)
            D = phi C
            assert( (isdFactorization D)_0 )
	    assert(potential D == phi(potential C))
///


TEST ///
--test arising from tensoring with ring map
            R = QQ[x,y,z]
            S = QQ[s,t]
            phi = map(S, R, {s, s+t, t})
            Rf = R/(x^3+y^3+z^3)
            C = tailMF ideal vars Rf
            D = phi**C
	    assert( (isdFactorization D)_0)
	    assert(phi(potential C) == potential D)
            assert isWellDefined dd^D
	    use R;
            A = R/(x^2+y^2+z^2);
            C ** A
            assert(map(A,R) ** C == C ** A)
	    assert(D == C ** phi)
            assert(C ** A == A ** C)
	    use R
            C' = C ** coker matrix{{x^2+y^2+z^2}} 
            D1 = phi C
            assert( (isdFactorization D1)_0 )
            D2 = phi ** C'
            assert( (isdFactorization D2)_0 )
///


TEST ///
--tests arising from pruning documentation
            S = ZZ/101[x,y,z,w];
            F = koszulMF({x,y,z,w}, y*w - x*z);
	    E = Hom(F,F)
            Ed = dual E
            C = HH E
            D = prune C
            g = D.cache.pruningMap
            assert isWellDefined g
            assert isFactorizationMorphism g
            assert (target g == C)
            assert (source g == D)
            g^-1
            assert(g*g^-1 == 1 and g^-1*g == 1)
///


TEST ///
----tests arising from map documentation
            S = ZZ/101[a,b,c]
            R = S/(a^2+b^2+c^2);
	    m = ideal vars R
            C = tailMF m
            D = tailMF (m^2)
	    use S
            H = hashTable { 2 => map(C_0, D_0, matrix {{0, 0, -c, -b, 0, -c, 0, 0}, {0, 0, 0, 0, -c, 0, 0, 0}, {0, 0,
                     0, 0, 0, 0, 0, 0}, {0, 0, 0, 0, b, 0, 0, 0}}),
                1 => map(C_1, D_1, matrix {{0, 0, 0, 0, 0, 0, 0, 0}, {0, 0, 0, -c, b, c, 0, 0}, {-c, 0, 0,
                     0, 0, 0, 0, 0}, {b, 0, 0, 0, 0, 0, 0, 0}})
                }
            f = map(C, D, H)
            assert isWellDefined f
            assert isHomogeneous f
            assert(degree f == 0)
            assert isFactorizationMorphism f
	    E = D[1]
            g = map(E, C, hashTable {}, Degree => 1)
            assert isWellDefined g
            assert isHomogeneous g
            assert(degree g == 1)
            assert not isFactorizationMorphism g --since the map has nonzero degree
            assert isCommutative g
            assert(source g == C)
            assert(target g == E)
///


TEST ///
--tests arising from constructing the 0 map and identity
            S = ZZ/101[a,b,c]
            R = S/(a^2+b^2+c^2);
	    m = ideal vars R
            C = tailMF m
            D = tailMF (m^2)
            f = map(D, C, 0)
            assert isWellDefined f
            assert isFactorizationMorphism f
            g = map(C, C, 0, Degree => 13)
            assert isWellDefined g
            assert(degree g == 13)
            assert not isFactorizationMorphism g
            assert isCommutative g
            assert isHomogeneous g
            assert(source g == C)
            assert(target g == C)
///


TEST ///
--test arising from applying map to a ZZdFactorizationMap
            S = ZZ/101[a,b,c]
            R = S/(a^2+b^2+c^2);
	    m = ideal vars R
            C = tailMF m
	    D = ZZdfactorization(C, Base => 1)
            f = map(D, C, dd^C, Degree => 0)
            assert isWellDefined f
            assert(degree f == 0)
            assert isCommutative f
            assert isFactorizationMorphism f
            assert not isFactorizationMorphism dd^C
///


TEST ///
--test for identity from documentation
            S = ZZ/101[a,b,c]
            R = S/(a^2+b^2+c^2);
	    m = ideal vars R
            C = tailMF m
            D = tailMF (m^2)
            f = id_C
            assert isWellDefined f
            assert isFactorizationMorphism f
	    g = id_D
	    assert isWellDefined g
            assert isFactorizationMorphism g
///


TEST ///
--tests for random factorization maps
            S = ZZ/101[a,b,c]
            R = S/(a^2+b^2+c^2);
	    m = ideal vars R
            C = tailMF m
            D = tailMF (m^2)
            f = randomFactorizationMap(C, D, Cycle=>true)
            source f
            assert isWellDefined f
            assert isFactorizationMorphism f
            assert(source f == D)
            assert(target f == C)
	    use S
	    F = randomTailMF(a^3 + b^3 + c^3)
            assert(source dd^F == F)
            assert(target dd^F == F)
            assert(degree dd^F == -1)
///


TEST ///
--test arising from direct sum documentation
            S = ZZ/101[a,b,c]
            R = S/(a^2+b^2+c^2);
	    m = ideal vars R
            C = tailMF m
            g1 = id_C
            g2 = randomFactorizationMap(C[1], C[2], Boundary => true)
            f = g1 ++ g2
            assert isWellDefined f
            L = components f
            L_0 === g1
            L_1 === g2
            indices f
            f' = (chicken => g1) ++ (nuggets => g2)
            components f'
            indices f'
	    assert isWellDefined f'_[chicken]
            assert isCommutative f'^[nuggets]
            assert isCommutative f^[0]
            assert isFactorizationMorphism f_[0]
///


TEST ///
--more tests arising from powers of factorization maps
            S = ZZ/101[a..c];
            C = koszulMF({a,b,c}, a^3 + b^3 + c^3)
            f = dd^C
            f^2
            assert(source f == target f)
            assert(degree f == -1)
            assert(degree f^2 == -2)
	    K' = linearMF(a^3+b^3+c^3, t)
	    g = K'.dd
	    assert(g^3 == potential K')
	    g = randomFactorizationMap(C, C, Degree => -1)
            assert isWellDefined(g^2)
	    assert(f^0 == id_C)
            assert(g^0 == id_C)
	    h = randomFactorizationMap(C, C)
            h^-1
            assert(h * h^-1 == id_C)
            h^-4
            assert(h^-4 * h^4 == id_C)
///


TEST ///
------tests arising from equality documentation
       S = ZZ/101[a,b,c];
       R = S/(a^2+b^2+c^2);
       m = ideal vars R
       C = tailMF m
       D = tailMF (m^2)
       f = id_C
       assert(f == 1)
       f === id_C[-1][1]
       assert(f == id_C[-1][1])
       assert(0 * id_C == 0)
       use S;
       E = koszulMF({a,b,c}, a^3 + b^3 + c^3)
       g = randomFactorizationMap(E, E)
       h = inducedMap(coker g, target g)
       assert(prune h == 0)
       D = prune image g
       p = D.cache.pruningMap
       p == 1
       assert(coker p == 0 and ker p == 0)
       assert(prune p == 1)
///



TEST ///
----tests from homomorphism documentation
            S = ZZ/101[a,b];
            R = S/(a^3+b^3);
            m = ideal vars R
            C = tailMF m
            D = tailMF (m^2)
            E = Hom(C,D)
            f = random(E_2, S^{-5})
            g = homomorphism(2, f, E)
            assert isWellDefined g
            assert not isCommutative g
	    h = randomFactorizationMap(E, ZZdfactorization(S^{-2}, 2), Cycle => true)
            f = h_0
            g = homomorphism(0, f, E)
            assert isWellDefined g
            assert isCommutative g
            assert(degree g === 0)
            assert(source g === C)
            assert(target g === D)
            assert(homomorphism' g == h)
	    f1 = randomFactorizationMap(E, ZZdfactorization( S^1, 2), Degree => 1)
            f2 = map(target f1, (source f1)[1], i -> f1_(i+1))
            assert isWellDefined f2
            g1 = homomorphism f1
            g2 = homomorphism f2
            assert(g1 == g2)
            assert isWellDefined g1
            assert isWellDefined g2
            assert (homomorphism' g1 == f1)
            assert (homomorphism' g2 == f1)
///


TEST ///
--misc test for inducedmap
            R = ZZ/101[a,b,c]
            C = koszulMF({a,b,c}, a^3+b^3+c^3)
	    f = randomFactorizationMap(C, C, Cycle => true, InternalDegree => 1)
	    assert(isWellDefined coker f)
	    assert((coker f).dd^2 == (a^3 + b^3 + c^3)*id_(coker f))
	    i1 = inducedMap(coker f, C)
	    i2 = inducedMap(C, image f)
	    assert(ker i1 == image i2)
	    S = ZZ/101[a,b];
            R = S/(a^3+b^3);
            m = ideal vars R
            C = tailMF m
            D = tailMF (m^2)
            f = randomFactorizationMap(D, C, Cycle => true, InternalDegree => 1)
            g = randomFactorizationMap(D, C, Boundary => true)
	    
///


TEST ///
----Tests arising from directSum documentation
            S = ZZ/101[a,b];
            R = S/(a^3+b^3);
            m = ideal vars R
	    use S;
            C1 = tailMF m
	    C2 = randomTailMF(a^3+b^3, 3, 5, 2)
	    D1 = randomTailMF(a^3+b^3, 2, 4, 2)
            D2 = tailMF (m^2)
            f = randomFactorizationMap(D1, C1, Cycle => true)
            g = randomFactorizationMap(D2, C2, Cycle => true, InternalDegree => 4)
            h = f ++ g
            assert isWellDefined h
            assert(h == map(D1 ++ D2, C1 ++ C2, {{f,0},{0,g}}))
	    directSum(f, g, f[2])
            h2 = directSum(peanut => f, butter => g, jelly => f[2])
            h2_[butter,jelly]
            assert(source oo == C2 ++ C1[2])
	    assert (h_[0]^[0] == f)
            assert(h_[1]^[1] == g)
            assert(h_[0]^[1] == 0)
            assert(h_[1]^[0] == 0)
	    assert(h_[0] == h * (C1 ++ C2)_[0])
            assert(h_[1] == h * (C1 ++ C2)_[1])
            assert(h^[0] == (D1 ++ D2)^[0] * h)
            assert(h^[1] == (D1 ++ D2)^[1] * h)
///


TEST ///
--tests for randomFactorizationMap from documentation
            S = ZZ/101[a,b];
            R = S/(a^3+b^3);
            m = ideal vars R
            C = tailMF m
            D = tailMF (m^2)
	    f = randomFactorizationMap(D,C)
            assert isWellDefined f
            assert not isCommutative f
	    g = randomFactorizationMap(D,C, Cycle => true, InternalDegree => 2)
            assert isWellDefined g
            assert isCommutative g
            assert isFactorizationMorphism g
	    h = randomFactorizationMap(D,C, Boundary => true)
            assert isWellDefined h
            assert isCommutative h
            assert isFactorizationMorphism h
	    p = randomFactorizationMap(D, C, Cycle => true, Degree => 1)
            assert isWellDefined p
            assert isCommutative p
            assert not isFactorizationMorphism p
            assert(degree p === 1)
	    q = randomFactorizationMap(D, C, Boundary => true, InternalDegree => 2)
            assert all({0,1,2}, i -> degree q_i === {2})
            assert isHomogeneous q
            assert isWellDefined q
            assert isCommutative q
            assert isFactorizationMorphism q
            assert(source q === C)
            assert(target q === D)
///



TEST ///
----homology tests arising from doc
            S = ZZ/101[a,b];
            R = S/(a^3+b^3);
            m = ideal vars R
            C = tailMF m
            D = tailMF (m^2)
	    f = randomFactorizationMap(D,C, Cycle => true, InternalDegree => 1)
	    g = Hom(f,C)
	    assert isCommutative g
	    (isZZdComplex source g, isZZdComplex target g)
	    h = HH(g)
            assert isWellDefined h
            prune h
            assert(source h == HH Hom(D,C))
            assert(target h == HH Hom(C,C))
            f2 = randomFactorizationMap(C, D, Cycle => true, Degree => 1, InternalDegree => 1)
            h2 = HH Hom(C,f2)
            assert isWellDefined h2
	    f3 = randomFactorizationMap(D, C, Boundary => true)
            h3 = HH Hom(C,f3)
            assert isWellDefined h3
            assert(h3 == 0)
///



TEST ///
--Tests arising from tensor commutativity
S = ZZ/101[a,b];
            R = S/(a^3+b^3);
            m = ideal vars R
            C = tailMF m
            D = tailMF (m^2)
	    F = C**D
	    G = D**C
            f = tensorCommutativity(C,D)
            assert isWellDefined f
            assert isFactorizationMorphism f
            assert(source f === F)
            assert(target f === G)
            assert(f_1 != id_(source f_1))
            assert(prune ker f == 0)
            assert(prune coker f == 0)
            g = f^-1
            assert isWellDefined g
            assert(g * f == 1)
            assert(f * g == 1)
	    h2 = tensorCommutativity(C**(coker vars S), D**(coker vars S));
            assert isWellDefined h2
            assert isFactorizationMorphism h2
            assert(ker h2 == 0)
            assert(coker h2 == 0)
            k = h2^-1;
            assert(h2*k == 1)
            assert(k*h2 == 1)
            h2_2
            assert(source h2_2 != target h2_2)
	    h1 = tensorCommutativity(D, C)
            assert isFactorizationMorphism h1
            assert(h1*f == id_(C**D))
            assert(f*h1 == id_(D**C))
///

-- eulerMF: Koszul matrix factorization with respect to the Jacobian ideal
TEST ///
R = ZZ/101[x,y,z];
f = x^2*y - y^3;
K = eulerMF f;
assert(potential K == f)
assert(isWellDefined K)
///

-- monomialMF: trivial d-fold factorization of a degree-d monomial
TEST ///
Q = QQ[x,y,z];
f = x*y^2*z^3;
C = monomialMF f;
assert((isdFactorization C)_0)
assert(period C == 6)
assert(potential C == f)
///

-- collapseMF: collapse a d-fold factorization to (d-1)-fold by composing two differentials
TEST ///
Q = QQ[x_1,x_2,x_3];
C = ZZdfactorization {x_1,x_2,x_3};
C1 = collapseMF(C,1);
assert((isdFactorization C1)_0)
assert(period C1 == period C - 1)
assert(potential C1 == potential C)
///

-- trivialMF: the trivial matrix factorization of an element f
TEST ///
Q = ZZ/101[a,b,c];
f = a^3+b^3+c^3;
T = trivialMF(Q^3, f);
assert((isdFactorization T)_0)
assert(isWellDefined T)
assert(potential T == f)
///

-- fullCollapse: collapse a d-fold factorization to a 2-fold factorization
TEST ///
Q = ZZ/101[a,b];
C = linearMF(a^4+b^4, t);
Cc = fullCollapse(C,2,1);
assert((isdFactorization Cc)_0)
assert(period Cc == 2 and potential Cc == potential C)
///

-- higherHomotopyFactorization: matrix factorization from a system of higher homotopies
TEST ///
S = ZZ/101[x,y,z];
K = koszulComplex vars S;
H = higherHomotopyFactorization({x^2,y^2,z^2}, K);
assert((isdFactorization H)_0)
H2 = higherHomotopyFactorization(x^3+y^3+z^3, K);
assert(period H2 == 2 and potential H2 == x^3+y^3+z^3)
///

-- zeroOutDegrees / toBranchedCover / branchedToMF: factorization <-> MCM module over a branched cover
TEST ///
S = zeroOutDegrees (ZZ/101[a..c]);
C = koszulMF(a^3+b^3+c^3);
M = toBranchedCover(C,z);
liftM = sub(M, ambient ring M);
assert(prune ker liftM == 0)
D = branchedToMF(M,S);
assert(period D == 2 and potential D == -potential C)
///

-- mooreMF: the Moore matrix factorization
TEST ///
F = mooreMF 0;
assert(potential F == det F.dd_1)
assert(isWellDefined F)
assert(period F == 2)
///

-- rk1MCM2gen: rank-1 2-generated MCM modules over the Fermat cubic in 4 variables
TEST ///
F = rk1MCM2gen({2,3,4}, 0);
S = ring F;
assert(potential F == sum(4,i -> S_i^3))
assert(isWellDefined F)
///

-- adjointFactorization: the factorization of det M given by the classical adjoint
TEST ///
Q = QQ[x_(1,1)..x_(3,3)];
M = genericMatrix(Q,3,3);
F = adjointFactorization M;
assert((isdFactorization F)_0)
assert(potential F == determinant M)
///

-- Boundary generators must carry their actual multidegrees, including when
-- the two factorization differentials have different internal degrees.
TEST ///
S = ZZ/101[x,y, Degrees => {{1,0},{0,1}}];
F0 = S^1;
F1 = S^{{-1,0}};
C = ZZdfactorization hashTable {
    1 => map(F0,F1,{{x}}, Degree => {0,0}),
    2 => map(F1,F0,{{y}}, Degree => {1,1})
    };
assert isWellDefined C
assert all({1,2}, i -> isHomogeneous dd^C_i)
setRandomSeed 0;
q = randomFactorizationMap(C,C, Boundary => true, InternalDegree => {1,1});
assert(q != 0)
assert all({0,1}, i -> degree q_i === {1,1} and isHomogeneous q_i)
assert isWellDefined q
assert isCommutative q
assert isFactorizationMorphism q
assert(source q === C and target q === C)

-- Zero maps have no unique internal degree; test their structure instead.
Z = ZZdfactorization {S^1,S^1};
z = randomFactorizationMap(Z,Z, Boundary => true, InternalDegree => {1,1});
assert(z == 0)
assert isHomogeneous z
assert isWellDefined z
assert isCommutative z
assert isFactorizationMorphism z
assert(source z === Z and target z === Z)
///

-- A scalar of positive degree is homogeneous, and a source twist absorbs
-- that degree without changing the homological degree of the map.
TEST ///
S = ZZ/101[x,y];
R = S/(x^3+y^3);
C = tailMF ideal vars R;
f = S_0 * id_C;
assert isHomogeneous f
assert all({0,1}, i -> degree f_i === {1})
assert(degree f === 0)
assert isWellDefined f
assert isFactorizationMorphism f
Ct = C ** S^{-1};
g = map(C, Ct, f);
assert isHomogeneous g
assert all({0,1}, i -> degree g_i === {0})
assert(degree g === 0)
assert isWellDefined g
assert isFactorizationMorphism g
assert(source g === Ct and target g === C)
///



-- Constructors must infer degrees relative to the cyclic source and target,
-- rather than retaining the degrees of a presentation with different modules.
TEST ///
S = QQ[x,y];
C = ZZdfactorization {x,y^2};
assert isHomogeneous dd^C
assert(degree dd^C_1 === {1} and degree dd^C_2 === {2})
assert(potential C == x*y^2)
D = ZZdfactorization {matrix{{x}},matrix{{y^2}}};
assert isHomogeneous dd^D
assert(degree dd^D_1 === {2} and degree dd^D_2 === {1})
assert isWellDefined D
assert(potential D == x*y^2)
assert isHomogeneous dd^(ZZdfactorization(D, Base => 1))
assert isHomogeneous dd^(ZZdfactorization {0_S,x})
assert not isHomogeneous dd^(ZZdfactorization {x+y^2,x})
m = map(S^2,S^2,{{x,0},{0,y^2}});
assert not isHomogeneous dd^(ZZdfactorization {m,m})
///

-- Preserve nonzero degrees through direct sums and block maps, including
-- zero blocks, without claiming that mixed-degree sums are homogeneous.
TEST ///
S = QQ[x,y];
C = tailMF ideal vars(S/(x^3+y^3));
f = S_0 * id_C;
U = C ++ C;
assert isHomogeneous dd^U
assert all({0,1}, i -> degree dd^U_i === degree dd^C_i)
g = f ++ f;
assert isHomogeneous g
assert all({0,1}, i -> degree g_i === {1})
assert(g == S_0 * id_U)
assert isWellDefined g
assert isFactorizationMorphism g
assert(components g === {f,f})
assert all({0,1}, i -> components g_i === {f_i,f_i})
assert(g_[0]^[0] == f and g_[1]^[1] == f)
h = map(U,U,{{f,0},{0,f}});
assert(h == g)
assert isHomogeneous h
assert all({0,1}, i -> degree h_i === {1})
assert isHomogeneous(f ++ 0*f)
assert not isHomogeneous(f ++ S_0*f)
assert not isHomogeneous map(U,U,{{f,0},{0,S_0*f}})
labelled = directSum {"left" => f, "right" => f};
assert isHomogeneous labelled
assert(labelled_["left"]^["left"] == f)
///

-- Recasting a map between twists must adjust the internal degree relative
-- to the new modules, including negative degrees and multidegrees.
TEST ///
S = QQ[x,y];
C = tailMF ideal vars(S/(x^3+y^3));
f = S_0 * id_C;
Ct = C ** S^{-2};
g = map(C,Ct,f);
assert isHomogeneous g
assert all({0,1}, i -> degree g_i === {-1})
assert(source g === Ct and target g === C)
Dt = C ** S^{-1};
h = map(Dt,C,f);
assert isHomogeneous h
assert all({0,1}, i -> degree h_i === {2})
assert(source h === C and target h === Dt)
assert all({0,1}, i -> entries f_i == entries g_i and entries f_i == entries h_i)
S = QQ[x,y, Degrees => {{1,0},{0,1}}];
C = ZZdfactorization {x,y^2};
assert isHomogeneous dd^C
assert(degree dd^C_1 === {1,0} and degree dd^C_2 === {0,2})
f = x * id_C;
assert isHomogeneous(f ++ f)
assert all({0,1}, i -> degree (f ++ f)_i === {1,0})
Ct = C ** S^{{-2,-1}};
g = map(C,Ct,f);
assert isHomogeneous g
assert all({0,1}, i -> degree g_i === {-1,-1})
M = image matrix{{x,y}};
Z = ZZdfactorization {M,M};
f = x * id_Z;
assert isHomogeneous(f ++ f)
assert isWellDefined(f ++ f)
assert all({0,1}, i -> degree (f ++ f)_i === {1,0})
///

-- The wraparound twist in odd Hom degree is the degree of the potential.
-- InternalDegree is measured in the normalized periodic Hom module, so the
-- two raw component degrees need not agree for an odd map.
TEST ///
S = ZZ/101[a,b];
R = S/(a^3+b^3);
C = tailMF ideal vars R;
D = tailMF((ideal vars R)^2);
E = Hom(C,D);
assert isHomogeneous dd^E
assert(degree dd^E_1 === {0} and degree dd^E_2 === {3})
scan({-1,0,1,2}, d -> scan({false,true}, boundary -> (
    setRandomSeed 0;
    f = randomFactorizationMap(D,C, Degree => d, InternalDegree => 3,
        Cycle => not boundary, Boundary => boundary);
    assert(f != 0);
    assert(degree f === d);
    assert isWellDefined f;
    assert isHomogeneous f;
    assert isCommutative f;
    assert(degree f_0 === {3});
    assert(degree f_1 === if odd d then {0} else {3});
    assert(homomorphism homomorphism' f == f);
    )))
///

-- The same construction works with degree vectors and with zero differential
-- components (whose internal degree is unconstrained).
TEST ///
S = ZZ/101[x,y, Degrees => {{1,0},{0,1}}];
F0 = S^1;
F1 = S^{{-1,0}};
C = ZZdfactorization hashTable {
    1 => map(F0,F1,{{x}}, Degree => {0,0}),
    2 => map(F1,F0,{{y}}, Degree => {1,1})
    };
E = Hom(C,C);
assert isHomogeneous dd^E
scan({false,true}, boundary -> (
    setRandomSeed 0;
    f = randomFactorizationMap(C,C, Degree => 1, InternalDegree => {1,1},
        Cycle => not boundary, Boundary => boundary);
    assert(f != 0);
    assert isWellDefined f;
    assert isHomogeneous f;
    assert isCommutative f;
    assert(degree f_0 === {1,1} and degree f_1 === {0,0});
    assert(homomorphism homomorphism' f == f);
    ))
Z = ZZdfactorization(S^1,2);
assert isHomogeneous dd^(Hom(C,Z))
assert isHomogeneous dd^(Hom(Z,C))
///

-- Different differential profiles normalize relative to module zero. Their
-- Hom module therefore needs relative twists even in homological degree zero.
TEST ///
S = ZZ/101[x,y];
F0 = S^1;
F1 = S^{-1};
G1 = S^{-2};
C = ZZdfactorization hashTable {
    1 => map(F0,F1,{{x}}, Degree => 0),
    2 => map(F1,F0,{{x^2}}, Degree => 3)
    };
D = ZZdfactorization hashTable {
    1 => map(F0,G1,{{x}}, Degree => -1),
    2 => map(G1,F0,{{x^2}}, Degree => 4)
    };
assert isHomogeneous dd^(Hom(C,D))
scan({0,1}, d -> (
    setRandomSeed 0;
    f = randomFactorizationMap(D,C, Degree => d, InternalDegree => 2,
        Cycle => true);
    assert(f != 0);
    assert isHomogeneous f;
    assert isWellDefined f;
    assert isCommutative f;
    assert(apply({0,1}, i -> degree f_i) ===
        if d == 0 then {{2},{3}} else {{3},{-1}});
    assert(homomorphism homomorphism' f == f);
    ))
h = Hom(x*id_C, x^2*id_D);
assert isHomogeneous h
assert all({0,1}, i -> degree h_i === {3})
assert(h == x^3*id_(Hom(C,D)))
///

-- Hom preserves identities and the graded pre/postcomposition signs. Force
-- commutativity checks to recompute, rather than accepting a cached answer.
TEST ///
S = ZZ/101[x,y];
C = ZZdfactorization {x,y};
E = Hom(C,C);
assert(Hom(id_C,id_C) == id_E)
setRandomSeed 0;
f = randomFactorizationMap(C,C, Degree => 1, InternalDegree => 2, Cycle => true);
g = randomFactorizationMap(C,C, Degree => 1, InternalDegree => 2, Cycle => true);
assert(f != 0 and g != 0)
h = Hom(f,id_C);
debugLevel = 1;
assert isCommutative h
assert isHomogeneous h
assert isWellDefined h
assert(homomorphism(h * homomorphism' g) == g*f)
debugLevel = 0;

T = ZZ/7[u,v,w];
T.rootOfUnity = 2_T;
D = ZZdfactorization {u,v,w};
H = Hom(D,D);
assert(Hom(id_D,id_D) == id_H)
assert isHomogeneous dd^H
debugLevel = 1;
scan({{0,0},{1,0},{0,1},{-1,1},{1,2},{2,2}}, pair -> (
    setRandomSeed 0;
    f = randomFactorizationMap(D,D, Degree => pair#0,
        InternalDegree => 4, Cycle => true);
    g = randomFactorizationMap(D,D, Degree => pair#1,
        InternalDegree => 4, Cycle => true);
    assert(f != 0 and g != 0);
    h = Hom(f,g);
    assert(degree h === sum pair);
    assert isHomogeneous h;
    assert isWellDefined h;
    assert isCommutative h;
    ))
debugLevel = 0;
///

-- Ungraded Hom remains available when normalization is impossible, but an
-- explicit InternalDegree must not silently promise a compatible grading.
TEST ///
S = ZZ/101[x];
C = ZZdfactorization {x,x};
D = ZZdfactorization {x,x^2};
assert isHomogeneous dd^C
assert isHomogeneous dd^D
assert isWellDefined Hom(C,D)
assert not isHomogeneous dd^(Hom(C,D))
assert try (randomFactorizationMap(D,C, InternalDegree => 1); false) else true

B = ZZdfactorization {x+x^2,x};
assert not isHomogeneous dd^B
assert isWellDefined Hom(B,B)
assert try (randomFactorizationMap(B,B, InternalDegree => 1); false) else true
///

-- Tensoring homogeneous scalar factors of a cubic must keep their grading;
-- otherwise the resulting Koszul factorization cannot support graded Hom.
TEST ///
S = ZZ/101[a,b,c];
C = koszulMF({a,b,c}, a^3+b^3+c^3);
assert isWellDefined C
assert isHomogeneous dd^C
assert(potential C == a^3+b^3+c^3)
setRandomSeed 0;
f = randomFactorizationMap(C,C, Cycle => true, InternalDegree => 1);
assert(f != 0)
assert isHomogeneous f
assert all({0,1}, i -> degree f_i === {1})
assert isWellDefined f
assert isCommutative f

-- Different weights require different shifts in the tensor summands.
T = ZZ/101[x,y, Degrees => {2,3}];
D = koszulMF({x,y}, x^3+y^2);
assert isWellDefined D
assert isHomogeneous dd^D
assert(potential D == x^3+y^2)
assert(degree dd^D_1 === {2} and degree dd^D_2 === {4})
assert isHomogeneous dd^(Hom(D,D))
///

-- The tensor grading keeps the first factor's differential profile, so the
-- unit remains strict and the associator has degree zero.
TEST ///
S = ZZ/101[a,b,c];
A = ZZdfactorization {a,a^2};
B = ZZdfactorization {b,b^2};
C = ZZdfactorization {c,c^2};
U = ZZdfactorization(S^1,2);
assert(A**U == A and U**A == A)
assert(id_A**id_B == id_(A**B))
alpha = tensorAssociativity(A,B,C);
sigma = tensorCommutativity(A,B);
tau = tensorCommutativity(B,A);
debugLevel = 1;
assert isWellDefined alpha
assert isHomogeneous alpha
assert isCommutative alpha
assert all({0,1}, i -> degree alpha_i === {0})
assert isWellDefined sigma
assert isHomogeneous sigma
assert isCommutative sigma
assert(tau*sigma == id_(A**B))
debugLevel = 0;
///

-- Multigraded factors can have different differential profiles. Rebracketing
-- and swapping retain the corresponding internal twists.
TEST ///
S = ZZ/101[x,y, Degrees => {{1,0},{0,1}}];
A = ZZdfactorization {x,y};
B = ZZdfactorization {y,x};
AB = A**B;
assert isWellDefined AB
assert isHomogeneous dd^AB
assert(degree dd^AB_1 === {1,0} and degree dd^AB_2 === {0,1})
U = ZZdfactorization(S^1,2);
assert(A**U == A and U**A == A)
alpha = tensorAssociativity(A,B,A);
sigma = tensorCommutativity(A,B);
debugLevel = 1;
assert isHomogeneous alpha
assert isWellDefined alpha
assert isCommutative alpha
assert isHomogeneous sigma
assert isWellDefined sigma
assert isCommutative sigma
debugLevel = 0;
h = (x*id_A)**(y*id_B);
assert(h == (x*y)*id_AB)
assert isHomogeneous h
assert all({0,1}, i -> degree h_i === {1,1})
///

-- Tensor signs use the source summand indices, including for roots of unity
-- other than -1 and for negative homological degrees.
TEST ///
S = ZZ/7[x,y,z];
S.rootOfUnity = 2_S;
C = ZZdfactorization {x,y,z};
T = C**C;
assert isWellDefined T
assert isHomogeneous dd^T
assert(potential T == 2*potential C)
assert(id_C**id_C == id_T)
alpha = tensorAssociativity(C,C,C);
assert isHomogeneous alpha
assert isWellDefined alpha
assert isCommutative alpha
debugLevel = 1;
scan({{0,0},{1,0},{0,1},{-1,1},{1,2},{2,2}}, pair -> (
    setRandomSeed 0;
    f = randomFactorizationMap(C,C, Degree => pair#0,
        InternalDegree => 4, Cycle => true);
    g = randomFactorizationMap(C,C, Degree => pair#1,
        InternalDegree => 4, Cycle => true);
    h = f**g;
    assert(h != 0);
    assert(degree h === sum pair);
    assert isHomogeneous h;
    assert isWellDefined h;
    assert isCommutative h;
    ))
debugLevel = 0;
///

-- The image of delta alone need not consist of cycles in a p-complex.
-- Boundaries and their homotopy witnesses use delta^(p-1).
TEST ///
scan({ZZ/7[x,y,z], ZZ/5[a,b,c,d]}, S -> (
    S.rootOfUnity = 2_S;
    C := ZZdfactorization flatten entries vars S;
    p := period C;
    E := Hom(C,C);
    assert((dd^E)^p == 0);
    assert((dd^E)^(p-1) != 0);
    scan({-2,-1,0,1,2,3,4}, n -> (
        setRandomSeed 0;
        f := randomFactorizationMap(C,C,
            Boundary => true, Degree => n, InternalDegree => 2*p);
        assert(f != 0);
        assert isHomogeneous f;
        assert isCommutative f;
        -- Recheck the cache using every cyclic square and the same root of unity.
        assert isWellDefined f;
        assert isNullHomotopic f;
        h := nullHomotopy f;
        assert(degree h === n+p-1);
        assert isWellDefined h;
        assert isNullHomotopyOf(h,f);
        assert(homomorphism homomorphism' f == f);
        ));
    Z := ZZdfactorization toList(p:S^1);
    assert not isNullHomotopic id_Z;
    h := nullHomotopy id_Z;
    assert isWellDefined h;
    assert(degree h === p-1);
    assert not isNullHomotopyOf(h,id_Z);
    ));
///

-- The square across the end of the period must not be skipped.
TEST ///
S = QQ[x];
C = ZZdfactorization hashTable {
    1 => map(S^1,S^1,0),
    2 => map(S^1,S^1,{{x}}, Degree => 1)
    };
f = map(C,C,hashTable {0 => id_(C_0)});
assert not isCommutative f
assert isWellDefined f
f.cache.isCommutative = true;
assert not isWellDefined f
///

-- Amplitude homology uses incoming and outgoing products with complementary
-- lengths. Distinct ranks ensure their ambient modules cannot be confused.
TEST ///
K = QQ;
F0 = K^1;
F1 = K^2;
F2 = K^3;
F = ZZdfactorization hashTable {
    1 => map(F0,F1,{{1,0}}),
    2 => map(F1,F2,0),
    3 => map(F2,F0,0)
    };
assert isWellDefined F
assert((dd^F)^3 == 0)
assert(apply(toList(0..2), i -> rank homology(i,1,F)) === {1,1,3})
assert(apply(toList(0..2), i -> rank homology(i,2,F)) === {0,2,3})
assert(rank homology(-3,1,F) == 1)
assert(rank homology(4,2,F) == 2)
H = HH_1 F;
assert(period H == 3)
assert(dd^H == 0)
assert(apply(toList(0..2), i -> rank H_i) === {1,1,3})
assert(try (homology(0,0,F); false) else true)
assert(try (homology(0,3,F); false) else true)

-- A length-three identity string has zero homology for either amplitude.
G = ZZdfactorization {
    map(K^1,K^1,1), map(K^1,K^1,1), map(K^1,K^1,0)
    };
assert((dd^G)^2 != 0 and (dd^G)^3 == 0)
assert all({1,2}, j -> all(0..2, i -> homology(i,j,G) == 0))
///

-- The quotient must retain the grading of the middle module.
TEST ///
S = QQ[x,y, Degrees => {{1,0},{0,1}}];
F0 = S^1;
F1 = S^{{-1,0}};
F2 = S^{{-1,-1}};
F = ZZdfactorization hashTable {
    1 => map(F0,F1,{{x}}, Degree => {0,0}),
    2 => map(F1,F2,{{y}}, Degree => {0,0}),
    3 => map(F2,F0,0)
    };
assert isWellDefined F
assert((dd^F)^3 == 0)
H1 = homology(0,1,F);
H2 = homology(0,2,F);
H3 = homology(1,2,F);
assert(annihilator H1 == ideal(x*y))
assert(annihilator H2 == ideal x)
assert(annihilator H3 == ideal y)
assert(degrees H1 === {{0,0}})
assert(degrees H3 === {{1,0}})
assert all({H1,H2,H3}, isHomogeneous)
///

-- Periods, cyclic offsets and normalized differential keys.
TEST ///
R = QQ[x,y];
assert all({0,-1}, p -> (try ZZdfactorization(R,p) else null) === null)
scan({-4,-1,0,2,3,6}, k -> (
    C := ZZdfactorization(R,3,Base=>k);
    assert isWellDefined C;
    assert all(3,i -> rank C_i == if i == k%3 then 1 else 0);
    ))
F = ZZdfactorization{x,y};
G = ZZdfactorization hashTable {0 => F.dd_0, 1 => F.dd_1};
assert(G == F and isWellDefined G)
assert(F.dd_2 == F.dd_0 and F.dd_1 == F.dd_(-1))
assert(potential F == x*y and isFactorizationMorphism id_F)
h = map(F,F,hashTable{3 => id_(F_3)});
assert(h_3 == id_(F_3) and h_0 == 0)
assert(try (map(F,F,hashTable{0=>id_(F_0),2=>0*id_(F_0)}); false) else true)
assert(try (map(F,F,{id_(F_0),id_(F_1),0*id_(F_0)}); false) else true)
T = ZZdfactorization{x,x,y};
assert(try (map(T,F,i->id_(F_i)); false) else true)
z = map(T,T,hashTable{},Degree=>1);
assert(z == map(T,T,0,Degree=>1))
assert(isWellDefined z and isWellDefined map(T,T,0,Degree=>1))
oddMap = map(F,F,i->id_(F_i),Degree=>1);
assert(oddMap != id_F and oddMap != 1)
P = QQ[u,v,Degrees=>{{1,0},{0,1}}];
C = ZZdfactorization{0_P,u*v,u+v};
assert(apply(3,j->degree C.dd_(j+1)) == {{0,0},{1,1},{0,0}})
assert(not isHomogeneous C.dd_3 and C.dd_3 == map(P^1,P^1,{{u+v}}))
///

-- Relations in a presented module must survive retargeting a matrix.
TEST ///
R = QQ[x,y];
M = coker matrix{{x}};
N = coker matrix{{y}};
C = try ZZdfactorization{id_M,id_N} else null;
assert(C === null or not isWellDefined C or all(2,i -> isWellDefined C.dd_i))
a = map(M,N,matrix{{1_R}});
assert not isWellDefined a
U = ZZdfactorization{M,M};
V = ZZdfactorization{N,N};
assert(try (map(U,V,i->a); false) else true)
z = map(U,V,0);
assert(isWellDefined z and isFactorizationMorphism z)
bad = new ZZdFactorizationMap from apply(pairs z,(k,v) ->
    k => if k === symbol map then hashTable {1=>a,2=>a} else v);
assert(not isWellDefined bad and not isFactorizationMorphism bad)
F = ZZdfactorization{x,y};
D = ZZdfactorization{x,x};
D.dd = F.dd;
assert not isWellDefined D
///

-- A scalar may vanish on a torsion summand and be determined on a free one.
TEST ///
R = QQ[x,y];
M = coker matrix{{x}};
F = ZZdfactorization(M,2) ++ ZZdfactorization{x,y};
assert((dd^F)^2 == x*y*id_F and isWellDefined F)
assert((isdFactorization F)#0 and potential F == x*y)
assert(ring potential ZZdfactorization(R,2) === R)
assert(potential trivialMF(2,0,R^1,x) == x)
N = coker matrix{{y}};
T = trivialMF(M,x+y) ++ trivialMF(N,x+y);
assert((isdFactorization T)#0 and (dd^T)^2 == (potential T)*id_T)
D = trivialMF(M,x) ++ trivialMF(N,1_R);
assert not (isdFactorization D)#0
///

-- Endpoints, degree and cached flags under map operations.
TEST ///
R = QQ[x,y,z];
F = ZZdfactorization{x,y};
G = ZZdfactorization{x,z};
assert(try (id_F*id_G; false) else true)
m = id_(R^1);
f = map(F,F,{m,-m});
assert not isCommutative f
assert(f^2 == id_F and isCommutative(f^2))
g = map(F[1],F,{m,m},Degree=>-1);
I = image g;
assert(I == F[1] and isCommutative g)
assert(image g == I)
phi = id_R;
assert((phi F.dd) == F.dd and degree(phi F.dd) == -1)
assert((phi**F.dd) == F.dd and degree(phi**F.dd) == -1)
M = coker matrix{{x}};
T = ZZdfactorization{M,M};
assert(phi**(y*id_T) == y*id_T)
assert(instance(expression map(F,F,0),Expression))
assert(instance(expression map(F,F,hashTable{1=>m}),Expression))
///

-- Induced maps and inverses must include the component across the period.
TEST ///
R = QQ[x];
A = ZZdfactorization{0_R,0_R,0_R};
m = id_(R^1);
scan({-4,-2,2,3,5}, n -> (
    f := map(A,A,{m,2*m,3*m},Degree=>n);
    g := f^(-1);
    assert(degree g == -n and g*f == id_A and f*g == id_A);
    assert all(3,i -> g_(i+n)*f_i == id_(A_i));
    h := inducedMap(A,A,Degree=>n);
    assert(degree h == n and all(3,i -> h_i == m));
    assert(inducedMap(A,A,f) == f);
    ))
Q = ZZdfactorization{1_R,0_R};
B = Q ++ Q[1];
assert all(2,i -> HH_i B == 0)
e = extend(B,B,id_(B_1),(1,1),Verify=>true);
assert(e_1 == id_(B_1) and isCommutative e)
///

-- Induced differentials on subquotients must restrict or descend.
TEST ///
R = QQ[x];
A = ZZdfactorization{1_R,1_R};
m = id_(R^1);
f = map(A,A,{m,0*m});
assert not isCommutative f
scan({kernel,image,cokernel,coimage}, op ->
    assert(try (op f; false) else true))
R = QQ[x,y];
M = coker matrix{{x*y}};
F = trivialMF(M,y);
f = x*id_F;
e = extend(F,F,f_1,(1,1),Verify=>true);
assert(isCommutative e and e_1 == f_1)
scan({kernel,image,cokernel,coimage}, op -> (
    T := op f;
    assert(isWellDefined T and all(2,i -> T_i == op f_i) and (dd^T)^2 == y*id_T)))
///

-- A higher-period quasi-isomorphism must induce isomorphisms everywhere.
TEST ///
R = QQ[x];
A = ZZdfactorization{0_R,0_R,0_R};
m = id_(R^1);
h = map(A,A,{m,m,0*m});
assert isFactorizationMorphism h
assert(h_2 == 0 and homology(2,1,A) == R^1)
assert not isQuasiIsomorphism h
assert isQuasiIsomorphism id_A
assert isQuasiIsomorphism(h,Concentration=>(3,4))
assert not isQuasiIsomorphism(h,Concentration=>(-1,0))
assert isQuasiIsomorphism(h,Concentration=>(2,1))
assert not isQuasiIsomorphism(h,Concentration=>(-infinity,0))
scan({1,2}, j -> (
    assert(HH_j id_A == id_(HH_j A));
    assert all(3,i -> homology(i,j,h) == h_i);
    ))
J = map(R^2,R^2,{{0,1},{0,0}});
C = ZZdfactorization{J,J};
f = map(C,C,{transpose J,transpose J});
assert(isZZdComplex C and isWellDefined f and not isFactorizationMorphism f)
assert((try isQuasiIsomorphism f else false) === false)
///

-- Sparse zero differentials retain their period and their individual terms.
TEST ///
R = QQ[x];
F = ZZdfactorization{R^1,R^1,R^0,R^0};
assert(period prune F == 4 and prune F == F)
A = ZZdfactorization(R,3);
assert(R^1**A == A and A**R^1 == A and Hom(R^1,A) == A)
m = id_(R^1);
C = complex{m,0*m,m};
D = complex{m};
assert(Fold(map(D,C,0),2) == map(Fold(D,2),Fold(C,2),0))
assert(Fold(id_C,3) == id_(Fold(C,3)))
S = (ZZ/7)[s,t];
S.rootOfUnity = 2_S;
K = koszulComplex{s,t}; D = K[1];
u = map(D,K,k -> id_(K_k),Degree=>-1);
v = map(K,D,k -> id_(D_k),Degree=>1);
assert(isCommutative Fold(u,3) and isCommutative Fold(v,3))
assert(Fold(v*u,3) == Fold(v,3)*Fold(u,3))
///

-- Mixed Hom overloads preserve identities and agree with explicit folding.
TEST ///
R = QQ[x,y,z];
F = ZZdfactorization{x,y};
G = ZZdfactorization{x,z};
m = id_(R^1);
assert(instance(Hom(R,F),ZZdFactorization) and Hom(R,F) == Hom(R^1,F))
assert(Hom(m,id_F) == id_(Hom(R^1,F)))
h = Hom(id_F,m);
assert(h == id_(source h))
C = complex{m};
assert(Hom(id_C,id_F) == Hom(Fold(id_C,2),id_F))
assert(Hom(id_F,id_C) == Hom(id_F,Fold(id_C,2)))
assert(id_F**id_G == id_(F**G) and Hom(id_F,id_G) == id_(Hom(F,G)))
U = F ++ G;
assert isShortExactSequence(U^[1],U_[0])
///

-- Root-extension overloads and the period-two sign over a cubic extension.
TEST ///
R = QQ[x,y,z];
T = ZZdfactorization{x,y,z};
V = adjoinRoot(T,symbol w);
assert isZZdComplex Hom(V,V)
assert(Hom(id_V,id_V) == id_(Hom(V,V)))
assert isZZdComplex Hom(T,T,symbol w)
scan({symbol w,x}, u -> (
    g := Hom(id_T,id_T,u);
    assert(g == id_(source g));
    ))
S = ring V;
F = ZZdfactorization{sub(x,S),sub(y,S)};
assert isZZdComplex Hom(F,F)
///

-- Cone terms and suspension endpoints are checked in their own degrees.
TEST ///
R = QQ[x,y,z];
A = ZZdfactorization{R^2,R^3};
B = ZZdfactorization{R^5,R^7};
C = cone map(B,A,0);
assert all(2,i -> rank C_i == rank A_(i-1) + rank B_i)
F = ZZdfactorization{x,y,z};
D = cone id_F;
assert(period D == 3 and potential D == x*y*z)
assert((dd^D)^3 == x*y*z*id_D)
S = suspension F;
g = suspension id_F;
assert(source g == S and target g == S and g == id_S)
p = projectiveCover F;
j = injectiveCover F;
assert(isCommutative p and isCommutative j and kernel j == 0 and coker p == 0)
///

-- Unfolding uses the actual endpoints, including one-point intervals.
TEST ///
R = QQ[x];
F = ZZdfactorization{R^1,R^2};
scan({{-3,0},{1,2},{1,1}}, bounds -> (
    C := unfold(F,bounds);
    assert(concentration C == toSequence bounds);
    assert all(first bounds..last bounds,i -> C_i == F_i);
    ))
A = ZZdfactorization{R^1,R^1};
f = map(A,A,i->id_(R^1),Degree=>1);
g = unfold(f,{0,3});
assert(degree g == 1 and isCommutative g)
assert(concentration source g == (0,3) and concentration target g == (1,4))
assert all(0..3,i -> g_i == f_i)
S = adjoinRoot(3,R,symbol w);
B = ZZdfactorization{sub(x,S),0_S,0_S};
D = B[-1];
h = map(D,B,i -> id_(B_i),Degree=>1);
assert isCommutative h
u = unfold(h,{-3,3});
v = unfold(h^(-1),{-2,4});
assert(isWellDefined source u and isWellDefined target u and isCommutative u)
assert(v*u == id_(source u))
///

-- Duality on unequal ranks, odd maps and zero differentials.
TEST ///
Q = QQ[x,y];
A = ZZdfactorization{Q^2,Q^3};
assert(dual id_A == id_(dual A))
F = ZZdfactorization{x,y};
f = map(F[1],F,{id_(Q^1),id_(Q^1)},Degree=>1);
assert isCommutative f
g = dual f;
assert(degree g == 1 and isCommutative g)
T = ZZdfactorization{x,x,x};
h = dual(id_T,symbol w);
assert(h == id_(source h))
R = adjoinRoot(3,Q,symbol w);
D = ZZdfactorization{R^2,R^3,R^4};
assert(D[0] == D and period dual D == 3)
assert all(3,i -> rank (dual D)_i == rank D_(-i))
B = ZZdfactorization hashTable for i from 1 to 3 list i => D.dd_i;
assert(dual id_B == id_(dual B))
H = ZZdfactorization{sub(x,R),sub(y,R),sub(x+y,R)};
scan({-4,-2,-1,0,1,2,4}, k -> (
    E := H[-k];
    u := map(E,H,i -> id_(H_i),Degree=>k);
    assert(isCommutative u and isCommutative dual u);
    assert(dual(u^(-1))*dual u == id_(dual E));
    ))
///

-- Tensor caching must account for the root currently chosen in the ring.
TEST ///
R = (ZZ/7)[x,y];
R.rootOfUnity = 2_R;
F = ZZdfactorization{x,x,x};
G = ZZdfactorization{y,y,y};
T = F**G;
assert(T === F**G)
R.rootOfUnity = 4_R;
U = F**G;
V = (ZZdfactorization{x,x,x})**(ZZdfactorization{y,y,y});
assert(U == V and U != T and U === F**G)
R.rootOfUnity = 2_R;
assert(F**G === T)
P = QQ[x,y];
A = ZZdfactorization{x,x,x};
B = ZZdfactorization{y,y,y};
named = tensor(A,B,RootOfUnity=>symbol w);
assert(potential named == sub(x^3+y^3,ring named))
h = tensor(id_A,id_B,RootOfUnity=>symbol w);
assert(h == id_(source h))
P = QQ[x];
S = adjoinRoot(3,P,symbol w);
a = sub(x,S);
H = ZZdfactorization{a,a,a,a};
assert(try (H**H; false) else true)
///

-- A regrading preserves quotient relations, potentials and the user's variable.
TEST ///
P = QQ[x];
R = P/(x^2);
a = R_0;
F = ZZdfactorization{a,a};
assert isZZdComplex F
S = zeroOutDegrees R;
assert(S_0^2 == 0 and isZZdComplex zeroOutDegrees F)
M = coker matrix{{a}};
Z = zeroOutDegrees ZZdfactorization{M,M};
assert((ring Z)_0*id_(Z_0) == 0 and numgens Z_0 == 1)
T = QQ[w];
Z = adjoinRoot(3,P,w);
assert(toString Z_0 == "w")
B = zeroOutDegrees P;
a = B_0;
N = toBranchedCover(ZZdfactorization{a,a},w);
assert(toString (ring N)_0 == "w")
S = adjoinRoot(3,B,symbol u);
a = sub(B_0,S);
omega = S.rootOfUnity;
assert(omega^3 == 1 and omega != 1)
N = toBranchedCover(ZZdfactorization{a,a},symbol z);
assert(S.rootOfUnity === omega)
G = ZZdfactorization{a,a,a};
assert(potential(G**G) == 2*a^3)
-- Check the higher-period conversion on a presentation whose pushforward
-- has redundant generators. Its free generators have rank 4*4 over Q.
Q = adjoinRoot(4,B,symbol u);
A = ZZdfactorization toList(4:sub(B_0,Q));
D = A**A;
P4 = toBranchedCover(D,symbol z);
H = branchedToMF(P4,Q);
assert(period H == 4 and isFree H and rank H_0 == 4*rank D_0)
assert(potential H == -potential D)
///

-- Named constructions include the one-term, zero and finite-resolution cases.
TEST ///
P = QQ[x,y];
R = adjoinRoot(3,P,symbol w);
a = sub(x,R);
C = linearMF(a^3);
assert(period C == 3 and rank C_0 == 1 and potential C == a^3)
b = sub(y,R);
g = (1+R_0)*a^3-b^3;
C = linearMF g;
assert(period C == 3 and rank C_0 == 3 and potential C == g)
f = -2*x^2+3*x*y;
F = linearMF f;
assert(period F == 2 and potential F == f)
K = koszulMF({x,y},0_P);
assert(period K == 2 and isZZdComplex K)
assert(try (koszulMF({x},x+y); false) else true)
S = P/(x*y);
T = tailMF coker matrix{{S_0}};
assert(potential T == P_0*P_1)
Q = QQ[z];
H = tailMF((Q/(z^3))^1);
assert((dd^H)^2 == Q_0^3*id_H)
R = QQ[u,v,s,t];
G = ZZdfactorization gens R;
assert all(4,i -> potential fullCollapse(G,i,2) == product gens R)
///

-- The adjugate identity in small ranks, and the Moore matrix in finite characteristic.
TEST ///
R = QQ[x_1..x_9];
for n from 1 to 3 do (
    M := genericMatrix(R,n,n);
    F := adjointFactorization M;
    assert(F.dd_1 == M and (dd^F)^2 == det(M)*id_F);
    )
assert(try (adjointFactorization genericMatrix(R,2,3); false) else true)
E = map(R^0,R^0,0);
F = adjointFactorization E;
assert(ring F === R and period F == 2 and F.dd_1 == E and (dd^F)^2 == det(E)*id_F)
-- The determinant identity alone does not determine the adjugate over a quotient.
A = (ZZ/2)[a,b]/(a^2,b^2);
M = matrix{{a,b,0_A,1_A},{b,a,1_A,0_A},{1_A,0_A,a,b},{0_A,1_A,b,a}};
F = adjointFactorization M;
indices4 = toList(0..3);
assert all(4,i -> all(4,j -> F.dd_0_(i,j) == (-1)^(i+j)*
    det(submatrix(M,delete(j,indices4),delete(i,indices4)))))
M = diagonalMatrix toList(9:2_(ZZ/101));
F = adjointFactorization M;
assert(F.dd_0 == 2^8*id_(source M))
P = QQ[x,y];
S = P^{-2,-3}; T = P^{-1,-2};
scan({{{x^2,y^3},{x,y^2}},{{x^2,x*y^2},{x,y^2}}}, entries -> (
    M := map(T,S,entries,Degree=>1);
    F := adjointFactorization M;
    assert(F.dd_1 == M and source F.dd_0 == T and target F.dd_0 == S);
    assert(isHomogeneous F.dd and degree F.dd_0 == {3} and (dd^F)^2 == det(M)*id_F)))
F = mooreMF 7;
f = det F.dd_1;
assert(f != 0 and potential F == f)
assert(F.dd_0*F.dd_1 == f*id_(F_1) and F.dd_1*F.dd_0 == f*id_(F_0))
///

-- Independent matrix products after changes of basis at each cyclic term.
TEST ///
P = QQ[x,y];
checkProducts = (C,f) -> all(period C, i ->
    product(for j from 1 to period C list C.dd_(i+j)) == f*id_(C_i));
for d from 2 to 5 do (
    R := if d == 2 then P else adjoinRoot(d,P,symbol w);
    a := sub(x,R); b := sub(y,R);
    -- Conjugate each differential by independent basis changes at its two ends.
    -- Alternating triangular matrices give noncommuting intermediate factors.
    bases := apply(d,i -> map(R^2,R^2,
        if even i then {{1_R,(i+1)*a},{0,1}} else {{1_R,0},{(i+1)*b,1}}));
    F := ZZdfactorization for j from 1 to d list a * bases#((j-1)%d) * (bases#(j%d))^(-1);
    G := ZZdfactorization for j from 1 to d list b * bases#(j%d) * (bases#((j+1)%d))^(-1);
    assert checkProducts(F,a^d);
    assert checkProducts(G,b^d);
    assert checkProducts(F**G,a^d+b^d);
    assert checkProducts(dual F,-a^d);
    assert checkProducts(Hom(F,G),a^d-b^d);
    );
///

-- The Fermat family has the specified potential but omits this rank-one MCM module.
TEST ///
assert(try (rk1MCM2gen({2,2,2},7); false) else true)
P = (ZZ/7)[x_1..x_4];
cubic = sum(4, i -> P_i^3);
A = matrix {
    {x_1+x_4, -(x_2^2-x_2*x_3+x_3^2)},
    {x_2+x_3, x_1^2-x_1*x_4+x_4^2}
    };
assert(det A == cubic);
H = P/ideal cubic;
M = coker(A**H);
assert(rank M == 1 and numgens prune M == 2);
-- Depth over P is depth over H. Apply Auslander-Buchsbaum over P.
assert(dim P - pdim coker A == dim H and dim H == 3);

-- The two parameters of rk1MCM2gen satisfy u^2-u+1=0.
parameterRoots = select(toList(0..6), u -> (u^2-u+1)%7 == 0);
assert(parameterRoots == {3,5});
witnessIdeal = minors(1,A**H);
numberChecked = 0;
scan(permutations {2,3,4}, order -> (
    C := rk1MCM2gen(order,7);
    scan(parameterRoots, u -> scan(parameterRoots, v -> (
        specialize := map(H,ring C,{H_0,H_1,H_2,H_3,u_H,v_H});
        -- The first Fitting ideal is an isomorphism invariant of H-modules.
        -- Both possible cokernels have the same first Fitting ideal here.
        assert(minors(1,specialize C.dd_1) != witnessIdeal);
        assert(minors(1,specialize C.dd_0) != witnessIdeal);
        numberChecked = numberChecked + 1;
        )));
    ));
assert(numberChecked == 24);
///

-- Reconstruct tensor differentials in the indexed summands, including empty terms.
TEST ///
R = (ZZ/17)[x,y]; R.rootOfUnity = 4_R;
C = ZZdfactorization{x^2,y,x^2,y};
D = ZZdfactorization{y,x^2,y,x^2};
S = ZZdfactorization{R^{{-1}},R^3,R^0,R^2};
checkBlocks = (F,G) -> (
    T := F ** G;
    for i to 3 do (
        src := T_i; tar := T_(i-1);
        assert(indices src == apply(4,j -> {j,(i-j)%4}));
        blocks := table(indices tar,indices src,(j,k) ->
            map(component(tar,j),component(src,k),
                if j#0 == k#0 then (4_R)^(k#0)*(id_(F_(k#0)) ** G.dd_(k#1))
                else if j#0 == (k#0-1)%4 then F.dd_(k#0) ** id_(G_(k#1))
                else 0));
        assert(degree T.dd_i == degree F.dd_i and isHomogeneous T.dd_i);
        assert(T.dd_i == map(tar,src,matrix blocks,Degree=>degree F.dd_i));
        );
    );
checkBlocks(C,D);
checkBlocks(C++S,D);
checkBlocks(C++S,D++S);
///
