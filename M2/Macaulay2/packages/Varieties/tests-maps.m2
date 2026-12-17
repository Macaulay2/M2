TEST ///
  S = QQ[x_1..x_3];
  X = Proj S;
  phi1 = vars S
  G = sheaf target phi1
  F = sheaf source phi1
  --
  shphi = map(G,F,phi1)
  assert(source shphi === OO_X^3(-1))
  assert(target shphi === OO_X^1)
  assert(shphi.degree === 1)
  --
  phi = truncate(3,phi1);
  shphi2 = map(G,F,phi,3)
  assert(source shphi2 === OO_X^3(-1))
  assert(target shphi2 === OO_X^1)
  assert(shphi2.degree === 3)
  -- tests for dual
  shphi3 = map(sheaf target phi,F,phi,3)
  assert isWellDefined shphi3
  assert isWellDefined dual shphi3
  assert(shphi3.degree === 3)
  assert((dual shphi3).degree === 0)
  --
  shphi4 = map(G, sheaf source phi, phi)
  assert isWellDefined shphi4
  assert isWellDefined dual shphi4
  assert(shphi4.degree === 3)
  assert((dual shphi4).degree === 0)
  --
  isWellDefined map(OO_X^1, OO_X^0, 0)
///

TEST ///
  S = QQ[x_1..x_3];
  X = Proj S;
  phi = vars S;
  psi = (transpose phi)**S^{1:-2}
  shphi = sheaf phi
  assert(matrix entries shphi.map == matrix {{x_1, x_2, x_3}})
  shpsi = sheaf psi
  shphi*shpsi
  shphi3 = sheaf(phi, 3)
  shphi3*shpsi
///

TEST /// -- tests for cached saturation map M --> Gamma_* sheaf M
  S = QQ[x_1..x_4];
  X = Proj S
  -- zero sheaf
  N = sheaf coker vars S
  assert(N == 0)
  -- structure sheaf
  F = sheaf truncate(4,S^1)
  assert(F == OO_X^1)
  G = prune F
  assert isIsomorphic(F, G)
  h = G.cache.pruningMap
  assert(inverse h * h === id_F)
  assert(h * inverse h == id_G)
  assert isIsomorphism h
  assert isIsomorphism inverse h
  assert(prune h === id_G)
  assert(prune inverse h === id_G)
  -- cotangent bundle
  Omega = sheaf ker vars S;
  pOmega = prune Omega
  pMap = pOmega.cache.pruningMap
  assert(prune inverse pMap === id_pOmega)
  assert(source pMap === Omega)
  assert(target pMap === pOmega)
  sMap = Omega.cache.SaturationMap
  assert(source sMap === module Omega)
  assert(target sMap === module pOmega)

  F = sheaf comodule intersect(ideal(x_1,x_2,x_3), ideal(x_3,x_4))
  pF = prune F
  sMap = F.cache.SaturationMap
  assert(source sMap === module F)
  assert(target sMap === module pF)
///

TEST ///
  S = QQ[x_1..x_4];
  X = Proj S;
  -- TODO: add assertions
  F = sheaf comodule intersect(ideal(x_1,x_2), ideal(x_3,x_4))
  pF = prune F
  F = sheaf S^{5} / intersect(ideal(x_1,x_2), ideal(x_3,x_4))
  pF = prune F
  F = sheaf S^{5} / intersect(ideal(x_1,x_2,x_3), ideal(x_3,x_4))
  pF = prune F
  sMap = F.cache.SaturationMap
  shsMap = sheaf sMap
  lift shsMap
  F = sheaf comodule intersect(ideal(x_1,x_2), ideal(x_3,x_4))
  pF = prune F
  sMap = F.cache.SaturationMap
  pF.module.cache.pruningMap
  peek F.module.cache
  shsMap = sheaf(sMap,4)
  lift shsMap
///

TEST ///
  S = QQ[x_0..x_2];
  X = Proj S
  --TODO: check if things have already been pruned
  f = sheaf truncate(2, vars S)
  assert(f == prune f)
  assert all(4, i -> HH^i(f) == Ext^i(OO_X^1, f))
  assert all(4, i -> HH^i(f(1)) == Ext^i(OO_X^1(-1), f))

  F = sheaf coker (vars S)_{0,2}
  assert(Ext^2(F, f) == matrix(QQ, {{0, 1, 0}}))
  assert(source Ext^2(F, f) == Ext^2(F, source f))
  assert(target Ext^2(F, f) == Ext^2(F, target f))

  f = sheaf vars S ** OO_X(1)
  assert(HH^0 f == id_(QQ^3))
  f = sheaf vars S ** OO_X(-2)
  assert(source HH^2 f == HH^2 source f)
  assert(target HH^2 f == HH^2 target f)
  f = sheaf vars S ** OO_X(-3)
  assert(source HH^2 f == HH^2 source f)
  assert(target HH^2 f == HH^2 target f)

  kk = ZZ/101
  S = kk[x_0..x_3]
  X = Proj S
  K = dual ker vars S
  f = prune sheaf dual wedgeProduct(1,1,K)
  assert(f == prune f)
  --needsPackage "BGG"
  --cohomologyTable(source f, -5,5)
  assert(source HH^2 f == HH^2 source f)
  assert(target HH^2 f == HH^2 target f)
  assert(HH^2 f == matrix(kk, {{2}}))
  assert(HH^3 f == 0)

  kk = ZZ/2
  S = kk[x_0..x_2]
  X = Proj S
  K = ker vars S
  f = sheaf wedgeProduct(1,1,K)
  assert(f == prune f)
  assert(HH^2 f == 1)
  assert(HH^3 f == 0)

  S = QQ[x_0..x_3]
  R = S/ideal(x_0*x_1 - x_2*x_3)
  X = Proj R
  f = sheaf vars R ** OO_X(2)
  HH^0 f
///

TEST ///
  -- tests for concatenation
  debug Varieties
  f = sheaf vars(QQ[x,y,z])
  assert(SheafMap.concatRows(3:f) == f || f || f)
  assert(SheafMap.concatCols(3:f) == f |  f |  f)
  isWellDefined SheafMap.concatBlocks(3:5:f)
  isWellDefined matrix {{f,f},{f,f}}
///

TEST ///
  -- tests for tensor
  S = ZZ/11[x_0,x_1]
  X = Proj S
  -- f = sheaf truncate(1, vars S)
  m = random(S^3, S^{-1,-1})
  f = sheaf m
  f' = sheaf truncate(2, m)
  f'' = sheaf(m, 2)
  g = f ** f;
  assert isWellDefined g
  assert(f ** f == f' ** f')
  assert(f ** f == f'' ** f'')
///

TEST ///
  kk = ZZ/17
  S = kk[x_0..x_3]
  j = inducedMap (ambient ker vars S, ker vars S)
  I = ideal random(3, S)
  R = quotient I; X = Proj R;
  F = sheaf coker (vars R)_{1,3} -- skyscraper sheaf
  phi = jacobian R;
  psi = sheaf(phi // (j**R))
  OmegaX = coker psi;
  OmegaPX = target psi;
  a = inducedMap(OmegaX, OmegaPX)
  b = dual a
  HH^1(b)
  rank HH^2(psi)
  apply(3, i -> Ext^i(F, psi))
  Ext^2(F, psi)
  HH^2(psi)
///

/// -- TODO: re-enable
  S = kk[x,y,z]
  R = S/ideal(x)
  f = vars R
  f' = flattenMorphism f
  target f' == flattenModule target f
  source f' == flattenModule source f
///

TEST ///
  -- testing homology(SheafMap, SheafMap)
  S = QQ[x,y,z]
  X = Proj S
  g = sheaf(koszul_2 vars S, 4)
  assert(g != 0)
  f = sheaf koszul_3 vars S
  assert(0 == prune homology(g, f))

  g = sheaf koszul_1 vars S
  f = sheaf koszul_3 vars S * g(-3)
  -- The product is (2*x*z-y^2) * [x,y,z], so this pair is not a complex.
  assert(try (homology(g(-1), f); false) else true)

  S = QQ[x,y]
  X = Proj S
  g = sheaf koszul_1 vars S
  f = sheaf koszul_2 vars S * g(-2)
  assert(0 == prune homology(g, f))
///

TEST ///
  -- testing SheafMap == ZZ
  S = QQ[x,y]
  X = Proj S
  f = map(coker matrix{{x^2,y^2}}, , {{x}});
  assert(f != 0)
  g = sheaf f;
  assert(g == 0)
///

TEST ///
  -- testing homomorphism and homomorphism'
  S = QQ[x,y,z]
  X = Proj S
  --
  F = sheaf module truncate(3, S)
  G = F(1)
  H = Hom(F, G)
  v = random(H, QQ^1)
  h = homomorphism v
  assert(source h === F)
  assert(target h === G)
  assert(homomorphism' h === v)
  assert(sub(last coefficients matrix prune h, QQ) === v)
  --
  F = OO_X^1
  G = sheaf truncate(0, S^{1})
  H = Hom(F, G)
  v = random(H, QQ^1)
  h = homomorphism v
  assert(source h === F)
  assert(target h === G)
  assert(homomorphism' h === v)
///

TEST ///
  S = QQ[a..d];
  X = Proj S;
  I = ideal(a,b^3*c,b^4);
  F = sheaf module I;
  assert isWellDefined F
  H = Hom(F, OO_X^1/F);
  assert(QQ^15 === H)
  checkHoms = i -> (
      h := homomorphism H_{i};
      assert isWellDefined h;
      assert(source h === F);
      assert(target h === OO_X^1/F);
      assert(homomorphism' h === H_{i});
      hp := prune h;
      vp := homomorphism' hp;
      assert(vp == H_{i} and homomorphism vp == hp);
      assert(source homomorphism vp === source hp and target homomorphism vp === target hp);
      )
  scan(15, checkHoms)
  --
  H = prune sheafHom(F, OO_X^1/F)
  f = H.cache.pruningMap
  g = f^-1
  assert(g * f == id_(target g) and f * g == id_(target f))
  assert(prune(g * f) === prune id_(target g))
  assert(prune(f * g) === prune id_(target f))
///

TEST ///
  -- Two equal graded submodules can have different ordered generators.
  S = QQ[x,y,z]
  A = S^{1}
  B = truncate(0, A, MinimalGenerators => false)
  M = image basis(0, A) -- image {-1} | x y z |
  N = image basis(0, B) -- image {-1} | z y x |
  assert(id_M === inducedMap(M, N))
///

TEST ///
  -- testing inverse
  S = QQ[x,y,z]
  X = Proj S
  f = map(OO_X^1, OO_X^1, truncate(2, id_(S^1)), 2)
  assert isWellDefined inverse f
  assert isIsomorphism(f * inverse f)
  assert isIsomorphism(inverse f * f)
  assert(prune(inverse f * f) === id_(OO_X^1))
  assert(prune(f * inverse f) === id_(OO_X^1))
  --
  f = map(sheaf truncate(2, S^1), OO_X^1, truncate(2, id_(S^1)), 2)
  assert isWellDefined f
  assert isWellDefined inverse f
  assert isIsomorphism(f * inverse f)
  assert isIsomorphism(inverse f * f)
  assert(prune(inverse f * f) === id_(OO_X^1))
  assert(prune(f * inverse f) === id_(OO_X^1))
  --
  f = map(OO_X^1, sheaf truncate(2, S^1), truncate(2, id_(S^1)), 2)
  assert isWellDefined inverse f
  assert isIsomorphism(f * inverse f)
  assert isIsomorphism(inverse f * f)
  assert(prune(inverse f * f) === id_(OO_X^1))
  assert(prune(f * inverse f) === id_(OO_X^1))
  --
  f = map(sheaf truncate(2, S^1), sheaf truncate(2, S^1), truncate(2, id_(S^1)), 2)
  assert isWellDefined inverse f
  assert isIsomorphism(f * inverse f)
  assert isIsomorphism(inverse f * f)
  assert(prune(inverse f * f) === id_(OO_X^1))
  assert(prune(f * inverse f) === id_(OO_X^1))
///

TEST ///
  -- tests for isIsomorphic
  S = QQ[x_0..x_13]
  X = Proj S
  M = truncate(1, S^1)
  F = sheaf M
  --elapsedTime assert isIsomorphic(M, module F); -- 3.6s --NOW DOES NOT FINISH
  --elapsedTime assert isIsomorphic(OO_X^1, F)    -- 8.4s -> 3.1s --NOW DOES NOT FINISH
  elapsedTime assert isIsomorphic(OO_X^1, prune F)
///


TEST ///
  -- tests for consistent truncations
  S = QQ[x,y,z]
  X = Proj S
  M = image vars S
  F = OO_X^1
  G = sheaf M
  f = id_M
  assert(sheaf f === id_G)
  assert isWellDefined sheaf(f, 1)
  assert isWellDefined sheaf(f, 2)
  assert(prune sheaf(f,  4) === id_F)
  assert(prune sheaf(f, -4) === id_F)
  assert(prune sheaf(f,  6) === id_F)

  m = inducedMap(S^1, image vars S)
  f = sheaf m
  g = inverse f
  assert(f * g  == id_F)
  assert(g * f === id_G)

  f = sheaf(m, 4)
  g = inverse f
  assert(prune g      === id_F)
  assert(prune(f * g) === id_F)
  assert(prune(g * f) === id_F)
///

TEST ///
  -- tests for inducedMap
  K = ZZ/11
  S = K[x,y,z,t]
  P = Proj S
  F = sheaf cokernel map(S^{1},S^{-1, 3:-2}, {{y*z-x*t, z^3-y*t^2, x*z^2-y^2*t, y^3-x^2*z}})
  f = map(F, OO_P^1(1), map(module F, , {{1}}))
  assert isWellDefined f
  g = inducedMap(source f, ker f)
  assert isWellDefined g
  assert(g === sheaf inducedMap(module source f, module ker f))
///

///
  -- tests for connectingExtMap
  K = ZZ/11
  S = K[x,y,z,t]
  P = Proj S
  J = ker map(K[u,v], S, {u^4, u^3*v, u*v^3, v^4})
  p = sheaf inducedMap(S^1/J, S^1)
  assert(1 == rank connectingExtMap(0, OO_P^1, p ** OO_P(1)))

  R = K[x,y,z]/x
  X = Proj R
  f = sheaf sub(vars prune R, R)
  -- TODO: this LengthLimit should really be unnecessary
  assert(1 == rank connectingExtMap(0, OO_X^1, f, LengthLimit => 5))
///

TEST ///
  -- tests for factoring
  X = Proj QQ[x,y,z]
  S = ring X
  K = koszul vars S
  -- given f: A-->C and g: A-->B, then find (f//g): B-->C such that (f//g) o g = f
  f = sheaf K.dd_2
  g = sheaf inducedMap(coker K.dd_3, K_2)
  h = g \\ f
  -- TODO: tests this more thoroughly, since in general == may be best we can hope for
  assert(h * g === f)
  -- given f: A-->C and g: B-->C, then find (f//g): A-->B such that g o (f//g) = f
  g = sheaf inducedMap(K_1, ker K.dd_1)
  h = f // g
  assert(g * h === f)
///

///
  -- tests for cotangentSurjection
  S = QQ[x,y,z,w]
  P = Proj S
  I = ideal(x*w-y*z)
  R = S/I
  X = Proj R
  f = cotangentSurjection X
  assert isWellDefined f
  assert(prune ker f == OO_X(-2))

  use S
  J = minors(2,matrix{{x,y,z},{y,z,w}})
  R = S/J
  X = Proj R
  f = cotangentSurjection X
  assert isWellDefined f
  assert isIsomorphic(prune ker f, sheaf(J/J^2**R))
///


///
  -- tests for embeddedToAbstract
  S = (ZZ/17)[x,y,z]
  I = ideal(x^5+y^5+z^5)
  X = Proj(S/I)
  assert not isSurjective embeddedToAbstract(X)
///
///
  -- Slow test! Use this as benchmark to speed things up or only run it occasionally
  S = (ZZ/17)[x,y,z,w]
  I = ideal(x^4+y^4+z^4+w^4)
  X = Proj(S/I)
  assert(rank embeddedToAbstract(X) == 19)
///

TEST ///
   S = (ZZ/3)[x,y,z]
   I = ideal(x^3*y+y^3*z+z^3*x)
   R = S/I
   X = Proj R
   L = sheaf module ideal(x,y)
   L2 = L^**2
   assert(Hom(OO_X, prune L2) ==  Hom(OO_X, L2))
///

TEST ///
  S = (ZZ/2)[x,y,z,w]
  I = ideal(x^3+x^2*y+y^3+x*y*z+z^3+w^3)
  R = S/I
  X = Proj R
  B = sheaf coker map(R^{21:{-1}, {-2}}, ,
      matrix {{y+z, x+z, 0, y, x+y, x, x, w^2, w^2, 0, x*y+y*z, x*z+z^2, x^2+y*z+z^2, w^2, 0, 0, w^2, w^2, 0, x*w, y*w+z*w, y*w},
	  {z, y+z, w, x+y, x, x+y+z, 0, w^2, 0, w^2, x*y+x*z+y*z, x^2+x*y+y^2+x*z+z^2, x*y+x*z+z^2, 0, 0, w^2, w^2, w^2, 0, x*w+y*w, x*w+z*w, z*w},
	  {y+z, y, w, y, y, y, x+y, w^2, w^2, 0, y^2, y*z, y^2+z^2, w^2, 0, w^2, w^2, w^2, w^2, y*w, y*w+z*w, 0},
	  {w, 0, 0, 0, w, 0, w, x*y+y^2+x*z+z^2, x*y+y*z+z^2, x^2+x*z+y*z, y*w, x*w, 0, x*y+y^2+x*z, x*y+y^2+x*z, x*y+y^2+x*z, x*y+y*z+z^2, x*y+y^2, z^2, w^2, w^2, 0},
	  {0, 0, 0, w, 0, 0, w, x*y+y*z+z^2, x*y+y*z+z^2, x*y+y^2+x*z, x*w+y*w, y*w, z*w, x^2+x*y+y^2+y*z, x*y+y^2+x*z, x*y+y*z, y^2+x*z+y*z, x*y+x*z+y*z+z^2, x*y+y^2, 0, w^2, 0},
	  {y+z, y, 0, z, x, y+z, z, 0, w^2, w^2, y^2, y*z, 0, 0, 0, 0, w^2, 0, w^2, y*w, 0, z*w},
	  {0, w, 0, w, 0, w, 0, 0, x*y+y^2+x*z+z^2, 0, x*w+y*w, x*w, x*w+y*w, x*y+y^2+x*z, x^2+x*z+y*z, x*z, x*y+y*z+z^2, z^2, y^2+x*z+y*z+z^2, 0, 0, w^2},
	  {x+z, x, 0, x+z, y, y+z, y, w^2, 0, 0, x^2+x*y+x*z+y*z, x*y+y*z+z^2, y^2+x*z+y*z+z^2, w^2, 0, 0, 0, 0, w^2, y*w, x*w+y*w+z*w, y*w+z*w},
	  {z, y, w, x+y, z, y+z, y+z, w^2, 0, w^2, y^2, y*z, y*z, w^2, 0, w^2, w^2, 0, w^2, z*w, z*w, z*w},
	  {w, w, 0, 0, 0, 0, 0, x^2+x*y+y^2+y*z, 0, x*y+z^2, 0, y*w, x*w+y*w, x*y+y^2+x*z, 0, y^2+x*z+y*z+z^2, x*y+y*z+z^2, x*y+z^2, x*z, w^2, 0, 0},
	  {0, 0, 0, 0, 0, w, 0, 0, x*y+y*z+z^2, 0, x*w+y*w, x*w, z*w, y^2+x*z+z^2, x*y+y^2+x*z, x*y+x*z+y*z+z^2, x^2+y^2+z^2, x*y+y^2+x*z+y*z, x*y+z^2, w^2, 0, 0},
	  {x+y, z, w, y, z, y, z, 0, 0, w^2, y*z, z^2, y^2, w^2, 0, 0, w^2, w^2, 0, 0, 0, z*w},
	  {w, 0, 0, 0, 0, w, 0, x*y+y*z+z^2, x^2+y^2+z^2, x*y+y^2+x*z, x*w+y*w+z*w, y*w+z*w, x*w+y*w, x*y+y^2+x*z, y^2+x*z+z^2, y*z, x*y+y*z+z^2, y^2+y*z+z^2, x*y+y*z+z^2, w^2, w^2, 0},
	  {y+z, x, 0, z, y+z, y, y, 0, w^2, w^2, z^2, y^2+z^2, y^2+y*z, 0, 0, w^2, 0, 0, 0, 0, z*w, z*w},
	  {y+z, z, 0, y, 0, x+y, y+z, w^2, w^2, 0, y*z, z^2, y*z+z^2, w^2, 0, w^2, 0, w^2, 0, z*w, z*w, y*w},
	  {0, 0, x, 0, 0, 0, 0, y*w+z*w, x*w+y*w+z*w, x*w+y*w+z*w, 0, w^2, w^2, x*w+z*w, 0, z*w, y*w, x*w, 0, z^2, x^2+y^2+z^2, x*y+x*z},
	  {0, 0, x+z, 0, 0, 0, 0, x*w+y*w, x*w, z*w, 0, 0, w^2, x*w+y*w, 0, x*w+y*w, x*w+y*w+z*w, x*w, y*w+z*w, x^2+x*y+y^2+z^2, x*y+x*z+y*z, y^2+y*z+z^2},
	  {0, w, 0, 0, w, w, w, 0, x*y+y*z+z^2, 0, x*w, x*w+y*w+z*w, x*w+y*w, x*y+y^2+x*z, x*y+y^2+x*z, x^2+y^2+x*z+z^2, x*y+y*z+z^2, y^2+x*z+y*z+z^2, x*y+y^2+x*z, 0, 0, 0},
	  {0, 0, x+y, 0, 0, 0, 0, y*w, y*w+z*w, y*w+z*w, w^2, w^2, w^2, y*w, z*w, y*w, y*w, y*w, y*w, y^2+y*z+z^2, y*z, y^2+y*z+z^2},
	  {0, 0, 0, w, w, w, 0, x*y+y*z+z^2, x*y+y*z+z^2, x*y+y^2+x*z, x*w+y*w+z*w, x*w+y*w+z*w, x*w+z*w, x*y+y^2+x*z, x*y+y^2+x*z, y^2+x*z+y*z+z^2, x*y+y*z+z^2, x^2+x*y+z^2, y^2+x*z+y*z+z^2, 0, 0, 0},
	  {0, 0, 0, 0, 0, 0, w, 0, 0, 0, y*w, y*w, x*w, x*y+y^2+x*z, 0, x*y+y*z+z^2, x*y+y*z+z^2, x*y+y^2+x*z, x^2+x*y+y^2+x*z+y*z, w^2, 0, 0},
	  {0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, w, w, w, w, w, y, y+z, x}})
  assert(rank Hom(B, OO_X) == 15)
///

TEST /// -- matrix representatives and their canonical source truncations
    S = QQ[x,y,z]; X = Proj S; O = OO_X^1
    wrong = f -> try (f(); false) else true
    assert wrong(() -> map(O,O,id_((QQ[u,v])^1)))
    bad = map(S^1,comodule ideal x,{{1}})
    assert(isHomogeneous bad and not isWellDefined bad)
    assert wrong(() -> map(O,sheaf(X,source bad),bad))
    assert wrong(() -> map(O,O,map(S^1,S^1,{{1+x}})))
    assert wrong(() -> map(O,O,inducedMap(S^1,module ideal x),1))
    assert wrong(() -> map(O,O,id_(S^1),Degree=>infinity))
    I = module ideal(x); J = module ideal(y)
    phi = x * id_(S^1)
    f = map(sheaf(X,I),O,phi)
    assert(isWellDefined f and degree matrix f === {1})
    assert(inducedMap(S^1,I)*matrix f == phi)
    assert wrong(() -> map(sheaf(X,J),O,phi))
    -- The representative of the identity may have a different generator order.
    N = image matrix{{z,y,x}}
    g = map(O,O,inducedMap(S^1,N),1)
    assert(source g === O and target g === O and isWellDefined g)
    assert(matrix g == inducedMap(S^1,source matrix g))
    m = ideal vars S
    A = S^1/(m * ideal x); B = S^1/ideal x
    assert isWellDefined map(sheaf(X,A),sheaf(X,B),id_A,2)
    assert isWellDefined map(sheaf(X,B),sheaf(X,A),id_B,2)
///

TEST /// -- explicit endpoints survive sheafification, copying and zero maps
    S = QQ[x,y,z]; X = Proj S; A = Spec S
    O = OO_X^1; Z = OO_X^0
    f = sheaf(X,id_(S^1),2)
    assert(variety S === A and variety f === X and f.degree === 2)
    assert(sheaf f === f and map(O,O,f) === f)
    assert(isWellDefined map(O,,id_(S^1),Degree=>2))
    assert(isWellDefined map(,O,id_(S^1),Degree=>2))
    assert(source map(O,module Z,0) === Z and target map(module O,Z,0) === O)
    assert(variety map(module O,O,-2) === X)
    assert(try (map(O,OO_A^1,0); false) else true)
    assert(try (random(O,OO_A^1); false) else true)
    g = map(O,O,f,Degree=>3)
    assert(g.degree === 3 and matrix g == inducedMap(S^1,source matrix g))
    assert(f.degree === 2 and isWellDefined f)
    L = sheaf(X,ideal x); inc = inducedMap(O,L,f)
    assert(source inc === L and target inc === O and inc.degree === 2)
    assert(matrix inc == inducedMap(S^1,source matrix inc))
    assert(isWellDefined id_Z and isWellDefined map(O,Z,0,Degree=>42))
///

TEST /// -- induced inclusions, projections and descent in the named presentations
    S=QQ[x,y]; X=Proj S; O=OO_X^1; P=sheaf(X,S^1/ideal x); I=sheaf(X,ideal x);
    i=inducedMap(O,I); q=inducedMap(P,O);
    assert(matrix i==map(S^1,module I,{{x}}) and source i===I and target i===O)
    assert(matrix q==map(module P,S^1,{{1}}) and q*i==0)
    assert(inducedMap(P,O,id_P)==q and inducedMap(P,P,q)==id_P)
    J=sheaf(X,ideal(x^2)); j=inducedMap(O,J);
    f=sheaf(X,map(S^1,S^1,{{x}},Degree=>{1}),2);
    h=inducedMap(J,I,f);
    assert(source h===I and target h===J and degree h==={1} and h.degree===2 and j*h==f*i)
    assert(inducedMap(O,O,f)===f)
    -- The old target has an extra relation in the second coordinate.
    -- It creates no ambiguity in lifting into the first summand.
    B=S^2/image matrix{{0},{x}}; U=image (S^2)_{0}; V=sheaf(X,U)
    n=sheaf(X,map(B,S^1,{{y},{0}},Degree=>{1})); a=inducedMap(V,O,n)
    assert(matrix a==map(U,S^1,{{y}},Degree=>{1}) and inducedMap(target n,V)*a==n)
    fail=n->try(n();false) else true
    assert(fail(()->inducedMap(O,P,id_P)) and fail(()->inducedMap(O,P,id_O)))
    assert(fail(()->inducedMap(sheaf(X,ideal y),O,f)))
    assert(fail(()->inducedMap(O(1),O,id_O)) and fail(()->inducedMap(O,OO_(Spec S)^1)))
///
TEST /// -- inducedMap verifies sheaf containment and descent beyond the module cutoff
    S=QQ[x,y]; X=Proj S; O=OO_X^1; T=sheaf(X,truncate(3,S^1)); j=inducedMap(O,T)
    h=inducedMap(T,O); assert(source h===O and target h===T and h.degree===3)
    assert(j*h==id_O and h*j==id_T and h==inducedMap(T,O,Verify=>false))
    assert(inducedMap(T,O,id_O)==h and isWellDefined h)
    P=sheaf(X,S^1/ideal x); m=ideal vars S; A=sheaf(X,S^1/(m*ideal x));
    q=inducedMap(P,A); u=inducedMap(A,P,id_O); v=inducedMap(A,P,id_P);
    assert(q*u==id_P and u*q==id_A and v==u and inducedMap(A,P)==u)
    c=prune u; assert(c==u and inducedMap(target c,source c,c)===c)
    -- Division by y has degree -1 on the point, so landing in target
    -- degrees >=3 requires source degrees >=4.
    M=module P; D=truncate(1,M); inc=inducedMap(M,D);
    f=map(P,P,map(M,D,inc // (y*id_M),Degree=>{-1}),1)
    L=sheaf(X,truncate(3,M)); a=inducedMap(L,P,f); b=inducedMap(P,L)
    assert(source a===P and target a===L and a.degree===4 and degree a==={-1})
    assert(b*a==f and (y*b)*a==id_P and isWellDefined a)
    assert(b*inducedMap(L,P,2*f)==2*f and inducedMap(L,P,f)==a)
    K=sheaf(X,S^1/ideal(x,y)); z=map(O,K,0,Degree=>infinity)
    assert(inducedMap(O,O,z)==0 and inducedMap(P,K,z)==0)
    w=inducedMap(O,K,z,Degree=>{3})
    assert(w==0 and degree w==={3} and isWellDefined w)
///
TEST /// -- induced maps on Proj over the integers distinguish vertex and vertical support
    S=ZZ[x,y]; X=Proj S; O=OO_X^1; P=sheaf(X,S^1/ideal(2,x))
    L=sheaf(X,truncate(2,module P)); i=inducedMap(P,L); j=inducedMap(L,P)
    assert(i*j==id_P and j*i==id_L and isWellDefined j)
    T=sheaf(X,ideal(2,x)); assert(try (inducedMap(T,O); false) else true)
///

TEST /// -- assembling and composing differentials from distinct cutoffs
    S = QQ[x,y,z]; X = Proj S; O = OO_X^1; i = id_O
    t = sheaf(X,id_(S^1),2); u = sheaf(X,id_(S^1),3)
    matches = (f,m,d) -> (
        D := truncate(d, source m, MinimalGenerators=>true);
        source f === sheaf(X,source m) and target f === sheaf(X,target m)
        and isWellDefined f and matrix f * inducedMap(source matrix f,D) == m * inducedMap(source m,D))
    assert matches(t++u,id_(S^2),3)
    assert matches(i*t,id_(S^1),2)
    assert matches(u*t,id_(S^1),3)
    assert matches(matrix{{i,t},{u,i}},matrix{{1_S,1_S},{1_S,1_S}},3)
    a=koszul(1,vars S); b=koszul(2,vars S)
    assert matches(sheaf(X,a,3)*sheaf(X,b,2),a*b,3)
    n=map(S^{1},S^1,{{1}},Degree=>{-1})
    f=sheaf(X,id_(target n),2)*sheaf(X,n,0)
    assert(degree matrix f === {-1} and matches(f,n,3))
    h=sheaf(X,x*id_(S^1)); j=sheaf(X,y*id_(S^1))
    assert matches(h|j,map(S^1,S^2,{{x,y}},Degree=>{1}),2)
    assert(try (h|i; false) else true)
    p=map(O,OO_X^2,map(S^1,S^2,{{1,0}}))
    assert(try (matrix{{i,p},{p,i}}; false) else true)
    T = sheaf(X,coker vars S)
    a = sheaf(X,inducedMap(module T,S^1))
    b = sheaf(X,x*id_(S^1),2)
    assert(matrix a != 0 and a == 0 and isWellDefined(a++b) and isWellDefined(a||b))
    -- Inverse of a pruning isomorphism must have the original endpoints.
    I = sheaf(X,module ideal vars S)
    j = (prune I).cache.pruningMap
    v = inverse j
    assert(source v === target j and target v === source j)
    assert(v*j - id_(source j) == 0 and j*v - id_(target j) == 0)
///

TEST /// -- two-sided inverses, even when one presentation has finite-length defects
    S = QQ[x,y,z]; X = Proj S; O = OO_X^1
    M = S^1; K = M/(ideal vars S)^3
    epi = sheaf(X,map(M,S^2,{{1,0}}))
    mono = sheaf(X,map(S^2,M,{{1},{0}}))
    assert(isSurjective epi and not isInjective epi)
    assert(isInjective mono and not isSurjective mono)
    assert all({epi,mono,sheaf(X,x*id_M)}, f -> try (inverse f; false) else true)
    f = sheaf(X,map(S^{-3},M++K,{{1,0}},Degree=>{3}))
    g = inverse f
    assert(source g === target f and target g === source f and degree g === {-3})
    assert(inverse g === f and g*f == id_(source f) and f*g == id_(target f))
    -- Verify both products as module maps on a common tail, independently of == on sheaves.
    checkProduct = (a,b) -> (
        T := truncate(max(6,b.degree,a.degree-first degree b),module source b);
        matrix a * inducedMap(source matrix a,T,matrix b,Degree=>degree b) == inducedMap(module source b,T))
    assert(checkProduct(f,g) and checkProduct(g,f))
    i = sheaf(X,inducedMap(M,truncate(2,M)))
    a = isomorphism(O,source i)
    assert(source a === source i and target a === O and isIsomorphism a)
    assert(inverse a*a == id_(source i) and a*inverse a == id_O)
    A = sheaf(X,module ideal x); B = sheaf(X,module ideal y)
    prune A; prune B
    b = isomorphism(A,B)
    assert(source b === B and target b === A and b*inverse b == id_A)
///

TEST /// -- valid sheaf maps with a shared cache retain their own arithmetic
    S=QQ[x,y]; X=Proj S; O=OO_X^1; i=id_O
    changeMatrix=m->new SheafMap from (pairs i / (p->if p#0===symbol map then symbol map=>m else p))
    f=changeMatrix(2*matrix i); z=changeMatrix(0*matrix i)
    assert(f.cache===i.cache and z.cache===i.cache and isWellDefined f and isWellDefined z)
    tail=map(O,O,i,Degree=>2)
    assert(i==tail and f!=tail and i==tail and z!=tail)
    -- Prime the identity shortcut on both sides of a change of presentation.
    A=sheaf(X,truncate(1,module O)); j=id_A; a=i*j; b=j*i
    assert(A=!=O and (f*j-2*a)==0 and (j*f-2*b)==0)
    assert(inverse i==i); h=inverse f
    assert(matrix h*matrix f==matrix i and matrix f*matrix h==matrix i)
    assert(inverse h===f and 8*matrix(f^(-3))==matrix i and matrix(i^(-3))==matrix i)
    assert(try (inverse z; false) else true)
    assert(try (z^(-1); false) else true)
///

TEST /// -- composition and pruning in different presentations
    S=QQ[a..d]; X=Proj S
    A=sheaf(X,module ideal a); B=sheaf(X,module ideal b); C=sheaf(X,module ideal c)
    h=(id_A*id_B)*id_C; j=id_A*(id_B*id_C)
    expected=map(module A,module C,{{1_S}})
    assert(h == j and matrix h == expected*inducedMap(module C,source matrix h))
    assert(prune h == prune(id_A*id_B)*prune id_C and prune prune h === prune h)
    O=OO_X^1; U=sheaf(X,truncate(2,S^1)); V=sheaf(X,truncate(3,S^1))
    pu=prune U; u=pu.cache.pruningMap
    pv=prune V; v=pv.cache.pruningMap
    HH^0 U(>=2)
    assert(pu === O and pv === O and source u === U and source v === V)
    assert(prune u === id_O and prune v === id_O)
    assert(id_O*id_U == u and id_O*id_V == v and id_O*id_U == u)
    K=sheaf(X,coker vars S); M=S^1++module K
    i=sheaf(X,id_M); e=sheaf(X,map(M,M,{{1,0},{0,0}}))
    assert(matrix i != matrix e and i == e and e == 1 and i-e == 0)
    assert(try (map(O,O,0)+map(K,K,0); false) else true)
    assert(try (id_O+sheaf(X,a*id_(S^1)); false) else true)
///

TEST /// -- the least cutoff can be strictly between the full module and the supplied tail
    S=QQ[x,y]; X=Proj S; M=S^1/ideal x; P=sheaf(X,M)
    T=truncate(1,M,MinimalGenerators=>false)
    n=map(M,T,inducedMap(M,T) // (y*id_M),Degree=>{-1})
    f=map(P,P,n,1); high=map(P,P,f,Degree=>4)
    -- y is invertible on the support [0:1]. Division by y extends to M_{>=1}.
    assert(degree n === {-1} and y*n == inducedMap(M,T))
    scan({prune high,lift high}, h -> (
        assert(h.degree === 1 and degree h === {-1} and isWellDefined h);
        assert(source h === P and target h === P);
        assert(matrix h*inducedMap(source matrix h,source matrix high) == matrix high);
        assert(prune h === h)))
    -- Rebuild independently at a third cutoff.
    assert(matrix prune map(P,P,f,Degree=>3) == matrix prune high)
    z=sheaf(X,map(M,M,0,Degree=>{2}),3)
    assert(degree prune z === {2} and prune z == 0)
///

TEST /// -- homology uses the zero-composite condition on Proj
    S=QQ[x,y,z]; X=Proj S; O=OO_X^1; K=coker vars S
    m=map(S^1++K,S^3,matrix{{1_S,0,0},{0,1,0}})
    n=map(S^3,S^1,{{0},{1_S},{0}})
    assert(m*n != 0 and dim image(m*n) == 0)
    assert(homology(sheaf(X,m),sheaf(X,n)) == O)
    assert(homology(sheaf(X,m,3),sheaf(X,n,2)) == O)
    assert(try (homology(id_O,id_O); false) else true)
    Y=Proj(QQ[u,v]); N=OO_Y^1
    assert(try (homology(map(O,O,0),map(N,N,0)); false) else true)
///

TEST /// -- independently constructed sections and different source cutoffs
  S=QQ[a..d]; X=Proj S; F=sheaf(X,module ideal(a,b^3*c,b^4)); G=OO_X^1/F
  M=module F; N=module G; D=truncate(4,M,MinimalGenerators=>false)
  B=basis(0,Hom(D,N))
  assert(numColumns basis(0,Hom(M,N)) == 14 and numColumns B == 15)
  assert(apply({2,3},t->numColumns basis(0,Hom(truncate(t,M),N))) == {14,15})
  checkRoundTrip=f->(
      c:=homomorphism' f; g:=homomorphism c;
      T:=truncate(max(5,f.degree,g.degree),M);
      assert(source g === F and target g === G);
      assert(matrix g * inducedMap(source matrix g,T) == matrix f * inducedMap(source matrix f,T));
      assert((homomorphism' map(G,F,f,Degree=>5)) == c);
      assert((homomorphism' prune f) == c))
  scan(15,j->checkRoundTrip map(G,F,homomorphism B_{j},4))
  -- A linear combination containing the section that cannot act on the full source.
  checkRoundTrip map(G,F,homomorphism(B_{3}+7*B_{12}),4)
///

TEST /// -- sections of a point, Hom options, and separate coordinate contexts
  S=QQ[x,y]; X=Proj S; O=OO_X^1; P=sheaf(X,S^1/ideal x)
  V=Hom(O(3),P)
  assert(rank V==1 and numColumns basis(0,Hom(module prune O(3),module prune P))==0)
  h=homomorphism V_{0}
  assert(source h===O(3) and target h===P and isWellDefined h and homomorphism' h===V_{0})
  -- A copy can share auxiliary storage and represent a different map.
  k=new SheafMap from (pairs h / (p->if p#0===symbol map then symbol map=>-matrix h else p))
  assert(isWellDefined k and k.cache===h.cache and homomorphism' k===-V_{0})
  -- Both abstract vector spaces have rank one. Each saved column must
  -- still evaluate between its own sheaves after the other group is used.
  W=Hom(P,P(-1)); w=W_{0}; z=homomorphism w
  assert(source z===P and target z===P(-1) and isWellDefined z)
  assert(source homomorphism(homomorphism' z)===P and target homomorphism V_{0}===P)
  assert(homomorphism'(z,DegreeLimit=>{0},Strategy=>Syzygies)==w)
  assert(homomorphism'(z,MinimalGenerators=>false)==w)
  assert(try (homomorphism'(sheaf(X,x*id_(S^1)));false) else true)
  Z=Hom(O,O(-1)); c=map(Z,QQ^1,0)
  assert(rank Z==0 and homomorphism'(homomorphism c)===c)
///

TEST /// -- coordinate conversion of Koszul differentials and their nonfree factorization
  S=(ZZ/7)[x,y,z]; X=Proj S; m=koszul_2 vars S; J=image m
  j=inducedMap(target m,J); q=inducedMap(J,source m,m)
  replay=f->homomorphism homomorphism' f
  a=replay sheaf(X,j,3); b=replay sheaf(X,q,4); h=a*b
  T=truncate(max(5,h.degree),source m)
  assert(source h===sheaf(X,source m) and target h===sheaf(X,target m))
  assert(matrix h * inducedMap(source matrix h,T)==m * inducedMap(source m,T))
  assert((replay sheaf(X,koszul_1 vars S))*h==0)
///

TEST /// -- cohomology in the bases of the named objects, for full and proper tails
  S=QQ[x,y,z]; X=Proj S; F=(sheaf ker vars S)(-2); K=HH^2 F
  assert(rank K==3)
  scan({0,3,6},d->assert(HH^2(map(F,F,id_(module F),d))==id_K))
  L=sheaf(X,S^{-4,-5}); M=module L; V=HH^2 L
  f=map(L,L,map(M,M,{{1,x},{0,2}}))
  g=map(L,L,map(M,M,{{2,y},{0,1}}))
  a=map(L,L,f,Degree=>6); b=map(L,L,g,Degree=>7)
  assert(rank V==9 and HH^2 a==HH^2 f and HH^2 b==HH^2 g)
  assert(HH^2(a*b)==(HH^2 f)*(HH^2 g) and HH^2(a*b)!=HH^2(b*a))
  assert(source HH^2 a===V and target HH^2 a===V)
  Y=Proj(QQ[u,v])
  assert(try (cohomology(3,Y,f); false) else true)
  assert(HH^(-1)(a)==map(QQ^0,QQ^0,0) and HH^3(a)==map(QQ^0,QQ^0,0))
///

TEST /// -- positive cohomology over a quotient, and twists of a representative
  S=(ZZ/7)[x,y,z]; R=S/ideal(x*y); X=Proj R; O=OO_X^1
  F=O(-4); G=O(-3); H=O(-2)
  f=map(G,F,map(module G,module F,{{R_0}},Degree=>{0}),6)
  g=map(H,G,map(module H,module G,{{R_1}},Degree=>{0}),7)
  assert(rank HH^1 F==7 and rank HH^1 G==5 and rank HH^1 f>0 and rank HH^1 g>0)
  assert((HH^1 g)*(HH^1 f)==0 and HH^1(g*f)==0)
  scan({-2,0,3},t->(
      h:=f(t); assert(isWellDefined h and source h===F(t) and target h===G(t));
      assert(h.degree==f.degree-t and h(-t)==f and g(t)*h==(g*f)(t))))
  assert(f(0)===f)
///

TEST /// -- cohomology of nonfree summand inclusions and projections
  S=QQ[x,y,z]; X=Proj S; P=sheaf(X,comodule ideal(x,y)); J=sheaf(X,module ideal(x,y))
  F=directSum {J,P,P}; q=F^[2]; i=F_[2]
  assert(source i===P and target q===P and q*i==id_P and q*F_[1]==0)
  assert(F^[2,0]*F_[2,0]==id_(source F_[2,0]))
  assert(source F_[]===OO_X^0 and target F^[]===OO_X^0)
  assert(F_[-1]==i and F^[-1]==q)
  u=F_[0]*F^[0]+F_[1]*F^[1]+i*q
  assert(u==id_F and (HH^0 q)*(HH^0 i)==id_(HH^0 P))
  assert((HH^0 F_[0])*(HH^0 F^[0])+(HH^0 F_[1])*(HH^0 F^[1])+(HH^0 i)*(HH^0 q)==id_(HH^0 F))
///

TEST /// -- global sections must use their own bases even with alternative pruning
  debug Core
  debug Varieties
  S=QQ[x,y]; X=Proj S; O=OO_X^1; F=sheaf(X,truncate(2,S^1)); f=inducedMap(O,F)
  addHook((minimalPresentation,CoherentSheaf),Strategy=>symbol NegativeCoordinates,
    (opts,T)->if T===F then (O.cache.pruningMap= -f; O))
  assert(prune F===O and matrix prune f == -id_(module O))
  assert(HH^0 f==id_(QQ^1) and HH^0(-f)==-id_(QQ^1))
  -- A map of intrinsic degree one needs the target twist.
  assert(try (HH^0 sheaf(X,x*id_(S^1)); false) else true)
  h=map(O(1),O,map(module O(1),module O,{{x}},Degree=>{0}))
  assert(numcols HH^0 h==1 and numrows HH^0 h==2 and rank HH^0 h==1)
///

TEST /// -- homology of genuine tails and of pairs sharing a map cache
  S=QQ[x,y,z]; X=Proj S; O=OO_X^1; P=sheaf(X,comodule ideal(x,y))
  B=module P ++ S^1; G=sheaf(X,B); D=truncate(3,B,MinimalGenerators=>false)
  E=truncate(4,S^1,MinimalGenerators=>false)
  den=map(module P,module P(-1),{{z}},Degree=>{0})
  col=map(module P,B,{{1,0}})*inducedMap(B,D)
  m=col//den
  assert(den*m==col and numcols basis(0,Hom(B,module P(-1)))==0)
  g=map(P(-1),G,m,3)
  n=map(B,S^1,{{0},{x^2}},Degree=>{2}); f=map(G,O,n*inducedMap(S^1,E),4)
  assert(homology(g,f)==sheaf(X,S^1/ideal(x^2)))
  A=OO_X^2; f=map(A,O,map(S^2,S^1,{{y},{-x}},Degree=>{1}),3)
  g=map(O,A,map(S^1,S^2,{{x,y}},Degree=>{1}),4)
  wrong=map(O,A,map(S^1,S^2,{{x,-y}},Degree=>{1}),4)
  k=new SheafMap from (pairs g / (p->if p#0===symbol map then symbol map=>matrix wrong else p))
  assert(homology(g,f)==0 and isWellDefined k and k.cache===g.cache)
  assert(try (homology(k,f);false) else true)
///

TEST /// -- kernels and cokernels distinguish vertex support from a vertical fiber
    S=ZZ[x,y]; X=Proj S; O=OO_X^1; M=module O; J=ideal vars S
    inc=sheaf(X,inducedMap(M,module J))
    p=sheaf(X,map(M,M++(M/J^2),{{1,0}}))
    scan({inc,p},f->(
        assert(ker f==0 and coker f==0);
        assert(isInjective f and isSurjective f and isIsomorphism f);
        g:=inverse f; assert(g*f==id_(source f) and f*g==id_(target f))))
    w=2*id_O
    assert(isInjective w and not isSurjective w and not isIsomorphism w)
    assert(coker w!=0 and sheaf(X,M/ideal(2_S,x))!=0)
    -- The affine origin survives sheafification on Spec.
    Y=Spec S; assert(sheaf(Y,M/J)!=0 and sheaf(Y,S^0)==0)
///

TEST /// -- vertex support over the integers, including a vertical closed point
  S=ZZ[x,y]; X=Proj S; O=OO_X^1; G=OO_X^2
  D=truncate(3,module G,MinimalGenerators=>false)
  n=map(G,O,map(S^2,S^1,{{0},{1}}))
  g=map(O,G,map(S^1,S^2,{{1,0}})*inducedMap(S^2,D),3)
  assert(module homology(g,n)==0)
  -- The image of the composite may be supported over a single prime.
  checkJ=J->(
      Q:=S^1/J; T:=sheaf(X,S^1++Q);
      h:=map(T,G,map(module T,S^2,{{1,0},{0,1}}));
      homology(h,n))
  assert(module checkJ(ideal(2_S)+(ideal vars S)^2)==0)
  assert(try (checkJ(ideal(2_S,x));false) else true)
///

TEST /// -- the identity on a point and the two variances on matrix units
    S=QQ[x,y,z]; X=Proj S; P=sheaf(X,comodule ideal(x,y)); H=sheafHom(P,P)
    h=sheafHom(id_P,id_P)
    assert(source h===H and target h===H and h==id_H and HH^0 h==id_(QQ^1))
    A=OO_X^2; M=module A; m=map(M,M,{{1,1},{0,1}}); n=map(M,M,{{1,0},{2,1}})
    section=u->sheaf(X,homomorphism' u)
    onTail=(v,d)->(D:=truncate(d,M,MinimalGenerators=>false); map(A,A,v*inducedMap(M,D),d))
    full=sheafHom(sheaf(X,m),sheaf(X,n)); f=onTail(m,1); g=onTail(n,2)
    h=sheafHom(f,g)
    assert(n*m!=m*n and h==full and sheafHom(prune f,prune g)==full)
    assert(isWellDefined h and source h===sheafHom(A,A) and target h===source h)
    scan(4,j->(u:=M_{j//2}*M^{j%2}; assert(h*section u==section(n*u*m))))
    assert(sheafHom(g,f)*h==sheafHom(f*g,f*g))
    assert(sheafHom(f,OO_X)==sheafHom(f,OO_X^1) and sheafHom(OO_X,g)==sheafHom(OO_X^1,g))
    Z=OO_X^0; zeroMap=map(A,Z,map(M,module Z,0,Degree=>{3}))
    zeroAction=sheafHom(zeroMap,A); assert(zeroAction==0 and degree zeroAction=={3})
///

TEST /// -- evaluate on every graded Hom generator of a nonfree direct sum
    S=QQ[x,y,z]; X=Proj S; A=module ideal(x,y) ++ comodule ideal(x,y)
    m=map(A,A,{{1,0,0},{0,1,0},{z,0,1}},Degree=>{0})
    n=map(A,A,{{2,0,0},{0,2,0},{0,z,1}},Degree=>{0})
    h=sheafHom(sheaf(X,m),sheaf(X,n)); H=Hom(A,A)
    scan(numgens H,j->(v:=H_{j}; assert(homomorphism(matrix h*v)==n*(homomorphism v)*m)))
///

TEST /// -- division by y in both arguments, with no full module representatives
    S=QQ[x,y]; X=Proj S; P=sheaf(X,comodule ideal x); Q=P(-1); T=P(-2)
    divide=(F,G,d)->(
        D:=truncate(d,module F,MinimalGenerators=>false);
        den:=map(module F,module G,{{y}},Degree=>{0});
        inc:=inducedMap(module F,D); b:=inc//den; assert(den*b==inc);
        map(G,F,b,d))
    checkAction=(f,g)->(
        A:=target f; H:=sheafHom(A,A); K:=sheafHom(source f,target g);
        s:=sheaf(X,homomorphism' id_(module A));
        h:=sheafHom(f,g); assert(source h===H and target h===K and isWellDefined h);
        -- y is a unit on the support. Evaluate the image of the identity
        -- section after clearing its denominator, then compare actual maps.
        scan({h,id_K*(prune h)*id_H},k->(
            v:=k*s; e:=max(0,v.degree);
            b:=matrix v*inducedMap(source matrix v,S^1,y^e*id_(S^1));
            assert(sheaf(X,homomorphism b)==y^e*(g*id_A*f))));
        h)
    assert(numcols basis(0,Hom(module P,module Q))==0 and numcols basis(0,Hom(module Q,module T))==0)
    f=divide(P,Q,1); g=divide(Q,T,2); h=checkAction(f,g)
    assert(h==checkAction(divide(P,Q,2),divide(Q,T,3)))
    assert(target prune f=!=target f); checkAction(prune f,prune g);
///

TEST /// -- a missing intermediate generator must not erase a bounded Hom action
    S=QQ[x,y,z]; X=Proj S; M=comodule ideal(x^2,y^2); N=comodule ideal(x^3,y^3)
    A=sheaf(X,N); B=sheaf(X,M)
    f=map(A,B,map(N,M,{{x*y}},Degree=>{2})); g=map(B,A,map(M,N,{{1}},Degree=>{0}))
    opts=options Hom ++ {DegreeLimit=>0,Strategy=>Syzygies}
    assert(Hom(M,N,opts)==0)
    h=sheafHom(f,g,opts); s=sheaf(X,homomorphism'(id_N,opts))
    expected=sheaf(X,homomorphism'(matrix(g*f),opts))
    assert(expected!=0 and h*s==expected and degree h=={2})
    assert(try (sheafHom(f,A,opts); false) else true)
    assert(sheafHom(f,A,DegreeLimit=>2,Strategy=>Syzygies)==sheafHom(f,A))
    -- The same omitted generator on a module supported only at the vertex
    -- contributes zero on Proj, even though it is nonzero before truncation.
    M=comodule ideal(x^2,y^2,z); N=comodule ideal(x^3,y^3,z); A=sheaf(X,N); B=sheaf(X,M)
    f=map(A,B,map(N,M,{{x*y}},Degree=>{2})); h=sheafHom(f,A,opts)
    assert(isWellDefined h and h==0 and degree h=={2})
///

TEST /// -- a tail comparison over the integers and a noninvertible vertical map
    S=ZZ[x,y]; X=Proj S; P=sheaf(X,comodule ideal x); M=module P; Q=P(-1)
    j=inducedMap(M,truncate(1,M,MinimalGenerators=>false))
    den=map(M,module Q,{{y}},Degree=>{0}); f=map(Q,P,j//den,1)
    h=sheafHom(P,f); s=sheaf(X,homomorphism' id_M); v=h*s; e=max(1,v.degree)
    b=matrix v*inducedMap(source matrix v,S^1,y^e*id_(S^1))
    assert(sheaf(X,homomorphism b)==y^e*f)
    assert(try (inverse (2*id_P); false) else true)
///

TEST /// -- global Ext zero preserves the cutoff identity and both composition orders
    S=QQ[x,y,z]; X=Proj S; O=OO_X^1; A=OO_X^2; M=module A
    scan({0,1,2},d->assert(Ext^0(O,sheaf(X,id_(module O),d))==id_(QQ^1)))
    m=map(M,M,{{1,1},{0,1}}); n=map(M,M,{{1,0},{2,1}})
    onTail=(a,d)->(D:=truncate(d,M,MinimalGenerators=>false); map(A,A,a*inducedMap(M,D),d))
    f=onTail(m,1); g=onTail(n,2); E=Ext^0(A,A); H=Hom(A,A)
    pre=Ext^0(f,A); post=Ext^0(A,g); both=Ext^0(f,g)
    scan(4,j->(u:=homomorphism H_{j};
        assert(homomorphism E_{j}==u and pre_{j}==homomorphism'(u*f));
        assert(post_{j}==homomorphism'(g*u) and both_{j}==homomorphism'(g*u*f));
        assert(homomorphism both_{j}==g*u*f)))
    assert(m*n!=n*m and both==post*pre and both==Ext^0(prune f,prune g))
    assert(Ext^0(f*g,A)==Ext^0(g,A)*pre and Ext^0(A,f*g)==Ext^0(A,f)*post)
    assert(Ext^0(g,A)*pre!=pre*Ext^0(g,A))
    -- Distinct maps may share auxiliary storage, including a pruning cache.
    k=new SheafMap from (pairs g / (p->if p#0===symbol map then symbol map=>-matrix g else p))
    assert(k.cache===g.cache and Ext^0(A,k)==-post)
///

TEST /// -- global Ext zero on nonextendible point maps and rectangular evaluation
    S=QQ[x,y]; X=Proj S; O=OO_X^1; P=sheaf(X,comodule ideal x); Q=P(-1); T=P(-2)
    divide=(F,G,d)->(D:=truncate(d,module F,MinimalGenerators=>false);
        j:=inducedMap(module F,D); den:=map(module F,module G,{{y}},Degree=>{0});
        map(G,F,j//den,d))
    action=(f,g)->(
        A:=target f; B:=source g; C:=source f; D:=target g;
        a:=Ext^0(f,g); u:=homomorphism (Hom(A,B))_{0};
        assert(last formation source a===(0,A,B) and last formation target a===(0,C,D));
        assert(homomorphism (source a)_{0}==u and a_{0}==homomorphism'(g*u*f));
        assert(rank a==1 and homomorphism a_{0}==g*u*f); a)
    f=divide(P,Q,1); g=divide(Q,T,2); a=action(f,g)
    assert(a==action(divide(P,Q,2),divide(Q,T,3)) and a==action(prune f,prune g))
    b=Ext^0(OO_X,g,MinimalGenerators=>false); E=Hom(OO_X,Q,MinimalGenerators=>false)
    assert(b_{0}==homomorphism'(g*homomorphism E_{0}) and last formation source b===(0,OO_X,Q))
    assert(last formation target Ext^0(f,OO_X)===(0,P,OO_X))
    L=O(2); h=homomorphism (Hom(L,P))_{0}; b=Ext^0(O,h)
    assert(numcols basis(0,Hom(module L,module P))==0 and b==matrix(QQ,{{0,0,1}}))
    assert(b==Ext^0(O,map(P,L,h,Degree=>2)))
///

TEST /// -- global Ext zero distinguishes Hom coordinates from cohomology coordinates
    debug Core
    debug Varieties
    S=QQ[x,y]; X=Proj S; O=OO_X^1; F=sheaf(X,truncate(2,S^1)); g=inducedMap(O,F)
    addHook((minimalPresentation,CoherentSheaf),Strategy=>symbol ExtNegativeCoordinates,
        (opts,T)->if T===F then (O.cache.pruningMap= -g; O))
    h=Ext^0(O,g); E=Ext^0(O,F)
    assert(h==-id_(QQ^1) and Ext^0(g,O)==h and Ext^0(g,g)==id_(QQ^1))
    assert(HH^0 g==id_(QQ^1) and h_{0}==homomorphism'(g*homomorphism E_{0}))
    assert(E.cache.TruncateDegree==(Ext^0(O,F(>=0),MinimalGenerators=>false)).cache.TruncateDegree)
///

TEST /// -- global Ext zero respects shifts, empty groups, and the base variety
    S=(ZZ/7)[x,y,z]; R=S/ideal(x*y); X=Proj R; O=OO_X^1; Z=OO_X^0
    P=sheaf(X,comodule ideal(R_0,R_1)); u=R_2*id_P; v=inverse u
    assert(degree u=={1} and degree v=={-1} and Ext^0(u,v)==id_(Ext^0(P,P)))
    assert(try (Ext^0(u,P);false) else true)
    assert(try (Ext^0(P,u);false) else true)
    zeroMap=sheaf(X,map(module P,module P,0,Degree=>{2}))
    assert(Ext^0(P,zeroMap)==0)
    a=Ext^0(O,map(Z,O,0)); b=Ext^0(O,map(O,Z,0))
    assert((numrows a,numcols a)==(0,1) and (numrows b,numcols b)==(1,0))
    assert(last formation source b===(0,O,Z) and last formation target b===(0,O,O))
    assert(try (Ext^0(OO_(Proj S)^1,id_O);false) else true)
///

TEST /// -- global Ext zero in the fifteen-dimensional Hom example
    S=QQ[a..d]; X=Proj S; F=sheaf(X,module ideal(a,b^3*c,b^4)); G=OO_X^1/F
    H=Hom(F,G); E=Ext^0(F,G); c=H_{3}+7*H_{12}; g=homomorphism c
    h=Ext^0(F,g); i=homomorphism' id_F
    assert(rank E==15 and h*i==c and homomorphism(h*i)==g)
    assert(Ext^0(F,map(G,F,g,Degree=>4))==h)
    assert(Ext^0(F,2*id_G)==2*id_E)
///

TEST /// -- higher global Ext uses the named groups for an identity on a proper tail
    scan({QQ[x,y],QQ[u,v,w]},S->(
        i:=numgens S-1; X:=Proj S; O:=OO_X^1; L:=O(-i-1); M:=module L;
        D:=truncate(i+2,M,MinimalGenerators=>false); g:=map(L,L,inducedMap(M,D),i+2);
        h:=Ext^i(OO_X,g); V:=Ext^i(OO_X,L);
        assert(rank V==1 and h==id_V and h==HH^i g);
        assert(last formation source h===(i,OO_X,L) and last formation target h===(i,OO_X,L));
        assert(Ext^i(OO_X,prune g)==id_V);
        assert(Ext^(i+2)(id_O,OO_X)==0 and Ext^(-1)(g,g)==0)))
    S=QQ[x,y,z]; X=Proj S; O=OO_X^1; K=sheaf(X,comodule ideal x)
    -- The extra generator is killed by a unit relation.
    L=sheaf(X,coker matrix{{1_S,0},{0,x}})
    j=sheaf(X,map(module L,module K,{{1},{1}})); q=sheaf(X,map(module K,module L,{{0,1}}))
    a=Ext^1(q,O); b=Ext^1(j,O); assert(rank a==2 and a*b==id_(target a) and b*a==id_(target b))
    assert(try (Ext^1(id_K,OO_(Proj(QQ[s,t])));false) else true)
///

TEST /// -- six degree-two global Ext functionals from the Serre duality pairing
    S=QQ[x,y,z]; X=Proj S; O=OO_X^1; A=O(2); D=O(1); B=O(-3); E=O(-2)
    mul=(F,G,v)->map(G,F,map(module G,module F,{{v}},Degree=>{0}))
    fs=apply({x,y,z},v->mul(D,A,v)); gs=apply({x,y,z},v->mul(B,E,v))
    assert(rank Ext^2(A,B)==6 and rank Ext^2(D,E)==1)
    rows=flatten apply(3,j->apply(toList(j..2),k->(
        f:=fs#j; g:=gs#k; h:=Ext^2(f,g);
        assert(h==Ext^2(D,g)*Ext^2(f,B) and h==Ext^2(f,E)*Ext^2(A,g));
        assert(h==Ext^2(fs#k,gs#j)); h)))
    -- The dual maps send 1 to the six quadratic monomials.
    assert(rank fold((a,b)->a||b,rows)==6)
///

TEST /// -- periodic global Ext on a double point acts on every matrix unit
    S=QQ[x,t]; R=S/ideal(x^2); X=Proj R; K=sheaf(X,comodule ideal R_0)
    E=directSum(K,K); M=module E; P=matrix(QQ,{{1,1},{0,1}}); Q=matrix(QQ,{{1,0},{2,1}})
    f=sheaf(X,map(M,M,sub(P,R))); g=sheaf(X,map(M,M,sub(Q,R))); F=QQ^2
    scan({1,2,5},i->(
        h:=Ext^i(f,g); assert(rank Ext^i(K,K)==1 and rank Ext^i(E,E)==4);
        C:=fold((a,b)->a|b,apply(4,j->Ext^i(E^[j%2],E_[j//2])));
        assert(rank C==4);
        scan(4,j->(u:=F_{j//2}*F^{j%2}; w:=transpose matrix{flatten entries(Q*u*P)};
            assert(h*C_{j}==C*w)));
        assert(Ext^i(f*g,E)==Ext^i(g,E)*Ext^i(f,E) and Ext^i(E,f*g)==Ext^i(E,f)*Ext^i(E,g));
        d:=Ext^i(E,E_[0]*E^[1]); assert(rank d==2 and d*d==0)))
///

TEST /// -- higher global Ext on nonextendible tails and opposite internal degrees
    debug Varieties
    k=GF 4; S=k[x,t]; R=S/ideal(x^2); X=Proj R; K=sheaf(X,comodule ideal R_0); L=K(-1); N=K(-2)
    divide=(F,G,d)->(D:=truncate(d,module F,MinimalGenerators=>false);
        j:=inducedMap(module F,D); den:=map(module F,module G,{{R_1}},Degree=>{0});
        map(G,F,j//den,d))
    f=divide(K,L,1); g=divide(L,N,2); u=R_1*id_K; v=inverse u
    assert(numcols basis(0,Hom(module K,module L))==0)
    compare=F->pruningComparison(F,prune F)
    scan({1,4,6},i->(
        h:=Ext^i(f,g); assert(rank h==1 and h==Ext^i(divide(K,L,2),divide(L,N,3)));
        a:=Ext^i(inverse compare K,compare N); b:=Ext^i(inverse compare L,compare L);
        assert(a*h==Ext^i(prune f,prune g)*b);
        assert(last formation source h===(i,L,L) and last formation target h===(i,K,N));
        assert(Ext^i(f,g,MinimalGenerators=>false)==h);
        assert(Ext^i(u,v)==id_(Ext^i(K,K)) and Ext^i(v,u)==Ext^i(u,v));
        c:=promote(k_0,R); assert(Ext^i(c*u,c*v)==matrix(k,{{k_0^2}}))))
    assert(try (Ext^2(u,K);false) else true)
    O=OO_X^1; a=Ext^1(K,map(O,K,0)); b=Ext^1(K,map(K,O,0))
    assert((numrows a,numcols a)==(0,1) and (numrows b,numcols b)==(1,0))
///

TEST /// -- higher global Ext distinguishes nonzero maps on a nodal conic
    S=(ZZ/7)[x,y,z]; R=S/ideal(x*y); X=Proj R; A=sheaf(X,comodule ideal R_0); B=sheaf(X,comodule ideal R_1)
    mul=(F,G,v)->map(G,F,map(module G,module F,{{v}},Degree=>{0}))
    onTail=(f,d)->(M:=module source f; T:=truncate(d,M,MinimalGenerators=>false);
        map(target f,source f,matrix f*inducedMap(M,T),d))
    -- The alternating x,y resolution gives even self-Ext and odd Ext to B.
    assert(rank Ext^4(A,A)==1 and rank Ext^5(A,A)==0 and rank Ext^5(A,B)==1)
    scan({R_2,R_1},v->(
        f:=mul(A(-1),A,v); g:=mul(A,A(1),v);
        pre:=Ext^4(onTail(f,2),A); post:=Ext^4(A,onTail(g,2));
        both:=Ext^4(onTail(f,2),onTail(g,3)); expected:=if v===R_2 then 1 else 0;
        assert(f!=0 and g!=0 and rank pre==expected and rank post==expected and rank both==expected);
        assert(pre==Ext^4(f,A) and post==Ext^4(A,g) and both==Ext^4(f,g))))
///

TEST /// -- universal factorizations for the graph of a point map and its pushout
    S=QQ[x,y]; X=Proj S; P=sheaf(X,comodule ideal x); L=P(-1)
    timesY=map(P,L,map(module P,module L,{{y}},Degree=>{0})); divide=inverse timesY
    assert(numcols basis(0,Hom(module P,module L))==0 and timesY*divide==id_P)
    checkGraph=h->(
        F:=source h; G:=target h;
        U:=pullback(h,id_G); (p,q):=toSequence U.cache.pullbackMaps;
        assert(source p===U and target p===F and source q===U and target q===G and h*p==q);
        -- The cone (id_F,h) has a unique map to U, with p as its inverse.
        u:=(id_F || h) // (p || q);
        assert(source u===F and target u===U and p*u==id_F and q*u==h and u*p==id_U);
        V:=pushout(id_F,h); (i,j):=toSequence V.cache.pushoutMaps;
        assert(source i===F and target i===V and source j===G and target j===V and i==j*h);
        -- The cocone (h,id_G) has a unique map from V, with j as its inverse.
        v:=quotient'(h | id_G,i | j);
        assert(source v===V and target v===G and v*i==h and v*j==id_G and j*v==id_V))
    scan({divide,map(L,P,divide,Degree=>3),prune divide},checkGraph)
    E=P++P
    assert(try (quotient(E_[1],E_[0]);false) else true)
    assert(try (quotient'(E^[1],E^[0]);false) else true)
///

TEST /// -- pullback and pushout diagrams retain their legs and impose every equality
    S=QQ[x,y]; X=Proj S; O=OO_X^1; Z=OO_X^0; E=O++O
    f=E_[0]; g=E^[1]; U=pullback {f}; V=pushout {g}
    f2=2*f; g2=2*g; U2=pullback {f2}; V2=pushout {g2}
    assert(last U.cache.formation==={f} and last V.cache.formation==={g})
    assert(last U2.cache.formation==={f2} and last V2.cache.formation==={g2})
    assert(last (source first U2.cache.pullbackMaps).cache.formation==={f2})
    assert(last (target first V2.cache.pushoutMaps).cache.formation==={g2})
    p=first U.cache.pullbackMaps; j=first V.cache.pushoutMaps
    assert(source p===U and target p===source f and matrix p==id_(module O))
    assert(source j===target g and target j===V and matrix j==id_(module O))
    scan({2,3},n->(
        maps:=toList(n:id_O); P:=pullback maps; Q:=pushout maps;
        ps:=P.cache.pullbackMaps; js:=Q.cache.pushoutMaps;
        assert(#ps==n and #js==n and rank HH^0 P==1 and rank HH^0 Q==1);
        assert(all(ps,t->t==first ps) and rank HH^0 first ps==1);
        assert(all(js,t->t==first js) and rank HH^0 first js==1)))
    -- The two coordinate lines meet in zero. Only the O summand with zero map survives.
    ps=(pullback {E_[0],map(E,Z,0),E_[1],map(E,O,0)}).cache.pullbackMaps
    js=(pushout {E^[0],map(Z,E,0),E^[1],map(O,E,0)}).cache.pushoutMaps
    assert(all(take(ps,3),t->t==0) and isIsomorphism last ps)
    assert(all(take(js,3),t->t==0) and isIsomorphism last js)
    a=x*id_O; b=y*id_O; (p,q)=toSequence (pullback(a,b)).cache.pullbackMaps
    (i,j)=toSequence (pushout(a,b)).cache.pushoutMaps
    assert(p!=0 and j!=0 and degree p=={0} and degree j=={0} and a*p==b*q and i*a==j*b)
    assert(try (pullback(a,id_O);false) else true)
    assert(try (pushout(id_O,b);false) else true)
///

TEST /// -- homogeneous factors existing only on Proj and changes of common endpoint
    S=QQ[x,t]; X=Proj S; P=sheaf(X,comodule ideal x)
    T=sheaf(X,truncate(2,module P,MinimalGenerators=>false)); c=inducedMap(P,T)
    assert(T=!=P and T==P)
    f=t*id_P; g=t^3*id_T; u=f//g; v=quotient'(f,g)
    assert(source u===P and target u===T and source v===T and target v===P)
    assert(degree u=={-2} and degree v=={-2} and c*g*u==f and v*g==f*c)
    B=P(-3); a=map(P,B,map(module P,module B,{{t^4}},Degree=>{1}))
    assert(numcols basis(1,Hom(module P,module B))==0)
    u=quotient(t^2*id_P,a); v=quotient'(t^2*id_B,a)
    assert(degree u=={1} and degree v=={1} and a*u==t^2*id_P and v*a==t^2*id_B)
    E=P++P; e=t^3*E^[0]; i=t^3*E_[0]; w=inverse(t^2*id_P)
    u=f//e; v=quotient'(f,i)
    assert(e*u==f and v*i==f and e*(u+E_[1]*w)==f and (v+w*E^[1])*i==f)
    scan({2*f,t*f,f},rhs->assert(e*(rhs//e)==rhs and quotient'(rhs,i)*i==rhs))
    a=t*E^[1]; b=t*E_[1]; assert(e*(a//e)==a and quotient'(b,i)*i==b)
    column=id_P || id_T; row=id_P | id_T
    assert((target column)^[1]*column==inverse c and row*(source row)_[1]==c)
    maps={id_P,id_T,2*id_P}
    (p,q,r)=toSequence (pullback maps).cache.pullbackMaps
    (i,j,k)=toSequence (pushout maps).cache.pushoutMaps
    assert(p==c*q and p==2*r and isIsomorphism p)
    assert(i*c==j and i==2*k and isIsomorphism i)
///

TEST /// -- sheaf-zero graded blocks and factorizations over the integers
    S=QQ[x,t]; X=Proj S; O=OO_X^1; Z=sheaf(X,S^1/ideal(x,t)); E=O++Z
    a=x*E_[0]; b=E_[1]
    assert(b==0 and matrix b!=0)
    (p,q)=toSequence (pullback(a,b)).cache.pullbackMaps
    assert(p==0 and q==0)
    a=x*E^[0]; b=E^[1]
    (i,j)=toSequence (pushout(a,b)).cache.pushoutMaps
    assert(j==0 and i*a==0 and rank HH^0 target i==1)
    S=ZZ[x,t]; X=Proj S; P=sheaf(X,comodule ideal x); E=P++P
    g=t^2*E_[0]; f=t*E_[0]; u=f//g
    assert(g*u==f and degree u=={-1})
    g=t^2*E^[1]; f=t*E^[1]; v=quotient'(f,g)
    assert(v*g==f and degree v=={-1})
///

TEST /// -- tensor on a point, its unit, and a map defined only on a tail
    S=QQ[x,y]; X=Proj S; O=OO_X^1; P=sheaf(X,comodule ideal x)
    M=module P; T=truncate(3,M,MinimalGenerators=>false)
    a=map(P,P,inducedMap(M,T),3)
    u=a**a; Q=P**P
    assert(source u===Q and target u===Q and u==id_Q)
    scan({OO_X**a,a**OO_X,O**a,a**O},h->
        assert(source h===P and target h===P and h==id_P))
    assert(a^**0==id_O and a^**1==a and a^**3==id_(P^**3))
    L=P(-1); t=map(P,L,map(M,module L,{{y}})); divY=inverse t
    assert(numcols basis(0,Hom(M,module L))==0)
    v=divY**a
    assert(source v===Q and target v===(L**P))
    assert((t**id_P)*v==id_Q and v*(t**id_P)==id_(L**P))
///

TEST /// -- tensor acts on Koszul differentials and composes in both slots
    S=QQ[x,y,z]; X=Proj S; N=S^2
    A=map(N,N,{{1,2},{0,1}}); B=map(N,N,{{1,0},{3,1}})
    a=sheaf(X,A); b=sheaf(X,B)
    tensorAB=a**b
    assert(matrix tensorAB==A**B and isWellDefined tensorAB)
    assert((b**a)*(a**b)==(b*a)**(a*b))
    assert(matrix((b**a)*(a**b))==(B*A)**(A*B))
    w=(x*a)**(y*b); assert(degree w=={2} and matrix w==(x*A)**(y*B))
    assert(degree((x*a)^**3)=={3} and matrix((x*a)^**3)==(x*A)^**3)
    d1=koszul_1 vars S; d2=koszul_2 vars S
    -- The incoming representative is supplied only on its degree-five tail.
    T=truncate(5,source d2,MinimalGenerators=>false)
    f=map(sheaf(X,target d2),sheaf(X,source d2),d2*inducedMap(source d2,T),5)
    out=sheaf(X,d1)**a; inc=f**b
    assert(source inc===(source f**source b) and target inc===(target f**target b))
    assert(inc==sheaf(X,d2**B) and out==sheaf(X,d1**A) and out*inc==0)
///

TEST /// -- evaluate the tensor of a Koszul complex at [0:1] and check its differentials
    S=QQ[x,t]; X=Proj S; O=OO_X^1; P=sheaf(X,comodule ideal x)
    d1=sheaf(X,koszul_1 vars S); d2=sheaf(X,koszul_2 vars S)
    restrict=(f,d)->(M:=module source f; T:=truncate(d,M,MinimalGenerators=>false);
        map(target f,source f,matrix f*inducedMap(M,T),d))
    p=restrict(id_P,2); out=p**restrict(d1,3); inc=p**restrict(d2,4)
    A=P**source d2; B=P**source d1; C=P**target d1
    assert(source inc===A and target inc===B and source out===B and target out===C)
    assert(out==map(C,B,map(module C,module B,{{0,t}})) and inc==map(B,A,map(module B,module A,{{-t},{0}})))
    assert(out*inc==0 and rank HH^0 inc==1 and rank HH^0 out==1 and homology(out,inc)==0)
    -- Tensoring two tail inclusions can create a nonzero vertex-supported kernel.
    i=matrix restrict(id_O,1); j=i**i
    assert(dim ker j==0 and dim coker j==0 and ker j!=0 and coker j!=0)
    assert(restrict(id_O,1)**restrict(id_O,2)==id_(O**O))
    U=pullback {id_P}; assert((id_U)(0)===id_(U(0)) and (id_U)^**1===id_(U^**1))
    assert(try ((id_U)^**(-1);false) else true)
    assert(try (O**(OO_(Spec S)^1);false) else true)
///

TEST /// -- pruning commutes with the multilinear operations via the pruning comparisons
    debug Varieties
    S=QQ[x,t]; R=S/ideal(x^2); X=Proj R; P=sheaf(X,comodule ideal R_0); L=P(-1); F=P++P; G=L++L;
    den=map(F,G,map(module F,module G,{{R_1,R_1},{0,R_1}},Degree=>{0}));
    f=inverse den; v=map(G,F,f,Degree=>3); g=prune v;
    p=pruningComparison(F,prune F); q=pruningComparison(G,prune G);
    assert(g*p==q*f);
    assert((g**g)*(p**p)==(q**q)*(f**f));
    scan({exteriorPower,symmetricPower},op->assert(op(2,g)*op(2,p)==op(2,q)*op(2,f)));
    assert(dual p*dual g==dual f*dual q);
    assert((f(2))(-1)==f(1) and (f**OO_X^1(2))==f(2));
    scan({1,1,-2,1},k->assert(f(k)*den(k)==id_(G(k)) and (f(k)).degree==f.degree-k))
///

TEST /// -- validate the stored representative, including copies sharing auxiliary data
    S=QQ[x,y]; X=Proj S; O=OO_X^1; P=sheaf(X,comodule ideal x)
    replaceField=(h,k,v)->new SheafMap from (pairs h / (p->if p#0===k then k=>v else p))
    i=id_O; h=map(O,O,i,Degree=>2)
    assert(isWellDefined i and isWellDefined h and h==i)
    assert(not isWellDefined replaceField(i,symbol degree,2))
    assert(not isWellDefined replaceField(h,symbol degree,1))
    -- The same degree-two tail is allowed with a different set of generators.
    T=image matrix{{y^2,x*y,x^2}}
    assert isWellDefined replaceField(h,symbol map,inducedMap(S^1,T))
    wrong=replaceField(h,symbol map,matrix i)
    assert(isWellDefined h and not isWellDefined wrong and isWellDefined h and not isWellDefined wrong)
    -- These quotient presentations differ in degree one and agree from degree two on.
    A=S^1/ideal(x^2,x*y); F=sheaf(X,A); q=map(P,F,0,Degree=>2)
    T=truncate(2,module P)
    assert(source matrix q!=T and isWellDefined replaceField(q,symbol map,map(module P,T,0)))
    scan({{symbol source,new CoherentSheaf from {}},{symbol target,P},{symbol cache,0},
          {symbol map,new Matrix from {}},{symbol map,0},{symbol variety,Spec S},
          {symbol degree,infinity},{symbol degree,{2}}}, kv->
        assert(not isWellDefined replaceField(h,kv#0,kv#1)))
    assert(not isWellDefined new SheafMap from {})
    rawKey=first select(keys matrix i,k->toString k=="RawMatrix")
    replaceEntries=(m,b)->new Matrix from (pairs m / (p->
        if p#0===rawKey then rawKey=>b#rawKey else p))
    -- A valid zero map and an invalid nonzero matrix share covers and cache.
    z=map(O,P,0); m=matrix z; b=map(S^1,module P,{{1}})
    assert(isWellDefined z and isHomogeneous b and not isWellDefined b)
    bad=replaceEntries(m,b)
    assert(bad#rawKey===b#rawKey and bad.cache===m.cache and not isWellDefined bad)
    assert(not isWellDefined replaceField(z,symbol map,bad))
    scan({map(S^1,S^1,{{1+x}}),id_(S^2)}, b->
        assert(not isWellDefined replaceField(i,symbol map,replaceEntries(matrix i,b))))
    K=sheaf(X,comodule ideal(x,y)); k=map(O,K,0,Degree=>infinity)
    assert(isWellDefined k and source matrix k==0)
    T0=subquotient(matrix{{x}},matrix{{x}})
    assert(T0==0 and isWellDefined replaceField(k,symbol map,map(S^1,T0,0)))
    assert(not isWellDefined replaceField(map(O,K,0),symbol degree,infinity))
///

TEST /// -- A vertex-supported block vanishes on Proj even on an untruncated source.
    S=QQ[x,y]; X=Proj S; O=OO_X^1; Z=sheaf(X,comodule ideal(x,y)); E=O++Z
    a=x*id_O; b=id_Z
    assert(matrix b!=0 and b==0)
    d=a++b; r=(x*E_[0])|E_[1]; c=(x*E^[0])||E^[1]
    h=matrix{{a,map(O,Z,0)},{map(Z,O,0),b}}
    scan({d,r,c,h},f->(
        assert(isWellDefined f and degree f=={1});
        assert(f*E_[0]==E_[0]*a and f*E_[1]==0)))
    assert(components d=={a,b} and r==d and c==d and h==d)
    assert(try(a++id_O; false) else true)
    assert(try(a|id_O; false) else true)
///
