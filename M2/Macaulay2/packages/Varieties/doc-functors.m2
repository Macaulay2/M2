-- TODO: cohomology(...,Degree=>...)

-----------------------------------------------------------------------------
-- sheaf cohomology
-----------------------------------------------------------------------------

doc ///
Node
  Key
    (cohomology, ZZ, SheafOfRings)
  Headline
    cohomology of a sheaf of rings on a projective variety
  Usage
    HH^d(OX)
  Inputs
    i:ZZ
    OX:SheafOfRings
      on a @syn ProjectiveVariety@ $X$
  Outputs
    :Module
      representing a vector space over the coefficient field of $X$
  Description
    Text
      The command computes the $i$-th cohomology group of $OX$ as a vector space over the coefficient field of $X$.
    Example
      Cubic = Proj QQ[x_0..x_2]/ideal(x_0^3+x_1^3+x_2^3)
      HH^1(OO_Cubic)
  SeeAlso
    SheafOfRings
    (cohomology, ZZ, SumOfTwists)
    (cohomology, ZZ, CoherentSheaf)

-- Note: TorsionFree and GlobalSectionLimit are set by twistedGlobalSectionsModule,
-- which is called by HH^0(SumOfTwists) and HH^0(CoherentSheaf) are used by prune(SheafMap)
-- Similarly, SaturationMap is set here
Node
  Key
    (cohomology, ZZ,                    SumOfTwists)
    (cohomology, ZZ, ProjectiveVariety, SumOfTwists)
    TorsionFree
    GlobalSectionLimit
    SaturationMap
  Headline
    coherent sheaf cohomology module
  Usage
    HH^i(F(>=d))
    HH^i(F(*))
  Inputs
    i:ZZ
    F(>=d):SumOfTwists -- see @TO2 {(symbol SPACE, CoherentSheaf, LowerBound), TT "F(>=d)"}@
  Outputs
    :Module
      over the homogeneous coordinate ring of the variety $X$
  Description
    Text
      Given a @syn CoherentSheaf@ @TT "F"@ on a @syn ProjectiveVariety@ $X$,
      the notation @TT "F(>=d)"@ creates an object representing
      the @syn SumOfTwists@ $\bigoplus_{a=d}^\infty\mathcal F(a)$.
    Text
      This command computes a graded module $M$ over the homogeneous coordinate ring of
      the variety $X$ such that the graded component $M_a$ for $a\geq d$
      is isomorphic to the cohomology group @TT "HH^i(F(a))"@.
    Text
      To discard the part of the module $M$ of degree less than $d$,
      truncate the module with @TO2 {"Truncations::truncate(ZZ,Module)", TT "truncate(d, M)"}@.
    Text
      Use @TT "HH^i(F(>d))"@ to compute the cohomology of the twists strictly greater than $d$
      and @TT "HH^i(F(*))"@ to try to compute the whole graded module.
      When $i=0$, this is known as the module of twisted global sections
      $$ \Gamma_*(\mathcal F) = \bigoplus_{a\in\mathbf Z}(X, \mathcal F(a)).$$
      Note that this computation will fail if the module is not finitely generated.
    Text
      As a first example we look at the cohomology of line bundles on the projective plane.
    Example
      X = Proj QQ[x_0..x_2]
      HH^0(OO_X^1(>=0))
      HH^1(OO_X^1(>=0))
      HH^2(OO_X^1(>=-3)) -- this should change to * once implemented
      TruncDual = HH^2(OO_X^1(>=-4))
      hilbertFunction(-4, TruncDual)
      hilbertFunction(-3, TruncDual)
    Text
      As a second example we compute the $H^1$ cohomology module $T$ of
      the Horrocks-Mumford bundle on the projective fourspace, which is
      an artinian module with Hilbert function (5,10,10,2):
    Example
      R = QQ[x_0..x_4];
      a = {1,0,0,0,0}
      b = {0,1,0,0,1}
      c = {0,0,1,1,0}
      M1 = matrix table(5,5, (i,j)-> x_((i+j)%5)*a_((i-j)%5))
      M2 = matrix table(5,5, (i,j)-> x_((i+j)%5)*b_((i-j)%5))
      M3 = matrix table(5,5, (i,j)-> x_((i+j)%5)*c_((i-j)%5))
      M = M1 | M2 | M3;
      betti (C=res coker M)
      N = transpose submatrix(C.dd_3,{10..28},{2..36});
      betti (D=res coker N)
      Pfour = Proj(R)
      HorrocksMumford = sheaf(coker D.dd_3);
      T = HH^1(HorrocksMumford(>=-1))
      apply(-1..2, i-> hilbertFunction(i,T))
  Caveat
    The computation of @TT "HH^0(F(*))"@ will fail if the module is not finitely generated.
    Also the version @TT "HH^i(F(*))"@ for $i>0$ is not yet implemented.
  SeeAlso
    HH
    (cohomology, ZZ, CoherentSheaf)
    (cohomology, ZZ, Module)
    (prune, CoherentSheaf)
    (prune, SheafMap)

Node
  Key
    (cohomology, ZZ, AffineVariety, CoherentSheaf)

Node
  Key
    (cohomology, ZZ, ProjectiveVariety, CoherentSheaf)
    (cohomology, ZZ,                    CoherentSheaf)
  Headline
    cohomology of a coherent sheaf on a projective variety
  Usage
    HH^i(X,F)
    HH^i F
    cohomology(i,X,F)
    cohomology(i,F)
  Inputs
    i:ZZ
    X:ProjectiveVariety
    F:CoherentSheaf
      on the projective variety @TT "X"@
  Outputs
    :Module
      the $i$-th cohomology group of @TT "F"@ as a vector space
      over the coefficient field of @TT "X"@
  Description
    Text
      The command computes the $i$-th cohomology group of @TT "F"@
      as a vector space over the coefficient field of @TT "X"@.
      For $i>0$, let $S=k[x_0,\ldots,x_n]$ be the homogeneous coordinate ring of the ambient projective space,
      and regard a module $M$ representing the sheaf as an $S$-module. Then
      $$H^i(X,\mathcal F) \cong H^{i+1}_{\mathfrak m}(M)_0
        \cong \operatorname{Hom}_k(\operatorname{Ext}^{n-i}_S(M,S(-n-1))_0,k).$$
      The subscript $0$ denotes the degree-zero part. For $i=0$ the code takes
      this part of the module of twisted global sections computed via
      @TO2 {(Hom, Module, Module), "Hom"}@.
    Text
      See @TO "BGG::cohomologyTable"@ and @TO "TateOnProducts::cohomologyHashTable"@ for
      alternative sheaf cohomology algorithms via the Bernstein-Gelfand-Gelfand correspondence.
    Text
      --I feel like giving simpler examples that most users will already
      --know the answer to should be done first, then do more complicated examples
      As examples we compute the Picard numbers, Hodge numbers and
      dimension of the infinitesimal deformation spaces of various
      quintic hypersurfaces in projective fourspace (or their Calabi-Yau small resolutions).
    Text
      We will make computations for quintics @TT "V"@ in the family given by
      $$ x_0^5+x_1^5+x_2^5+x_3^5+x_4^5-5\lambda x_0x_1x_2x_3x_4=0 $$
      for various values of $\lambda$. If $\lambda$ is general
      (that is, $\lambda$ not a 5-th root of unity, 0 or $\infty$),
      then the quintic @TT "V"@ is smooth, so is a Calabi-Yau threefold,
      and in that case the Hodge numbers are as follows.
      $$ h^{1,1}(V)=1,   h^{2,1}(V) = h^{1,2}(V) = 101, $$
      so the Picard group of @TT "V"@ has rank 1 (generated by the hyperplane section)
      and the moduli space of @TT "V"@ (which is unobstructed) has dimension 101:
    Example
      Quintic = Proj QQ[x_0..x_4]/ideal(x_0^5+x_1^5+x_2^5+x_3^5+x_4^5-101*x_0*x_1*x_2*x_3*x_4)
      singularLocus Quintic
      omegaQuintic = cotangentSheaf Quintic;
      h11 = rank HH^1(omegaQuintic)
      h12 = rank HH^2(omegaQuintic)
    Text
      By Hodge duality this is $h^{2,1}$.  Directly $h^{2,1}$ could be computed as:
    Example
      h21 = rank HH^1(cotangentSheaf(2, Quintic))
    Text
      The Hodge numbers of a (smooth) projective variety can also be computed
      directly using the @TO hh@ command:
    Example
      hh^(2,1)(Quintic)
      hh^(1,1)(Quintic)
    Text
      Using the Hodge number we compute the topological Euler characteristic of @TT "V"@:
    Example
      euler Quintic
    Text
      When $\lambda$ is a 5th root of unity the quintic @TT "V"@ is singular.
      It has 125 ordinary double points (nodes), namely the orbit of the point
      $(1:\lambda:\lambda:\lambda:\lambda)$ under a natural action of $\ZZ/5^3$.
      Then @TT "V"@ has a projective small resolution $W$ which is a Calabi-Yau threefold
      (since the action of $\ZZ/5^3$ is transitive on the sets of nodes of @TT "V"@,
      or for instance, just by blowing up one of the $(1,5)$ polarized abelian surfaces
      @TT "V"@ contains). Perhaps the most interesting such 3-fold is the one
      for the value $\lambda=1$, which is defined over $\QQ$ and is modular
      (see Schoen's work). To compute the Hodge numbers of the small resolution
      $W$ of @TT "V"@ we proceed as follows:
    Example
      SchoensQuintic = Proj QQ[x_0..x_4]/ideal(x_0^5+x_1^5+x_2^5+x_3^5+x_4^5-5*x_0*x_1*x_2*x_3*x_4)
      Z = singularLocus SchoensQuintic
      degree Z
      II'Z = sheaf module ideal Z
    Text
      The defect of $W$ (that is, $h^{1,1}(W)-1$) can be computed from the cohomology
      of the ideal sheaf of the singular locus $Z$ of @TT "V"@ twisted by 5 (see Werner's thesis):
    Example
      defect = rank HH^1(II'Z(5))
      h11 = defect + 1
    Text
      The number $h^{2,1}(W)$ (the dimension of the moduli space of $W$) can be computed (Clemens-Griffiths, Werner)
      as $\dim H^0({\mathbf I}_Z(5))/\mathrm{JacobianIdeal}(V)_5$.
    Example
      quinticsJac = numgens source basis(5, ideal Z)
      h21 = rank HH^0(II'Z(5)) - quinticsJac
    Text
      In other words W is rigid. It has the following topological Euler characteristic.
    Example
      chiW = euler Quintic + 2 * degree Z
  SeeAlso
    "coherent sheaves"
    (cohomology, ZZ, SumOfTwists)
    (cohomology, ZZ, Module)
    hh
    CoherentSheaf

Node
  Key
    (cohomology, ZZ, ProjectiveVariety, SheafMap)
    (cohomology, ZZ,                    SheafMap)
  Headline
    compute the linear map induced by a sheaf morphism on cohomology
  Usage
    HH^i f
    cohomology(i,X,f)
  Inputs
    i:ZZ
    X:ProjectiveVariety
    f:SheafMap
  Outputs
    :Matrix -- from the cohomology of the source to the cohomology of the target
  Description
    Text
      A degree-zero morphism $f:F\to G$ on a standard graded projective scheme
      over a field induces $H^i(X,F)\to H^i(X,G)$. The matrix uses the default
      cohomology computations for the two endpoints, including when options
      are supplied to the map method.
      Changing the source cutoff of a representative gives the same matrix.
      Pruning an endpoint can change its basis. The map induced by its pruning
      comparison identifies the two bases.
    Example
      R=QQ[x,y,z]; X=Proj R; F=sheaf(X,R^{-4,-5});
      f=map(F,F,id_(module F),6);
      (rank HH^2 F, HH^2 f == id_(HH^2 F))
    Text
      By Serre duality, the two summands of $H^2(X,F)$ are dual to the
      linear and quadratic forms on the projective plane. They have dimensions
      three and six. The identity still fixes all nine classes when its
      matrix is restricted to source degrees at least six.
    Text
      In cohomological degree zero, the map acts on the global sections of the two sheaves.
      In positive cohomological degree it is dual to the contravariant map on
      degree-zero ambient Ext. A truncated source is identified with the named
      source using the map induced by the inclusion of the truncation.
    Text
      For a morphism with twisted target, put the twist in the target and
      construct a degree-zero matrix. To twist both endpoints of an existing
      morphism by t, use @TT "f(t)"@.
    Example
      R=QQ[x,y]; X=Proj R; O=OO_X^1;
      f=map(O(1),O,map(module O(1),module O,{{x}},Degree=>{0}));
      (rank HH^0 f, rank HH^0(f(1)), rank HH^1(f(-4)))
    Text
      On global sections multiplication by $x$ sends constants to multiples
      of $x$ and linear forms to the span of $x^2,xy$. This explains the
      first two ranks. On $H^1$ the last map is dual to multiplication by $x$
      from linear to quadratic forms. It is surjective of rank two.
      A zero sheaf map induces zero on cohomology for any matrix degree.
  SeeAlso
    (cohomology, ZZ, CoherentSheaf)
    (prune, SheafMap)

-----------------------------------------------------------------------------
-- hh
-----------------------------------------------------------------------------

Node
  Key
    hh
   (hh, Sequence, ProjectiveVariety)
  Headline
    Hodge numbers of a smooth projective variety
  Usage
    hh^(p,q)(X)
  Inputs
    (p,q):
      a pair of integers between 0 and $\dim X$
    X:ProjectiveVariety
  Outputs
    :ZZ
      the $(p,q)$-Hodge numbers of $X$
  Description
    Text
      The command computes the Hodge numbers
      $$ h^{p,q}(X) = \dim H^q(\Omega_X^p) $$
      of the smooth projective variety $X$, calculated as @TT "HH^q(cotangentSheaf(p, X))"@.
    Text
      As an example we compute the Hodge diamond of a smooth K3 surface (Fermat quartic in projective threespace):
    Example
      X = Proj QQ[x_0..x_3]/ideal(x_0^4+x_1^4+x_2^4+x_3^4)
      assert isSmooth X
      matrix table(toList(0..2), toList(0..2), (p,q) -> hh^(p,q)(X))
      euler X
  SeeAlso
    (cotangentSheaf, ZZ, ProjectiveVariety)
    (cohomology, ZZ, CoherentSheaf)
    (euler, ProjectiveVariety)

-----------------------------------------------------------------------------
-- Hom
-----------------------------------------------------------------------------


Node
  Key
    (Hom, CoherentSheaf, CoherentSheaf)
    (Hom, CoherentSheaf, SheafOfRings)
    (Hom, SheafOfRings, CoherentSheaf)
    (Hom, SheafOfRings, SheafOfRings)
  Headline
    global Hom
  Usage
    Hom(F, G)
  Inputs
    F:{SheafOfRings,CoherentSheaf}
    G:{SheafOfRings,CoherentSheaf}
  Outputs
    :Module
      representing a vector space over the coefficient field of $X$
  Description
    Text
      If @TT "F"@ or @TT "G"@ is a @syn SheafOfRings@, it is regarded as a sheaf of modules in the evident way.
    Text
      Both @TT "F"@ and @TT "G"@ must be coherent sheaves on the same projective variety or scheme $X$.
    Text
      The result is the vector space of degree-zero morphisms, with coordinates in
      the ordered degree-zero basis of the pruned internal Hom of the pruned
      endpoints. The original endpoints are retained for evaluating its elements.
      For a column or vector v in this space, @TT "homomorphism v"@ is a map
      from F to G. The inverse conversion @TT "homomorphism' f"@ returns a
      one-column matrix with target @TT "Hom(source f, target f)"@. Use that
      column directly when mapping back, so it retains its Hom space.
    Example
      R = QQ[a..d];
      P3 = Proj R
      I = monomialCurveIdeal(R, {1,3,4})
      G = sheaf module I
      Hom(OO_P3, G(3))
      HH^0(G(3))
    Text
      A morphism from the structure sheaf is determined by the image of $1$.
      Both vector spaces therefore describe cubic forms vanishing on the curve.
    Example
      R=QQ[a..d]; X=Proj R;
      F=sheaf(X,module ideal(a,b^3*c,b^4)); G=OO_X^1/F;
      V=Hom(F,G); rank V
      v=V_{3}+2*V_{12}; f=homomorphism v;
      (source f === F, target f === G, homomorphism' f == v)
      h=map(G,F,f,Degree=>4);
      (homomorphism' h == v, homomorphism(homomorphism' h) == f)
    Text
      The Hom space has dimension 15. The chosen map has coefficient one
      in position 3 and two in position 12, with indices starting at zero.
      Representing it from degree 4 onward gives the same column in this basis.
    Text
      A representative may need a proper source truncation even after the
      endpoints have been pruned. On the point at $[0:1]$, a nonzero map from
      the third twist of the structure sheaf to the point sheaf has this property.
    Example
      R=QQ[x,y]; X=Proj R; P=sheaf(X,R^1/ideal x); L=(OO_X^1)(3);
      V=Hom(L,P); h=homomorphism V_{0};
      (rank V, source h === L, target h === P, homomorphism' h == V_{0})
    Text
      A map to the point sheaf is determined by a linear functional on
      the fiber of $L$ at that point. This fiber is a line, so its dual
      has one basis vector. The two conversions recover that vector.
  SeeAlso
    homomorphism
    (homomorphism', SheafMap)
    sheafHom
    sheafExt
    (Ext, ZZ, CoherentSheaf, CoherentSheaf)

Node
  Key
    (homomorphism', SheafMap)
  Headline
    recover the coordinates of a sheaf map in global Hom
  Usage
    homomorphism' f
  Inputs
    f:SheafMap
  Outputs
    :Matrix -- a column over the coefficient field
  Description
    Text
      On a standard graded projective scheme over a field, this command
      transports f to the pruned endpoint presentations and compares its
      action with the ordered global Hom basis on a common source tail.
      Its coordinates are independent of a valid truncation cutoff.
      Applying @TO homomorphism@ to the column reconstructs f as a sheaf map.
      Pruning f preserves the numerical coefficients and gives a column
      for the pruned endpoints.
    Text
      The matrix of a nonzero f must have graded degree zero. To work with
      a homogeneous map of degree k, absorb the shift in the target and
      supply a degree-zero matrix. For example, multiplication by x gives
      a map from the structure sheaf to its first twist.
    Example
      R=QQ[x,y]; X=Proj R; O=OO_X^1;
      f=map(O(1),O,map(module O(1),module O,{{x}},Degree=>{0}));
      homomorphism(homomorphism' f) == f
    Text
      The column records the section $x$ of $\mathcal O(1)$ in the chosen
      global Hom basis. Evaluating the column gives multiplication by $x$ again.
      The cutoff @TT "f.degree"@ and the graded degree of @TT "matrix f"@
      are independent. A zero sheaf map gives the zero column. The Hom
      options apply to the module computations. A supplied degree limit
      must include degree zero.
  SeeAlso
    (Hom, CoherentSheaf, CoherentSheaf)
    homomorphism
    (prune, SheafMap)

-----------------------------------------------------------------------------
-- sheafHom
-----------------------------------------------------------------------------

Node
  Key
    sheafHom
   (sheafHom, CoherentSheaf, CoherentSheaf)
   (sheafHom, CoherentSheaf, SheafOfRings)
   (sheafHom, SheafOfRings,  CoherentSheaf)
   (sheafHom, SheafOfRings,  SheafOfRings)
   [sheafHom, DegreeLimit]
   [sheafHom, MinimalGenerators]
   [sheafHom, Strategy]
  Headline
    sheaf Hom
  Usage
    sheafHom(F, G)
  Inputs
    F:{CoherentSheaf,SheafOfRings}
    G:{CoherentSheaf,SheafOfRings}
  Outputs
    :CoherentSheaf
      corresponding to homomorphisms from $M \to N$, where $F = \tilde M$ and $G = \tilde N$
  Description
    Text
      If @TT "F"@ or @TT "G"@ is a @syn SheafOfRings@, it is regarded as a sheaf of modules in the evident way.
    Text
      Both @TT "F"@ and @TT "G"@ must be coherent sheaves on the same projective variety or scheme $X$.
    Text
      The result is the sheaf associated to the graded module @TT "Hom(module F, module G)"@.
    Example
      S = QQ[x,y]
      X = Proj S
      sheafHom(OO_X^1(2), OO_X^1(11))
      Hom(S^{2}, S^{11})
  SourceCode
    (sheafHom, CoherentSheaf, CoherentSheaf)
  SeeAlso
    (Hom, Module, Module)
    (Hom, CoherentSheaf, CoherentSheaf)
    (sheafHom, CoherentSheaf, SheafMap)
    (sheafExt, ZZ, CoherentSheaf, CoherentSheaf)

Node
  Key
    (sheafHom, SheafMap, SheafMap)
    (sheafHom, SheafMap, SheafOfRings)
    (sheafHom, SheafMap, CoherentSheaf)
    (sheafHom, CoherentSheaf, SheafMap)
    (sheafHom, SheafOfRings,  SheafMap)
  Headline
    induced map on the sheaf of homomorphisms
  Usage
    sheafHom(f, g)
  Inputs
    f:{SheafMap,CoherentSheaf,SheafOfRings}
      from $A'$ to $A$, or a sheaf in the first argument
    g:{SheafMap,CoherentSheaf,SheafOfRings}
      from $B$ to $B'$, or a sheaf in the second argument
  Outputs
    :SheafMap
      from $\mathcal{H}om(A,B)$ to $\mathcal{H}om(A',B')$
  Description
    Text
      On local sections the map sends $u$ to $g \circ u \circ f$.
      When one argument is a sheaf it stands for its identity map. A
      sheaf of rings stands for the identity of its rank-one free module.
      Each map can be given on a different truncation of its source module.
      For homogeneous matrix representatives the degree of the result is the sum of their degrees.
    Example
      S = QQ[x,y,z]; X = Proj S;
      P = sheaf(X, comodule ideal(x,y));
      H = sheafHom(P,P);
      sheafHom(id_P,id_P) == id_H
    Text
      At $p=[0:0:1]$ the stalk of $P$ is the residue field. Every
      endomorphism of this stalk is scalar multiplication, so
      $\mathcal{H}om(P,P)$ is again the point sheaf. The two identity
      maps fix every scalar.
    Text
      Now take the rank-two trivial bundle on the projective line. Let $u$
      project onto its first summand. We represent the two changes of basis
      $f$ and $g$ on different source truncations. The column returned by
      @TT "homomorphism' u"@ for the module matrix $u$ gives its section
      of the internal Hom after sheafification.
    Example
      S = QQ[x,y]; X = Proj S; A = OO_X^2; M = module A;
      m = map(M,M,{{1,1},{0,1}}); n = map(M,M,{{1,0},{2,1}});
      i = d -> inducedMap(M,truncate(d,M,MinimalGenerators=>false));
      f = map(A,A,m*i(1),1); g = map(A,A,n*i(2),2);
      u = map(M,M,{{1,0},{0,0}}); v = map(M,M,{{1,1},{2,2}});
      section = a -> sheaf(X,homomorphism' a);
      (g*sheaf(X,u)*f == sheaf(X,v), sheafHom(f,g)*section u == section v)
      sheafHom(prune f,prune g)*section u == section v
    Text
      The composite sends $(a,b)$ first to $(a+b,b)$, then to $(a+b,0)$,
      and finally to $(a+b,2(a+b))$. Thus its matrix is $v$. The two Hom
      computations give the section represented by this same matrix before
      and after pruning.
    Text
      @TO [sheafHom, DegreeLimit]@ limits the generators computed for the two
      endpoint Hom modules. The target must contain the image after sheafification.

-----------------------------------------------------------------------------
-- Ext
-----------------------------------------------------------------------------

-- Note: TruncateDegree is set by Ext^ZZ(CoherentSheaf, SumOfTwists)
-- and used by yonedaSheafExtension to construct the extensions
Node
  Key
    (Ext, ZZ, CoherentSheaf, SumOfTwists)
    (Ext, ZZ, SheafOfRings,  SumOfTwists)
    -- TODO: document the option MinimalGenerators
  Headline
    global Ext
  Usage
    Ext^i(F, G(>=d))
  Inputs
    i:ZZ
    F:{CoherentSheaf,SheafOfRings}
    G(>=d):SumOfTwists -- see @TO2 {(symbol SPACE, CoherentSheaf, LowerBound), TT "G(>=d)"}@
  Outputs
    :Module
      $\bigoplus_{j \geq d} \mathrm{Ext}_X^i(F, G(j))$
  Description
    Text
      If @TT "F"@ or @TT "G"@ is a @syn SheafOfRings@, it is regarded as a sheaf of modules in the evident way.
    Text
      Both @TT "F"@ and @TT "G"@ must be coherent sheaves on the same projective variety or scheme $X$.
    Text
      As an example, we consider the rational quartic curve in $\mathbf P^3$.
    Example
      S = QQ[a..d]
      I = monomialCurveIdeal(S, {1,3,4})
      R = S/I
      X = Proj R
      IX = sheaf (module I ** R)
      Ext^1(IX, OO_X(>=-3))
      Ext^0(IX, OO_X(>=-10))
    Text
      The algorithm used may be found in:
    Code
      UL { LI { "Smith, G., ", EM "Computing global extension modules", ", J. Symbolic Comp (2000) 29, 729-746." } }
    Text
      If the vector space $\mathrm{Ext}^i(M, N)$ is desired, see @TO (Ext,ZZ,CoherentSheaf,CoherentSheaf)@.
  SeeAlso
    resolution
    Tor
    Hom
    HH
    sheafExt
--    yonedaSheafExtension

Node
  Key
    (Ext, ZZ, CoherentSheaf, CoherentSheaf)
    (Ext, ZZ, CoherentSheaf, SheafOfRings)
    (Ext, ZZ, SheafOfRings, CoherentSheaf)
    (Ext, ZZ, SheafOfRings, SheafOfRings)
  Usage
    Ext^i(F, G)
  Headline
    global Ext
  Inputs
    i:ZZ
    F:{SheafOfRings,CoherentSheaf}
    G:{SheafOfRings,CoherentSheaf}
  Outputs
    :Module
      the global Ext module $\mathrm{Ext}^i_X(\mathcal F, \mathcal G)$
  Description
    Text
      The global Ext module $\operatorname{Ext}^i_X (\mathcal F, \mathcal G)$ is a vector space, defined
      as the $i$th right derived functor of the global Hom functor $\operatorname{Hom}_X (\mathcal{F}, -)$. The
      elements of the $i$th global Ext functor represent extensions of the sheaf $\mathcal{F}$ by $\mathcal{G}$; that
      is, exact sequences of sheaves of the form
      $$0 \to \mathcal{G} \to \mathcal{C}_i \to \mathcal{C}_{i-1} \to \cdots \to \mathcal{C}_1 \to \mathcal{F} \to 0.$$
      These representatives can be accessed using the --put in yonedaSheafExt command
    Text
      In degree zero, @TT "Ext^0(F,G)"@ uses the ordered basis of @TT "Hom(F,G)"@.
      Applying @TO homomorphism@ to a basis column recovers the corresponding sheaf map.
    Text
      Let $R$ be the standard graded coordinate ring of $X$, and write
      $F=\widetilde M$ and $G=\widetilde N$. For sufficiently large $d$,
      Smith's theorem identifies
      $$\operatorname{Ext}^i_X(F,G) \cong \operatorname{Ext}^i_R(M_{\ge d},N)_0.$$
      A resolution of $N$ over the ambient polynomial ring gives a bound for $d$.
      The module Ext on the right is computed over $R$.
    Text
      If @TT "F"@ or @TT "G"@ is a @syn SheafOfRings@, it is regarded as a sheaf of modules in the evident way.
    Text
      Both @TT "F"@ and @TT "S"@ must be coherent sheaves on the same projective variety or scheme $X$.
    Text
      As an example, we compute $\mathrm{Hom}_X(\mathcal I_X,\mathcalO_X)$ and $\mathrm{Ext}^1_X(\mathcal I_X,\mathcal O_X)$,
      for the rational quartic curve in $\PP^3$.
    Example
      S = QQ[a..d];
      I = monomialCurveIdeal(S,{1,3,4})
      R = S/I
      X = Proj R
      IX = sheaf (module I ** R)
      Hom(IX, OO_X)
      Ext^1(IX, OO_X)
    Text
      The $\mathrm{Ext}^1$ being zero says that the point corresponding to $I$
      on the Hilbert scheme is smooth (unobstructed), and vector space dimension
      of $\mathrm{Hom}$ tells us that the dimension of the component at the point $I$ is 16.
    Text
      The algorithm used may be found in:
    Code
      UL { LI { "Smith, G., ", EM "Computing global extension modules", ", J. Symbolic Comp (2000) 29, 729-746." } }
    Text
      If the module $\bigoplus_{a\geq 0} \mathrm{Ext}^i(M, N(a))$ is desired, see @TO (Ext,ZZ,CoherentSheaf,SumOfTwists)@.
  SeeAlso
    resolution
    Tor
    Hom
    HH
    sheafExt

Node
  Key
    (Ext, ZZ, CoherentSheaf, SheafMap)
    (Ext, ZZ, SheafOfRings, SheafMap)
  Headline
    maps on global Ext induced by a sheaf map
  Usage
    Ext^i(F, g)
  Inputs
    i:ZZ
    F:{CoherentSheaf,SheafOfRings}
    g:{SheafMap}
  Outputs
    :Matrix
      the induced map on global Ext $\mathrm{Ext}^i_X(\mathcal{F} , g)$, where $g$ is some morphism of sheaves
  Description
    Text
      As explained in @TO (Ext, ZZ, CoherentSheaf, CoherentSheaf)@, the global Ext module $\operatorname{Ext}^i_X (\mathcal F, \mathcal G)$ is a
      vector space, defined as the $i$th right derived functor of the global Hom functor $\operatorname{Hom}_X (\mathcal{F}, -)$.
      In particular, this implies that for any morphism of sheaves $g : \mathcal{G} \to \mathcal{G}'$ there is an induced map
      $$\operatorname{Ext}^i_X (\mathcal F , g) : \operatorname{Ext}^i_X (\mathcal F , \mathcal G) \to \operatorname{Ext}^i_X (\mathcal F , \mathcal{G}').$$
    Text
      In degree zero the map is postcomposition. In the ordered global Hom bases
      the image of the column representing $u$ has coordinates @TT "homomorphism'(g*u)"@.
    Text
      In positive degrees the method uses graded Ext over the homogeneous
      coordinate ring. If $g$ is represented on a truncation, the method
      restricts the first module far enough to use that representative.
      It expresses the answer in the bases of the two named global Ext groups.
    Text
      The inputs must be defined on the same projective scheme over a field
      with standard graded coordinate ring. To use a nonzero map whose
      matrix has a shift, absorb the shift in its target to obtain a
      degree-zero map. A zero sheaf map may have any matrix degree.
      A @syn SheafOfRings@ in the first argument stands for the rank-one
      $\mathcal{O}_X$-module.
      In particular, if $\mathcal{F} = \mathcal{O}_X$ then the map being computed is just the induced map
      on cohomology
      $$H^i (g) : H^i (\mathcal{G}) \to H^i (\mathcal{G}').$$
      Global Ext and cohomology can express this map in different bases.
    Example
      S = QQ[x,y]; X = Proj S; O = OO_X^1; L = O(-2);
      D = truncate(3,module L,MinimalGenerators=>false);
      g = map(L,L,inducedMap(module L,D),3);
      E = Ext^1(O,L);
      (rank E, Ext^1(O,g) == id_E)
    Text
      On the projective line
      $\operatorname{Ext}^1_X(\mathcal O,\mathcal O(-2))=H^1(X,\mathcal O(-2))$
      is one-dimensional. The inclusion of
      the truncated module represents the identity of $\mathcal O(-2)$.
      Pushing an extension out along this identity preserves its class.
    Text
      The algorithm used may be found in:
    Code
      UL { LI { "Smith, G., ", EM "Computing global extension modules", ", J. Symbolic Comp (2000) 29, 729-746." } }
    Text
      If the module $\bigoplus_{a\geq 0} \mathrm{Ext}^i(M, N(a))$ is desired, see @TO (Ext,ZZ,CoherentSheaf,SumOfTwists)@.
  SeeAlso
    resolution
    Tor
    Hom
    HH
    sheafExt

Node
  Key
    (Ext, ZZ, SheafMap, CoherentSheaf)
    (Ext, ZZ, SheafMap, SheafOfRings)
    (Ext, ZZ, SheafMap, SheafMap)
  Headline
    pullback and pushforward on global Ext
  Usage
    Ext^i(f, g)
  Inputs
    i:ZZ
      the cohomological degree
    f:SheafMap
      from $A'$ to $A$
    g:{CoherentSheaf,SheafOfRings,SheafMap}
      a sheaf $B$ or a map from $B$ to $B'$
  Outputs
    :Matrix
      from $\operatorname{Ext}^i_X(A,B)$ to $\operatorname{Ext}^i_X(A',B')$
  Description
    Text
      @TT "Ext^i(f,B)"@ pulls back extension classes along $f$.
      With two maps, @TT "Ext^i(f,g)"@ also pushes forward along $g$.
      Pullback reverses the order of composition, and pushforward preserves it.
      In degree zero the action sends $u$ to $g\circ u\circ f$.
    Text
      The maps must be on the same projective scheme over a field with
      standard graded coordinate ring. The two source cutoffs can differ.
      In positive cohomological degree the matrix degrees of two nonzero
      maps must sum to zero. Thus a pullback and a pushforward of opposite
      degrees can be composed before taking the degree-zero part. A zero
      factor gives the zero action even when its matrix has a shift.
      In cohomological degree zero the same degree test applies to the
      induced map on the internal Hom if that map is nonzero. Negative
      cohomological degrees give zero groups. Options passed to @TO Ext@
      are used to form the two endpoint groups.
    Example
      S = QQ[x,y]; X = Proj S; A = OO_X^2; M = module A;
      f = sheaf(X, map(M,M,{{1,1},{0,1}}));
      g = sheaf(X, map(M,M,{{1,0},{2,1}}));
      E = Ext^0(A,A); h = Ext^0(f,g);
      h_{0} == homomorphism'(g * homomorphism(E_{0}) * f)
    Text
      Here $E$ is the four-dimensional space of constant endomorphisms
      of the rank-two trivial bundle. The first column of $h$ gives the
      coordinates of the first basis endomorphism after precomposition
      by $f$ and postcomposition by $g$.
    Text
      On a singular scheme higher Ext can persist above the dimension of the
      scheme. On this double point the residue sheaf has a periodic resolution.
    Example
      S = QQ[x,t]; R = S/ideal(x^2); X = Proj R;
      K = sheaf(X,comodule ideal R_0);
      rank Ext^5(K,K)
      Ext^5(2*id_K,3*id_K) == 6*id_(Ext^5(K,K))
    Text
      On the chart $t\ne0$ the local ring is $\mathbb Q[u]/(u^2)$,
      with $u=x/t$. The residue field has a resolution with one free
      generator in every degree and each differential multiplication by
      $u$. Applying Hom into the residue field kills the differentials,
      so the fifth Ext group has dimension one. Pulling back by two and
      pushing forward by three multiplies its generator by six.
    Example
      a = R_1*id_K; b = inverse a;
      (degree a, degree b, Ext^5(a,b) == id_(Ext^5(K,K)))
    Text
      Multiplication by $t$ is invertible on the support of $K$. Its
      degree is one and the inverse has degree minus one. Pulling back
      by $t$ and pushing forward by its inverse cancel on the extension
      class, so the induced degree-zero endomorphism is the identity.
  SeeAlso
    (Ext, ZZ, CoherentSheaf, SheafMap)
    (Hom, CoherentSheaf, CoherentSheaf)
    (sheafHom, SheafMap, SheafMap)

-- Node
--   Key
--     ExtLongExactSequence
--   (ExtLongExactSequence, CoherentSheaf, SheafMap)
--   (ExtLongExactSequence, CoherentSheaf, SheafMap, SheafMap)
--   [ExtLongExactSequence, Concentration]
--   Headline
--     the long exact sequence of the Ext functor

-----------------------------------------------------------------------------
-- sheafExt
-----------------------------------------------------------------------------

Node
  Key
    sheafExt
   (sheafExt, ZZ, CoherentSheaf, CoherentSheaf)
   (sheafExt, ZZ, SheafOfRings, CoherentSheaf)
   (sheafExt, ZZ, CoherentSheaf, SheafOfRings)
   (sheafExt, ZZ, SheafOfRings, SheafOfRings)
  Headline
    sheaf extension of coherent sheaves
  Usage
    sheafExt^n(F,G)
  Inputs
    n:ZZ
    F:{SheafOfRings,CoherentSheaf}
    G:{SheafOfRings,CoherentSheaf}
  Outputs
    :CoherentSheaf
      the n-th sheaf extension of @TT "F"@ and @TT "G"@
  Description
    Text
      If @TT "F"@ or @TT "G"@ is a @syn SheafOfRings@, it is regarded as a sheaf of modules in the evident way.
    Text
      Both @TT "F"@ and @TT "S"@ must be coherent sheaves on the same projective variety or scheme $X$.
    Text
      The result is the sheaf associated to the graded module @TT "Ext^n(module F, module G)"@.
    Example
      X = Proj QQ[x,y]
      sheafExt^1(OO_X^1(2), OO_X^1(-11))
  SeeAlso
    sheafHom
    Hom
    Ext
    HH
    (Ext, ZZ, CoherentSheaf, CoherentSheaf)
///


///
Node
  Key
   (determinant, CoherentSheaf)
  Headline
    sheaf extension of coherent sheaves
  Usage
    determinant(F)
  Inputs
    F:CoherentSheaf
      preferably a vector bundle in order for determinant to be well-defined
  Outputs
    :CoherentSheaf
      the top exterior power of the sheaf F
  Description
    Text
      The determinant of a vector bundle is defined to be the top exterior power of that bundle. More precisely,
      if $\mathcal E$ has rank $n$, then
      $$\operatorname{det} (\mathcal E) := \bigwedge^n \mathcal{E}.$$
    Text
      Both @TT "F"@ and @TT "G"@ must be coherent sheaves on the same projective variety or scheme $X$.
    Text
      The result is the sheaf associated to the graded module $\bigwedge^n M$.
    Example
      X = Proj QQ[x,y] ----KELLER: DO
      sheafExt^1(OO_X^1(2), OO_X^1(-11))
  SeeAlso
    sheafHom
    Hom
    Ext
    HH
    (Ext, ZZ, CoherentSheaf, CoherentSheaf)
///
