undocumented {
    -- TODO: document some of these
    (symbol SPACE, SheafMap, ZZ),
    (symbol +,   SheafMap, SheafMap),
    (symbol *,   RingElement, SheafMap), (symbol *, ZZ, SheafMap),
    (symbol -,   SheafMap, SheafMap), (symbol -, SheafMap),
    (symbol |,   SheafMap, SheafMap),
    (symbol ||,  SheafMap, SheafMap),
    }

-----------------------------------------------------------------------------
-- Types and basic constructors and methods that return a coherent sheaf map
-----------------------------------------------------------------------------

doc ///
Node
  Key
    SheafMap
  Headline
    the class of morphisms of coherent sheaves
  Description
    Text
      The most essential data of the type @TO CoherentSheaf@ in Macaulay2 is the representative
      module. For morphisms of sheaves, the data type requires a little
      more care, because even if $\mathcal{F}$ and $\mathcal{G}$ are sheaves represented by
      modules $M$ and $N$, respectively, a morphism of sheaves $\phi : \mathcal F \to \mathcal G$ is not necessarily the sheaf associated
      to a module map $\psi : M \to N$. Indeed, the best one can say is that $\phi$ is represented by some map
      $$\psi : M_{\geq d} \to N,$$
      where $d$ is some truncation degree. This means that in Macaulay2, a morphism of sheaves is
      represented as a morphism from some truncation of the source representative to the target representative.
    Example
      S = QQ[x..z]; X = Proj S;
      f = sheaf(X, vars S, 3);
      (f.degree, degree matrix f)
      (source f, target f)
    Text
      Here the cutoff @TT "f.degree"@ is 3. The matrix is homogeneous of degree
      @TT "{0}"@, the degree returned by @TT "degree matrix f"@. The source
      sheaf retains its original presentation even though the matrix is
      defined on its degree-three truncation.
  Subnodes
    (map, CoherentSheaf, CoherentSheaf, Matrix)
    (random, CoherentSheaf, CoherentSheaf)
    (inducedMap, CoherentSheaf, CoherentSheaf)
    (kernel, SheafMap)
    (image, SheafMap)
    (coimage, SheafMap)
    (cokernel, SheafMap)
    (pullback, SheafMap, SheafMap)
    (quotient, SheafMap, SheafMap)
    (tensor, SheafMap, SheafMap)
    (dual, SheafMap)
    (exteriorPower, ZZ, SheafMap)

Node
  Key
    (inverse, SheafMap)
  Headline
    invert an isomorphism of coherent sheaves
  Usage
    inverse f
  Description
    Text
      The result has the original endpoints in reverse order and the opposite
      homogeneous matrix degree. A module isomorphism can be inverted directly.
      For a standard graded coordinate ring over a field, finite-length kernel
      and cokernel also give a sheaf isomorphism. In that case the algorithm
      inverts a module map above the last degrees of both defects. A map
      with positive-dimensional kernel or cokernel raises an error.
    Example
      S=QQ[x,y,z]; X=Proj S; M=truncate(2,S^1);
      f=sheaf(X,inducedMap(S^1,M)); g=inverse f;
      (g*f == id_(source f), f*g == id_(target f))

Node
  Key
    (symbol *, SheafMap, SheafMap)
    (symbol ==, SheafMap, SheafMap)
    (symbol ==, SheafMap, ZZ)
    (symbol ==, ZZ, SheafMap)
  Headline
    compose and compare coherent sheaf maps
  Description
    Text
      In @TT "f*g"@ the map $g$ is applied first. Equal middle sheaves with
      different module presentations are identified using their maps to the
      pruned presentations. For parallel maps of the same homogeneous degree,
      equality is tested on a common source truncation. Their difference is zero
      on a standard graded projective scheme precisely when its image has finite
      length. Comparison with a nonzero integer uses the corresponding multiple
      of the identity. Comparison with zero applies to arbitrary endpoints.

Node
  Key
    (isInjective, SheafMap)
    (isSurjective, SheafMap)
    (isIsomorphism, SheafMap)
  Headline
    test injectivity, surjectivity and invertibility on a projective scheme
  Description
    Text
      These tests use the vanishing of the kernel, the cokernel, or both as
      coherent sheaves. For example, the inclusion of a power of the irrelevant
      ideal in its standard graded polynomial ring induces an isomorphism of sheaves.

Node
  Key
    (map, CoherentSheaf, CoherentSheaf, Matrix)
    (map, CoherentSheaf, CoherentSheaf, Matrix, InfiniteNumber)
    (map, CoherentSheaf, CoherentSheaf, Matrix, ZZ)
    (map, CoherentSheaf, Nothing,       Matrix)
    (map, Nothing,       CoherentSheaf, Matrix)
    (map, CoherentSheaf, CoherentSheaf, SheafMap)
    (map, CoherentSheaf, CoherentSheaf, ZZ)
    (map, CoherentSheaf, Module, ZZ)
    (map, Module, CoherentSheaf, ZZ)
  Headline
    construct a morphism with specified target and source sheaves
  Description
    Text
      The order is @TT "map(G,F,phi)"@ for a map from F to G. The sheaves
      must lie on the same projective variety. An omitted endpoint is inferred
      from the matrix over the variety of the supplied endpoint. Use
      @TT "map(G,F,0)"@ for the zero map and @TT "id_F"@ for the identity.
    Text
      The matrix must be homogeneous and descend through its source relations.
      In the standard graded case, @TT "map(G,F,phi,d)"@ and
      @TT "map(G,F,phi,Degree=>d)"@ use the same source cutoff. A matrix on
      the full module is restricted when necessary. A matrix supplied on
      another presentation must agree with the prescribed source truncation
      through the canonical identification in the common ambient module.
      The image must descend to the declared target. With no cutoff, the
      least generator degree of the matrix source is used.
    Example
      S = QQ[x,y,z]; X = Proj S; O = OO_X^1;
      I = module ideal vars S; J = sheaf(X,I);
      f = map(J,O,id_I,1);
      (source f === O, target f === J, f.degree, isWellDefined f)
    Text
      The last example presents a morphism from the structure sheaf to the
      sheaf of the irrelevant ideal. Its identity representative on the ideal
      does not extend to a degree-zero module map from the full polynomial
      ring to that ideal. Copying with @TT "map(G,F,f)"@ preserves the cutoff
      unless a new cutoff is supplied.

Node
  Key
    (sheaf, Matrix)
    (sheaf, Matrix, ZZ)
    (sheaf, Variety, Matrix)
    (sheaf, Variety, Matrix, ZZ)
    (sheaf, SheafMap)
  Headline
    sheafify a homogeneous matrix
  Description
    Text
      @TT "sheaf(X,phi)"@ uses X for both endpoints. @TT "sheaf(X,phi,d)"@
      restricts the matrix source at d and keeps the declared target module.
      These forms explicitly choose the variety when a coordinate ring has
      been used for both Spec and Proj. With no X, @TT "sheaf phi"@ uses the
      variety associated to the ring of the matrix. Applying @TO sheaf@ to
      an existing sheaf map returns that map.

Node
  Key
    (random, CoherentSheaf, CoherentSheaf)
  Headline
    generate a random map of coherent sheaves
  Usage
    random(G, F)
  Inputs
    G:CoherentSheaf -- the target
    F:CoherentSheaf -- the source
  Outputs
    :SheafMap
  Description
    Text
      The module-level random method supplies the candidate matrix. Options
      such as @TT "MaximalRank=>true"@ can produce an inhomogeneous module
      matrix, in which case construction of a sheaf map raises an error.
  SeeAlso
    setRandomSeed
    (random, Module, Module)
    (map, CoherentSheaf, CoherentSheaf, Matrix)

Node
  Key
    (inducedMap, CoherentSheaf, CoherentSheaf)
    (inducedMap, CoherentSheaf, CoherentSheaf, SheafMap)
  Headline
    induce a map on subquotient sheaves
  Usage
    inducedMap(G,F)
    inducedMap(G,F,f)
  Description
    Text
      Both forms give a map from F to G on the same projective variety.
      The two-argument form uses the identity on the common ambient free
      module of the two presentations. It gives, for example, the inclusion
      of an ideal sheaf into the structure sheaf and the projection onto
      the quotient by that ideal. Their composite is zero.
    Example
      S = QQ[x,y]; X = Proj S; O = OO_X^1;
      I = sheaf(X,ideal x); Q = sheaf(X,S^1/ideal x);
      i = inducedMap(O,I); q = inducedMap(Q,O);
      q*i == 0
    Text
      The three-argument form uses the matrix of @TT "f"@. The new source
      and target must have compatible module presentations. For instance,
      if F is a subsheaf of the source and G a subsheaf of the target,
      the restriction of @TT "f"@ to F must land in G. For quotient
      presentations the matrix must also carry source relations to target
      relations. In this example multiplication by $x$ takes $(x)$ into
      $(x^2)$. The two inclusions give a commuting square.
    Example
      J = sheaf(X,ideal(x^2)); j = inducedMap(O,J);
      f = sheaf(X,map(S^1,S^1,{{x}},Degree=>{1}),2);
      h = inducedMap(J,I,f);
      (source h === I, target h === J, j*h == f*i)
      (h.degree, degree h)
    Text
      In this square the original source cutoff 2 suffices, so @TT "h.degree"@ is 2.
      The homogeneous matrix degree @TT "degree h"@ is @TT "{1}"@.
      The @TT "Degree"@ option to @TO inducedMap@ specifies this homogeneous degree.
    Text
      Either form can use a higher source cutoff when containment or descent
      holds only after sheafification. For example, the inclusion of the
      square of the irrelevant ideal into the polynomial ring becomes an
      isomorphism on projective space. The inverse induced by the ambient
      identity starts in degree 2. A containment or relation that still
      fails on the projective variety raises an error, including with
      @TT "Verify=>false"@.
    Example
      T = sheaf(X,truncate(2,S^1)); inclusion = inducedMap(O,T);
      back = inducedMap(T,O);
      (back.degree, inclusion*back == id_O, back*inclusion == id_T)
  SeeAlso
    (map, CoherentSheaf, CoherentSheaf, Matrix)
    (inducedMap, Module, Module)
    (inducedMap, Module, Module, Matrix)

-- Node
--   Key
--     cotangentSurjection
--   (cotangentSurjection, ProjectiveVariety)

-- Node
--   Key
--     embeddedToAbstract
--   (embeddedToAbstract, ProjectiveVariety)

-----------------------------------------------------------------------------
-- Basic methods for sheaves
-----------------------------------------------------------------------------

Node
  Key
    (matrix, SheafMap)
  Headline
    the module map representing a morphism of coherent sheaves
  Usage
    matrix phi
    phi.map
  Inputs
    phi:SheafMap
  Outputs
    :Matrix
  SeeAlso
    (truncate, List, Module)
    (truncate, Nothing, List, Matrix)

Node
  Key
    (isWellDefined, SheafMap)
  Headline
    whether a morphism of coherent sheaves is well-defined
  Usage
    isWellDefined phi
  Inputs
    phi:SheafMap
  Outputs
    :Boolean
  Description
    Text
      Checks the stored map and its endpoints on their common projective
      variety. Its matrix must be homogeneous over the coordinate ring,
      respect the relations of its source and have the declared target
      module. The matrix source must present the truncation of the source
      sheaf's module at @TT "phi.degree"@. A cutoff of @TT "infinity"@
      requires a zero matrix source and a zero source sheaf. Malformed
      map data give @TT "false"@. Set @TT "debugLevel = 1"@ to print a
      diagnostic when a check fails.
    Text
      Several representatives of the same sheaf map can pass these checks.
      Here the identity is represented on the degree-three truncation.
    Example
      S = QQ[x,y]; X = Proj S; O = OO_X^1;
      f = map(O,O,id_(S^1),3);
      (isWellDefined f, f.degree, f == id_O)
  SeeAlso
    (map, CoherentSheaf, CoherentSheaf, Matrix)
    (isWellDefined, CoherentSheaf)
    (isWellDefined, Variety)
    (isWellDefined, Matrix)

Node
  Key
    (kernel, SheafMap)
  Headline
    compute the kernel subsheaf of a sheaf map
  Usage
    K = kernel f
  Inputs
    f:SheafMap
  Outputs
    K:CoherentSheaf
  Description
    Text
      If the stored matrix is $a:M_{\ge d}\to N$, the module representing
      the kernel is $\ker a$. Sheafifying gives the kernel in the source of $f$.
      This method uses the default options for the matrix kernel even when
      options are supplied to @TT "kernel f"@.
    Text
      For example, on the projective line the row $(x,y)$ maps
      $\mathcal O(-1)^2$ onto $\mathcal O$. Its syzygy $(-y,x)$ has degree 2.
      What happens to that syzygy when the matrix starts in degree 3?
    Example
      S = QQ[x,y]; X = Proj S;
      a = map(S^1,S^{-1,-1},{{x,y}});
      f = sheaf(X,a,3); K = kernel f;
      (f.degree, degrees prune module K)
    Text
      The two degree-three generators are the multiples of the syzygy by $x$
      and $y$. Thus the kernel module is isomorphic to $(x,y)S(-2)$.
      On the chart where $x$ is invertible the first multiple generates the
      same line as the original syzygy, and on the other chart the second does.
      The syzygy itself therefore identifies $\mathcal O(-2)$ with the kernel
      on the whole projective line. We can check this identification directly.
    Example
      s = sheaf(X,map(source a,S^{-2},{{-y},{x}}));
      (f*s == 0, isIsomorphism inducedMap(K,source s,s))
  SeeAlso
    (image, SheafMap)
    (inducedMap, CoherentSheaf, CoherentSheaf, SheafMap)

Node
  Key
    (image, SheafMap)
  Headline
    compute the image subsheaf of a sheaf map
  Usage
    J = image f
  Inputs
    f:SheafMap
  Outputs
    J:CoherentSheaf
  Description
    Text
      The result is represented by the image of @TT "matrix f"@ inside the
      target module. On the projective plane, the row $(x,y)$ maps
      $\mathcal O(-1)^2$ to $\mathcal O$. We represent it from degree 2
      onward and inspect the ideal generated by its image.
    Example
      S = QQ[x,y,z]; X = Proj S;
      a = map(S^1,S^{-1,-1},{{x,y}});
      f = sheaf(X,a,2); J = image f;
      B = ideal gens module J; I = ideal(x,y); m = ideal vars S;
      trim B
      (B == m*I, saturate(B,m) == I)
    Text
      Truncation replaces the two linear generators with the five quadrics
      generating $(x,y,z)(x,y)$. Saturating by the irrelevant ideal recovers
      $(x,y)$. Thus the image sheaf is the ideal sheaf of $p=[0:0:1]$.
      It equals the structure sheaf off $p$, and its stalk at $p$ is the
      maximal ideal of the local ring. The inclusion into the sheaf of
      $(x,y)$ realizes this identification.
    Example
      isIsomorphism inducedMap(sheaf(X,I),J)
  SeeAlso
    (coimage, SheafMap)
    (cokernel, SheafMap)

Node
  Key
    (coimage, SheafMap)
  Headline
    quotient the source of a sheaf map by its kernel
  Usage
    Q = coimage f
  Inputs
    f:SheafMap
  Outputs
    Q:CoherentSheaf
  Description
    Text
      For a matrix $a:M_{\ge d}\to N$ representing $f$, the coimage is
      represented by $M_{\ge d}/\ker a$. It inherits the grading of the
      source. For a degree-zero map, $f$ induces an isomorphism from its
      coimage to its image.
    Text
      Let $F$ be the structure sheaf of the doubled point $x^2=0$ on the
      projective line. On the chart $y\ne0$ its coordinate ring is
      $A=\mathbb Q[u]/(u^2)$ with $u=x/y$. Multiplication by $u$ gives
      an endomorphism of $F$, since this chart contains its support.
      On the full cyclic module $M=S/(x^2)$ every degree-zero endomorphism
      is scalar. On $M_{\ge1}$ we can write the desired map by sending
      its generators $x,y$ to $0,x$, respectively.
    Example
      S = QQ[x,y]; X = Proj S; M = S^1/ideal(x^2); F = sheaf(X,M);
      D = image map(M,S^{-1,-1},{{x,y}});
      a = map(M,D,{{0,x}}); f = map(F,F,a,1);
      Q = coimage f;
      (f != 0, f*f == 0)
      (rank HH^0 F, rank HH^0 Q, annihilator module Q == ideal x)
      isIsomorphism inducedMap(image f,Q,f)
    Text
      Multiplication by $u$ kills exactly $(u)$ in $A$. Its coimage
      $A/(u)$ is the structure sheaf of the reduced point $[0:1]$.
      The dimensions of global sections record the drop in length from
      two to one. The last comparison is the isomorphism $A/(u)\to(u)$
      that sends the class of $1$ to $u$.
    Text
      For a homogeneous map of degree $k$, the comparison from coimage to
      image has degree $k$, so the degree-zero identification is with the
      image twisted by $k$. For example, multiplication by $x$ of degree
      one on $S$ has coimage $\mathcal O$ and image $\mathcal O(-1)$.
    Example
      g = sheaf(X,map(S^1,S^1,{{x}},Degree=>{1}));
      c = inducedMap(image g,coimage g,g);
      (rank HH^0 coimage g, rank HH^0 image g, degree c)
  SeeAlso
    (kernel, SheafMap)
    (image, SheafMap)

Node
  Key
    (cokernel, SheafMap)
  Headline
    quotient the target of a sheaf map by its image
  Usage
    C = cokernel f
  Inputs
    f:SheafMap
  Outputs
    C:CoherentSheaf
  Description
    Text
      If $a:M_{\ge d}\to N$ represents $f$, the cokernel is the sheaf
      associated to $N/\operatorname{im}a$. On the projective line,
      consider multiplication by $x^2$ from $\mathcal O(-2)$ to $\mathcal O$,
      represented from degree 3 onward.
    Example
      S = QQ[x,y]; X = Proj S;
      a = map(S^1,S^{-2},{{x^2}});
      f = sheaf(X,a,3); C = cokernel f;
      J = annihilator module C; m = ideal vars S;
      (J == ideal(x^2)*m, saturate(J,m) == ideal(x^2), rank HH^0 C)
    Text
      The graded cokernel is $S/(x^2(x,y))$. Saturation removes the extra
      factor $(x,y)$ from its defining ideal. On the chart $y\ne0$ the
      quotient has basis $1,u$ with $u=x/y$ and $u^2=0$. The cokernel
      sheaf is supported at $[0:1]$ and has length two there.
    Text
      For the identity with cutoff 2, the entire graded cokernel disappears
      on the projective line.
    Example
      h = sheaf(X,id_(S^1),2);
      (coker matrix h != 0, cokernel h == 0)
    Text
      Here the module cokernel is $S/(x,y)^2$. Localizing at either $x$ or
      $y$ kills it, so the sheaf map is surjective on both standard charts.
  SeeAlso
    (image, SheafMap)
    (isSurjective, SheafMap)

Node
  Key
    (pullback, SheafMap, SheafMap)
    (pushout, SheafMap, SheafMap)
  Headline
    construct a pullback or pushout of coherent sheaves
  Usage
    P = pullback(f,g)
    Q = pushout(f,g)
  Description
    Text
      For maps $f:A\to C$ and $g:B\to C$, the entries of
      @TT "P.cache.pullbackMaps"@ are the projections $p:P\to A$ and
      $q:P\to B$, in input order. They satisfy $fp=gq$.
      For maps $f:C\to A$ and $g:C\to B$, the entries of
      @TT "Q.cache.pushoutMaps"@ are the maps $i:A\to Q$ and $j:B\to Q$,
      with $if=jg$.
    Text
      Both constructors also accept a nonempty list of sheaf maps.
      The pullback equalizes all composites into the common target.
      The pushout identifies all composites out of the common source.
      Nonzero sheaf maps must have the same homogeneous degree, and
      each returned leg has degree zero. For a
      singleton, the sole leg identifies the result with the source
      (pullback) or the target (pushout) by the identity matrix.
    Example
      S=QQ[x,y]; O=OO_(Proj S)^1; f=2*id_O; g=3*id_O;
      P=pullback(f,g); (p,q)=toSequence P.cache.pullbackMaps;
      Q=pushout(f,g); (i,j)=toSequence Q.cache.pushoutMaps;
      (f*p == g*q, i*f == j*g)
    Text
      If $u:D\to A$ and $v:D\to B$ satisfy $fu=gv$, then
      @TT "quotient(u||v,p||q)"@ gives the unique map from $D$ to $P$.
      Dually, if $u:A\to D$ and $v:B\to D$ satisfy $uf=vg$, then
      @TT "quotient'(u|v,i|j)"@ gives the unique map from $Q$ to $D$.
  SeeAlso
    (quotient, SheafMap, SheafMap)

Node
  Key
    (homology,SheafMap,SheafMap)
  Headline
    compute homology at the middle sheaf
  Usage
    homology(g,f)
  Inputs
    g:SheafMap -- the outgoing differential
    f:SheafMap -- the incoming differential
  Outputs
    :CoherentSheaf
  Description
    Text
      For $A \xrightarrow{f} B \xrightarrow{g} C$ this returns
      $\ker(g)/\operatorname{im}(f)$ on the projective scheme.
      The two maps may have different source cutoffs. The product must
      vanish after sheafification. A nonzero module composite supported
      at the irrelevant ideal is allowed.
    Example
      S=QQ[x,y,z]; X=Proj S; B=S^{-1,-1};
      g=map(S^1,B,{{x,y}}); f=map(B,S^{-3},{{-y*z},{x*z}});
      H=homology(sheaf(X,g,6),sheaf(X,f,4));
      H == sheaf(X,(S^1/ideal z)**S^{-2})
///

-----------------------------------------------------------------------------
-- Arithmetic operations
-----------------------------------------------------------------------------

doc ///
Node
  Key
    (quotient,  SheafMap, SheafMap)
    (quotient', SheafMap, SheafMap)
    (symbol //, SheafMap, SheafMap)
    (symbol \\, SheafMap, SheafMap)
  Headline
    factor a morphism of coherent sheaves through another
  Usage
    h = quotient(f,g)
    h = f // g
    h = quotient'(f,g)
    h = g \\ f
  Description
    Text
      For maps with a common target, @TT "quotient(f,g)"@ returns a map $h$
      satisfying $gh=f$. For maps with a common source, @TT "quotient'(f,g)"@
      returns a map $h$ satisfying $hg=f$. The homogeneous degree of $h$
      is the degree of $f$ minus the degree of $g$. When several solutions
      exist, either method returns one of them.
    Text
      The methods first try to factor the module representatives and check
      the resulting equality on the projective scheme. Over a standard graded
      coordinate ring over a field, they can also solve the equation in
      the global Hom space. Over a general base, a pullback projection
      tests for a lift through a monomorphism. Dually, a pushout inclusion
      tests for descent along an epimorphism. An unresolved factorization
      raises an error.
  SeeAlso
    (pullback, SheafMap, SheafMap)

Node
  Key
    (symbol ^, SheafMap, ZZ)
  Headline
    raises a SheafMap to a power
  Usage
    f ^ n
  Inputs
    f:SheafMap
      a sheaf map
    n:ZZ
      a non-negative integer
  Outputs
    :SheafMap
      the sheaf map f raised to the power n
  Description
    Text
      This will create a sheaf map g which is the square of f.
    Example
      R = QQ[x,y,z]
      X = variety R
      f = sheafHom(OO_X, OO_X)
      g = f ^ 2

Node
  Key
    (tensor, SheafMap, SheafMap)
    (symbol **, SheafMap, SheafMap)
    (symbol **, SheafMap, SheafOfRings)
    (symbol **, SheafOfRings, SheafMap)
    (symbol **, SheafMap, CoherentSheaf)
    (symbol **, CoherentSheaf, SheafMap)
    (symbol ^**, SheafMap, ZZ)
  Headline
    tensor morphisms of coherent sheaves
  Usage
    f ** g
    tensor(f,g)
    f ^** n
  Description
    Text
      For $f:F\to G$ and $g:H\to K$ on the same projective scheme, the
      tensor product maps $F\otimes H$ to $G\otimes K$ and sends
      $u\otimes v$ to $f(u)\otimes g(v)$. Its homogeneous degree is
      the sum of the two map degrees. A sheaf in either position supplies
      its identity map. The structure sheaf is the tensor unit.
    Text
      Representatives on proper source truncations can give a different
      module presentation for the tensor product. The inclusions of those
      truncations induce an isomorphism on the projective scheme, which
      identifies the source with @TT "source f ** source g"@.
      For a nonnegative integer @TT "n"@, @TT "f ^** n"@ takes the
      tensor product of @TT "n"@ copies of the map. Its zeroth power is
      the identity of the structure sheaf.
    Example
      R=QQ[x,y]; X=Proj R; P=sheaf(X,R^1/ideal x); M=module P;
      T=truncate(3,M,MinimalGenerators=>false);
      f=map(P,P,inducedMap(M,T),3);
      (source(f**f) === P**P, f**f == id_(P**P), f^**0 == id_(OO_X^1))

Node
  Key
    (dual, SheafMap)
  Headline
    pull back local functionals along a sheaf map
  Usage
    dual f
  Description
    Text
      For $f:F\to G$, the result maps $G^\vee$ to $F^\vee$ by
      $\lambda\mapsto\lambda\circ f$. It has the homogeneous degree of
      @TT "f"@ and reverses the order of composition. On free modules
      it is represented by the transpose. If the input matrix is defined
      on a proper source truncation, restriction identifies the dual of
      that truncation with the dual of the named source sheaf on Proj.
    Example
      R=QQ[x,y]; X=Proj R; f=sheaf(X,map(R^1,R^2,{{x,y}},Degree=>{1}));
      h=dual f;
      (source h === dual target f, target h === dual source f, matrix h)
  SeeAlso
    (dual, CoherentSheaf)

Node
  Key
    (exteriorPower, ZZ, SheafMap)
    (symmetricPower, ZZ, SheafMap)
  Headline
    take an exterior or symmetric power of a sheaf map
  Usage
    exteriorPower(d,f)
    symmetricPower(d,f)
  Description
    Text
      For $f:F\to G$, these maps go from $\bigwedge^d F$ to
      $\bigwedge^d G$ and from $\operatorname{Sym}^d F$ to
      $\operatorname{Sym}^d G$, respectively. They apply $f$ to
      each factor of a wedge or a product. Symmetric powers use
      ordinary polynomial multiplication over the coefficient field
      or ring, including its binomial coefficients.
    Text
      For $d>0$ the homogeneous degree is $d$ times that of $f$.
      The first power returns $f$, and the zeroth power returns the
      identity of the structure sheaf. If $f$ is represented on a
      proper truncation, its inclusion identifies the power of that
      truncation with the power of $F$ after sheafification.
    Example
      R=QQ[x,y]; X=Proj R; f=sheaf(X,matrix{{1_R,1},{0,1}});
      matrix symmetricPower(2,f)
      matrix exteriorPower(2,f)

Node
  Key
    (symbol ++, SheafMap, SheafMap)
  Headline
    takes the direct sum of two sheaf maps
  Usage
    f ++ g
  Inputs
    f:SheafMap
      a sheaf map
    g:SheafMap
      another sheaf map
  Outputs
    :SheafMap
      the direct sum of sheaf maps f and g
  Description 
    Text
        This will create a sheaf map h which is the direct sum of f and g.
    Example
      R = QQ[x,y,z]
///

///
Node
  Key
  Headline
  Usage
  Inputs
  Outputs
  Description
    Text
    Example
  SeeAlso
///
