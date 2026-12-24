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
    (source, SheafMap)
    (matrix, SheafMap)
    (lift, SheafMap)
    (symbol SPACE, SheafMap, ZZ)
    (cover, SheafMap)
    (symbol |, SheafMap, SheafMap)
    (isIsomorphic, SheafMap, SheafMap)
    "Recognizing a sheaf map"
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
    Text
      The inclusion $(x,y,z)^2\hookrightarrow S$ becomes an equality on
      each standard affine chart of $\mathbb P^2$. The two products show
      that $g$ gives the inverse on both presentations of the structure sheaf.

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
      on a standard graded projective scheme precisely when a power of the
      irrelevant ideal kills its image. Over a field this is equivalent to
      the image having finite length. Comparison with a nonzero integer uses
      the corresponding multiple of the identity. Comparison with zero applies
      to arbitrary endpoints.
      Parallel maps of different homogeneous degrees compare equal precisely
      when both vanish as sheaf maps.
    Example
      S = QQ[x,y]; X = Proj S;
      f = sheaf(X,map(S^1,S^1,{{x}},Degree=>{1}),3);
      g = sheaf(X,map(S^1,S^1,{{y}},Degree=>{1}),1);
      h = sheaf(X,map(S^1,S^1,{{x*y}},Degree=>{2}));
      ((f*g).degree, degree(f*g), f*g == h)
    Text
      A source element of degree 2 is carried by $g$ to degree 3, where $f$
      is already defined. Their composite therefore starts in degree 2.
      It raises degree by two and agrees with multiplication by $xy$ on the
      whole projective line.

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
    Example
      S = QQ[x,y]; X = Proj S; O = OO_X^1;
      f = sheaf(X,map(S^1,S^{-1},{{x}}));
      h = inducedMap(O,sheaf(X,truncate(2,S^1)));
      (isInjective f, isSurjective f, isIsomorphism h)
    Text
      Multiplication by $x$ embeds $\mathcal O(-1)$ into $\mathcal O$.
      Its cokernel has length one at $[0:1]$, so surjectivity fails there.
      For $h$ the module cokernel is $S/(x,y)^2$, which vanishes on both
      standard charts. Thus $h$ is an isomorphism everywhere.
    Example
      S = ZZ[x,y]; X = Proj S; O = OO_X^1;
      i = sheaf(X,inducedMap(S^1,module ideal(x,y)));
      (isIsomorphism i, isInjective(2*id_O), isSurjective(2*id_O))
    Text
      The ideal $(x,y)$ still gives the structure sheaf on the projective
      line over $\mathbb Z$. Multiplication by two is injective there.
      Its cokernel is the structure sheaf of the fiber over $(2)$, so
      surjectivity fails along that entire fiber.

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
      For a nonzero integer $n$, @TT "map(F,F,n)"@ is $n$ times the
      identity and requires the same sheaf object in both positions. In
      the integer forms a module in either position is first sheafified on
      the variety of the other argument.
    Text
      The matrix must be homogeneous and descend through its source relations.
      In the standard graded case, @TT "map(G,F,phi,d)"@ and
      @TT "map(G,F,phi,Degree=>d)"@ use the same source cutoff. A matrix on
      the full module is restricted when necessary. A matrix supplied on
      another presentation must agree with the prescribed source truncation
      through the canonical identification in the common ambient module.
      The image must descend to the declared target. With no cutoff, the
      least generator degree of the matrix source is used. A cutoff of
      @TT "infinity"@ is allowed for a zero source sheaf with a representative
      that also has zero source after sheafification.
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
    Example
      h = map(O,module O,2); z = map(module O,J,0);
      (h == 2*id_O, source z === J, target z === O, z == 0)
    Text
      The first map doubles every local section of the structure sheaf.
      The second sends every local section of the ideal sheaf to zero.

Node
  Key
    (sheaf, Matrix)
    (sheaf, Matrix, ZZ)
    (sheaf, Variety, Matrix)
    (sheaf, Variety, Matrix, ZZ)
    (sheaf, SheafMap)
    (symbol ^~, Matrix)
  Headline
    sheafify a homogeneous matrix
  Description
    Text
      @TT "sheaf(X,phi)"@ uses X for both endpoints. @TT "sheaf(X,phi,d)"@
      restricts the matrix source at d and keeps the declared target module.
      These forms explicitly choose the variety when a coordinate ring has
      been used for both Spec and Proj. With no X, @TT "sheaf phi"@ uses the
      variety associated to the ring of the matrix, as does @TT "phi^~"@.
      The construction requires a projective variety. Applying @TO sheaf@
      to an existing sheaf map returns that map.
    Example
      S = QQ[x,y]; X = Proj S; a = map(S^1,S^{-1},{{x}});
      f = a^~; g = sheaf(X,a,3);
      (f == g, sheaf f === f, rank HH^0 cokernel g)
    Text
      Both presentations multiply by $x$ from $\mathcal O(-1)$ to
      $\mathcal O$. Their common cokernel is the structure sheaf of the
      rational point $[0:1]$, with a one-dimensional space of sections.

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
      The sample uses the full source module. Some sheaf maps can only be
      represented after truncating this module.
    Example
      S = QQ[x,y]; X = Proj S; O = OO_X^1;
      J = sheaf(X,module ideal(x,y));
      (random(J,O) == 0, rank Hom(O,J))
    Text
      A degree-zero module map from $S$ to $(x,y)$ must send $1$ to zero.
      On the projective line $(x,y)$ generates the unit ideal locally, so
      $J$ is isomorphic to $\mathcal O$ and the global Hom space has dimension
      one. The identity on the tail $(x,y)=S_{\ge1}$ represents a generator.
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
      The quotient map restricts a function to $[0:1]$. Every section
      of the ideal sheaf $I$ vanishes at this point, so its restriction is zero.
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
      A section $xs$ of $I$ maps to $x^2s$ in $J$. The two composites
      give the same section of $\mathcal O$. The original source cutoff 2
      suffices, so @TT "h.degree"@ is 2.
      The homogeneous matrix degree @TT "degree h"@ is @TT "{1}"@.
      The @TT "Degree"@ option to @TO inducedMap@ specifies this homogeneous degree.
    Text
      Either form can use a higher source cutoff when containment or descent
      holds only after sheafification. For example, the inclusion of the
      square of the irrelevant ideal into the polynomial ring becomes an
      isomorphism on projective space. A containment or relation that still
      fails on the projective variety raises an error, including with
      @TT "Verify=>false"@.
    Example
      T = sheaf(X,truncate(2,S^1)); inclusion = inducedMap(O,T);
      back = inducedMap(T,O);
      (back.degree, inclusion*back == id_O, back*inclusion == id_T)
    Text
      Starting in degree 2, every homogeneous polynomial lies in $(x,y)^2$,
      so the ambient identity gives a map back into the ideal. The two
      composites verify that this is the inverse after sheafification.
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
    (source, SheafMap)
    (target, SheafMap)
    (degree, SheafMap)
  Headline
    read the source, target and homogeneous degree of a sheaf map
  Usage
    source f
    target f
    degree f
  Description
    Text
      If $f$ is represented by $a:M_{\ge d}\to N$, its source and target
      are the named sheaves associated to $M$ and $N$. The list @TT "degree f"@
      records the homogeneous degree of $a$. The source cutoff $d$ is stored
      separately as @TT "f.degree"@.
    Example
      S = QQ[x,y]; X = Proj S; O = OO_X^1;
      f = sheaf(X,map(S^1,S^1,{{x}},Degree=>{1}),2);
      (source f === O, target f === O, degree f, f.degree)
    Text
      Both named sheaves are $\mathcal O$. On the module representative,
      multiplication by $x$ starts in degree 2 and sends a form of degree
      $j$ to one of degree $j+1$. In degree-zero notation this is the
      morphism $\mathcal O\to\mathcal O(1)$ given by the section $x$.
  SeeAlso
    (matrix, SheafMap)
    (symbol SPACE, SheafMap, ZZ)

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
  Description
    Text
      The columns give the images of the generators of the stored source
      module. For a map constructed at cutoff $d$ these can be generators of
      $M_{\ge d}$ even when the named source sheaf is presented by $M$.
    Example
      S = QQ[x,y]; X = Proj S;
      a = map(S^1,S^{-1},{{x}}); f = sheaf(X,a,3);
      (source matrix f == truncate(3,S^{-1}), target matrix f === module target f)
      degrees prune source matrix f
    Text
      The source sheaf is $\mathcal O(-1)$. Its original generator has
      degree 1. At cutoff 3 the three quadratic multiples of that generator
      generate the stored source minimally, all in degree 3. The target
      module is still $S$, and the map still multiplies by $x$.
  SeeAlso
    (source, SheafMap)
    (symbol |, SheafMap, SheafMap)
    (truncate, List, Module)
    (truncate, Nothing, List, Matrix)

Node
  Key
    (symbol SPACE, SheafMap, ZZ)
  Headline
    twist both endpoints of a sheaf map
  Usage
    f(t)
  Description
    Text
      For $f:F\to G$, the twist $f(t):F(t)\to G(t)$ is obtained by
      tensoring with the identity of $\mathcal O(t)$. The homogeneous degree
      of the map stays the same. A generator formerly in degree $j$ is in
      degree $j-t$ after twisting, so the source cutoff also decreases by $t$.
    Example
      S = QQ[x,y]; X = Proj S; O = OO_X^1;
      f = sheaf(X,map(S^1,S^{-1},{{x}}),3); g = f(1);
      (source g == O, target g == O(1), degree g, g.degree)
      (rank HH^0(source g), rank HH^0(target g), rank HH^0 g)
    Text
      The twist gives multiplication by $x$ from $\mathcal O$ to
      $\mathcal O(1)$, now represented from degree 2. On global sections
      it sends $1$ to $x$, spanning a line in the two-dimensional space
      of linear forms.
  SeeAlso
    (degree, SheafMap)
    (cohomology, ZZ, ProjectiveVariety, SheafMap)

Node
  Key
    (lift, SheafMap)
    (isLiftable, SheafMap, ZZ)
    (lift', SheafMap, ZZ)
  Headline
    extend a sheaf map to the earliest possible source truncation
  Usage
    lift f
  Description
    Text
      If the stored map extends to all of $M$, @TT "lift f"@ returns that
      extension at the least generator degree of $M$. Otherwise it finds
      the earliest proper truncation to which the map extends.
      The source and target sheaves keep their original
      presentations. To see why the least cutoff can be positive, consider
      the doubled point $x^2=0$ on the projective line. Multiplication by
      $x/y$ sends $x$ to zero and $y$ to $x$ on the degree-one truncation.
    Example
      S = QQ[x,y]; X = Proj S; M = S^1/ideal(x^2); F = sheaf(X,M);
      D = image map(M,S^{-1,-1},{{x,y}});
      u = map(F,F,map(M,D,{{0,x}}),1);
      f = u * sheaf(X,id_M,4); h = lift f;
      (f.degree, h.degree, h == u, source h === F, target h === F)
    Text
      The composite represents the same endomorphism starting in degree 4.
      Lifting recovers cutoff 1. An extension to all of $M$ would be a
      degree-zero endomorphism of a cyclic module, hence multiplication by
      a scalar. No scalar sends $y$ to $x$ in $S/(x^2)$.
    Text
      Two private methods inspect a specified cutoff. They are accessible
      after @TT "debug Varieties"@. The predicate @TT "isLiftable(f,d)"@ tests
      whether the stored representative extends to $d$. The command
      @TT "lift'(f,d)"@ returns a representative at the requested cutoff
      and raises an error if the extension fails.
    Example
      debug Varieties
      (isLiftable(f,0), isLiftable(f,1), (lift'(f,2)).degree)
    Text
      Cutoff 0 fails for the scalar reason above. Cutoffs 1 and 2 both
      work, and asking for 2 keeps that cutoff even though 1 is possible.
  SeeAlso
    (prune, SheafMap)
    (coimage, SheafMap)

Node
  Key
    (cover, SheafMap)
    (super, SheafMap)
    (ambient, SheafMap)
  Headline
    view a sheaf map on free covers or in an ambient module
  Usage
    cover f
    super f
    ambient f
  Description
    Text
      These operations act on the stored matrix and sheafify the result.
      @TT "cover f"@ uses the same generator coordinates between the free
      covers. For a target presented as a submodule of a quotient,
      @TT "super f"@ composes with the inclusion into that quotient.
      @TT "ambient f"@ instead reads the matrix in the ambient free modules.
      This last operation requires a matrix source with no explicit submodule
      generators, a condition that can fail on a proper truncation.
    Example
      S = QQ[x,y]; X = Proj S; M = S^1/ideal(x^2);
      J = image map(M,S^{-1},{{x}});
      f = sheaf(X,map(J,S^{-1},{{1}}));
      (matrix cover f, matrix super f, matrix ambient f)
      (isIsomorphism cover f, isInjective super f, isInjective ambient f)
    Text
      The target generator represents $x$ in $S/(x^2)$. On the free
      covers its coefficient is 1, giving the identity of $\mathcal O(-1)$.
      The next two matrices both read $x$. In the doubled point $x^2=0$,
      so multiplication by $x$ has a kernel. In the ambient polynomial
      ring it embeds $\mathcal O(-1)$ into $\mathcal O$.
  SeeAlso
    (matrix, SheafMap)

Node
  Key
    (isIsomorphic, SheafMap, SheafMap)
  Headline
    test whether two sheaf maps have isomorphic cokernels
  Usage
    isIsomorphic(f,g)
  Description
    Text
      This method asks whether the maps present isomorphic quotient sheaves.
      Their domains can even have different ranks.
    Example
      S = QQ[x,y]; X = Proj S; O = OO_X^1;
      f = id_O; g = sheaf(X,matrix {{1_S,0}});
      (isIsomorphic(f,g), isIsomorphism f, isIsomorphism g)
    Text
      The identity and the projection $\mathcal O^2\to\mathcal O$ both
      have zero cokernel, so the first test returns true. The projection
      has a copy of $\mathcal O$ as its kernel, explaining the last answer.
  SeeAlso
    (isIsomorphism, SheafMap)
    (isIsomorphic, CoherentSheaf, CoherentSheaf)

Node
  Key
    (promote, SheafMap, Nothing)
    (promote, SheafMap, RingElement)
  Headline
    recognize a sheaf map over its original base
  Usage
    promote(f,OO_X)
    promote(f,S)
  Description
    Text
      For $X=\operatorname{Proj} S$, the two supported bases are the
      structure sheaf of $X$ and its coordinate ring $S$. Each gives back
      the original map. A request for a different base raises an error.
    Example
      S = QQ[x,y]; X = Proj S;
      f = sheaf(X,map(S^1,S^{-1},{{x}}),3);
      (promote(f,OO_X) === f, promote(f,S) === f)
    Text
      Both calls keep multiplication by $x$ on $X$, including its
      degree-three representative.
  SeeAlso
    (ring, SheafMap)

Node
  Key
    (expression, SheafMap)
    (net, SheafMap)
    (texMath, SheafMap)
    (toString, SheafMap)
    (toExternalString, SheafMap)
  Headline
    display a morphism of coherent sheaves
  Usage
    expression f
    net f
    texMath f
    toString f
    toExternalString f
  Description
    Text
      A nonzero stored matrix is displayed with its target on the left
      and its source on the right. @TT "expression"@ builds this display,
      @TT "net"@ typesets it for the terminal, and @TT "texMath"@ gives
      the corresponding TeX. @TT "toString"@ returns the expression in
      linear form. @TT "toExternalString"@ uses the description of the map.
    Example
      S = QQ[x,y]; X = Proj S; f = sheaf(X,map(S^1,S^{-1},{{x}}));
      net f
      toString f
      (class texMath f, class toExternalString f, toString expression(0*f))
    Text
      Reading the arrow from right to left, a section of $\mathcal O(-1)$
      is multiplied by $x$ to give a section of $\mathcal O$. The two
      conversions produce strings. Multiplying by zero gives the expression
      $0$, so its display alone no longer specifies either endpoint.

Node
  Key
    "Recognizing a sheaf map"
    (isMorphism, SheafMap)
  Headline
    recognize a sheaf map as a morphism
  Description
    Text
      Internally, Macaulay2 uses @TT "isMorphism"@ to distinguish arrows
      from objects when assembling a complex. This predicate recognizes
      the type. Use @TO (isWellDefined, SheafMap)@ to check the actual
      representative and its endpoints.
    Example
      S = QQ[x,y]; X = Proj S; O = OO_X^1;
      isArrow = value Core#"private dictionary"#"isMorphism";
      (isArrow O, isArrow id_O, isWellDefined id_O)
    Text
      The structure sheaf is an object. Its identity is an arrow, and its
      matrix respects the relations of the source.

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
    Text
      The matrix represents the inclusion $(x,y)^3\hookrightarrow S$ at
      the indicated cutoff. On each standard affine chart the ideal is
      the unit ideal, so this inclusion acts as the identity on local sections.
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
    Text
      The first equality places the image of $s$ in the kernel. The induced
      map to $K$ is an isomorphism, so $s$ parametrizes every local relation.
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
    Text
      The inclusion induced by $(x,y,z)(x,y)\subseteq(x,y)$ is an isomorphism
      on every stalk, including the stalk at $p$.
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
    Text
      The coimage has the global section $1$, while the image has no
      nonzero global sections in degree zero. The comparison sends $1$ to
      the degree-one generator $x$ of $(x)$, accounting for the twist.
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
      The pullback consists of pairs of local sections $(a,b)$ satisfying
      $2a=3b$, so it is the copy of $\mathcal O$ generated by $(3,2)$ in
      $\mathcal O^2$. The pushout is the quotient of $\mathcal O^2$ by the
      copy generated by $(2,-3)$. Thus the class of $(2,0)$ equals that
      of $(0,3)$, as the second equality verifies.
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
    Text
      The kernel of $(x,y)$ is generated by the degree-two syzygy
      $(-y,x)$. The incoming map hits $z$ times this syzygy. The quotient
      of the full graded modules is $(S/(z))(-2)$, so the homology sheaf is
      $\mathcal O_L(-2)$ on the line $L=\{z=0\}$ in $\mathbb P^2$.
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
    Example
      S = QQ[x,y]; X = Proj S;
      i = sheaf(X,map(S^1,S^{-1},{{x}}),2);
      j = sheaf(X,map(S^{-1},S^{-2},{{y}}));
      f = i*j; h = f // i; k = quotient'(f,j);
      (i*h == f, h == j, k*j == f, k == i)
    Text
      The composite multiplies by $xy$ from $\mathcal O(-2)$ to
      $\mathcal O$. Factoring through multiplication by $x$ on the
      target side recovers $y$. Factoring through multiplication by $y$
      on the source side recovers $x$.
  SeeAlso
    (pullback, SheafMap, SheafMap)

Node
  Key
    (symbol ^, SheafMap, ZZ)
  Headline
    take a composition power of a sheaf map
  Usage
    f ^ n
  Inputs
    f:SheafMap
    n:ZZ
  Outputs
    :SheafMap
  Description
    Text
      For an endomorphism $f$ of $F$, a positive power is repeated
      composition, and the zeroth power is the identity of $F$. If $f$
      is invertible, negative powers are computed using its inverse.
      In particular, @TT "f^-1"@ also gives the inverse of an
      isomorphism between two different sheaves.
    Example
      S = QQ[x,y]; X = Proj S;
      N = map(S^2,S^2,{{0,1},{0,0}}); u = sheaf(X,N);
      f = sheaf(X,id_(S^2)+N,2); e = id_(source f);
      (u^2 == 0, f^3 == e+3*u, f^0 == e, f^-1 == e-u)
    Text
      On a local section $(a,b)$, the map $u$ sends $(a,b)$ to $(b,0)$,
      so $u^2=0$. Thus $(1+u)^3=1+3u$ and $(1+u)^{-1}=1-u$.
      These identities still hold when $1+u$ is represented only from
      degree two onward.
  SeeAlso
    (inverse, SheafMap)
    (symbol ^**, SheafMap, ZZ)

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
    Text
      Here $P$ is the structure sheaf of the point $[0:1]$. Multiplication
      identifies $P\otimes P$ with $P$, and $f\otimes f$ fixes its sections
      since each factor acts as the identity at the point. The zeroth tensor
      power acts instead on the tensor unit $\mathcal O_{\mathbb P^1}$.

Node
  Key
    (dual, SheafMap)
    [(dual, SheafMap), DegreeLimit]
    [(dual, SheafMap), MinimalGenerators]
    [(dual, SheafMap), Strategy]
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
    Text
      A local functional on the target is a scalar $\lambda$. Its pullback
      is the column $(x\lambda,y\lambda)$, which explains the transpose
      in the output. With @TT "DegreeLimit"@ the computed functionals must
      suffice to recover the dual of the named sheaf. If they do not,
      increase the bound. The options @TT "Strategy"@ and
      @TT "MinimalGenerators"@ are passed to the sheaf Hom computation.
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
      A negative power gives the identity of the zero sheaf. For exterior
      powers of order greater than one, @TT "Strategy"@ selects the
      algorithm for computing the minors of the matrix.
    Example
      R=QQ[x,y]; X=Proj R; f=sheaf(X,matrix{{1_R,1},{0,1}});
      matrix symmetricPower(2,f)
      matrix exteriorPower(2,f)
    Text
      The matrix fixes the first basis vector and sends the second to
      the sum of both. Its symmetric square therefore sends $e_2^2$ to
      $e_1^2+2e_1e_2+e_2^2$. Its exterior square fixes
      $e_1\wedge e_2$ since the original matrix has determinant one.

Node
  Key
    (symbol +, SheafMap, SheafMap)
    (symbol -, SheafMap, SheafMap)
    (symbol -, SheafMap)
  Headline
    add, subtract or negate maps between two sheaves
  Usage
    f + g
    f - g
    -f
  Description
    Text
      For maps $f,g:F\to G$, the sum sends a local section $s$ to
      $f(s)+g(s)$. The maps must have the same homogeneous degree unless
      one of them is zero on the projective scheme. Equal sheaves given by
      different presentations are identified, and the two matrices are
      added on a common source truncation.
    Example
      S = QQ[x,y]; X = Proj S;
      a = map(S^1,S^{-1},{{x}}); b = map(S^1,S^{-1},{{y}});
      f = sheaf(X,a,2); g = sheaf(X,b,3); h = f+g;
      (h.degree, h == sheaf(X,a+b), h-f == g, f+(-f) == 0)
    Text
      The two maps $\mathcal O(-1)\to\mathcal O$ are multiplication by
      $x$ and $y$. Their sum is represented from degree three onward and
      acts by $x+y$. Subtracting $f$ recovers multiplication by $y$.
  SeeAlso
    (symbol *, SheafMap, SheafMap)

Node
  Key
    (symbol *, RingElement, SheafMap)
    (symbol *, SheafMap, RingElement)
    (symbol *, ZZ, SheafMap)
    (symbol *, SheafMap, ZZ)
  Headline
    multiply a sheaf map by a scalar
  Usage
    r*f
    f*r
  Description
    Text
      An integer or a homogeneous element $r$ of the coordinate ring
      multiplies the representative matrix of $f$ on its given truncation.
      For a nonzero product the homogeneous degree increases by $\deg r$.
      A scalar can annihilate a map when it vanishes on the image.
    Example
      S = QQ[x,y]; X = Proj S; P = sheaf(X,S^1/ideal x); f = id_P;
      (x*f == 0, y*f != 0, degree(y*f), f*y == y*f)
      (2*f == f+f, f*2 == 2*f)
    Text
      Here $P$ is the structure sheaf of the point $[0:1]$. Multiplication
      by $x$ kills $P$, while $y$ gives a nonzero degree-one map, or
      equivalently a map $P\to P(1)$ of degree zero. Multiplication by
      the integer two sends each local section to its double.

Node
  Key
    (symbol |, SheafMap, SheafMap)
    (symbol ||, SheafMap, SheafMap)
    "block matrices of sheaf maps"
  Headline
    assemble a sheaf map from a row, column or table of maps
  Usage
    f | g
    f || g
    matrix {{a,b},{c,d}}
  Description
    Text
      A rectangular table of maps $F_j\to G_i$ defines a map from
      $\bigoplus_j F_j$ to $\bigoplus_i G_i$. Entries in a row share
      a target, entries in a column share a source, and all nonzero
      blocks must have the same homogeneous degree. A matrix supported
      at the irrelevant ideal gives a zero block on the scheme and can
      be used in any degree. The table must
      have at least one row and one column. The matrices are placed on
      a common truncation before assembly.
    Example
      S = QQ[x,y]; X = Proj S;
      a = sheaf(X,map(S^1,S^{-1},{{x}})); b = sheaf(X,map(S^1,S^{-1},{{y}}));
      q = a | b; s = (-b(-1)) || a(-1);
      B = matrix {{a,b},{0*a,a}};
      (q*s == 0, det matrix B == x^2)
    Text
      The row $q=(x,y)$ maps $\mathcal O(-1)^2$ to $\mathcal O$.
      The column $s$ sends a section $t$ of $\mathcal O(-2)$ to
      $(-yt,xt)$, which explains why the composite vanishes.
      The two-by-two matrix $B$ has determinant $x^2$, so it is an
      isomorphism on the chart $x\ne0$ and drops rank at $[0:1]$.
  SeeAlso
    (matrix, SheafMap)
    (symbol ++, SheafMap, SheafMap)

Node
  Key
    (symbol ++, SheafMap, SheafMap)
    (directSum, SheafMap)
    (components, SheafMap)
  Headline
    form a direct sum of sheaf maps and recover its components
  Usage
    f ++ g
    directSum f
    directSum(f,g,h)
    directSum {f,g,h}
    components h
  Description
    Text
      For maps $f_i:F_i\to G_i$, the direct sum sends $(s_i)_i$ to
      $(f_i(s_i))_i$. Its matrix is block diagonal. A nonempty list or
      sequence of maps is allowed, including a single map. The nonzero
      blocks must have the same homogeneous degree, and representatives
      defined on different source truncations are restricted to a common one.
    Example
      S = QQ[x,y]; X = Proj S;
      f = sheaf(X,map(S^1,S^{-1},{{x}}),2); g = sheaf(X,map(S^1,S^{-1},{{y}}),3);
      h = directSum("x" => f,"y" => g);
      (h.degree, h == f ++ g, components h == {f,g}, components f == {f})
      i = (source h)_["y"]; p = (target h)^["y"];
      p*h*i == g
    Text
      The sum acts by $(s,t)\mapsto(xs,yt)$ from degree three onward.
      The labels name the corresponding summands in both endpoints.
      Including the second source summand and projecting onto the second
      target summand recovers multiplication by $y$. The components are
      returned in input order. For a map constructed without a direct
      sum, @TT "components"@ returns the list containing the map itself.
  SeeAlso
    (symbol |, SheafMap, SheafMap)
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
