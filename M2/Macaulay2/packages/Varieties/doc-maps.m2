undocumented {
    -- TODO: document some of these
    (symbol SPACE, SheafMap, ZZ),
    (symbol +,   SheafMap, SheafMap),
    (symbol *,   RingElement, SheafMap), (symbol *, ZZ, SheafMap),
    (symbol -,   SheafMap, SheafMap), (symbol -, SheafMap),
    (symbol **,  SheafMap, SheafMap),
    (symbol **,  SheafMap, SheafOfRings),  (symbol **, SheafOfRings, SheafMap),
    (symbol **,  SheafMap, CoherentSheaf), (symbol **, CoherentSheaf, SheafMap),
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
    (pullback, SheafMap, SheafMap)
    (quotient, SheafMap, SheafMap)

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
    induced maps on coherent sheaves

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
    the morphism of modules representing a morphisms of coherent sheaves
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
--  Description
--    Text
--    Example
  SeeAlso
    (isWellDefined, CoherentSheaf)
    (isWellDefined, Variety)
    (isWellDefined, Matrix)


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
    (symbol ^**, SheafMap, ZZ)
  Headline
    repeatedly tensors a map
  Usage
    f ^** n
  Inputs
    f:SheafMap
      a sheaf map
    n:ZZ
      a non-negative integer
  Outputs
    :SheafMap
      the sheaf map f tensor n times
  Description
    Text
      This will create a sheaf map g which is the tensor of f with itself.
    Example
      R = QQ[x,y,z]
      X = variety R
      f = sheafHom(OO_X, OO_X)
      g = f ^** 2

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
