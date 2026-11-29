doc ///
Key
 (sAInfAlg,HashTable)
Headline
 convert an algebra operation table to a shifted A-infinity algebra
Usage
 B = sAInfAlg p
Inputs
 p:HashTable
  a complete algebra table returned by @TO aInfinity@
Outputs
 B:SAInfAlg
  the same higher products on the shifted ambient resolution
Description
 Text
  A single matrix of the shifted algebra consists of products whose
  inputs have fixed degrees. This constructor takes all the matrices
  computed by @TO aInfinity@ and makes them the operations of a shifted
  $A_\infty$-algebra $B$ on the same resolution. For instance, the entry
  at @TT "{2,2}"@ is the map $B_2\otimes_S B_2\to B_3$.
 Example
  S = QQ[x,y];
  R = S/ideal(x^2,x*y);
  p = aInfinity R;
  B = sAInfAlg p;
  E = (p#"resolution")_2;
  B#"mm"#{2,2} * (E_0 ** E_1)
  B#"mm"#{2,2} == p#{2,2}
 Text
  Write $e_0,e_1$ for the degree-two generators corresponding to
  $x^2,xy$. The single coordinate $-x$ means $m_2(e_0,e_1)=-xf$,
  where $f$ generates $B_3$. Its shifted differential is $d_B(f)=y e_0-x e_1$,
  the syzygy $y(x^2)-x(xy)=0$. The equality compares all four ordered products
  before and after conversion.
 Text
  The first differential of the original resolution supplies the map
  $B_2\to S$. Each operation with nonzero source and target must appear
  in the input table, including an explicit zero matrix when its value
  vanishes. An entry omitted by truncation has unknown value.
SeeAlso
 (sAInfMod,HashTable,HashTable)
 aInfinity
 checkStasheff
///

doc ///
Key
 (sAInfMod,HashTable,HashTable)
Headline
 convert a module operation table to a shifted A-infinity module
Usage
 G = sAInfMod(p,h)
Inputs
 p:HashTable
  a complete algebra table returned by @TO aInfinity@
 h:HashTable
  a complete module operation table over the algebra described by @TT "p"@
Outputs
 G:SAInfMod
  the shifted module with the given operations
Description
 Text
  In a shifted module, the generator of the algebra corresponding to an
  equation $f$ acts by a homotopy for multiplication by $f$ on the
  ambient module resolution. This constructor recovers the module actions
  from their table and the algebra over which they satisfy the module
  identities. For the residue field of $S/(x^2,xy)$, the first two
  homotopies are visible on the generator in degree zero.
 Example
  S = QQ[x,y];
  R = S/ideal(x^2,x*y);
  p = aInfinity R;
  h = aInfinity(p,coker vars R);
  B = sAInfAlg p;
  G = sAInfMod(p,h);
  action = G#"mm"#{2,0}
  (complex G).dd_1 * action
 Text
  The columns $(x,0)^{\mathsf T}$ and $(y,0)^{\mathsf T}$ give the
  actions of the two algebra generators on $G_0$. Applying the
  differential $(x,y)$ gives $(x^2,xy)$ in $S$. After passing to $R$,
  these columns become two relations on the generators of the maximal ideal.
 Example
  d3 = burkeDifferential(S,B,G,3);
  d3_{0}
  burkeDifferential(p,h,3) == d3
 Text
  The column $(0,y,-x)^{\mathsf T}$ of the third differential records
  the relation between the two columns of the action just displayed.
  Indeed $y(x,0)^{\mathsf T}-x(y,0)^{\mathsf T}=0$. The initial zero
  is the coordinate in the Koszul summand $G_2$. The equality checks
  that the two constructions agree on the whole differential.
 Text
  A dual module carries a left action of the opposite algebra. For its
  conversion, supply the algebra stored with the dual operations.
 Example
  hDual = dualAInfinityStructure(p,h);
  Gdual = sAInfMod(hDual#"algebra",hDual);
  h#{2,1}
  Gdual#"mm"#{2,0}
  isWellDefined Gdual
 Text
  The row $(0,x,0,y)$ records two maps from $G_1$ to $G_2$, one for
  each equation. The first sends the two Koszul generators to $0$ and
  $x$ times the generator of $G_2$. On the dual, precomposition therefore
  sends the generator of $G_2^\vee$ to $(0,x)^{\mathsf T}$ in
  $G_1^\vee$. This is the first column of the displayed matrix. The second
  equation gives $(0,y)^{\mathsf T}$ in the same way. The final check
  verifies the opposite algebra and its action on this dual complex.
 Text
  To minimize this dual, apply @TO minimizingEquivalence@ to the typed
  module and @TO homotopyTransfer@ to the resulting equivalence.
  To work through module degree $N$, pass @TT "LengthLimit => N"@ to
  this constructor with complete input tables. Conversion checks the
  full tables first. The typed module then retains the terms through
  $N$ and records the cutoff for subsequent minimization and transfer.
SeeAlso
 (sAInfAlg,HashTable)
 burkeDifferential
 dualAInfinityStructure
///

doc ///
Key
 (burkeResolution,Module,ZZ,Ideal)
Headline
 resolve the stalk of a module at a rational point
Usage
 F = burkeResolution(M,n,p)
Inputs
 M:Module
  a module over $R$, a polynomial ring over a field or a quotient of one
 n:ZZ
  the last homological degree to compute, with $n\ge 0$
 p:Ideal
  the ideal of a rational closed point of $\operatorname{Spec} R$, given in $R$ or its ambient polynomial ring
Outputs
 F:Complex
  a complex of free $R$-modules whose localization at $\mathfrak p$ is a free resolution of $M_{\mathfrak p}$ through degree $n$
Description
 Text
  Localizing at a point $\mathfrak p$ makes every element outside
  $\mathfrak p$ invertible. A module can therefore have relations,
  generators, or even its entire support disappear there. This form of
  @TO burkeResolution@ builds a free complex over $R$ whose localization
  resolves $M_{\mathfrak p}=R_{\mathfrak p}\otimes_R M$. It uses the
  relative bar construction with ambient models chosen at $\mathfrak p$.
 Text
  Take the residue field $M=R/(a,b,c)$ in the Golod example from the
  overview. Compare its relations at the origin and at $(0,1,0)$.
 Example
  S = ZZ/101[a,b,c];
  R = S/(ideal(a)*ideal(a,b,c));
  M = coker vars R;
  F = burkeResolution(M,2,ideal vars S,Check=>true)
  F.dd_2
 Text
  At the origin the displayed free modules have ranks $1,3,6$. The differential
  $d_1=(a,b,c)$ presents the residue field. The first three columns of
  $d_2$ are the Koszul relations among $a,b,c$. Multiplying $d_1$ by
  the last three columns gives $a^2,ab,ac$ in the polynomial ring, so
  they are relations over $R$ because these are its defining equations.
 Example
  G = burkeResolution(M,2,ideal(a,b-1,c),Check=>true)
 Text
  At $(0,1,0)$ the element $b$ acts on $M$ as zero and becomes a unit.
  Thus $M_{\mathfrak p}=0$, which accounts for the zero complex.
 Example
  H = burkeResolution(M,0,ideal vars S)
  indices H_0
 Text
  At the origin the cutoff zero leaves a single copy of $R$ in degree
  zero, surjecting onto the residue field. Its only label, @TT "{0}"@,
  selects the summand from the degree-zero module generator with no
  algebra factors.
 Text
  The two-argument form computes the global resolution. With a specified
  point, @TT "Check => true"@ tests $d_i d_{i+1}=0$ over $R$ and
  $H_i(F)_{\mathfrak p}=0$ for $0<i<n$. Homology away from the point
  and contractible summands in the model are possible. The explicit
  point preserves the setting made with @TT "setMaxIdeal"@.
SeeAlso
 burkeResolution
 burkeDifferential
///

doc ///
Key
 Bounded
Headline
 choose a bounded dualizing complex or a prefix of its free model
Description
 Text
  Truncating a complex can create homology. If a complex ends at
  $F_n$, its last homology is $\ker d_n$. The full complex also divides
  out $\operatorname{im}d_{n+1}$. The @TT "Bounded"@ option determines
  how @TO dualizingComplexViaAInfinity@ treats this incoming map.
 Text
  Over the hypersurface $R=S/(x^2)$, compare the bounded dualizing
  complex with the free model stopped in degree three. The normalized
  dualizing complex has homology only in degree two, the dimension of $R$.
 Example
  S = QQ[x,y,z];
  R = S/ideal(x^2);
  D = dualizingComplexViaAInfinity R
  F = dualizingComplexViaAInfinity(R,Bounded=>false,LengthLimit=>3)
  (prune HH_2 D, prune HH_3 D, prune HH_3 F)
  longer = dualizingComplexViaAInfinity(R,Bounded=>false,LengthLimit=>4);
  longer.dd_4
 Text
  The bounded complex ends with the cokernel of the identity in degree
  three, while the free prefix has a copy of $R$ there. Up to internal
  shifts, the three homology modules are $(R,0,R)$. In degree two the
  copy of $R$ is the canonical module. The free prefix also has
  homology $R$ in degree three. The displayed
  matrix $(1)$ explains why it disappears when degree four is included.
  The incoming differential maps onto all of $F_3$.
 Text
  The default @TT "Bounded => true"@ replaces the tail by a cokernel to
  give a bounded representative, whose terminal module can be nonfree.
  Use @TT "Bounded => false"@ with @TT "LengthLimit => n"@ to retain
  the free terms through normalized homological degree $n$.
SeeAlso
 dualizingComplexViaAInfinity
 VerifyComplex
///

doc ///
Key
 VerifyComplex
Headline
 check adjacent Burke differentials in the dualizing construction
Description
 Text
  Consecutive differentials make a complex when every column of
  $d_{i+1}$ is a relation on the columns of $d_i$, that is,
  $d_i d_{i+1}=0$. In the dualizing construction the maps are assembled
  from polynomial lifts. The composite must vanish over the quotient
  $R=S/I$ and can have nonzero entries in $I$ before reduction.
 Example
  S = QQ[x,y];
  R = S/ideal(x^2,x*y);
  F = dualizingComplexViaAInfinity(R,Bounded=>false,LengthLimit=>2,VerifyComplex=>false);
  F.dd_1
  F.dd_2
  lift(F.dd_1,S) * lift(F.dd_2,S)
  F.dd_1 * F.dd_2 == 0
 Text
  Here $d_1=(-y,x)$. Two columns of $d_2$ are $(0,x)^{\mathsf T}$ and
  $(-x,0)^{\mathsf T}$. Pairing with $d_1$ gives $x^2$ and $xy$,
  respectively. Both quadrics define $R$, so the row $(0,x^2,xy)$
  becomes the zero row. The final equality verifies precisely this
  composite over $R$.
 Text
  @TT "VerifyComplex => true"@ performs this multiplication for every
  adjacent pair and reports the normalized homological degree of a
  failure. @TT "VerifyComplex => false"@ skips the multiplications, as
  above. The separate @TT "Check"@ option verifies the lifts used
  to construct the $A_\infty$ operations. Both default to @TT "true"@.
SeeAlso
 dualizingComplexViaAInfinity
 Bounded
///
