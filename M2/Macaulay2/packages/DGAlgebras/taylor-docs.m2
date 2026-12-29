doc ///
Key
 taylorComplexDGA
 (taylorComplexDGA,List)
 (taylorComplexDGA,Ideal)
 (taylorComplexDGA,MonomialIdeal)
 (taylorComplexDGA,Ring,List)
 [taylorComplexDGA,Variable]
Headline
 construct the Taylor resolution of a monomial ideal as a differential graded algebra
Usage
 D = taylorComplexDGA I
 D = taylorComplexDGA L
 D = taylorComplexDGA(S,L)
Outputs
 D:DGAlgebra
Description
 Text
  The Taylor resolution of $S/(m_0,\ldots,m_{n-1})$ has a free $S$-basis
  indexed by the subsets of the ordered generators. Write $e_F$ for the
  basis element of homological degree $|F|$ and monomial degree
  $m_F=\operatorname{lcm}_{i\in F}m_i$. The empty subset gives the unit,
  $e_{\varnothing}=1$. For $F=\{i_1<\cdots<i_r\}$ the differential is
  $$d(e_F)=\sum_{a=1}^r(-1)^{a-1}\frac{m_F}{m_{F\setminus\{i_a\}}}\,e_{F\setminus\{i_a\}}.$$
  In particular $d(e_{\{i\}})=m_i$.
 Text
  Faces with a common vertex multiply to zero. For disjoint faces the product is
  $$e_F e_G=\epsilon(F,G)\frac{m_Fm_G}{m_{F\cup G}}\,e_{F\cup G},$$
  where $\epsilon(F,G)$ is the sign needed to sort the concatenation of
  the two increasing lists. For monic labels the coefficient is
  $\gcd(m_F,m_G)$ up to sign.
 Example
  S = QQ[x,y];
  D = taylorComplexDGA {x^2,x*y,y^2};
  U = underlyingAlgebra D;
  v = flatten entries getBasis(1,D); edges2 = flatten entries getBasis(2,D);
  (v#0 * v#1 == sub(x,U)*edges2#0, v#0 * v#2 == edges2#1)
 Text
  The degree-two basis is $(e_{01},e_{02},e_{12})$, where subscripts list
  the vertices. The first equality gives $e_0e_1=x e_{01}$ because
  $x^2$ and $xy$ share a factor $x$. The generator $e_{01}$ must
  therefore be retained over $S$. The second equality gives
  $e_0e_2=e_{02}$ because $x^2$ and $y^2$ are relatively prime.
 Example
  C = toComplex D;
  apply(4,j->rank C_j)
  tally (generatorDegrees D / first)
 Text
  The ranks $1,3,3,1$ count all eight Taylor basis elements. The tally
  counts the algebra generators: three vertices, the two edges $01,12$,
  and the triangle $012$. Eliminating the variable for $e_{02}$ leaves
  its basis element available as a product. In general, connect vertices
  whose labels have a common variable. Each face factors, up to sign,
  as the product of its connected components. The nonempty connected
  faces are the generators used in @TO underlyingAlgebra@.
 Example
  triangle3 = first flatten entries getBasis(3,D);
  diff(D,triangle3) == sub(x,U)*edges2#2 - edges2#1 + sub(y,U)*edges2#0
 Text
  The output gives $d(e_{012})=x e_{12}-e_{02}+y e_{01}$. Removing
  vertex $1$ leaves the least common multiple $x^2y^2$ unchanged, so
  the coefficient of $e_{02}$ is $-1$. This unit cancels one pair of
  free summands when the Taylor complex is minimized.
 Text
  For a ring map $\phi:S\to T$, @TT "baseChange(D,phi)"@ applies
  $\phi$ to the coefficients in the differential and product formulas.
  Use @TT "D ** T"@ for the natural map. For example, in the residue
  field $S/(x,y)$ the product $e_0e_1=x e_{01}$ becomes zero, while
  $e_0e_2=e_{02}$ survives. Operations that require a semifree
  presentation include @TO adjoinVariables@, @TO subDGAlgebra@
  (including @TO restrictDifferential@ and @TO truncateGenerators@),
  and tensoring with a second DG algebra.
 Text
  The input monomials belong to one commutative polynomial ring $S$
  and have unit leading coefficients. For labels $m_i=c_i u_i$ with
  $u_i$ monic, use $m_F=(\prod_{i\in F}c_i)\operatorname{lcm}_{i\in F}u_i$
  in the formulas above. A list preserves the order and repetitions of
  the labels. For an @TO Ideal@ the method uses the supplied generators;
  for a @TO MonomialIdeal@ it uses minimal generators. For an empty
  list supply the ring as in @TT "taylorComplexDGA(S,{})"@ to obtain
  $S$ in degree zero. The spelling @TT "TaylorComplexDGA"@ is an alias.
  Use @TT "Variable"@ to choose a base name for the algebra variables
  or to supply their names in order of increasing homological degree.
SeeAlso
 (koszulComplexDGA,List)
 (getBasis,ZZ,DGAlgebra)
 (toComplex,DGAlgebra)
 (diff,DGAlgebra,RingElement)
///
