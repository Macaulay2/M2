doc ///
   Key
      SAInfAlg
Headline
 a strictly unital A-infinity algebra in the shifted convention
Description
 Text
  Shifting the positive part of an $A_\infty$-algebra up one homological degree puts its differential, multiplication, and higher products in the same degree, $-1$. If the original resolution is $P$, a generator of $P_i$ now lies in $B_{i+1}$. This is the grading used in the bar construction.
 Text
  In Avramov's example from the package overview, three shifted degree-two inputs can therefore have a product in $B_5$. We can evaluate it on a single tensor of basis elements.
 Example
  Q = QQ[x,y,z,w];
  B = sAInfAlgModel(Q/ideal(x^2,x*y,y*z,z*w,w^2));
  E = (B#"natural")_2
  B#"d"
  B#"mm"#{2,2,2} * (E_0 ** E_2 ** E_4)
 Text
  The five columns of the row label the five generators of $B_2$ by their defining monomials. The entry $1$ in the last output gives the coefficient of the generator of $B_5=P_4$. Thus the ternary operation sends this tensor to the generator itself. The three entries of the key @TT "{2,2,2}"@ specify its input degrees.
 Text
  @TT "B#\"natural\""@ contains the shifted pieces and @TT "B#\"mm\""@ the operation matrices. The unit is implicit. The separate map @TT "B#\"d\""@ from $B_2$ to $Q$ records the equations defining the quotient.
SeeAlso
 sAInfAlg
 AInfAlg
 sAInfAlgModel
///

doc ///
   Key
      sAInfAlg
      (sAInfAlg,Ring)
      (sAInfAlg,QuotientRing)
      (sAInfAlg,Ring,Complex,HashTable,Matrix)
      (sAInfAlg,SAInfAlg)
      (sAInfAlg,AInfAlg)
Headline
 construct an algebra in the shifted convention
Usage
 B = sAInfAlg Q
 B = sAInfAlg R
 B = sAInfAlg(Q,C,mm,d)
 B = sAInfAlg A
Inputs
 Q:Ring
 R:QuotientRing
 C:Complex
  graded pieces over $Q$ in degrees at least two
 mm:HashTable
  matrices keyed by lists of input degrees
 d:Matrix
  the map $C_2\to Q$
 A:AInfAlg
Outputs
 B:SAInfAlg
Description
 Text
  For a quotient $R=Q/I$, the exact sequence $0\to I\to Q\to R\to0$ gives a small algebra model. The constructor puts the ideal $I$ in shifted degree two and records its inclusion in $Q$. Relations among the generators of $I$ already hold in that degree-two module.
 Example
  Q = QQ[x,y];
  R = Q/ideal(x^2,x*y);
  B = sAInfAlg R
  presentation ((B#"natural")_2)
 Text
  The displayed @TO SAInfAlg@ has a single reduced piece, $I$ in degree two. Its entry @TT "\"d\""@ sends the two ideal generators to $x^2,xy$ in $Q$. The column $(-y,x)^{\mathsf T}$ in the presentation is their relation, since $-y x^2+x(xy)=0$. Thus the row describes an injection from $I$ with cokernel $R$. To put those generators and their relation in successive free modules, use @TO sAInfAlgModel@.
 Text
  Passing the ground ring $Q$ itself gives zero reduced part. In the four-argument form, $C$ supplies the graded pieces. Supply each nonzero unary differential and higher product in @TT "mm"@. The key @TT "{2,2}"@ specifies a matrix from $C_2\otimes_Q C_2$ to $C_3$. The constructor checks map sources and targets. Use @TO checkStasheff@ to verify the identities.
 Text
  On an unshifted algebra, this constructor suspends each reduced input and adjusts the operation signs. On an already shifted algebra it copies the structure with the requested bounds. A complete table returned by @TO aInfinity@ can also be converted with @TO (sAInfAlg,HashTable)@.
SeeAlso
 aInfAlg
 TensorOrder
 sAInfAlgModel
///

doc ///
   Key
      AInfAlg
Headline
 a strictly unital A-infinity algebra in the unshifted convention
Description
 Text
  An $A_\infty$-algebra is a complex with a multiplication $m_2$ satisfying the graded Leibniz rule. The operation $m_3$ gives a homotopy between the two ways of multiplying three elements, and the higher operations satisfy the remaining Stasheff identities. In the grading of this type, $m_n$ has degree $n-2$.
 Text
  In Avramov's example from the overview the two parenthesizations actually give different vectors. Write $u,v,t$ for the first, third and fifth basis elements in degree one. Compute $u(vt)-(uv)t$ using the binary operations and compare it with the differential of $m_3(u,v,t)$.
 Example
  Q = QQ[x,y,z,w];
  A = aInfAlg sAInfAlgModel(Q/ideal(x^2,x*y,y*z,z*w,w^2));
  C = complex A
  E = C_1;
  u = E_0; v = E_2; t = E_4;
  ops = A#"mm";
  uv = ops#{1,1} * (u ** v); vt = ops#{1,1} * (v ** t);
  assoc3 = ops#{1,2} * (u ** vt) - ops#{2,1} * (uv ** t)
  h = ops#{1,1,1} * (u ** v ** t)
  C.dd_4 * h == assoc3
 Text
  The difference is the nonzero column $(-w,-z,-y,x)^{\mathsf T}$ in $A_3$. The ternary product has coordinate $1$ in $A_4$, and the equality shows that its boundary is exactly this difference. Here $du,dv,dt$ are scalars, so the terms in the third Stasheff identity with one of these as an input to $m_3$ vanish by strict unitality.
 Text
  The unit lies in $Q$ in degree zero. @TT "A#\"d\""@ is the map $A_1\to Q$. The entries @TT "A#\"natural\""@ and @TT "A#\"mm\""@ hold the positive-degree pieces and their operations.
SeeAlso
 aInfAlg
 SAInfAlg
///

doc ///
   Key
      aInfAlg
      (aInfAlg,Ring)
      (aInfAlg,QuotientRing)
      (aInfAlg,Ring,Complex,HashTable,Matrix)
      (aInfAlg,AInfAlg)
      (aInfAlg,SAInfAlg)
Headline
 construct an algebra in the unshifted convention
Usage
 A = aInfAlg Q
 A = aInfAlg R
 A = aInfAlg(Q,C,mm,d)
 A = aInfAlg B
Inputs
 Q:Ring
 R:QuotientRing
 C:Complex
  graded pieces over $Q$ in degrees at least one
 mm:HashTable
  matrices keyed by lists of input degrees
 d:Matrix
  the map $C_1\to Q$
 B:SAInfAlg
Outputs
 A:AInfAlg
Description
 Text
  Use this constructor to read multiplication in the homological degrees of the original resolution. For $R=Q/(x^2,xy)$, write $e_0,e_1$ for the degree-one generators corresponding to the two equations. Their product must land in degree two, where there is one generator $f$.
 Example
  Q = QQ[x,y];
  R = Q/ideal(x^2,x*y);
  B = sAInfAlgModel R;
  A = aInfAlg B
  complex A
 Text
  The row under @TT "{1,1}"@ in the algebra gives $e_0e_1=xf$, $e_1e_0=-xf$, and both squares zero. Why does $x$ appear? The column under @TT "{2}"@ gives $d(f)=-y e_0+x e_1$, so $d(xf)=x^2 e_1-xy e_0$, exactly the Leibniz rule for $e_0e_1$. The underlying complex restores the degree-zero copy of $Q$ and the differential $(x^2,xy)$ onto the defining ideal.
 Text
  Converting $B$ lowers each algebra input degree by one and adjusts the signs. Thus its shifted key @TT "{2,2}"@ becomes @TT "{1,1}"@. Passing $Q$ alone places it in degree zero. Passing $Q/I$ puts $I$ in degree one with its inclusion into $Q$. In the four-argument form the operation matrices are supplied in @TT "mm"@ and the map to $Q$ is supplied separately. In a complete structure an omitted operation on the positive part is zero.
 Text
  To enter products as coordinate lists on individual basis elements, use @TO (aInfAlg,Ring,HashTable)@. Applying @TT "aInfAlg"@ to an unshifted algebra copies it with the requested bounds. Given a differential graded algebra, @TO (aInfAlg,DGAlgebra)@ retains its differential and multiplication and sets every higher product to zero.
SeeAlso
 sAInfAlg
 (aInfAlg,Ring,HashTable)
 (aInfAlg,DGAlgebra)
 aInfOperation
 checkStasheff
///

doc ///
   Key
      (aInfAlg,Ring,HashTable)
   Headline
      Constructor for A-infinity algebras from maps given on generators
   Usage
      aInfAlg(Q,mm)
   Inputs
      Q:Ring
      mm:HashTable
   Outputs
      :AInfAlg
         an $A_\infty$-algebra over $Q$ with higher multiplications specified by @TT "mm"@
   Description
      Text
         One can specify an algebra by writing the differential and products on a basis. For the Koszul algebra on $x,y$, take generators $e_x,e_y$ in degree one and $f=e_x\wedge e_y$ in degree two. Its differential sends $e_x$ to $x$, $e_y$ to $y$, and $f$ to $xe_y-ye_x$.
      Example
         Q = QQ[x,y];
         D = hashTable {{{1,0}}=>{x}, {{1,1}}=>{y}, {{2,0}}=>{-y,x}};
         P = hashTable {{{1,0},{1,1}}=>{1_Q}, {{1,1},{1,0}}=>{-1_Q}};
         A = aInfAlg(Q,merge(D,P,plus));
         A#"mm"#{1,1}
      Text
         A pair @TT "{i,j}"@ names basis vector $j$ in homological degree $i$, counting from zero. The pair of inputs @TT "{{1,0},{1,1}}"@ names $e_x\otimes e_y$. Its output @TT "{1_Q}"@ is the coefficient of $f$. Reading the matrix from left to right gives $e_x^2=0$, $e_xe_y=f$, $e_ye_x=-f$, and $e_y^2=0$.
      Example
         E = (complex A)_1;
         f = A#"mm"#{1,1} * (E_0 ** E_1)
         (complex A).dd_2 * f
      Text
         The column $(-y,x)^{\mathsf T}$ is the differential of the product. It agrees with the graded Leibniz rule $d(e_xe_y)=xe_y-ye_x$.
      Text
         Include a unary key for every basis element, even when its differential is zero. The indices in each degree run consecutively from zero. Higher products omitted from the table are zero.
   SeeAlso
      aInfAlg
///

doc ///
   Key
      SAInfMod
Headline
 a strictly unital A-infinity module in the shifted convention
Description
 Text
  When $R=Q/I$ acts on $M$, every equation in $I$ kills $M$. On a $Q$-free resolution of $M$, multiplication by such an equation is null-homotopic. The binary module operation can exhibit that homotopy. In the shifted convention it takes a degree-two algebra generator and raises the degree of the module input by one.
 Text
  For $R=Q/(x^2)$ and $M=R/(x)$, the ambient resolution is $Q\xleftarrow{x} Q(-1)$. We compute the action of the generator for $x^2$ on its degree-zero term.
 Example
  Q = QQ[x];
  R = Q/ideal(x^2);
  B = sAInfAlgModel R;
  G = sAInfModModel(B,coker vars R)
  h = G#"mm"#{2,0};
  (complex G).dd_1 * h
 Text
  The displayed @TO SAInfMod@ contains the acting algebra and the two-term module complex. Its entry under @TT "{1}"@ is the module differential $x$. Its entry under @TT "{2,0}"@ gives the action in the other direction, sending the generator of $G_0$ to $x$ times the generator of $G_1$. Applying the differential gives $x^2$ in $G_0$. This is how the action makes multiplication by $x^2$ a boundary.
 Text
  In general the operations $B^{\otimes t}\otimes_Q G\to G$ have degree $-1$ and satisfy the module Stasheff identities. In each key the last degree belongs to $G$ and the others belong to the acting algebra @TT "G#\"algebra\""@. The unary entries of @TT "G#\"mm\""@ give the differential on the pieces in @TT "G#\"natural\""@.
SeeAlso
 sAInfMod
 SAInfAlg
 AInfMod
///

doc ///
   Key
      sAInfMod
      (sAInfMod,SAInfAlg,Complex,HashTable)
      (sAInfMod,SAInfMod)
      (sAInfMod,SAInfAlg)
      (sAInfMod,AInfMod)
Headline
 construct a module over a shifted A-infinity algebra
Usage
 G = sAInfMod(B,C,mm)
 G = sAInfMod B
 G = sAInfMod F
Inputs
 B:SAInfAlg
 C:Complex
  graded pieces over the ground ring of $B$
 mm:HashTable
  module operations keyed by the input degrees in order
 F:AInfMod
Outputs
 G:SAInfMod
Description
 Text
  To specify an action over a hypersurface $R=Q/(f)$, one can start with a $Q$-free resolution and a homotopy for multiplication by $f$. For $Q=\mathbb Q[x]$, take $f=x^3$ and the module $M=Q/(x^2)$. Its ambient differential is multiplication by $x^2$. Multiplication by $x$ in the other direction supplies the homotopy, since $x^2 x=f$.
 Example
  Q = QQ[x];
  R = Q/ideal(x^3);
  B = sAInfAlgModel R;
  use Q;
  C = complex {matrix{{x^2}}};
  h = map(C_1,(B#"natural")_2 ** C_0,{{x}})
  G = sAInfMod(B,C,hashTable {{1} => C.dd_1, {2,0} => h});
  checkStasheff G
  burkeDifferential(R,B,G,2)
 Text
  The key @TT "{1}"@ gives the differential and @TT "{2,0}"@ gives the action $B_2\otimes_Q C_0\to C_1$. The result @TT "true"@ checks that these data satisfy the module identities. The matrix $(x)$ is the second Burke differential. It generates the kernel of the first differential $(x^2)$ over $R$, since the annihilator of $x^2$ in $R$ is $(x)$.
 Text
  The three-argument form reads the graded pieces from $C$ and the operations from the table. In a complete structure an omitted matrix is zero. Passing $B$ alone constructs the regular module, with a unit term in degree zero. Passing an unshifted module converts its algebra and action. A shifted module may be copied with a lower @TO TensorOrder@.
SeeAlso
 aInfMod
 sAInfModModel
 (sAInfMod,HashTable,HashTable)
///

doc ///
   Key
      AInfMod
Headline
 a strictly unital A-infinity module in the unshifted convention
Description
 Text
  A left $A_\infty$-module $F$ has a differential and a degree-zero action of $A$ on $F$. Higher module operations give the homotopies expressing compatibility with multiplication in $A$. In the regular module the algebra acts on itself by its own products.
 Text
  Let $A$ be the Koszul algebra on $x,y$. Apply each of its degree-one generators to the other generator viewed as an element of the regular module.
 Example
  Q = QQ[x,y];
  A = aInfAlg sAInfAlgModel(Q/ideal(x,y));
  F = aInfMod A;
  E = (complex A)_1; V = (complex F)_1;
  act = F#"mm"#{1,1}
  (act * (E_0 ** V_1), act * (E_1 ** V_0))
 Text
  The action matrix has one column for each of the four ordered pairs of basis elements. The two middle columns have entries $1$ and $-1$. Thus $e_x$ acting on $e_y$ gives the generator $e_x\wedge e_y$ of $F_2$, while $e_y$ acting on $e_x$ gives its negative. The first factor of each tensor belongs to the algebra and the last to the module.
 Text
  In general an $n$-input module operation $A^{\otimes(n-1)}\otimes_Q F\to F$ has degree $n-2$. Its matrix is in @TT "F#\"mm\""@ under the list of input degrees. The acting algebra is @TT "F#\"algebra\""@.
SeeAlso
 aInfMod
 AInfAlg
 SAInfMod
///

doc ///
   Key
      aInfMod
      (aInfMod,AInfAlg,Complex,HashTable)
      (aInfMod,AInfMod)
      (aInfMod,AInfAlg)
      (aInfMod,SAInfMod)
Headline
 construct a module over an unshifted A-infinity algebra
Usage
 F = aInfMod(A,C,mm)
 F = aInfMod A
 F = aInfMod G
Inputs
 A:AInfAlg
 C:Complex
  graded pieces over the ground ring of $A$
 mm:HashTable
  module operations keyed by the input degrees in order
 G:SAInfMod
Outputs
 F:AInfMod
Description
 Text
  An action of a quotient ring $R$ on $M$ can be lifted to an action on their resolutions. Use @TT "aInfMod G"@ to read that action in the original homological degrees. For $R=Q/(x^2,xy)$, let $e_1$ be the degree-one algebra generator with $d(e_1)=xy$. What does $e_1$ do to the generator of the residue field?
 Example
  Q = QQ[x,y];
  R = Q/ideal(x^2,x*y);
  B = sAInfAlgModel R;
  G = sAInfModModel(B,coker vars R);
  F = aInfMod G;
  A = F#"algebra"; E = (complex A)_1; V = (complex F)_0;
  v = F#"mm"#{1,0} * (E_1 ** V_0)
  (complex F).dd_1 * v
 Text
  The column $(y,0)^{\mathsf T}$ means $e_1$ sends the degree-zero generator to $y$ times the Koszul generator for $x$. Applying the module differential $(x,y)$ gives $xy$. Thus the computation exhibits the equation $xy$ as a boundary on the resolution of the residue field.
 Text
  The tensor @TT "E_1 ** V_0"@ supplies an algebra input of degree one and a module input of degree zero, as recorded in the key @TT "{1,0}"@. Conversion from the shifted convention lowers the algebra input degrees and adjusts signs. The module terms keep their homological degrees.
 Text
  To specify an action directly, pass the algebra, the graded pieces of $C$, and the table of unary and higher maps. Passing the algebra alone gives its regular left module. Passing an unshifted module copies the action with the requested @TO TensorOrder@.
SeeAlso
 sAInfMod
 sAInfModModel
///

doc ///
   Key
      (symbol ==,SAInfAlg,SAInfAlg)
   Headline
      Checks whether two shifted A-infinity algebras are equal
   Usage
      B1 == B2
   Inputs
      B1:SAInfAlg
      B2:SAInfAlg
   Outputs
      :Boolean
         @TT "true"@ when the two shifted algebras are equal
   Description
      Text
         Equality tests the differential, the map to the ground ring, and all recorded higher products on the given graded modules. It also compares the bounds through which the operations are known.
      Example
         Q = QQ[x,y];
         B = sAInfAlgModel(Q/ideal(x^2,x*y));
         B1 = sAInfAlg(B,TensorOrder=>1);
         B#"mm"#{2,2}
         (complex B == complex B1, B == B1)
      Text
         The row $(0,-x,x,0)$ describes the shifted products of the two generators for $x^2,xy$. Both algebras remember the same differential. Only $B$ remembers these four product coefficients, which accounts for the pair @TT "(true, false)"@. Within the recorded range, a missing entry represents a zero operation.
   SeeAlso
      SAInfAlg
      checkStasheff
///

doc ///
   Key
      (symbol ==,AInfAlg,AInfAlg)
   Headline
      Checks whether two A-infinity algebras are equal
   Usage
      A1 == A2
   Inputs
      A1:AInfAlg
      A2:AInfAlg
   Outputs
      :Boolean
         @TT "true"@ when the two algebras are equal
   Description
      Text
         An algebra structure on a fixed complex includes a choice of multiplication. To see what equality detects, put one generator $e$ in degree one and another $f$ in degree two, both with zero differential. The first table gives the algebra in which every product of positive-degree elements is zero.
      Example
         Q = QQ[x];
         D = hashTable {{{1,0}}=>{0_Q}, {{2,0}}=>{0_Q}};
         A = aInfAlg(Q,D);
         P = hashTable {{{1,0},{1,0}}=>{1_Q}};
         A' = aInfAlg(Q,merge(D,P,plus));
         A'#"mm"#{1,1}
         (complex A == complex A', A == A')
      Text
         The entry $1$ specifies $e^2=f$ in $A'$, whereas $e^2=0$ in $A$. Equality of the complexes detects the common zero differential. Equality of algebras also tests this product, the other operations, the map to the ground ring, and the bounds on the recorded structure.
   SeeAlso
      AInfAlg
      checkStasheff
///

doc ///
   Key
      (symbol ==,SAInfMod,SAInfMod)
   Headline
      Checks whether two shifted A-infinity modules are equal
   Usage
      G1 == G2
   Inputs
      G1:SAInfMod
      G2:SAInfMod
   Outputs
      :Boolean
         @TT "true"@ when the two shifted modules are equal
   Description
      Text
         Two modules over the same shifted algebra have equal structures when their differentials and all their higher actions agree on the given graded modules, with the same arity and degree bounds. A nonzero action can distinguish two structures on the very same complex.
      Example
         Q = QQ[x];
         R = Q/ideal(x^3);
         G = sAInfModModel(coker vars R);
         G1 = sAInfMod(G,TensorOrder=>1);
         G#"mm"#{2,0}
         (complex G == complex G1, G == G1)
      Text
         Both complexes are the two-term resolution of the residue field over $Q$, with differential $x$. The displayed action multiplies by $x^2$ from $G_0$ to $G_1$ on the algebra generator for $x^3$. Composing with the differential gives $x^3$. The unary truncation retains the differential but drops this action, so the second comparison returns @TT "false"@.
   SeeAlso
      SAInfMod
      checkStasheff
///

doc ///
   Key
      (symbol ==,AInfMod,AInfMod)
   Headline
      Checks whether two A-infinity modules are equal
   Usage
      F1 == F2
   Inputs
      F1:AInfMod
      F2:AInfMod
   Outputs
      :Boolean
         @TT "true"@ when the two modules are equal
   Description
      Text
         The regular module of an algebra uses its multiplication for the action. We can form this module in the shifted convention and then convert it, or convert the algebra first and take its regular module. Equality asks whether the resulting actions agree on the same underlying complex.
      Example
         Q = QQ[x];
         B = sAInfAlgModel(Q/ideal(x^2));
         F = aInfMod sAInfMod B;
         G = aInfMod aInfAlg B
         F == G
      Text
         The row under @TT "{1}"@ sends the degree-one generator $e$ to $x^2$. The coefficient $1$ under @TT "{1,0}"@ records the action $e\cdot 1=e$. The equality tests the full module structures, including the acting algebra, differentials, higher actions, and the range to which they are recorded.
   SeeAlso
      AInfMod
      checkStasheff
///

doc ///
   Key
      (complex,SAInfAlg)
      (complex,AInfAlg)
      (complex,SAInfMod)
      (complex,AInfMod)
Headline
 recover the chain complex from the unary operations
Usage
 C = complex X
Inputs
 X:{SAInfAlg,AInfAlg,SAInfMod,AInfMod}
  a typed algebra or module in either convention
Outputs
 C:Complex
Description
 Text
  Keeping just the unary operation $m_1$ recovers a chain complex. For an algebra this also restores the term for the unit and its incoming differential. On a hypersurface, that differential recovers the defining equation.
 Example
  Q = QQ[x];
  R = Q/ideal(x^3);
  B = sAInfAlgModel R;
  K = complex aInfAlg B
  L = complex B
  (K.dd_1,L.dd_2)
 Text
  In $K$ the two free modules lie in degrees zero and one. The first matrix is the differential $Q(-3)\xrightarrow{x^3}Q$, with cokernel $R$. In $L$ the modules lie in degrees one and two. The second matrix gives the suspended differential $-x^3$.
 Text
  For a module the resulting complex has the module's own graded pieces and unary differential, including any zero maps and both endpoint degrees. For a DG algebra converted through degree $N$, this complex ends at $D_N$. Computing $H_N(D)$ also requires the differential from $D_{N+1}$. See @TO (aInfAlg,DGAlgebra)@ for an example of a boundary coming from beyond the cutoff.
SeeAlso
 SAInfAlg
 AInfAlg
 SAInfMod
 AInfMod
///

doc ///
   Key
      (symbol SPACE,SAInfMod,Array)
      (symbol SPACE,AInfMod,Array)
Headline
 shift the homological grading of a typed module
Usage
 G[k]
Inputs
 G:{SAInfMod,AInfMod}
  a shifted or unshifted typed module
 :Array
  the integer $k$ in brackets
Outputs
 :{SAInfMod,AInfMod}
  a module in the same convention over the same algebra
Description
 Text
  A homological shift places $G_{j+k}$ in degree $j$ of $G[k]$ and multiplies the differential by $(-1)^k$. It also shifts the last input of each module operation. The degrees of the algebra inputs stay fixed.
 Example
  Q = QQ[x];
  R = Q/ideal(x^3);
  G = sAInfModModel(coker vars R);
  H = G[1];
  ((complex G).dd_1_(0,0),(complex H).dd_0_(0,0))
  ((G#"mm"#{2,0})_(0,0),(H#"mm"#{2,-1})_(0,0))
 Text
  The first pair shows multiplication by $x$ in degrees one to zero becoming multiplication by $-x$ in degrees zero to $-1$. The second pair follows the action of the equation $x^3$. Before shifting it maps $G_0$ to $G_1$ by $x^2$. After shifting it maps $H_{-1}$ to $H_0$ by $-x^2$.
SeeAlso
 sAInfMod
 aInfMod
///

doc ///
    Key
        TensorOrder
        [sAInfAlg,TensorOrder]
        [aInfAlg,TensorOrder]
        [sAInfMod,TensorOrder]
        [aInfMod,TensorOrder]
Headline
 bound the number of inputs to a higher operation
Usage
 B = sAInfAlgModel(R,TensorOrder=>n)
 G = sAInfModModel(B,M,TensorOrder=>n)
 H = sAInfMod(G,TensorOrder=>n)
Description
 Text
  The tensor order is the number of inputs of an operation. A bound of two keeps the differential and multiplication. Avramov's example has a nonzero ternary product, so this bound leaves out a specific piece of its algebra structure.
 Example
  Q = QQ[x,y,z,w];
  R = Q/ideal(x^2,x*y,y*z,z*w,w^2);
  A = aInfAlg sAInfAlgModel R;
  T = aInfAlg(A,TensorOrder=>2);
  E = (complex A)_1;
  A#"mm"#{1,1,1} * (E_0 ** E_2 ** E_4)
  (T#"mm"#{1,1} == A#"mm"#{1,1}, T#"mm"#?{1,1,1})
 Text
  The coefficient $1$ gives $m_3(e_0,e_2,e_4)=f$, with $f$ the chosen generator in degree four. The pair @TT "(true, false)"@ says that the binary multiplication survives intact and the ternary operation is outside the recorded range. Its value in the full algebra shows why an omitted operation cannot be read as zero.
 Text
  For module operations the final module input counts toward the bound. Thus order two includes the action of one algebra element on one module element. The model constructors use @TT "infinity"@ by default. A finite bound is a positive integer, independent of polynomial degree. The strict structure returned by @TO (aInfAlg,DGAlgebra)@ has every higher product zero, even when the DG algebra is only available through a finite homological degree.
SeeAlso
 sAInfAlgModel
 sAInfModModel
 checkStasheff
///

doc ///
   Key
      checkStasheff
      (checkStasheff,SAInfAlg,ZZ)
      (checkStasheff,SAInfAlg)
      (checkStasheff,AInfAlg,ZZ)
      (checkStasheff,AInfAlg)
      (checkStasheff,SAInfMod,ZZ)
      (checkStasheff,SAInfMod)
      (checkStasheff,AInfMod,ZZ)
      (checkStasheff,AInfMod)
Headline
 check the Stasheff identities for a typed algebra or module
Usage
 checkStasheff X
 checkStasheff(X,n)
Inputs
 X:{SAInfAlg,AInfAlg,SAInfMod,AInfMod}
  a typed algebra or module in either convention
 n:ZZ
  a positive arity
Outputs
 :Boolean
Description
 Text
  The first Stasheff identity says $d^2=0$. The second says that $d$ obeys the graded Leibniz rule. In the Koszul algebra on $x,y$, multiplying the degree-one generators $e_x,e_y$ gives a generator $f$ in degree two, so the second identity requires $d(f)=xe_y-ye_x$.
 Example
  Q = QQ[x,y];
  A = aInfAlg sAInfAlgModel(Q/ideal(x,y));
  K = complex A;
  E = K_1;
  f = A#"mm"#{1,1} * (E_0 ** E_1);
  K.dd_2 * f
  checkStasheff(A,2)
 Text
  In the basis $(e_x,e_y)$ the printed column $(-y,x)^{\mathsf T}$ is exactly $xe_y-ye_x$. The Boolean verifies the Leibniz identity on every pair of input degrees. Omitting the second argument checks all identities within the known arity and target-degree bounds.
 Text
  For a module the second identity reads $d_F(ev)=(d_A e)v+(-1)^{|e|}e\,d_F v$. Take $R=Q/(t^3)$ and resolve its residue field over $Q=\mathbb Q[t]$. Let $e$ be the degree-one algebra generator with $d_A e=t^3$, and let $u$ be the degree-zero module generator.
 Example
  Q = QQ[t]; R = Q/ideal(t^3);
  B = sAInfAlgModel R; F = aInfMod sAInfModModel(B,coker vars R);
  D = complex F; E = (complex(F#"algebra"))_1;
  u = (D_0)_0; n = aInfOperation F;
  n_2(E_0,u)
  (n_1(n_2(E_0,u)) == Q_0^3*u, checkStasheff(F,2))
 Text
  The column gives $eu=t^2 v$, where $v$ generates $F_1$ and $d_F v=tu$. Its boundary is $t^3u$, as the identity requires since $d_F u=0$. The two answers verify this particular equality and the arity-two identity on all inputs, respectively. To check the acting algebra and all available module identities together, use @TO (isWellDefined,AInfMod)@.
 Text
  An arity beyond the recorded precision raises an error. For a DG algebra converted through degree $N$, the Leibniz rule is checked on products of total input degree at most $N$. A product in degree $N+1$ can have its boundary in degree $N$ even though the product itself is outside the snapshot.
SeeAlso
 TensorOrder
 sAInfAlgModel
 sAInfModModel
///

doc ///
Key
 sAInfAlgModel
 sAInfModModel
 (sAInfAlgModel, Complex)
 (sAInfAlgModel, PolynomialRing)
 (sAInfAlgModel, Ring, QuotientRing)
 (sAInfAlgModel, QuotientRing)
 (sAInfModModel, Module)
 (sAInfModModel, SAInfAlg, Module)
 (sAInfModModel, SAInfAlg, Module, Complex)
 [sAInfAlg, LengthLimit]
 [aInfAlg, LengthLimit]
 [sAInfAlgModel, LengthLimit]
 [sAInfAlgModel, Check]
 [sAInfAlgModel, TensorOrder]
 [sAInfModModel, LengthLimit]
 [sAInfModModel, Check]
 [sAInfModModel, TensorOrder]
Headline
 lift multiplication and a module action to free ambient resolutions
Usage
 B = sAInfAlgModel R
 B = sAInfAlgModel(Q,R)
 B = sAInfAlgModel C
 G = sAInfModModel M
 G = sAInfModModel(B,M)
 G = sAInfModModel(B,M,D)
Inputs
 Q:Ring
  the ambient ring for a relative quotient
 R:Ring
  a polynomial ring or a quotient of its ambient ring
 M:Module
  a module over $R$
 B:SAInfAlg
  a model for $R$ over the ambient ring
 C:Complex
  a free resolution of a cyclic quotient with $C_0=Q$
 D:Complex
  a free ambient resolution of $M$
 LengthLimit => ZZ
  nonnegative bound on the target homological degree of higher operations, or @TT "infinity"@
 TensorOrder => ZZ
  positive bound on the number of inputs, or @TT "infinity"@
 Check => Boolean
  verify the lifts during construction (default @TT "true"@)
Outputs
 B:SAInfAlg
  the shifted algebra structure on the positive part of an ambient resolution
 G:SAInfMod
  the action of $B$ on an ambient resolution of $M$
Description
 Text
  Let $R=Q/I$ and let $M$ be an $R$-module. These constructors lift multiplication in $R$ and the action of $R$ on $M$ to operations on free $Q$-resolutions. For the algebra, the positive part of the resolution $P$ of $R$ is shifted up one degree, so $B_2=P_1$ lists the equations and $B_3=P_2$ their first syzygies. The resolution of $M$ keeps its original degrees.
 Example
  Q = QQ[x,y];
  R = Q/ideal(x^2,x*y);
  B = sAInfAlgModel R;
  B#"d"
  B#"mm"#{2,2}
 Text
  The first row sends $b_0,b_1$ to the equations $x^2,xy$. Their syzygy $-y(x^2)+x(xy)=0$ gives a generator $c$ in shifted degree three. The second row gives their four ordered products. In particular $m_2(b_0,b_1)=-xc$ and $m_2(b_1,b_0)=xc$.
 Text
  Now let $M$ be the residue field. Its resolution over $Q$ is the Koszul complex with first differential $(x,y)$. What does it mean for the equations to act on this resolution?
 Example
  M = coker vars R;
  G = sAInfModModel(B,M);
  h = G#"mm"#{2,0}
  (complex G).dd_1 * h
 Text
  The columns of $h$ lie in $G_1$. On applying the differential they give $x^2$ and $xy$ in $G_0$. Thus the action supplies a lift of each equation on the generator of $G_0$. Over $R$ both equations vanish, so the columns become syzygies in the Burke resolution. Passing $B$ explicitly uses the same algebra for every chosen module.
 Text
  To use chosen resolutions, pass $C$ for the algebra or $D$ for the module. With @TT "Check => true"@ the constructors check the lifts and the interior homology of a supplied resolution. For $D$ the caller supplies the identification $H_0(D)\cong M$. Inconsistent annihilators or numbers of generators are detected when possible.
 Text
  @TT "LengthLimit"@ bounds the target degree of higher operations and can also limit the computed ambient resolution. @TO TensorOrder@ bounds the number of inputs. Unary maps record the differential on the available terms. If the resolution over a chosen ambient ring $Q$ continues indefinitely, specify a finite @TT "LengthLimit"@. The algebra model supplied to a module computation must include the operations required by that computation.
Caveat
 For inhomogeneous input, the typed model constructors use the point selected by @TO setMaxIdeal@ on the ambient ring. The resulting resolution is valid at that point and can contain contractible summands. To request the global tables used by the default @TO burkeResolution@ call, use @TO aInfinity@.
References
 Jesse Burke, Higher Homotopies and Golod Rings, arXiv:1508.03782.
SeeAlso
 sAInfAlg
 sAInfMod
 checkStasheff
 TensorOrder
 (burkeDifferential,Ring,SAInfAlg,SAInfMod,ZZ)
///

doc ///
Key
 burkeModule
 (burkeModule, Ring, Complex, Complex, ZZ)
 (burkeModule, Ring, SAInfAlg, SAInfMod, ZZ)
Headline
 construct the labeled free module in one Burke degree
Usage
 V = burkeModule(T,B,G,i)
 V = burkeModule(T,C,D,i)
Inputs
 T:Ring
  ring over which to form the term
 B:SAInfAlg
 G:SAInfMod
  a module over $B$
 C:Complex
  graded algebra pieces in degrees at least two
 D:Complex
  graded module pieces
 i:ZZ
  homological degree of the term
Outputs
 V:Module
Description
 Text
  The degree-$i$ term of the Burke resolution is a direct sum indexed by tensor words. A word $(u_1,\ldots,u_t,j)$ contributes the summand $T\otimes_Q B_{u_1}\otimes_Q\cdots\otimes_Q B_{u_t}\otimes_Q G_j$ in degree $u_1+\cdots+u_t+j$. The last degree comes from the resolution of the module. With no algebra factors the summand is simply $T\otimes_Q G_j$.
 Text
  For the residue field of $R=\mathbb Q[x]/(x^3)$ there is just one algebra factor to choose from, $B_2=Q(-3)$. The module resolution has $G_0=Q$ and $G_1=Q(-1)$. Which words give degrees two through five?
 Example
  Q = QQ[x];
  R = Q/ideal(x^3);
  B = sAInfAlgModel R;
  G = sAInfModModel(B,coker vars R);
  L = apply(2..5,i -> burkeModule(R,B,G,i));
  L#0
  apply(L,indices)
  apply(L,V -> first degrees V)
 Text
  The first two terms have labels @TT "{2,0}"@ and @TT "{2,1}"@ and are $R(-3)$ and $R(-4)$. Adding another copy of $B_2$ gives @TT "{2,2,0}"@ and @TT "{2,2,1}"@, with modules $R(-6)$ and $R(-7)$. A step of two in homological degree thus increases the internal generator degree by three.
 Text
  Two complexes suffice when only the graded pieces are needed. Passing typed structures also checks the acting algebra and availability of the required terms. A degree with no summands gives the zero module.
SeeAlso
 burkeDifferential
 burkeResolution
///


doc ///
Key
 (burkeDifferential,Ring,SAInfAlg,SAInfMod,ZZ)
Headline
 assemble one Burke differential from typed operations
Usage
 d = burkeDifferential(T,B,G,i)
Inputs
 T:Ring
  ambient ring or its quotient
 B:SAInfAlg
 G:SAInfMod
  a module over $B$
 i:ZZ
  homological degree of the source
Outputs
 d:Matrix
  the map $d_i\colon F_i\to F_{i-1}$ between Burke terms over $T$
Description
 Text
  On a bar tensor, a Burke differential applies a higher algebra product to consecutive algebra factors or a module operation to the factors ending at the module. Their signed sum maps one Burke term to the preceding term. For the residue field of a hypersurface, even a rank-one example distinguishes the ambient lift from the differential over the quotient.
 Example
  Q = QQ[x];
  R = Q/ideal(x^3);
  B = sAInfAlgModel R;
  G = sAInfModModel(B,coker vars R);
  apply(1..3,i -> (burkeDifferential(R,B,G,i))_(0,0))
  (burkeDifferential(Q,B,G,1) * burkeDifferential(Q,B,G,2))_(0,0)
 Text
  Each of the first four terms has rank one. The entries give $d_1=x$, $d_2=x^2$, and $d_3=x$. In particular $x^2$ generates the kernel of multiplication by $x$ over $R$. Computing the first composite over $Q$ gives $x^3$, exactly the defining equation that makes it zero over $R$.
 Text
  Use @TO burkeModule@ for the labeled source or target; each pair of summand labels specifies a block of the displayed differential. The supplied models must contain the operations needed in degree $i$.
SeeAlso
 burkeModule
 burkeDifferential
 picture
///

doc ///
Key
 (picture,ChainComplex)
Headline
 display the blocks of each differential in a chain complex
Usage
 picture C
Inputs
 C:ChainComplex
Outputs
 :Net
Description
 Text
  Each panel is the block matrix of one differential, in increasing homological degree. Columns name the source summands and rows name the target summands. An identity block can exhibit a contractible pair directly.
 Example
  Q = QQ[x];
  U = directSum("e"=>Q^1,"f"=>Q^1);
  d1 = map(Q^1,U,{{x,0}});
  d2 = map(U,Q^1,{{0},{1}});
  C = chainComplex {d1,d2};
  picture(C,ShowRanks=>true)
 Text
  The first panel sends $e$ to $x$ and $f$ to zero. The star in column @TT "e"@ marks multiplication by $x$, which vanishes at the origin. In the second panel @TT "id"@ in row @TT "f"@ identifies the degree-two term with $Qf$. Removing this contractible pair leaves $Qe\xrightarrow{x}Q$, a free resolution of $Q/(x)$. The $1$ alongside each label is its summand rank.
SeeAlso
 picture
///
