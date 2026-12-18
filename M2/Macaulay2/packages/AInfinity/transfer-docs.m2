doc (///
Key
 homotopyTransfer
 (homotopyTransfer,HomotopyEquivalence)
 [homotopyTransfer,LengthLimit]
 [homotopyTransfer,TensorOrder]
Headline
 transfer algebra products or module actions along a chain homotopy equivalence
Usage
 B = homotopyTransfer E
Inputs
 E:HomotopyEquivalence
  an equivalence from the underlying complex of an algebra or module to the target complex
 LengthLimit => {ZZ,List}
  the last requested ordinary degree, or the two degree limits for joint transfer
 TensorOrder => {ZZ,List}
  the largest requested arity, or the algebra and module arity limits for joint transfer
Outputs
 B:{AInfAlg,SAInfAlg,AInfMod,SAInfMod}
  the transferred structure, in the same grading convention as the source
Description
 Text
  The homotopy transfer theorem starts with an $A_\infty$-algebra
  $(C,m_1^C=d_C,m_2^C,\ldots)$ and chain homotopy inverses
  $p:C\to V$ and $i:V\to C$. Choose $h:C\to C$ of degree one with
  $1_C-ip=d_Ch+hd_C$. Then $V$ carries an $A_\infty$-algebra structure
  with $m_1^V=d_V$. Its operations satisfy the Stasheff identities,
  and $i$ extends to an $A_\infty$ quasi-isomorphism from $V$ to $C$.
  This command returns the operations on $V$.
 Text
  Here is the tree formula. Let $\mathcal T_n$ be the planar rooted
  trees with $n$ leaves in input order and at least two inputs at each
  internal vertex. To specify the signs, pass to the suspension $sC$,
  where $|sx|=|x|+1$. Write $b_r$ for the suspended operation of degree
  $-1$. On homogeneous inputs the package uses
  $$b_r(sx_1,\ldots,sx_r)=(-1)^{\epsilon_r}s\,m_r(x_1,\ldots,x_r),
  \qquad \epsilon_r=r+\sum_{j=1}^r(r-j)|x_j|.$$
  Evaluate a tree $T$ from its leaves to its root. At each leaf apply
  $sis^{-1}$, at each vertex with $r$ inputs apply $b_r^C$ in planar
  order, on each edge between two vertices apply $s h s^{-1}$, and at
  the root apply $sps^{-1}$ after the last vertex. If $W_T$ denotes
  this composite, then
  $$b_n^V=\sum_{T\in\mathcal T_n} W_T \qquad(n\ge 2).$$
  Undoing the suspension gives $m_n^V$ of homological degree $n-2$.
 Text
  In ordinary degrees write $\tilde a=i(a)$ and $xy=m_2^C(x,y)$.
  The unique two-leaf tree gives $m_2^V(a,b)=p(\tilde a\tilde b)$.
  With three leaves there is one ternary vertex or a pair of binary
  vertices, giving
  $$\begin{aligned}
  m_3^V(a,b,c)={}&p\,m_3^C(\tilde a,\tilde b,\tilde c)\\
  &+p\bigl(h(\tilde a\tilde b)\,\tilde c\bigr)\\
  &+(-1)^{|a|+1}p\bigl(\tilde a\,h(\tilde b\tilde c)\bigr).
  \end{aligned}$$
  For a DG algebra only binary vertices contribute. Even then the two
  three-leaf trees can give a nonzero homotopy between the two ways of
  multiplying three elements of $V$.
/// | (if DGAlgebras.Dictionary#?"taylorComplexDGA" then ///
 Text
  Take the Taylor DG algebra of Avramov's monomial ideal. Its five
  vertices give five degree-one elements. Transfer the Taylor product
  to the minimal free resolution and evaluate the ternary operation
  on the first, third and fifth degree-one basis elements.
 Example
  Q = QQ[x,y,z,w]
  D = taylorComplexDGA {x^2,x*y,y*z,z*w,w^2};
  A = aInfAlg D;
  E = minimizingEquivalence A
  source E
  B = homotopyTransfer E;
  V = complex B
 Text
  Read the two complexes from degree zero on the left. The Taylor
  resolution has ranks $(1,5,10,10,5,1)$, one basis element for each
  face of the corresponding size. After cancellation the minimal
  resolution has ranks $(1,5,7,4,1)$. All five vertices survive in
  $V_1$, and $V_4$ has a single generator.
 Example
  F = V_1
  m = aInfOperation B; (a,b,c) = (F_0,F_2,F_4);
  (m_1(a),m_1(b),m_1(c))
  t = m_3(a,b,c)
  dt = m_1(t)
  dt == m_2(a,m_2(b,c)) - m_2(m_2(a,b),c)
  (V == target E, isWellDefined B, checkStasheff(B,3))
 Text
  The three boundaries $x^2,yz,w^2$ identify the vertices chosen for
  $a,b,c$. The column with entry $-1$ means that $t=m_3^V(a,b,c)$
  is minus the generator of $V_4$. Its boundary has coordinates
  $(-z,w,y,-x)$ in $V_3$. The first equality shows that this vector
  is the associator $a(bc)-(ab)c$. Here $d_Va,d_Vb,d_Vc$ are scalars,
  so strict unitality kills the three terms of the arity-three identity
  in which $m_3^V$ takes a boundary as input. The three
  truth values identify the underlying complex, verify the available
  algebra identities, and check the arity-three identity separately.
 Example
  B3 = homotopyTransfer(E,LengthLimit=>3);
  F = (complex B3)_1; (a,b,c) = (F_0,F_2,F_4);
  q = aInfOperation B3;
  (q_2(a,q_2(b,c)), q_2(q_2(a,b),c))
  isWellDefined B3
 Text
  The columns give $a(bc)$ and $(ab)c$ in degree three. Subtracting
  the second from the first recovers the boundary $(-z,w,y,-x)$ above.
  The checker returns true for this snapshot because the identity in
  degree three uses $d_4m_3$. The preceding computation exhibits that
  homotopy when degree four is available.
 Text
  To compute higher products on Tor, return to the Taylor algebra $A$
  above. It resolves $R=Q/(x^2,xy,yz,zw,w^2)$ over $Q$. Tensor with
  the residue field $k=Q/(x,y,z,w)=\mathbb Q$ at the origin.
  Then $H_i(A\otimes_Q k)=\operatorname{Tor}^Q_i(R,k)$.
 Example
  K = A ** QQ;
  H = homotopyTransfer minimizingEquivalence K;
  T = complex H
  ((complex K).dd == 0, T.dd == 0)
 Text
  The pair @TT "(false, true)"@ shows why we minimize after tensoring.
  Some Taylor differential entries are units even over $k$. Cancelling
  the corresponding pairs leaves a complex with zero differential,
  whose dimensions $1,5,7,4,1$ are the dimensions of the Tor groups
  in degrees zero through four.
 Example
  U = T_1; (a,b,c) = (U_0,U_2,U_4); mu = aInfOperation H;
  (mu_2(a,b), mu_2(b,c))
  mu_3(a,b,c)
  isWellDefined H
 Text
  The classes $a,b,c$ come from the vertices for $x^2,yz,w^2$.
  Both adjacent products $ab$ and $bc$ vanish in
  $\operatorname{Tor}^Q_2(R,k)$, yet $m_3(a,b,c)$ is minus the chosen
  generator of $\operatorname{Tor}^Q_4(R,k)$. Its degree is four
  because $m_3$ has homological degree one. The final check verifies
  the Stasheff identities for the transferred structure.
/// else ///
 Example
  Q = QQ[x,y]; D = koszulComplexDGA {x,y};
  A = aInfAlg D; E = minimizingEquivalence A;
  B = homotopyTransfer E;
  V = target E
  F = V_1;
  aInfOperation(B,{1,1}) * (F_0 ** F_1)
  (complex B == V, isWellDefined B)
 Text
  The Koszul complex is already minimal. Its two degree-one basis
  elements multiply to a generator in degree two.
 Text
  To see a higher product on Tor, take Avramov's quotient $R$ below.
  Its minimal $Q$-free resolution carries higher products from
  @TO sAInfAlgModel@. Tensoring with the residue field $k=\mathbb Q$
  kills the differential, so the resulting terms already represent
  $\operatorname{Tor}^Q_*(R,k)$.
 Example
  Q = QQ[x,y,z,w]; R = Q/ideal(x^2,x*y,y*z,z*w,w^2);
  K = (aInfAlg sAInfAlgModel R) ** QQ;
  H = homotopyTransfer minimizingEquivalence K;
  T = complex H
  U = T_1; (a,b,c) = (U_0,U_2,U_4); mu = aInfOperation H;
  (T.dd == 0, mu_2(a,b), mu_2(b,c))
  mu_3(a,b,c)
  isWellDefined H
 Text
  The classes $a,b,c$ correspond to $x^2,yz,w^2$.
  Their adjacent binary products vanish. In this basis the ternary
  product is the generator of $\operatorname{Tor}^Q_4(R,k)$, and the
  final check verifies the Stasheff identities.
///) | ///
 Text
  For algebra transfer, the target in ordinary grading must be nonnegative with the base ring
  in degree zero. The package represents strictly unital algebras.
  A normalized contraction preserving the scalar unit and killing it
  under $h$ preserves strict unitality. For other equivalences the
  method evaluates the trees with scalar inputs and reports an error if
  they violate strict unitality in the computed range.
 Text
  For a module $M$ over $A$, transfer keeps $A$ fixed and puts a module
  structure on the target $V$. Its binary action is
  $n_2(a,v)=p\bigl(a\cdot i(v)\bigr)$. To compute a higher action,
  attach the algebra inputs in order along the path from the last
  (module) input to the root. Each vertex on this path is a source module
  action. In the convention where only the algebra inputs are suspended,
  each internal module edge carries $-h$. To transfer the algebra and
  module together, use @TO (homotopyTransfer,HomotopyEquivalence,HomotopyEquivalence)@.
  Its worked example evaluates the algebra and module branches separately.
 Text
  For example, let $D$ be exterior on a closed generator $e$ of degree one
  over $Q=\mathbb{Q}[w]$. Take the free DG module on $u,c,v$ in
  homological degrees $0,1,2$, with $d(u)=d(c)=0$ and $d(v)=eu+wc$.
  Minimization cancels $v$ against $eu$. Write $u,c,ec,ev$ for the four
  surviving basis elements in degrees zero through three.
 Example
  Q = QQ[w]; D = freeDGAlgebra(Q,{{1,1}},Variable=>{e}); U = underlyingAlgebra D;
  D = setDiff(D,{0_U},InitializeComplex=>false,InitializeDegreeZeroHomology=>false);
  M = freeDGModule(D,{{0,0},{1,0},{2,1}}); W = underlyingAlgebra M;
  M = setDiff(M,{0,0,U_0*W_0+sub(w,U)*W_1})
  A = aInfAlg D; E = minimizingEquivalence aInfMod(A,M);
  N = homotopyTransfer E;
  V = complex N
  n = aInfOperation N;
  e = ((complex A)_1)_0; u = (V_0)_0;
  (n_2(e,u), n_3(e,e,u))
  (n_1(n_3(e,e,u)), n_2(e,n_2(e,u)))
  isWellDefined N
 Text
  The two entries give $n_2(e,u)=-wc$ and $n_3(e,e,u)=ev$.
  In $D$ we have $e^2=0$, while the iterated action on $u$ is
  $e\cdot(-wc)=-w\,ec$. The matching columns in the next line show
  that $d(ev)$ is precisely this iterated action. The final check verifies
  the module identities over the original algebra.
 Text
  Both limits default to @TT "infinity"@. A finite window on the source
  operations or equivalence also bounds the transfer. Through a cutoff
  $N$ the product with output in degree $N$ can be computed, while its
  Stasheff identity can require degree $N+1$. Product identities are
  checked through output degree $N-1$. At a genuine top degree the next
  term is zero and the checker also tests identities in the top degree.
  @TO aInfOperation@ reports a request outside the available range.
  For modules the degree bound applies to the module output and can be
  negative. The method checks the source and result using
  @TO (isWellDefined,AInfAlg)@ or @TO (isWellDefined,AInfMod)@.
References
 Martin Markl, @HREF{"https://arxiv.org/abs/math/0401007","Transferring A-infinity (strongly homotopy associative) structures"}@, Theorem 5 and Proposition 6.
SeeAlso
 minimizingEquivalence
 (baseChange,AInfAlg,RingMap)
 (contract,AInfAlg,ZZ,ZZ,ZZ)
 HomotopyEquivalence
 aInfOperation
 checkStasheff
///)

doc ///
Key
 (isWellDefined,AInfAlg)
 (isWellDefined,SAInfAlg)
Headline
 verify the structure maps and Stasheff identities of a typed algebra
Usage
 isWellDefined A
Description
 Text
  Each displayed operation must define a map from its specified tensor
  product to the specified graded piece. When a source module has
  relations, their images must vanish in the target. The method checks
  these conditions and applies @TO checkStasheff@ to the available
  identities. A partial algebra is checked through its stored bounds.
 Example
  Q = QQ[x];
  M = coker matrix{{x}}
  N = complex(M,Base=>1);
  A = aInfAlg(Q,N,hashTable{},map(Q^1,M,0));
  B = aInfAlg(Q,N,hashTable{},map(Q^1,M,{{1_Q}}));
  f = aInfOperation(B,{1})
  (x*M_0,x*(f*M_0))
  (isWellDefined A,isWellDefined B)
 Text
  The zero differential on $M=Q/(x)$ descends. Sending the residue
  class of $1$ to $1\in Q$ would send its relation $x\cdot 1=0$ to
  $x\ne 0$, so the second candidate fails.
SeeAlso
 checkStasheff
 homotopyTransfer
///
