doc (///
Key
 (homotopyTransfer,HomotopyEquivalence,HomotopyEquivalence)
Headline
 transfer a module together with its acting algebra
Usage
 (B,N) = homotopyTransfer(EA,EM)
 (B,N) = homotopyTransfer(EA,EM,LengthLimit=>{a,m},TensorOrder=>{r,s})
Inputs
 EA:HomotopyEquivalence
  an equivalence from the underlying complex of the acting algebra
 EM:HomotopyEquivalence
  an equivalence from the underlying complex of its module, in the same convention
Outputs
 :Sequence
  the transferred algebra $B$ and the transferred module $N$ over $B$
Description
 Text
  Let $M$ be a left $A_\infty$-module over $A$. Transfer the algebra to
  the target $B$ of the first equivalence and the module to the target
  $N$ of the second. Write $i_A,i_M$ for the chain maps back to the
  sources, $h_A,h_M$ for the source homotopies, and $p_M$ for projection
  to $N$. For $a,b\in B$ and $c\in N$, put $\tilde a=i_A(a)$,
  $\tilde b=i_A(b)$ and $\tilde c=i_M(c)$. The binary action is
  $n_2^N(a,c)=p_M(\tilde a\cdot\tilde c)$.
 Text
  The trees for a module action have one module leaf, at the far right.
  Along the path from that leaf to the root use the original module
  actions and $h_M$. All branches attached to that path use the algebra
  operations and $h_A$. The signs and the general tree formula are given
  in @TO homotopyTransfer@. In ordinary homological degrees, for a DG
  algebra acting on a DG module, there are two ternary trees. Their sum is
  $$\begin{aligned}
  n_3^N(a,b,c)={}&p_M\bigl(h_A(\tilde a\tilde b)\cdot\tilde c\bigr)\\
  &+(-1)^{|a|+1}p_M\bigl(\tilde a\cdot h_M(\tilde b\cdot\tilde c)\bigr).
  \end{aligned}$$
/// | (if DGAlgebras.Dictionary#?"taylorComplexDGA" then ///
 Text
  Let $D$ be the Taylor DG algebra of $I=(x^2,xy,yz,zw,w^2)$ over
  $S=\mathbb Q[x,y,z,w]$. Write $e_J$ for the oriented face on the
  vertices in $J$, numbered from zero in the displayed generator order.
  Take $M=Du\oplus Dv$ with $|u|=0$, $|v|=1$, $d(u)=0$ and $d(v)=wu$.
  Thus $H_0(D)=S/I$ and $H_0(M)=S/(I,w)$. The lists in
  @TO freeDGModule@ give the homological and internal degrees of $u$ and $v$.
 Example
  S = QQ[x,y,z,w]; D = taylorComplexDGA {x^2,x*y,y*z,z*w,w^2};
  U = underlyingAlgebra D; M = freeDGModule(D,{{0,0},{1,1}});
  G = underlyingAlgebra M; M = setDiff(M,{0,sub(w,U)*G_0});
  differential M
 Text
  The two entries are the differentials of the free generators in order.
  The first is zero and the second is $w$ times the first generator $u$.
 Example
  A = aInfAlg D; F = aInfMod(A,M);
  EA = minimizingEquivalence A; EM = minimizingEquivalence F;
  (B,N) = homotopyTransfer(EA,EM);
  C = complex B
  V = complex N
  (isWellDefined B,isWellDefined N,checkStasheff(N,3))
 Text
  The algebra ranks are $(1,5,7,4,1)$ and the module ranks are
  $(1,6,12,11,5,1)$. In particular, $N_5$ has a single generator $g$,
  and $B$ ends in degree four. The first two truth values check the
  transferred structures, including the action of $B$ on $N$. The
  last checks the module identity in arity three.
 Text
  In $B_1$ take $a=e_0+e_2$ and $b=e_4$, writing the surviving vertices
  in the Taylor basis. The sixth basis vector of $N_1$ is $\bar v$,
  with boundary $w\bar u$. Use $c=n_2^N(a,\bar v)\in N_2$ as the
  module input. Then $n_3^N(a,b,c)$ has degree $1+1+2+1=5$.
 Example
  E = C_1; a = E_0+E_2; b = E_4; vbar = (V_1)_5;
  n = aInfOperation N; c = n_2(a,vbar);
  V.dd_1*vbar
  n_3(a,b,c)
 Text
  The column with entry $w$ is the boundary $w\bar u$. The column with
  entry $2$ means $n_3^N(a,b,c)=2g$. To see the two copies of $g$,
  lift the inputs and evaluate each tree in the original DG algebra
  and module. In these coordinates the lifts are $e_0+e_2$, $e_4$
  and $(e_0+e_2)v$.
 Example
  iA = EA#"i"; hA = EA#"h"; iM = EM#"i"; hM = EM#"h"; pM = EM#"p";
  ia = iA_1*a; ib = iA_1*b; ic = iM_2*c;
  prod = aInfOperation A; act = aInfOperation F;
  algEdge = hA_2*prod_2(ia,ib); modEdge = hM_3*act_2(ib,ic);
  faceLevels = D#"TaylorFaces";
  faceTerms = (labels,v) -> select(apply(labels,entries v,(J,s) -> (J,s)),t -> last t != 0);
  faceTerms(faceLevels#3,algEdge)
  labelsM = join(apply(faceLevels#4,J -> ("u",J)),apply(faceLevels#3,J -> ("v",J)));
  faceTerms(labelsM,modEdge)
 Text
  Each pair gives a face label and its nonzero coefficient. In module
  degree four the basis consists of four-vertex faces times $u$ followed
  by three-vertex faces times $v$. Thus the two outputs read
  $h_A(\tilde a\tilde b)=-e_{234}$ and
  $h_M(\tilde b\cdot\tilde c)=e_{234}v$. The products
  $(-e_{234})(e_0+e_2)v$ and $(e_0+e_2)e_{234}v$ are both $e_{0234}v$.
  The repeated vertex $2$ gives zero, and moving vertex $0$ past three
  vertices changes the sign.
 Example
  L = pM_5*act_2(algEdge,ic)
  H = pM_5*act_2(ia,modEdge)
  L+H == n_3(a,b,c)
 Text
  Both projections have coordinate $1$ in $N_5$. The two trees have
  the same overall sign since $|a|=1$, so their sum is $2g$.
 Text
  Repeat the calculation with the minimized algebra visible through one
  and the module through five. The original equivalences still supply
  the intermediate homotopies.
 Example
  (B1,N5) = homotopyTransfer(EA,EM,LengthLimit=>{1,5});
  C1 = complex B1; V5 = complex N5; E1 = C1_1; n = aInfOperation N5;
  a = E1_0+E1_2; b = E1_4; c = n_2(a,(V5_1)_5);
  (max C1,max V5)
  n_3(a,b,c)
 Text
  The pair $(1,5)$ gives the two cutoffs. The column with entry $2$
  recovers the same ternary value in degree five. Its two algebra inputs lie in the displayed degree-one
  piece. Their binary product in $B$ lands in degree two, which this
  algebra snapshot omits.
/// else ///
 Example
  Q = QQ[x,y]; D = koszulComplexDGA {x,y};
  A = aInfAlg D; F = aInfMod(A,freeDGModule(D,{0}));
  (B,N) = homotopyTransfer(minimizingEquivalence A,minimizingEquivalence F);
  e = (complex B)_1; v = ((complex N)_0)_0; n = aInfOperation N;
  n_2(e_0,v)
  (isWellDefined B,isWellDefined N)
 Text
  This Koszul complex is already minimal. Acting on the degree-zero
  module generator by the first exterior generator gives the first
  degree-one generator of the regular module, with coordinates $(1,0)$.
  The two truth values verify
  the algebra and its module structure.
///) | ///
 Text
  @TT "LengthLimit => {a,m}"@ gives the last ordinary algebra and
  module degrees. @TT "TensorOrder => {r,s}"@ gives the largest requested
  algebra and module arities. A single integer applies to both. The defaults
  use the available source data. A module may start in negative degree.
 Text
  A cutoff in the source equivalence affects what can be computed. On
  $n_k(a_1,\ldots,a_{k-1},v)$, an algebra homotopy can reach source
  degree $|a_1|+\cdots+|a_{k-1}|+k-2$. This degree can lie above the
  genuine top of the minimized algebra even when the action is nonzero.
  If the source window omits the required data, requesting the action
  raises an error. A computed action can also occur in an identity that
  needs an omitted algebra product. @TO checkStasheff@ and
  @TO (isWellDefined,AInfMod)@ check the identities supported by both
  windows. The method checks both returned structures before returning them.
SeeAlso
 minimizingEquivalence
 (aInfMod,DGModule)
 (aInfOperation,AInfMod)
 (homotopyTransfer,HomotopyEquivalence)
///)
