doc (///
Key
 (baseChange,AInfAlg,RingMap)
 (baseChange,AInfAlg,Ring)
 (baseChange,SAInfAlg,RingMap)
 (baseChange,SAInfAlg,Ring)
 (baseChange,AInfMod,RingMap)
 (baseChange,AInfMod,Ring)
 (baseChange,SAInfMod,RingMap)
 (baseChange,SAInfMod,Ring)
 (symbol **,AInfAlg,Ring)
 (symbol **,Ring,AInfAlg)
 (symbol **,SAInfAlg,Ring)
 (symbol **,Ring,SAInfAlg)
 (symbol **,AInfMod,Ring)
 (symbol **,Ring,AInfMod)
 (symbol **,SAInfMod,Ring)
 (symbol **,Ring,SAInfMod)
 (symbol **,AInfAlg,RingMap)
 (symbol **,RingMap,AInfAlg)
 (symbol **,SAInfAlg,RingMap)
 (symbol **,RingMap,SAInfAlg)
 (symbol **,AInfMod,RingMap)
 (symbol **,RingMap,AInfMod)
 (symbol **,SAInfMod,RingMap)
 (symbol **,RingMap,SAInfMod)
Headline
 extend scalars on an A-infinity algebra or module
Usage
 B = A ** T
 B = baseChange(A,phi)
Inputs
 A:{AInfAlg,SAInfAlg,AInfMod,SAInfMod}
  an algebra or module over the coefficient ring $S$
 phi:RingMap
  a map from $S$ to the target ring $T$
Outputs
 B:{AInfAlg,SAInfAlg,AInfMod,SAInfMod}
  the scalar extension, in the same grading convention as the input
Description
 Text
  A ring map $\varphi:S\to T$ gives the graded module $T\otimes_S A$
  the operations $1\otimes m_r$, including its differential $1\otimes m_1$.
  For an $A_\infty$-module $F$ over $A$, the same construction gives
  $T\otimes_S F$ an action of $T\otimes_S A$. Tensoring the presentations
  of the terms retains the effect of relations under specialization.
  The homological and arity cutoffs are inherited from the input.
 Text
  @TT "A ** T"@ uses @TT "map(T,S)"@. To specify the images of the
  variables, use @TT "A ** phi"@ or @TT "baseChange(A,phi)"@.
  For a polynomial ring over $k$, sending the variables to zero gives
  the residue field at the origin.
/// | (if DGAlgebras.Dictionary#?"taylorComplexDGA" then ///
 Text
  Take Avramov's ideal $I=(x^2,xy,yz,zw,w^2)$ in $S=\mathbb Q[x,y,z,w]$.
  Its Taylor DG algebra $D$ is an $S$-free resolution of $S/I$, so the
  homology of $D\otimes_S k$ is $\operatorname{Tor}^S_*(S/I,k)$.
 Example
  S = QQ[x,y,z,w]; D = taylorComplexDGA {x^2,x*y,y*z,z*w,w^2};
  A = aInfAlg D;
  K = A ** QQ;
  (ring complex K, (complex K).dd == 0)
  H = homotopyTransfer minimizingEquivalence K;
  V = complex H
  V.dd == 0
 Text
  The first pair shows that the Taylor differential still has a nonzero
  entry over $\mathbb Q$. Minimization over a field splits off the pairs
  on which the differential is an isomorphism. The remaining complex has
  zero differential, and its dimensions $1,5,7,4,1$ are the dimensions
  of the five Tor groups in increasing homological degree.
 Example
  U = V_1; m = aInfOperation H;
  m_2(U_0,U_4)
  m_3(U_0,U_2,U_4)
  isWellDefined H
 Text
  The binary product is the third basis vector of $H_2$. The ternary
  product is minus the unique basis vector of $H_4$. Thus the transferred
  structure records a nonzero higher operation even though the binary
  product on homology is associative. The final check verifies the
  Stasheff identities. The displayed coordinates use this contraction
  and this choice of basis.
/// else ///
 Text
  For the Koszul resolution of $k=\mathbb Q$ over $S=\mathbb Q[x,y]$,
  both generators have zero boundary after passing to the residue field.
 Example
  S = QQ[x,y]; A = aInfAlg koszulComplexDGA {x,y};
  K = A ** QQ; H = homotopyTransfer minimizingEquivalence K;
  V = complex H
  U = V_1; m = aInfOperation H;
  (V.dd == 0, m_2(U_0,U_1) != 0, isWellDefined H)
 Text
  The dimensions $1,2,1$ and the nonzero product of the two degree-one
  classes give the exterior algebra $\operatorname{Tor}^S_*(k,k)$.
///) | ///
 Text
  On a snapshot ending in degree $N$, the incoming differential from
  degree $N+1$ can change the homology in degree $N$. Minimization and
  transfer retain that cutoff.
SeeAlso
 (symbol **,AInfAlg,Module)
 minimizingEquivalence
 homotopyTransfer
///)

doc ///
Key
 (symbol **,AInfAlg,Module)
 (symbol **,Module,AInfAlg)
 (symbol **,SAInfAlg,Module)
 (symbol **,Module,SAInfAlg)
 (symbol **,AInfMod,Module)
 (symbol **,Module,AInfMod)
 (symbol **,SAInfMod,Module)
 (symbol **,Module,SAInfMod)
Headline
 tensor an A-infinity algebra or module with a coefficient module
Usage
 F = A ** N
 G = F ** N
Inputs
 A:{AInfAlg,SAInfAlg,AInfMod,SAInfMod}
  a typed algebra or module over $S$
 N:Module
  a module over the coefficient ring $S$, placed in homological degree zero
Outputs
 :{AInfMod,SAInfMod}
  a left module over the original algebra
Description
 Text
  For an $A_\infty$-module $F$ over $A$, the action on $F\otimes_S N$ is
  $$n_r(a_1,\ldots,a_{r-1},v\otimes u)
  =n_r^F(a_1,\ldots,a_{r-1},v)\otimes u.$$
  Supplying an algebra $A$ uses its action on itself. Internal degrees
  and relations of $N$ enter the tensor product in every term.
 Text
  Take the Koszul algebra on $x,y$ and the coefficient module $N=S/(x)$.
  Let $u$ denote the generator in module degree zero.
 Example
  S = QQ[x,y]; A = aInfAlg koszulComplexDGA {x,y};
  N = S^1/ideal x;
  F = A ** N; V = complex F; u = (V_0)_0;
  e = (complex A)_1; n = aInfOperation F;
  eu = n_2(e_0,u); fu = n_2(e_1,u);
  (V.dd_1*eu, V.dd_1*fu)
  n_2(e_0,fu)
  (V.dd_1*fu == y*u, isWellDefined F)
 Text
  The boundaries of $e_x u$ and $e_y u$ are $0$ and $yu$, since $x$
  annihilates $u$. Acting by $e_x$ on $e_y u$ gives the generator
  $(e_x\wedge e_y)u$ in degree two. The final pair checks the second
  boundary and the module identities.
 Example
  K = F ** QQ;
  (ring complex K, (complex K).dd == 0, isWellDefined K)
 Text
  Extending scalars once more, now to the field, also kills $y$.
  The resulting module has zero differential and carries an action
  of the exterior algebra $A\otimes_S\mathbb Q$.
SeeAlso
 (baseChange,AInfAlg,RingMap)
 (aInfOperation,AInfMod)
///
