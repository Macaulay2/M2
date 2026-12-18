doc ///
Key
 HomotopyEquivalence
 (source,HomotopyEquivalence)
 (target,HomotopyEquivalence)
Headline
 a chain homotopy equivalence from the complex underlying an A-infinity structure
Description
 Text
  Let $C$ be the underlying complex of an $A_\infty$-algebra or module
  and $V$ another complex over the same ring. A homotopy equivalence
  consists of chain maps $p:C\to V$ and $i:V\to C$ and degree-one maps
  $h:C\to C$ and $k:V\to V$ satisfying
  $1_C-ip=d_Ch+hd_C$ and $1_V-pi=d_Vk+kd_V$.
  Consequently $p$ and $i$ induce mutually inverse maps on homology
  for a complete equivalence. The target only needs a differential.
 Text
  For example, give the positive part of a unital algebra over $Q=\mathbb{Q}[x]$
  two generators $e,t$ in homological degrees one and two, with
  $d(t)=e$ and with all products between positive-degree elements zero.
 Example
  Q = QQ[x]; F = Q^1;
  N = complex({F,F},Base=>1);
  A = aInfAlg(Q,N,hashTable{{2}=>id_F},map(F,F,0));
  E = minimizingEquivalence A
  source E
  target E
 Text
  The ranks $(1,1,1)$ become $(1,0,0)$. The differential pairs $t$
  with $e$ by an isomorphism, so their subcomplex contributes zero
  homology. The degree-zero copy of $Q$ survives.
 Text
  Use @TT "source E"@ and @TT "target E"@ to retrieve $C$ and $V$.
  The original typed structure is @TT "E#\"structure\""@. The keys
  @TT "\"p\""@, @TT "\"i\""@, @TT "\"h\""@ and @TT "\"k\""@
  hold the four maps. The keys @TT "\"sourceThrough\""@ and
  @TT "\"targetThrough\""@ give each side's last known degree, or
  @TT "infinity"@ for a complete complex.
SeeAlso
 homotopyEquivalence
 minimizingEquivalence
 checkHomotopyEquivalence
///

doc ///
Key
 homotopyEquivalence
 [homotopyEquivalence,Check]
 (homotopyEquivalence,AInfAlg,Complex,List,List)
 (homotopyEquivalence,SAInfAlg,Complex,List,List)
 (homotopyEquivalence,AInfMod,Complex,List,List)
 (homotopyEquivalence,SAInfMod,Complex,List,List)
Headline
 assemble an equivalence from two chain maps and their homotopies
Usage
 E = homotopyEquivalence(A,V,{p,i},{h,k})
Inputs
 A:{AInfAlg,SAInfAlg,AInfMod,SAInfMod}
  a typed algebra or module in either convention
 V:Complex
  a complex over the ground ring of $A$
 SourceLimit => ZZ
  the last source degree to use, subject to the bound inherited from $A$
 TargetLimit => ZZ
  the last known target degree if $V$ is a snapshot
 Check => Boolean
  verify the equivalence equations on construction, by default true
Outputs
 E:HomotopyEquivalence
Description
 Text
  Write $C$ for @TT "complex A"@. Give the degree-zero maps in the order
  $p:C\to V$, $i:V\to C$, and their degree-one homotopies in the order
  $h$ on $C$, $k$ on $V$. Use the homological degrees displayed by $C$,
  including when $A$ uses the shifted convention. The checker verifies
  maps of the underlying complexes of modules over the ground ring.
  If an internal grading also matters, check that the components preserve it.
 Text
  Here $C$ is $Q$ in degree zero together with a contractible pair
  $Q\xleftarrow{1}Q$ in degrees one and two. On the target replace
  the pair by $M\xleftarrow{1}M$ for $M=Q/(x)$. Both chain maps
  are the identity in degree zero and zero on the pairs.
 Example
  Q = QQ[x]; F = Q^1;
  M = coker matrix{{x}}
  A = aInfAlg(Q,complex({F,F},Base=>1),hashTable{{2}=>id_F},map(F,F,0));
  C = complex A;
  V = complex {map(F,M,0),id_M}
  p = map(V,C,j->if j==0 then id_F else map(V_j,C_j,0));
  i = map(C,V,j->if j==0 then id_F else map(C_j,V_j,0));
  h = map(C,C,hashTable{1=>id_F},Degree=>1);
  k = map(V,V,hashTable{1=>id_M},Degree=>1);
  E = homotopyEquivalence(A,V,{p,i},{h,k})
  ann (target E)_2
  (i*p == id_C, p*i == id_V, isWellDefined E)
 Text
  The annihilator $(x)$ records that $V_2$ is a torsion module. Both
  composites kill the positive-degree terms, accounting for the two
  false values. On each pair the homotopy sends the degree-one
  generator to its preimage under the differential. This proves both
  homotopy equations and explains the final true value.
 Text
  The source inherits the degree bound of $A$. By default $V$ is
  taken as a complete complex. Set @TO TargetLimit@ when $V$ displays
  only the beginning of a longer complex. Use @TO SourceLimit@ to specify
  a source cutoff. With @TT "Check => false"@ the constructor checks
  the form of the data and leaves the equations for inspection.
SeeAlso
 HomotopyEquivalence
 (isWellDefined,HomotopyEquivalence)
 checkHomotopyEquivalence
 TargetLimit
///

doc ///
Key
 (isWellDefined,HomotopyEquivalence)
Headline
 verify the chain and homotopy equations in the available degrees
Usage
 isWellDefined E
Inputs
 E:HomotopyEquivalence
Outputs
 :Boolean
Description
 Text
  This checks the endpoints and degrees of the maps, and that their
  components give homomorphisms on the modules as presented. Through the
  degree bounds of both complexes it checks $d_Vp=pd_C$, $d_C i=i d_V$,
  and each homotopy equation whose terms are known. A zero term on one
  side still leaves an equation to check on the other.
 Text
  For example, in the square-zero algebra on $e,t$ with $d(t)=e$,
  both homotopies can be checked through the genuine top degree two.
 Example
  Q = QQ[x]; F = Q^1; N = complex({F,F},Base=>1);
  A = aInfAlg(Q,N,hashTable{{2}=>id_F},map(F,F,0));
  E = minimizingEquivalence A;
  C = source E; h = E#"h";
  (C.dd_2,h_1)
  (h_1 * C.dd_2 == id_(C_2), isWellDefined E)
 Text
  The two one-entry matrices send $t$ to $e$ and $e$ back to $t$.
  The first equality says that $h(d(t))=t$. The missing third term of
  this bounded complex is zero, so $d_3h_2=0$ as well. Together these
  give $dh+hd=1-ip$ on $t$. The second value verifies every available
  equation. For a snapshot it can be true with a top homotopy equation
  still unresolved. Use @TO checkHomotopyEquivalence@ to inspect that degree.
  The Stasheff identities for the original operations can be checked with
  @TO checkStasheff@.
 Example
  V = target E; p = E#"p"; i = E#"i"; k = E#"k";
  bad = homotopyEquivalence(A,V,{p,i},{0*h,k},Check=>false);
  r = checkHomotopyEquivalence(bad,2);
  (isWellDefined bad, r#"sourceHomotopy")
 Text
  Replacing $h$ by zero leaves $t$ unaccounted for. The checker returns
  false. The matrix with entry $1$ is the degree-two residual, which
  sends $t$ to itself. Since $C_3=0$, no later term can supply it.
SeeAlso
 checkHomotopyEquivalence
 isNormalizedContraction
///

doc ///
Key
 checkHomotopyEquivalence
 (checkHomotopyEquivalence,HomotopyEquivalence,ZZ)
Headline
 inspect each chain and homotopy equation in one degree
Usage
 checkHomotopyEquivalence(E,j)
Inputs
 E:HomotopyEquivalence
 j:ZZ
  a homological degree
Outputs
 :HashTable
Description
 Text
  In degree $j$, the chain-map equations involve degrees $j-1$ and $j$.
  The source homotopy equation also involves the next degree since it reads
  $1_{C_j}-i_jp_j=d^C_{j+1}h_j+h_{j-1}d^C_j$.
  For the target interchange $C$ and $V$, interchange $i$ and $p$,
  and use $k$ in place of $h$.
 Text
  Take the DG algebra $D=Q[t]\otimes_Q\bigwedge_Q(e)$ over
  $Q=\mathbb{Q}[x]$, with $|e|=1$, $|t|=2$ and $d(t)=e$.
  Keep just degrees zero and one and map to $Q$ in degree zero.
 Example
  Q = QQ[x];
  D = freeDGAlgebra(Q,{{1,1},{2,1}},Variable=>{e,t}); U = underlyingAlgebra D;
  D = setDiff(D,{0_U,U_0},InitializeComplex=>false,InitializeDegreeZeroHomology=>false);
  A = aInfAlg(D,LengthLimit=>1); C = complex A; V = complex Q^1;
  p = map(V,C,j->if j==0 then id_(C_0) else map(V_j,C_j,0));
  i = map(C,V,j->if j==0 then id_(C_0) else map(C_j,V_j,0));
  h = map(C,C,0,Degree=>1); k = map(V,V,0,Degree=>1);
  E = homotopyEquivalence(A,V,{p,i},{h,k})
  checkHomotopyEquivalence(E,1)
 Text
  The entries for $p$ and $i$ are true because both differentials out
  of degree one are zero. The target homotopy also passes since $V_1=0$.
  The source entry names the missing maps. In the full DG algebra one
  could set $h(e)=t$, giving $d_2h_1(e)=e$. The snapshot ends before $t$.
 Text
  Each of @TT "\"p\""@, @TT "\"i\""@, @TT "\"sourceHomotopy\""@ and
  @TT "\"targetHomotopy\""@ has value @TT "true"@ when its equation holds.
  A nonzero matrix gives the residual. For a homotopy this is the identity
  minus the composite and both homotopy terms. A string identifies data
  needed beyond the cutoff. At a genuine top $d_{j+1}=0$ and the residual
  is computed. A request above either declared cutoff raises an error.
SeeAlso
 (isWellDefined,HomotopyEquivalence)
 TargetLimit
///

doc ///
Key
 isNormalizedContraction
 (isNormalizedContraction,HomotopyEquivalence)
Headline
 check the splitting and side conditions for a contraction
Usage
 isNormalizedContraction E
Inputs
 E:HomotopyEquivalence
Outputs
 :Boolean
Description
 Text
  A normalized contraction has $pi=1_V$, $k=0$, $hi=0$, $ph=0$
  and $h^2=0$ in addition to the homotopy equivalence equations.
  Thus $i$ identifies $V$ with a summand of $C$, and the homotopy
  contracts its complement. Take degree-one generators $s,e$ and a
  degree-two generator $t$ with $d(t)=e$. The positive-degree products
  are zero. Minimization keeps $s$ and cancels $e$ against $t$.
 Example
  Q = QQ[x]; F = Q^1; F1 = Q^2;
  d2 = map(F1,F,{{0_Q},{1_Q}})
  A = aInfAlg(Q,complex({F1,F},Base=>1),hashTable{{2}=>d2},map(F,F1,0));
  E = minimizingEquivalence A;
  p = E#"p"; i = E#"i"; h = E#"h"; V = target E;
  (p_1,i_1,h_1)
  (p*i == id_V, h*i == 0, p*h == 0, h*h == 0, isNormalizedContraction E)
 Text
  The projection row $(1,0)$ selects $s$ and the inclusion column sends
  it back to $s$. The homotopy row $(0,1)$ sends $e$ to $t$ and $s$
  to zero. It also vanishes on $Q$ and $t$. Thus $hi$, $ph$ and $h^2$ all vanish. The last
  true value also checks the equivalence itself and $k=0$.
 Text
  For a snapshot the checker tests each condition wherever its
  components are available. For example $p_ji_j=1_{V_j}$ can be tested at
  the cutoff, while $h^2$ on $C_j$ uses $h_{j+1}h_j$ and reaches $C_{j+2}$.
SeeAlso
 homotopyEquivalence
 minimizingEquivalence
///

doc (///
Key
 minimizingEquivalence
 (minimizingEquivalence,AInfAlg)
 (minimizingEquivalence,SAInfAlg)
 (minimizingEquivalence,AInfMod)
 (minimizingEquivalence,SAInfMod)
 (minimizingEquivalence,DGModule)
 (minimizingEquivalence,DGQuotientModule)
 [minimizingEquivalence,LengthLimit]
Headline
 construct a homotopy equivalence to a minimized complex
Usage
 E = minimizingEquivalence A
Inputs
 A:{AInfAlg,SAInfAlg,AInfMod,SAInfMod,DGModule,DGQuotientModule}
  an algebra or module whose displayed terms are graded free over the scalar ring
 LengthLimit => ZZ
  the last degree to include before minimizing
Outputs
 E:HomotopyEquivalence
Description
 Text
  A unit in a differential matrix can pair two generators in adjacent
  degrees to form a contractible summand. This command computes
  the projection onto a minimized complex, a chain map back, and
  homotopies from the two composites to the identities. It verifies
  the equations on the finite complex used for minimization. When the
  inclusion splits the projection, it constructs a normalized contracting
  homotopy on the kernel one degree at a time.
 Text
  Over a field, minimization chooses bases even if the terms have
  redundant presentations. The resulting differential is zero, and
  the equivalence identifies each term with homology in that degree.
  At a cutoff the top term represents the homology of the displayed
  complex. See @TO (baseChange,AInfAlg,RingMap)@ for a computation of
  the higher products on Tor.
 Text
  For a DG module, @TT "minimizingEquivalence(M,LengthLimit=>N)"@
  first applies @TO (aInfMod,DGModule)@ through degree $N$ and then
  minimizes that complex over $D_0$. A copy of $D$ generated in degree
  $s$ contributes its piece $D_{j-s}$ in module degree $j$.
  A module with nonfree pieces over $D_0$ can still be converted.
  For transfer along a supplied equivalence use @TO homotopyEquivalence@.
  A computed example with a nonzero ternary module action appears under
  @TO homotopyTransfer@.
 Text
  For a dual table $D$ from @TO dualAInfinityStructure@, use
  @TT "H = sAInfMod(D#\"algebra\",D)"@ and @TT "E = minimizingEquivalence H"@.
  Then @TT "homotopyTransfer E"@ equips the minimized dual with an
  action of the same opposite algebra. If the original graded free
  resolution was minimal, its dual is already minimal since transposing
  the differential preserves its entries.
 Text
  Take the DG algebra $Q[t]\otimes_Q\bigwedge_Q(e)$ over
  $Q=\mathbb{Q}[x]$ with $|e|=1$, $|t|=2$, $d(e)=0$ and $d(t)=e$.
  The differential sends $t^2$ to $2et$. Over $Q$ this gives a
  second pair that minimization can cancel.
 Example
  Q = QQ[x];
  D = freeDGAlgebra(Q,{{1,1},{2,1}},Variable=>{e,t}); U = underlyingAlgebra D;
  D = setDiff(D,{0_U,U_0},InitializeComplex=>false,InitializeDegreeZeroHomology=>false)
  A4 = aInfAlg(D,LengthLimit=>4);
  E4 = minimizingEquivalence A4
  C4 = source E4
  V4 = target E4
  (C4.dd_2,C4.dd_4)
  h = E4#"h";
  (h_1,h_3)
 Text
  Each source term has rank one. The differential matrices with entries
  $1$ and $2$ pair $t$ with $e$ and $t^2$ with $2et$. Only the
  degree-zero copy of $Q$ remains after cancellation. The homotopy
  matrices give $h(e)=t$ and $h(et)=t^2/2$.
 Example
  A3 = aInfAlg(D,LengthLimit=>3); E3 = minimizingEquivalence A3;
  target E3
  (rank V4_3, rank (target E3)_3)
 Text
  The ranks are zero and one. Restricting the degree-four minimization
  to degree three still gives zero in that degree. Minimizing the
  degree-three snapshot itself retains $et$, since the incoming
  differential from $t^2$ is unavailable. A minimized snapshot inherits
  its cutoff. Its top homology can change when the source is extended.
 Text
  Over the same $D$, place a free module generator $u$ in degree $-1$
  with $d(u)=0$. Through module degree one the terms are generated by
  $u,eu,tu$, respectively, and $d(tu)=eu$.
 Example
  M = freeDGModule(D,{{-1,0}})
  E = minimizingEquivalence(M,LengthLimit=>1);
  V = target E
  isWellDefined E
 Text
  The single free summand of $V$ is generated by $u$ in degree $-1$. The true value
  checks the chain maps and their homotopies in the available degrees.
  Here @TT "homotopyTransfer E"@ gives the action on $V$ over the
  original algebra. To minimize the acting algebra as well, pass its
  equivalence first in @TO (homotopyTransfer,HomotopyEquivalence,HomotopyEquivalence)@.
/// | (if DGAlgebras.Dictionary#?"taylorComplexDGA" then ///
 Text
  For a finite model, take the Taylor DG algebra of $(x^2,xy,y^2)$.
  Its eight basis elements correspond to the subsets of three vertices,
  so its top degree is three. The edge joining the vertices for
  $x^2$ and $y^2$ has label $x^2y^2$, the same label as the triangle.
 Example
  S = QQ[x,y];
  D = taylorComplexDGA {x^2,x*y,y^2};
  A = aInfAlg D; E = minimizingEquivalence A;
  C = source E
  C.dd_3
  V = target E
  (isNormalizedContraction E, (checkHomotopyEquivalence(E,3))#"sourceHomotopy")
 Text
  The ranks change from $(1,3,3,1)$ to $(1,3,2,0)$. The top
  differential has coefficient $-1$ on the edge joining the first and
  last vertices. This unit cancels the triangle and one degree-two
  summand. The first true value verifies the normalized contraction.
  The second verifies $h_2d_3=1$ on the triangle since $V_3=0$ and
  $C_4=0$ at the genuine top. See @TO (taylorComplexDGA,List)@ for
  the products and the full differential on this basis.
/// else "") | ///
SeeAlso
 (minimize,Complex)
 (contract,AInfAlg,ZZ,ZZ,ZZ)
 homotopyEquivalence
 checkHomotopyEquivalence
///)

doc ///
Key
 TargetLimit
 SourceLimit
 [homotopyEquivalence,TargetLimit]
 [homotopyEquivalence,SourceLimit]
Headline
 specify the last known degrees of a homotopy equivalence
Usage
 homotopyEquivalence(A,V,{p,i},{h,k},TargetLimit=>N)
 homotopyEquivalence(A,V,{p,i},{h,k},SourceLimit=>N)
Description
 Text
  A value of $N$ says that $V$ is known through degree $N$ and its
  continuation is unspecified. The default @TT "infinity"@ treats the
  given target complex as complete. The source bound comes from the
  typed algebra or module $A$. Setting @TT "SourceLimit => N"@ declares
  a source snapshot or narrows the range inherited from $A$. A larger
  limit cannot supply a missing component.
 Text
  To see the bounds act independently, take an exterior algebra on one
  closed generator in degree one. Compare its entire complex to a
  target known only through degree one, using identities in each
  displayed degree.
 Example
  Q = QQ[x]; F = Q^1;
  A = aInfAlg(Q,complex(F,Base=>1),hashTable{},map(F,F,0));
  C = complex A; z = map(C,C,0,Degree=>1);
  E = homotopyEquivalence(A,C,{id_C,id_C},{z,z},TargetLimit=>1)
  r = checkHomotopyEquivalence(E,1);
  (r#"sourceHomotopy", r#"targetHomotopy")
 Text
  Degree two of the source is zero, so its homotopy identity is verified
  at the genuine top. The target entry reports that the continuation
  $d^V_2k_1$ is unknown. The same displayed modules can therefore
  carry different information about the top equation.
SeeAlso
 checkHomotopyEquivalence
 HomotopyEquivalence
///
