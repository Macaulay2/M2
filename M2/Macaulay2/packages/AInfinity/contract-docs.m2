doc ///
Key
 (contract,AInfAlg,ZZ,ZZ,ZZ)
 (contract,SAInfAlg,ZZ,ZZ,ZZ)
 (contract,AInfMod,ZZ,ZZ,ZZ)
 (contract,SAInfMod,ZZ,ZZ,ZZ)
Headline
 cancel a specified pair of basis elements and return its chain homotopy equivalence
Usage
 E = contract(A,i,j,n)
Inputs
 A:{AInfAlg,SAInfAlg,AInfMod,SAInfMod}
 i:ZZ
  zero-based column index in degree $n$
 j:ZZ
  zero-based row index in degree $n-1$
 n:ZZ
  homological degree in the displayed complex @TT "complex A"@
Outputs
 E:HomotopyEquivalence
Description
 Text
  Write $C$ for the underlying complex, $e_i$ for the chosen basis
  element of $C_n$, and $f_j$ for the one in $C_{n-1}$. The coefficient
  $u$ of $f_j$ in $d_n(e_i)$ must be a unit of the ground ring.
  The two indicated modules must be free. In Macaulay2 the selected
  entry is @TT "C.dd_n_(j,i)"@. The homotopy sends $f_j$ to
  $u^{-1}e_i$ and the other basis elements to zero.
 Text
  The remaining indices keep their relative order. After permuting the
  selected row and column to the front, write the differential as
  $\begin{pmatrix}u&r\\ c&D\end{pmatrix}$. The new differential in
  that degree is $D-cu^{-1}r$. This correction accounts for every
  other nonzero entry in the pivot row and column.
 Example
  Q = QQ[w]; F = Q^2;
  d2 = map(F,F,{{2,3},{5,7}})
  A = aInfAlg(Q,complex({F,F},Base=>1),hashTable{{2}=>d2},map(Q^1,F,0));
  E = contract(A,0,0,2)
  V = target E
  V.dd_2
  (E#"h")_1
  (isWellDefined E,isNormalizedContraction E)
 Text
  The pivot is the upper-left entry $2$ of the input matrix. Its row
  and column disappear, leaving one generator in each of degrees one
  and two. The remaining differential is $7-5(1/2)3=-1/2$.
  The homotopy sends the first degree-one basis vector to half the
  first degree-two basis vector. The two true values verify the chain homotopy
  equations and the side conditions for a normalized contraction.
  The remaining unit can be selected in a second call.
 Text
  For an algebra, call @TO homotopyTransfer@ on the returned equivalence
  to compute the products on its target. For example, start with one
  basis element $a,x,u,y,v,z$ in each of degrees one through six,
  respectively. Set $d(u)=x$, $d(v)=y$, $a^2=x$, $ua=y$, $va=z$,
  $m_3(a,a,a)=y$ and $m_3(u,a,a)=z$. All other products on positive
  inputs vanish. In each occupied degree the basis index is zero.
 Example
  F = Q^1; mu2 = map(F,F**F,1); mu3 = map(F,F**F**F,1);
  ops = hashTable{{3}=>id_F,{5}=>id_F,{1,1}=>mu2,{3,1}=>mu2,{5,1}=>mu2,{1,1,1}=>mu3,{3,1,1}=>mu3};
  A = aInfAlg(Q,complex(toList(6:F),Base=>1),ops,map(F,F,0));
  C = complex A
  a = (C_1)_0; m = aInfOperation A;
  m_3(a,a,a)
 Text
  The input has one generator in each degree from zero through six.
  The scalar $1$ in the column gives the coefficient of $y$ in
  $m_3(a,a,a)$. Cancel the pair $u\mapsto x$ and evaluate the
  transferred operations on the surviving generator $a$.
 Example
  E1 = contract(A,0,0,3); B = homotopyTransfer E1;
  V = complex B
  a = (V_1)_0; m = aInfOperation B;
  (m_3(a,a,a),m_4(a,a,a,a),isWellDefined B)
 Text
  Degrees two and three have become zero. The ternary product is
  now $2y$. One copy of $y$ comes from the original ternary product
  and one from $h_2(a^2)a=ua$. The fourth product is $-z$.
  Next cancel $v\mapsto y$ in degrees five and four.
 Example
  E2 = contract(B,0,0,5); Z = homotopyTransfer E2;
  W = complex Z
  a = (W_1)_0; m = aInfOperation Z;
  (m_4(a,a,a,a),isWellDefined Z)
 Text
  Only the unit, $a$ and $z$ remain. The second cancellation gives a
  further contribution of $-2z$ to the fourth product. The final
  value is $-3z$ in degree six.
  Both well-definedness checks verify the Stasheff identities for the
  entire transferred algebra at that step.
 Text
  At each step read indices from the current complex. Passing from
  @TO AInfAlg@ to @TO SAInfAlg@ raises the displayed algebra degrees by one.
  The equivalence inherits any degree cutoff from $A$. Cancelling
  the degree-zero scalar summand gives a chain equivalence whose
  target lacks the unit required by the algebra transfer.
  For a module, contracting a pair and calling @TT "homotopyTransfer E"@
  transfers its actions over the original algebra. To change both complexes,
  use @TO (homotopyTransfer,HomotopyEquivalence,HomotopyEquivalence)@.
SeeAlso
 HomotopyEquivalence
 minimizingEquivalence
 homotopyTransfer
 isNormalizedContraction
///
