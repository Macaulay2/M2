doc ///
Key
 (aInfOperation,AInfAlg)
 AInfOperations
 (symbol _,AInfOperations,ZZ)
Headline
 evaluate a higher product on homogeneous elements
Usage
 m = aInfOperation A
 m_3(a,b,c)
Inputs
 A:AInfAlg
Outputs
 m:AInfOperations
Description
 Text
  Write @TT "m = aInfOperation A"@ to use the operations of $A$ as functions.
  If $a\in A_i$, $b\in A_j$, and $c\in A_k$, then @TT "m_3(a,b,c)"@
  computes $m_3(a,b,c)\in A_{i+j+k+1}$. The parent module of each
  vector determines its homological degree. Take the vectors from the
  terms of @TT "complex A"@. The subscript selects the arity, so
  @TT "m_1(a)"@ gives the differential and @TT "m_2(a,b)"@ the product.
 Text
  Here is a small algebra where the order and the degrees of the inputs
  both matter. Take a copy of $Q=\mathbb Q[w]$ in each degree from zero
  through seven. Give it zero differential and prescribe a single
  nonzero higher product on positive-degree elements, sending the generators
  in degrees $(1,2,3)$ to the generator in degree seven.
 Example
  Q = QQ[w]; F = Q^1;
  ops = hashTable{{1,2,3} => map(F,F**F**F,1)};
  A = aInfAlg(Q,complex(toList(7:F),Base=>1),ops,map(F,F,0));
  V = complex A; m = aInfOperation A;
  a = (V_1)_0; b = (V_2)_0; c = (V_3)_0;
  (m_3(a,b,c), m_3(c,b,a))
  m_2(w,m_3(a,b,c))
  isWellDefined A
 Text
  The two vectors have coordinates $1$ and $0$ in $A_7$. Thus
  $m_3(a,b,c)=e_7$, while reversing the arguments selects the zero
  component on $A_3\otimes A_2\otimes A_1$. The next vector is $w e_7$,
  since the scalar $w$ acts in degree zero. The final check verifies
  the Stasheff identities. On positive-degree inputs every composite
  of two ternary products vanishes because the output degree seven
  never occurs among the input degrees $(1,2,3)$.
 Text
  More generally, @TT "m_n"@ takes $n$ homogeneous inputs and returns a
  vector in degree $i_1+\cdots+i_n+n-2$. Linear combinations within one
  term are valid inputs. A vector obtained outside the underlying complex
  can have several possible degrees. Here the original @TT "F_0"@ could
  stand for any of the seven positive-degree generators. Write
  @TT "i => v"@ to specify which occurrence of an ambiguous vector to use.
 Example
  m_3(1=>F_0,2=>F_0,3=>F_0)
 Text
  The three degree tags select $a,b,c$ from the three copies of $F$,
  giving the same generator $e_7$. On a truncated algebra the inputs
  and output must lie within the known
  degree range, and the operation must be available at the requested arity.
  A request beyond either bound raises the same error as the
  @TO (aInfOperation,AInfAlg,List)@ matrix form. For a worked example where
  cancelling a pair changes the ternary and fourth products, see
  @TO (contract,AInfAlg,ZZ,ZZ,ZZ)@.
SeeAlso
 (aInfOperation,AInfAlg,List)
 homotopyTransfer
///
