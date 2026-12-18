--- status: moved December 2020
--- includes ++, directSum, isDirectSum, components, indices, IndexComponents

undocumented {
     (symbol ++,RingElement,ZZ),
     (symbol ++,ZZ,RingElement),
     (symbol ++,Matrix,ZZ),
     (symbol ++,ZZ,Matrix)
     }

document {
    Key => {
	isDirectSum,
       (isDirectSum, Module),
    },
     Headline => "whether something is a direct sum",
     "Works for modules, chain complexes, etc.
     The components of the sum can be recovered with ", TO "components", ".",
     EXAMPLE lines ///
     	  isDirectSum ZZ^6
	  F = ZZ^2 ++ ZZ^3
     	  isDirectSum F
	  components F
     ///
     }

document {
     Key => {
	  (symbol ++,Module,Module),
	  },
     Headline => "direct sum of modules",
     TT "M++N", " -- computes the direct sum of two modules (or coherent sheaves).",
     EXAMPLE {
	  "R = ZZ/101[a..c];",
      	  "image vars R ++ kernel vars R",
	  },
     PARA {
     	  "The projection and inclusion maps for direct sums can be obtained with the following methods."
	  },
     UL {
	  TO (symbol ^,Module,Array),
	  TO (symbol _,Module,Array)
	  },
     PARA{
     	  "The components can be recovered later with ", TO "components", " or with ", TO "formation", ".",
	  },
     SeeAlso => directSum}

document {
     Key => {
	  (symbol ++,Matrix,Matrix),
	  (symbol ++,RingElement,Matrix),
	  (symbol ++,Matrix,RingElement),
	  (symbol ++,RingElement,RingElement)
	  },
     Headline => "direct sum of maps",
     TT "f++g", " -- computes the direct sum of two maps between modules.",
     PARA{},
     "If an argument is a ring element or integer, it is promoted
     to a one by one matrix.",
     EXAMPLE {
	  "R = ZZ/101[a..c];",
      	  "vars R ++ transpose vars R",
      	  "oo^[1]",
      	  "a++b++c",
	  },
     "Selecting rows or columns of blocks:",
     UL {
	  TO (symbol ^,Matrix,Array),
	  TO (symbol _,Matrix,Array)
	  },
     SeeAlso => {directSum, (symbol |, Matrix, Matrix), (symbol ||, Matrix, Matrix)}}

document {
    Key => {
	directSum,
       (directSum, Module),
       (directSum, Matrix),
       (directSum, List),
       (directSum, Option),
       (directSum, Sequence),
       (symbol++, Option, Option)
    },
     Headline => "direct sum of modules or maps",
     TT "directSum(M,N,...)", " -- forms the direct sum of matrices or modules.",
     PARA{
     	  "The components can be recovered later with ", TO "components", " or with ", TO "formation", ".",
	  },
     PARA{},
     "Projection and inclusion maps for direct sums:",
     UL {
	  TO (symbol ^,Module,Array),
	  TO (symbol _,Module,Array),
	  TO (symbol ^,Matrix,List),
	  TO (symbol _,Matrix,List)
	  },
     PARA{},
     "It sometimes happens that the user has indices for the components of
     a direct sum preferable to the usual consecutive small integers.  In 
     this case the preferred indices can be specified with code
     like ", TT "directSum(a=>M,b=>N,...)", ", as in the following example.",
     EXAMPLE {
	  ///F = directSum(a=>ZZ^1, b=>ZZ^2, c=>ZZ^3)///,
	  ///F_[b]///,
	  ///F^[c]///,
	  },
     "Similar syntax works with ", TO "++", ".",
     EXAMPLE {
	  ///F = (a => ZZ^1) ++ (b => ZZ^2)///,
	  ///F_[b]///,
	  },
     SeeAlso => {"++", "indices", formation},
     Subnodes => {
	 TO isDirectSum,
	 TO components,
	 TO directSumWithLabels,
	 TO summandLabels,
	 TO relabelSummands,
	 TO tensorWithLabels,
     }}

document {
    Key => {
	components,
       (components, Module),
       (components, Matrix),
    },
     Headline => "list the components of a direct sum",
     TT "components x", " -- produces a list of the components of an element of a 
     free module.",
     BR{},
     TT "components M", " -- the list of components for a module ", TT "M", " which was
     formed as a direct sum, or ", TT "{M}", " if ", TT "M", " was not formed as a direct sum.
     Works also for matrices, chain complexes, etc.",
     SeeAlso => {"vector", "directSum", "++"},
     Subnodes => { TO indexComponents },
     }

doc ///
Key
 summandLabels
 (summandLabels,Module)
 isLabeledDirectSum
 (isLabeledDirectSum,Module)
 labeledComponents
 (labeledComponents,Module)
 summandsByLabel
 (summandsByLabel,Module)
Headline
 inspect the labels and components of a direct sum in basis order
Usage
 summandLabels M
 isLabeledDirectSum M
 labeledComponents M
 summandsByLabel M
Description
 Text
  A label names a whole summand. If $M=U\oplus V$, the label for $V$
  selects its inclusion $\iota_V:V\to M$ and projection $\pi_V:M\to V$,
  even if $U$ or $V$ has several generators.
 Example
  R = QQ[x];
  M = directSum("first" => R^2, "last" => R^{-1});
  isLabeledDirectSum M
  summandLabels M
  labeledComponents M
  (summandsByLabel M)#"last"
  M_["last"] * M^["last"]
 Text
  The labels give the basis order of $R^2\oplus R(-1)$, and looking up
  @TT "last"@ gives the rank-one summand $V=R(-1)$. The final matrix
  is $\iota_V\pi_V=\operatorname{diag}(0,0,1)$. It erases the first
  two coordinates and keeps the third. Thus one can project onto this
  internal-degree-one summand by name.
 Text
  An ordinary direct sum uses consecutive integer labels starting at
  zero. A module with no recorded decomposition has one component
  labeled @TT "null"@. Names attached to the factors of a tensor product
  do not give a direct sum decomposition. The hash table requires distinct labels.
SeeAlso
 indices
 directSum
///

doc ///
Key
 relabelSummands
 (relabelSummands,Module,Function)
 unlabelSummands
 (unlabelSummands,Module)
Headline
 change the labels of a module's direct summands
Usage
 relabelSummands(M,f)
 unlabelSummands M
Description
 Text
  If two decompositions use different names for the same summands,
  relabeling identifies the corresponding inclusions in the chosen
  bases. The function $f$ assigns a distinct new name to each summand
  in its original position. Removing the names restores positional indexing.
 Example
  M = directSum("x" => ZZ^2, "y" => ZZ^1);
  N = relabelSummands(M, k -> k | "1");
  P = unlabelSummands N;
  (summandLabels N, summandLabels P)
  N_["x1"]
  (entries N_["x1"] == entries M_["x"], entries P_[0] == entries M_["x"])
 Text
  The matrix includes $\mathbb Z^2$ into $\mathbb Z^3$ by
  $(a,b)\mapsto(a,b,0)$. The two equalities show that @TT "x"@ in $M$,
  @TT "x1"@ in $N$, and position $0$ in $P$ select this same inclusion.
SeeAlso
 summandLabels
///

doc ///
Key
 directSumWithLabels
 (directSumWithLabels,Module)
 (directSumWithLabels,List)
 (directSumWithLabels,Sequence)
Headline
 combine direct sums while preserving summand labels
Usage
 directSumWithLabels {M,N}
 directSumWithLabels(M,N)
Description
 Text
  Forming a direct sum gives an inclusion and a projection for each
  constituent. When the constituents already have labels, this command
  carries the labels into the combined module, so the corresponding maps
  can still be composed by name. The summands keep their basis order.
 Example
  M = directSum("left" => ZZ^2);
  N = directSum("right" => ZZ^1);
  P = directSumWithLabels(M,N);
  summandLabels P
  P_["right"]
  P^["left"] * P_["right"] == 0
 Text
  In $\mathbb Z^2\oplus\mathbb Z$, the right inclusion sends
  $1$ to $(0,0,1)$. The left projection takes the first two coordinates,
  so their composite vanishes. The labels must be distinct across the
  input modules whenever any input is explicitly labeled.
SeeAlso
 directSum
 summandLabels
///

doc ///
Key
 tensorWithLabels
 (tensorWithLabels,Ring,Module)
Headline
 retain a module's summand labels under base change
Usage
 tensorWithLabels(R,M)
Description
 Text
  Extension of scalars takes $M=U\oplus V$ over $S$ to
  $(R\otimes_S U)\oplus(R\otimes_S V)$ over $R$. Labels let one follow
  a particular summand even when its module structure changes under the
  ring map. If a summand has a recorded decomposition of its own,
  its inner labels survive as well.
 Example
  S = QQ[x]; R = S/(x^2);
  M = directSum("a" => S^1/ideal(S_0^2), "b" => S^{-1});
  N = tensorWithLabels(R,M);
  summandLabels N
  (isFreeModule prune (summandsByLabel M)#"a", isFreeModule prune (summandsByLabel N)#"a")
  N^["b"] * N_["b"] == id_(R^{-1})
 Text
  The summand named @TT "a"@ is $S/(x^2)$ over $S$. Its relation $x^2$
  vanishes over $R$, so its base change is free of rank one over $R$.
  This explains the pair @TT "(false, true)"@. The other summand becomes
  $R(-1)$. Including it in $N$ and projecting back gives the identity
  on $R(-1)$.
SeeAlso
 tensor
 summandLabels
///

-- TODO:
-- document { 
--      Key => (indices,HashTable),
--      Headline => "preferred indices of a direct sum",
--      Usage => "",
--      Inputs => {
-- 	  },
--      Outputs => {
-- 	  },
--      Consequences => {
-- 	  },     
--      "description",
--      EXAMPLE {
-- 	  },
--      Caveat => {},
--      SeeAlso => {"directSum", "components", "indexComponents"}
--      }

document {
     Key => indexComponents,
     Headline => "specify keys for components of a direct sum",
     TT "indexComponents", " -- a symbol used as a key in a direct sum
     under which to store a hash table in which to register preferred keys used
     to index the components of the direct sum.",
     PARA{},
     SeeAlso => {"directSum", "components", "indices"}}
