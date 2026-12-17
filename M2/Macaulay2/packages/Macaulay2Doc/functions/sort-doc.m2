--- status: TODO
--- author(s): 
--- notes: 

doc ///
  Key
    sort
  Headline
    sort a list or the columns of a matrix
  Description
    Text
      @TT "sort"@ puts the elements of a list, or the columns of a matrix, in
      ascending order; @TO rsort@ puts them in descending order.  Equal elements
      of a list keep their original order; see @TO [sort, Stable]@.
    Example
      sort {4, 2, 6, 3, 8, 2}
      sort({"bb", "a", "ccc", "dd"}, length)
  SeeAlso
    rsort
    symbol ?
  Subnodes
    (sort, List)
    (sort, Matrix)
    sortColumns
///
document { 
     Key => (sort,Matrix),
     Headline => "sort the columns of a matrix",
     Usage => "sort m",
     Inputs => {
	  "m" => "between free modules"
	  },
     Outputs => {
	  Matrix => {"with the same shape as ", TT "m", " whose columns
	  are sorted in increasing order"}
	  },
     PARA{},
     "The default order is to sort the columns in ascending degree first,
     and within each degree, first compare ring elements in the highest non-zero component, 
     breaking ties by going to the next lower component.  
     Zero is considered earlier in the order than other elements",
     EXAMPLE {
	  "R = ZZ/32003[a..d,MonomialOrder=>Lex];",
	  "m = matrix{{a*d, b^2, b^100, b^50*d^50, c^2*d}}",
	  "sort m"
	  },
     PARA{},
     "The two optional arguments can modify this default order.
     The value of ", TO DegreeOrder, " is considered first (Ascending,
	  Descending, or null), and after that the monomial (or ring) order
     is used to break ties, either ascending or descending, depending on the
     value of ", TO MonomialOrder, ".",
     PARA{},
     "To sort the columns of ", TT "m", " in descending monomial order:",
     EXAMPLE {
	  "options sort",
	  "sort(m, DegreeOrder=>null, MonomialOrder=>Descending)"
	  },
     SeeAlso => {sortColumns},
     Subnodes => {
	 TO [sort, MonomialOrder],
	 TO [sort, DegreeOrder],
	 TO Ascending,
	 TO Descending
         },
     }
doc ///
  Key
    (sort, List)
  Headline
    sort a list
  Usage
    sort L
  Inputs
    L:List
    Stable => Boolean
      whether equal elements keep their order in @TT "L"@
  Outputs
    :List
      the elements of @TT "L"@, in ascending order
  Description
    Text
      Elements are compared with @TO symbol ?@, so the order depends on the type
      of the elements, and you can install a method for @TO symbol ?@ to sort
      elements of a new type.  Numbers are compared by value, strings
      alphabetically (with strings of digits compared as numbers), and lists and
      sequences lexicographically.
    Example
      sort {3, 1/2, 2.5, 1}
      sort {"a11", "a1", "a2", "A11", "A1", "A2", "B2"}
      sort {{1, 2}, {2, 1}, {1, 1}, {1}}
    Text
      Polynomials are compared by their leading terms, using the monomial order
      of the ring.
    Example
      R = QQ[a..d, MonomialOrder => Lex];
      sort {a*d, b^100, c^3*d}
    Text
      Elements that are equal under @TO symbol ?@ keep their order in
      @TT "L"@; see @TO [sort, Stable]@ for what happens to incomparable
      elements.
      Sorting a list of length $n$ takes time proportional to $n \log n$.
      The options @TO [sort, DegreeOrder]@ and @TO [sort, MonomialOrder]@ are
      only used for matrices.
  Caveat
    If the list contains elements of different types, they are still sorted,
    but the order may not be what you expect.
  SeeAlso
    rsort
    symbol ?
  Subnodes
    [sort, Stable]
    (sort, List, Function)
///

doc ///
  Key
    (sort, List, Function)
  Headline
    sort a list by the values of a function
  Usage
    sort(L, f)
  Inputs
    L:List
    f:Function
      applied to each element of @TT "L"@
  Outputs
    :List
      the elements of @TT "L"@, ordered by the values of @TT "f"@
  Description
    Text
      The values @TT "f x"@ are compared with @TO symbol ?@.  Elements with the
      same value of @TT "f"@ keep their order in @TT "L"@, and @TT "f"@ is
      evaluated only once for each element.
    Example
      sort({"bb", "a", "ccc", "dd", "e"}, length)
      R = QQ[x, y];
      sort({x^2, y, x*y, 1_R, x}, degree)
    Text
      @TT "rsort(L, f)"@ orders the elements by decreasing value of @TT "f"@,
      still keeping elements with the same value in their original order.
    Example
      rsort({"bb", "a", "ccc", "dd", "e"}, length)
  SeeAlso
    (sort, List)
    rsort
///

doc ///
  Key
    Stable
    [sort, Stable]
    [rsort, Stable]
    [sortColumns, Stable]
  Headline
    keep equal elements in their original order
  Usage
    sort(L, Stable => false)
  Description
    Text
      By default, @TT "Stable => true"@, elements of @TT "L"@ that are equal
      under @TO symbol ?@ appear in the result in the same order as in
      @TT "L"@; a sort with this property is called stable.

      Incomparable elements also keep their order when @TO symbol ?@ behaves
      like a ranking, that is, when elements that are incomparable or equal to
      each other compare in the same way with every other element.  For
      example, sets are compared by inclusion, so sets that do not contain one
      another are incomparable.  Here the empty set is contained in each of the
      other sets, which are pairwise incomparable, so sorting moves the empty
      set to the front and leaves the other sets in their original order.
    Example
      L = {set{1,3}, set{0}, set{2}, set{}}
      sort L
      rsort L
    Text
      For a genuinely partial order, such as inclusion of sets in general, no
      sort can keep all incomparable elements in their original order, and the
      result need not respect every relation given by @TO symbol ?@.  Below,
      @TT "set{1}"@ is contained in @TT "set{1,2}"@, and the sort moves it to
      the front, ahead of sets such as @TT "set{3}"@ that it is incomparable
      with.
    Example
      L = {set{1,2}, set{3}, set{5}, set{6}, set{7}, set{1,4},
          set{1}, set{8}, set{9}, set{10}, set{11}}
      sort L
      set{1} ? set{3}
    Text
      Note that @TT "rsort L"@ keeps equal elements in their original order too,
      so it is not the same as reversing @TT "sort L"@.

      The default uses a merge sort.  With @TT "Stable => false"@, a quicksort
      is used instead: equal or incomparable elements may then come out in any
      order, which for long lists may differ from one call to the next.  Both
      take time proportional to $n \log n$ for a list of length $n$.  The merge
      sort usually makes fewer comparisons, and many fewer on lists that are
      already nearly in order; the quicksort can be faster on long lists with
      many repeated elements.

      The option is ignored when sorting the columns of a matrix.  It applies
      to @TO (sort, List, Function)@ too, where it concerns elements whose
      values under the function are equal.
  SeeAlso
    (sort, List)
    rsort
///
document { 
     Key => [sort, MonomialOrder],
     Headline => "specify Ascending or Descending monomial order",
     Usage => "sort(...,MonomialOrder=>x)",
     Inputs => {
	  "x" => Symbol => { "either ", TO "Ascending", " or ", TO "Descending"}
	  },
     Consequences => {
	  {"After the degree order has been considered, sort the columns of
	  the matrix in Ascending or Descending monomial order"}
	  },     
     Caveat => {"This option only works for sorting columns of a matrix, not
	  the elements of a list"},
     SeeAlso => {}
     }
document { 
     Key => [sort, DegreeOrder],
     Headline => "specify Ascending, Descending, or null",
     Usage => "sort(...,DegreeOrder=>x)",
     Inputs => {
	  "x" => Symbol => { "either ", TO "Ascending", ", ", TO "Descending", ", or ", TO null}
	  },
     Consequences => {
	  {"If ", TT "x", " is not null, first order the columns of the matrix
	  in ascending or descending degree (depending on ", TT "x", ").  If ",
	  TT "x", " is null, then only use the monomial order in the sort"}
	  },     
     Caveat => {"This option only works for sorting columns of a matrix, not
	  the elements of a list"},
     SeeAlso => {}
     }

document {
    Key => Ascending,
    Headline => "specify ascending order",
    TT "Ascending", " -- a symbol used as a value for optional
    arguments ", TO "DegreeOrder", " and ", TO "MonomialOrder", "."
}

document {
    Key => Descending,
    Headline => "specify descending order",
    TT "Descending", " -- a symbol used as a value for optional
    arguments ", TO "DegreeOrder", " and ", TO "MonomialOrder", "."
}
