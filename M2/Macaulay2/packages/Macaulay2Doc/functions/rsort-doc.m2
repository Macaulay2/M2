doc ///
  Key
    rsort
    (rsort, List)
    (rsort, Matrix)
    (rsort, List, Function)
  Headline
    sort a list or the columns of a matrix in descending order
  Usage
    rsort L
    rsort m
    rsort(L, f)
  Inputs
    L:List
    m:Matrix
    f:Function
  Outputs
    :
      the list @TT "L"@ or matrix @TT "m"@, sorted in descending order
  Description
    Text
      @TT "rsort"@ is like @TO sort@, but puts the elements or columns in
      descending order.  It takes the same options.
    Example
      rsort {4, 2, 6, 3, 8, 2}
      rsort({"bb", "a", "ccc", "dd", "e"}, length)
      R = QQ[a..d, MonomialOrder => Lex];
      m = matrix{{a*b, c*d, a*d^3, b^3*c, 1_R, c}}
      rsort m
      rsort(m, DegreeOrder => Ascending)
    Text
      For lists, @TT "rsort(L, Stable => true)"@ and @TT "rsort(L, f)"@ keep
      equal elements in their original order, so they are not the same as
      reversing the result of @TO sort@; see @TO [rsort, Stable]@.
  SeeAlso
    sort
    (sort, List)
    (sort, List, Function)
    (sort, Matrix)
  Subnodes
    [rsort, MonomialOrder]
    [rsort, DegreeOrder]
///

doc ///
  Key
    [rsort, MonomialOrder]
  Headline
    specify Ascending or Descending monomial order
  Description
    Text
      The meaning is the same as for @TO [sort, MonomialOrder]@.
///

doc ///
  Key
    [rsort, DegreeOrder]
  Headline
    specify Ascending, Descending, or null
  Description
    Text
      The meaning is the same as for @TO [sort, DegreeOrder]@.
///
