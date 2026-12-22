doc ///
  Key
    parse
  Headline
    get a concrete syntax tree of Macaulay2 code
  Usage
    parse s
  Inputs
    s:{String,File} -- Macaulay2 code, or an input file containing it
  Outputs
    :List
  Description
    Text
      This function parses a string or an input file @VAR "s"@ containing
      Macaulay2 code, reading its statements as the interpreter would, and
      returns a list representing the corresponding concrete syntax tree.
      Each element of the list corresponds a statement.  Except for very simple
      code, they will have a nested structure.  The first element is a tag
      representing the type of node, later elements are its children, and the
      last element is its location, a @TO FilePosition@.

      Consider the following:
    Example
      parse "2 + 3"
    Text
      We see that this is a @CODE "Binary"@ node with three children: the
      left hand side, the operator, and the right hand side.  All three
      are @CODE "Token"@ nodes.

      The next example shows how Macaulay2 deals with the
      @wikipedia "danging else"@ problem:
    Example
      parse "if a then if b then s1 else s2"
  SeeAlso
    pseudocode
    disassemble
///
