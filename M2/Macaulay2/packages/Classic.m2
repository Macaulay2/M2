-- -*- coding: utf-8 -*-
newPackage ( "Classic",
     Authors => {
	  { Name => "Daniel R. Grayson", HomePage => "https://www.graysonfamily.org/dan/" }
	  },
     Date => "June, 2006",
     Version => "1.0",
     Headline => "a classic Macaulay parser",
     Keywords => {"System"},
     PackageImports => {"Parsing"}
     )

-- the following comment is needed:
-- start --
export "poly"
symbolP = (x -> (
	  if not isGlobalSymbol x then error("symbol ",x," undefined");
 	  getGlobalSymbol x)) % letterParser
seqP = (comma, parser) -> prepend % parser @ * (last % comma @ parser)
variableP = value % symbolP
intP = NNParser | variableP
subscriptP = ((lb,x,rb) -> x) % andP( "[", unsequence % seqP_"," intP, "]" )
ringVariableP = ((x,n) -> value if n === nil then x else x_n) % 
                symbolP @ optP subscriptP
numberP = ZZParser | QQParser
powerP = ((x,n) -> if n === nil then x else x^n) % 
         (futureParser parenExprP | ringVariableP) @ optP NNParser
monomialP = times @@ deepSplice % 
            optionalSignParser @ (numberP @ *powerP | +powerP )
polyP = plus @@ deepSplice % +monomialP | terminalParser 0
parenExprP = ((l,x,r) -> x) % andP("(", futureParser parenExprP | polyP, ")")
listPolyP = toList % seqP_"," polyP
arrayPolyP = toList % seqP_";" listPolyP
poly = method()
polyParser = polyP : nonspaceAnalyzer
poly String :=  RingElement => x -> polyParser x
idealParser = ideal % listPolyP : nonspaceAnalyzer
ideal String := Ideal => x -> idealParser x
monomialIdealParser = monomialIdeal % listPolyP : nonspaceAnalyzer
monomialIdeal String := MonomialIdeal => x -> monomialIdealParser x
matrix String := Matrix => 
                 opts -> matrix_opts % arrayPolyP : nonspaceAnalyzer
-- end --
-- the preceding comment is needed:

beginDocumentation()

sourcecode = (() -> (
	  l := lines get currentFileName;
	  i := position(l, match_"^-- start --");
	  j := position(l, match_"^-- end --");
	  stack take(l, {i+1,j-1})
	  )) ()

document {
     Key => Classic,
     Headline => "a parser for classic Macaulay syntax",
     PARA "This package provides a parser for polynomials in the classic Macaulay format.  Some users prefer it, for ease and speed of typing
	  polynomials, ideals, and matrices.",
     PARA "Only ring variables that are single letters, or single letters indexed by a sequence of numbers can be handled with this parser.",
     PARA "The rules for creating polynomials using the classic parser include:",
     UL {
	  LI "Spaces, tabs, and newline characters are completely ignored.",
	  LI "A variable is either (1) a single letter, (2) a subscripted variable, or (3) a polynomial enclosed in parentheses.",
	  LI { "Subscripted variables, e.g., ", TT "y_(1,1)", ", are written using brackets, as in ", TT "y[1,1]", ".  
	       Instead of explicit numbers for subscripted variables, Macaulay2 user variables that have an integer value may be used."},
	  LI { "Coefficients are either integers or rational numbers, starting with a + or - (which may be omitted for the first monomial).  Over finite
	       fields, the division is performed in that field."},
	  LI { "A monomial is written without symbols for multiplication or exponentiation,
	       where the (optional) coefficient comes first."},
	  LI "A polynomial is a collection of monomials one after the other.",
 	  LI "Parenthesized subexpressions are allowed.",
	  LI "Except for indices for subscripted variables, integers must be explicitly given.",
     	  LI {"All of the variables used must already belong to a specific ring.  If in doubt, 
     	       first type ", TT "use R", " to ensure that all the symbols of ", TT "R", " are in use."}
	  },
     PARA { "The source code for this parser is relatively short, since it is based on the package ", TO "Parsing", ".  Here it is." },
     TABLE { "class" => "examples",  TR TD PRE sourcecode },
     Subnodes => {
	  TO (poly,String),
	  TO (ideal,String),
	  TO (matrix,String)
	  }
     }

document { 
     Key => {(poly,String),poly},
     Headline => "make a polynomial using classic Macaulay syntax",
     Usage => "poly s",
     Inputs => { "s" },
     Outputs => { RingElement => { "created from ", TT "s", " using classic Macaulay syntax, as described in ", TO "Classic" } },
     EXAMPLE lines ///
	  R = ZZ/32003[a..d,x_1..x_4,y_(1,1)..y_(2,2)];
	  poly "a2b-3ab-1"
	  poly "a2y[1,1]3-3ab-1"
	  poly "(a+b)(a+2c)"
	  poly "(a+b+c)3-1"
	  poly "3/4a2b-3ab-1"
	  poly "a5+5a4b+10a3b2+10a2b3+5ab4+b5-10a4c-40a3bc-60a2b2c-40ab3c-10b4c"
	  poly "(a+(c+y[1,1])2)2-1"
     ///,
     SeeAlso => {(ideal,String),(matrix,String)}
     }

document { 
     Key => (ideal,String),
     Headline => "make an ideal using classic Macaulay syntax",
     Usage => "ideal s",
     Inputs => {
	  "s" => "in the form: \"f1,f2,...,fr\""
	  },
     Outputs => {
	  Ideal
	  },
     PARA {
	  "Creates an ideal using an abbreviated format. Each polynomial has the form described in ", TO Classic, ".  The polynomials are separated by commas.
     	  Spaces and newline characters are ignored."
	  },
     EXAMPLE lines ///
	  R = ZZ/32003[a..d,x_1..x_4];
	  I = ideal "a+b2-1,(a+b)(c+d),x[1]-x[2]3"
     ///,
     SeeAlso => {(poly,String), (matrix,String)}
     }

document { 
     Key => (monomialIdeal,String),
     Headline => "make a monomial ideal using classic Macaulay syntax",
     Usage => "monomialIdeal s",
     Inputs => {
	  "s" => "in the form: \"f1,f2,...,fr\""
	  },
     Outputs => { MonomialIdeal },
     PARA {
	  "Creates a monomial ideal using an abbreviated format.  Each polynomial has the form described in ", TO Classic, ".  The polynomials are separated by commas.
     	  Spaces and newline characters are ignored."
	  },
     EXAMPLE lines ///
	  R = ZZ[a..e];
	  I = monomialIdeal "abc,bcd,cde11"
     ///,
     SeeAlso => {(poly,String), (matrix,String)}
     }

document { 
     Key => (matrix,String),
     Headline => "make a matrix using classic Macaulay syntax",
     Usage => "matrix s",
     Inputs => { "s" => { "in the form: ", TT "\"f1,f2,...,fr;g1,...,gr;...;h1,...,hr\"" } },
     Outputs => { Matrix },
     "Creates a matrix using an abbreviated format. Each polynomial has the form described in ", TO Classic, ".  The rows of the matrix are separated by semicolons, and
     within each row, the polynomials are separated by commas.  Any entry that is missing is assumed to be 0. Spaces and newline characters are ignored. ",
     EXAMPLE lines ///
	  R = ZZ/32003[a..d,x_1..x_4];
	  N = matrix "a,b,c,d;x[1],x[2],x[3],x[4]"
	  M = matrix "ad-2c3,(a-b)2+1,ab;,abc-1,"
     ///,
     SeeAlso => {(poly,String), (ideal,String)}
     }

TEST ///
     R = QQ[x,y,z]
     assert (poly "x2y3-11z+1" == x^2 * y^3 - 11*z + 1)
     assert (ideal "x2,y3-1,z+3" == ideal (x^2, y^3-1, z+3))
     assert (monomialIdeal "x2,yz2" == monomialIdeal (x^2, y*z^2))
     assert (matrix "x,11y,z;x2,y-1,z5" == matrix {{x,11*y,z},{x^2,y-1,z^5}})
///
TEST ///
	R=QQ[x,y,z]
	assert (poly " "== 0)
	assert (poly "3x+2()"==3*x)
///
TEST ///
     R = ZZ/32003[a..d,x_1..x_4,y_(1,1)..y_(2,2)];
     F = time poly"a5+5a4b+10a3b2+10a2b3+5ab4+b5+5a4x[1]+20a3bx[1]
       +30a2b2x[1]+20ab3x[1]+5b4x[1]+10a3x[1]2+30a2bx[1]2
       +30ab2x[1]2+10b3x[1]2+10a2x[1]3+20abx[1]3+10b2x[1]3
       +5ax[1]4+5bx[1]4+x[1]5+5a4y[1,1]+20a3by[1,1]
       +30a2b2y[1,1]+20ab3y[1,1]+5b4y[1,1]+20a3x[1]y[1,1]
       +60a2bx[1]y[1,1]+60ab2x[1]y[1,1]+20b3x[1]y[1,1]
       +30a2x[1]2y[1,1]+60abx[1]2y[1,1]+30b2x[1]2y[1,1]
       +20ax[1]3y[1,1]+20bx[1]3y[1,1]+5x[1]4y[1,1]
       +10a3y[1,1]2+30a2by[1,1]2+30ab2y[1,1]2+10b3y[1,1]2
       +30a2x[1]y[1,1]2+60abx[1]y[1,1]2+30b2x[1]y[1,1]2
       +30ax[1]2y[1,1]2+30bx[1]2y[1,1]2+10x[1]3y[1,1]2
       +10a2y[1,1]3+20aby[1,1]3+10b2y[1,1]3+20ax[1]y[1,1]3
       +20bx[1]y[1,1]3+10x[1]2y[1,1]3+5ay[1,1]4+5by[1,1]4
       +5x[1]y[1,1]4+y[1,1]5+5a4y[2,2]+20a3by[2,2]+30a2b2y[2,2]
       +20ab3y[2,2]+5b4y[2,2]+20a3x[1]y[2,2]+60a2bx[1]y[2,2]
       +60ab2x[1]y[2,2]+20b3x[1]y[2,2]+30a2x[1]2y[2,2]
       +60abx[1]2y[2,2]+30b2x[1]2y[2,2]+20ax[1]3y[2,2]
       +20bx[1]3y[2,2]+5x[1]4y[2,2]+20a3y[1,1]y[2,2]
       +60a2by[1,1]y[2,2]+60ab2y[1,1]y[2,2]+20b3y[1,1]y[2,2]
       +60a2x[1]y[1,1]y[2,2]+120abx[1]y[1,1]y[2,2]
       +60b2x[1]y[1,1]y[2,2]+60ax[1]2y[1,1]y[2,2]
       +60bx[1]2y[1,1]y[2,2]+20x[1]3y[1,1]y[2,2]+30a2y[1,1]2y[2,2]
       +60aby[1,1]2y[2,2]+30b2y[1,1]2y[2,2]+60ax[1]y[1,1]2y[2,2]
       +60bx[1]y[1,1]2y[2,2]+30x[1]2y[1,1]2y[2,2]+20ay[1,1]3y[2,2]
       +20by[1,1]3y[2,2]+20x[1]y[1,1]3y[2,2]+5y[1,1]4y[2,2]
       +10a3y[2,2]2+30a2by[2,2]2+30ab2y[2,2]2+10b3y[2,2]2
       +30a2x[1]y[2,2]2+60abx[1]y[2,2]2+30b2x[1]y[2,2]2
       +30ax[1]2y[2,2]2+30bx[1]2y[2,2]2+10x[1]3y[2,2]2
       +30a2y[1,1]y[2,2]2+60aby[1,1]y[2,2]2+30b2y[1,1]y[2,2]2
       +60ax[1]y[1,1]y[2,2]2+60bx[1]y[1,1]y[2,2]2+30x[1]2y[1,1]y[2,2]2
       +30ay[1,1]2y[2,2]2+30by[1,1]2y[2,2]2+30x[1]y[1,1]2y[2,2]2
       +10y[1,1]3y[2,2]2+10a2y[2,2]3+20aby[2,2]3+10b2y[2,2]3
       +20ax[1]y[2,2]3+20bx[1]y[2,2]3+10x[1]2y[2,2]3+20ay[1,1]y[2,2]3
       +20by[1,1]y[2,2]3+20x[1]y[1,1]y[2,2]3+10y[1,1]2y[2,2]3+5ay[2,2]4
       +5by[2,2]4+5x[1]y[2,2]4+5y[1,1]y[2,2]4+y[2,2]5"
     assert( F == (a+b+x_1+y_(1,1)+y_(2,2))^5 )
///
TEST ///
     R = ZZ/32003[a..d,x_1..x_4,y_(1,1)..y_(2,2)];
     assert( time (a+3*b+5*d-1)^7 ==
     time poly "a7+21a6b+189a5b2+945a4b3+2835a3b4+5103a2b5+5103ab6+2187b7+35a6d+630a5bd+
          4725a4b2d+18900a3b3d+42525a2b4d+51030ab5d+25515b6d+525a5d2+7875a4bd2+
          47250a3b2d2+141750a2b3d2+212625ab4d2+127575b5d2+4375a4d3+52500a3bd3+
          236250a2b2d3+472500ab3d3+354375b4d3+21875a3d4+196875a2bd4+590625ab2d4+
          590625b3d4+65625a2d5+393750abd5+590625b2d5+109375ad6+328125bd6+78125d7-7a6-
          126a5b-945a4b2-3780a3b3-8505a2b4-10206ab5-5103b6-210a5d-3150a4bd-18900a3b2d
          -56700a2b3d-85050ab4d-51030b5d-2625a4d2-31500a3bd2-141750a2b2d2-283500ab3d2
          -212625b4d2-17500a3d3-157500a2bd3-472500ab2d3-472500b3d3-65625a2d4-
          393750abd4-590625b2d4-131250ad5-393750bd5-109375d6+21a5+315a4b+1890a3b2+
          5670a2b3+8505ab4+5103b5+525a4d+6300a3bd+28350a2b2d+56700ab3d+42525b4d+
          5250a3d2+47250a2bd2+141750ab2d2+141750b3d2+26250a2d3+157500abd3+236250b2d3+
          65625ad4+196875bd4+65625d5-35a4-420a3b-1890a2b2-3780ab3-2835b4-700a3d-
          6300a2bd-18900ab2d-18900b3d-5250a2d2-31500abd2-47250b2d2-17500ad3-52500bd3-
          21875d4+35a3+315a2b+945ab2+945b3+525a2d+3150abd+4725b2d+2625ad2+7875bd2+
          4375d3-21a2-126ab-189b2-210ad-630bd-525d2+7a+21b+35d-1" )
///
-- Local Variables:
-- compile-command: "make -C $M2BUILDDIR/Macaulay2/packages PACKAGES=Classic pre-install"
-- End:
