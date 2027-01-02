--- status: DRAFT
--- author(s): MES
--- notes: what should 'ambient Ring' do??
---        what about 'ambient Ideal'? ideal 1_R seems suitable (Mahrud)

document { 
     Key => ambient,
     Headline => "ambient free module of a subquotient, or ambient ring",
     "Each module M in Macaulay2 is a quotient, submodule or subquotient of a free
     module, called the ambient free module of M.",
     PARA{},
     "The ambient ring of a quotient ring R/I is the polynomial ring of that it is a
     quotient.  The ambient ring of a Galois field is the quotient ring that it was
     constructed from.",
     PARA{},
     SeeAlso => {GF,cover,super}
     }

doc ///
  Key
    (ambient, Ring)
    (ambient, PolynomialRing)
    (ambient, QuotientRing)
    (ambient, FractionField)
  Headline
    ambient ring
  Usage
    ambient R
  Inputs
    R:Ring
  Outputs
    :Ring
  Description
    Text
      The ambient ring of a polynomial ring is itself.
    Example
      A = ZZ[a..d];
      ambient A
    Text
      The ambient ring of a quotient ring is the ring of which it is a quotient.
    Example
      B = A/(3*a^2-1);
      ambient B
      C = B/(a*b-3);
      ambient C
    Text
      The ring used to create a fraction field is the ambient ring of the
      resulting fraction field.
    Example
      F = frac A
      ambient F
    Text
      If @VAR "R"@ is not a polynomial ring, quotient ring, fraction field,
      local ring, or Galois field, then an error is given.
    Example
      trap ambient ZZ
  Caveat
    If the ring is a @TO GaloisField@, then the meaning is different.  See
    @TO (ambient, GaloisField)@.
  SeeAlso
    "LocalRings::ambient(LocalRing)"
///

document { 
     Key => (ambient,GaloisField),
     Headline => "corresponding quotient ring",
     Usage => "ambient F",
     Inputs => {
	  "F"
	  },
     Outputs => {
	  Ring => "a quotient of a polynomial ring over the prime field"
	  },
     "description",
     EXAMPLE {
	  "F = GF(25,Variable=>a)",
	  "ambient F"
	  },
     SeeAlso => {}
     }
document { 
     Key => (ambient, Module),
     Headline => "ambient free module",
     Usage => "ambient M",
     Inputs => {
	  "M"
	  },
     Outputs => {
	  Module => "a free module"
	  },
     "If a module is a submodule or quotient of a free module F, or is a subquotient of F 
     	  (that is, a submodule of a quotient of F), then this routine yields the free
	  module F.",
     EXAMPLE {
	  "R = QQ[x_1 .. x_5]",
	  "N = image matrix{{x_1,x_2},{x_2,x_3}}",
	  "ambient N",
	  "ambient cokernel vars R",
	  "ambient kernel vars R",
	  "M = image vars R ++ cokernel vars R",
          "ambient M"
	  },
     "This module is always the common target free module of the 
     generator and relation matrices of M",
     EXAMPLE {
	  "ambient M == target generators M",
	  "ambient M == target relations M"
	  },
     Caveat => {},
     SeeAlso => {"subquotient modules",
	       (cover,Module), 
	       (super,Module), 
	       (generators,Module), 
	       (relations,Module)}
     }
document { 
     Key => (ambient,Matrix),
     Headline => "get the map between the ambient free modules",
     Usage => "ambient f",
     Inputs => {
	  "f" => "M --> N, where M is a free module or quotient of a free module F.",
	  },
     Outputs => {
	  Matrix => "ambient M --> ambient N"
	  },
     EXAMPLE {
	  "R = QQ[a..d];",
	  "f = map(image vars R, coker matrix{{a,b},{c,d}}, transpose matrix{{a,b,c,d},{d,c,b,a}})",
	  "target f",
	  "source f",
	  "ambient f"
	  },
     Caveat => {},
     SeeAlso => {
	  -- Mike wanted this: "homomorphisms of modules",
	  (cover,Module),
	  (cover,Matrix),
	  (matrix,Matrix)}
     }
