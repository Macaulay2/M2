importFrom(Core, "descentRoots")
importFrom(Core, "subclasses")
importFrom(Core, "subobjects")

A = new Type of Thing
B = new Type of A
C = new Type of A
d = showStructure {B,C,B}
assert(class d === Descent and instance(d,HashTable) and not isMutable d)
assert(descentRoots d === {Thing})
assert(#d === 3 and not d#?B and not d#?C)
rootMarker = first select(keys d, k -> instance(k,Symbol))
assert(d#rootMarker === {Thing})
assert(d#Thing === {A})
assert(set d#A === set{B,C})
assert(set subclasses A === set{B,C})

assert(toString net d === "Thing : A : B\n            C")

-- Order siblings by name, independently of their HTML or TeX representation.
assert match(regexQuote(html QQ) | ".*" | regexQuote(html ZZ),
    html showStructure {ZZ,QQ})
assert match("(?s)" | regexQuote(texMath CCi) | ".*" | regexQuote(texMath RR),
    texMath showStructure {RR,CCi})

emptyTree = showStructure {}
assert(class emptyTree === Descent and #emptyTree === 0)
assert(descentRoots emptyTree === {})
assert(toString net emptyTree === "")
assert(toString net showStructure Thing === "Thing")
assert(#showStructure Thing === 1)

R = QQ[x]
d = showClassStructure(x,x^2,x)
assert(descentRoots d === {Type})
assert(d#Type === {PolynomialRing})
assert(d#PolynomialRing === {R})
assert(set d#R === set{x,x^2})
assert(member(R, subobjects PolynomialRing))
