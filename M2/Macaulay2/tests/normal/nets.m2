-- nets

t = "   asdf qwer dfhh   xcvb  eryy wert"
t = t||t||t
wrap("-",10,t)

List#{Standard,BeforePrint} = x -> wrap("-", 80, net x)
toList ( 0 .. 100 )

-- net/string conversion

x = "asdf\nasdf\n"
assert ( toString net x === x )

x = "asdf\nasdf\nqwer"
assert ( toString net x === x )

x = "\nasdf\nqwer"
assert ( toString net x === x )

-- https://github.com/Macaulay2/M2/issues/1763
assert(value toExternalString horizontalJoin() == horizontalJoin())

-- net Hypertext
needsPackage "Text"
scan({SPAN,DIV,PRE}, h -> (
	assert(net h {"a",BR{},"b"} == "a"||"b");
	assert(net h null == stack());
	))
scan({net,info}, f -> (
	assert(f OL {LI {"a","b"}} == "  0. ab");
	assert(f OL {LI {"a","b"}, LI {"c","d"}} == "  0. ab"||"  1. cd");
	))

end
-- Local Variables:
-- compile-command: "make -C $M2BUILDDIR/Macaulay2/packages/Macaulay2Doc/test nets.out"
-- End:
