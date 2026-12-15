-- the trees without their locations
tree = t -> if instance(t, List) then apply(drop(t, -1), tree) else t
parseTree = s -> apply(parse s, tree)
assert( (parseTree "x") === {{"Token","x"}} );
assert( (parseTree "(x)") === {{"Parentheses",{"Token","("},{"Token","x"},{"Token",")"}}} );
assert( (parseTree "()") === {{"EmptyParentheses",{"Token","("},{"Token",")"}}} );
assert( (parseTree "rank x") === {{"Adjacent",{"Token","rank"},{"Token","x"}}} );
assert( (parseTree "x -> x") === {{"Arrow",{"Token","x"},{"Token","x"}}} );
assert( (parseTree "symbol x") === {{"Quote",{"Token","x"}}} );
assert( (parseTree "global x") === {{"GlobalQuote",{"Token","x"}}} );
assert( (parseTree "threadLocal x") === {{"ThreadQuote",{"Token","x"}}} );
assert( (parseTree "local x") === {{"LocalQuote",{"Token","x"}}} );
assert( (parseTree "-x") === {{"Unary",{"Token","-"},{"Token","x"}}} );
assert( (parseTree "x + y") === {{"Binary",{"Token","x"},{"Token","+"},{"Token","y"}}} );
assert( (parseTree "x_*") === {{"Postfix",{"Token","x"},{"Token","_*"}}} );
assert( (parseTree "if x then y") === {{"IfThen",{"Token","x"},{"Token","y"}}} );
assert( (parseTree "if x then y") === {{"IfThen",{"Token","x"},{"Token","y"}}} );
assert( (parseTree "if x then y else z") === {{"IfThenElse",{"Token","x"},{"Token","y"},{"Token","z"}}} );
assert( (parseTree "try x") === {{"Try",{"Token","x"}}} );
assert( (parseTree "try x then y") === {{"TryThen",{"Token","x"},{"Token","y"}}} );
assert( (parseTree "try x then y else z") === {{"TryThenElse",{"Token","x"},{"Token","y"},{"Token","z"}}} );
assert( (parseTree "try x else z") === {{"TryElse",{"Token","x"},{"Token","z"}}} );
assert( (parseTree "try x then y except z do z") === {{"TryThenDo",{"Token","x"},{"Token","y"},{"Token","z"},{"Token","z"}}} );
assert( (parseTree "try x except z do z") === {{"TryDo",{"Token","x"},{"Token","z"},{"Token","z"}}} );
assert( (parseTree "catch x") === {{"Catch",{"Token","x"}}} );
assert( (parseTree "while x do z") === {{"WhileDo",{"Token","x"},{"Token","z"}}} );
assert( (parseTree "while x list y do z") === {{"WhileListDo",{"Token","x"},{"Token","y"},{"Token","z"}}} );
assert( (parseTree "while x list y") === {{"WhileList",{"Token","x"},{"Token","y"}}} );
assert( (parseTree "for x from y to z when w list a do b") === {{"For",{"Token","x"},{"dummy"},{"Token","y"},{"Token","z"},{"Token","w"},{"Token","a"},{"Token","b"}}} );
assert( (parseTree "new x of y from z") === {{"New",{"Token","x"},{"Token","y"},{"Token","z"}}} );
assert( (parseTree "") === {} );
assert( (parseTree "x;y\nz") === {{"Token","x"},{"Token","y"},{"Token","z"}} );

-- #4516
assertParseError = s -> assert match("syntax error",
    try parse s then "" except err do toString err)
assertParseError ";"
assertParseError ";;"
assertParseError ";1"
assertParseError "1;;"

-- #4520
assertParseError "symbol"
assertParseError "global"
assertParseError "threadLocal"
assertParseError "local"

-- locations
locations = s -> apply(parse s, t -> toSequence last t)
assert( (locations "x") === {("currentString",1,0,1,1,1,0)} );
assert( (locations "x + y") === {("currentString",1,0,1,5,1,2)} );
assert( (locations "rank x") === {("currentString",1,0,1,6,1,4)} );
assert( (locations "x_*") === {("currentString",1,0,1,3,1,1)} );
assert( (locations "f(1,\n  2)") === {("currentString",1,0,2,4,1,1)} );
assert( (locations "x;y\nz") === {("currentString",1,0,1,1,1,0),("currentString",1,2,1,3,1,2),("currentString",2,0,2,1,2,0)} );
assert( toSequence last (first parse "x + y")#3 === ("currentString",1,4,1,5,1,4) );
assert( class last first parse "x" === FilePosition );
assert( (first parse "for x from y do z")#2 === {"dummy",null} );

-- errors
(x, err) = trap parse "1+";
assert( toString err == "syntax error at '-*end of file*-'" );
assert( toSequence locate err === ("currentString",1,2,1,2,1,2) );
(x, err) = trap parse "1)";
assert( toString err == "syntax error: unmatched )" );
assert( toSequence locate err === ("currentString",1,1,1,2,1,1) );
(x, err) = trap parse ")";
assert( toString err == "syntax error at ')'" );
(x, err) = trap parse "\"abc";
assert( toString err == "EOF in string beginning here" );

-- pseudocode(String)
assert( (pseudocode "") === {} )
assert( class \ pseudocode "x;y\nz" === {PseudocodeClosure, PseudocodeClosure, PseudocodeClosure} )
assert( last (value \ pseudocode "a := 2; b := a + 1; a * b") == 6 )
assert( (try pseudocode ";" then false else true) )
pseudocode "pseudocodeTestSymbol"
assert not isGlobalSymbol "pseudocodeTestSymbol"
assert( disassemble "a := 2; a + 1" === disassemble \ pseudocode "a := 2; a + 1" )

-- pseudocode(File), disassemble(File), and parse(File)
fn = temporaryFileName() | ".m2"
fn << "a := 2\nb := a + 1\na * b" << endl << close
c = pseudocode openIn fn
assert( #c == 3 )
assert( last (value \ c) == 6 )
assert( (toSequence locate c#1)_{0, 1} === (fn, 2) )
assert( (try pseudocode stdout then false else true) )
assert( disassemble openIn fn === disassemble \ c )
t = parse openIn fn
assert( #t == 3 )
assert( (toSequence last t#1)_{0, 1} === (fn, 2) )
assert( (try parse stdout then false else true) )
removeFile fn
