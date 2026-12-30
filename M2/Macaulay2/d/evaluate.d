--		Copyright 1994-2003 by Daniel R. Grayson
-- put bindings to variables before the forward references, for safety
use hashtables;
use convertr;
use debugging;

-- evalprof is not defined until profiler.dd
-- so we use a pointer and populate it later.
dummyevalprof(c:Code):Expr := nullE;
export evalprofpointer := dummyevalprof;

export globalAssignmentHooks := newHashTableWithHash(mutableHashTableClass,nothingClass);
setupconst("globalAssignmentHooks",Expr(globalAssignmentHooks));
export threadLocal evalSequenceHadError := false;
export threadLocal evalSequenceErrorMessage := nullE;
threadLocal errorreturn := nullE;
--The recycleBin provides essentially a linked list of frames up to size 20 for easy reuse.
--Questions: Can this lead to excess memory leaks if you create a ton of frames of the same size?
threadLocal recycleBin := new array(Frame) len 20 do provide dummyFrame;
export trace := false;
threadLocal export backtrace := true;
threadLocal export profiling := false;
threadLocal lastCode := dummyCode;
threadLocal lastCodePosition := Position("",ushort(0),ushort(0),ushort(0),ushort(0),ushort(0),ushort(0),ushort(0));
export threadLocal finishTargetDepth := -1;
export chars := new array(Expr) len 256 do (
    i := 0;
    while i<256 do (
	provide Expr(stringCell(string(char(i))));
	i = i+1;
	));

-- The tuple branch replaces these shared empty arrays before using them.
emptyForLoopIndexes := array(int)();
emptyForLoopIndexValues := array(Expr)();

-- symbols for iteration; will be reassigned at top level
export iteratorS := setupvar("iterator", nullE);
export nextS := setupvar("next", nullE);
export applyIteratorS := setupvar("applyIterator", nullE);
export joinIteratorsS := setupvar("joinIterators", nullE);
export pairsIteratorS := setupvar("pairsIterator", nullE);

export toExpr(err:Error):Expr := Expr(SpecialExpr(Class(err), Expr(err)));

eval(c:Code):Expr;
applyEE(f:Expr,e:Expr):Expr;
export evalAllButTail(c:Code):Code := while true do c = (
     when c
     is i:ifCode do (
	  p := eval(i.predicate);
	  when p is e:Error do Code(e)
	  else if p == True then i.thenClause
	  else if p == False then i.elseClause
	  else (
	       return Code(Error(codePosition(i.predicate),"expected true or false",nullE,false,dummyFrame));
	       dummyCode))
     is v:semiCode do (
	  w := v.w;
	  n := length(w);				    -- at least 2
	  r := eval(w.0);
	  when r is e:Error do return Code(e) else nothing;
	  if n == 2 then w.1 else (
	       r = eval(w.1);
	       when r is e:Error do return Code(e) else nothing;
	       if n == 3 then w.2 else (
		    r = eval(w.2);
		    when r is e:Error do return Code(e) else nothing;
		    if n == 4 then w.3 else (
			 r = eval(w.3);
			 when r is e:Error do return Code(e) else nothing;
			 if n == 5 then w.4 else (
			      r = eval(w.4);
			      when r is e:Error do return Code(e) else nothing;
			      i := 5;
			      while i < n-1 do (
				   r = eval(w.i);
				   when r is e:Error do return Code(e) else i = i+1);
			      w.i)))))
     else (
	  return c;
	  dummyCode));
----------------------------------------------------------------------------------------
export RecursionLimit():Expr := buildErrorPacket("recursion limit of " + tostring(recursionLimit) + " exceeded");
export InternalRecursionLimit():Expr := buildErrorPacket("internal recursion limit of " + tostring(recursionLimit) + " exceeded");

export storeInHashTable(x:HashTable,i:Code,rhs:Code):Expr := (
     ival := eval(i);
     when ival is Error do ival else (
	  val := eval(rhs);
	  when val is Error do val else storeInHashTable(x,ival,val)));

export storeInDictionary(dc:DictionaryClosure,i:Code,rhs:Code):Expr := (
     ival := eval(i);
     when ival
     is newname:stringCell do (
	  rhsval := eval(rhs);
	  when rhsval
	  is sc:SymbolClosure do (
	       sym := sc.symbol;
	       if !sym.thread && sc.frame != dc.frame	    -- sigh
	       then buildErrorPacket("internal error: expected a symbol with the same dictionary frame")
	       else (
     		    newword := makeUniqueWord(newname.v,sym.word.parse);
		    when lookup(newword,dc.dictionary.symboltable)
		    is Symbol do return buildErrorPacket("symbol already exists: " + newname.v)
		    else (
			 insert(dc.dictionary.symboltable,newword,sym);
			 rhsval)))
	  is Error do rhsval 
	  else printErrorMessageE(rhs,"expected a symbol"))
     is Error do ival
     else printErrorMessageE(i,"expected a string"));

export changeLength(x:List, newlen:int):void := (
    newcapacity := max(4, x.capacity);
    while newcapacity < newlen do newcapacity = (
        -- don't overflow
        if newcapacity < 1073741824 then 2 * newcapacity
        else 2147483647);
    while newcapacity >= 8 && newcapacity / 4 > newlen
    do newcapacity = newcapacity / 2;
    if newcapacity != x.capacity then (
	x.v = new Sequence len newcapacity do (
	    for i from 0 to min(newlen, length(x.v)) - 1 do provide x.v.i;
	    while true do provide nullE);
	x.capacity = newcapacity)
    else for i from newlen to length(x.v) - 1 do x.v.i = nullE;
    Ccode(void, x.v, "->len = ", newlen));

assignvector(m:List,i:Code,rhs:Code):Expr := (
     x := m.v;
     ival := eval(i);
     when ival
     is j:ZZcell do (
	  if isInt(j)
	  then (
	       k := toInt(j);
	       if k < 0 then k = k + length(x);
	       if k < 0 then return printErrorMessageE(i,"negative subscript out of bounds 0 .. "+tostring(length(x)-1));
	       val := eval(rhs);
	       when val is Error do return val else (
		    if k >= length(x) then changeLength(m, k + 1);
	       	    m.v.k = val;
	       	    val))
	  else printErrorMessageE(i,"expected small integer"))
     is Error do ival
     else printErrorMessageE(i,"index not an integer")
     );

dbmstore(f:Database,KEY:Code,CONTENT:Code):Expr := (
     Key := eval(KEY);
     when Key
     is Error do Key
     is key:stringCell do (
	  Content := eval(CONTENT);
	  when Content
	  is Error do Content
	  is content:stringCell do dbmstore(f,key.v,content.v)
	  is Nothing do buildErrorPacket("storing null database record, use 'remove' to remove records")
	  else printErrorMessageE(CONTENT,"expected a string"))
     else printErrorMessageE(KEY,"expected a string"));

assignelemfun(lhsarray:Code,lhsindex:Code,rhs:Code):Expr := (
     x := eval(lhsarray);
     when x
     is Error do x
     is x:List do (
	  if x.Mutable then assignvector(x,lhsindex,rhs)
	  else buildErrorPacket("assignment attempted to element of immutable list")
	  )
     is x:Sequence do buildErrorPacket("assignment attempted to element of sequence")
     is x:HashTable do storeInHashTable(x,lhsindex,rhs)
     is x:Database do dbmstore(x,lhsindex,rhs)
     is dc:DictionaryClosure do (
	  if dc.dictionary.Protected then printErrorMessageE(lhsarray,"attempted to create symbol in protected dictionary")
	  else storeInDictionary(dc,lhsindex,rhs))
     else printErrorMessageE(lhsarray,"expected a list, hash table, database, or dictionary")
     );

assignquotedobject(x:HashTable,i:Code,rhs:Code):Expr := (
     when i
     is c:globalSymbolClosureCode do (
	  ival := Expr(SymbolClosure(globalFrame,c.symbol));
	  val := eval(rhs);
	  when val is Error do val else storeInHashTable(x,ival,val))
     else printErrorMessageE(i,"'.' expected right hand argument to be a symbol")
     );

assignquotedelemfun(lhsarray:Code,lhsindex:Code,rhs:Code):Expr := (
     x := eval(lhsarray);
     when x
     is x:HashTable do assignquotedobject(x,lhsindex,rhs)
     else printErrorMessageE(lhsarray,"'.' expected left hand side to be a hash table")
     );

evalWhileDoCode(c:whileDoCode):Expr := (
     while true do (
	  p := eval(c.predicate);
	  when p is err:Error 
	  do return if err.message == breakMessage then if err.value == dummyExpr then nullE else err.value else p
	  else if p == True then (
	       b := eval(c.doClause);
	       when b is err:Error 
	       do if err.message == continueMessage then nothing
	       else return if err.message == breakMessage then if err.value == dummyExpr then nullE else err.value else b 
	       else nothing;
	       )
	  else if p == False then break
	  else return printErrorMessageE(c.predicate,"expected true or false"));
     nullE);

evalWhileListCode(c:whileListCode):Expr := (
     n := 1;
     r := new Sequence len n do provide nullE;
     i := 0;
     while true do (
	  p := eval(c.predicate);
	  when p is err:Error
	  do return if err.message == breakMessage then if err.value == dummyExpr then nullE else err.value else p
	  else if p == True then (
	       b := eval(c.listClause);
	       useb := true;
	       when b is err:Error 
	       do if err.message == continueMessage then useb = false
	       else if err.message == continueMessageWithArg then b = err.value
	       else if err.message == breakMessage then return (
		    if err.value == dummyExpr then Expr(
			 list(
			      if i == 0 then emptySequence
			      else if i == length(r) then r
			      else new Sequence len i do foreach x in r do provide x))
		    else err.value)
	       else return b
	       else nothing;
	       if useb then (
		    if i == n then (
			 n = 2*n;
			 r = new Sequence len n do (
			      foreach x in r do provide x;
			      while true do provide nullE;
			      );
			 );
		    r.i = b;
		    i = i+1;
		    ))
	  else if p == False then break
	  else return printErrorMessageE(c.predicate,"expected true or false"));
     Expr(
	  list(
	       if i == 0 then emptySequence
	       else if i == n then r
	       else new Sequence len i do foreach x in r do provide x)));

evalWhileListDoCode(c:whileListDoCode):Expr := (
     r := new Sequence len 1 do provide nullE;
     i := 0;
     while true do (
	  p := eval(c.predicate);
	  when p is err:Error do (
	       return if err.message == breakMessage then (
		    if err.value == dummyExpr then Expr(
			 list(
			      if i == 0 then emptySequence
			      else if i == length(r) then r
			      else new Sequence len i do foreach x in r do provide x))
		    else err.value)
	       else p)
	  else if p == True then (
	       b := eval(c.listClause);
	       useb := true;
	       when b is err:Error
	       do if err.message == continueMessage then useb = false
	       else if err.message == continueMessageWithArg then b = err.value
	       else if err.message == breakMessage then return (
		    if err.value == dummyExpr then Expr(
			 list(
			      if i == 0 then emptySequence
			      else if i == length(r) then r
			      else new Sequence len i do foreach x in r do provide x))
		    else err.value)
	       else return b
	       else nothing;
	       if useb then (
		    if i == length(r) then (
			 r = new Sequence len 2*length(r) do (
			      foreach x in r do provide x;
			      while true do provide nullE;
			      );
			 );
		    r.i = b;
		    i = i+1;
		    );
	       d := eval(c.doClause);
	       when d is err:Error
	       do return if err.message == breakMessage then (
		    if err.value == dummyExpr then Expr(
			 list(
			      if i == 0 then emptySequence
			      else if i == length(r) then r
			      else new Sequence len i do foreach x in r do provide x))
		    else err.value)
	       else d
	       else nothing;
	       )
	  else if p == False then break
	  else return printErrorMessageE(c.predicate,"expected true or false"));
     Expr(
	  list(
	       if i == 0 then emptySequence
	       else if i == length(r) then r
	       else new Sequence len i do foreach x in r do provide x)));

export getIterator(e:Expr):Expr := (
    f := lookup(Class(e), getGlobalVariable(iteratorS));
    when f
    is Nothing do nullE
    else applyEE(f, e));

export getNextFunction(e:Expr):Expr := (
    f := lookup(Class(e), getGlobalVariable(nextS));
    when f
    is Nothing do nullE
    else f);

export strtoseq(s:stringCell):Sequence := new Sequence len length(s.v) do
    foreach c in s.v do provide chars.(int(uchar(c)));

assignForLoopVariables(indices:array(int), variablePosition:Position, value:Expr):Expr := (
     n := length(indices);
     if n == 1 then (
	  localFrame.values.(indices.0) = value;
	  nullE)
     else (
	  values := emptySequence;
	  when value
	  is s:Sequence do values = s
	  is l:List do values = l.v
	  else return printErrorMessageE(variablePosition,"expected a sequence or list for loop variable list");
	  if length(values) != n then return printErrorMessageE(
	       variablePosition,
	       "expected sequence or list of length " + tostring(n) + " for loop variable list");
	  for k from 0 to n-1 do localFrame.values.(indices.k) = values.k;
	  nullE));

isForLoopIndexSequence(e:Expr):bool := (
     when e
     is s:Sequence do true
     is l:List do true
     else false);
forLoopIndexSequenceLength(e:Expr):int := (
     when e
     is s:Sequence do length(s)
     is l:List do length(l.v)
     else 0);
fillForLoopIndexBoundsFromSequence(values:Sequence, source:Code, bounds:array(int)):Expr := (
     if length(values) != length(bounds) then return printErrorMessageE(
	  source, "expected sequence or list of length " + tostring(length(bounds)));
     for k from 0 to length(bounds)-1 do (
	  when values.k
	  is f:ZZcell do (
	       if isInt(f) then bounds.k = toInt(f)
	       else return printErrorMessageE(source,"expected a sequence or list of small integers"))
	  else return printErrorMessageE(source,"expected a sequence or list of integers"));
     nullE);
fillForLoopIndexBounds(value:Expr, source:Code, bounds:array(int)):Expr := (
     when value
     is s:Sequence do fillForLoopIndexBoundsFromSequence(s,source,bounds)
     is l:List do fillForLoopIndexBoundsFromSequence(l.v,source,bounds)
     else printErrorMessageE(source,"expected a sequence or list of integers"));
advanceForLoopIndexes(indexes:array(int), starts:array(int), finishes:array(int), values:array(Expr)):bool := (
     k := length(indexes)-1;
     while k >= 0 do (
	  if indexes.k < finishes.k then (
	       indexes.k = indexes.k + 1;
	       values.k = toExpr(indexes.k);
	       return true);
	  indexes.k = starts.k;
	  values.k = toExpr(starts.k);
	  k = k - 1);
     false);

evalForCode(c:forCode):Expr := (
     r := if c.listClause == dummyCode then emptySequence else new Sequence len 1 do provide nullE;
     i := 0;				    -- index in r
     j := 0;				    -- the value of the loop variable if it's an integer loop, else the index in the list if it's "for i in w ..."
     w := emptySequence;				    -- the list x when it's "for i in w ..."
     n := 0;				    -- the upper bound on j, if there is a toClause.
     starts := emptyForLoopIndexes;
     finishes := emptyForLoopIndexes;
     indexes := emptyForLoopIndexes;
     indexValues := emptyForLoopIndexValues;
     iter := nullE;                         -- iterator
     nextfunc := nullE;                     -- next function for iterator
     listLoop := false;
     toLimit := false;
     iterLoop := false;
     multiIndexLoop := false;
     multiIndexActive := false;
     multiIndexDimension := 0;
     variableFrameIndices := c.variableFrameIndices;
     singleLoopVariable := length(variableFrameIndices) == 1;
     singleFrameIndex := if singleLoopVariable then variableFrameIndices.0 else 0;
     if c.inClause != dummyCode then (
     	  listLoop = true;
	  invalue := eval(c.inClause);
	  when invalue is Error do return invalue
	  is ww:Sequence do w = ww
	  is vv:List do w = elements(vv)
	  else (
	      iter = getIterator(invalue);
	      if iter != nullE
	      then (
		  nextfunc = getNextFunction(iter);
		  if nextfunc != nullE
		  then (listLoop = false; iterLoop = true)
		  else return printErrorMessageE(c.inClause,
		      "no method for applying next to iterator"))
	      else return printErrorMessageE(c.inClause,
		  "expected a list, sequence, or iterable object")))
     else (
	  hasFromClause := c.fromClause != dummyCode;
	  hasToClause := c.toClause != dummyCode;
	  if hasFromClause then (
	       fromvalue := eval(c.fromClause);
	       when fromvalue
	       is Error do return fromvalue
	       is f:ZZcell do (
		    if isInt(f) then j = toInt(f)
		    else return printErrorMessageE(c.fromClause,"expected a small integer"))
	       else if isForLoopIndexSequence(fromvalue) then (
		    if !hasToClause then return printErrorMessageE(c.fromClause,"expected 'to' clause for sequence index loop");
		    multiIndexLoop = true;
		    multiIndexDimension = forLoopIndexSequenceLength(fromvalue);
		    if !singleLoopVariable && length(variableFrameIndices) != multiIndexDimension then return printErrorMessageE(
			 c.variablePosition, "expected loop variable list of length " + tostring(multiIndexDimension));
		    starts = new array(int) len multiIndexDimension do provide 0;
		    e := fillForLoopIndexBounds(fromvalue,c.fromClause,starts);
		    when e is Error do return e else nothing)
	       else return printErrorMessageE(c.fromClause,"expected an integer"));
	  if hasToClause then (
	       tovalue := eval(c.toClause);
	       when tovalue
	       is Error do return tovalue
	       is f:ZZcell do (
		    if multiIndexLoop then return printErrorMessageE(c.toClause,"expected a sequence or list of integers");
		    toLimit = true;
		    if isInt(f) then n = toInt(f)
		    else return printErrorMessageE(c.toClause,"expected a small integer"))
	       else (
		    if !multiIndexLoop then (
			 if hasFromClause || !isForLoopIndexSequence(tovalue) then return printErrorMessageE(c.toClause,"expected an integer");
			 multiIndexLoop = true;
			 multiIndexDimension = forLoopIndexSequenceLength(tovalue);
			 if !singleLoopVariable && length(variableFrameIndices) != multiIndexDimension then return printErrorMessageE(
			      c.variablePosition, "expected loop variable list of length " + tostring(multiIndexDimension));
			 starts = new array(int) len multiIndexDimension do provide 0);
		    dimension := multiIndexDimension;
		    finishes = new array(int) len dimension do provide 0;
		    e := fillForLoopIndexBounds(tovalue,c.toClause,finishes);
		    when e is Error do return e else nothing;
		    indexes = new array(int) len dimension do provide 0;
		    multiIndexActive = true;
		    for k from 0 to dimension-1 do (
			 indexes.k = starts.k;
			 if starts.k > finishes.k then multiIndexActive = false);
		    indexValues = new array(Expr) len dimension at k do provide toExpr(starts.k))));
     localFrame = Frame(localFrame,c.frameID,c.framesize,false,new Sequence len c.framesize do provide nullE);
     while true do (
	  if multiIndexLoop then (
	       if !multiIndexActive then break;
	       if singleLoopVariable then localFrame.values.(singleFrameIndex) = Expr(
		    new Sequence len multiIndexDimension at k do provide indexValues.k)
	       else (
		    frameValues := localFrame.values;
		    for k from 0 to multiIndexDimension-1 do frameValues.(variableFrameIndices.k) = indexValues.k);
	       multiIndexActive = advanceForLoopIndexes(indexes,starts,finishes,indexValues))
	  else (
	       if toLimit && j > n then break;
	       if listLoop && j >= length(w) then break;
	       if singleLoopVariable then localFrame.values.(singleFrameIndex) = (
		    if listLoop then w.j
		    else if iterLoop then (
			 tmp := applyEE(nextfunc, iter);
			 if tmp == StopIterationE then break;
			 tmp)
		    else Expr(ZZcell(toInteger(j))))
	       else (
		    value := (
			 if listLoop then w.j
			 else if iterLoop then (
			      tmp := applyEE(nextfunc, iter);
			      if tmp == StopIterationE then break;
			      tmp)
			 else Expr(ZZcell(toInteger(j))));
		    variableAssignment := assignForLoopVariables(variableFrameIndices,c.variablePosition,value);
		    when variableAssignment is Error do (
			 localFrame = localFrame.outerFrame;
			 return variableAssignment)
		    else nothing);
	       j = j+1);
	  if c.whenClause != dummyCode then (
	       p := eval(c.whenClause);
	       when p is err:Error do (
		    localFrame = localFrame.outerFrame;
		    return if err.message == breakMessage then (
			 if err.value == dummyExpr then (
			      if c.listClause == dummyCode then nullE
			      else Expr(
				   list(
					if i == 0 then emptySequence
					else if i == length(r) then r
					else new Sequence len i do foreach x in r do provide x)))
			 else err.value)
		    else p)
	       else if p == False then break
	       else if p != True then (
		    localFrame = localFrame.outerFrame;
		    return printErrorMessageE(c.whenClause,"expected true or false")));
	  if c.listClause != dummyCode then (
	       b := eval(c.listClause);
	       useb := true;
	       when b is err:Error
	       do if err.message == continueMessage then useb = false
	       else if err.message == continueMessageWithArg then b = err.value
	       else (
		    if err.message == breakMessage then b = (
			 if err.value == dummyExpr 
			 then Expr(
			      list(
				   if i == 0 then emptySequence
				   else if i == length(r) then r
				   else new Sequence len i do foreach x in r do provide x))
			 else err.value);
		    localFrame = localFrame.outerFrame;
		    return b;
		    )
	       else nothing;
	       if useb then (
		    if i == length(r) then (
			 r = new Sequence len 2*length(r) do (
			      foreach x in r do provide x;
			      while true do provide nullE));
		    r.i = b;
		    i = i+1;
		    ));
	  if c.doClause != dummyCode then (
	       b := eval(c.doClause);
	       when b is err:Error do (
		    if err.message != continueMessage then (
			 localFrame = localFrame.outerFrame;
			 return
			 if err.message == breakMessage then (
			      if err.value == dummyExpr then (
				   if c.listClause == dummyCode then nullE
				   else Expr(
					list(
					     if i == 0 then emptySequence
					     else if i == length(r) then r
					     else new Sequence len i do foreach x in r do provide x)))
			      else err.value)
		    	 else b))
	       else nothing));
     localFrame = localFrame.outerFrame;
     if c.listClause == dummyCode then nullE
     else Expr(
	  list(
	       if i == 0 then emptySequence
	       else if i == length(r) then r
	       else new Sequence len i do foreach x in r do provide x)));

export evalSequence(v:CodeSequence):Sequence := (
     evalSequenceHadError = false;
     n := length(v);
     if n == 0 then emptySequence
     else if n == 1 then (
	  x := eval(v.0);
	  when x is Error do (
	       evalSequenceHadError = true;
	       evalSequenceErrorMessage = x;
	       emptySequence
	       )
	  else Sequence(x)
	  )
     else if n == 2 then (
	  x := eval(v.0);
	  when x is Error do (
	       evalSequenceHadError = true;
	       evalSequenceErrorMessage = x;
	       emptySequence
	       )
	  else (
	       y := eval(v.1);
	       when y is Error do (
		    evalSequenceHadError = true;
		    evalSequenceErrorMessage = y;
		    emptySequence
		    )
	       else Sequence(x,y)))
     else (
	  r := new Sequence len n do (
		    foreach c in v do (
			 value := eval(c);
			 when value 
			 is Error do (
			      evalSequenceHadError = true;
			      evalSequenceErrorMessage = value;
			      while true do provide nullE;
			      )
			 else nothing;
			 provide value;
			 ));
	  if evalSequenceHadError then r = emptySequence;
	  r));

binarymethod(left:Expr,rhs:Code,methodkey:SymbolClosure):Expr;
applyFCCS(c:FunctionClosure,cs:CodeSequence):Expr;


--Apply a function closure c to a sequence v
export applyFCS(c:FunctionClosure,v:Sequence):Expr := (
     previousFrame := c.frame;
     model := c.model;
     desc := model.desc;
     framesize := desc.framesize;
     if recursionDepth > recursionLimit then RecursionLimit()
     else if desc.restargs then (
	  -- assume numparms == 1
     	  if framesize < length(recycleBin) then (
	       f := recycleBin.framesize;
	       previousStashedFrame := f.outerFrame;
	       if f == previousStashedFrame then (
		    f = Frame(previousFrame,desc.frameID,framesize,false,
		    	 new Sequence len framesize do (
			      provide v;
			      while true do provide nullE)
			 );
		    )
	       else (
		    recycleBin.framesize = previousStashedFrame;
		    f.outerFrame = previousFrame;
		    f.frameID = desc.frameID;
		    f.values.0 = v;
		    );
	       saveLocalFrame := localFrame;
	       localFrame = f;
	       recursionDepth = recursionDepth + 1;
	       ret := eval(model.body);			    -- do tail recursion here
	       recursionDepth = recursionDepth - 1;
	       localFrame = saveLocalFrame;
	       if !f.notrecyclable then (
	       	    foreach x in f.values do x = nullE;
		    f.outerFrame = recycleBin.framesize;
		    f.frameID = -2;				    -- just to be tidy, not really needed
		    recycleBin.framesize = f;
		    );
	       when ret is err:Error do returnFromFunction(ret) else ret
	       )
	  else (
	       f := Frame(previousFrame,desc.frameID,framesize,false,
		    new Sequence len framesize do (
			 provide v;
			 while true do provide nullE));
	       saveLocalFrame := localFrame;
	       localFrame = f;
	       recursionDepth = recursionDepth + 1;
	       ret := eval(model.body);
	       recursionDepth = recursionDepth - 1;
	       localFrame = saveLocalFrame;
	       when ret is err:Error do returnFromFunction(ret) else ret
	       )
	  )
     else if desc.numparms != length(v)
     then WrongNumArgs(Code(model),desc.numparms,length(v))
     else (
	  if framesize == 0 then (
	       saveLocalFrame := localFrame;
	       localFrame = previousFrame;
	       recursionDepth = recursionDepth + 1;
	       ret := eval(model.body);
	       recursionDepth = recursionDepth - 1;
	       localFrame = saveLocalFrame;
	       when ret is err:Error do returnFromFunction(ret) else ret
	       )
	  else (
     	       if framesize < length(recycleBin) then (
		    f := recycleBin.framesize;
		    previousStashedFrame := f.outerFrame;
		    if f == previousStashedFrame then (
			 f = Frame(previousFrame,desc.frameID,framesize,false,
			      new Sequence len framesize do (
			      	   foreach x in v do provide x;
			      	   while true do provide nullE)
			      );
			 )
		    else (
			 recycleBin.framesize = previousStashedFrame;
			 f.outerFrame = previousFrame;
			 f.frameID = desc.frameID;
			 foreach x at i in v do f.values.i = x; -- f.values can be NULL here!!
			 );
		    saveLocalFrame := localFrame;
		    localFrame = f;
		    recursionDepth = recursionDepth + 1;
		    ret := eval(model.body);
		    recursionDepth = recursionDepth - 1;
		    localFrame = saveLocalFrame;
		    if !f.notrecyclable then (
			 foreach x in f.values do x = nullE;
			 f.outerFrame = recycleBin.framesize;
			 f.frameID = -2;				    -- just to be tidy, not really needed
			 recycleBin.framesize = f;
			 );
		    when ret is err:Error do returnFromFunction(ret) else ret
		    )
	       else (
		    saveLocalFrame := localFrame;
		    f := Frame(previousFrame,desc.frameID,framesize,false,
			 new Sequence len framesize do (
			      foreach x in v do provide x;
			      while true do provide nullE));
		    localFrame = f;
		    recursionDepth = recursionDepth + 1;
		    ret := eval(model.body);
		    recursionDepth = recursionDepth - 1;
		    localFrame = saveLocalFrame;
		    when ret is err:Error do returnFromFunction(ret) else ret
		    )
	       )
	  )
     );

wrongModel1(model:functionCode):Expr := printErrorMessageE(
     Code(model),
     "expected " + tostring(model.desc.numparms) + " argument" + (if model.desc.numparms == 1 then "" else "s") + " but got 1"
     );

--Apply a function closure to code
export applyFCC(fc:FunctionClosure,ec:Code):Expr := (
     if recursionDepth > recursionLimit then return RecursionLimit();
     previousFrame := fc.frame;
     model := fc.model;
     desc := model.desc;
     framesize := desc.framesize;
     when ec is cs:sequenceCode do applyFCCS(fc,cs.x)
     else (
     	  --before evaluating the code increase recursion depth
	  recursionDepth = recursionDepth + 1;
	  e := eval(ec);
	  --when done decrease depth again
	  recursionDepth = recursionDepth - 1;
	  --check for error on code execution
	  when e is Error do return e 
	  --???
	  is v:Sequence do applyFCS(fc,v)
	  else (
	       -- this is the case where the argument is one Expr, not a Sequence
	       -- Therefore do a safety check and verify that the function closure only takes one arg
	       if desc.numparms != 1 then return wrongModel1(model);
	       saveLocalFrame := localFrame;
	       if framesize < length(recycleBin) then (
		    f := recycleBin.framesize;
		    if f == f.outerFrame then (		    -- self-pointer distinguishes the last one
			 f = Frame(previousFrame,desc.frameID,framesize,false, new Sequence len framesize do ( provide e; while true do provide nullE));
			 )
		    else (
			 recycleBin.framesize = f.outerFrame;
			 f.outerFrame = previousFrame;
			 f.frameID = desc.frameID;
			 f.values.0 = e;
			 );
		    ret := nullE;
		    while true do (
			 localFrame = f;
	  		 recursionDepth = recursionDepth + 1;
			 tailCode := evalAllButTail(model.body);
	  		 recursionDepth = recursionDepth - 1;
			 -- formerly, just ret := eval(model.body); now do tail recursion instead
			 when tailCode
			 is e:Error do (
			      ret = Expr(e);
			      break;)
			 is b:adjacentCode do (			    -- this bit as in eval below, except for the tail recursion case
			      left := eval(b.lhs);
			      when left
			      is c2:FunctionClosure do (
				   rhs := b.rhs;
				   when rhs is cs:sequenceCode do (
					recursionDepth = recursionDepth + 1;
					ret = applyFCCS(c2,cs.x);
					recursionDepth = recursionDepth - 1;
					break)
				   else (
					recursionDepth = recursionDepth + 1;
					e = eval(rhs);
					recursionDepth = recursionDepth - 1;
					when e is Error do (
					     ret = e;
					     break;)
					is v:Sequence do (
				   	     recursionDepth = recursionDepth + 1;
					     ret = applyFCS(c2,v);
				   	     recursionDepth = recursionDepth - 1;
					     break)
					else (			    -- here is the tail recursion
					     -- get a new local frame, if necessary -- examine the new FunctionClosure to see
					     -- this repeats the code at the opening of this function.
					     previousFrame = c2.frame;
					     model = c2.model;
					     desc = model.desc;
					     if desc.numparms != 1 then return wrongModel1(model);
					     if desc.framesize > framesize || f.notrecyclable then (
						  -- get or make a new frame
						  framesize = desc.framesize;
						  if framesize < length(recycleBin) && recycleBin.framesize.outerFrame != recycleBin.framesize then (
						       -- use a stashed one
						       f = recycleBin.framesize;
						       recycleBin.framesize = f.outerFrame;
						       f.outerFrame = previousFrame;
						       f.frameID = desc.frameID;
						       f.values.0 = e;)
						  else (		    -- self-pointer distinguishes the last one, so ignore it and make a new one
						       f = Frame(previousFrame,desc.frameID,framesize,false, new Sequence len framesize do ( provide e; while true do provide nullE));
						       ))
					     else (
						  -- clean up the old one
						  -- leave framesize as is, the actual size of f
						  foreach x in f.values do x = nullE;
						  f.outerFrame = previousFrame;
						  f.frameID = desc.frameID;
						  f.values.0 = e;
						  );
					     -- was apply(c2,e), before
					     -- no break, looping
					     )))
			      is ff:CompiledFunction do (
				   recursionDepth = recursionDepth + 1;
				   z := eval(b.rhs);
				   recursionDepth = recursionDepth - 1;
				   when z is Error do (
					ret = z;
					break)
				   else (
				   	recursionDepth = recursionDepth + 1;
					ret = ff.fn(z);
				   	recursionDepth = recursionDepth - 1;
					break))
			      is ff:CompiledFunctionClosure do (
				   recursionDepth = recursionDepth + 1;
				   z := eval(b.rhs);
				   recursionDepth = recursionDepth - 1;
				   when z is Error do (
					ret = z;
					break)
				   else (
		    	      		recursionDepth = recursionDepth + 1;
					ret = ff.fn(z,ff.env);
		    	      		recursionDepth = recursionDepth - 1;
					break))
			      is s:SpecialExpr do (
				   z := eval(b.rhs);
				   when z is Error do (
					ret = z;
					break)
				   else (
		    	      		recursionDepth = recursionDepth + 1;
					ret = applyEE(s.e,z);
		    	      		recursionDepth = recursionDepth - 1;
					break))
			      is Error do (
				   ret = left;
				   break)
			      else (
				   ret = binarymethod(left,b.rhs,AdjacentS);
				   break))
			 else (
		    	      recursionDepth = recursionDepth + 1;
			      ret = eval(tailCode);
		    	      recursionDepth = recursionDepth - 1;
			      break));
		    localFrame = saveLocalFrame;
		    if !f.notrecyclable && framesize < length(recycleBin) then (
			 -- clean it and recycle it
			 foreach x in f.values do x = nullE;
			 f.outerFrame = recycleBin.framesize;
			 f.frameID = -2;				    -- just to be tidy, not really needed
			 recycleBin.framesize = f;
			 );
		    when ret is err:Error do returnFromFunction(ret) else ret -- this check takes time, too!
		    )
	       else (
		    f := Frame(previousFrame,desc.frameID,framesize,false,
			 new Sequence len framesize do (
			      provide e;
			      while true do provide nullE));
		    localFrame = f;
		    recursionDepth = recursionDepth + 1;
		    ret := eval(model.body);			    -- don't bother with tail recursion here -- 21 arguments hardly ever happen!
		    recursionDepth = recursionDepth - 1;
		    localFrame = saveLocalFrame;
		    when ret is err:Error do returnFromFunction(ret) else ret -- this check takes time, too!
		    ))));
export applyFCE(fc:FunctionClosure,e:Expr):Expr := (
     -- single argument 'e' provided not a sequence, so framesize > 0 -- or should we check, for safety??
     if recursionDepth > recursionLimit then return RecursionLimit();
     previousFrame := fc.frame;
     model := fc.model;
     desc := model.desc;
     framesize := desc.framesize;
     if desc.numparms != 1 then return wrongModel1(model);
     saveLocalFrame := localFrame;
     if framesize < length(recycleBin) then (
	  f := recycleBin.framesize;
	  if f == f.outerFrame then (		    -- self-pointer distinguishes the last one
	       f = Frame(previousFrame,desc.frameID,framesize,false, new Sequence len framesize do ( provide e; while true do provide nullE));
	       )
	  else (
	       recycleBin.framesize = f.outerFrame;
	       f.outerFrame = previousFrame;
	       f.frameID = desc.frameID;
	       f.values.0 = e;
	       );
	  localFrame = f;
     	  recursionDepth = recursionDepth + 1;
	  ret := eval(model.body);
     	  recursionDepth = recursionDepth - 1;
	  localFrame = saveLocalFrame;
	  if !f.notrecyclable then (
	       -- clean it and recycle it
	       foreach x in f.values do x = nullE;
	       f.outerFrame = recycleBin.framesize;
	       f.frameID = -2;				    -- just to be tidy, not really needed
	       recycleBin.framesize = f;
	       );
	  when ret is err:Error do returnFromFunction(ret) else ret -- this check takes time, too!
	  )
     else (
	  f := Frame(previousFrame,desc.frameID,framesize,false,
	       new Sequence len framesize do (
		    provide e;
		    while true do provide nullE));
     	  localFrame = f;
     	  recursionDepth = recursionDepth + 1;
	  ret := eval(model.body);			    -- don't bother with tail recursion here -- 21 arguments hardly ever happen!
     	  recursionDepth = recursionDepth - 1;
	  localFrame = saveLocalFrame;
	  when ret is err:Error do returnFromFunction(ret) else ret -- this check takes time, too!
	  )
     );
export applyFCCS(c:FunctionClosure,cs:CodeSequence):Expr := (
     -- in this version we try to avoid allocating an array of exprs to
     -- hold the parameters, preferring to stuff them into the frame
     -- directly
     model := c.model;
     desc := model.desc;
     if recursionDepth > recursionLimit then RecursionLimit()
     else if desc.restargs
     then (
	  recursionDepth = recursionDepth + 1;
	  v := evalSequence(cs);
	  recursionDepth = recursionDepth - 1;
	  if evalSequenceHadError 
	  then (
	       tmp := evalSequenceErrorMessage;
	       evalSequenceHadError = false;
	       evalSequenceErrorMessage = nullE;
	       tmp)
	  else applyFCS(c,v)
	  )
     else if desc.numparms != length(cs)
     then WrongNumArgs(Code(model),desc.numparms,length(cs))
     else (
     	  previousFrame := c.frame;
     	  framesize := desc.framesize;
	  if framesize == 0 then (
	       saveLocalFrame := localFrame;
	       localFrame = previousFrame;
	       recursionDepth = recursionDepth + 1;
	       ret := eval(model.body);			    -- do tail recursion here
	       recursionDepth = recursionDepth - 1;
	       when ret is err:Error do ret = returnFromFunction(ret)
	       else nothing;
	       localFrame = saveLocalFrame;
	       ret
	       )
	  else (
     	       if framesize < length(recycleBin) then (
		    f := recycleBin.framesize;
		    previousStashedFrame := f.outerFrame;
		    if f == previousStashedFrame then (
		    	 haderror := false;
			 f = Frame(previousFrame,desc.frameID,framesize,false,
			      new Sequence len framesize do (
				   foreach code in cs do (
					codevalue := eval(code);
					when codevalue
					is Error do (
					     haderror = true;
					     errorreturn = codevalue;
					     while true do provide nullE;
					     )
					else provide codevalue;
					);
			      	   while true do provide nullE;));
			 if haderror then return errorreturn;
			 )
		    else (
			 recycleBin.framesize = previousStashedFrame;
			 f.outerFrame = previousFrame;
			 f.frameID = desc.frameID;
			 foreach code at i in cs do (
			      codevalue := eval(code);
			      when codevalue
			      is Error do return codevalue
			      else f.values.i = codevalue;
			      );
			 );
		    saveLocalFrame := localFrame;
		    localFrame = f;
		    recursionDepth = recursionDepth + 1;
		    ret := eval(model.body);
		    recursionDepth = recursionDepth - 1;
		    when ret is err:Error do ret = returnFromFunction(ret)
		    else nothing;
		    localFrame = saveLocalFrame;
		    if !f.notrecyclable then (
			 foreach x in f.values do x = nullE;
			 f.outerFrame = recycleBin.framesize;
			 f.frameID = -2;				    -- just to be tidy, not really needed
			 recycleBin.framesize = f;
			 );
		    ret
		    )
	       else (
		    saveLocalFrame := localFrame;
		    haderror := false;
		    recursionDepth = recursionDepth + 1;
		    f := Frame(previousFrame,desc.frameID,framesize,false,
			 new Sequence len framesize do (
			      foreach code in cs do (
				   codevalue := eval(code);
				   when codevalue 
				   is Error do (
					haderror = true;
					errorreturn = codevalue;
					while true do provide nullE;
					)
				   else provide codevalue;
				   );
			      while true do provide nullE));
		    recursionDepth = recursionDepth - 1;
		    if haderror then return errorreturn;
		    localFrame = f;
		    recursionDepth = recursionDepth + 1;
		    ret := eval(model.body);
		    recursionDepth = recursionDepth - 1;
		    when ret is err:Error do ret = returnFromFunction(ret)
		    else nothing;
		    localFrame = saveLocalFrame;
		    ret
		    )
	       )
	  )
     );

--Apply an Expr f to a Sequence v
export applyES(f:Expr,v:Sequence):Expr := (
     when f
     is ff:CompiledFunction do ff.fn(Expr(v))
     is ff:CompiledFunctionClosure do ff.fn(Expr(v),ff.env)
     is c:FunctionClosure do applyFCS(c,v)
     is s:SpecialExpr do applyES(s.e,v)
     else buildErrorPacket("expected a function"));


--Apply an Expr f to Expr e
export applyEE(f:Expr,e:Expr):Expr := (
     when f
     is ff:CompiledFunction do ff.fn(e)
     is ff:CompiledFunctionClosure do ff.fn(e,ff.env)
     is c:FunctionClosure do (
	  when e
	  is v:Sequence do applyFCS(c,v)
	  else applyFCE(c,e)
	  )
     is s:SpecialExpr do applyEE(s.e,e)
     else buildErrorPacket("expected a function"));
--------
-- could optimize later
export applyEEE(g:Expr,e0:Expr,e1:Expr):Expr := (
     -- was simply apply(f,Expr(Sequence(e0,e1)))
     when g
     is ff:CompiledFunction do ff.fn(Expr(Sequence(e0,e1)))
     is ff:CompiledFunctionClosure do ff.fn(Expr(Sequence(e0,e1)),ff.env)
     is s:SpecialExpr do applyEEE(s.e,e0,e1)
     is c:FunctionClosure do (
	  model := c.model;
	  desc := model.desc;
	  if desc.restargs
	  then applyFCS(c,Sequence(e0,e1))
	  else if desc.numparms != 2
	  then WrongNumArgs(Code(model),desc.numparms,2)
	  else if recursionDepth > recursionLimit then RecursionLimit()
	  else (
	       previousFrame := c.frame;
	       framesize := desc.framesize;
	       if framesize < length(recycleBin) then (
		    f := recycleBin.framesize;
		    previousStashedFrame := f.outerFrame;
		    if f == previousStashedFrame then (
			 f = Frame(previousFrame,desc.frameID,framesize,false,
			      new Sequence len framesize do (
				   provide e0;
				   provide e1;
				   while true do provide nullE;
				   )
			      );
			 )
		    else (
			 recycleBin.framesize = previousStashedFrame;
			 f.outerFrame = previousFrame;
			 f.frameID = desc.frameID;
			 f.values.0 = e0;
			 f.values.1 = e1;
			 );
		    saveLocalFrame := localFrame;
		    localFrame = f;
		    recursionDepth = recursionDepth + 1;
		    ret := eval(model.body);
		    recursionDepth = recursionDepth - 1;
		    when ret is err:Error do ret = returnFromFunction(ret) else nothing;
		    localFrame = saveLocalFrame;
		    if !f.notrecyclable then (
			 foreach x in f.values do x = nullE;
			 f.outerFrame = recycleBin.framesize;
			 f.frameID = -2;				    -- just to be tidy, not really needed
			 recycleBin.framesize = f;
			 );
		    ret
		    )
	       else (
		    saveLocalFrame := localFrame;
		    f := Frame(previousFrame,desc.frameID,framesize,false,
			 new Sequence len framesize do (
			      provide e0;
			      provide e1;
			      while true do provide nullE));
		    localFrame = f;
		    recursionDepth = recursionDepth + 1;
		    ret := eval(model.body);
		    recursionDepth = recursionDepth - 1;
		    when ret is err:Error do ret = returnFromFunction(ret) else nothing;
		    localFrame = saveLocalFrame;
		    ret
		    )
	       )
	  )
     else buildErrorPacket("expected a function"));
export applyEEEE(g:Expr,e0:Expr,e1:Expr,e2:Expr):Expr := (
     -- was simply apply(f,Expr(Sequence(e0,e1,e2)));
     when g
     is ff:CompiledFunction do ff.fn(Expr(Sequence(e0,e1,e2)))
     is ff:CompiledFunctionClosure do ff.fn(Expr(Sequence(e0,e1,e2)),ff.env)
     is s:SpecialExpr do applyEEEE(s.e,e0,e1,e2)
     is c:FunctionClosure do (
	  model := c.model;
	  desc := model.desc;
	  if desc.restargs
	  then applyFCS(c,Sequence(e0,e1,e2))
	  else if desc.numparms != 3
	  then WrongNumArgs(Code(model),desc.numparms,3)
	  else if recursionDepth > recursionLimit then RecursionLimit()
	  else (
	       previousFrame := c.frame;
	       framesize := desc.framesize;
	       if framesize < length(recycleBin) then (
		    f := recycleBin.framesize;
		    previousStashedFrame := f.outerFrame;
		    if f == previousStashedFrame then (
			 f = Frame(previousFrame,desc.frameID,framesize,false,
			      new Sequence len framesize do (
				   provide e0;
				   provide e1;
				   provide e2;
				   while true do provide nullE;
				   )
			      );
			 )
		    else (
			 recycleBin.framesize = previousStashedFrame;
			 f.outerFrame = previousFrame;
			 f.frameID = desc.frameID;
			 f.values.0 = e0;
			 f.values.1 = e1;
			 f.values.2 = e2;
			 );
		    saveLocalFrame := localFrame;
		    localFrame = f;
		    recursionDepth = recursionDepth + 1;
		    ret := eval(model.body);
		    recursionDepth = recursionDepth - 1;
		    when ret is err:Error do ret = returnFromFunction(ret) else nothing;
		    localFrame = saveLocalFrame;
		    if !f.notrecyclable then (
			 foreach x in f.values do x = nullE;
			 f.outerFrame = recycleBin.framesize;
			 f.frameID = -2;				    -- just to be tidy, not really needed
			 recycleBin.framesize = f;
			 );
		    ret)
	       else (
		    saveLocalFrame := localFrame;
		    f := Frame(previousFrame,desc.frameID,framesize,false,
			 new Sequence len framesize do (
			      provide e0;
			      provide e1;
			      provide e2;
			      while true do provide nullE));
		    localFrame = f;
		    recursionDepth = recursionDepth + 1;
		    ret := eval(model.body);
		    recursionDepth = recursionDepth - 1;
		    when ret is err:Error do ret = returnFromFunction(ret) else nothing;
		    localFrame = saveLocalFrame;
		    ret)))
     else buildErrorPacket("expected a function"));     

-----------------------------------------------------------------------------

export unarymethod(rhs:Code,methodkey:SymbolClosure):Expr := (
     right := eval(rhs);
     when right is Error do right
     else (
	  method := lookup(Class(right),Expr(methodkey),methodkey.symbol.hash);
	  if method == nullE then MissingMethod(methodkey)
	  else applyEE(method,right)));
export binarymethod(lhs:Code,rhs:Code,methodkey:SymbolClosure):Expr := (
     left := eval(lhs);
     when left is Error do left
     else (
	  right := eval(rhs);
	  when right is Error do right
	  else (
	       method := lookupBinaryMethod(Class(left),Class(right),Expr(methodkey),
		    methodkey.symbol.hash);
	       if method == nullE then MissingMethodPair(methodkey,left,right)
	       else applyEEE(method,left,right))));
export binarymethod(left:Expr,rhs:Code,methodkey:SymbolClosure):Expr := (
     right := eval(rhs);
     when right is Error do right
     else (
	  method := lookupBinaryMethod(Class(left),Class(right),Expr(methodkey),
	       methodkey.symbol.hash);
	  if method == nullE then (
	       if methodkey == AdjacentS
	       then when left is f:SymbolClosure do buildErrorPacket("symbol '" + f.symbol.word.name + "' has not been defined as a function")
	       else MissingMethodPair(methodkey,left,right)
	       else MissingMethodPair(methodkey,left,right)
	       )
	  else applyEEE(method,left,right)));

-----------------------------------------------------------------------------

globalAssignmentHook(t:Symbol,oldvalue:Expr,newvalue:Expr):Expr := (
     method := lookup(Class(oldvalue),GlobalReleaseE);
     symbody := Expr(SymbolBody(t));
     sym := Expr(SymbolClosure(if t.thread then enlargeThreadFrame() else globalFrame, t)); -- too slow!
     -- top level hooks for assignment to a global variable
     g := lookup1(globalAssignmentHooks,symbody);
     if g != notfoundE then (
	  y := when g
	  is s:List do (
	       foreach f in s.v do (
		    r := applyEEE(f,sym,newvalue);
		    when r is Error do return r else nothing;
		    );
	       nullE)
	  is f:CompiledFunction do applyEEE(g,sym,newvalue)
	  is f:CompiledFunctionClosure do applyEEE(g,sym,newvalue)
	  is f:FunctionClosure do applyEEE(g,sym,newvalue)
	  is f:SpecialExpr do applyEEE(f.e,sym,newvalue)
	  else buildErrorPacket("expected global assignment hook for " + t.word.name + " to be a function or list of functions");
	  when y is Error do return y else nothing;
	  );
     if method != nullE then (
	  y := applyEEE(method,sym,oldvalue);
	  when y is Error do return y else nothing;
	  );
     method = lookup(Class(newvalue),GlobalAssignE);
     if method != nullE then (
	  y := applyEEE(method,sym,newvalue);
	  when y is Error do return y else nothing;
	  );
     nullE
     );

localAssignment(nestingDepth:int,frameindex:int,newvalue:Expr):Expr := ( -- frameID != 0
     f := localFrame;
     if nestingDepth == 0 then nothing
     else if nestingDepth == 1 then f = f.outerFrame
     else if nestingDepth == 2 then f = f.outerFrame.outerFrame
     else (
	  f = f.outerFrame.outerFrame.outerFrame;
	  nestingDepth = nestingDepth - 3;
	  while nestingDepth > 0 do ( nestingDepth = nestingDepth - 1; f = f.outerFrame );
	  );
     f.values.frameindex = newvalue;
     newvalue);

globalAssignment(frameindex:int,t:Symbol,newvalue:Expr):Expr := ( -- frameID = 0
     if t.Protected then return (
	  if t.position != dummyPosition
	  then buildErrorPacket("assignment to protected global variable '" + t.word.name + "', originally defined at " + tostring(t.position))
	  else buildErrorPacket("assignment to protected built-in global variable '" + t.word.name + "'")
	  );
     vals := (if t.thread then enlargeThreadFrame() else globalFrame).values;
     r := globalAssignmentHook(t,vals.frameindex,newvalue);
     when r is Error do return r else nothing;
     vals.frameindex = newvalue;
     newvalue);

globalAssignmentFun(x:globalAssignmentCode):Expr := (
     t := x.lhs;
     newvalue := eval(x.rhs);
     when newvalue is Error do return newvalue else nothing;
     globalAssignment(t.frameindex,t,newvalue));

ParallelAssignmentError(n:int):Expr := buildErrorPacket(
    "parallel assignment expected a sequence of length " + tostring(n));
ParallelAssignmentErrorAt(n:int):Expr := buildErrorPacket(
    "parallel assignment failure at argument " + tostring(n));
parallelAssignmentFun(x:parallelAssignmentCode):Expr := (
    nlhs := length(x.lhs);
    value := eval(x.rhs);
    when value is Error do return value else nothing;
    -- (x) = y should behave just like x = y
    if nlhs == 1 then (
	when value is a:Sequence do (
	    -- unless y is a sequence of length 1, then it behaves like x = y#0
	    if length(a) == 1 then nothing
	    else return ParallelAssignmentError(1))
	is a:List do (
	    if length(a.v) == 1 then nothing
	    else return ParallelAssignmentError(1))
	else value = seq(value));
    klass := sequenceClass;
    when value is a:List do (
	value = Expr(a.v);
	klass = a.Class)
    else nothing;
    when value
    is values:Sequence do (
	if nlhs == length(values) then (
	    pos := codePosition(x.rhs);
	    e := nullE;
	    result := new Sequence len nlhs at i do provide (
		when e is Error do nullE
		else (
		    c := Code(evaluatedCode(values.i, pos));
		    r := when x.lhs.i
		    is y:globalMemoryReferenceCode do (
			globalAssignment(y.var.frameindex, y.var, values.i))
		    is y:localMemoryReferenceCode do (
			localAssignment(y.nestingDepth, y.frameindex, values.i))
		    is y:threadMemoryReferenceCode do (
			globalAssignment(y.var.frameindex, y.var, values.i))
		    is y:binaryCode do (
			codeseq := CodeSequence(
			    convertGlobalOperator(y.oper), y.lhs, y.rhs, c);
			if x.colon then InstallMethodFun(codeseq)
			else (
			    if y.oper == DotS.symbol || y.oper == SharpS.symbol
			    then AssignElemFun(y.lhs, y.rhs, c)
			    else InstallValueFun(codeseq)))
		    is y:adjacentCode do (
			codeseq := CodeSequence(
			    convertGlobalOperator(AdjacentS.symbol),
			    y.lhs, y.rhs, c);
			if x.colon then InstallMethodFun(codeseq)
			else InstallValueFun(codeseq))
		    is y:unaryCode do (
			oper := convertGlobalOperator(y.oper);
			if x.colon then UnaryInstallMethodFun(oper, y.rhs, c)
			else UnaryInstallValueFun(oper, y.rhs, c))
		    is y:sequenceCode do (
			parallelAssignmentFun(parallelAssignmentCode(x.colon,
				y.x, c, y.position)))
		    is y:listCode do (
			parallelAssignmentFun(parallelAssignmentCode(x.colon,
				y.y, c, y.position)))
		    is y:arrayCode do (
			parallelAssignmentFun(parallelAssignmentCode(x.colon,
				y.z, c, y.position)))
		    is y:angleBarListCode do (
			parallelAssignmentFun(parallelAssignmentCode(x.colon,
				y.t, c, y.position)))
		    is y:newCode do (
			if x.colon
			then AssignNewFun(y.newClause, c)
			else ParallelAssignmentErrorAt(i + 1))
		    is y:newOfCode do (
			if x.colon
			then AssignNewOfFun(y.newClause, y.ofClause, c)
			else ParallelAssignmentErrorAt(i + 1))
		    is y:newFromCode do (
			if x.colon
			then AssignNewFromFun(y.newClause, y.fromClause, c)
			else ParallelAssignmentErrorAt(i + 1))
		    is y:newOfFromCode do (
			if x.colon
			then AssignNewOfFromFun(CodeSequence(
				y.newClause, y.ofClause, y.fromClause, c))
			else ParallelAssignmentErrorAt(i + 1))
		    is nullCode do values.i
		    else ParallelAssignmentErrorAt(i + 1);
		    when r
		    is Error do (
			e = r;
			nullE)
		    else r));
	    when e
	    is Error do e
	    else if nlhs == 1 then result.0
	    else (
		if klass == sequenceClass then Expr(result)
		else list(klass, result)))
	else ParallelAssignmentError(nlhs))
    else ParallelAssignmentError(nlhs));

-- helper function used when evaluating tryCode and by null coalescion
-- tryCaughtError is false unless an (non-interrupting) error occurred
threadLocal tryCaughtError := false;
tryEval(c:Code):Expr := (
    oldSuppressErrors := SuppressErrors;
    SuppressErrors = true;
    p := eval(c);
    if !SuppressErrors then ( -- eval could have turned it off
	tryCaughtError = false)
    else (
	SuppressErrors = oldSuppressErrors;
	when p
	is err:Error do (
	    if (
		err.message == breakMessage           ||
		err.message == returnMessage          ||
		err.message == continueMessage        ||
		err.message == continueMessageWithArg ||
		err.message == unwindMessage          ||
		err.message == throwMessage)
	    then tryCaughtError = false
	    else tryCaughtError = true)
	else tryCaughtError = false);
    p);

evalTryCode(c:tryCode):Expr := (
    ret := tryEval(c.code);
    -- certain errors should not be caught, see above
    if !tryCaughtError then when ret is Error do ret
    -- then ...
    else if c.thenClause != NullCode then eval(c.thenClause) else ret
    -- else ...
    else if c.elseClause != NullCode then eval(c.elseClause)
    -- except .. do ...
    else if c.doClause   != NullCode then (
	when ret is err:Error do (
	    localFrame = Frame(
		localFrame, c.frameID, c.framesize, false,
		new Sequence len c.framesize do provide nullE);
	    -- variable specified by "except"
	    localFrame.values.0 = toExpr(err);
	    p := eval(c.doClause);
	    localFrame = localFrame.outerFrame;
	    p)
	-- shouldn't happen since tryCaughtError is only true when ret is an Error
	else buildErrorPacket("internal error: unable to catch error"))
    else nullE);

trapfun(c:Code):Expr := (
    ret := tryEval(c);
    if !tryCaughtError
    then when ret is     Error do ret else seq(ret,   nullE)
    else when ret is err:Error do          seq(nullE, toExpr(err))
    -- shouldn't happen since tryCaughtError is only true when ret is an Error
    else buildErrorPacket("internal error: unable to trap error"));
setupop(trapS, trapfun);

nullify(c:Code):Expr := (
    e := tryEval(c);
    if !tryCaughtError
    then (
	when e
	is Nothing do e
	else (
	    f := lookup(Class(e), QuestionQuestionS);
	    if f == nullE then e
	    else applyEE(f, e)))
    else nullE);

nullCoalescion(lhs:Code,rhs:Code):Expr := (
    e := nullify(lhs);
    when e
    is Nothing do eval(rhs)
    else e);
setup(QuestionQuestionS, nullify, nullCoalescion);

-- TODO: is there a better way to declare this?
augmentedAssignmentFun(c:augmentedAssignmentCode):Expr;
header "static parse_Expr augmentedAssignmentFun(parse_augmentedAssignmentCode c);";
augmentedParallelAssignmentFun(oper:Symbol, lhs:CodeSequence, rhs:Code):Expr:= (
    n := length(lhs);
    rexpr := eval(rhs);
    when rexpr
    is Error do return rexpr else nothing;
    if n == 1 then rexpr = seq(rexpr);
    when rexpr
    is rvals:Sequence do (
	if length(rvals) == n then (
	    pos := codePosition(rhs);
	    e := nullE;
	    result := new Sequence len n at i do provide (
		when e is Error do nullE
		else (
		    r := augmentedAssignmentFun(augmentedAssignmentCode(oper,
			    lhs.i, Code(evaluatedCode(rvals.i, pos)), pos));
		    when r is Error do (
			e = r;
			nullE)
		    else r));
	    when e
	    is Error do e
	    else if n == 1 then result.0 else Expr(result)))
    else ParallelAssignmentError(n));

HashTableOrNull := HashTable or null;

maybeUnlock(x:HashTableOrNull):void := (
    when x
    is y:HashTable do unlockHashTable(y)
    else nothing);

augmentedAssignmentFun(x:augmentedAssignmentCode):Expr := (
    when lookup(x.oper.word, augmentedAssignmentOperatorTable)
    is null do buildErrorPacket("unknown augmented assignment operator")
    is s:Symbol do (
	-- parallel assignment?
	when x.lhs
	is y:sequenceCode do (
	    return augmentedParallelAssignmentFun(x.oper, y.x, x.rhs))
	is y:listCode do (
	    return augmentedParallelAssignmentFun(x.oper, y.y, x.rhs))
	is y:arrayCode do (
	    return augmentedParallelAssignmentFun(x.oper, y.z, x.rhs))
	is y:angleBarListCode do (
	    return augmentedParallelAssignmentFun(x.oper, y.t, x.rhs))
	else nothing;
	-- evaluate the left-hand side first
	lexpr := dummyExpr;
        -- if there's a table for the left hand side, it's stored here
        table:HashTableOrNull := null();
        key := dummyExpr;
        --if we encoute a hash table and need to lock, we should evaluate the right hand side first
        rexpr := dummyExpr;
	if s.word.name === "??" -- x ??= y is treated like x ?? (x = y)
	then (
	    e := nullify(x.lhs);
	    when e
	    is Nothing do nothing
	    else return e)
	else (
            --check if we are assiging to a lookup into something
            when x.lhs is
            y:binaryCode do(
                if y.oper == DotS.symbol || y.oper == SharpS.symbol
	        then (
                    target := eval(y.lhs);
                    when target
                    is targetTable:HashTable do (
                       table = targetTable;
                       rexpr = eval(x.rhs);
                       when rexpr is e:Error do return rexpr
                       else nothing;
                       if y.oper == DotS.symbol then (
                           --this replicates dotfun from actors5.d but using the special version of lookup
                           when y.rhs
                           is r:globalSymbolClosureCode do (
                               key = Expr(SymbolClosure(globalFrame,r.symbol));
                               lexpr = lookupAndLockHashTable(targetTable,key))
                           else lexpr = printErrorMessageE(y.rhs,"expected a symbol")) -- using printErrorMessageE to replicate what dotfun in actors5.d does
                       else if y.oper == SharpS.symbol then (
                           key = eval(y.rhs);
                           lexpr = lookupAndLockHashTable(targetTable,key))
                       else (
                           --This case should be impossible
                           error("internal error: invalid augmented assignment operator");))
                    else (
                        --reconstruct the binary code with the already evaluated y.lhs
                        targetCode := Code(evaluatedCode(target, codePosition(y.lhs)));
                        lexpr = eval(Code(binaryCode(y.oper,targetCode,y.rhs,y.position)))))
                else
                    lexpr = eval(x.lhs))
            else
                lexpr = eval(x.lhs));
	when lexpr is e:Error do (
	    return lexpr)
	else nothing;
	-- check if user-defined method exists
	meth := lookup(Class(lexpr), Expr(SymbolClosure(globalFrame, x.oper)));
	if meth != nullE then (
	    if rexpr == dummyExpr then rexpr = eval(x.rhs);
	    when rexpr is e:Error do (
		maybeUnlock(table);
		return rexpr)
	    else nothing;
	    r := applyEEE(meth, lexpr, rexpr);
	    when r
	    is s:SymbolClosure do (
		if s.symbol.word.name === "Default" then nothing
		else (
                    maybeUnlock(table);
		    return r))
	    else (
                maybeUnlock(table);
		return r));
	-- if not, use default behavior
	c := (
            rcode := if rexpr == dummyExpr then x.rhs else Code(evaluatedCode(rexpr, codePosition(x.rhs)));
	    if s.word.name === "??" then rcode
	    else Code(binaryCode(s,
		    Code(evaluatedCode(lexpr, codePosition(x.lhs))),
		    rcode, x.position)));
	when x.lhs
	is y:globalMemoryReferenceCode do (
	    r := eval(c);
	    when r is Error do r
	    else globalAssignment(y.var.frameindex, y.var, r))
	is y:localMemoryReferenceCode do (
	    r := eval(c);
	    when r is Error do r
	    else localAssignment(y.nestingDepth, y.frameindex, r))
	is y:threadMemoryReferenceCode do (
	    r := eval(c);
	    when r is Error do r
	    else globalAssignment(y.var.frameindex, y.var, r))
	is y:binaryCode do (
	    if y.oper == DotS.symbol || y.oper == SharpS.symbol
	    then (
                when table
                is hashTable:HashTable do (
                    r := eval(c);
                    when r is Error do (
                        unlockHashTable(hashTable);
                        r)
                    else updateAndUnlockHashTable(hashTable,key,r))
                else (
		    z := AssignElemFun(y.lhs, y.rhs, c);
		    z))
	    else InstallValueFun(CodeSequence(
		    convertGlobalOperator(y.oper), y.lhs, y.rhs, c)))
	is y:adjacentCode do (
	    InstallValueFun(CodeSequence(
		    convertGlobalOperator(AdjacentS.symbol), y.lhs, y.rhs, c)))
	is y:unaryCode do (
	    UnaryInstallValueFun(convertGlobalOperator(y.oper), y.rhs, c))
	is nullCode do eval(c) -- for use w/ parallel assignment
	else buildErrorPacket(
	    "augmented assignment not implemented for this code")));

-----------------------------------------------------------------------------
steppingFurther(c:Code):bool := steppingFlag && (
    if finishTargetDepth > 0 then return recursionDepth > finishTargetDepth;
     p := codePosition(c);
     if p == dummyPosition || p.loadDepth < errorDepth then return true;
     if stepCount >= 0 then (
	  if lastCodePosition.filename != p.filename
	  || lastCodePosition.lineF != p.lineF
	  then (
     	       stepCount = stepCount - 1;
     	       lastCodePosition.filename = p.filename;
	       lastCodePosition.lineF = p.lineF;
	       if debugLevel == 1001 && stepCount >= 0 then printErrorMessage(p,"--evaluating: "+present(tostring(c)));
	       );
	  stepCount >= 0)
     else if microStepCount >= 0 then (
     	  if lastCode != c then (
	       microStepCount = microStepCount - 1;
	       lastCode = c;
	       if microStepCount >= 0 then printErrorMessage(p,"--evaluating: "+present(tostring(c)));
	       );
	  microStepCount >= 0)
     else false);

handleError(c:Code,e:Expr):Expr := (
     when e is err:Error do (
	  p := codePosition(c);
	  -- TODO: consider splitting SuppressErrors and the message errors
	  if SuppressErrors
	  || err.message == returnMessage
	  || err.message == continueMessage || err.message == continueMessageWithArg
	  || err.message == stepMessage || err.message == stepMessageWithArg
	  || err.message == breakMessage
	  || err.message == unwindMessage
	  || err.message == throwMessage
	  || err.message == finishMessage
	  then (
	       -- an error message that is really being used to transfer control must be passed up the line
	       -- the position is plugged in just in case it's unhandled
	       if err.position == dummyPosition then err.position = p;
	       return e;
	       );
	  clearAllFlags();
	  clearAlarm();
	  if p.loadDepth >= errorDepth && !err.position === p then (
	       oldReportFrame := err.frame;
	       err.frame = noRecycle(localFrame);
	       err.position = p;
	       if !err.printed || backtrace && localFrame != oldReportFrame then (
		    if debuggingMode && !stopIfError && (! (p.filename === "stdio")) then (
			 if !err.printed then printError(err);
			 z := debuggerpointer(localFrame,c);
			 when z is z:Error do (
			      if z.message == breakMessage then buildErrorPacket(unwindMessage)
			      else if z.message == returnMessage then (
				   setSteppingFlag();
     	       	    	      	   lastCodePosition.filename = "";
				   z.value)
			      else if z.message == stepMessageWithArg || z.message == stepMessage then (
				   setSteppingFlag();
     	       	    	      	   lastCodePosition.filename = "";
				   stepCount = (
					when z.value is step:ZZcell do
					if isInt(step) then toInt(step) else 1
					else 1);
				   if stepCount < 0 then (
					microStepCount = - stepCount;
					stepCount = -1;
					);
				   eval(c))
			      else if z.message == continueMessage then eval(c)
			      else if z.message == finishMessage   then (
				  finishTargetDepth = recursionDepth - 1;
				  setSteppingFlag();
				  eval(c)
				  )
			      else e)
			 else e)
		    else (
			 printError(err);
			 e))
	       else e)
	  else (
	       if p != dummyPosition then err.position = p;
	       e))
     else e);

export eval(c:Code):Expr := (
    if profiling -- see evalprof in profiling.dd
    then Ccode(Expr, "evaluate_evalprofpointer(", c, ")")
    else Ccode(Expr, "evaluate_evalraw(", c, ")"));
export evalraw(c:Code):Expr := (
    -- # typical value: symbol SPACE, Function, Thing, Thing
     -- better would for cancellation requests to set exceptionFlag:
     -- Ccode(void,"pthread_testcancel()");
     e := (
	  -- at some point we should check !steppingFurther(c)
	  if test(exceptionFlag) && !steppingFurther(c) then (    -- compare this code to the code in evalexcept() below
	       if steppingFlag then (
		    clearSteppingFlag();
		    buildErrorPacket(steppingMessage))
	       else if alarmedFlag then (
		    clearAlarmedFlag();
		    buildErrorPacket(alarmMessage))
	       else if test(interruptedFlag) then (
		    SuppressErrors = false;
		    clearInterruptFlag();
		    buildErrorPacket(interruptMessage))
	       else (
		    SuppressErrors = false;
		    clearAllFlags();
		    buildErrorPacket("unknown exception")
		    ))
	  else when c
	  is u:unaryCode do u.oper.unary(u.rhs)
	  is b:binaryCode do b.oper.binary(b.lhs,b.rhs)
	  is b:adjacentCode do (
	       left := eval(b.lhs);
	       when left
	       is fc:FunctionClosure do applyFCC(fc,b.rhs)
	       is ff:CompiledFunction do (
		    z := eval(b.rhs);
		    when z is Error do z
		    else ff.fn(z))
	       is ff:CompiledFunctionClosure do (
		    z := eval(b.rhs);
		    when z is Error do z
		    else ff.fn(z,ff.env))
	       is s:SpecialExpr do (
		    when s.e
		    is fc:FunctionClosure do applyFCC(fc,b.rhs)
		    is ff:CompiledFunction do ( z := eval(b.rhs); when z is Error do z else ff.fn(z))
		    is ff:CompiledFunctionClosure do ( z := eval(b.rhs); when z is Error do z else ff.fn(z,ff.env))
     	       	    else binarymethod(left,b.rhs,AdjacentS))
	       is Error do left
	       else binarymethod(left,b.rhs,AdjacentS))
	  is m:functionCode do (
	       fc := FunctionClosure(noRecycle(localFrame),m,hash_t(0));
	       fc.hash = hashFromAddress(Expr(fc));
	       return Expr(fc))
	  is r:localMemoryReferenceCode do (
	       f := localFrame;
	       nd := r.nestingDepth;
	       if nd == 0 then nothing
	       else if nd == 1 then f = f.outerFrame
	       else if nd == 2 then f = f.outerFrame.outerFrame
	       else (
		    f = f.outerFrame.outerFrame.outerFrame;
		    nd = nd - 3;
		    while nd > 0 do ( nd = nd - 1; f = f.outerFrame );
		    );
	       if r.frameindex>=length(f.values) then buildErrorPacket("frame error")
	       else return f.values.(r.frameindex))
	  is r:globalMemoryReferenceCode do return globalFrame.values.(r.var.frameindex)
	  is r:threadMemoryReferenceCode do return (
	       i := r.var.frameindex;
	       v := threadFrame.values;
	       if i < length(v) then v.i else nullE)
	  is x:localAssignmentCode do (
	       newvalue := eval(x.rhs);
	       when newvalue is Error do return newvalue 
	       else localAssignment(x.nestingDepth,x.frameindex,newvalue))
	  is a:globalAssignmentCode do globalAssignmentFun(a)
	  is p:parallelAssignmentCode do parallelAssignmentFun(p)
	  is c:augmentedAssignmentCode do augmentedAssignmentFun(c)
	  is c:globalSymbolClosureCode do return Expr(SymbolClosure(globalFrame,c.symbol))
	  is c:threadSymbolClosureCode do return Expr(SymbolClosure(threadFrame,c.symbol))
	  is c:tryCode do evalTryCode(c)
	  is c:catchCode do (
	       p := eval(c.code);
	       when p is err:Error do if err.message == throwMessage then err.value else p
	       else p)
	  is c:ifCode do (
	       p := eval(c.predicate);
	       when p is Error do p
	       else if p == True then eval(c.thenClause)
	       else if p == False then eval(c.elseClause)
	       else printErrorMessageE(c.predicate,"expected true or false"))
	  is r:localSymbolClosureCode do (
	       f := localFrame;
	       nd := r.nestingDepth;
	       if nd == 0 then nothing
	       else if nd == 1 then f = f.outerFrame
	       else if nd == 2 then f = f.outerFrame.outerFrame
	       else (
		    f = f.outerFrame.outerFrame.outerFrame;
		    nd = nd - 3;
		    while nd > 0 do ( nd = nd - 1; f = f.outerFrame );
		    );
	       noRecycle(f);
	       return Expr(SymbolClosure(f,r.symbol)))
	  is b:ternaryCode do b.f(b.arg1,b.arg2,b.arg3)
	  is b:multaryCode do b.f(b.args)
	  is c:evaluatedCode do return c.expr
	  is c:forCode do return evalForCode(c)
	  is c:whileListDoCode do evalWhileListDoCode(c)
	  is c:whileDoCode do evalWhileDoCode(c)
	  is c:whileListCode do evalWhileListCode(c)
	  is c:newCode do NewFun(c.newClause)
	  is c:newOfCode do NewOfFun(c.newClause,c.ofClause)
	  is c:newFromCode do NewFromFun(c.newClause,c.fromClause)
	  is c:newOfFromCode do NewOfFromFun(c.newClause,c.ofClause,c.fromClause)
	  is nullCode do return nullE
	  is v:realCode do return Expr(RRcell(v.x))
	  is v:integerCode do return Expr(ZZcell(v.x))
	  is v:stringCode do return Expr(stringCell(v.x))
     	  is v:Error do Expr(v)
	  is v:semiCode do (
	       w := v.w;
	       n := length(w);				    -- at least 2
	       r := eval(w.0);
	       when r is Error do r else (
	       	    r = eval(w.1);
	       	    when r is Error do r else (
	       		 if n == 2 then return r;
	       		 r = eval(w.2);
	       		 when r is Error do r else (
			      if n == 3 then return r;
			      r = eval(w.3);
			      when r is Error do r else (
				   if n == 4 then return r;
				   r = eval(w.4);
				   when r is Error do r else (
					i := 5;
					while i < n do (
					     r = eval(w.i);
					     i = when r is Error do n else i+1;
					     );
					r))))))
	  is v:sequenceCode do (
	       if length(v.x) == 0 then return emptySequence;
	       r := evalSequence(v.x);
	       if evalSequenceHadError 
	       then (
	       	    tmp := evalSequenceErrorMessage;
	       	    evalSequenceHadError = false;
	       	    evalSequenceErrorMessage = nullE;
	       	    tmp)
	       else Expr(r))
	  is v:listCode do (
	       if length(v.y) == 0 then return emptyList;
	       r := evalSequence(v.y);
	       if evalSequenceHadError 
	       then (
	       	    tmp := evalSequenceErrorMessage;
	       	    evalSequenceHadError = false;
	       	    evalSequenceErrorMessage = nullE;
	       	    tmp)
	       else list(r))
	  is v:arrayCode do (
	       if length(v.z) == 0 then return emptyArray;
	       r := evalSequence(v.z);
	       if evalSequenceHadError 
	       then (
	       	    tmp := evalSequenceErrorMessage;
	       	    evalSequenceHadError = false;
	       	    evalSequenceErrorMessage = nullE;
	       	    tmp)
	       else Array(r)
	       )
	  is v:angleBarListCode do (
	       if length(v.t) == 0 then return emptyAngleBarList;
	       r := evalSequence(v.t);
	       if evalSequenceHadError 
	       then (
	       	    tmp := evalSequenceErrorMessage;
	       	    evalSequenceHadError = false;
	       	    evalSequenceErrorMessage = nullE;
	       	    tmp)
	       else AngleBarList(r)
	       ));
     when e is Error do handleError(c,e) else e);

export evalexcept(c:Code):Expr := (
     -- printErrorMessage(codePosition(c),"--evaluating: "+present(tostring(c)));
     e := eval(c);
     if test(exceptionFlag) then (				    -- compare this code to the code at the top of eval() above
	  if alarmedFlag then (
	       clearAlarmedFlag();
	       printErrorMessageE(c,alarmMessage))
	  else if test(interruptedFlag) then (
	       SuppressErrors = false;
	       clearInterruptFlag();
	       printErrorMessageE(c,interruptMessage))
	  else if steppingFlag then (
	       clearSteppingFlag();
	       printErrorMessageE(c,"--done stepping, returning to top level");
	       e)
	  else (
	       SuppressErrors = false;
	       clearAllFlags();
	       printErrorMessageE(c,"unknown exception")))
     else e);

export eval(f:Frame,c:Code):Expr := (
     saveLocalFrame := localFrame;
     localFrame = f;
     ret := evalexcept(c);
     localFrame = saveLocalFrame;
     ret);

shieldfun(a:Code):Expr := (
     if interruptShield then eval(a)
     else (
     	  interruptPending = test(interruptedFlag);
     	  interruptShield = true;
     	  ret := eval(a);
     	  interruptShield = false;
     	  store(interruptedFlag, interruptPending);
     	  determineExceptionFlag();
	  if test(interruptedFlag) && !stdIO.inisatty then (
     	       endLine(stdError);
	       stderr << "interrupted" << endl;
	       exit(1);
	       );
     	  ret));
setupop(shieldS,shieldfun);     

returnFun(a:Code):Expr := (
     e := if a == dummyCode then nullE else eval(a);
     when e is Error do e else Expr(Error(dummyPosition,returnMessage,e,false,dummyFrame)));
setupop(returnS,returnFun);

throwFun(a:Code):Expr := (
     e := eval(a);
     when e is Error do e else Expr(Error(dummyPosition,throwMessage,e,false,dummyFrame)));
setupop(throwS,throwFun);

continueFun(a:Code):Expr := (
     e := if a == dummyCode then nullE else eval(a);
     when e is Error do e else Expr(Error(dummyPosition,
	       if a == dummyCode then continueMessage else continueMessageWithArg,
	       e,false,dummyFrame)));
setupop(continueS,continueFun);

export stepFun(a:Code):Expr := (
     e := if a == dummyCode then nullE else eval(a);
     when e is Error do e else (
	  Expr(Error(dummyPosition,
	       if a == dummyCode then stepMessage else stepMessageWithArg,
	       e,false,dummyFrame))));
setupop(stepS,stepFun);

breakFun(a:Code):Expr := (
     e := if a == dummyCode then dummyExpr else eval(a);
     when e is Error do e else Expr(Error(dummyPosition,breakMessage,e,false,dummyFrame)));
setupop(breakS,breakFun);

finishFun(a:Code):Expr := (
     e := if a == dummyCode then nullE else eval(a);
     when e is Error do e else Expr(Error(dummyPosition,finishMessage,e,false,dummyFrame)));
setupop(finishS,finishFun);

addTestS := setupvar("addTest", nullE); -- will be overwritten in testing.m2
testfun(c:Code):Expr := (
    r := applyEE(
	getGlobalVariable(addTestS),
	seq(eval(c), locate(codePosition(c))));
    when r is Error do r else nullE);
setupop(TestS, testfun);

assigntofun(lhs:Code,rhs:Code):Expr := (
    left := eval(lhs);
    when left is Error do return left else (
	right := eval(rhs);
	when right is Error do return right else (
	    when left is s:SymbolClosure do (
		sym := s.symbol;
		symbody := Expr(SymbolBody(sym));
		-- see syms and store in actors5.d
		if lookup1Q(globalAssignmentHooks, symbody) then (
		    vals := (if sym.thread then enlargeThreadFrame() else globalFrame).values;
		    globalAssignment(sym.frameindex, sym, right))
		else if sym.Protected then buildErrorPacket("assignment to protected variable '" + sym.word.name + "'")
		else (
		    enlargeThreadFrame(); -- TODO: what does this do?
		    s.frame.values.(sym.frameindex) = right;
		    right))
	    else (
		assignmethod := lookup(Class(left), LeftArrowE); -- method for x <- y is looked up under (symbol <-, class x)
		if assignmethod == nullE then buildErrorPacket("'<-': no method for object on left")
		else applyEEE(assignmethod, left, right)))));
setup(LeftArrowS,assigntofun);

idfun(e:Expr):Expr := e;
setupfun("identity",idfun);
-- # typical value: scanPairs, HashTable, Function, Nothing
export scanpairs(f:Expr,obj:HashTable):Expr := (	-- obj is not Mutable
     foreach bucket in obj.table do (
	  p := bucket;
	  while true do (
	       if p == p.next then break;
	       v := applyEEE(f,p.key,p.value);
	       when v is Error do return v else nothing;
	       p = p.next;
	       ));
     nullE);

mpre():Expr := buildErrorPacket("applyPairs: expected function to return null, a sequence of length 2, or an option x=>y");
-- # typical value: applyPairs, HashTable, Function, HashTable
export mappairs(f:Expr,o:HashTable):Expr := (	-- o is not Mutable
     x := newHashTable(o.Class,o.parent);
     x.beingInitialized = true;
     foreach bucket in o.table do (
	  p := bucket;
	  while true do (
	       if p == p.next then break;
	       v := applyEEE(f,p.key,p.value);
	       when v 
	       is Error do return v
	       is Nothing do nothing
	       is b:List do (
		    if b.Class != optionClass then return mpre();
		    a := b.v;
		    if length(a) != 2 then return mpre();
		    when storeInHashTable(x,a.0,a.1) is e:Error do return Expr(e) else nothing)
	       is a:Sequence do (
		    if length(a) == 2
		    then (
			 ret := storeInHashTable(x,a.0,a.1);
			 when ret is Error do return ret else nothing;
			 )
		    else return mpre();
		    )
	       else return mpre();
	       p = p.next;
	       ));
     Expr(sethash(x,o.Mutable)));

-- # typical value: applyKeys, HashTable, Function, HashTable
export mapkeys(f:Expr,o:HashTable):Expr := (	-- o is not Mutable
     x := newHashTable(o.Class,o.parent);
     x.beingInitialized = true;
     foreach bucket in o.table do (
	  p := bucket;
	  while true do (
	       if p == p.next then break;
	       newkey := applyEE(f,p.key);
	       when newkey is Error do return newkey else nothing;
	       when storeInHashTableNoClobber(x,newkey,p.value)
	       is err:Error do return Expr(err) else nothing;
	       p = p.next;
	       ));
     Expr(sethash(x,o.Mutable)));
-- # typical value: applyKeys, HashTable, Function, Function, HashTable
export mapkeysmerge(f:Expr,o:HashTable,g:Expr):Expr := (	-- o is not Mutable
     x := newHashTable(o.Class,o.parent);
     x.beingInitialized = true;
     foreach bucket in o.table do (
	  p := bucket;
	  while true do (
	       if p == p.next then break;
	       newkey := applyEE(f,p.key);
	       when newkey is Error do return newkey else nothing;
	       h := hash(newkey);
	       val := lookup1(x,newkey,h);
	       if val != notfoundE then (
		  t := applyEEE(g,val,p.value);
		  when t is err:Error do (
			      if err.message != continueMessage then return t else remove(x,newkey); 
			      -- in case "continue" is executed in g,  remove the key
			      	   )
			      else (
				   storeInHashTable(x,newkey,h,t);
				   )
		  )
	       else (
		     storeInHashTable(x,newkey,h,p.value);
	       );
	       p = p.next;
	       ));
     Expr(sethash(x,o.Mutable)));
mapkeysfun(e:Expr):Expr := (
     when      e is a:Sequence do
     if        length(a) == 2 || length(a) == 3
     then when a.0 is o:HashTable 
     do        
     if        o.Mutable
     then      WrongArgImmutableHashTable()
     else      if length(a) == 2 then mapkeys(a.1,o) else mapkeysmerge(a.1,o,a.2)
     else      WrongArgHashTable(1)
     else      WrongNumArgs(2,3)
     else      WrongNumArgs(2,3));
setupfun("applyKeys",mapkeysfun);

-- # typical value: applyValues, HashTable, Function, HashTable
export mapvalues(f:Expr,o:HashTable):Expr := (	-- o is not Mutable
     x := newHashTable(o.Class,o.parent);
     x.beingInitialized = true;
     hadError := false;
     errm := nullE;
     x.numEntries = o.numEntries;
     x.table = new array(KeyValuePair) len length(o.table) do (
	  foreach bucket in o.table do (
	       p := bucket;
	       q := bucketEnd;
	       while p != p.next do (
		    newvalue := applyEE(f,p.value);
		    when newvalue is Error do (
			 errm = newvalue;
			 hadError = true;
			 while true do provide bucketEnd;
			 )
		    else nothing;
		    q = KeyValuePair(p.key,p.hash,newvalue,q);
		    p = p.next;
		    );
	       provide q;
	       );
	  );
     if hadError then return errm;
     Expr(sethash(x,o.Mutable)));
mapvaluesfun(e:Expr):Expr := (
     when      e is a:Sequence do
     if        length(a) == 2
     then when a.0 is o:HashTable 
     do        
     if        o.Mutable
     then      WrongArgImmutableHashTable()
     else      mapvalues(a.1,o)
     else      WrongArgHashTable(1)
     else      WrongNumArgs(2)
     else      WrongNumArgs(2));
setupfun("applyValues",mapvaluesfun);

merge(e:Expr):Expr := (
     when e is v:Sequence do (
	  if length(v) != 3 then return WrongNumArgs(3);
	  g := v.2;
	  when v.0 is x:HashTable do
	  when v.1 is y:HashTable do
	  if length(x.table) >= length(y.table) then (
	       z := copy(x);
	       z.Mutable = true;
	       z.beingInitialized = true;
	       if (y.Mutable) then lockRead(y.mutex);
	       foreach bucket in y.table do (
		    q := bucket;
		    while q != q.next do (
			 val := lookup1(z,q.key,q.hash);
			 if val != notfoundE then (
			      t := applyEEE(g,val,q.value);
			      when t is err:Error do (
			      	   if err.message != continueMessage then (
					if (y.Mutable) then unlock(y.mutex);
					return t)
				   else remove(z,q.key);
			      	   )
			      else (
				   storeInHashTable(z,q.key,q.hash,t);
				   )
			      )
			 else (
			      storeInHashTable(z,q.key,q.hash,q.value);
			      );
			 q = q.next));
	       if (y.Mutable) then unlock(y.mutex);
	       mut := x.Mutable && y.Mutable;
	       if x.parent == y.parent then (
		    z.Class = commonAncestor(x.Class,y.Class);
		    z.parent = x.parent;
		    )
	       else (
		    if mut then z.Class = mutableHashTableClass else z.Class = hashTableClass;
		    z.parent = nothingClass);
	       Expr(sethash(z,mut)))
	  else (
	       z := copy(y);
	       z.Mutable = true;
	       z.beingInitialized = true;
	       if (x.Mutable) then lockRead(x.mutex);
	       foreach bucket in x.table do (
		    q := bucket;
		    while q != q.next do (
			 val := lookup1(z,q.key,q.hash);
			 if val != notfoundE then (
			      t := applyEEE(g,q.value,val);
			      when t is err:Error do (
			      	   if err.message != continueMessage then (
					if (x.Mutable) then unlock(x.mutex);
					return t)
				   else remove(z,q.key);
			      	   )
			      else (
				   storeInHashTable(z,q.key,q.hash,t);
				   )
			      )
			 else (
			      storeInHashTable(z,q.key,q.hash,q.value);
			      );
			 q = q.next));
	       if (x.Mutable) then unlock(x.mutex);
	       mut := x.Mutable && y.Mutable;
	       if x.parent == y.parent then (
		    z.Class = commonAncestor(x.Class,y.Class);
		    z.parent = x.parent;
		    )
	       else (
		    if mut then z.Class = mutableHashTableClass else z.Class = hashTableClass;
		    z.parent = nothingClass);
	       Expr(sethash(z,mut)))
	  else WrongArgHashTable(2)
	  else WrongArgHashTable(1))
     else WrongNumArgs(3));
-- # typical value: merge, HashTable, HashTable, Function, HashTable
setupfun("merge",merge);		  -- see objects.d
combine(f:Expr,g:Expr,h:Expr,x:HashTable,y:HashTable):Expr := (	-- x and y are not Mutable
     z := newHashTable(x.Class,x.parent);
     z.beingInitialized = true;
     foreach pp in x.table do (
	  p := pp;
	  while p != p.next do (
	       foreach qq in y.table do (
		    q := qq;
		    while q != q.next do (
			 pqkey := applyEEE(f,p.key,q.key);
			 when pqkey 
			 is err:Error do (
			      if err.message != continueMessage then return pqkey;
			      )
			 else (
			      pqvalue := applyEEE(g,p.value,q.value);
			      when pqvalue
			      is err:Error do (
				   if err.message != continueMessage then return pqvalue else nothing;
				   )
			      else (
				   pqhash := hash(pqkey);
				   previous := lookup1(z,pqkey,pqhash);
				   if previous == notfoundE
				   then (
					r := storeInHashTable(z,pqkey,pqhash,pqvalue);
					when r is Error do return r else nothing;
					)
				   else (
					t := applyEEE(h,previous,pqvalue);
					when t is err:Error do (
					     if err.message == continueMessage
					     then remove(z,pqkey)
					     else return t;
					     )
					else (
					     r := storeInHashTable(z,pqkey,pqhash,t);
					     when r is Error do return r else nothing;
					     ))));
			 q = q.next);
		    );
	       p = p.next));
     sethash(z,x.Mutable | y.Mutable));

-- x and y are not Mutable:
twistCombine(f:Expr,tw:Expr,g:Expr,h:Expr,x:HashTable,y:HashTable):Expr := (
     z := newHashTable(x.Class,x.parent);
     z.beingInitialized = true;
     foreach pp in x.table do (
	  p := pp;
	  while p != p.next do (
	       foreach qq in y.table do (
		    q := qq;
		    while q != q.next do (
			 pqkey := applyEEE(f,p.key,q.key);
			 when pqkey 
			 is err:Error do (
			      if err.message != continueMessage then return pqkey;
			      )
			 else (
			      pqvalue := applyEEE(g,p.value,q.value);
			      when pqvalue
			      is err:Error do (
				   if err.message != continueMessage then return pqvalue else nothing;
				   )
			      else (
				   pqtwist := applyEEE(tw,p.key,q.key);
				   when pqtwist
				   is err:Error do (
			              if err.message != continueMessage then return pqtwist else nothing;
				      )
				   else (
				      pqhash := hash(pqkey);
				      previous := lookup1(z,pqkey,pqhash);
				      if previous == notfoundE
				      then (
					  tot := applyEEE(g,pqtwist,pqvalue);
					  when tot
					  is err:Error do (
					      if err.message != continueMessage then return tot else nothing;
					  )
				          else (
					     r := storeInHashTable(z,pqkey,pqhash,tot);
					     when r is Error do return r else nothing;
					  )
				      )
				      else (
					  tot2 := applyEEE(g,pqtwist,pqvalue);
					  when tot2
					  is err:Error do (
					      if err.message != continueMessage then return tot2 else nothing;
					  )
				          else (
					     t :=  applyEEE(h,previous,tot2);
					     when t is err:Error do (
					         if err.message == continueMessage
					         then remove(z,pqkey)
					         else return t;
					         )
					     else (
					         r := storeInHashTable(z,pqkey,pqhash,t);
					         when r is Error do return r else nothing;
					     )))));
			 );
			 q = q.next);
		    );
	       p = p.next));
     sethash(z,x.Mutable | y.Mutable));

combine(e:Expr):Expr := (
     when e
     is v:Sequence do
     if length(v) == 5 then (
        when v.0 is x:HashTable do
        if x.Mutable then WrongArgImmutableHashTable(1) else
        when v.1 is y:HashTable do
        if y.Mutable then WrongArgImmutableHashTable(2) else
        combine(v.2,v.3,v.4,x,y)
        else WrongArgHashTable(2)
        else WrongArgHashTable(1)
     )
     else if length(v) == 6 then (
        when v.0 is x:HashTable do
        if x.Mutable then WrongArgImmutableHashTable(1) else
        when v.1 is y:HashTable do
        if y.Mutable then WrongArgImmutableHashTable(2) else
        twistCombine(v.2,v.3,v.4,v.5,x,y)
        else WrongArgHashTable(2)
        else WrongArgHashTable(1)
     )
     else WrongNumArgs(5,6)
     else WrongNumArgs(5,6));
setupfun("combine",combine);

export unarymethod(right:Expr,methodkey:SymbolClosure):Expr := (
     method := lookup(Class(right),Expr(methodkey),methodkey.symbol.hash);
     if method == nullE then MissingMethod(methodkey)
     else applyEE(method,right));

export binarymethod(left:Expr,right:Expr,methodkey:SymbolClosure):Expr := (
     method := lookupBinaryMethod(Class(left),Class(right),Expr(methodkey),methodkey.symbol.hash);
     if method == nullE then MissingMethodPair(methodkey,left,right)
     else applyEEE(method,left,right));

export binarymethod(left:Expr,right:Expr,methodkey:Expr,methodkeyname:string):Expr := (
     method := lookupBinaryMethod(Class(left),Class(right),methodkey,hash(methodkey));
     if method == nullE then MissingMethodPair(methodkeyname,left,right)
     else applyEEE(method,left,right));

AssignElemFun = assignelemfun;
setup(EqualS,AssignElemFun);
AssignQuotedElemFun = assignquotedelemfun; -- what is this for? never used

export notFun(a:Expr):Expr := if a == True then False else if a == False then True else unarymethod(a,notS);

-- evaluate.d depends on hashtables.dd, so we use a pointer
-- to evaluate methods in hashtables.dd before it is defined.
applyEEpointer = applyEE;
applyEEEpointer = applyEEE;

-- Local Variables:
-- compile-command: "echo \"make: Entering directory \\`$M2BUILDDIR/Macaulay2/d'\" && make -C $M2BUILDDIR/Macaulay2/d evaluate.o "
-- End:
