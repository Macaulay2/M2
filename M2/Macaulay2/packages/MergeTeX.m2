-- -*- coding: utf-8 -*-
newPackage(
        "MergeTeX",
        Version => "0.7",
        Date => "December 1, 2026",
        Authors => {{Name => "Paul Zinn-Justin",
                  Email => "pzinn@unimelb.edu.au",
                  HomePage => "https://blogs.unimelb.edu.au/paul-zinn-justin/"}},
        Headline => "Run Macaulay2 code inside a LaTeX file",
	Keywords => {"System"},
        DebuggingMode => false,
	AuxiliaryFiles => true,
	PackageImports => {"Style"}
        )

export {"generateListingsLanguage", "mergeTeX", "mergeTeXFile", "Path", "TeX"}

debug Core

codeBegin = "\\begin{lstlisting}"; -- the environment used in the TeX file for M2 code
codeEnd = "\\end{lstlisting}";

inputCmd = "\\lstinputlisting"; -- same thing but inputs the code from an external file

inputLanguage = "Macaulay2"; -- option [language=Macaulay2] to the commands above
outputLanguage = "Macaulay2output"; -- really just an alias to avoid rerunning run code

escapeChar = "`"; -- code to tell listings package to go out of verbatim mode. may need to use more obscure character

codeComment := "-* start code *- "; -- added at the start of every code chunk to split correctly. internal use only

outputCmd = "\\macoutput"; -- for direct access to output

--fmt = x -> replace("\n","@\n",x);

local outputs;

mergeTeXFile = (fn,outfn) -> (
    r := regex("/[^/]*$",fn);
    s := get fn;
    outfn << mergeTeX(get fn, Path => if r === null then null else substring(fn,0,r#0#0+1)) << close
    )

-* ex of use
mergeTeXFile("ex.tex","ex-parsed.tex")
*-

mergeTeX = { Path => null } >> o -> s -> (
    dir := o.Path;
    if dir =!= null then (
        if instance(dir, String) then (
            -- add trailing slash if missing
            if #dir > 0 and dir#-1 != "/" then dir |= "/")
        else error "expected Path to be a string");
    langRegex := "(\\[[^\\]]*language=)"|inputLanguage|"(\\]|,[\\s\\S]*?\\])";
    codeRegex := "(?:" | regexQuote codeBegin | langRegex | "\n([\\s\\S]*?)"|regexQuote codeEnd
    | "|" | regexQuote inputCmd | langRegex | "\\{(.*?)\\}" | ")"; -- phew
    codes := select(codeRegex,s);
    rest := separate(codeRegex,s); -- seems silly to do the regex twice
    --print(fmt\codes,fmt\rest);
    --if o.Path =!= null then (oldPath:=path; path = append(path,o.Path));
    codes = apply(codes, x -> (
	    r := regex(codeRegex,x); -- ... and once more ...
	    if r#1#1 != 0 then (
		substring(r#1,x) | outputLanguage | substring(r#2,x) | "\n", -- option
		substring(r#3,x) -- code
		) else (
		substring(r#4,x) | outputLanguage | substring(r#5,x) | "\n",
		(
		    fn := substring(r#6,x);
		    if dir =!= null and not isAbsolutePath fn
		    then fn = dir | fn;
		    if fileExists fn then get fn
		    else error("file '", fn, "' does not exist"))
	       )
	   ));
    outputs = new MutableHashTable;
    saveMode := topLevelMode; -- not thread-safe
    topLevelMode = TeX;
    s = capture apply(codes, x -> codeComment | x#1);
    topLevelMode = saveMode;
--    if o.Path =!= null then path = oldPath;
    if s#0 then print ("warning: running the code produced an error: "|s#1);
    --print (fmt s#1);
    --print peek outputs;
    s = last s;
    if last s == "\n" then s=substring(s,0,#s-1);
    s = separate(regexQuote codeComment,s);
    prev := s#0;
    s = for i from 1 to #s-1 list (
	codeBegin | codes#(i-1)#0 | prev | (
	    l := regex("(\n).*(\n).*\\'",s#i);
	    (a,b) := if l===null then (0,0) else (l#1#0,l#2#0);
	    prev = substring(s#i,a+1,b-a-1);
	    --print ("prev=",fmt prev);
	    substring(s#i,0,a)
	    ) | "\n" | codeEnd
	);
    --print (fmt\s);
    if #rest != #s + 1 then print "warning: code/noncode mismatch";
    s = concatenate mingle(rest,s);
    -- final step: replace outputCmd with actual output
    outputRegex := "(?<!%)" | regexQuote outputCmd | "\\{\\d+\\}";
    codes = select(outputRegex,s);
    rest = separate(outputRegex,s); -- seems silly to do the regex twice
    concatenate mingle(rest, apply(codes, x -> (
		i := value substring(x,#outputCmd+1,#x-#outputCmd-2);
		(if outputs#?i then outputs#i else "") | "%" | x | "\n" )))
    )

-* ex of use (assuming ex.tex is in the current directory)
"ex-parsed.tex" << mergeTeX get "ex.tex" << close
*-

-- write the definition of the Macaulay2 language for the listings package
generateListingsLanguage = method()
generateListingsLanguage String := outfn -> generateGrammar(
    MergeTeX#"auxiliary files" | "lst-Macaulay2.tex.in",
    outfn, x -> demark(",%" | newline, x))
generateListingsLanguage () := () -> generateListingsLanguage "lst-Macaulay2.tex"

-----------------
lastprompt:=""; -- borrowed from startup.m2.in

ZZ#{TeX,InputPrompt} = lineno -> concatenate(
    escapeChar,
    "\\underline{\\tt ",
    lastprompt = concatenate(interpreterDepth:"i",toString lineno),
    "}",
    escapeChar,
    " : "
    )

ZZ#{TeX,InputContinuationPrompt} = lineno -> #lastprompt+3

Nothing#{TeX,Print} = identity

printFunc := x -> (
    y := tex x; -- we compute the tex now (in case it produces an error)
    if class y =!= String then error "invalid TeX output";
    << escapeChar | y | escapeChar << endl;
    y
    )

Thing#{TeX,print} = x -> (printFunc x;)

on := () -> concatenate(escapeChar,"\\underline{\\tt ",interpreterDepth:"o", toString lineNumber,"}",escapeChar)

Thing#{TeX,Print} = x -> (
    << on() | " = ";
    outputs#lineNumber = printFunc x; -- print and store output
    )

InexactNumber#{TeX,Print} = x ->  withFullPrecision ( () -> Thing#{TeX,Print} x )

netPrintFunc := x -> (
    y := tex x; -- we compute the tex now (in case it produces an error)
    if class y =!= String then error "invalid TeX output";
    << escapeChar | "\\ttfamily " | y | escapeChar << endl;
    y
    )

Net#{TeX,print} = x -> (netPrintFunc x;)

Net#{TeX,Print} = x -> (
    << on() | " = ";
    outputs#lineNumber = netPrintFunc x; -- print and store output
    )

-- afterprint

texAfterPrint :=  x -> (
    if class x === Sequence then x = RowExpression nonnull deepSplice { x };
    << on() | " : ";
    printFunc x;
    )

Thing#{TeX,AfterPrint} = x -> (
    l:=lookup(AfterPrint,class x);
    if l === null then return;
    s:=l x;
    if s =!= null then texAfterPrint s
    )
Thing#{TeX,AfterNoPrint} = x -> (
    l:=lookup(AfterNoPrint,class x);
    if l === null then return;
    s:=l x;
    if s =!= null then texAfterPrint s
    )

beginDocumentation()
multidoc ///
 Node
  Key
   MergeTeX
   mergeTeX
   [mergeTeX,Path]
   Path
   mergeTeXFile
  Headline
   Run Macaulay2 code inside a LaTeX file
  Description
   Text
    This packages parses a LaTeX file, looking for Macaulay2 code. The latter must follow the syntax of the LaTeX package "listings", namely,
    if must be enclosed in @TT "\\begin{lstlisting}[language=Macaulay2]...\\end{lstlisting}"@, or must be taken from an external M2 file via
    @TT "\\begin{lstinputlisting}[language=Macaulay2]{filename.m2}"@;
    one can also insert inline code with @TT "\\lstinline[language=Macaulay2]!...!"@, but it is not parsed.
    See the example file @TT "ex.tex"@.

    It then produces a new file where the output of the code has been inserted in place of the input.
    The LaTeX file should contain @TT "\\usepackage{listings}"@ and should include a definition of the Macaulay2 language;
    this can be generated with @TO generateListingsLanguage@.

    It also replaces automatically commands of the form @TT "\\macoutput{n}"@ with the nth output of Macaulay2.

    @TT "mergeTeX"@ takes as input the TeX source as a string and returns the output as a string,
    whereas @TT "mergeTeXFile"@ takes as arguments the names of the source LaTeX file and of the target LaTeX file (the two can be identical;
    @TT "mergeTeXFile"@ acts idempotently).

    Relative file names in @CODE "\\lstinputlisting"@ commands are looked up in the directory given by the
    option @CODE "Path"@, or in the current directory if it is not given; @CODE "mergeTeXFile"@ sets it to
    the directory containing the source file.  Absolute file names are used as they are.  It is an error
    if the file does not exist.
 Node
  Key
   generateListingsLanguage
   (generateListingsLanguage, String)
   1:(generateListingsLanguage)
  Headline
   write the Macaulay2 language definition for the LaTeX package listings
  Usage
   generateListingsLanguage filename
   generateListingsLanguage()
  Inputs
   filename:String
    the file to write, by default @CODE "lst-Macaulay2.tex"@ in the current directory
  Description
   Text
    This writes a file defining the Macaulay2 language for the LaTeX package "listings",
    with highlighting for the keywords, types, functions and constants of the running version of Macaulay2.
    Include it in the preamble of a LaTeX file processed by @TO mergeTeX@ with @CODE "\\input lst-Macaulay2.tex"@.
  SeeAlso
   mergeTeX
///


TEST ///
fn = temporaryFileName() | ".tex"
generateListingsLanguage fn
assert match("morekeywords=\\[3\\]\\{[^}]*\\bres\\b", get fn)
removeFile fn
///

TEST ///
mergeTeXFile(MergeTeX # "auxiliary files" | "ex.tex","ex-parsed1.tex")
///

TEST ///
-- relative file names are looked up in Path, which needn't end in "/"
dir = temporaryFileName()
makeDirectory dir
dir | "/a.m2" << "1+1" << endl << close
s = "\\lstinputlisting[language=Macaulay2]{a.m2}\n"
assert match("o1.*= `\\$2\\$`", mergeTeX(s, Path => dir))
-- a missing file is an error, and doesn't leave Macaulay2 in TeX mode
mode = topLevelMode
assert try mergeTeX("\\lstinputlisting[language=Macaulay2]{" | dir | "/missing.m2}\n") then false else true
assert(topLevelMode === mode)
///
