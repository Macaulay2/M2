inputFile = temporaryFileName()
outputFile = temporaryFileName()
scriptFile = temporaryFileName()
rawFile = temporaryFileName()

importFrom(Core, "srcdirs")
sourceArgs = concatenate apply(srcdirs, dir -> (" --srcdir ", format toAbsolutePath dir))
cmd = concatenate(
    format commandLine#0, sourceArgs,
    " --webapp --no-readline --no-debug --no-preload -q",
    " < ", format inputFile, " > ", format outputFile, " 2>&1")
runWebApp = s -> (
    inputFile << s << close;
    assert(run cmd == 0);
    get outputFile)

-- The redirected file supplies both lines to the same stdin buffer.
output = runWebApp ///1 + )
<< ("dropped" | "InputRan") << endl;
///
assert match("\\A" | ascii 19 | ascii 19 | "Macaulay2, version ", output)
assert(#select(ascii output, c -> c == 31) == 1)
assert not match("droppedInputRan", output)

-- An unmatched closer does not discard stdin, nor does an error in input.
scriptFile << "81+1;\n1 + )\n" << close
rawFile << "raw echo\n" << close
output = runWebApp concatenate(
    "1 )\n",
    "input ", format scriptFile, "\n",
    "f = openIn ", format rawFile, "; echoOn f; getc f; close f;\n",
    ///(err, out) = capture "314+2";
if err or not match(regexQuote ("314+2\n" | ascii 22), out) then exit 1;
<< ("remaining" | "InputRan") << endl;
exit 0
///)
assert not member(31, ascii output)
assert match("remainingInputRan", output)
assert match(regexQuote ("81+1;\n" | ascii 22), output)
assert match("raw echo\n", output)
assert not match("raw echo\n" | ascii 22, output)

scan({inputFile, outputFile, scriptFile, rawFile}, removeFile)
