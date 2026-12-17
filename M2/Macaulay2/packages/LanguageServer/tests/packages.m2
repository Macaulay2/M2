needsPackage "JSONRPC"
needsPackage "JSON"

server = (new LSPServer)#"JSON-RPC server"
handleRequest(server, makeRequest("initialize", {}, 1))

-- a script loads the packages it uses
assert not isMember("FirstPackage", toString \ loadedPackages)
handleRequest(server, makeRequest("textDocument/didOpen",
        hashTable {"textDocument" => hashTable {
                "uri" => "script.m2",
                "text" => "needsPackage \"FirstPackage\"\nfirstFunction 1\n"}}))
assert isMember("FirstPackage", toString \ loadedPackages)

-- a package loads the packages it imports
assert not isMember("BeginningMacaulay2", toString \ loadedPackages)
handleRequest(server, makeRequest("textDocument/didOpen",
        hashTable {"textDocument" => hashTable {
                "uri" => "Foo.m2",
                "text" => concatenate(
                    "newPackage(\"Foo\",\n",
                    "    PackageImports => {\"BeginningMacaulay2\"})\n")}}))
assert isMember("BeginningMacaulay2", toString \ loadedPackages)

-- packages that don't exist are ignored, but logged
logstr = ""
setLogger(server, x -> logstr |= x | newline)
handleRequest(server, makeRequest("textDocument/didOpen",
        hashTable {"textDocument" => hashTable {
                "uri" => "typo.m2",
                "text" => "needsPackage \"NoSuchPackage\"\n"}}))
assert match("failed to load package \"NoSuchPackage\": ", logstr)

-- a change loads new packages, and logs failures only at level 1
assert not isMember("PackageTemplate", toString \ loadedPackages)
logstr = ""
handleRequest(server, makeRequest("textDocument/didChange",
        hashTable {
            "textDocument" => hashTable {"uri" => "typo.m2"},
            "contentChanges" => {hashTable {
                    "text" => "needsPackage \"PackageTemplate\"\nneedsPackage \"NoSuch\"\n"}}}))
assert isMember("PackageTemplate", toString \ loadedPackages)
assert not match("failed to load", logstr)
setLogger(server, x -> logstr |= x | newline, Verbosity => 1)
handleRequest(server, makeRequest("textDocument/didChange",
        hashTable {
            "textDocument" => hashTable {"uri" => "typo.m2"},
            "contentChanges" => {hashTable {"text" => "needsPackage \"NoSuch\"\n"}}}))
assert match("failed to load package \"NoSuch\": ", logstr)
