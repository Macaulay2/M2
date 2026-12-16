needsPackage "JSONRPC"
needsPackage "JSON"

server = (new LSPServer)#"JSON-RPC server"
handleRequest(server, makeRequest("initialize", {}, 1))
uri = "test.m2"
handleRequest(server, makeRequest("textDocument/didOpen",
        hashTable {"textDocument" => hashTable {
                "uri" => uri, "text" => "ring\n"}}))
response = fromJSON handleRequest(server, makeRequest("textDocument/completion",
        hashTable {
            "textDocument" => hashTable {"uri" => uri},
            "position" => hashTable {"line" => 0, "character" => 2}}, 1))
completions = response#"result"
assert BinaryOperation(symbol >, #response#"result", 0)
assert all(response#"result", completion -> match("^ring", completion#"label"))
assert all(response#"result", completion -> completion#"data" == completion#"label")

-- after textDocument/didChange
handleRequest(server, makeRequest("textDocument/didChange",
        hashTable {
            "textDocument" => hashTable {"uri" => uri},
            "contentChanges" => {hashTable {"text" => "ideal\n"}}}))
response = fromJSON handleRequest(server, makeRequest("textDocument/completion",
        hashTable {
            "textDocument" => hashTable {"uri" => uri},
            "position" => hashTable {"line" => 0, "character" => 2}}, 2))
completions = response#"result"
assert BinaryOperation(symbol >, #response#"result", 0)
assert all(response#"result", completion -> match("^ideal", completion#"label"))

-- after textDocument/didClose
handleRequest(server, makeRequest("textDocument/didClose",
        hashTable {"textDocument" => hashTable {"uri" => uri}}))
response = fromJSON handleRequest(server, makeRequest("textDocument/completion",
        hashTable {
            "textDocument" => hashTable {"uri" => uri},
            "position" => hashTable {"line" => 0, "character" => 2}}, 3))
assert response#?"error"

-- completion item kinds
kindTests = {
    ("ideal",    3),  -- Function
    ("help",     3),  -- Command
    ("endl",     3),  -- Manipulator
    ("Ext",      3),  -- ScriptedFunctor
    ("pi",       6),  -- Thing
    ("Ideal",    7),  -- Type
    ("Core",     9),  -- Package
    ("Strategy", 10), -- Symbol
    ("then",     14)} -- Keyword
uri = "kinds.m2"
handleRequest(server, makeRequest("textDocument/didOpen",
        hashTable {"textDocument" => hashTable {
                "uri" => uri,
                "text" => concatenate apply(kindTests, t -> t#0 | newline)}}))
scan(#kindTests, i -> (
        response := fromJSON handleRequest(server,
            makeRequest("textDocument/completion",
                hashTable {
                    "textDocument" => hashTable {"uri" => uri},
                    "position" => hashTable {"line" => i, "character" => 0}},
                4 + i));
        kinds := hashTable apply(response#"result",
            completion -> completion#"label" => completion#"kind");
        assert Equation(kinds#(kindTests#i#0), kindTests#i#1)))

-- packages that aren't loaded are offered too, without creating symbols
pkg = first select(separate(" ", version#"packages"), p -> not isGlobalSymbol p)
handleRequest(server, makeRequest("textDocument/didChange",
        hashTable {
            "textDocument" => hashTable {"uri" => uri},
            "contentChanges" => {hashTable {
                    "text" => substring(pkg, 0, #pkg - 1) | newline}}}))
response = fromJSON handleRequest(server, makeRequest("textDocument/completion",
        hashTable {
            "textDocument" => hashTable {"uri" => uri},
            "position" => hashTable {"line" => 0, "character" => 0}}, 20))
kinds = hashTable apply(response#"result",
    completion -> completion#"label" => completion#"kind")
assert Equation(kinds#pkg, 9)
assert not isGlobalSymbol pkg

-- loaded packages are listed once
handleRequest(server, makeRequest("textDocument/didChange",
        hashTable {
            "textDocument" => hashTable {"uri" => uri},
            "contentChanges" => {hashTable {"text" => "Cor\n"}}}))
response = fromJSON handleRequest(server, makeRequest("textDocument/completion",
        hashTable {
            "textDocument" => hashTable {"uri" => uri},
            "position" => hashTable {"line" => 0, "character" => 1}}, 21))
assert Equation(#select(response#"result", item -> item#"label" == "Core"), 1)

-- completionItem/resolve adds the headline and documentation
response = fromJSON handleRequest(server, makeRequest("completionItem/resolve",
        hashTable {"label" => "ideal", "kind" => 3, "data" => "ideal"}, 3))
assert Equation(response#"result"#"label", "ideal")
assert Equation(response#"result"#"kind", 3)
assert Equation(response#"result"#"data", "ideal")
assert Equation(response#"result"#"detail", "make an ideal")
assert Equation(response#"result"#"documentation"#"kind", "markdown")

-- items with no headline or documentation are returned unchanged
response = fromJSON handleRequest(server, makeRequest("completionItem/resolve",
        hashTable {"label" => "notAGlobalSymbol", "kind" => 6}, 4))
assert(response#"result" === hashTable {
        "label" => "notAGlobalSymbol", "kind" => 6})
assert not isGlobalSymbol "notAGlobalSymbol"
