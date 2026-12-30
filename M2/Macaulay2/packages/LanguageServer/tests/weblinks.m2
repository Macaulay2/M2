needsPackage "JSONRPC"
needsPackage "JSON"
debug Core
useWebLinks()
url = "https://macaulay2.com/doc/Macaulay2-" | version#"VERSION" | "/"

-- documentation links point to the website
assert Equation(
    toURL "share/doc/Macaulay2/Macaulay2Doc/html/index.html",
    url | "share/doc/Macaulay2/Macaulay2Doc/html/index.html")

-- links in hover to other documentation pages point to the website
server = (new LSPServer)#"JSON-RPC server"
handleRequest(server, makeRequest("initialize", {}, 1))
uri = "test.m2"
handleRequest(server, makeRequest("textDocument/didOpen",
        hashTable {"textDocument" => hashTable {
                "uri" => uri,
                "text" => "ideal\n"}}))
response = fromJSON handleRequest(server, makeRequest("textDocument/hover",
        hashTable {
            "textDocument" => hashTable {"uri" => uri},
            "position" => hashTable {"line" => 0, "character" => 0}}, 2))
assert match(regexQuote("(" | url | "share/doc/Macaulay2/"),
    response#"result"#"contents"#"value")
