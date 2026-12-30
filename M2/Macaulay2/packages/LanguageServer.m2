-- LanguageServer package for Macaulay2
-- Copyright (C) 2025-2026 Doug Torrance <dtorrance9@gatech.edu>

-- This program is free software; you can redistribute it and/or modify
-- it under the terms of the GNU General Public License as published by
-- the Free Software Foundation; either version 2 of the License, or
-- (at your option) any later version.

-- This program is distributed in the hope that it will be useful,
-- but WITHOUT ANY WARRANTY; without even the implied warranty of
-- MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
-- GNU General Public License for more details.

-- You should have received a copy of the GNU General Public License along
-- with this program; if not, see <https://www.gnu.org/licenses/>.

newPackage("LanguageServer",
    Headline => "language server",
    Version => "0.3",
    Date => "December 16, 2026",
    Authors => {{
            Name => "Doug Torrance",
            Email => "dtorrance9@gatech.edu",
            HomePage => "https://d-torrance.github.io"}},
    AuxiliaryFiles => true,
    Keywords => {"System"},
    PackageExports => {"JSONRPC"})

---------------
-- ChangeLog --
---------------

-*

0.3 (2026-12-16, M2 1.27.01)
* load the packages that open documents use, on open, save, and change
* request didSave notifications
* add completion item kinds
* add headlines and documentation to completion items on resolve
* offer the names of packages that aren't loaded in completion
* don't create symbols when looking up words for hover and definition
* add hover for keywords
* hover is much faster, especially for types (via changes in Core)
* add useWebLinks; M2-language-server always links to documentation on
  macaulay2.com
* add --log-level and --log-file options to M2-language-server
* log packages that fail to load
* keep open documents and exit code on each LSPServer, so several servers
  can run in one session
* speed up parsing of incoming messages
* export all of JSONRPC (via PackageExports), fixing ambiguous setLogger
  warnings when installing

0.2 (2026-11-20, M2 1.26.11)
* add --help and --version options to M2-language-server
* add manpage for M2-language-server
* M2-language-server now looks for M2 in its own directory before searching
  PATH

0.1 (2026-05-30, M2 1.26.06)
* initial release

*-

export {
    -- classes
    "LSPServer",

    -- methods
    "start",

    -- functions
    "useWebLinks",
    }

importFrom(Core, {
        "allPackages",
        "headline",
        "htmlFilename",
        "isPackageLoaded",
        "markdown",
        "nonnull",
        "toURL",
        })

------------------------------------
-- add header to outgoing message --
------------------------------------
addHeader = msg -> concatenate(
    "Content-Length: ", toString length msg, "\r\n",
    "Content-Type: application/vscode-jsonrpc; charset=utf-8\r\n\r\n",
    msg)

----------------------------------------------------------------------
-- remove (and extract content length) header from incoming message --
----------------------------------------------------------------------

parseLSP = stream -> (
    (head, body) := splitWWW stream;
    m := regex("Content-Length:\\s*(\\d+)", head);
    if m === null then error "could not extract Content-Length";
    (changeBase(substring(m#1, head), 10), body))

---------------
-- web links --
---------------

-- point links in hover to the website, for clients that can't open local
-- files
oldHtmlFilename = lookup(htmlFilename, DocumentTag)
oldToURL = lookup(toURL, String)
webDocDirectory = "https://macaulay2.com/doc/Macaulay2-" | version#"VERSION" | "/"

useWebLinks = () -> (
    htmlFilename DocumentTag := t -> (
        webDocDirectory,
        replace("^common/", "", last oldHtmlFilename t));
    toURL String := url -> replace(
        "^(?:common/)?share/",
        webDocDirectory | "share/", oldToURL url);)

-----------------
-- LSP methods --
-----------------

getWord = (server, txtdoc, pos) -> (
    line := server#"open documents"#(txtdoc#"uri")#(pos#"line");
    start := stop := pos#"character";
    while start > 0 and match("\\w", line#(start - 1)) do start -= 1;
    while stop < #line - 1 and match("\\w", line#(stop + 1)) do stop += 1;
    substring(line, start, stop - start + 1))

getValue = word -> if isGlobalSymbol word then value getGlobalSymbol word

-- the brief documentation of word as an LSP MarkupContent object
getDocumentation = word -> (
    doc := ??(? getValue word);
    if doc =!= null then hashTable {
        "kind" => "markdown",
        "value" => markdown doc})

toLocation = method()
toLocation FilePosition := pos -> hashTable {
    "uri" => toURL toAbsolutePath pos#0,
    "range" => hashTable {
        "start" => hashTable {
            "line" => pos#1 - 1, -- LSP uses 0-based line numbers
            "character" => pos#2},
        "end" => hashTable {
            "line" => pos#3 - 1,
            "character" => pos#4}}}
toLocation VisibleList := L -> apply(L, toLocation)

getLocation = method()
getLocation Thing := x -> (
    loc := lookup(locate, class x);
    if loc =!= null then toLocation loc x)

getLocation MethodFunction            :=
getLocation MethodFunctionBinary      :=
getLocation MethodFunctionSingle      :=
getLocation MethodFunctionWithOptions := f -> (
    toLocation unique nonnull locate methods f)

kind = method()
kind Command         :=
kind Function        :=
kind Manipulator     :=
kind ScriptedFunctor := x -> 3  -- function
kind Thing           := x -> 6  -- variable
kind Type            := x -> 7  -- class
kind Package         := x -> 9  -- module
kind Symbol          := x -> 10 -- property
kind Keyword         := x -> 14 -- keyword

-- names of the packages that text loads or, if it's a package, imports
usedPackages = text -> unique join(
    select("(?:needs|load)Package\\s*\\(?\\s*\"(\\w+)\"", "\\1", text),
    flatten apply(
        select("Package(?:Imports|Exports)\\s*=>\\s*\\{([^}]*)\\}", "\\1",
            text),
        names -> select("\"(\\w+)\"", "\\1", names)))

-- load the packages a document uses, so that hover, definition, and
-- completion know about them
-- note: stdout is the channel to the client, so anything a package prints
-- while loading corrupts it
-- on changes, packages already loaded are skipped, since needsPackage checks
-- the times of all their files, and failures are logged only at level 1,
-- since names typed partway are expected to fail
loadDocument = (server, uri, changed) -> scan(
    usedPackages demark(newline, server#"open documents"#uri),
    name -> if not changed or not isPackageLoaded name then (
        (pkg, err) := trap needsPackage name;
        if err =!= null then logMessage(server#"JSON-RPC server",
            if changed then 1 else 0,
            ("failed to load package \"", name, "\": ", toString err))))

LSPmethods = server -> hashTable {
    "textDocument/didOpen" => (
        {"textDocument"},
        txtdoc -> (
            server#"open documents"#(txtdoc#"uri") = lines txtdoc#"text";
            loadDocument(server, txtdoc#"uri", false);)),
    "textDocument/didSave" => (
        {"textDocument"},
        txtdoc -> (loadDocument(server, txtdoc#"uri", false);)),
    "textDocument/didClose" => (
        {"textDocument"},
        txtdoc -> (remove(server#"open documents", txtdoc#"uri");)),
    -- TODO: use incremental changes
    "textDocument/didChange" => (
        {"textDocument", "contentChanges"},
        (txtdoc, changes) -> (
            scan(changes, change ->
                server#"open documents"#(txtdoc#"uri") = lines change#"text");
            loadDocument(server, txtdoc#"uri", true);)),
    "textDocument/hover" => (
        {"textDocument", "position"},
        (txtdoc, pos) -> (
            doc := getDocumentation getWord(server, txtdoc, pos);
            if doc =!= null then hashTable {"contents" => doc})),
    "textDocument/definition" => (
        {"textDocument", "position"},
        (txtdoc, pos) -> (
            word := getWord(server, txtdoc, pos);
            ??(getLocation getValue word))),
    "textDocument/completion" => (
        {"textDocument", "position"},
        (txtdoc, pos) -> (
            pattern := "^" | regexQuote getWord(server, txtdoc, pos);
            completions := unique join(toString \ apropos pattern,
                select(allPackages(), pkg -> match(pattern, pkg)));
            if #completions > 0 then apply(completions,
                completion -> hashTable {
                    "label" => completion,
                    "kind" => (
                        if isGlobalSymbol completion
                        then kind getValue completion
                        -- the only non-symbols are packages that aren't loaded
                        else kind Core),
                    -- some clients (e.g., eglot) only resolve items with data
                    "data" => completion}))),
    -- headlines and documentation are slow to look up, so they're only added
    -- to the items the client asks about
    "completionItem/resolve" => (
        {"label", "kind", "data"},
        (label, k, data) -> hashTable select({
                "label" => label,
                "kind" => k,
                "data" => data,
                "detail" => if isGlobalSymbol label
                then headline getGlobalSymbol label,
                "documentation" => getDocumentation label},
            item -> item#1 =!= null)),
    }

---------------------
-- LSPServer class --
---------------------

LSPServer = new Type of MutableHashTable
LSPServer.synonym = "LSP server"
globalAssignment LSPServer

new LSPServer := T -> (
    jserver := new JSONRPCServer;
    server := new T from {
        "JSON-RPC server" => jserver,
        -- mutable hash table containing text of open files
        -- keys: uri, values: list of strings (lines of text in file)
        "open documents" => new MutableHashTable,
        "exit code" => 1};
    lspMethods := LSPmethods server;
    -- install dummy methods
    scanKeys(lspMethods, key ->
        registerMethod(jserver, key,
            x -> JSONRPCError(-32002, "Server Not Initialized")));
    registerMethod(jserver, "initialize", () -> (
            -- now install actual methods
            scanPairs(lspMethods, (key, val) ->
                registerMethod(jserver, key, val#0, val#1));
            hashTable {
                "capabilities" => hashTable {
                    "textDocumentSync" => hashTable {
                        "openClose" => true,
                        "change" => 1,
                        "save" => true},
                    "hoverProvider" => true,
                    "definitionProvider" => true,
                    "completionProvider" => hashTable {
                        "resolveProvider" => true},
                    },
                "serverInfo" => hashTable {
                    "name" => "Macaulay2 Language Server",
                    "version" => LanguageServer.Options.Version}}));
    registerMethod(jserver, "shutdown", () -> (
            invalidRequest := x -> JSONRPCError(-32600, "Invalid Request");
            scanKeys(lspMethods,
                key -> registerMethod(jserver, key, invalidRequest));
            registerMethod(jserver, "shutdown", invalidRequest);
            server#"exit code" = 0;));
    registerMethod(jserver, "exit", () -> exit server#"exit code");
    server)

setLogger(LSPServer, Function) := o -> (server, logger) -> (
    setLogger(server#"JSON-RPC server", logger, o))

start = method()
start LSPServer := server -> (
    logMessage(server#"JSON-RPC server", 1, "starting server");
    (len, stream) := (0, "");
    while true do (
        if #stream == 0 then (
            wait stdio;
            stream = read stdio);
        (len, stream) = try parseLSP stream else (
            logMessage(server#"JSON-RPC server", 0,
                "Content-Length missing; exiting");
            exit 1);
        while #stream < len do (
            wait stdio;
            stream |= read stdio);
        request := substring(stream, 0, len);
        stream = substring(stream, len);
        response := handleRequest(server#"JSON-RPC server", request);
        if response =!= null then (
            stdio << addHeader response << flush)))

beginDocumentation()

load "./LanguageServer/doc.m2"

end

-- to get working in Emacs:
(require 'eglot)
(add-to-list 'eglot-server-programs '(M2-mode "M2-language-server"))

-- or lsp-mode:
(require 'lsp-mode)
(add-to-list 'lsp-language-id-configuration '(M2-mode . "M2"))
(lsp-register-client (make-lsp-client
        :new-connection (lsp-stdio-connection "M2-language-server")
        :activation-fn (lsp-activate-on "M2")
        :server-id 'M2))
