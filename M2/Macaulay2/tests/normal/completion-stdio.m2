needsPackage "JSON";
importFrom(Core, "srcdirs")

requestStart = ascii {27} | "]M2-COMPLETE-REQUEST;";
replyStart = ascii {27} | "]M2-COMPLETE-RESPONSE;";
bel = ascii {7};
request = (id, prefix) -> requestStart | id | "\t" | prefix | bel;
receive = (child, id, literalRequests) -> (
    output := "";
    pattern := regexQuote(replyStart | id | "\t") | "([^" | bel | "]*)" | bel;
    for i from 1 to 200 do (
        if isReady child then (
            chunk := read child;
            if chunk == "" then break;
            output = output | chunk;
            parsed := regex(pattern, output);
            if parsed =!= null then (
                assert not match("error:|invalid character", output);
                unexpected := output;
                scan(literalRequests, r -> unexpected = replace(regexQuote r, "", unexpected));
                assert not match(regexQuote requestStart, unexpected);
                assert(#separate(regexQuote replyStart, output) == 2);
                return fromJSON substring(parsed#1, output)));
        nanosleep 100000000);
    error("No completion reply for " | id | ": " | format output));

sourceArgs = concatenate apply(srcdirs, dir -> " --srcdir " | format toAbsolutePath dir);
scan({"--no-readline", "--webapp"}, mode -> (
    child := openInOut concatenate("!exec ", format commandLine#0, sourceArgs,
        " --silent --no-debug -q ", mode, " 2>&1");

    -- One pipe write; no newline after the request and the pipe stays open.
    child << ("myfunc = x -> x;\n" | request("1", "myf")) << flush;
    response := receive(child, "1", {});
    assert(#response == 1);
    assert(response#0#"name" == "myfunc" and response#0#"kind" == "function");

    child << ///stringBinding = "shadowed";
lower = new Dictionary;
upper = new Dictionary;
lower#"completealias" = symbol stringBinding;
upper#"completealias" = symbol myfunc;
upper#"completealias\"quoted" = symbol myfunc;
dictionaryPath = {upper, lower} | dictionaryPath;
/// << flush;
    child << ascii {27} << flush;
    nanosleep 10000000;
    child << (substring(1, request("2", "completealias"))) << flush;
    response = receive(child, "2", {});
    assert(#response == 2);
    assert(set apply(response, item -> (item#"name", item#"kind"))
        == set {("completealias", "function"), ("completealias\"quoted", "function")});

    child << (request("oversized", concatenate(8192:"x")) | request("3", "missingcompletion"))
        << flush;
    assert(receive(child, "3", {}) == {});

    -- Frame-shaped source is literal data, even at the start of a line.
    literals := apply({"literal", "multiline", "comment"}, id -> request(id, "myf"));
    inline := "a" | literals#0 | "b";
    multiline := "a\n" | literals#1 | "\nb";
    child << (
        "assert(///" | inline | "/// === " | format inline | ");\n"
        | "assert(///" | multiline | "/// === " | format multiline | ");\n"
        | "-*\n" | literals#2 | "\n*-\n"
        | request("4", "myf")) << flush;
    response = receive(child, "4", literals);
    assert(#response == 1 and response#0#"name" == "myfunc");

    -- Invalid aliases do not prevent valid names, including Unicode, from returning.
    child << (///upper#"reviewEncSimple" = symbol myfunc;
upper#("reviewEnc" | utf8 233) = symbol myfunc;
upper#("reviewEnc" | ascii {0xe9}) = symbol myfunc;
upper#("reviewEnc" | ascii {0xc0,0xaf}) = symbol myfunc;
/// | request("5", "reviewEnc")) << flush;
    response = receive(child, "5", {});
    assert(#response == 2);
    assert(set apply(response, item -> item#"name")
        == set {"reviewEncSimple", "reviewEnc" | utf8 233});
    child << "exit 0;\n" << close));
