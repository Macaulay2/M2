# Macaulay2 editors

This directory contains the editor and syntax-highlighting assets that ship
with Macaulay2. The shared generator script is
[`make-M2-symbols.m2`](make-M2-symbols.m2); when run from this directory, it
rewrites the symbol files used by Emacs, Prism, Pygments, and Vim.

Each subdirectory documents a particular integration:

* [`emacs/README.md`](emacs/README.md): running and editing Macaulay2 in GNU
  Emacs, including the bundled support files.
* [`vim/README.md`](vim/README.md): running Macaulay2 inside Vim, including
  the current setup notes for GNU/Linux and macOS.
* [`prism/README.md`](prism/README.md): generating and using the Prism grammar
  used for syntax highlighting the HTML documentation.
* [`pygments/README.md`](pygments/README.md): generating and using the Pygments
  lexer.

Several related integrations are maintained in standalone repositories:

* highlight.js: https://github.com/d-torrance/highlightjs-macaulay2
* Linguist: https://github.com/Macaulay2/language-macaulay2
* TextMate: https://github.com/Macaulay2/vscode-macaulay2
* Macaulay2Web (symbols for autocompletion): https://github.com/pzinn/Macaulay2Web/

## Live symbol completion

Clients can query a running M2 session over a pipe with Readline disabled
(`--no-readline` or `--webapp`). Send the request between submitted lines of
M2 input, at the start of input or immediately after a newline outside a
string or comment. The framing bytes are ESC (27), TAB (9), and BEL (7):

```
<ESC>]M2-COMPLETE-REQUEST;<id><TAB><prefix><BEL>
<ESC>]M2-COMPLETE-RESPONSE;<id><TAB><json><BEL>
```

Use a nonempty ID without delimiters, for example a decimal counter. The reply
echoes the ID and contains a JSON array of `{"name": "...", "kind": "..."}`
objects. Matching is case-sensitive. Each name appears once, with the kind of
the first binding in dictionary lookup order. Names that are not valid UTF-8
are omitted. Empty, non-alphanumeric, or overlong prefixes (more than 128 bytes)
return an empty array. Request frames
longer than 4096 bytes are discarded through BEL without a reply.

The BEL terminates the request; do not send an additional newline. The default
`M-x M2` pseudo-terminal can buffer input until a newline and is unchanged.
For live completion, an Emacs integration can instead start M2 over a pipe:

```elisp
(let ((proc (make-process :name "M2-completion"
                          :command '("M2" "--no-readline")
                          :connection-type 'pipe)))
  (process-send-string proc (concat (string 27)
                                    "]M2-COMPLETE-REQUEST;1\tpri"
                                    (string 7))))
```

Install a process filter to extract response frames from ordinary M2 output.
Like requests, replies can be split across chunks of the stream.
