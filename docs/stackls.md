# Language Server

`stackls` is a language server for `Stack`. It reads LSP messages on stdin,
writes them on stdout, and writes logs to stderr.

```console
stackls [-h | --help] [-v | --version] [--stdio]
```

The server supports hover, go to definition, completion, document
formatting and the custom request `stack/stackRange` (the stacks of a
selection). It advertises `"hoverProvider": true`,
`"definitionProvider": true`, `"documentFormattingProvider": true`,
`"completionProvider": {"triggerCharacters": ["."]}` and full text
synchronization (`"textDocumentSync": {"openClose": true, "change": 1}`).
It does not advertise `stack/stackRange`. References and diagnostics are not
supported.

The source is `stackls.stack`. It uses these libraries:

- `lib/rpc.stack`: message framing.
- `lib/lsp.stack`: JSON-RPC, the lifecycle, open documents and positions. It
  does not know `Stack`, and other programs can import it.
- `lib/json.stack`: JSON values.
- `lib/stack/service.stack` and `lib/stack/analysis.stack`: the `Stack`
  requests. They use the parts of the compiler: `lib/stack/lexer.stack`,
  `lib/stack/parser.stack`, `lib/stack/preprocessor.stack`,
  `lib/stack/typecheck.stack` and `lib/stack/format.stack`. `stack.stack`
  uses the same files.

`tests/lsp/protocol.py` uses only the Python standard library. It acts as a
client: it starts one server per case, sends bytes, and checks the exit code
and every byte on stdout. The hover tests that import `stdlib` use
`../lib` from the directory of the server: the repository for `out/stackls`,
and the package for `result/bin/stackls`. You can run it on such a binary:

```fish
python3 tests/lsp/protocol.py result/bin/stackls
```

## Protocol

Framing:

- Header lines end with `\r\n`, and an empty line ends the header.
- Header names do not use case. `Content-Length` must be one decimal number
  of at most 64 MiB, and it must occur one time. Other valid headers, for
  example `Content-Type`, are ignored.
- The header can have at most 8 KiB.
- A bad header, or the end of input inside a message, stops the server with
  exit code 1 and a message on stderr. The end of input between messages
  stops the server with exit code 0.

JSON-RPC:

- A body that is not valid JSON gets error `-32700` with `"id": null`. The
  server then reads the next message.
- A message that is not a valid request or notification gets error `-32600`.
  `jsonrpc` must be `"2.0"`, `method` must be a string, `params` must be an
  object, an array or `null`, and `id` must be a string or an integer that
  fits in 64 bits. Ids are sent back as they are.
- A message without `method` and with `result` or `error` is a response. The
  server ignores it.
- Notifications get no response. Unknown notifications are ignored.

Lifecycle:

- Before `initialize`, requests get `-32002`.
- `initialize` accepts `params` that are `null`, missing or an object.
  `clientInfo` is optional. When it is present, it must be an object with a
  string `name` and an optional string `version`, or the request gets
  `-32602`. Other fields are ignored.
- After `initialize`, unknown requests get `-32601`, and `initialize` again
  gets `-32600`.
- `shutdown` gets `null`. After it, requests get `-32600`.
- `exit` stops the server with code 0 after `shutdown`, and 1 if there was no
  `shutdown`.

Documents:

- `textDocument/didOpen`, `textDocument/didChange` and
  `textDocument/didClose` keep the text and the version of each open
  document. A change must have the full text. A change with a `range` is
  ignored and logged. Notifications with bad `params` are ignored and logged.
- The version of an open document must increase. `didChange`, or `didOpen`
  of a document that is open, with the same or a lower version is ignored
  and logged.
- The text of an open document is used in place of the file on disk, also
  when another file imports it. A URI that is not a `file://` URI can be
  open, but other files cannot import it.

Hover (`textDocument/hover`):

- Positions use UTF-16 code units, and lines end with `\n`, `\r\n` or `\r`.
  `line` and `character` must be integers from 0 to 2147483647, or the
  request gets `-32602`. A character after the end of a line is the end of
  the line, and a line after the end of the document gets `null`.
- The result has the code of the definition and a short note, and the range
  of the name. The content is Markdown with a `stack` code block when the
  first known kind in `capabilities.textDocument.hover.contentFormat` is
  `markdown`, else plain text.
- These names get a result: builtin functions and data types, the `func`,
  `data`, `const` and `extern` definitions of the file and of its imports,
  the type names in signatures and fields, `T.&` and `T.*`, and the generated
  constants `T.init`, `T.sizeof`, `T.f`, `T.f.set` and `T.f.offset` with
  their stack effect. A `const` shows its original text. An `extern` shows
  its signature and its C symbol, for example
  `extern c.add (int, int) (int) "add"`.
- The `--` lines just above a `func`, `data`, `const` or `extern` are its
  description.
  It is raw Markdown, so write `array<...>` in backticks.
- A match binding and the names that it binds in a `func` show
  `name: type` from the type checker of `slc`. They get `null` when the
  checker gives no type: an error before the binding in the `func`, a
  binding in a `const`, or a name with two definitions.
- A name or a literal in the body of a `func` also shows the types on the
  stack before and after it, from the type checker of `slc`. They are two
  comment lines after the code, from the bottom of the stack to the top (the
  top is on the right):

  ```stack
  func + (int, int) (int)
  -- before: (string, int, int)
  -- after: (string, int)
  ```

  A literal shows only these lines. A constant, a data helper such as `T.f`
  and a special name such as `__line__` expand to other expressions; the
  lines show the stack before the first and after the last of them. In a
  `while`, the lines show the stack of each iteration. In an `if`, they show
  the stack of that branch.
- The lines are not shown when the stack is not known: after an error that
  comes before the expression in the `func` (the first error stops all the
  lines after it), at an expression that has an error, in a `while` that has
  an error, in a `func` that the checker does not check (for example a name
  with two definitions or a cycle of constants), at a constant without
  expressions, and in a `const`. Then the hover is as without the lines. The
  checks write no errors.
- The checker does not check a `func` body that is too deep or too much
  work: more than 512 nested blocks and constant uses, or more than 65536
  work. A constant adds the depth of its body at each use, and each use in a
  chain of constants counts one. The work counts each expression that the
  expansion of the constants visits, also each use of a constant without
  expressions and each binding of a `match`, and a call as the number of its
  results. The server measures
  the body before it copies or checks it. Then the hover is as without the
  lines, and the bindings in the body get no type.
- The stack lines need a smaller body: at most 2048 work and arguments of
  the `func`. A larger body gets no lines, but its bindings keep their types.
  A stack with more than 64 items is not copied and gets no lines.
- For a hover at a new position, the server checks the body of the `func`
  again and keeps only the two stacks at that position. It keeps the lines,
  or that there are none, for at most 256 positions and 1 MiB of lines for
  each analysis. A change of the document starts a new analysis.
- These positions get `null`: keywords, comments, type variables, names
  that do not resolve, literals without stack lines, and documents that are
  not open. A bound name that is also a constant is the constant, as in
  `slc`.
- Bad `params` get `-32602`.
- Imports resolve as in `slc`: `name.stack` relative to the directory where
  the server runs, then `$STACK_HOME/lib/name.stack`.
- If a file has a syntax error, the definitions before the error are used.
  Names after the error get `null`. A missing or broken import keeps the
  definitions that were loaded before it.

Go to definition (`textDocument/definition`) has the same positions, params,
imports and errors as hover. The result is a `Location` with the range of the
name of the definition, or `null`:

- A `func`, `extern`, `data`, `const`, field or match binding is its own
  definition. A name uses the definition that `slc` uses: the data helpers,
  then the constants, then the builtins, then the first `func`, `extern` or
  `data`. An `extern` goes to its name in the `Stack` file, not to C code.
- A bound name goes to the binding of the innermost `match`. It does not
  need a type.
- `T.f`, `T.f.set` and `T.f.offset` go to the field `f`. `T.init`,
  `T.sizeof`, `T.&` and `T.*` go to the name of `T`.
- The string of an import goes to the start of the file that `slc` imports
  (line 0, character 0). The position can be on any byte of the string, from
  the first quote to the last quote. The lookup is the lookup of `slc`, not
  relative to the file: `name.stack` relative to the directory where the
  server runs, then `$STACK_HOME/lib/name.stack`. An import that `slc`
  cannot open gets `null`. Other strings and the import keyword get `null`.
- Builtins, special names, literals and names that do not resolve get `null`.
- The URI of an open document stays as the client sent it. Other files get a
  `file://` URI of the absolute path, with percent escapes. `..` parts stay
  as they are, because a directory before them can be a symbolic link.

Completion (`textDocument/completion`) has the same positions, params and
imports as hover. The result is a `CompletionList` that is complete:

- The items are the names that start with the text from the start of the name
  at the cursor to the cursor. The `textEdit` of an item replaces all of that
  name, also the part after the cursor. A name can have dots and operator
  characters, as in `ptr.+`.
- In a body: data helpers, constants, builtin functions, the match bindings
  in scope, and `func` and `extern` definitions with `T.&` and `T.*`. In a
  signature or a data field: data types. A label is there one time, from the definition that
  `slc` uses. `detail` is the signature or the type, when it is known.
- The scan of the tokens finds the bindings in scope, so code that is not
  complete works. The names of `func`, `data`, `const` and `extern`
  definitions after a syntax error are also there, without `detail`.
- No items in comments, strings, numbers, or the name of a new definition,
  field or binding. There are no keywords and no snippets.

Formatting (`textDocument/formatting`) uses the rules of `slc fmt` (see
[Development](development.md)):

- The text of the open document is formatted, also when it is not saved.
  The server does not read or write a file.
- The style is fixed. The `options` of the request are ignored.
- The result is one `TextEdit` that replaces all the text of the document, or
  `[]` when the text is formatted or has a lexical or syntax error. The
  error is not reported.
- A carriage return between tokens is a lexical error, so a document with
  CRLF line ends gets `[]`. The server does not change line ends.
- A document that is not open gets `null`. A missing `textDocument.uri` gets
  `-32602`.

Stacks of a selection (`stack/stackRange`) is a custom request. It gives the
types on the stack before and after the selected expressions of a `func`
body, from the type checker of `slc`:

- `params` are `{"textDocument": {"uri": URI, "version": V}, "range":
  {"start": POSITION, "end": POSITION}}`. `version` is optional. The range
  uses UTF-16 positions as hover, and the end is not in the range. A
  character after the end of a line is the end of the line. An end line
  after the end of the document is the end of the text.
- A result with stacks is `{"before": "(T1, T2)", "after": "(T1)"}`. Each
  string is a list of types in parentheses, from the bottom of the stack to
  the top (the top is on the right), as in the stack lines of hover. An
  empty stack is `"()"`.
- A result without stacks is `{"reason": TEXT}`. TEXT is a short English
  sentence for the user. The client must not parse it. These are the
  reasons:
  - `the document is not open`
  - `the version of the document is not the version of the request`: the
    request has a `version` that is not the version of the open document.
  - `the selection is not in the document`: the start line is after the end
    of the document.
  - `the selection is empty`: it has only spaces, tabs and line ends.
  - `the selection is not in the body of a func`: it does not start after
    the `in` and before the `end` of a `func`. For example it is in a
    signature, a `const`, a `data`, between definitions, or in a `func` with
    a syntax error.
  - `the selection does not start at an expression`: it starts inside a
    token, at a keyword such as `else`, or in a comment of a body.
  - `the selection does not end at the end of an expression of its block`:
    it ends inside a token, or the last expression is in another block than
    the first, for example from an `if` branch into the `else` branch, or
    from a body to after its `fi`, `end` or `pool`.
  - `the stack types are not known for the selection`: as for the stack
    lines of hover (see below).
- Bad `params` get `-32602`: a missing `textDocument.uri` or `range`, a
  position that is not two integers from 0 to 2147483647, a start after the
  end, or a `version` that is not an integer or `null`.
- The server removes the spaces, tabs and line ends at the two ends of the
  selection. Then the selection must start at the first token of an
  expression and end at the end of the last token of an expression in the
  same block: the body of the `func`, an `if` branch, an `else` branch, a
  `match` body, a `while` condition or a `while` body. Comments and spaces
  can come after the last expression, up to the end of the selection. A
  `-` at the end of the selection does not start a comment. A whole
  `if ... fi`, `match ... end` or `while ... pool` is one expression, and
  its last keyword must be in the selection. A selection can start at the
  condition before an `if`, or at the `if`: then the `bool` is the top of
  `before`.
- `before` is the stack before the first expression and `after` is the stack
  after the last expression, from one check of the body. The server gives
  both stacks or a reason, never one of them. The rules are the rules of the
  stack lines of hover: an error before or in the selection, a `while` with
  an error around the selection, a whole `if` with branches that do not
  match, a body that is too deep or too much work, a stack with more than 64
  items, and a selection that starts or ends at a constant without
  expressions give no stacks. A constant in the selection expands as in
  `slc`. In a `while` body the stacks are of one iteration.
- The text of the open document is used, also when it is not saved. A change
  of the document starts a new analysis. The server keeps the result of at
  most 256 selections of each analysis, in the same 1 MiB as the stack lines
  of hover.
- The server answers with the text that it has when it reads the request.
  A client that changes the document before the reply comes must ignore the
  reply, or send `version` so that the server gives the version reason. A
  server without this request, for example an older `stackls`, answers
  `-32601` (method not found). The client must show that the request is not
  supported, and not show it as an error of the selection.

## Known limitations

- Memory grows with each message. The `Stack` runtime puts each computed
  `int`, `bool` and `ptr` into a cell that it never frees (see
  [Runtime memory](runtime.md)). The server frees each JSON tree, frame buffer,
  document text and the lists of an analysis with `ptr.free`, but cells and
  syntax trees stay. A measurement gave about 150 KB for each small request.
- The first hover after a change analyses the document again. Later hovers
  use the same analysis until a document opens, changes or closes. The server
  keeps the parsed imports and parses an import again only when its text
  changes. Measurements on x86-64 Linux: the first hover in a file that
  imports `stdlib` adds about 50 MB, and each hover after a change about
  5 MB. For a file that imports the compiler (`stackls.stack`) the first hover
  adds about 620 MB and each hover after a change about 50 MB. Restart the
  server to give the memory back.
- The measurements above are for hovers without stack lines. A hover with
  stack lines also checks the body of its `func` again at each new position,
  so it uses more time and cells.
- The server reads an import that is not open from disk at each analysis.
  It does not watch files, so a change on disk is seen at the next analysis.
- Imports resolve from the directory where the editor starts the server.
- The server handles one message at a time. `$/cancelRequest` is ignored.
- If the client closes stdout, the write gets `SIGPIPE` and the server stops.
- The server runs only on x86-64 Linux, as the `Stack` compiler.

## Neovim

The flake exports a [Nixvim](https://github.com/nix-community/nixvim) module
as `nixvimModules.default`. The flake does not depend on Nixvim. The module
uses the `lib` and `pkgs` of the configuration that imports it. It needs
Neovim 0.11 or later, because it uses `vim.lsp.config` and `vim.lsp.enable`.
The syntax file is also in `editors/neovim/syntax/stack.vim`.

Add this repository to the inputs of your flake, and give the inputs to
Home Manager:

```nix
{
  inputs.stack-lang-c.url = "github:alexjercan/stack-lang-c";

  # home-manager.lib.homeManagerConfiguration {
  #   extraSpecialArgs = {inherit inputs;};
  #   ...
  # }
}
```

Then import the module in `programs.nixvim`:

```nix
{inputs, ...}: {
  programs.nixvim = {
    imports = [inputs.stack-lang-c.nixvimModules.default];
    stack.syntax.enable = true;
    stack.lsp.enable = true;
    stack.lsp.config = {root_markers = [".git"];};
  };
}
```

Options:

- `stack.syntax.enable` (default `false`): adds `syntax/stack.vim`.
- `stack.lsp.enable` (default `false`): configures and enables the client
  `stackls` with `vim.lsp.config` and `vim.lsp.enable`.
- `stack.lsp.package` (default: the `default` package of this flake): the
  package that gives `bin/stackls`.
- `stack.lsp.config` (default `{}`): client options for
  `vim.lsp.config("stackls", ...)`, see `:h vim.lsp.Config`.
- `stack.lsp.stackRange.key` (default `"K"`): the visual mode key that
  shows the stack types of the selection (see
  [Stacks of a selection](#stacks-of-a-selection)). `null` adds no mapping.
- `stack.lsp.stackRange.ghost.enable` (default `false`): dim stack hints at
  the end of the line (see [Ghost stack hints](#ghost-stack-hints)). It does
  not depend on `stack.lsp.stackRange.key`, also when the key is `null`.

Each of the two features also maps `*.stack` to the filetype `stack`. If
both are `false`, the module changes nothing.

The default client options are:

- `cmd`: the absolute path of `bin/stackls` in `stack.lsp.package`.
- `filetypes`: `["stack"]`.
- `cmd_env.STACK_HOME`: the root of `stack.lsp.package`. `@import` finds
  the libraries in `$STACK_HOME/lib`.

A key in `stack.lsp.config` replaces the default value of that key. Other
keys of `cmd_env` are added to `STACK_HOME`. `stack.lsp.config` configures
only the client. `stackls` does not read `settings` or `init_options`.

The module adds no keymaps for normal mode (for visual `K` see [Stacks of a
selection](#stacks-of-a-selection)). Use your own keymap for hover,
for example `K` from `plugins.lsp.keymaps`.

`STACK_HOME` must have the libraries of the same version as the server. The
default package has `bin/slc`, `bin/stackls` and `lib`, so its root is
correct. The package `stackls` has only the server. If you use it, set
`STACK_HOME` to a directory that has `lib`:

```nix
{inputs, pkgs, ...}: let
  stack = inputs.stack-lang-c.packages.${pkgs.stdenv.hostPlatform.system};
in {
  programs.nixvim.stack.lsp = {
    enable = true;
    package = stack.stackls;
    config.cmd_env.STACK_HOME = "${stack.default}";
  };
}
```

To use a development build from `make`, set `cmd` and `STACK_HOME` to the
repository:

```nix
{
  programs.nixvim.stack.lsp = {
    enable = true;
    config = {
      cmd = ["/home/me/stack-lang-c/out/stackls"];
      cmd_env.STACK_HOME = "/home/me/stack-lang-c";
    };
  };
}
```

Neovim starts the server in its current directory. `@import` of a relative
path resolves from that directory (see [Known limitations](#known-limitations)).
Set `cmd_cwd` in `stack.lsp.config` to use another directory.

### Stacks of a selection

With `stack.lsp.enable`, the module maps `stack.lsp.stackRange.key` (`K`) in
visual mode (`:xmap`), local to each buffer where `stackls` attaches. When
the last `stackls` client detaches from the buffer, the module removes its
mapping. Other buffers and normal mode `K` do not change. A buffer-local
visual mapping of the same key from you stays, also when you set it after
the attach. The code is `editors/neovim/lua/stackls/range.lua`. Without
Nixvim, put `editors/neovim` in `runtimepath` and call
`require("stackls.range").setup({ key = "K" })`.

In buffers of `stackls`, the buffer-local mapping is used before a global
visual `K` of yours and before the built-in visual `K` (`'keywordprg'`). To
keep them, set another key or no key:

```nix
{
  programs.nixvim.stack.lsp.stackRange.key = "<leader>s"; # or null
}
```

Select whole expressions of a `func` body and push `K`. Neovim leaves visual
mode, sends `stack/stackRange` to `stackls` of the buffer, and shows the
reply in a popup as hover does:

```
before: (ptr, box)
after:  (ptr, box, int)
```

- A characterwise selection (`v`) uses `'selection'`: `inclusive` and `old`
  have the last character, `exclusive` does not. Both directions give the
  same range. `$` ends at the end of the line.
- A character is what the cursor moves over: a character with its
  composing characters, or a grapheme cluster such as an emoji with ZWJ or
  a flag. Positions are UTF-16, so a character outside the BMP has two
  units.
- A linewise selection (`V`) is from the start of its first line to the end
  of its last line, also at the end of the file.
- A blockwise selection (`CTRL-V`) is not sent. A message tells that it is
  not supported.
- The request has the version of the buffer. Neovim sends the changes that
  are not sent yet before the request, so the text that is not saved is
  used.
- A reason of the server, for example `the selection is empty`, shows in
  the popup.
- A server without `stack/stackRange` (`-32601`) gives the message `this
  stackls does not support stack/stackRange`. Other errors and a buffer
  without `stackls` also give a message.
- A reply is ignored when the buffer changed, when it is not the current
  buffer, when the client detached from the buffer, or when a newer request
  was sent.

### Ghost stack hints

With `stack.lsp.stackRange.ghost.enable = true`, the module shows the stacks
of `stack/stackRange` as dim virtual text at the end of a line, in buffers
where `stackls` attaches:

```
    dup 1 +                -- (int) -> (int, int)
```

The code is `editors/neovim/lua/stackls/ghost.lua`. Without Nixvim, call
`require("stackls.ghost").setup({})`. The options are `delay` (ms, default
`300`) and `timeout` (ms, default `10000`).

- Normal mode asks for the whole current line. A blank line sends nothing.
- Characterwise (`v`) and linewise (`V`) visual mode ask for the selection,
  with the same range as the visual key. The hint is at the end of the last
  selected line.
- The request goes after a pause of `delay` ms without a change. At most
  one request waits for a reply. When the pause of a state ends while a
  request waits, that state is sent at the reply, but only if it is still
  the current state. A newer state always waits its whole pause.
- After `timeout` ms without a reply, the module cancels the request
  (`$/cancelRequest`), frees the slot and sends a state that waits, without
  a key from you. It does not ask again for the state of the cancelled
  request. A late reply is ignored.
- When `stackls` detaches from a buffer, the module cancels the request of
  that buffer and client and forgets its replies. After a new attach, the
  same line or selection is asked again, and a reply from before the
  detach is ignored.
- The hint goes away at once when the line, the selection, the text, the
  mode, the buffer or the window changes, and when `stackls` detaches.
  Moves in the same line in normal mode keep the hint and send nothing.
- A reply is shown only when the window, buffer, text version, mode,
  selection and client are the same as for the request.
- Blockwise visual mode, insert mode and other modes, a reason of the
  server (for example for `true if`), errors and a server without
  `stack/stackRange` show nothing and give no message. After `-32601` the
  module sends no more requests to that client.
- The hint is an extmark, not text of the buffer. The highlight group is
  `StackRangeGhost` (default: a link to `Comment`).
- The module adds no mappings. Normal `K` and the visual key do not change,
  and a ghost request does not stop or hide the popup of the visual key.

Limitations:

- The module does not ask again while the window, the line or selection
  and the text stay the same. A change of an imported file does not update
  the hint until one of them changes.
- The stacks of a whole line are of its expressions. A line that is not
  whole expressions, for example `true if` of a multi-line `if`, shows
  nothing.
- On Neovim without `nvim__ns_set`, the hint shows in each window of the
  buffer.
