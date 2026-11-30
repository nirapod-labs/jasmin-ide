Hover shows the comment written above a declaration, under its signature, as
Markdown, and it does so for a function in a file reached through `require`.
The library is `fixtures/documented.jinc`: `twice` has a block comment above
it. Request 2 asks the call of `twice` in the entry document: the signature is
the one the library writes, and the comment follows it. Request 3 asks a local
of the entry's own, which has no comment and shows none. Request 4 asks the
intrinsic `VPADD_8u32`, which hovers as the compiler's own signature for it.

The directory the test runs in is dune's sandbox, whose name changes on every
run, so the record prints it as `$ROOT`.

  $ uri="file://$PWD/fixtures/entry.jazz"
  $ sed "s|@URI@|$uri|g" > session.txt <<'EOS'
  > {"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}
  > 
  > {"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"@URI@","languageId":"jasmin-crypto","version":1,"text":"require \"documented.jinc\"\n\nfn main(reg u32 a) -> reg u32 {\n  reg u32 r;\n  r = twice(a);\n  return r;\n}\n\nfn wide(reg u256 p, reg u256 q) -> reg u256 {\n  reg u256 s;\n  s = #VPADD_8u32(p, q);\n  return s;\n}\n"}}}
  > 
  > {"jsonrpc":"2.0","id":2,"method":"textDocument/hover","params":{"textDocument":{"uri":"@URI@"},"position":{"line":4,"character":6}}}
  > 
  > {"jsonrpc":"2.0","id":3,"method":"textDocument/hover","params":{"textDocument":{"uri":"@URI@"},"position":{"line":5,"character":9}}}
  > 
  > {"jsonrpc":"2.0","id":4,"method":"textDocument/hover","params":{"textDocument":{"uri":"@URI@"},"position":{"line":10,"character":10}}}
  > 
  > {"jsonrpc":"2.0","id":5,"method":"shutdown"}
  > EOS

  $ ../../client/jide_test_client.exe --server ../../../lsp-server/native/main.exe --timeout 3000 session.txt > replies.txt 2> server.err; echo "status $?"
  status 0

  $ sed -e "s|$PWD|\$ROOT|g" -e 's/"version":"[^"]*"/"version":"<version>"/' replies.txt
  1 result {"capabilities":{"completionProvider":{"resolveProvider":false,"triggerCharacters":["#",":","\"","/"]},"definitionProvider":true,"documentHighlightProvider":true,"documentSymbolProvider":true,"hoverProvider":true,"referencesProvider":true,"renameProvider":{"prepareProvider":true},"signatureHelpProvider":{"triggerCharacters":["(",","]},"textDocumentSync":1},"serverInfo":{"name":"jasmin-lsp","version":"<version>"}}
  - textDocument/publishDiagnostics {"diagnostics":[],"uri":"file://$ROOT/fixtures/entry.jazz","version":1}
  2 result {"contents":{"kind":"markdown","value":"```jasmin\nfn twice(reg u32 x) -> reg u32\n```\n\nDoubles the word.\nReads one register and writes none."},"range":{"end":{"character":11,"line":4},"start":{"character":6,"line":4}}}
  3 result {"contents":{"kind":"markdown","value":"```jasmin\nreg u32 r\n```"},"range":{"end":{"character":10,"line":5},"start":{"character":9,"line":5}}}
  4 result {"contents":{"kind":"markdown","value":"```jasmin\n#VPADD_8u32(u256, u256) -> u256\n```"},"range":{"end":{"character":17,"line":10},"start":{"character":7,"line":10}}}
  5 result null
