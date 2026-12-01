Completion and signature help come every keystroke, so they answer from the
last check and do not start one. The first completion has no check to read
and forces one, which publishes the diagnostics. After an edit, the second
completion is answered at once from that check, with the word read from the
new text: `o` lists `out`, which only the old check knows, and no diagnostics
come before the reply. Rename still checks first, because its edits must
match the text as it is now.

  $ cat > session.txt <<'EOF'
  > {"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}
  > 
  > {"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"file:///tmp/snap.jazz","languageId":"jasmin-crypto","version":1,"text":"fn f() -> reg u32 {\n  reg u32 out;\n  out = 0;\n  return out;\n}\n"}}}
  > 
  > {"jsonrpc":"2.0","id":2,"method":"textDocument/completion","params":{"textDocument":{"uri":"file:///tmp/snap.jazz"},"position":{"line":2,"character":2}}}
  > 
  > {"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"file:///tmp/snap.jazz","version":2},"contentChanges":[{"text":"fn f() -> reg u32 {\n  reg u32 out;\n  o\n  out = 0;\n  return out;\n}\n"}]}}
  > 
  > {"jsonrpc":"2.0","id":3,"method":"textDocument/completion","params":{"textDocument":{"uri":"file:///tmp/snap.jazz"},"position":{"line":2,"character":3}}}
  > 
  > {"jsonrpc":"2.0","id":4,"method":"textDocument/rename","params":{"textDocument":{"uri":"file:///tmp/snap.jazz"},"position":{"line":3,"character":2},"newName":"res"}}
  > 
  > {"jsonrpc":"2.0","id":5,"method":"shutdown"}
  > EOF

  $ ../../client/jide_test_client.exe --server ../../../lsp-server/native/main.exe --timeout 3000 session.txt > replies.txt 2> server.err; echo "status $?"
  status 0

  $ grep -v '^1 result' replies.txt | sed -e 's/"version":[0-9]*/"version":<v>/' -e 's/^2 result .*/2 result <the keywords and out>/'
  - textDocument/publishDiagnostics {"diagnostics":[],"uri":"file:///tmp/snap.jazz","version":<v>}
  2 result <the keywords and out>
  3 result [{"detail":"reg u32","filterText":"out","kind":6,"label":"out","sortText":"00out","textEdit":{"newText":"out","range":{"end":{"character":3,"line":2},"start":{"character":2,"line":2}}}}]
  - textDocument/publishDiagnostics {"diagnostics":[{"code":"syntax-error","codeDescription":{"href":"https://github.com/nirapod-labs/jasmin-ide/blob/main/docs/diagnostics.md#syntax-error"},"message":"unexpected token","range":{"end":{"character":5,"line":3},"start":{"character":2,"line":3}},"severity":1,"source":"jasmin"},{"code":"unparsed-item","codeDescription":{"href":"https://github.com/nirapod-labs/jasmin-ide/blob/main/docs/diagnostics.md#unparsed-item"},"message":"an item could not be parsed and is not in the tree","range":{"end":{"character":8,"line":4},"start":{"character":2,"line":4}},"severity":1,"source":"jasmin-lsp"}],"uri":"file:///tmp/snap.jazz","version":<v>}
  4 error {"code":-32803,"message":"the document has recovered syntax errors, so no rename is offered"}
  5 result null
