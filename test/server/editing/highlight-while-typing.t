A document highlight is answered from the snapshot of the last check, so a
client that asks for one after every keystroke does not cost a check and does
not see the diagnostics published again before the reply. The ranges are
those of the text the client has now: the snapshot's spans are mapped onto it.

The test opens a document and asks for its symbols, which makes the server
check it. The client then types a comment line before the assignment to `x`,
which moves the assignment and the return down by one line, and asks for the
highlights of `x` at its new place. The reply has no publishDiagnostics before
it, and the ranges are those of the declaration, which is before the typed
line and has not moved, and of the assignment and the return, which are one
line further down.

  $ cat > session.txt <<'EOS'
  > {"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}
  > 
  > {"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"file:///tmp/typing.jazz","languageId":"jasmin-crypto","version":1,"text":"fn f() -> reg u32 {\n  reg u32 x;\n  x = 0;\n  return x;\n}\n"}}}
  > 
  > {"jsonrpc":"2.0","id":2,"method":"textDocument/documentSymbol","params":{"textDocument":{"uri":"file:///tmp/typing.jazz"}}}
  > 
  > {"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"file:///tmp/typing.jazz","version":2},"contentChanges":[{"text":"fn f() -> reg u32 {\n  reg u32 x;\n  // c\n  x = 0;\n  return x;\n}\n"}]}}
  > 
  > {"jsonrpc":"2.0","id":3,"method":"textDocument/documentHighlight","params":{"textDocument":{"uri":"file:///tmp/typing.jazz"},"position":{"line":3,"character":2}}}
  > 
  > {"jsonrpc":"2.0","id":4,"method":"shutdown"}
  > EOS

  $ ../../client/jide_test_client.exe --server ../../../lsp-server/native/main.exe --timeout 3000 session.txt > replies.txt 2> server.err; echo "status $?"
  status 0

  $ grep -v '^1 result' replies.txt | sed -e 's/^2 result.*/2 result .../'
  - textDocument/publishDiagnostics {"diagnostics":[],"uri":"file:///tmp/typing.jazz","version":1}
  2 result ...
  3 result [{"kind":1,"range":{"end":{"character":11,"line":1},"start":{"character":10,"line":1}}},{"kind":3,"range":{"end":{"character":3,"line":3},"start":{"character":2,"line":3}}},{"kind":2,"range":{"end":{"character":10,"line":4},"start":{"character":9,"line":4}}}]
  4 result null
