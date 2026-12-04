The constant-time check runs through the server's own loop. The check is a
child process, and its result arrives while the client sends nothing: the
loop waits on the child's pipe beside its input, so the finding is published
the moment the check ends, with no request to carry it.

`branch.jazz` declares `x` secret and branches on it. Request 2 asks for the
symbols, which makes the server check the document: the typing result is
clean and is published before the reply, and the constant-time check starts.
`#expect-message` then waits for the one message the check's end publishes,
and the document is published again with the finding.

The directory the test runs in is dune's sandbox, whose name changes on every
run, so the record prints it as `$ROOT`.

  $ mkdir project
  $ printf '#[ct = "secret \342\206\222 secret"]\nexport fn f(reg u64 x) -> reg u64 {\n  reg u64 r = 0;\n  if (x == 0) { r = 1; }\n  return r;\n}\n' > project/branch.jazz
  $ root="file://$PWD/project"
  $ cat > open.txt <<'EOS'
  > {"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"@ROOT@/branch.jazz","languageId":"jasmin-crypto","version":1,"text":"#[ct = \"secret → secret\"]\nexport fn f(reg u64 x) -> reg u64 {\n  reg u64 r = 0;\n  if (x == 0) { r = 1; }\n  return r;\n}\n"}}}
  > 
  > {"jsonrpc":"2.0","id":2,"method":"textDocument/documentSymbol","params":{"textDocument":{"uri":"@ROOT@/branch.jazz"}}}
  > EOS
  $ sed "s|@ROOT@|$root|g" > session.txt <<'EOS'
  > {"jsonrpc":"2.0","id":1,"method":"initialize","params":{"rootUri":"@ROOT@","capabilities":{}}}
  > 
  > EOS
  $ sed "s|@ROOT@|$root|g" open.txt >> session.txt
  $ printf '\n#expect-message 30000\n\n{"jsonrpc":"2.0","id":3,"method":"shutdown"}\n' >> session.txt

  $ ../../client/jide_test_client.exe --server ../../../lsp-server/native/main.exe --timeout 3000 session.txt > replies.txt 2> server.err; echo "status $?"
  status 0

  $ grep -v -e '^1 result' -e '^2 result' replies.txt | sed -e "s|$PWD|\$ROOT|g"
  - textDocument/publishDiagnostics {"diagnostics":[],"uri":"file://$ROOT/project/branch.jazz","version":1}
  - textDocument/publishDiagnostics {"diagnostics":[{"code":"not-constant-time","codeDescription":{"href":"https://github.com/nirapod-labs/jasmin-ide/blob/main/docs/diagnostics.md#not-constant-time"},"message":"x has type secret it needs to be public","range":{"end":{"character":7,"line":3},"start":{"character":6,"line":3}},"severity":1,"source":"jasmin-ct"}],"uri":"file://$ROOT/project/branch.jazz","version":1}
  3 result null

With `constantTime.check` set to `off` in the initialize options, no check
starts: the typing result is the only publish, and nothing follows it.

  $ sed "s|@ROOT@|$root|g" > off.txt <<'EOS'
  > {"jsonrpc":"2.0","id":1,"method":"initialize","params":{"rootUri":"@ROOT@","capabilities":{},"initializationOptions":{"constantTime":{"check":"off"}}}}
  > 
  > EOS
  $ sed "s|@ROOT@|$root|g" open.txt >> off.txt
  $ printf '\n#expect-timeout 1000\n\n{"jsonrpc":"2.0","id":3,"method":"shutdown"}\n' >> off.txt

  $ ../../client/jide_test_client.exe --server ../../../lsp-server/native/main.exe --timeout 3000 off.txt > off.replies 2> off.err; echo "status $?"
  status 0

  $ grep -v -e '^1 result' -e '^2 result' off.replies | sed -e "s|$PWD|\$ROOT|g"
  - textDocument/publishDiagnostics {"diagnostics":[],"uri":"file://$ROOT/project/branch.jazz","version":1}
  3 result null
  $ grep 'constant-time checks' off.err
  [jasmin-lsp] constant-time checks are now off
