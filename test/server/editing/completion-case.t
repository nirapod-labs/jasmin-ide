A name is matched whatever the case of the word typed, and by the start of
any of its underscore-separated parts. Each item carries the whole label as
its filter text and an edit that replaces the typed word with the label in
its real case, so `sha` becomes `SHA_ROUNDS` and not `shaSHA_ROUNDS`. The
sort text puts a match of the same case before one of another case, and that
before a match on a part.

  $ cat > session.txt <<'EOF'
  > {"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}
  > 
  > {"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"file:///tmp/case.jazz","languageId":"jasmin-crypto","version":1,"text":"param int SHA_ROUNDS = 64;\nparam int ROUNDS = 10;\nparam int rounds_x = 3;\nfn f() -> reg u32 {\n  reg u32 out;\n  out = 0;\n  return out;\n}\n"}}}
  > 
  > {"jsonrpc":"2.0","id":2,"method":"textDocument/completion","params":{"textDocument":{"uri":"file:///tmp/case.jazz"},"position":{"line":5,"character":2}}}
  > 
  > {"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"file:///tmp/case.jazz","version":2},"contentChanges":[{"text":"param int SHA_ROUNDS = 64;\nparam int ROUNDS = 10;\nparam int rounds_x = 3;\nfn f() -> reg u32 {\n  reg u32 out;\n  out = sha\n  out = 0;\n  return out;\n}\n"}]}}
  > 
  > {"jsonrpc":"2.0","id":3,"method":"textDocument/completion","params":{"textDocument":{"uri":"file:///tmp/case.jazz"},"position":{"line":5,"character":11}}}
  > 
  > {"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"file:///tmp/case.jazz","version":3},"contentChanges":[{"text":"param int SHA_ROUNDS = 64;\nparam int ROUNDS = 10;\nparam int rounds_x = 3;\nfn f() -> reg u32 {\n  reg u32 out;\n  out = rou\n  out = 0;\n  return out;\n}\n"}]}}
  > 
  > {"jsonrpc":"2.0","id":4,"method":"textDocument/completion","params":{"textDocument":{"uri":"file:///tmp/case.jazz"},"position":{"line":5,"character":11}}}
  > 
  > {"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"file:///tmp/case.jazz","version":4},"contentChanges":[{"text":"param int SHA_ROUNDS = 64;\nparam int ROUNDS = 10;\nparam int rounds_x = 3;\nfn f() -> reg u32 {\n  reg u32 out;\n  // sha\n  out = 0;\n  return out;\n}\n"}]}}
  > 
  > {"jsonrpc":"2.0","id":5,"method":"textDocument/completion","params":{"textDocument":{"uri":"file:///tmp/case.jazz"},"position":{"line":5,"character":9}}}
  > 
  > {"jsonrpc":"2.0","id":6,"method":"shutdown"}
  > EOF

  $ ../../client/jide_test_client.exe --server ../../../lsp-server/native/main.exe --timeout 3000 session.txt > replies.txt 2> server.err; echo "status $?"
  status 0

The word `sha` finds the constant. The edit covers the three typed characters,
columns 8 to 11 of line 5.

  $ grep '^3 result' replies.txt
  3 result [{"detail":"param int","filterText":"SHA_ROUNDS","kind":6,"label":"SHA_ROUNDS","sortText":"10SHA_ROUNDS","textEdit":{"newText":"SHA_ROUNDS","range":{"end":{"character":11,"line":5},"start":{"character":8,"line":5}}}}]

The word `rou` finds three names: the lower-case one first, then the same word
in capitals, then the one that has it as a part.

  $ grep '^4 result' replies.txt | grep -o '"label":"[^"]*"\|"sortText":"[^"]*"'
  "label":"rounds_x"
  "sortText":"00rounds_x"
  "label":"ROUNDS"
  "sortText":"10ROUNDS"
  "label":"SHA_ROUNDS"
  "sortText":"20SHA_ROUNDS"

Inside a comment nothing is offered.

  $ grep '^5 result' replies.txt
  5 result []
