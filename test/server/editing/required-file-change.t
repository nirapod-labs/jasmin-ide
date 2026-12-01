A change to a file a document requires reaches the diagnostics of that
document. The directory holds `lib.jinc`, which defines the inline function
`f`, and `entry.jazz`, which requires it and calls `f`. The client opens both.

Request 2 asks for the symbols of the entry, which makes the server check it:
the entry is clean. The client then changes the library, in its buffer only,
and renames `f` to `g`. Request 3 asks for the symbols of the entry again.
The entry's own text has not changed, but the file it read has, so the server
checks it again before it answers, and the call to `f` is reported as an
unknown name. The check reads the open buffer of the library, not the file on
disk, which still defines `f`.

The directory the test runs in is dune's sandbox, whose name changes on every
run, so the record prints it as `$ROOT`.

  $ mkdir project
  $ printf 'inline fn f() -> reg u32 {\n  reg u32 r;\n  r = 0;\n  return r;\n}\n' > project/lib.jinc
  $ printf 'require "lib.jinc"\nexport fn main() -> reg u32 {\n  reg u32 r;\n  r = f();\n  return r;\n}\n' > project/entry.jazz
  $ root="file://$PWD/project"
  $ sed "s|@ROOT@|$root|g" > session.txt <<'EOF'
  > {"jsonrpc":"2.0","id":1,"method":"initialize","params":{"rootUri":"@ROOT@","capabilities":{}}}
  > 
  > {"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"@ROOT@/lib.jinc","languageId":"jasmin-crypto","version":1,"text":"inline fn f() -> reg u32 {\n  reg u32 r;\n  r = 0;\n  return r;\n}\n"}}}
  > 
  > {"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"@ROOT@/entry.jazz","languageId":"jasmin-crypto","version":1,"text":"require \"lib.jinc\"\nexport fn main() -> reg u32 {\n  reg u32 r;\n  r = f();\n  return r;\n}\n"}}}
  > 
  > {"jsonrpc":"2.0","id":2,"method":"textDocument/documentSymbol","params":{"textDocument":{"uri":"@ROOT@/entry.jazz"}}}
  > 
  > {"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"@ROOT@/lib.jinc","version":2},"contentChanges":[{"text":"inline fn g() -> reg u32 {\n  reg u32 r;\n  r = 0;\n  return r;\n}\n"}]}}
  > 
  > {"jsonrpc":"2.0","id":3,"method":"textDocument/documentSymbol","params":{"textDocument":{"uri":"@ROOT@/entry.jazz"}}}
  > 
  > {"jsonrpc":"2.0","id":4,"method":"shutdown"}
  > EOF

  $ ../../client/jide_test_client.exe --server ../../../lsp-server/native/main.exe --timeout 3000 session.txt > replies.txt 2> server.err; echo "status $?"
  status 0

  $ grep -v '^1 result' replies.txt | sed -e "s|$PWD|\$ROOT|g"
  - textDocument/publishDiagnostics {"diagnostics":[],"uri":"file://$ROOT/project/entry.jazz","version":1}
  2 result [{"children":[{"kind":2,"name":"lib.jinc","range":{"end":{"character":18,"line":0},"start":{"character":0,"line":0}},"selectionRange":{"end":{"character":18,"line":0},"start":{"character":8,"line":0}}}],"kind":2,"name":"require","range":{"end":{"character":18,"line":0},"start":{"character":0,"line":0}},"selectionRange":{"end":{"character":18,"line":0},"start":{"character":0,"line":0}}},{"detail":"fn main() -> reg u32","kind":12,"name":"main","range":{"end":{"character":1,"line":5},"start":{"character":18,"line":0}},"selectionRange":{"end":{"character":14,"line":1},"start":{"character":10,"line":1}}}]
  - textDocument/publishDiagnostics {"diagnostics":[{"code":"unknown-function","codeDescription":{"href":"https://github.com/nirapod-labs/jasmin-ide/blob/main/docs/diagnostics.md#unknown-function"},"message":"unknown function: `f'","range":{"end":{"character":7,"line":3},"start":{"character":6,"line":3}},"severity":1,"source":"jasmin"}],"uri":"file://$ROOT/project/entry.jazz","version":1}
  3 result [{"children":[{"kind":2,"name":"lib.jinc","range":{"end":{"character":18,"line":0},"start":{"character":0,"line":0}},"selectionRange":{"end":{"character":18,"line":0},"start":{"character":8,"line":0}}}],"kind":2,"name":"require","range":{"end":{"character":18,"line":0},"start":{"character":0,"line":0}},"selectionRange":{"end":{"character":18,"line":0},"start":{"character":0,"line":0}}},{"detail":"fn main() -> reg u32","kind":12,"name":"main","range":{"end":{"character":1,"line":5},"start":{"character":18,"line":0}},"selectionRange":{"end":{"character":14,"line":1},"start":{"character":10,"line":1}}}]
  4 result null
