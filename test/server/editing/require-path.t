Completion inside the string of a `require` lists the directory the typed path
names. The project holds `src/main.jazz`, a neighbour `a.jinc`, a directory
`lib` with `x.jinc`, a hidden directory, a `_build` directory and a file that
is not Jasmin, and a sibling directory `common`. `jasmin.json` binds the name
`Inc` to a second tree, `inc`, which holds `hash.jinc` and a directory.

The directory the test runs in is dune's sandbox, whose name changes on every
run, so the record prints it as `$ROOT`.

  $ mkdir -p project/src/lib project/src/.hidden project/src/_build project/inc/util project/common
  $ printf 'param int N = 1;\n' > project/src/a.jinc
  $ printf 'param int X = 2;\n' > project/src/lib/x.jinc
  $ printf 'param int H = 3;\n' > project/inc/hash.jinc
  $ printf 'param int U = 4;\n' > project/inc/util/u.jinc
  $ printf 'param int C = 5;\n' > project/common/c.jinc
  $ printf 'not jasmin\n' > project/src/notes.txt
  $ printf 'param int Y = 6;\n' > project/src/.hidden/h.jinc
  $ printf 'param int Y = 7;\n' > project/src/_build/g.jinc
  $ printf 'param int M = 0;\n' > project/src/main.jazz
  $ printf '{ "dependencies": { "Inc": "inc" } }\n' > project/jasmin.json
  $ root="file://$PWD/project"
  $ sed "s|@ROOT@|$root|g" > session.txt <<'EOF'
  > {"jsonrpc":"2.0","id":1,"method":"initialize","params":{"rootUri":"@ROOT@","capabilities":{}}}
  > 
  > {"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"@ROOT@/src/main.jazz","languageId":"jasmin-crypto","version":1,"text":"require \"\";\n"}}}
  > 
  > {"jsonrpc":"2.0","id":2,"method":"textDocument/completion","params":{"textDocument":{"uri":"@ROOT@/src/main.jazz"},"position":{"line":0,"character":9}}}
  > 
  > {"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"@ROOT@/src/main.jazz","version":2},"contentChanges":[{"text":"require \"../c\";\n"}]}}
  > 
  > {"jsonrpc":"2.0","id":3,"method":"textDocument/completion","params":{"textDocument":{"uri":"@ROOT@/src/main.jazz"},"position":{"line":0,"character":13}}}
  > 
  > {"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"@ROOT@/src/main.jazz","version":3},"contentChanges":[{"text":"require \"../common/\";\n"}]}}
  > 
  > {"jsonrpc":"2.0","id":4,"method":"textDocument/completion","params":{"textDocument":{"uri":"@ROOT@/src/main.jazz"},"position":{"line":0,"character":19}}}
  > 
  > {"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"@ROOT@/src/main.jazz","version":4},"contentChanges":[{"text":"from Inc require \"\";\n"}]}}
  > 
  > {"jsonrpc":"2.0","id":5,"method":"textDocument/completion","params":{"textDocument":{"uri":"@ROOT@/src/main.jazz"},"position":{"line":0,"character":18}}}
  > 
  > {"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"@ROOT@/src/main.jazz","version":5},"contentChanges":[{"text":"from \n"}]}}
  > 
  > {"jsonrpc":"2.0","id":6,"method":"textDocument/completion","params":{"textDocument":{"uri":"@ROOT@/src/main.jazz"},"position":{"line":0,"character":5}}}
  > 
  > {"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"@ROOT@/src/main.jazz","version":6},"contentChanges":[{"text":"require \n"}]}}
  > 
  > {"jsonrpc":"2.0","id":7,"method":"textDocument/completion","params":{"textDocument":{"uri":"@ROOT@/src/main.jazz"},"position":{"line":0,"character":8}}}
  > 
  > {"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"@ROOT@/src/main.jazz","version":7},"contentChanges":[{"text":"param int N = 4;\nexport fn f(reg u64 a) -> reg u64 {\n  reg u64 x;\n  x = a/1;\n  return x;\n}\n"}]}}
  > 
  > {"jsonrpc":"2.0","id":8,"method":"textDocument/completion","params":{"textDocument":{"uri":"@ROOT@/src/main.jazz"},"position":{"line":3,"character":8}}}
  > 
  > {"jsonrpc":"2.0","id":9,"method":"shutdown"}
  > EOF

  $ ../../client/jide_test_client.exe --server ../../../lsp-server/native/main.exe --timeout 3000 session.txt > replies.txt 2> server.err; echo "status $?"
  status 0

A bare require lists the directories, then the files, beside the document. The
document itself, the hidden directory, `_build` and the text file are left
out. The edit replaces nothing, because the cursor is between the quotes. A
directory asks the client to open the menu again.

  $ grep '^2 result' replies.txt
  2 result [{"command":{"command":"editor.action.triggerSuggest","title":"Suggest"},"filterText":"lib/","kind":19,"label":"lib/","sortText":"00lib/","textEdit":{"newText":"lib/","range":{"end":{"character":9,"line":0},"start":{"character":9,"line":0}}}},{"filterText":"a.jinc","kind":17,"label":"a.jinc","sortText":"01a.jinc","textEdit":{"newText":"a.jinc","range":{"end":{"character":9,"line":0},"start":{"character":9,"line":0}}}}]

After `../c` the edit replaces the `c` only, and the directory it names is the
parent of the document's.

  $ grep '^3 result' replies.txt
  3 result [{"command":{"command":"editor.action.triggerSuggest","title":"Suggest"},"filterText":"common/","kind":19,"label":"common/","sortText":"00common/","textEdit":{"newText":"common/","range":{"end":{"character":13,"line":0},"start":{"character":12,"line":0}}}}]

After `../common/` the directory read is `common`.

  $ grep '^4 result' replies.txt
  4 result [{"filterText":"c.jinc","kind":17,"label":"c.jinc","sortText":"01c.jinc","textEdit":{"newText":"c.jinc","range":{"end":{"character":19,"line":0},"start":{"character":19,"line":0}}}}]

After `from Inc require` completion lists the directory `jasmin.json` binds to
`Inc`.

  $ grep '^5 result' replies.txt
  5 result [{"command":{"command":"editor.action.triggerSuggest","title":"Suggest"},"filterText":"util/","kind":19,"label":"util/","sortText":"00util/","textEdit":{"newText":"util/","range":{"end":{"character":18,"line":0},"start":{"character":18,"line":0}}}},{"filterText":"hash.jinc","kind":17,"label":"hash.jinc","sortText":"01hash.jinc","textEdit":{"newText":"hash.jinc","range":{"end":{"character":18,"line":0},"start":{"character":18,"line":0}}}}]

After `from ` the include names are offered, each with the directory it is
bound to.

  $ grep '^6 result' replies.txt | sed -e "s|$PWD|\$ROOT|g"
  6 result [{"detail":"$ROOT/project/inc","filterText":"Inc","kind":9,"label":"Inc","sortText":"00Inc","textEdit":{"newText":"Inc","range":{"end":{"character":5,"line":0},"start":{"character":5,"line":0}}}}]

After `require ` with no quote yet the files come with their quotes.

  $ grep '^7 result' replies.txt
  7 result [{"command":{"command":"editor.action.triggerSuggest","title":"Suggest"},"filterText":"lib/","kind":19,"label":"lib/","sortText":"00lib/","textEdit":{"newText":"\"lib/","range":{"end":{"character":8,"line":0},"start":{"character":8,"line":0}}}},{"filterText":"a.jinc","kind":17,"label":"a.jinc","sortText":"01a.jinc","textEdit":{"newText":"\"a.jinc\"","range":{"end":{"character":8,"line":0},"start":{"character":8,"line":0}}}}]

A slash that is a division is no path: asked after it, completion offers
what fits an expression, here the two boolean words.

  $ grep '^8 result' replies.txt
  8 result [{"filterText":"false","kind":14,"label":"false","sortText":"03false","textEdit":{"newText":"false","range":{"end":{"character":8,"line":3},"start":{"character":8,"line":3}}}},{"filterText":"true","kind":14,"label":"true","sortText":"03true","textEdit":{"newText":"true","range":{"end":{"character":8,"line":3},"start":{"character":8,"line":3}}}}]
