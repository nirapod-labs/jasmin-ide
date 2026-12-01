(* Tests for the locations the compiler writes into its messages: a place in
   the document's own file loses its path, a place in another file is written
   from the document's directory, and text that only looks like a place is not
   touched. *)

let failures = ref 0

let check name condition =
  if not condition then (
    incr failures;
    Printf.printf "FAIL %s\n%!" name)

let same name ~expected actual =
  if not (String.equal expected actual) then (
    incr failures;
    Printf.printf "FAIL %s\n  expected: %s\n  actual:   %s\n%!" name expected
      actual)

let plain = Jide_jasmin.Locate.plain_locations
let file = "/home/u/project/src/avx2/sha512.jinc"

let test_same_file () =
  same "same file: the path and the columns go"
    ~expected:"The function f is already declared at line 186"
    (plain ~file
       "The function f is already declared at \
        \"/home/u/project/src/avx2/sha512.jinc\", line 186 (10-21)");
  same "same file: one column" ~expected:"declared at line 7"
    (plain ~file
       "declared at \"/home/u/project/src/avx2/sha512.jinc\", line 7 (3)");
  same "same file: a place of several lines is its first line"
    ~expected:"declared at line 7"
    (plain ~file
       "declared at \"/home/u/project/src/avx2/sha512.jinc\", line 7 (3) to \
        line 9 (4)");
  same "same file: another spelling of the same path" ~expected:"at line 3"
    (plain ~file
       "at \"/home/u/project/src/../src/avx2/./sha512.jinc\", line 3 (1-2)")

let test_other_file () =
  same "other file: a sibling is written from the directory"
    ~expected:"at word.jinc, line 12"
    (plain ~file "at \"/home/u/project/src/avx2/word.jinc\", line 12 (1-2)");
  same "other file: a file one directory up"
    ~expected:"at ../word.jinc, line 12"
    (plain ~file "at \"/home/u/project/src/word.jinc\", line 12 (1-2)");
  same "other file: a file in a directory below"
    ~expected:"at lib/word.jinc, line 12"
    (plain ~file "at \"/home/u/project/src/avx2/lib/word.jinc\", line 12 (1-2)");
  same "other file: a file in another tree"
    ~expected:"at ../../../other/word.jinc, line 1"
    (plain ~file "at \"/home/u/other/word.jinc\", line 1 (1)");
  same "other file: the directory is the document's own" ~expected:"at line 4"
    (plain ~file:"/p/a.jinc" "at \"/p/a.jinc\", line 4 (1-2)")

let test_relative_names () =
  (* The compiler prints a file by the name it was given, so a relative
     document and a relative location compare through the working
     directory. *)
  same "relative: the same file" ~expected:"at line 5"
    (plain ~file:"src/a.jinc" "at \"src/a.jinc\", line 5 (1-2)");
  same "relative: another file of the directory" ~expected:"at b.jinc, line 5"
    (plain ~file:"src/a.jinc" "at \"src/b.jinc\", line 5 (1-2)");
  same "relative: a file beside the directory"
    ~expected:"at ../lib/b.jinc, line 5"
    (plain ~file:"src/a.jinc" "at \"lib/b.jinc\", line 5 (1-2)")

let test_text_around () =
  same "around: two places in one message"
    ~expected:"x at line 3 and y at word.jinc, line 8."
    (plain ~file:"/p/a.jinc"
       "x at \"/p/a.jinc\", line 3 (1) and y at \"/p/word.jinc\", line 8 (2-3).");
  same "around: a message with no place is the same"
    ~expected:"unknown variable: `x'"
    (plain ~file "unknown variable: `x'");
  same "around: other quoted text is kept"
    ~expected:"a \"quoted\" word and \"b\", line one"
    (plain ~file "a \"quoted\" word and \"b\", line one");
  same "around: a quote before a place does not hide it"
    ~expected:"\"a\" then line 3"
    (plain ~file:"/p/a.jinc" "\"a\" then \"/p/a.jinc\", line 3 (1)");
  same "around: a place with no file name is kept"
    ~expected:"at \"\", line 0 (0)"
    (plain ~file "at \"\", line 0 (0)");
  same "around: a place cut short is kept"
    ~expected:"at \"/p/a.jinc\", line 3 (1"
    (plain ~file:"/p/a.jinc" "at \"/p/a.jinc\", line 3 (1");
  same "around: an unterminated quote is kept" ~expected:"at \"/p/a.jinc"
    (plain ~file:"/p/a.jinc" "at \"/p/a.jinc");
  same "around: the text after a place is kept"
    ~expected:"declared at line 3 (with type : w32)"
    (plain ~file:"/p/a.jinc"
       "declared at \"/p/a.jinc\", line 3 (1-2) (with type : w32)");
  same "around: a defined-at place inside brackets"
    ~expected:"variable x (defined at line 3)"
    (plain ~file:"/p/a.jinc"
       "variable x (defined at \"/p/a.jinc\", line 3 (1-2))")

let test_relative_to () =
  let relative = Jide_jasmin.Locate.relative_to in
  same "relative_to: a sibling" ~expected:"b.jinc"
    (relative ~directory:"/p/q" "/p/q/b.jinc");
  same "relative_to: a parent's file" ~expected:"../b.jinc"
    (relative ~directory:"/p/q" "/p/b.jinc");
  same "relative_to: a cousin" ~expected:"../r/b.jinc"
    (relative ~directory:"/p/q" "/p/r/b.jinc");
  same "relative_to: a file with dots in its path" ~expected:"../b.jinc"
    (relative ~directory:"/p/q/." "/p/q/../b.jinc")

let () =
  test_same_file ();
  test_other_file ();
  test_relative_names ();
  test_text_around ();
  test_relative_to ();
  if !failures = 0 then print_endline "all locate tests passed"
  else (
    Printf.printf "%d locate test(s) failed\n" !failures;
    exit 1)
