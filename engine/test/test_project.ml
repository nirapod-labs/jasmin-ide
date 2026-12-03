(* The project file, [jasmin.json], and what the engine infers when a field is
   not set. Every problem is a diagnostic on the project file itself, so every
   test that expects one also pins the bytes it covers. *)

let failures = ref 0

let check name condition =
  if not condition then (
    incr failures;
    Printf.printf "FAIL %s\n%!" name)

let contains text fragment =
  let text_length = String.length text in
  let fragment_length = String.length fragment in
  let rec from index =
    if index + fragment_length > text_length then false
    else if String.equal (String.sub text index fragment_length) fragment then
      true
    else from (index + 1)
  in
  fragment_length = 0 || from 0

(* The bytes of the first [fragment] in [text], byte-order mark included,
   which is how a span counts them. *)
let span text fragment =
  let text_length = String.length text in
  let fragment_length = String.length fragment in
  let rec from index =
    if index + fragment_length > text_length then None
    else if String.equal (String.sub text index fragment_length) fragment then
      Some
        (Jide_lang.Span.make ~start_byte:index
           ~end_byte:(index + fragment_length))
    else from (index + 1)
  in
  from 0

(* The content of a one-based line of [text], without its terminator. *)
let line_bounds text number =
  let length = String.length text in
  let rec seek index current =
    if current = number then
      match String.index_from_opt text index '\n' with
      | None -> (index, length)
      | Some stop ->
          let stop =
            if stop > index && String.get text (stop - 1) = '\r' then stop - 1
            else stop
          in
          (index, stop)
    else
      match String.index_from_opt text index '\n' with
      | None -> (length, length)
      | Some stop -> seek (stop + 1) (current + 1)
  in
  seek 0 1

(* The bytes of [fragment], searched from the start of [line], so a fragment
   that appears twice in a file is still the one meant. *)
let span_on_line text ~line fragment =
  let start, stop = line_bounds text line in
  let fragment_length = String.length fragment in
  let rec from index =
    if index + fragment_length > stop then None
    else if String.equal (String.sub text index fragment_length) fragment then
      Some
        (Jide_lang.Span.make ~start_byte:index
           ~end_byte:(index + fragment_length))
    else from (index + 1)
  in
  from start

(* Fails unless the span covers exactly [fragment] on [line]. *)
let check_span name text ~line fragment (actual : Jide_lang.Span.t) =
  match span_on_line text ~line fragment with
  | Some expected when actual = expected -> ()
  | Some expected ->
      incr failures;
      Printf.printf
        "FAIL %s: the problem covers bytes %d-%d, not the %S of line %d at \
         bytes %d-%d\n\
         %!"
        name actual.Jide_lang.Span.start_byte actual.Jide_lang.Span.end_byte
        fragment line expected.Jide_lang.Span.start_byte
        expected.Jide_lang.Span.end_byte
  | None ->
      incr failures;
      Printf.printf "FAIL %s: line %d holds no %S to point at\n%!" name line
        fragment

let messages (loaded : Jide_engine.Project.loaded) =
  List.map
    (fun (problem : Jide_engine.Project.problem) -> problem.message)
    loaded.problems

let one_message (loaded : Jide_engine.Project.loaded) =
  match messages loaded with [ message ] -> message | _ -> "<not one problem>"

let no_span = Jide_lang.Span.make ~start_byte:(-1) ~end_byte:(-1)

let one_span (loaded : Jide_engine.Project.loaded) =
  match loaded.problems with
  | [ problem ] -> problem.Jide_engine.Project.span
  | _ -> no_span

let check_messages name (loaded : Jide_engine.Project.loaded) expected =
  let actual = messages loaded in
  if actual <> expected then (
    incr failures;
    Printf.printf "FAIL %s: expected [%s], got [%s]\n%!" name
      (String.concat "; " expected)
      (String.concat "; " actual))

(* Fails unless there is exactly one problem, with [message], covering
   [fragment] on [line]. *)
let check_problem name text (loaded : Jide_engine.Project.loaded) ~line
    ~fragment ~message =
  check_messages name loaded [ message ];
  check_span name text ~line fragment (one_span loaded)

let parse = Jide_engine.Project.parse
let load = Jide_engine.Project.load
let load_above = Jide_engine.Project.load_above
let find_above = Jide_engine.Project.find_above
let file_name = Jide_engine.Project.file_name
let path_of root name = Filename.concat root name
let arch name = Option.get (Jide_jasmin.Adapter.arch_of_string name)
let x86_64 = arch "x86-64"
let arm_m4 = arch "arm-m4"

(* The name of an architecture. The library's type has no printer here, so
   the name comes back through the adapter's own table. *)
let name_of_arch arch =
  match
    List.find_opt
      (fun name -> Jide_jasmin.Adapter.arch_of_string name = Some arch)
      Jide_jasmin.Adapter.arch_names
  with
  | Some name -> name
  | None -> "<an architecture the adapter does not know>"

let lines = String.concat "\n"

(* The files a test makes, each a relative path and its text. [None] makes a
   folder. [cleanup] removes every root when the tests end. *)
let roots = ref []

let write path text =
  let channel = open_out_bin path in
  output_string channel text;
  close_out channel

let rec remove_tree path =
  match Sys.is_directory path with
  | true ->
      Array.iter
        (fun name -> remove_tree (Filename.concat path name))
        (Sys.readdir path);
      Sys.rmdir path
  | false -> Sys.remove path
  | exception Sys_error _ -> ()

let make_directory path =
  if not (Sys.file_exists path) then Sys.mkdir path 0o700

let rec make_parents root path =
  let parent = Filename.dirname path in
  if (not (String.equal parent root)) && not (String.equal parent path) then (
    make_parents root parent;
    make_directory parent)

let make entries =
  let root = Filename.temp_file "jide-project" "" in
  Sys.remove root;
  Sys.mkdir root 0o700;
  roots := root :: !roots;
  List.iter
    (fun (name, content) ->
      let path = path_of root name in
      make_parents root path;
      match content with
      | Some text -> write path text
      | None -> make_directory path)
    entries;
  root

let cleanup () =
  List.iter remove_tree !roots;
  roots := []

let armv8a = arch "armv8a"

let one_problem name text (loaded : Jide_engine.Project.loaded) ~line ~fragment
    ~message ~severity =
  check_problem name text loaded ~line ~fragment ~message;
  check (name ^ ": severity")
    (match loaded.problems with
    | [ problem ] -> problem.Jide_engine.Project.severity = severity
    | _ -> false)

let error = Jide_lang.Diagnostic.Error
let warning = Jide_lang.Diagnostic.Warning

(* A project file that uses every field, with comments. *)
let worked_example =
  {|// The compiler this code is written for.
{
  "jasmin": ">=2026.09",
  "entry": ["units/*.jazz", "extra/main.jazz"],
  /* Where `from NAME require` looks. */
  "dependencies": {
    "Keccak": "../outside/fips202",
    "Word": { "x86-64": "src/x86_64", "armv8a": "src/aarch64" }
  }
}
|}

let test_the_worked_example () =
  let root =
    make
      [
        ("project/" ^ file_name, Some worked_example);
        ("project/units/x86_64-avx2.jazz", Some "");
        ("project/units/aarch64.jazz", Some "");
        ("project/units/notes.txt", Some "");
        ("project/extra/main.jazz", Some "");
        ("project/src/x86_64", None);
        ("project/src/aarch64", None);
        ("outside/fips202", None);
      ]
  in
  let loaded = load (path_of root ("project/" ^ file_name)) in
  check_messages "worked example: no problem" loaded [];
  let project = path_of root "project" in
  let p = loaded.project in
  check "worked example: the entries, glob first, each once"
    (p.entries
    = [
        path_of project "units/aarch64.jazz";
        path_of project "units/x86_64-avx2.jazz";
        path_of project "extra/main.jazz";
      ]);
  check "worked example: a folder outside the project"
    (Jide_engine.Project.idirs p ~arch:x86_64
    = [
        ("Keccak", path_of root "outside/fips202");
        ("Word", path_of project "src/x86_64");
      ]);
  check "worked example: the folder for armv8a"
    (List.assoc_opt "Word" (Jide_engine.Project.idirs p ~arch:armv8a)
    = Some (path_of project "src/aarch64"));
  check "worked example: an architecture the name does not list"
    (not (List.mem_assoc "Word" (Jide_engine.Project.idirs p ~arch:arm_m4)))

let test_an_empty_file () =
  List.iter
    (fun text ->
      let loaded = parse text in
      check_messages ("empty: " ^ String.escaped text) loaded [];
      check "empty: the defaults" (loaded.project = Jide_engine.Project.empty))
    [ ""; "  \n"; "// nothing yet\n"; "{}"; "/* a */ { /* b */ }\n" ]

let test_a_syntax_error () =
  let text = lines [ "{"; "  \"entry\": [\"a.jazz\",]"; "}" ] in
  one_problem "trailing comma" text (parse text) ~line:2 ~fragment:"]"
    ~message:"a comma before `]`. Remove it" ~severity:error;
  let text = {|{ "entry" 1 }|} in
  one_problem "missing colon" text (parse text) ~line:1 ~fragment:"1"
    ~message:"expected `:`" ~severity:error;
  let text = "{ /* open" in
  one_problem "open comment" text (parse text) ~line:1 ~fragment:"/*"
    ~message:"this comment has no closing `*/`" ~severity:error

let test_an_unknown_field () =
  let text = lines [ "{"; "  \"arch\": \"x86-64\""; "}" ] in
  one_problem "unknown field" text (parse text) ~line:2 ~fragment:"\"arch\""
    ~message:
      "unknown field `arch`. The fields are `jasmin`, `entry`, `dependencies` \
       and `doit`"
    ~severity:error;
  let text = {|{ "$schema": "https://example.org/s.json" }|} in
  check_messages "a schema link is not a field" (parse text) []

let test_a_field_given_twice () =
  let text =
    lines [ "{"; "  \"entry\": \"a.jazz\","; "  \"entry\": \"b.jazz\""; "}" ]
  in
  check_problem "field twice" text (parse text) ~line:3 ~fragment:"\"entry\""
    ~message:"`entry` appears twice"

let test_the_top_level_is_an_object () =
  let text = {|["a.jazz"]|} in
  one_problem "a list" text (parse text) ~line:1 ~fragment:text
    ~message:"a project file holds one object, not a list" ~severity:error

let test_a_missing_folder () =
  let root = make [ ("lib", None) ] in
  let text =
    lines
      [
        "{";
        "  \"dependencies\": {";
        "    \"A\": \"lib\",";
        "    \"B\": \"nope\"";
        "  }";
        "}";
      ]
  in
  write (path_of root file_name) text;
  let loaded = load (path_of root file_name) in
  one_problem "missing folder" text loaded ~line:4 ~fragment:"\"nope\""
    ~message:"`nope` is not a folder" ~severity:error;
  check "missing folder: the good one stays"
    (loaded.project.dependencies
    = [ ("A", Jide_engine.Project.Folder (path_of root "lib")) ])

let test_a_bad_dependency () =
  let text = {|{ "dependencies": { "Lib.Word": "lib" } }|} in
  one_problem "dotted name" text (parse text) ~line:1 ~fragment:"\"Lib.Word\""
    ~message:
      "`Lib.Word` can't follow `from` in a require. A name is letters, digits \
       and `_`, and doesn't start with a digit"
    ~severity:error;
  let text = {|{ "dependencies": { "W": { "arm": "a" } } }|} in
  one_problem "unknown architecture" text (parse text) ~line:1
    ~fragment:"\"arm\""
    ~message:
      "unknown architecture `arm`. Use one of `x86-64`, `arm-m4`, `armv8a` or \
       `riscv`"
    ~severity:error;
  let text = {|{ "dependencies": { "W": 3 } }|} in
  one_problem "a number" text (parse text) ~line:1 ~fragment:"3"
    ~message:"`W` takes a folder as a string, not a number" ~severity:error;
  let text = {|{ "dependencies": ["lib"] }|} in
  one_problem "a list" text (parse text) ~line:1 ~fragment:{|["lib"]|}
    ~message:
      "`dependencies` takes an object that maps names to folders, not a list"
    ~severity:error

let test_entries () =
  let root = make [ ("a.jazz", Some ""); ("t/b.jazz", Some "") ] in
  let text =
    lines [ "{"; "  \"entry\": [\"src/*.jazz\", \"gone.jazz\"]"; "}" ]
  in
  write (path_of root file_name) text;
  let loaded = load (path_of root file_name) in
  check_messages "entries: the problems" loaded
    [
      "`src/*.jazz` matches no file";
      "the entry file `gone.jazz` does not exist";
    ];
  check "entries: a pattern that matches nothing is a warning"
    (match loaded.problems with
    | first :: _ -> first.Jide_engine.Project.severity = warning
    | [] -> false);
  write (path_of root file_name) {|{ "entry": "**/*.jazz" }|};
  check "entries: one string and two stars"
    ((load (path_of root file_name)).project.entries
    = [ path_of root "a.jazz"; path_of root "t/b.jazz" ])

let test_the_compiler_version () =
  let version =
    List.hd
      (List.rev (String.split_on_char ' ' Jide_jasmin.Adapter.jasmin_version))
  in
  check_messages "version: met" (parse {|{ "jasmin": ">=2020.01" }|}) [];
  let text = {|{ "jasmin": ">=9999.1" }|} in
  one_problem "version: not met" text (parse text) ~line:1
    ~fragment:{|">=9999.1"|}
    ~message:
      ("this project asks for Jasmin `>=9999.1`, and this server uses Jasmin "
     ^ version)
    ~severity:warning;
  let text = {|{ "jasmin": "latest" }|} in
  one_problem "version: unreadable" text (parse text) ~line:1
    ~fragment:{|"latest"|}
    ~message:"`latest` is not a version constraint. Write one like `>=2026.09`"
    ~severity:error;
  let satisfies constraint_ version =
    Jide_engine.Project.satisfies ~constraint_ version
  in
  check "satisfies: a bare version is a minimum"
    (satisfies "2026.09" "2026.09.0" = Some true);
  check "satisfies: a range"
    (satisfies ">=2026.03 <2026.10" "2026.09.0+dev" = Some true);
  check "satisfies: above the range"
    (satisfies ">=2026.03 <2026.09" "2026.09.0" = Some false);
  check "satisfies: equal" (satisfies "=2026.09.0" "2026.09" = Some true);
  check "satisfies: nothing to read" (satisfies "" "2026.09" = None)

let test_globs () =
  let matches pattern path = Jide_engine.Project.glob_matches ~pattern path in
  check "glob: one folder" (matches "units/*.jazz" "units/a.jazz");
  check "glob: not deeper" (not (matches "units/*.jazz" "units/x/a.jazz"));
  check "glob: two stars, no folder" (matches "**/*.jazz" "a.jazz");
  check "glob: two stars, deep" (matches "src/**/*.jazz" "src/a/b/c.jazz");
  check "glob: a question mark" (matches "a?.jazz" "ab.jazz");
  check "glob: a literal path" (matches "./x/a.jazz" "x/a.jazz");
  check "glob: the extension counts" (not (matches "*.jazz" "a.jinc"))

let test_a_bom () =
  let body = {|{ "arch": 1 }|} in
  let text = "\xEF\xBB\xBF" ^ body in
  let loaded = parse text in
  check "bom: the text has no mark" (loaded.text = body);
  check "bom: the span counts the mark"
    (one_span loaded = Option.get (span text {|"arch"|}))

let test_an_unreadable_file () =
  let root = make [ (file_name, None) ] in
  let path = path_of root file_name in
  let loaded = load path in
  check "unreadable: one problem" (List.length (messages loaded) = 1);
  check "unreadable: the message says it can't read the file"
    (contains (one_message loaded) "can't read");
  check "unreadable: the defaults apply"
    (loaded.project = Jide_engine.Project.empty)

let test_the_walk () =
  let root =
    make
      [
        (file_name, Some {|{ "entry": "x.jazz" }|});
        ("x.jazz", Some "");
        ("a/" ^ file_name, Some "{}");
        ("a/b/c", None);
        ("lonely", None);
      ]
  in
  check "walk: the nearest file"
    (find_above (path_of root "a/b/c") = Some (path_of root ("a/" ^ file_name)));
  check "walk: the outer file for its own tree"
    ((load_above root).project.entries = [ path_of root "x.jazz" ]);
  let other = make [ ("deep/er", None) ] in
  check "walk: none above"
    (load_above (path_of other "deep/er") = Jide_engine.Project.absent)

let test_codes () =
  let code text =
    match (parse text).problems with
    | [ problem ] -> Jide_lang.Code.name problem.Jide_engine.Project.code
    | _ -> "<not one problem>"
  in
  check "code: not JSON" (code "{" = "malformed-project-file");
  check "code: an unknown field"
    (code {|{ "arch": 1 }|} = "unknown-project-field");
  check "code: a field twice"
    (code {|{ "entry": "a", "entry": "b" }|} = "duplicate-project-field");
  check "code: a value of the wrong type"
    (code {|{ "jasmin": 3 }|} = "invalid-project-value");
  check "code: a version the server misses"
    (code {|{ "jasmin": ">=9999" }|} = "unmet-jasmin-version");
  check "code: a diagnostic carries the project stage"
    (match Jide_engine.Project.diagnostics ~uri:"file:///p" (parse "{") with
    | [ diagnostic ] ->
        Jide_lang.Diagnostic.stage diagnostic = Some Jide_lang.Code.Project
    | _ -> false)

(* The inference rules on their own. *)

let test_archs_of_path () =
  let archs path =
    List.map name_of_arch (Jide_engine.Infer.archs_of_path path)
  in
  let expect path names =
    let got = archs path in
    if got <> names then (
      incr failures;
      Printf.printf "FAIL arch of %s: got [%s]\n%!" path (String.concat " " got))
  in
  expect "units/x86_64-avx2.jazz" [ "x86-64" ];
  expect "src/avx2/sha256.jazz" [ "x86-64" ];
  expect "aarch64/neon/k.jinc" [ "armv8a" ];
  expect "arm64-scalar.jazz" [ "armv8a" ];
  expect "m4/src/add.jazz" [ "arm-m4" ];
  expect "cortex-m4/a.jazz" [ "arm-m4" ];
  expect "riscv/rv32im/a.jazz" [ "riscv" ];
  expect "arm/a.jazz" [];
  expect "src/sha256.jazz" [];
  expect "x86_64/aarch64.jazz" [ "x86-64"; "armv8a" ]

let test_intrinsics () =
  let names =
    Jide_engine.Infer.intrinsics_of_text
      "// #VPXOR_256\n\
       fn f() { a = #VPADD_8u32(b, c); #declassify d = e; s = \"#X\"; }\n\
       /* #ADDS */ #[inline] fn g() { x = #VPADD_8u32(y, z); }"
  in
  check "intrinsics: the calls, once, without the compiler's own"
    (names = [ "VPADD_8u32" ]);
  let arch names =
    Option.map name_of_arch (Jide_engine.Infer.arch_of_intrinsics names)
  in
  check "intrinsics: an x86 vector instruction"
    (arch [ "VPADD_8u32"; "VPSHUFB_256" ] = Some "x86-64");
  check "intrinsics: none" (arch [] = None);
  check "intrinsics: unknown to every table" (arch [ "NOTANINTRINSIC" ] = None)

(* What reaches the check for a document. *)

let captured () =
  let seen = ref [] in
  let check_captures ~read:_ ~context:_ ~arch ~call_conv:_ ~file ~text:_ ~idirs
      =
    seen := (Filename.basename file, (name_of_arch arch, idirs)) :: !seen;
    {
      Jide_jasmin.Adapter.diagnostics = [];
      warnings = [];
      facts = Jide_jasmin.Facts.empty;
      required = [];
    }
  in
  (seen, check_captures)

let open_and_check engine root name =
  let file = path_of root name in
  let uri = Jide_lang.Uri.to_string (Jide_lang.Uri.of_path file) in
  let text =
    match In_channel.with_open_bin file In_channel.input_all with
    | text -> text
    | exception Sys_error _ -> ""
  in
  Jide_engine.Engine.open_document engine ~uri ~version:1 ~text;
  match Jide_engine.Engine.check engine ~uri with
  | Some analysis -> analysis.Jide_engine.Engine.diagnostics
  | None -> []

let test_the_architecture_comes_from_the_tree () =
  let root =
    make
      [
        ( "m4/add.jazz",
          Some "fn f() -> reg u32 { reg u32 r; r = 1; return r; }\n" );
        ( "vec.jazz",
          Some
            "fn f(reg u256 a b) -> reg u256 { reg u256 c; c = #VPADD_8u32(a, \
             b); return c; }\n" );
        ( "plain.jazz",
          Some "fn f() -> reg u32 { reg u32 r; r = 1; return r; }\n" );
      ]
  in
  let seen, check_captures = captured () in
  let engine = Jide_engine.Engine.create ~check:check_captures () in
  Jide_engine.Engine.set_root engine (Some root);
  List.iter
    (fun name -> ignore (open_and_check engine root name))
    [ "m4/add.jazz"; "vec.jazz"; "plain.jazz" ];
  let arch_of name = Option.map fst (List.assoc_opt name !seen) in
  check "tree: a folder name" (arch_of "add.jazz" = Some "arm-m4");
  check "tree: the intrinsics" (arch_of "vec.jazz" = Some "x86-64");
  check "tree: the default" (arch_of "plain.jazz" = Some "x86-64");
  check "tree: the reason is kept"
    (match
       Jide_engine.Engine.inferred engine
         ~uri:
           (Jide_lang.Uri.to_string
              (Jide_lang.Uri.of_path (path_of root "m4/add.jazz")))
     with
    | Some (_, inferred) ->
        inferred.Jide_engine.Infer.arch_reason = "from the name `m4`"
    | None -> false)

let test_folders_come_from_the_tree () =
  let root =
    make
      [
        ("src/common/util.jinc", Some "");
        ("src/x86_64/word.jinc", Some "");
        ("src/aarch64/word.jinc", Some "");
        ("src/avx2/k.jinc", Some "");
        ("src/shani/k.jinc", Some "");
        ( "units/aarch64.jazz",
          Some
            "from Common require \"util.jinc\"\n\
             from Word require \"word.jinc\"\n" );
        ( "units/x86_64-avx2.jazz",
          Some "from Word require \"word.jinc\"\nfrom K require \"k.jinc\"\n" );
        ("units/none.jazz", Some "from Gone require \"gone.jinc\"\n");
        ( "units/typing.jazz",
          Some "from Common require \"util.jinc\"\nfrom Common require \"ut\"\n"
        );
      ]
  in
  let seen, check_captures = captured () in
  let engine = Jide_engine.Engine.create ~check:check_captures () in
  Jide_engine.Engine.set_root engine (Some root);
  List.iter
    (fun name -> ignore (open_and_check engine root name))
    [
      "units/aarch64.jazz";
      "units/x86_64-avx2.jazz";
      "units/none.jazz";
      "units/typing.jazz";
    ];
  let idirs name =
    Option.value ~default:[] (Option.map snd (List.assoc_opt name !seen))
  in
  check "folders: the only one"
    (List.assoc_opt "Common" (idirs "aarch64.jazz")
    = Some (path_of root "src/common"));
  check "folders: the one named for the architecture"
    (List.assoc_opt "Word" (idirs "aarch64.jazz")
    = Some (path_of root "src/aarch64"));
  check "folders: x86-64 for the other entry"
    (List.assoc_opt "Word" (idirs "x86_64-avx2.jazz")
    = Some (path_of root "src/x86_64"));
  check "folders: named like the entry"
    (List.assoc_opt "K" (idirs "x86_64-avx2.jazz")
    = Some (path_of root "src/avx2"));
  check "folders: none leaves the name unbound" (idirs "none.jazz" = []);
  check "folders: a path no folder holds leaves the others bound"
    (List.assoc_opt "Common" (idirs "typing.jazz")
    = Some (path_of root "src/common"))

let test_a_jinc_takes_its_entry_settings () =
  let root =
    make
      [
        ("src/aarch64/word.jinc", Some "");
        ("src/x86_64/word.jinc", Some "");
        ("src/common.jinc", Some "from Word require \"word.jinc\"\n");
        ("units/aarch64.jazz", Some "require \"../src/common.jinc\"\n");
      ]
  in
  let seen, check_captures = captured () in
  let engine = Jide_engine.Engine.create ~check:check_captures () in
  Jide_engine.Engine.set_root engine (Some root);
  ignore (open_and_check engine root "src/common.jinc");
  check "jinc: the entry's architecture and folder"
    (match List.assoc_opt "common.jinc" !seen with
    | Some (arch, idirs) ->
        arch = "armv8a"
        && List.assoc_opt "Word" idirs = Some (path_of root "src/aarch64")
    | None -> false)

let test_the_project_binds_first () =
  let root =
    make
      [
        ("project/lib/x.jinc", Some "");
        ("other/x.jinc", Some "");
        ( "project/" ^ file_name,
          Some {|{ "dependencies": { "LIB": { "x86-64": "../other" } } }|} );
        ("project/a.jazz", Some "from LIB require \"x.jinc\"\n");
        ("project/m4/b.jazz", Some "from LIB require \"x.jinc\"\n");
      ]
  in
  let seen, check_captures = captured () in
  let engine = Jide_engine.Engine.create ~check:check_captures () in
  let project = path_of root "project" in
  Jide_engine.Engine.set_root engine (Some project);
  ignore (open_and_check engine project "a.jazz");
  ignore (open_and_check engine project "m4/b.jazz");
  let lib name =
    Option.bind (List.assoc_opt name !seen) (fun (_, idirs) ->
        List.assoc_opt "LIB" idirs)
  in
  check "project: its folder for x86-64"
    (lib "a.jazz" = Some (path_of root "other"));
  check "project: inference for an architecture it does not list"
    (lib "b.jazz" = Some (path_of project "lib"))

(* The real compiler accepts an inferred binding. *)
let test_an_inferred_binding_reaches_the_compiler () =
  let source =
    "from LIB require \"x.jinc\"\n\
     fn f(reg u32 a) -> reg u32 {\n\
    \  reg u32 b;\n\
    \  b = inc(a);\n\
    \  return b;\n\
     }\n"
  in
  let root =
    make
      [
        ("lib/x.jinc", Some "fn inc(reg u32 x) -> reg u32 {\n  return x;\n}\n");
        ("src/b.jazz", Some source);
      ]
  in
  let engine = Jide_engine.Engine.create () in
  Jide_engine.Engine.set_root engine (Some root);
  check "compiler: the inferred name is read"
    (open_and_check engine root "src/b.jazz" = [])

(* Only the project file or JASMINPATH can bind a library outside the
   project. The test sets the variable in this process, so it runs last. *)
let test_a_library_outside_the_project () =
  let source =
    "from LIB require \"x.jinc\"\n\
     fn f() -> reg u32 { reg u32 r; r = inc(); return r; }\n"
  in
  let root =
    make
      [
        ( "outside/x.jinc",
          Some "fn inc() -> reg u32 { reg u32 r; r = 1; return r; }\n" );
        ("app/b.jazz", Some source);
      ]
  in
  let app = path_of root "app" in
  let analyse () =
    let engine = Jide_engine.Engine.create () in
    Jide_engine.Engine.set_root engine (Some app);
    open_and_check engine app "b.jazz"
  in
  check "outside: unknown without a binding" (analyse () <> []);
  write (path_of app file_name) {|{ "dependencies": { "LIB": "../outside" } }|};
  check "outside: the project file binds it" (analyse () = []);
  Sys.remove (path_of app file_name);
  Unix.putenv "JASMINPATH" ("LIB=" ^ path_of root "outside");
  check "outside: JASMINPATH binds it" (analyse () = [])

let () =
  test_the_worked_example ();
  test_an_empty_file ();
  test_a_syntax_error ();
  test_an_unknown_field ();
  test_a_field_given_twice ();
  test_the_top_level_is_an_object ();
  test_a_missing_folder ();
  test_a_bad_dependency ();
  test_entries ();
  test_the_compiler_version ();
  test_globs ();
  test_a_bom ();
  test_an_unreadable_file ();
  test_the_walk ();
  test_codes ();
  test_archs_of_path ();
  test_intrinsics ();
  test_the_architecture_comes_from_the_tree ();
  test_folders_come_from_the_tree ();
  test_a_jinc_takes_its_entry_settings ();
  test_the_project_binds_first ();
  test_an_inferred_binding_reaches_the_compiler ();
  test_a_library_outside_the_project ();
  cleanup ();
  if !failures = 0 then print_endline "all project tests passed"
  else (
    Printf.printf "%d project test(s) failed\n" !failures;
    exit 1)
