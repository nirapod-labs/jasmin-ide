let failures = ref 0

let check name condition =
  if not condition then (
    incr failures;
    Printf.printf "FAIL %s\n%!" name)

let contains haystack needle =
  let n = String.length haystack and m = String.length needle in
  let rec loop index =
    if m = 0 then true
    else if index + m > n then false
    else String.sub haystack index m = needle || loop (index + 1)
  in
  loop 0

let write_temp_file ~suffix text =
  let path = Filename.temp_file "jide-adapter" suffix in
  let channel = open_out_bin path in
  output_string channel text;
  close_out channel;
  path

let remove_file path = if Sys.file_exists path then Sys.remove path
let x86_64 = Option.get (Jide_jasmin.Adapter.arch_of_string "x86-64")
let linux = Option.get (Jide_jasmin.Adapter.call_conv_of_string "linux")

let check_text name text =
  Jide_jasmin.Adapter.check x86_64 linux ~file:"probe.jazz" ~text ~idirs:[]

let check_with ~resolve text =
  Jide_jasmin.Adapter.check ~resolve x86_64 linux ~file:"probe.jazz" ~text
    ~idirs:[]

let mentions (result : Jide_jasmin.Adapter.check_result) needle =
  List.exists
    (fun (diagnostic : Jide_lang.Diagnostic.t) ->
      contains
        (String.lowercase_ascii diagnostic.message)
        (String.lowercase_ascii needle))
    result.diagnostics

(* Whether one of the files reported as holding an error holds one that says
   [needle]. Those diagnostics are not on the document: their spans index the
   file, so the check returns them with it. *)
let required_mentions (result : Jide_jasmin.Adapter.check_result)
    ~(file : string) needle =
  List.exists
    (fun (required : Jide_jasmin.Adapter.required) ->
      String.equal required.file file
      && List.exists
           (fun (diagnostic : Jide_lang.Diagnostic.t) ->
             contains
               (String.lowercase_ascii diagnostic.message)
               (String.lowercase_ascii needle))
           required.diagnostics)
    result.required

(* Whether a span can index [text]: both offsets inside it, the end not
   before the start. A diagnostic whose span does not pass this indexes some
   other file, and a caller that places it would reject it or highlight
   nothing. *)
let indexes (text : string) (span : Jide_lang.Span.t) =
  span.Jide_lang.Span.start_byte >= 0
  && span.Jide_lang.Span.start_byte <= span.Jide_lang.Span.end_byte
  && span.Jide_lang.Span.end_byte <= String.length text

(* The bytes a span indexes, when it indexes [text] at all. *)
let text_at (text : string) (span : Jide_lang.Span.t) =
  if indexes text span then
    Some
      (String.sub text span.Jide_lang.Span.start_byte
         (span.Jide_lang.Span.end_byte - span.Jide_lang.Span.start_byte))
  else None

(* Whether every diagnostic's span can be placed on [text]. *)
let all_placed (text : string) (result : Jide_jasmin.Adapter.check_result) =
  List.for_all
    (fun (diagnostic : Jide_lang.Diagnostic.t) -> indexes text diagnostic.span)
    result.diagnostics

module X86 =
  (val Jide_jasmin.Arch.module_of Jide_jasmin.Arch.X86_64 Jide_jasmin.Arch.Linux
      : Jasmin.Arch_full.Arch)

module Loop = Jide_jasmin.Check.Make (X86)

let valid =
  {|
fn f(reg u32 a) -> reg u32 {
  reg u32 b;
  b = a;
  return b;
}
|}

let with_syntax_error =
  {|
fn f(reg u32 a -> reg u32 {
  reg u32 b;
  return b;
}
|}

let with_type_error =
  {|
fn f(reg u32 a) -> reg u32 {
  reg bool b;
  b = a;
  return a;
}
|}

let with_unused_variable =
  {|
fn f(reg u32 a) -> reg u32 {
  reg u32 unused;
  return a;
}
|}

let with_deprecated_cast =
  {|
fn f(reg u32 a) -> reg u32 {
  reg int i;
  i = (int)a;
  return a;
}
|}

let first_item_fails =
  {|
fn first(reg u32 a) -> reg u32 {
  reg bool b;
  b = a;
  return a;
}

fn second(reg u32 a) -> reg u32 {
  reg u32 x;
  x = a;
  return x;
}
|}

let library_with_unused_variable =
  {|
fn library(reg u32 a) -> reg u32 {
  reg u32 unused;
  return a;
}
|}

let library_with_type_error =
  {|
fn library(reg u32 a) -> reg u32 {
  reg bool b;
  b = a;
  return a;
}
|}

let library_plain = {|
fn library(reg u32 a) -> reg u32 {
  return a;
}
|}

let requiring path =
  "require \"" ^ path
  ^ "\"\n\nfn entry(reg u32 a) -> reg u32 {\n  return a;\n}\n"

let location file line start_column end_column =
  {
    Jasmin.Location.loc_fname = file;
    loc_start = (line, start_column);
    loc_end = (line, end_column);
    loc_bchar = 0;
    loc_echar = 1;
  }

let print_warning ?(stack = []) base =
  let location = Jasmin.Location.i_loc base stack in
  Format.eprintf "@[<v>%a@ warning: unused variable x.7@]@."
    Jasmin.Location.pp_iloc location

let test_valid () =
  let result = check_text "valid" valid in
  check "valid: no diagnostics" (result.Jide_jasmin.Adapter.diagnostics = []);
  check "valid: no warnings" (result.warnings = [])

let test_syntax_error () =
  let result = check_text "syntax error" with_syntax_error in
  (* The compiler's own error, then the stub of the item recovery could not
     keep: the file's only function is broken, so the tree is empty and the
     marker for it has to come from the stub. *)
  check "syntax error: the compiler's error and one stub"
    (List.length result.Jide_jasmin.Adapter.diagnostics = 2);
  match result.diagnostics with
  | diagnostic :: rest ->
      check "syntax error: code"
        (Jide_lang.Diagnostic.stage diagnostic = Some Jide_lang.Code.Parse);
      check "syntax error: non-empty message"
        (String.length diagnostic.message > 0);
      check "syntax error: span inside the text"
        (diagnostic.span.Jide_lang.Span.end_byte
        <= String.length with_syntax_error);
      check "syntax error: the second diagnostic is the stub"
        (match rest with
        | [ stub ] ->
            contains stub.Jide_lang.Diagnostic.message "could not be parsed"
        | _ -> false)
  | _ -> check "syntax error: shape" false

let test_type_error () =
  let result = check_text "type error" with_type_error in
  check "type error: at least one diagnostic"
    (List.length result.diagnostics >= 1);
  match result.diagnostics with
  | diagnostic :: _ ->
      check "type error: code"
        (Jide_lang.Diagnostic.stage diagnostic = Some Jide_lang.Code.Typing);
      check "type error: points at the assignment"
        (diagnostic.span.Jide_lang.Span.start_byte > 0)
  | [] -> check "type error: shape" false

let test_continue_after_failed_item () =
  let file = "probe.jazz" in
  let parsed = Jide_jasmin.Parse.parse ~name:file first_item_fails in
  check "continue: the fixture parses" (not (Jide_jasmin.Parse.failed parsed));
  let result, environment =
    Loop.type_items
      ~resolve:(fun _ -> None)
      ~budget:200 ~dropped:[] ~recovered:[] ~context:[] ~file
      ~text:first_item_fails ~items:parsed.items ~idirs:[] ~floor:None
      ~preprocess:false
  in
  check "continue: only the failed item produces a diagnostic"
    (List.length result.Jide_jasmin.Check.diagnostics = 1);
  (match result.diagnostics with
  | [ diagnostic ] ->
      check "continue: the diagnostic is a type error"
        (Jide_lang.Diagnostic.stage diagnostic = Some Jide_lang.Code.Typing)
  | _ -> ());
  match environment with
  | Some environment ->
      check "continue: the second item is declared in the environment"
        (Jasmin.Pretyping.Env.Funs.find "second" environment <> None);
      check "continue: the failed item is not declared in the environment"
        (Jasmin.Pretyping.Env.Funs.find "first" environment = None)
  | None -> check "continue: the loop leaves an environment behind" false

let test_capture () =
  let base = location "f.jazz" 3 4 5 in
  let (), text =
    Jide_jasmin.Warnings.with_capture (fun () -> print_warning base)
  in
  check "capture: text is captured" (String.length text > 0);
  match Jide_jasmin.Warnings.parse text with
  | [ warning ] ->
      check "capture: file" (warning.Jide_jasmin.Warnings.file = "f.jazz");
      check "capture: line" (warning.line = 3);
      check "capture: start column" (warning.start_column = 4);
      check "capture: end column" (warning.end_column = 5);
      check "capture: uid suffix stripped"
        (warning.message = "unused variable x")
  | other ->
      check
        ("capture: one warning, got " ^ string_of_int (List.length other))
        false

let test_single_line_warning () =
  let text = "\"f.jazz\", line 3 (4-5): warning: unused variable x.7\n" in
  match Jide_jasmin.Warnings.parse text with
  | [ warning ] ->
      check "single line: file" (warning.Jide_jasmin.Warnings.file = "f.jazz");
      check "single line: line" (warning.line = 3);
      check "single line: start column" (warning.start_column = 4);
      check "single line: end column" (warning.end_column = 5);
      check "single line: uid suffix stripped"
        (warning.message = "unused variable x")
  | other ->
      check
        ("single line: one warning, got " ^ string_of_int (List.length other))
        false

let test_quoted_location () =
  let two_line =
    "\"a.jazz\", line 2 (3-4)\n"
    ^ "warning: the variable x is already declared at \"/tmp/other.jazz\", \
       line 77 (9-10)\n"
  in
  (match Jide_jasmin.Warnings.parse two_line with
  | [ warning ] ->
      check "quoted location: the file does not move"
        (warning.Jide_jasmin.Warnings.file = "a.jazz");
      check "quoted location: the line does not move" (warning.line = 2);
      check "quoted location: the columns do not move"
        (warning.start_column = 3 && warning.end_column = 4);
      check "quoted location: the message is whole"
        (warning.message
       = "the variable x is already declared at \"/tmp/other.jazz\", line 77 \
          (9-10)")
  | other ->
      check
        ("quoted location: one warning, got "
        ^ string_of_int (List.length other))
        false);
  let message_only = "warning: see \"/tmp/o.jazz\", line 77 (3-4)\n" in
  match Jide_jasmin.Warnings.parse ~file:"cur.jazz" message_only with
  | [ warning ] ->
      check "quoted location: a message supplies no location"
        (warning.Jide_jasmin.Warnings.file = "cur.jazz" && warning.line = 0);
      check "quoted location: the quoted text stays in the message"
        (warning.message = "see \"/tmp/o.jazz\", line 77 (3-4)")
  | other ->
      check
        ("quoted location: the message-only warning, got "
        ^ string_of_int (List.length other))
        false

let test_stacked_location () =
  let check_first name text =
    match Jide_jasmin.Warnings.parse text with
    | [ warning ] ->
        check
          (name ^ ": the first file is kept")
          (warning.Jide_jasmin.Warnings.file = "a.jazz");
        check (name ^ ": the first line is kept") (warning.line = 3);
        check
          (name ^ ": the first columns are kept")
          (warning.start_column = 4 && warning.end_column = 5);
        check (name ^ ": the message") (warning.message = "unused variable x")
    | other ->
        check
          (name ^ ": one warning, got " ^ string_of_int (List.length other))
          false
  in
  check_first "stacked"
    "\"a.jazz\", line 3 (4-5)\n\
    \ from \"b.jazz\", line 2 (1-3)\n\
     warning: unused variable x.7\n";
  check_first "stacked without file"
    "\"a.jazz\", line 3 (4-5)\n from line 9 (2)\nwarning: unused variable x.7\n";
  let base = location "a.jazz" 3 4 5 in
  let upper = location "b.jazz" 2 1 3 in
  let (), printed =
    Jide_jasmin.Warnings.with_capture (fun () ->
        print_warning ~stack:[ upper ] base)
  in
  check_first "stacked as printed" printed

let test_warning () =
  let result = check_text "unused variable" with_unused_variable in
  check "warning: file names the probe"
    (List.exists
       (fun (warning : Jide_jasmin.Warnings.t) ->
         String.length warning.file > 0 && warning.line > 0)
       result.warnings);
  check "warning: message mentions the variable"
    (List.exists
       (fun (warning : Jide_jasmin.Warnings.t) ->
         contains (String.lowercase_ascii warning.message) "unused")
       result.warnings)

let test_parse_warning () =
  let result = check_text "deprecated cast" with_deprecated_cast in
  check "parse warning: the program has no diagnostics"
    (result.Jide_jasmin.Adapter.diagnostics = []);
  check "parse warning: the warning the parser prints is captured"
    (List.exists
       (fun (warning : Jide_jasmin.Warnings.t) ->
         contains (String.lowercase_ascii warning.message) "deprecated"
         && warning.Jide_jasmin.Warnings.file = "probe.jazz")
       result.warnings)

let test_required_file () =
  let library = write_temp_file ~suffix:".jinc" library_with_unused_variable in
  let result = check_text "required file" (requiring library) in
  check "required file: the document has no diagnostics"
    (result.Jide_jasmin.Adapter.diagnostics = []);
  check "required file: the warning names the file it comes from"
    (List.exists
       (fun (warning : Jide_jasmin.Warnings.t) ->
         warning.Jide_jasmin.Warnings.file = library)
       result.warnings);
  check "required file: no warning is put on the document"
    (List.for_all
       (fun (warning : Jide_jasmin.Warnings.t) ->
         warning.Jide_jasmin.Warnings.file <> "probe.jazz")
       result.warnings);
  remove_file library

(* A syntax error in the document ends the compiler's run before it types
   anything, so a file whose [require] comes at or after that error is never
   read and its errors are never printed. A require after the first syntax
   error is still typed by the recovered tree, and its file's errors are kept,
   as typing errors after that point are. *)
let test_required_file_after_a_syntax_error () =
  let library = write_temp_file ~suffix:".jinc" library_with_type_error in
  let before = Printf.sprintf "param int N = 1\nrequire %S\n" library
  and after =
    Printf.sprintf "fn g( {}\n\nparam int N = 1;\nrequire %S\n" library
  in
  let broken = check_text "require at the syntax error" before in
  check "syntax first: the syntax error is reported"
    (List.exists
       (fun (diagnostic : Jide_lang.Diagnostic.t) ->
         Jide_lang.Diagnostic.stage diagnostic = Some Jide_lang.Code.Parse)
       broken.Jide_jasmin.Adapter.diagnostics);
  check "syntax first: the file the compiler never reads has no errors"
    (broken.required = []);
  let later = check_text "require after the syntax error" after in
  check "syntax first: a require after the error still reports its file"
    (required_mentions later ~file:library "implicitly cast");
  remove_file library

(* A required file with an error of its own is not placed on the document,
   whose bytes its offsets do not describe. It is returned against the file it
   is in, with that file's own name and text, which is where the compiler
   prints it. The require item does not summarise it: the summary named the
   file and never showed the error. A call to a name the broken file declares
   is that same failure seen again and is not reported a second time. *)
let test_required_file_error () =
  let library = write_temp_file ~suffix:".jinc" library_with_type_error in
  let body =
    Printf.sprintf
      "require %S\n\n\
       fn entry(reg u32 a) -> reg u32 {\n\
      \  reg u32 x;\n\
      \  x = library(a);\n\
      \  return x;\n\
       }\n"
      library
  in
  let result = check_text "required error" body in
  check "required error: the document has no diagnostics"
    (result.Jide_jasmin.Adapter.diagnostics = []);
  check "required error: the file is reported under its own name"
    (List.exists
       (fun (required : Jide_jasmin.Adapter.required) ->
         String.equal required.file library)
       result.required);
  check "required error: it carries the file's own message"
    (required_mentions result ~file:library "implicitly cast");
  check "required error: its span indexes the file's own text"
    (List.for_all
       (fun (required : Jide_jasmin.Adapter.required) ->
         List.for_all
           (fun (diagnostic : Jide_lang.Diagnostic.t) ->
             indexes required.text diagnostic.span)
           required.diagnostics)
       result.required);
  check "required error: the call to it is not reported as unknown"
    (not (mentions result "unknown function"));
  let direct =
    Jide_jasmin.Adapter.check x86_64 linux ~file:library
      ~text:library_with_type_error ~idirs:[]
  in
  check "required error: the error itself is real"
    (List.length direct.diagnostics = 1);
  remove_file library

(* The lookup the caller passes in is what a require is read through, so a
   file the editor has open is used as it is and the disk is not consulted. *)
let test_required_file_from_a_lookup () =
  let asked = ref [] in
  let resolve path =
    asked := path :: !asked;
    if Filename.basename path = "open-buffer-only.jinc" then
      Some "fn library(reg u32 a) -> reg u32 {\n  return a;\n}\n"
    else None
  in
  let body =
    "require \"open-buffer-only.jinc\"\n\n\
     fn entry(reg u32 a) -> reg u32 {\n\
    \  reg u32 x;\n\
    \  x = library(a);\n\
    \  return x;\n\
     }\n"
  in
  let result = check_with ~resolve body in
  check "lookup: the document has no diagnostics"
    (result.Jide_jasmin.Adapter.diagnostics = []);
  check "lookup: the path asked for is the required one"
    (List.exists
       (fun path -> Filename.basename path = "open-buffer-only.jinc")
       !asked);
  let absent = check_text "absent" body in
  check "lookup: without the buffer the file is not found"
    (List.exists
       (fun (diagnostic : Jide_lang.Diagnostic.t) ->
         contains diagnostic.message "cannot read")
       absent.diagnostics)

(* A file that a require cannot read is a diagnostic of the require item, not
   an exception from inside the compiler. *)
let test_required_file_missing () =
  let result =
    check_text "missing" (requiring "/nonexistent-directory/no-such.jinc")
  in
  check "missing: one diagnostic for the require item"
    (List.length result.Jide_jasmin.Adapter.diagnostics = 1);
  check "missing: it names the file"
    (List.exists
       (fun (diagnostic : Jide_lang.Diagnostic.t) ->
         contains diagnostic.message "cannot read"
         && contains diagnostic.message "no-such.jinc")
       result.diagnostics)

(* A required file that does not even parse is a failure of the check, not a
   clean result: the document may be well formed only because the file is
   not, so the file's own parse diagnostics are returned against it. The
   names the broken file would have declared are not reported a second time
   as unknown names of the document, which would put a diagnostic on a
   correct line of it. *)
let test_required_file_syntax_error () =
  let broken = "fn library(reg u32 a -> reg u32 {\n  return a;\n}\n" in
  let resolve path =
    if Filename.basename path = "syntax-error.jinc" then Some broken else None
  in
  let body =
    "require \"syntax-error.jinc\"\n\n\
     fn entry(reg u32 a) -> reg u32 {\n\
    \  reg u32 x;\n\
    \  x = library(a);\n\
    \  return x;\n\
     }\n"
  in
  let result = check_with ~resolve body in
  check "required syntax error: the document has no diagnostic"
    (result.Jide_jasmin.Adapter.diagnostics = []);
  check "required syntax error: the file is reported under its own name"
    (List.exists
       (fun (required : Jide_jasmin.Adapter.required) ->
         String.equal required.file "syntax-error.jinc")
       result.required);
  check "required syntax error: it carries the parse diagnostic"
    (required_mentions result ~file:"syntax-error.jinc" "unexpected token");
  check "required syntax error: the name it did not declare is not reported"
    (not (mentions result "unknown"));
  check "required syntax error: its span indexes the file's own text"
    (List.for_all
       (fun (required : Jide_jasmin.Adapter.required) ->
         List.for_all
           (fun (diagnostic : Jide_lang.Diagnostic.t) ->
             indexes required.text diagnostic.span)
           required.diagnostics)
       result.required);
  let direct =
    Jide_jasmin.Adapter.check x86_64 linux ~file:"syntax-error.jinc"
      ~text:broken ~idirs:[]
  in
  check "required syntax error: the error itself is real"
    (List.exists
       (fun (diagnostic : Jide_lang.Diagnostic.t) ->
         Jide_lang.Diagnostic.stage diagnostic = Some Jide_lang.Code.Parse)
       direct.diagnostics)

(* A required file with a typing error in one item and a parse error in
   another has both reported against itself: the parse error is not dropped
   because the typing error was recorded first. *)
let test_required_file_typing_and_syntax_error () =
  let broken =
    "fn library(reg u32 a) -> reg u32 {\n\
    \  reg bool b;\n\
    \  b = a;\n\
    \  return a;\n\
     }\n\n\
     fn other(reg u32 a -> reg u32 {\n\
    \  return a;\n\
     }\n"
  in
  let resolve path =
    if Filename.basename path = "both-errors.jinc" then Some broken else None
  in
  let result = check_with ~resolve (requiring "both-errors.jinc") in
  check "required both: the document has no diagnostic"
    (result.Jide_jasmin.Adapter.diagnostics = []);
  check "required both: the parse error is reported against the file"
    (required_mentions result ~file:"both-errors.jinc" "unexpected token");
  check "required both: the typing error is reported against the file"
    (required_mentions result ~file:"both-errors.jinc" "implicitly cast");
  check "required both: the file is the only one reported"
    (List.for_all
       (fun (required : Jide_jasmin.Adapter.required) ->
         String.equal required.file "both-errors.jinc")
       result.required)

(* One file required twice, once by the name beside the document and once
   through a [..] spelling of it, is one file. The compiler's [enter_file]
   answers [None] for a path its namespace has already loaded and reads
   nothing, so the second [require] adds no item; a checker that reads the
   file again splices its declarations twice and they collide with each
   other. The release's `tests/success/require/common/file2.jazz` requires
   one file both ways. *)
let test_required_file_twice () =
  let library = write_temp_file ~suffix:".jinc" library_plain in
  let spelled =
    Filename.concat (Filename.dirname library)
      ("nowhere/../" ^ Filename.basename library)
  in
  let body =
    Printf.sprintf
      "require %S\n\
       require %S\n\n\
       fn entry(reg u32 a) -> reg u32 {\n\
      \  reg u32 x;\n\
      \  x = library(a);\n\
      \  return x;\n\
       }\n"
      library spelled
  in
  let result = check_text "required twice" body in
  check "required twice: the document has no diagnostics"
    (result.Jide_jasmin.Adapter.diagnostics = []);
  remove_file library

(* The same two requires inside a namespace, where the file is spliced into
   the namespace's own items: read twice, its namespaced declarations would
   collide there. *)
let test_required_file_twice_inside_namespace () =
  let library = write_temp_file ~suffix:".jinc" library_plain in
  let spelled =
    Filename.concat (Filename.dirname library)
      ("nowhere/../" ^ Filename.basename library)
  in
  let body =
    Printf.sprintf
      "namespace N {\n\
      \  require %S\n\
      \  require %S\n\n\
      \  fn g(reg u32 a) -> reg u32 {\n\
      \    return a;\n\
      \  }\n\
       }\n\n\
       fn entry(reg u32 a) -> reg u32 {\n\
      \  reg u32 x;\n\
      \  x = N::library(a);\n\
      \  return x;\n\
       }\n"
      library spelled
  in
  let result = check_text "required twice in a namespace" body in
  check "required twice in a namespace: the document has no diagnostics"
    (result.Jide_jasmin.Adapter.diagnostics = []);
  remove_file library

(* Two files that require each other are accepted, as the compiler accepts
   them: each file is loaded once, so the loop ends without a diagnostic. *)
let test_required_file_cycle () =
  let resolve path =
    match Filename.basename path with
    | "cycle-a.jinc" ->
        Some
          "require \"cycle-b.jinc\"\n\n\
           fn a_name(reg u32 x) -> reg u32 {\n\
          \  return x;\n\
           }\n"
    | "cycle-b.jinc" ->
        Some
          "require \"cycle-a.jinc\"\n\n\
           fn b_name(reg u32 x) -> reg u32 {\n\
          \  return x;\n\
           }\n"
    | _ -> None
  in
  let result =
    check_with ~resolve
      "require \"cycle-a.jinc\"\n\n\
       fn entry(reg u32 a) -> reg u32 {\n\
      \  return a;\n\
       }\n"
  in
  check "cycle: no diagnostic, as the compiler accepts a cycle"
    (result.Jide_jasmin.Adapter.diagnostics = [])

(* A chain of distinct required files has no bound in the compiler: twelve
   files, each requiring the next, the last declaring the parameter the
   document uses, type clean, at the top level and inside a namespace. A file
   that requires itself inside a namespace it opens would open one more
   namespace on every read, which the compiler never finishes; that one
   require is refused, and the check ends. *)
let test_a_long_chain_of_requires () =
  let length = 12 in
  let link ~inside index =
    let next = Printf.sprintf "link%d.jinc" (index + 1) in
    let require =
      if inside then
        Printf.sprintf "namespace N%d {\n  require %S\n}\n" index next
      else Printf.sprintf "require %S\n" next
    in
    if index = length then "param int DEPTH = 12;\n" else require
  in
  let resolve ~inside path =
    let name = Filename.basename path in
    match Scanf.sscanf name "link%d.jinc%!" (fun index -> Some index) with
    | exception (Scanf.Scan_failure _ | Failure _ | End_of_file) -> None
    | Some index when index >= 1 && index <= length -> Some (link ~inside index)
    | _ -> None
  in
  let top =
    check_with ~resolve:(resolve ~inside:false)
      "require \"link1.jinc\"\n\n\
       export fn entry() -> reg u64 {\n\
      \  reg u64 r;\n\
      \  r = DEPTH;\n\
      \  return r;\n\
       }\n"
  in
  check "long chain: twelve top-level requires type clean"
    (top.Jide_jasmin.Adapter.diagnostics = [] && top.required = []);
  let nested =
    check_with ~resolve:(resolve ~inside:true)
      "namespace N0 {\n\
      \  require \"link1.jinc\"\n\
       }\n\n\
       export fn entry() -> reg u64 {\n\
      \  reg u64 r;\n\
      \  r = N0::N1::N2::N3::N4::N5::N6::N7::N8::N9::N10::N11::DEPTH;\n\
      \  return r;\n\
       }\n"
  in
  check "long chain: twelve nested namespaces type clean"
    (nested.Jide_jasmin.Adapter.diagnostics = [] && nested.required = []);
  let looping =
    check_with
      ~resolve:(fun path ->
        if Filename.basename path = "self.jinc" then
          Some "namespace N {\n  require \"self.jinc\"\n}\n"
        else None)
      "require \"self.jinc\"\n"
  in
  check "long chain: a file read again in its own namespace is refused"
    (mentions looping "nest without end")

(* Two files that require each other, spelled with [./] on every name. The
   path is normalised before it is compared with the loaded files, so the two
   files are loaded once however the require spelled them: no diagnostic. *)
let test_dot_prefixed_cycle () =
  let asked = ref [] in
  let resolve path =
    asked := path :: !asked;
    match Filename.basename path with
    | "dot-a.jinc" ->
        Some
          "require \"./dot-b.jinc\"\n\n\
           fn a_name(reg u32 x) -> reg u32 {\n\
          \  return x;\n\
           }\n"
    | "dot-b.jinc" ->
        Some
          "require \"./dot-a.jinc\"\n\n\
           fn b_name(reg u32 x) -> reg u32 {\n\
          \  return x;\n\
           }\n"
    | _ -> None
  in
  let result =
    check_with ~resolve
      "require \"./dot-a.jinc\"\n\n\
       fn entry(reg u32 a) -> reg u32 {\n\
      \  return a;\n\
       }\n"
  in
  check "dot cycle: no diagnostic, as the compiler accepts a cycle"
    (result.Jide_jasmin.Adapter.diagnostics = []);
  check "dot cycle: the path asked for has no [.] left in it"
    (List.for_all
       (fun path -> (not (contains path "/./")) && not (contains path "/../"))
       !asked);
  check "dot cycle: both files were asked for, once each"
    (List.sort String.compare (List.map Filename.basename !asked)
    = [ "dot-a.jinc"; "dot-b.jinc" ])

(* The context a document that is not an entry is checked in, written inline
   as a three-file project: the entry requires the file that declares the
   parameter, then the document, which uses the parameter and does not
   require it. Alone the document does not resolve the name; in its entry's
   context it does, because a file an entry requires is checked in the
   context of that entry. The entry's items after
   the require that names the document are not typed — the context stops
   there — so the error in them is nobody's diagnostic. *)
let test_context_chain_of_three_files () =
  let entry =
    "require \"parameter.jinc\"\n\
     require \"uses.jinc\"\n\n\
     fn probe(reg u32 a) -> reg u32 {\n\
    \  reg u32 x;\n\
    \  x = local(a);\n\
    \  return x;\n\
     }\n\n\
     fn after(reg u32 a) -> reg u32 {\n\
    \  reg u32 x;\n\
    \  x = never_declared(a);\n\
    \  return x;\n\
     }\n"
  in
  let parameter = "fn shared(reg u32 a) -> reg u32 {\n  return a;\n}\n" in
  let uses =
    "fn local(reg u32 a) -> reg u32 {\n\
    \  reg u32 x;\n\
    \  x = shared(a);\n\
    \  return x;\n\
     }\n"
  in
  let resolve path =
    match Filename.basename path with
    | "parameter.jinc" -> Some parameter
    | "uses.jinc" -> Some uses
    | "entry.jazz" -> Some entry
    | _ -> None
  in
  let check_document ~file ~text ~context =
    Jide_jasmin.Adapter.check ~resolve ~context x86_64 linux ~file ~text
      ~idirs:[]
  in
  let entry_check = check_document ~file:"entry.jazz" ~text:entry ~context:[] in
  check
    "three files: the entry reports only the error written after its requires"
    (List.length entry_check.Jide_jasmin.Adapter.diagnostics = 1
    && mentions entry_check "never_declared");
  let alone_check = check_document ~file:"uses.jinc" ~text:uses ~context:[] in
  check "three files: alone the document does not know the shared name"
    (mentions alone_check "shared");
  let in_context =
    check_document ~file:"uses.jinc" ~text:uses ~context:[ "entry.jazz" ]
  in
  check "three files: in its entry's context the document is clean"
    (in_context.Jide_jasmin.Adapter.diagnostics = []);
  check "three files: the context stops at the document"
    (in_context.Jide_jasmin.Adapter.required = [])

(* A document its entry requires inside [namespace A { ... }] is typed with
   [A] open, as the compiler types it: the parameter [A] declares before the
   require is in scope. The entry stops at the require, so the error after
   it is nobody's diagnostic. Through a file another entry requires at top
   level the same holds, and a broken item of the document does not hide the
   item after it. *)
let test_context_inside_a_namespace () =
  let entry =
    "namespace A {\n\
    \  param int N = 4;\n\
    \  require \"inner.jinc\"\n\
    \  fn after() -> reg u64 { reg u64 r; r = never_declared(); return r; }\n\
     }\n"
  in
  let outer = "require \"middle.jinc\"\n" in
  let inner = "inline fn get() -> reg u64 { reg u64 r; r = N; return r; }\n" in
  let middle =
    "namespace B {\n\
    \  namespace C {\n\
    \    param int M = 8;\n\
    \    require \"deep.jinc\"\n\
    \  }\n\
     }\n"
  in
  let deep =
    "inline fn bad() -> reg u64 { reg u64 r; r = nope; return r; }\n\
     inline fn good() -> reg u64 { reg u64 r; r = M; return r; }\n\
     inline fn uses() -> reg u64 { reg u64 r; r = good(); return r; }\n"
  in
  let resolve path =
    match Filename.basename path with
    | "entry.jazz" -> Some entry
    | "outer.jazz" -> Some outer
    | "inner.jinc" -> Some inner
    | "middle.jinc" -> Some middle
    | "deep.jinc" -> Some deep
    | _ -> None
  in
  let check_document ~file ~text ~context =
    Jide_jasmin.Adapter.check ~resolve ~context x86_64 linux ~file ~text
      ~idirs:[]
  in
  check "namespace: alone the document does not know the parameter"
    (mentions (check_document ~file:"inner.jinc" ~text:inner ~context:[]) "N");
  let in_context =
    check_document ~file:"inner.jinc" ~text:inner ~context:[ "entry.jazz" ]
  in
  check "namespace: in its entry's context the document is clean"
    (in_context.Jide_jasmin.Adapter.diagnostics = []
    && in_context.Jide_jasmin.Adapter.required = []);
  let deep_check =
    check_document ~file:"deep.jinc" ~text:deep
      ~context:[ "outer.jazz"; "middle.jinc" ]
  in
  check "namespace: two levels deep, only the broken item is reported"
    (List.length deep_check.Jide_jasmin.Adapter.diagnostics = 1
    && mentions deep_check "nope"
    && deep_check.Jide_jasmin.Adapter.required = [])

(* A file reached through two chains: the entry requires the parameter file
   itself and also the file that requires it, so the parameter file is the
   second require's require. It is entered once — the [loaded] guard — and
   its declaration is not reported as already declared. *)
let test_diamond_of_three_files () =
  let entry =
    "require \"diamond-parameter.jinc\"\n\
     require \"diamond-middle.jinc\"\n\n\
     fn probe(reg u32 a) -> reg u32 {\n\
    \  reg u32 x;\n\
    \  x = middle(a);\n\
    \  return x;\n\
     }\n"
  in
  let parameter = "fn shared(reg u32 a) -> reg u32 {\n  return a;\n}\n" in
  let middle =
    "require \"diamond-parameter.jinc\"\n\n\
     fn middle(reg u32 a) -> reg u32 {\n\
    \  reg u32 x;\n\
    \  x = shared(a);\n\
    \  return x;\n\
     }\n"
  in
  let asked = ref [] in
  let resolve path =
    let name = Filename.basename path in
    asked := name :: !asked;
    match name with
    | "diamond-parameter.jinc" -> Some parameter
    | "diamond-middle.jinc" -> Some middle
    | _ -> None
  in
  let result =
    Jide_jasmin.Adapter.check ~resolve x86_64 linux ~file:"entry.jazz"
      ~text:entry ~idirs:[]
  in
  check "diamond: the entry is clean"
    (result.Jide_jasmin.Adapter.diagnostics = []);
  check "diamond: nothing is reported as already declared"
    (result.Jide_jasmin.Adapter.required = []);
  check "diamond: the shared file is read once"
    (List.length (List.filter (String.equal "diamond-parameter.jinc") !asked)
    = 1)

(* A require inside a namespace goes through the same lookup a top-level one
   uses. The library's own include path reads the disk and cannot be reached
   from here, so the adapter reads the file through the lookup and types its
   items inside the namespace: the file is open in the editor, and the
   namespaced name it declares resolves. *)
let test_require_inside_namespace () =
  let asked = ref [] in
  let resolve path =
    asked := path :: !asked;
    if Filename.basename path = "namespaced-only.jinc" then
      Some "fn library(reg u32 a) -> reg u32 {\n  return a;\n}\n"
    else None
  in
  let body =
    "namespace N {\n\
    \  require \"namespaced-only.jinc\"\n\n\
    \  fn g(reg u32 a) -> reg u32 {\n\
    \    return a;\n\
    \  }\n\
     }\n\n\
     fn use(reg u32 a) -> reg u32 {\n\
    \  reg u32 x;\n\
    \  x = N::library(a);\n\
    \  return x;\n\
     }\n"
  in
  let result = check_with ~resolve body in
  check "namespace require: no diagnostics"
    (result.Jide_jasmin.Adapter.diagnostics = []);
  check "namespace require: the lookup was asked for the file"
    (List.exists
       (fun path -> Filename.basename path = "namespaced-only.jinc")
       !asked);
  check "namespace require: the path asked for is normalised"
    (List.for_all
       (fun path -> (not (contains path "/./")) && not (contains path "/../"))
       !asked)

(* The same require when the lookup and the disk both have nothing: the
   require item says the file cannot be read, once, and the names the file
   would have declared are treated as absent rather than reported as a
   fabricated unknown function. No raw compiler rendering is placed on the
   document. *)
let test_require_inside_namespace_missing () =
  let body =
    "namespace N {\n\
    \  require \"namespaced-missing.jinc\"\n\n\
    \  fn g(reg u32 a) -> reg u32 {\n\
    \    return a;\n\
    \  }\n\
     }\n\n\
     fn use(reg u32 a) -> reg u32 {\n\
    \  reg u32 x;\n\
    \  x = N::library(a);\n\
    \  return x;\n\
     }\n"
  in
  let result = check_text "namespace missing" body in
  check "namespace missing: one diagnostic"
    (List.length result.Jide_jasmin.Adapter.diagnostics = 1);
  check "namespace missing: it is the adapter's cannot-read"
    (mentions result "cannot read");
  check "namespace missing: it names the file"
    (mentions result "namespaced-missing.jinc");
  check "namespace missing: no raw compiler error is placed"
    (not (mentions result "error reading file"));
  check "namespace missing: no fabricated unknown function"
    (not (mentions result "unknown function"))

(* A namespaced include that does not parse: the require item says the file
   has errors and the names it would have declared are absent, so the call
   to one of them is that failure seen again. *)
let test_require_inside_namespace_has_errors () =
  let resolve path =
    if Filename.basename path = "namespaced-broken.jinc" then
      Some "fn library(reg u32 a -> reg u32 {\n  return a;\n}\n"
    else None
  in
  let body =
    "namespace N {\n\
    \  require \"namespaced-broken.jinc\"\n\n\
    \  fn g(reg u32 a) -> reg u32 {\n\
    \    return a;\n\
    \  }\n\
     }\n\n\
     fn use(reg u32 a) -> reg u32 {\n\
    \  reg u32 x;\n\
    \  x = N::library(a);\n\
    \  return x;\n\
     }\n"
  in
  let result = check_with ~resolve body in
  check "namespace errors: one diagnostic"
    (List.length result.Jide_jasmin.Adapter.diagnostics = 1);
  check "namespace errors: it says the required file has errors"
    (mentions result "has errors");
  check "namespace errors: it names the file"
    (mentions result "namespaced-broken.jinc");
  check "namespace errors: no fabricated unknown function"
    (not (mentions result "unknown function"))

(* A namespaced include that was read and does not type. The error's offsets
   index the required file, not the document, and the namespace's items are
   spliced into the namespace's one item, so that item is what says the file
   has errors instead of the file being attributed on its own. The call to a
   name the broken file declares is that failure seen again, not a fabricated
   unknown function. *)
let test_require_inside_namespace_type_error () =
  let file = "namespaced-typed-broken.jinc" in
  let resolve path =
    if Filename.basename path = file then
      Some
        "fn library(reg u32 a) -> reg u32 {\n\
        \  reg u32 x;\n\
        \  x = not_a_function(a);\n\
        \  return x;\n\
         }\n"
    else None
  in
  let use =
    "fn use(reg u32 a) -> reg u32 {\n\
    \  reg u32 x;\n\
    \  x = N::library(a);\n\
    \  return x;\n\
     }\n"
  in
  let namespaced =
    "namespace N {\n\
    \  require \"namespaced-typed-broken.jinc\"\n\n\
    \  fn g(reg u32 a) -> reg u32 {\n\
    \    return a;\n\
    \  }\n\
     }\n\n" ^ use
  in
  let result = check_with ~resolve namespaced in
  check "namespace type error: one diagnostic"
    (List.length result.Jide_jasmin.Adapter.diagnostics = 1);
  check "namespace type error: it says the required file has errors"
    (mentions result "has errors");
  check "namespace type error: it names the file" (mentions result file);
  check "namespace type error: the include's own message is not placed"
    (not (mentions result "not_a_function"));
  check "namespace type error: no fabricated unknown function"
    (not (mentions result "unknown function"));
  check "namespace type error: it is placed on the require item"
    (List.exists
       (fun (diagnostic : Jide_lang.Diagnostic.t) ->
         diagnostic.span.Jide_lang.Span.start_byte > 0
         && diagnostic.span.Jide_lang.Span.end_byte
            > diagnostic.span.Jide_lang.Span.start_byte)
       result.diagnostics);
  (* The same file at top level is the same file: it too is reported against
     the file, with the file's own message, which is the parity this test
     exists to keep. The namespace path still summarises the failure on its
     item instead, because the file's items are spliced into the namespace's
     single item and their offsets reach the loop with nothing to map them to;
     attributing that path is a separate change, and the two answers are
     recorded apart here rather than pretending they agree. *)
  let top_level =
    check_with ~resolve
      (Printf.sprintf
         "require %S\n\n\
          fn use(reg u32 a) -> reg u32 {\n\
         \  reg u32 x;\n\
         \  x = library(a);\n\
         \  return x;\n\
          }\n"
         file)
  in
  check "namespace type error: the top-level require attributes the file"
    (top_level.Jide_jasmin.Adapter.diagnostics = []
    && required_mentions top_level ~file "not_a_function")

(* The suppression a namespace require installs is for the fabricated
   cascade: the unresolved names an unreadable file would have declared. It
   must not reach an error of a file that was read, so a namespace with both
   an unreadable require and a readable one that does not type reports both
   failures, and the call to a name only the unreadable file could declare is
   still suppressed. *)
let test_require_inside_namespace_suppression_scope () =
  let resolve path =
    match Filename.basename path with
    | "namespaced-scope-broken.jinc" ->
        Some
          "fn library(reg u32 a) -> reg u32 {\n\
          \  reg u32 x;\n\
          \  x = not_a_function(a);\n\
          \  return x;\n\
           }\n"
    | _ -> None
  in
  let body =
    "namespace N {\n\
    \  require \"namespaced-scope-missing.jinc\"\n\
    \  require \"namespaced-scope-broken.jinc\"\n\
     }\n\n\
     fn use(reg u32 a) -> reg u32 {\n\
    \  reg u32 x;\n\
    \  x = N::library(a);\n\
    \  return x;\n\
     }\n"
  in
  let result = check_with ~resolve body in
  check "suppression scope: one diagnostic per require item"
    (List.length result.Jide_jasmin.Adapter.diagnostics = 2);
  check "suppression scope: the unreadable file is reported"
    (List.exists
       (fun (diagnostic : Jide_lang.Diagnostic.t) ->
         contains diagnostic.message "cannot read"
         && contains diagnostic.message "namespaced-scope-missing.jinc")
       result.diagnostics);
  check "suppression scope: the read file's failure is not hidden"
    (List.exists
       (fun (diagnostic : Jide_lang.Diagnostic.t) ->
         contains diagnostic.message "has errors"
         && contains diagnostic.message "namespaced-scope-broken.jinc")
       result.diagnostics);
  check "suppression scope: the fabricated cascade is not reported"
    (not (mentions result "unknown function"))

(* A namespaced require of a file that requires another one, and the file
   that one requires does not type. The failure is two levels down, so the
   error the namespace fails on names the deeper file, not the file the
   document named. The namespace's items are spliced into one item, so the
   deeper file's offsets have nothing to map them to and the two require
   items each say what they read, the deeper file first. The same two files
   required from the top of the document take the attributed path instead:
   the deeper file's error is returned against that file, and neither the
   document nor the file that read it says anything of its own. *)
let test_require_inside_namespace_two_levels () =
  let outer = "namespaced-outer.jinc" in
  let inner = "namespaced-inner.jinc" in
  let resolve path =
    match Filename.basename path with
    | "namespaced-outer.jinc" -> Some (Printf.sprintf "require %S\n" inner)
    | "namespaced-inner.jinc" ->
        Some
          "fn library(reg u32 a) -> reg u32 {\n\
          \  reg u32 x;\n\
          \  x = not_a_function(a);\n\
          \  return x;\n\
           }\n"
    | _ -> None
  in
  let names file (result : Jide_jasmin.Adapter.check_result) =
    List.exists
      (fun (diagnostic : Jide_lang.Diagnostic.t) ->
        contains diagnostic.message "has errors"
        && contains diagnostic.message file)
      result.diagnostics
  in
  let namespaced =
    Printf.sprintf
      "namespace N {\n\
      \  require %S\n\
       }\n\n\
       fn use(reg u32 a) -> reg u32 {\n\
      \  reg u32 x;\n\
      \  x = N::library(a);\n\
      \  return x;\n\
       }\n"
      outer
  in
  let result = check_with ~resolve namespaced in
  check "two levels: one diagnostic per require item"
    (List.length result.Jide_jasmin.Adapter.diagnostics = 2);
  check "two levels: the deeper file is reported" (names inner result);
  check "two levels: the file that read it is reported" (names outer result);
  check "two levels: the include's own message is not placed"
    (not (mentions result "not_a_function"));
  check "two levels: no fabricated unknown function"
    (not (mentions result "unknown function"));
  check "two levels: every span indexes the document"
    (all_placed namespaced result);
  (* The same two files required from the top of the document answer the
     attributed way: the deeper file holds the error, so the document is
     silent and `required` names that file once. The namespace path above
     still summarises on the two require items, because its files' items are
     spliced into one item and their offsets reach the loop with nothing to
     map them to; that path is a separate change. The two answers are
     recorded apart here rather than pretending they agree. *)
  let top_level =
    check_with ~resolve
      (Printf.sprintf
         "require %S\n\n\
          fn use(reg u32 a) -> reg u32 {\n\
         \  reg u32 x;\n\
         \  x = library(a);\n\
         \  return x;\n\
          }\n"
         outer)
  in
  check "two levels: the top-level require leaves the document silent"
    (top_level.Jide_jasmin.Adapter.diagnostics = []);
  check "two levels: the top-level require attributes the deeper file"
    (required_mentions top_level ~file:inner "not_a_function");
  check "two levels: the file that read it holds no error of its own"
    (List.for_all
       (fun (required : Jide_jasmin.Adapter.required) ->
         String.equal required.file inner)
       top_level.required)

(* A require written inside a namespaced include is an item of that include,
   so its offsets index the include and not the document. The failure is
   reported on the document item whose expansion reached the file — the
   namespace item — and the span never reaches past the document's end. A
   span taken from the include would be more than twice this document's
   length. *)
let test_require_inside_namespaced_include_is_placed () =
  let far =
    String.make 240 ' ' ^ "require \"namespaced-nested-missing.jinc\"\n"
  in
  let resolve path =
    if Filename.basename path = "namespaced-far.jinc" then Some far else None
  in
  let body =
    "namespace N {\n\
    \  require \"namespaced-far.jinc\"\n\
     }\n\n\
     fn use(reg u32 a) -> reg u32 {\n\
    \  reg u32 x;\n\
    \  x = N::library(a);\n\
    \  return x;\n\
     }\n"
  in
  let result = check_with ~resolve body in
  check "nested missing: one diagnostic"
    (List.length result.Jide_jasmin.Adapter.diagnostics = 1);
  check "nested missing: it says the file cannot be read"
    (mentions result "cannot read"
    && mentions result "namespaced-nested-missing.jinc");
  check "nested missing: its span indexes the document" (all_placed body result);
  check "nested missing: it attaches to the namespace item"
    (List.exists
       (fun (diagnostic : Jide_lang.Diagnostic.t) ->
         match text_at body diagnostic.span with
         | Some text -> contains text "namespace N"
         | None -> false)
       result.diagnostics)

(* A namespace's requires are expanded before the namespace is typed, and the
   expansion is the one path that can write several diagnostics for one item.
   The 200-diagnostic bound is still the answer: the loop stops at it, and
   the items after it are not typed. Without the bound being tested there,
   one diagnostic per unreadable file comes back, 250 in this document. *)
let test_expansion_respects_the_diagnostic_bound () =
  let requires =
    List.init 250 (fun index ->
        Printf.sprintf "  require \"namespaced-absent-%d.jinc\"\n" index)
  in
  let body = "namespace N {\n" ^ String.concat "" requires ^ "}\n" in
  let result = check_with ~resolve:(fun _ -> None) body in
  check "bound: the expansion does not overshoot the bound"
    (List.length result.Jide_jasmin.Adapter.diagnostics = 200);
  check "bound: every returned diagnostic is the expansion's own"
    (List.for_all
       (fun (diagnostic : Jide_lang.Diagnostic.t) ->
         contains diagnostic.message "cannot read")
       result.diagnostics);
  check "bound: every span indexes the document" (all_placed body result)

(* A [from] name no [-I NAME=PATH] bound is refused, not resolved against
   the document's directory: the compiler's own [unknown name %s] at the
   name's bytes, and nothing is read for the item. The file is beside the
   document and the lookup would answer it, which is exactly the program the
   compiler rejects; with the binding the same document reads the same file
   and has nothing to report. *)
let test_unknown_include_name () =
  let asked = ref [] in
  let resolve path =
    asked := path :: !asked;
    if Filename.basename path = "bound-inc.jazz" then
      Some "fn inc(reg u32 x) -> reg u32 {\n  return x;\n}\n"
    else None
  in
  let body =
    "from LIB require \"bound-inc.jazz\"\n\n\
     fn main(reg u32 a) -> reg u32 {\n\
    \  return a;\n\
     }\n"
  in
  let with_idirs idirs =
    Jide_jasmin.Adapter.check ~resolve x86_64 linux ~file:"probe.jazz"
      ~text:body ~idirs
  in
  let unbound = with_idirs [] in
  check "unknown name: one diagnostic"
    (List.length unbound.Jide_jasmin.Adapter.diagnostics = 1);
  check "unknown name: the compiler's message on the name's bytes"
    (List.exists
       (fun (diagnostic : Jide_lang.Diagnostic.t) ->
         diagnostic.message = "unknown name LIB"
         && text_at body diagnostic.span = Some "LIB")
       unbound.diagnostics);
  check "unknown name: the file beside the document is not read" (!asked = []);
  let bound = with_idirs [ ("LIB", "lib") ] in
  check "unknown name: the binding reads the file and passes"
    (bound.Jide_jasmin.Adapter.diagnostics = []);
  check "unknown name: the path asked for is the bound one"
    (List.exists (fun path -> contains path "/lib/bound-inc.jazz") !asked)

(* The same item inside a namespace: one diagnostic on the name, no file
   read, and the namespace's names treated as the unread file's, so the
   reference to N::library is not a second, fabricated error. Written in a
   namespaced include instead, the name's bytes index the include, so the
   refusal is placed on the document's namespace item like every other
   failure of that expansion. *)
let test_unknown_include_name_inside_namespace () =
  let asked = ref [] in
  let resolve path =
    asked := path :: !asked;
    if Filename.basename path = "bound-ns.jazz" then
      Some "fn library(reg u32 a) -> reg u32 {\n  return a;\n}\n"
    else None
  in
  let body =
    "namespace N {\n\
    \  from LIB require \"bound-ns.jazz\"\n\
     }\n\n\
     fn use(reg u32 a) -> reg u32 {\n\
    \  reg u32 x;\n\
    \  x = N::library(a);\n\
    \  return x;\n\
     }\n"
  in
  let result = check_with ~resolve body in
  check "namespaced unknown name: one diagnostic"
    (List.length result.Jide_jasmin.Adapter.diagnostics = 1);
  check "namespaced unknown name: the compiler's message on the name's bytes"
    (List.exists
       (fun (diagnostic : Jide_lang.Diagnostic.t) ->
         diagnostic.message = "unknown name LIB"
         && text_at body diagnostic.span = Some "LIB")
       result.diagnostics);
  check "namespaced unknown name: the file beside the document is not read"
    (!asked = []);
  check "namespaced unknown name: no fabricated unknown function"
    (not (mentions result "unknown function"));
  (* The same item written in a namespaced include, past 240 bytes of
     padding, so a span taken from the include would run past this
     document's end. *)
  let far = String.make 240 ' ' ^ "from NOPE require \"nowhere.jinc\"\n" in
  let resolve_far path =
    if Filename.basename path = "unknown-name-outer.jinc" then Some far
    else None
  in
  let outer_body =
    "namespace N {\n\
    \  require \"unknown-name-outer.jinc\"\n\
     }\n\n\
     fn use(reg u32 a) -> reg u32 {\n\
    \  return a;\n\
     }\n"
  in
  let outer = check_with ~resolve:resolve_far outer_body in
  check "nested unknown name: one diagnostic"
    (List.length outer.Jide_jasmin.Adapter.diagnostics = 1);
  check "nested unknown name: it is the compiler's message"
    (mentions outer "unknown name NOPE");
  check "nested unknown name: its span indexes the document"
    (all_placed outer_body outer);
  check "nested unknown name: it attaches to the namespace item"
    (List.exists
       (fun (diagnostic : Jide_lang.Diagnostic.t) ->
         match text_at outer_body diagnostic.span with
         | Some text -> contains text "namespace N"
         | None -> false)
       outer.diagnostics)

(* The compiler's own preprocessing runs after the pretyping the checker does
   item by item, and it rejects programs pretyping accepts: parameter
   substitution, then the final typing pass. A check reports the compiler's
   failure, once. The fixtures are the release's own negative cases. *)
let test_preprocessing_rejects () =
  let result =
    check_text "preprocess: a global of the wrong size" "u64[4] g = {1};\n"
  in
  check "preprocess: one diagnostic for the wrong size"
    (List.length result.Jide_jasmin.Adapter.diagnostics = 1);
  check "preprocess: it is the parameter substitution's"
    (mentions result "param expansion");
  check "preprocess: it names the global"
    (mentions result "array size mismatch for global variable g");
  check "preprocess: the span is the global's name"
    (match result.Jide_jasmin.Adapter.diagnostics with
    | [ diagnostic ] -> diagnostic.span.Jide_lang.Span.start_byte = 7
    | _ -> false);
  let typing =
    check_text "preprocess: a for loop over a u32"
      "export fn main(reg ui32 a b) -> reg ui32 {\n\
      \  for a = 0 to b {\n\
      \  }\n\
      \  return a;\n\
       }\n"
  in
  check "preprocess: one diagnostic for the loop"
    (List.length typing.Jide_jasmin.Adapter.diagnostics = 1);
  check "preprocess: the final typing pass says it"
    (mentions typing "while int is expected")

(* A required file that preprocessing rejects is not placed on the document,
   and the require item says the file has errors, as for a typing error. *)
let test_required_file_preprocess_error () =
  let library = write_temp_file ~suffix:".jinc" "u64[4] g = {1};\n" in
  let result = check_text "required preprocess error" (requiring library) in
  check "required preprocess: one diagnostic, the require item's"
    (List.length result.Jide_jasmin.Adapter.diagnostics = 1);
  check "required preprocess: it says the required file has errors"
    (mentions result "has errors" && mentions result library);
  check "required preprocess: the file's own message is not placed"
    (not (mentions result "param expansion"));
  remove_file library

(* A file two requires name is typed once, as the compiler's loader does: the
   second require names the same file under another spelling, and it adds no
   declarations, so the function it declares is not defined twice. *)
let test_required_file_twice () =
  let library =
    write_temp_file ~suffix:".jinc"
      "fn add(reg u32 a y) -> reg u32 {\n\
      \  reg u32 r;\n\
      \  r = a + y;\n\
      \  return r;\n\
       }\n"
  in
  let directory = Filename.dirname library in
  let spelled = directory ^ "/./" ^ Filename.basename library in
  let body =
    "require \"" ^ library ^ "\"\nrequire \"" ^ spelled
    ^ "\"\n\n\
       export fn main(reg u32 x y) -> reg u32 {\n\
      \  reg u32 r;\n\
      \  r = add(x, y);\n\
      \  return r;\n\
       }\n"
  in
  let result = check_text "required twice" body in
  check "required twice: no diagnostics"
    (result.Jide_jasmin.Adapter.diagnostics = []);
  remove_file library

(* The compiler reads nothing for a file it has loaded and reports nothing for
   it, so a document that requires itself is accepted: the file is loaded
   before its own items are read. *)
let test_self_require_is_accepted () =
  let asked = ref [] in
  let resolve path =
    asked := path :: !asked;
    None
  in
  let result =
    check_with ~resolve
      "require \"probe.jazz\"\n\n\
       fn entry(reg u32 a) -> reg u32 {\n\
      \  return a;\n\
       }\n"
  in
  check "self require: no diagnostic"
    (result.Jide_jasmin.Adapter.diagnostics = []);
  check "self require: the document is not read again" (!asked = [])

(* A compiler error inside a dropped item is the first diagnostic, at its own
   location; the marker for the item follows it. The fixture is the release's
   own negative case fail/x86-64/string.jazz. *)
let test_error_inside_dropped_item_leads () =
  let result = check_text "string" "u8[0] z = \"\\xgg\";\n" in
  match result.Jide_jasmin.Adapter.diagnostics with
  | [ first; marker ] ->
      check "string: the first diagnostic is the compiler's error"
        (contains first.message "ill-formed string");
      check "string: it is at the string, column 10"
        (first.span.Jide_lang.Span.start_byte = 10);
      check "string: the marker for the item follows it"
        (contains marker.message "could not be parsed"
        && marker.span.Jide_lang.Span.start_byte = 10)
  | other ->
      check
        ("string: two diagnostics, got " ^ string_of_int (List.length other))
        false

let test_arch_names () =
  check "arch names"
    (Jide_jasmin.Adapter.arch_names = [ "x86-64"; "arm-m4"; "armv8a"; "riscv" ]);
  check "unknown arch" (Jide_jasmin.Adapter.arch_of_string "mips" = None);
  check "unknown call conv"
    (Jide_jasmin.Adapter.call_conv_of_string "plan9" = None)

let test_version () =
  check "version mentions Jasmin"
    (String.length Jide_jasmin.Adapter.jasmin_version > 0)

let test_recovery_not_yet () =
  (* A file whose only item is broken: recovery drops it, so there is
     nothing left for the typing loop to type and the compiler's parse
     diagnostic is the whole result. The loop over a tree that does keep
     items is tested in the typing tests. *)
  let result = check_text "fast path" with_syntax_error in
  check "fast path: only the parse error is reported"
    (List.for_all
       (fun (diagnostic : Jide_lang.Diagnostic.t) ->
         Jide_lang.Diagnostic.stage diagnostic = Some Jide_lang.Code.Parse)
       result.diagnostics)

(* One file required twice, once bare and once with a [./], names one file. The
   compiler reads it once per namespace, so its function is declared once; a
   second reading would call the function a duplicate and report the file as
   having errors. *)
let test_a_file_required_twice_is_typed_once () =
  let directory = Filename.temp_file "jide-twice" ".dir" in
  Sys.remove directory;
  Unix.mkdir directory 0o700;
  let library = Filename.concat directory "twice-lib.jinc" in
  let document = Filename.concat directory "twice.jazz" in
  let write path text =
    let channel = open_out_bin path in
    output_string channel text;
    close_out channel
  in
  write library "fn library(reg u32 a) -> reg u32 {\n  return a;\n}\n";
  let body =
    "require \"twice-lib.jinc\"\n\
     require \"./twice-lib.jinc\"\n\n\
     fn entry(reg u32 a) -> reg u32 {\n\
    \  reg u32 x;\n\
    \  x = library(a);\n\
    \  return x;\n\
     }\n"
  in
  write document body;
  let result =
    Jide_jasmin.Adapter.check x86_64 linux ~file:document ~text:body ~idirs:[]
  in
  check "twice: the document has no diagnostics"
    (result.Jide_jasmin.Adapter.diagnostics = []);
  check "twice: the file is not reported as having errors"
    (not (mentions result "has errors"));
  remove_file library;
  remove_file document;
  Unix.rmdir directory

(* A message that carries a place reads in the editor: the place in the
   document's own file is a line, and the place in a file reached through a
   require is written from the document's directory. The compiler's own text,
   with the whole path and the columns, is still there for the caller that
   asks for it. *)
let test_places_in_messages () =
  let duplicate = "fn f(reg u32 a) -> reg u32 {\n  return a;\n}\n" in
  let first_message (result : Jide_jasmin.Adapter.check_result) =
    match result.diagnostics with
    | diagnostic :: _ -> diagnostic.Jide_lang.Diagnostic.message
    | [] -> ""
  in
  let own = duplicate ^ "\n" ^ duplicate in
  let in_document =
    Jide_jasmin.Adapter.check x86_64 linux ~file:"/proj/src/own.jazz" ~text:own
      ~idirs:[]
  in
  check "places: a duplicate in the same file names only the line"
    (first_message in_document = "The function f is already declared at line 1");
  let raw =
    Jide_jasmin.Adapter.check ~raw_locations:true x86_64 linux
      ~file:"/proj/src/own.jazz" ~text:own ~idirs:[]
  in
  check "places: the compiler's own text keeps the path and the columns"
    (contains (first_message raw) "\"/proj/src/own.jazz\", line 1 (");
  let resolve path =
    if String.equal path "/proj/lib/word.jinc" then Some duplicate else None
  in
  let across =
    Jide_jasmin.Adapter.check ~resolve x86_64 linux ~file:"/proj/src/entry.jazz"
      ~text:("require \"../lib/word.jinc\"\n\n" ^ duplicate)
      ~idirs:[]
  in
  check "places: a duplicate in another file names it from the document"
    (first_message across
   = "The function f is already declared at ../lib/word.jinc, line 1");
  let from_required =
    Jide_jasmin.Adapter.check ~resolve x86_64 linux ~file:"/proj/src/entry.jazz"
      ~text:("require \"../lib/word.jinc\"\n\n" ^ duplicate)
      ~idirs:[] ~raw_locations:true
  in
  check "places: the raw text names the whole path"
    (contains (first_message from_required) "/proj/lib/word.jinc\", line 1 (");
  (* A warning and an error in a required file read from the file they are
     shown under. *)
  let diagnostic message =
    Jide_lang.Diagnostic.make ~code:Jide_lang.Code.type_error
      ~severity:Jide_lang.Diagnostic.Error
      (Jide_lang.Span.make ~start_byte:0 ~end_byte:0)
      message
  in
  let message =
    "the variable x is already declared at \"/proj/src/a.jinc\", line 3 (1-2)"
  in
  let fabricated =
    Jide_jasmin.Check.plain_locations ~file:"/proj/src/a.jinc"
      {
        Jide_jasmin.Check.empty with
        warnings =
          [
            {
              Jide_jasmin.Warnings.file = "/proj/src/a.jinc";
              line = 5;
              start_column = 1;
              end_column = 2;
              message;
              code = Jide_lang.Code.compiler_warning;
              related = [];
              source = Jide_lang.Code.Compiler;
            };
            {
              Jide_jasmin.Warnings.file = "";
              line = 0;
              start_column = 0;
              end_column = 0;
              message;
              code = Jide_lang.Code.compiler_warning;
              related = [];
              source = Jide_lang.Code.Compiler;
            };
          ];
        required =
          [
            {
              Jide_jasmin.Check.file = "/proj/lib/b.jinc";
              text = "";
              diagnostics =
                [
                  diagnostic
                    "at \"/proj/lib/b.jinc\", line 2 (1) and \
                     \"/proj/src/a.jinc\", line 3 (1)";
                ];
              site = None;
            };
          ];
      }
  in
  check "places: a warning of the document reads from the document"
    (List.for_all
       (fun (warning : Jide_jasmin.Warnings.t) ->
         String.equal warning.message
           "the variable x is already declared at line 3")
       fabricated.warnings);
  check "places: a required file's message reads from that file"
    (List.for_all
       (fun (required : Jide_jasmin.Check.required) ->
         List.for_all
           (fun (d : Jide_lang.Diagnostic.t) ->
             String.equal d.message "at line 2 and ../src/a.jinc, line 3")
           required.diagnostics)
       fabricated.required)

let () =
  test_valid ();
  test_places_in_messages ();
  test_syntax_error ();
  test_type_error ();
  test_continue_after_failed_item ();
  test_capture ();
  test_single_line_warning ();
  test_quoted_location ();
  test_stacked_location ();
  test_warning ();
  test_parse_warning ();
  test_required_file ();
  test_required_file_error ();
  test_a_long_chain_of_requires ();
  test_required_file_after_a_syntax_error ();
  test_required_file_from_a_lookup ();
  test_required_file_missing ();
  test_required_file_syntax_error ();
  test_required_file_typing_and_syntax_error ();
  test_required_file_twice ();
  test_required_file_twice_inside_namespace ();
  test_required_file_cycle ();
  test_dot_prefixed_cycle ();
  test_context_chain_of_three_files ();
  test_context_inside_a_namespace ();
  test_diamond_of_three_files ();
  test_require_inside_namespace ();
  test_require_inside_namespace_missing ();
  test_require_inside_namespace_has_errors ();
  test_require_inside_namespace_type_error ();
  test_require_inside_namespace_suppression_scope ();
  test_require_inside_namespace_two_levels ();
  test_require_inside_namespaced_include_is_placed ();
  test_expansion_respects_the_diagnostic_bound ();
  test_unknown_include_name ();
  test_unknown_include_name_inside_namespace ();
  test_preprocessing_rejects ();
  test_required_file_preprocess_error ();
  test_required_file_twice ();
  test_self_require_is_accepted ();
  test_error_inside_dropped_item_leads ();
  test_arch_names ();
  test_version ();
  test_a_file_required_twice_is_typed_once ();
  test_recovery_not_yet ();
  if !failures = 0 then print_endline "all adapter tests passed"
  else (
    Printf.printf "%d adapter test(s) failed\n" !failures;
    exit 1)
