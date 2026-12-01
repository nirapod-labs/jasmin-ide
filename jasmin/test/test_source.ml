(* Tests for who a diagnostic says reported it: ["jasmin"] for what [jasminc]
   itself reports for the same text, ["jasmin-lsp"] for what only the server
   does. The rule is in [Check.Make.attribute]. *)

module Diagnostic = Jide_lang.Diagnostic
module Code = Jide_lang.Code

let failures = ref 0

let check name condition =
  if not condition then (
    incr failures;
    Printf.printf "FAIL %s\n%!" name)

let x86_64 = Option.get (Jide_jasmin.Adapter.arch_of_string "x86-64")
let linux = Option.get (Jide_jasmin.Adapter.call_conv_of_string "linux")

let run text =
  Jide_jasmin.Adapter.check x86_64 linux ~file:"/p/a.jazz" ~text ~idirs:[]

let sources (result : Jide_jasmin.Adapter.check_result) =
  List.map
    (fun (d : Diagnostic.t) ->
      (Option.value (Diagnostic.code_name d) ~default:"-", d.source))
    result.diagnostics

let warning_sources (result : Jide_jasmin.Adapter.check_result) =
  List.map
    (fun (w : Jide_jasmin.Warnings.t) ->
      (Code.name w.code, Code.source_name w.source))
    result.warnings

let show pairs = String.concat ", " (List.map (fun (c, s) -> c ^ "=" ^ s) pairs)
let has pair pairs = List.mem pair pairs

let unknown_variable =
  "export fn f() -> reg u64 {\n  reg u64 x;\n  x = y;\n  return x;\n}\n"

let unused_variable =
  "export fn g() -> reg u64 {\n  reg u64 x z;\n  x = 1;\n  return x;\n}\n"

(* A file that parses has the compiler's own typing loop behind it, so what it
   reports, one error or several, is the compiler's. *)
let test_a_file_that_parses () =
  let result =
    run
      (unknown_variable ^ "\n" ^ unused_variable ^ "\n"
     ^ "export fn h() -> reg u64 {\n  reg u64 x;\n  x = w;\n  return x;\n}\n")
  in
  let got = sources result in
  check
    (Printf.sprintf "parses: two typing errors are the compiler's, got [%s]"
       (show got))
    (List.length got = 2 && List.for_all (fun (_, s) -> s = "jasmin") got);
  let warnings = warning_sources result in
  check
    (Printf.sprintf "parses: the warning is the compiler's, got [%s]"
       (show warnings))
    (has ("unused-variable", "jasmin") warnings)

let broken = "fn broken( -> { return }\n\n"

(* A file with a syntax error draws one report from [jasminc]: the syntax
   error. The marker of the dropped item, the typing errors of the items that
   survived and their warnings are what the server finds past it. *)
let test_a_file_that_does_not_parse () =
  let result = run (broken ^ unknown_variable ^ "\n" ^ unused_variable) in
  let got = sources result in
  check
    (Printf.sprintf "recovered: the syntax error is the compiler's, got [%s]"
       (show got))
    (has ("syntax-error", "jasmin") got);
  check "recovered: the marker of the dropped item is the server's"
    (has ("unparsed-item", "jasmin-lsp") got);
  check "recovered: the typing error past the error is the server's"
    (has ("unknown-variable", "jasmin-lsp") got);
  check "recovered: nothing but the syntax error is the compiler's"
    (List.length (List.filter (fun (_, s) -> s = "jasmin") got) = 1);
  let warnings = warning_sources result in
  check
    (Printf.sprintf "recovered: a typing warning is the server's, got [%s]"
       (show warnings))
    (has ("unused-variable", "jasmin-lsp") warnings
    && not (has ("unused-variable", "jasmin") warnings))

(* The parser prints its warnings as it reads, so the compiler prints the ones
   before the syntax error and the server alone finds the ones after it. *)
let test_parser_warnings_around_the_error () =
  let deprecated name =
    Printf.sprintf
      "export fn %s() -> reg u64 {\n\
      \  reg u64 x;\n\
      \  x = (int)3;\n\
      \  return x;\n\
       }\n\n"
      name
  in
  let result = run (deprecated "first" ^ broken ^ deprecated "second") in
  (* The parser runs twice over the items before the error, once for the
     compiler's own parse and once for the recovery's, and prints each of
     their warnings twice. *)
  let by_line =
    List.sort_uniq compare
      (List.filter_map
         (fun (w : Jide_jasmin.Warnings.t) ->
           if w.code = Code.deprecated_syntax then
             Some (w.line, Code.source_name w.source)
           else None)
         result.warnings)
  in
  check
    (Printf.sprintf
       "parser warnings: one before the error and one after it, got [%s]"
       (String.concat ", "
          (List.map (fun (l, s) -> Printf.sprintf "%d=%s" l s) by_line)))
    (List.length by_line = 2
    && List.mem (3, "jasmin") by_line
    && List.exists (fun (l, s) -> l > 8 && s = "jasmin-lsp") by_line)

(* A syntax error in a required file is the compiler's, since the document
   parses and the compiler reads the file when it reaches the require. *)
let test_a_required_file_with_a_syntax_error () =
  let directory =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "jide-source-%d-%d" (Unix.getpid ()) (Random.bits ()))
  in
  Unix.mkdir directory 0o700;
  let write name text =
    let channel = open_out_bin (Filename.concat directory name) in
    output_string channel text;
    close_out channel
  in
  write "lib.jinc" "fn broken( -> { return }\n";
  write "main.jazz" "require \"lib.jinc\"\n";
  Fun.protect
    ~finally:(fun () ->
      Sys.remove (Filename.concat directory "lib.jinc");
      Sys.remove (Filename.concat directory "main.jazz");
      Sys.rmdir directory)
    (fun () ->
      let result =
        Jide_jasmin.Adapter.check x86_64 linux
          ~file:(Filename.concat directory "main.jazz")
          ~text:"require \"lib.jinc\"\n" ~idirs:[]
      in
      match result.required with
      | [ entry ] ->
          let got =
            List.map
              (fun (d : Diagnostic.t) ->
                (Option.value (Diagnostic.code_name d) ~default:"-", d.source))
              entry.diagnostics
          in
          check
            (Printf.sprintf
               "required: the syntax error of a file the document requires is \
                the compiler's, got [%s]"
               (show got))
            (has ("syntax-error", "jasmin") got)
      | _ -> check "required: one file with an error" false)

(* The sources the code decides on its own. *)
let test_codes_decide () =
  let source code = Code.source_name (Code.source code) in
  check "codes: a project problem is the server's"
    (source Code.unknown_project_field = "jasmin-lsp");
  check "codes: the size limit is the server's"
    (source Code.file_too_large = "jasmin-lsp");
  check "codes: a failure of the analysis is the server's"
    (source Code.analysis_failed = "jasmin-lsp");
  check "codes: an unexpected error the compiler reports is the compiler's"
    (source Code.internal_error = "jasmin");
  check "codes: a syntax error is the compiler's"
    (source Code.syntax_error = "jasmin");
  check "codes: a dropped item is the server's"
    (source Code.unparsed_item = "jasmin-lsp")

let () =
  Random.self_init ();
  test_a_file_that_parses ();
  test_a_file_that_does_not_parse ();
  test_parser_warnings_around_the_error ();
  test_a_required_file_with_a_syntax_error ();
  test_codes_decide ();
  if !failures > 0 then (
    Printf.printf "%d source test(s) failed\n" !failures;
    exit 1)
  else print_endline "all source tests passed"
