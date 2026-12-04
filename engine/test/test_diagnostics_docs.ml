(* Tests for docs/diagnostics.md against the codes the server can emit.

   Every code has one [### <code>] heading there, which is the anchor the
   link of the diagnostic names, and nothing else at that level. Each section
   with a program in it is run: the program has to make the server emit that
   code, so the page cannot go on showing an example that stopped working.
   A section may show no program, and the codes that may are listed here, so
   one cannot lose its program unnoticed. *)

module Code = Jide_lang.Code

let failures = ref 0

let check name condition =
  if not condition then (
    incr failures;
    Printf.printf "FAIL %s\n%!" name)

let read path =
  let channel = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr channel)
    (fun () -> really_input_string channel (in_channel_length channel))

(* A fenced block: its language, the file name written after the language
   when it has one, and its lines. *)
type fence = { language : string; file : string option; text : string }

(* A heading section of the page: the text of the heading, the level, and the
   fences under it up to the next heading. *)
type section = { level : int; title : string; fences : fence list }

let sections_of text =
  let lines = String.split_on_char '\n' text in
  let sections = ref [] in
  let current = ref None in
  let close () =
    match !current with
    | Some (level, title, fences) ->
        sections := { level; title; fences = List.rev fences } :: !sections;
        current := None
    | None -> ()
  in
  let open_fence = ref None in
  List.iter
    (fun line ->
      match !open_fence with
      | Some (language, file, buffer) ->
          if String.equal line "```" then (
            (match !current with
            | Some (level, title, fences) ->
                current :=
                  Some
                    ( level,
                      title,
                      {
                        language;
                        file;
                        text = String.concat "\n" (List.rev buffer) ^ "\n";
                      }
                      :: fences )
            | None -> ());
            open_fence := None)
          else open_fence := Some (language, file, line :: buffer)
      | None ->
          if String.starts_with ~prefix:"```" line then
            let info = String.sub line 3 (String.length line - 3) in
            match String.split_on_char ' ' info with
            | [ language ] -> open_fence := Some (language, None, [])
            | language :: file :: _ ->
                open_fence := Some (language, Some file, [])
            | [] -> open_fence := Some ("", None, [])
          else if String.starts_with ~prefix:"### " line then (
            close ();
            current := Some (3, String.sub line 4 (String.length line - 4), []))
          else if String.starts_with ~prefix:"## " line then (
            close ();
            current := Some (2, String.sub line 3 (String.length line - 3), []))
          else ())
    lines;
  close ();
  List.rev !sections

(* The codes whose section shows no program, and why: each is something the
   compiler or the server reports for a cause a short program cannot make. *)
let without_program =
  [
    "type-mismatch";
    "invalid-operator";
    "invalid-pack-word-size";
    "invalid-pack-element-size";
    "unsupported-zero-extension";
    "parameter-expansion-error";
    "compile-error";
    "deprecated-intrinsic";
    "deprecated-feature";
    "simplified-vector-suffix";
    "introduced-array-copy";
    "ill-formed-jasminpath";
    "compiler-warning";
    "internal-error";
    "analysis-failed";
    "nesting-too-deep";
    "constant-time-check-stopped";
    "file-too-large";
    "unreadable-project-file";
  ]

let x86_64 = Option.get (Jide_jasmin.Adapter.arch_of_string "x86-64")
let linux = Option.get (Jide_jasmin.Adapter.call_conv_of_string "linux")

(* The codes a program makes the server emit: the diagnostics of the entry
   file and of the files it requires, and its warnings. The files named in
   the fences are what a [require] reads. *)
let emitted ~libraries entry =
  let resolve path = List.assoc_opt (Filename.basename path) libraries in
  let result =
    Jide_jasmin.Adapter.check ~resolve x86_64 linux ~file:"/docs/example.jazz"
      ~text:entry ~idirs:[]
  in
  let names diagnostics =
    List.filter_map Jide_lang.Diagnostic.code_name diagnostics
  in
  names result.Jide_jasmin.Adapter.diagnostics
  @ List.concat_map
      (fun (required : Jide_jasmin.Adapter.required) ->
        names required.diagnostics)
      result.required
  @ List.map
      (fun (warning : Jide_jasmin.Warnings.t) -> Code.name warning.code)
      result.warnings

(* The codes the constant-time checkers emit for a program, as the server
   runs them after the program types. *)
let constant_time_codes ~libraries entry =
  let resolve path = List.assoc_opt (Filename.basename path) libraries in
  match
    Jide_jasmin.Constant_time.check ~resolve x86_64 linux
      ~file:"/docs/example.jazz" ~text:entry ~idirs:[] ~doit:false
  with
  | Jide_jasmin.Constant_time.Checked { findings; _ } ->
      List.filter_map
        (fun (finding : Jide_jasmin.Constant_time.finding) ->
          Jide_lang.Diagnostic.code_name finding.diagnostic)
        findings
  | Not_typed | Not_annotated -> []

(* The project is read as a file on disk, because a path is only looked for
   when it names one: the directory is one that does not exist. *)
let project_codes text =
  let loaded =
    Jide_engine.Project.parse ~path:"/docs/example/jasmin.json" text
  in
  List.map
    (fun (problem : Jide_engine.Project.problem) -> Code.name problem.code)
    loaded.Jide_engine.Project.problems

let () =
  let page = read "../../docs/diagnostics.md" in
  let sections = sections_of page in
  let headings =
    List.filter_map
      (fun section -> if section.level = 3 then Some section.title else None)
      sections
  in
  let names = List.map Code.name Code.all in
  List.iter
    (fun name ->
      let count = List.length (List.filter (String.equal name) headings) in
      check
        (Printf.sprintf "%s has one heading in docs/diagnostics.md, has %d" name
           count)
        (count = 1))
    names;
  List.iter
    (fun heading ->
      check
        (Printf.sprintf "the heading %S at the level of the codes is a code"
           heading)
        (List.mem heading names))
    headings;
  List.iter
    (fun name ->
      check
        (Printf.sprintf "%s: the list of codes without a program names a code"
           name)
        (List.mem name names))
    without_program;
  List.iter
    (fun section ->
      if section.level = 3 && List.mem section.title names then
        let name = section.title in
        let code = Option.get (Code.of_name name) in
        if List.mem name without_program then
          check
            (Printf.sprintf "%s: its section shows no program, as it says" name)
            (section.fences = [])
        else
          match section.fences with
          | [] ->
              check
                (Printf.sprintf "%s: its section shows a program" name)
                false
          | fences -> (
              let libraries =
                List.filter_map
                  (fun fence ->
                    match fence.file with
                    | Some file when fence.language = "jasmin" ->
                        Some (file, fence.text)
                    | _ -> None)
                  fences
              in
              let entries =
                List.filter (fun fence -> fence.file = None) fences
              in
              match entries with
              | [ entry ] ->
                  let got =
                    match Code.stage code with
                    | Code.Project -> project_codes entry.text
                    | Code.Constant_time ->
                        constant_time_codes ~libraries entry.text
                    | _ -> emitted ~libraries entry.text
                  in
                  check
                    (Printf.sprintf
                       "%s: its program makes the server emit it, got [%s]" name
                       (String.concat ", " got))
                    (List.mem name got);
                  if Code.stage code = Code.Constant_time then
                    check
                      (Printf.sprintf
                         "%s: its program makes the checkers emit nothing \
                          else, got [%s]"
                         name (String.concat ", " got))
                      (List.for_all (String.equal name) got)
              | other ->
                  check
                    (Printf.sprintf
                       "%s: one program without a file name, got %d" name
                       (List.length other))
                    false))
    sections;
  if !failures > 0 then (
    Printf.printf "%d documentation test(s) failed\n" !failures;
    exit 1)
  else print_endline "all documentation tests passed"
