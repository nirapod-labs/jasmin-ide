(* Tests for the places a diagnostic points at besides its own: the earlier
   declaration a duplicate names, in the same file and in another one. *)

module Diagnostic = Jide_lang.Diagnostic
module Code = Jide_lang.Code

let failures = ref 0

let check name condition =
  if not condition then (
    incr failures;
    Printf.printf "FAIL %s\n%!" name)

let x86_64 = Option.get (Jide_jasmin.Adapter.arch_of_string "x86-64")
let linux = Option.get (Jide_jasmin.Adapter.call_conv_of_string "linux")

let run ?resolve ~file text =
  Jide_jasmin.Adapter.check ?resolve x86_64 linux ~file ~text ~idirs:[]

let span ~start_byte ~end_byte = Jide_lang.Span.make ~start_byte ~end_byte

let describe (related : Diagnostic.related) =
  match related.place with
  | Diagnostic.Here span ->
      Printf.sprintf "here %d-%d %S" span.Jide_lang.Span.start_byte
        span.Jide_lang.Span.end_byte related.message
  | Diagnostic.Elsewhere { uri; start; stop } ->
      Printf.sprintf "%s %d:%d-%d:%d %S" uri start.Jide_lang.Position.line
        start.Jide_lang.Position.character stop.Jide_lang.Position.line
        stop.Jide_lang.Position.character related.message

let with_code code (diagnostics : Diagnostic.t list) =
  List.filter (fun (d : Diagnostic.t) -> d.code = Some code) diagnostics

let one name = function
  | [ value ] -> Some value
  | other ->
      check (Printf.sprintf "%s: one, got %d" name (List.length other)) false;
      None

(* The compiler writes the place of the first function in the message of the
   second, and the diagnostic carries it as a related place of the same
   file, in the bytes of the text. *)
let test_function_same_file () =
  let text = "fn g() { }\nfn g() { }\n" in
  let result = run ~file:"/p/a.jazz" text in
  match
    one "function" (with_code Code.duplicate_function result.diagnostics)
  with
  | None -> ()
  | Some diagnostic -> (
      match diagnostic.related with
      | [ { place = Diagnostic.Here here; message } ] ->
          check "function: the place is the first function"
            (here = span ~start_byte:0 ~end_byte:10);
          check "function: the message" (message = "first declared here")
      | other ->
          check
            ("function: one related place in this file, got ["
            ^ String.concat "; " (List.map describe other)
            ^ "]")
            false)

let test_alias_same_file () =
  let text = "type a = u64;\ntype a = u32;\n" in
  let result = run ~file:"/p/a.jazz" text in
  match one "alias" (with_code Code.duplicate_alias result.diagnostics) with
  | None -> ()
  | Some diagnostic -> (
      match diagnostic.related with
      | [ { place = Diagnostic.Here here; message } ] ->
          check "alias: the place is the first alias's name"
            (String.sub text here.start_byte (here.end_byte - here.start_byte)
            = "a");
          check "alias: the message" (message = "first declared here")
      | _ -> check "alias: one related place in this file" false)

let find text sub =
  let n = String.length sub in
  let rec at index =
    if index + n > String.length text then raise Not_found
    else if String.equal (String.sub text index n) sub then index
    else at (index + 1)
  in
  at 0

let test_variable_same_file () =
  let text =
    "export fn f() -> reg u64 {\n\
    \  reg u64 x;\n\
    \  reg u64 x;\n\
    \  x = 1;\n\
    \  return x;\n\
     }\n"
  in
  let result = run ~file:"/p/a.jazz" text in
  let warnings =
    List.filter
      (fun (w : Jide_jasmin.Warnings.t) -> w.code = Code.duplicate_variable)
      result.warnings
  in
  match one "variable" warnings with
  | None -> ()
  | Some warning -> (
      match warning.related with
      | [ { place = Diagnostic.Here here; message } ] ->
          check "variable: the place is the first declaration"
            (String.sub text here.start_byte (here.end_byte - here.start_byte)
            = "x");
          check "variable: it is the one on the first line of the function"
            (here.start_byte = find text "reg u64 x;" + String.length "reg u64 ");
          check "variable: the message" (message = "first declared here")
      | _ -> check "variable: one related place in this file" false)

(* A temporary directory with the files given, removed at the end. *)
let with_files files f =
  let directory =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "jide-related-%d-%d" (Unix.getpid ()) (Random.bits ()))
  in
  Unix.mkdir directory 0o700;
  List.iter
    (fun (name, text) ->
      let channel = open_out_bin (Filename.concat directory name) in
      output_string channel text;
      close_out channel)
    files;
  Fun.protect
    ~finally:(fun () ->
      List.iter
        (fun (name, _) -> Sys.remove (Filename.concat directory name))
        files;
      Sys.rmdir directory)
    (fun () -> f directory)

(* The first function is in a file the document requires. The diagnostic is in
   the document and its related place is in the other file, written in that
   file's own positions and under that file's uri. *)
let test_function_other_file () =
  with_files
    [
      ("lib.jinc", "\nfn g() { }\n");
      ("main.jazz", "require \"lib.jinc\"\nfn g() { }\n");
    ]
    (fun directory ->
      let main = Filename.concat directory "main.jazz" in
      let text = "require \"lib.jinc\"\nfn g() { }\n" in
      let result = run ~file:main text in
      match
        one "other file" (with_code Code.duplicate_function result.diagnostics)
      with
      | None -> ()
      | Some diagnostic -> (
          match diagnostic.related with
          | [ { place = Diagnostic.Elsewhere { uri; start; stop }; message } ]
            ->
              check "other file: the uri is the required file's"
                (uri
                = Jide_lang.Uri.to_string
                    (Jide_lang.Uri.of_path
                       (Filename.concat directory "lib.jinc")));
              check "other file: the function is on the second line"
                (start.Jide_lang.Position.line = 1
                && start.Jide_lang.Position.character = 0
                && stop.Jide_lang.Position.line = 1
                && stop.Jide_lang.Position.character = 10);
              check "other file: the message" (message = "first declared here")
          | other ->
              check
                ("other file: one related place, in the other file, got ["
                ^ String.concat "; " (List.map describe other)
                ^ "]")
                false))

(* The positions are the protocol's, in UTF-16 units of the other file's own
   text, so a character that is two bytes long does not move them. *)
let test_other_file_columns_are_utf16 () =
  with_files
    [
      ("lib.jinc", "/* \u{00e9} */ fn g() { }\n");
      ("main.jazz", "require \"lib.jinc\"\nfn g() { }\n");
    ]
    (fun directory ->
      let main = Filename.concat directory "main.jazz" in
      let result = run ~file:main "require \"lib.jinc\"\nfn g() { }\n" in
      match with_code Code.duplicate_function result.diagnostics with
      | [ { related = [ { place = Diagnostic.Elsewhere { stop; _ }; _ } ]; _ } ]
        ->
          check "utf-16: the end of the first function is the column 10"
            (stop.Jide_lang.Position.character = 18)
      | _ -> check "utf-16: one diagnostic with one place elsewhere" false)

(* The error is in the required file and the first declaration is in the
   document: the related place of a required file's diagnostic is in the
   document, under the document's uri. *)
let test_function_in_required_file () =
  with_files
    [
      ("lib.jinc", "fn g() { }\n");
      ("main.jazz", "fn g() { }\nrequire \"lib.jinc\"\n");
    ]
    (fun directory ->
      let main = Filename.concat directory "main.jazz" in
      let result = run ~file:main "fn g() { }\nrequire \"lib.jinc\"\n" in
      match result.required with
      | [ entry ] -> (
          match with_code Code.duplicate_function entry.diagnostics with
          | [
           {
             related = [ { place = Diagnostic.Elsewhere { uri; start; _ }; _ } ];
             _;
           };
          ] ->
              check "required: the uri is the document's"
                (uri = Jide_lang.Uri.to_string (Jide_lang.Uri.of_path main));
              check "required: the function is on the first line"
                (start.Jide_lang.Position.line = 0)
          | _ ->
              check "required: one diagnostic pointing into the document" false)
      | _ -> check "required: one file with an error" false)

(* A first declaration in a file that cannot be read has no place to point
   at, so the diagnostic is kept and carries no related place. *)
let test_unreadable_other_file () =
  let message =
    "The function g is already declared at \"/nowhere/lib.jinc\", line 1 (0-10)"
  in
  let related resolve =
    Jide_jasmin.Check.related_of ~resolve ~file:"/p/main.jazz" ~text:"x"
      Code.duplicate_function message
  in
  check "unreadable: a file that cannot be read leaves no place"
    (related (fun _ -> None) = []);
  check "unreadable: a file that can be read is pointed at"
    (List.length (related (fun _ -> Some "fn g() { }\n")) = 1);
  check "unreadable: a message of another code names no place"
    (Jide_jasmin.Check.related_of
       ~resolve:(fun _ -> Some "fn g() { }\n")
       ~file:"/p/main.jazz" ~text:"x" Code.unknown_function message
    = [])

(* A diagnostic with no earlier place, and a message that merely quotes a
   place, get nothing. *)
let test_no_place () =
  let result =
    run ~file:"/p/a.jazz"
      "export fn f() -> reg u64 {\n  reg u64 x;\n  x = y;\n  return x;\n}\n"
  in
  check "none: an unknown variable has no related place"
    (List.for_all (fun (d : Diagnostic.t) -> d.related = []) result.diagnostics)

let test_places () =
  let places = Jide_jasmin.Locate.places in
  check "places: none in plain text" (places "unknown variable: `x'" = []);
  check "places: one on a line"
    (places "is already declared at \"/a/b.jazz\", line 3 (4-9)"
    = [
        {
          Jide_jasmin.Locate.file = "/a/b.jazz";
          line = 3;
          start_column = 4;
          last_line = 3;
          end_column = 9;
        };
      ]);
  check "places: a single column ends where it starts"
    (places "at \"f\", line 3 (4)"
    = [
        {
          Jide_jasmin.Locate.file = "f";
          line = 3;
          start_column = 4;
          last_line = 3;
          end_column = 4;
        };
      ]);
  check "places: two lines"
    (places "at \"f\", line 3 (4) to line 5 (6)"
    = [
        {
          Jide_jasmin.Locate.file = "f";
          line = 3;
          start_column = 4;
          last_line = 5;
          end_column = 6;
        };
      ]);
  check "places: more than one, in order"
    (List.map
       (fun (p : Jide_jasmin.Locate.place) -> p.file)
       (places "a \"x\", line 1 (0-1) and \"y\", line 2 (0-1)")
    = [ "x"; "y" ]);
  check "places: a quoted name that is no place is not one"
    (places "unknown primitive: \"NOP\"" = []);
  check "places: a place that is cut short is not one"
    (places "at \"f\", line 3 (4" = [])

(* The compiler's place of an item starts where the previous token ended, so
   the blanks and the comments before the item are not part of the place. *)
let test_place_starts_at_the_declaration () =
  let place line start last_line end_column =
    {
      Jide_jasmin.Locate.file = "f";
      line;
      start_column = start;
      last_line;
      end_column;
    }
  in
  let text = "// one\n/* two\n three */\n\n  fn g() { }\n" in
  let span = Jide_jasmin.Check.bytes_of_place text (place 1 0 5 12) in
  check "place: comments and blanks are skipped"
    (String.sub text span.Jide_lang.Span.start_byte 2 = "fn");
  check "place: the end is the compiler's"
    (span.Jide_lang.Span.end_byte = find text "fn g() { }" + 10);
  let bare = "fn g() { }\n" in
  check "place: a place that starts on the declaration is not moved"
    ((Jide_jasmin.Check.bytes_of_place bare (place 1 0 1 10))
       .Jide_lang.Span.start_byte = 0);
  let only_comment = "// just this\n" in
  check "place: a place that is all comment is kept as it is"
    ((Jide_jasmin.Check.bytes_of_place only_comment (place 1 0 1 12))
       .Jide_lang.Span.start_byte = 0)

let () =
  Random.self_init ();
  test_place_starts_at_the_declaration ();
  test_places ();
  test_function_same_file ();
  test_alias_same_file ();
  test_variable_same_file ();
  test_function_other_file ();
  test_other_file_columns_are_utf16 ();
  test_function_in_required_file ();
  test_unreadable_other_file ();
  test_no_place ();
  if !failures > 0 then (
    Printf.printf "%d related test(s) failed\n" !failures;
    exit 1)
  else print_endline "all related tests passed"
