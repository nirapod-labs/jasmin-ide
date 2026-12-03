(* Diagnostics moved from one text to the next. Each case names the edit, the
   spans before it and the spans expected after it. *)

let failures = ref 0

let check name condition =
  if not condition then (
    incr failures;
    Printf.printf "FAIL %s\n%!" name)

let diagnostic ?(message = "finding") start_byte end_byte =
  Jide_lang.Diagnostic.make ~severity:Jide_lang.Diagnostic.Error
    (Jide_lang.Span.make ~start_byte ~end_byte)
    message

let spans list =
  List.map
    (fun (d : Jide_lang.Diagnostic.t) ->
      (d.span.Jide_lang.Span.start_byte, d.span.Jide_lang.Span.end_byte))
    list

let moved ~before ~after list =
  spans (Jide_controller.Carry.diagnostics ~before ~after list)

let show list =
  String.concat "; "
    (List.map (fun (start, stop) -> Printf.sprintf "%d-%d" start stop) list)

let check_spans name actual expected =
  if actual <> expected then (
    incr failures;
    Printf.printf "FAIL %s (expected [%s], got [%s])\n%!" name (show expected)
      (show actual))

(*            0123456789012345678 *)
let text = "let key = table[i];"

(* [key] is bytes 4-7 and [table] bytes 10-15. *)
let key = diagnostic 4 7
let table = diagnostic 10 15

let test_equal_texts () =
  let list = [ key; table ] in
  check "equal texts: the list itself comes back"
    (Jide_controller.Carry.diagnostics ~before:text ~after:text list == list);
  check_spans "equal texts: no span moves"
    (moved ~before:text ~after:text list)
    [ (4, 7); (10, 15) ]

let test_insertion_before () =
  let after = "// note\n" ^ text in
  check_spans "insertion before: every span moves by the length inserted"
    (moved ~before:text ~after [ key; table ])
    [ (12, 15); (18, 23) ]

let test_insertion_after () =
  let after = text ^ "\nlet other = 1;" in
  check_spans "insertion after: every span keeps its place"
    (moved ~before:text ~after [ key; table ])
    [ (4, 7); (10, 15) ]

let test_insertion_between () =
  (* "let key =  table[i];": one space before [table]. *)
  let after = "let key =  table[i];" in
  check_spans "insertion between: the first stays, the second moves by one"
    (moved ~before:text ~after [ key; table ])
    [ (4, 7); (11, 16) ]

let test_insertion_inside () =
  let after = "let kXey = table[i];" in
  check_spans "insertion inside a span: that span is dropped"
    (moved ~before:text ~after [ key; table ])
    [ (11, 16) ]

let test_insertion_at_the_end_of_a_span () =
  (* "let keyz = ...": the edit starts at byte 7, the end of [key], which is
     excluded, so [key] is untouched. *)
  let after = "let keyz = table[i];" in
  check_spans "insertion just after a span: the span keeps its place"
    (moved ~before:text ~after [ key; table ])
    [ (4, 7); (11, 16) ]

let test_insertion_at_the_start_of_a_span () =
  (* "let Zkey = ...": the edit ends at byte 4, the start of [key], so [key]
     moves with the text after the edit. *)
  let after = "let Zkey = table[i];" in
  check_spans "insertion just before a span: the span moves"
    (moved ~before:text ~after [ key; table ])
    [ (5, 8); (11, 16) ]

let test_deletion () =
  let before = "// note\n" ^ text in
  check_spans "deletion before: every span moves back"
    (moved ~before ~after:text [ diagnostic 12 15; diagnostic 18 23 ])
    [ (4, 7); (10, 15) ];
  check_spans "deletion of a span's bytes: that span is dropped"
    (moved ~before:text ~after:"let  = table[i];" [ key; table ])
    [ (7, 12) ];
  check_spans "deletion after: every span keeps its place"
    (moved ~before:text ~after:"let key = table" [ key; table ])
    [ (4, 7); (10, 15) ]

let test_replacement_inside () =
  (* [i] becomes [j]: one byte replaced at 16, same length. *)
  let index = diagnostic 16 17 in
  check_spans "replacement of a span's bytes: that span is dropped"
    (moved ~before:text ~after:"let key = table[j];" [ key; table; index ])
    [ (4, 7); (10, 15) ]

let test_zero_width () =
  (* A zero-width span sits between two bytes. At the start of an insertion
     it is before the edit and keeps its place; one at the end of a deletion
     is after it and moves back. *)
  let at_nine = diagnostic 9 9 in
  check_spans "zero width at an insertion: kept in place"
    (moved ~before:text ~after:"let key =X table[i];" [ at_nine ])
    [ (9, 9) ];
  check_spans "zero width at the end of a deletion: moved back"
    (moved ~before:text ~after:"let key  table[i];" [ at_nine ])
    [ (8, 8) ];
  let at_zero = diagnostic 0 0 in
  check_spans "zero width at the start of the text: kept"
    (moved ~before:text ~after:("// note\n" ^ text) [ at_zero ])
    [ (0, 0) ]

let test_empty_texts () =
  check_spans "from empty: a zero-width span at 0 is kept"
    (moved ~before:"" ~after:text [ diagnostic 0 0 ])
    [ (0, 0) ];
  check_spans "to empty: a span over the text is dropped"
    (moved ~before:text ~after:"" [ key ])
    [];
  check_spans "to empty: a zero-width span at the end moves to 0"
    (moved ~before:text ~after:"" [ diagnostic 19 19 ])
    [ (0, 0) ];
  check_spans "empty to empty: nothing changes"
    (moved ~before:"" ~after:"" [ diagnostic 0 0 ])
    [ (0, 0) ]

let test_whole_replacement () =
  check_spans "whole replacement: every span is dropped"
    (moved ~before:text ~after:"fn f() {}" [ key; table ])
    []

let test_order_and_fields () =
  let first = diagnostic ~message:"first" 10 15
  and second = diagnostic ~message:"second" 4 7 in
  let result =
    Jide_controller.Carry.diagnostics ~before:text ~after:("\n" ^ text)
      [ first; second ]
  in
  check "order: the list keeps its order"
    (List.map (fun (d : Jide_lang.Diagnostic.t) -> d.message) result
    = [ "first"; "second" ]);
  check "fields: a moved diagnostic keeps everything but its span"
    (match result with
    | moved :: _ ->
        { moved with span = first.span } = first
        && moved.span = Jide_lang.Span.make ~start_byte:11 ~end_byte:16
    | [] -> false)

let () =
  test_equal_texts ();
  test_insertion_before ();
  test_insertion_after ();
  test_insertion_between ();
  test_insertion_inside ();
  test_insertion_at_the_end_of_a_span ();
  test_insertion_at_the_start_of_a_span ();
  test_deletion ();
  test_replacement_inside ();
  test_zero_width ();
  test_empty_texts ();
  test_whole_replacement ();
  test_order_and_fields ();
  if !failures = 0 then print_endline "all carry tests passed"
  else (
    Printf.printf "%d carry test(s) failed\n" !failures;
    exit 1)
