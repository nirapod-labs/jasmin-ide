(* Tests for the recovering parse.

   The style is the one the adapter tests use: a list of named checks, each
   one a predicate over a value, and an exit status that is non-zero when any
   of them fails. *)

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

let parse text = Jide_jasmin.Parse.parse ~name:"probe.jazz" text

(** The diagnostic the compiler itself produces on these bytes, which the
    recovering parse must keep as its first. *)
let compiler_diagnostic text =
  match
    Jasmin.Parseio.parse_program ~name:"probe.jazz"
      (Jasmin.Utils.IO.input_string text)
  with
  | _ -> None
  | exception exn ->
      Some (Jide_jasmin.Error.to_diagnostic (Jide_jasmin.Error.of_exn exn))

let first_diagnostic parsed =
  match Jide_jasmin.Parse.diagnostics parsed with
  | first :: _ -> Some first
  | [] -> None

let same_span (a : Jide_lang.Diagnostic.t) (b : Jide_lang.Diagnostic.t) =
  a.span.Jide_lang.Span.start_byte = b.span.Jide_lang.Span.start_byte
  && a.span.Jide_lang.Span.end_byte = b.span.Jide_lang.Span.end_byte

let item_names parsed =
  List.filter_map
    (fun (item : Jasmin.Syntax.pitem Jasmin.Location.located) ->
      match Jasmin.Location.unloc item with
      | Jasmin.Syntax.PFundef definition ->
          Some (Jasmin.Location.unloc definition.Jasmin.Syntax.pdf_name)
      | Jasmin.Syntax.PParam parameter ->
          Some (Jasmin.Location.unloc parameter.Jasmin.Syntax.ppa_name)
      | Jasmin.Syntax.PTypeAlias (name, _, _)
      | Jasmin.Syntax.PNamespace (name, _) ->
          Some (Jasmin.Location.unloc name)
      | Jasmin.Syntax.PGlobal global ->
          Some (Jasmin.Location.unloc global.Jasmin.Syntax.pgd_name)
      | Jasmin.Syntax.Pexec _ | Jasmin.Syntax.Prequire _ -> None)
    (Jide_jasmin.Parse.items parsed)

let dropped_names parsed =
  List.filter_map
    (function Jide_jasmin.Recover.Dropped { name; _ } -> name)
    (Jide_jasmin.Parse.dropped parsed)

(** The bytes every item of the tree covers, so a test can pin where an item
    starts and ends rather than only that it is there. *)
let item_spans parsed =
  List.map
    (fun (item : Jasmin.Syntax.pitem Jasmin.Location.located) ->
      let location = Jasmin.Location.loc item in
      (location.Jasmin.Location.loc_bchar, location.Jasmin.Location.loc_echar))
    (Jide_jasmin.Parse.items parsed)

(** Every name the tree declares, namespaces walked into, so a test can say a
    name is nowhere in the tree rather than only at its top level. *)
let rec names_of_item (item : Jasmin.Syntax.pitem Jasmin.Location.located) =
  match Jasmin.Location.unloc item with
  | Jasmin.Syntax.PFundef definition ->
      [ Jasmin.Location.unloc definition.Jasmin.Syntax.pdf_name ]
  | Jasmin.Syntax.PParam parameter ->
      [ Jasmin.Location.unloc parameter.Jasmin.Syntax.ppa_name ]
  | Jasmin.Syntax.PTypeAlias (name, _, _) -> [ Jasmin.Location.unloc name ]
  | Jasmin.Syntax.PNamespace (name, inner) ->
      Jasmin.Location.unloc name :: List.concat_map names_of_item inner
  | Jasmin.Syntax.PGlobal global ->
      [ Jasmin.Location.unloc global.Jasmin.Syntax.pgd_name ]
  | Jasmin.Syntax.Pexec _ | Jasmin.Syntax.Prequire _ -> []

let all_names parsed =
  List.concat_map names_of_item (Jide_jasmin.Parse.items parsed)

let ends parsed =
  List.map
    (fun (item : Jasmin.Syntax.pitem Jasmin.Location.located) ->
      item.Jasmin.Location.pl_loc.Jasmin.Location.loc_echar)
    (Jide_jasmin.Parse.items parsed)

let counters parsed = Jide_jasmin.Parse.counters parsed
let recoveries parsed = (counters parsed).Jide_jasmin.Recover.recoveries
let item_restarts parsed = (counters parsed).Jide_jasmin.Recover.item_restarts

let statement_restarts parsed =
  (counters parsed).Jide_jasmin.Recover.statement_restarts

let brace_restarts parsed = (counters parsed).Jide_jasmin.Recover.brace_restarts

(** The offset [needle] begins at, or -1. *)
let index_of haystack needle =
  let n = String.length haystack and m = String.length needle in
  let rec loop index =
    if m = 0 then 0
    else if index + m > n then -1
    else if String.sub haystack index m = needle then index
    else loop (index + 1)
  in
  loop 0

(** True when the diagnostic list has one found by [stage]. *)
let reports parsed stage =
  List.exists
    (fun (diagnostic : Jide_lang.Diagnostic.t) ->
      Jide_lang.Diagnostic.stage diagnostic = Some stage)
    (Jide_jasmin.Parse.diagnostics parsed)

(** True when the first diagnostic the recovering parse reports is the one
    the compiler reports on the same bytes. *)
let keeps_the_compilers_error text parsed =
  match (compiler_diagnostic text, first_diagnostic parsed) with
  | Some expected, Some actual ->
      same_span expected actual && expected.message = actual.message
  | _ -> false

let valid =
  {|fn first(reg u32 a) -> reg u32 {
  reg u32 b;
  b = a;
  return b;
}

fn second(reg u32 a) -> reg u32 {
  reg u32 c;
  c = a;
  return c;
}
|}

(* The five faults the recovery spike injected, on one base file. Each is a
   single damaged byte or line, so the first diagnostic is the compiler's own
   on exactly these bytes. *)
let base =
  {|fn first(reg u32 a) -> reg u32 {
  reg u32 b;
  b = a;
  return b;
}

fn second(reg u32 a) -> reg u32 {
  reg u32 c;
  c = a;
  return c;
}
|}

let with_broken_header =
  {|fn first(reg u32 a -> reg u32 {
  reg u32 b;
  return b;
}

fn second(reg u32 a) -> reg u32 {
  return a;
}
|}

let first_item_broken =
  {|fn first(reg u32 a -> reg u32 {
  reg u32 b;
  b = a;
  return b;
}

fn second(reg u32 a) -> reg u32 {
  reg u32 c;
  c = a;
  return c;
}

fn third(reg u32 a) -> reg u32 {
  return a;
}
|}

let missing_rbrace =
  {|fn first(reg u32 a) -> reg u32 {
  reg u32 b;
  b = a;
  return b;

fn second(reg u32 a) -> reg u32 {
  return a;
}
|}

let missing_semicolon =
  {|fn first(reg u32 a) -> reg u32 {
  reg u32 b;
  b = a
  return b;
}

fn second(reg u32 a) -> reg u32 {
  return a;
}
|}

let missing_fn =
  {|fn first(reg u32 a) -> reg u32 {
  return a;
}

second(reg u32 a) -> reg u32 {
  return a;
}

fn third(reg u32 a) -> reg u32 {
  return a;
}
|}

(* The two remaining mutations the recovery spike injected: an unmatched
   right parenthesis inserted inside a body, and a call cut where its
   arguments begin. *)
let inserted_rparen =
  {|fn first(reg u32 a) -> reg u32 {
  reg u32 b;
  b = a);
  return b;
}

fn second(reg u32 a) -> reg u32 {
  return a;
}
|}

let truncated_call =
  {|fn first(reg u32 a) -> reg u32 {
  reg u32 b;
  b = foo(a
  return b;
}

fn second(reg u32 a) -> reg u32 {
  return a;
}
|}

let test_valid () =
  let parsed = parse valid in
  check "valid: no diagnostics" (Jide_jasmin.Parse.diagnostics parsed = []);
  check "valid: nothing dropped" (Jide_jasmin.Parse.dropped parsed = []);
  check "valid: two items" (List.length (Jide_jasmin.Parse.items parsed) = 2);
  check "valid: the items keep their names"
    (item_names parsed = [ "first"; "second" ]);
  check "valid: no restart" (recoveries parsed = 0)

(* The compiler's own error is the first diagnostic, on its location and its
   message, for every fault, and every diagnostic after it is the stub of an
   item recovery could not keep: recovery rewrites bytes or skips them, it
   does not invent errors. *)
let test_first_error_is_the_compilers () =
  let cases =
    [
      ("delete rbrace", missing_rbrace);
      ("delete semicolon", missing_semicolon);
      ("insert rparen", inserted_rparen);
      ("truncate call", truncated_call);
      ("delete fn", missing_fn);
      ("broken header", with_broken_header);
    ]
  in
  List.iter
    (fun (label, text) ->
      let parsed = parse text in
      match (compiler_diagnostic text, first_diagnostic parsed) with
      | Some expected, Some actual ->
          check (label ^ ": same span") (same_span expected actual);
          check (label ^ ": same message") (expected.message = actual.message);
          check (label ^ ": same code")
            (expected.code = actual.code
            && Jide_lang.Diagnostic.stage expected = Some Jide_lang.Code.Parse);
          check
            (label ^ ": one diagnostic per dropped item, and the first")
            (List.length (Jide_jasmin.Parse.diagnostics parsed)
            = 1 + List.length (Jide_jasmin.Parse.dropped parsed));
          check
            (label ^ ": every later diagnostic is a dropped stub")
            (match Jide_jasmin.Parse.diagnostics parsed with
            | [] -> false
            | _ :: rest ->
                List.for_all
                  (fun (diagnostic : Jide_lang.Diagnostic.t) ->
                    contains diagnostic.message "could not be parsed")
                  rest)
      | Some _, None -> check (label ^ ": a diagnostic survives recovery") false
      | None, _ -> check (label ^ ": the fixture does not parse") false)
    cases

(* Two broken items in one file. The compiler reports the first and stops, so
   without a diagnostic per stub the second is absent from the tree and from
   the diagnostics at once, and the editor shows one hole where there are two.
   Every stub is reported at its own span, in source order. *)
let two_broken_items =
  {|fn broken1(reg u32 a -> reg u32 {
  return a;
}

fn ok(reg u32 a) -> reg u32 {
  return a;
}

fn broken2(reg u32 a -> reg u32 {
  return a;
}
|}

let test_every_dropped_item_is_reported () =
  let parsed = parse two_broken_items in
  check "two holes: the whole item between them survives"
    (item_names parsed = [ "ok" ]);
  check "two holes: both broken items are stubbed"
    (dropped_names parsed = [ "broken1"; "broken2" ]);
  let dropped = Jide_jasmin.Parse.diagnostics parsed in
  check "two holes: the compiler's error, then one per stub"
    (List.length dropped = 3);
  check "two holes: the stubs are reported at the tokens they stopped on"
    (match dropped with
    | _ :: rest ->
        List.map
          (fun (diagnostic : Jide_lang.Diagnostic.t) ->
            diagnostic.span.Jide_lang.Span.start_byte)
          rest
        = List.map
            (function
              | Jide_jasmin.Recover.Dropped { at; _ } ->
                  at.Jide_lang.Span.start_byte)
            (Jide_jasmin.Parse.dropped parsed)
    | [] -> false);
  check "two holes: each names the item it stands for"
    (match dropped with
    | _ :: rest ->
        List.for_all2
          (fun (diagnostic : Jide_lang.Diagnostic.t) name ->
            contains diagnostic.message ("`" ^ name ^ "'"))
          rest [ "broken1"; "broken2" ]
    | [] -> false)

(* The same broken item written twice. The two holes are distinct items even
   though they read the same, so each has its own stub at its own bytes: one
   stub for two holes would leave the second item in neither the tree nor
   the diagnostics. *)
let test_same_broken_item_twice () =
  let twice =
    "fn bad(reg u32 a -> reg u32 {\n\
    \  return a;\n\
     }\n\
     fn bad(reg u32 a -> reg u32 {\n\
    \  return a;\n\
     }\n"
  in
  let parsed = parse twice in
  check "twice: each hole has its own stub"
    (List.length (Jide_jasmin.Parse.dropped parsed) = 2);
  check "twice: each names the function it stands for"
    (dropped_names parsed = [ "bad"; "bad" ]);
  check "twice: the stubs are in source order and do not overlap"
    (match Jide_jasmin.Parse.dropped parsed with
    | [
     Jide_jasmin.Recover.Dropped { span = first; _ };
     Jide_jasmin.Recover.Dropped { span = second; _ };
    ] ->
        first.Jide_lang.Span.start_byte < second.Jide_lang.Span.start_byte
        && first.Jide_lang.Span.end_byte <= second.Jide_lang.Span.start_byte
    | _ -> false);
  check "twice: the compiler's error and one marker per hole"
    (List.length (Jide_jasmin.Parse.diagnostics parsed) = 3);
  check "twice: both markers are stub diagnostics"
    (match Jide_jasmin.Parse.diagnostics parsed with
    | _ :: rest ->
        List.length rest = 2
        && List.for_all
             (fun (diagnostic : Jide_lang.Diagnostic.t) ->
               contains diagnostic.message "could not be parsed")
             rest
    | [] -> false)

let test_later_items_survive () =
  let parsed = parse first_item_broken in
  check "later items: both later items are in the tree"
    (List.length (Jide_jasmin.Parse.items parsed) = 2);
  check "later items: their names" (item_names parsed = [ "second"; "third" ]);
  check "later items: the broken one is stubbed"
    (dropped_names parsed = [ "first" ]);
  check "later items: the stub is an item stub"
    (List.exists
       (function
         | Jide_jasmin.Recover.Dropped { kind; _ } ->
             kind = Jide_jasmin.Recover.Function)
       (Jide_jasmin.Parse.dropped parsed));
  check "later items: the checkpoint restart did the work"
    (item_restarts parsed >= 1)

let test_missing_rbrace () =
  let parsed = parse missing_rbrace in
  (* The block that was never closed is closed by a virtual brace, which is
     the one repair that loses nothing: both functions stay in the tree and
     no byte of the file is rewritten. *)
  check "missing rbrace: both items are in the tree"
    (item_names parsed = [ "first"; "second" ]);
  check "missing rbrace: nothing is dropped"
    (Jide_jasmin.Parse.dropped parsed = []);
  check "missing rbrace: a virtual brace did the work"
    (brace_restarts parsed >= 1)

let test_missing_semicolon () =
  let parsed = parse missing_semicolon in
  check "missing semicolon: both items are in the tree"
    (item_names parsed = [ "first"; "second" ]);
  check "missing semicolon: nothing is dropped"
    (Jide_jasmin.Parse.dropped parsed = []);
  check "missing semicolon: a statement checkpoint did the work"
    (statement_restarts parsed >= 1);
  check "missing semicolon: the repaired body is reported"
    (List.length (Jide_jasmin.Parse.recovered parsed) >= 1)

let test_missing_fn () =
  let parsed = parse missing_fn in
  check "missing fn: the items around the broken one are in the tree"
    (item_names parsed = [ "first"; "third" ]);
  check "missing fn: the broken item is stubbed with its name"
    (dropped_names parsed = [ "second" ]);
  check "missing fn: an item restart did the work, without a byte rewrite"
    (item_restarts parsed >= 1);
  (* The item after the broken one begins where the broken one ends: the end
     of the [}] that closes [second]'s body, which is the byte before the
     blank line and the keyword [fn third]. *)
  check "missing fn: the item after the broken one begins where it ends"
    (match item_spans parsed with
    | [ _; (start, _) ] -> start = index_of missing_fn "fn third" - 2
    | _ -> false)

(* A fault inside a body keeps the function it is in: the statement is
   dropped, the rest of the body and the item after it are not. *)
let test_statement_faults () =
  List.iter
    (fun (label, text) ->
      let parsed = parse text in
      check
        (label ^ ": both functions are in the tree")
        (item_names parsed = [ "first"; "second" ]);
      check
        (label ^ ": nothing is dropped")
        (Jide_jasmin.Parse.dropped parsed = []);
      check
        (label ^ ": a statement checkpoint did the work")
        (statement_restarts parsed >= 1 && item_restarts parsed = 0))
    [ ("insert rparen", inserted_rparen); ("truncate call", truncated_call) ]

(* The restart sets name token kinds: a name token starts a statement
   whatever the name is. Structural equality would accept only the empty
   name written into the set, which is exactly what a name-level comparison
   against the grammar cannot see. *)
let test_token_matching () =
  check "tokens: a name starts a statement"
    (Jide_jasmin.Scan.statement_start (Jasmin.Parser.NID "anything"));
  check "tokens: the empty name does too"
    (Jide_jasmin.Scan.statement_start (Jasmin.Parser.NID ""));
  List.iter
    (fun token ->
      check "tokens: the statement set accepts its members"
        (Jide_jasmin.Scan.statement_start token))
    Jide_jasmin.Scan.statement_tokens;
  List.iter
    (fun token ->
      check "tokens: the item set accepts its members"
        (Jide_jasmin.Scan.item_start token))
    Jide_jasmin.Scan.item_tokens;
  check "tokens: a token outside the statement set is not a start"
    (not (Jide_jasmin.Scan.statement_start Jasmin.Parser.RETURN));
  check "tokens: a token outside the item set is not a start"
    (not (Jide_jasmin.Scan.item_start Jasmin.Parser.RETURN));
  check "tokens: the statement set has no duplicates"
    (List.length (List.sort_uniq compare Jide_jasmin.Scan.statement_tokens)
    = List.length Jide_jasmin.Scan.statement_tokens);
  check "tokens: the item set has no duplicates"
    (List.length (List.sort_uniq compare Jide_jasmin.Scan.item_tokens)
    = List.length Jide_jasmin.Scan.item_tokens)

(* The stub keeps the bytes of the item it stands for, so an outline can
   place it and the typing loop can tell which diagnostics fall inside
   recovered text. *)
let test_stub_span () =
  match Jide_jasmin.Parse.dropped (parse first_item_broken) with
  | [ Jide_jasmin.Recover.Dropped { name; span; _ } ] ->
      check "stub: the name" (name = Some "first");
      check "stub: it begins at the broken item"
        (span.Jide_lang.Span.start_byte = 0);
      check "stub: it ends where the next item begins"
        (span.Jide_lang.Span.end_byte > 0
        && contains
             (String.sub first_item_broken span.Jide_lang.Span.end_byte
                (String.length first_item_broken - span.end_byte))
             "fn second");
      check "stub: the recovered region is the stub's span"
        (List.exists
           (fun (recovered : Jide_lang.Span.t) -> recovered = span)
           (Jide_jasmin.Parse.recovered (parse first_item_broken)))
  | other ->
      check ("stub: one stub, got " ^ string_of_int (List.length other)) false

(* A hole is reported where the parse stopped, not on the first byte of the
   item the hole replaced. The two are the same only when the item's own
   keyword is the token that could not be shifted; a broken first item is
   otherwise reported at line 1, column 1, which is before the compiler's own
   error and is the position a reader — and anything that reads the first
   diagnostic — takes as the first error in the file.

   The text is the header of a function with its opening parenthesis written
   twice, which is a single-token fault inside the first item, so the
   compiler stops on the second parenthesis and the item it belongs to starts
   at byte zero. *)
let broken_first_header =
  "export fn test((reg u64 in) -> reg u64\n{\n  return;\n}\n"

let test_hole_is_reported_where_the_parse_stopped () =
  let text = broken_first_header in
  let parsed = parse text in
  let stopped = index_of text "((reg" + 1 in
  check "hole: the fault is at the second parenthesis" (stopped = 15);
  check "hole: the compiler stops there"
    (match compiler_diagnostic text with
    | Some diagnostic ->
        diagnostic.Jide_lang.Diagnostic.span.Jide_lang.Span.start_byte = stopped
    | None -> false);
  (* The engine sorts the diagnostics by position before it prints them, so
     the first line of a check is the minimum of this list. The marker of the
     hole and the compiler's own error now share that position; anything
     earlier would be a position the program never wrote a fault at. *)
  check "hole: the first diagnostic is the token the parse stopped at"
    (match
       List.sort Jide_lang.Diagnostic.compare
         (Jide_jasmin.Parse.diagnostics parsed)
     with
    | (first : Jide_lang.Diagnostic.t) :: _ ->
        first.span.Jide_lang.Span.start_byte = stopped
    | [] -> false);
  (* The stub still stands for the whole item, so an outline places it where
     its bytes are and typing knows what the hole took away. *)
  check "hole: the stub still covers the item's bytes"
    (match Jide_jasmin.Parse.dropped parsed with
    | [ Jide_jasmin.Recover.Dropped { span; _ } ] ->
        span.Jide_lang.Span.start_byte = 0
        && span.Jide_lang.Span.end_byte = String.length text
    | _ -> false);
  check "hole: the stub names the token it is reported at"
    (match Jide_jasmin.Parse.dropped parsed with
    | [ Jide_jasmin.Recover.Dropped { at; _ } ] ->
        at.Jide_lang.Span.start_byte = stopped
    | _ -> false)

(* The guard against grammar drift: the tokens the driver restarts at are the
   grammar's own FIRST sets, read from Menhir's inspection API. *)
module Interpreter = Jasmin.Parser.MenhirInterpreter

let first_terminal_names (nonterminal : _ Interpreter.nonterminal) =
  Interpreter.foreach_terminal_but_error
    (fun symbol acc ->
      match symbol with
      | Interpreter.X (Interpreter.T terminal) ->
          if Interpreter.first nonterminal terminal then
            Token_names.terminal_name terminal :: acc
          else acc
      | Interpreter.X (Interpreter.N _) -> acc)
    []
  |> List.sort_uniq String.compare

let driver_names tokens =
  List.sort_uniq String.compare (List.map Token_names.token_name tokens)

let test_guard_top () =
  let top = first_terminal_names Interpreter.N_top in
  let type_token = first_terminal_names Interpreter.N_ptype in
  (* A top-level item that begins with a type is a global declaration, and a
     type name cannot be told from a stray identifier, so those tokens are
     not restart points. Every other token that can start an item is. *)
  let keywords = List.filter (fun name -> not (List.mem name type_token)) top in
  check "guard: the driver's item set is the grammar's item keywords"
    (driver_names Jide_jasmin.Scan.item_tokens = keywords);
  check "guard: no restart point is a type"
    (List.for_all
       (fun name -> not (List.mem name type_token))
       (driver_names Jide_jasmin.Scan.item_tokens));
  check "guard: every token that starts an item is accounted for"
    (List.for_all
       (fun name -> List.mem name top)
       (driver_names Jide_jasmin.Scan.item_tokens))

let test_guard_statement () =
  let pinstr = first_terminal_names Interpreter.N_pinstr in
  check "guard: the driver's statement set is the grammar's"
    (driver_names Jide_jasmin.Scan.statement_tokens = pinstr)

(* A global is the one item whose first token does not name it: it begins
   with a type, and a type is also a statement and an expression. The set the
   driver searches for when the item after a hole can only be a global is the
   grammar's FIRST set for [ptype], so it is pinned like the other two. *)
let test_guard_type () =
  let ptype = first_terminal_names Interpreter.N_ptype in
  check "guard: the driver's type set is the grammar's"
    (driver_names Jide_jasmin.Scan.type_tokens = ptype)

(* The virtual brace is offered only where a statement cannot begin: the set
   is the item set with the statement set taken out. The two tests above pin
   both halves, so this one pins the difference. *)
let test_guard_item_only () =
  let statements = driver_names Jide_jasmin.Scan.statement_tokens in
  let expected =
    List.filter
      (fun name -> not (List.mem name statements))
      (driver_names Jide_jasmin.Scan.item_tokens)
  in
  check "guard: the brace set is the item set minus the statement set"
    (driver_names Jide_jasmin.Scan.item_only_tokens = expected);
  check "guard: no type begins the brace set"
    (List.for_all
       (fun name ->
         not (List.mem name (driver_names Jide_jasmin.Scan.type_tokens)))
       (driver_names Jide_jasmin.Scan.item_only_tokens))

(* A global begins with its type, so the item set cannot name it: a restart
   that walks to the next keyword item swallows the globals in between and
   they are in neither the tree nor the outline. The parser says whether an
   item really begins at a type, so the globals after a hole are kept. *)
let hole_then_globals =
  {|fn broken(reg u32 a -> reg u32 {
  reg u32 b;
  b = a;
  return b;
}

u64[1] g = { 1 };
u64[1] h = { 2 };
|}

let test_global_after_a_hole () =
  let parsed = parse hole_then_globals in
  check "global after a hole: the globals are in the tree"
    (item_names parsed = [ "g"; "h" ]);
  check "global after a hole: one stub, for the broken function"
    (dropped_names parsed = [ "broken" ]);
  check "global after a hole: an item restart found them, not a rewrite"
    (item_restarts parsed = 1);
  check "global after a hole: the compiler's error and one marker"
    (List.length (Jide_jasmin.Parse.diagnostics parsed) = 2)

(* One hole is one stub. This function lost its [fn]: the recovery restarts
   at a statement inside the body and then rewrites the rest of the item, so
   the second attempt covers bytes the item restart already reported. The
   local [r] of the broken function is not a global declaration, and the hole
   must not be reported twice for it — one syntax error, one or few
   diagnostics. *)
let fn_less_item =
  {|fn zero() -> reg u8 {
  reg u8 r;
  return r;
}

inline
 one() -> reg u8 {
  reg u8 r;
  #[inline] r = test(-42);
  return r;
}
|}

(* Two holes are two stubs, whatever lies between them. Neither broken
   function parses, so both lie before the same fence, the end of the buffer;
   the keyword [fn] of the second begins an item and nothing else, so the
   second is stubbed on its own, and a comment between the two changes
   nothing. (An earlier driver merged the two reports when a comment stood
   between them; this pins that it no longer does.) *)
let two_holes =
  {|fn broken(reg u32 x -> reg u32 {
  return x;
}

fn broken2(reg u32 y -> reg u32 {
  return y;
}
|}

let two_holes_with_a_comment =
  {|fn broken(reg u32 x -> reg u32 {
  return x;
}

// a comment between the two holes
fn broken2(reg u32 y -> reg u32 {
  return y;
}
|}

let test_two_holes () =
  check "two holes: a blank line between them keeps two stubs"
    (dropped_names (parse two_holes) = [ "broken"; "broken2" ]);
  check "two holes: a comment between them keeps two stubs"
    (dropped_names (parse two_holes_with_a_comment) = [ "broken"; "broken2" ])

let test_one_hole_one_stub () =
  let parsed = parse fn_less_item in
  check "one hole: one stub" (List.length (Jide_jasmin.Parse.dropped parsed) = 1);
  check "one hole: no global is invented out of a body statement"
    (not
       (List.exists
          (function
            | Jide_jasmin.Recover.Dropped { kind; _ } ->
                kind = Jide_jasmin.Recover.Global)
          (Jide_jasmin.Parse.dropped parsed)));
  check "one hole: the compiler's error and one marker"
    (List.length (Jide_jasmin.Parse.diagnostics parsed) = 2)

(* A buffer over the policy's byte ceiling is refused with one diagnostic of
   its own kind: a refusal by policy is not a syntax error, and no consumer
   should offer a syntax fix for it. The ceiling is read from the module so
   the test and the policy cannot drift apart. *)
let test_size_policy () =
  let text = String.make (Jide_jasmin.Scan.max_bytes + 1) ' ' in
  let parsed = parse text in
  check "size: one diagnostic"
    (List.length (Jide_jasmin.Parse.diagnostics parsed) = 1);
  check "size: nothing parsed" (Jide_jasmin.Parse.items parsed = []);
  check "size: no recovery ran" (recoveries parsed = 0);
  check "size: the code is the policy's own"
    (reports parsed Jide_lang.Code.Size);
  check "size: it is not a syntax error"
    (not (reports parsed Jide_lang.Code.Parse));
  check "size: the span points at no byte"
    (match Jide_jasmin.Parse.diagnostics parsed with
    | [ diagnostic ] ->
        diagnostic.Jide_lang.Diagnostic.span.Jide_lang.Span.start_byte = 0
        && diagnostic.Jide_lang.Diagnostic.span.Jide_lang.Span.end_byte = 0
    | _ -> false);
  check "size: the message says so"
    (match Jide_jasmin.Parse.diagnostics parsed with
    | [ diagnostic ] ->
        contains diagnostic.Jide_lang.Diagnostic.message "larger"
    | _ -> false);
  check "size: the message does not blame the tokens"
    (match Jide_jasmin.Parse.diagnostics parsed with
    | [ diagnostic ] ->
        not (contains diagnostic.Jide_lang.Diagnostic.message "tokens")
    | _ -> false)

(* The token bound admits exactly the number of tokens it names and refuses
   the next one. A buffer that fills the byte ceiling exactly is refused for
   its token count, and the message must say that rather than claim a file
   of exactly the ceiling is larger than it. *)
let test_token_cap_boundary () =
  let at_cap = parse (String.make Jide_jasmin.Scan.max_tokens '}') in
  check "tokens: the bound admits exactly its own count"
    (not (reports at_cap Jide_lang.Code.Size));
  let over = parse (String.make (Jide_jasmin.Scan.max_tokens + 1) '}') in
  check "tokens: one over the bound is refused"
    (reports over Jide_lang.Code.Size);
  let refusal =
    List.filter
      (fun (diagnostic : Jide_lang.Diagnostic.t) ->
        Jide_lang.Diagnostic.stage diagnostic = Some Jide_lang.Code.Size)
      (Jide_jasmin.Parse.diagnostics over)
  in
  check "tokens: the refusal is one diagnostic" (List.length refusal = 1);
  match refusal with
  | [ diagnostic ] ->
      check "tokens: the message names the token ceiling"
        (contains diagnostic.Jide_lang.Diagnostic.message
           (string_of_int Jide_jasmin.Scan.max_tokens));
      check "tokens: the message does not blame the size"
        (not (contains diagnostic.Jide_lang.Diagnostic.message "bytes"))
  | _ -> ()

(* A buffer that is under the byte ceiling but is one token per byte is
   refused too: the number of tokens, not the number of bytes, is what the
   work is linear in, and building two million tokens on the thread that
   answers requests costs about a second. *)
let test_token_cap () =
  let text = String.make (2 * 1024 * 1024) '}' in
  let parsed = parse text in
  check "tokens: the dense buffer is refused"
    (reports parsed Jide_lang.Code.Size);
  check "tokens: nothing parsed" (Jide_jasmin.Parse.items parsed = []);
  check "tokens: no recovery ran" (recoveries parsed = 0);
  (* A dense buffer under the cap is still handled: this is the shape that
     used to cost a second, at a hundredth of the size. *)
  let small = parse (String.make 10_000 '}') in
  check "tokens: a small dense buffer is analysed"
    (Jide_jasmin.Parse.items small = []);
  check "tokens: it is stubbed once"
    (List.length (Jide_jasmin.Parse.dropped small) = 1)

(* The compiler rejects a byte order mark at byte zero. Blanking it before
   the fast path would report the file clean while the compiler reports an
   error, so the mark is blanked by the recovery instead: the compiler's own
   error is kept and the items after the mark are still returned. *)
let test_byte_order_mark () =
  let marked = "\xef\xbb\xbf" ^ valid in
  let parsed = parse marked in
  check "bom: the compiler's error is kept"
    (keeps_the_compilers_error marked parsed);
  check "bom: and it is the only one"
    (List.length (Jide_jasmin.Parse.diagnostics parsed) = 1);
  check "bom: both items" (List.length (Jide_jasmin.Parse.items parsed) = 2);
  check "bom: the mark is reported as rewritten"
    (List.exists
       (fun (span : Jide_lang.Span.t) ->
         span.Jide_lang.Span.start_byte = 0 && span.Jide_lang.Span.end_byte = 3)
       (Jide_jasmin.Parse.recovered parsed));
  (* Blanking keeps the length, so every offset after the mark is the
     marked file's own offset: the same item ends three bytes later than it
     does without the mark, and nothing else moves. *)
  check "bom: the offsets are the marked file's own"
    (ends parsed = List.map (fun at -> at + 3) (ends (parse valid)))

let test_empty_and_comment () =
  let empty = parse "" in
  check "empty: clean" (Jide_jasmin.Parse.diagnostics empty = []);
  check "empty: no items" (Jide_jasmin.Parse.items empty = []);
  let comment = parse "// nothing here\n\n/* nor here */\n" in
  check "comment: clean" (Jide_jasmin.Parse.diagnostics comment = []);
  check "comment: no items" (Jide_jasmin.Parse.items comment = [])

(* A buffer of [count] functions, each with one repairable fault, and the
   same buffer with the faults removed. *)
let broken_functions count =
  let buffer = Buffer.create 4096 in
  for index = 0 to count - 1 do
    Buffer.add_string buffer
      (Printf.sprintf
         "#[inline]\n\
          fn f%d(reg u32 a) -> reg u32 {\n\
         \  reg u32 b;\n\
         \  b = ;\n\
         \  return a;\n\
          }\n\n"
         index)
  done;
  Buffer.contents buffer

let test_recovery_bound () =
  let text = broken_functions 100 in
  let parsed = parse text in
  check "bound: never more than fifty restarts" (recoveries parsed <= 50);
  check "bound: it stops at exactly fifty" (recoveries parsed = 50);
  (* The bound must not throw away the fifty items it already repaired: a
     file with more faults than the bound returns the prefix. *)
  check "bound: the repaired prefix is kept"
    (List.length (Jide_jasmin.Parse.items parsed) = 50);
  check "bound: with their names, in order"
    (item_names parsed = List.init 50 (fun index -> Printf.sprintf "f%d" index));
  check "bound: the unrepaired tail is stubbed"
    (match Jide_jasmin.Parse.dropped parsed with
    | [ Jide_jasmin.Recover.Dropped { kind; name; _ } ] ->
        kind = Jide_jasmin.Recover.Function && name = Some "f50"
    | other ->
        let () = Printf.printf "  (bound: %d stubs)\n%!" (List.length other) in
        false)

(* A valid file followed by a comment that is never closed: the compiler
   reports the comment at the end of the buffer, where there is no line left
   to blank, so the tokens read before it are the whole of what can be kept
   and they are a valid prefix. Returning nothing here would throw away two
   functions the user wrote and the compiler read. *)
let test_unterminated_comment_keeps_the_prefix () =
  let text = valid ^ "\n/* oops\n" in
  let parsed = parse text in
  check "comment prefix: both items are in the tree"
    (item_names parsed = [ "first"; "second" ]);
  check "comment prefix: nothing is dropped"
    (Jide_jasmin.Parse.dropped parsed = []);
  check "comment prefix: the compiler's error is kept"
    (keeps_the_compilers_error text parsed);
  check "comment prefix: no recovery was needed" (recoveries parsed = 0)

(* A function whose closing brace is missing, and nothing after it. Recovery
   closes the block with a virtual brace so the header and the body
   read so far stay in the tree; a drop here loses the file's only item. *)
let test_virtual_brace_keeps_the_function () =
  let text = "fn only(reg u32 a) -> reg u32 {\n  return a;\n" in
  let parsed = parse text in
  check "virtual brace: the function stays in the tree"
    (item_names parsed = [ "only" ]);
  check "virtual brace: nothing is dropped"
    (Jide_jasmin.Parse.dropped parsed = []);
  check "virtual brace: a brace restart did the work" (brace_restarts parsed = 1);
  check "virtual brace: no byte is rewritten"
    (Jide_jasmin.Parse.recovered parsed = []);
  (* The brace has no bytes of its own, and where it goes is a rule: it is
     written where the missing [}] would have been, at the end of the last
     token the parser shifted. The last token here is the [;] at byte 42, so
     the item ends at 43 and not at 44, the start of the next token. *)
  check "virtual brace: the item ends at the end of its last token"
    (item_spans parsed = [ (0, 43) ]);
  check "virtual brace: the compiler's error is kept"
    (keeps_the_compilers_error text parsed)

(* A block that was never closed is closed by the brace only where the token
   that follows can begin an item and can never begin a statement. [export]
   is one of those tokens: the place it can appear inside a body is a [#[]]
   group, which the attempt cannot follow, so it is a safe place to offer the
   brace. This pins both halves at once: that [export] triggers the restart,
   and that the brace lands at the end of the last token rather than at the
   start of [export], so the item after it keeps its own first byte. *)
let export_header = "fn first(reg u32 a) -> reg u32 {\n  return a;\n\n"

let export_after_header =
  "export fn second(reg u32 a) -> reg u32 {\n  return a;\n}\n"

let export_text = export_header ^ export_after_header

let test_virtual_brace_before_export () =
  let parsed = parse export_text in
  let export_at = String.length export_header in
  check "export: both functions are in the tree"
    (item_names parsed = [ "first"; "second" ]);
  check "export: nothing is dropped" (Jide_jasmin.Parse.dropped parsed = []);
  check "export: a brace restart did the work" (brace_restarts parsed = 1);
  (* The brace stands at byte 44, the end of the last token the parser
     shifted; the two newlines before [export] are trivia that the item after
     it begins at, because menhir starts the next item where the last symbol
     ended. A brace offered at [export] instead would start the second item at
     46 and place it two bytes late. *)
  let brace_at = export_at - 2 in
  check "export: the brace ends the first item at its last token"
    (item_spans parsed
    = [ (0, brace_at); (brace_at, String.length export_text - 1) ])

(* A namespace with one broken item and one whole one: the whole one parses,
   so it must reach the tree inside its namespace, and the broken one must be
   stubbed once, under its own name rather than the namespace's. *)
let namespace_with_a_broken_item =
  {|namespace N {
  fn broken(reg u32 a -> reg u32 {
    return a;
  }

  fn ok(reg u32 a) -> reg u32 {
    return a;
  }
}
|}

let test_namespace_keeps_the_whole_item () =
  let parsed = parse namespace_with_a_broken_item in
  check "namespace: one item" (List.length (Jide_jasmin.Parse.items parsed) = 1);
  check "namespace: the namespace survives with the whole function in it"
    (match Jide_jasmin.Parse.items parsed with
    | [ item ] -> (
        match Jasmin.Location.unloc item with
        | Jasmin.Syntax.PNamespace (name, inner) ->
            Jasmin.Location.unloc name = "N"
            && List.concat_map names_of_item inner = [ "ok" ]
        | _ -> false)
    | _ -> false);
  check "namespace: the broken item is stubbed under its own name"
    (dropped_names parsed = [ "broken" ]);
  check "namespace: one stub, not two"
    (List.length (Jide_jasmin.Parse.dropped parsed) = 1);
  check "namespace: the stub is a function stub"
    (match Jide_jasmin.Parse.dropped parsed with
    | [ Jide_jasmin.Recover.Dropped { kind; _ } ] ->
        kind = Jide_jasmin.Recover.Function
    | _ -> false)

(* An item after a namespace. A restart from a checkpoint inside the
   namespace at a top-level keyword reads the rest of the file as if it were
   still inside the namespace, whose closing brace the restart skipped, so
   the parser never sees the end of the block and the whole file is lost. *)
let test_namespace_and_the_items_after_it () =
  let text =
    namespace_with_a_broken_item
    ^ "\nfn after(reg u32 a) -> reg u32 {\n  return a;\n}\n"
  in
  let parsed = parse text in
  check "namespace tail: the namespace keeps its whole item"
    (match Jide_jasmin.Parse.items parsed with
    | first :: _ -> (
        match Jasmin.Location.unloc first with
        | Jasmin.Syntax.PNamespace (name, inner) ->
            Jasmin.Location.unloc name = "N"
            && List.concat_map names_of_item inner = [ "ok" ]
        | _ -> false)
    | [] -> false);
  check "namespace tail: the item after the namespace survives"
    (item_names parsed = [ "N"; "after" ]);
  check "namespace tail: the broken item is stubbed once"
    (List.length (Jide_jasmin.Parse.dropped parsed) = 1);
  (* A namespace whose only item is broken is still a namespace: it stays,
     empty, and the item after it is not taken with it. *)
  let emptied =
    parse
      "namespace N {\n\
      \  fn broken(reg u32 a -> reg u32 { return a; }\n\
       }\n\
       fn after(reg u32 a) -> reg u32 {\n\
      \  return a;\n\
       }\n"
  in
  check "namespace tail: a namespace whose only item broke stays, empty"
    (item_names emptied = [ "N"; "after" ]);
  check "namespace tail: and the broken item is stubbed under its own name"
    (match Jide_jasmin.Parse.dropped emptied with
    | [ Jide_jasmin.Recover.Dropped { kind; name; _ } ] ->
        kind = Jide_jasmin.Recover.Function && name = Some "broken"
    | _ -> false);
  (* A namespace that is dropped altogether, its header broken beyond one
     token, must not take the items after it with it either. Its items are
     whole, so they are kept, outside it. *)
  let dropped =
    parse
      "namespace N = = {\n\
      \  fn ok(reg u32 a) -> reg u32 { return a; }\n\
       }\n\
       fn after(reg u32 a) -> reg u32 {\n\
      \  return a;\n\
       }\n"
  in
  check "namespace tail: a dropped namespace leaves the rest in the tree"
    (item_names dropped = [ "ok"; "after" ]);
  check "namespace tail: the dropped namespace is stubbed under its own name"
    (match Jide_jasmin.Parse.dropped dropped with
    | [ Jide_jasmin.Recover.Dropped { kind; name; _ } ] ->
        kind = Jide_jasmin.Recover.Namespace && name = Some "N"
    | _ -> false)

(* A stub names the thing it stands for. A parameter and a global are named
   after their type, so the first name after the keyword is the wrong one. *)
let test_stub_names_the_item () =
  let stub_of text =
    match Jide_jasmin.Parse.dropped (parse text) with
    | [ Jide_jasmin.Recover.Dropped { kind; name; _ } ] -> (kind, name)
    | other ->
        (Jide_jasmin.Recover.Item, Some (string_of_int (List.length other)))
  in
  check "stub name: a parameter is named after its type"
    (stub_of
       "param Foo x = ;\n\nfn ok(reg u32 a) -> reg u32 {\n  return a;\n}\n"
    = (Jide_jasmin.Recover.Parameter, Some "x"));
  check "stub name: a global is named after its type"
    (stub_of "u32 g = ;\n\nfn ok(reg u32 a) -> reg u32 {\n  return a;\n}\n"
    = (Jide_jasmin.Recover.Global, Some "g"));
  check "stub name: a type alias"
    (stub_of "type T = ;\n\nfn ok(reg u32 a) -> reg u32 {\n  return a;\n}\n"
    = (Jide_jasmin.Recover.Type, Some "T"))

(* A stub whose header carries no name at all: it stands for a real item, it
   is reported like any other, and there is nothing for it to suppress. *)
let test_nameless_stub () =
  let text = "type ;\n\nfn ok(reg u32 a) -> reg u32 {\n  return a;\n}\n" in
  let parsed = parse text in
  check "nameless: the whole item after it survives"
    (item_names parsed = [ "ok" ]);
  check "nameless: one stub, of the item's own kind, with no name"
    (match Jide_jasmin.Parse.dropped parsed with
    | [ Jide_jasmin.Recover.Dropped { kind; name; _ } ] ->
        kind = Jide_jasmin.Recover.Type && name = None
    | _ -> false);
  check "nameless: it is still reported"
    (List.exists
       (fun (diagnostic : Jide_lang.Diagnostic.t) ->
         contains diagnostic.message "this type could not be parsed")
       (Jide_jasmin.Parse.diagnostics parsed))

(* A stub is named only from where the grammar puts the name. A header that
   lost its own name still holds identifiers, and taking one of them names the
   wrong thing: the first parameter of a function, the type alias of a global,
   the first function in a namespace. *)
let test_lost_names () =
  let ok = "\n\nfn ok(reg u32 a) -> reg u32 {\n  return a;\n}\n" in
  let stub_of text =
    match Jide_jasmin.Parse.dropped (parse text) with
    | [ Jide_jasmin.Recover.Dropped { kind; name; _ } ] -> Some (kind, name)
    | _ -> None
  in
  let message_of text =
    match
      List.find_opt
        (fun (diagnostic : Jide_lang.Diagnostic.t) ->
          contains diagnostic.message "could not be parsed")
        (Jide_jasmin.Parse.diagnostics (parse text))
    with
    | Some diagnostic -> diagnostic.Jide_lang.Diagnostic.message
    | None -> ""
  in
  let lost_function =
    "inline fn (reg u256 x, reg u256 ror8) -> reg u256 {\n  return x;\n}" ^ ok
  in
  check "lost name: a function is not named after its first parameter"
    (stub_of lost_function = Some (Jide_jasmin.Recover.Function, None));
  check "lost name: the message names no function"
    (message_of lost_function
   = "this function could not be parsed and is not in the tree");
  check "lost name: a function with no modifier either"
    (stub_of ("fn (reg u32 x) -> reg u32 {\n  return x;\n}" ^ ok)
    = Some (Jide_jasmin.Recover.Function, None));
  check "lost name: a function that kept its name is named"
    (stub_of ("fn kept(reg u32 x -> reg u32 {\n  return x;\n}" ^ ok)
    = Some (Jide_jasmin.Recover.Function, Some "kept"));
  check "lost name: a type alias is not named after its target"
    (stub_of ("type = mytype[N];" ^ ok) = Some (Jide_jasmin.Recover.Type, None));
  check "lost name: an exec is not named after a later identifier"
    (stub_of ("exec (a:b, mem);" ^ ok) = Some (Jide_jasmin.Recover.Exec, None));
  check "lost name: a namespace is not named after its first function"
    (stub_of
       ("namespace = {\n  fn inner(reg u32 a) -> reg u32 { return a; }\n}" ^ ok)
    = Some (Jide_jasmin.Recover.Namespace, None));
  check "lost name: a parameter with one identifier before the = is unnamed"
    (stub_of ("param mytype = ;" ^ ok)
    = Some (Jide_jasmin.Recover.Parameter, None));
  check "lost name: a global with one identifier before the = is unnamed"
    (stub_of ("mytype = ;" ^ ok) = Some (Jide_jasmin.Recover.Item, None));
  check "lost name: an item says what it is when it has no kind"
    (contains (message_of ("mytype = ;" ^ ok)) "an item could not be parsed")

(* No two stubs may stand for the same bytes: a consumer that lists them
   would show the same broken item twice. *)
let test_stubs_do_not_overlap () =
  let spans =
    List.map
      (function Jide_jasmin.Recover.Dropped { span; _ } -> span)
      (Jide_jasmin.Parse.dropped (parse namespace_with_a_broken_item))
  in
  let disjoint (a : Jide_lang.Span.t) (b : Jide_lang.Span.t) =
    a.Jide_lang.Span.end_byte <= b.Jide_lang.Span.start_byte
    || b.Jide_lang.Span.end_byte <= a.Jide_lang.Span.start_byte
  in
  let rec no_overlap = function
    | [] -> true
    | span :: others -> List.for_all (disjoint span) others && no_overlap others
  in
  check "stubs: no two stand for the same bytes" (no_overlap spans)

(* The worst input found in review: a function written inside a string the
   user never closed. The compiler never tokenises those bytes, so nothing
   the user wrote is a function there, and the tree must not gain one. *)
let unterminated_string_multiline =
  valid
  ^ "\nrequire \"oops\nfn phantom(reg u32 z) -> reg u32 {\n  return z;\n}\n"

let test_no_function_from_a_string () =
  let parsed = parse unterminated_string_multiline in
  check "string: only the two items that are really there"
    (item_names parsed = [ "first"; "second" ]);
  check "string: the name inside the string is nowhere in the tree"
    (not (List.mem "phantom" (all_names parsed)));
  check "string: the compiler's error is kept"
    (keeps_the_compilers_error unterminated_string_multiline parsed);
  (* The same, one line long, and with a single stray quote: every shape of a
     half-typed string. *)
  List.iter
    (fun (label, text) ->
      let parsed = parse text in
      check
        (label ^ ": no phantom function")
        (not (List.mem "phantom" (all_names parsed)));
      check
        (label ^ ": the two real items survive")
        (item_names parsed = [ "first"; "second" ]))
    [
      ("one line", valid ^ "\nrequire \"phantom\n");
      ("stray quote", valid ^ "\n\"\nfn phantom(reg u32 z) -> reg u32 {\n}\n");
    ]

(* Bytes the scanner rewrote are bytes the compiler never read, so they are
   reported like the ones the driver rewrote: a typing diagnostic inside them
   is a consequence of the broken text, not of the program. *)
let test_blanked_bytes_are_reported () =
  let text = valid ^ "\n@@@garbage@@@\n" in
  let parsed = parse text in
  let at = index_of text "@@@garbage@@@" in
  check "blanked: both items survive" (item_names parsed = [ "first"; "second" ]);
  check "blanked: the compiler's error is kept"
    (keeps_the_compilers_error text parsed);
  check "blanked: the rewritten line is reported"
    (at >= 0
    && List.exists
         (fun (span : Jide_lang.Span.t) ->
           span.Jide_lang.Span.start_byte <= at
           && span.Jide_lang.Span.end_byte > at)
         (Jide_jasmin.Parse.recovered parsed))

(* An item that reaches the tree through an item restart is placed where its
   bytes are, not at the start of the buffer: an outline that lists it points
   at it, and {!Jide_jasmin.Parse.items_with_stubs} can order it. The two
   items abut, as they do in a clean parse: the compiler places an item at
   the end of the token before it, not at the item's own keyword, so the test
   pins the layout rule rather than an offset inside the item's leading
   whitespace. *)
let test_restarted_items_keep_their_place () =
  let parsed = parse first_item_broken in
  let places =
    List.map
      (fun (item : Jasmin.Syntax.pitem Jasmin.Location.located) ->
        ( item.Jasmin.Location.pl_loc.Jasmin.Location.loc_bchar,
          item.Jasmin.Location.pl_loc.Jasmin.Location.loc_echar ))
      (Jide_jasmin.Parse.items parsed)
  in
  let stub_end =
    match Jide_jasmin.Parse.dropped parsed with
    | [ Jide_jasmin.Recover.Dropped { span; _ } ] ->
        span.Jide_lang.Span.end_byte
    | _ -> -1
  in
  check "place: the first kept item begins where the stub ends"
    (match places with (start, _) :: _ -> start = stub_end | [] -> false);
  check "place: every kept item begins where the one before it ends"
    (let rec contiguous = function
       | (_, stop) :: ((start, _) :: _ as rest) ->
           stop = start && contiguous rest
       | _ -> true
     in
     contiguous places);
  check "place: every kept item contains its own keyword"
    (List.for_all2
       (fun (start, stop) keyword ->
         let at = index_of first_item_broken keyword in
         at >= 0 && start <= at && at < stop)
       places
       [ "fn second"; "fn third" ])

(* A restart resumes the parser at the first token after the hole, and the
   position it resumes at is the driver's to choose. The rule is the
   compiler's own and needs no tuning: an item begins where the last token
   before it ends, which is where a parse that was never interrupted puts it.
   Two shapes pin it, because the item the restart produces is reached by two
   different routes — a checkpoint taken at the item before the hole when the
   hole is in the middle of a file, and the start state when the first item
   is the broken one — and a position taken from either the checkpoint or the
   item's own keyword moves an item the fault never touched.

   The reference is the same text parsed with no fault at all, so the test
   asks for the compiler's answer rather than for a number that would have to
   be maintained. Each replacement below keeps the length of the text, so the
   surviving items sit at the same bytes in both parses. *)

let three_functions =
  {|fn first(reg u32 a) -> reg u32 {
  return a;
}

fn second(reg u32 a) -> reg u32 {
  return a;
}

fn third(reg u32 a) -> reg u32 {
  return a;
}
|}

(** The item's name and the bytes it covers, in source order. *)
let outline parsed =
  List.map2
    (fun name (item : Jasmin.Syntax.pitem Jasmin.Location.located) ->
      ( name,
        item.Jasmin.Location.pl_loc.Jasmin.Location.loc_bchar,
        item.Jasmin.Location.pl_loc.Jasmin.Location.loc_echar ))
    (item_names parsed)
    (Jide_jasmin.Parse.items parsed)

(** [replace_nth text needle replacement n] is [text] with its [n]th (from
    zero) [needle] replaced. The replacement must be as long as the needle,
    so that no byte after it moves and the two texts share their offsets. *)
let replace_nth text ~needle ~replacement n =
  let length = String.length text in
  let rec find from n =
    let at = index_of (String.sub text from (length - from)) needle in
    if at < 0 then -1
    else if n <= 0 then from + at
    else find (from + at + String.length needle) (n - 1)
  in
  let at = find 0 n in
  if at < 0 || String.length needle <> String.length replacement then text
  else
    String.sub text 0 at ^ replacement
    ^ String.sub text
        (at + String.length needle)
        (length - at - String.length needle)

let test_restart_position () =
  let clean = outline (parse three_functions) in
  let without name = List.filter (fun (kept, _, _) -> kept <> name) clean in
  let broken_middle =
    replace_nth three_functions ~needle:"->" ~replacement:"==" 1
  in
  check "restart: the fault in the middle breaks only the item it sits in"
    (item_names (parse broken_middle) = [ "first"; "third" ]);
  (* The items that begin at or after the hole are compared below, and the one
     before it on its own: the position a restart moves is the one the item
     after the hole begins at, while the item before it takes its end from its
     own last token, so the move must leave that end where a parse that was
     never interrupted puts it. *)
  let entries_from byte entries =
    List.filter (fun (_, start, _) -> start >= byte) entries
  in
  let hole_start =
    match Jide_jasmin.Parse.dropped (parse broken_middle) with
    | [ Jide_jasmin.Recover.Dropped { span; _ } ] ->
        span.Jide_lang.Span.start_byte
    | _ -> -1
  in
  check "restart: the items after a hole in the middle keep their place"
    (entries_from hole_start (outline (parse broken_middle))
    = entries_from hole_start (without "second"));
  let end_of name entries =
    List.filter_map
      (fun (kept, _, stop) -> if kept = name then Some stop else None)
      entries
  in
  check "restart: the item before a hole in the middle keeps its end"
    (end_of "first" (outline (parse broken_middle)) = end_of "first" clean);
  let broken_first =
    replace_nth three_functions ~needle:"->" ~replacement:"==" 0
  in
  check "restart: a broken first item breaks only itself"
    (item_names (parse broken_first) = [ "second"; "third" ]);
  check "restart: the item after a broken first item keeps its place"
    (outline (parse broken_first) = without "first");
  (* And the hole ends where the item that follows it begins, so no item the
     fault did not touch sits inside a region the typing loop keeps quiet. *)
  List.iter
    (fun (label, text) ->
      let parsed = parse text in
      let stub =
        match Jide_jasmin.Parse.dropped parsed with
        | [ Jide_jasmin.Recover.Dropped { span; _ } ] -> span
        | _ -> Jide_lang.Span.make ~start_byte:(-1) ~end_byte:(-2)
      in
      check
        (label ^ ": the first kept item begins where the stub ends")
        (match
           List.find_opt
             (fun (_, start, _) -> start >= stub.Jide_lang.Span.start_byte)
             (outline parsed)
         with
        | Some (_, start, _) ->
            start = stub.Jide_lang.Span.end_byte
            && stub.Jide_lang.Span.start_byte < stub.Jide_lang.Span.end_byte
        | None -> false))
    [ ("middle", broken_middle); ("first", broken_first) ]

(* The stub is not a [Syntax.pitem] because that type is the compiler's, so
   the item stream a consumer walks is the merge of the kept items and the
   stubs, in source order. *)
let test_stubs_are_in_the_item_stream () =
  let parsed = parse first_item_broken in
  let stream = Jide_jasmin.Parse.items_with_stubs parsed in
  check "stream: the stub and the kept items together"
    (List.length stream
    = List.length (Jide_jasmin.Parse.dropped parsed)
      + List.length (Jide_jasmin.Parse.items parsed));
  (match stream with
  | Jide_jasmin.Parse.Stub (Jide_jasmin.Recover.Dropped { name; _ }) :: rest ->
      check "stream: the stub comes first, where its bytes are"
        (name = Some "first");
      check "stream: the kept items follow in source order"
        (List.filter_map
           (function
             | Jide_jasmin.Parse.Kept
                 (item : Jasmin.Syntax.pitem Jasmin.Location.located) -> (
                 match Jasmin.Location.unloc item with
                 | Jasmin.Syntax.PFundef definition ->
                     Some
                       (Jasmin.Location.unloc definition.Jasmin.Syntax.pdf_name)
                 | _ -> None)
             | _ -> None)
           rest
        = [ "second"; "third" ])
  | _ -> check "stream: the stub is first" false);
  check "stream: a tree with no faults has no stub"
    (List.for_all
       (function Jide_jasmin.Parse.Kept _ -> true | _ -> false)
       (Jide_jasmin.Parse.items_with_stubs (parse valid)))

(* The fence. A broken item ends at the first token after it from which a
   whole item parses, so no repair of it can swallow an item the fault did not
   touch, whatever the fault did to the braces in between. Each case below
   is checked against the same text parsed with no fault at all: the items
   after the hole keep the compiler's own extents. *)
let four_functions =
  {|fn first(reg u32 a) -> reg u32 {
  return a;
}

inline fn second(reg u32 a) -> reg u32 {
  return a;
}

fn third(reg u32 a) -> reg u32 {
  return a;
}

u32[2] g = { 1, 2 };
|}

let entries_after byte parsed =
  List.filter (fun (_, start, _) -> start >= byte) (outline parsed)

let test_fence () =
  let clean = outline (parse four_functions) in
  let after_first = List.filter (fun (name, _, _) -> name <> "first") clean in
  (* The [}] that closes [first] written as [;]: the body stays open, and
     [inline] can begin a declaration in it, so the parser reads it and fails
     only at [fn]. The fence is at [inline], before the failure. *)
  let open_body =
    replace_nth four_functions ~needle:"}\n\ninline" ~replacement:";\n\ninline"
      0
  in
  let parsed = parse open_body in
  check "fence: an open body keeps every item after it"
    (entries_after 1 parsed
    |> List.filter (fun (name, _, _) -> name <> "first")
    = after_first);
  check "fence: the item whose first token the body read keeps it"
    (List.exists
       (fun (item : Jasmin.Syntax.pitem Jasmin.Location.located) ->
         match Jasmin.Location.unloc item with
         | Jasmin.Syntax.PFundef definition ->
             Jasmin.Location.unloc definition.Jasmin.Syntax.pdf_name = "second"
             && definition.Jasmin.Syntax.pdf_cc = Some `Inline
         | _ -> false)
       (Jide_jasmin.Parse.items parsed));
  (* A [{] deleted inside [first]: from there on the text has one brace
     fewer, so no depth read off the text in front of the hole is right. *)
  let missing_open =
    replace_nth four_functions ~needle:"u32 {\n  return a;\n}\n\ninline"
      ~replacement:"u32  \n  return a;\n}\n\ninline" 0
  in
  check "fence: a lost brace before the hole moves no item after it"
    (List.filter
       (fun (name, _, _) -> name <> "first")
       (outline (parse missing_open))
    = after_first);
  (* A declaration with an initialiser inside a broken body reads like a
     global once its storage class is skipped. It is not one: no item ends
     with [reg], so a type after it never begins an item. *)
  let body_declaration =
    "fn broken(reg u64 a -> reg u64 {\n\
    \  reg u64 x = 0;\n\
    \  return x;\n\
     }\n\
     u64 g = 1;\n"
  in
  let parsed = parse body_declaration in
  check "fence: a local with an initialiser is not a global"
    (item_names parsed = [ "g" ] && dropped_names parsed = [ "broken" ]);
  (* And a global after a body that lost its [}]: the body is closed at the
     fence by a virtual brace and both items stay. *)
  let unclosed_then_global =
    "fn f(reg u64 a) -> reg u64 {\n  return a;\n\nu64 g = 1;\n"
  in
  let parsed = parse unclosed_then_global in
  check "fence: a global after an unclosed body is found"
    (item_names parsed = [ "f"; "g" ] && Jide_jasmin.Parse.dropped parsed = [])

(* A namespace is the one item that holds items, so where it closes decides
   what the items after it are called. *)
let test_namespace_fence () =
  let text =
    "namespace N {\n\
    \  fn f(reg u32 a) -> reg u32 { return a; }\n\
     }\n\
     fn after(reg u32 a) -> reg u32 { return a; }\n"
  in
  let names parsed =
    List.concat_map
      (fun (item : Jasmin.Syntax.pitem Jasmin.Location.located) ->
        match Jasmin.Location.unloc item with
        | Jasmin.Syntax.PNamespace (name, inner) ->
            let name = Jasmin.Location.unloc name in
            ("namespace " ^ name)
            :: List.map
                 (fun inner -> name ^ "::" ^ inner)
                 (List.concat_map names_of_item inner)
        | _ -> names_of_item item)
      (Jide_jasmin.Parse.items parsed)
  in
  let clean = names (parse text) in
  (* The namespace's [}] written as [;]. Deleting the [;] would leave
     [after] inside the namespace; writing [}] for it leaves the parser at
     the depth the rest of the file closes, which is the repair taken. *)
  let semicolon =
    replace_nth text ~needle:"}\nfn after" ~replacement:";\nfn after" 0
  in
  check
    "namespace fence: a [;] for the namespace's [}] keeps the item after it \
     outside"
    (names (parse semicolon) = clean);
  (* The namespace's [{] deleted: its function parses on its own, but the
     braces after it say it lies inside a block, so it is the namespace's. *)
  let no_brace = replace_nth text ~needle:"N {" ~replacement:"N  " 0 in
  check "namespace fence: a header without its brace keeps its items inside"
    (names (parse no_brace) = clean);
  (* The keyword deleted: the name and the brace are there. *)
  let no_keyword =
    replace_nth text ~needle:"namespace" ~replacement:"         " 0
  in
  check "namespace fence: a header without its keyword keeps its items inside"
    (names (parse no_keyword) = clean);
  (* A [}] written twice closes the enclosing namespace one block early; the
     items after it parse at the top level, and only the namespace's own [}]
     at the end is left with nothing to close. The second [}] of the pair is
     the one taken out, and the items keep the namespace they are in. *)
  let nested =
    "namespace B {\n\
    \  namespace C { u32 x = 2; }\n\
    \  namespace C { u16 x = 3; }\n\
     }\n"
  in
  let doubled = replace_nth nested ~needle:"2; }\n" ~replacement:"2; }}" 0 in
  check "namespace fence: a [}] written twice keeps the items after it inside"
    (names (parse doubled) = names (parse nested)
    && Jide_jasmin.Parse.dropped (parse doubled) = [])

let test_no_exception_escapes () =
  let hostile =
    [
      "fn \x00 f( {\n";
      String.concat "" [ "fn f() { "; String.make 2000 '{'; " }" ];
      "namespace N { namespace M { fn f( ";
      "\xff\xfe\xfd";
      {|require "unterminated|};
    ]
  in
  List.iter
    (fun text ->
      match parse text with
      | parsed ->
          check "hostile: a parse always answers"
            (List.length (Jide_jasmin.Parse.diagnostics parsed) >= 1)
      | exception _ -> check "hostile: nothing escapes" false)
    hostile

let () =
  test_valid ();
  test_first_error_is_the_compilers ();
  test_every_dropped_item_is_reported ();
  test_same_broken_item_twice ();
  test_later_items_survive ();
  test_missing_rbrace ();
  test_missing_semicolon ();
  test_missing_fn ();
  test_statement_faults ();
  test_token_matching ();
  test_stub_span ();
  test_hole_is_reported_where_the_parse_stopped ();
  test_guard_top ();
  test_guard_statement ();
  test_guard_type ();
  test_guard_item_only ();
  test_global_after_a_hole ();
  test_one_hole_one_stub ();
  test_two_holes ();
  test_size_policy ();
  test_token_cap ();
  test_token_cap_boundary ();
  test_byte_order_mark ();
  test_empty_and_comment ();
  test_recovery_bound ();
  test_unterminated_comment_keeps_the_prefix ();
  test_virtual_brace_keeps_the_function ();
  test_virtual_brace_before_export ();
  test_namespace_keeps_the_whole_item ();
  test_namespace_and_the_items_after_it ();
  test_stub_names_the_item ();
  test_nameless_stub ();
  test_lost_names ();
  test_stubs_do_not_overlap ();
  test_no_function_from_a_string ();
  test_blanked_bytes_are_reported ();
  test_restarted_items_keep_their_place ();
  test_restart_position ();
  test_stubs_are_in_the_item_stream ();
  test_fence ();
  test_namespace_fence ();
  test_no_exception_escapes ();
  if !failures = 0 then print_endline "all recovery tests passed"
  else (
    Printf.printf "%d recovery test(s) failed\n" !failures;
    exit 1)
