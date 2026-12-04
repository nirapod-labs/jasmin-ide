(* The constant-time check against what jasmin-ct 2026.09.0 reports for the
   same programs. Each expected place is the line and column range jasmin-ct
   prints for that program, so a test fails when the check would put the error
   somewhere jasmin-ct does not. *)

module Ct = Jide_jasmin.Constant_time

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

let index_of haystack needle =
  let n = String.length haystack and m = String.length needle in
  let rec loop index =
    if index + m > n then invalid_arg ("index_of: " ^ needle)
    else if String.sub haystack index m = needle then index
    else loop (index + 1)
  in
  loop 0

let directory =
  let path = Filename.temp_file "jide-ct" "" in
  Sys.remove path;
  Sys.mkdir path 0o700;
  path

let in_directory name = Filename.concat directory name

let write name text =
  let path = in_directory name in
  Out_channel.with_open_bin path (fun channel ->
      Out_channel.output_string channel text);
  path

let run ?resolve ?(doit = false) ?(file = "probe.jazz") text =
  Ct.check ?resolve Jide_jasmin.Arch.X86_64 Jide_jasmin.Arch.Linux
    ~file:(in_directory file) ~text ~idirs:[] ~doit

(* The place jasmin-ct prints for a span: the 1-based line and the 0-based
   byte column of each end. *)
let place text (span : Jide_lang.Span.t) =
  let at offset =
    let line = ref 1 and start = ref 0 in
    for index = 0 to offset - 1 do
      if text.[index] = '\n' then (
        incr line;
        start := index + 1)
    done;
    (!line, offset - !start)
  in
  let line, column = at span.start_byte in
  let end_line, end_column = at span.end_byte in
  (line, column, end_line, end_column)

let checkers_are name outcome expected =
  match outcome with
  | Ct.Checked { checkers; _ } -> check name (checkers = expected)
  | Ct.Not_typed | Ct.Not_annotated -> check name false

let passes name outcome expected =
  match outcome with
  | Ct.Checked { checkers; findings } ->
      check (name ^ ": the checkers that ran") (checkers = expected);
      check (name ^ ": no finding") (findings = [])
  | Ct.Not_typed | Ct.Not_annotated -> check (name ^ ": checked") false

(* The one finding of a run, when there is exactly one. *)
let only_finding outcome =
  match outcome with
  | Ct.Checked { findings = [ finding ]; _ } -> Some finding
  | _ -> None

let has_code (finding : Ct.finding) code =
  finding.diagnostic.Jide_lang.Diagnostic.code = Some code

let lookup_with signature =
  Printf.sprintf
    {|#[ct = "public × public → public"]
fn index(reg u64 i, reg u64 n) -> reg u64 {
  reg u64 r = i;
  if (i >= n) { r = 0; }
  return r;
}

#[ct = "%s"]
export fn lookup(reg u64 key, reg u64 n) -> reg u64 {
  reg u64 j = index(key, n);
  return j;
}
|}
    signature

let leaking_lookup = lookup_with "secret × public → secret"

let test_ct_failure () =
  let path = write "lookup.jazz" leaking_lookup in
  let outcome = run ~file:"lookup.jazz" leaking_lookup in
  checkers_are "ct failure: only the ct checker runs" outcome [ Ct.Ct ];
  match only_finding outcome with
  | None -> check "ct failure: one finding" false
  | Some finding ->
      let diagnostic = finding.diagnostic in
      let key = index_of leaking_lookup "index(key" + String.length "index(" in
      check "ct failure: the checker is ct" (finding.checker = Ct.Ct);
      check "ct failure: the code is not-constant-time"
        (has_code finding Jide_lang.Code.not_constant_time);
      check "ct failure: the source is jasmin-ct"
        (diagnostic.source = "jasmin-ct");
      check "ct failure: the file is the program's" (finding.file = Some path);
      check "ct failure: the span is the argument key"
        (diagnostic.span.start_byte = key
        && diagnostic.span.end_byte = key + String.length "key");
      check "ct failure: line 10, columns 20 to 23, as jasmin-ct says"
        (place leaking_lookup diagnostic.span = (10, 20, 10, 23));
      check "ct failure: jasmin-ct's message"
        (diagnostic.message = "key has type secret it needs to be public")

let test_ct_pass () =
  passes "ct pass" (run (lookup_with "public × public → public")) [ Ct.Ct ]

let leak_transient =
  {|#[sct = "transient → ()"]
fn leak(reg u64 x) {
  x = [x];
}
|}

let test_sct_failure () =
  let outcome = run leak_transient in
  checkers_are "sct failure: the ct checker reads the sct signature too" outcome
    [ Ct.Ct; Ct.Sct ];
  match only_finding outcome with
  | None -> check "sct failure: one finding" false
  | Some finding ->
      check "sct failure: the checker is sct" (finding.checker = Ct.Sct);
      check "sct failure: the code is not-speculative-constant-time"
        (has_code finding Jide_lang.Code.not_speculative_constant_time);
      check "sct failure: the source is jasmin-ct"
        (finding.diagnostic.source = "jasmin-ct");
      check "sct failure: line 3, columns 2 to 10, as jasmin-ct says"
        (place leak_transient finding.diagnostic.span = (3, 2, 3, 10));
      check "sct failure: jasmin-ct's message"
        (finding.diagnostic.message
       = "x has type #transient but should be at most #public")

let test_sct_pass () =
  passes "sct pass"
    (run
       {|#[sct = "secret → secret"]
export fn keep(reg u64 a) -> reg u64 {
  return a;
}
|})
    [ Ct.Ct; Ct.Sct ]

let test_both_annotations () =
  passes "both on one function"
    (run
       {|#[ct = "secret → secret", sct = "secret → secret"]
export fn keep(reg u64 a) -> reg u64 {
  return a;
}
|})
    [ Ct.Ct; Ct.Sct ];
  let text =
    {|#[ct = "secret → secret"]
export fn keep(reg u64 a) -> reg u64 {
  return a;
}

#[sct = "transient → ()"]
export fn leak(reg u64 x) {
  x = [x];
}
|}
  in
  let outcome = run text in
  checkers_are "both on two functions: both checkers run" outcome
    [ Ct.Ct; Ct.Sct ];
  match only_finding outcome with
  | None -> check "both on two functions: one finding" false
  | Some finding ->
      check "both on two functions: the finding is the sct checker's"
        (finding.checker = Ct.Sct
        && has_code finding Jide_lang.Code.not_speculative_constant_time);
      check "both on two functions: line 8, columns 2 to 10"
        (place text finding.diagnostic.span = (8, 2, 8, 10))

let test_not_annotated () =
  check "no signature: not annotated"
    (run
       {|export fn bare(reg u64 a) -> reg u64 {
  reg u64 b = [a];
  return b;
}
|}
    = Ct.Not_annotated);
  check "a signature only on a function that is not exported: not annotated"
    (run
       {|#[ct = "secret → secret"]
fn inner(reg u64 a) -> reg u64 {
  return a;
}

export fn bare(reg u64 a) -> reg u64 {
  a = inner(a);
  return a;
}
|}
    = Ct.Not_annotated)

let test_not_typed () =
  check "a type error: not typed"
    (run
       {|#[ct = "secret → secret"]
export fn keep(reg u64 a) -> reg u64 {
  reg bool b;
  b = a;
  return a;
}
|}
    = Ct.Not_typed);
  check "a syntax error: not typed"
    (run
       {|#[ct = "secret → secret"]
export fn keep(reg u64 a -> reg u64 {
  return a;
}
|}
    = Ct.Not_typed)

let test_export_not_fully_annotated () =
  let text =
    {|#[ct = "secret → secret"]
export fn keep(reg u64 a) -> reg u64 {
  return a;
}

export fn bare(reg u64 a) -> reg u64 {
  return a;
}
|}
  in
  match only_finding (run text) with
  | None -> check "export not annotated: one finding" false
  | Some finding ->
      check "export not annotated: the code is not-constant-time"
        (has_code finding Jide_lang.Code.not_constant_time);
      check "export not annotated: jasmin-ct's message"
        (contains finding.diagnostic.message
           "export functions should be fully annotated, missing some security \
            annotations on result types.");
      check "export not annotated: line 4 (1) to line 8 (1), as jasmin-ct says"
        (place text finding.diagnostic.span = (4, 1, 8, 1))

let library_with signature =
  Printf.sprintf
    {|#[ct = "public × public → public"]
fn index(reg u64 i, reg u64 n) -> reg u64 {
  reg u64 r = i;
  if (i >= n) { r = 0; }
  return r;
}

#[ct = "%s"]
fn lookup_in(reg u64 key, reg u64 n) -> reg u64 {
  reg u64 j = index(key, n);
  return j;
}
|}
    signature

let requiring_library =
  {|require "lib.jinc"

#[ct = "public × public → public"]
export fn lookup(reg u64 key, reg u64 n) -> reg u64 {
  reg u64 j = lookup_in(key, n);
  return j;
}
|}

let serving text path =
  if Filename.basename path = "lib.jinc" then Some text else None

let test_finding_in_required_file () =
  let library = library_with "secret × public → secret" in
  let outcome =
    run ~resolve:(serving library) ~file:"served.jazz" requiring_library
  in
  match only_finding outcome with
  | None -> check "required file: one finding" false
  | Some finding ->
      check "required file: the finding names the required file"
        (finding.file = Some (in_directory "lib.jinc"));
      check "required file: the span is key in the required file"
        (place library finding.diagnostic.span = (10, 20, 10, 23))

let test_open_buffer_is_checked () =
  let on_disk = library_with "public × public → public" in
  let in_buffer = library_with "secret × public → secret" in
  let _library = write "lib.jinc" on_disk in
  let _main = write "main.jazz" requiring_library in
  passes "buffer: the file on disk passes"
    (run ~file:"main.jazz" requiring_library)
    [ Ct.Ct ];
  match
    only_finding
      (run ~resolve:(serving in_buffer) ~file:"main.jazz" requiring_library)
  with
  | None -> check "buffer: the open buffer is what is checked" false
  | Some finding ->
      check "buffer: the finding is in the buffer's text"
        (finding.file = Some (in_directory "lib.jinc")
        && place in_buffer finding.diagnostic.span = (10, 20, 10, 23))

(* The release's CCT/fail/doit/x86_64/rol.jazz: constant time, but RCL is not
   a DOIT instruction. *)
let rotate_through_carry =
  {|// This is CT in the ordinary sense, but not DOIT as RCL is not DOIT.
#[ct="secret -> secret"]
export fn rol(reg u32 x) -> reg u32 {
  reg bool cf = #STC();
  ?{}, x = #RCL_32(x, 5, cf);
  return x;
}
|}

let test_doit () =
  passes "doit: without it, RCL on a secret passes" (run rotate_through_carry)
    [ Ct.Ct ];
  match only_finding (run ~doit:true rotate_through_carry) with
  | None -> check "doit: with it, RCL on a secret is a finding" false
  | Some finding ->
      check "doit: the code is not-constant-time"
        (has_code finding Jide_lang.Code.not_constant_time);
      check "doit: line 5, columns 19 to 20, as jasmin-ct says"
        (place rotate_through_carry finding.diagnostic.span = (5, 19, 5, 20));
      check "doit: jasmin-ct's message"
        (finding.diagnostic.message = "x has type secret it needs to be public")

let test_checker_names () =
  check "checker names"
    (Ct.checker_name Ct.Ct = "ct" && Ct.checker_name Ct.Sct = "sct")

let remove_directory () =
  Array.iter
    (fun entry -> Sys.remove (Filename.concat directory entry))
    (Sys.readdir directory);
  Sys.rmdir directory

let () =
  test_ct_failure ();
  test_ct_pass ();
  test_sct_failure ();
  test_sct_pass ();
  test_both_annotations ();
  test_not_annotated ();
  test_not_typed ();
  test_export_not_fully_annotated ();
  test_finding_in_required_file ();
  test_open_buffer_is_checked ();
  test_doit ();
  test_checker_names ();
  remove_directory ();
  if !failures = 0 then print_endline "all constant-time tests passed"
  else (
    Printf.printf "%d constant-time test(s) failed\n" !failures;
    exit 1)
