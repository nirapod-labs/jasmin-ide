(** Parity of the constant-time check with [jasmin-ct].

    For every case, {!Jide_jasmin.Constant_time.check} is run on the file and
    [jasmin-ct] is run on the same file, from the same directory, with the
    same architecture, [--doit] and [-I] options:

    - for each checker the check runs, [jasmin-ct] in that mode ([--sct] for
      the speculative one). The two agree when both accept, or both reject
      with the same file, the same line and column range and the same message
      after the [kind:] prefix, blanks collapsed. A compilation pass that
      fails is reported by the check once, under its first checker, and is
      expected from [jasmin-ct] in every mode;
    - a program the check finds not typed must be one [jasmin-ct] rejects with
      a parse, typing or annotation error;
    - a program with no deciding signature is not checked, so [jasmin-ct]
      must accept it or reject it only because an export function is not
      fully annotated. Its verdict is printed.

    Cases come from two places:

    - [--corpus DIR]: every [.jazz] file under a Jasmin release (its root or
      its [compiler] directory) that carries [#[ct] or [#[sct]. The
      architecture is the one its path names, [--doit] is given when a
      component of its path is [doit], and there are no include paths. The
      release runs [CCT/success/speculative] with [--after=rmfunc], which the
      check has no equivalent of; here it runs at the default pass;
    - [--cases FILE]: one case per line, [directory<TAB>file<TAB>options],
      where [options] are [jasmin-ct]'s [--arch=A], [--doit] and
      [-I NAME=PATH], blank separated. [file] and the include paths are read
      from [directory], which is taken from the list's own directory when it
      is relative. A blank line or one starting with [#] is skipped.

    [--time N] then times every case [N] times, one at a time: the check, in a
    process of its own and from the call to its result, against the
    [jasmin-ct] runs for the same checkers, from the start of the process to
    its end. The medians are printed, slowest first.

    Exit status: 0 when every check agrees, 1 when one differs or does not
    complete, 2 when the run cannot be made. *)

module H = Jide_harness.Harness
module Ct = Jide_jasmin.Constant_time

let usage =
  "usage: ct_parity --jasmin-ct <path> [--corpus <dir>]... [--cases <file>]...\n\
  \                 [--jobs N] [--time N]\n\
  \       ct_parity --selftest"

type case = {
  label : string;
  directory : string;
  file : string;
  arch : string;
  doit : bool;
  idirs : (string * string) list;
}

(* ------------------------------------------------------------------ *)
(* Text *)

let starts_with ~prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let drop n s = String.sub s n (String.length s - n)
let is_blank c = c = ' ' || c = '\t' || c = '\n' || c = '\r'

(* One space for every run of blanks, newlines included, none at either
   end. *)
let collapse s =
  let words =
    String.split_on_char ' '
      (String.map (fun c -> if is_blank c then ' ' else c) s)
  in
  String.concat " " (List.filter (( <> ) "") words)

let rec skip_blanks s =
  if s <> "" && is_blank s.[0] then skip_blanks (drop 1 s) else s

let index_from s i sub =
  let n = String.length s and m = String.length sub in
  let rec go i =
    if i + m > n then None
    else if String.sub s i m = sub then Some i
    else go (i + 1)
  in
  go i

let contains s sub = index_from s 0 sub <> None

(* ------------------------------------------------------------------ *)
(* Places *)

type place = {
  file : string;
  line : int;
  column : int;
  end_line : int;
  end_column : int;
}

let show_place p =
  if p.line = p.end_line then
    Printf.sprintf "%s:%d (%d-%d)" p.file p.line p.column p.end_column
  else
    Printf.sprintf "%s:%d (%d) to %d (%d)" p.file p.line p.column p.end_line
      p.end_column

(* The 1-based line and 0-based byte column of an offset, as the compiler
   counts them. *)
let line_column text offset =
  let offset = max 0 (min offset (String.length text)) in
  let line = ref 1 and start = ref 0 in
  for index = 0 to offset - 1 do
    if text.[index] = '\n' then (
      incr line;
      start := index + 1)
  done;
  (!line, offset - !start)

let place_of_span ~file text (span : Jide_lang.Span.t) =
  let line, column = line_column text span.start_byte in
  let end_line, end_column = line_column text span.end_byte in
  { file; line; column; end_line; end_column }

let absolute ~directory path =
  Jide_jasmin.Locate.lexical
    (if Filename.is_relative path then Filename.concat directory path else path)

(* The directory a case runs from, as [Sys.getcwd] spells it once the check
   has moved there, so a relative name the check makes absolute and one
   jasmin-ct prints relative are joined to the same spelling. *)
let canonical directory = Unix.realpath (H.directory directory)

(* ------------------------------------------------------------------ *)
(* What jasmin-ct prints *)

type error = { place : place option; kind : string; message : string }

let show_error e =
  Printf.sprintf "%s%s: %s"
    (match e.place with Some p -> show_place p ^ ": " | None -> "")
    e.kind e.message

(* ["typing"] alone is the kind of a [require] that cannot be read; it is
   tried after the longer kinds it is a prefix of. *)
let front_end_kinds =
  [
    "parse error";
    "typing error";
    "pretyping error";
    "annotation error";
    "typing";
  ]

let kinds =
  [
    "speculative constant type checker";
    "constant type checker";
    "internal compilation error";
    "compilation error";
  ]
  @ front_end_kinds

let number s =
  let n = String.length s in
  let rec stop i =
    if i < n && s.[i] >= '0' && s.[i] <= '9' then stop (i + 1) else i
  in
  let i = stop 0 in
  if i = 0 then None else Some (int_of_string (String.sub s 0 i), drop i s)

let expect prefix s =
  if starts_with ~prefix s then Some (drop (String.length prefix) s) else None

let ( let* ) = Option.bind

(* [line L (a-b)], [line L (a)] or [line L (a) to line M (b)], and what
   follows it. *)
let read_position s =
  let* s = expect "line " s in
  let* line, s = number s in
  let* s = expect " (" s in
  let* column, s = number s in
  match s.[0] with
  | '-' ->
      let* end_column, s = number (drop 1 s) in
      let* s = expect ")" s in
      Some ((line, column, line, end_column), s)
  | ')' -> (
      let s = drop 1 s in
      match expect " to line " s with
      | None -> Some ((line, column, line, column), s)
      | Some s ->
          let* end_line, s = number s in
          let* s = expect " (" s in
          let* end_column, s = number s in
          let* s = expect ")" s in
          Some ((line, column, end_line, end_column), s))
  | _ -> None
  | exception Invalid_argument _ -> None

(* The location chain the compiler prints before the kind: the first place,
   then [from ...] for each place of an inlined call, then a colon. Only the
   first place is kept, as the check keeps it. *)
let read_location ~directory text =
  let* s = expect "\"" text in
  let* close = index_from s 0 "\", " in
  let file = String.sub s 0 close in
  let* (line, column, end_line, end_column), rest =
    read_position (drop (close + 3) s)
  in
  let rec past_stack rest =
    let rest = skip_blanks rest in
    match expect "from " rest with
    | None -> Some rest
    | Some after -> (
        let after =
          match expect "\"" after with
          | None -> Some after
          | Some quoted ->
              Option.map
                (fun i -> drop (i + 3) quoted)
                (index_from quoted 0 "\", ")
        in
        let* after = after in
        match read_position after with
        | Some (_, rest) -> past_stack rest
        | None -> None)
  in
  let* rest = past_stack rest in
  let* rest = expect ":" rest in
  Some
    ( { file = absolute ~directory file; line; column; end_line; end_column },
      rest )

(* One error read from the start of [text]: its place, its kind and its
   message. [known] is whether the kind is one the compiler prints for an
   error, which a warning's is not. *)
let read_one ~directory text =
  let place, rest =
    match read_location ~directory text with
    | Some (place, rest) -> (Some place, skip_blanks rest)
    | None -> (None, text)
  in
  let internal, rest =
    match expect "internal " rest with
    | Some rest -> (true, rest)
    | None -> (false, rest)
  in
  let kind = List.find_opt (fun kind -> starts_with ~prefix:kind rest) kinds in
  let known = kind <> None in
  let kind, rest =
    match kind with
    | Some kind -> (kind, drop (String.length kind) rest)
    | None -> (
        match String.index_opt rest ':' with
        | Some i -> (String.sub rest 0 i, drop i rest)
        | None -> ("", rest))
  in
  let rest = skip_blanks rest in
  let rest =
    match expect ":" rest with Some rest -> skip_blanks rest | None -> rest
  in
  ( known,
    {
      place;
      kind = (if internal then "internal " ^ kind else kind);
      message = collapse rest;
    } )

(* What jasmin-ct writes on stderr can start with warnings it prints even
   without [--warn], such as an ill-formed signature. The error is read from
   the first line that starts one of a kind the compiler prints for an
   error. *)
let read_error ~directory text =
  let lines = String.split_on_char '\n' text in
  let rec from = function
    | [] -> snd (read_one ~directory (skip_blanks text))
    | _ :: rest as here -> (
        match read_one ~directory (String.concat "\n" here) with
        | true, error -> error
        | false, _ -> from rest)
  in
  from lines

(* ------------------------------------------------------------------ *)
(* The two sides *)

type found = { f_place : place option; f_message : string; f_code : string }

type side =
  | Not_typed
  | Not_annotated
  | Checked of (Ct.checker * found option) list

let verdict_codes =
  [
    Jide_lang.Code.name Jide_lang.Code.not_constant_time;
    Jide_lang.Code.name Jide_lang.Code.not_speculative_constant_time;
  ]

let arch_of name =
  match Jide_jasmin.Arch.of_string name with
  | Some arch -> arch
  | None -> H.die "unknown architecture %s" name

(* The check, run from the case's directory, as [jasmin-ct] is. A finding
   for each checker it ran: that checker's own, or a compilation pass that
   failed before it, which the check reports once, under its first checker. *)
let run_check case =
  Sys.chdir case.directory;
  let text = H.read_file case.file in
  let started = Unix.gettimeofday () in
  let outcome =
    Ct.check (arch_of case.arch) Jide_jasmin.Arch.Linux ~file:case.file ~text
      ~idirs:case.idirs ~doit:case.doit
  in
  let seconds = Unix.gettimeofday () -. started in
  let found (finding : Ct.finding) =
    let diagnostic = finding.diagnostic in
    let f_place =
      match finding.file with
      | None -> None
      | Some file -> (
          match H.read_file file with
          | text -> Some (place_of_span ~file text diagnostic.span)
          | exception Sys_error _ -> None)
    in
    {
      f_place;
      f_message = collapse diagnostic.message;
      f_code =
        Option.value ~default:"" (Jide_lang.Diagnostic.code_name diagnostic);
    }
  in
  let side =
    match outcome with
    | Ct.Not_typed -> Not_typed
    | Ct.Not_annotated -> Not_annotated
    | Ct.Checked { checkers; findings } ->
        let pass_failure =
          List.find_opt
            (fun (f : Ct.finding) ->
              Some f.checker = List.nth_opt checkers 0
              && not
                   (List.mem
                      (Option.value ~default:""
                         (Jide_lang.Diagnostic.code_name f.diagnostic))
                      verdict_codes))
            findings
        in
        Checked
          (List.map
             (fun checker ->
               let own =
                 List.find_opt
                   (fun (f : Ct.finding) -> f.checker = checker)
                   findings
               in
               let chosen =
                 match own with Some _ -> own | None -> pass_failure
               in
               (checker, Option.map found chosen))
             checkers)
  in
  (side, seconds)

let options case checker =
  [ "--arch=" ^ case.arch ]
  @ (if case.doit then [ "--doit" ] else [])
  @ List.concat_map (fun (name, path) -> [ "-I"; name ^ "=" ^ path ]) case.idirs
  @ (match checker with Ct.Sct -> [ "--sct" ] | Ct.Ct -> [])
  @ [ case.file ]

type reference = Accepts | Rejects of error | Stopped of int * string

let run_reference ~jasmin_ct case checker =
  let started = Unix.gettimeofday () in
  let output = H.run ~cwd:case.directory jasmin_ct (options case checker) in
  let seconds = Unix.gettimeofday () -. started in
  let reference =
    match output.H.status with
    | 0 -> Accepts
    | 1 -> Rejects (read_error ~directory:case.directory output.H.err)
    | status -> Stopped (status, collapse output.H.err)
  in
  (reference, seconds)

(* ------------------------------------------------------------------ *)
(* The judgement *)

type verdict = Same | Differ of string | Incomplete of string

let compare_finding (found : found option) reference =
  match (found, reference) with
  | _, Stopped (status, err) ->
      Incomplete (Printf.sprintf "jasmin-ct exited %d: %s" status err)
  | None, Accepts -> Same
  | Some f, Accepts ->
      Differ
        (Printf.sprintf "the check rejects at %s (%s: %s), jasmin-ct accepts"
           (Option.fold ~none:"no place" ~some:show_place f.f_place)
           f.f_code f.f_message)
  | None, Rejects e ->
      Differ
        (Printf.sprintf "the check accepts, jasmin-ct rejects: %s"
           (show_error e))
  | Some f, Rejects e ->
      let place = f.f_place = e.place and message = f.f_message = e.message in
      if place && message then Same
      else
        Differ
          (Printf.sprintf "%s: the check %s: %s; jasmin-ct %s"
             (match (place, message) with
             | false, false -> "place and message"
             | false, true -> "place"
             | _ -> "message")
             (Option.fold ~none:"no place" ~some:show_place f.f_place)
             f.f_message (show_error e))

type result = {
  case : case;
  outcome : string;
  checks : (string * verdict) list;
  note : string option;
}

let is_front_end = function
  | Rejects e -> List.mem e.kind front_end_kinds
  | Accepts | Stopped _ -> false

let judge ~jasmin_ct case =
  let side, _seconds = run_check case in
  match side with
  | Not_typed ->
      let reference, _ = run_reference ~jasmin_ct case Ct.Ct in
      let verdict =
        match reference with
        | Stopped (status, err) ->
            Incomplete (Printf.sprintf "jasmin-ct exited %d: %s" status err)
        | _ when is_front_end reference -> Same
        | Accepts -> Differ "the check finds it not typed, jasmin-ct accepts"
        | Rejects e ->
            Differ
              (Printf.sprintf
                 "the check finds it not typed, jasmin-ct types it: %s"
                 (show_error e))
      in
      {
        case;
        outcome = "not typed";
        checks = [ ("typing", verdict) ];
        note = None;
      }
  | Not_annotated ->
      let reference, _ = run_reference ~jasmin_ct case Ct.Ct in
      let verdict, note =
        match reference with
        | Stopped (status, err) ->
            ( Incomplete (Printf.sprintf "jasmin-ct exited %d: %s" status err),
              None )
        | Rejects e when is_front_end reference ->
            ( Differ
                (Printf.sprintf "the check types it, jasmin-ct does not: %s"
                   (show_error e)),
              None )
        | Accepts -> (Same, Some "jasmin-ct accepts")
        | Rejects e when contains e.message "should be fully annotated" ->
            (Same, Some ("jasmin-ct rejects: " ^ show_error e))
        | Rejects e ->
            ( Differ
                (Printf.sprintf "the check runs no checker, jasmin-ct does: %s"
                   (show_error e)),
              None )
      in
      {
        case;
        outcome = "not annotated";
        checks = [ ("typing", verdict) ];
        note;
      }
  | Checked per_checker ->
      let checks =
        List.map
          (fun (checker, found) ->
            let reference, _ = run_reference ~jasmin_ct case checker in
            (Ct.checker_name checker, compare_finding found reference))
          per_checker
      in
      {
        case;
        outcome =
          "checked "
          ^ String.concat "," (List.map (fun (name, _) -> name) checks);
        checks;
        note = None;
      }

(* ------------------------------------------------------------------ *)
(* Cases *)

let annotated text = contains text "#[ct" || contains text "#[sct"

let corpus_cases dir =
  let root = H.directory dir in
  let root =
    if Sys.file_exists (Filename.concat root "compiler/CCT") then
      Filename.concat root "compiler"
    else root
  in
  List.filter_map
    (fun relative ->
      let path = Filename.concat root relative in
      if annotated (H.read_file path) then
        Some
          {
            label = relative;
            directory = canonical (Filename.dirname path);
            file = Filename.basename path;
            arch = H.arch_of relative;
            doit = List.mem "doit" (String.split_on_char '/' relative);
            idirs = [];
          }
      else None)
    (H.files root)

let words line =
  List.filter (( <> ) "")
    (String.split_on_char ' '
       (String.map (fun c -> if is_blank c then ' ' else c) line))

let read_options ~source tokens =
  let rec go (arch, doit, idirs) = function
    | [] -> (arch, doit, List.rev idirs)
    | "--doit" :: rest -> go (arch, true, idirs) rest
    | "--arch" :: name :: rest -> go (name, doit, idirs) rest
    | "-I" :: binding :: rest -> (
        match String.index_opt binding '=' with
        | Some i ->
            go
              ( arch,
                doit,
                (String.sub binding 0 i, drop (i + 1) binding) :: idirs )
              rest
        | None -> H.die "%s: -I needs NAME=PATH, not %s" source binding)
    | token :: rest when starts_with ~prefix:"--arch=" token ->
        go (drop 7 token, doit, idirs) rest
    | token :: _ -> H.die "%s: unknown option %s" source token
  in
  go ("x86-64", false, []) tokens

let listed_cases list =
  let base = Filename.dirname (absolute ~directory:(Sys.getcwd ()) list) in
  let text =
    try H.read_file list with Sys_error message -> H.die "%s" message
  in
  List.filter_map
    (fun line ->
      if String.trim line = "" || starts_with ~prefix:"#" (String.trim line)
      then None
      else
        match String.split_on_char '\t' line with
        | directory :: file :: rest ->
            let directory = canonical (absolute ~directory:base directory) in
            let arch, doit, idirs =
              read_options ~source:list (words (String.concat " " rest))
            in
            if not (Sys.file_exists (Filename.concat directory file)) then
              H.die "%s: no file %s in %s" list file directory;
            Some { label = file; directory; file; arch; doit; idirs }
        | _ ->
            H.die "%s: a case is directory<TAB>file<TAB>options: %s" list line)
    (String.split_on_char '\n' text)

(* ------------------------------------------------------------------ *)
(* The run *)

let report results =
  let checks =
    List.concat_map (fun r -> List.map (fun c -> (r, c)) r.checks) results
  in
  let count p = List.length (List.filter p checks) in
  let same = count (fun (_, (_, v)) -> v = Same) in
  let differ =
    count (fun (_, (_, v)) -> match v with Differ _ -> true | _ -> false)
  in
  let incomplete =
    count (fun (_, (_, v)) -> match v with Incomplete _ -> true | _ -> false)
  in
  List.iter
    (fun (r, (checker, verdict)) ->
      match verdict with
      | Same -> ()
      | Differ text -> H.say "differ %s [%s]: %s" r.case.label checker text
      | Incomplete text ->
          H.say "incomplete %s [%s]: %s" r.case.label checker text)
    checks;
  List.iter
    (fun r ->
      match r.note with
      | Some note -> H.say "not annotated %s: %s" r.case.label note
      | None -> ())
    results;
  let outcomes prefix =
    List.length (List.filter (fun r -> starts_with ~prefix r.outcome) results)
  in
  H.say "cases: %d; checked %d; not typed %d; not annotated %d"
    (List.length results) (outcomes "checked") (outcomes "not typed")
    (outcomes "not annotated");
  H.say "checks: %d; the same %d; a different one %d; not completed %d"
    (List.length checks) same differ incomplete;
  if differ = 0 && incomplete = 0 then (
    H.say "parity: every check agrees";
    0)
  else (
    H.say "parity: %d differing checks, %d that did not complete" differ
      incomplete;
    1)

let median samples =
  let sorted = List.sort compare samples in
  List.nth sorted (List.length sorted / 2)

let time ~jasmin_ct ~times cases =
  let rows =
    List.map
      (fun case ->
        let checks =
          H.parallel ~jobs:1
            (fun case -> run_check case)
            (List.init times (fun _ -> case))
        in
        let checks =
          List.map
            (function
              | Ok side -> side
              | Error reason -> H.die "%s: %s" case.label reason)
            checks
        in
        let checkers =
          match fst (List.hd checks) with
          | Checked per_checker -> List.map fst per_checker
          | Not_typed | Not_annotated -> [ Ct.Ct ]
        in
        let references =
          List.init times (fun _ ->
              List.fold_left
                (fun total checker ->
                  total +. snd (run_reference ~jasmin_ct case checker))
                0. checkers)
        in
        let own = List.map snd checks in
        (case, checkers, own, references))
      cases
  in
  let rows =
    List.sort
      (fun (_, _, _, a) (_, _, _, b) -> compare (median b) (median a))
      rows
  in
  let show samples =
    String.concat " " (List.map (Printf.sprintf "%.3f") samples)
  in
  List.iter
    (fun (case, checkers, own, references) ->
      H.say
        "time %s (%s): check median %.3f s [%s]; jasmin-ct median %.3f s [%s]"
        case.label
        (String.concat "+" (List.map Ct.checker_name checkers))
        (median own) (show own) (median references) (show references))
    rows

let main args =
  let jasmin_ct =
    match args.H.value "--jasmin-ct" with
    | None | Some "" -> H.die "no jasmin-ct: name it with --jasmin-ct"
    | Some program -> H.executable ~what:"jasmin-ct" program
  in
  let cases =
    List.concat_map corpus_cases (args.H.values "--corpus")
    @ List.concat_map listed_cases (args.H.values "--cases")
  in
  if cases = [] then
    H.die "no case: name a corpus with --corpus or a list with --cases";
  let results =
    List.map2
      (fun case -> function
        | Ok result -> result
        | Error reason ->
            {
              case;
              outcome = "failed";
              checks = [ ("run", Incomplete reason) ];
              note = None;
            })
      cases
      (H.parallel ~jobs:(H.jobs args) (judge ~jasmin_ct) cases)
  in
  let status = report results in
  let times = H.int_arg args "--time" ~default:0 in
  if times > 0 then time ~jasmin_ct ~times cases;
  status

(* ------------------------------------------------------------------ *)
(* The self-test *)

let failures = ref 0

let expect_that name condition =
  if not condition then (
    incr failures;
    Printf.printf "FAIL %s\n%!" name)

let leaking =
  {|#[ct = "public × public → public"]
fn index(reg u64 i, reg u64 n) -> reg u64 {
  reg u64 r = i;
  if (i >= n) { r = 0; }
  return r;
}

#[ct = "secret × public → secret"]
export fn lookup(reg u64 key, reg u64 n) -> reg u64 {
  reg u64 j = index(key, n);
  return j;
}
|}

let corpus =
  [
    ("fail.jazz", leaking);
    ( "pass.jazz",
      "#[ct = \"secret → secret\"]\n\
       export fn keep(reg u64 a) -> reg u64 {\n\
      \  return a;\n\
       }\n" );
    ( "sct.jazz",
      "#[sct = \"transient → ()\"]\nfn leak(reg u64 x) {\n  x = [x];\n}\n" );
    ( "bad.jazz",
      "#[ct = \"secret → secret\"]\n\
       export fn keep(reg u64 a) -> reg u64 {\n\
      \  reg bool b;\n\
      \  b = a;\n\
      \  return a;\n\
       }\n" );
    ("bare.jazz", "export fn bare(reg u64 a) -> reg u64 {\n  return a;\n}\n");
  ]

(* What jasmin-ct 2026.09.0 prints for the corpus, and a planted difference
   for each kind of comparison, chosen by PLANT. *)
let stand_in =
  {|#!/bin/sh
sct=no
for a in "$@"; do case $a in --sct) sct=yes ;; esac; file=$a; done
case ${PLANT:-}:$sct:$file in
verdict:no:pass.jazz) printf '"pass.jazz", line 2 (0-1):\nconstant type checker: planted\n' >&2; exit 1 ;;
*:no:pass.jazz) exit 0 ;;
location:no:fail.jazz) printf '"fail.jazz", line 10 (21-24):\nconstant type checker: key has type secret it needs to be public\n' >&2; exit 1 ;;
message:no:fail.jazz) printf '"fail.jazz", line 10 (20-23):\nconstant type checker: n has type secret it needs to be public\n' >&2; exit 1 ;;
*:no:fail.jazz) printf '"fail.jazz", line 10 (20-23):\nconstant type checker: key has type secret it needs\n  to be public\n' >&2; exit 1 ;;
*:no:sct.jazz) exit 0 ;;
*:yes:sct.jazz) printf '"sct.jazz", line 3 (2-10):\nspeculative constant type checker: x has type #transient but should be at most #public\n' >&2; exit 1 ;;
typing:no:bad.jazz) exit 0 ;;
*:no:bad.jazz) printf '"bad.jazz", line 4 (2-7):\ntyping error: planted\n' >&2; exit 1 ;;
annotation:no:bare.jazz) printf '"bare.jazz", line 2 (9-10):\nconstant type checker: a has type secret it needs to be public\n' >&2; exit 1 ;;
typing:no:bare.jazz) printf '"bare.jazz", line 1 (0-1):\ntyping error: planted\n' >&2; exit 1 ;;
*:no:bare.jazz) printf '"bare.jazz", line 1 (0) to line 3 (1):\nconstant type checker: export functions should be fully annotated\n' >&2; exit 1 ;;
esac
exit 3
|}

let selftest_reader () =
  let directory = "/r" in
  let e =
    read_error ~directory
      "\"a/b.jazz\", line 10 (20-23):\n\
       constant type checker: key has type\n\
      \  secret\n"
  in
  expect_that "reader: one line"
    (e.place
     = Some
         {
           file = "/r/a/b.jazz";
           line = 10;
           column = 20;
           end_line = 10;
           end_column = 23;
         }
    && e.kind = "constant type checker"
    && e.message = "key has type secret");
  let e =
    read_error ~directory
      "\"x.jazz\", line 4 (1) to line 8 (1):\n\
       constant type checker: export functions"
  in
  expect_that "reader: several lines"
    (e.place
    = Some
        {
          file = "/r/x.jazz";
          line = 4;
          column = 1;
          end_line = 8;
          end_column = 1;
        });
  let e =
    read_error ~directory
      "\"/abs/x.jinc\", line 3 (2-5)\n\
       from line 7 (0-9)\n\
       from \"y.jazz\", line 1 (0):\n\
       compilation error in function f:\n\
       lowering: bad\n"
  in
  expect_that "reader: an inlined call's stack keeps the first place"
    (e.place
     = Some
         {
           file = "/abs/x.jinc";
           line = 3;
           column = 2;
           end_line = 3;
           end_column = 5;
         }
    && e.kind = "compilation error"
    && e.message = "in function f: lowering: bad");
  let e =
    read_error ~directory
      "warning: ill-formed security signature (: not enough input): x\n\
       \"x.jazz\", line 1 (0) to line 4 (1):\n\
       constant type checker: planted\n"
  in
  expect_that "reader: a warning before the error is not the error"
    (e.place
     = Some
         {
           file = "/r/x.jazz";
           line = 1;
           column = 0;
           end_line = 4;
           end_column = 1;
         }
    && e.message = "planted");
  let e =
    read_error ~directory
      "speculative constant type checker: unknown function f\n"
  in
  expect_that "reader: no place"
    (e.place = None
    && e.kind = "speculative constant type checker"
    && e.message = "unknown function f");
  expect_that "line and column count bytes" (line_column "a×\nbc" 5 = (2, 1))

let selftest_run () =
  let dir = canonical (H.temp_dir "ct-parity") in
  List.iter
    (fun (name, text) -> H.write_file (Filename.concat dir name) text)
    corpus;
  let jasmin_ct = Filename.concat dir "jasmin-ct" in
  H.write_file jasmin_ct stand_in;
  Unix.chmod jasmin_ct 0o755;
  let cases =
    List.map
      (fun (name, _) ->
        {
          label = name;
          directory = dir;
          file = name;
          arch = "x86-64";
          doit = false;
          idirs = [];
        })
      corpus
  in
  let run plant =
    Unix.putenv "PLANT" plant;
    let results =
      List.map
        (function Ok r -> r | Error reason -> failwith reason)
        (H.parallel ~jobs:2 (judge ~jasmin_ct) cases)
    in
    List.concat_map
      (fun r ->
        List.filter_map
          (fun (checker, verdict) ->
            match verdict with
            | Same -> None
            | Differ _ | Incomplete _ -> Some (r.case.label ^ "/" ^ checker))
          r.checks)
      results
  in
  expect_that "run: every check agrees" (run "" = []);
  expect_that "run: a planted verdict is seen"
    (run "verdict" = [ "pass.jazz/ct" ]);
  expect_that "run: a planted place is seen"
    (run "location" = [ "fail.jazz/ct" ]);
  expect_that "run: a planted message is seen"
    (run "message" = [ "fail.jazz/ct" ]);
  expect_that "run: a typing difference is seen both ways"
    (run "typing" = [ "bad.jazz/typing"; "bare.jazz/typing" ]);
  expect_that "run: a checker error on a program with no signature is seen"
    (run "annotation" = [ "bare.jazz/typing" ])

let selftest () =
  selftest_reader ();
  selftest_run ();
  if !failures = 0 then (
    print_endline "ct_parity: self-test passed";
    0)
  else (
    Printf.printf "ct_parity: %d self-test check(s) failed\n" !failures;
    1)

let () =
  H.name := "ct-parity";
  let args =
    H.parse_args ~usage ~flags:[ "--selftest" ]
      ~options:[ "--jasmin-ct"; "--corpus"; "--cases"; "--jobs"; "--time" ]
      (List.tl (Array.to_list Sys.argv))
  in
  exit (if args.H.flag "--selftest" then selftest () else main args)
