(** The editing harness: it types like a person and checks what the editor
    offers.

    For a seeded sample of the identifier uses the resolver resolves in every
    [.jazz] and [.jinc] file of a corpus, and of the [#intrinsic] uses, the
    program deletes the name and types it back one character at a time. At
    every prefix length, the empty prefix included, completion must offer the
    name that was there. A name here is a variable, a parameter, a function, a
    global, a type alias or a namespaced name, written as the file writes it.

    A session is driven the way the native server drives it
    (lsp-server/native/main.ml): the document is opened and checked in
    {!Jide_engine.Engine}, every keystroke is a {!Jide_engine.Engine.change_document},
    and the answer is {!Jide_engine.Complete.completion} (or
    {!Jide_engine.Complete.signature_help}) over {!Jide_engine.Engine.parsed_snapshot}
    and the document's text as it is now. Two timings are tried:

    - [fast]: no check between keystrokes. The snapshot an answer reads is the
      one from before the edit, which is what a client sees while the debounce
      delay has not yet passed.
    - [slow]: a check after every keystroke, as after the debounce.

    Three checks run on every sample, in both timings:

    - [retype]: completion offers the original name at every prefix length.
    - [calls]: for a call with arguments, the argument list, parentheses
      included, is deleted and typed back. From the first character on,
      signature help names the callee, and its active parameter is the number
      of commas typed so far at the top level of the list. A position inside
      an argument's own call is not asked, because the answer there is the
      inner call's.
    - [converge]: once the name or the list is back, the document's diagnostics
      are the ones it had before the edit.

    The sample is fixed by the seed, folded into each file's own hash, and by
    the three counts per file; nothing else is random, so the same corpus and
    options name the same uses on every host.

    The self-test runs the same code over a small program, then plants defects
    in the server's answers (a completion that drops a name, one that ignores
    the edited text, one that reads a snapshot that did not parse, a signature
    help with a wrong parameter or callee, a check that remembers an edit) and
    requires each one to be reported. A harness that cannot see a planted
    defect would pass over a real one.

    Usage:

    {v
      retype <dir>... [--seed <n>] [--names <n>] [--intrinsics <n>]
                      [--calls <n>] [--mode fast|slow|both] [--jobs <n>]
                      [--max-args <n>]
      retype --selftest
    v}

    Exit status: 0 when every check holds, 1 when one does not or a planted
    defect goes unseen, 2 when the run cannot be made (a bad argument, no
    corpus, no file, a process that did not finish). *)

open Jide_engine
module H = Jide_harness.Harness

let usage =
  String.concat "\n"
    [
      "usage: retype <dir>... [--seed <n>] [--names <n>] [--intrinsics <n>]";
      "                       [--calls <n>] [--mode fast|slow|both] [--jobs \
       <n>]";
      "                       [--max-args <n>]";
      "       retype --selftest";
      "";
      "For a seeded sample of the identifier and #intrinsic uses of every .jazz";
      "and .jinc file under each <dir>, delete the name and type it back one";
      "character at a time: completion must offer the name at every prefix";
      "length. For a sample of the calls with arguments, delete the argument";
      "list and type it back: signature help must name the callee, with the";
      "number of top-level commas typed as its active parameter. After each";
      "retyped use the document's diagnostics must be the ones it had.";
      "Both a snapshot from before the edit (fast) and a check after every";
      "keystroke (slow) are tried. Defaults: --seed 1, --names 6,";
      "--intrinsics 2, --calls 3, --mode both, --jobs 4, --max-args 120.";
    ]

(* ------------------------------------------------------------------ *)
(* Settings of a run *)

type mode = Fast | Slow

let mode_name = function Fast -> "fast" | Slow -> "slow"

type config = {
  seed : int;
  names : int;  (** identifier uses per file *)
  intrinsics : int;  (** [#intrinsic] uses per file *)
  calls : int;  (** calls with arguments per file *)
  modes : mode list;
  max_args : int;  (** the longest argument list that is retyped, in bytes *)
}

(* ------------------------------------------------------------------ *)
(* What the server answers, as a value the self-test can damage *)

(* The three things a session asks of the server: the snapshot an answer
   reads, the completion over it and the signature help over it. [real] is
   what lsp-server/native/main.ml does; the controls of the self-test replace
   one field at a time. *)
type server = {
  snapshot : Engine.t -> uri:string -> Engine.snapshot option;
  completion : Engine.snapshot -> text:string -> byte:int -> string list;
  signature :
    Engine.snapshot -> text:string -> byte:int -> Complete.signature option;
}

let real =
  {
    snapshot = (fun engine ~uri -> Engine.parsed_snapshot engine ~uri);
    completion =
      (fun (snapshot : Engine.snapshot) ~text ~byte ->
        List.map
          (fun (item : Complete.item) -> item.Complete.label)
          (Complete.completion ~text ~arch:snapshot.arch ~index:snapshot.index
             ~resolve:snapshot.resolve ~byte ())
            .Complete.items);
    signature =
      (fun (snapshot : Engine.snapshot) ~text ~byte ->
        Complete.signature_help ~text ~arch:snapshot.arch ~index:snapshot.index
          ~resolve:snapshot.resolve ~facts:snapshot.facts ~byte ());
  }

(* ------------------------------------------------------------------ *)
(* Text helpers *)

let is_ident_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
  | _ -> false

let is_blank = function ' ' | '\t' | '\r' | '\n' -> true | _ -> false

(* A name as a file writes it: identifier characters, with [::] between the
   segments of a namespaced one. *)
let is_written_name (name : string) =
  name <> ""
  && (not (String.starts_with ~prefix:":" name))
  && (not (String.ends_with ~suffix:":" name))
  && String.for_all (fun c -> is_ident_char c || c = ':') name

(* A 32-bit FNV-1a hash of the file's name. It only has to be stable across
   runs and hosts, and to give every file its own stream of the seed. *)
let fnv1a (text : string) =
  let hash = ref 2166136261 in
  String.iter
    (fun character ->
      hash := !hash lxor Char.code character * 16777619 land 0xFFFFFFFF)
    text;
  !hash

let line_of (text : string) (byte : int) =
  let line = ref 1 in
  for index = 0 to min byte (String.length text) - 1 do
    if text.[index] = '\n' then incr line
  done;
  !line

(* The text with the bytes from [start] up to [stop] replaced by [typed]. *)
let splice (text : string) ~start ~stop (typed : string) =
  String.sub text 0 start ^ typed
  ^ String.sub text stop (String.length text - stop)

(* The matching close of the parenthesis at [open_at], read from the text
   alone, or [None] when the list holds a string or a comment, whose brackets
   and commas the typed prefix would have to be read around. *)
let matching_close (text : string) (open_at : int) =
  let length = String.length text in
  let rec walk index depth =
    if index >= length then None
    else
      match text.[index] with
      | '"' | '/' -> None
      | '(' | '[' | '{' -> walk (index + 1) (depth + 1)
      | ')' | ']' | '}' ->
          if depth = 1 then Some index else walk (index + 1) (depth - 1)
      | _ -> walk (index + 1) depth
  in
  walk open_at 0

(* The active parameter a signature help must report after the first [k]
   bytes of the typed list [typed], whose first byte is the opening
   parenthesis: the commas at the top level of the list. [None] when an inner
   parenthesis is still open, because the call asked about there is the inner
   one. A bracket opened and not closed hides the commas inside it, as it does
   for the server. This reads the text on its own and never through the
   server's scan, or the check would agree with the scan by construction. *)
let expected_active (typed : string) (k : int) =
  let commas = ref 0 and depth = ref 0 and inner = ref 0 in
  for index = 1 to k - 1 do
    match typed.[index] with
    | '(' ->
        incr depth;
        incr inner
    | '[' | '{' -> incr depth
    | ')' ->
        decr depth;
        decr inner
    | ']' | '}' -> decr depth
    | ',' -> if !depth = 0 then incr commas
    | _ -> ()
  done;
  if !inner > 0 then None else Some !commas

(* ------------------------------------------------------------------ *)
(* Tallies and failures *)

type tally = { samples : int; asks : int; failed : int }

type failure = {
  file : string;
  line : int;
  name : string;
  check : string;  (** [retype], [calls] or [converge] *)
  mode : string;
  detail : string;
}

type file_result = {
  tallies : (string * tally) list;  (** by [check mode] *)
  kinds : (string * int) list;  (** the sampled uses, by kind *)
  skipped : (string * int) list;
  failures : failure list;
}

let empty_result = { tallies = []; kinds = []; skipped = []; failures = [] }

let add_count key amount (counts : (string * int) list) =
  match List.assoc_opt key counts with
  | None -> (key, amount) :: counts
  | Some old -> (key, old + amount) :: List.remove_assoc key counts

let add_tally key (more : tally) (tallies : (string * tally) list) =
  match List.assoc_opt key tallies with
  | None -> (key, more) :: tallies
  | Some old ->
      ( key,
        {
          samples = old.samples + more.samples;
          asks = old.asks + more.asks;
          failed = old.failed + more.failed;
        } )
      :: List.remove_assoc key tallies

let merge (a : file_result) (b : file_result) =
  {
    tallies =
      List.fold_left
        (fun all (key, tally) -> add_tally key tally all)
        a.tallies b.tallies;
    kinds =
      List.fold_left
        (fun all (key, count) -> add_count key count all)
        a.kinds b.kinds;
    skipped =
      List.fold_left
        (fun all (key, count) -> add_count key count all)
        a.skipped b.skipped;
    failures = a.failures @ b.failures;
  }

(* ------------------------------------------------------------------ *)
(* One document under edit *)

(* What a check says about the document, for the comparison after an edit: its
   own diagnostics, and the diagnostics of every file it requires. *)
type verdict =
  (Jide_lang.Diagnostic.t list * (string * Jide_lang.Diagnostic.t list) list)
  option

type session = {
  server : server;
  engine : Engine.t;
  uri : string;
  rel : string;  (** the name reports use for the file *)
  original : string;
  mutable baseline : verdict;
      (* what the check said of the document before any edit *)
  mutable version : int;
  mutable result : file_result;
}

let note_tally session key ~asks ~failed =
  session.result <-
    {
      session.result with
      tallies =
        add_tally key
          { samples = 1; asks; failed = (if failed then 1 else 0) }
          session.result.tallies;
    }

let note_failure session ~line ~name ~check ~mode detail =
  session.result <-
    {
      session.result with
      failures =
        { file = session.rel; line; name; check; mode = mode_name mode; detail }
        :: session.result.failures;
    }

let note_skip session key =
  session.result <-
    { session.result with skipped = add_count key 1 session.result.skipped }

(* Replace the text of the document, as a client's full-sync change does. *)
let set_text session text =
  session.version <- session.version + 1;
  Engine.change_document session.engine ~uri:session.uri
    ~version:session.version ~text

(* The text of the document as it is now, as the native server reads it. *)
let current_text session =
  Option.map Document.text (Engine.document session.engine ~uri:session.uri)

type 'a answer = Answer of 'a | No_answer | Raised of string

let ask session (f : Engine.snapshot -> text:string -> 'a) : 'a answer =
  match
    ( session.server.snapshot session.engine ~uri:session.uri,
      current_text session )
  with
  | Some snapshot, Some text -> (
      match f snapshot ~text with
      | answer -> Answer answer
      | exception exn -> Raised (Printexc.to_string exn))
  | _ -> No_answer

let keystroke session mode text =
  set_text session text;
  match mode with
  | Fast -> ()
  | Slow -> ignore (Engine.check session.engine ~uri:session.uri)

let verdict session : verdict =
  match Engine.check session.engine ~uri:session.uri with
  | None -> None
  | Some (analysis : Engine.analysis) ->
      Some
        ( analysis.diagnostics,
          List.map
            (fun (file : Engine.required) -> (file.uri, file.diagnostics))
            analysis.required )

let first_difference ~before ~after =
  match (before, after) with
  | None, _ | _, None -> "the document has no analysis"
  | Some (own_before, _), Some (own_after, _) when own_before <> own_after ->
      let message (d : Jide_lang.Diagnostic.t) =
        Printf.sprintf "%S at %d" d.message d.span.Jide_lang.Span.start_byte
      in
      let rec first = function
        | a :: rest, b :: rest' ->
            if a = b then first (rest, rest')
            else Printf.sprintf "was %s, now %s" (message a) (message b)
        | a :: _, [] -> Printf.sprintf "lost %s" (message a)
        | [], b :: _ -> Printf.sprintf "gained %s" (message b)
        | [], [] -> "differs"
      in
      first (own_before, own_after)
  | Some _, Some _ -> "the diagnostics of a required file differ"

(* After the use is back: the diagnostics are the ones the document had. *)
let converge session ~mode ~line ~name =
  let before = session.baseline in
  let key = "converge " ^ mode_name mode in
  match verdict session with
  | exception exn ->
      note_tally session key ~asks:1 ~failed:true;
      note_failure session ~line ~name ~check:"converge" ~mode
        ("raised " ^ Printexc.to_string exn)
  | after ->
      let same = before = after in
      note_tally session key ~asks:1 ~failed:(not same);
      if not same then
        note_failure session ~line ~name ~check:"converge" ~mode
          (first_difference ~before ~after)

(* ------------------------------------------------------------------ *)
(* The uses a document offers *)

type use = {
  name : string;  (** as the file writes it, without a [#] *)
  start : int;  (** the byte the name starts at *)
  stop : int;
  kind : string;
  intrinsic : bool;
}

type call = {
  callee : string;
  intrinsic_call : bool;
  paren : int;  (** the byte of the opening parenthesis *)
  close : int;  (** the byte of the matching closing parenthesis *)
}

let kind_name (kind : Index.kind) =
  match kind with
  | Index.Function -> Some "function"
  | Index.Parameter -> Some "parameter"
  | Index.Variable -> Some "variable"
  | Index.Global -> Some "global"
  | Index.Type_alias -> Some "type alias"
  | Index.Namespace | Index.Exec | Index.Require | Index.Intrinsic
  | Index.Annotation | Index.Include | Index.Unknown ->
      None

let slice (text : string) ~start ~stop =
  if start < 0 || stop > String.length text || start >= stop then ""
  else String.sub text start (stop - start)

(* The uses of the file the resolver resolves: a variable, a parameter, a
   function, a global or a type alias that the file uses and does not declare,
   and every name after a [#] that the compiler's table for the architecture
   holds (or one of the four forms its typing reads itself). A use whose bytes
   are not the name the index gives is left out, so a use is always what the
   file says. The count is of the intrinsics left out: a program that names one
   the table lacks is a program the compiler rejects, and no completion should
   offer it. *)
let uses_of (snapshot : Engine.snapshot) =
  let index = snapshot.index in
  let text = index.Index.text in
  let arch = Jide_jasmin.Arch.to_string snapshot.arch in
  let unknown = ref 0 in
  let uses =
    List.filter_map
      (fun ((occurrence : Index.occurrence), answer) ->
        let start = occurrence.span.Jide_lang.Span.start_byte
        and stop = occurrence.span.Jide_lang.Span.end_byte in
        let written = slice text ~start ~stop in
        match (occurrence.role, answer) with
        | Index.Prim, Resolve.Intrinsic ->
            let start =
              if String.starts_with ~prefix:"#" written then start + 1
              else start
            in
            let name = slice text ~start ~stop in
            if is_written_name name && start >= 1 && text.[start - 1] = '#' then
              if
                Jide_jasmin.Intrinsics.resolve ~arch name <> None
                || List.mem name Complete.typing_forms
              then
                Some { name; start; stop; kind = "intrinsic"; intrinsic = true }
              else (
                incr unknown;
                None)
            else None
        | ( (Index.Call | Index.Var | Index.Assigned | Index.Type),
            Resolve.Resolved d ) -> (
            match kind_name d.Index.kind with
            | Some kind when is_written_name written ->
                let kind =
                  if String.contains written ':' then "namespaced " ^ kind
                  else kind
                in
                Some { name = written; start; stop; kind; intrinsic = false }
            | _ -> None)
        | _ -> None)
      (Resolve.answers snapshot.resolve index.Index.file)
  in
  (uses, !unknown)

(* The calls with a non-empty argument list the file writes, with the byte of
   each parenthesis. A call is a function the resolver resolves, or an
   intrinsic the compiler's table knows; the rest has no signature to ask
   for. *)
let calls_of (snapshot : Engine.snapshot) ~max_args =
  let index = snapshot.index in
  let text = index.Index.text in
  let arch = Jide_jasmin.Arch.to_string snapshot.arch in
  let skipped = ref 0 in
  let calls =
    List.filter_map
      (fun ((occurrence : Index.occurrence), answer) ->
        let start = occurrence.span.Jide_lang.Span.start_byte
        and stop = occurrence.span.Jide_lang.Span.end_byte in
        let callee, intrinsic =
          match (occurrence.role, answer) with
          | Index.Call, Resolve.Resolved d when d.Index.kind = Index.Function ->
              (Some (slice text ~start ~stop), false)
          | Index.Prim, Resolve.Intrinsic ->
              let start =
                if String.starts_with ~prefix:"#" (slice text ~start ~stop) then
                  start + 1
                else start
              in
              let name = slice text ~start ~stop in
              if
                start >= 1
                && text.[start - 1] = '#'
                && Jide_jasmin.Intrinsics.resolve ~arch name <> None
              then (Some name, true)
              else (None, true)
          | _ -> (None, false)
        in
        match callee with
        | Some callee when is_written_name callee -> (
            let rec after index =
              if index < String.length text && is_blank text.[index] then
                after (index + 1)
              else index
            in
            let paren = after stop in
            if paren >= String.length text || text.[paren] <> '(' then None
            else
              match matching_close text paren with
              | None ->
                  incr skipped;
                  None
              | Some close ->
                  let arguments = slice text ~start:(paren + 1) ~stop:close in
                  if String.for_all is_blank arguments then None
                  else if String.length arguments > max_args then (
                    incr skipped;
                    None)
                  else Some { callee; intrinsic_call = intrinsic; paren; close }
            )
        | _ -> None)
      (Resolve.answers snapshot.resolve index.Index.file)
  in
  (calls, !skipped)

(* ------------------------------------------------------------------ *)
(* The three checks *)

let describe_lengths missing =
  String.concat "," (List.map string_of_int missing)

(* Delete the name of [use] and type it back. [missing] collects the prefix
   lengths at which completion did not offer it. *)
let retype session ~mode (use : use) =
  let word = use.name in
  let length = String.length word in
  let text = session.original in
  let line = line_of text use.start in
  let check = "retype" in
  let missing = ref [] and raised = ref None in
  (try
     for k = 0 to length do
       keystroke session mode
         (splice text ~start:use.start ~stop:use.stop (String.sub word 0 k));
       match
         ask session (fun snapshot ~text ->
             session.server.completion snapshot ~text ~byte:(use.start + k))
       with
       | Answer labels ->
           (* Before its sign letter is typed, a signed vector spelling is
              offered as its unsigned twin, which the compiler takes as the
              same suffix. *)
           let unsigned =
             if use.intrinsic then
               Option.value ~default:word
                 (Jide_engine.Complete.unsigned_spelling word)
             else word
           in
           if not (List.mem word labels || List.mem unsigned labels) then
             missing := k :: !missing
       | No_answer -> missing := k :: !missing
       | Raised message ->
           raised := Some message;
           missing := k :: !missing
     done
   with exn -> raised := Some (Printexc.to_string exn));
  let missing = List.rev !missing in
  let key =
    Printf.sprintf "%s %s %s" check
      (if use.intrinsic then "intrinsic" else "name")
      (mode_name mode)
  in
  note_tally session key ~asks:(length + 1)
    ~failed:(missing <> [] || !raised <> None);
  (match (missing, !raised) with
  | [], None -> ()
  | _ ->
      note_failure session ~line
        ~name:(if use.intrinsic then "#" ^ word else word)
        ~check ~mode
        (Printf.sprintf "%s not offered at prefix length %s of %d%s"
           (if use.intrinsic then "the intrinsic" else use.kind)
           (describe_lengths missing) length
           (match !raised with
           | None -> ""
           | Some message -> "; raised " ^ message)));
  set_text session text;
  converge session ~mode ~line ~name:word

(* Delete the argument list of [call], parentheses included, and type it
   back. After each byte from the opening parenthesis on, signature help must
   name the callee and count the commas typed. *)
let retype_call session ~mode (call : call) =
  let text = session.original in
  let typed = slice text ~start:call.paren ~stop:(call.close + 1) in
  let length = String.length typed in
  let line = line_of text call.paren in
  let check = "calls" in
  let problems = ref [] and asked = ref 0 in
  (try
     for k = 1 to length - 1 do
       keystroke session mode
         (splice text ~start:call.paren ~stop:(call.close + 1)
            (String.sub typed 0 k));
       match expected_active typed k with
       | None -> ()
       | Some expected -> (
           incr asked;
           let at = Printf.sprintf "after %S" (String.sub typed 0 k) in
           match
             ask session (fun snapshot ~text ->
                 session.server.signature snapshot ~text ~byte:(call.paren + k))
           with
           | No_answer ->
               problems := Printf.sprintf "%s: no signature" at :: !problems
           | Raised message ->
               problems :=
                 Printf.sprintf "%s: raised %s" at message :: !problems
           | Answer None ->
               problems := Printf.sprintf "%s: no signature" at :: !problems
           | Answer (Some signature) ->
               if not (String.equal signature.Complete.callee call.callee) then
                 problems :=
                   Printf.sprintf "%s: callee %s, not %s" at
                     signature.Complete.callee call.callee
                   :: !problems
               else if signature.Complete.active <> expected then
                 problems :=
                   Printf.sprintf "%s: active parameter %d, not %d" at
                     signature.Complete.active expected
                   :: !problems)
     done
   with exn -> problems := ("raised " ^ Printexc.to_string exn) :: !problems);
  let problems = List.rev !problems in
  let key = Printf.sprintf "%s %s" check (mode_name mode) in
  note_tally session key ~asks:!asked ~failed:(problems <> []);
  (match problems with
  | [] -> ()
  | first :: _ ->
      note_failure session ~line
        ~name:((if call.intrinsic_call then "#" else "") ^ call.callee)
        ~check ~mode
        (Printf.sprintf "%d of %d positions; first %s" (List.length problems)
           !asked first));
  set_text session text;
  converge session ~mode ~line ~name:call.callee

(* ------------------------------------------------------------------ *)
(* One document *)

let take_sample rng count items =
  let items = Array.of_list items in
  for index = Array.length items - 1 downto 1 do
    let other = Random.State.int rng (index + 1) in
    let kept = items.(index) in
    items.(index) <- items.(other);
    items.(other) <- kept
  done;
  List.filteri (fun index _ -> index < count) (Array.to_list items)

let arch_of_path (path : string) =
  let name = match H.arch_of path with "risc-v" -> "riscv" | name -> name in
  match Jide_jasmin.Arch.of_string name with
  | Some arch -> arch
  | None -> Jide_jasmin.Arch.X86_64

(* [session_over] runs the whole sample over one document and returns what it
   found. [path] is the document's own path; [rel] is how reports spell it. *)
let run_document ~(config : config) ~(server : server)
    ~(make_engine : unit -> Engine.t) ?root ~(path : string) ~(rel : string)
    (text : string) =
  let engine = make_engine () in
  Engine.set_settings engine
    { Engine.default_settings with arch = arch_of_path path };
  Option.iter (fun root -> Engine.set_root engine (Some root)) root;
  let uri = Jide_lang.Uri.to_string (Jide_lang.Uri.of_path path) in
  Engine.open_document engine ~uri ~version:1 ~text;
  let session =
    {
      server;
      engine;
      uri;
      rel;
      original = text;
      baseline = None;
      version = 1;
      result = empty_result;
    }
  in
  (match (Engine.check engine ~uri, Engine.parsed_snapshot engine ~uri) with
  | Some _, Some snapshot ->
      session.baseline <- verdict session;
      let rng = Random.State.make [| config.seed; fnv1a rel |] in
      let uses, unknown = uses_of snapshot in
      for _ = 1 to unknown do
        note_skip session "an intrinsic the compiler's table does not hold"
      done;
      let names = List.filter (fun use -> not use.intrinsic) uses
      and prims = List.filter (fun use -> use.intrinsic) uses in
      let names = take_sample rng config.names names
      and prims = take_sample rng config.intrinsics prims in
      let calls, too_long = calls_of snapshot ~max_args:config.max_args in
      let calls = take_sample rng config.calls calls in
      for _ = 1 to too_long do
        note_skip session "a call whose list is too long or holds a string"
      done;
      let sorted_uses =
        List.sort (fun a b -> compare a.start b.start) (names @ prims)
      and sorted_calls = List.sort (fun a b -> compare a.paren b.paren) calls in
      List.iter
        (fun use ->
          session.result <-
            {
              session.result with
              kinds = add_count use.kind 1 session.result.kinds;
            };
          List.iter (fun mode -> retype session ~mode use) config.modes)
        sorted_uses;
      List.iter
        (fun call ->
          session.result <-
            {
              session.result with
              kinds =
                add_count
                  (if call.intrinsic_call then "intrinsic call" else "call")
                  1 session.result.kinds;
            };
          List.iter (fun mode -> retype_call session ~mode call) config.modes)
        sorted_calls
  | Some _, None -> note_skip session "a file that never parsed"
  | None, _ -> note_skip session "a file the engine did not open");
  session.result

(* ------------------------------------------------------------------ *)
(* The corpus *)

let read_file path =
  try Some (In_channel.with_open_bin path In_channel.input_all)
  with Sys_error _ -> None

let tally_line ~(label : string) (tally : tally) =
  Printf.sprintf "%-28s %6d samples %8d asked %5d failed" label tally.samples
    tally.asks tally.failed

let report ~(result : file_result) ~(files : int) =
  H.say "%d files" files;
  let order key =
    let check, rest =
      match String.index_opt key ' ' with
      | Some at ->
          ( String.sub key 0 at,
            String.sub key (at + 1) (String.length key - at - 1) )
      | None -> (key, "")
    in
    (check, rest)
  in
  List.iter
    (fun (key, tally) -> H.say "%s" (tally_line ~label:key tally))
    (List.sort
       (fun (a, _) (b, _) -> compare (order a) (order b))
       result.tallies);
  List.iter
    (fun (kind, count) -> H.say "sampled %-24s %6d" kind count)
    (List.sort compare result.kinds);
  List.iter
    (fun (reason, count) -> H.say "skipped %d: %s" count reason)
    (List.sort compare result.skipped);
  List.iter
    (fun (failure : failure) ->
      H.say "FAIL %s %s %s:%d %s: %s" failure.check failure.mode failure.file
        failure.line failure.name failure.detail)
    result.failures

let failed (result : file_result) = result.failures <> []

(* ------------------------------------------------------------------ *)
(* The self-test *)

let failures_seen = ref 0

let check name condition =
  if not condition then (
    incr failures_seen;
    Printf.printf "FAIL %s\n%!" name)

(* A program with every kind of use the sample asks about: a global, a
   function with parameters and a local, a namespace and a namespaced call, a
   call with three arguments, a nested call and an intrinsic call. *)
let program =
  String.concat "\n"
    [
      "param int rounds = 4;";
      "u64 mask = 255;";
      "";
      "namespace Util {";
      "  fn twice(reg u64 v) -> reg u64 {";
      "    reg u64 r;";
      "    r = v;";
      "    r += v;";
      "    return r;";
      "  }";
      "}";
      "";
      "fn add3(reg u64 first, reg u64 second, reg u64 third) -> reg u64 {";
      "  reg u64 sum;";
      "  sum = first;";
      "  sum += second;";
      "  sum += third;";
      "  return sum;";
      "}";
      "";
      "export fn main(reg u64 left, reg u64 right) -> reg u64 {";
      "  reg u64 total;";
      "  total = add3(left, Util::twice(right), left);";
      "  total = #MOV(total);";
      "  total += rounds;";
      "  total &= mask;";
      "  return total;";
      "}";
      "";
    ]

let self_config =
  {
    seed = 1;
    names = 1000;
    intrinsics = 1000;
    calls = 1000;
    modes = [ Fast; Slow ];
    max_args = 120;
  }

let self_path = "/retype-selftest/main.jazz"

let run_self ?(make_engine = fun () -> Engine.create ()) ?(text = program)
    server =
  run_document ~config:self_config ~server ~make_engine ~path:self_path
    ~rel:"main.jazz" text

let count_failures ?check ?name (result : file_result) =
  List.length
    (List.filter
       (fun (failure : failure) ->
         (match check with None -> true | Some c -> failure.check = c)
         && match name with None -> true | Some n -> failure.name = n)
       result.failures)

let tally_of (result : file_result) key =
  match List.assoc_opt key result.tallies with
  | Some tally -> tally
  | None -> { samples = 0; asks = 0; failed = 0 }

let selftest () =
  (* The pieces the checks stand on. *)
  check "commas: none typed yet" (expected_active "(a, b)" 2 = Some 0);
  check "commas: one top-level comma" (expected_active "(a, b)" 4 = Some 1);
  check "commas: a nested call's commas are not the list's"
    (expected_active "(f(a, b), c)" 7 = None
    && expected_active "(f(a, b), c)" 8 = Some 0
    && expected_active "(f(a, b), c)" 9 = Some 1);
  check "commas: a bracket hides its commas"
    (expected_active "(a[1, 2], c)" 6 = Some 0
    && expected_active "(a[1, 2], c)" 10 = Some 1);
  check "close: the matching parenthesis"
    (matching_close "f(a, g(b)) + 1" 1 = Some 9);
  check "close: a string is refused" (matching_close "f(\"a\", b)" 1 = None);
  check "name: a namespaced name is written"
    (is_written_name "A::b"
    && (not (is_written_name "A:"))
    && not (is_written_name ""));
  check "sample: the same seed names the same uses"
    (let rng () = Random.State.make [| 1; fnv1a "a.jazz" |] in
     take_sample (rng ()) 3 [ 1; 2; 3; 4; 5; 6; 7; 8 ]
     = take_sample (rng ()) 3 [ 1; 2; 3; 4; 5; 6; 7; 8 ]);

  (* The server as it is: nothing to report, and the sample is not empty. *)
  let clean = run_self real in

  check "real server: no failure" (clean.failures = []);
  List.iter
    (fun key ->
      check
        (Printf.sprintf "real server: %s was asked" key)
        ((tally_of clean key).samples > 0 && (tally_of clean key).asks > 0))
    [
      "retype name fast";
      "retype name slow";
      "retype intrinsic fast";
      "retype intrinsic slow";
      "calls fast";
      "calls slow";
      "converge fast";
      "converge slow";
    ];
  List.iter
    (fun kind ->
      check
        (Printf.sprintf "real server: a %s was sampled" kind)
        (List.mem_assoc kind clean.kinds))
    [
      "variable";
      "parameter";
      "function";
      "global";
      "namespaced function";
      "intrinsic";
      "call";
      "intrinsic call";
    ];

  (* Negative controls. Each damages one thing the server does, and the run
     must report it. *)
  let drops names =
    {
      real with
      completion =
        (fun snapshot ~text ~byte ->
          List.filter
            (fun label -> not (List.mem label names))
            (real.completion snapshot ~text ~byte));
    }
  in
  let dropped = run_self (drops [ "add3" ]) in
  check "negative control: a completion that drops a name is reported"
    (count_failures ~check:"retype" ~name:"add3" dropped > 0);
  check "negative control: only the dropped name is reported"
    (count_failures ~check:"retype" dropped
    = count_failures ~check:"retype" ~name:"add3" dropped);
  check "negative control: a dropped name is reported in both timings"
    (List.for_all
       (fun mode ->
         List.exists
           (fun (failure : failure) ->
             failure.mode = mode_name mode && failure.name = "add3")
           dropped.failures)
       [ Fast; Slow ]);
  check "negative control: a dropped intrinsic is reported"
    (count_failures ~check:"retype" ~name:"#MOV" (run_self (drops [ "MOV" ]))
    > 0);
  check "negative control: a dropped namespaced name is reported"
    (count_failures ~check:"retype" ~name:"Util::twice"
       (run_self (drops [ "Util::twice" ]))
    > 0);
  let drops_empty =
    {
      real with
      completion =
        (fun snapshot ~text ~byte ->
          if byte > 0 && is_ident_char text.[byte - 1] then
            real.completion snapshot ~text ~byte
          else []);
    }
  in
  check
    "negative control: a completion that answers nothing for an empty prefix \
     is reported"
    (count_failures ~check:"retype" (run_self drops_empty) > 0);
  let ignores_text =
    {
      real with
      completion =
        (fun (snapshot : Engine.snapshot) ~text:_ ~byte ->
          List.map
            (fun (item : Complete.item) -> item.Complete.label)
            (Complete.completion ~arch:snapshot.arch ~index:snapshot.index
               ~resolve:snapshot.resolve ~byte ())
              .Complete.items);
    }
  in
  check
    "negative control: a completion that ignores the edited text is reported"
    (count_failures ~check:"retype" (run_self ignores_text) > 0);
  let latest_snapshot =
    { real with snapshot = (fun engine ~uri -> Engine.snapshot engine ~uri) }
  in
  check
    "negative control: reading the latest snapshot instead of the last one \
     that parsed is reported"
    (count_failures ~check:"retype" (run_self latest_snapshot) > 0);
  let no_answer = { real with snapshot = (fun _ ~uri:_ -> None) } in
  check "negative control: no snapshot is a failure at every prefix"
    (let result = run_self no_answer in
     count_failures ~check:"retype" result > 0
     && count_failures ~check:"calls" result > 0);
  check "negative control: the real server's calls are not reported"
    (count_failures ~check:"calls" clean = 0);
  let signature_with f =
    {
      real with
      signature =
        (fun snapshot ~text ~byte ->
          Option.map f (real.signature snapshot ~text ~byte));
    }
  in
  check "negative control: an active parameter stuck at zero is reported"
    (count_failures ~check:"calls"
       (run_self
          (signature_with (fun (s : Complete.signature) ->
               { s with Complete.active = 0 })))
    > 0);
  check "negative control: an active parameter one too high is reported"
    (count_failures ~check:"calls"
       (run_self
          (signature_with (fun (s : Complete.signature) ->
               { s with Complete.active = s.Complete.active + 1 })))
    > 0);
  check "negative control: a wrong callee is reported"
    (count_failures ~check:"calls"
       (run_self
          (signature_with (fun (s : Complete.signature) ->
               { s with Complete.callee = s.Complete.callee ^ "_" })))
    > 0);
  check "negative control: no signature help is reported"
    (count_failures ~check:"calls"
       (run_self { real with signature = (fun _ ~text:_ ~byte:_ -> None) })
    > 0);

  (* A check that remembers an edit. The diagnostics it gives once the text is
     back are not the ones it gave before, which is what [converge] sees. *)
  let leaky_engine () =
    let seen_other = ref false in
    Engine.create
      ~check:(fun ~read ~context ~arch ~call_conv ~file ~text ~idirs ->
        if not (String.equal text program) then seen_other := true;
        let result =
          Jide_jasmin.Adapter.check ~resolve:read ~context arch call_conv ~file
            ~text ~idirs
        in
        if !seen_other && String.equal text program then
          {
            result with
            Jide_jasmin.Adapter.diagnostics =
              Jide_lang.Diagnostic.make ~severity:Jide_lang.Diagnostic.Warning
                (Jide_lang.Span.make ~start_byte:0 ~end_byte:1)
                "left over from an edit"
              :: result.Jide_jasmin.Adapter.diagnostics;
          }
        else result)
      ()
  in
  let leaked = run_self ~make_engine:leaky_engine real in
  check "negative control: a check that remembers an edit is reported"
    (count_failures ~check:"converge" leaked > 0);

  (* A document with nothing to sample adds no tally, so a corpus of such
     files cannot pass for a measurement. *)
  let broken = run_self ~text:"fn (((" real in
  check "a document with no use adds no tally"
    (broken.tallies = [] && broken.failures = []);

  if !failures_seen = 0 then Printf.printf "retype: selftest passed\n%!"
  else (
    Printf.printf "retype: %d selftest failure(s)\n%!" !failures_seen;
    exit 1)

(* ------------------------------------------------------------------ *)
(* The command line *)

let modes_of = function
  | "fast" -> [ Fast ]
  | "slow" -> [ Slow ]
  | "both" -> [ Fast; Slow ]
  | other -> H.die "--mode wants fast, slow or both, not %S" other

let run_corpus (args : H.args) =
  H.name := "retype";
  let config =
    {
      seed = H.int_arg args "--seed" ~default:1;
      names = H.int_arg args "--names" ~default:6;
      intrinsics = H.int_arg args "--intrinsics" ~default:2;
      calls = H.int_arg args "--calls" ~default:3;
      modes = modes_of (Option.value ~default:"both" (args.value "--mode"));
      max_args = H.int_arg args "--max-args" ~default:120;
    }
  in
  let roots = List.map H.directory args.positional in
  let files =
    List.concat_map
      (fun root ->
        List.map
          (fun relative -> (root, relative))
          (H.files ~suffixes:[ ".jazz"; ".jinc" ] root))
      roots
  in
  if files = [] then
    H.die "no .jazz or .jinc file under %s" (String.concat " " args.positional);
  (* The controls first: a harness that cannot see a planted defect says
     nothing about the corpus. *)
  selftest ();
  let results =
    H.parallel ~jobs:(H.jobs args)
      (fun (root, relative) ->
        let path = Filename.concat root relative in
        match read_file path with
        | None -> failwith ("cannot read " ^ path)
        | Some text ->
            run_document ~config ~server:real
              ~make_engine:(fun () -> Engine.create ())
              ~root ~path
              ~rel:
                (if List.length roots = 1 then relative
                 else Filename.concat (Filename.basename root) relative)
              text)
      files
  in
  let total = ref empty_result and broken = ref 0 in
  List.iter2
    (fun (root, relative) result ->
      match result with
      | Ok result -> total := merge !total result
      | Error why ->
          incr broken;
          H.warn "%s: the run did not finish (%s)"
            (Filename.concat root relative)
            why)
    files results;
  if !broken > 0 then H.die "%d file(s) did not finish" !broken;
  report ~result:!total ~files:(List.length files);
  if !total.tallies = [] then H.die "no use was sampled";
  if failed !total then (
    H.say "%d failure(s)" (List.length !total.failures);
    1)
  else (
    H.say
      "every sampled use was offered at every prefix, every call named at \
       every position, and every document converged";
    0)

let () =
  H.name := "retype";
  let args =
    H.parse_args ~usage ~flags:[ "--selftest" ]
      ~options:
        [
          "--seed";
          "--names";
          "--intrinsics";
          "--calls";
          "--mode";
          "--jobs";
          "--max-args";
        ]
      (List.tl (Array.to_list Sys.argv))
  in
  if args.flag "--selftest" then
    if args.positional <> [] then (
      prerr_endline usage;
      exit 2)
    else selftest ()
  else if args.positional = [] then (
    prerr_endline usage;
    exit 2)
  else exit (run_corpus args)
