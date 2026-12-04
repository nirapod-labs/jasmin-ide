(* The constant-time checks through the server, with the engine's own analysis
   and real child processes. The files lie in a fresh directory, because the
   engine and the checker read paths. A result is waited for the way the loop
   waits: select on the checks' descriptors, then poll, with a bound on the
   whole wait. The clock is the real one plus an offset a test moves forward
   to pass a debounce or a deadline without sleeping. *)

module Server = Jide_controller.Server

let failures = ref 0

let check name condition =
  if not condition then (
    incr failures;
    Printf.printf "FAIL %s\n%!" name)

let offset = ref 0.0
let now () = Unix.gettimeofday () +. !offset
let advance seconds = offset := !offset +. seconds

(* The analysis the executable wires: the engine's check, stored per uri. *)
let analysis engine : Server.analysis =
  let stored = Hashtbl.create 8 in
  let check ~uri =
    match Jide_engine.Engine.check engine ~uri with
    | None -> Hashtbl.remove stored uri
    | Some (analysis : Jide_engine.Engine.analysis) ->
        let required =
          List.map
            (fun (file : Jide_engine.Engine.required) ->
              {
                Server.uri = file.uri;
                text = file.text;
                diagnostics = file.diagnostics;
              })
            analysis.required
        in
        Hashtbl.replace stored uri
          (analysis.version, analysis.diagnostics, required)
  in
  {
    Server.check;
    diagnostics =
      (fun ~uri ->
        Option.map
          (fun (version, diagnostics, _) -> (version, diagnostics))
          (Hashtbl.find_opt stored uri));
    required =
      (fun ~uri ->
        match Hashtbl.find_opt stored uri with
        | Some (_, _, required) -> required
        | None -> []);
    forget = (fun ~uri -> Hashtbl.remove stored uri);
  }

let create ?timeout () =
  let engine = Jide_engine.Engine.create () in
  Server.create
    ~log:(fun _ -> ())
    ~engine ~analysis:(analysis engine) ~now ?constant_time_timeout:timeout ()

(* Files *)

let directory () =
  let base = Unix.realpath (Filename.get_temp_dir_name ()) in
  let rec fresh attempt =
    let path =
      Filename.concat base
        (Printf.sprintf "jide-ct-%d-%d-%d" (Unix.getpid ())
           (int_of_float (Unix.gettimeofday () *. 1000.) land 0xffffff)
           attempt)
    in
    match Unix.mkdir path 0o700 with
    | () -> path
    | exception Unix.Unix_error (Unix.EEXIST, _, _) -> fresh (attempt + 1)
  in
  fresh 0

let directories = ref []

let write_file path text =
  let channel = open_out_bin path in
  output_string channel text;
  close_out channel

(* A fresh directory holding [files], and the uri of each file by name. *)
let project files =
  let root = directory () in
  directories := root :: !directories;
  List.iter
    (fun (name, text) -> write_file (Filename.concat root name) text)
    files;
  let uri name =
    Jide_lang.Uri.to_string (Jide_lang.Uri.of_path (Filename.concat root name))
  in
  (root, uri)

let remove_directories () =
  List.iter
    (fun root ->
      Array.iter
        (fun name -> Sys.remove (Filename.concat root name))
        (Sys.readdir root);
      Unix.rmdir root)
    !directories

(* Programs. [failing] fails the checker at [key] on line 9 (counted from
   0), columns 20 to 23: [lookup] passes a secret to [index], whose
   signature says public. [passing] says public there, and passes. *)

let program ~signature =
  "#[ct = \"public \xc3\x97 public \xe2\x86\x92 public\"]\n\
   fn index(reg u64 i, reg u64 n) -> reg u64 {\n\
  \  reg u64 r = i;\n\
  \  if (i >= n) { r = 0; }\n\
  \  return r;\n\
   }\n\n\
   #[ct = \"" ^ signature
  ^ "\"]\n\
     export fn lookup(reg u64 key, reg u64 n) -> reg u64 {\n\
    \  reg u64 j = index(key, n);\n\
    \  return j;\n\
     }\n"

let failing = program ~signature:"secret \xc3\x97 public \xe2\x86\x92 secret"
let passing = program ~signature:"public \xc3\x97 public \xe2\x86\x92 public"

let unsigned =
  "export fn lookup(reg u64 key, reg u64 n) -> reg u64 {\n\
  \  reg u64 j = key;\n\
  \  j += n;\n\
  \  return j;\n\
   }\n"

(* Protocol *)

let request ?(params = `Assoc []) id method_ =
  Jsonrpc.Packet.Request
    (Jsonrpc.Request.create ~id:(`Int id) ~method_
       ~params:(Jsonrpc.Structured.t_of_yojson params)
       ())

let notification ?(params = `Assoc []) method_ =
  Jsonrpc.Packet.Notification
    (Jsonrpc.Notification.create ~method_
       ~params:(Jsonrpc.Structured.t_of_yojson params)
       ())

let send server packet = Server.handle_packet server packet

let initialize ?options server ~root =
  let fields =
    [
      ("capabilities", `Assoc []);
      ("rootUri", `String (Jide_lang.Uri.to_string (Jide_lang.Uri.of_path root)));
    ]
  in
  let fields =
    match options with
    | Some options -> fields @ [ ("initializationOptions", options) ]
    | None -> fields
  in
  ignore (send server (request ~params:(`Assoc fields) 1 "initialize"))

let did_open server ~uri ~text =
  send server
    (notification
       ~params:
         (`Assoc
           [
             ( "textDocument",
               `Assoc
                 [
                   ("uri", `String uri);
                   ("languageId", `String "jasmin");
                   ("version", `Int 1);
                   ("text", `String text);
                 ] );
           ])
       "textDocument/didOpen")

let did_change server ~uri ~version ~text =
  send server
    (notification
       ~params:
         (`Assoc
           [
             ( "textDocument",
               `Assoc [ ("uri", `String uri); ("version", `Int version) ] );
             ("contentChanges", `List [ `Assoc [ ("text", `String text) ] ]);
           ])
       "textDocument/didChange")

let did_close server ~uri =
  send server
    (notification
       ~params:(`Assoc [ ("textDocument", `Assoc [ ("uri", `String uri) ]) ])
       "textDocument/didClose")

let configure server value =
  send server
    (notification
       ~params:
         (`Assoc
           [
             ( "settings",
               `Assoc
                 [
                   ( "jasminIde",
                     `Assoc
                       [ ("constantTime", `Assoc [ ("check", `String value) ]) ]
                   );
                 ] );
           ])
       "workspace/didChangeConfiguration")

(* Pass the debounce and publish what is due. *)
let settle server =
  advance 0.3;
  Server.analyse_due server

(* Wait until no check runs, collecting what each poll publishes. The whole
   wait is bounded; a check still running at the end is a failure. *)
let rec select_once fds seconds =
  match Unix.select fds [] [] seconds with
  | readable, _, _ -> readable
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> select_once fds seconds

let wait ?(limit = 10.0) name server =
  let until = Unix.gettimeofday () +. limit in
  let rec loop packets =
    match Server.background_fds server with
    | [] -> packets
    | fds ->
        let left = until -. Unix.gettimeofday () in
        if left <= 0. then (
          check (name ^ ": the check ends within the bound") false;
          packets)
        else (
          ignore (select_once fds left);
          loop (packets @ Server.poll_background server))
  in
  loop []

let no_children () =
  match Unix.waitpid [ Unix.WNOHANG ] (-1) with
  | exception Unix.Unix_error (Unix.ECHILD, _, _) -> true
  | _ -> false

(* Publishes *)

let field name = function
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let publishes packets =
  List.filter_map
    (function
      | Jsonrpc.Packet.Notification notification
        when String.equal notification.Jsonrpc.Notification.method_
               "textDocument/publishDiagnostics" -> (
          match notification.params with
          | Some (`Assoc fields) -> Some (`Assoc fields)
          | _ -> None)
      | _ -> None)
    packets

let for_uri uri packets =
  List.filter
    (fun params -> field "uri" params = Some (`String uri))
    (publishes packets)

let version params =
  match field "version" params with Some (`Int v) -> Some v | _ -> None

let diagnostics params =
  match field "diagnostics" params with Some (`List items) -> items | _ -> []

let with_code code params =
  List.filter
    (fun diagnostic -> field "code" diagnostic = Some (`String code))
    (diagnostics params)

let findings = with_code "not-constant-time"

let start diagnostic =
  match field "range" diagnostic with
  | Some range -> (
      match field "start" range with
      | Some (`Assoc _ as start) -> (
          match (field "line" start, field "character" start) with
          | Some (`Int line), Some (`Int character) -> Some (line, character)
          | _ -> None)
      | _ -> None)
  | None -> None

(* One finding, from the checker, at [line] and [character]. *)
let one_finding_at ~line ~character params =
  match findings params with
  | [ finding ] ->
      start finding = Some (line, character)
      && field "source" finding = Some (`String "jasmin-ct")
  | _ -> false

let last = function
  | [] -> None
  | list -> Some (List.nth list (List.length list - 1))

(* Tests *)

(* A failing program is published with its finding once its check ends. An
   edit above the finding moves it with the text in the very publish of the
   new version, while the next check still runs. Fixing the signature takes
   the finding away once that check ends. *)
let test_finding_follows_the_text () =
  let root, uri = project [ ("lookup.jazz", failing) ] in
  let uri = uri "lookup.jazz" in
  let server = create () in
  initialize server ~root;
  ignore (did_open server ~uri ~text:failing);
  let first = for_uri uri (settle server) in
  check "failing: the typing result is published at once" (List.length first = 1);
  check "failing: a check runs" (List.length (Server.background_fds server) = 1);
  check "failing: the loop waits no longer than the check's limit"
    (match Server.time_to_next server with
    | Some seconds -> seconds > 0. && seconds <= 60.
    | None -> false);
  (match last (for_uri uri (wait "failing" server)) with
  | Some params ->
      check "failing: published for version 1" (version params = Some 1);
      check "failing: the finding is at the call"
        (one_finding_at ~line:9 ~character:20 params)
  | None -> check "failing: the result is published" false);
  check "failing: no check runs after it" (Server.background_fds server = []);
  check "failing: the loop may block" (Server.time_to_next server = None);
  let moved = "// lookup\n" ^ failing in
  ignore (did_change server ~uri ~version:2 ~text:moved);
  let published = for_uri uri (settle server) in
  (match published with
  | [ params ] ->
      check "edit: published for version 2" (version params = Some 2);
      check "edit: the finding is one line down"
        (one_finding_at ~line:10 ~character:20 params)
  | _ -> check "edit: one publish for the new version" false);
  check "edit: a new check runs" (List.length (Server.background_fds server) = 1);
  let after = for_uri uri (wait "edit" server) in
  check "edit: no publish loses the finding"
    (List.for_all (one_finding_at ~line:10 ~character:20) after);
  let fixed = "// lookup\n" ^ passing in
  ignore (did_change server ~uri ~version:3 ~text:fixed);
  ignore (settle server);
  (match last (for_uri uri (wait "fixed" server)) with
  | Some params ->
      check "fixed: published for version 3" (version params = Some 3);
      check "fixed: the finding is gone" (findings params = [])
  | None -> check "fixed: the passing result is published" false);
  ignore (did_close server ~uri)

let test_no_signature_no_check () =
  let root, uri = project [ ("plain.jazz", unsigned) ] in
  let uri = uri "plain.jazz" in
  let server = create () in
  initialize server ~root;
  ignore (did_open server ~uri ~text:unsigned);
  (match for_uri uri (settle server) with
  | [ params ] -> check "unsigned: published clean" (diagnostics params = [])
  | _ -> check "unsigned: one publish" false);
  check "unsigned: no check starts" (Server.background_fds server = []);
  check "unsigned: the loop may block" (Server.time_to_next server = None);
  ignore (did_close server ~uri)

let test_configuration_turns_checks_off_and_on () =
  let root, uri = project [ ("lookup.jazz", failing) ] in
  let uri = uri "lookup.jazz" in
  let server = create () in
  initialize server ~root;
  ignore (did_open server ~uri ~text:failing);
  ignore (settle server);
  check "on: the first result carries the finding"
    (match last (for_uri uri (wait "on" server)) with
    | Some params -> one_finding_at ~line:9 ~character:20 params
    | None -> false);
  (match for_uri uri (configure server "off") with
  | [ params ] ->
      check "off: the document is published again for its version"
        (version params = Some 1);
      check "off: without the finding" (findings params = [])
  | _ -> check "off: one publish for the document" false);
  check "off: no check runs" (Server.background_fds server = []);
  let moved = "// lookup\n" ^ failing in
  ignore (did_change server ~uri ~version:2 ~text:moved);
  (match for_uri uri (settle server) with
  | [ params ] ->
      check "off: an edit is published without it" (findings params = [])
  | _ -> check "off: one publish for the edit" false);
  check "off: an edit starts no check" (Server.background_fds server = []);
  check "auto: the setting itself publishes nothing"
    (for_uri uri (configure server "auto") = []);
  ignore (settle server);
  check "auto: a check runs again"
    (List.length (Server.background_fds server) = 1);
  check "auto: the finding returns"
    (match last (for_uri uri (wait "auto" server)) with
    | Some params -> one_finding_at ~line:10 ~character:20 params
    | None -> false);
  ignore (did_change server ~uri ~version:3 ~text:failing);
  ignore (settle server);
  check "off while running: a check runs"
    (List.length (Server.background_fds server) = 1);
  ignore (configure server "off");
  check "off while running: the check is killed"
    (Server.background_fds server = []);
  ignore (did_close server ~uri)

let test_initialization_options_turn_checks_off () =
  let root, uri = project [ ("lookup.jazz", failing) ] in
  let uri = uri "lookup.jazz" in
  let server = create () in
  initialize server ~root
    ~options:(`Assoc [ ("constantTime", `Assoc [ ("check", `String "off") ]) ]);
  ignore (did_open server ~uri ~text:failing);
  (match for_uri uri (settle server) with
  | [ params ] ->
      check "initialize off: published without a finding" (findings params = [])
  | _ -> check "initialize off: one publish" false);
  check "initialize off: no check starts" (Server.background_fds server = []);
  ignore (did_change server ~uri ~version:2 ~text:("\n" ^ failing));
  ignore (settle server);
  check "initialize off: an edit starts no check"
    (Server.background_fds server = []);
  check "initialize off: the loop may block" (Server.time_to_next server = None);
  ignore (did_close server ~uri)

(* [lookup] and its failing call live in a required file; the entry only
   calls it. *)
let library =
  "#[ct = \"public \xc3\x97 public \xe2\x86\x92 public\"]\n\
   fn index(reg u64 i, reg u64 n) -> reg u64 {\n\
  \  reg u64 r = i;\n\
  \  if (i >= n) { r = 0; }\n\
  \  return r;\n\
   }\n\n\
   #[ct = \"secret \xc3\x97 public \xe2\x86\x92 secret\"]\n\
   fn lookup(reg u64 key, reg u64 n) -> reg u64 {\n\
  \  reg u64 j = index(key, n);\n\
  \  return j;\n\
   }\n"

let entry =
  "require \"lib.jinc\"\n\n\
   #[ct = \"secret \xc3\x97 public \xe2\x86\x92 secret\"]\n\
   export fn run(reg u64 k, reg u64 n) -> reg u64 {\n\
  \  reg u64 r = lookup(k, n);\n\
  \  return r;\n\
   }\n"

let test_finding_in_a_closed_file () =
  let root, uri = project [ ("lib.jinc", library); ("main.jazz", entry) ] in
  let main = uri "main.jazz" and lib = uri "lib.jinc" in
  let server = create () in
  initialize server ~root;
  ignore (did_open server ~uri:main ~text:entry);
  ignore (settle server);
  let packets = wait "closed file" server in
  (match last (for_uri lib packets) with
  | Some params ->
      check "closed file: no version" (version params = None);
      check "closed file: the finding is at the call"
        (one_finding_at ~line:9 ~character:20 params)
  | None -> check "closed file: published against the required file" false);
  check "closed file: the entry holds no finding"
    (List.for_all (fun params -> findings params = []) (for_uri main packets));
  (match for_uri lib (configure server "off") with
  | [ params ] ->
      check "closed file: cleared when checks are off" (diagnostics params = [])
  | _ -> check "closed file: one clear when checks are off" false);
  ignore (configure server "auto");
  ignore (settle server);
  check "closed file: published again when checks are back"
    (match last (for_uri lib (wait "closed file, back" server)) with
    | Some params -> one_finding_at ~line:9 ~character:20 params
    | None -> false);
  let closing = did_close server ~uri:main in
  match for_uri lib closing with
  | [ params ] ->
      check "closed file: cleared with the entry" (diagnostics params = [])
  | _ -> check "closed file: one clear for the required file" false

(* With both files open, the finding shows in the required file's own
   document. Closing that document while the entry stays open puts the
   finding back against the file's uri, as if it had never been open. *)
let test_closing_a_required_file_keeps_its_finding () =
  let root, uri = project [ ("lib.jinc", library); ("main.jazz", entry) ] in
  let main = uri "main.jazz" and lib = uri "lib.jinc" in
  let server = create () in
  initialize server ~root;
  ignore (did_open server ~uri:main ~text:entry);
  ignore (did_open server ~uri:lib ~text:library);
  ignore (settle server);
  check "both open: one check for the program"
    (List.length (Server.background_fds server) = 1);
  let packets = wait "both open" server in
  (match last (for_uri lib packets) with
  | Some params ->
      check "both open: the document's own version" (version params = Some 1);
      check "both open: the finding is in the document"
        (one_finding_at ~line:9 ~character:20 params)
  | None -> check "both open: the required document is published" false);
  let closing = did_close server ~uri:lib in
  let later = settle server in
  let later = later @ wait "after close" server in
  (match last (for_uri lib (closing @ later)) with
  | Some params ->
      check "lib closed: the finding is published against the file"
        (one_finding_at ~line:9 ~character:20 params);
      check "lib closed: with no version" (version params = None)
  | None -> check "lib closed: something is published for it" false);
  ignore (did_close server ~uri:main)

(* Two checks run at a time. A third program waits for a free process and
   runs when one ends; a program closed while it waits never runs. *)
let test_a_third_program_waits () =
  let names = [ "a.jazz"; "b.jazz"; "c.jazz"; "d.jazz" ] in
  let root, uri = project (List.map (fun name -> (name, failing)) names) in
  let a = uri "a.jazz"
  and b = uri "b.jazz"
  and c = uri "c.jazz"
  and d = uri "d.jazz" in
  let server = create () in
  initialize server ~root;
  ignore (did_open server ~uri:a ~text:failing);
  ignore (did_open server ~uri:b ~text:failing);
  ignore (settle server);
  check "waiting: two checks run"
    (List.length (Server.background_fds server) = 2);
  ignore (did_open server ~uri:c ~text:failing);
  ignore (did_open server ~uri:d ~text:failing);
  ignore (settle server);
  check "waiting: still two checks run"
    (List.length (Server.background_fds server) = 2);
  ignore (did_close server ~uri:d);
  let packets = wait "waiting" server in
  List.iter
    (fun (name, uri) ->
      check
        ("waiting: " ^ name ^ " is published with its finding")
        (match last (for_uri uri packets) with
        | Some params -> one_finding_at ~line:9 ~character:20 params
        | None -> false))
    [ ("a", a); ("b", b); ("c", c) ];
  check "waiting: the closed program never runs" (for_uri d packets = []);
  List.iter (fun uri -> ignore (did_close server ~uri)) [ a; b; c ];
  check "waiting: no child is left" (no_children ())

(* An edit cancels the check that runs for the old text, and the old result
   is never shown. A descriptor is held open across the first start and
   released before the second, so the two checks cannot share a number. *)
let test_an_edit_cancels_the_running_check () =
  let root, uri = project [ ("lookup.jazz", failing) ] in
  let uri = uri "lookup.jazz" in
  let server = create () in
  initialize server ~root;
  ignore (did_open server ~uri ~text:failing);
  let placeholder = Unix.openfile "/dev/null" [ Unix.O_RDONLY ] 0 in
  let first = settle server in
  Unix.close placeholder;
  let old_fds = Server.background_fds server in
  check "cancel: a check runs" (List.length old_fds = 1);
  ignore (did_change server ~uri ~version:2 ~text:passing);
  let second = settle server in
  let new_fds = Server.background_fds server in
  check "cancel: one check runs after the edit" (List.length new_fds = 1);
  check "cancel: it is a new one"
    (List.for_all (fun fd -> not (List.mem fd old_fds)) new_fds);
  let rest = wait "cancel" server in
  check "cancel: the old finding is never published"
    (List.for_all
       (fun params -> findings params = [])
       (for_uri uri (first @ second @ rest)));
  ignore (did_close server ~uri)

(* A check that ends after its program changed, and before the change was
   analysed, is dropped: the next publish does not carry it. *)
let test_a_result_for_changed_text_is_dropped () =
  let root, uri = project [ ("lookup.jazz", failing) ] in
  let uri = uri "lookup.jazz" in
  let server = create () in
  initialize server ~root;
  ignore (did_open server ~uri ~text:failing);
  ignore (settle server);
  ignore (did_change server ~uri ~version:2 ~text:passing);
  let ended = wait "dropped" server in
  check "dropped: the ended check publishes nothing" (for_uri uri ended = []);
  (match for_uri uri (settle server) with
  | [ params ] ->
      check "dropped: the new version" (version params = Some 2);
      check "dropped: no finding is carried" (findings params = [])
  | _ -> check "dropped: one publish for the new version" false);
  check "dropped: the passing result shows no finding"
    (List.for_all
       (fun params -> findings params = [])
       (for_uri uri (wait "dropped, second" server)));
  ignore (did_close server ~uri)

let test_a_check_past_its_limit_is_stopped () =
  let root, uri = project [ ("lookup.jazz", failing) ] in
  let uri = uri "lookup.jazz" in
  let server = create ~timeout:0.001 () in
  initialize server ~root;
  ignore (did_open server ~uri ~text:failing);
  ignore (settle server);
  check "timeout: a check runs" (List.length (Server.background_fds server) = 1);
  advance 1.0;
  let packets = Server.poll_background server in
  check "timeout: the check is gone" (Server.background_fds server = []);
  (match for_uri uri packets with
  | [ params ] -> (
      check "timeout: published for version 1" (version params = Some 1);
      match with_code "constant-time-check-stopped" params with
      | [ stopped ] ->
          check "timeout: an information"
            (field "severity" stopped = Some (`Int 3));
          check "timeout: at the top of the file" (start stopped = Some (0, 0))
      | _ -> check "timeout: one stopped diagnostic" false)
  | _ -> check "timeout: one publish" false);
  ignore (did_close server ~uri)

let test_closing_the_last_document_cancels () =
  let root, uri = project [ ("lookup.jazz", failing) ] in
  let uri = uri "lookup.jazz" in
  let server = create () in
  initialize server ~root;
  ignore (did_open server ~uri ~text:failing);
  ignore (settle server);
  check "close: a check runs" (List.length (Server.background_fds server) = 1);
  (match for_uri uri (did_close server ~uri) with
  | [ params ] ->
      check "close: the document is cleared" (diagnostics params = [])
  | _ -> check "close: one clear" false);
  check "close: the check is cancelled" (Server.background_fds server = []);
  check "close: the loop may block" (Server.time_to_next server = None);
  check "close: no child is left" (no_children ())

(* [failing] with both signatures deleted: the program types and carries
   nothing to check. *)
let unsigned_failing =
  String.concat "\n"
    (List.filter
       (fun line -> not (String.starts_with ~prefix:"#[ct" line))
       (String.split_on_char '\n' failing))

(* Deleting every signature takes the finding down with the next publish,
   though no check runs to replace it. *)
let test_deleting_the_signatures_drops_the_finding () =
  let root, uri = project [ ("lookup.jazz", failing) ] in
  let uri = uri "lookup.jazz" in
  let server = create () in
  initialize server ~root;
  ignore (did_open server ~uri ~text:failing);
  ignore (settle server);
  check "unsigned: the first result carries the finding"
    (match last (for_uri uri (wait "unsigned" server)) with
    | Some params -> one_finding_at ~line:9 ~character:20 params
    | None -> false);
  ignore (did_change server ~uri ~version:2 ~text:unsigned_failing);
  (match for_uri uri (settle server) with
  | [ params ] ->
      check "unsigned: published for version 2" (version params = Some 2);
      check "unsigned: without the finding" (findings params = [])
  | _ -> check "unsigned: one publish for the new version" false);
  check "unsigned: no check runs" (Server.background_fds server = []);
  ignore (did_close server ~uri)

(* The same for a finding in a closed file: once the entry neither carries a
   signature nor requires the file, the file's finding is cleared. *)
let test_deleting_the_signatures_clears_a_closed_file () =
  let root, uri = project [ ("lib.jinc", library); ("main.jazz", entry) ] in
  let main = uri "main.jazz" and lib = uri "lib.jinc" in
  let server = create () in
  initialize server ~root;
  ignore (did_open server ~uri:main ~text:entry);
  ignore (settle server);
  check "unsigned closed: the finding is published against the file"
    (match last (for_uri lib (wait "unsigned closed" server)) with
    | Some params -> one_finding_at ~line:9 ~character:20 params
    | None -> false);
  ignore (did_change server ~uri:main ~version:2 ~text:unsigned);
  (match last (for_uri lib (settle server)) with
  | Some params ->
      check "unsigned closed: the file is cleared" (diagnostics params = [])
  | None -> check "unsigned closed: the file is published again" false);
  ignore (did_close server ~uri:main)

(* Two programs require one closed file and both find the same thing in it.
   The file shows the finding once, and closing one program leaves the
   finding the other still reports. *)
let test_a_closed_file_two_programs_require () =
  let root, uri =
    project [ ("lib.jinc", library); ("a.jazz", entry); ("b.jazz", entry) ]
  in
  let a = uri "a.jazz" and b = uri "b.jazz" and lib = uri "lib.jinc" in
  let server = create () in
  initialize server ~root;
  ignore (did_open server ~uri:a ~text:entry);
  ignore (did_open server ~uri:b ~text:entry);
  ignore (settle server);
  check "two programs: two checks run"
    (List.length (Server.background_fds server) = 2);
  check "two programs: the file shows the finding once"
    (match last (for_uri lib (wait "two programs" server)) with
    | Some params -> one_finding_at ~line:9 ~character:20 params
    | None -> false);
  (match last (for_uri lib (did_close server ~uri:a)) with
  | Some params ->
      check "two programs: closing one keeps the other's finding"
        (one_finding_at ~line:9 ~character:20 params)
  | None -> ());
  match last (for_uri lib (did_close server ~uri:b)) with
  | Some params ->
      check "two programs: closing both clears the file"
        (diagnostics params = [])
  | None -> check "two programs: the last close clears the file" false

(* A request that waits for a free process while its program stops typing
   never runs: it would check the text that no longer types, find nothing,
   and take the finding down. *)
let test_a_queued_check_for_changed_text_is_dropped () =
  let names = [ "a.jazz"; "b.jazz"; "c.jazz" ] in
  let root, uri = project (List.map (fun name -> (name, failing)) names) in
  let a = uri "a.jazz" and b = uri "b.jazz" and c = uri "c.jazz" in
  let server = create () in
  initialize server ~root;
  ignore (did_open server ~uri:c ~text:failing);
  ignore (settle server);
  check "queued: c carries its finding"
    (match last (for_uri c (wait "queued, c" server)) with
    | Some params -> one_finding_at ~line:9 ~character:20 params
    | None -> false);
  ignore (did_open server ~uri:a ~text:failing);
  ignore (did_open server ~uri:b ~text:failing);
  ignore (settle server);
  check "queued: two checks run" (List.length (Server.background_fds server) = 2);
  ignore (did_change server ~uri:c ~version:2 ~text:(failing ^ "\n"));
  ignore (settle server);
  check "queued: c waits" (List.length (Server.background_fds server) = 2);
  let broken =
    failing
    ^ "export fn broken() -> reg u64 {\n\
      \  reg u64 r;\n\
      \  r = nowhere;\n\
      \  return r;\n\
       }\n"
  in
  ignore (did_change server ~uri:c ~version:3 ~text:broken);
  (match for_uri c (settle server) with
  | [ params ] ->
      check "queued: the broken text keeps the finding"
        (one_finding_at ~line:9 ~character:20 params)
  | _ -> check "queued: one publish for the broken text" false);
  let packets = wait "queued" server in
  check "queued: no publish takes the finding down"
    (List.for_all (one_finding_at ~line:9 ~character:20) (for_uri c packets));
  List.iter (fun uri -> ignore (did_close server ~uri)) [ a; b; c ];
  check "queued: no child is left" (no_children ())

let test_shutdown_kills_checks () =
  let root, uri = project [ ("lookup.jazz", failing) ] in
  let uri = uri "lookup.jazz" in
  let server = create () in
  initialize server ~root;
  ignore (did_open server ~uri ~text:failing);
  ignore (settle server);
  check "shutdown: a check runs" (List.length (Server.background_fds server) = 1);
  ignore (send server (request 2 "shutdown"));
  check "shutdown: the check is killed" (Server.background_fds server = []);
  check "shutdown: no child is left" (no_children ());
  ignore (send server (notification "exit"))

let () =
  if not Jide_controller.Background.supported then
    print_endline "background jobs are not supported here; nothing to test"
  else (
    test_finding_follows_the_text ();
    test_no_signature_no_check ();
    test_configuration_turns_checks_off_and_on ();
    test_initialization_options_turn_checks_off ();
    test_finding_in_a_closed_file ();
    test_closing_a_required_file_keeps_its_finding ();
    test_a_third_program_waits ();
    test_an_edit_cancels_the_running_check ();
    test_a_result_for_changed_text_is_dropped ();
    test_a_check_past_its_limit_is_stopped ();
    test_closing_the_last_document_cancels ();
    test_deleting_the_signatures_drops_the_finding ();
    test_deleting_the_signatures_clears_a_closed_file ();
    test_a_closed_file_two_programs_require ();
    test_a_queued_check_for_changed_text_is_dropped ();
    test_shutdown_kills_checks ();
    check "the suite leaves no child" (no_children ());
    remove_directories ();
    if !failures = 0 then print_endline "all constant-time tests passed"
    else (
      Printf.printf "%d constant-time test(s) failed\n" !failures;
      exit 1))
