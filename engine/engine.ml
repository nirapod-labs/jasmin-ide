(* The engine: open documents, and the analysis of each one.

   The project file is found by walking up from the directory of the file
   being analysed, so two documents in one workspace may be under two
   different projects, and a document under neither is analysed with the
   defaults. *)

type settings = {
  arch : Jide_jasmin.Adapter.arch;
  call_conv : Jide_jasmin.Adapter.call_conv;
  idirs : (string * string) list;
}

type checker =
  read:(string -> string option) ->
  context:string list ->
  arch:Jide_jasmin.Adapter.arch ->
  call_conv:Jide_jasmin.Adapter.call_conv ->
  file:string ->
  text:string ->
  idirs:(string * string) list ->
  Jide_jasmin.Adapter.check_result

(* The context stage: [Context.of_file] with the engine's own entries, include
   paths and reader supplied. It is a value so that a test can replace it,
   the same way it replaces the check. *)
type context_stage =
  entries:string list ->
  idirs:(string -> (string * string) list) ->
  read:(string -> string option) ->
  string ->
  Context.t

(* What one analysis built from the text it read: the index over the untyped
   tree, the resolver over that index and the files it requires, and the typed
   facts the check left. These are the three a completion or a signature help
   reads, so they are kept beside the diagnostics rather than rebuilt when a
   request arrives. The typed facts live here and nowhere else: the check puts
   them in this one value, and the navigation answers read them from it. *)
type snapshot = {
  index : Index.t;
  resolve : Resolve.t;
  facts : Jide_jasmin.Facts.t;
  arch : Jide_jasmin.Adapter.arch;
}

type required = {
  uri : string;
  text : string;
  diagnostics : Jide_lang.Diagnostic.t list;
}

type analysis = {
  uri : string;
  version : int;
  key : int * string;
  text : string;
  bom : int;
  snapshot : snapshot;
      (* The compiler's signature, kind and annotations are its [facts], so the
         navigation answers read [snapshot.facts] and there is one copy of them
         to keep in step with the text. *)
  context : Context.t;
  diagnostics : Jide_lang.Diagnostic.t list;
  required : required list;
  reads : (string * string option) list;
      (* Every path the check, the context stage and the resolver asked the
         reader for, each with a digest of what it answered ([None] for a path
         with no text). The analysis holds only while all of them still read
         the same. *)
}

type t = {
  documents : (string, Document.t) Hashtbl.t;
  analyses : (string, analysis) Hashtbl.t;
  parsed_snapshots : (string, snapshot) Hashtbl.t;
      (* The snapshot of the last analysis whose text parsed without an
         error, for each document. *)
  resolutions : (string, Resolve.t) Hashtbl.t;
      (* The resolution of an entry file, found by that file's normalised
         path. A resolution is what the navigation answers read, and building
         one parses the entry and every file it requires, so it is kept until
         something it was built from changes: a document opening, changing or
         closing, the settings, the root or the context entry. A [Resolve.t]
         is kept rather than a [Locate.t] because [Locate] reads [Engine] and
         not the other way round; wrapping one costs a table of the typed
         facts, and no parse. *)
  parsed : Resolve.cache;
      (* Every file a resolution parsed, by path: a file whose bytes have not
         changed is not parsed again by the next resolution that reads it,
         whichever entry it is read from. *)
  mutable root : string option;
  mutable base : settings;
  mutable project : Project.loaded option;
  projects : (string, Project.loaded) Hashtbl.t;
  mutable context_entry : string option;
  discovered : (string, string list) Hashtbl.t;
      (* The entries found under a directory the search is bounded by, keyed
         by that directory. [set_root] drops them with the root. *)
  folder_lists : (string, string list) Hashtbl.t;
      (* The folders under each project root, keyed by the root. Inference
         picks the folder of a [from NAME] from them. [set_root] drops
         them. *)
  inferred : (string, Infer.t) Hashtbl.t;
      (* What inference found for each entry, keyed by its normalised path.
         It depends on the text of the entry and of the files it requires, so
         [forget_resolutions] drops it. *)
  contexts : (string, Context.t) Hashtbl.t;
      (* The context of each file. [forget_resolutions] drops it with the
         inferred settings it was walked with. *)
  check : checker;
  context_stage : context_stage;
  mutable analysis_count : int;
}

(* The adapter's name table starts with x86-64 and [linux], and both are what
   a build without a project file runs on, so the option always holds. *)
let default_settings =
  {
    arch = Option.get (Jide_jasmin.Adapter.arch_of_string "x86-64");
    call_conv = Option.get (Jide_jasmin.Adapter.call_conv_of_string "linux");
    idirs = [];
  }

let adapter_check ~read ~context ~arch ~call_conv ~file ~text ~idirs =
  Jide_jasmin.Adapter.check ~resolve:read ~context arch call_conv ~file ~text
    ~idirs

let create ?(check = adapter_check) ?(context = Context.of_file) () =
  {
    documents = Hashtbl.create 16;
    analyses = Hashtbl.create 16;
    parsed_snapshots = Hashtbl.create 16;
    resolutions = Hashtbl.create 16;
    parsed = Resolve.cache ();
    root = None;
    base = default_settings;
    project = None;
    projects = Hashtbl.create 16;
    context_entry = None;
    discovered = Hashtbl.create 4;
    folder_lists = Hashtbl.create 4;
    inferred = Hashtbl.create 16;
    contexts = Hashtbl.create 16;
    check;
    context_stage = context;
    analysis_count = 0;
  }

(* The settings and the context both change what an analysis says, so an
   analysis made before them is not reused. The key a document is found by is
   its version and digest, which know nothing about either.

   A resolution is built from the same two, and from the text of every file
   it reads, so it is dropped with them. *)
let forget_resolutions t =
  Hashtbl.reset t.resolutions;
  Hashtbl.reset t.inferred;
  Hashtbl.reset t.contexts

let forget_analyses t =
  Hashtbl.reset t.analyses;
  Hashtbl.reset t.parsed_snapshots

(* The project a directory is under: the first [jasmin.json] at it or above
   it. Each directory is read once, so the documents of one directory don't
   walk the filesystem again. *)
let project_above t directory =
  match Hashtbl.find_opt t.projects directory with
  | Some loaded -> loaded
  | None ->
      let loaded = Project.load_above directory in
      Hashtbl.replace t.projects directory loaded;
      loaded

(* The project a document is analysed under: the nearest file above the
   directory the document is in. A document with nothing above it is the
   ordinary case, and no diagnostic is made for it. *)
let project_of t (document : Document.t) =
  match Document.path document with
  | None -> Option.value ~default:Project.absent t.project
  | Some path -> project_above t (Filename.dirname path)

(* The base settings. Each document's settings depend on its entry, so a
   caller that isn't looking at one document gets these. *)
let settings t = t.base

let set_settings t settings =
  if t.base <> settings then (
    t.base <- settings;
    forget_resolutions t;
    forget_analyses t)

let project t = t.project
let context_entry t = t.context_entry

let set_context_entry t entry =
  if t.context_entry <> entry then (
    t.context_entry <- entry;
    forget_resolutions t;
    forget_analyses t)

(* The project file a diagnostic belongs to, which is the file's own path when
   one was read and the bare name otherwise. *)
let uri_of_project (loaded : Project.loaded) =
  match loaded.Project.path with
  | Some path -> Jide_lang.Uri.to_string (Jide_lang.Uri.of_path path)
  | None -> Project.file_name

let project_diagnostics t =
  match t.project with
  | None -> []
  | Some loaded -> Project.diagnostics ~uri:(uri_of_project loaded) loaded

(* The project files are read once per directory, so a change to one, or one
   that appears or goes, is seen only when they are read again. The root's own
   project is found by the same walk as the documents'. Everything built under
   the old settings goes with them. *)
let reload_projects t =
  Hashtbl.reset t.projects;
  Hashtbl.reset t.discovered;
  Hashtbl.reset t.folder_lists;
  forget_resolutions t;
  forget_analyses t;
  match t.root with
  | None -> ()
  | Some directory -> t.project <- Some (project_above t directory)

let set_root t root =
  t.root <- root;
  Hashtbl.reset t.discovered;
  Hashtbl.reset t.folder_lists;
  Hashtbl.reset t.projects;
  forget_resolutions t;
  forget_analyses t;
  match root with
  | None -> t.project <- None
  | Some directory ->
      (* The root's own project, which is what [project] and
         [project_diagnostics] report. It is found by the same walk, so a root
         that holds no file but sits under one that does is under it. *)
      t.project <- Some (project_above t directory)

let root t = t.root

(* Lexical normalisation of an absolute path: empty components and "." fall
   away, and ".." removes the component before it. At the root ".." has
   nowhere to go, so it is dropped. Symbolic links are not followed here, so
   a path that does not exist yet still normalises; [resolve] follows them
   separately for the part of the path that exists. *)
let normalize_absolute path =
  let rec collect components kept =
    match components with
    | [] -> List.rev kept
    | ("" | ".") :: rest -> collect rest kept
    | ".." :: rest -> (
        match kept with
        | [] -> collect rest kept
        | _ :: kept -> collect rest kept)
    | component :: rest -> collect rest (component :: kept)
  in
  "/" ^ String.concat "/" (collect (String.split_on_char '/' path) [])

let is_within ~root path =
  let prefix = if String.equal root "/" then "/" else root ^ "/" in
  String.equal path root
  || String.length path >= String.length prefix
     && String.equal (String.sub path 0 (String.length prefix)) prefix

(* [path] with the part that exists resolved through the filesystem and the
   part that does not exist appended as text. A symbolic link in the existing
   part is therefore followed, and a path that does not exist yet still has a
   canonical form. A link whose target does not exist is treated as part of
   the text, because there is nothing to follow. *)
let canonical_absolute path =
  let rec split_existing suffix current =
    if Sys.file_exists current then (current, suffix)
    else
      let parent = Filename.dirname current in
      if String.equal parent current then (current, suffix)
      else split_existing (Filename.basename current :: suffix) parent
  in
  let existing, suffix = split_existing [] path in
  let base = try Unix.realpath existing with Unix.Unix_error _ -> existing in
  List.fold_left Filename.concat base suffix

(* [path] is relative to the workspace root when it is relative, and is
   accepted as it is when it is absolute and inside the root. The check is
   lexical first: a path is refused when its "." and ".." components,
   resolved in the text, would leave the root. It then repeats the check on
   the real path of the part of the path that exists, so a symbolic link
   that leaves the root is refused. Nothing is read, so a path that does not
   exist yet still resolves. *)
let resolve t path =
  match root t with
  | None -> Error "no workspace root is set"
  | Some root when Filename.is_relative root ->
      Error (Printf.sprintf "the workspace root `%s` is not absolute" root)
  | Some root ->
      let root = normalize_absolute root in
      let absolute =
        if Filename.is_relative path then Filename.concat root path else path
      in
      let absolute = normalize_absolute absolute in
      if
        is_within ~root absolute
        && is_within ~root:(canonical_absolute root)
             (canonical_absolute absolute)
      then Ok absolute
      else Error (Printf.sprintf "%s is outside the workspace root" path)

(* The key a document is found by. [Jide_lang.Uri] decides identity: the
   scheme is compared without case and the path is decoded, so the canonical
   text gives one key to [file:///tmp/a%20b.jazz] and [file:///tmp/a b.jazz].
   A [file] URI is rebuilt from the path it names, so an empty authority and
   [localhost] meet too, as they already do where the file is read. *)
let key_of uri =
  let parsed = Jide_lang.Uri.of_string uri in
  match Jide_lang.Uri.path parsed with
  | Some path -> Jide_lang.Uri.to_string (Jide_lang.Uri.of_path path)
  | None -> Jide_lang.Uri.to_string parsed

(* A resolution reads the text of every file a document requires, and its
   entry is read from that document's buffer, so a document opening, changing
   or closing can change what a resolution would say. The whole cache goes:
   an entry a change does not touch still required files that may have moved,
   and a resolution is cheap next to being wrong. *)
let open_document t ~uri ~version ~text =
  Hashtbl.reset t.resolutions;
  Hashtbl.replace t.documents (key_of uri) (Document.create ~uri ~version ~text)

let change_document t ~uri ~version ~text =
  match Hashtbl.find_opt t.documents (key_of uri) with
  | Some document ->
      Hashtbl.reset t.resolutions;
      Hashtbl.replace t.documents (key_of uri)
        (Document.with_text document ~version text)
  | None -> ()

let close_document t ~uri =
  Hashtbl.reset t.resolutions;
  Hashtbl.remove t.parsed_snapshots (key_of uri);
  Hashtbl.remove t.documents (key_of uri)

let document t ~uri =
  match Hashtbl.find_opt t.documents (key_of uri) with
  | Some document -> Some document
  | None -> None

let documents t =
  Hashtbl.fold (fun _ document acc -> document :: acc) t.documents []
  |> List.sort (fun a b -> String.compare (Document.uri a) (Document.uri b))

(* The version and the text a URI names, taken from the open buffer when
   there is one and from disk otherwise. Reading is on demand: a file may
   change between two calls, and nothing here caches the old bytes. *)
let current t ~uri =
  match Hashtbl.find_opt t.documents (key_of uri) with
  | Some document -> Some (Document.version document, Document.text document)
  | None -> (
      match Jide_lang.Uri.path (Jide_lang.Uri.of_string uri) with
      | None -> None
      | Some path -> (
          match Document.read_file path with
          | Ok text -> Some (0, text)
          | Error _ -> None))

let text t ~uri = Option.map snd (current t ~uri)

(* A file's version is the constant 0, so its status is enough: there is no
   need to read the bytes to answer this request. *)
let version t ~uri =
  match Hashtbl.find_opt t.documents (key_of uri) with
  | Some document -> Some (Document.version document)
  | None -> (
      match Jide_lang.Uri.path (Jide_lang.Uri.of_string uri) with
      | None -> None
      | Some path -> if Document.readable path then Some 0 else None)

let analysis_count t = t.analysis_count
let analysis t ~uri = Hashtbl.find_opt t.analyses (key_of uri)

(* What the last check of [uri] built, and nothing else: no digest, no check,
   no file read. The stored analysis is the one the check left, whether or not
   the document's text has changed since, which is the contract a caller that
   must not block on a check relies on. [None] means no analysis is stored for
   the uri, so the document was never checked (or what it was is gone). *)
let snapshot t ~uri =
  Option.map
    (fun (analysis : analysis) -> analysis.snapshot)
    (Hashtbl.find_opt t.analyses (key_of uri))

let parsed_snapshot t ~uri =
  match Hashtbl.find_opt t.analyses (key_of uri) with
  | Some analysis
    when List.exists
           (fun (diagnostic : Jide_lang.Diagnostic.t) ->
             Jide_lang.Diagnostic.is_parse_failure diagnostic)
           analysis.diagnostics -> (
      match Hashtbl.find_opt t.parsed_snapshots (key_of uri) with
      | Some snapshot -> Some snapshot
      | None -> Some analysis.snapshot)
  | Some analysis -> Some analysis.snapshot
  | None -> None

let context t ~uri =
  Option.map (fun (analysis : analysis) -> analysis.context) (analysis t ~uri)

(* An analysis can be reused while this key is unchanged. The digest is the
   hexadecimal MD5 from Stdlib.Digest: stable across runs and platforms, no
   extra library, and only has to detect a change in the bytes. *)
let digest text = Digest.to_hex (Digest.string text)

(* The key is the text's, whether the text is an open buffer's or a file's:
   [text] is what an analysis reads, so the key is [None] exactly when the
   analysis would have nothing to read. *)
let analysis_key t ~uri =
  match current t ~uri with
  | None -> None
  | Some (version, text) -> Some (version, digest text)

(* A document may start with a UTF-8 byte-order mark, which the lexer rejects.
   The three bytes are removed before the text is analysed and every span is
   shifted back by them, so a reader never sees the shift. *)
let strip_bom text =
  let length = String.length text in
  if
    length >= 3
    && Char.code text.[0] = 0xEF
    && Char.code text.[1] = 0xBB
    && Char.code text.[2] = 0xBF
  then (3, String.sub text 3 (length - 3))
  else (0, text)

let max_bytes = 8 * 1024 * 1024
let blank_span = Jide_lang.Span.make ~start_byte:0 ~end_byte:0

let internal_diagnostic message =
  Jide_lang.Diagnostic.make ~code:Jide_lang.Code.analysis_failed
    ~severity:Jide_lang.Diagnostic.Error blank_span message

let size_diagnostic =
  Jide_lang.Diagnostic.make ~code:Jide_lang.Code.file_too_large
    ~severity:Jide_lang.Diagnostic.Error blank_span
    (Printf.sprintf
       "the document is larger than %d bytes, so it is not analysed" max_bytes)

(* A warning carries a line number starting at 1 and byte columns counted
   from the start of that line, as the compiler prints them. The line index
   is built from the analysed text, and the byte-order mark, if any, is
   removed from the front of it, so every offset moves by the bytes removed. *)
let warning_span ~(text : string) ~bom (warning : Jide_jasmin.Warnings.t) =
  if warning.Jide_jasmin.Warnings.line <= 0 then blank_span
  else
    let index = Jide_lang.Line_index.create text in
    let line = warning.Jide_jasmin.Warnings.line - 1 in
    let start = Jide_lang.Line_index.line_start index line in
    let limit = Jide_lang.Line_index.line_end index line - start in
    let clamp column = start + min (max column 0) limit in
    Jide_lang.Span.shift
      (Jide_lang.Span.make
         ~start_byte:(clamp warning.Jide_jasmin.Warnings.start_column)
         ~end_byte:(clamp warning.Jide_jasmin.Warnings.end_column))
      bom

let diagnostic_of_warning ~text ~bom (warning : Jide_jasmin.Warnings.t) =
  Jide_lang.Diagnostic.make ~code:warning.Jide_jasmin.Warnings.code
    ~source:warning.Jide_jasmin.Warnings.source
    ~related:warning.Jide_jasmin.Warnings.related
    ~severity:Jide_lang.Diagnostic.Warning
    (warning_span ~text ~bom:0 warning)
    warning.Jide_jasmin.Warnings.message
  |> fun diagnostic -> Jide_lang.Diagnostic.shift diagnostic bom

let rank (diagnostic : Jide_lang.Diagnostic.t) =
  match diagnostic.Jide_lang.Diagnostic.severity with
  | Jide_lang.Diagnostic.Error -> 0
  | _ -> 1

let compare_diagnostics a b =
  match Int.compare (rank a) (rank b) with
  | 0 -> Jide_lang.Diagnostic.compare a b
  | order -> order

let shift_diagnostic ~bom (diagnostic : Jide_lang.Diagnostic.t) =
  Jide_lang.Diagnostic.shift diagnostic bom

let diagnostics_of_check ?(bom = 0) ~file ~text
    (result : Jide_jasmin.Adapter.check_result) =
  let warnings =
    List.filter
      (fun (warning : Jide_jasmin.Warnings.t) ->
        String.equal warning.Jide_jasmin.Warnings.file file)
      result.Jide_jasmin.Adapter.warnings
  in
  let diagnostics =
    List.map (shift_diagnostic ~bom) result.Jide_jasmin.Adapter.diagnostics
    @ List.map (diagnostic_of_warning ~text ~bom) warnings
  in
  List.stable_sort compare_diagnostics diagnostics

(* The uri a required file is published against. The check prints the path the
   [require] resolved to, which is absolute when the document's own path is;
   one printed relative to a relative document is resolved against that
   document, which is the directory the require read it in. An open document's
   own spelling wins over the path's, so a client that holds the file sees the
   diagnostics on the text it shows. *)
let required_uri t ~(document : Document.t) (file : string) =
  let path =
    if Filename.is_relative file then
      match Document.path document with
      | Some base when not (Filename.is_relative base) ->
          Filename.concat (Filename.dirname base) file
      | _ -> file
    else file
  in
  let uri =
    Jide_lang.Uri.to_string (Jide_lang.Uri.of_path (Index.normalise path))
  in
  match Hashtbl.find_opt t.documents (key_of uri) with
  | Some open_document -> Document.uri open_document
  | None -> uri

(* The uri a related place in another file is published under: the one the
   client opened the file with, when it has it open, so the editor finds the
   place in the buffer it shows and not in a second copy of the file named by
   a different spelling. *)
let respell_related t (diagnostic : Jide_lang.Diagnostic.t) =
  let respell (related : Jide_lang.Diagnostic.related) =
    match related.place with
    | Jide_lang.Diagnostic.Elsewhere { uri; start; stop } -> (
        match Hashtbl.find_opt t.documents (key_of uri) with
        | Some open_document ->
            {
              related with
              place =
                Jide_lang.Diagnostic.Elsewhere
                  { uri = Document.uri open_document; start; stop };
            }
        | None -> related)
    | Jide_lang.Diagnostic.Here _ -> related
  in
  { diagnostic with related = List.map respell diagnostic.related }

(* The files the check reached through a [require] that hold an error, each
   under the uri it is published by. The diagnostics are sorted as the
   document's are, so a caller publishes one file's set in source order. *)
let required_of_check t ~(document : Document.t)
    (result : Jide_jasmin.Adapter.check_result) =
  List.map
    (fun (entry : Jide_jasmin.Adapter.required) ->
      {
        uri = required_uri t ~document entry.Jide_jasmin.Adapter.file;
        text = entry.Jide_jasmin.Adapter.text;
        diagnostics =
          List.stable_sort compare_diagnostics
            (List.map (respell_related t) entry.Jide_jasmin.Adapter.diagnostics);
      })
    result.Jide_jasmin.Adapter.required

(* The .jazz files under a directory the search is bounded by. They are found
   once per directory: the set changes only with the root, and [set_root]
   drops it. *)
let discovered_entries t directory =
  match Hashtbl.find_opt t.discovered directory with
  | Some entries -> entries
  | None ->
      let entries = Context.entries_of_directory directory in
      Hashtbl.replace t.discovered directory entries;
      entries

(* The entry set the context rule uses: the client's own choice when it made
   one, and the entry list of the project above the document otherwise. When
   that list is empty the entries are the .jazz files under the project root
   or, without a project file above the document, under the workspace root
   ([Context.search_root] says which, and never looks above either). A
   document under neither has no entries, so it is checked alone. The rule
   itself is [Context.of_file]'s; this only says where its entries come
   from. *)
let entries t (document : Document.t) =
  match t.context_entry with
  | Some entry -> [ entry ]
  | None -> (
      let loaded = project_of t document in
      match loaded.Project.project.Project.entries with
      | [] -> (
          match Document.path document with
          | None -> []
          | Some file -> (
              let project = Option.map Filename.dirname loaded.Project.path in
              match Context.search_root ?workspace:t.root ?project file with
              | None -> []
              | Some directory -> discovered_entries t directory))
      | entries -> entries)

(* The text of a file: the editor's buffer when the file is open, the disk
   otherwise, which is what the compiler's own reader would find. The disk
   read is [Document.read_file]'s, so it is bounded and refuses anything that
   is not a regular file: a [require] of a device or a FIFO cannot make the
   analysis wait on it. *)
let read_file t path =
  let uri = Jide_lang.Uri.to_string (Jide_lang.Uri.of_path path) in
  match Hashtbl.find_opt t.documents (key_of uri) with
  | Some document -> Some (Document.text document)
  | None -> (
      match Document.read_file path with
      | Ok text -> Some text
      | Error _ -> None)

(* The folder inference searches for a document. It is the project root when
   a project file holds the document, else the workspace root, else the
   document's own folder. *)
let search_root t (document : Document.t) file =
  let loaded = project_of t document in
  let project = Option.map Filename.dirname loaded.Project.path in
  match Context.search_root ?workspace:t.root ?project file with
  | Some root -> Context.absolute root
  | None -> Filename.dirname (Context.absolute file)

let folders_under t root =
  match Hashtbl.find_opt t.folder_lists root with
  | Some folders -> folders
  | None ->
      let folders = Infer.folders root in
      Hashtbl.replace t.folder_lists root folders;
      folders

(* The architecture and bindings of an entry. The project's dependencies bind
   first, and a project that names none keeps the base's bindings.
   [JASMINPATH] binds after them, as the compiler binds it after its [-I]
   options. Inference adds only the names left unbound. *)
let inferred_for ?read t (document : Document.t) ~root entry =
  let key = Index.normalise entry in
  match (read, Hashtbl.find_opt t.inferred key) with
  | None, Some inferred -> inferred
  | _ ->
      let read = Option.value ~default:(read_file t) read in
      let project = (project_of t document).Project.project in
      let fixed arch =
        let own = Project.idirs project ~arch in
        Jide_jasmin.Adapter.with_jasmin_path
          (if own = [] then t.base.idirs else own)
      in
      let inferred =
        Infer.entry ~root ~folders:(folders_under t root) ~fixed
          ~default:t.base.arch ~read key
      in
      Hashtbl.replace t.inferred key inferred;
      inferred

(* The context of a document's file. The walk follows each entry's own
   bindings. A caller that passes [read] gets a fresh answer, read through it,
   and the caches take that answer. *)
let context_for ?read t (document : Document.t) file =
  let key = Index.normalise file in
  match (read, Hashtbl.find_opt t.contexts key) with
  | None, Some context -> context
  | _ ->
      let root = search_root t document file in
      let context =
        t.context_stage ~entries:(entries t document)
          ~idirs:(fun entry ->
            (inferred_for ?read t document ~root entry).idirs)
          ~read:(Option.value ~default:(read_file t) read)
          file
      in
      Hashtbl.replace t.contexts key context;
      context

(* A document takes the settings of the entry it is checked in. A document
   that no entry requires is its own entry. When the context stage fails, the
   document counts as alone here, and [context_of] reports the failure. *)
let settings_for ?read t (document : Document.t) =
  match Document.path document with
  | None ->
      { t.base with idirs = Jide_jasmin.Adapter.with_jasmin_path t.base.idirs }
  | Some file ->
      let root = search_root t document file in
      let entry =
        match context_for ?read t document file with
        | context -> Option.value ~default:file (Context.entry context)
        | exception _ -> file
      in
      let inferred = inferred_for ?read t document ~root entry in
      {
        arch = inferred.Infer.arch;
        call_conv = t.base.call_conv;
        idirs = inferred.Infer.idirs;
      }

(* What inference found for the entry a document is checked in, for a hover
   or a status line. *)
let inferred t ~uri =
  match Hashtbl.find_opt t.documents (key_of uri) with
  | None -> None
  | Some document -> (
      match Document.path document with
      | None -> None
      | Some file ->
          let root = search_root t document file in
          let entry =
            match context_for t document file with
            | context -> Option.value ~default:file (Context.entry context)
            | exception _ -> file
          in
          Some (entry, inferred_for t document ~root entry))

(* The resolution of a document: the entry file and every file it requires,
   each parsed and walked, with what every name in them stands for. It is what
   the four navigation answers read, and building it parses the whole project
   the document touches, so it is kept until something it was built from
   changes: [open_document], [change_document], [close_document],
   [set_settings], [set_context_entry] and [set_root] all drop the cache.

   The entry is the document's own path, because a byte a caller hands in is a
   byte of that text. A document that is not a file has no path, and nothing
   to read a [require] relative to, so it has no resolution and the navigation
   answers about it are the empty answer. *)
let resolution t ~uri =
  match Hashtbl.find_opt t.documents (key_of uri) with
  | None -> None
  | Some document -> (
      match Document.path document with
      | None -> None
      | Some path -> (
          let file = Index.normalise path in
          match Hashtbl.find_opt t.resolutions file with
          | Some resolved -> Some resolved
          | None ->
              let resolved =
                Resolve.of_text ~cache:t.parsed
                  ~idirs:(settings_for t document).idirs ~read:(read_file t)
                  ~file (Document.text document)
              in
              Hashtbl.replace t.resolutions file resolved;
              Some resolved))

(* The resolution of a file read as an entry, from the editor's buffer when it
   is open and the disk otherwise, kept with the documents' own. *)
let file_resolution t ~idirs path =
  let file = Index.normalise path in
  match Hashtbl.find_opt t.resolutions file with
  | Some resolved -> Some resolved
  | None -> (
      match read_file t file with
      | None -> None
      | Some text ->
          let resolved =
            Resolve.of_text ~cache:t.parsed ~idirs ~read:(read_file t) ~file
              text
          in
          Hashtbl.replace t.resolutions file resolved;
          Some resolved)

let project_resolutions t ~uri =
  match Hashtbl.find_opt t.documents (key_of uri) with
  | None -> []
  | Some document ->
      let idirs = (settings_for t document).idirs in
      let own = Option.map Index.normalise (Document.path document) in
      List.filter_map
        (fun entry ->
          if Some (Index.normalise entry) = own then None
          else file_resolution t ~idirs entry)
        (entries t document)

(* The context a document is checked in, or the file alone when the stage that
   works it out fails: an analysis still has to have one. *)
let alone_context (document : Document.t) =
  match Document.path document with
  | Some path -> Context.alone path
  | None -> Context.alone (Document.uri document)

(* The context [settings_for] found, from the cache it filled. A context stage
   that failed there left nothing in the cache, so it runs and fails again
   here, inside the analysis's catch-all. *)
let context_of t (document : Document.t) =
  match Document.path document with
  | None -> alone_context document
  | Some path -> context_for t document path

(* The snapshot of a text that yielded nothing to index. It stands for
   "analysed, and nothing came of it", which is what a document over
   [max_bytes] and a pipeline that raised both leave; [None] from {!snapshot}
   would say "never analysed" instead, which is a different thing.

   It is built once, at load time, from the empty text: [Resolve.of_text] on
   [""] is the one construction here that cannot depend on the document, and
   doing it eagerly keeps every path below total, because a fallback that had
   to build its own fallback could raise where the interface promises it
   cannot. The file name of the empty index is the document's, so a reader
   comparing [Index.file] sees the name it asked about. *)
let blank_snapshot =
  let file = "-" in
  let resolve = Resolve.of_text ~idirs:[] ~read:(fun _ -> None) ~file "" in
  let index =
    match Resolve.file resolve file with
    | Some index -> index
    | None -> fst (Index.of_text ~file "")
  in
  {
    index;
    resolve;
    facts = Jide_jasmin.Facts.empty;
    arch = Jide_jasmin.Arch.X86_64;
  }

let blank_snapshot_for ~(file : string) ~(arch : Jide_jasmin.Adapter.arch) =
  { blank_snapshot with index = { blank_snapshot.index with Index.file }; arch }

(* The index and the resolver of one analysed text, and the facts its check
   left. The index is the resolver's own for the document it resolved, so the
   document is parsed once for the two and not twice. The text is the
   document's, byte-order mark included: [Index.of_text] blanks the mark
   before the parser and keeps every range in the caller's own coordinates, so
   a byte that came from the line index is used as it arrives.

   This is the only place the index and the resolver are built. A request
   reads them back through {!snapshot} and never causes them to be built
   again. The resolver reads the files a [require] names through the engine's
   reader, so an open buffer comes before the disk, as it does for a check,
   and it resolves under the include paths the document's own project gives.

   A resolver that raises leaves the empty index of {!blank_snapshot_for}, and
   the facts go in all the same: they came from the check, which is a different
   stage, and the value holds one copy of them either way. *)
let snapshot_of t ~read ~idirs ~(file : string) ~(text : string)
    ~(facts : Jide_jasmin.Facts.t) ~(arch : Jide_jasmin.Adapter.arch) =
  let build () =
    let resolve = Resolve.of_text ~cache:t.parsed ~idirs ~read ~file text in
    let index =
      match Resolve.file resolve file with
      | Some index -> index
      | None -> fst (Index.of_text ~file text)
    in
    { index; resolve; facts; arch }
  in
  match build () with
  | snapshot -> snapshot
  | exception _ -> { (blank_snapshot_for ~file ~arch) with facts }

(* A reader that notes what it is asked for. The check, the context stage and
   the resolver all read through one of these, so the analysis knows every
   file its answer depends on. The first answer for a path is the one kept:
   the text of a file does not change inside one analysis. *)
let recording_reader t =
  let reads = Hashtbl.create 16 in
  let order = ref [] in
  let read path =
    let text = read_file t path in
    if not (Hashtbl.mem reads path) then (
      Hashtbl.replace reads path (Option.map digest text);
      order := path :: !order);
    text
  in
  let recorded () =
    List.rev_map (fun path -> (path, Hashtbl.find reads path)) !order
  in
  (read, recorded)

(* Whether a file an analysis read now reads differently, from an open buffer
   or from the disk. The document's own text is covered by its key, so only
   the files it reached through a [require], a [from], a context entry or a
   project are told apart here. *)
let reads_changed t (analysis : analysis) =
  List.exists
    (fun (path, before) ->
      not
        (Option.equal String.equal before
           (Option.map digest (read_file t path))))
    analysis.reads

(* The whole analysis of one document. Nothing here raises: the check, the
   index and the resolver, and the context stage all run under a catch-all, so
   an exception anywhere in the pipeline becomes one [internal] diagnostic. A
   document that is too large never reaches the check. *)
let analyse t ~uri (document : Document.t) key =
  let text = Document.text document in
  let bom, body = strip_bom text in
  let file =
    match Document.path document with Some path -> path | None -> uri
  in
  let read, recorded = recording_reader t in
  let settings = settings_for ~read t document in
  let failed exn =
    {
      uri = Document.uri document;
      version = Document.version document;
      key;
      text = body;
      bom;
      snapshot = blank_snapshot_for ~file ~arch:settings.arch;
      context = alone_context document;
      diagnostics =
        [
          internal_diagnostic ("the analysis raised: " ^ Printexc.to_string exn);
        ];
      required = [];
      reads = recorded ();
    }
  in
  match
    (* The context comes first: a file an entry requires is checked in the
       context of that entry, so the check that follows is run in it. The
       files before the document are the chain without its last element,
       which is the document itself. *)
    let context = context_of t document in
    let in_context =
      match List.rev (Context.chain context) with
      | _document :: files -> List.rev files
      | [] -> []
    in
    let diagnostics, facts, required =
      if String.length text > max_bytes then
        ([ size_diagnostic ], Jide_jasmin.Facts.empty, [])
      else
        match
          t.check ~read ~context:in_context ~arch:settings.arch
            ~call_conv:settings.call_conv ~file ~text:body ~idirs:settings.idirs
        with
        | result ->
            ( List.map (respell_related t)
                (diagnostics_of_check ~bom ~file ~text:body result),
              result.Jide_jasmin.Adapter.facts,
              required_of_check t ~document result )
        | exception exn ->
            ( [
                internal_diagnostic
                  ("the analysis raised: " ^ Printexc.to_string exn);
              ],
              Jide_jasmin.Facts.empty,
              [] )
    in
    let snapshot =
      snapshot_of t ~read ~idirs:settings.idirs ~file ~text ~facts
        ~arch:settings.arch
    in
    {
      uri = Document.uri document;
      version = Document.version document;
      key;
      text = body;
      bom;
      snapshot;
      context;
      diagnostics;
      required;
      reads = recorded ();
    }
  with
  | analysis -> analysis
  | exception exn -> failed exn

let check t ~uri =
  match Hashtbl.find_opt t.documents (key_of uri) with
  | None -> None
  | Some document -> (
      let key = (Document.version document, digest (Document.text document)) in
      match Hashtbl.find_opt t.analyses (key_of uri) with
      | Some stored when stored.key = key && not (reads_changed t stored) ->
          Some stored
      | _ ->
          let analysis = analyse t ~uri document key in
          Hashtbl.replace t.analyses (key_of uri) analysis;
          if
            not
              (List.exists
                 (fun (diagnostic : Jide_lang.Diagnostic.t) ->
                   Jide_lang.Diagnostic.is_parse_failure diagnostic)
                 analysis.diagnostics)
          then Hashtbl.replace t.parsed_snapshots (key_of uri) analysis.snapshot;
          t.analysis_count <- t.analysis_count + 1;
          Some analysis)

(* The open documents, other than [uri], whose last analysis read the file
   [uri] names. A change to that file (a buffer edit, a save, or a change on
   disk) may change what they say, so a caller re-checks them. *)
let dependents t ~uri =
  match Jide_lang.Uri.path (Jide_lang.Uri.of_string uri) with
  | None -> []
  | Some path ->
      let changed = Index.normalise path in
      let own = key_of uri in
      Hashtbl.fold
        (fun key (analysis : analysis) found ->
          if
            (not (String.equal key own))
            && Hashtbl.mem t.documents key
            && List.exists
                 (fun (read, _) -> String.equal (Index.normalise read) changed)
                 analysis.reads
          then analysis.uri :: found
          else found)
        t.analyses []
      |> List.sort String.compare

(* A file changed on disk. A resolution is kept until something it was built
   from changes and nothing tells it that a file did, so they go. The
   analyses are not dropped: [check] reads every file an analysis read and
   finds the ones that now differ. A [.jazz] file that appeared or went may
   join or leave the entry set, so the entries found under a directory are
   found again and no analysis made from the old set is kept. *)
let file_changed t ~entries_changed =
  forget_resolutions t;
  if entries_changed then (
    Hashtbl.reset t.discovered;
    Hashtbl.reset t.folder_lists;
    forget_analyses t)

type constant_time_file = {
  path : string;
  text : string;
  diagnostics : Jide_lang.Diagnostic.t list;
}

type constant_time = {
  entry : string;
  checkers : string list;
  files : constant_time_file list;
  reads : (string * string option) list;
}

type constant_time_request = {
  entry : string;
  key : string;
  run : unit -> constant_time;
}

(* The entry a document's program is: the entry it is checked in, or the
   document itself when it is an entry or no entry requires it. *)
let program_entry t (document : Document.t) file =
  match context_for t document file with
  | context -> Option.value ~default:file (Context.entry context)
  | exception _ -> file

(* Whether a text may hold a [ct] or [sct] attribute: the word [ct] or [sct]
   followed by [=]. A miss is certain and a hit is only a reason to look, so a
   program none of whose files has one is never sent to a check. *)
let may_carry_signature text =
  let length = String.length text in
  let identifier c =
    match c with
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
    | _ -> false
  in
  let rec equals_after index =
    if index >= length then false
    else
      match text.[index] with
      | ' ' | '\t' | '\n' | '\r' -> equals_after (index + 1)
      | '=' -> true
      | _ -> false
  in
  let rec scan index =
    if index + 1 >= length then false
    else if
      text.[index] = 'c'
      && text.[index + 1] = 't'
      && (index + 2 >= length || not (identifier text.[index + 2]))
      &&
      let before =
        if index > 0 && text.[index - 1] = 's' then index - 1 else index
      in
      (before = 0 || not (identifier text.[before - 1]))
      && equals_after (index + 2)
    then true
    else scan (index + 1)
  in
  scan 0

(* The program a document belongs to may be a target of the checkers: the
   document or a file its last analysis read may hold a signature. *)
let worth_checking t (document : Document.t) =
  may_carry_signature (Document.text document)
  ||
  match Hashtbl.find_opt t.analyses (key_of (Document.uri document)) with
  | None -> false
  | Some analysis ->
      List.exists
        (fun (path, _) ->
          match read_file t path with
          | Some text -> may_carry_signature text
          | None -> false)
        analysis.reads

let constant_time_request t ~uri =
  match Hashtbl.find_opt t.documents (key_of uri) with
  | None -> None
  | Some document when not (worth_checking t document) -> None
  | Some document -> (
      match Document.path document with
      | None -> None
      | Some file ->
          let entry = Context.normalise (program_entry t document file) in
          let settings = settings_for t document in
          (* [doit] is read from the project file above the entry, as the
             entry's architecture and bindings are: every document of one
             program then asks for the same check. *)
          let doit =
            (project_above t (Filename.dirname entry)).Project.project
              .Project.doit
          in
          let key =
            digest
              (Marshal.to_string (entry, settings, doit) [ Marshal.No_sharing ])
          in
          let run () =
            let read, recorded = recording_reader t in
            let nothing = { entry; checkers = []; files = []; reads = [] } in
            match read entry with
            | None -> { nothing with reads = recorded () }
            | Some raw -> (
                let bom, body = strip_bom raw in
                match
                  Jide_jasmin.Constant_time.check ~resolve:read settings.arch
                    settings.call_conv ~file:entry ~text:body
                    ~idirs:settings.idirs ~doit
                with
                | Not_typed | Not_annotated ->
                    { nothing with reads = recorded () }
                | Checked { checkers; findings } ->
                    let path_of (finding : Jide_jasmin.Constant_time.finding) =
                      match finding.file with
                      | Some path when not (Context.equal path entry) ->
                          Context.normalise path
                      | _ -> entry
                    in
                    let paths =
                      List.sort_uniq String.compare (List.map path_of findings)
                    in
                    let files =
                      List.filter_map
                        (fun path ->
                          let own = String.equal path entry in
                          let text = if own then Some raw else read path in
                          Option.map
                            (fun text ->
                              {
                                path;
                                text;
                                diagnostics =
                                  List.filter_map
                                    (fun (finding :
                                           Jide_jasmin.Constant_time.finding) ->
                                      if String.equal (path_of finding) path
                                      then
                                        Some
                                          (if own then
                                             Jide_lang.Diagnostic.shift
                                               finding.diagnostic bom
                                           else finding.diagnostic)
                                      else None)
                                    findings;
                              })
                            text)
                        paths
                    in
                    {
                      entry;
                      checkers =
                        List.map Jide_jasmin.Constant_time.checker_name checkers;
                      files;
                      reads = recorded ();
                    })
          in
          Some { entry; key; run })

let constant_time_fresh t (result : constant_time) =
  not
    (List.exists
       (fun (path, before) ->
         not
           (Option.equal String.equal before
              (Option.map digest (read_file t path))))
       result.reads)

let program_entry_of t ~uri =
  match Hashtbl.find_opt t.documents (key_of uri) with
  | None -> None
  | Some document ->
      Option.map
        (fun file -> Context.normalise (program_entry t document file))
        (Document.path document)
