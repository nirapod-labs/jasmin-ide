(** The project file, [jasmin.json]. The server finds it by walking up from
    the file it analyses.

    No project needs one. Without it every [.jazz] file is an entry, and
    {!Infer} works out the architecture of each entry and the folder of each
    [from NAME require] from the tree. The file holds only what the tree
    can't say. Every field is optional.

    {v
    {
      "jasmin": ">=2026.09",
      "entry": ["units/*.jazz"],
      "dependencies": {
        "Keccak": "../libjade/src/fips202",
        "Word": { "x86-64": "../word-intel", "armv8a": "../word-arm" }
      },
      "doit": true
    }
    v}

    The file may hold [//] and [/* */] comments. A file the server can't
    read or parse becomes one problem, and the defaults apply. *)

type dependency =
  | Folder of string  (** one folder for every architecture *)
  | By_arch of (Jide_jasmin.Adapter.arch * string) list
      (** one folder per architecture. An architecture the list leaves out
          leaves the name unbound. *)

type t = {
  entries : string list;
      (** The entry files as absolute paths, each once, in the order the
          patterns give them. Empty when the file names none, and then every
          [.jazz] file is an entry. *)
  dependencies : (string * dependency) list;
      (** where [from NAME require] finds [NAME], as absolute paths, in the
          order written *)
  doit : bool;
      (** the constant-time checkers run as [jasmin-ct --doit] would: only
          DOIT instructions on secrets, checked after instruction lowering *)
}

val empty : t
(** No field set. *)

val idirs : t -> arch:Jide_jasmin.Adapter.arch -> (string * string) list
(** [idirs project ~arch] is the [-I NAME=PATH] bindings that
    [dependencies] gives an entry for [arch]. *)

val file_name : string
(** [jasmin.json]. *)

type problem = {
  span : Jide_lang.Span.t;
  message : string;
  severity : Jide_lang.Diagnostic.severity;
  code : Jide_lang.Code.t;  (** the kind of problem, one of the project codes *)
}
(** Something wrong in the file, at the bytes it is wrong at. A span counts
    the file's own bytes, byte-order mark included. *)

type loaded = {
  path : string option;  (** the file the text came from, when one was read *)
  text : string;  (** the text, byte-order mark removed *)
  bom : int;  (** bytes removed from the front of the file: 0 or 3 *)
  project : t;  (** what the server could read, and the defaults elsewhere *)
  problems : problem list;  (** what it could not, in file order *)
}

val absent : loaded
(** A file there is none of: no path, no text, nothing set and no problem. *)

val load : string -> loaded
(** [load path] reads the file at [path]. A missing file gives [absent] and
    no problem. Any other read failure is one problem. A relative path inside
    the file is taken from the folder that holds [path], and checked there. *)

val find_above : string -> string option
(** [find_above directory] is the path of the first [jasmin.json] in
    [directory] or in the nearest directory above it. The filesystem root
    stops the walk. *)

val load_above : string -> loaded
(** [load_above directory] is [load] of [find_above directory], and [absent]
    when there is none. *)

val parse : ?path:string -> string -> loaded
(** [parse ?path text] reads a project file from [text]. [path] names the
    file, which relative paths and the checks on disk need. Without it a
    relative path stays as written, and nothing on disk is read. *)

val diagnostics : uri:string -> loaded -> Jide_lang.Diagnostic.t list
(** One diagnostic per problem, with [uri] naming the project file. *)

val satisfies : constraint_:string -> string -> bool option
(** [satisfies ~constraint_ version] says whether [version] meets
    [constraint_]. A constraint is one or more comparisons separated by
    blanks, each [>=], [>], [<=], [<] or [=] and a version. A bare version
    means [>=]. [None] when the constraint has no version to read. Versions
    compare by their numeric parts and a missing part counts as 0, so
    [2026.09] equals [2026.09.0]. *)

val glob_matches : pattern:string -> string -> bool
(** [glob_matches ~pattern path] matches a relative [path] against a
    relative [pattern]. [*] and [?] match within one folder name, and [**]
    matches any number of folders. *)
