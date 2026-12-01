(** Works out the architecture of an entry and the folder of each
    [from NAME require] from the tree, so no project has to state them.

    The first rule that answers gives the architecture.

    + A folder or file name in the entry's path inside the project. If none
      names one, the name of the project folder itself. The names include
      [x86_64], [avx2], [aarch64], [neon], [m4] and [riscv]. A bare [arm]
      names nothing.
    + The intrinsics that the entry and the files it requires call. The
      architecture whose table knows the most of them wins, when exactly one
      does.
    + Otherwise [jasminc]'s default.

    A name the project does not bind gets a folder under the project root
    that holds every file the entry requires through that name. When several
    folders hold them, these rules pick one, in order.

    + An entry whose path names its architecture takes the folder named for
      it. An entry whose path names none is portable code, and it takes the
      folder that names none.
    + The folder whose path shares the most name parts with the entry's
      wins, so [x86_64-avx2.jazz] picks [avx2/] over [shani/].
    + Once the architecture is known, the first folder in path order wins.

    When no folder holds the files, the name stays unbound and the compiler
    reports it on the [from] line.

    Nothing here runs anything. It reads file names and Jasmin text. *)

type arch = Jide_jasmin.Adapter.arch

val archs_of_path : string -> arch list
(** The architectures a relative path names, in {!Jide_jasmin.Arch.all}'s
    order. A path that names both armv8a and arm-m4 names armv8a. *)

val intrinsics_of_text : string -> string list
(** The names called after [#] in a text, comments and strings skipped. The
    compiler's own forms that every architecture has, such as [#spill] and
    [#declassify], are left out. *)

val arch_of_intrinsics : ?among:arch list -> string list -> arch option
(** The architecture whose table knows the most of [names], when exactly
    one knows the most and it knows at least one. [among] limits the
    choice. *)

val folders : string -> string list
(** Every folder under a project root, the root included, as absolute
    paths, sorted. The walk skips hidden folders, [_build], [_opam],
    [node_modules] and folders with a project file of their own, and stops
    at a depth of eight. *)

type binding = {
  name : string;
  folder : string;
  reason : string;  (** why this folder, for a hover *)
  others : string list;  (** other folders that also hold the files *)
}

type t = {
  arch : arch;
  arch_reason : string;  (** why this architecture, for a hover *)
  idirs : (string * string) list;
      (** The bindings the entry is checked with. The project's own come
          first, then [JASMINPATH]'s, then the inferred ones. *)
  inferred : binding list;
}

val entry :
  root:string ->
  folders:string list ->
  fixed:(arch -> (string * string) list) ->
  default:arch ->
  read:(string -> string option) ->
  string ->
  t
(** [entry ~root ~folders ~fixed ~default ~read file] works out the
    architecture and bindings of the entry [file] under [root]. [folders] is
    {!folders} of [root]. [fixed arch] is the bindings the project and
    [JASMINPATH] give for [arch], and inference never overrides them. [read]
    gives the text of a file. *)
