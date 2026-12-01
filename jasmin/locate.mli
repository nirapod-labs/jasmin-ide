(** Paths as one spelling, and the places the compiler writes into its own
    messages.

    The compiler prints a location inside some messages as
    [Location.tostring] does: ["/abs/dir/file.jinc", line 186 (10-21)]. That is
    right for a terminal that was started in the project and wrong in an
    editor, where the reader sees the message under the line it is about,
    already knows which file that is, and does not need the machine's
    directories. {!plain_locations} rewrites them. *)

val lexical : string -> string
(** [lexical path] is one spelling for one path: no [.] and no [..] left in
    it, absolute when [path] was and relative when it was. The fold is
    lexical, like the engine's own resolution: nothing here asks the
    filesystem, so a symbolic link is not resolved and two paths that name one
    file through different links stay different. A relative path keeps the
    [..] that climb out of its start, as the compiler's own normalisation
    does, so [../lib/x.jinc] is printed the way the compiler prints it. *)

val normalise_path : string -> string
(** [normalise_path path] is one spelling for one file: an absolute path with
    no [.] and no [..] left in it, a relative [path] taken from the process's
    directory. It is what makes a cycle compare equal to itself however the
    require spelled the file, and what the [loaded] set is keyed by. *)

val relative_to : directory:string -> string -> string
(** [relative_to ~directory path] is [path] written from [directory], with
    [..] for each directory it has to climb out of: [../word.jinc] for a
    sibling of [directory]. Both are made absolute and lexical first. *)

val plain_locations : file:string -> string -> string
(** [plain_locations ~file message] is [message] with each location the
    compiler wrote into it made readable in the editor that shows [message]
    under [file].

    A location in [file] itself loses its path and its columns:
    [at "/p/x.jinc", line 186 (10-21)] reads [at line 186]. A location of
    several lines, such as a whole function, reads as its first line, because
    where it ends is no help to someone looking for it. A location in another
    file keeps
    the file, written from the directory of [file]: [at ../word.jinc, line
    12]. The directory of the document is the base, not the project root,
    because that is how a [require] in the document names the same file, so
    the text in the message is the text the user can search for in the
    source; and the document's directory is always known, where the root of
    the project is not.

    Only the text the compiler's printer writes is touched: a quoted file
    name, a comma, the word [line], a number and the columns in brackets. Any
    other quoted text is left as it is, and so is a location whose file name
    is empty. *)

type place = {
  file : string;  (** The path as the compiler printed it. *)
  line : int;  (** The first line, counted from 1. *)
  start_column : int;  (** Bytes from the start of that line, from 0. *)
  last_line : int;
      (** The last line: the first when the place is on one line. *)
  end_column : int;  (** Bytes from the start of the last line. *)
}
(** A place the compiler wrote into one of its messages, as [Location.tostring]
    writes it. *)

val places : string -> place list
(** [places message] is every place in [message], in the order they are
    written. It reads what {!plain_locations} rewrites, so the two agree on
    what a place is: a quoted file name, a comma, the word [line], a number
    and the columns in brackets, with a second line when the place has two.
    Any other quoted text is not a place. *)
