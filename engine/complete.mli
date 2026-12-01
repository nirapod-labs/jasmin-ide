(** Completion and signature help, from a snapshot.

    Neither function here parses, resolves or checks a document. The input is
    the index of the file the client is asking about, the resolver over it
    and, for signature help, the typed facts of the last check; every answer
    is read from those three. A request therefore costs no compiler work and
    answers while the file is broken.

    The parser drops an unfinished call, so the call signature help is asked
    about is read from the text before the offset and never from the tree. *)

type kind =
  | Keyword  (** a word the lexer has a token for *)
  | Function
  | Parameter
  | Variable
  | Global
  | Type_alias
  | Annotation_key
      (** a label of an annotation, after a hash and an open bracket *)
  | Intrinsic
      (** a name the compiler's table lists for the document's architecture,
          after a [#] *)
  | Include_name  (** a name a [from] can bind, from the include paths *)
  | File  (** a [.jinc] or [.jazz] file, in a [require] *)
  | Folder  (** a directory, in a [require]; its label ends in [/] *)

type item = {
  label : string;
  kind : kind;
  detail : string option;
  group : int;
  band : int;
  text : string option;
  retrigger : bool;
}
(** One completion candidate. [detail] is the declaration's own rendering
    when the index has one: a function's signature as written, a variable's
    storage and type, an alias's definition. It is a substring of the file,
    never invented text. After a [#] it is the intrinsic's signature, read
    from the compiler's table.

    [band] is how well the typed word matches the label: 0 for a prefix of
    the same case, 1 for a prefix whatever the case, 2 for the start of an
    underscore-separated part (see {!match_band}). [group] is where the
    candidate comes from: 0 for a local, a parameter, an annotation key or an
    intrinsic, 1 for a function, global or alias of the file, 2 for one a
    required file brought in, 3 for a keyword. Clients sort by band, then
    group, then label. A path takes its group from what it is: 0 for a
    directory, 1 for a file, 2 for a file the document already requires.

    [text] is what replaces the completion's {!completion.span} when it is
    not the label, and [retrigger] asks the client to open the menu again
    after the edit, which a directory does so that the user can go on into
    it. *)

type directory_entry = {
  name : string;  (** the entry's own name, without its directory *)
  directory : bool Lazy.t;
      (** whether it is a directory, read only for an entry the typed word
          matches and whose name is not a source file's *)
}

type read_directory = string -> directory_entry list option
(** What the completion of a path reads: the entries of one directory, or
    [None] when it cannot be read. It is a parameter so that a test lists a
    tree it made up and the server lists the disk. *)

val read_directory_from_disk : read_directory
(** The entries of a directory of the file system: one [readdir], and a [stat]
    only when the completion asks whether an entry is a directory. *)

val max_paths : int
(** The most items a path completion answers: 500. *)

type completion = {
  items : item list;
  prefix : string;  (** the word being typed, from its start to the offset *)
  span : Jide_lang.Span.t;
      (** The range of that word, so a client can replace it. *)
}

type trigger =
  | Hash
  | Colon
      (** The character a client triggered the request with, when it names one.
    Completion has two trigger characters, [#] and [:]. A [#] asks for the
    intrinsics of the document's architecture, which is how a primitive call
    is written, and a [:] asks for the annotation keys, a fixed list. *)

val keywords : string list
(** The lexer's own keyword table, in the lexer's order and without the
    wildcard [_], which is written where a value is dropped and never typed
    as a name. *)

val annotation_keys : string list
(** The annotation labels the compiler reads, sorted: [stacksize],
    [calldepth], [ct], [sct] and the rest. *)

(** What the grammar allows at the word being typed, read from the text
    before it. *)
type position =
  | Inert  (** inside a comment or a string *)
  | Expression  (** where a value is written *)
  | Statement  (** where a statement of a body starts *)
  | Storage  (** where a storage class is written: a parameter or a result *)
  | Pointer  (** after [reg] or [stack]: the pointer words, then the type *)
  | Pointer_kind  (** after [const] or [mut]: [ptr] *)
  | Type  (** where a type is written *)
  | Top_level  (** where an item of the file starts *)
  | Words of string list  (** where only these words fit *)
  | New_name  (** where the user names something new *)
  | Callee  (** after [exec]: a function *)

val position_at : string -> int -> position
(** [position_at text byte] is the position of the word that ends at [byte]
    of [text]. The text is read as the lexer reads it, so a comment (which
    nests) and a string hide what they hold, and the delimiters left open say
    whether the byte is in a body, a parameter list, an annotation or at the
    top level. The word itself is not part of the reading. *)

val type_words : string list
(** The lexer's words that are types: the word sizes [u8] to [u256], the
    [ui] and [si] forms, [bool] and [int]. *)

val top_words : string list
(** The keywords an item of the file can start with: [export], [exec], [fn],
    [from], [inline], [namespace], [param], [require] and [type]. [global] is
    a storage class, so it is not one of them. *)

val match_band : prefix:string -> string -> int option
(** [match_band ~prefix label] is how the typed word matches the label, or
    [None] when it does not. 0 is a prefix of the same case, 1 a prefix
    whatever the case, 2 the start of a part, a part being what follows an
    underscore or a [::] ([k] and [rou] find [SHA256_K] and [ROUNDS]). An
    empty word matches everything in band 0. *)

val typing_forms : string list
(** The names after [#] that the compiler's typing takes apart itself, before
    it looks an intrinsic up: [declassify], [randombytes], [spill] and
    [unspill]. No architecture's table lists them. *)

val after_hash : arch:string -> string list -> string list
(** [after_hash ~arch names] is what completion offers after [#] when [names]
    are the architecture's intrinsic names: each name, then every spelling of
    it with a suffix, as a program writes it ([VPADD_8u32], [ADDScc]), then
    {!typing_forms}. *)

val intrinsic_spellings :
  arch:string -> prefix:string -> string list -> string list
(** [intrinsic_spellings ~arch ~prefix names] is {!after_hash}, plus the [s]
    spelling of every vector suffix ([VPSIGN_16s16] beside [VPSIGN_16u16]) when
    [prefix] already asks for one: an element count followed by [s]. The
    compiler takes the two signs as the same suffix. *)

val unsigned_spelling : string -> string option
(** [unsigned_spelling written] is [written] with the sign letter of its
    signed vector suffix turned to [u] ([VPSIGN_16s16] to [VPSIGN_16u16]), or
    [None] when it has no such suffix. *)

val completion :
  ?trigger:trigger ->
  ?text:string ->
  ?read_directory:read_directory ->
  arch:Jide_jasmin.Adapter.arch ->
  index:Index.t ->
  resolve:Resolve.t ->
  byte:int ->
  unit ->
  completion
(** [completion ~index ~resolve ~byte ()] is what the client shows at [byte] of
    [index]'s file.

    After a [#] the candidates are the names the compiler's intrinsic table
    lists for [arch], and nothing else. After a hash followed by an opening
    bracket they are the annotation keys. Inside a comment or a string there
    are none. Everywhere else the candidates are what {!position_at} says the
    grammar allows: only the types and the aliases where a type is written,
    only the storage classes in a parameter or a result, only the keywords of
    the file at its top level, nothing where the user names something new, a
    value's names and [true] and [false] in an expression, and after a
    qualifier [Ns::] only the names declared in that namespace, labelled as
    the scope labels them.

    The list is filtered by the word being typed, whatever its case, and
    sorted by {!item.band}, then {!item.group}, then label; an empty prefix
    lists everything. Nothing is looked up that is not in [arch], [index] and
    [resolve]: there is no re-check, and no file is read.

    A path is completed inside the string of a [require] and of a
    [from NAME require] (a require may list several strings), and the span
    is then the last component of the path typed so far, so an item replaces
    that and nothing before it. The path is read from the directory the typed
    part names: beside the document for a bare require, beside the directory
    [NAME] is bound to in the resolver's include paths for [from NAME], which
    is where the compiler looks. The items are the subdirectories ([Folder],
    labelled with a trailing slash; hidden entries and [_build] are left out)
    and the [.jinc] and [.jazz] files ([File]), never the document itself,
    matched on the last component the way names are, a file the document
    already requires last. After [require] with no quote yet the items are
    the files of the document's directory, written with their quotes, and
    after [from] they are the names of the include paths. Nothing is read
    unless the position is one of these, and then only the one directory,
    through [read_directory], which by default has no entries. A slash that
    is a division, or any slash outside a require, asks for nothing.

    [text] is the document as it is now, when it has changed since [index]
    was built. The word and the context are read from it, and [byte] is
    moved to the same place in [index]'s text for the scope. The move knows
    one edited region, the part between the longest common prefix and
    suffix of the two texts, and a byte inside it goes to where the region
    starts. Two edits far apart between two checks put the scope at the
    first of them until the next check. *)

type signature = {
  label : string;  (** the signature as the editor prints it, callee first *)
  parameters : string list;  (** one label per parameter, in order *)
  active : int;
      (** The 0-based parameter the offset is in, from the commas the scan
          met: the parser drops an unfinished call, so the text is the only
          witness. A count past the last parameter is reported as it is. *)
  callee : string;  (** the name as it is written at the call *)
}

val signature_help :
  arch:Jide_jasmin.Adapter.arch ->
  ?facts:Jide_jasmin.Facts.t ->
  ?text:string ->
  index:Index.t ->
  resolve:Resolve.t ->
  byte:int ->
  unit ->
  signature option
(** [signature_help ~facts ~index ~resolve ~byte ()] is the signature of the
    call whose argument list holds [byte], when there is one.

    The parameter types are the checked file's own: the [fun_sig] the
    compiler left for the declaration the resolver names, matched by the
    declaration's identity, its file and the byte where its name starts.
    When the facts do not hold one (a declaration in a required file, or a
    check that failed before typing it) the signature is the declaration's
    own source text from the index, and its parameters are the groups
    between its parentheses. [None] means no call, or a call whose callee
    names no function the resolver reaches.

    An intrinsic call ([#ADD_64(x, y)]) is answered by the intrinsic table
    for [arch], which is the compiler's instruction description: the
    parameters are the types the description gives the instruction's inputs,
    in order, and the results are the types it gives its outputs. The name
    is resolved the way the compiler resolves it, so the suffix, the vector
    simplification and the arm spelling are the compiler's own. [arch] is the
    architecture the document is analysed under, which the engine's snapshot
    carries. It has no default, so a caller cannot answer every project as
    x86-64 without saying so.

    A name the table does not hold reports [None]. Four forms the compiler
    accepts are typed by a rule of its own rather than by a table row, namely
    [#spill], [#unspill], [#randombytes] and [#declassify], so they have no
    instruction description and no signature to show. *)
