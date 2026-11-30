(** Document highlights: every occurrence of one symbol in one file.

    Read from the index and the resolver, never from a check, so the highlights
    of a document are answered from the snapshot the client already has.

    A variable read is [Read] and a variable written is [Write], as the index
    records them. Every other occurrence is [Text]: a declaration, a call, a
    type, an intrinsic and an annotation label. *)

type kind =
  | Text  (** an occurrence that is not a variable read or write *)
  | Read  (** a variable read *)
  | Write  (** a variable written *)

type highlight = { span : Jide_lang.Span.t; kind : kind }

val at : index:Index.t -> resolve:Resolve.t -> byte:int -> highlight list
(** [at ~index ~resolve ~byte] is every occurrence of the symbol at [byte] in
    [index]'s file, in source order, including the declaration that [byte] is
    on. The symbol is taken by identity, so a same-named declaration in
    another block of the same file is not included.

    Empty for a position that holds no name, for the namespace part of a
    qualified name, and for a name the resolver found no declaration for: an
    unresolved name has no identity to highlight. An intrinsic is highlighted
    at every occurrence of the same intrinsic, because an intrinsic is one
    symbol of the language; likewise an annotation label at every occurrence
    of the same label. A namespace's own name is not highlighted: a qualified
    name carries one range for the whole name, so the occurrences a client
    would want lit are not the ones the index can name by that identity. *)

val in_text :
  text:string ->
  index:Index.t ->
  resolve:Resolve.t ->
  byte:int ->
  highlight list
(** [in_text ~text ~index ~resolve ~byte] is {!at} for a snapshot built from an
    older text than [text], the document's current one, with [byte] and the
    spans in [text]'s coordinates.

    The two texts are compared once: their common prefix and common suffix
    leave one edited region. A [byte] before the region, or in it, is the same
    byte of the snapshot's text, or the region's start, and one after it moves
    back by the change in length. A highlight that ends before the region keeps
    its span, one that starts after it moves by the change in length, and one
    that overlaps the region is dropped, because the bytes it named are gone.
    With equal texts it is {!at}. *)
