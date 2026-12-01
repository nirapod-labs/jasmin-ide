(** A diagnostic: the message, the place, and where it came from.

    Besides the message and the range, a diagnostic carries what the
    protocol has room for: a stable {!Code.t} that names the kind of problem
    and links to its explanation, tags that tell the editor how to draw the
    range, and further places with a message each. *)

(** How serious a diagnostic is, ordered as the protocol orders it. *)
type severity = Error | Warning | Information | Hint

(** A place a diagnostic points at besides its own range. *)
type place =
  | Here of Span.t
      (** Bytes of the file the diagnostic belongs to, the same text its own
          span indexes. *)
  | Elsewhere of { uri : string; start : Position.t; stop : Position.t }
      (** A range in another file, already in the protocol's positions: the
          diagnostic cannot say which text its bytes would index, so whoever
          knew that text did the conversion. *)

type related = { place : place; message : string }
(** A further place and what to say there, such as ["first declared here"]. *)

type t = {
  span : Span.t;  (** The bytes the diagnostic is about. *)
  severity : severity;  (** How serious it is. *)
  message : string;  (** The text shown to the reader. *)
  code : Code.t option;  (** The kind of problem, when it has one. *)
  source : string;
      (** The producer: ["jasmin"] for what [jasminc] itself reports for the
          same text and ["jasmin-lsp"] for what only the server reports. *)
  tags : Code.tag list;  (** How an editor may draw the range. *)
  related : related list;  (** Further places and the message to show at each. *)
}

val make :
  ?code:Code.t ->
  ?source:Code.source ->
  ?tags:Code.tag list ->
  ?related:related list ->
  severity:severity ->
  Span.t ->
  string ->
  t
(** [make ?code ?source ?tags ?related ~severity span message] is the
    diagnostic for [span] with [message]. [source] defaults to the code's own,
    and to the compiler's without a code; [tags] to the code's own, and to
    none without one; [related] to the empty list. *)

val code_name : t -> string option
(** The published name of the code, such as ["unknown-variable"]. *)

val stage : t -> Code.stage option
(** The stage of the code; [None] without one. *)

val is_parse_failure : t -> bool
(** [is_parse_failure diagnostic] is true when the text did not parse: the
    diagnostic is a syntax error or a marker for an item the parser dropped.
    It is how the engine tells a snapshot of a file that parsed from one that
    did not, and it asks the stage, not the code, so adding a code to the
    parse stage keeps that answer right. *)

val reported_by_server : t -> t
(** [reported_by_server diagnostic] is [diagnostic] with its source changed to
    the server's, for a diagnostic the compiler would not report for the text
    as it stands. *)

val shift : t -> int -> t
(** [shift diagnostic delta] moves the span, and every related place in the
    same file, by [delta] bytes. A place in another file is not moved. *)

val compare : t -> t -> int
(** [compare a b] orders by the start of the span, then by its end, then by
    the message. *)
