(** JSON with comments, read with the byte range of every value, so a
    problem in a file the user wrote is reported where it is.

    The grammar is JSON's, plus [//] line comments and [/* */] block
    comments, which VS Code's [jsonc] mode and Yojson also accept. A trailing
    comma is an error, as it is in JSON. *)

type t = { value : value; span : Jide_lang.Span.t }

and value =
  | Null
  | Bool of bool
  | Number of string  (** as written *)
  | String of string  (** with its escapes decoded *)
  | Array of t list
  | Object of member list  (** in the order written *)

and member = { key : string; key_span : Jide_lang.Span.t; member : t }

val parse : string -> (t option, Jide_lang.Span.t * string) result
(** [parse text] is the one value [text] holds, or [None] when it holds only
    blanks and comments. An error is the first place the text stops being
    JSON, with a message saying what was expected there. *)

val kind : value -> string
(** ["an object"], ["a string"] and so on. A message uses it to say what a
    value is when it should be something else. *)
