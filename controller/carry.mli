(** Diagnostics moved from one text to the next.

    A constant-time check runs after the typing check and takes longer, so
    the text it describes is often an edit or two behind the text the editor
    shows. Its diagnostics are moved onto the current text rather than taken
    down and put back once the next check ends.

    The two texts are compared once: the bytes they share at the front and
    at the back are the same, and the rest is the edit. A diagnostic before
    the edit keeps its place, one after it moves by the change in length,
    and one that touches the edit is dropped, because the code it was about
    is gone. *)

val diagnostics :
  before:string ->
  after:string ->
  Jide_lang.Diagnostic.t list ->
  Jide_lang.Diagnostic.t list
(** [diagnostics ~before ~after list] is [list], whose spans index [before],
    moved to index [after]. Equal texts return [list] unchanged. *)
