(** The constant-time checkers of [jasmin-ct], run on a document's program.

    This is what [jasmin-ct FILE] and [jasmin-ct --sct FILE] do after the
    program types: preprocessing, the compiler's passes up to [Typing], or up
    to [LowerInstruction] with [--doit], then [Ct_checker_forward.ty_prog] or,
    after [#spill] and [#unspill] are removed, [Sct_checker_forward.ty_prog],
    with no [--infer] and no [--slice]. The program is read the way
    {!Check} reads it, so an open buffer is checked as it stands.

    Which checkers run is read from the program: the CT checker when one of
    the deciding functions carries [#[ct = ...]] or [#[sct = ...]] (the CT
    checker reads an SCT signature when there is no CT one), and the SCT
    checker as well when one carries [#[sct = ...]]. The deciding functions are the
    export functions, or every function when the program exports none.

    The work is bounded by what the compiler does and is not interrupted
    here; a caller that needs a time limit runs it in a process of its own.
    The library's global state is changed as {!Check} changes it. *)

type checker = Ct | Sct

val checker_name : checker -> string
(** ["ct"] or ["sct"], the annotation key and the [jasmin-ct] mode. *)

type finding = {
  checker : checker;  (** the checker the program was being prepared for *)
  file : string option;
      (** the file the span indexes, normalised; [None] when the compiler
          named none *)
  diagnostic : Jide_lang.Diagnostic.t;
      (** the error, with source ["jasmin-ct"]: {!Jide_lang.Code.not_constant_time}
          or {!Jide_lang.Code.not_speculative_constant_time} for the checkers'
          own verdict, and the adapter's code for an error on the way to them,
          such as a compilation pass that fails *)
}

type outcome =
  | Not_typed
      (** The file does not parse, type or preprocess, here or in a file it
          requires. The typing check reports that; nothing ran. *)
  | Not_annotated  (** No deciding function carries a signature; nothing ran. *)
  | Checked of { checkers : checker list; findings : finding list }
      (** The checkers that ran and what they found. Each checker stops at its
          first error, as [jasmin-ct] does, so there is at most one finding per
          checker. No finding means the program passed. *)

val check :
  ?resolve:(string -> string option) ->
  Arch.t ->
  Arch.call_conv ->
  file:string ->
  text:string ->
  idirs:(string * string) list ->
  doit:bool ->
  outcome
(** [check ?resolve arch call_conv ~file ~text ~idirs ~doit] runs the
    checkers on the program of [file], whose text is [text]. [resolve] reads
    a required file and defaults to the disk. [doit] is [jasmin-ct]'s
    [--doit]. Nothing raises: an unexpected failure is [Not_typed]. *)
