(** The stable code of a problem the compiler reports.

    The compiler gives a code to nothing it prints, and what it does type is
    out of reach: [Pretyping.tyerror] is abstract, so its constructors cannot
    be matched, and [Utils.warning] prints the kind of a warning to nowhere.
    What is left is the text the compiler's own printers write. Each rule
    below keys on the fixed part of one message, the part that is written
    in the compiler's source rather than made from the program, and answers
    the code of the constructor or the warning kind that writes it. A message
    no rule knows is not guessed at: it gets the generic code of its stage
    ({!Code.type_error}, {!Code.compile_error}, {!Code.compiler_warning}).

    Every rule has a test that feeds it the compiler's own sentence, and the
    errors and warnings the compiler can be made to print from a program are
    also checked end to end, so a compiler that rewords one of them is found
    by a failing test and not by a wrong code in an editor. *)

val of_tyerror : string -> Jide_lang.Code.t
(** [of_tyerror message] is the code of the typing error the compiler printed
    as [message], which is [Pretyping.pp_tyerror]'s rendering. Errors the
    compiler builds from a free text ([StringError] and [Unsupported]) have
    no constructor to tell them apart by and get {!Jide_lang.Code.type_error}
    with every other message. *)

val of_hierror : Jasmin.Utils.hierror -> Jide_lang.Code.t
(** [of_hierror error] is the code of a compiler error that carries its kind:
    an unexpected one is {!Jide_lang.Code.internal_error}, a failure of the
    parameter expansion {!Jide_lang.Code.parameter_expansion_error}, and the
    others by [err_kind]: ["typing error"] and ["typing"] are
    {!Jide_lang.Code.type_error}, ["unexpected annotation"] is
    {!Jide_lang.Code.unexpected_annotation} and anything else is
    {!Jide_lang.Code.compile_error}. *)

val of_warning : string -> Jide_lang.Code.t
(** [of_warning message] is the code of the warning the compiler printed as
    [message], which is its text without the location and without the
    [warning:] label. A message no rule knows is
    {!Jide_lang.Code.deprecated_feature} when it says it is deprecated and
    {!Jide_lang.Code.compiler_warning} otherwise. *)
