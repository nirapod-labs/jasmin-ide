(** The stable codes of the diagnostics the server publishes.

    A code names a kind of problem, in kebab case, and never changes once
    released: an editor can filter on it and the documentation links to it.
    Every code the server can emit is made in this module and nowhere else, so
    {!all} lists exactly the codes that exist, and each one has a section in
    [docs/diagnostics.md] under its own name.

    A code also fixes what is the same for every diagnostic of that kind: the
    stage that found it, who normally reports it, and the tags the editor
    shows it with. A diagnostic may report a different source than its
    code's, which is why {!Diagnostic.make} takes one. *)

(** The part of the pipeline that found the problem. It is the word the
    command-line checker prints before the message, and what the engine asks
    to tell a file that did not parse from one that did. *)
type stage =
  | Parse  (** Reading the text: the compiler's parser and the recovery. *)
  | Annotation  (** Reading an annotation. *)
  | Typing  (** The compiler's typing and the passes that run before it ends. *)
  | Warning  (** A warning the compiler printed. *)
  | Constant_time
      (** The constant-time and speculative constant-time checkers, run on a
          program that types. *)
  | Internal  (** A failure no input should cause. *)
  | Size  (** A limit on how much the server reads. *)
  | Project  (** The project file. *)

(** Who reports the problem. [Compiler] is for what [jasminc] itself reports
    for the same text; [Ct_checker] for what [jasmin-ct] reports for it;
    [Server] is for what only the server reports. *)
type source = Compiler | Ct_checker | Server

(** How an editor may draw the range, as the protocol's [DiagnosticTag]. *)
type tag =
  | Unnecessary  (** Code that is never used, drawn faded. *)
  | Deprecated  (** A feature that is going away, drawn struck through. *)

type t
(** One code. *)

val all : t list
(** Every code, in the order this module makes them. *)

val of_name : string -> t option
(** [of_name name] is the code written [name], when there is one. *)

val name : t -> string
(** The code as it is published, such as ["unknown-variable"]. *)

val stage : t -> stage
(** The stage that finds problems of this kind. *)

val source : t -> source
(** Who normally reports problems of this kind. *)

val tags : t -> tag list
(** The tags every diagnostic of this code carries. *)

val stage_name : stage -> string
(** The stage as the command-line checker prints it: ["parse"],
    ["annotation"], ["typing"], ["warning"], ["constant-time"], ["internal"],
    ["size"] or ["project"]. *)

val source_name : source -> string
(** The value of the protocol's [source] field: ["jasmin"] for [Compiler],
    ["jasmin-ct"] for [Ct_checker] and ["jasmin-lsp"] for [Server]. *)

val documentation : string
(** The address of the page that explains every code. *)

val href : t -> string
(** [href code] is the address of the explanation of [code]: the page of
    {!documentation} at the heading named after the code. *)

(** {2 Reading the text} *)

val syntax_error : t
(** The compiler could not parse the file; this is the first syntax error it reports. *)

val unparsed_item : t
(** An item the parser dropped to recover from a syntax error. [jasminc] stops at the first syntax error, so only the server reports these. *)

(** {2 Annotations} *)

val annotation_error : t
(** An annotation the compiler cannot read. *)

val unexpected_annotation : t
(** An annotation that is well formed but not allowed where it is written. *)

(** {2 Typing: the compiler's own errors} *)

val unknown_variable : t
(** A name that is not a variable in scope. *)

val unknown_function : t
(** A call to a function that is not declared. *)

val not_an_array : t
(** An expression used as an array that has another type. *)

val type_mismatch : t
(** An expression whose type is not the one expected. *)

val no_operator : t
(** An operator that has no meaning for the types of its operands. *)

val invalid_operator : t
(** An operator that cannot be used where it is written. *)

val missing_return : t
(** A function whose signature returns values but whose body has no return statement. *)

val wrong_return_count : t
(** A return statement with a different number of values than the signature says. *)

val return_storage_mismatch : t
(** A returned variable whose storage differs from the one the signature declares. *)

val wrong_argument_count : t
(** A call with a different number of arguments than the function takes. *)

val wrong_lvalue_count : t
(** An assignment or call with a different number of targets than values. *)

val duplicate_function : t
(** A function declared twice. *)

val duplicate_alias : t
(** A type alias declared twice. *)

val unknown_type : t
(** A type name that is not declared. *)

val invalid_array_element : t
(** An array whose elements are not machine words. *)

val invalid_cast : t
(** A conversion between types that is not implicit. *)

val invalid_global_type : t
(** A global whose type is not a word. *)

val global_array_not_word : t
(** A global declared as a word but defined by an array. *)

val global_word_not_array : t
(** A global declared as an array but defined by a word. *)

val assign_operator_without_lvalue : t
(** An operator-assignment whose left side is not a target. *)

val call_not_allowed : t
(** A function call where calls are not allowed. *)

val intrinsic_not_allowed : t
(** An intrinsic call where intrinsics are not allowed. *)

val unknown_intrinsic : t
(** An intrinsic the target architecture does not have. *)

val wrong_intrinsic_suffix : t
(** An intrinsic written with a size suffix it does not accept. *)

val pointer_needs_array : t
(** A pointer annotation on something that is not an array. *)

val signed_pack : t
(** A vector pack written as signed. *)

val invalid_pack_word_size : t
(** A pack with a word size the compiler does not support. *)

val invalid_pack_element_size : t
(** A pack with an element size the compiler does not support. *)

val wrong_pack_length : t
(** A pack with a different number of elements than its size needs. *)

val unsupported_zero_extension : t
(** An intrinsic that cannot zero-extend to the size asked for. *)

val unknown_include_name : t
(** A [from] name that no include path binds. *)

val parameter_expansion_error : t
(** A parameter whose value cannot be expanded. *)

val type_error : t
(** Any other error the compiler finds while checking types. *)

val compile_error : t
(** Any other error the compiler finds before code generation. *)

(** {2 Typing: what only the server reports} *)

val required_file_unreadable : t
(** A required file the server could not read. *)

val required_file_has_errors : t
(** A required file with errors the server cannot place in it. *)

val require_loop : t
(** A file that requires itself inside a namespace it opens. *)

(** {2 Warnings} *)

val unused_variable : t
(** A local variable that is never used. *)

val duplicate_variable : t
(** A variable declared twice. *)

val deprecated_syntax : t
(** Syntax the compiler still reads but deprecates. *)

val deprecated_intrinsic : t
(** An intrinsic with a new name. *)

val deprecated_feature : t
(** Any other deprecated feature. *)

val inlined_export_call : t
(** A call to an export function, which the compiler inlines. *)

val simplified_vector_suffix : t
(** A vector suffix the compiler simplified. *)

val introduced_array_copy : t
(** An assignment that becomes an array copy. *)

val ignored_annotation : t
(** An annotation the compiler ignores. *)

val redundant_pointer_return : t
(** A constant pointer returned for no reason. *)

val ill_formed_jasminpath : t
(** A [JASMINPATH] value the compiler cannot read. *)

val compiler_warning : t
(** Any other warning the compiler prints. *)

(** {2 The constant-time checkers} *)

val not_constant_time : t
(** A value the [#[ct]] signatures say is secret reaches a branch, an
    address, a variable-time operator or a public result. Also given when
    the checker rejects a signature: a wrong number of levels, a result
    level no argument names, or an export function with none. *)

val not_speculative_constant_time : t
(** The same, under speculative execution, as the [#[sct]] signatures
    define it. *)

val constant_time_check_stopped : t
(** A constant-time check that did not finish: it ran past its time limit
    or its process failed. *)

(** {2 Failures} *)

val internal_error : t
(** An error the compiler reports as unexpected. *)

val analysis_failed : t
(** An unexpected failure inside the server while it analysed the file. *)

val nesting_too_deep : t
(** A file nested too deeply to analyse. *)

(** {2 Limits} *)

val file_too_large : t
(** A file over the size the server reads. *)

(** {2 The project file} *)

val unreadable_project_file : t
(** A project file the server can't read. *)

val malformed_project_file : t
(** A project file that is not JSON. *)

val unknown_project_field : t
(** A field the project file does not define. *)

val invalid_project_value : t
(** A value of the wrong type or form for its field. *)

val missing_project_path : t
(** A path or pattern in the project file that names nothing on disk. *)

val duplicate_project_field : t
(** A field or name the project file gives twice. *)

val unmet_jasmin_version : t
(** A [jasmin] constraint the server's own Jasmin does not meet. *)
