type stage =
  | Parse
  | Annotation
  | Typing
  | Warning
  | Constant_time
  | Internal
  | Size
  | Project

type source = Compiler | Ct_checker | Server
type tag = Unnecessary | Deprecated
type t = { name : string; stage : stage; source : source; tags : tag list }

(* Every code is made here, and [make] records it, so [all] holds exactly the
   codes that exist: a code cannot be added without being listed, and the
   documentation test walks this list. *)
let registry : t list ref = ref []

let make name stage source tags =
  let code = { name; stage; source; tags } in
  registry := code :: !registry;
  code

(* Reading the text *)
let syntax_error = make "syntax-error" Parse Compiler []
let unparsed_item = make "unparsed-item" Parse Server []

(* Annotations *)
let annotation_error = make "annotation-error" Annotation Compiler []
let unexpected_annotation = make "unexpected-annotation" Typing Compiler []

(* Typing: the compiler's own errors *)
let unknown_variable = make "unknown-variable" Typing Compiler []
let unknown_function = make "unknown-function" Typing Compiler []
let not_an_array = make "not-an-array" Typing Compiler []
let type_mismatch = make "type-mismatch" Typing Compiler []
let no_operator = make "no-operator" Typing Compiler []
let invalid_operator = make "invalid-operator" Typing Compiler []
let missing_return = make "missing-return" Typing Compiler []
let wrong_return_count = make "wrong-return-count" Typing Compiler []
let return_storage_mismatch = make "return-storage-mismatch" Typing Compiler []
let wrong_argument_count = make "wrong-argument-count" Typing Compiler []
let wrong_lvalue_count = make "wrong-lvalue-count" Typing Compiler []
let duplicate_function = make "duplicate-function" Typing Compiler []
let duplicate_alias = make "duplicate-alias" Typing Compiler []
let unknown_type = make "unknown-type" Typing Compiler []
let invalid_array_element = make "invalid-array-element" Typing Compiler []
let invalid_cast = make "invalid-cast" Typing Compiler []
let invalid_global_type = make "invalid-global-type" Typing Compiler []
let global_array_not_word = make "global-array-not-word" Typing Compiler []
let global_word_not_array = make "global-word-not-array" Typing Compiler []

let assign_operator_without_lvalue =
  make "assign-operator-without-lvalue" Typing Compiler []

let call_not_allowed = make "call-not-allowed" Typing Compiler []
let intrinsic_not_allowed = make "intrinsic-not-allowed" Typing Compiler []
let unknown_intrinsic = make "unknown-intrinsic" Typing Compiler []
let wrong_intrinsic_suffix = make "wrong-intrinsic-suffix" Typing Compiler []
let pointer_needs_array = make "pointer-needs-array" Typing Compiler []
let signed_pack = make "signed-pack" Typing Compiler []
let invalid_pack_word_size = make "invalid-pack-word-size" Typing Compiler []

let invalid_pack_element_size =
  make "invalid-pack-element-size" Typing Compiler []

let wrong_pack_length = make "wrong-pack-length" Typing Compiler []

let unsupported_zero_extension =
  make "unsupported-zero-extension" Typing Compiler []

let unknown_include_name = make "unknown-include-name" Typing Compiler []

let parameter_expansion_error =
  make "parameter-expansion-error" Typing Compiler []

let type_error = make "type-error" Typing Compiler []
let compile_error = make "compile-error" Typing Compiler []

(* Typing: what only the server reports *)
let required_file_unreadable = make "required-file-unreadable" Typing Server []
let required_file_has_errors = make "required-file-has-errors" Typing Server []
let require_loop = make "require-loop" Typing Server []

(* Warnings *)
let unused_variable = make "unused-variable" Warning Compiler [ Unnecessary ]
let duplicate_variable = make "duplicate-variable" Warning Compiler []
let deprecated_syntax = make "deprecated-syntax" Warning Compiler [ Deprecated ]

let deprecated_intrinsic =
  make "deprecated-intrinsic" Warning Compiler [ Deprecated ]

let deprecated_feature =
  make "deprecated-feature" Warning Compiler [ Deprecated ]

let inlined_export_call = make "inlined-export-call" Warning Compiler []

let simplified_vector_suffix =
  make "simplified-vector-suffix" Warning Compiler []

let introduced_array_copy = make "introduced-array-copy" Warning Compiler []
let ignored_annotation = make "ignored-annotation" Warning Compiler []

let redundant_pointer_return =
  make "redundant-pointer-return" Warning Compiler []

let ill_formed_jasminpath = make "ill-formed-jasminpath" Warning Compiler []
let compiler_warning = make "compiler-warning" Warning Compiler []

(* The constant-time checkers *)
let not_constant_time = make "not-constant-time" Constant_time Ct_checker []

let not_speculative_constant_time =
  make "not-speculative-constant-time" Constant_time Ct_checker []

let constant_time_check_stopped =
  make "constant-time-check-stopped" Constant_time Server []

(* Failures *)
let internal_error = make "internal-error" Internal Compiler []
let analysis_failed = make "analysis-failed" Internal Server []
let nesting_too_deep = make "nesting-too-deep" Internal Server []

(* Limits *)
let file_too_large = make "file-too-large" Size Server []

(* The project file *)
let unreadable_project_file = make "unreadable-project-file" Project Server []
let malformed_project_file = make "malformed-project-file" Project Server []
let unknown_project_field = make "unknown-project-field" Project Server []
let invalid_project_value = make "invalid-project-value" Project Server []
let missing_project_path = make "missing-project-path" Project Server []
let duplicate_project_field = make "duplicate-project-field" Project Server []
let unmet_jasmin_version = make "unmet-jasmin-version" Project Server []
let all = List.rev !registry
let name code = code.name
let stage code = code.stage
let source code = code.source
let tags code = code.tags

let stage_name = function
  | Parse -> "parse"
  | Annotation -> "annotation"
  | Typing -> "typing"
  | Warning -> "warning"
  | Constant_time -> "constant-time"
  | Internal -> "internal"
  | Size -> "size"
  | Project -> "project"

let source_name = function
  | Compiler -> "jasmin"
  | Ct_checker -> "jasmin-ct"
  | Server -> "jasmin-lsp"

let documentation =
  "https://github.com/nirapod-labs/jasmin-ide/blob/main/docs/diagnostics.md"

let href code = documentation ^ "#" ^ code.name
let of_name name = List.find_opt (fun code -> String.equal code.name name) all
