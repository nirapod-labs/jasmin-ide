open Jasmin
module Code = Jide_lang.Code

let starts_with ~prefix s =
  let n = String.length prefix in
  String.length s >= n && String.equal (String.sub s 0 n) prefix

let ends_with ~suffix s =
  let n = String.length suffix and length = String.length s in
  length >= n && String.equal (String.sub s (length - n) n) suffix

let contains ~sub s =
  let n = String.length sub and length = String.length s in
  let rec at index =
    index + n <= length
    && (String.equal (String.sub s index n) sub || at (index + 1))
  in
  at 0

(* The first rule whose test holds. The tests are written in the order of the
   constructors of [Pretyping.tyerror], and each one is the sentence that
   [Pretyping.pp_tyerror] writes for it. Two constructors write a message that
   starts alike: [InvalidArrayType] and [TypeMismatch] ("the expression has
   type ...", told apart by how the sentence ends), and [DuplicateAlias] and
   [TypeNotFound] ("Type '...'", told apart by what follows the name). *)
let of_tyerror message =
  let is = String.equal message in
  let starts prefix = starts_with ~prefix message in
  let has sub = contains ~sub message in
  if starts "unknown variable: " then Code.unknown_variable
  else if starts "unknown function: " then Code.unknown_function
  else if
    starts "the expression has type "
    && ends_with ~suffix:" instead of array" message
  then Code.not_an_array
  else if starts "the expression has type " && has " instead of " then
    Code.type_mismatch
  else if starts "no operator " then Code.no_operator
  else if starts "invalid operator " then Code.invalid_operator
  else if
    starts "function “" && has " has no return statement (but its signature"
  then Code.missing_return
  else if starts "return statement of function " && has " values instead of "
  then Code.wrong_return_count
  else if starts "In function “" && has "return statement variable" then
    Code.return_storage_mismatch
  else if starts "invalid number of arguments, " then Code.wrong_argument_count
  else if starts "invalid number of lvalues, " then Code.wrong_lvalue_count
  else if starts "The function " && has " is already declared at " then
    Code.duplicate_function
  else if starts "Type '" && has " is already declared at " then
    Code.duplicate_alias
  else if starts "Type '" && ends_with ~suffix:"' not found" message then
    Code.unknown_type
  else if starts "Type " && has " is not allowed as array element" then
    Code.invalid_array_element
  else if starts "can not implicitly cast " then Code.invalid_cast
  else if starts "globals should have type word; found: " then
    Code.invalid_global_type
  else if is "the definition is an array and not a word" then
    Code.global_array_not_word
  else if is "the definition is a word and not an array" then
    Code.global_word_not_array
  else if is "operator-assign requires a lvalue" then
    Code.assign_operator_without_lvalue
  else if is "function calls not allowed at that point" then
    Code.call_not_allowed
  else if is "primitive calls not allowed at that point" then
    Code.intrinsic_not_allowed
  else if starts "unknown primitive: " then Code.unknown_intrinsic
  else if
    starts "primitive accepts no size annotation: "
    || starts "primitive “"
       && has " only accepts the following size annotations: "
  then Code.wrong_intrinsic_suffix
  else if is "Pointer allowed only on array" then Code.pointer_needs_array
  else if is "packs should be unsigned" then Code.signed_pack
  else if starts "wrong word-size (" && has ") in pack" then
    Code.invalid_pack_word_size
  else if starts "wrong element-size (" && has ") in pack" then
    Code.invalid_pack_element_size
  else if starts "wrong length of pack; expected: " then Code.wrong_pack_length
  else if
    starts "primitive operator " && has " does not support zero-extension to "
  then Code.unsupported_zero_extension
  else Code.type_error

let of_hierror (error : Utils.hierror) =
  if error.Utils.err_internal then Code.internal_error
  else
    match (error.Utils.err_sub_kind, error.Utils.err_kind) with
    | Some "param expansion", _ -> Code.parameter_expansion_error
    | _, ("typing error" | "typing") -> Code.type_error
    | _, "unexpected annotation" -> Code.unexpected_annotation
    | _ -> Code.compile_error

(* The warnings the checks can print are the ones of the parser, of typing and
   of the passes [Compile.preprocess] runs, which are all that run. Each rule
   is the sentence the compiler writes for one [Utils.warning] kind. Several
   kinds write more than one sentence ([Deprecated], and [Always], which is
   every warning that has no kind of its own), and the rules for those take
   the sentence's fixed start. *)
let of_warning message =
  let starts prefix = starts_with ~prefix message in
  let has sub = contains ~sub message in
  if starts "unused variable " then Code.unused_variable
  else if starts "the variable " && has " is already declared at " then
    Code.duplicate_variable
  else if starts "Syntax " && has " is deprecated" then Code.deprecated_syntax
  else if starts "Intrinsic operator " && has " is deprecated" then
    Code.deprecated_intrinsic
  else if starts "export function will be inlined" then Code.inlined_export_call
  else if starts "vector suffix simplified from " then
    Code.simplified_vector_suffix
  else if starts "an array copy is introduced" then Code.introduced_array_copy
  else if
    starts "ignored " || has " is ignored, since "
    || starts "invalid constraint for argument "
  then Code.ignored_annotation
  else if starts "no need to return a [reg const ptr] " then
    Code.redundant_pointer_return
  else if starts "ill-formed value for the JASMINPATH environment variable" then
    Code.ill_formed_jasminpath
  else if has "deprecated" then Code.deprecated_feature
  else Code.compiler_warning
