(* Tests for the code of a problem the compiler reports.

   The compiler's typing error type is abstract and its warnings print the
   kind of a warning to nowhere, so the codes are read back from the text the
   compiler writes (see [Classify]). Two kinds of test hold that reading in
   place. A table gives each constructor of [Pretyping.tyerror] and each
   warning the compiler can print in the sentence its printer writes, in the
   form the printer writes it, and says which code the sentence has. Programs
   that make the compiler print some of them are then checked end to end, so
   a compiler that rewords a sentence fails here and does not mislabel a
   diagnostic in an editor. *)

module Code = Jide_lang.Code

let failures = ref 0

let check name condition =
  if not condition then (
    incr failures;
    Printf.printf "FAIL %s\n%!" name)

let name_of code = Code.name code

(* [tyerrors] has one row per constructor of [Pretyping.tyerror], in the order
   the compiler declares them, with the sentence its printer writes for it. A
   constructor that writes a free text, [Unsupported] and [StringError], has
   no sentence of its own and is the generic code. *)
let tyerrors =
  [
    ("UnknownVar", "unknown variable: `x'", Code.unknown_variable);
    ("UnknownFun", "unknown function: `f'", Code.unknown_function);
    ( "InvalidArrayType",
      "the expression has type u64 instead of array",
      Code.not_an_array );
    ( "TypeMismatch",
      "the expression has type u32 instead of u64",
      Code.type_mismatch );
    ( "NoOperator (binary)",
      "no operator + for these types u64 * bool",
      Code.no_operator );
    ("NoOperator (unary)", "no operator ! for these type u64", Code.no_operator);
    ("InvalidOperator", "invalid operator +", Code.invalid_operator);
    ( "NoReturnStatement",
      "function \u{201c}g\u{201d} has no return statement (but its signature \
       claims that 1 values should be returned)",
      Code.missing_return );
    ( "InvalidReturnStatement",
      "return statement of function g has 2 values instead of 1 (as claimed by \
       the signature)",
      Code.wrong_return_count );
    ( "InvalidSignatureStorage",
      "In function \u{201c}g\u{201d}, return statement variable \
       \u{201c}x\u{201d} has storage type \u{201c}reg\u{201d}, which differs \
       from declared return storage type \u{201c}stack\u{201d}",
      Code.return_storage_mismatch );
    ( "InvalidArgCount",
      "invalid number of arguments, 0 provided instead of 1",
      Code.wrong_argument_count );
    ( "InvalidLvalCount",
      "invalid number of lvalues, 2 provided instead of 1",
      Code.wrong_lvalue_count );
    ( "DuplicateFun",
      "The function g is already declared at \"a.jazz\", line 1 (0-10)",
      Code.duplicate_function );
    ( "DuplicateAlias",
      "Type 'a' (ie: 'u32') is already declared at \"a.jazz\", line 2 (5-6) \
       (with type : 'u64')",
      Code.duplicate_alias );
    ("TypeNotFound", "Type 'foo' not found", Code.unknown_type);
    ( "InvalidTypeAlias (named)",
      "Type 't' (ie: 'bool'), defined at \"a.jazz\", line 1 (5-6), is not \
       allowed as array element. Only machine words (w8, w16 ...) allowed",
      Code.invalid_array_element );
    ( "InvalidTypeAlias (anonymous)",
      "Type 'bool' is not allowed as array element. Only machine words (w8, \
       w16 ...) allowed",
      Code.invalid_array_element );
    ("InvalidCast", "can not implicitly cast bool into u64", Code.invalid_cast);
    ( "InvalidTypeForGlobal",
      "globals should have type word; found: \u{2018}bool\u{2019}",
      Code.invalid_global_type );
    ( "GlobArrayNotWord",
      "the definition is an array and not a word",
      Code.global_array_not_word );
    ( "GlobWordNotArray",
      "the definition is a word and not an array",
      Code.global_word_not_array );
    ( "EqOpWithNoLValue",
      "operator-assign requires a lvalue",
      Code.assign_operator_without_lvalue );
    ( "CallNotAllowed",
      "function calls not allowed at that point",
      Code.call_not_allowed );
    ( "PrimNotAllowed",
      "primitive calls not allowed at that point",
      Code.intrinsic_not_allowed );
    ("Unsupported", "this is not supported", Code.type_error);
    ("UnknownPrim", "unknown primitive: \"NOP\"", Code.unknown_intrinsic);
    ( "PrimWrongSuffix (none)",
      "primitive accepts no size annotation: `NOP'",
      Code.wrong_intrinsic_suffix );
    ( "PrimWrongSuffix (some)",
      "primitive \u{201c}ADD\u{201d} only accepts the following size \
       annotations: _64, _32,\n\
       _16,\n\
       _8",
      Code.wrong_intrinsic_suffix );
    ( "PtrOnlyForArray",
      "Pointer allowed only on array",
      Code.pointer_needs_array );
    ("PackSigned", "packs should be unsigned", Code.signed_pack);
    ("PackWrongWS", "wrong word-size (3) in pack", Code.invalid_pack_word_size);
    ( "PackWrongPE",
      "wrong element-size (7) in pack",
      Code.invalid_pack_element_size );
    ( "PackWrongLength",
      "wrong length of pack; expected: 2; found: 3",
      Code.wrong_pack_length );
    ( "UnsupportedZeroExtend",
      "primitive operator MOVZX does not support zero-extension to u256",
      Code.unsupported_zero_extension );
    ( "StringError",
      "memory/array assignment are not allowed here",
      Code.type_error );
  ]

let test_tyerror_sentences () =
  List.iter
    (fun (constructor, sentence, expected) ->
      let got = Jide_jasmin.Classify.of_tyerror sentence in
      check
        (Printf.sprintf "tyerror %s: expected %s, got %s" constructor
           (name_of expected) (name_of got))
        (got = expected))
    tyerrors

(* The constructors share a start in two places, and the sentences that tell
   them apart must not be taken for each other. *)
let test_tyerror_lookalikes () =
  let code = Jide_jasmin.Classify.of_tyerror in
  check "lookalike: an array expected is not a type mismatch"
    (code "the expression has type u64 instead of array" <> Code.type_mismatch);
  check "lookalike: a type mismatch is not an array expected"
    (code "the expression has type u64 instead of bool" = Code.type_mismatch);
  check "lookalike: a missing type is not a duplicate alias"
    (code "Type 'a' not found" = Code.unknown_type);
  check "lookalike: a duplicate alias is not a missing type"
    (code "Type 'a' (ie: 'u32') is already declared at \"f\", line 1 (0)"
    = Code.duplicate_alias);
  check "lookalike: a sentence the compiler does not write is generic"
    (code "unknown variable" = Code.type_error);
  check "lookalike: nothing is read from the middle of a sentence"
    (code "in f: unknown variable: `x'" = Code.type_error);
  check "lookalike: the empty message is generic" (code "" = Code.type_error)

let hierror ?(internal = false) ?sub_kind kind =
  {
    Jasmin.Utils.err_msg =
      (fun formatter -> Format.pp_print_string formatter "m");
    err_loc = Jasmin.Utils.Lnone;
    err_funname = None;
    err_kind = kind;
    err_sub_kind = sub_kind;
    err_internal = internal;
  }

let test_hierrors () =
  let code = Jide_jasmin.Classify.of_hierror in
  check "hierror: a typing error"
    (code (hierror "typing error") = Code.type_error);
  check "hierror: typing" (code (hierror "typing") = Code.type_error);
  check "hierror: an unexpected annotation"
    (code (hierror "unexpected annotation") = Code.unexpected_annotation);
  check "hierror: a compilation error"
    (code (hierror "compilation error") = Code.compile_error);
  check "hierror: compilation"
    (code (hierror "compilation") = Code.compile_error);
  check "hierror: a kind nobody knows is the generic compile error"
    (code (hierror "something new") = Code.compile_error);
  check "hierror: the parameter expansion has its own code"
    (code (hierror ~sub_kind:"param expansion" "compilation error")
    = Code.parameter_expansion_error);
  check "hierror: another pass is the generic compile error"
    (code (hierror ~sub_kind:"stack allocation" "compilation error")
    = Code.compile_error);
  check "hierror: an unexpected error is internal, whatever its kind"
    (code (hierror ~internal:true "typing error") = Code.internal_error)

(* One row per sentence the checks can print: the parser's, typing's, and those
   of the passes [Compile.preprocess] runs. *)
let warnings =
  [
    ("UnusedVar", "unused variable x", Code.unused_variable);
    ( "DuplicateVar",
      "the variable x is already declared at \"a.jazz\", line 2 (10-11)",
      Code.duplicate_variable );
    ( "Deprecated (cast)",
      "Syntax (int)e is deprecated. Use (uint)e, (sint)e, or just e instead",
      Code.deprecated_syntax );
    ( "Deprecated (access)",
      "Syntax t[u64 e] is deprecated. Use t[:u64 e] instead",
      Code.deprecated_syntax );
    ( "Deprecated (intrinsic)",
      "Intrinsic operator 'X' is deprecated. Please use 'Y' instead.",
      Code.deprecated_intrinsic );
    ( "InlinedCallToExport",
      "export function will be inlined",
      Code.inlined_export_call );
    ( "SimplifyVectorSuffix",
      "vector suffix simplified from 4u32 to _32",
      Code.simplified_vector_suffix );
    ( "IntroduceArrayCopy",
      "an array copy is introduced",
      Code.introduced_array_copy );
    ( "Always (alignment)",
      "ignored alignment annotation in array slice",
      Code.ignored_annotation );
    ( "Always (ill-formed)",
      "ignored ill-formed required_alignment annotation",
      Code.ignored_annotation );
    ( "Always (unknown argument)",
      "ignored unknown argument b in \u{201c}required_alignment\u{201d} \
       annotation",
      Code.ignored_annotation );
    ( "Always (inplace)",
      "ignored \u{201c}inplace\u{201d} annotation",
      Code.ignored_annotation );
    ( "Always (invalid constraint)",
      "invalid constraint for argument a (word-size expected)",
      Code.ignored_annotation );
    ( "Always (stack zero)",
      "\"stackzerosize\" is ignored, since you did not specify a strategy with \
       attribute \"stackzero\"",
      Code.ignored_annotation );
    ( "Always (const pointer)",
      "no need to return a [reg const ptr] p",
      Code.redundant_pointer_return );
    ( "Always (JASMINPATH)",
      "ill-formed value for the JASMINPATH environment variable",
      Code.ill_formed_jasminpath );
    ( "Deprecated (other)",
      "#[declassify] annotations are deprecated: use the #declassify() \
       operator instead",
      Code.deprecated_feature );
    ("a warning nobody knows", "something else", Code.compiler_warning);
  ]

let test_warning_sentences () =
  List.iter
    (fun (kind, sentence, expected) ->
      let got = Jide_jasmin.Classify.of_warning sentence in
      check
        (Printf.sprintf "warning %s: expected %s, got %s" kind
           (name_of expected) (name_of got))
        (got = expected))
    warnings

let file = "probe.jazz"
let x86_64 = Option.get (Jide_jasmin.Adapter.arch_of_string "x86-64")
let linux = Option.get (Jide_jasmin.Adapter.call_conv_of_string "linux")
let run text = Jide_jasmin.Adapter.check x86_64 linux ~file ~text ~idirs:[]

let first_error text =
  match (run text).Jide_jasmin.Adapter.diagnostics with
  | diagnostic :: _ -> Jide_lang.Diagnostic.code_name diagnostic
  | [] -> None

let warning_codes text =
  List.map
    (fun (warning : Jide_jasmin.Warnings.t) -> Code.name warning.code)
    (run text).Jide_jasmin.Adapter.warnings

(* Programs the compiler rejects, with the code its error has. Each message is
   the compiler's own, so a program that stops raising the error it was
   written for stops matching its row. *)
let programs =
  [
    ( "unknown-variable",
      "export fn f() -> reg u64 {\n  reg u64 x;\n  x = y;\n  return x;\n}\n" );
    ( "unknown-function",
      "export fn f() -> reg u64 {\n  reg u64 x;\n  x = g();\n  return x;\n}\n"
    );
    ( "not-an-array",
      "export fn f() -> reg u64 {\n\
      \  reg u64 x y;\n\
      \  x = 1;\n\
      \  y = x[0];\n\
      \  return y;\n\
       }\n" );
    ( "invalid-cast",
      "export fn f() -> reg u64 {\n\
      \  reg u64 x;\n\
      \  reg bool b;\n\
      \  b = true;\n\
      \  x = (64u)b;\n\
      \  return x;\n\
       }\n" );
    ( "no-operator",
      "export fn f() -> reg u64 {\n\
      \  reg u64 x;\n\
      \  reg bool b;\n\
      \  b = true;\n\
      \  x = 1;\n\
      \  x = x + b;\n\
      \  return x;\n\
       }\n" );
    ("missing-return", "fn g() -> reg u64 {\n  reg u64 x;\n  x = 1;\n}\n");
    ( "wrong-return-count",
      "fn g() -> reg u64 {\n  reg u64 x;\n  x = 1;\n  return x, x;\n}\n" );
    ( "return-storage-mismatch",
      "fn g() -> stack u64 {\n  reg u64 x;\n  x = 1;\n  return x;\n}\n" );
    ( "wrong-argument-count",
      "fn g(reg u64 a) -> reg u64 {\n\
      \  return a;\n\
       }\n\
       export fn f() -> reg u64 {\n\
      \  reg u64 x;\n\
      \  x = g();\n\
      \  return x;\n\
       }\n" );
    ( "wrong-lvalue-count",
      "fn g(reg u64 a) -> reg u64 {\n\
      \  return a;\n\
       }\n\
       export fn f() -> reg u64 {\n\
      \  reg u64 x y;\n\
      \  x = 1;\n\
      \  x, y = g(x);\n\
      \  return x;\n\
       }\n" );
    ("duplicate-function", "fn g() { }\nfn g() { }\n");
    ("duplicate-alias", "type a = u64;\ntype a = u32;\n");
    ("unknown-type", "export fn f() {\n  reg foo x;\n}\n");
    ( "invalid-array-element",
      "type t = bool;\nexport fn f() {\n  stack t[2] a;\n}\n" );
    ("invalid-global-type", "bool h = true;\nexport fn f() { }\n");
    ("global-array-not-word", "u64 g = {1, 2};\nexport fn f() { }\n");
    ( "unknown-intrinsic",
      "export fn f() -> reg u64 {\n\
      \  reg u64 x;\n\
      \  x = #NOT_AN_OP(x);\n\
      \  return x;\n\
       }\n" );
    ( "wrong-intrinsic-suffix",
      "export fn f() -> reg u64 {\n\
      \  reg u64 x;\n\
      \  x = 1;\n\
      \  x = #ADD_128(x, x);\n\
      \  return x;\n\
       }\n" );
    ("pointer-needs-array", "export fn f(reg ptr u64 p) {\n}\n");
    ( "signed-pack",
      "export fn f() -> reg u128 {\n\
      \  reg u128 x;\n\
      \  x = (4s32)[1, 2, 3, 4];\n\
      \  return x;\n\
       }\n" );
    ( "wrong-pack-length",
      "export fn f() -> reg u64 {\n\
      \  reg u64 x;\n\
      \  x = (2u32)[1, 2, 3];\n\
      \  return x;\n\
       }\n" );
    ( "assign-operator-without-lvalue",
      "export fn f() -> reg u64 {\n\
      \  reg u64 x;\n\
      \  x = 1;\n\
      \  _ += x;\n\
      \  return x;\n\
       }\n" );
    ( "call-not-allowed",
      "fn g() -> reg u64 { reg u64 x; x = 1; return x; }\n\
       export fn f() -> reg u64 {\n\
      \  reg u64 x;\n\
      \  x = 1;\n\
      \  while (x < g()) { x += 1; }\n\
      \  return x;\n\
       }\n" );
    ("syntax-error", "fn broken( -> { return }");
  ]

let test_programs () =
  List.iter
    (fun (expected, text) ->
      let got = first_error text in
      check
        (Printf.sprintf "program: expected %s, got %s" expected
           (Option.value got ~default:"nothing"))
        (got = Some expected))
    programs

let warning_programs =
  [
    ( "unused-variable",
      "export fn f() -> reg u64 {\n  reg u64 x y;\n  x = 1;\n  return x;\n}\n"
    );
    ( "duplicate-variable",
      "export fn f() -> reg u64 {\n\
      \  reg u64 x;\n\
      \  reg u64 x;\n\
      \  x = 1;\n\
      \  return x;\n\
       }\n" );
    ( "deprecated-syntax",
      "export fn f() -> reg u64 {\n\
      \  reg u64 x;\n\
      \  x = (int)3;\n\
      \  return x;\n\
       }\n" );
    ( "inlined-export-call",
      "export fn f() -> reg u64 {\n\
      \  reg u64 x;\n\
      \  x = 1;\n\
      \  return x;\n\
       }\n\
       export fn h() -> reg u64 {\n\
      \  reg u64 x;\n\
      \  x = f();\n\
      \  return x;\n\
       }\n" );
  ]

let test_warning_programs () =
  List.iter
    (fun (expected, text) ->
      let got = warning_codes text in
      check
        (Printf.sprintf "warning program: expected %s among [%s]" expected
           (String.concat ", " got))
        (List.mem expected got))
    warning_programs

(* The stage a code finds problems in is what the checker prints and what the
   engine asks, and every mapped code must agree with where it is reported. *)
let test_stages () =
  List.iter
    (fun (_, _, code) ->
      check (name_of code ^ " is a typing code") (Code.stage code = Code.Typing))
    tyerrors;
  List.iter
    (fun (_, _, code) ->
      check
        (name_of code ^ " is a warning code")
        (Code.stage code = Code.Warning))
    warnings

let () =
  test_tyerror_sentences ();
  test_tyerror_lookalikes ();
  test_hierrors ();
  test_warning_sentences ();
  test_programs ();
  test_warning_programs ();
  test_stages ();
  if !failures > 0 then (
    Printf.printf "%d classify test(s) failed\n" !failures;
    exit 1)
  else print_endline "all classify tests passed"
