let failures = ref 0

let check name condition =
  if not condition then (
    incr failures;
    Printf.printf "FAIL %s\n%!" name)

(* The tests say where a byte is by quoting the source around it, never by a
   number written by hand: [byte_of_in text ~within ~name] is where [name]
   starts inside the first place [within] sits in the text. *)
let byte_of text fragment =
  let text_length = String.length text in
  let fragment_length = String.length fragment in
  let rec from index =
    if index + fragment_length > text_length then None
    else if String.equal (String.sub text index fragment_length) fragment then
      Some index
    else from (index + 1)
  in
  if fragment_length = 0 then Some 0 else from 0

let byte_of_in text ~within ~name =
  match byte_of text within with
  | None -> None
  | Some start -> (
      let window = String.sub text start (String.length within) in
      match byte_of window name with
      | None -> None
      | Some offset -> Some (start + offset))

let byte_after text ~within ~name =
  match byte_of_in text ~within ~name with
  | None -> None
  | Some start -> Some (start + String.length name)

let resolve ?(idirs = []) ?(files = []) file text =
  let read path = List.assoc_opt (Filename.basename path) files in
  Jide_engine.Resolve.of_text ~idirs ~read ~file text

let index_of (resolved : Jide_engine.Resolve.t) path =
  match Jide_engine.Resolve.file resolved path with
  | Some index -> index
  | None -> Jide_engine.Index.of_text ~file:path "" |> fst

let span_of text ~within ~name =
  match byte_of_in text ~within ~name with
  | None -> Jide_lang.Span.make ~start_byte:0 ~end_byte:0
  | Some start ->
      Jide_lang.Span.make ~start_byte:start
        ~end_byte:(start + String.length name)

(* A function fact as the checker leaves it: the name span is the identity,
   the file and the byte where the name starts, and the signature is what the
   compiler typed. *)
let function_fact text ~within ~name ~fs_in ~fs_out =
  let name_span = span_of text ~within ~name in
  {
    Jide_jasmin.Facts.i_kind = Jide_jasmin.Facts.Function;
    i_span = name_span;
    i_name = name;
    i_name_span = name_span;
    i_annot = [];
    i_sig = Some { Jide_jasmin.Facts.fs_in; fs_out };
    i_vars = [];
  }

let facts_of items = { Jide_jasmin.Facts.items; uses = []; calls = [] }

let complete_at ?trigger ?(arch = Jide_jasmin.Arch.X86_64) (resolved, index)
    ~byte =
  Jide_engine.Complete.completion ?trigger ~arch ~index ~resolve:resolved ~byte
    ()

let complete_in (resolved, index) ~text ~within ~name =
  match byte_of_in text ~within ~name with
  | None -> None
  | Some byte -> Some (complete_at (resolved, index) ~byte)

let labels (completion : Jide_engine.Complete.completion) =
  List.map
    (fun (item : Jide_engine.Complete.item) -> item.label)
    completion.items

let find item_label (completion : Jide_engine.Complete.completion) =
  List.find_opt
    (fun (item : Jide_engine.Complete.item) ->
      String.equal item.label item_label)
    completion.items

let has_label completion label = find label completion <> None
let no_label completion label = not (has_label completion label)

let kind_of completion label =
  Option.map
    (fun (item : Jide_engine.Complete.item) -> item.kind)
    (find label completion)

let detail_of completion label =
  Option.bind (find label completion) (fun (item : Jide_engine.Complete.item) ->
      item.detail)

let signature_at ?facts (resolved, index) ~byte =
  Jide_engine.Complete.signature_help ~arch:Jide_jasmin.Arch.X86_64 ?facts
    ~index ~resolve:resolved ~byte ()

(* ------------------------------------------------------------------ *)
(* One small program: a global, an alias, three functions and a block *)

let basic =
  {|u64 counter = 0;
type word = u64;

#[stacksize=64]
fn add(reg u64 a, reg u64 b) -> reg u64 {
  reg u64 c;
  c = a + b;
  return c;
}

fn branch(reg u64 n) -> reg u64 {
  reg u64 out;
  out = 0;
  if n {
    reg u64 inner;
    inner = 1;
    out = inner;
  }
  return out;
}

fn main() -> reg u64 {
  reg u64 x;
  x = add(counter, 1);
  return x;
}
|}

let basic_facts =
  facts_of
    [
      function_fact basic ~within:"fn add(reg u64 a, reg u64 b)" ~name:"add"
        ~fs_in:[ "reg u64"; "reg u64" ] ~fs_out:[ "reg u64" ];
      function_fact basic ~within:"fn main() -> reg u64" ~name:"main" ~fs_in:[]
        ~fs_out:[ "reg u64" ];
    ]

let test_completion_in_a_function_body () =
  let file = "/work/basic.jazz" in
  let resolved = resolve file basic in
  let index = index_of resolved file in
  match
    complete_in (resolved, index) ~text:basic ~within:"  x = add(counter, 1);"
      ~name:"x"
  with
  | None -> check "basic: the body has a position" false
  | Some completion ->
      check "basic: a local is in scope" (has_label completion "x");
      check "basic: a local is a variable"
        (kind_of completion "x" = Some Jide_engine.Complete.Variable);
      check "basic: a function is in scope" (has_label completion "add");
      check "basic: a function is a function"
        (kind_of completion "add" = Some Jide_engine.Complete.Function);
      check "basic: a function carries its written signature"
        (match detail_of completion "add" with
        | Some detail ->
            String.equal detail "fn add(reg u64 a, reg u64 b) -> reg u64"
        | None -> false);
      check "basic: a global is in scope" (has_label completion "counter");
      check "basic: a type alias is not a statement"
        (no_label completion "word");
      check "basic: a statement keyword is offered" (has_label completion "if");
      check "basic: a statement keyword has the keyword kind"
        (kind_of completion "if" = Some Jide_engine.Complete.Keyword);
      check "basic: a top-level keyword is not a statement"
        (no_label completion "fn" && no_label completion "param");
      check "basic: a type is not a statement" (no_label completion "u64");
      check "basic: another function's local is not in scope"
        (no_label completion "c");
      check "basic: another function's parameter is not in scope"
        (no_label completion "a");
      check "basic: a function is not in scope before it is written"
        (no_label completion "main")

let test_block_scope () =
  let file = "/work/basic.jazz" in
  let resolved = resolve file basic in
  let index = index_of resolved file in
  match
    complete_in (resolved, index) ~text:basic ~within:"  return out;"
      ~name:"out"
  with
  | None -> check "block: the position exists" false
  | Some completion ->
      check "block: the variable before the block is in scope"
        (has_label completion "out");
      check "block: the parameter is in scope" (has_label completion "n");
      check "block: a declaration inside the block ends with it"
        (no_label completion "inner")

let test_completion_at_the_top_level () =
  let file = "/work/basic.jazz" in
  let resolved = resolve file basic in
  let index = index_of resolved file in
  let completion = complete_at (resolved, index) ~byte:(String.length basic) in
  check "top level: a function is not an item" (no_label completion "main");
  check "top level: no function of the file is offered"
    (no_label completion "add");
  check "top level: a global is not an item" (no_label completion "counter");
  check "top level: the alias starts a global, so it is offered"
    (has_label completion "word");
  check "top level: a local of a body is not in scope" (no_label completion "x");
  check "top level: the top keywords are offered"
    (List.for_all (has_label completion)
       [ "fn"; "export"; "inline"; "param"; "require"; "from"; "namespace" ]
    && has_label completion "type"
    && has_label completion "exec");
  check "top level: a type starts a global" (has_label completion "u64");
  check "top level: a statement keyword is not offered"
    (no_label completion "reg"
    && no_label completion "return"
    && no_label completion "if"
    && no_label completion "while");
  check "top level: global is a storage class, not an item"
    (no_label completion "global");
  check "top level: the item words are all lexer words"
    (List.for_all
       (fun word -> List.mem word Jide_engine.Complete.keywords)
       Jide_engine.Complete.top_words);
  check "top level: the prefix is empty" (String.equal completion.prefix "")

let test_the_prefix_filters_the_list () =
  let file = "/work/basic.jazz" in
  let resolved = resolve file basic in
  let index = index_of resolved file in
  match byte_after basic ~within:"  x = add(counter, 1);" ~name:"add" with
  | None -> check "prefix: the position exists" false
  | Some byte ->
      let completion = complete_at (resolved, index) ~byte in
      check "prefix: the word being typed is read"
        (String.equal completion.prefix "add");
      check "prefix: the span is that word"
        (Jide_lang.Span.compare completion.span
           (Jide_lang.Span.make ~start_byte:(byte - 3) ~end_byte:byte)
        = 0);
      check "prefix: every item matches it"
        (List.for_all
           (fun (item : Jide_engine.Complete.item) ->
             Jide_engine.Complete.match_band ~prefix:"add" item.label <> None)
           completion.items);
      check "prefix: the function is offered" (has_label completion "add");
      check "prefix: a name that does not match is dropped"
        (no_label completion "counter");
      check "prefix: a keyword that does not match is dropped"
        (no_label completion "fn")

let test_annotation_keys () =
  let file = "/work/basic.jazz" in
  let resolved = resolve file basic in
  let index = index_of resolved file in
  match byte_after basic ~within:"#[stacksize=64]" ~name:"#[stacksi" with
  | None -> check "annotation: the position exists" false
  | Some byte ->
      let completion = complete_at (resolved, index) ~byte in
      check "annotation: only the matching key is offered"
        (labels completion = [ "stacksize" ]);
      check "annotation: a key has the annotation kind"
        (kind_of completion "stacksize"
        = Some Jide_engine.Complete.Annotation_key);
      check "annotation: no keyword is offered" (no_label completion "fn");
      check "colon: the second trigger character asks for the keys"
        (labels
           (complete_at ~trigger:Jide_engine.Complete.Colon (resolved, index)
              ~byte:(String.length basic))
        = Jide_engine.Complete.annotation_keys);
      check "colon: no keyword comes back"
        (no_label
           (complete_at ~trigger:Jide_engine.Complete.Colon (resolved, index)
              ~byte:(String.length basic))
           "fn")

(* ------------------------------------------------------------------ *)
(* Intrinsics after a hash *)

(* A primitive call's name starts after a hash, here with no name written
   yet, and the same with a prefix already typed. *)
let hashed =
  {|fn f(reg u64 x) -> reg u64 {
  reg u64 y;
  y = #
  return y;
}
|}

let prefixed =
  {|fn f(reg u64 x) -> reg u64 {
  reg u64 y;
  y = #AES
  return y;
}
|}

let test_intrinsics_after_a_hash () =
  let file = "/work/hashed.jazz" in
  let resolved = resolve file hashed in
  let index = index_of resolved file in
  (match byte_after hashed ~within:"y = #" ~name:"#" with
  | None -> check "intrinsics: the position exists" false
  | Some byte ->
      let x86 =
        complete_at ~arch:Jide_jasmin.Arch.X86_64 (resolved, index) ~byte
      in
      let arm =
        complete_at ~arch:Jide_jasmin.Arch.Arm_m4 (resolved, index) ~byte
      in
      check "intrinsics: the x86-64 list is every spelling of its table"
        (List.length (labels x86) = 676);
      check "intrinsics: the arm-m4 list is every spelling of its table"
        (List.length (labels arm) = 200);
      check "intrinsics: a sized spelling is offered"
        (has_label x86 "VPADD_8u32" && has_label arm "ADDScc");
      check "intrinsics: the typing forms are offered"
        (has_label x86 "spill" && has_label arm "declassify");
      check "intrinsics: AESDEC is an x86-64 intrinsic" (has_label x86 "AESDEC");
      check "intrinsics: AESDEC is not an arm-m4 intrinsic"
        (no_label arm "AESDEC");
      check "intrinsics: CLZ is an arm-m4 intrinsic" (has_label arm "CLZ");
      check "intrinsics: CLZ is not an x86-64 intrinsic" (no_label x86 "CLZ");
      check "intrinsics: the architecture decides the list"
        (labels x86 <> labels arm);
      check "intrinsics: an intrinsic has the intrinsic kind"
        (kind_of x86 "AESDEC" = Some Jide_engine.Complete.Intrinsic);
      check "intrinsics: no keyword is offered after a hash"
        (no_label x86 "fn" && no_label x86 "reg");
      check "intrinsics: no name in scope is offered after a hash"
        (no_label x86 "x" && no_label x86 "y");
      check "intrinsics: no annotation key is offered after a hash"
        (no_label x86 "stacksize");
      check "intrinsics: the hash trigger asks for the same list"
        (labels
           (complete_at ~trigger:Jide_engine.Complete.Hash
              ~arch:Jide_jasmin.Arch.X86_64 (resolved, index) ~byte)
        = labels x86));
  let resolved = resolve file prefixed in
  let index = index_of resolved file in
  match byte_after prefixed ~within:"y = #AES" ~name:"#AES" with
  | None -> check "intrinsics: the prefixed position exists" false
  | Some byte ->
      let completion =
        complete_at ~arch:Jide_jasmin.Arch.X86_64 (resolved, index) ~byte
      in
      check "intrinsics: the prefix is the name typed after the hash"
        (String.equal completion.prefix "AES");
      check "intrinsics: every item matches the prefix"
        (List.for_all
           (fun (item : Jide_engine.Complete.item) ->
             Jide_engine.Complete.match_band ~prefix:"AES" item.label <> None)
           completion.items);
      check "intrinsics: AESDEC is offered for the prefix"
        (has_label completion "AESDEC");
      check "intrinsics: ADD is dropped by the prefix"
        (no_label completion "ADD")

let test_the_fixed_tables () =
  let keywords = Jide_engine.Complete.keywords in
  check "keywords: the lexer's 49 words less the wildcard"
    (List.length keywords = 48);
  check "keywords: fn is one" (List.mem "fn" keywords);
  check "keywords: namespace is one" (List.mem "namespace" keywords);
  check "keywords: require is one" (List.mem "require" keywords);
  check "keywords: u64 is one" (List.mem "u64" keywords);
  check "keywords: the wildcard is not a candidate"
    (not (List.mem "_" keywords));
  let keys = Jide_engine.Complete.annotation_keys in
  check "annotation keys: 19 of them" (List.length keys = 19);
  check "annotation keys: stacksize is one" (List.mem "stacksize" keys);
  check "annotation keys: calldepth is one" (List.mem "calldepth" keys);
  check "annotation keys: ct is one" (List.mem "ct" keys);
  check "annotation keys: sct is one" (List.mem "sct" keys);
  check "annotation keys: they are sorted" (keys = List.sort String.compare keys)

let test_signature_help () =
  let file = "/work/basic.jazz" in
  let resolved = resolve file basic in
  let index = index_of resolved file in
  (match byte_after basic ~within:"  x = add(counter, 1);" ~name:"add(" with
  | None -> check "signature: the call exists" false
  | Some byte -> (
      match signature_at ~facts:basic_facts (resolved, index) ~byte with
      | None -> check "signature: the call has a signature" false
      | Some signature ->
          check "signature: the callee is the name as written"
            (String.equal signature.callee "add");
          check "signature: the parameters are the checked types"
            (signature.parameters = [ "reg u64"; "reg u64" ]);
          check "signature: the label is the signature"
            (String.equal signature.label "add(reg u64, reg u64) -> reg u64");
          check "signature: the first argument is active" (signature.active = 0)
      ));
  (match
     byte_after basic ~within:"  x = add(counter, 1);" ~name:"add(counter,"
   with
  | None -> check "signature: the second argument exists" false
  | Some byte -> (
      match signature_at ~facts:basic_facts (resolved, index) ~byte with
      | None -> check "signature: the second argument has a signature" false
      | Some signature ->
          check "signature: the argument after the comma is active"
            (signature.active = 1)));
  (match
     byte_after basic ~within:"  x = add(counter, 1);" ~name:"add(counter, 1)"
   with
  | None -> check "signature: the closed call exists" false
  | Some byte ->
      check "signature: a closed call asks for nothing"
        (signature_at ~facts:basic_facts (resolved, index) ~byte = None));
  (* A fact whose name span is not the declaration's is not that
     declaration's signature: the identity is the file and the byte of the
     name, so the answer falls back to the source the index renders. *)
  let shifted_facts =
    facts_of
      [
        {
          (function_fact basic ~within:"fn add(reg u64 a, reg u64 b)"
             ~name:"add" ~fs_in:[ "reg u64"; "reg u64" ] ~fs_out:[ "reg u64" ])
          with
          Jide_jasmin.Facts.i_name_span =
            Jide_lang.Span.make ~start_byte:0 ~end_byte:3;
        };
      ]
  in
  match byte_after basic ~within:"  x = add(counter, 1);" ~name:"add(" with
  | None -> check "signature: the fallback position exists" false
  | Some byte -> (
      match signature_at ~facts:shifted_facts (resolved, index) ~byte with
      | None -> check "signature: the fallback answers" false
      | Some signature ->
          check "signature: a shifted fact is not the declaration's"
            (signature.parameters = [ "reg u64 a"; "reg u64 b" ]);
          check "signature: the fallback label is the written signature"
            (String.equal signature.label "add(reg u64 a, reg u64 b) -> reg u64")
      )

(* ------------------------------------------------------------------ *)
(* A call inside a namespace, and the qualified call after it *)

let namespaced =
  {|namespace A {
  fn mul(reg u64 a, reg u64 b) -> reg u64 {
    reg u64 p;
    p = a * b;
    return p;
  }

  fn twice(reg u64 v) -> reg u64 {
    reg u64 r;
    r = mul(v, 2);
    return r;
  }
}

fn use_it(reg u64 x) -> reg u64 {
  reg u64 y;
  y = A::mul(x, 3);
  return y;
}
|}

let namespaced_facts =
  facts_of
    [
      function_fact namespaced ~within:"fn mul(reg u64 a, reg u64 b)"
        ~name:"mul" ~fs_in:[ "reg u64"; "reg u64" ] ~fs_out:[ "reg u64" ];
      function_fact namespaced ~within:"fn twice(reg u64 v)" ~name:"twice"
        ~fs_in:[ "reg u64" ] ~fs_out:[ "reg u64" ];
    ]

let test_a_namespace () =
  let file = "/work/namespaced.jazz" in
  let resolved = resolve file namespaced in
  let index = index_of resolved file in
  (match
     complete_in (resolved, index) ~text:namespaced ~within:"    return r;"
       ~name:"return"
   with
  | None -> check "namespace: the inner position exists" false
  | Some completion ->
      check "namespace: the namespace's own function is in scope, unqualified"
        (has_label completion "mul");
      check "namespace: its parameter is in scope" (has_label completion "v");
      check "namespace: the other function's local is not in scope"
        (no_label completion "p");
      check "namespace: a function is not in scope before it is written"
        (no_label completion "twice");
      check "namespace: an inner name is not offered qualified"
        (no_label completion "A::mul"));
  let completion =
    match
      complete_in (resolved, index) ~text:namespaced
        ~within:"  y = A::mul(x, 3);" ~name:"y"
    with
    | Some completion -> completion
    | None -> complete_at (resolved, index) ~byte:0
  in
  check "namespace: the namespace's function is qualified outside it"
    (has_label completion "A::mul");
  check "namespace: the second function is qualified too"
    (has_label completion "A::twice");
  check "namespace: a function is not in scope in its own body"
    (no_label completion "use_it");
  check "namespace: the inner name is not in scope unqualified"
    (no_label completion "mul");
  (* A call inside the namespace, and the qualified call after it. *)
  (match byte_after namespaced ~within:"    r = mul(v, 2);" ~name:"mul(" with
  | None -> check "namespace: the inner call exists" false
  | Some byte -> (
      match signature_at ~facts:namespaced_facts (resolved, index) ~byte with
      | None -> check "namespace: the inner call has a signature" false
      | Some signature ->
          check "namespace: the inner callee is the name written"
            (String.equal signature.callee "mul");
          check "namespace: the inner call takes the checked types"
            (signature.parameters = [ "reg u64"; "reg u64" ])));
  match byte_after namespaced ~within:"  y = A::mul(x, 3);" ~name:"A::mul(" with
  | None -> check "namespace: the qualified call exists" false
  | Some byte -> (
      match signature_at ~facts:namespaced_facts (resolved, index) ~byte with
      | None -> check "namespace: the qualified call has a signature" false
      | Some signature ->
          check "namespace: the qualified callee is the whole name"
            (String.equal signature.callee "A::mul");
          check "namespace: the qualified call takes the checked types"
            (signature.parameters = [ "reg u64"; "reg u64" ]);
          check "namespace: its first argument is active" (signature.active = 0)
      )

(* ------------------------------------------------------------------ *)
(* A required file, and a call the parser dropped at the end of the file *)

let library = {|fn other(reg u64 a) -> reg u64 {
  return a;
}
|}

let entry =
  {|require "lib.jazz"

fn helper(reg u64 a, reg u64 b) -> reg u64 {
  reg u64 c;
  c = other(a);
  return c;
}

fn run(reg u64 seed) -> reg u64 {
  reg u64 r;
  r = helper(seed, 1);
  return r;
}
|}

(* The text a client holds while the last argument is still being typed. The
   parser drops the whole file at an unfinished call, so the names come from
   the snapshot of the text before it, which [entry] is. *)
let partial_entry =
  match
    byte_after entry ~within:"  r = helper(seed, 1);" ~name:"helper(seed, "
  with
  | Some byte -> String.sub entry 0 byte
  | None -> entry

let entry_facts =
  facts_of
    [
      function_fact entry ~within:"fn helper(reg u64 a, reg u64 b)"
        ~name:"helper" ~fs_in:[ "reg u64"; "reg u64" ] ~fs_out:[ "reg u64" ];
    ]

let test_a_required_file_and_a_partial_call () =
  let file = "/work/entry.jazz" in
  let resolved = resolve ~files:[ ("lib.jazz", library) ] file entry in
  let index = index_of resolved file in
  (match
     complete_in (resolved, index) ~text:entry ~within:"  c = other(a);"
       ~name:"other"
   with
  | None -> check "require: the position exists" false
  | Some completion ->
      check "require: the required function is in scope"
        (has_label completion "other");
      check "require: it is a function"
        (kind_of completion "other" = Some Jide_engine.Complete.Function);
      check "require: its detail is its own source"
        (match detail_of completion "other" with
        | Some detail -> String.equal detail "fn other(reg u64 a) -> reg u64"
        | None -> false);
      check "require: the file's own function is not in scope in its own body"
        (no_label completion "helper");
      check "require: the parameters are in scope" (has_label completion "a");
      check "require: the later function is not in scope"
        (no_label completion "run"));
  (match
     complete_in (resolved, index) ~text:entry ~within:"  r = helper(seed, 1);"
       ~name:"r"
   with
  | None -> check "require: the second function's body has a position" false
  | Some completion ->
      check "require: the file's own function is in scope once declared"
        (has_label completion "helper"));
  let partial_index = Jide_engine.Index.of_text ~file partial_entry |> fst in
  (match
     byte_of_in partial_entry ~within:"r = helper(seed, " ~name:"helper"
   with
  | None -> check "partial: the call exists" false
  | Some byte ->
      check "partial: the parser dropped the unfinished call"
        (Jide_engine.Index.find_occurrence partial_index ~byte = None));
  (match byte_after entry ~within:"  c = other(a);" ~name:"other(" with
  | None -> check "require: the required call exists" false
  | Some byte -> (
      match signature_at ~facts:entry_facts (resolved, index) ~byte with
      | None -> check "require: the required call has a signature" false
      | Some signature ->
          check "require: the parameters come from the required file's index"
            (signature.parameters = [ "reg u64 a" ]);
          check "require: the label is that file's signature"
            (String.equal signature.label "other(reg u64 a) -> reg u64")));
  match
    Jide_engine.Complete.signature_help ~arch:Jide_jasmin.Arch.X86_64
      ~facts:entry_facts ~index:partial_index ~resolve:resolved
      ~byte:(String.length partial_entry)
      ()
  with
  | None ->
      check "partial: the call at the end of the file has a signature" false
  | Some signature ->
      check "partial: the callee is read from the text"
        (String.equal signature.callee "helper");
      check "partial: the parameters are the checked types"
        (signature.parameters = [ "reg u64"; "reg u64" ]);
      check "partial: the label is the signature"
        (String.equal signature.label "helper(reg u64, reg u64) -> reg u64");
      check "partial: the argument after the comma is active"
        (signature.active = 1)

(* The snapshot is older than the text: the client typed after the last
   check. The word comes from the text as it is now, and the scope from the
   snapshot at the same place. In [branch] the user has typed a new line
   [  ou] above [return out;]; in [main] an unfinished call. *)
let test_a_text_newer_than_the_snapshot () =
  let file = "/work/basic.jazz" in
  let resolved = resolve file basic in
  let index = index_of resolved file in
  let anchor = "  return out;" in
  let typed = "  ou" in
  let now =
    let at = Option.get (byte_of basic anchor) in
    String.sub basic 0 at ^ typed ^ "\n"
    ^ String.sub basic at (String.length basic - at)
  in
  let byte = Option.get (byte_of now (typed ^ "\n")) + String.length typed in
  let completion =
    Jide_engine.Complete.completion ~text:now ~arch:Jide_jasmin.Arch.X86_64
      ~index ~resolve:resolved ~byte ()
  in
  check "newer text: the word is read from the text as it is now"
    (String.equal completion.Jide_engine.Complete.prefix "ou");
  check "newer text: the local of that function is offered"
    (labels completion = [ "out" ]);
  let signature =
    let written = "  x = add(counter, 1);" and typed = "  x = add(counter, " in
    let at = Option.get (byte_of basic written) in
    let now =
      String.sub basic 0 at ^ typed
      ^ String.sub basic
          (at + String.length written)
          (String.length basic - at - String.length written)
    in
    Jide_engine.Complete.signature_help ~text:now ~facts:basic_facts
      ~arch:Jide_jasmin.Arch.X86_64 ~index ~resolve:resolved
      ~byte:(at + String.length typed)
      ()
  in
  check "newer text: signature help finds the call in the text as it is now"
    (match signature with
    | Some signature ->
        signature.active = 1 && String.equal signature.callee "add"
    | None -> false)

(* ------------------------------------------------------------------ *)
(* What fits the position *)

(* One program whose names are known, and two anchors, a comment in the body
   of [target] and a comment at the top level after it. A test replaces an
   anchor with the text a user has typed so far, and asks for completion at
   the end of it: the snapshot is the program, the text is the live buffer. *)
let positions =
  {|param int SHA_ROUNDS = 64;
param int ROUNDS = 10;
param int round_k = 3;
param int Mid_value = 1;
u64[2] __sigma0_4x = {1, 2};
type word = u64;

namespace Small {
  fn sum(reg u64 a) -> reg u64 {
    return a;
  }

  fn diff(reg u64 a) -> reg u64 {
    return a;
  }

  namespace Inner {
    fn deep(reg u64 a) -> reg u64 {
      return a;
    }
  }
}

fn target(reg u64 p, stack u8 q) -> reg u64 {
  reg u64 local;
  reg u64 res;
  local = p;
  // body anchor
  return local;
}

// top anchor
|}

let positions_file = "/work/positions.jazz"

let positions_snapshot =
  lazy
    (let resolved = resolve positions_file positions in
     (resolved, index_of resolved positions_file))

(* The completion at the end of [fragment], which stands in for [anchor]. *)
let typed ?(arch = Jide_jasmin.Arch.X86_64) ?(anchor = "// body anchor")
    fragment =
  let resolved, index = Lazy.force positions_snapshot in
  let start = Option.get (byte_of positions anchor) in
  let length = String.length anchor in
  let text =
    String.sub positions 0 start
    ^ fragment
    ^ String.sub positions (start + length)
        (String.length positions - start - length)
  in
  Jide_engine.Complete.completion ~text ~arch ~index ~resolve:resolved
    ~byte:(start + String.length fragment)
    ()

let top fragment = typed ~anchor:"// top anchor" fragment
let all_labels completion names = List.for_all (has_label completion) names
let none_of completion names = List.for_all (no_label completion) names

let types_only completion =
  List.for_all
    (fun (item : Jide_engine.Complete.item) ->
      List.mem item.label Jide_engine.Complete.type_words
      || item.kind = Jide_engine.Complete.Type_alias
      || List.mem item.label [ "ptr"; "const"; "mut" ])
    completion.Jide_engine.Complete.items

let test_type_positions () =
  let after_reg = typed "reg " in
  check "type: after reg the pointer words and the types"
    (all_labels after_reg [ "ptr"; "const"; "mut"; "u8"; "u64"; "u256" ]);
  check "type: after reg the wider forms and the sorts"
    (all_labels after_reg [ "ui32"; "si64"; "int"; "bool" ]);
  check "type: after reg the alias in scope" (has_label after_reg "word");
  check "type: after reg the alias is an alias"
    (kind_of after_reg "word" = Some Jide_engine.Complete.Type_alias);
  check "type: after reg nothing but types and pointer words"
    (types_only after_reg);
  check "type: after reg no variable, function or statement keyword"
    (none_of after_reg
       [ "local"; "p"; "res"; "target"; "Small::sum"; "if"; "return"; "fn" ]);
  check "type: after stack the same list"
    (labels (typed "stack ") = labels after_reg);
  check "type: after reg const only ptr"
    (labels (typed "reg const ") = [ "ptr" ]);
  check "type: after stack mut only ptr"
    (labels (typed "stack mut ") = [ "ptr" ]);
  let after_ptr = typed "reg mut ptr " in
  check "type: after ptr the types" (all_labels after_ptr [ "u64"; "word" ]);
  check "type: after ptr no pointer word"
    (none_of after_ptr [ "ptr"; "const"; "mut"; "local" ]);
  let after_inline = typed "inline " in
  check "type: after inline in a body the types"
    (all_labels after_inline [ "int"; "u64"; "word" ]
    && none_of after_inline [ "ptr"; "local"; "fn" ]);
  check "type: after global the types"
    (all_labels (typed "global ") [ "u8"; "word" ]
    && types_only (typed "global "));
  check "type: a prefix filters the types"
    (labels (typed "reg u12") = [ "u128" ]);
  check "type: an alias is filtered by its prefix too"
    (labels (typed "reg wo") = [ "word" ]);
  let param = top "param " in
  check "type: after param the types"
    (all_labels param [ "int"; "u32"; "word" ] && types_only param);
  let alias = top "type other = " in
  check "type: after type X = the types"
    (all_labels alias [ "u64"; "bool"; "word" ] && types_only alias);
  check "type: the name after type is new" ((top "type ").items = []);
  (* The headers: a storage class begins a parameter and a result. *)
  let storage = [ "reg"; "stack"; "inline"; "global" ] in
  check "type: a parameter list starts with a storage class"
    (labels (top "fn f(") = List.sort String.compare storage);
  check "type: so does the next parameter"
    (labels (top "fn f(reg u64 a, ") = List.sort String.compare storage);
  check "type: so does the result list"
    (labels (top "fn f(reg u64 a) -> ") = List.sort String.compare storage);
  check "type: so does the next result"
    (labels (top "fn f() -> reg u64, ") = List.sort String.compare storage);
  check "type: so does a parenthesised result"
    (labels (top "fn f() -> (reg u64, ") = List.sort String.compare storage);
  check "type: after a result's storage class the types"
    (all_labels (top "fn f() -> reg ") [ "u64"; "word"; "ptr" ]);
  check "type: inline in a result list is a storage class"
    (all_labels (top "fn f() -> inline ") [ "u64"; "word" ]
    && no_label (top "fn f() -> inline ") "fn");
  check "type: the array length after a type is an expression"
    (all_labels (typed "reg u64[") [ "SHA_ROUNDS"; "ROUNDS" ]
    && no_label (typed "reg u64[") "word")

(* A word that names something new offers nothing: the user is inventing it. *)
let test_new_names () =
  check "new name: the name after fn" ((top "fn ").items = []);
  check "new name: the name of an exported function"
    ((top "export fn ").items = []);
  check "new name: the name of an inline function, typed so far"
    ((top "inline fn _").items = []);
  check "new name: the name after fn is not an existing function"
    ((top "fn tar").items = []);
  check "new name: the name after namespace" ((top "namespace S").items = []);
  check "new name: the name after a type in a body"
    ((typed "reg u64 lo").items = []);
  check "new name: the name after a type with a space"
    ((typed "reg u64 ").items = []);
  check "new name: the name after an array type"
    ((typed "stack u64[4] ").items = []);
  check "new name: the name after an alias" ((typed "reg word ").items = []);
  check "new name: the second name of a declaration"
    ((typed "reg u64 a, b").items = []);
  check "new name: the name of a parameter"
    ((top "fn f(reg u64 ").items = []
    && (top "fn f(reg u64 a, stack u8 ").items = []);
  check "new name: the name of a param"
    ((top "param int ").items = [] && (top "param word ").items = []);
  check "new name: the name of a global"
    ((top "u64 ").items = [] && (top "u64[4] ").items = []);
  check "new name: the name of an alias" ((top "type ").items = []);
  check "new name: a use after the declaration is a normal position"
    (has_label (typed "reg u64 a; lo") "local")

(* Only the keywords that fit the position. *)
let test_keywords_by_position () =
  let expression = typed "local = p + " in
  check "keywords: an expression offers true and false"
    (all_labels expression [ "true"; "false" ]);
  check "keywords: an expression offers no other keyword"
    (List.for_all
       (fun (item : Jide_engine.Complete.item) ->
         item.kind <> Jide_engine.Complete.Keyword
         || List.mem item.label [ "true"; "false" ])
       expression.items);
  check "keywords: an expression offers the values in scope"
    (all_labels expression [ "local"; "p"; "res"; "SHA_ROUNDS" ]);
  check "keywords: an expression offers no alias" (no_label expression "word");
  let after_shift = typed "local = p >> 4 f" in
  check "keywords: only false starts with f after an operand"
    (labels after_shift = [ "false" ]);
  check "keywords: fn, for and from are not expressions"
    (none_of (typed "local = f") [ "fn"; "for"; "from" ]);
  check "keywords: if and while are not expressions"
    (none_of (typed "local = ") [ "if"; "while"; "return"; "reg" ]);
  let statement = typed "" in
  check "keywords: a statement starts with a storage class or a control word"
    (all_labels statement
       [ "reg"; "stack"; "inline"; "global"; "if"; "while"; "for"; "return" ]);
  check "keywords: a statement offers the names it can call or assign"
    (all_labels statement [ "local"; "res"; "Small::sum" ]);
  check "keywords: a statement is not an item or a type"
    (none_of statement [ "fn"; "param"; "require"; "u64"; "word"; "true" ]);
  check "keywords: after a block ends a statement starts again"
    (has_label (typed "if p { local = p; }\n  ") "for");
  check "keywords: after else only if"
    (labels (typed "if p { local = p; } else ") = [ "if" ]);
  check "keywords: the top level offers the item words and the types"
    (all_labels (top "")
       [ "fn"; "export"; "param"; "require"; "type"; "u64"; "word" ]);
  check "keywords: the top level offers no statement word or value"
    (none_of (top "") [ "if"; "reg"; "true"; "target"; "SHA_ROUNDS"; "local" ]);
  check "keywords: after export only fn" (labels (top "export ") = [ "fn" ]);
  check "keywords: after inline at the top only fn"
    (labels (top "inline ") = [ "fn" ]);
  check "keywords: after annotations the item words come back"
    (has_label (top "#[stacksize=8]\n") "fn");
  check "keywords: the name after from is the user's" ((top "from ").items = []);
  check "keywords: after from NAME only require"
    (labels (top "from Lib ") = [ "require" ]);
  let exec = top "exec " in
  check "keywords: after exec the functions"
    (all_labels exec [ "target"; "Small::sum" ]
    && none_of exec [ "fn"; "local"; "word"; "u64" ])

(* After a qualifier only what the namespace declares. *)
let test_namespaces () =
  let small = typed "local = Small::" in
  check "namespace: after Small:: its own names, nested ones qualified"
    (labels small = [ "Small::Inner::deep"; "Small::diff"; "Small::sum" ]);
  check "namespace: the prefix is the whole qualified word"
    (String.equal small.prefix "Small::");
  check "namespace: the span is the whole qualified word"
    (let byte = small.span.Jide_lang.Span.end_byte in
     small.span.Jide_lang.Span.start_byte = byte - 7);
  check "namespace: a client filtering on the word keeps every item"
    (List.for_all
       (fun (item : Jide_engine.Complete.item) ->
         String.starts_with ~prefix:small.prefix item.label)
       small.items);
  let typing = typed "local = Small::su" in
  check "namespace: a further prefix narrows them"
    (labels typing = [ "Small::sum" ]);
  check "namespace: the name is labelled as the scope labels it"
    (kind_of typing "Small::sum" = Some Jide_engine.Complete.Function);
  check "namespace: a nested qualifier"
    (labels (typed "local = Small::Inner::") = [ "Small::Inner::deep" ]);
  check "namespace: no keyword, no local, no other function"
    (none_of small [ "if"; "local"; "target"; "SHA_ROUNDS"; "true" ]);
  check "namespace: a name of another namespace is not offered"
    (labels (typed "local = Nope::") = []);
  check "namespace: in a type position only the aliases of the namespace"
    (labels (typed "reg Small::") = []);
  check "namespace: a qualified name after a statement start"
    (labels (typed "Small::d") = [ "Small::diff" ]);
  let half = typed "local = Small:" in
  let signed = typed "#VPSIGN_16s" in
  check "intrinsic: a signed vector suffix once its sign is typed"
    (all_labels signed [ "VPSIGN_16s16" ]);
  check "intrinsic: no signed spelling before the sign is typed"
    (none_of (typed "#VPSIGN_16") [ "VPSIGN_16s16" ]
    && all_labels (typed "#VPSIGN_16") [ "VPSIGN_16u16" ]);
  check "intrinsic: the unsigned twin of a signed spelling"
    (Jide_engine.Complete.unsigned_spelling "VPSIGN_16s16" = Some "VPSIGN_16u16"
    && Jide_engine.Complete.unsigned_spelling "ADD_64" = None);
  check "namespace: one colon typed of two already offers the names"
    (all_labels half [ "Small::sum"; "Small::diff" ]);
  check "namespace: one colon typed is part of the word"
    (String.equal half.prefix "Small:");
  check "namespace: a colon after a space is not part of a word"
    (String.equal (typed "local = Small :").prefix "");
  check "namespace: the colon of a subarray still offers the names"
    (all_labels (typed "local = res[0:") [ "local"; "p" ]
    && all_labels (typed "local = res[p:") [ "local"; "p" ])

(* A comment and a string hide the words they hold. *)
let test_inert () =
  check "inert: after a line comment" ((typed "// sha").items = []);
  check "inert: after a line comment with a hash"
    ((typed "// #vpadd").items = []);
  check "inert: inside a block comment" ((typed "/* sha").items = []);
  check "inert: inside a nested block comment"
    ((typed "/* a /* b */ sha").items = []);
  check "inert: inside a string" ((typed "assert(\"sha").items = []);
  check "inert: inside a string after an escaped quote"
    ((typed "assert(\"a\\\"sha").items = []);
  check "inert: an empty prefix inside a comment" ((typed "// ").items = []);
  check "inert: at the top level" ((top "// ").items = []);
  check "inert: a closed block comment is code again"
    (has_label (typed "/* c */ local = sha") "SHA_ROUNDS");
  check "inert: a closed nested comment is code again"
    (has_label (typed "/* a /* b */ c */ local = sha") "SHA_ROUNDS");
  check "inert: a closed string is code again"
    (has_label (typed "assert(\"x\", sha") "SHA_ROUNDS");
  check "inert: the next line after a line comment is code"
    (has_label (typed "// c\n  local = sha") "SHA_ROUNDS");
  check "inert: the annotation keys are hidden in a comment too"
    ((typed "// #[st").items = [])

(* How a typed word matches, and how the matches are ordered. *)
let test_matching () =
  let band prefix label = Jide_engine.Complete.match_band ~prefix label in
  check "match: the same case is band 0" (band "SHA" "SHA256_K" = Some 0);
  check "match: another case is band 1" (band "sha" "SHA256_K" = Some 1);
  check "match: the start of a part is band 2" (band "k" "SHA256_K" = Some 2);
  check "match: a longer start of a part" (band "rou" "ROUNDS" = Some 1);
  check "match: a part after an underscore" (band "rou" "SHA_ROUNDS" = Some 2);
  check "match: after leading underscores" (band "sig" "__sigma0_4x" = Some 2);
  check "match: a part after a qualifier" (band "su" "Small::sum" = Some 2);
  check "match: the middle of a part is no match" (band "ound" "ROUNDS" = None);
  check "match: a different letter is no match" (band "x" "SHA256_K" = None);
  check "match: an empty word matches in band 0" (band "" "anything" = Some 0);
  check "match: a word longer than the label" (band "abcd" "ab" = None);
  check "match: a prefix with no letter" (band "_" "__x" = Some 0);
  check "match: an underscore is not the start of a part" (band "_" "a_b" = None);
  check "match: digits" (band "256" "SHA256_K" = None);
  (* The completions. *)
  let sha = typed "local = sha" in
  check "match: sha finds SHA_ROUNDS" (has_label sha "SHA_ROUNDS");
  check "match: sha is band 1 for SHA_ROUNDS"
    (match find "SHA_ROUNDS" sha with
    | Some item -> item.band = 1
    | None -> false);
  check "match: the span is the typed word, so a client replaces it whole"
    (String.equal sha.prefix "sha");
  check "match: a part finds the name"
    (has_label (typed "local = mid") "Mid_value");
  check "match: k finds the name by its last part"
    (has_label (typed "local = k") "round_k");
  check "match: sig finds a name with leading underscores"
    (has_label (typed "local = sig") "__sigma0_4x");
  check "match: an empty prefix still returns everything"
    (List.length (typed "local = ").items >= 8);
  let rou = typed "local = rou" in
  check "match: same case, other case, part: in that order"
    (labels rou = [ "round_k"; "ROUNDS"; "SHA_ROUNDS" ]);
  check "match: the bands are 0, 1 and 2"
    (List.map (fun (item : Jide_engine.Complete.item) -> item.band) rou.items
    = [ 0; 1; 2 ]);
  (* Within a band the scope's order: a local, a parameter, then a name of
     the file; and a keyword never above a name of its band. *)
  let re = typed "re" in
  check "match: a local before a keyword of the same band"
    (match (find "res" re, find "reg" re) with
    | Some local, Some keyword ->
        local.band = keyword.band && local.group < keyword.group
    | _ -> false);
  let position name completion =
    let rec at index = function
      | [] -> max_int
      | label :: rest ->
          if String.equal label name then index else at (index + 1) rest
    in
    at 0 (labels completion)
  in
  check "match: the local is listed before the keywords"
    (position "res" re < position "reg" re
    && position "res" re < position "return" re);
  check "match: the groups: a local, a function of the file, a keyword"
    (let completion = typed "t" in
     position "target" completion < position "true" completion
     || not (has_label completion "true"));
  let local_first = typed "local = p" in
  check "match: a parameter before a global"
    (position "p" local_first < position "__sigma0_4x" local_first
    || not (has_label local_first "__sigma0_4x"));
  check "match: the typed case wins over a looser match"
    (let completion = typed "local = R" in
     position "ROUNDS" completion < position "round_k" completion);
  check "match: a type word is matched ignoring case too"
    (has_label (typed "reg U6") "u64")

(* The signature of an intrinsic is its detail. *)
let test_intrinsic_details () =
  let completion = typed "local = #vpadd" in
  check "intrinsic: a typed word in another case finds the spelling"
    (has_label completion "VPADD_8u32");
  check "intrinsic: the same case outranks it"
    (let upper = typed "local = #VPADD" in
     match (find "VPADD_8u32" upper, find "VPADD_8u32" completion) with
     | Some upper, Some lower -> upper.band = 0 && lower.band = 1
     | _ -> false);
  check "intrinsic: a part finds it"
    (has_label (typed "local = #8u32") "VPADD_8u32");
  check "intrinsic: a bare name carries its signature"
    (match detail_of (typed "local = #AESDEC") "AESDEC" with
    | Some detail -> String.starts_with ~prefix:"AESDEC(" detail
    | None -> false);
  check "intrinsic: a sized spelling carries one too"
    (match detail_of (typed "local = #ADD_64") "ADD_64" with
    | Some detail ->
        String.starts_with ~prefix:"ADD_64(" detail
        && String.contains detail '>'
    | None -> false);
  check "intrinsic: a typing form has none"
    (detail_of (typed "local = #spil") "spill" = None)

(* ------------------------------------------------------------------ *)
(* Paths and include names *)

module C = Jide_engine.Complete

(* A tree that exists only here. A directory lists its entries; an entry that
   is itself a key of the tree is a directory. [stats] counts the questions
   asked about whether an entry is a directory. *)
let tree =
  [
    ( "/work/proj/src",
      [
        "main.jazz";
        "a.jinc";
        "b.jazz";
        "sha256-core.jinc";
        "notes.txt";
        "lib";
        "lib2";
        ".hidden";
        "_build";
      ] );
    ("/work/proj/src/lib", [ "x.jinc"; "deep"; "readme.md" ]);
    ("/work/proj/src/lib/deep", [ "y.jazz" ]);
    ("/work/proj/src/lib2", [ "z.jinc" ]);
    ("/work/proj/src/.hidden", [ "h.jinc" ]);
    ("/work/proj/src/_build", [ "g.jinc" ]);
    ("/work/proj/common", [ "c.jinc"; "notes.txt" ]);
    ("/work/proj", [ "src"; "common"; "top.jinc" ]);
    ("/work/inc", [ "hash.jinc"; "util"; "Hash2.jazz" ]);
    ("/work/inc/util", [ "u.jinc" ]);
  ]

let stats = ref 0
let reads = ref []

let fake : C.read_directory =
 fun path ->
  reads := path :: !reads;
  let key = Jide_engine.Index.normalise path in
  match List.assoc_opt key tree with
  | None -> None
  | Some names ->
      Some
        (List.map
           (fun name ->
             {
               C.name;
               directory =
                 lazy
                   (incr stats;
                    List.mem_assoc (key ^ "/" ^ name) tree);
             })
           names)

let document = "/work/proj/src/main.jazz"
let idirs = [ ("std", "/work/inc") ]

(* [at source] reads a source with an [@] where the cursor is, and answers the
   completion there. The text is analysed as it stands, the marker removed. *)
let at ?(read_directory = fake) source =
  let byte = String.index source '@' in
  let text =
    String.sub source 0 byte
    ^ String.sub source (byte + 1) (String.length source - byte - 1)
  in
  let resolved = resolve ~idirs document text in
  let index = index_of resolved document in
  C.completion ~read_directory ~arch:Jide_jasmin.Arch.X86_64 ~index
    ~resolve:resolved ~byte ()

let paths_of completion = labels completion

let test_a_bare_require () =
  let completion = at {|require "@";|} in
  check "path: the directories and the source files beside the document"
    (paths_of completion
    = [ "lib/"; "lib2/"; "a.jinc"; "b.jazz"; "sha256-core.jinc" ]);
  check "path: a directory is a folder and a file is a file"
    (kind_of completion "lib/" = Some C.Folder
    && kind_of completion "a.jinc" = Some C.File
    && kind_of completion "b.jazz" = Some C.File);
  check "path: the document itself is not offered"
    (no_label completion "main.jazz");
  check "path: a hidden entry, _build and another kind of file are left out"
    (none_of completion [ ".hidden/"; "_build/"; "notes.txt"; "readme.md" ]);
  check "path: only a directory asks for the menu again"
    (List.for_all
       (fun (item : C.item) -> item.retrigger = (item.kind = C.Folder))
       completion.items);
  check "path: a quoted item is replaced by its label"
    (List.for_all (fun (item : C.item) -> item.text = None) completion.items)

let test_the_edit_range () =
  let source = {|require "lib/de@";|} in
  let completion = at source in
  let cursor = String.index source '@' in
  check "range: the typed component is the prefix" (completion.prefix = "de");
  check "range: the span is the last component and nothing before it"
    (completion.span.Jide_lang.Span.start_byte = cursor - 2
    && completion.span.Jide_lang.Span.end_byte = cursor);
  check "range: the directory is offered with its slash"
    (labels completion = [ "deep/" ]);
  let empty = at {|require "../lib/@";|} in
  check "range: after a slash the prefix is empty and the span is empty"
    (empty.prefix = ""
    && empty.span.Jide_lang.Span.start_byte = empty.span.Jide_lang.Span.end_byte
    )

let test_a_parent_and_nested_directories () =
  let parent = at {|require "../@";|} in
  check "dir: ../ lists the parent directory"
    (paths_of parent = [ "common/"; "src/"; "top.jinc" ]);
  let sibling = at {|require "../common/@";|} in
  check "dir: ../common/ lists that one" (paths_of sibling = [ "c.jinc" ]);
  let nested = at {|require "lib/@";|} in
  check "dir: a nested directory" (paths_of nested = [ "deep/"; "x.jinc" ]);
  let deeper = at {|require "lib/deep/@";|} in
  check "dir: two levels down" (paths_of deeper = [ "y.jazz" ]);
  let back = at {|require "../src/@";|} in
  check "dir: the document is left out however its directory is spelled"
    (no_label back "main.jazz" && has_label back "a.jinc");
  check "dir: a directory that does not exist offers nothing"
    ((at {|require "nowhere/@";|}).items = [])

let test_several_strings () =
  let second = at {|require "a.jinc" "@";|} in
  check "several: the second string is completed too"
    (has_label second "b.jazz" && has_label second "lib/");
  let third = at {|require "a.jinc" "lib/x.jinc" "lib/@";|} in
  check "several: the third string reads its own directory"
    (paths_of third = [ "deep/"; "x.jinc" ])

let test_from () =
  let completion = at {|from std require "@";|} in
  check "from: the directory the name is bound to"
    (paths_of completion = [ "util/"; "Hash2.jazz"; "hash.jinc" ]);
  let nested = at {|from std require "util/@";|} in
  check "from: a directory below it" (paths_of nested = [ "u.jinc" ]);
  check "from: a name no include path binds offers nothing"
    ((at {|from nope require "@";|}).items = []);
  check "from: an absolute path is refused, as the compiler refuses it"
    ((at {|from std require "/work/proj/@";|}).items = []);
  let second = at {|from std require "hash.jinc" "u@";|} in
  check "from: the second string of a require" (paths_of second = [ "util/" ]);
  let absolute = at {|require "/work/inc/@";|} in
  check "from: a bare require may be absolute"
    (paths_of absolute = [ "util/"; "Hash2.jazz"; "hash.jinc" ])

let test_matching_a_path () =
  let upper = at {|require "SHA@";|} in
  check "match: a name in another case is found"
    (paths_of upper = [ "sha256-core.jinc" ]);
  check "match: it is band 1, as a name in another case is"
    (match find "sha256-core.jinc" upper with
    | Some item -> item.band = 1
    | None -> false);
  let part = at {|require "core@";|} in
  check "match: the part after a dash is a part"
    (match find "sha256-core.jinc" part with
    | Some item -> item.band = 2
    | None -> false);
  let dotted = at {|require "jinc@";|} in
  check "match: the extension is a part too" (has_label dotted "a.jinc");
  let upper_first = at {|from std require "ha@";|} in
  check "match: the same case comes before another case"
    (paths_of upper_first = [ "hash.jinc"; "Hash2.jazz" ]);
  check "match: nothing matches nothing" ((at {|require "zzz@";|}).items = [])

let test_a_file_already_required () =
  let completion = at {|require "a.jinc" "@";|} in
  check "required: the file the document already requires comes last"
    (paths_of completion
    = [ "lib/"; "lib2/"; "b.jazz"; "sha256-core.jinc"; "a.jinc" ]);
  let from = at {|from std require "hash.jinc" "@";|} in
  check "required: through a name as well"
    (paths_of from = [ "util/"; "Hash2.jazz"; "hash.jinc" ]);
  let own = at {|require "a.jinc" "a@";|} in
  check "required: the string being typed does not count"
    (match find "a.jinc" own with Some item -> item.group = 2 | None -> false);
  let alone = at {|require "a@";|} in
  check "required: a file typed for the first time is an ordinary one"
    (match find "a.jinc" alone with
    | Some item -> item.group = 1
    | None -> false)

let test_a_require_with_no_quote () =
  let completion = at {|require @|} in
  check "bare: the files are offered with their quotes"
    (match find "a.jinc" completion with
    | Some item -> item.text = Some {|"a.jinc"|}
    | None -> false);
  check "bare: a directory opens its string and asks for the menu"
    (match find "lib/" completion with
    | Some item -> item.text = Some {|"lib/|} && item.retrigger
    | None -> false);
  let typed = at {|require sh@|} in
  check "bare: the word typed is what the edit replaces"
    (paths_of typed = [ "sha256-core.jinc" ] && typed.prefix = "sh");
  let named = at {|from std require @|} in
  check "bare: after from NAME, the directory the name is bound to"
    (match find "hash.jinc" named with
    | Some item -> item.text = Some {|"hash.jinc"|}
    | None -> false);
  check "bare: after a string it is the top level again"
    (no_label (at {|require "a.jinc" @|}) "b.jazz")

let test_after_from () =
  let completion = at {|from @|} in
  check "from: the include names are offered" (paths_of completion = [ "std" ]);
  check "from: a name carries the directory it is bound to"
    (match find "std" completion with
    | Some item -> item.detail = Some "/work/inc" && item.kind = C.Include_name
    | None -> false);
  check "from: a typed word filters them"
    (paths_of (at {|from st@|}) = [ "std" ]);
  check "from: a word that fits none offers none" ((at {|from q@|}).items = []);
  check "from: after the name only require is offered"
    (paths_of (at {|from std @|}) = [ "require" ])

let test_nothing_unasked () =
  let division =
    at {|export fn f(reg u64 a) -> reg u64 { reg u64 x; x = a/@1; return x; }|}
  in
  let is_path (item : Jide_engine.Complete.item) =
    item.kind = Jide_engine.Complete.File
    || item.kind = Jide_engine.Complete.Folder
  in
  check "slash: after a division the names in scope"
    (List.exists
       (fun (item : Jide_engine.Complete.item) -> item.label = "a")
       division.items
    && not (List.exists is_path division.items));
  check "slash: a slash outside a require is not a path"
    (not (List.exists is_path (at {|param int n = 4/@2;|}).items));
  check "slash: a require string in a comment is still a comment"
    ((at {|// require "@|}).items = []);
  check "slash: another string is not a path"
    ((at {|export fn f(reg u64 a) -> reg u64 { assert("lib/@"); return a; }|})
       .items = []);
  check "default: with no directory reader nothing is listed"
    ((C.completion ~arch:Jide_jasmin.Arch.X86_64
        ~index:(index_of (resolve document "") document)
        ~resolve:(resolve document "") ~text:{|require "|} ~byte:9 ())
       .items = [])

let test_the_cost_of_a_path () =
  reads := [];
  stats := 0;
  ignore (at {|require "li@";|});
  check "cost: one directory is read" (!reads = [ "/work/proj/src/" ]);
  check "cost: only the entries that match and are not source files are asked"
    (!stats = 2);
  reads := [];
  ignore (at {|require "../common/@";|});
  check "cost: a typed directory is the one read"
    (List.map Jide_engine.Index.normalise !reads = [ "/work/proj/common" ]);
  let many =
    ( "/work/proj/src/many",
      List.init 600 (fun index -> Printf.sprintf "f%03d.jinc" index) )
  in
  let big : C.read_directory =
   fun path ->
    if String.equal (Jide_engine.Index.normalise path) (fst many) then
      Some
        (List.map (fun name -> { C.name; directory = lazy false }) (snd many))
    else None
  in
  let capped = at ~read_directory:big {|require "many/@";|} in
  check "cost: the list is capped"
    (List.length capped.items = C.max_paths && C.max_paths = 500);
  check "cost: the cap keeps the first by name"
    (match capped.items with
    | first :: _ -> first.label = "f000.jinc"
    | [] -> false)

let () =
  test_a_bare_require ();
  test_the_edit_range ();
  test_a_parent_and_nested_directories ();
  test_several_strings ();
  test_from ();
  test_matching_a_path ();
  test_a_file_already_required ();
  test_a_require_with_no_quote ();
  test_after_from ();
  test_nothing_unasked ();
  test_the_cost_of_a_path ();
  test_a_text_newer_than_the_snapshot ();
  test_intrinsics_after_a_hash ();
  test_completion_in_a_function_body ();
  test_block_scope ();
  test_completion_at_the_top_level ();
  test_the_prefix_filters_the_list ();
  test_annotation_keys ();
  test_the_fixed_tables ();
  test_signature_help ();
  test_a_namespace ();
  test_a_required_file_and_a_partial_call ();
  test_type_positions ();
  test_new_names ();
  test_keywords_by_position ();
  test_namespaces ();
  test_inert ();
  test_matching ();
  test_intrinsic_details ();
  if !failures = 0 then print_endline "all completion tests passed"
  else (
    Printf.printf "%d completion test(s) failed\n" !failures;
    exit 1)
