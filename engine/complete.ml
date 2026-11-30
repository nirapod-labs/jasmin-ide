(* Completion and signature help, from a snapshot.

   Nothing here parses, resolves or checks: the input is the index of one
   file, the resolver over it and the typed facts of the last check. The
   parser drops an unfinished call, so a call is read from the text before
   the offset and never from the tree. *)

open Jide_jasmin

type kind =
  | Keyword
  | Function
  | Parameter
  | Variable
  | Global
  | Type_alias
  | Annotation_key
  | Intrinsic
  | Include_name
  | File
  | Folder

type item = {
  label : string;
  kind : kind;
  detail : string option;
  group : int;
  band : int;
  text : string option;
  retrigger : bool;
}

type directory_entry = { name : string; directory : bool Lazy.t }
type read_directory = string -> directory_entry list option

type completion = {
  items : item list;
  prefix : string;
  span : Jide_lang.Span.t;
}

type trigger = Hash | Colon

(* The lexer's own table, so a keyword added to the language reaches
   completion without a second list to keep in step. [_] is a keyword of the
   grammar and never a candidate: it is written where a name is dropped. *)
let keywords =
  List.filter_map
    (fun (word, _token) -> if String.equal word "_" then None else Some word)
    Jasmin.Lexer._keywords

(* The annotation labels the compiler reads, sorted. Each one is a name the
   compiler's own code looks for: the function annotations of
   [FunctionAnnotations], [ct] and [sct] of [SecurityAnnotations], and the
   instruction and variable labels [align], [abbrev], [inline], [inplace],
   [keep], [mmx], [msf], [nospill], [sign] and [spill_to_mmx]. *)
let annotation_keys =
  [
    "abbrev";
    "align";
    "calldepth";
    "ct";
    "inline";
    "inplace";
    "keep";
    "mmx";
    "msf";
    "nospill";
    "returnaddress";
    "sct";
    "sign";
    "spill_to_mmx";
    "stackalign";
    "stackallocsize";
    "stacksize";
    "stackzero";
    "stackzerosize";
  ]

(* ------------------------------------------------------------------ *)
(* Words *)

let is_ident_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
  | _ -> false

let is_blank = function ' ' | '\t' | '\r' | '\n' -> true | _ -> false

(* [word_start text byte] is where the word that ends at [byte] begins. A
   qualified name is one word when no space surrounds its [::], which is the
   rule the index uses for the same names. *)
let word_start (text : string) (byte : int) =
  let byte = max 0 (min byte (String.length text)) in
  let rec back index =
    if index <= 0 then 0
    else if is_ident_char text.[index - 1] then back (index - 1)
    else if index >= 2 && text.[index - 1] = ':' && text.[index - 2] = ':' then
      if index > 2 && is_ident_char text.[index - 3] then back (index - 2)
      else index
    else index
  in
  back byte

let starts_with ~(prefix : string) (label : string) =
  String.starts_with ~prefix label

(* What the word being typed is completed as. A [#] written directly before
   it asks for the intrinsics of the document's architecture, which is how a
   primitive call is written. A [#] followed by an opening bracket asks for the
   annotation keys, and so does a [:] trigger. The [#] is read from
   the text when the client names no trigger, which is what a request arriving
   after the character looks like when the client sends no trigger kind. *)
type context = Names | Intrinsics | Annotation_keys

let context_at (text : string) ~(start : int) (trigger : trigger option) =
  let after_bracket =
    start >= 2 && text.[start - 1] = '[' && text.[start - 2] = '#'
  in
  match trigger with
  | Some Colon -> Annotation_keys
  | _ when after_bracket -> Annotation_keys
  | Some Hash -> Intrinsics
  | None -> if start >= 1 && text.[start - 1] = '#' then Intrinsics else Names

(* ------------------------------------------------------------------ *)
(* Position *)

(* What the text before the offset says about the word being typed. The reading
   is the lexer's own reading, reduced to what a position needs: words,
   numbers, strings, the punctuation, and the delimiters left open. Comments
   nest, as they do in the lexer. *)
type token = Word of string | Num | Str | Sym of string

type opening =
  | Namespace_brace (* the body of [namespace N { ... }] *)
  | Brace (* a function body, a block or an array initialiser *)
  | Fn_paren (* the parameter list of [fn name(...)] *)
  | Paren
  | Annot_bracket (* [#[ ... ]] *)
  | Index_bracket (* [x[ ... ]]: an index or an array length *)

type reading = {
  tokens : token list;  (** the most recent first *)
  open_ : (opening * token list) list;
      (** the delimiters still open, each with the tokens before it *)
  results : int option;
      (** the depth at which a [->] was met in a function header that has not
          reached its body yet *)
  inert : bool;  (** the end of the text is inside a comment or a string *)
  string_open : (int * token list * bool) option;
      (** when the end of the text is inside a string: the byte of its opening
          quote, the tokens before it, and whether it opens at the level of
          the items of the file *)
}

let is_letter = function 'a' .. 'z' | 'A' .. 'Z' | '_' -> true | _ -> false
let is_digit = function '0' .. '9' -> true | _ -> false

let read_before (text : string) (limit : int) =
  let limit = max 0 (min limit (String.length text)) in
  let tokens = ref [] and stack = ref [] and results = ref None in
  let string_open = ref None in
  let push token = tokens := token :: !tokens in
  let rec chars index =
    if index < limit && is_ident_char text.[index] then chars (index + 1)
    else index
  in
  (* A qualified name is one word, whatever follows its last [::], which is
     what {!word_start} reads from the other side. *)
  let rec identifier index =
    let index = chars index in
    if index + 1 < limit && text.[index] = ':' && text.[index + 1] = ':' then
      identifier (index + 2)
    else index
  in
  let rec block depth index =
    if index >= limit then (limit, true)
    else if index + 1 < limit && text.[index] = '*' && text.[index + 1] = '/'
    then if depth = 0 then (index + 2, false) else block (depth - 1) (index + 2)
    else if index + 1 < limit && text.[index] = '/' && text.[index + 1] = '*'
    then block (depth + 1) (index + 2)
    else block depth (index + 1)
  in
  let rec string_end index =
    if index >= limit then (limit, true)
    else
      match text.[index] with
      | '\\' -> string_end (index + 2)
      | '"' -> (index + 1, false)
      | _ -> string_end (index + 1)
  in
  let rec line_end index =
    if index >= limit then None
    else if text.[index] = '\n' then Some (index + 1)
    else line_end (index + 1)
  in
  let pop () =
    match !stack with
    | [] -> None
    | top :: rest ->
        stack := rest;
        Some top
  in
  let rec loop index =
    if index >= limit then false
    else
      let character = text.[index] in
      let next = if index + 1 < limit then Some text.[index + 1] else None in
      if is_blank character then loop (index + 1)
      else if character = '/' && next = Some '/' then
        match line_end (index + 2) with None -> true | Some stop -> loop stop
      else if character = '/' && next = Some '*' then
        match block 0 (index + 2) with
        | _, true -> true
        | stop, false -> loop stop
      else if character = '"' then (
        match string_end (index + 1) with
        | _, true ->
            string_open :=
              Some
                ( index,
                  !tokens,
                  !results = None
                  && List.for_all
                       (fun (kind, _) -> kind = Namespace_brace)
                       !stack );
            true
        | stop, false ->
            push Str;
            loop stop)
      else if is_letter character then (
        let stop = identifier index in
        push (Word (String.sub text index (stop - index)));
        loop stop)
      else if is_digit character then (
        let stop = chars index in
        push Num;
        loop stop)
      else if character = '#' && next = Some '[' then (
        stack := (Annot_bracket, !tokens) :: !stack;
        push (Sym "#[");
        loop (index + 2))
      else if character = '-' && next = Some '>' then (
        results := Some (List.length !stack);
        push (Sym "->");
        loop (index + 2))
      else
        let before = !tokens in
        (match character with
        | '{' ->
            let kind =
              match before with
              | Word _ :: Word "namespace" :: _ -> Namespace_brace
              | _ -> Brace
            in
            results := None;
            stack := (kind, before) :: !stack
        | '(' ->
            let kind =
              match before with
              | Word _ :: Word "fn" :: _ -> Fn_paren
              | _ -> Paren
            in
            stack := (kind, before) :: !stack
        | '[' -> stack := (Index_bracket, before) :: !stack
        | ')' | '}' -> ignore (pop ())
        | ';' -> results := None
        | _ -> ());
        (match character with
        | ']' -> (
            match pop () with
            | Some (Index_bracket, before) -> tokens := Sym "[]" :: before
            | _ -> push (Sym "]"))
        | _ -> push (Sym (String.make 1 character)));
        loop (index + 1)
  in
  let inert = loop 0 in
  {
    tokens = !tokens;
    open_ = !stack;
    results = !results;
    inert;
    string_open = !string_open;
  }

(* Where a word is being typed, as far as the text before it tells. *)
type position =
  | Inert  (** inside a comment or a string *)
  | Expression  (** where a value is written *)
  | Statement  (** where a statement of a body starts *)
  | Storage  (** where a storage class is written: a parameter or a result *)
  | Pointer  (** after [reg] or [stack]: the pointer words, then the type *)
  | Pointer_kind  (** after [const] or [mut]: [ptr] *)
  | Type  (** where a type is written *)
  | Top_level  (** where an item of the file starts *)
  | Words of string list  (** where only these words fit *)
  | New_name  (** where the user names something new *)
  | Callee  (** after [exec]: a function *)

(* The words of the lexer's table that are types: the word sizes, [bool] and
   [int]. Read from the table's tokens so that a type the lexer learns is a
   type here. *)
let type_words =
  List.filter_map
    (fun (word, token) ->
      match token with
      | Jasmin.Parser.T_W _ | Jasmin.Parser.T_BOOL | Jasmin.Parser.T_INT ->
          Some word
      | _ -> None)
    Jasmin.Lexer._keywords

let is_keyword word = String.equal word "_" || List.mem word keywords

(* The grammar's own lists. A storage class begins a parameter, a result or a
   declaration; [ptr], [const] and [mut] follow [reg] or [stack]; an item of
   the file starts with one of the top words or with a type, because [global]
   is a storage class only and a global of the file is written by its type. *)
let storage_words = [ "reg"; "stack"; "inline"; "global" ]
let pointer_words = [ "ptr"; "const"; "mut" ]

let top_words =
  [
    "export";
    "exec";
    "fn";
    "from";
    "inline";
    "namespace";
    "param";
    "require";
    "type";
  ]

let statement_words =
  [
    "assert";
    "else";
    "for";
    "global";
    "if";
    "inline";
    "reg";
    "return";
    "stack";
    "while";
  ]

let expression_words = [ "false"; "true" ]

let rec storage_before = function
  | Word ("ptr" | "const" | "mut") :: rest -> storage_before rest
  | Word ("reg" | "stack" | "inline" | "global") :: _ -> true
  | _ -> false

let starts_item = function
  | [] | Sym (";" | "}" | "]" | ")") :: _ | Str :: _ -> true
  | _ -> false

(* The tokens end a declaration's type, so the next word is the name it
   declares: [reg u64 x], [stack u8[4] t], [param int n], a global [u64 g], and
   a further name after a comma. *)
let declares tokens ~item_level =
  let rec names = function
    | Sym "," :: Word word :: rest when not (is_keyword word) -> names rest
    | tokens -> tokens
  in
  let tokens = names tokens in
  let tokens = match tokens with Sym "[]" :: rest -> rest | _ -> tokens in
  match tokens with
  | Word word :: rest when List.mem word type_words || not (is_keyword word)
    -> (
      storage_before rest
      ||
      match rest with
      | Word "param" :: _ -> item_level
      | _ -> item_level && starts_item rest)
  | _ -> false

let classify (reading : reading) =
  let depth = List.length reading.open_ in
  let top =
    match reading.open_ with [] -> None | (kind, _) :: _ -> Some kind
  in
  let top_level =
    List.for_all (fun (kind, _) -> kind = Namespace_brace) reading.open_
  in
  let in_results =
    match reading.results with
    | Some at -> depth = at || (depth = at + 1 && top = Some Paren)
    | None -> false
  in
  let item_level = top_level && not in_results in
  if List.exists (fun (kind, _) -> kind = Annot_bracket) reading.open_ then
    Expression
  else
    match reading.tokens with
    | Sym ("->" | "(" | ",") :: _ when in_results -> Storage
    | Sym ("(" | ",") :: _ when top = Some Fn_paren -> Storage
    | tokens when declares tokens ~item_level -> New_name
    | Word ("reg" | "stack") :: _ -> Pointer
    | Word ("const" | "mut") :: _ -> Pointer_kind
    | Word ("ptr" | "global") :: _ -> Type
    | Word "inline" :: _ -> if item_level then Words [ "fn" ] else Type
    | Word "param" :: _ when item_level -> Type
    | Sym "=" :: Word _ :: Word "type" :: _ when item_level -> Type
    | Word _ :: Sym "=" :: Word _ :: Word "type" :: _ when item_level ->
        New_name
    | Word "export" :: _ when item_level -> Words [ "fn" ]
    | Word ("fn" | "namespace" | "type" | "from" | "require") :: _
      when item_level ->
        New_name
    | Word "exec" :: _ when item_level -> Callee
    | Word _ :: Word "from" :: _ when item_level -> Words [ "require" ]
    | tokens when item_level ->
        if starts_item tokens then Top_level else Expression
    | Word "else" :: _ -> Words [ "if" ]
    | Sym (";" | "{" | "}" | "]") :: _ when top = Some Brace -> Statement
    | _ -> Expression

(* [position_at text byte] is the position of the word being typed at [byte]
   of [text]: the kind of thing the grammar allows there. *)
let readings (text : string) ~(start : int) (byte : int) =
  let at_cursor = read_before text byte in
  let at_start =
    if at_cursor.inert || start = byte then at_cursor
    else read_before text start
  in
  (at_cursor, at_start)

let position_of (at_cursor, at_start) =
  if at_cursor.inert then Inert else classify at_start

let position_at (text : string) (byte : int) =
  let byte = max 0 (min byte (String.length text)) in
  position_of (readings text ~start:(word_start text byte) byte)

(* ------------------------------------------------------------------ *)
(* Paths *)

(* The place a path or an include name is being written. *)
type site =
  | Written of { from : string option; dir : string; start : int }
      (** inside the string of a require. [dir] is the path typed so far up to
          and with its last slash, and [start] is the byte the last component
          starts at. *)
  | Bare of { from : string option }  (** after [require], no quote yet *)
  | Include_names  (** after [from] *)
  | No_site

let rec without_strings = function
  | Str :: rest -> without_strings rest
  | tokens -> tokens

(* What the words before a require's string say about its [from]. *)
let require_from tokens =
  match tokens with
  | Word "require" :: Word name :: Word "from" :: _ -> Some (Some name)
  | Word "require" :: _ -> Some None
  | _ -> None

let item_level (reading : reading) =
  reading.results = None
  && List.for_all (fun (kind, _) -> kind = Namespace_brace) reading.open_

let site_of (text : string) ~(byte : int) (at_cursor, at_start) =
  match at_cursor.string_open with
  | Some (quote, tokens, true) -> (
      match require_from (without_strings tokens) with
      | None -> No_site
      | Some from ->
          let typed = String.sub text (quote + 1) (byte - quote - 1) in
          if String.contains typed '\n' then No_site
          else
            let cut =
              match String.rindex_opt typed '/' with
              | Some slash -> slash + 1
              | None -> 0
            in
            Written
              { from; dir = String.sub typed 0 cut; start = quote + 1 + cut })
  | Some _ -> No_site
  | None when at_cursor.inert || not (item_level at_start) -> No_site
  | None -> (
      match at_start.tokens with
      | Word "from" :: _ -> Include_names
      | tokens -> (
          match require_from tokens with
          | Some from -> Bare { from }
          | None -> No_site))

(* ------------------------------------------------------------------ *)
(* Completion *)

let kind_of_declaration (kind : Index.kind) =
  match kind with
  | Index.Function -> Some Function
  | Index.Parameter -> Some Parameter
  | Index.Variable -> Some Variable
  | Index.Global -> Some Global
  | Index.Type_alias -> Some Type_alias
  | Index.Namespace | Index.Exec | Index.Require | Index.Intrinsic
  | Index.Annotation | Index.Include | Index.Unknown ->
      None

let rank = function
  | Function -> 0
  | Parameter -> 1
  | Variable -> 2
  | Global -> 3
  | Type_alias -> 4
  | Annotation_key -> 5
  | Intrinsic -> 6
  | Keyword -> 7
  | Include_name -> 8
  | Folder -> 9
  | File -> 10

(* How an item is told apart from its neighbours: how well the typed word
   matches it, then where it comes from, then its name. *)
let compare_item left right =
  match Int.compare left.band right.band with
  | 0 -> (
      match Int.compare left.group right.group with
      | 0 -> (
          match String.compare left.label right.label with
          | 0 -> Int.compare (rank left.kind) (rank right.kind)
          | order -> order)
      | order -> order)
  | order -> order

(* How a typed word matches a label, best first, or [None] when it does not.
   Band 0 is a prefix of the same case, band 1 a prefix whatever the case, and
   band 2 the start of a part of the label, a part being what follows an
   underscore or a [::], so [k] and [rou] find [SHA256_K] and [ROUNDS] and
   [sig] finds [__sigma0_4x]. An empty word matches everything in band 0. *)
let match_band ~(prefix : string) (label : string) =
  if starts_with ~prefix label then Some 0
  else
    let word = String.lowercase_ascii prefix
    and name = String.lowercase_ascii label in
    if starts_with ~prefix:word name then Some 1
    else
      let length = String.length word and total = String.length name in
      let part_start index =
        match name.[index - 1] with '_' | ':' -> true | _ -> false
      in
      let rec from index =
        if index + length > total then false
        else if
          part_start index && String.equal (String.sub name index length) word
        then true
        else from (index + 1)
      in
      if from 1 then Some 2 else None

(* The word an item is written as, so a keyword is told from a name in the
   same band by its group: names of the file come first, keywords last. *)
let keyword_items words =
  List.map
    (fun word ->
      {
        label = word;
        kind = Keyword;
        detail = None;
        group = 3;
        band = 0;
        text = None;
        retrigger = false;
      })
    words

(* Locals and parameters first, then what the file itself declares, then what
   a required file brought in. *)
let items_of_bindings ~(file : string) (bindings : Resolve.binding list) =
  List.filter_map
    (fun (binding : Resolve.binding) ->
      let declaration = binding.Resolve.declaration in
      Option.map
        (fun kind ->
          let group =
            match kind with
            | Parameter | Variable -> 0
            | _ ->
                if String.equal (Index.normalise declaration.Index.file) file
                then 1
                else 2
          in
          {
            label = binding.Resolve.name;
            kind;
            detail = declaration.Index.detail;
            group;
            band = 0;
            text = None;
            retrigger = false;
          })
        (kind_of_declaration declaration.Index.kind))
    bindings

let empty_scope = { Resolve.types = []; funs = []; vars = [] }

(* The candidates the grammar allows at a position: the words that fit and the
   names of the scope that fit. A word written after a qualifier names
   something declared in that namespace, so no keyword is offered there. *)
let candidates_at (position : position) ~(qualified : bool) ~(file : string)
    (scope : Resolve.scope) =
  let words ws = if qualified then [] else keyword_items ws in
  let named bindings = items_of_bindings ~file bindings in
  match position with
  | Inert | New_name -> []
  | Expression -> words expression_words @ named (scope.funs @ scope.vars)
  | Statement -> words statement_words @ named (scope.funs @ scope.vars)
  | Storage -> words storage_words
  | Pointer -> words (pointer_words @ type_words) @ named scope.types
  | Pointer_kind -> words [ "ptr" ]
  | Type -> words type_words @ named scope.types
  | Top_level -> words (top_words @ type_words) @ named scope.types
  | Words ws -> words ws
  | Callee -> named scope.funs

(* A byte of [now] as a byte of [before], the text the snapshot was built
   from. The two share a prefix and a suffix; a byte in the prefix is the
   same, a byte in the suffix moves by the change in length, and a byte in
   the edited part maps to where the edit starts in [before]. *)
let byte_in_snapshot ~before ~now byte =
  let lb = String.length before and ln = String.length now in
  let rec common_prefix i =
    if i < lb && i < ln && before.[i] = now.[i] then common_prefix (i + 1)
    else i
  in
  let prefix = common_prefix 0 in
  let rec common_suffix i =
    if
      i < lb - prefix
      && i < ln - prefix
      && before.[lb - 1 - i] = now.[ln - 1 - i]
    then common_suffix (i + 1)
    else i
  in
  let suffix = common_suffix 0 in
  if byte <= prefix then byte
  else if byte >= ln - suffix then byte - (ln - lb)
  else prefix

(* The names after [#] that the compiler's typing reads itself rather than
   from the architecture's table: [Pretyping] takes them apart before it looks
   an intrinsic up, so no table lists them. *)
let typing_forms = [ "declassify"; "randombytes"; "spill"; "unspill" ]

let after_hash ~arch names =
  let spellings name =
    name
    :: List.filter_map
         (fun suffix ->
           if String.equal suffix "" then None
           else Jide_jasmin.Intrinsics.written_of ~arch ~name ~suffix)
         (Jide_jasmin.Intrinsics.suffixes_of ~arch name)
  in
  List.concat_map spellings names @ typing_forms

(* A vector suffix is written with a sign letter between the element count and
   the element size ([16u16]), and the compiler takes [s] and [u] there as the
   same suffix ([Pretyping.simplify_suffix] drops the sign without a warning).
   The table lists the [u] spelling only. Listing both for every vector
   intrinsic would double the menu, so the [s] spellings are offered once the
   word being typed asks for one: an element count followed by [s]. *)
let leading_digits s =
  let n = String.length s in
  let rec go i = if i < n && is_digit s.[i] then go (i + 1) else i in
  go 0

let suffix_part word =
  match String.rindex_opt word '_' with
  | None -> None
  | Some i ->
      Some
        ( String.sub word 0 (i + 1),
          String.sub word (i + 1) (String.length word - i - 1) )

let sign_at suffix =
  let count = leading_digits suffix and n = String.length suffix in
  if count = 0 || count >= n then None
  else
    let rest = String.sub suffix (count + 1) (n - count - 1) in
    if leading_digits rest = String.length rest then Some (count, suffix.[count])
    else None

let asks_signed prefix =
  match suffix_part prefix with
  | None -> false
  | Some (_, suffix) -> (
      match sign_at suffix with Some (_, ('s' | 'S')) -> true | _ -> false)

let signed_spelling written =
  match suffix_part written with
  | None -> None
  | Some (head, suffix) -> (
      match sign_at suffix with
      | Some (count, 'u') when count + 1 < String.length suffix ->
          Some
            (head ^ String.mapi (fun i c -> if i = count then 's' else c) suffix)
      | _ -> None)

let unsigned_spelling written =
  match suffix_part written with
  | None -> None
  | Some (head, suffix) -> (
      match sign_at suffix with
      | Some (count, 's') when count + 1 < String.length suffix ->
          Some
            (head ^ String.mapi (fun i c -> if i = count then 'u' else c) suffix)
      | _ -> None)

let intrinsic_spellings ~arch ~prefix names =
  let spellings = after_hash ~arch names in
  if asks_signed prefix then
    spellings @ List.filter_map signed_spelling spellings
  else spellings

(* The label of a signature: the callee, its parameters in parentheses and its
   results after an arrow. *)
let label (callee : string) (parameters : string list) (results : string list) =
  Printf.sprintf "%s(%s)%s" callee
    (String.concat ", " parameters)
    (match results with
    | [] -> ""
    | results -> " -> " ^ String.concat ", " results)

(* The parameter labels of an intrinsic. The compiler's description holds a
   type per argument and no name, so the type is what the editor shows: the
   spelling is Jasmin's own, [u64] for a word, [bool] and [int] for the two
   sorts that have no width, and [u8[4]] for an array. *)
let intrinsic_label (ty : Jide_jasmin.Intrinsics.ty) =
  match ty with
  | Jide_jasmin.Intrinsics.Bool -> "bool"
  | Jide_jasmin.Intrinsics.Int -> "int"
  | Jide_jasmin.Intrinsics.Word { signed; bits } ->
      (if signed then "s" else "u") ^ string_of_int bits
  | Jide_jasmin.Intrinsics.Array { bits; length } ->
      Printf.sprintf "u%d[%s]" bits length

(* The parameter and result types of an intrinsic, answered from the
   compiler's own table for [arch]. The name is resolved by the compiler's own
   function, so every spelling it accepts (a size suffix, a vector suffix, an
   arm flag or condition) is resolved the way a check would resolve it, and a
   name no table row holds has no description and therefore no answer. *)
let intrinsic_shape ~(arch : Jide_jasmin.Adapter.arch) ~(callee : string) =
  match
    Jide_jasmin.Intrinsics.resolve
      ~arch:(Jide_jasmin.Arch.to_string arch)
      callee
  with
  | None -> None
  | Some description ->
      Some
        ( List.map intrinsic_label description.Jide_jasmin.Intrinsics.arguments,
          List.map intrinsic_label description.Jide_jasmin.Intrinsics.results )

(* The most items a path completion answers: a directory with more files than
   this is narrowed by typing, not listed whole. *)
let max_paths = 500

let read_directory_from_disk : read_directory =
 fun path ->
  match Sys.readdir path with
  | exception Sys_error _ -> None
  | names ->
      Some
        (Array.to_list
           (Array.map
              (fun name ->
                {
                  name;
                  directory =
                    lazy
                      (try Sys.is_directory (Filename.concat path name)
                       with Sys_error _ -> false);
                })
              names))

let is_source name =
  Filename.check_suffix name ".jinc" || Filename.check_suffix name ".jazz"

let is_hidden name =
  String.equal name "" || name.[0] = '.' || String.equal name "_build"

(* A file name is matched like a name, and also by the parts a dash or a dot
   separates, so [core] finds [sha256-core.jinc]. *)
let path_band ~prefix name =
  match match_band ~prefix name with
  | Some band -> Some band
  | None ->
      match_band ~prefix
        (String.map (function '-' | '.' -> '_' | c -> c) name)

(* The files a require names are written beside the file that writes them, or
   beside the directory [from NAME] binds, and the compiler refuses an
   absolute path after [from]. The candidates are the directories and the
   source files of the one directory the typed path names, matched by its last
   component. *)
let path_items ~(read_directory : read_directory) ~(index : Index.t)
    ~(resolve : Resolve.t) ~at ~byte ~from ~dir ~prefix ~quoted =
  let file = index.Index.file in
  let idirs = Resolve.idirs resolve in
  let base =
    match from with
    | None ->
        if Filename.is_relative file then None else Some (Filename.dirname file)
    | Some name -> List.assoc_opt name idirs
  in
  let directory =
    match base with
    | None -> None
    | Some base ->
        if Filename.is_relative dir then Some (Filename.concat base dir)
        else if from = None then Some dir
        else None
  in
  match directory with
  | None -> []
  | Some directory -> (
      match read_directory directory with
      | None -> []
      | Some entries ->
          let here = at byte in
          let required =
            List.filter_map
              (fun (require : Index.require) ->
                let span = require.Index.written_span in
                if
                  span.Jide_lang.Span.start_byte < here
                  && here < span.Jide_lang.Span.end_byte
                then None
                else
                  Option.map Index.normalise
                    (Resolve.require_path ~idirs ~file require))
              index.Index.requires
          in
          let self = Index.normalise file in
          let item ~path name ~folder band =
            if folder then
              {
                label = name ^ "/";
                kind = Folder;
                detail = None;
                group = 0;
                band;
                text = (if quoted then None else Some ("\"" ^ name ^ "/"));
                retrigger = true;
              }
            else
              {
                label = name;
                kind = File;
                detail = None;
                group = (if List.mem path required then 2 else 1);
                band;
                text = (if quoted then None else Some ("\"" ^ name ^ "\""));
                retrigger = false;
              }
          in
          List.filter_map
            (fun entry ->
              let name = entry.name in
              let path = Index.normalise (Filename.concat directory name) in
              if is_hidden name || String.equal self path then None
              else
                match path_band ~prefix name with
                | None -> None
                | Some band ->
                    if is_source name then
                      Some (item ~path name ~folder:false band)
                    else if Lazy.force entry.directory then
                      Some (item ~path name ~folder:true band)
                    else None)
            entries)

let include_items ~(resolve : Resolve.t) ~prefix =
  List.filter_map
    (fun (name, path) ->
      Option.map
        (fun band ->
          {
            label = name;
            kind = Include_name;
            detail = Some path;
            group = 0;
            band;
            text = None;
            retrigger = false;
          })
        (match_band ~prefix name))
    (Resolve.idirs resolve)

let rec take count = function
  | item :: rest when count > 0 -> item :: take (count - 1) rest
  | _ -> []

let completion ?trigger ?text ?(read_directory = fun _ -> None)
    ~(arch : Jide_jasmin.Adapter.arch) ~(index : Index.t) ~(resolve : Resolve.t)
    ~(byte : int) () =
  let text = Option.value text ~default:index.Index.text in
  let byte = max 0 (min byte (String.length text)) in
  let at = byte_in_snapshot ~before:index.Index.text ~now:text in
  let run start =
    let seen = readings text ~start byte in
    let site = site_of text ~byte seen in
    let start = match site with Written { start; _ } -> start | _ -> start in
    let prefix = String.sub text start (byte - start) in
    let position = position_of seen in
    let matched make names =
      List.filter_map
        (fun name ->
          Option.map (fun band -> make name band) (match_band ~prefix name))
        names
    in
    let plain label kind detail =
      {
        label;
        kind;
        detail;
        group = 0;
        band = 0;
        text = None;
        retrigger = false;
      }
    in
    (* Away from a require, a slash that is a division asks for nothing: a client
       sends a request after every slash, for the sake of a require string. *)
    let candidates =
      match site with
      | Written { from; dir; _ } ->
          path_items ~read_directory ~index ~resolve ~at ~byte ~from ~dir
            ~prefix ~quoted:true
      | Bare { from } ->
          path_items ~read_directory ~index ~resolve ~at ~byte ~from ~dir:""
            ~prefix ~quoted:false
      | Include_names -> include_items ~resolve ~prefix
      | No_site -> (
          if
            position = Inert
            || (prefix = "" && byte > 0 && text.[byte - 1] = '/')
          then []
          else
            match context_at text ~start trigger with
            | Annotation_keys ->
                matched
                  (fun key band ->
                    { (plain key Annotation_key None) with band })
                  annotation_keys
            | Intrinsics ->
                let table = Jide_jasmin.Arch.to_string arch in
                matched
                  (fun name band ->
                    let detail =
                      Option.map
                        (fun (parameters, results) ->
                          label name parameters results)
                        (intrinsic_shape ~arch ~callee:name)
                    in
                    { (plain name Intrinsic detail) with band })
                  (intrinsic_spellings ~arch:table ~prefix
                     (Jide_jasmin.Intrinsics.names ~arch:table))
            | Names ->
                let scope =
                  match
                    Resolve.scope_at resolve ~file:index.Index.file
                      ~byte:(at byte)
                  with
                  | Some scope -> scope
                  | None -> empty_scope
                in
                let qualified =
                  let rec colons index =
                    index + 1 < String.length prefix
                    && ((prefix.[index] = ':' && prefix.[index + 1] = ':')
                       || colons (index + 1))
                  in
                  colons 0
                in
                candidates_at position ~qualified
                  ~file:(Index.normalise index.Index.file)
                  scope)
    in
    let banded =
      match site with
      | No_site ->
          List.filter_map
            (fun item ->
              Option.map
                (fun band -> { item with band })
                (match_band ~prefix item.label))
            candidates
      | Written _ | Bare _ | Include_names -> candidates
    in
    let items = List.sort_uniq compare_item banded in
    let items =
      match site with Written _ | Bare _ -> take max_paths items | _ -> items
    in
    {
      items;
      prefix;
      span = Jide_lang.Span.make ~start_byte:start ~end_byte:byte;
    }
  in
  (* A single [:] right before the cursor, after a name, may be the first half
     of a [::]: [Small:] then completes as [Small::] does. A colon is also how a
     subarray is written ([a[0:i]]), so the qualified reading is kept only when
     it offers something, and a number before the colon never starts one. *)
  let normal = run (word_start text byte) in
  let half =
    if byte >= 2 && text.[byte - 1] = ':' && text.[byte - 2] <> ':' then
      let start = word_start text (byte - 1) in
      if start < byte - 1 && not (is_digit text.[start]) then Some start
      else None
    else None
  in
  match half with
  | Some start when String.equal normal.prefix "" -> (
      match run start with
      | { items = []; _ } -> normal
      | qualified -> qualified)
  | _ -> normal

(* ------------------------------------------------------------------ *)
(* Signature help *)

type signature = {
  label : string;
  parameters : string list;
  active : int;
  callee : string;
}

type delimiter = { character : char; position : int; commas : int }

let skip_string (text : string) limit index =
  let rec loop index =
    if index >= limit then limit
    else
      match text.[index] with
      | '\\' -> loop (index + 2)
      | '"' -> index + 1
      | _ -> loop (index + 1)
  in
  loop index

let skip_line (text : string) limit index =
  let rec loop index =
    if index >= limit then limit
    else if text.[index] = '\n' then index + 1
    else loop (index + 1)
  in
  loop index

let skip_comment (text : string) limit index =
  let rec loop index =
    if index + 1 >= limit then limit
    else if text.[index] = '*' && text.[index + 1] = '/' then index + 2
    else loop (index + 1)
  in
  loop index

(* The delimiters left open at the offset. Strings and comments are skipped,
   so a bracket or a comma in a message or in a [`ct`] string counts for
   nothing, and each open delimiter counts the commas written directly
   inside it, which is what the active parameter is read from. *)
let rec scan (text : string) limit index stack =
  if index >= limit then stack
  else
    match text.[index] with
    | '"' -> scan text limit (skip_string text limit (index + 1)) stack
    | '/' when index + 1 < limit && text.[index + 1] = '/' ->
        scan text limit (skip_line text limit (index + 2)) stack
    | '/' when index + 1 < limit && text.[index + 1] = '*' ->
        scan text limit (skip_comment text limit (index + 2)) stack
    | ('(' | '[' | '{') as character ->
        scan text limit (index + 1)
          ({ character; position = index; commas = 0 } :: stack)
    | ')' | ']' | '}' -> (
        match stack with
        | [] -> scan text limit (index + 1) []
        | _ :: rest -> scan text limit (index + 1) rest)
    | ',' -> (
        match stack with
        | [] -> scan text limit (index + 1) []
        | top :: rest ->
            scan text limit (index + 1)
              ({ top with commas = top.commas + 1 } :: rest))
    | _ -> scan text limit (index + 1) stack

let rec open_paren = function
  | [] -> None
  | entry :: rest ->
      if entry.character = '(' then Some entry else open_paren rest

(* [call_at text byte] is the call the offset is in: the callee as written,
   the byte its name starts at, the number of arguments already finished, and
   whether the call is a primitive, which is written [\#name(...)]. *)
let call_at (text : string) (byte : int) =
  let limit = max 0 (min byte (String.length text)) in
  match open_paren (scan text limit 0 []) with
  | None -> None
  | Some paren ->
      let rec before index =
        if index > 0 && is_blank text.[index - 1] then before (index - 1)
        else index
      in
      let stop = before paren.position in
      if stop = 0 || not (is_ident_char text.[stop - 1]) then None
      else
        let start = word_start text stop in
        let callee = String.sub text start (stop - start) in
        if String.equal callee "" then None
        else
          Some
            (callee, start, paren.commas, start >= 1 && text.[start - 1] = '#')

(* The parameters of a signature written in the source: the groups between
   its parentheses, split at the commas that are not inside a nested pair. *)
let split_at_commas (body : string) =
  let parts = ref [] in
  let current = Buffer.create 32 in
  let depth = ref 0 in
  String.iter
    (fun character ->
      match character with
      | '(' | '[' | '{' ->
          incr depth;
          Buffer.add_char current character
      | ')' | ']' | '}' ->
          decr depth;
          Buffer.add_char current character
      | ',' when !depth = 0 ->
          parts := Buffer.contents current :: !parts;
          Buffer.clear current
      | character -> Buffer.add_char current character)
    body;
  parts := Buffer.contents current :: !parts;
  List.rev !parts

let parameters_of_detail (detail : string) =
  match String.index_opt detail '(' with
  | None -> []
  | Some open_ ->
      let rec matching depth index =
        if index >= String.length detail then String.length detail
        else
          match detail.[index] with
          | '(' -> matching (depth + 1) (index + 1)
          | ')' -> if depth = 1 then index else matching (depth - 1) (index + 1)
          | _ -> matching depth (index + 1)
      in
      let close = matching 1 (open_ + 1) in
      let body = String.sub detail (open_ + 1) (max 0 (close - open_ - 1)) in
      List.filter
        (fun part -> not (String.equal part ""))
        (List.map String.trim (split_at_commas body))

(* The signature the compiler left for one declaration. Facts hold the items
   of one checked file, so they answer only for a declaration of that file,
   and a declaration is identified by its file and the byte where its name
   starts. *)
let facts_signature (facts : Facts.t) (index : Index.t)
    (declaration : Index.declaration) =
  if
    not
      (String.equal
         (Index.normalise declaration.Index.file)
         (Index.normalise index.Index.file))
  then None
  else
    List.find_map
      (fun (item : Facts.item) ->
        if
          item.Facts.i_kind = Facts.Function
          && item.Facts.i_name_span.Jide_lang.Span.start_byte
             = declaration.Index.name_span.Jide_lang.Span.start_byte
        then
          Option.map
            (fun (signature : Facts.fun_sig) ->
              (signature.Facts.fs_in, signature.Facts.fs_out))
            item.Facts.i_sig
        else None)
      facts.Facts.items

(* The declaration a call names: the answer the resolver recorded for the
   callee when the parser kept it, and otherwise the function the scope holds
   under that name, which is what an unfinished call leaves to go on. *)
let declaration_of_call (resolve : Resolve.t) ~(file : string) ~(start : int)
    ~(callee : string) =
  match Resolve.answer_at resolve ~file ~byte:start with
  | Some (_, Resolve.Resolved declaration)
    when declaration.Index.kind = Index.Function ->
      Some declaration
  | _ -> (
      match Resolve.scope_at resolve ~file ~byte:start with
      | None -> None
      | Some scope ->
          List.find_opt
            (fun (binding : Resolve.binding) ->
              String.equal binding.Resolve.name callee)
            scope.Resolve.funs
          |> Option.map (fun (binding : Resolve.binding) ->
                 binding.Resolve.declaration))

(* An intrinsic call, answered from the compiler's own table for [arch]. *)
let intrinsic_signature ~(arch : Jide_jasmin.Adapter.arch) ~(callee : string) =
  Option.map
    (fun (parameters, results) ->
      {
        label = label callee parameters results;
        parameters;
        active = 0;
        callee;
      })
    (intrinsic_shape ~arch ~callee)

let signature_help ~(arch : Jide_jasmin.Adapter.arch) ?(facts = Facts.empty)
    ?text ~(index : Index.t) ~(resolve : Resolve.t) ~(byte : int) () =
  let text = Option.value text ~default:index.Index.text in
  let at = byte_in_snapshot ~before:index.Index.text ~now:text in
  match call_at text byte with
  | None -> None
  | Some (callee, start, commas, intrinsic) -> (
      if intrinsic then
        Option.map
          (fun (signature : signature) -> { signature with active = commas })
          (intrinsic_signature ~arch ~callee)
      else
        match
          declaration_of_call resolve ~file:index.Index.file ~start:(at start)
            ~callee
        with
        | None -> None
        | Some declaration -> (
            match facts_signature facts index declaration with
            | Some (parameters, results) ->
                Some
                  {
                    label = label callee parameters results;
                    parameters;
                    active = commas;
                    callee;
                  }
            | None -> (
                match declaration.Index.detail with
                | None -> None
                | Some detail ->
                    let parameters = parameters_of_detail detail in
                    let label =
                      if String.starts_with ~prefix:"fn " detail then
                        String.sub detail 3 (String.length detail - 3)
                      else detail
                    in
                    Some { label; parameters; active = commas; callee })))
