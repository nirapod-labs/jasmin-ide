(* The index of one untyped tree: identifiers, declarations and requires.

   The engine keeps the syntax tree the compiler discards. The walk here is deliberately syntax-shaped: it visits every [pident] the
   grammar has, in source order, and never asks what a name means. The
   resolver does that, over the same tree, with pretyping's rules. *)

open Jasmin

type kind =
  | Function
  | Parameter
  | Variable
  | Global
  | Namespace
  | Type_alias
  | Exec
  | Require
  | Intrinsic
  | Annotation
  | Include
  | Unknown

type role =
  | Call
  | Var
  | Assigned
  | Type
  | Prim
  | Annot
  | Include_path
  | Declared of kind

type occurrence = {
  span : Jide_lang.Span.t;
  last : Jide_lang.Span.t;
  name : string;
  role : role;
  value : string option;
}

type declaration = {
  kind : kind;
  name : string;
  file : string;
  name_span : Jide_lang.Span.t;
  item_span : Jide_lang.Span.t;
  detail : string option;
  site : string;
  annotations : (string * string option) list;
      (* The annotations written on the thing that declares this name, in
         source order and each with the string it carries: a function's,
         a global's, an alias's and a parameter's own, and for a local the
         ones on the statement that declares it. Hover shows them; they are
         read off the same walk that indexed the labels, never guessed from
         a range. *)
  bare : string option;
      (* A function's signature with the storage and the parameter names
         left out, spelt as the compiler prints types: [fn f(u32, u32) ->
         u32]. Hover compares it with the compiler's own signature to see
         whether the compiler knows anything the written form does not. *)
  doc : string option;
      (* The comment that documents the declaration, markers removed. The
         rule is [leading_documentation] and [trailing_documentation]. *)
}

type item = {
  item_kind : kind;
  item_name : string option;
  item_name_span : Jide_lang.Span.t option;
  item_span : Jide_lang.Span.t;
  item_children : item list;
}

type require = {
  from : (string * Jide_lang.Span.t) option;
  written : string;
  written_span : Jide_lang.Span.t;
  item_span : Jide_lang.Span.t;
}

type t = {
  file : string;
  text : string;
  items : Syntax.pprogram;
  outline : item list;
  declarations : declaration list;
  occurrences : occurrence list;
  requires : require list;
}

(* ------------------------------------------------------------------ *)
(* Ranges *)

let span_of_location (location : Location.t) : Jide_lang.Span.t =
  let start = max 0 location.Location.loc_bchar in
  let stop = max start location.Location.loc_echar in
  Jide_lang.Span.make ~start_byte:start ~end_byte:stop

let span_of_ident (ident : string Location.located) =
  span_of_location (Location.loc ident)

let text_of_span (text : string) (span : Jide_lang.Span.t) =
  let length = String.length text in
  let start = max 0 (min span.Jide_lang.Span.start_byte length) in
  let stop = max start (min span.Jide_lang.Span.end_byte length) in
  String.sub text start (stop - start)

let collapse (text : string) =
  let buffer = Buffer.create (min (String.length text) 256) in
  let pending = ref false in
  String.iter
    (fun character ->
      match character with
      | ' ' | '\t' | '\r' | '\n' ->
          if Buffer.length buffer > 0 then pending := true
      | _ ->
          if !pending then Buffer.add_char buffer ' ';
          pending := false;
          Buffer.add_char buffer character)
    text;
  let text = Buffer.contents buffer in
  if String.length text > 240 then String.sub text 0 237 ^ "..." else text

(* One spelling per path, as Context writes it. Index does not depend on
   Context (Context is about files, this module about a tree), so the small
   fold is repeated here and the two are tested to agree. *)
let normalise (path : string) =
  let absolute = String.length path > 0 && path.[0] = '/' in
  let parts = String.split_on_char '/' path in
  let rec fold stack = function
    | [] -> List.rev stack
    | ("" | ".") :: rest -> fold stack rest
    | ".." :: rest -> (
        match stack with [] -> fold stack rest | _ :: stack -> fold stack rest)
    | part :: rest -> fold (part :: stack) rest
  in
  let body = String.concat "/" (fold [] parts) in
  if absolute then "/" ^ body else if body = "" then "." else body

(* [A::B::x] has one range in the compiler's location. The last segment is
   read from the source bytes: it ends where the identifier ends and starts
   one segment length before it, and only when the two bytes before it are
   [::]. A space around [::] gives the whole range. *)
let last_segment (text : string) (span : Jide_lang.Span.t) (name : string) =
  let name_length = String.length name in
  let rec find index =
    if index < 0 then None
    else if
      index + 1 < name_length && name.[index] = ':' && name.[index + 1] = ':'
    then Some index
    else find (index - 1)
  in
  match find (name_length - 2) with
  | None -> span
  | Some index ->
      let segment = name_length - index - 2 in
      let start = span.Jide_lang.Span.end_byte - segment in
      let preceding = start - 2 in
      if
        start >= span.Jide_lang.Span.start_byte
        && preceding >= span.Jide_lang.Span.start_byte
        && preceding + 1 < String.length text
        && text.[preceding] = ':'
        && text.[preceding + 1] = ':'
      then
        Jide_lang.Span.make ~start_byte:start
          ~end_byte:span.Jide_lang.Span.end_byte
      else span

(* ------------------------------------------------------------------ *)
(* Storage and types as text, for hover *)

let writable = function
  | None -> ""
  | Some `Constant -> " const"
  | Some `Writable -> " mut"

let pointer_text = function
  | `Direct -> ""
  | `Pointer mode -> writable mode ^ " ptr"

let storage_text (storage : Syntax.pstorage) =
  match storage with
  | `Reg pointer -> "reg" ^ pointer_text pointer
  | `Stack pointer -> "stack" ^ pointer_text pointer
  | `Inline -> "inline"
  | `Global -> "global"

(* ------------------------------------------------------------------ *)
(* Comments, and the documentation they give a declaration *)

type comment = { first : int; stop : int; line : bool }

(* Every comment of a text, in source order. A [//] comment ends before its
   newline. A block comment nests, as the lexer's does, and one that is not
   closed runs to the end of the text. A string is skipped whole, because a
   [//] inside one is not a comment. *)
let scan_comments (text : string) : comment array =
  let length = String.length text in
  let found = ref [] in
  let rec block index depth =
    if index >= length then length
    else if index + 1 < length && text.[index] = '*' && text.[index + 1] = '/'
    then if depth <= 0 then index + 2 else block (index + 2) (depth - 1)
    else if index + 1 < length && text.[index] = '/' && text.[index + 1] = '*'
    then block (index + 2) (depth + 1)
    else block (index + 1) depth
  in
  let rec string index =
    if index >= length then length
    else
      match text.[index] with
      | '"' -> index + 1
      | '\\' -> string (index + 2)
      | _ -> string (index + 1)
  in
  let rec walk index =
    if index < length then
      match text.[index] with
      | '"' -> walk (string (index + 1))
      | '/' when index + 1 < length && text.[index + 1] = '/' ->
          let stop =
            match String.index_from_opt text index '\n' with
            | Some newline -> newline
            | None -> length
          in
          found := { first = index; stop; line = true } :: !found;
          walk stop
      | '/' when index + 1 < length && text.[index + 1] = '*' ->
          let stop = block (index + 2) 0 in
          found := { first = index; stop; line = false } :: !found;
          walk stop
      | _ -> walk (index + 1)
  in
  walk 0;
  Array.of_list (List.rev !found)

let is_blank = function ' ' | '\t' | '\r' | '\n' -> true | _ -> false

(* The last comment that stops at or before [limit], as an index, or -1. *)
let last_before (comments : comment array) ~limit =
  let low = ref 0 and high = ref (Array.length comments - 1) in
  let found = ref (-1) in
  while !low <= !high do
    let middle = (!low + !high) / 2 in
    if comments.(middle).stop <= limit then (
      found := middle;
      low := middle + 1)
    else high := middle - 1
  done;
  !found

(* The comment that opens at byte [at], if there is one. *)
let starting_at (comments : comment array) ~at =
  let low = ref 0 and high = ref (Array.length comments - 1) in
  let found = ref None in
  while !found = None && !low <= !high do
    let middle = (!low + !high) / 2 in
    let comment = comments.(middle) in
    if comment.first = at then found := Some comment
    else if comment.first < at then low := middle + 1
    else high := middle - 1
  done;
  !found

(* The text before the comment on its line holds nothing: the comment stands
   alone, and is not the tail of a line of code. *)
let alone (text : string) (comment : comment) =
  let rec back index =
    if index < 0 then true
    else
      match text.[index] with
      | ' ' | '\t' | '\r' -> back (index - 1)
      | '\n' -> true
      | _ -> false
  in
  back (comment.first - 1)

(* Only white space, and at most one newline, lies between two offsets: the
   comment that stops at [from] is on the line just above [until], or on its
   line. *)
let adjacent (text : string) ~from ~until =
  let newlines = ref 0 in
  let clean = ref true in
  for index = from to until - 1 do
    match text.[index] with
    | '\n' -> incr newlines
    | ' ' | '\t' | '\r' -> ()
    | _ -> clean := false
  done;
  !clean && !newlines <= 1

(* The first byte at or after [start] that is neither white space nor inside
   a comment. An item's range begins at its first token, or just after the
   token before it when it has no annotation, so both are brought to the
   same place. *)
let skip_trivia (text : string) (comments : comment array) start =
  let length = String.length text in
  let rec go index =
    if index >= length then length
    else if is_blank text.[index] then go (index + 1)
    else
      match starting_at comments ~at:index with
      | Some comment -> go comment.stop
      | None -> index
  in
  go start

let right_trim (line : string) =
  let stop = ref (String.length line) in
  while !stop > 0 && is_blank line.[!stop - 1] do
    decr stop
  done;
  String.sub line 0 !stop

let indentation (line : string) =
  let count = ref 0 in
  while
    !count < String.length line && (line.[!count] = ' ' || line.[!count] = '\t')
  do
    incr count
  done;
  !count

let drop_prefix (text : string) count =
  if String.length text >= count then
    String.sub text count (String.length text - count)
  else ""

(* The lines inside a block comment, without its margin: the leading star of
   each line when every line after the first has one, the indentation the
   lines share otherwise. *)
let block_lines (body : string) =
  let lines = List.map right_trim (String.split_on_char '\n' body) in
  let first, rest =
    match lines with
    | first :: rest -> (String.trim first, rest)
    | [] -> ("", [])
  in
  let starred =
    List.exists (fun line -> String.trim line <> "") rest
    && List.for_all
         (fun line ->
           let line = String.trim line in
           line = "" || line.[0] = '*')
         rest
  in
  if starred then
    let unstar line =
      let line = String.trim line in
      if line = "" then ""
      else
        let after = drop_prefix line 1 in
        if after <> "" && after.[0] = ' ' then drop_prefix after 1 else after
    in
    first :: List.map unstar rest
  else
    let margin =
      List.fold_left
        (fun margin line ->
          if String.trim line = "" then margin
          else min margin (indentation line))
        max_int rest
    in
    let margin = if margin = max_int then 0 else margin in
    first :: List.map (fun line -> drop_prefix line margin) rest

(* A comment's lines with its markers removed. A [//] comment loses the two
   slashes, a third slash and one space; a block comment loses [/*], the
   extra star of [/**] and [*/]. *)
let comment_lines (text : string) (comment : comment) =
  let raw = String.sub text comment.first (comment.stop - comment.first) in
  if comment.line then
    let body = drop_prefix raw 2 in
    let body =
      if body <> "" && body.[0] = '/' then drop_prefix body 1 else body
    in
    let body =
      if body <> "" && body.[0] = ' ' then drop_prefix body 1 else body
    in
    [ right_trim body ]
  else
    let length = String.length raw in
    let closed = length >= 4 && String.sub raw (length - 2) 2 = "*/" in
    let body = String.sub raw 2 (if closed then length - 4 else length - 2) in
    let body =
      if body <> "" && body.[0] = '*' then drop_prefix body 1 else body
    in
    block_lines body

(* Documentation is read in a small pane: a comment longer than this is cut
   at a line boundary. *)
let documentation_limit = 4000

(* Blank lines at either end go; those between stay, which is how a paragraph
   break survives. *)
let finish (lines : string list) =
  let rec drop = function "" :: rest -> drop rest | lines -> lines in
  match drop (List.rev (drop lines)) |> List.rev with
  | [] -> None
  | lines ->
      let buffer = Buffer.create 256 in
      let rec add = function
        | [] -> ()
        | line :: rest ->
            if Buffer.length buffer + String.length line > documentation_limit
            then Buffer.add_string buffer "\n..."
            else (
              if Buffer.length buffer > 0 then Buffer.add_char buffer '\n';
              Buffer.add_string buffer line;
              add rest)
      in
      add lines;
      Some (Buffer.contents buffer)

let mentions (text : string) (fragment : string) =
  let text = String.lowercase_ascii text in
  let fragment = String.lowercase_ascii fragment in
  let text_length = String.length text in
  let fragment_length = String.length fragment in
  let rec from index =
    index + fragment_length <= text_length
    && (String.equal (String.sub text index fragment_length) fragment
       || from (index + 1))
  in
  from 0

(* The comment written just above an item. The rule:

   - a block comment that stops on the line above the item, or a run of [//]
     comments, each alone on its line and the last on the line above;
   - a blank line between the comment and the item breaks the link, so a
     licence header or a section title does not attach to what follows;
   - a comment that opens the file and names a licence or a copyright is
     never documentation, even with no blank line after it;
   - annotations between the comment and the [fn] do not break the link,
     because the item's range begins at them. *)
let leading_documentation (text : string) (comments : comment array)
    (item_span : Jide_lang.Span.t) =
  let start = skip_trivia text comments item_span.Jide_lang.Span.start_byte in
  let last = last_before comments ~limit:start in
  if last < 0 then None
  else
    let comment = comments.(last) in
    if
      (not (alone text comment))
      || not (adjacent text ~from:comment.stop ~until:start)
    then None
    else
      let rec extend index =
        if index = 0 || not comments.(last).line then index
        else
          let before = comments.(index - 1) in
          if
            before.line && alone text before
            && adjacent text ~from:before.stop ~until:comments.(index).first
          then extend (index - 1)
          else index
      in
      let first = extend last in
      let lines =
        List.concat_map (comment_lines text)
          (Array.to_list (Array.sub comments first (last - first + 1)))
      in
      let opens_file =
        let rec blank index =
          index >= comments.(first).first
          || (is_blank text.[index]
             || (index < 3 && Char.code text.[index] >= 0x80))
             && blank (index + 1)
        in
        blank 0
      in
      let body = String.concat "\n" lines in
      if opens_file && (mentions body "SPDX-" || mentions body "copyright") then
        None
      else finish lines

(* A comment on the same line as the declaration, after it: only spaces, and
   at most one [,] or [;], lie between the end of the declaration and the
   comment, and the comment ends on that line. *)
let trailing_documentation (text : string) (comments : comment array)
    ~(after : int) =
  let length = String.length text in
  let rec spaces index =
    if index < length && (text.[index] = ' ' || text.[index] = '\t') then
      spaces (index + 1)
    else index
  in
  let index = spaces after in
  let index =
    if index < length && (text.[index] = ',' || text.[index] = ';') then
      spaces (index + 1)
    else index
  in
  match starting_at comments ~at:index with
  | None -> None
  | Some comment ->
      if
        String.contains
          (String.sub text comment.first (comment.stop - comment.first))
          '\n'
      then None
      else finish (comment_lines text comment)

(* ------------------------------------------------------------------ *)
(* The walk *)

type state = {
  file : string;
  text : string;
  comments : comment array;
  occurrences : occurrence list ref;
  declarations : declaration list ref;
  requires : require list ref;
}

let add_occurrence state occurrence =
  state.occurrences := occurrence :: !(state.occurrences)

let occurrence_of_ident state ~(role : role) ~value
    (ident : string Location.located) =
  let span = span_of_ident ident in
  let name = Location.unloc ident in
  { span; last = last_segment state.text span name; name; role; value }

let use_ident state role ident =
  add_occurrence state (occurrence_of_ident state ~role ~value:None ident)

(* The documentation of a declaration the walk has just met. [leading] says
   whether the comment above the item is its own: an item of the top level
   has one, and a parameter or a local does not, because its range is its
   function's or its statement's and the comment above that belongs to
   someone else. A comment after the declaration on its line is the
   fallback, and the only source for those two. *)
let documentation state ~leading ~(after : int) ~item_span =
  let above =
    if leading then leading_documentation state.text state.comments item_span
    else None
  in
  match above with
  | Some _ -> above
  | None -> trailing_documentation state.text state.comments ~after

let add_declaration state ~(kind : kind) ?detail ?(annotations = []) ?bare
    ?(doc = None) (ident : string Location.located) ~item_span =
  let name_span = span_of_ident ident in
  let name = Location.unloc ident in
  let declaration =
    {
      kind;
      name;
      file = state.file;
      name_span;
      item_span;
      detail;
      annotations;
      bare;
      doc;
      site = "";
    }
  in
  state.declarations := declaration :: !(state.declarations);
  add_occurrence state
    {
      span = name_span;
      last = last_segment state.text name_span name;
      name;
      role = Declared kind;
      value = None;
    };
  declaration

let type_text state (ty : Syntax.ptype) =
  collapse (text_of_span state.text (span_of_location (Location.loc ty)))

let stotype_text state ((storage, ty) : Syntax.pstotype) =
  collapse (storage_text storage ^ " " ^ type_text state ty)

(* The parts of a function's signature, rendered from its own type ranges.
   The typed program would give a real [fun_sig]; until that is exposed the
   syntax holds the same words, and hover shows them as the user wrote
   them. *)
let signature_text state (pf : Syntax.pfundef) =
  let argument (_, (stotype, names)) =
    stotype_text state stotype ^ " "
    ^ String.concat ", " (List.map Location.unloc names)
  in
  let arguments = List.map argument pf.pdf_args in
  let returns =
    match pf.pdf_rty with
    | None -> ""
    | Some returns ->
        let one (_, stotype) = stotype_text state stotype in
        " -> " ^ String.concat ", " (List.map one returns)
  in
  collapse
    (Printf.sprintf "fn %s(%s)%s"
       (Location.unloc pf.pdf_name)
       (String.concat ", " arguments)
       returns)

(* The same signature with the types alone, one per name, as the compiler
   prints them: no storage, no parameter names. *)
let bare_text state (pf : Syntax.pfundef) =
  let arguments =
    List.concat_map
      (fun (_, ((_, ty), names)) ->
        List.map (fun _ -> type_text state ty) names)
      pf.pdf_args
  in
  let returns =
    match pf.pdf_rty with
    | None -> ""
    | Some returns ->
        " -> "
        ^ String.concat ", "
            (List.map (fun (_, (_, ty)) -> type_text state ty) returns)
  in
  collapse
    (Printf.sprintf "fn %s(%s)%s"
       (Location.unloc pf.pdf_name)
       (String.concat ", " arguments)
       returns)

let rec expression state (pe : Syntax.pexpr) =
  match Location.unloc pe with
  | Syntax.PEParens inner -> expression state inner
  | PEVar ident -> use_ident state Var ident
  | PEGet (_aligned, _access, _size, ident, index, length) ->
      use_ident state Var ident;
      expression state index;
      Option.iter (expression state) length
  | PEFetch (_aligned, _size, address) -> expression state address
  | PEpack (_size, elements) -> List.iter (expression state) elements
  | PEstring _ | PEBool _ | PEInt _ -> ()
  | PECall (callee, arguments) ->
      use_ident state Call callee;
      List.iter (expression state) arguments
  | PECombF (callee, arguments) ->
      use_ident state Call callee;
      List.iter (expression state) arguments
  | PEPrim (intrinsic, arguments) ->
      use_ident state Prim intrinsic;
      List.iter (expression state) arguments
  | PEOp1 (_operation, operand) -> expression state operand
  | PEOp2 (_operation, (left, right)) ->
      expression state left;
      expression state right
  | PEIf (condition, when_true, when_false) ->
      expression state condition;
      expression state when_true;
      expression state when_false

and ptype state (ty : Syntax.ptype) =
  match Location.unloc ty with
  | Syntax.TBool | TInt | TWord _ -> ()
  | TArray (size, length) ->
      sizetype state size;
      expression state length
  | TAlias ident -> use_ident state Type ident

and sizetype state (size : Syntax.psizetype) =
  match size with
  | Syntax.TypeWsize _ -> ()
  | TypeSizeAlias ident -> use_ident state Type ident

(* The string an annotation carries, whichever way the grammar spelled it.
   A keyword attribute is [PAstring] and gives its word; a quoted string is a
   [pexpr_noarr] and arrives as [PAexpr (PEstring _)], which is how
   [#[ct="..."]], [#[sct="..."]], [#[stackzero="..."]] and every other
   string-valued attribute are written. The value taken is the lexer's, with
   its escapes resolved, because that is the string the compiler's own
   [Annotations.Astring] carries: hover must not disagree with a check of the
   same file. Every other attribute form, a word size or a structure, has no
   string value and gives [None]. *)
and annotation_value (attribute : Syntax.psimple_attribute) =
  match attribute with
  | Syntax.PAstring value -> Some value
  | PAexpr expression -> (
      match Location.unloc expression with
      | Syntax.PEstring value -> Some value
      | _ -> None)
  | PAws _ | PAstruct _ -> None

(* The labels and values of one annotation group, in source order. It is
   pure: the walk below records the same labels as occurrences, and a
   declaration keeps this list so that hover can show what was written on it
   without asking the tree again. *)
and annotation_values (labels : Syntax.pannotations) =
  List.map
    (fun ((label : string Location.located), attribute) ->
      ( Location.unloc label,
        match attribute with
        | Some attribute -> annotation_value (Location.unloc attribute)
        | None -> None ))
    labels

and annotations state (labels : Syntax.pannotations) =
  List.iter
    (fun ((label : string Location.located), attribute) ->
      let value =
        match attribute with
        | Some attribute -> annotation_value (Location.unloc attribute)
        | None -> None
      in
      add_occurrence state (occurrence_of_ident state ~role:Annot ~value label);
      Option.iter (attribute_ state) attribute)
    labels

and attribute_ state (attribute : Syntax.pattribute) =
  match Location.unloc attribute with
  | Syntax.PAstring _ | PAws _ -> ()
  | PAstruct inner -> annotations state inner
  | PAexpr pe -> expression state pe

and lvalue state (lv : Syntax.plvalue) =
  match Location.unloc lv with
  | Syntax.PLIgnore -> ()
  | PLVar ident -> use_ident state Assigned ident
  | PLArray (_aligned, _access, _size, ident, index, length) ->
      use_ident state Assigned ident;
      expression state index;
      Option.iter (expression state) length
  | PLMem (_aligned, _size, address) -> expression state address

(* The flag group [?{...}] of a multi-result instruction: a label with no
   attribute is the variable that receives the flag, so it is a use of that
   variable; a label with one is a flag or a condition, and the attribute is
   the variable. *)
and flag_group state (labels : Syntax.pannotations) =
  List.iter
    (fun ((label : string Location.located), attribute) ->
      match attribute with
      | None -> use_ident state Assigned label
      | Some attribute ->
          let value = annotation_value (Location.unloc attribute) in
          add_occurrence state
            (occurrence_of_ident state ~role:Annot ~value label);
          attribute_ state attribute)
    labels

and lvalues state ((annotations_, values) : Syntax.plvals) =
  Option.iter
    (fun located -> flag_group state (Location.unloc located))
    annotations_;
  List.iter (lvalue state) values

and instruction state
    ((annotations_, (instr : Syntax.pinstr_r Location.located)) : Syntax.pinstr)
    =
  annotations state annotations_;
  let item_span = span_of_location (Location.loc instr) in
  match Location.unloc instr with
  | Syntax.PIArrayInit ident -> use_ident state Assigned ident
  | PIAssign (targets, _operator, value, condition) ->
      lvalues state targets;
      expression state value;
      Option.iter (expression state) condition
  | PIAssert (_message, condition) -> expression state condition
  | PIIf (condition, when_true, when_false) ->
      expression state condition;
      block state when_true;
      Option.iter (block state) when_false
  | PIFor (ident, (_direction, first, last), body) ->
      use_ident state Assigned ident;
      expression state first;
      expression state last;
      block state body
  | PIWhile (before, condition, after) ->
      Option.iter (block state) before;
      expression state condition;
      Option.iter (block state) after
  | PIdecl (stotype, names) ->
      ptype state (snd stotype);
      let detail = stotype_text state stotype in
      let annotations = annotation_values annotations_ in
      let doc =
        documentation state ~leading:false
          ~after:item_span.Jide_lang.Span.end_byte ~item_span
      in
      List.iter
        (fun name ->
          ignore
            (add_declaration state ~kind:Variable ~detail ~annotations ~doc name
               ~item_span))
        names
  | PIdeclinit (stotype, inits) ->
      ptype state (snd stotype);
      let detail = stotype_text state stotype in
      let annotations = annotation_values annotations_ in
      let doc =
        documentation state ~leading:false
          ~after:item_span.Jide_lang.Span.end_byte ~item_span
      in
      List.iter
        (fun (init : (string Location.located * Syntax.pexpr) Location.located) ->
          let name, value = Location.unloc init in
          ignore
            (add_declaration state ~kind:Variable ~detail ~annotations ~doc name
               ~item_span);
          expression state value)
        inits

and block state (block : Syntax.pblock) =
  List.iter (instruction state) (Location.unloc block)

(* The declarations in one item, and its outline node. The two are made
   together because both read the same locations; the outline node carries
   the name range the protocol asks for and the declaration carries the item
   range. *)
let rec item state (located : Syntax.pitem Location.located) : item =
  let item_span = span_of_location (Location.loc located) in
  match Location.unloc located with
  | Syntax.PParam pp ->
      ptype state pp.ppa_ty;
      expression state pp.ppa_init;
      let detail = collapse ("param " ^ type_text state pp.ppa_ty) in
      let doc =
        documentation state ~leading:true
          ~after:item_span.Jide_lang.Span.end_byte ~item_span
      in
      let declaration =
        add_declaration state ~kind:Parameter ~detail ~doc pp.ppa_name
          ~item_span
      in
      {
        item_kind = Parameter;
        item_name = Some declaration.name;
        item_name_span = Some declaration.name_span;
        item_span;
        item_children = [];
      }
  | PGlobal global ->
      annotations state global.pgd_annot;
      ptype state global.pgd_type;
      (match global.pgd_val with
      | Syntax.GEexpr value -> expression state value
      | GEarray elements -> List.iter (expression state) elements);
      let detail = collapse ("global " ^ type_text state global.pgd_type) in
      let annotations = annotation_values global.pgd_annot in
      let doc =
        documentation state ~leading:true
          ~after:item_span.Jide_lang.Span.end_byte ~item_span
      in
      let declaration =
        add_declaration state ~kind:Global ~detail ~annotations ~doc
          global.pgd_name ~item_span
      in
      {
        item_kind = Global;
        item_name = Some declaration.name;
        item_name_span = Some declaration.name_span;
        item_span;
        item_children = [];
      }
  | Pexec exec ->
      use_ident state Call exec.pex_name;
      {
        item_kind = Exec;
        item_name = Some (Location.unloc exec.pex_name);
        item_name_span = Some (span_of_ident exec.pex_name);
        item_span;
        item_children = [];
      }
  | PTypeAlias (name, annotations_, ty) ->
      annotations state annotations_;
      ptype state ty;
      let detail =
        collapse
          (Printf.sprintf "type %s = %s" (Location.unloc name)
             (type_text state ty))
      in
      let annotations = annotation_values annotations_ in
      let doc =
        documentation state ~leading:true
          ~after:item_span.Jide_lang.Span.end_byte ~item_span
      in
      let declaration =
        add_declaration state ~kind:Type_alias ~detail ~annotations ~doc name
          ~item_span
      in
      {
        item_kind = Type_alias;
        item_name = Some declaration.name;
        item_name_span = Some declaration.name_span;
        item_span;
        item_children = [];
      }
  | Prequire (from, files) ->
      Option.iter (use_ident state Include_path) from;
      let children =
        List.concat_map
          (fun (file : string Location.located) ->
            let written = Location.unloc file in
            let written_span = span_of_ident file in
            state.requires :=
              {
                from =
                  Option.map
                    (fun ident -> (Location.unloc ident, span_of_ident ident))
                    from;
                written;
                written_span;
                item_span;
              }
              :: !(state.requires);
            [
              {
                item_kind = Require;
                item_name = Some written;
                item_name_span = Some written_span;
                item_span;
                item_children = [];
              };
            ])
          files
      in
      {
        item_kind = Require;
        item_name = None;
        item_name_span = None;
        item_span;
        item_children = children;
      }
  | PNamespace (name, inner) ->
      let doc = leading_documentation state.text state.comments item_span in
      let declaration =
        add_declaration state ~kind:Namespace ~doc name ~item_span
      in
      {
        item_kind = Namespace;
        item_name = Some declaration.name;
        item_name_span = Some declaration.name_span;
        item_span;
        item_children = List.map (item state) inner;
      }
  | PFundef function_ ->
      let detail = signature_text state function_ in
      annotations state function_.pdf_annot;
      List.iter
        (fun ((annotations_, (stotype, names)) :
               Syntax.pannotations * Syntax.paramdecls) ->
          annotations state annotations_;
          ptype state (snd stotype);
          let annotations = annotation_values annotations_ in
          List.iter
            (fun name ->
              let doc =
                documentation state ~leading:false
                  ~after:(span_of_ident name).Jide_lang.Span.end_byte ~item_span
              in
              ignore
                (add_declaration state ~kind:Parameter
                   ~detail:(stotype_text state stotype)
                   ~annotations ~doc name ~item_span))
            names)
        function_.pdf_args;
      Option.iter
        (List.iter (fun (annotations_, (storage, ty)) ->
             annotations state annotations_;
             ptype state (snd (storage, ty))))
        function_.pdf_rty;
      List.iter (instruction state) function_.pdf_body.pdb_instr;
      (match Location.unloc function_.pdf_body.pdb_ret with
      | None -> ()
      | Some returns -> List.iter (use_ident state Var) returns);
      let annotations = annotation_values function_.pdf_annot in
      let bare = bare_text state function_ in
      let doc = leading_documentation state.text state.comments item_span in
      let declaration =
        add_declaration state ~kind:Function ~detail ~annotations ~bare ~doc
          function_.pdf_name ~item_span
      in
      {
        item_kind = Function;
        item_name = Some declaration.name;
        item_name_span = Some declaration.name_span;
        item_span;
        item_children = [];
      }

(* ------------------------------------------------------------------ *)
(* Ordering and identity *)

let role_rank = function
  | Declared _ -> 0
  | Call -> 1
  | Var -> 2
  | Assigned -> 3
  | Type -> 4
  | Prim -> 5
  | Annot -> 6
  | Include_path -> 7

let compare_occurrence left right =
  match Jide_lang.Span.compare left.span right.span with
  | 0 -> (
      match String.compare left.name right.name with
      | 0 -> Stdlib.compare (role_rank left.role) (role_rank right.role)
      | order -> order)
  | order -> order

let compare_declaration left right =
  match Jide_lang.Span.compare left.name_span right.name_span with
  | 0 -> String.compare left.name right.name
  | order -> order

let unique compare elements =
  let sorted = List.sort compare elements in
  let rec loop previous acc = function
    | [] -> List.rev acc
    | element :: rest ->
        if
          match previous with
          | Some previous -> compare previous element = 0
          | None -> false
        then loop previous acc rest
        else loop (Some element) (element :: acc) rest
  in
  loop None [] sorted

let compare_require left right =
  Jide_lang.Span.compare left.written_span right.written_span

(* ------------------------------------------------------------------ *)

(* A document may begin with a UTF-8 byte-order mark, which the lexer refuses
   as a character and which is not part of the program. The parser is given
   the same text with the three mark bytes replaced by three spaces, so it
   sees the same tokens at the same byte offsets: an offset the parser
   reports is an offset in [text], and the tree it returns, the ranges the
   walk reads from that tree and the parser's diagnostics all index the
   caller's text with nothing to shift. Three bytes for three bytes is what
   keeps the two strings the same length. *)
let parser_input (text : string) =
  let length = String.length text in
  if
    length >= 3
    && Char.code text.[0] = 0xEF
    && Char.code text.[1] = 0xBB
    && Char.code text.[2] = 0xBF
  then "   " ^ String.sub text 3 (length - 3)
  else text

let of_text ~(file : string) (text : string) : t * Jide_lang.Diagnostic.t list =
  let parsed = Jide_jasmin.Adapter.parse ~name:file (parser_input text) in
  let items = parsed.Jide_jasmin.Parse.items in
  let diagnostics = parsed.Jide_jasmin.Parse.diagnostics in
  let state =
    {
      file;
      text;
      comments = scan_comments text;
      occurrences = ref [];
      declarations = ref [];
      requires = ref [];
    }
  in
  let outline = List.map (item state) items in
  let occurrences = unique compare_occurrence !(state.occurrences) in
  let declarations = unique compare_declaration !(state.declarations) in
  let requires = List.sort compare_require !(state.requires) in
  ( { file; text; items; outline; declarations; occurrences; requires },
    diagnostics )

let equal_declaration (left : declaration) (right : declaration) =
  String.equal (normalise left.file) (normalise right.file)
  && left.name_span.Jide_lang.Span.start_byte
     = right.name_span.Jide_lang.Span.start_byte

let same_instance (left : declaration) (right : declaration) =
  equal_declaration left right && String.equal left.site right.site

let find_occurrence (index : t) ~(byte : int) =
  List.fold_left
    (fun found occurrence ->
      if Jide_lang.Span.contains occurrence.span ~byte then
        match found with
        | None -> Some occurrence
        | Some previous ->
            let previous_length =
              previous.span.Jide_lang.Span.end_byte
              - previous.span.Jide_lang.Span.start_byte
            in
            let length =
              occurrence.span.Jide_lang.Span.end_byte
              - occurrence.span.Jide_lang.Span.start_byte
            in
            if length < previous_length then Some occurrence else found
      else found)
    None index.occurrences

let find_declaration (index : t) ~(name_start : int) =
  List.find_opt
    (fun declaration ->
      declaration.name_span.Jide_lang.Span.start_byte = name_start)
    index.declarations
