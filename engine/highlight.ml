(* Document highlights, from the index and the resolver.

   One symbol, one file: every occurrence the resolver attributed to the
   declaration the byte is on, plus the declaration itself. Nothing is
   matched by name, so a shadowing declaration in another block of the same
   file stays dark. *)

type kind = Text | Read | Write
type highlight = { span : Jide_lang.Span.t; kind : kind }

(* What the occurrence at a byte is, when it is something highlightable. *)
type subject =
  | Declaration of Index.declaration
  | Intrinsic of string  (** an intrinsic, named as it is written after [#] *)
  | Annotation of string  (** an annotation label *)

let compare_highlight (left : highlight) (right : highlight) =
  Jide_lang.Span.compare left.span right.span

let subject_at ~(index : Index.t) ~(resolve : Resolve.t) ~(byte : int) =
  match Index.find_occurrence index ~byte with
  | None -> None
  (* A qualified name has one range for the whole name, so a byte before its
     last segment is on the namespace, which is not a symbol of its own: the
     occurrences a client would want lit are not the ones this position
     names. *)
  | Some occurrence when byte < occurrence.Index.last.Jide_lang.Span.start_byte
    ->
      None
  | Some occurrence -> (
      match occurrence.Index.role with
      | Index.Prim -> Some (Intrinsic occurrence.Index.name)
      | Index.Annot -> Some (Annotation occurrence.Index.name)
      | Index.Include_path -> None
      | _ -> (
          match
            Resolve.answer_at resolve ~file:index.Index.file
              ~byte:occurrence.Index.span.Jide_lang.Span.start_byte
          with
          | Some (_, Resolve.Resolved declaration) ->
              if declaration.Index.kind = Index.Namespace then None
              else Some (Declaration declaration)
          | Some (_, Resolve.Intrinsic) ->
              Some (Intrinsic occurrence.Index.name)
          | Some (_, Resolve.Annotation) ->
              Some (Annotation occurrence.Index.name)
          | Some (_, Resolve.Include_path) | Some (_, Resolve.Unresolved) | None
            ->
              None))

let kind_of (occurrence : Index.occurrence) =
  match occurrence.Index.role with
  | Index.Var -> Read
  | Index.Assigned -> Write
  | _ -> Text

let matches ~(index : Index.t) ~(resolve : Resolve.t) (subject : subject)
    (occurrence : Index.occurrence) =
  match subject with
  | Intrinsic name ->
      occurrence.Index.role = Index.Prim
      && String.equal occurrence.Index.name name
  | Annotation name ->
      occurrence.Index.role = Index.Annot
      && String.equal occurrence.Index.name name
  | Declaration target -> (
      match
        Resolve.answer_at resolve ~file:index.Index.file
          ~byte:occurrence.Index.span.Jide_lang.Span.start_byte
      with
      | Some (_, Resolve.Resolved declaration) ->
          Index.equal_declaration declaration target
      | _ -> false)

(* The last segment of a qualified name, which is the range a client paints:
   the compiler gives one range for the whole name, and the index reads the
   last segment from the source bytes when no space surrounds its [::]. For a
   name that is not qualified it is the occurrence's own range. *)
let span_of (occurrence : Index.occurrence) = occurrence.Index.last

let at ~(index : Index.t) ~(resolve : Resolve.t) ~(byte : int) =
  match subject_at ~index ~resolve ~byte with
  | None -> []
  | Some subject ->
      let highlights =
        List.filter_map
          (fun (occurrence : Index.occurrence) ->
            if matches ~index ~resolve subject occurrence then
              Some { span = span_of occurrence; kind = kind_of occurrence }
            else None)
          index.Index.occurrences
      in
      List.sort compare_highlight highlights

(* The one edited region between the snapshot's text and the current text: the
   bytes they share at the start and at the end. The region in the snapshot
   runs from [prefix] to [before_length - suffix], and in the current text from
   [prefix] to [now_length - suffix]. *)
let edited_region ~before ~now =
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
  (prefix, common_suffix 0)

let in_text ~(text : string) ~(index : Index.t) ~(resolve : Resolve.t)
    ~(byte : int) =
  let before = index.Index.text in
  if String.equal before text then at ~index ~resolve ~byte
  else
    let lb = String.length before and ln = String.length text in
    let prefix, suffix = edited_region ~before ~now:text in
    let byte = max 0 (min byte ln) in
    let in_snapshot =
      if byte <= prefix then byte
      else if byte >= ln - suffix then byte - (ln - lb)
      else prefix
    in
    let delta = ln - lb in
    List.filter_map
      (fun (highlight : highlight) ->
        let span = highlight.span in
        if span.Jide_lang.Span.end_byte <= prefix then Some highlight
        else if span.Jide_lang.Span.start_byte >= lb - suffix then
          Some { highlight with span = Jide_lang.Span.shift span delta }
        else None)
      (at ~index ~resolve ~byte:in_snapshot)
