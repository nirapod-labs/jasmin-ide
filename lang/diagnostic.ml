type severity = Error | Warning | Information | Hint

type place =
  | Here of Span.t
  | Elsewhere of { uri : string; start : Position.t; stop : Position.t }

type related = { place : place; message : string }

type t = {
  span : Span.t;
  severity : severity;
  message : string;
  code : Code.t option;
  source : string;
  tags : Code.tag list;
  related : related list;
}

let default_source = Code.source_name Code.Compiler

let make ?code ?source ?tags ?related ~severity span message =
  let source =
    match (source, code) with
    | Some source, _ -> Code.source_name source
    | None, Some code -> Code.source_name (Code.source code)
    | None, None -> default_source
  in
  let tags =
    match (tags, code) with
    | Some tags, _ -> tags
    | None, Some code -> Code.tags code
    | None, None -> []
  in
  let related = match related with Some related -> related | None -> [] in
  { span; severity; message; code; source; tags; related }

let code_name diagnostic = Option.map Code.name diagnostic.code
let stage diagnostic = Option.map Code.stage diagnostic.code

let is_parse_failure diagnostic =
  match stage diagnostic with Some Code.Parse -> true | _ -> false

let reported_by_server diagnostic =
  { diagnostic with source = Code.source_name Code.Server }

let shift diagnostic delta =
  if delta = 0 then diagnostic
  else
    let place = function
      | Here span -> Here (Span.shift span delta)
      | Elsewhere _ as elsewhere -> elsewhere
    in
    {
      diagnostic with
      span = Span.shift diagnostic.span delta;
      related =
        List.map
          (fun (related : related) ->
            { related with place = place related.place })
          diagnostic.related;
    }

let compare a b =
  let by_span = Span.compare a.span b.span in
  if by_span <> 0 then by_span else String.compare a.message b.message
