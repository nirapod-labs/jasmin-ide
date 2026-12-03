let common_prefix a b =
  let limit = min (String.length a) (String.length b) in
  let rec go index =
    if index < limit && Char.equal a.[index] b.[index] then go (index + 1)
    else index
  in
  go 0

let common_suffix a b ~prefix =
  let la = String.length a and lb = String.length b in
  let limit = min la lb - prefix in
  let rec go count =
    if count < limit && Char.equal a.[la - 1 - count] b.[lb - 1 - count] then
      go (count + 1)
    else count
  in
  go 0

let diagnostics ~before ~after list =
  if String.equal before after then list
  else
    let prefix = common_prefix before after in
    let suffix = common_suffix before after ~prefix in
    let edit_end = String.length before - suffix in
    let delta = String.length after - String.length before in
    List.filter_map
      (fun (diagnostic : Jide_lang.Diagnostic.t) ->
        let span = diagnostic.span in
        if span.Jide_lang.Span.end_byte <= prefix then Some diagnostic
        else if span.Jide_lang.Span.start_byte >= edit_end then
          Some (Jide_lang.Diagnostic.shift diagnostic delta)
        else None)
      list
