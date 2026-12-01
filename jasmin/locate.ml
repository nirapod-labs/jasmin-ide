(* Paths as one spelling, and the locations inside a compiler message. *)

let lexical (path : string) : string =
  let absolute = String.length path > 0 && path.[0] = '/' in
  let parts = String.split_on_char '/' path in
  let rec fold stack = function
    | [] -> List.rev stack
    | ("" | ".") :: rest -> fold stack rest
    | ".." :: rest -> (
        match stack with
        | [] -> fold (if absolute then [] else [ ".." ]) rest
        | ".." :: _ -> fold (".." :: stack) rest
        | _ :: stack -> fold stack rest)
    | part :: rest -> fold (part :: stack) rest
  in
  let body = String.concat "/" (fold [] parts) in
  if absolute then "/" ^ body else if body = "" then "." else body

let normalise_path (path : string) : string =
  if Filename.is_relative path then
    lexical (Filename.concat (Sys.getcwd ()) path)
  else lexical path

let segments path =
  List.filter (fun part -> part <> "") (String.split_on_char '/' path)

let relative_to ~(directory : string) (path : string) : string =
  let rec strip from target =
    match (from, target) with
    | a :: from, b :: target when String.equal a b -> strip from target
    | _ -> (from, target)
  in
  let from, target =
    strip (segments (normalise_path directory)) (segments (normalise_path path))
  in
  String.concat "/" (List.map (fun _ -> "..") from @ target)

(* What [Location.tostring] writes for a location: the quoted file, then
   [line N (a)], [line N (a-b)] or [line N (a) to line M (b)]. *)

let digits_from s index =
  let length = String.length s in
  let stop = ref index in
  while !stop < length && s.[!stop] >= '0' && s.[!stop] <= '9' do
    incr stop
  done;
  if !stop = index then None
  else
    match int_of_string_opt (String.sub s index (!stop - index)) with
    | Some value -> Some (value, !stop)
    | None -> None

let expect s index literal =
  let n = String.length literal in
  if index + n <= String.length s && String.sub s index n = literal then
    Some (index + n)
  else None

let ( let* ) = Option.bind

(* [(a)] or [(a-b)] at [index]: the end of the group. *)
let columns s index =
  let* index = expect s index " (" in
  let* _, index = digits_from s index in
  let index =
    match expect s index "-" with
    | Some after -> (
        match digits_from s after with Some (_, stop) -> stop | None -> index)
    | None -> index
  in
  expect s index ")"

(* The part after the file name: [line N] and its columns, with a second
   line when the location spans two. The first line and where it ends. *)
let position s index =
  let* index = expect s index "\", line " in
  let* first, index = digits_from s index in
  let* index = columns s index in
  match expect s index " to line " with
  | None -> Some (first, index)
  | Some after -> (
      match digits_from s after with
      | None -> Some (first, index)
      | Some (_, stop) -> (
          match columns s stop with
          | Some stop -> Some (first, stop)
          | None -> Some (first, index)))

let plain_locations ~(file : string) (message : string) : string =
  let length = String.length message in
  let directory = Filename.dirname (normalise_path file) in
  let document = normalise_path file in
  let buffer = Buffer.create length in
  let rec loop index =
    if index >= length then ()
    else if message.[index] <> '"' then (
      Buffer.add_char buffer message.[index];
      loop (index + 1))
    else
      match String.index_from_opt message (index + 1) '"' with
      | None ->
          Buffer.add_string buffer (String.sub message index (length - index))
      | Some close -> (
          let name = String.sub message (index + 1) (close - index - 1) in
          match
            if name = "" || String.contains name '\n' then None
            else position message close
          with
          | None ->
              Buffer.add_char buffer '"';
              loop (index + 1)
          | Some (first, stop) ->
              let where = Printf.sprintf "line %d" first in
              let named = normalise_path name in
              if String.equal named document then Buffer.add_string buffer where
              else
                Buffer.add_string buffer
                  (relative_to ~directory named ^ ", " ^ where);
              loop stop)
  in
  loop 0;
  Buffer.contents buffer

(* The places themselves, for the diagnostics that point at another place. *)

type place = {
  file : string;
  line : int;
  start_column : int;
  last_line : int;
  end_column : int;
}

(* [(a)] or [(a-b)] at [index]: the first column, the last and where the group
   ends. A group of one column ends where it starts. *)
let column_values s index =
  let* index = expect s index " (" in
  let* first, index = digits_from s index in
  let last, index =
    match expect s index "-" with
    | Some after -> (
        match digits_from s after with
        | Some (last, stop) -> (last, stop)
        | None -> (first, index))
    | None -> (first, index)
  in
  let* stop = expect s index ")" in
  Some (first, last, stop)

(* The part after the file name, read as [position] reads it, with its
   values: the first line and column, the last line and column, and where the
   text of the place ends. *)
let place_values s index =
  let* index = expect s index "\", line " in
  let* line, index = digits_from s index in
  let* start_column, end_column, index = column_values s index in
  match expect s index " to line " with
  | None -> Some (line, start_column, line, end_column, index)
  | Some after -> (
      match digits_from s after with
      | None -> Some (line, start_column, line, end_column, index)
      | Some (last_line, stop) -> (
          match column_values s stop with
          | Some (_, last_column, stop) ->
              Some (line, start_column, last_line, last_column, stop)
          | None -> Some (line, start_column, line, end_column, index)))

let places (message : string) : place list =
  let length = String.length message in
  let rec loop found index =
    if index >= length then List.rev found
    else if message.[index] <> '"' then loop found (index + 1)
    else
      match String.index_from_opt message (index + 1) '"' with
      | None -> List.rev found
      | Some close -> (
          let name = String.sub message (index + 1) (close - index - 1) in
          match
            if name = "" || String.contains name '\n' then None
            else place_values message close
          with
          | None -> loop found (index + 1)
          | Some (line, start_column, last_line, end_column, stop) ->
              loop
                ({ file = name; line; start_column; last_line; end_column }
                :: found)
                stop)
  in
  loop [] 0
