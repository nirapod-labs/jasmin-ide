type dependency =
  | Folder of string
  | By_arch of (Jide_jasmin.Adapter.arch * string) list

type t = {
  entries : string list;
  dependencies : (string * dependency) list;
  doit : bool;
}

let empty = { entries = []; dependencies = []; doit = false }

let idirs project ~arch =
  List.filter_map
    (fun (name, dependency) ->
      match dependency with
      | Folder path -> Some (name, path)
      | By_arch paths ->
          Option.map (fun path -> (name, path)) (List.assoc_opt arch paths))
    project.dependencies

let file_name = "jasmin.json"

type problem = {
  span : Jide_lang.Span.t;
  message : string;
  severity : Jide_lang.Diagnostic.severity;
  code : Jide_lang.Code.t;
}

type loaded = {
  path : string option;
  text : string;
  bom : int;
  project : t;
  problems : problem list;
}

let absent = { path = None; text = ""; bom = 0; project = empty; problems = [] }
let blank_span = Jide_lang.Span.make ~start_byte:0 ~end_byte:0

let strip_bom text =
  let length = String.length text in
  if
    length >= 3
    && Char.code text.[0] = 0xEF
    && Char.code text.[1] = 0xBB
    && Char.code text.[2] = 0xBF
  then (3, String.sub text 3 (length - 3))
  else (0, text)

let rec find_above directory =
  let candidate = Filename.concat directory file_name in
  if Sys.file_exists candidate then Some candidate
  else
    let parent = Filename.dirname directory in
    if String.equal parent directory then None else find_above parent

(* Names in backticks, the last two joined by [last]. *)
let quoted ~last names =
  let names = List.map (fun name -> "`" ^ name ^ "`") names in
  match List.rev names with
  | final :: (_ :: _ as rest) ->
      String.concat ", " (List.rev rest) ^ " " ^ last ^ " " ^ final
  | _ -> String.concat "" names

let resolve ~directory path =
  match directory with
  | None -> path
  | Some directory ->
      if Filename.is_relative path then
        Context.normalise (Filename.concat directory path)
      else Context.normalise path

let is_directory path =
  match Sys.is_directory path with ok -> ok | exception Sys_error _ -> false

(* The numeric parts of a version, so [2026.09.0+dev] gives [2026; 9; 0]. A
   part that does not start with a digit ends the version. *)
let numeric_parts version =
  let rec take = function
    | [] -> []
    | part :: rest -> (
        let digits = ref 0 in
        while
          !digits < String.length part
          && match part.[!digits] with '0' .. '9' -> true | _ -> false
        do
          incr digits
        done;
        match int_of_string_opt (String.sub part 0 !digits) with
        | Some number when !digits > 0 ->
            if !digits = String.length part then number :: take rest
            else [ number ]
        | _ -> [])
  in
  take (String.split_on_char '.' version)

let compare_versions a b =
  let rec loop a b =
    match (a, b) with
    | [], [] -> 0
    | x :: a, [] -> if x <> 0 then compare x 0 else loop a []
    | [], y :: b -> if y <> 0 then compare 0 y else loop [] b
    | x :: a, y :: b -> if x <> y then compare x y else loop a b
  in
  loop (numeric_parts a) (numeric_parts b)

let satisfies ~constraint_ version =
  let comparisons =
    List.filter
      (fun part -> part <> "")
      (String.split_on_char ' '
         (String.map (function '\t' -> ' ' | c -> c) constraint_))
  in
  let one comparison =
    let operator, rest =
      let starts prefix =
        String.length comparison >= String.length prefix
        && String.equal (String.sub comparison 0 (String.length prefix)) prefix
      in
      let cut prefix =
        String.sub comparison (String.length prefix)
          (String.length comparison - String.length prefix)
      in
      if starts ">=" then (Some ( >= ), cut ">=")
      else if starts "<=" then (Some ( <= ), cut "<=")
      else if starts ">" then (Some ( > ), cut ">")
      else if starts "<" then (Some ( < ), cut "<")
      else if starts "=" then (Some ( = ), cut "=")
      else (Some ( >= ), comparison)
    in
    match (operator, numeric_parts rest) with
    | Some operator, _ :: _ -> Some (operator (compare_versions version rest) 0)
    | _ -> None
  in
  match comparisons with
  | [] -> None
  | comparisons ->
      List.fold_left
        (fun acc comparison ->
          match (acc, one comparison) with
          | Some acc, Some ok -> Some (acc && ok)
          | _ -> None)
        (Some true) comparisons

(* Whether one folder name matches one part of a pattern. [*] matches any run
   of characters and [?] matches one character. *)
let rec part_matches pattern pi name ni =
  if pi = String.length pattern then ni = String.length name
  else
    match pattern.[pi] with
    | '*' ->
        part_matches pattern (pi + 1) name ni
        || (ni < String.length name && part_matches pattern pi name (ni + 1))
    | '?' ->
        ni < String.length name && part_matches pattern (pi + 1) name (ni + 1)
    | c ->
        ni < String.length name
        && name.[ni] = c
        && part_matches pattern (pi + 1) name (ni + 1)

let split path =
  List.filter
    (fun part -> part <> "" && part <> ".")
    (String.split_on_char '/' path)

let glob_matches ~pattern path =
  let rec go patterns names =
    match (patterns, names) with
    | [], [] -> true
    | "**" :: rest, _ -> (
        go rest names
        || match names with [] -> false | _ :: names -> go patterns names)
    | pattern :: rest, name :: names ->
        part_matches pattern 0 name 0 && go rest names
    | _ -> false
  in
  go (split pattern) (split path)

let is_glob pattern =
  String.exists (function '*' | '?' -> true | _ -> false) pattern

(* Every file under [directory], as a sorted path relative to it. The walk
   skips hidden folders and folders with a project file of their own, and
   stops at a depth of eight, as [Context.entries_of_directory] does. *)
let files_under directory =
  let rec walk depth relative acc =
    if depth > 8 then acc
    else
      let absolute =
        if relative = "" then directory else Filename.concat directory relative
      in
      match Sys.readdir absolute with
      | exception Sys_error _ -> acc
      | names ->
          Array.fold_left
            (fun acc name ->
              if name = "" || name.[0] = '.' then acc
              else
                let relative =
                  if relative = "" then name else relative ^ "/" ^ name
                in
                let path = Filename.concat directory relative in
                if is_directory path then
                  if Sys.file_exists (Filename.concat path file_name) then acc
                  else walk (depth + 1) relative acc
                else relative :: acc)
            acc names
  in
  List.sort String.compare (walk 0 "" [])

(* The version number in the compiler's banner, such as [2026.09.0]. *)
let compiler_version () =
  match
    List.rev
      (List.filter
         (fun word -> word <> "")
         (String.split_on_char ' ' Jide_jasmin.Adapter.jasmin_version))
  with
  | last :: _ -> last
  | [] -> Jide_jasmin.Adapter.jasmin_version

let fields = [ "jasmin"; "entry"; "dependencies"; "doit" ]

let is_identifier name =
  name <> ""
  && (match name.[0] with 'A' .. 'Z' | 'a' .. 'z' | '_' -> true | _ -> false)
  && String.for_all
       (function
         | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> true | _ -> false)
       name

let parse ?path text =
  let bom, body = strip_bom text in
  let problems = ref [] in
  let report severity code (span : Jide_lang.Span.t) message =
    problems :=
      { span = Jide_lang.Span.shift span bom; message; severity; code }
      :: !problems
  in
  let error = report Jide_lang.Diagnostic.Error in
  let warning = report Jide_lang.Diagnostic.Warning in
  let directory = Option.map Filename.dirname path in
  let on_disk = Option.is_some path in
  let folder (value : Jsonc.t) ~what =
    match value.value with
    | Jsonc.String "" ->
        error Jide_lang.Code.invalid_project_value value.span
          (what ^ " needs a folder");
        None
    | Jsonc.String written ->
        let resolved = resolve ~directory written in
        if on_disk && not (is_directory resolved) then (
          error Jide_lang.Code.missing_project_path value.span
            (Printf.sprintf "`%s` is not a folder" written);
          None)
        else Some resolved
    | other ->
        error Jide_lang.Code.invalid_project_value value.span
          (Printf.sprintf "%s takes a folder as a string, not %s" what
             (Jsonc.kind other));
        None
  in
  let entries (value : Jsonc.t) =
    let patterns =
      match value.value with
      | Jsonc.String _ -> [ value ]
      | Jsonc.Array items -> items
      | other ->
          error Jide_lang.Code.invalid_project_value value.span
            (Printf.sprintf
               "`entry` takes a file pattern or a list of patterns, not %s"
               (Jsonc.kind other));
          []
    in
    let files =
      lazy
        (match directory with
        | Some directory -> files_under directory
        | None -> [])
    in
    List.fold_left
      (fun acc (pattern : Jsonc.t) ->
        match pattern.value with
        | Jsonc.String "" ->
            error Jide_lang.Code.invalid_project_value pattern.span
              "an entry pattern can't be empty";
            acc
        | Jsonc.String written when is_glob written -> (
            match directory with
            | None -> acc
            | Some directory -> (
                match
                  List.filter
                    (fun file -> glob_matches ~pattern:written file)
                    (Lazy.force files)
                with
                | [] ->
                    warning Jide_lang.Code.missing_project_path pattern.span
                      (Printf.sprintf "`%s` matches no file" written);
                    acc
                | matched ->
                    acc
                    @ List.map
                        (fun file ->
                          Context.normalise (Filename.concat directory file))
                        matched))
        | Jsonc.String written ->
            let resolved = resolve ~directory written in
            if on_disk && not (Sys.file_exists resolved) then (
              error Jide_lang.Code.missing_project_path pattern.span
                (Printf.sprintf "the entry file `%s` does not exist" written);
              acc)
            else acc @ [ resolved ]
        | other ->
            error Jide_lang.Code.invalid_project_value pattern.span
              (Printf.sprintf "each item of `entry` is a file pattern, not %s"
                 (Jsonc.kind other));
            acc)
      [] patterns
    |> List.fold_left
         (fun acc file -> if List.mem file acc then acc else acc @ [ file ])
         []
  in
  let dependencies (value : Jsonc.t) =
    match value.value with
    | Jsonc.Object members ->
        List.fold_left
          (fun acc { Jsonc.key; key_span; member } ->
            if not (is_identifier key) then (
              error Jide_lang.Code.invalid_project_value key_span
                (Printf.sprintf
                   "`%s` can't follow `from` in a require. A name is letters, \
                    digits and `_`, and doesn't start with a digit"
                   key);
              acc)
            else if List.mem_assoc key acc then (
              error Jide_lang.Code.duplicate_project_field key_span
                (Printf.sprintf "`%s` appears twice" key);
              acc)
            else
              match member.value with
              | Jsonc.Object by_arch ->
                  let paths =
                    List.filter_map
                      (fun { Jsonc.key = arch; key_span; member } ->
                        match Jide_jasmin.Adapter.arch_of_string arch with
                        | None ->
                            error Jide_lang.Code.invalid_project_value key_span
                              (Printf.sprintf
                                 "unknown architecture `%s`. Use one of %s" arch
                                 (quoted ~last:"or"
                                    Jide_jasmin.Adapter.arch_names));
                            None
                        | Some arch_value ->
                            Option.map
                              (fun path -> (arch_value, path))
                              (folder member
                                 ~what:(Printf.sprintf "`%s` for %s" key arch)))
                      by_arch
                  in
                  acc @ [ (key, By_arch paths) ]
              | _ -> (
                  match folder member ~what:(Printf.sprintf "`%s`" key) with
                  | Some path -> acc @ [ (key, Folder path) ]
                  | None -> acc))
          [] members
    | other ->
        error Jide_lang.Code.invalid_project_value value.span
          (Printf.sprintf
             "`dependencies` takes an object that maps names to folders, not %s"
             (Jsonc.kind other));
        []
  in
  let project =
    match Jsonc.parse body with
    | Error (span, message) ->
        error Jide_lang.Code.malformed_project_file span message;
        empty
    | Ok None -> empty
    | Ok (Some { value = Jsonc.Object members; _ }) ->
        let seen = ref [] in
        List.fold_left
          (fun project { Jsonc.key; key_span; member } ->
            if List.mem key !seen then (
              error Jide_lang.Code.duplicate_project_field key_span
                (Printf.sprintf "`%s` appears twice" key);
              project)
            else (
              seen := key :: !seen;
              match key with
              | "$schema" -> project
              | "jasmin" -> (
                  match member.value with
                  | Jsonc.String constraint_ -> (
                      let version = compiler_version () in
                      match satisfies ~constraint_ version with
                      | None ->
                          error Jide_lang.Code.invalid_project_value member.span
                            (Printf.sprintf
                               "`%s` is not a version constraint. Write one \
                                like `>=2026.09`"
                               constraint_);
                          project
                      | Some true -> project
                      | Some false ->
                          warning Jide_lang.Code.unmet_jasmin_version
                            member.span
                            (Printf.sprintf
                               "this project asks for Jasmin `%s`, and this \
                                server uses Jasmin %s"
                               constraint_ version);
                          project)
                  | other ->
                      error Jide_lang.Code.invalid_project_value member.span
                        (Printf.sprintf
                           "`jasmin` takes a version constraint as a string, \
                            not %s"
                           (Jsonc.kind other));
                      project)
              | "entry" -> { project with entries = entries member }
              | "dependencies" ->
                  { project with dependencies = dependencies member }
              | "doit" -> (
                  match member.value with
                  | Jsonc.Bool doit -> { project with doit }
                  | other ->
                      error Jide_lang.Code.invalid_project_value member.span
                        (Printf.sprintf "`doit` takes true or false, not %s"
                           (Jsonc.kind other));
                      project)
              | unknown ->
                  error Jide_lang.Code.unknown_project_field key_span
                    (Printf.sprintf "unknown field `%s`. The fields are %s"
                       unknown
                       (quoted ~last:"and" fields));
                  project))
          empty members
    | Ok (Some value) ->
        error Jide_lang.Code.invalid_project_value value.span
          (Printf.sprintf "a project file holds one object, not %s"
             (Jsonc.kind value.value));
        empty
  in
  { path; text = body; bom; project; problems = List.rev !problems }

let unreadable path exn =
  {
    path = Some path;
    text = "";
    bom = 0;
    project = empty;
    problems =
      [
        {
          span = blank_span;
          message = "the server can't read this file: " ^ Printexc.to_string exn;
          severity = Jide_lang.Diagnostic.Error;
          code = Jide_lang.Code.unreadable_project_file;
        };
      ];
  }

let load path =
  if not (Sys.file_exists path) then absent
  else
    match In_channel.with_open_bin path In_channel.input_all with
    | text -> (
        match parse ~path text with
        | loaded -> loaded
        | exception exn -> unreadable path exn)
    | exception exn -> unreadable path exn

let load_above directory =
  match find_above directory with Some path -> load path | None -> absent

let diagnostics ~uri:_ (loaded : loaded) =
  List.map
    (fun (problem : problem) ->
      Jide_lang.Diagnostic.make ~code:problem.code ~severity:problem.severity
        problem.span problem.message)
    loaded.problems
