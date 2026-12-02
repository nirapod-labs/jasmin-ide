type arch = Jide_jasmin.Adapter.arch

let tokens =
  let open Jide_jasmin.Arch in
  [
    ( X86_64,
      [
        "x86-64";
        "x86_64";
        "amd64";
        "x64";
        "avx";
        "avx2";
        "avx512";
        "sse";
        "sse4";
        "bmi";
        "bmi2";
        "shani";
        "sha-ni";
        "intel";
      ] );
    ( Arm_v8a,
      [ "aarch64"; "arm64"; "armv8"; "armv8a"; "armv8-a"; "neon"; "a64" ] );
    (Arm_m4, [ "arm-m4"; "armv7m"; "armv7-m"; "cortex-m4"; "m4"; "thumb" ]);
    (Riscv, [ "riscv"; "risc-v"; "rv32"; "rv32im"; "rv64"; "rv32imc" ]);
  ]

let starts_with ~prefix text =
  String.length text >= String.length prefix
  && String.equal (String.sub text 0 (String.length prefix)) prefix

(* The token of [path] that names [arch], if one does. *)
let token_of_path arch path =
  let names = List.assoc arch tokens in
  let components =
    List.filter
      (fun c -> c <> "")
      (String.split_on_char '/' (String.lowercase_ascii path))
  in
  List.find_map
    (fun component ->
      let parts =
        component
        :: String.split_on_char '_'
             (String.map (function '-' | '.' -> '_' | c -> c) component)
      in
      match List.find_opt (fun part -> List.mem part names) parts with
      | Some part -> Some part
      | None ->
          List.find_opt
            (fun name ->
              String.length name > 2
              && (starts_with ~prefix:(name ^ "-") component
                 || starts_with ~prefix:(name ^ "_") component))
            names)
    components

let archs_of_path path =
  let hits =
    List.filter
      (fun arch -> Option.is_some (token_of_path arch path))
      Jide_jasmin.Arch.all
  in
  if List.mem Jide_jasmin.Arch.Arm_v8a hits then
    List.filter (fun arch -> arch <> Jide_jasmin.Arch.Arm_m4) hits
  else hits

let builtin =
  [
    "inline";
    "returnaddress";
    "spill";
    "unspill";
    "declassify";
    "init_msf";
    "mov_msf";
    "update_msf";
    "protect";
    "protect_ptr";
    "set0";
    "randombytes";
    "copy";
    "swap";
    "ptr";
    "public";
    "secret";
    "transient";
    "msf";
    "nomodmsf";
    "modmsf";
  ]

let is_ident_start = function
  | 'A' .. 'Z' | 'a' .. 'z' | '_' -> true
  | _ -> false

let is_ident = function
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> true
  | _ -> false

let intrinsics_of_text text =
  let length = String.length text in
  let found = ref [] in
  let rec scan index =
    if index >= length then ()
    else
      match text.[index] with
      | '/' when index + 1 < length && text.[index + 1] = '/' -> (
          match String.index_from_opt text index '\n' with
          | Some stop -> scan (stop + 1)
          | None -> ())
      | '/' when index + 1 < length && text.[index + 1] = '*' ->
          let rec close i =
            if i + 1 >= length then length
            else if text.[i] = '*' && text.[i + 1] = '/' then i + 2
            else close (i + 1)
          in
          scan (close (index + 2))
      | '"' ->
          let rec close i =
            if i >= length then length
            else if text.[i] = '\\' then close (i + 2)
            else if text.[i] = '"' then i + 1
            else close (i + 1)
          in
          scan (close (index + 1))
      | '#' when index + 1 < length && is_ident_start text.[index + 1] ->
          let stop = ref (index + 1) in
          while !stop < length && is_ident text.[!stop] do
            incr stop
          done;
          let name = String.sub text (index + 1) (!stop - index - 1) in
          if (not (List.mem name builtin)) && not (List.mem name !found) then
            found := name :: !found;
          scan !stop
      | _ -> scan (index + 1)
  in
  scan 0;
  List.rev !found

let names_of =
  let table = Hashtbl.create 4 in
  fun arch ->
    match Hashtbl.find_opt table arch with
    | Some names -> names
    | None ->
        let names =
          Jide_jasmin.Intrinsics.names ~arch:(Jide_jasmin.Arch.to_string arch)
        in
        Hashtbl.replace table arch names;
        names

(* Whether [arch]'s table knows [token]. It does when [token] is a name in
   the table, a name with an x86 suffix after [_], or, in an ARM table, a
   name with flag and condition letters on its end. *)
let knows arch token =
  let is_arm =
    match arch with
    | Jide_jasmin.Arch.Arm_m4 | Jide_jasmin.Arch.Arm_v8a -> true
    | _ -> false
  in
  List.exists
    (fun name ->
      String.equal token name
      || starts_with ~prefix:(name ^ "_") token
      || is_arm
         && starts_with ~prefix:name token
         && String.for_all
              (function 'A' .. 'Z' -> true | _ -> false)
              (String.sub token (String.length name)
                 (String.length token - String.length name)))
    (names_of arch)

let arch_of_intrinsics ?(among = Jide_jasmin.Arch.all) names =
  match names with
  | [] -> None
  | names -> (
      let scores =
        List.map
          (fun arch ->
            (arch, List.length (List.filter (fun name -> knows arch name) names)))
          among
      in
      let best =
        List.fold_left (fun acc (_, score) -> max acc score) 0 scores
      in
      match List.filter (fun (_, score) -> score = best) scores with
      | [ (arch, _) ] when best > 0 -> Some arch
      | _ -> None)

let is_directory path =
  match Sys.is_directory path with ok -> ok | exception Sys_error _ -> false

let skipped = [ "_build"; "_opam"; "node_modules" ]

let folders root =
  let rec walk depth directory acc =
    if depth > 8 then acc
    else
      match Sys.readdir directory with
      | exception Sys_error _ -> acc
      | names ->
          Array.fold_left
            (fun acc name ->
              if name = "" || name.[0] = '.' || List.mem name skipped then acc
              else
                let path = Filename.concat directory name in
                if
                  is_directory path
                  && not
                       (Sys.file_exists
                          (Filename.concat path Project.file_name))
                then walk (depth + 1) path (path :: acc)
                else acc)
            acc names
  in
  List.sort String.compare (walk 0 root [ root ])

type binding = {
  name : string;
  folder : string;
  reason : string;
  others : string list;
}

type t = {
  arch : arch;
  arch_reason : string;
  idirs : (string * string) list;
  inferred : binding list;
}

let relative ~root path =
  let prefix = if String.equal root "/" then "/" else root ^ "/" in
  if starts_with ~prefix path then
    String.sub path (String.length prefix)
      (String.length path - String.length prefix)
  else if String.equal root path then "."
  else Filename.basename path

let name_parts path =
  List.filter
    (fun part -> part <> "")
    (String.split_on_char '_'
       (String.map
          (function '-' | '.' | '/' -> '_' | c -> c)
          (String.lowercase_ascii path)))

(* Every file reachable from [entry] through what [idirs] binds, and the
   paths each [from NAME] in those files requires. *)
let closure ~read ~idirs entry =
  let names = Hashtbl.create 8 in
  let rec walk seen = function
    | [] -> seen
    | file :: rest ->
        if List.mem file seen then walk seen rest
        else
          let seen = file :: seen in
          let next =
            match read file with
            | None -> []
            | Some text ->
                List.filter_map
                  (fun { Context.from; written } ->
                    match from with
                    | None ->
                        Some
                          (Context.normalise
                             (Filename.concat (Filename.dirname file) written))
                    | Some name -> (
                        let paths =
                          Option.value ~default:[] (Hashtbl.find_opt names name)
                        in
                        if not (List.mem written paths) then
                          Hashtbl.replace names name (paths @ [ written ]);
                        match List.assoc_opt name idirs with
                        | Some folder ->
                            Some
                              (Context.normalise
                                 (Filename.concat folder written))
                        | None -> None))
                  (Context.requires_of_text text)
          in
          walk seen (rest @ next)
  in
  let files = List.rev (walk [] [ entry ]) in
  (files, names)

(* [named] says whether the entry's own path names [arch]. Such an entry
   prefers the folders named for its architecture. An entry whose path names
   none is portable code, and it prefers the folders that name none. *)
let pick ~root ~entry ~arch ~named candidates =
  match candidates with
  | [] -> None
  | [ folder ] -> Some (folder, "the only folder with these files", [])
  | _ -> (
      let others chosen = List.filter (fun c -> c <> chosen) candidates in
      let archs folder = archs_of_path (relative ~root folder) in
      let preferred, why =
        match arch with
        | Some arch when named ->
            ( List.filter (fun folder -> List.mem arch (archs folder)) candidates,
              "the "
              ^ Jide_jasmin.Arch.to_string arch
              ^ " folder with these files" )
        | _ ->
            ( List.filter (fun folder -> archs folder = []) candidates,
              "the folder with these files that names no architecture" )
      in
      match preferred with
      | [ folder ] -> Some (folder, why, others folder)
      | _ -> (
          let fits =
            match arch with
            | None -> candidates
            | Some arch ->
                List.filter
                  (fun folder ->
                    let named = archs folder in
                    named = [] || List.mem arch named)
                  candidates
          in
          let pool =
            if preferred <> [] then preferred
            else if fits <> [] then fits
            else candidates
          in
          let parts = name_parts (relative ~root entry) in
          let scored =
            List.map
              (fun folder ->
                ( List.length
                    (List.filter
                       (fun part -> List.mem part parts)
                       (name_parts (relative ~root folder))),
                  folder ))
              pool
          in
          let best = List.fold_left (fun acc (s, _) -> max acc s) 0 scored in
          match List.filter (fun (s, _) -> s = best) scored with
          | [ (_, folder) ] when best > 0 ->
              Some (folder, "named like the entry", others folder)
          | [ (_, folder) ] when Option.is_some arch ->
              Some
                ( folder,
                  "the only folder with these files that "
                  ^ Jide_jasmin.Arch.to_string (Option.get arch)
                  ^ " can use",
                  others folder )
          | (_, folder) :: _ when Option.is_some arch ->
              Some
                ( folder,
                  "the first of several folders with these files",
                  others folder )
          | _ -> None))

let bind ~root ~folders ~read ~fixed ~arch ~named entry =
  let rec rounds n inferred =
    let idirs = fixed @ List.map (fun b -> (b.name, b.folder)) inferred in
    let _, names = closure ~read ~idirs entry in
    let fresh =
      Hashtbl.fold
        (fun name paths acc ->
          if List.mem_assoc name idirs then acc
          else
            (* The folders holding the most of the paths, so one path that
               is misspelt or still being typed leaves the others bound. *)
            let held folder =
              List.length
                (List.filter
                   (fun path -> Sys.file_exists (Filename.concat folder path))
                   paths)
            in
            let counted =
              List.map (fun folder -> (held folder, folder)) folders
            in
            let most = List.fold_left (fun acc (n, _) -> max acc n) 0 counted in
            let candidates =
              if most = 0 then []
              else
                List.filter_map
                  (fun (n, folder) -> if n = most then Some folder else None)
                  counted
            in
            match pick ~root ~entry ~arch ~named candidates with
            | Some (folder, reason, others) ->
                { name; folder; reason; others } :: acc
            | None -> acc)
        names []
      |> List.sort (fun a b -> String.compare a.name b.name)
    in
    if fresh = [] || n = 0 then inferred else rounds (n - 1) (inferred @ fresh)
  in
  rounds 4 []

let entry ~root ~folders ~fixed ~default ~read file =
  let rel =
    let inside = relative ~root file in
    if archs_of_path inside <> [] then inside
    else Filename.basename root ^ "/" ^ inside
  in
  let from_path = archs_of_path rel in
  let arch, arch_reason =
    match from_path with
    | [ arch ] ->
        let token = Option.get (token_of_path arch rel) in
        (Some arch, Printf.sprintf "from the name `%s`" token)
    | _ -> (None, "")
  in
  let arch, arch_reason =
    match arch with
    | Some _ -> (arch, arch_reason)
    | None -> (
        let guess = default in
        let fixed = fixed guess in
        let inferred =
          bind ~root ~folders ~read ~fixed ~arch:None ~named:false file
        in
        let idirs = fixed @ List.map (fun b -> (b.name, b.folder)) inferred in
        let files, _ = closure ~read ~idirs file in
        let names =
          List.concat_map
            (fun file ->
              match read file with
              | Some text -> intrinsics_of_text text
              | None -> [])
            files
          |> List.sort_uniq String.compare
        in
        let among = if from_path = [] then None else Some from_path in
        match arch_of_intrinsics ?among names with
        | Some arch -> (Some arch, "from the intrinsics it calls")
        | None -> (None, ""))
  in
  let named = List.length from_path = 1 in
  let arch, arch_reason =
    match arch with
    | Some arch -> (arch, arch_reason)
    | None -> (default, "the default")
  in
  let fixed = fixed arch in
  let inferred =
    bind ~root ~folders ~read ~fixed ~arch:(Some arch) ~named file
  in
  {
    arch;
    arch_reason;
    idirs = fixed @ List.map (fun b -> (b.name, b.folder)) inferred;
    inferred;
  }
