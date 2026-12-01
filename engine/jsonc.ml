type t = { value : value; span : Jide_lang.Span.t }

and value =
  | Null
  | Bool of bool
  | Number of string
  | String of string
  | Array of t list
  | Object of member list

and member = { key : string; key_span : Jide_lang.Span.t; member : t }

exception Error of Jide_lang.Span.t * string

let kind = function
  | Null -> "null"
  | Bool _ -> "a boolean"
  | Number _ -> "a number"
  | String _ -> "a string"
  | Array _ -> "a list"
  | Object _ -> "an object"

let span start stop = Jide_lang.Span.make ~start_byte:start ~end_byte:stop

let parse text =
  let length = String.length text in
  let position = ref 0 in
  let fail_at start stop message = raise (Error (span start stop, message)) in
  let fail message = fail_at !position (min length (!position + 1)) message in
  let peek () = if !position < length then Some text.[!position] else None in
  (* Blanks and comments between tokens. A block comment with no end is an
     error at its start, where the reader can see it. *)
  let rec skip () =
    match peek () with
    | Some (' ' | '\t' | '\r' | '\n') ->
        incr position;
        skip ()
    | Some '/' when !position + 1 < length && text.[!position + 1] = '/' ->
        while !position < length && text.[!position] <> '\n' do
          incr position
        done;
        skip ()
    | Some '/' when !position + 1 < length && text.[!position + 1] = '*' ->
        let start = !position in
        let rec close index =
          if index + 1 >= length then
            fail_at start (start + 2) "this comment has no closing `*/`"
          else if text.[index] = '*' && text.[index + 1] = '/' then index + 2
          else close (index + 1)
        in
        position := close (start + 2);
        skip ()
    | _ -> ()
  in
  let expect character =
    if peek () = Some character then incr position
    else fail (Printf.sprintf "expected `%c`" character)
  in
  let utf8 buffer code =
    if code < 0x80 then Buffer.add_char buffer (Char.chr code)
    else if code < 0x800 then (
      Buffer.add_char buffer (Char.chr (0xC0 lor (code lsr 6)));
      Buffer.add_char buffer (Char.chr (0x80 lor (code land 0x3F))))
    else if code < 0x10000 then (
      Buffer.add_char buffer (Char.chr (0xE0 lor (code lsr 12)));
      Buffer.add_char buffer (Char.chr (0x80 lor ((code lsr 6) land 0x3F)));
      Buffer.add_char buffer (Char.chr (0x80 lor (code land 0x3F))))
    else (
      Buffer.add_char buffer (Char.chr (0xF0 lor (code lsr 18)));
      Buffer.add_char buffer (Char.chr (0x80 lor ((code lsr 12) land 0x3F)));
      Buffer.add_char buffer (Char.chr (0x80 lor ((code lsr 6) land 0x3F)));
      Buffer.add_char buffer (Char.chr (0x80 lor (code land 0x3F))))
  in
  let hex4 () =
    if !position + 4 > length then fail "expected four hexadecimal digits"
    else
      match int_of_string_opt ("0x" ^ String.sub text !position 4) with
      | Some code ->
          position := !position + 4;
          code
      | None -> fail "expected four hexadecimal digits"
  in
  let string_body () =
    let start = !position in
    expect '"';
    let buffer = Buffer.create 16 in
    let rec loop () =
      match peek () with
      | None | Some '\n' ->
          fail_at start (start + 1) "this string has no closing quote"
      | Some '"' -> incr position
      | Some '\\' ->
          incr position;
          (match peek () with
          | Some '"' -> Buffer.add_char buffer '"'
          | Some '\\' -> Buffer.add_char buffer '\\'
          | Some '/' -> Buffer.add_char buffer '/'
          | Some 'b' -> Buffer.add_char buffer '\b'
          | Some 'f' -> Buffer.add_char buffer '\012'
          | Some 'n' -> Buffer.add_char buffer '\n'
          | Some 'r' -> Buffer.add_char buffer '\r'
          | Some 't' -> Buffer.add_char buffer '\t'
          | Some 'u' ->
              incr position;
              let code = hex4 () in
              let code =
                if
                  code >= 0xD800 && code < 0xDC00
                  && !position + 1 < length
                  && text.[!position] = '\\'
                  && text.[!position + 1] = 'u'
                then (
                  position := !position + 2;
                  let low = hex4 () in
                  0x10000 + ((code - 0xD800) lsl 10) + (low - 0xDC00))
                else code
              in
              utf8 buffer code;
              decr position
          | _ -> fail "unknown escape");
          incr position;
          loop ()
      | Some character ->
          Buffer.add_char buffer character;
          incr position;
          loop ()
    in
    loop ();
    (Buffer.contents buffer, span start !position)
  in
  let is_number_char = function
    | '0' .. '9' | '-' | '+' | '.' | 'e' | 'E' -> true
    | _ -> false
  in
  let word start =
    while
      !position < length
      && match text.[!position] with 'a' .. 'z' -> true | _ -> false
    do
      incr position
    done;
    String.sub text start (!position - start)
  in
  let rec value () =
    skip ();
    let start = !position in
    match peek () with
    | None -> fail "expected a value"
    | Some '{' ->
        incr position;
        skip ();
        if peek () = Some '}' then (
          incr position;
          { value = Object []; span = span start !position })
        else
          let rec members acc =
            skip ();
            if peek () <> Some '"' then fail "expected a quoted field name"
            else
              let key, key_span = string_body () in
              skip ();
              expect ':';
              let member = value () in
              let acc = { key; key_span; member } :: acc in
              skip ();
              match peek () with
              | Some ',' ->
                  incr position;
                  skip ();
                  if peek () = Some '}' then
                    fail "a comma before `}`. Remove it"
                  else members acc
              | Some '}' ->
                  incr position;
                  List.rev acc
              | _ -> fail "expected `,` or `}`"
          in
          let members = members [] in
          { value = Object members; span = span start !position }
    | Some '[' ->
        incr position;
        skip ();
        if peek () = Some ']' then (
          incr position;
          { value = Array []; span = span start !position })
        else
          let rec items acc =
            let item = value () in
            let acc = item :: acc in
            skip ();
            match peek () with
            | Some ',' ->
                incr position;
                skip ();
                if peek () = Some ']' then fail "a comma before `]`. Remove it"
                else items acc
            | Some ']' ->
                incr position;
                List.rev acc
            | _ -> fail "expected `,` or `]`"
          in
          let items = items [] in
          { value = Array items; span = span start !position }
    | Some '"' ->
        let contents, span = string_body () in
        { value = String contents; span }
    | Some ('-' | '0' .. '9') ->
        while !position < length && is_number_char text.[!position] do
          incr position
        done;
        let written = String.sub text start (!position - start) in
        if Option.is_none (float_of_string_opt written) then
          fail_at start !position "this is not a number"
        else { value = Number written; span = span start !position }
    | Some 'a' .. 'z' -> (
        match word start with
        | "true" -> { value = Bool true; span = span start !position }
        | "false" -> { value = Bool false; span = span start !position }
        | "null" -> { value = Null; span = span start !position }
        | _ -> fail_at start !position "expected a value")
    | Some _ -> fail "expected a value"
  in
  match
    skip ();
    if !position >= length then None
    else
      let parsed = value () in
      skip ();
      if !position < length then fail "expected the end of the file"
      else Some parsed
  with
  | parsed -> Ok parsed
  | exception Error (span, message) -> Error (span, message)
