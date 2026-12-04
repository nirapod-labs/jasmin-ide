open Jasmin

type checker = Ct | Sct

let checker_name = function Ct -> "ct" | Sct -> "sct"

type finding = {
  checker : checker;
  file : string option;
  diagnostic : Jide_lang.Diagnostic.t;
}

type outcome =
  | Not_typed
  | Not_annotated
  | Checked of { checkers : checker list; findings : finding list }

(* The functions whose signatures decide which checker runs: the export
   functions, which [jasmin-ct] requires to be annotated, or every function
   when the program exports none, as a file of library code checked alone
   does. A [#[ct]] or [#[sct]] on a function the entry only reaches through a
   shared [.jinc] does not by itself make the entry a target of a checker.
   The CT checker reads an [#[sct]] signature when a function has no [#[ct]]
   one ([Ct_checker_forward.get_signature]), so an [#[sct]] program is a
   target of both, as libjade checks it. *)
let wanted (functions : ('info, 'asm) Prog.func list) : checker list =
  let exported =
    List.filter
      (fun (f : ('info, 'asm) Prog.func) -> FInfo.is_export f.f_cc)
      functions
  in
  let deciding = if exported = [] then functions else exported in
  let carries key =
    List.exists
      (fun (f : ('info, 'asm) Prog.func) ->
        Option.is_some (Annotations.get key f.f_annot.f_user_annot))
      deciding
  in
  let sct = carries "sct" in
  (if sct || carries "ct" then [ Ct ] else []) @ if sct then [ Sct ] else []

let finding ~checker ~code (error : Error.t) =
  {
    checker;
    file = Option.map Locate.normalise_path error.Error.file;
    diagnostic =
      Jide_lang.Diagnostic.make ~code ~source:Jide_lang.Code.Ct_checker
        ~severity:Jide_lang.Diagnostic.Error error.Error.span
        error.Error.message;
  }

(* An error on the way to the checker, such as a compilation pass that fails,
   keeps the code the adapter gives the same error everywhere else. It is
   still [jasmin-ct] that reports it for this text. *)
let failure ~checker exn =
  let error = Error.of_exn exn in
  finding ~checker ~code:error.Error.code error

module Make (A : Arch_full.Arch) = struct
  module K = Check.Make (A)

  (* [parse_and_compile] of the release's [jasmin-ct], from the preprocessed
     program on: the compiler's passes up to [pass]. *)
  let compile pass prog =
    if pass <= Compiler.ParamsExpansion then prog
    else
      let exception Found in
      let reached = ref prog in
      let stop ~debug:_ step prog =
        if step = pass then (
          reached := prog;
          raise Found)
      in
      let cp = Conv.cuprog_of_prog prog in
      match Compile.compile (module A) stop prog cp with
      | Utils0.Ok _ ->
          failwith "the compiler ended before the pass the check runs after"
      | Utils0.Error e ->
          raise
            (Utils.HiError
               (Conv.error_of_cerror (Printer.pp_err ~debug:false) e))
      | exception Found -> !reached

  let ct ~doit prog =
    let _signatures, failed =
      Ct_checker_forward.ty_prog (A.is_ct_sopn ~doit) ~infer:false prog []
    in
    match failed with
    | None -> []
    | Some (location, message) ->
        [
          finding ~checker:Ct ~code:Jide_lang.Code.not_constant_time
            (Error.make
               ~file:(Error.file_of_location location)
               ~code:Jide_lang.Code.not_constant_time
               ~span:(Error_span.of_location location)
               (Format.asprintf "%t" message));
        ]

  let sct ~doit ~pass prog =
    match
      let prog =
        if pass < Compiler.LowerSpill then
          match Compile.do_spill_unspill A.asmOp prog with
          | Ok prog -> prog
          | Error error -> raise (Utils.HiError error)
        else prog
      in
      Sct_checker_forward.ty_prog (A.is_ct_sopn ~doit) prog []
    with
    | _signatures -> []
    | exception (Utils.HiError error as exn)
      when String.equal error.Utils.err_kind "speculative constant type checker"
      ->
        let error = Error.of_exn exn in
        [
          finding ~checker:Sct
            ~code:Jide_lang.Code.not_speculative_constant_time error;
        ]

  let run_checker ~doit ~pass prog checker =
    match
      match checker with Ct -> ct ~doit prog | Sct -> sct ~doit ~pass prog
    with
    | findings -> findings
    | exception exn -> [ failure ~checker exn ]

  let check ~resolve ~file ~text ~idirs ~doit =
    match K.program ~resolve ~file ~text ~idirs with
    | None -> Not_typed
    | Some declarations -> (
        match
          Warnings.with_capture (fun () ->
              Compile.preprocess A.pointer_data A.msf_size A.asmOp declarations)
        with
        | exception _ -> Not_typed
        | preprocessed, _printed -> (
            match wanted (snd preprocessed) with
            | [] -> Not_annotated
            | first :: _ as checkers ->
                let pass =
                  if doit then Compiler.LowerInstruction else Compiler.Typing
                in
                let findings, _printed =
                  Warnings.with_capture (fun () ->
                      match compile pass preprocessed with
                      (* The passes run once for both checkers, so a failure
                         there is reported once. *)
                      | exception exn -> [ failure ~checker:first exn ]
                      | prog ->
                          List.concat_map
                            (run_checker ~doit ~pass prog)
                            checkers)
                in
                Checked { checkers; findings }))
end

let check ?(resolve = Check.read_file) arch call_conv ~file ~text ~idirs ~doit =
  let module A = (val Arch.module_of arch call_conv) in
  let module C = Make (A) in
  match C.check ~resolve ~file ~text ~idirs ~doit with
  | outcome -> outcome
  | exception _ -> Not_typed
