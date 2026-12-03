type 'a outcome = Finished of 'a | Failed of string | Timed_out
type 'a state = Running | Closed of 'a outcome

type 'a t = {
  pid : int;
  fd : Unix.file_descr;
  deadline : float;
  received : Buffer.t;
  mutable state : 'a state;
}

let supported = Sys.os_type <> "Win32"

(* Exit codes of the child for the two ways it can end without writing a
   result. Code 0 is the only one that comes with a result. *)
let child_broke = 2
let child_called_exit = 3

let rec write_all fd bytes offset length =
  if length > 0 then
    match Unix.single_write fd bytes offset length with
    | written -> write_all fd bytes (offset + written) (length - written)
    | exception Unix.Unix_error (Unix.EINTR, _, _) ->
        write_all fd bytes offset length

(* The child's whole life. It must end in [Unix._exit] on every path: an
   exception that escaped would unwind into the parent's code, running a
   second copy of the server on the same protocol stream. *)
let run_child ~timeout read_end write_end f =
  try
    (* The parent kills the child at the deadline, but a parent that died
       first never will. The alarm, a few seconds later, ends such an orphan
       on its own; the handler is reset here because the child inherits the
       parent's, and the default action of SIGALRM is to terminate. *)
    Sys.set_signal Sys.sigalrm Sys.Signal_default;
    ignore (Unix.alarm (int_of_float (Float.ceil timeout) + 5));
    (* An [exit] inside [f] runs the [at_exit] handlers, newest first. This
       one is newest, so it ends the child before any handler the parent
       registered can flush the parent's buffers. *)
    at_exit (fun () -> Unix._exit child_called_exit);
    Unix.close read_end;
    let null = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0 in
    Unix.dup2 ~cloexec:false null Unix.stdin;
    Unix.dup2 ~cloexec:false null Unix.stdout;
    Unix.dup2 ~cloexec:false null Unix.stderr;
    if null <> Unix.stdin && null <> Unix.stdout && null <> Unix.stderr then
      Unix.close null;
    let result =
      match f () with
      | value -> Ok value
      | exception exn -> Error (Printexc.to_string exn)
    in
    let message =
      match Marshal.to_string result [] with
      | message -> message
      | exception exn ->
          Marshal.to_string
            (Error (Printexc.to_string exn) : (_, string) result)
            []
    in
    (* The parent may have closed its end by now (a cancel). Ignoring
       SIGPIPE turns that into an EPIPE error, which ends the child below
       like any other failure. *)
    Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
    write_all write_end
      (Bytes.unsafe_of_string message)
      0 (String.length message);
    Unix._exit 0
  with _ -> Unix._exit child_broke

let start ~timeout ~now f =
  if not supported then
    Error "background jobs need Unix.fork, which this platform does not have"
  else
    match Unix.pipe ~cloexec:true () with
    | exception Unix.Unix_error (error, _, _) ->
        Error ("cannot create a pipe: " ^ Unix.error_message error)
    | read_end, write_end -> (
        match Unix.fork () with
        | exception Unix.Unix_error (error, _, _) ->
            Unix.close read_end;
            Unix.close write_end;
            Error ("cannot fork: " ^ Unix.error_message error)
        | 0 -> run_child ~timeout read_end write_end f
        | pid ->
            Unix.close write_end;
            Unix.set_nonblock read_end;
            Ok
              {
                pid;
                fd = read_end;
                deadline = now +. timeout;
                received = Buffer.create 4096;
                state = Running;
              })

let fd t = t.fd
let deadline t = t.deadline

let rec reap pid =
  match Unix.waitpid [] pid with
  | _, status -> Some status
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> reap pid
  | exception Unix.Unix_error (Unix.ECHILD, _, _) -> None

let kill pid =
  try Unix.kill pid Sys.sigkill with Unix.Unix_error (Unix.ESRCH, _, _) -> ()

let close t outcome =
  Unix.close t.fd;
  t.state <- Closed outcome;
  outcome

let signal_names =
  [
    (Sys.sigabrt, "SIGABRT");
    (Sys.sigalrm, "SIGALRM");
    (Sys.sigbus, "SIGBUS");
    (Sys.sigfpe, "SIGFPE");
    (Sys.sighup, "SIGHUP");
    (Sys.sigill, "SIGILL");
    (Sys.sigint, "SIGINT");
    (Sys.sigkill, "SIGKILL");
    (Sys.sigpipe, "SIGPIPE");
    (Sys.sigquit, "SIGQUIT");
    (Sys.sigsegv, "SIGSEGV");
    (Sys.sigterm, "SIGTERM");
    (Sys.sigusr1, "SIGUSR1");
    (Sys.sigusr2, "SIGUSR2");
    (Sys.sigxcpu, "SIGXCPU");
  ]

let signal_name signal =
  match List.assoc_opt signal signal_names with
  | Some name -> name
  | None -> "signal " ^ string_of_int signal

(* The result the child wrote, if it wrote one in full. [Marshal] records
   the length of what it wrote, so a message cut short is caught here
   rather than read past its end. *)
let decode received : (_, string) result option =
  let message = Buffer.contents received in
  let length = String.length message in
  if length < Marshal.header_size then None
  else
    match Marshal.total_size (Bytes.unsafe_of_string message) 0 with
    | total when total = length -> (
        try Some (Marshal.from_string message 0) with _ -> None)
    | _ | (exception _) -> None

let outcome_of status received =
  match status with
  | Some (Unix.WEXITED 0) | None -> (
      (* [None]: the child was collected by someone else, so its status is
         lost, but a result that decodes in full is still its result. *)
      match decode received with
      | Some (Ok value) -> Finished value
      | Some (Error message) -> Failed message
      | None when Buffer.length received = 0 ->
          Failed "the job ended without a result"
      | None -> Failed "the job's result could not be read")
  | Some (Unix.WEXITED code) when code = child_called_exit ->
      Failed "the job called exit instead of returning"
  | Some (Unix.WEXITED code) when code = child_broke ->
      Failed "the job could not send its result"
  | Some (Unix.WEXITED code) ->
      Failed ("the job exited with code " ^ string_of_int code)
  | Some (Unix.WSIGNALED signal) ->
      Failed ("the job was killed by " ^ signal_name signal)
  | Some (Unix.WSTOPPED signal) ->
      Failed ("the job was stopped by " ^ signal_name signal)

let chunk = Bytes.create 65536

(* Reads until the pipe is empty for now ([false]) or at its end ([true]). *)
let rec drain t =
  match Unix.read t.fd chunk 0 (Bytes.length chunk) with
  | 0 -> true
  | count ->
      Buffer.add_subbytes t.received chunk 0 count;
      drain t
  | exception Unix.Unix_error ((Unix.EAGAIN | Unix.EWOULDBLOCK), _, _) -> false
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> drain t

let step t ~now =
  match t.state with
  | Closed outcome -> Some outcome
  | Running ->
      let ended =
        try drain t
        with Unix.Unix_error _ ->
          (* A pipe that cannot be read is no use; end the job as if it
             had closed it, and let the exit status say what happened. *)
          kill t.pid;
          true
      in
      if ended then
        let status = reap t.pid in
        Some (close t (outcome_of status t.received))
      else if now >= t.deadline then (
        kill t.pid;
        ignore (reap t.pid);
        Some (close t Timed_out))
      else None

let cancel t =
  match t.state with
  | Closed _ -> ()
  | Running ->
      kill t.pid;
      ignore (reap t.pid);
      ignore (close t (Failed "cancelled"))
