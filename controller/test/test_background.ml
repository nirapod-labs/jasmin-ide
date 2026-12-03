(* Jobs in a child process: each case starts real children and waits on their
   pipes with select, the way the server will. *)

module Background = Jide_controller.Background

let failures = ref 0

let check name condition =
  if not condition then (
    incr failures;
    Printf.printf "FAIL %s\n%!" name)

let rec select_once fd seconds =
  match Unix.select [ fd ] [] [] seconds with
  | _ -> ()
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> select_once fd seconds

(* Waits for the job the way a select loop does: on its descriptor, never
   longer than its deadline. *)
let rec finish job =
  let now = Unix.gettimeofday () in
  match Background.step job ~now with
  | Some outcome -> outcome
  | None ->
      select_once (Background.fd job)
        (Float.max 0.0 (Background.deadline job -. now));
      finish job

let start ?(timeout = 10.0) f =
  match Background.start ~timeout ~now:(Unix.gettimeofday ()) f with
  | Ok job -> job
  | Error message -> failwith ("cannot start a job: " ^ message)

(* True when this process has no child left, running or waiting to be
   collected: every job was reaped. *)
let no_children () =
  match Unix.waitpid [ Unix.WNOHANG ] (-1) with
  | exception Unix.Unix_error (Unix.ECHILD, _, _) -> true
  | _ -> false

let contains text part =
  let text_length = String.length text and part_length = String.length part in
  let rec at index =
    index + part_length <= text_length
    && (String.sub text index part_length = part || at (index + 1))
  in
  at 0

let rec forever () = if Sys.opaque_identity true then forever () else ()

let test_result () =
  let job = start (fun () -> List.init 5 (fun index -> index * index)) in
  check "a result comes back" (finish job = Finished [ 0; 1; 4; 9; 16 ]);
  check "a finished job is reaped" (no_children ());
  check "a finished job answers the same outcome again"
    (Background.step job ~now:(Unix.gettimeofday ())
    = Some (Finished [ 0; 1; 4; 9; 16 ]))

let test_raise () =
  let job = start (fun () -> failwith "no such function") in
  (match finish job with
  | Failed message ->
      check "a raise carries its message" (contains message "no such function")
  | _ -> check "a raise is a failure" false);
  check "a failed job is reaped" (no_children ())

let test_timeout () =
  let started = Unix.gettimeofday () in
  let job = start ~timeout:0.3 forever in
  check "a job that never ends times out" (finish job = Timed_out);
  let elapsed = Unix.gettimeofday () -. started in
  check "the timeout is near its deadline" (elapsed >= 0.3 && elapsed < 5.0);
  check "a timed-out child is gone" (no_children ())

let test_cancel_running () =
  let job = start forever in
  check "a new job is running"
    (Background.step job ~now:(Unix.gettimeofday ()) = None);
  Background.cancel job;
  check "a cancelled child is gone" (no_children ());
  check "a cancelled job answers cancelled"
    (Background.step job ~now:(Unix.gettimeofday ()) = Some (Failed "cancelled"));
  Background.cancel job;
  check "a second cancel is harmless" (no_children ())

let test_cancel_finished () =
  let job = start (fun () -> "done") in
  check "the job finishes" (finish job = Finished "done");
  Background.cancel job;
  check "a cancel after the end keeps the outcome"
    (Background.step job ~now:(Unix.gettimeofday ()) = Some (Finished "done"))

let test_closure () =
  let job = start (fun () number -> number + 1) in
  (match finish job with
  | Failed message ->
      check "a closure names the reason" (contains message "functional value")
  | _ -> check "a closure result is a failure" false);
  check "the closure job is reaped" (no_children ())

let test_large () =
  let size = 1_000_000 in
  let job =
    start (fun () -> String.init size (fun index -> Char.chr (index mod 251)))
  in
  (match finish job with
  | Finished text ->
      check "a 1 MB result has its length" (String.length text = size);
      check "a 1 MB result has its bytes"
        (text = String.init size (fun index -> Char.chr (index mod 251)))
  | _ -> check "a 1 MB result comes back" false);
  check "the large job is reaped" (no_children ())

let test_signal () =
  let job =
    start ~timeout:5.0 (fun () ->
        Unix.kill (Unix.getpid ()) Sys.sigabrt;
        forever ())
  in
  (match finish job with
  | Failed message -> check "a signal is named" (contains message "SIGABRT")
  | _ -> check "a child killed by a signal is a failure" false);
  check "the signalled child is reaped" (no_children ())

(* The parent never steps this job, as if it had died: the child's own alarm
   must end it, five seconds after its deadline. *)
let test_alarm () =
  let job = start ~timeout:0.01 forever in
  select_once (Background.fd job) 30.0;
  (match Background.step job ~now:(Unix.gettimeofday ()) with
  | Some (Failed message) ->
      check "an orphan ends on its alarm" (contains message "SIGALRM")
  | _ -> check "an orphan ends on its own" false);
  check "the orphan is reaped" (no_children ())

let file_contents path =
  let channel = open_in_bin path in
  let contents = really_input_string channel (in_channel_length channel) in
  close_in channel;
  contents

(* The child writes to its standard output every way it can, and calls
   [exit], while the parent's standard output is a file and the parent has
   unflushed bytes in another channel. Neither may reach the file. *)
let test_quiet_child () =
  let output = Filename.temp_file "background" ".stdout" in
  let pending = Filename.temp_file "background" ".pending" in
  let pending_channel = open_out_bin pending in
  output_string pending_channel "parent";
  flush stdout;
  let saved = Unix.dup Unix.stdout in
  let file = Unix.openfile output [ Unix.O_WRONLY; Unix.O_TRUNC ] 0 in
  Unix.dup2 file Unix.stdout;
  Unix.close file;
  let print =
    start (fun () ->
        print_string "child";
        flush stdout;
        ignore (Unix.write_substring Unix.stdout "child" 0 5);
        prerr_string "child";
        "printed")
  in
  let printed = finish print in
  let leave =
    start (fun () ->
        print_string "child";
        exit 0)
  in
  let left = finish leave in
  Unix.dup2 saved Unix.stdout;
  Unix.close saved;
  check "a printing job still finishes" (printed = Finished "printed");
  check "a job that calls exit is a failure"
    (left = Failed "the job called exit instead of returning");
  check "the parent's standard output receives nothing from a child"
    (file_contents output = "");
  check "a child flushes none of the parent's channels"
    (file_contents pending = "");
  close_out pending_channel;
  check "the parent's channel is written once, by the parent"
    (file_contents pending = "parent");
  Sys.remove output;
  Sys.remove pending

let open_descriptors () = Array.length (Sys.readdir "/dev/fd")

let test_no_leaks () =
  let before = open_descriptors () in
  for index = 1 to 50 do
    match index mod 3 with
    | 0 ->
        let job = start forever in
        Background.cancel job
    | 1 -> ignore (finish (start (fun () -> index)))
    | _ -> ignore (finish (start (fun () -> failwith "boom")))
  done;
  check "fifty jobs leave no descriptor open" (open_descriptors () = before);
  check "fifty jobs leave no child" (no_children ())

let () =
  if not Background.supported then
    print_endline "background jobs are not supported here; nothing to test"
  else (
    test_result ();
    test_raise ();
    test_timeout ();
    test_cancel_running ();
    test_cancel_finished ();
    test_closure ();
    test_large ();
    test_signal ();
    test_alarm ();
    test_quiet_child ();
    test_no_leaks ();
    if !failures = 0 then print_endline "all background tests passed"
    else (
      Printf.printf "%d background test(s) failed\n" !failures;
      exit 1))
