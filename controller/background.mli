(** One computation run in a child process, with a deadline.

    The server is a single thread waiting in [Unix.select] on its input, so
    a computation that takes seconds, or never ends, must not run in it. A
    job forks: the child runs the function and sends the result back over a
    pipe, and the parent reads that pipe a little at a time from its own
    loop. The parent can kill the job when its answer is no longer wanted,
    and a crash, a hang or a stray write in the child cannot reach the
    parent's state or its protocol stream. A library with global mutable
    state can run there too: only the child's copy of that state changes.

    In the child, the standard input, output and error are [/dev/null],
    because the parent's standard output carries the protocol and one stray
    byte corrupts it. The child leaves with [Unix._exit], so it never runs
    the parent's [at_exit] handlers nor flushes the parent's buffered
    channels, and a call to [exit] inside the function ends the child the
    same way.

    The child also sets an alarm five seconds after its deadline, rounded
    up to a whole second, with [SIGALRM] at its default action. A parent
    that dies never kills its child, and the alarm ends such an orphan on
    its own. The function must not set or clear that alarm.

    The result travels with [Marshal], without closures: a result that
    holds a function, or any value [Marshal] cannot write, is a
    {!Failed}.

    Nothing here reads a clock or waits: the caller passes the time, and
    [step] never blocks except for the moment it takes to collect a child
    that has already closed its end of the pipe. The parent's signal
    handlers are left alone. The one assumption about them is that
    [SIGCHLD] is not ignored, since an ignored [SIGCHLD] lets the system
    collect children before [Unix.waitpid] can see how they ended.

    Times are seconds from any fixed origin, in the unit
    [Unix.gettimeofday] returns. *)

type 'a t
(** A job whose result has type ['a]. It is running until {!step} returns
    [Some] or {!cancel} is called, and closed after that: its child is
    collected and its descriptor closed. *)

type 'a outcome =
  | Finished of 'a  (** The function returned this value. *)
  | Failed of string
      (** The function raised (the message is the exception), the child
          died on a signal or exited without a result, the result could not
          be written or read, or the job was cancelled. The message is meant
          for a log. *)
  | Timed_out  (** The deadline passed first, and the child was killed. *)

val supported : bool
(** Whether jobs can run here at all: false where [Unix.fork] does not
    exist, which is Windows. *)

val start : timeout:float -> now:float -> (unit -> 'a) -> ('a t, string) result
(** [start ~timeout ~now f] forks a child that runs [f ()], with a deadline
    [timeout] seconds after [now]. It returns at once. [Error] says why no
    job started: the platform has no [fork], or the pipe or the fork
    failed. *)

val fd : 'a t -> Unix.file_descr
(** The descriptor to wait on with [Unix.select]: it becomes readable when
    the child has sent part of its result or has ended. Once the job is
    closed the descriptor is closed too and its number may belong to
    another file, so the caller must stop selecting on it. *)

val deadline : 'a t -> float
(** The time after which {!step} kills the job. A caller that selects on
    {!fd} should wake by then. *)

val step : 'a t -> now:float -> 'a outcome option
(** [step t ~now] reads whatever the child has sent so far, without
    blocking, and says whether the job is over.

    - [None]: still running.
    - [Some] after the child closed its end of the pipe: the child is
      collected and its result decoded.
    - [Some Timed_out] when [now] has reached the deadline before that: the
      child is killed and collected.

    A result that arrives in full is kept even if [now] is already past the
    deadline. Once the job is closed, every later call returns the same
    outcome again; for a job closed by {!cancel} that is
    [Failed "cancelled"], unless it had finished before. *)

val cancel : 'a t -> unit
(** [cancel t] kills the child with [SIGKILL] if it is still running,
    collects it and closes the descriptor. It does nothing to a job that is
    already closed, so it is safe after {!step} returned [Some] and safe to
    call twice. *)
