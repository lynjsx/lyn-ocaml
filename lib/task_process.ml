(** Studio's Run now gives a scheduled task a process of its own: this program again, with LYN_RUN_TASK naming the task.
    Such a process has no input. What it has to tell (events, how the task ended) goes through a pipe that it is given in
    the input's place, one JSON text a line. This is its side, which has to come before the app's own code. *)

(** The task this process is for, and the pipe *)
let task : (string * Unix.file_descr) option ref = ref None

let variable = "LYN_RUN_TASK"

(** At the start: neither the variable nor the pipe is left for a program that the task starts *)
let start () =
  match Sys.getenv_opt variable with
  | None | Some "" -> ()
  | Some id ->
      Unix.putenv variable "";
      Sys.set_signal Sys.sigpipe Signal_ignore (* a server that is gone doesn't end the task *);
      let pipe = Unix.dup ~cloexec:true Unix.stdin in
      let null = Unix.openfile "/dev/null" [ O_RDONLY ] 0 in
      Unix.dup2 ~cloexec:false null Unix.stdin;
      if null <> Unix.stdin then Unix.close null;
      task := Some (id, pipe)

let lock = Mutex.create ()

(** Tells the server something; whether it is still there doesn't matter to the task *)
let tell (j : Json.t) =
  match !task with
  | None -> ()
  | Some (_, pipe) ->
      let s = Json.to_string j ^ "\n" in
      let rec all i = if i < String.length s then all (i + Unix.write_substring pipe s i (String.length s - i)) in
      Mutex.lock lock;
      (try all 0 with Unix.Unix_error _ -> ());
      Mutex.unlock lock
