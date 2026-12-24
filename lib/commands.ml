(** What `lyno schedule:list`, `schedule:run` and `queue:work` ask the app's own program for: it is started with LYN_COMMAND,
    since only it has the app's tasks and jobs. Each gives the program's exit code. *)

let schedule_list () =
  List.iter (fun (t : Schedule.task) -> Printf.printf "  %-32s %s%s\n" t.id t.cron (match t.at with Ok _ -> "" | Error _ -> "   (isn't a time: it doesn't run)")) !Schedule.tasks;
  if !Schedule.tasks = [] then print_endline "No scheduled tasks";
  0

(** Those that are due in this minute, one after the other. One that the running app has started already isn't run twice. *)
let schedule_run () =
  let now = Unix.gettimeofday () in
  let due = List.filter (fun (t : Schedule.task) -> match t.at with Ok s -> Schedule.due_at s now && Schedule.claim t (int_of_float now / 60) | Error _ -> false) !Schedule.tasks in
  let failed =
    List.filter
      (fun (t : Schedule.task) ->
        let _, error = Schedule.run_here t in
        Printf.printf "%s %s\n%!" (if error = None then "ran   " else "failed") t.id;
        error <> None)
      due in
  if due = [] then print_endline (if !Schedule.tasks = [] then "No scheduled tasks" else "Nothing is due in this minute");
  if failed = [] then 0 else 1

let queue_work ~once () =
  if Sql.path () = ":memory:" then failwith "This app keeps its database in memory, so no other program can see its jobs";
  if once then (let n = Queue.work () in Printf.printf "%s\n" (if n = 0 then "No jobs are due" else if n = 1 then "1 job done" else Printf.sprintf "%d jobs done" n); 0)
  else (
    print_endline "Doing the jobs. Ctrl+C ends it";
    flush stdout;
    Queue.start ();
    let rec wait () = Thread.delay 3600.; wait () in
    wait ())

let main name =
  let stop _ = exit 0 in
  Sys.set_signal Sys.sigpipe Signal_ignore;
  Sys.set_signal Sys.sigterm (Signal_handle stop);
  Sys.set_signal Sys.sigint (Signal_handle stop);
  match name with
  | "schedule:list" -> schedule_list ()
  | "schedule:run" -> schedule_run ()
  | "queue:work --once" -> queue_work ~once:true ()
  | "queue:work" -> queue_work ~once:false ()
  | _ -> failwith ("LYN_COMMAND names no command: " ^ name)
