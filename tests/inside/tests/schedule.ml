(* The scheduler from inside (lib/schedule.ml): what is due in a minute, and tasks that can't be started. (What Studio
   does with them is in tests/test_activity.mjs.) *)

module S = Lyn.Schedule

let at y mo d h mi = fst (Unix.mktime { tm_year = y - 1900; tm_mon = mo - 1; tm_mday = d; tm_hour = h; tm_min = mi; tm_sec = 30; tm_wday = 0; tm_yday = 0; tm_isdst = false })
let due cron t = match S.parse cron with Ok s -> S.due s (Unix.localtime t) | Error m -> raise (Test.Wrong m)

let alone f =
  let before = !S.tasks in
  S.tasks := [];
  Fun.protect ~finally:(fun () -> S.tasks := before) f

let until what f = let rec go n = if f () then () else if n = 0 then raise (Test.Wrong what) else (Thread.delay 0.01; go (n - 1)) in go 500

let () = Test.case "what is due: a day, a weekday, either of both; Sunday is 0 and 7" (fun () ->
  (* 2027-01-03 is a Sunday *)
  let sunday = at 2027 1 3 9 30 and monday = at 2027 1 4 9 30 in
  Test.same (List.map (fun c -> (due c sunday, due c monday)) [ "30 9 * * 0"; "30 9 * * 7"; "30 9 3 * *"; "30 9 3 * 1"; "30 9 5 * 1"; "30 9 5 * 2"; "31 9 * * *"; "30 9 * 2 *"; "*/15 8-10 * 1 1-5" ])
    [ (true, false); (true, false); (true, false); (true, true); (false, true); (false, false); (false, false); (false, false); (false, true) ])

let () = Test.case "a minute: each due task once, and the others when one can't be asked for" (fun () ->
  alone (fun () ->
      let ran = Hashtbl.create 4 and lock = Mutex.create () in
      let count k = Lyn.Ctx.locked lock (fun () -> Option.value ~default:0 (Hashtbl.find_opt ran k)) in
      let add name cron = S.add name cron (fun () -> Lyn.Ctx.locked lock (fun () -> Hashtbl.replace ran name (1 + Option.value ~default:0 (Hashtbl.find_opt ran name)))) in
      add "inside noon" "0 12 * * *"; add "inside one" "0 13 * * *"; add "inside wrong" "0 25 * * *"; add "inside too" "0 12 * * *";
      let noon = at 2027 1 4 12 0 in
      S.tick noon;
      S.tick (noon +. 10.) (* the server started again in the same minute *);
      until "both ran" (fun () -> count "inside noon" = 1 && count "inside too" = 1);
      Test.same (count "inside one", count "inside wrong") (0, 0);
      (* the first can't be asked for: its row is refused *)
      Lyn.Sql.batch "CREATE TRIGGER inside_no BEFORE UPDATE ON lyn_schedule WHEN NEW.name = 'inside noon' BEGIN SELECT RAISE(ABORT, 'the database says no'); END";
      Fun.protect ~finally:(fun () -> Lyn.Sql.batch "DROP TRIGGER inside_no") (fun () -> S.tick (at 2027 1 5 12 0));
      until "the other ran" (fun () -> count "inside too" = 2);
      Test.same (count "inside noon") 1;
      until "free" (fun () -> List.for_all (fun (t : S.task) -> not (Hashtbl.mem S.busy t.id)) !S.tasks)))

let () = Test.case "a task that still runs is left out" (fun () ->
  alone (fun () ->
      let ran = ref 0 in
      S.add "inside busy" "* * * * *" (fun () -> incr ran);
      let t = List.hd !S.tasks in
      Test.check "taken" (S.take t);
      S.run t;
      Test.same !ran 0;
      S.free t;
      S.run t;
      Test.same !ran 1))

let () = Test.case "Run now of a task that fails, with a database in memory" (fun () ->
  alone (fun () ->
      S.add "inside fails" "0 0 1 1 *" (fun () -> failwith "no tea");
      let x = S.run_now (List.hd !S.tasks) in
      Test.same (x.status, x.ms <> None, x.error) ("failed", true, Some "no tea")))

let () = Test.case "Run now when the app's folder is gone: failed, with the reason, and the task is free again" (fun () ->
  alone (fun () ->
      let here = Sys.getcwd () and dir = Filename.temp_file "lyn-gone" "" in
      Sys.remove dir;
      Unix.mkdir dir 0o700;
      S.add "inside gone" "0 0 1 1 *" ignore;
      Hashtbl.replace Lyn.Config.file "DATABASE" (Filename.concat here "app.sqlite");
      Fun.protect ~finally:(fun () -> Hashtbl.remove Lyn.Config.file "DATABASE"; Sys.chdir here; Lyn.Remote.remove dir) (fun () ->
          Sys.chdir dir;
          Unix.rmdir dir;
          let t = List.hd !S.tasks in
          (* the number that the next file gets: it stays the same when nothing is left open *)
          let next () = let fd = Unix.openfile "/dev/null" [ O_RDONLY ] 0 in Unix.close fd; fd in
          let before = next () in
          let x = S.run_now t in
          Test.check "nothing is left open" (next () = before);
          Test.same (x.status, x.ms, Option.map (fun m -> Test.contains m "No such file or directory") x.error) ("failed", None, Some true);
          Test.check "free" (S.take t);
          S.free t)))

let () = Test.case "how a process ended, in words" (fun () ->
  Test.same (List.map S.ended_itself [ WEXITED 0; WSIGNALED Sys.sigsegv; WSIGNALED Sys.sigkill; WSIGNALED Sys.sigabrt; WSIGNALED Sys.sigterm; WSTOPPED (-1000) ])
    (List.map (Printf.sprintf "The task ended its process (%s)") [ "exit code 0"; "it crashed"; "it was killed"; "it was aborted"; "signal " ^ string_of_int (abs Sys.sigterm); "signal 1000" ]))
