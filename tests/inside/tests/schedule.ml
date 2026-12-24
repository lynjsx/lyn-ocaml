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

let () = Test.case "a day and a weekday of which one begins with a *: both have to match; and steps are digits" (fun () ->
  (* the 3rd is a Sunday, the 5th a Tuesday, the 10th the next Sunday *)
  let days = List.map (fun d -> at 2027 1 d 9 30) [ 3; 5; 10 ] in
  Test.same (List.map (fun c -> List.map (due c) days) [ "30 9 */2 * 0"; "30 9 1-31/2 * 0"; "30 9 3 * */2"; "30 9 *,3 * 2" ])
    [ [ true; false; false ]; [ true; true; true ]; [ true; false; false ]; [ false; true; false ] ];
  Test.same (List.filter (fun step -> Result.is_ok (S.parse ("*/" ^ step ^ " * * * *"))) [ "5"; "05"; "0"; "+5"; "0x5"; "1_0"; "-5"; ""; "5/5"; "99999999999999999999" ]) [ "5"; "05" ])

let () = Test.case "when the clocks change, a task at a fixed time runs once that day, and never twice" (fun () ->
  let zone = Option.value ~default:":/etc/localtime" (Sys.getenv_opt "TZ") in
  (* in: the first night that a cron runs, and the time that is shown for it *)
  let night y mo d cron =
    let t = match S.parse cron with Ok t -> t | Error m -> raise (Test.Wrong m) in
    let midnight = at y mo d 0 0 -. 30. in
    let time at = let tm = Unix.localtime at in Printf.sprintf "%d:%02d" tm.tm_hour tm.tm_min in
    let ran = List.filter (S.due_at t) (List.init 301 (fun i -> midnight +. 7. +. (60. *. float_of_int i))) in
    let next = match S.next t (midnight -. 1.) with Some n -> time n | None -> "never" in
    String.concat " " (List.map time ran) ^ ", next " ^ next
  in
  let same got want = Test.same_text (String.concat "; " got) (String.concat "; " want) in
  Fun.protect ~finally:(fun () -> Unix.putenv "TZ" zone) (fun () ->
      Unix.putenv "TZ" "CET-1CEST,M3.5.0,M10.5.0/3";
      (* 1:59 and then 3:00 *)
      same (List.map (night 2026 3 29) [ "30 2 * * *"; "0 2 * * *"; "0,30 1-3 * * *"; "30 1 * * *"; "30 2 * * 1"; "30 * * * *"; "*/30 2 * * *" ])
        [ "3:00, next 3:00"; "3:00, next 3:00"; "1:00 1:30 3:00 3:30, next 1:00"; "1:30, next 1:30"; ", next 2:30"; "0:30 1:30 3:30 4:30 5:30, next 0:30"; ", next 2:00" ];
      (* 2:59 and then 2:00 *)
      same (List.map (night 2026 10 25) [ "30 2 * * *"; "0,59 2 * * *"; "0 3 * * *"; "30 * * * *"; "*/30 2 * * *" ])
        [ "2:30, next 2:30"; "2:00 2:59, next 2:00"; "3:00, next 3:00"; "0:30 1:30 2:30 2:30 3:30, next 0:30"; "2:00 2:30 2:00 2:30, next 2:00" ];
      let second = at 2026 10 25 1 0 +. (2. *. 3600.) -. 30. in
      Test.same (Option.map (fun t -> (t -. second) /. 3600.) (S.next (Result.get_ok (S.parse "30 2 * * *")) second)) (Some 24.5);
      (* and the scheduler itself *)
      alone (fun () ->
          let ran = ref 0 in
          S.add "inside late" "30 2 * * *" (fun () -> incr ran);
          S.tick (at 2026 3 29 3 0);
          until "it ran at 3:00" (fun () -> !ran = 1);
          until "it ended" (fun () -> not (Hashtbl.mem S.busy "inside late")));
      (* half an hour, at midnight: 23:59 and then 0:30; west of UTC *)
      Unix.putenv "TZ" "XST3:30XDT3,M9.1.0/0,M4.1.0/0";
      same (List.map (night 2026 9 6) [ "15 0 * * *"; "45 0 * * *"; "0 0 * * *" ]) [ "0:30, next 0:30"; "0:45, next 0:45"; "0:30, next 0:30" ]))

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

let () = Test.case "a run that shows as ended has given the task back: the next one begins at once" (fun () ->
  alone (fun () ->
      S.add "inside again" "0 12 * * *" ignore;
      let t = List.hd !S.tasks in
      Test.same (List.sort_uniq compare (List.init 200 (fun _ -> (S.run_now t).status))) [ "ran" ];
      (* the scheduler's own *)
      let running () = match S.json () with Arr [ j ] -> Json.get j "running" = Some (Bool true) | _ -> raise (Test.Wrong "one task") in
      for day = 1 to 20 do
        S.tick (at 2028 1 day 12 0);
        until "it ended" (fun () -> not (running ()));
        Test.same (S.run_now t).status "ran"
      done))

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
