(** [@schedule "0 3 * * *"]: minute, hour, day of the month, month, day of the week (0 and 7 are Sunday), in the
    server's time zone *)

type t = { minute : int -> bool; hour : int -> bool; day : int -> bool; month : int -> bool; weekday : int -> bool; any_day : bool; any_weekday : bool; fixed : bool }

let digits s = if String.for_all (fun c -> c >= '0' && c <= '9') s then int_of_string_opt s else None

let field what lo hi s : (int -> bool, string) result =
  let number n = match digits n with Some i when i >= lo && i <= hi -> i | _ -> failwith (Printf.sprintf "%s goes from %d to %d, not %S" what lo hi n) in
  let part p =
    let range, step =
      match String.split_on_char '/' p with
      | [ r ] -> (r, 1)
      | [ r; s ] -> (r, match digits s with Some i when i > 0 -> i | _ -> failwith (Printf.sprintf "%S isn't a step" s))
      | _ -> failwith (Printf.sprintf "%S isn't understood" p)
    in
    let a, b =
      if range = "*" then (lo, hi)
      else match String.split_on_char '-' range with
        | [ a ] -> let a = number a in (a, if step > 1 then hi else a)
        | [ a; b ] -> let a = number a and b = number b in if b < a then failwith (Printf.sprintf "%S goes backwards" range) else (a, b)
        | _ -> failwith (Printf.sprintf "%S isn't understood" range)
    in
    fun x -> x >= a && x <= b && (x - a) mod step = 0
  in
  match List.map part (String.split_on_char ',' s) with
  | l -> Ok (fun x -> List.exists (fun f -> f x) l)
  | exception Failure m -> Error m

let parse s : (t, string) result =
  match List.filter (( <> ) "") (String.split_on_char ' ' s) with
  | [ m; h; d; mo; w ] -> (
      match (field "The minute" 0 59 m, field "The hour" 0 23 h, field "The day" 1 31 d, field "The month" 1 12 mo, field "The weekday" 0 7 w) with
      | Ok minute, Ok hour, Ok day, Ok month, Ok wd -> Ok { minute; hour; day; month; weekday = (fun x -> wd x || (x = 0 && wd 7)); any_day = d.[0] = '*'; any_weekday = w.[0] = '*'; fixed = m.[0] <> '*' && h.[0] <> '*' }
      | Error e, _, _, _, _ | _, Error e, _, _, _ | _, _, Error e, _, _ | _, _, _, Error e, _ | _, _, _, _, Error e -> Error e)
  | _ -> Error "it has five parts: minute, hour, day, month, weekday"

(** As cron does it: with both a day and a weekday, either one is enough. One that begins with a * (also */2) isn't such a
    day: then both have to match. *)
let day_due t (tm : Unix.tm) =
  t.month (tm.tm_mon + 1) && (let d = t.day tm.tm_mday and w = t.weekday tm.tm_wday in if t.any_day || t.any_weekday then d && w else d || w)

let due t (tm : Unix.tm) = t.minute tm.tm_min && t.hour tm.tm_hour && day_due t tm

(** How far the clock of this computer is ahead of UTC at a time, in minutes *)
let ahead at =
  let l = Unix.localtime at and g = Unix.gmtime at in
  let day = match compare (l.tm_year, l.tm_yday) (g.tm_year, g.tm_yday) with 0 -> 0 | c -> if c > 0 then 1 else -1 in
  (1440 * day) + (60 * (l.tm_hour - g.tm_hour)) + l.tm_min - g.tm_min

(** Whether it runs in the minute of this time. As in cron, a task at a fixed hour and minute runs once also on the day the
    clocks change: not again in the hour that comes twice, and in the first minute after an hour that is left out. *)
let due_at t at =
  let wall = due t (Unix.localtime at) in
  let time minute = 60. *. float_of_int minute and minute = int_of_float at / 60 in
  let before = ahead (time (minute - 180)) in
  let by = ahead at - before in
  if by = 0 || not t.fixed then wall
  else
    (* the first minute of the new time: the clocks changed in these three hours *)
    let rec change old now = if now - old < 2 then now else let m = (old + now) / 2 in if ahead (time m) = before then change m now else change old m in
    let since = minute - change (minute - 180) minute in
    if by < 0 then wall && since >= -by else wall || (since = 0 && List.exists (fun left_out -> due t (Unix.gmtime (time (minute + before + left_out)))) (List.init by Fun.id))

(** The next minute after this time in which it runs, in Unix seconds; None when there is none in four years (31 February) *)
let next t from =
  let minute = 60. *. (Float.of_int (int_of_float from / 60) +. 1.) in
  let last = from +. (1461. *. 86400.) in
  let rec go at =
    if at > last then None
    else if due_at t at then Some at
    else
      let tm = Unix.localtime at in
      if not (day_due t tm) then
        (* midnight, or the first minute there is where the clocks change at that time *)
        go (Float.max (at +. 60.) (fst (Unix.mktime { tm with tm_mday = tm.tm_mday + 1; tm_hour = 0; tm_min = 0; tm_sec = 0 })))
      else if not (t.hour tm.tm_hour) then go (at +. (60. *. float_of_int (60 - tm.tm_min)))
      else go (at +. 60.)
  in
  go minute

(** at: when it runs, or why its schedule can't be read. id: its name; the second of that name is "name#2" *)
type task = { id : string; name : string; cron : string; at : (t, string) result; run : unit -> unit }

let tasks : task list ref = ref []

let add name cron run =
  let rec free n = let id = if n = 1 then name else Printf.sprintf "%s#%d" name n in if List.exists (fun t -> t.id = id) !tasks then free (n + 1) else id in
  let id = free 1 in
  let at = Result.map_error (fun e -> cron ^ ": " ^ e) (parse cron) in
  tasks := !tasks @ [ { id; name; cron; at; run } ]

(* ---- running one ---- *)

(** The tasks that run now, started by the scheduler or by Studio: none runs twice at once *)
let busy : (string, unit) Hashtbl.t = Hashtbl.create 8
let lock = Mutex.create ()

(** Whether the task is free, and then it is taken. A run that an earlier process of `lyno serve` started counts too. *)
let take t = Ctx.locked lock (fun () -> if Hashtbl.mem busy t.id || fst (Activity.runs () t.id) then false else (Hashtbl.replace busy t.id (); true))
let free t = Ctx.locked lock (fun () -> Hashtbl.remove busy t.id)

let ids () = List.map (fun t -> t.id) !tasks
let failed m = match Mask.message m with "" -> "The task failed" | m -> m

(** Runs it here and now, whether or not it is due: milliseconds, and what went wrong. No request, nobody signed in. *)
let run_here ?(started = ignore) t =
  let mark = Activity.run_started t.id in
  started ();
  let t0 = Unix.gettimeofday () in
  let error =
    match Sql.without_leftovers (fun () -> Ctx.run (fun _ -> t.run ())) with
    | (), false -> None
    | (), true -> Log.error "schedule %s: it left a transaction open: what it wrote in it was rolled back" t.name; Some "It left a transaction open: what it wrote in it was rolled back"
    | exception e -> Fail.say ("schedule " ^ t.name) e; Some (failed (Mask.text_of e))
  in
  let ms = (Unix.gettimeofday () -. t0) *. 1000. in
  Activity.run_ended mark ~tasks:(ids ()) ~ms error;
  (ms, error)

let run t =
  if not (take t) then Log.warn "%s is still running: this time is left out" t.name
  else Fun.protect ~finally:(fun () -> free t) (fun () -> ignore (run_here t))

(* ---- the scheduler ---- *)

let ready = ref false

(** Once a minute, also when the server starts again in the same one *)
let claim t minute =
  if not !ready then (Sql.batch "CREATE TABLE IF NOT EXISTS lyn_schedule (name TEXT PRIMARY KEY, minute INTEGER NOT NULL)"; ready := true);
  Sql.run "INSERT INTO lyn_schedule VALUES (?, ?) ON CONFLICT (name) DO UPDATE SET minute = excluded.minute WHERE minute < excluded.minute" [ `Text t.id; `Int minute ] > 0

(** It didn't even start *)
let not_run t m =
  Log.error "schedule %s: %s" t.name m;
  Activity.run_ended (Activity.run_started t.id) ~tasks:(ids ()) ~ms:0. (Some (failed m))

(** Starts what is due in this minute. One that can't be asked for (the database is down) has failed; the others run. *)
let tick at =
  List.iter
    (fun t ->
      match t.at with
      | Ok s when due_at s at -> (
          match claim t (int_of_float at / 60) with
          | true -> ignore (Thread.create run t)
          | false -> ()
          | exception e -> not_run t (Mask.text_of e))
      | _ -> ())
    !tasks

let start () =
  if !tasks <> [] then (
    List.iter (fun t -> match t.at with Error m -> not_run t m | Ok _ -> ()) !tasks;
    ignore
      (Thread.create
         (fun () ->
           while true do
             let t = Unix.gettimeofday () in
             (try tick t with e -> Log.error "schedule: %s" (Printexc.to_string e));
             Thread.delay (Float.max 0.5 ((float_of_int ((int_of_float t / 60) + 1) *. 60.) -. Unix.gettimeofday ()))
           done)
         ()))

(* ---- Studio's Run now ---- *)

type ended = { status : string; ms : float option; error : string option }

let still = "Not run: it is still running"

(** This program, wherever it was started from *)
let exe = if Filename.is_relative Sys.executable_name then Filename.concat (Sys.getcwd ()) Sys.executable_name else Sys.executable_name

external spawn : string array -> string array -> string -> Unix.file_descr * Unix.file_descr * Unix.file_descr -> int * int * int -> int = "lyn_spawn"

let ended_itself = function
  | Unix.WEXITED n -> Printf.sprintf "The task ended its process (exit code %d)" n
  | WSIGNALED n | WSTOPPED n -> Printf.sprintf "The task ended its process (%s)" (if n = Sys.sigsegv then "it crashed" else if n = Sys.sigkill then "it was killed" else if n = Sys.sigabrt then "it was aborted" else "signal " ^ string_of_int (abs n))

(** Runs it in a process of its own (it may end its process, or crash), told by its environment which task it is for:
    this program with the same settings and folder. Its output goes where the server's output goes, not to its errors:
    `lyno serve` reads those until the last program that has them is gone. *)
let in_a_process t =
  let folder = Sys.getcwd () and dropped = [ Task_process.variable; "LYN_ROOT"; "LYN_RENDER"; "APP_KEY" ] in
  let env = List.filter (fun s -> not (List.exists (fun k -> String.starts_with ~prefix:(k ^ "=") s) dropped)) (Array.to_list (Unix.environment ())) in
  (* (the key: links that the task signs are for this server) *)
  let env = Array.of_list (env @ [ Task_process.variable ^ "=" ^ t.id; "LYN_ROOT=" ^ folder; "APP_KEY=" ^ Config.key () ]) in
  let r, w = Unix.pipe ~cloexec:true () in
  match Fun.protect ~finally:(fun () -> Unix.close w) (fun () -> spawn [| exe |] env folder (w, Unix.stdout, Unix.stdout) (0, 0, 0)) with
  | exception e -> Unix.close r; raise e
  | pid ->
      let t0 = Unix.gettimeofday () in
      let started = ref false and result = ref None in
      let line s =
        match Json.parse s with
        | Ok j -> (
            match (Json.get j "live", Json.get j "status") with
            | Some (Str c), _ -> Live.send c
            | _, Some (Str "started") -> started := true
            | _, Some (Str status) -> result := Some { status; ms = Some (Json.get_float j "ms"); error = Option.bind (Json.get j "error") Json.as_string }
            | _ -> ())
        | Error _ -> ()
      in
      let buf = Buffer.create 256 and chunk = Bytes.create 4096 in
      let lines () =
        let l = String.split_on_char '\n' (Buffer.contents buf) in
        Buffer.clear buf;
        List.iteri (fun i s -> if i = List.length l - 1 then Buffer.add_string buf s else line s) l
      in
      (* until it has said how the task went, or is gone: a program it started may still hold the pipe *)
      let rec listen gone =
        if !result <> None then None
        else
          match Unix.select [ r ] [] [] (if gone <> None then 0. else 0.05) with
          | [], _, _ -> if gone <> None then gone else listen (match Unix.waitpid [ WNOHANG ] pid with 0, _ -> None | _, st -> Some st)
          | _ -> (
              match Unix.read r chunk 0 4096 with
              | 0 -> if gone <> None then gone else Some (snd (Unix.waitpid [] pid))
              | n -> Buffer.add_subbytes buf chunk 0 n; lines (); listen gone)
          | exception Unix.Unix_error (EINTR, _, _) -> listen gone
      in
      let gone = listen None in
      match (!result, gone) with
      | Some x, _ ->
          (* what it still says goes on to the pages; it may take its time to end *)
          ignore (Thread.create (fun () -> (try ignore (while !started do match Unix.read r chunk 0 4096 with 0 -> started := false | n -> Buffer.add_subbytes buf chunk 0 n; lines () done) with _ -> ()); Unix.close r; try ignore (Unix.waitpid [] pid) with Unix.Unix_error _ -> ()) ());
          x
      | None, st ->
          Unix.close r;
          let m = match Option.get st with WEXITED 127 when not !started -> exe ^ " can't be started" | st -> ended_itself st in
          Log.error "schedule %s: %s" t.name m;
          let ms = (Unix.gettimeofday () -. t0) *. 1000. in
          (* one that didn't come to its task left no mark *)
          if not !started then Activity.run_ended (Activity.run_started t.id) ~tasks:(ids ()) ~ms (Some m);
          { status = "failed"; ms = Some ms; error = Some m }

(** Runs the task once, now. Its result, or "running" when it takes longer than [wait] seconds: it goes on then. *)
let run_now ?(wait = 30.) t =
  if not (take t) then { status = "skipped"; ms = None; error = Some still }
  else
    let answer = ref None in
    let work () =
      let x =
        match
          (* a database in memory is this process's only *)
          if Sql.path () = ":memory:" then (let ms, error = run_here t in { status = (if error = None then "ran" else "failed"); ms = Some ms; error }) else in_a_process t
        with
        | x -> x
        | exception e -> { status = "failed"; ms = None; error = Some (failed (Mask.text_of e)) }
      in
      free t;
      Ctx.locked lock (fun () -> answer := Some x)
    in
    (match Thread.create work () with _ -> () | exception e -> free t; raise e);
    let until = Unix.gettimeofday () +. wait in
    let rec look () =
      match Ctx.locked lock (fun () -> !answer) with
      | Some x -> x
      | None when Unix.gettimeofday () > until -> { status = "running"; ms = None; error = None }
      | None -> Thread.delay 0.01; look ()
    in
    look ()

(** In the process that was started for one task: runs it, says how it went, and ends *)
let main id =
  match List.find_opt (fun t -> t.id = id) !tasks with
  | None -> prerr_endline ("lyno: there is no scheduled task " ^ id); exit 1
  | Some t ->
      let ms, error = run_here ~started:(fun () -> Task_process.tell (Obj [ ("status", Str "started") ])) t in
      Task_process.tell (Obj [ ("status", Str (if error = None then "ran" else "failed")); ("ms", Float ms); ("error", match error with Some m -> Str m | None -> Null) ]);
      exit 0

(* ---- what Studio lists ---- *)

let json () : Json.t =
  let now = Unix.gettimeofday () and runs = Activity.runs () in
  Arr
    (List.map
       (fun t ->
         let marked, last = runs t.id in
         let here = Ctx.locked lock (fun () -> Hashtbl.mem busy t.id) in
         Json.Obj
           [ ("id", Str t.id); ("name", Str t.name); ("description", Null); ("expression", Str t.cron); ("timezone", Null);
             ("problem", match t.at with Error m -> Str (Mask.message m) | Ok _ -> Null);
             ("nextRun", match t.at with Ok s -> (match next s now with Some at -> Json.int (int_of_float at) | None -> Null) | Error _ -> Null);
             ("running", Bool (here || marked)); ("lastRun", last) ])
       !tasks)
