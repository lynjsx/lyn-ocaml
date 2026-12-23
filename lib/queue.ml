(** Work for later, kept in the database: Queue.push (welcome_job user_id). Pushed inside a transaction, it is there
    when the transaction is saved, and not otherwise. *)

type job = { name : string; args : Json.t list }
type def = { queue : string; tries : int; run : Json.t list -> unit }

let defs : (string, def) Hashtbl.t = Hashtbl.create 16
let register name ~queue ~tries run = Hashtbl.replace defs name { queue; tries; run }

let ready = ref false
let tables () =
  if not !ready then (
    Sql.batch
      "CREATE TABLE IF NOT EXISTS lyn_jobs (id INTEGER PRIMARY KEY AUTOINCREMENT, name TEXT NOT NULL, queue TEXT NOT NULL, args TEXT NOT NULL, status TEXT NOT NULL, tries INTEGER NOT NULL, due REAL NOT NULL, error TEXT NOT NULL, created INTEGER NOT NULL, progress INTEGER NOT NULL DEFAULT 0, note TEXT NOT NULL DEFAULT '');
       CREATE INDEX IF NOT EXISTS lyn_jobs_due ON lyn_jobs (status, due)";
    ready := true)

(** Puts a job in its queue: its number. after: seconds from now *)
let push ?(after = 0.) (j : job) =
  let d = match Hashtbl.find_opt defs j.name with Some d -> d | None -> failwith ("There is no job " ^ j.name) in
  tables ();
  Sql.insert "INSERT INTO lyn_jobs (name, queue, args, status, tries, due, error, created) VALUES (?, ?, ?, 'waiting', 0, ?, '', ?)"
    [ `Text j.name; `Text d.queue; `Text (Json.to_string (Arr j.args)); `Float (Unix.gettimeofday () +. after); `Int (int_of_float (Unix.time ())) ]

type entry = { id : int; job : string; status : string; tried : int; error : string; progress : int; note : string }

let entry r = { id = Sql.int r "id"; job = Sql.text r "name"; status = Sql.text r "status"; tried = Sql.int r "tries"; error = Sql.text r "error"; progress = Sql.int r "progress"; note = Sql.text r "note" }
let find id = tables (); Sql.one "SELECT * FROM lyn_jobs WHERE id = ?" [ `Int id ] entry
let recent n = tables (); Sql.all "SELECT * FROM lyn_jobs ORDER BY id DESC LIMIT ?" [ `Int n ] entry

module Running = Ctx.Slot (struct type t = int let name = "job" end)

(** The number of the job that is running *)
let current () = Option.value ~default:0 (Running.get ())

(** Says in a job how far it is, from 0 to 100, and what it does: who shows the job reads it with Queue.find *)
let progress percent note = ignore (Sql.run "UPDATE lyn_jobs SET progress = ?, note = ? WHERE id = ?" [ `Int (max 0 (min 100 percent)); `Text note; `Int (current ()) ])

(** Takes the next job that is due and runs it. False when there is none. queues: only from those *)
let work_one ?(queues = []) () =
  tables ();
  let only = if queues = [] then "" else " AND queue IN (" ^ String.concat ", " (List.map (fun _ -> "?") queues) ^ ")" in
  let next =
    Sql.transaction (fun () ->
        match Sql.one ("SELECT * FROM lyn_jobs WHERE status = 'waiting' AND due <= ?" ^ only ^ " ORDER BY due, id LIMIT 1") (`Float (Unix.gettimeofday ()) :: List.map (fun q -> `Text q) queues) (fun r -> (entry r, Sql.text r "args")) with
        | Some (e, args) -> ignore (Sql.run "UPDATE lyn_jobs SET status = 'running', tries = tries + 1 WHERE id = ?" [ `Int e.id ]); Some (e, args)
        | None -> None)
  in
  match next with
  | None -> false
  | Some (e, args) ->
      let tries = e.tried + 1 in
      (match
         let d = match Hashtbl.find_opt defs e.job with Some d -> d | None -> failwith "This job isn't in the app any more" in
         let args = match Json.parse args with Ok (Arr l) -> l | _ -> failwith "Its values can't be read" in
         if snd (Sql.without_leftovers (fun () -> Ctx.run (fun _ -> Running.set e.id; d.run args))) then failwith "It left a transaction open: what it wrote in it was rolled back"
       with
      | () -> ignore (Sql.run "UPDATE lyn_jobs SET status = 'done', error = '', progress = 100, due = ? WHERE id = ?" [ `Float (Unix.gettimeofday ()); `Int e.id ])
      | exception x ->
          let m = match x with Fail.Refused m | Codec.Wrong m | Failure m -> m | x -> Printexc.to_string x in
          let most = match Hashtbl.find_opt defs e.job with Some d -> d.tries | None -> 0 in
          Log.error "job %s (%d), try %d of %d: %s" e.job e.id tries most m;
          if tries >= most then ignore (Sql.run "UPDATE lyn_jobs SET status = 'failed', error = ?, due = ? WHERE id = ?" [ `Text m; `Float (Unix.gettimeofday ()); `Int e.id ])
          else
            (* 10 s, 20 s, 40 s ... *)
            let wait = 10. *. (2. ** float_of_int (tries - 1)) in
            ignore (Sql.run "UPDATE lyn_jobs SET status = 'waiting', error = ?, due = ? WHERE id = ?" [ `Text m; `Float (Unix.gettimeofday () +. wait); `Int e.id ]));
      true

(** Every job that is due now: for tests *)
let work () = let n = ref 0 in while work_one () do incr n done; !n

(* ---- for Studio ---- *)

let now () = Unix.gettimeofday ()

(** Whether there was ever a job. What follows only reads, and is asked for only then: reading makes no table. *)
let there () = Sql.has_table "lyn_jobs"

(** A message as Studio may show it, whole; None for an empty one *)
let shown r column : Json.t = match Sql.text r column with "" -> Null | e -> Str (Mask.secrets e)

(** How many wait (due now), are delayed, are running and have failed, and how many wait in each queue *)
let stats () : Json.t =
  let n sql args = Sql.count sql args in
  let t = `Float (now ()) in
  Obj
    [ ("pending", Json.int (n "SELECT count(*) FROM lyn_jobs WHERE status = 'waiting' AND due <= ?" [ t ]));
      ("delayed", Json.int (n "SELECT count(*) FROM lyn_jobs WHERE status = 'waiting' AND due > ?" [ t ]));
      ("reserved", Json.int (n "SELECT count(*) FROM lyn_jobs WHERE status = 'running'" []));
      ("failed", Json.int (n "SELECT count(*) FROM lyn_jobs WHERE status = 'failed'" []));
      ("queues", Obj (Sql.all "SELECT queue, count(*) AS n FROM lyn_jobs WHERE status IN ('waiting', 'running') GROUP BY queue ORDER BY queue" [] (fun r -> (Sql.text r "queue", Json.int (Sql.int r "n"))))) ]

let payload r = match Json.parse (Sql.text r "args") with Ok j -> j | Error _ -> Json.Str (Sql.text r "args")
(* times are Unix seconds, as numbers; iso for people *)
let secs f = Json.int (int_of_float f)
let iso t = let tm = Unix.gmtime t in Printf.sprintf "%04d-%02d-%02d %02d:%02d:%02d" (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday tm.tm_hour tm.tm_min tm.tm_sec
let most_tries name = match Hashtbl.find_opt defs name with Some d -> d.tries | None -> 0

(** The jobs that wait or run *)
let waiting n : Json.t =
  Arr
    (Sql.all "SELECT * FROM lyn_jobs WHERE status IN ('waiting', 'running') ORDER BY due, id LIMIT ?" [ `Int n ] (fun r ->
         let running = Sql.text r "status" = "running" in
         Json.Obj
           [ ("id", Json.int (Sql.int r "id")); ("queue", Str (Sql.text r "queue")); ("name", Str (Sql.text r "name")); ("payload", payload r); ("attempts", Json.int (Sql.int r "tries"));
             ("maxAttempts", Json.int (most_tries (Sql.text r "name"))); ("priority", Json.int 0); ("availableAt", secs (Sql.float r "due"));
             ("reservedAt", if running then secs (Sql.float r "due") else Null); ("reservedBy", if running then Str (Printf.sprintf "pid %d" (Unix.getpid ())) else Null);
             ("uniqueKey", Null); ("lastError", shown r "error"); ("createdAt", Json.int (Sql.int r "created")) ]))

let failed n : Json.t =
  Arr
    (Sql.all "SELECT * FROM lyn_jobs WHERE status = 'failed' ORDER BY due DESC, id DESC LIMIT ?" [ `Int n ] (fun r ->
         Json.Obj
           [ ("id", Json.int (Sql.int r "id")); ("queue", Str (Sql.text r "queue")); ("name", Str (Sql.text r "name")); ("payload", Str (Sql.text r "args"));
             ("exception_class", Str "Failure"); ("error_message", Str (Mask.secrets (Sql.text r "error"))); ("attempts", Json.int (Sql.int r "tries"));
             ("trace", Null); ("failed_at", secs (Sql.float r "due")) ]))

let progresses n : Json.t =
  Arr
    (Sql.all "SELECT * FROM lyn_jobs WHERE progress > 0 OR note <> '' ORDER BY id DESC LIMIT ?" [ `Int n ] (fun r ->
         let status = match Sql.text r "status" with "waiting" -> "pending" | "running" -> "running" | "done" -> "completed" | s -> s in
         Json.Obj
           [ ("jobId", Json.int (Sql.int r "id")); ("queue", Str (Sql.text r "queue")); ("name", Str (Sql.text r "name")); ("status", Str status); ("progress", Json.int (Sql.int r "progress"));
             ("message", Str (Mask.secrets (Sql.text r "note"))); ("error", shown r "error"); ("result", Null); ("updatedAt", secs (Sql.float r "due")) ]))

(** Runs up to most jobs that are due now, from those queues: how many ran *)
let work_some ?(queues = []) most = let n = ref 0 in while !n < most && work_one ~queues () do incr n done; !n

let retry_all () = tables (); Sql.run "UPDATE lyn_jobs SET status = 'waiting', tries = 0, due = ? WHERE status = 'failed'" [ `Float (now ()) ]

(** Forgets a failed job *)
let forget id = tables (); Sql.run "DELETE FROM lyn_jobs WHERE id = ? AND status = 'failed'" [ `Int id ] > 0

let forget_failed () = tables (); Sql.run "DELETE FROM lyn_jobs WHERE status = 'failed'" []

let retry id = tables (); Sql.run "UPDATE lyn_jobs SET status = 'waiting', tries = 0, due = ? WHERE id = ? AND status = 'failed'" [ `Float (Unix.gettimeofday ()); `Int id ] > 0

(** The same by the id as a text, as Studio has it: "7x" or "0x7" isn't 7 *)
let retry_id id = tables (); Sql.run "UPDATE lyn_jobs SET status = 'waiting', tries = 0, due = ? WHERE CAST(id AS TEXT) = ? AND status = 'failed'" [ `Float (Unix.gettimeofday ()); `Text id ] > 0
let forget_id id = tables (); Sql.run "DELETE FROM lyn_jobs WHERE CAST(id AS TEXT) = ? AND status = 'failed'" [ `Text id ] > 0

let start () =
  let prepare () =
    tables ();
    (* those a stop cut off are tried again *)
    ignore (Sql.run "UPDATE lyn_jobs SET status = 'waiting' WHERE status = 'running'" []);
    ignore (Sql.run "DELETE FROM lyn_jobs WHERE status = 'done' AND created < ?" [ `Int (int_of_float (Unix.time ()) - (7 * 86400)) ])
  in
  let workers () =
    for _ = 1 to Config.int ~default:1 "QUEUE_WORKERS" do
      ignore
        (Thread.create
           (fun () ->
             while true do
               (match work_one () with true -> () | false -> Thread.delay 0.3 | exception e -> Log.error "queue: %s" (Printexc.to_string e); Thread.delay 2.)
             done)
           ())
    done
  in
  let failed e = Log.error "queue: %s" (match e with Failure m -> m | e -> Printexc.to_string e) in
  if Hashtbl.length defs > 0 then
    match prepare () with
    | () -> workers ()
    | exception e ->
        (* a database that can't be read yet doesn't stop the app: its other pages are served, and this is tried again *)
        failed e;
        let rec again () = Thread.delay 2.; match prepare () with () -> workers () | exception _ -> again () in
        ignore (Thread.create again ())
