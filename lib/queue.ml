(** Work for later, kept in the database: Queue.push (welcome_job user_id). Pushed inside a transaction, it is there
    when the transaction is saved, and not otherwise. *)

type job = { name : string; args : Json.t list }
type def = { queue : string; tries : int; run : Json.t list -> unit }

let defs : (string, def) Hashtbl.t = Hashtbl.create 16
let register name ~queue ~tries run = Hashtbl.replace defs name { queue; tries; run }

(** error is what a page may read of a job that failed, reason what went wrong (for Studio); owner is the program that runs it *)
let columns = [ ("reason", "TEXT NOT NULL DEFAULT ''"); ("owner", "INTEGER NOT NULL DEFAULT 0") ]

let job_failed = "The job failed"

(* The table of a version before gets the new columns. What its error says wasn't written for visitors. *)
let bring_up_to_date () =
  let missing () = let there = Sql.column_names "lyn_jobs" in List.filter (fun (c, _) -> not (List.mem c there)) columns in
  if Sql.has_table "lyn_jobs" && missing () <> [] then
    Sql.transaction (fun () ->
        let l = missing () in
        List.iter (fun (c, t) -> Sql.batch (Printf.sprintf "ALTER TABLE lyn_jobs ADD COLUMN %s %s" c t)) l;
        if List.mem_assoc "reason" l then ignore (Sql.run "UPDATE lyn_jobs SET reason = error, error = ? WHERE error <> ''" [ `Text job_failed ]))

let ready = ref false
let tables () =
  if not !ready then bring_up_to_date ();
  Sql.ensure ready
    "CREATE TABLE IF NOT EXISTS lyn_jobs (id INTEGER PRIMARY KEY AUTOINCREMENT, name TEXT NOT NULL, queue TEXT NOT NULL, args TEXT NOT NULL, status TEXT NOT NULL, tries INTEGER NOT NULL, due REAL NOT NULL, error TEXT NOT NULL, created INTEGER NOT NULL, progress INTEGER NOT NULL DEFAULT 0, note TEXT NOT NULL DEFAULT '', reason TEXT NOT NULL DEFAULT '', owner INTEGER NOT NULL DEFAULT 0);
     CREATE INDEX IF NOT EXISTS lyn_jobs_due ON lyn_jobs (status, due)"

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

(* ---- which programs run jobs ---- *)

(** This program's number, and the file in which it keeps the byte of that number locked as long as it lives. So another
    one that starts knows which jobs a stop cut off, and which are running (a new version that starts before the old one
    has ended). The system lets go of the lock however a program ends, and no other gets its number by accident. *)
let me : (int * Unix.file_descr option * string) option ref = ref None
let me_lock = Mutex.create ()

let lock_at fd n command = ignore (Unix.lseek fd n SEEK_SET); Unix.lockf fd command 1

(* (the numbers begin at 1: a job of an older version has 0) *)
let identity () =
  let p = Sql.path () in
  match !me with
  | Some (n, fd, for_) when for_ = p -> (n, fd)
  | _ ->
      let n = 1 + (int_of_string ("0x" ^ Crypto.random_hex 4) land 0x3FFFFFFF) in
      let fd =
        if p = ":memory:" then None
        else match Unix.openfile (p ^ "-jobs") [ O_RDWR; O_CREAT; O_CLOEXEC ] 0o640 with
          | fd -> ( match lock_at fd n F_TLOCK with () -> Some fd | exception Unix.Unix_error _ -> Unix.close fd; None)
          | exception Unix.Unix_error _ -> None
      in
      me := Some (n, fd, p);
      (n, fd)

let my_number () = Ctx.locked me_lock (fun () -> fst (identity ()))

(* (a system without such locks: as before, whoever starts takes what runs for cut off) *)
let lives owner =
  Ctx.locked me_lock (fun () ->
      match identity () with
      | n, _ when n = owner -> true
      | _, Some fd when owner > 0 -> ( match lock_at fd owner F_TEST with () -> false | exception Unix.Unix_error ((EACCES | EAGAIN), _, _) -> true | exception Unix.Unix_error _ -> false)
      | _ -> false)

(** The jobs that a stop cut off are tried again *)
let take_back () =
  List.iter
    (fun (id, owner) -> if not (lives owner) then ignore (Sql.run "UPDATE lyn_jobs SET status = 'waiting' WHERE id = ? AND status = 'running' AND owner = ?" [ `Int id; `Int owner ]))
    (Sql.all "SELECT id, owner FROM lyn_jobs WHERE status = 'running'" [] (fun r -> (Sql.int r "id", Sql.int r "owner")))

(** Ends of jobs that couldn't be written, since the database didn't answer: the number of the job, and what to write.
    Without them a job would count as running for good, and run again after a restart, although it is done. They are
    written as soon as it answers again, before this program begins another job. *)
let unwritten : (int * (string * Sql.arg) list) list ref = ref []
let unwritten_lock = Mutex.create ()

(* (only while the job is this program's: in a database that was put in its place meanwhile, the number may be another's) *)
let write (id, values) =
  ignore
    (Sql.run (Printf.sprintf "UPDATE lyn_jobs SET %s WHERE id = ? AND status = 'running' AND owner = ?" (String.concat ", " (List.map (fun (c, _) -> c ^ " = ?") values)))
       (List.map snd values @ [ `Int id; `Int (my_number ()) ]))

let write_rest () =
  let rec go = function
    | [] -> ()
    | one :: rest as l -> ( match write one with () -> go rest | exception e -> Ctx.locked unwritten_lock (fun () -> unwritten := l @ !unwritten); raise e)
  in
  go (Ctx.locked unwritten_lock (fun () -> let l = !unwritten in unwritten := []; l))

(** The end of a job is written now, or as soon as it can be *)
let settle id values =
  try write (id, values)
  with e ->
    Ctx.locked unwritten_lock (fun () -> unwritten := !unwritten @ [ (id, values) ]);
    Log.error "queue: the end of job %d can't be written yet: %s" id (Mask.error e)

(** Takes the next job that is due and runs it. False when there is none. queues: only from those *)
let work_one ?(queues = []) () =
  tables ();
  write_rest ();
  let number = my_number () in
  let only = if queues = [] then "" else " AND queue IN (" ^ String.concat ", " (List.map (fun _ -> "?") queues) ^ ")" in
  let now = `Float (Unix.gettimeofday ()) in
  (* (taken only while it still waits: another worker may have it since it was read, and then the next one is looked for) *)
  let rec take tries =
    match Sql.one ("SELECT * FROM lyn_jobs WHERE status = 'waiting' AND due <= ?" ^ only ^ " ORDER BY due, id LIMIT 1") (now :: List.map (fun q -> `Text q) queues) (fun r -> (entry r, Sql.text r "args")) with
    | None -> None
    | Some (e, _) as job ->
        if Sql.run "UPDATE lyn_jobs SET status = 'running', tries = tries + 1, owner = ? WHERE id = ? AND status = 'waiting' AND due <= ?" [ `Int number; `Int e.id; now ] = 1 then job
        else if tries > 1 then take (tries - 1)
        else None
  in
  let next = Sql.transaction (fun () -> take 100) in
  match next with
  | None -> false
  | Some (e, args) ->
      let tries = e.tried + 1 in
      (match
         let d = match Hashtbl.find_opt defs e.job with Some d -> d | None -> failwith "This job isn't in the app any more" in
         let args = match Json.parse args with Ok (Arr l) -> l | _ -> failwith "Its values can't be read" in
         if snd (Sql.without_leftovers (fun () -> Ctx.run (fun _ -> Running.set e.id; d.run args))) then failwith "It left a transaction open: what it wrote in it was rolled back"
       with
      | () -> settle e.id [ ("status", `Text "done"); ("error", `Text ""); ("reason", `Text ""); ("progress", `Int 100); ("due", `Float (Unix.gettimeofday ())) ]
      | exception x ->
          let m = match x with Fail.Refused m | Fail.Denied (_, m) | Codec.Wrong m | Failure m -> m | x -> Printexc.to_string x in
          let told = match x with Fail.Refused m | Fail.Denied (_, m) -> m | _ -> job_failed in
          let most = match Hashtbl.find_opt defs e.job with Some d -> d.tries | None -> 0 in
          Log.error "job %s (%d), try %d of %d: %s" e.job e.id tries most m;
          if tries >= most then settle e.id [ ("status", `Text "failed"); ("error", `Text told); ("reason", `Text m); ("due", `Float (Unix.gettimeofday ())) ]
          else
            (* 10 s, 20 s, 40 s ... *)
            let wait = 10. *. (2. ** float_of_int (tries - 1)) in
            settle e.id [ ("status", `Text "waiting"); ("error", `Text told); ("reason", `Text m); ("due", `Float (Unix.gettimeofday () +. wait)) ]);
      true

(** Every job that is due now: for tests *)
let work () = let n = ref 0 in while work_one () do incr n done; !n

(* ---- for Studio ---- *)

let now () = Unix.gettimeofday ()

(** Whether there was ever a job. What follows only reads, and is asked for only then: reading makes no table. *)
let there () = Sql.has_table "lyn_jobs"

(** What went wrong with it. (A database of an older version has it in error, until the app opens it.) *)
let reason r = match List.assoc_opt "reason" r.Sql.cells with Some (Sqlite.Text m) when m <> "" -> m | _ -> Sql.text r "error"
let shown_reason r : Json.t = match reason r with "" -> Null | m -> Str (Mask.secrets m)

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
             ("uniqueKey", Null); ("lastError", shown_reason r); ("createdAt", Json.int (Sql.int r "created")) ]))

let failed n : Json.t =
  Arr
    (Sql.all "SELECT * FROM lyn_jobs WHERE status = 'failed' ORDER BY due DESC, id DESC LIMIT ?" [ `Int n ] (fun r ->
         Json.Obj
           [ ("id", Json.int (Sql.int r "id")); ("queue", Str (Sql.text r "queue")); ("name", Str (Sql.text r "name")); ("payload", Str (Sql.text r "args"));
             ("exception_class", Str "Failure"); ("error_message", Str (Mask.secrets (reason r))); ("attempts", Json.int (Sql.int r "tries"));
             ("trace", Null); ("failed_at", secs (Sql.float r "due")) ]))

let progresses n : Json.t =
  Arr
    (Sql.all "SELECT * FROM lyn_jobs WHERE progress > 0 OR note <> '' ORDER BY id DESC LIMIT ?" [ `Int n ] (fun r ->
         let status = match Sql.text r "status" with "waiting" -> "pending" | "running" -> "running" | "done" -> "completed" | s -> s in
         Json.Obj
           [ ("jobId", Json.int (Sql.int r "id")); ("queue", Str (Sql.text r "queue")); ("name", Str (Sql.text r "name")); ("status", Str status); ("progress", Json.int (Sql.int r "progress"));
             ("message", Str (Mask.secrets (Sql.text r "note"))); ("error", shown_reason r); ("result", Null); ("updatedAt", secs (Sql.float r "due")) ]))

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
    take_back ();
    ignore (Sql.run "DELETE FROM lyn_jobs WHERE status = 'done' AND created < ?" [ `Int (int_of_float (Unix.time ()) - (7 * 86400)) ])
  in
  let failed e = Log.error "queue: %s" (Mask.error e) in
  let workers () =
    for _ = 1 to Config.int ~default:1 "QUEUE_WORKERS" do
      ignore
        (Thread.create
           (fun () ->
             let looked = ref (now ()) in
             while true do
               (* (one that another program ran, which has ended since) *)
               (match if now () -. !looked > 10. then (looked := now (); take_back ()); work_one () with true -> () | false -> Thread.delay 0.3 | exception e -> failed e; Thread.delay 2.)
             done)
           ())
    done
  in
  if Hashtbl.length defs > 0 then
    match prepare () with
    | () -> workers ()
    | exception e ->
        (* a database that can't be read yet doesn't stop the app: its other pages are served, and this is tried again *)
        failed e;
        let rec again () = Thread.delay 2.; match prepare () with () -> workers () | exception _ -> again () in
        ignore (Thread.create again ())
