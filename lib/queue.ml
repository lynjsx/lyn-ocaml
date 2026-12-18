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

(** Takes the next job that is due and runs it. False when there is none. *)
let work_one () =
  tables ();
  let next =
    Sql.transaction (fun () ->
        match Sql.one "SELECT * FROM lyn_jobs WHERE status = 'waiting' AND due <= ? ORDER BY due, id LIMIT 1" [ `Float (Unix.gettimeofday ()) ] (fun r -> (entry r, Sql.text r "args")) with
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
         Ctx.run (fun _ -> Running.set e.id; d.run args)
       with
      | () -> ignore (Sql.run "UPDATE lyn_jobs SET status = 'done', error = '', progress = 100 WHERE id = ?" [ `Int e.id ])
      | exception x ->
          let m = match x with Fail.Refused m | Codec.Wrong m | Failure m -> m | x -> Printexc.to_string x in
          let most = match Hashtbl.find_opt defs e.job with Some d -> d.tries | None -> 0 in
          Log.error "job %s (%d), try %d of %d: %s" e.job e.id tries most m;
          if tries >= most then ignore (Sql.run "UPDATE lyn_jobs SET status = 'failed', error = ? WHERE id = ?" [ `Text m; `Int e.id ])
          else
            (* 10 s, 20 s, 40 s ... *)
            let wait = 10. *. (2. ** float_of_int (tries - 1)) in
            ignore (Sql.run "UPDATE lyn_jobs SET status = 'waiting', error = ?, due = ? WHERE id = ?" [ `Text m; `Float (Unix.gettimeofday () +. wait); `Int e.id ]));
      true

(** Every job that is due now: for tests *)
let work () = let n = ref 0 in while work_one () do incr n done; !n

let retry id = tables (); Sql.run "UPDATE lyn_jobs SET status = 'waiting', tries = 0, due = ? WHERE id = ? AND status = 'failed'" [ `Float (Unix.gettimeofday ()); `Int id ] > 0

let start () =
  if Hashtbl.length defs > 0 then (
    tables ();
    (* those a stop cut off are tried again *)
    ignore (Sql.run "UPDATE lyn_jobs SET status = 'waiting' WHERE status = 'running'" []);
    for _ = 1 to Config.int ~default:1 "QUEUE_WORKERS" do
      ignore
        (Thread.create
           (fun () ->
             while true do
               (match work_one () with true -> () | false -> Thread.delay 0.3 | exception e -> Log.error "queue: %s" (Printexc.to_string e); Thread.delay 2.);
             done)
           ())
    done;
    ignore (Sql.run "DELETE FROM lyn_jobs WHERE status = 'done' AND created < ?" [ `Int (int_of_float (Unix.time ()) - (7 * 86400)) ]))
