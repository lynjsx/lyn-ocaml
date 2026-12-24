(** The migrations of database/migrations (lyn.json's "migrations"): SQL files, run in the order of their names. What
    stands above a line `-- down` makes the change, what stands below it undoes it:

      -- database/migrations/001_notes.sql
      CREATE TABLE notes (id INTEGER PRIMARY KEY, text TEXT NOT NULL);
      -- down
      DROP TABLE notes;

    Those not run yet run when the database is opened, each in a transaction, before anything else uses it: requests wait.
    When one fails the database is closed again, so every request that needs it says so until the file is mended.
    `lyno migrate`, and Studio's Migrations tab, run and roll back batches. *)

let dir = ref "database/migrations"
let table = "lyn_schema_migrations"

let ensure () =
  Sql.batch (Printf.sprintf "CREATE TABLE IF NOT EXISTS %s (id INTEGER PRIMARY KEY AUTOINCREMENT, migration TEXT NOT NULL UNIQUE, batch INTEGER NOT NULL, ran_at TEXT NOT NULL DEFAULT (datetime('now')))" table)

(** The files, by name: 001_notes.sql *)
let files () =
  match Sys.readdir !dir with
  | exception Sys_error _ -> []
  | l -> List.sort compare (List.filter (fun n -> Filename.extension n = ".sql" && n.[0] <> '.') (Array.to_list l))

let read name =
  let p = Filename.concat !dir name in
  In_channel.with_open_bin p In_channel.input_all

(** The two halves of a file: what makes the change, and what undoes it (None without a `-- down` line) *)
let halves text =
  let lines = String.split_on_char '\n' text in
  let is w l = let l = String.lowercase_ascii (String.trim l) in l = "-- " ^ w || l = "--" ^ w in
  let rec go up = function
    | [] -> (String.concat "\n" (List.rev up), None)
    | l :: rest when is "down" l -> (String.concat "\n" (List.rev up), Some (String.concat "\n" rest))
    | l :: rest when is "up" l -> go up rest
    | l :: rest -> go (l :: up) rest
  in
  go [] lines

(** Those in the journal. Reading makes no table: without one, none ran. *)
let ran () =
  if not (Sql.has_table table) then [] else
  Sql.all (Printf.sprintf "SELECT migration, batch, ran_at FROM %s ORDER BY id" table) [] (fun r -> (Sql.text r "migration", Sql.int r "batch", Sql.text r "ran_at"))

let last_batch () = if not (Sql.has_table table) then 0 else Sql.count (Printf.sprintf "SELECT coalesce(max(batch), 0) FROM %s" table) []

let status () : Json.t =
  let done_ = ran () in
  let names = List.sort_uniq compare (files () @ List.map (fun (m, _, _) -> m) done_) in
  Arr
    (List.map
       (fun n ->
         match List.find_opt (fun (m, _, _) -> m = n) done_ with
         | Some (_, b, at) -> Json.Obj [ ("migration", Str n); ("status", Str "ran"); ("batch", Json.int b); ("ran_at", Str at) ]
         | None -> Json.Obj [ ("migration", Str n); ("status", Str "pending"); ("batch", Null); ("ran_at", Null) ])
       names)

(** f with the database to itself: every other request waits, so none sees the tables half-way. When the database isn't
    open, f is what runs as it opens, in the place of what hasn't run yet. *)
let alone f =
  let result = ref None in
  let once () = result := Some (f ()) in
  let d = Sql.db ~first:once () in
  match !result with Some x -> x | None -> ignore d; Sql.using (fun _ -> f ())

(** Runs those not run yet, as one batch: their names *)
let migrate () = alone @@ fun () ->
  let done_ = List.map (fun (m, _, _) -> m) (ran ()) in
  let pending = List.filter (fun n -> not (List.mem n done_)) (files ()) in
  if pending = [] then []
  else (
    ensure ();
    let batch = last_batch () + 1 in
    List.filter
      (fun n ->
        let up, _ = halves (read n) in
        Sql.transaction (fun () ->
            (* another program (lyno migrate beside the app) may have run it while this one waited *)
            Sql.count (Printf.sprintf "SELECT count(*) FROM %s WHERE migration = ?" table) [ `Text n ] = 0
            && (
              (try if String.trim up <> "" then Sql.batch up with Failure m -> failwith (Printf.sprintf "%s: %s" n m));
              ignore (Sql.run (Printf.sprintf "INSERT INTO %s (migration, batch) VALUES (?, ?)" table) [ `Text n; `Int batch ]);
              true)))
      pending)

(** Undoes the last batch, the newest first: the names *)
let rollback () = alone @@ fun () ->
  let last = last_batch () in
  if last = 0 then []
  else
    let names = List.rev (List.filter_map (fun (m, b, _) -> if b = last then Some m else None) (ran ())) in
    List.iter
      (fun n ->
        let down = match read n with t -> snd (halves t) | exception Sys_error _ -> failwith (n ^ " isn't in " ^ !dir ^ " any more, so it can't be undone") in
        match down with
        | None -> failwith (n ^ " has no `-- down` part, so it can't be undone")
        | Some down ->
            Sql.transaction (fun () ->
                (try if String.trim down <> "" then Sql.batch down with Failure m -> failwith (Printf.sprintf "%s: %s" n m));
                ignore (Sql.run (Printf.sprintf "DELETE FROM %s WHERE migration = ?" table) [ `Text n ])))
      names;
    names

(** When the database opens: what hasn't run yet *)
let on_open () = if files () <> [] then ignore (migrate ())
