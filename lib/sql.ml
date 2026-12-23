(** The app's SQLite database: DATABASE, or lyn.json's "database" (database/app.sqlite). Values never become part of a
    query's text: they go where a ? stands. *)

type arg = [ `Int of int | `Float of float | `Text of string | `Bool of bool | `Blob of string | `Null ]
type row = { cells : (string * Sqlite.sql_val) list }

let rec mkdir d = if d <> "" && d <> "." && d <> "/" && not (Sys.file_exists d) then (mkdir (Filename.dirname d); try Unix.mkdir d 0o750 with Unix.Unix_error (EEXIST, _, _) -> ())

(** lyn.json's "database", set when the app starts *)
let file = ref "database/app.sqlite"

let path () = match Config.string "DATABASE" with "" -> if Config.env () = "test" then ":memory:" else !file | p -> p

(** What runs once the database is open, before anything else uses it: the migrations of database/migrations *)
let on_open : (unit -> unit) ref = ref ignore

(** Who wants to see each query (Studio's profiler): its text, values, rows and milliseconds *)
let trace : (string -> Sqlite.sql_val list -> int -> float -> unit) option ref = ref None

let timed sql args count f =
  match !trace with
  | None -> f ()
  | Some t ->
      let t0 = Unix.gettimeofday () in
      let r = f () in
      (try t sql args (count r) ((Unix.gettimeofday () -. t0) *. 1000.) with _ -> ());
      r

let lock = Mutex.create ()
let opened : Sqlite.t option ref = ref None

(** Whether there is a database to read: open, or its file there. Asking doesn't make one: Studio and the Admin
    Console look without leaving a database/ folder in an app that has none. *)
let there () = !opened <> None || (match path () with ":memory:" -> true | p -> Sys.file_exists p)

let db () =
  let made = ref false in
  let d =
    Ctx.locked lock (fun () ->
        match !opened with
        | Some d -> d
        | None ->
            let p = path () in
            if p <> ":memory:" then mkdir (Filename.dirname p);
            let d = Sqlite.open_db p in
            opened := Some d;
            made := true;
            d)
  in
  if !made then !on_open ();
  d

let arg : arg -> Sqlite.sql_val = function
  | `Int i -> Int (Int64.of_int i) | `Float f -> Float f | `Text s -> Text s | `Bool b -> Int (if b then 1L else 0L) | `Blob s -> Blob s | `Null -> Null

(** A value that may be missing, as an argument: Sql.null (fun s -> `Text s) note *)
let null f : _ -> arg = function None -> `Null | Some x -> f x

(** Every row, made into a value by f *)
let all sql (args : arg list) f =
  let args = List.map arg args in
  List.map (fun cells -> f { cells }) (timed sql args List.length (fun () -> Sqlite.query (db ()) sql args))
let one sql args f = match all sql args Fun.id with r :: _ -> Some (f r) | [] -> None

(** INSERT, UPDATE, DELETE: how many rows it changed *)
let run sql (args : arg list) = let args = List.map arg args in timed sql args Fun.id (fun () -> Sqlite.execute (db ()) sql args)

(** INSERT: the new row's id *)
let insert sql args = Sqlite.with_lock (db ()) (fun () -> ignore (run sql args); Int64.to_int (Sqlite.last_insert_rowid (db ())))

(** f, and then a transaction that it began itself (Sql.batch "BEGIN") and left open is rolled back: the next one who
    uses the connection didn't mean to write in it. True when there was one. *)
let without_leftovers f =
  let left () = match !opened with Some d -> Sqlite.left_open d | None -> false in
  let before = left () in
  let clean () = (not before) && left () && (Sqlite.roll_back (db ()); true) in
  match f () with
  | x -> (x, clean ())
  | exception e -> let b = Printexc.get_raw_backtrace () in ignore (clean ()); Printexc.raise_with_backtrace e b

let transaction f = Sqlite.transaction (db ()) f

(** f once the running transaction is saved; now, outside one *)
let after_commit f = Sqlite.on_commit (db ()) f

let cell r name =
  match List.assoc_opt name r.cells with
  | Some v -> v
  | None -> failwith (Printf.sprintf "The query gives no column %s: it gives %s" name (String.concat ", " (List.map fst r.cells)))

let bad name what v =
  failwith (Printf.sprintf "The column %s isn't %s but %s" name what (match (v : Sqlite.sql_val) with Null -> "NULL: read it with Sql.opt" | Int _ -> "an integer" | Float _ -> "a real" | Text _ -> "a text" | Blob _ -> "a blob"))

let int r name = match cell r name with Int i -> Int64.to_int i | v -> bad name "an integer" v
let float r name = match cell r name with Float f -> f | Int i -> Int64.to_float i | v -> bad name "a number" v
let text r name = match cell r name with Text s | Blob s -> s | v -> bad name "a text" v
let bool r name = int r name <> 0

(** A column that may be NULL: Sql.opt Sql.text r "note" *)
let opt read r name = match cell r name with Null -> None | _ -> Some (read r name)

(** The first column of the first row *)
let count sql args = one sql args (fun r -> match r.cells with (_, Int i) :: _ -> Int64.to_int i | (n, v) :: _ -> bad n "an integer" v | [] -> 0) |> Option.value ~default:0

let batch sql = timed sql [] (fun () -> 0) (fun () -> Sqlite.exec_batch (db ()) sql)

let steps table l =
  transaction (fun () ->
      batch (Printf.sprintf "CREATE TABLE IF NOT EXISTS %s (name TEXT PRIMARY KEY, at INTEGER NOT NULL)" table);
      List.iter
        (fun (name, f) ->
          if count (Printf.sprintf "SELECT count(*) FROM %s WHERE name = ?" table) [ `Text name ] = 0 then (
            f ();
            ignore (run (Printf.sprintf "INSERT INTO %s VALUES (?, ?)" table) [ `Text name; `Int (int_of_float (Unix.time ())) ])))
        l)

(** Each change to the tables, by name: those this database doesn't have yet are made, in order, all or none *)
let migrate l = steps "lyn_migrations" (List.map (fun (n, sql) -> (n, fun () -> try batch sql with Failure m -> failwith (n ^ ": " ^ m))) l)

(** First data: f runs one time for a database *)
let seed name f = steps "lyn_seeds" [ (name, f) ]

(** Whether the database, where there is one, has this table. Lyn's own question: the profiler doesn't show it. *)
let has_table name = there () && Sqlite.query (db ()) "SELECT 1 FROM sqlite_master WHERE type = 'table' AND name = ? COLLATE NOCASE" [ Text name ] <> []

(** Makes tables that Lyn itself needs, when they are needed for the first time. That they are there is remembered in ready,
    but not while a transaction is open: what it made is gone when it is taken back. *)
let ensure ready sql = if not !ready then Sqlite.with_lock (db ()) (fun () -> batch sql; ready := not (Sqlite.in_transaction (db ())))

(** Whether they are there: asking makes none *)
let are_there ready names =
  !ready || (there () && Sqlite.with_lock (db ()) (fun () -> List.for_all has_table names && (ready := not (Sqlite.in_transaction (db ())); true)))

(** The names of a table's columns, in small letters *)
let column_names table =
  if not (there ()) then [] else List.map (function (_, Sqlite.Text n) :: _ -> String.lowercase_ascii n | _ -> "") (Sqlite.query (db ()) "SELECT name FROM pragma_table_info(?)" [ Text table ])

let tables () = all "SELECT name FROM sqlite_master WHERE type = 'table' AND name NOT LIKE 'sqlite_%' ORDER BY name" [] (fun r -> text r "name")
