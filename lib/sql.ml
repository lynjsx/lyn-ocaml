(** The app's SQLite database: DATABASE, or data/app.db. Values never become part of a query's text: they go where a
    ? stands. *)

type arg = [ `Int of int | `Float of float | `Text of string | `Bool of bool | `Blob of string | `Null ]
type row = { cells : (string * Sqlite.sql_val) list }

let rec mkdir d = if d <> "" && d <> "." && d <> "/" && not (Sys.file_exists d) then (mkdir (Filename.dirname d); try Unix.mkdir d 0o750 with Unix.Unix_error (EEXIST, _, _) -> ())

let path () = match Config.string "DATABASE" with "" -> if Config.env () = "test" then ":memory:" else "data/app.db" | p -> p

let lock = Mutex.create ()
let opened : Sqlite.t option ref = ref None

let db () =
  Ctx.locked lock (fun () ->
      match !opened with
      | Some d -> d
      | None ->
          let p = path () in
          if p <> ":memory:" then mkdir (Filename.dirname p);
          let d = Sqlite.open_db p in
          opened := Some d;
          d)

let arg : arg -> Sqlite.sql_val = function
  | `Int i -> Int (Int64.of_int i) | `Float f -> Float f | `Text s -> Text s | `Bool b -> Int (if b then 1L else 0L) | `Blob s -> Blob s | `Null -> Null

(** A value that may be missing, as an argument: Sql.null (fun s -> `Text s) note *)
let null f : _ -> arg = function None -> `Null | Some x -> f x

(** Every row, made into a value by f *)
let all sql (args : arg list) f = List.map (fun cells -> f { cells }) (Sqlite.query (db ()) sql (List.map arg args))
let one sql args f = match all sql args Fun.id with r :: _ -> Some (f r) | [] -> None

(** INSERT, UPDATE, DELETE: how many rows it changed *)
let run sql (args : arg list) = Sqlite.execute (db ()) sql (List.map arg args)

(** INSERT: the new row's id *)
let insert sql args = Sqlite.with_lock (db ()) (fun () -> ignore (run sql args); Int64.to_int (Sqlite.last_insert_rowid (db ())))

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

let batch sql = Sqlite.exec_batch (db ()) sql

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
let migrate l = steps "lyn_migrations" (List.map (fun (n, sql) -> (n, fun () -> batch sql)) l)

(** First data: f runs one time for a database *)
let seed name f = steps "lyn_seeds" [ (name, f) ]

let tables () = all "SELECT name FROM sqlite_master WHERE type = 'table' AND name NOT LIKE 'sqlite_%' ORDER BY name" [] (fun r -> text r "name")
