(** The app's SQLite database: DATABASE, or lyn.json's "database" (database/app.sqlite). Values never become part of a
    query's text: they go where a ? stands. *)

type arg = [ `Int of int | `Float of float | `Text of string | `Bool of bool | `Blob of string | `Null ]
type row = { cells : (string * Sqlite.sql_val) list }

let rec mkdir d = if d <> "" && d <> "." && d <> "/" && not (Sys.file_exists d) then (mkdir (Filename.dirname d); try Unix.mkdir d 0o750 with Unix.Unix_error (EEXIST, _, _) -> ())

(** lyn.json's "database", set when the app starts *)
let file = ref "database/app.sqlite"

(** The file that a setting means: a path, or the address other ports and SQLite write for one (sqlite:database/app.sqlite,
    sqlite:///srv/app.sqlite, file:app.sqlite). Any other address is refused: SQLite would make an empty file of that name. *)
let file_of what s =
  let s = String.trim s in
  let after scheme = let n = String.length scheme in String.sub s n (String.length s - n) in
  let small = String.lowercase_ascii s in
  let starts scheme = String.starts_with ~prefix:scheme small in
  let no why = failwith (Printf.sprintf "%s %s: give the path of the SQLite file, as in database/app.sqlite" what why) in
  let there rest =
    (* sqlite:///srv/x is /srv/x, sqlite://x and sqlite:x are x *)
    let p = if String.starts_with ~prefix:"//" rest then String.sub rest 2 (String.length rest - 2) else rest in
    if p = "" then no "names no file" else if String.contains p '?' || String.contains p '#' then no "has options behind the file's name, which aren't read" else p
  in
  if starts "sqlite3:" then there (after "sqlite3:")
  else if starts "sqlite:" then there (after "sqlite:")
  else if starts "file:" then Http.url_decode ~plus:false (there (after "file:"))
  else
    match Http.find small "://" 0 with
    | Some i when i > 0 && String.for_all (fun c -> (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '+') (String.sub small 0 i) ->
        no (Printf.sprintf "is an address of %s, and Lyn OCaml keeps its data in SQLite" (String.sub small 0 i))
    | _ -> s

let path () =
  match Config.string "DATABASE" with
  | "" -> if Config.env () = "test" then ":memory:" else file_of "lyn.json's \"database\"" !file
  | p -> file_of "DATABASE" p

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

(** The connection all use, once what runs at the opening is done *)
let opened : Sqlite.t option ref = ref None

let me () = Thread.id (Thread.self ())

(** The one that is being opened, and the thread that does it: only it uses it already. The others wait. *)
let opening : (int * Sqlite.t) option ref = ref None

(** Those whose file was replaced while a thread was in the middle of something on them *)
let left : Sqlite.t list ref = ref []

(** The threads that only look (Studio), each with a connection of its own, opened when it asks something *)
let lookers : (int * Sqlite.t Lazy.t) list ref = ref []

let looks () = List.assoc_opt (me ()) !lookers

(** Whether this thread only looks: then nothing is made, changed or migrated *)
let only_looking () = looks () <> None

(** Lyn's own tables that are known to be there (ensure): not in another file *)
let known : bool ref list ref = ref []

(** Whether there is a database to read: open, or its file there. Asking doesn't make one: Studio and the Admin
    Console look without leaving a database/ folder in an app that has none. *)
let there () = !opened <> None || (match path () with ":memory:" -> true | p -> Sys.file_exists p)

(** Its file was replaced (a backup put back) or deleted: what is written from now on goes to the one that has the name *)
let let_go d =
  opened := None;
  (* (who is in the middle of something ends it where it began) *)
  left := d :: !left;
  left := List.filter (fun d -> not (Sqlite.close_if_free d)) !left;
  Sqlite.clear_away d;
  Log.warn "The database file %s was replaced or deleted: it is opened anew" (path ())

(** The app's connection. When it isn't open, first runs before anybody else has it (the migrations); when that fails it
    is closed again, so the next one who asks tries again and hears the same. *)
let db ?first () =
  match (looks (), !opening) with
  | Some d, _ -> Lazy.force d
  | None, Some (t, d) when t = me () -> d
  | _ -> (
      match List.find_opt Sqlite.mine (Option.to_list !opened @ !left) with
      | Some d -> d
      | None ->
          Ctx.locked lock (fun () ->
              (match !opened with Some d when Sqlite.replaced d && not (Sqlite.left_open_by_hand d) -> let_go d | _ -> ());
              match !opened with
              | Some d -> d
              | None -> (
                  let p = path () in
                  if p <> ":memory:" then mkdir (Filename.dirname p);
                  let d = Sqlite.open_db p in
                  List.iter (fun ready -> ready := false) !known;
                  known := [];
                  opening := Some (me (), d);
                  match (Option.value ~default:!on_open first) () with
                  | () -> opening := None; opened := Some d; d
                  | exception e -> opening := None; Sqlite.close d; raise e)))

exception Stale

(** Whoever waited for the connection may have it when another file took its place meanwhile *)
let check d () =
  let current () = match !opened with Some o -> o == d && not (Sqlite.replaced d && not (Sqlite.left_open_by_hand d)) | None -> false in
  if Sqlite.outermost d && looks () = None && (match !opening with Some (_, o) -> o != d | None -> true) && not (current ()) then raise Stale

(** f with the connection, which is this thread's alone meanwhile *)
let rec using f = let d = db () in match Sqlite.with_lock d (fun () -> check d (); f d) with x -> x | exception Stale -> using f

(** f, and what it asks reads the file as it is: no migration runs, no table is made, and nothing is written. apart: also
    while the app has it open, so that a question that takes long holds up nobody else's. *)
let looking ?(apart = false) f =
  let p = path () in
  if only_looking () || p = ":memory:" || ((not apart) && !opened <> None) || not (Sys.file_exists p) then f ()
  else
    let t = me () and d = lazy (Sqlite.open_db ~look:true p) in
    let change g = Ctx.locked lock (fun () -> lookers := g !lookers) in
    change (fun l -> (t, d) :: l);
    Fun.protect f ~finally:(fun () ->
        change (List.remove_assoc t);
        if Lazy.is_val d then Sqlite.close (Lazy.force d))

let arg : arg -> Sqlite.sql_val = function
  | `Int i -> Int (Int64.of_int i) | `Float f -> Float f | `Text s -> Text s | `Bool b -> Int (if b then 1L else 0L) | `Blob s -> Blob s | `Null -> Null

(** A value that may be missing, as an argument: Sql.null (fun s -> `Text s) note *)
let null f : _ -> arg = function None -> `Null | Some x -> f x

(** Every row, made into a value by f *)
let all sql (args : arg list) f =
  let args = List.map arg args in
  List.map (fun cells -> f { cells }) (timed sql args List.length (fun () -> using (fun d -> Sqlite.query d sql args)))
let one sql args f = match all sql args Fun.id with r :: _ -> Some (f r) | [] -> None

(** INSERT, UPDATE, DELETE: how many rows it changed *)
let run sql (args : arg list) = let args = List.map arg args in timed sql args Fun.id (fun () -> using (fun d -> Sqlite.execute d sql args))

(** INSERT: the new row's id *)
let insert sql args = using (fun d -> ignore (run sql args); Int64.to_int (Sqlite.last_insert_rowid d))

(** f, and then a transaction that it began itself (Sql.batch "BEGIN") and left open is rolled back: the next one who
    uses the connection didn't mean to write in it. True when there was one. *)
let without_leftovers f =
  let left () = match !opened with Some d -> Sqlite.left_open d | None -> false in
  let before = left () in
  let clean () = (not before) && left () && (using Sqlite.roll_back; true) in
  match f () with
  | x -> (x, clean ())
  | exception e -> let b = Printexc.get_raw_backtrace () in ignore (clean ()); Printexc.raise_with_backtrace e b

let rec transaction f = let d = db () in match Sqlite.transaction ~first:(check d) d f with x -> x | exception Stale -> transaction f

(** f once the running transaction is saved; now, outside one *)
let after_commit f = if (match List.find_opt Sqlite.mine (Option.to_list !opened @ !left) with Some d -> Sqlite.on_commit d f; true | None -> false) then () else f ()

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

let batch sql = timed sql [] (fun () -> 0) (fun () -> using (fun d -> Sqlite.exec_batch d sql))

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
let has_table name = there () && using (fun d -> Sqlite.query d "SELECT 1 FROM sqlite_master WHERE type = 'table' AND name = ? COLLATE NOCASE" [ Text name ]) <> []

(** Makes tables that Lyn itself needs, when they are needed for the first time. That they are there is remembered in ready,
    but not while a transaction is open: what it made is gone when it is taken back. *)
let is_there ready d = if not (Sqlite.in_transaction d) then (ready := true; if not (List.memq ready !known) then known := ready :: !known)
let ensure ready sql = using (fun d -> if not !ready then (batch sql; is_there ready d))

(** Whether they are there: asking makes none *)
let are_there ready names =
  there () && using (fun d -> !ready || (List.for_all has_table names && (is_there ready d; true)))

(** The names of a table's columns, in small letters *)
let column_names table =
  if not (there ()) then [] else List.map (function (_, Sqlite.Text n) :: _ -> String.lowercase_ascii n | _ -> "") (using (fun d -> Sqlite.query d "SELECT name FROM pragma_table_info(?)" [ Text table ]))

let tables () = all "SELECT name FROM sqlite_master WHERE type = 'table' AND name NOT LIKE 'sqlite_%' ORDER BY name" [] (fun r -> text r "name")
