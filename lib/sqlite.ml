(** Thread-safe parameterized SQLite3 wrapper over `lyn_stubs.c`
    with WAL mode, busy timeout, transactions, savepoints, and commit hooks. *)

type raw_db

type sql_val =
  | Null
  | Int of int64
  | Float of float
  | Text of string
  | Blob of string

external c_open : string -> bool -> raw_db = "lyn_sqlite_open"
external c_limit : raw_db -> float -> unit = "lyn_sqlite_limit"
external c_over : raw_db -> bool = "lyn_sqlite_over"
external c_close : raw_db -> unit = "lyn_sqlite_close"
external c_exec_batch : raw_db -> string -> unit = "lyn_sqlite_exec_batch"
external c_execute : raw_db -> string -> sql_val array -> int = "lyn_sqlite_execute"
external c_last_insert_rowid : raw_db -> int64 = "lyn_sqlite_last_insert_rowid"
external c_query : raw_db -> string -> sql_val array -> int -> string array * sql_val array list * int = "lyn_sqlite_query"
external c_inspect : raw_db -> string -> int * bool = "lyn_sqlite_inspect"
external c_total_changes : raw_db -> int = "lyn_sqlite_total_changes"
external c_in_transaction : raw_db -> bool = "lyn_sqlite_in_transaction"

type row = (string * sql_val) list

type t = {
  db : raw_db;
  mu : Mutex.t;
  owner_tid : int Atomic.t;
  mutable lock_depth : int;
  mutable tx_depth : int;
  mutable commit_hooks : (unit -> unit) list;
  path : string;
  file : (int * int) option; (* which file it was when it was opened, and which its -wal and -shm *)
  beside : (string * (int * int)) list;
}

let which path = match Unix.stat path with s -> Some (s.st_dev, s.st_ino) | exception Unix.Unix_error _ -> None

(** look: only to read what is there. It makes no file and no -wal, and what would write fails. *)
let open_db ?(look = false) path =
  let db = c_open path look in
  let on_disk = path <> ":memory:" in
  { db; mu = Mutex.create (); owner_tid = Atomic.make (-1); lock_depth = 0; tx_depth = 0; commit_hooks = []; path; file = (if on_disk then which path else None);
    beside = (if on_disk && not look then List.filter_map (fun e -> Option.map (fun w -> (path ^ e, w)) (which (path ^ e))) [ "-wal"; "-shm" ] else []) }

let open_memory () = open_db ":memory:"

let with_lock conn f =
  let tid = Thread.id (Thread.self ()) in
  let already_owned = Atomic.get conn.owner_tid = tid in
  if not already_owned then (
    Mutex.lock conn.mu;
    Atomic.set conn.owner_tid tid);
  conn.lock_depth <- conn.lock_depth + 1;
  let release () =
    conn.lock_depth <- conn.lock_depth - 1;
    if conn.lock_depth = 0 then (
      Atomic.set conn.owner_tid (-1);
      Mutex.unlock conn.mu)
  in
  match f () with
  | v -> release (); v
  | exception exn -> release (); raise exn

let close conn = with_lock conn (fun () -> c_close conn.db)

(** Whether this thread is in the middle of something on it *)
let mine conn = Atomic.get conn.owner_tid = Thread.id (Thread.self ())

(** Whether what runs in it now was asked for by nobody further out: the lock was just taken *)
let outermost conn = conn.lock_depth = 1

(** Whether another file has the name it was opened by, or none has *)
let replaced conn =
  match conn.file with
  | None -> false
  | Some was -> ( match Unix.stat conn.path with s -> (s.st_dev, s.st_ino) <> was | exception Unix.Unix_error (ENOENT, _, _) -> true | exception Unix.Unix_error _ -> false)

(** Closes it unless somebody is using it: whether it did *)
let close_if_free conn =
  Mutex.try_lock conn.mu && (Fun.protect ~finally:(fun () -> Mutex.unlock conn.mu) (fun () -> c_close conn.db); true)

(** Whether the app's own SQL (Sql.batch "BEGIN") has a transaction open on it: it goes on where it began *)
let left_open_by_hand conn = conn.tx_depth = 0 && c_in_transaction conn.db

(** After its file was replaced: its -wal and -shm go, when they still are its own. What a new connection found there
    would be read into the new file. *)
let clear_away conn = List.iter (fun (p, was) -> if which p = Some was then try Sys.remove p with Sys_error _ -> ()) conn.beside

(** In a transaction that is gone nothing more is written: SQLite ends one itself (INSERT OR ROLLBACK, a full disk), and
    what comes after would be saved at once, although the transaction fails. *)
let still_open conn =
  if conn.tx_depth > 0 && not (c_in_transaction conn.db) then
    failwith "This transaction is over: it was rolled back or committed inside its block, so nothing more is written in it"

let exec_batch conn sql = with_lock conn (fun () -> still_open conn; c_exec_batch conn.db sql)

let execute conn sql params =
  with_lock conn (fun () -> still_open conn; c_execute conn.db sql (Array.of_list params))

let last_insert_rowid conn =
  with_lock conn (fun () -> c_last_insert_rowid conn.db)

(** The first rows, at most keep of them, and how many there are *)
let query_first conn keep sql params : row list * int =
  with_lock conn (fun () ->
    still_open conn;
    let cols, rev_rows, count = c_query conn.db sql (Array.of_list params) keep in
    let ncols = Array.length cols in
    (List.rev_map (fun arr ->
      let rec build i acc =
        if i < 0 then acc else build (i - 1) ((cols.(i), arr.(i)) :: acc)
      in
      build (ncols - 1) []
    ) rev_rows, count))

let query conn sql params : row list = fst (query_first conn (-1) sql params)

exception Too_long

(** f, whose statements have so many seconds together: past them the one that runs is stopped, and this raised *)
let limited conn seconds f =
  with_lock conn (fun () ->
    c_limit conn.db seconds;
    match f () with
    | v -> c_limit conn.db 0.; v
    | exception e -> let over = c_over conn.db in c_limit conn.db 0.; raise (match e with Failure _ when over -> Too_long | e -> e))

let query_one conn sql params =
  match query conn sql params with
  | r :: _ -> Some r
  | [] -> None

let val_as_int64 = function
  | Int i -> Some i
  | Float f -> Some (Int64.of_float f)
  | Text s -> Int64.of_string_opt (String.trim s)
  | _ -> None

let val_as_int v = Option.map Int64.to_int (val_as_int64 v)

let val_as_float = function
  | Float f -> Some f
  | Int i -> Some (Int64.to_float i)
  | Text s -> Float.of_string_opt (String.trim s)
  | _ -> None

let val_as_string = function
  | Text s -> Some s
  | Blob s -> Some s
  | Int i -> Some (Int64.to_string i)
  | Float f -> Some (Printf.sprintf "%g" f)
  | Null -> None

let row_get row key = List.assoc_opt key row
let row_int64 ?(default = 0L) row key =
  match row_get row key with Some v -> Option.value ~default (val_as_int64 v) | None -> default
let row_int ?(default = 0) row key = Int64.to_int (row_int64 ~default:(Int64.of_int default) row key)
let row_float ?(default = 0.0) row key =
  match row_get row key with Some v -> Option.value ~default (val_as_float v) | None -> default
let row_str ?(default = "") row key =
  match row_get row key with Some v -> Option.value ~default (val_as_string v) | None -> default

let scalar_int64 ?(default = 0L) conn sql params =
  match query_one conn sql params with
  | Some ((_, v) :: _) -> Option.value ~default (val_as_int64 v)
  | _ -> default

let scalar_int ?(default = 0) conn sql params =
  Int64.to_int (scalar_int64 ~default:(Int64.of_int default) conn sql params)

let scalar_string ?(default = "") conn sql params =
  match query_one conn sql params with
  | Some ((_, v) :: _) -> Option.value ~default (val_as_string v)
  | _ -> default

let on_commit conn fn =
  with_lock conn (fun () ->
    if conn.tx_depth > 0 then conn.commit_hooks <- fn :: conn.commit_hooks
    else fn ())

(** f in a transaction, or inside one in a savepoint. first runs once the connection is this thread's. *)
let transaction ?(first = ignore) conn f =
  let hooks_to_run = ref [] in
  let res =
    with_lock conn (fun () ->
      first ();
      still_open conn;
      let depth = conn.tx_depth and hooks = conn.commit_hooks in
      let sp = Printf.sprintf "lyn_sp_%d" depth in
      if depth = 0 then c_exec_batch conn.db "BEGIN IMMEDIATE"
      else c_exec_batch conn.db ("SAVEPOINT " ^ sp);
      conn.tx_depth <- depth + 1;
      match let v = f () in still_open conn; v with
      | v ->
          conn.tx_depth <- depth;
          if depth = 0 then (
            (try c_exec_batch conn.db "COMMIT"
             with exn ->
               (* a row that a deferred foreign key misses, a full disk: without this every later BEGIN would fail *)
               (try c_exec_batch conn.db "ROLLBACK" with _ -> ());
               conn.commit_hooks <- [];
               raise exn);
            hooks_to_run := List.rev conn.commit_hooks;
            conn.commit_hooks <- [])
          else c_exec_batch conn.db ("RELEASE SAVEPOINT " ^ sp);
          v
      | exception exn ->
          conn.tx_depth <- depth;
          (* what waited for the commit goes with what is taken back *)
          conn.commit_hooks <- (if depth = 0 then [] else hooks);
          (try c_exec_batch conn.db (if depth = 0 then "ROLLBACK" else "ROLLBACK TO SAVEPOINT " ^ sp) with _ -> ());
          raise exn)
  in
  List.iter (fun h -> try h () with _ -> ()) !hooks_to_run;
  res

let sql_val_to_json = function
  | Null -> Json.Null
  | Int i -> Json.Int i
  | Float f -> Json.Float f
  | Text s -> Json.Str s
  | Blob s -> Json.Int (Int64.of_int (String.length s))

let row_to_json (row : row) : Json.t =
  Json.Obj (List.map (fun (k, v) -> (k, sql_val_to_json v)) row)

let tables conn =
  query conn "SELECT name FROM sqlite_master WHERE type='table' AND name NOT LIKE 'sqlite_%' ORDER BY name" []
  |> List.map (fun r -> row_str r "name")

(** How many statements sql holds (2: more than one), and whether the first only reads *)
let inspect conn sql = with_lock conn (fun () -> c_inspect conn.db sql)

let in_transaction conn = with_lock conn (fun () -> c_in_transaction conn.db)

(** Whether SQL of the app's (Sql.batch "BEGIN") has a transaction open, rather than [transaction] *)
let left_open conn = with_lock conn (fun () -> conn.tx_depth = 0 && c_in_transaction conn.db)

let roll_back conn = with_lock conn (fun () -> c_exec_batch conn.db "ROLLBACK")

let total_changes conn = with_lock conn (fun () -> c_total_changes conn.db)
