(** Thread-safe parameterized SQLite3 wrapper over `lyn_stubs.c`
    with WAL mode, busy timeout, transactions, savepoints, and commit hooks. *)

type raw_db

type sql_val =
  | Null
  | Int of int64
  | Float of float
  | Text of string
  | Blob of string

external c_open : string -> raw_db = "lyn_sqlite_open"
external c_close : raw_db -> unit = "lyn_sqlite_close"
external c_exec_batch : raw_db -> string -> unit = "lyn_sqlite_exec_batch"
external c_execute : raw_db -> string -> sql_val array -> int = "lyn_sqlite_execute"
external c_last_insert_rowid : raw_db -> int64 = "lyn_sqlite_last_insert_rowid"
external c_query : raw_db -> string -> sql_val array -> string array * sql_val array list = "lyn_sqlite_query"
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
}

let open_db path =
  { db = c_open path; mu = Mutex.create (); owner_tid = Atomic.make (-1); lock_depth = 0; tx_depth = 0; commit_hooks = [] }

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

let exec_batch conn sql = with_lock conn (fun () -> c_exec_batch conn.db sql)

let execute conn sql params =
  with_lock conn (fun () -> c_execute conn.db sql (Array.of_list params))

let last_insert_rowid conn =
  with_lock conn (fun () -> c_last_insert_rowid conn.db)

let query conn sql params : row list =
  with_lock conn (fun () ->
    let cols, rev_rows = c_query conn.db sql (Array.of_list params) in
    let ncols = Array.length cols in
    List.rev_map (fun arr ->
      let rec build i acc =
        if i < 0 then acc else build (i - 1) ((cols.(i), arr.(i)) :: acc)
      in
      build (ncols - 1) []
    ) rev_rows)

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

let transaction conn f =
  let hooks_to_run = ref [] in
  let res =
    with_lock conn (fun () ->
      let depth = conn.tx_depth in
      let sp = Printf.sprintf "lyn_sp_%d" depth in
      if depth = 0 then c_exec_batch conn.db "BEGIN IMMEDIATE"
      else c_exec_batch conn.db ("SAVEPOINT " ^ sp);
      conn.tx_depth <- depth + 1;
      match f () with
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
          if depth = 0 then (
            (try c_exec_batch conn.db "ROLLBACK" with _ -> ());
            conn.commit_hooks <- [])
          else (try c_exec_batch conn.db ("ROLLBACK TO SAVEPOINT " ^ sp) with _ -> ());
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
