(** What the server says, on standard error: one line each, so that nothing in a message can look like another line *)

let lock = Mutex.create ()
let quiet = ref false

let line level msg =
  if not !quiet then (
    let t = Unix.gmtime (Unix.time ()) in
    let msg = String.concat "\\n" (String.split_on_char '\n' msg) in
    let msg = String.map (fun c -> if Char.code c < 32 then ' ' else c) msg in
    Mutex.lock lock;
    Printf.eprintf "%04d-%02d-%02dT%02d:%02d:%02dZ %s %s\n%!" (t.tm_year + 1900) (t.tm_mon + 1) t.tm_mday t.tm_hour t.tm_min t.tm_sec level msg;
    Mutex.unlock lock)

let last : (string, float) Hashtbl.t = Hashtbl.create 8

(** Something that every request would say again: once a minute for each key *)
let now_and_then key msg =
  Mutex.lock lock;
  let t = Unix.gettimeofday () in
  let due = match Hashtbl.find_opt last key with Some before -> t -. before >= 60. || t < before | None -> true in
  if due then Hashtbl.replace last key t;
  Mutex.unlock lock;
  if due then line "error" msg

let info fmt = Printf.ksprintf (line "info") fmt
let warn fmt = Printf.ksprintf (line "warn") fmt
let error fmt = Printf.ksprintf (line "error") fmt
