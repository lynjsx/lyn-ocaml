(** The names of new migrations: 2026_12_24_093000_create_teas.sql. The time is in UTC, and always later than that of those
    that are there, so that they run in the order in which they were made. *)

let digits s = String.for_all (fun c -> c >= '0' && c <= '9') s

(** The seconds since 1970 of a day and time in UTC *)
let seconds y m d h mi s =
  let y = if m <= 2 then y - 1 else y in
  let era = y / 400 in
  let yoe = y - (era * 400) in
  let doy = ((153 * (if m > 2 then m - 3 else m + 9)) + 2) / 5 + d - 1 in
  let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
  ((((era * 146097) + doe - 719468) * 86400) + (h * 3600) + (mi * 60) + s)

(** The time that a name begins with, or 0 *)
let time_of name =
  match String.split_on_char '_' name with
  | y :: m :: d :: t :: _ :: _ when List.map String.length [ y; m; d; t ] = [ 4; 2; 2; 6 ] && List.for_all digits [ y; m; d; t ] ->
      let part i = int_of_string (String.sub t i 2) in
      seconds (int_of_string y) (int_of_string m) (int_of_string d) (part 0) (part 2) (part 4)
  | _ -> 0

(** The path of a new one in dir *)
let path dir what =
  let there = try Array.to_list (Sys.readdir dir) with Sys_error _ -> [] in
  let newest = List.fold_left (fun a n -> max a (time_of n)) 0 there in
  let t = Unix.gmtime (float_of_int (max (int_of_float (Unix.time ())) (newest + 1))) in
  Filename.concat dir (Printf.sprintf "%04d_%02d_%02d_%02d%02d%02d_%s.sql" (t.tm_year + 1900) (t.tm_mon + 1) t.tm_mday t.tm_hour t.tm_min t.tm_sec what)

let write dir what text =
  let p = path dir what in
  Sql.mkdir dir;
  Out_channel.with_open_bin p (fun oc -> output_string oc text);
  p

(** A migration that a person writes on: create_notes, or create_notes_table, has the table already *)
let make dir name =
  let word s = s <> "" && String.for_all (fun c -> match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false) s in
  if not (word name) || String.length name > 100 then failwith (Printf.sprintf "%S isn't a name for a migration: letters, digits and _, as in create_notes" name);
  let table =
    if not (String.starts_with ~prefix:"create_" name) then ""
    else
      let t = String.sub name 7 (String.length name - 7) in
      if String.ends_with ~suffix:"_table" t && t <> "_table" then String.sub t 0 (String.length t - 6) else t in
  write dir name
    (if table <> "" then Printf.sprintf "CREATE TABLE \"%s\" (\n    id INTEGER PRIMARY KEY,\n    created_at TEXT NOT NULL DEFAULT CURRENT_TIMESTAMP\n);\n\n-- down\nDROP TABLE \"%s\";\n" table table
     else "-- ALTER TABLE notes ADD COLUMN color TEXT NOT NULL DEFAULT '';\n\n-- down\n-- ALTER TABLE notes DROP COLUMN color;\n")
