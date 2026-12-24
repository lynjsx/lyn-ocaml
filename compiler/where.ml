(** Where the app is, how this program is called, and names for the shell *)

(* asked before any chdir: it can be a path from the folder that lyno was started in *)
let self = let real p = try Unix.realpath p with Unix.Unix_error _ -> p in real Sys.executable_name

let plain c = match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '.' | '/' | ':' | '@' | '%' | '+' | '=' | ',' -> true | _ -> false

(** For the shell, in quotes where it needs them *)
let quote s = if s <> "" && String.for_all plain s then s else Filename.quote s

(** This program as a command that works from any folder: lyno when the shell finds this very program by that name, else its
    whole path *)
let tool () =
  let runs f = match Unix.access f [ X_OK ] with () -> not (Sys.is_directory f) | exception Unix.Unix_error _ -> false in
  (* (a relative folder on the PATH is another one after a cd) *)
  let folders = List.filter (fun d -> d <> "" && not (Filename.is_relative d)) (String.split_on_char ':' (Option.value ~default:"" (Sys.getenv_opt "PATH"))) in
  match List.find_opt runs (List.map (fun d -> Filename.concat d "lyno") folders) with
  | Some f when Unix.realpath f = self -> "lyno"
  | _ -> quote self

(** The folder of the app that a command is for: dir, or the nearest one above it with a lyn.json *)
let app dir =
  match Unix.realpath dir with
  | exception Unix.Unix_error _ -> Error ("There is no folder " ^ dir)
  | start when not (Sys.is_directory start) -> Error (dir ^ " isn't a folder")
  | start ->
      let rec up d =
        if Sys.file_exists (Filename.concat d "lyn.json") then Ok (if d = start then dir else d)
        else match Filename.dirname d with
          | p when p = d -> Error (Printf.sprintf "There is no lyn.json in %s or above: %s new my-app makes an app" start (tool ()))
          | p -> up p in
      up start
