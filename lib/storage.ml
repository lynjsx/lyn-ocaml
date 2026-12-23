(** Files the app keeps: in the folder STORAGE, or storage/ (data/files in an app made before that folder). A key is a
    path like "reports/2026.pdf"; none leads out of the folder. *)

(** Where they are without STORAGE: decided once, so that a folder made while the app runs changes nothing *)
let default = ref ""
let decide () = default := if Sys.file_exists "data/files" then "data/files" else "storage"
let root () = if !default = "" then decide (); (match Config.string "STORAGE" with "" -> !default | s -> s)

let key_ok k =
  k <> "" && String.length k <= 300
  && String.for_all (fun c -> match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' | '/' -> true | _ -> false) k
  && List.for_all (fun s -> s <> "" && s.[0] <> '.') (String.split_on_char '/' k)

let check k = if not (key_ok k) then invalid_arg (Printf.sprintf "%S isn't a key: letters, digits and - _ . /, and no part starts with a dot" k)

(** The file of a key; one that a link leads out of the folder is none *)
let file k =
  check k;
  Sql.mkdir (root ());
  let r = Unix.realpath (root ()) in
  let f = r ^ "/" ^ k in
  let rec real p = match Unix.realpath p with x -> x | exception Unix.Unix_error _ -> real (Filename.dirname p) in
  let x = real f in
  if x = r || String.starts_with ~prefix:(r ^ "/") x then f else invalid_arg "This key leads out of the storage folder"

let put k bytes =
  let f = file k in
  Sql.mkdir (Filename.dirname f);
  (* whole or not at all *)
  let t = f ^ "." ^ Crypto.random_hex 6 ^ ".part" in
  let oc = open_out_gen [ Open_wronly; Open_creat; Open_excl; Open_binary ] 0o640 t in
  (try output_string oc bytes; close_out oc; Sys.rename t f with e -> close_out_noerr oc; (try Sys.remove t with Sys_error _ -> ()); raise e)

let get k =
  let f = file k in
  if Sys.file_exists f && not (Sys.is_directory f) then (let ic = open_in_bin f in Some (Fun.protect ~finally:(fun () -> close_in ic) (fun () -> really_input_string ic (in_channel_length ic)))) else None

let get_file = get

let delete k = let f = file k in if Sys.file_exists f && not (Sys.is_directory f) then Sys.remove f

(** Keeps what someone sent under a name nobody can guess: the key *)
let save ?(folder = "uploads") (u : Http.upload) =
  let ext = String.lowercase_ascii (Filename.extension u.name) in
  let ext = if String.length ext <= 8 then ext else "" in
  let k = folder ^ "/" ^ Crypto.random_hex 16 ^ ext in
  put k u.bytes;
  k

let sign k until = Crypto.hmac_sha256_hex ~key:(Config.key ()) (Printf.sprintf "file\000%s\000%d" k until)

(** An address that gives the file to whoever has it, for some minutes *)
let url ?(minutes = 10) k =
  check k;
  let until = int_of_float (Unix.time ()) + (minutes * 60) in
  Printf.sprintf "/_lyn/files/%s?until=%d&sign=%s" k until (sign k until)

let answer (r : Http.Request.t) k =
  let get n = Option.value ~default:"" (List.assoc_opt n r.query) in
  match int_of_string_opt (get "until") with
  | Some until when key_ok k && until >= int_of_float (Unix.time ()) && Crypto.constant_time_eq (sign k until) (get "sign") -> (
      match get_file k with
      | Some s ->
          let kind = Http.sniff k s in
          let base = if List.mem kind [ "image/png"; "image/jpeg"; "image/gif"; "image/webp" ] then Http.Response.make ~kind s else Http.Response.download ~name:k ~kind s in
          Http.Response.with_header "Cache-Control" "private, no-store" base |> Http.Response.with_header "Content-Security-Policy" "default-src 'none'; sandbox"
      | None -> Http.Response.text ~status:404 "Not found")
  | _ -> Http.Response.text ~status:404 "Not found"
