(** Settings from the environment, and from a .env file beside the app. The environment wins. *)

let file : (string, string) Hashtbl.t = Hashtbl.create 16

(** A settings file was there and couldn't be read: what it says of LYN_ENV isn't known, so this counts as production *)
let unread = ref false

let is_space c = c = ' ' || c = '\t'

(** The text of a settings file: UTF-8, with or without a byte order mark. A line that isn't UTF-8 is read as Latin-1, whole. *)
let decode path s =
  let n = String.length s in
  let starts p = String.starts_with ~prefix:p s in
  if starts "\xFF\xFE" || starts "\xFE\xFF" || String.contains s '\000' then failwith (path ^ " isn't a text in UTF-8 (UTF-16, perhaps): save it as UTF-8");
  if starts "\xEF\xBB\xBF" then String.sub s 3 (n - 3) else s

let latin1 l =
  if String.is_valid_utf_8 l then l
  else (
    let b = Buffer.create (2 * String.length l) in
    String.iter (fun c -> Buffer.add_utf_8_uchar b (Uchar.of_char c)) l;
    Buffer.contents b)

(** What a line gives a setting: in quotes, what is between them; else up to a # after white space. What can't be meant
    (a quote that isn't closed, more behind the closing one than a comment) is refused rather than guessed. *)
let value_of v =
  let n = String.length v in
  let rec skip i = if i < n && is_space v.[i] then skip (i + 1) else i in
  let from = skip 0 in
  if from < n && (v.[from] = '"' || v.[from] = '\'') then
    match String.index_from_opt v (from + 1) v.[from] with
    | None -> Error "its quote isn't closed"
    | Some e -> let r = skip (e + 1) in if r = n || v.[r] = '#' then Ok (String.sub v (from + 1) (e - from - 1)) else Error "there is more behind its closing quote"
  else
    (* (KEY=#x is the value #x) *)
    let rec comment i = if i >= n then n else if v.[i] = '#' && i > 0 && is_space v.[i - 1] then i else comment (i + 1) in
    Ok (String.trim (String.sub v 0 (comment 0)))

(** The settings of a text, in its order. Line ends are those of any system. *)
let parse path s =
  (* \r\n is one end, and so is a lone \r *)
  let lines = List.concat_map (fun l -> match String.split_on_char '\r' l with l when List.length l > 1 && List.nth l (List.length l - 1) = "" -> List.filteri (fun i _ -> i < List.length l - 1) l | l -> l) (String.split_on_char '\n' s) in
  List.concat
    (List.mapi
       (fun i l ->
         let l = String.trim (latin1 l) in
         let l = if String.starts_with ~prefix:"export " l || String.starts_with ~prefix:"export\t" l then String.trim (String.sub l 7 (String.length l - 7)) else l in
         match String.index_opt l '=' with
         | Some e when e > 0 && l.[0] <> '#' -> (
             let name = String.trim (String.sub l 0 e) in
             match value_of (String.sub l (e + 1) (String.length l - e - 1)) with
             | Ok v -> [ (name, v) ]
             | Error why -> failwith (Printf.sprintf "%s, line %d: %s can't be read, %s" path (i + 1) name why))
         | _ -> [])
       lines)

(** Reads a settings file, when there is one. One that is there and can't be read stops the start: LYN_ENV=production may
    be in it. *)
let load path =
  if Sys.file_exists path then
    match parse path (decode path (try In_channel.with_open_bin path In_channel.input_all with Sys_error m -> failwith (Printf.sprintf "%s can't be read: %s" path m))) with
    | l -> unread := false; List.iter (fun (k, v) -> Hashtbl.replace file k v) l
    | exception e -> unread := true; raise e

let get name = match Sys.getenv_opt name with Some v -> Some v | None -> Hashtbl.find_opt file name
let string ?(default = "") name = Option.value ~default (get name)

let int ~default name =
  match get name with
  | None | Some "" -> default
  | Some s -> ( match int_of_string_opt (String.trim s) with Some i -> i | None -> failwith (Printf.sprintf "%s is %S, which isn't a whole number" name s))

(** What runs without LYN_ENV: development under `lyno serve`, production for the program `lyno build` made *)
let fallback = ref "development"

let warned = ref ""

(** LYN_ENV, as every Lyn port reads it. A name that isn't known is production, and that is said once: a misspelled
    "prodution" must not run with the doors of development open. *)
let env () =
  match String.lowercase_ascii (String.trim (string "LYN_ENV")) with
  | "production" | "prod" -> "production"
  | _ when !unread -> "production"
  | "" -> !fallback
  | "development" | "dev" | "local" -> "development"
  | "test" | "testing" -> "test"
  | e ->
      if !warned <> e then (
        warned := e;
        Log.warn "LYN_ENV is %S, which isn't a name Lyn knows (production, development or test): this runs as production" e);
      "production"

let production () = env () = "production"

let made = lazy (Crypto.random_hex 32)

(** What cookies and links are signed with. In production it has to be given; elsewhere one is kept in .lyn-cache. *)
let key () =
  match get "APP_KEY" with
  | Some k when k <> "" ->
      if production () then (
        let seen = Hashtbl.create 16 in
        String.iter (fun c -> Hashtbl.replace seen c ()) k;
        if String.length k < 32 || Hashtbl.length seen < 8 then failwith "APP_KEY is too easy to guess: make one with `lyno key`");
      k
  | _ -> if production () then failwith "APP_KEY is missing: make one with `lyno key` and put it in the environment" else Lazy.force made
