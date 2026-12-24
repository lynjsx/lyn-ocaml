(** Texts of any origin made fit for Studio: valid UTF-8, cut without half a character, and without secrets. The one
    place that takes secrets out of messages: a driver's or a program's message can repeat the address it was given,
    password included. The same rules in every Lyn port (lyn-php's src/Dev/Mask.php). *)

let hidden = "••••••••"

(* ---- names of secrets ---- *)

let sensitive_words = [ "password"; "passwd"; "pwd"; "passphrase"; "secret"; "token"; "apikey"; "privatekey"; "credential"; "authorization"; "creditcard"; "cardnumber"; "cvv" ]

let is_letter c = match c with 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false
let is_digit c = c >= '0' && c <= '9'

(** Whether a name is one of something secret: apiKey, api_key and API-KEY alike; "ssn" only as a word (not className) *)
let sensitive k =
  let low = String.lowercase_ascii k in
  let bare = String.of_seq (Seq.filter (fun c -> is_letter c || is_digit c) (String.to_seq low)) in
  let n = String.length k in
  let rec ssn from =
    match Http.find low "ssn" from with
    | None -> false
    | Some i -> ((i = 0 || not (is_letter k.[i - 1])) && (i + 3 >= n || not (is_letter k.[i + 3]))) || ssn (i + 1)
  in
  List.exists (fun w -> Http.find bare w 0 <> None) sensitive_words || String.ends_with ~suffix:"_key" low || ssn 0

(** The same, asking once for each name: one statement can have the same few in thousands of places *)
let sensitives () =
  let asked = Hashtbl.create 64 in
  fun k -> match Hashtbl.find_opt asked k with Some x -> x | None -> let x = sensitive k in Hashtbl.replace asked k x; x

(* ---- cutting ---- *)

(** At most this many bytes of a UTF-8 text, then an ellipsis when there was more *)
let cut_bytes n s =
  if String.length s <= n then s
  else
    let rec back i = if i > 0 && Char.code s.[i] land 0xC0 = 0x80 then back (i - 1) else i in
    String.sub s 0 (back n) ^ "…"

(** The start of a text of any origin and size: valid UTF-8, at most n bytes of it, then an ellipsis when there was
    more, and whether there was. The rest is never looked at, so a mail of many megabytes costs no more memory than what
    is kept of it. *)
let start n s =
  (* (4 more: a character that is cut there is behind the limit) *)
  let head = Json.sanitize_utf8 (if String.length s > n + 4 then String.sub s 0 (n + 4) else s) in
  (cut_bytes n head, String.length s > n || String.length head > n)

(** At most this many characters of a UTF-8 text, then an ellipsis when there was more *)
let cut n s =
  if String.length s <= n then s
  else
    let len = String.length s in
    let rec go i left = if i >= len then s else if left = 0 then String.sub s 0 i ^ "…" else go (i + Uchar.utf_decode_length (String.get_utf_8_uchar s i)) (left - 1) in
    go 0 n

(* ---- which settings are secret ---- *)

let secret_key k =
  let k = String.uppercase_ascii k in
  List.exists (fun p -> Http.find k p 0 <> None) [ "SECRET"; "KEY"; "PASSWORD"; "PASS"; "TOKEN"; "AUTH"; "PRIVATE"; "CREDENTIAL"; "DSN"; "WEBHOOK" ]

(** A path of the shell's, or a folder: the app's own is in the message of each error in its files *)
let is_path k v = List.mem k [ "PWD"; "OLDPWD"; "SSH_AUTH_SOCK" ] || (v.[0] = '/' && try Sys.is_directory v with Sys_error _ -> false)

(** The values of the settings that are secret: those of .env and of the environment. One of three characters is in
    every text, so it isn't looked for. *)
let secret_values () =
  let env = List.filter_map (fun s -> match String.index_opt s '=' with Some i -> Some (String.sub s 0 i, String.sub s (i + 1) (String.length s - i - 1)) | None -> None) (Array.to_list (Unix.environment ())) in
  let all = Hashtbl.fold (fun k v l -> (k, v) :: l) Config.file env in
  (* (also as Printexc writes a text that an exception carries) *)
  List.concat_map (fun (k, v) -> if String.length v >= 4 && secret_key k && not (is_path k v) then [ v; Http.url_encode v; String.escaped v ] else []) all

(** The text with each of these replaced, the longest first where several begin *)
let replace (pairs : (string * string) list) s =
  let pairs = List.sort_uniq (fun (a, _) (b, _) -> match compare (String.length b) (String.length a) with 0 -> compare a b | c -> c) (List.filter (fun (a, _) -> a <> "") pairs) in
  if pairs = [] then s
  else
    let first = Array.make 256 [] in
    List.iter (fun ((a, _) as p) -> let c = Char.code a.[0] in first.(c) <- first.(c) @ [ p ]) pairs;
    let n = String.length s in
    let b = Buffer.create n in
    let at i a = let l = String.length a in i + l <= n && (let rec same j = j = l || (s.[i + j] = a.[j] && same (j + 1)) in same 1) in
    let rec go i =
      if i < n then
        match List.find_opt (fun (a, _) -> at i a) first.(Char.code s.[i]) with
        | Some (a, by) -> Buffer.add_string b by; go (i + String.length a)
        | None -> Buffer.add_char b s.[i]; go (i + 1)
    in
    go 0;
    Buffer.contents b

(* ---- addresses ---- *)

let space c = c = ' ' || (c >= '\t' && c <= '\r')

(** Whether text ends with a quote that closes: one at the start, or after a sign (dsn=':secret@host'), opens *)
let quote_ends text =
  let quote c = c = '"' || c = '\'' in
  let n = String.length text in
  if n = 0 || not (quote text.[n - 1]) then false
  else
    (* (also one with a backslash before it, in JSON that is a text of other JSON) *)
    let rec name i = if i > 0 && (quote text.[i - 1] || text.[i - 1] = '\\') then name (i - 1) else i in
    let i = name n in
    i > 0 && not (String.contains "(<[{=,;:`" text.[i - 1])

(** A word without what an address in it has before its last @ (S3cr/et@1 is a password somebody has):
    redis://app:secret@host, and app:secret@host as many clients are given it. ann@x.example has no password and stays. *)
let address word =
  match String.rindex_opt word '@' with
  | None -> word
  | Some at -> (
      let before = String.sub word 0 at and rest = String.sub word at (String.length word - at) in
      match Http.find before "://" 0 with
      | Some i -> String.sub before 0 (i + 3) ^ hidden ^ rest
      | None ->
          (* the first colon with something behind it; not one after a closing quote, as in {"id":7,"to":"ann@x.example"} *)
          let rec from i =
            match String.index_from_opt before i ':' with
            | None -> word
            | Some c when c = at - 1 || quote_ends (String.sub before (max 0 (c - 8)) (min 8 c)) -> from (c + 1)
            | Some c ->
                let rec user j = if j > 0 && not (String.contains "\"'`(<[{=,;" before.[j - 1]) then user (j - 1) else j in
                String.sub before 0 (user c) ^ hidden ^ rest
          in
          from 0)

(** f of each word, the white space between them as it was *)
let each_word f s =
  let n = String.length s in
  let b = Buffer.create n in
  let rec run i want = if i < n && space s.[i] = want then run (i + 1) want else i in
  let rec go i =
    if i < n then (
      let gap = run i true in
      Buffer.add_string b (String.sub s i (gap - i));
      let e = run gap false in
      if e > gap then Buffer.add_string b (f (String.sub s gap (e - gap)));
      go e)
  in
  go 0;
  Buffer.contents b

(** The values of password=, passwd= and pwd= *)
let assignments s =
  let n = String.length s in
  let low = String.lowercase_ascii s in
  let b = Buffer.create n in
  (* (not a letter of another alphabet, nor a sign such as a quotation mark: “password=…”) *)
  let word c = is_letter c || is_digit c || c = '_' in
  let rec skip f i = if i < n && f s.[i] then skip f (i + 1) else i in
  let value i = (* where the value that starts here ends *)
    if i >= n then i
    else match s.[i] with
      | ('"' | '\'') as q -> ( match String.index_from_opt s (i + 1) q with Some e -> e + 1 | None -> n)
      | _ -> skip (fun c -> not (space c || String.contains ";,&)" c)) i
  in
  let rec go i =
    if i < n then
      let named =
        if low.[i] <> 'p' || (i > 0 && word low.[i - 1]) then None
        else List.find_map (fun k -> let l = String.length k in if i + l <= n && String.sub low i l = k then
            let eq = skip space (i + l) in
            if eq < n && s.[eq] = '=' then (let from = skip space (eq + 1) in let e = value from in if e > from then Some (from, e) else None) else None
          else None) [ "password"; "passwd"; "pwd" ]
      in
      match named with
      | Some (from, e) -> Buffer.add_string b (String.sub s i (from - i)); Buffer.add_string b hidden; go e
      | None -> Buffer.add_char b s.[i]; go (i + 1)
  in
  go 0;
  Buffer.contents b

(* ---- secrets in an address, and in an address in it ---- *)

(* what ends a name or a value of a query, also of one in a page or in JSON *)
let ends_value c = space c || String.contains "&;#\"'<>" c

(** s with by name value instead of the value of each name=value behind a ?, & or ; *)
let query by s =
  let n = String.length s in
  let b = Buffer.create n in
  let rec skip f i = if i < n && f s.[i] then skip f (i + 1) else i in
  let rec go i =
    if i < n then (
      Buffer.add_char b s.[i];
      if String.contains "?&;" s.[i] then (
        let e = skip (fun c -> not (c = '=' || c = '?' || ends_value c)) (i + 1) in
        if e > i + 1 && e < n && s.[e] = '=' then (
          let stop = skip (fun c -> not (ends_value c)) (e + 1) in
          Buffer.add_string b (String.sub s (i + 1) (e - i));
          if stop > e + 1 then Buffer.add_string b (by (String.sub s (i + 1) (e - i - 1)) (String.sub s (e + 1) (stop - e - 1)));
          go stop)
        else go (i + 1))
      else go (i + 1))
  in
  go 0;
  Buffer.contents b

let decoded s = Http.url_decode ~plus:false s

(** What is secret in a value that is an address: the values of secret names in its query, however often it is encoded, and
    those of an address with a password in it. None when it is encoded more often than any program does it: then what it says isn't known. *)
let held value =
  let found = ref [] in
  let look s =
    ignore (query (fun k v -> (if v <> hidden && sensitive (decoded k) then found := v :: !found); v) s);
    each_word (fun w -> (match Http.find w "://" 0 with
      | Some i -> (match String.rindex_opt w '@' with
          | Some at when at > i + 3 -> let who = String.sub w (i + 3) (at - i - 3) in
              if who <> hidden then Option.iter (fun c -> found := String.sub who (c + 1) (String.length who - c - 1) :: !found) (String.index_opt who ':')
          | _ -> ())
      | None -> ()); w) s |> ignore
  in
  let rec go i s = look s; let d = decoded s in if d = s then Some !found else if i = 0 then None else go (i - 1) d in
  if String.contains value '%' || String.contains value '=' || String.contains value '@' then go 4 value else Some []

let holds_secret value = held value <> Some []

(** An address without the values of secret names in its query (/reset?token=), nor those of an address in it
    (/login?next=/reset?token=) *)
let url = query (fun k v -> if sensitive (decoded k) || holds_secret v then hidden else v)

(** A text whose words may be addresses, without their secrets; a word that holds one in another way is hidden whole *)
let addresses = each_word (fun w ->
  if not (String.contains w '=' || String.contains w '@' || String.contains w '%') then w
  else let w = address (url w) in if holds_secret w then hidden else w)

(* ---- messages ---- *)

(** The message without the user and password of an address (also one that can't be parsed, or without a scheme), the
    values of password= and the like, and the values of secret settings *)
let secrets s = Json.sanitize_utf8 s |> replace (List.map (fun v -> (v, hidden)) (secret_values ())) |> addresses |> assignments

(** What secrets leaves of a message, at most 1,000 characters of it. More than 64 KiB of one isn't even looked at. *)
let message s = cut 1000 (secrets (fst (start 65536 s)))

(** What a page for the developer says of an error: longer than a message, with where it came from *)
let page s = secrets (fst (start 65536 s))

(** What an exception says, without the constructor of the usual ones *)
let text_of = function
  | Fail.Refused m | Failure m | Invalid_argument m | Sys_error m | Fail.Denied (_, m) -> m
  | Unix.Unix_error (e, f, "") -> f ^ ": " ^ Unix.error_message e
  | Unix.Unix_error (e, _, what) -> what ^ ": " ^ Unix.error_message e
  | e -> Printexc.to_string e

let error e = message (text_of e)
