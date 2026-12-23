(** Studio's profiler: the last requests the app answered in development, each with its SQL and timings. Secrets
    (passwords, tokens, cookies) are masked before anything is kept: by the name of a parameter, header or column, in
    text that can't be parsed by what it looks like, and a value masked in one place wherever else the entry repeats it.
    Kept in memory and in .lyn-cache/profiler.json (for this user only), so a rebuild doesn't empty it. *)

let most = 80
let most_queries = 50
let mask = Mask.hidden
let redact_headers = [ "cookie"; "set-cookie"; "authorization"; "x-csrf-token"; "x-api-key"; "proxy-authorization" ]
let is_letter = Mask.is_letter
let is_digit = Mask.is_digit
let sensitive = Mask.sensitive

(* ---- what this request holds that is secret ---- *)

type secrets = (string, unit) Hashtbl.t

let remember (s : secrets) (j : Json.t) =
  let short = function "" -> () | t -> Hashtbl.replace s t () in
  match j with
  | Str t -> short t
  | Int i -> let t = Int64.to_string i in if String.length t >= 4 then short t
  | Float _ -> let t = Json.to_string j in if String.length t >= 4 then short t
  | _ -> ()

(** Remembers the values under secret names, however deep *)
let rec collect (s : secrets) ?(key = "") (j : Json.t) =
  match j with
  | Obj l -> List.iter (fun (k, v) -> collect s ~key:(if key <> "" && sensitive key then key else k) v) l
  | Arr l -> List.iter (collect s ~key) l
  | j -> (
      if key <> "" && sensitive key then remember s j
      else match j with Str t when String.length t <= 8000 -> List.iter (fun v -> remember s (Str v)) (Option.value ~default:[] (Mask.held t)) | _ -> ())

(** A text without them, as they are or as they stand in a URL, in JSON or in a page. (Not the shortest: those are in every
    text.) *)
let forget (s : secrets) text =
  if Hashtbl.length s = 0 then text
  else
    Mask.replace
      (Hashtbl.fold
         (fun t () l ->
           if String.length t < 4 then l
           else
             let json = Json.to_string (Str t) in
             List.map (fun form -> (form, mask)) [ t; Http.url_encode t; String.concat "+" (String.split_on_char ' ' (String.concat "%20" (String.split_on_char ' ' t))); String.concat "+" (List.map Http.url_encode (String.split_on_char ' ' t)); String.sub json 1 (String.length json - 2); Html.escape t ] @ l)
         s [])
      text

(* ---- text that isn't parsed ---- *)

let is_space c = c = ' ' || (c >= '\t' && c <= '\r')

(** A scanner over a text: step i b writes what it makes of the text at i to b and gives where to go on, or None to copy a
    character *)
let scan text step =
  let n = String.length text in
  let b = Buffer.create n in
  let rec go i = if i < n then match step i b with Some j -> go j | None -> Buffer.add_char b text.[i]; go (i + 1) in
  go 0;
  Buffer.contents b

let rec skip s f i = if i < String.length s && f s.[i] then skip s f (i + 1) else i
let at text s i = i + String.length s <= String.length text && String.sub text i (String.length s) = s

(** What f says about each place of a text, given what it said about those behind it. Looked up this way, what comes after a
    name is read once, not once for each name in front of it. *)
let from_back text ~last f =
  let a = Array.make (String.length text + 2) last in
  for i = String.length text - 1 downto 0 do a.(i) <- f a i done;
  a

(** Where, from a place on, the first character comes that isn't f *)
let after f text = from_back text ~last:(String.length text) (fun a i -> if f text.[i] then a.(i + 1) else i)

(** Where the quoted text that begins at a place (after its quote) ends: at its closing quote, or the end *)
let closing text = from_back text ~last:(String.length text) (fun a i -> match text.[i] with '"' -> i | '\\' -> a.(i + 2) | _ -> a.(i + 1))

(** Whether the name before a value is a secret's, also as it stands in an address (pass%77ord). One of more than 200
    characters isn't read, and counts as one. *)
let secret_name k = String.length k > 200 || sensitive (Http.url_decode ~plus:false k)

(** The name in the quotes at i, when a colon comes after it, and where what is behind that begins *)
let key text ends =
  let next = after is_space text in
  fun i ->
    if text.[i] <> '"' then None
    else
      let e = ends.(i + 1) in
      let colon = next.(e + 1) in
      if at text ":" colon then Some (String.sub text (i + 1) (min 201 (e - i - 1)), next.(colon + 1)) else None

(** The value after "password":, also one that is cut off. The end of a list or an object isn't known in broken JSON, and arguments go by
    position: all that follows is hidden then. Such lists are looked for on their own, from the first quotation mark: one
    that is missing before them turns names into what is between names. *)
let redact_json text =
  let text =
    let n = String.length text and ends = closing text in
    let key = key text ends in
    scan text (fun i b ->
        match key i with
        | None -> None
        | Some (name, v) ->
            let stop = if at text "\"" v then min n (ends.(v + 1) + 1) else skip text (fun c -> not (is_space c || String.contains ",}]\"[{" c)) v in
            if stop = v then None
            else (
              Buffer.add_string b (String.sub text i (v - i));
              Buffer.add_string b (if secret_name name then mask else String.sub text v (stop - v));
              Some stop))
  in
  let key = key text (closing text) in
  let rec list i =
    match String.index_from_opt text i '"' with
    | None -> text
    | Some i -> (
        match key i with
        | Some (name, v) when at text "[" v || at text "{" v -> if name = "args" || secret_name name then String.sub text 0 (v + 1) ^ mask else list (v + 1)
        | _ -> list (i + 1))
  in
  list 0

(** token=..., in a form or an address *)
let redact_pairs text =
  let ends c = c = '&' || c = ';' || c = '"' || c = '<' || c = '>' || is_space c in
  scan text (fun i b ->
      if not (i = 0 || text.[i - 1] = '?' || text.[i - 1] = '&' || text.[i - 1] = ';' || is_space text.[i - 1]) then None
      else
        let e = skip text (fun c -> not (c = '=' || c = '?' || ends c)) i in
        if e = i || e - i > 200 || not (at text "=" e && secret_name (String.sub text i (e - i))) then None
        else
          let stop = skip text (fun c -> not (ends c)) (e + 1) in
          if stop > e + 1 then (Buffer.add_string b (String.sub text i (e + 1 - i)); Buffer.add_string b mask; Some stop) else None)

(** name="password" and then its value: in a part of a multipart body (after an empty line), or of a field in a page *)
let redact_fields text =
  let n = String.length text in
  let at = at text in
  let word c = is_letter c || is_digit c || c = '_' in
  (* the next value or content attribute in the same tag *)
  let field =
    from_back text ~last:None (fun a i ->
        if text.[i] = '<' || text.[i] = '>' then None
        else if is_space text.[i] && at "value=\"" (i + 1) then Some (i + 8)
        else if is_space text.[i] && at "content=\"" (i + 1) then Some (i + 10)
        else a.(i + 1))
  in
  (* what comes after the next empty line *)
  let part = from_back text ~last:None (fun a i -> if text.[i] = '\n' && at "\r\n" (i + 1) then Some (i + 3) else if text.[i] = '\n' && at "\n" (i + 1) then Some (i + 2) else a.(i + 1)) in
  let rec boundary i = if i >= n || at "\r\n--" i || at "\n--" i then i else boundary (i + 1) in
  scan text (fun i b ->
      if not (text.[i] = 'n' && at "name=\"" i && (i = 0 || not (word text.[i - 1]))) then None
      else
        match String.index_from_opt text (i + 6) '"' with
        | Some e when secret_name (String.sub text (i + 6) (e - i - 6)) -> (
            let value = match field.(e + 1) with Some v -> Some (v, Option.value ~default:n (String.index_from_opt text v '"')) | None -> Option.map (fun v -> (v, boundary v)) part.(e + 1) in
            match value with
            | Some (v, stop) when stop > v -> Buffer.add_string b (String.sub text i (v - i)); Buffer.add_string b mask; Some stop
            | _ -> None)
        | _ -> None)

let hashes = [ "$2a$"; "$2b$"; "$2x$"; "$2y$"; "$argon2i$"; "$argon2id$"; "$argon2d$"; "$scrypt$"; "$lyn$pbkdf2" ]
let looks_hashed s = List.exists (fun p -> String.starts_with ~prefix:p s) hashes

(** Password hashes, and signed tokens (JWT) *)
let redact_tokens text =
  let at = at text in
  let word c = is_letter c || is_digit c || c = '_' in
  let part = after (fun c -> word c || c = '-') text in
  scan text (fun i b ->
      let hidden stop = Buffer.add_string b mask; Some stop in
      if text.[i] = '$' then
        match List.find_opt (fun p -> at p i) hashes with Some p -> hidden (skip text (fun c -> not (is_space c || String.contains "\"'<>&" c)) (i + String.length p)) | None -> None
      else if at "eyJ" i && (i = 0 || not (word text.[i - 1])) then
        let a = part.(i + 3) in
        if a > i + 3 && at "." a then let c = part.(a + 1) in if c > a + 1 && at "." c then hidden part.(c + 1) else None else None
      else None)

let redact_text s text = forget s text |> redact_json |> redact_pairs |> redact_fields |> redact_tokens

(* ---- the entries ---- *)

let on = ref false
let file = ref ".lyn-cache/profiler.json"
let lock = Mutex.create ()
let entries : Json.t list ref = ref []

type query = { sql : string; bindings : Sqlite.sql_val list; rows : int; ms : float; at : float }

(** The first queries of a request, the last one first, and how many there were in how many milliseconds *)
type asked = { mutable first : query list; mutable count : int; mutable total : float }

module Queries = Ctx.Slot (struct type t = asked let name = "profiler.queries" end)

(** What Sql tells about each query: kept for the request that made it *)
let trace sql bindings rows ms =
  match Queries.get () with
  | Some a ->
      if a.count < most_queries then a.first <- { sql; bindings; rows; ms; at = Unix.gettimeofday () } :: a.first;
      a.count <- a.count + 1;
      a.total <- a.total +. ms
  | None -> ()

let load () =
  match In_channel.with_open_bin !file In_channel.input_all with
  | s -> ( match Json.parse s with Ok (Arr l) -> entries := l | _ -> ())
  | exception Sys_error _ -> ()

let save () = try Sql.mkdir (Filename.dirname !file); Activity.write_json !file (Arr !entries) with Sys_error _ | Unix.Unix_error _ -> ()

let start () =
  on := true;
  file := Filename.concat App.it.cache "profiler.json";
  load ();
  Sql.trace := Some trace

let clear () = Ctx.locked lock (fun () -> entries := []; save ())
let all () = Ctx.locked lock (fun () -> !entries)

let cut = Mask.cut_bytes

(** A value without what stands under secret names, and without what this request has as a secret elsewhere *)
let rec clean ?(secrets = Hashtbl.create 1) ?(depth = 0) (j : Json.t) : Json.t =
  if depth > 8 then Str "…"
  else
    match j with
    | Obj l ->
        let more = List.length l - 100 in
        Obj (List.map (fun (k, v) -> (k, if sensitive k then Json.Str mask else clean ~secrets ~depth:(depth + 1) v)) (List.filteri (fun i _ -> i < 100) l) @ if more > 0 then [ ("…", Json.Str (Printf.sprintf "(%d more)" more)) ] else [])
    | Arr l -> Arr (List.map (clean ~secrets ~depth:(depth + 1)) (List.filteri (fun i _ -> i < 100) l))
    | Str s -> Str (cut 1000 (Mask.addresses (forget secrets (fst (Mask.start 8000 s)))))
    | j -> j

let headers ?(secrets = Hashtbl.create 1) l : Json.t =
  Obj (List.map (fun (k, v) -> (k, Json.Str (if List.mem (String.lowercase_ascii k) redact_headers || sensitive k then mask else cut 500 (Mask.addresses (redact_text secrets v))))) l)

let value : Sqlite.sql_val -> Json.t = function
  | Null -> Null | Int i -> Int i | Float f -> Float f | Text s -> Str (cut 200 (Mask.addresses (fst (Mask.start 800 s)))) | Blob b -> Str (Printf.sprintf "<%d bytes>" (String.length b))

(** An RPC's values: those whose parameter has a secret's name are masked, and texts whose parameter isn't known *)
let rpc_args ?(secrets = Hashtbl.create 1) names (j : Json.t) : Json.t =
  let hide a = collect secrets ~key:"secret" a; Json.Str mask in
  let one (j : Json.t) =
    match (Json.get j "fn", Json.get j "args") with
    | Some (Str fn), Some (Arr args) ->
        let ns = names fn in
        let arg i a =
          match List.nth_opt ns i with
          | Some n when not (sensitive n) -> clean ~secrets a
          | Some _ -> hide a
          | None -> ( match a with Json.Int _ | Float _ | Bool _ | Null -> a | _ -> hide a)
        in
        (* the secret ones first: another argument may repeat one *)
        List.iteri (fun i a -> ignore (arg i a)) args;
        Json.Obj [ ("fn", Str fn); ("args", Arr (List.mapi arg args)) ]
    | _ -> clean ~secrets j
  in
  match Json.get j "batch" with Some (Arr l) -> Obj [ ("batch", Arr (List.map one l)) ] | _ -> one j

(** The names of a server function's parameters, as the compiler wrote them *)
let rpc_names : (string -> string list) ref = ref (fun _ -> [])

let sql_characters = 100_000

(** A statement and its values. A value is hidden when a column it is stored in or compared with has a secret's name, when it
    is a text and one of them isn't known, when the request has it as a secret, and when it is a password's hash. *)
let query_json secrets q : Json.t =
  let kept = fst (Mask.start ((4 * sql_characters) + 4) (forget secrets q.sql)) in
  let sql = match Mask.cut sql_characters kept with s when s = kept -> s | s -> s ^ " (cut at 100,000 characters)" in
  let columns = Sql_columns.of_values q.sql (List.length q.bindings) and sensitive = Mask.sensitives () in
  let binding i (v : Sqlite.sql_val) =
    let of_ = columns.(i) in
    let text = match v with Text s -> Some s | Int n -> Some (Int64.to_string n) | _ -> None in
    let secret =
      List.exists sensitive of_
      || (match v with Text _ | Blob _ -> List.mem Sql_columns.unknown of_ | _ -> false)
      || match text with Some s -> Hashtbl.mem secrets s || looks_hashed s | None -> false
    in
    if secret && v <> Null then Json.Str mask else match value v with Str s -> Str (forget secrets s) | j -> j
  in
  Obj
    [ ("connection", Str "default"); ("sql", Str sql); ("bindings", Arr (List.mapi binding q.bindings)); ("durationMs", Float (Float.round (q.ms *. 1000.) /. 1000.)); ("rows", Json.int q.rows); ("time", Float q.at) ]

let record ?count ?total ?(impersonating = false) (r : Http.Request.t) (a : Http.Response.t) ~route ~ms ~queries ~error ~user =
  let secrets : secrets = Hashtbl.create 8 in
  let pairs l = Json.Obj (List.map (fun (k, v) -> (k, Json.Str v)) l) in
  let kind = String.lowercase_ascii (Option.value ~default:"" (Http.Request.header r "content-type")) in
  let parsed : Json.t option =
    if String.starts_with ~prefix:"application/json" kind then Result.to_option (Json.parse r.body)
    else if String.starts_with ~prefix:"application/x-www-form-urlencoded" kind then Some (pairs (Http.parse_query r.body))
    else None
  in
  let is_rpc = r.path = "/_lyn/rpc" in
  List.iter (collect secrets) ([ pairs r.query; pairs r.params; (match Json.get route "params" with Some p -> p | None -> Null) ] @ Option.to_list parsed);
  let body : Json.t =
    match parsed with
    | Some j when is_rpc -> rpc_args ~secrets !rpc_names j
    | Some j -> clean ~secrets j
    | None -> if r.body = "" then Null else Str (Printf.sprintf "<%d bytes>" (String.length r.body))
  in
  let akind = String.lowercase_ascii (Option.value ~default:"" (Http.Response.header a "content-type")) in
  let preview : Json.t =
    (* the secrets before the cut, which could leave half of one *)
    let text () = Json.Str (Mask.addresses (redact_text secrets (cut 512 (forget secrets (fst (Mask.start 65536 a.body)))))) in
    if String.starts_with ~prefix:"application/json" akind then match Json.parse a.body with Ok j -> clean ~secrets j | Error _ -> text ()
    else if String.starts_with ~prefix:"text/" akind then text ()
    else Null
  in
  let t = Unix.gettimeofday () in
  let tm = Unix.localtime t in
  let round x = Float.round (x *. 100.) /. 100. in
  let path = forget secrets r.path and hide k v = if sensitive k || Mask.holds_secret v then mask else forget secrets v in
  let entry : Json.t =
    Obj
      [ ("id", Str (Crypto.random_hex 4)); ("time", Str (Printf.sprintf "%02d:%02d:%02d" tm.tm_hour tm.tm_min tm.tm_sec)); ("timestamp", Float t); ("method", Str r.meth);
        ("uri", Str (if r.query = [] then path else path ^ "?" ^ String.concat "&" (List.map (fun (k, v) -> Http.url_encode k ^ "=" ^ (match hide k v with v when v = mask -> mask | v -> Http.url_encode v)) r.query)));
        ("path", Str path); ("ip", Str (Http.Request.ip r)); ("status", Json.int a.status); ("durationMs", Float (round ms));
        ("memoryMb", Float (round (float_of_int ((Gc.quick_stat ()).heap_words * (Sys.word_size / 8)) /. 1048576.))); ("route", clean ~secrets route);
        ("params", Obj [ ("query", clean ~secrets (pairs r.query)); ("route", clean ~secrets (pairs r.params)); ("body", if is_rpc then Null else body); ("rpc", if is_rpc then body else Null) ]);
        ("headers", headers ~secrets r.headers); ("context", Obj [ ("user", user); ("isImpersonating", Bool impersonating); ("values", Obj []) ]);
        ("response", Obj [ ("status", Json.int a.status); ("size", Json.int (String.length a.body)); ("headers", headers ~secrets a.headers); ("preview", preview) ]);
        ("queryCount", Json.int (Option.value ~default:(List.length queries) count)); ("totalSqlMs", Float (round (Option.value ~default:(List.fold_left (fun t q -> t +. q.ms) 0. queries) total)));
        ("queries", Arr (List.map (query_json secrets) (List.filteri (fun i _ -> i < most_queries) queries)));
        ("error", match error with Some e -> Str (Mask.message (forget secrets (fst (Mask.start 65536 e)))) | None -> Null) ]
  in
  Ctx.locked lock (fun () ->
      entries := List.filteri (fun i _ -> i < most) (entry :: !entries);
      save ())

(** Whether a request is one the profiler keeps: not Studio's own, nor the hot reloader's, nor a file *)
let wanted (r : Http.Request.t) =
  !on
  && not
       (List.exists (fun p -> r.path = p || String.starts_with ~prefix:(p ^ "/") r.path) [ "/_lyn/studio"; "/_lyn/hmr"; "/_lyn/live"; "/_lyn/health"; "/_lyn/admin/api/schema" ]
       || (String.starts_with ~prefix:"/_lyn/" r.path && String.ends_with ~suffix:".js" r.path))

(** Runs answer for r, and keeps what happened *)
let around (r : Http.Request.t) ~user ?(impersonating = fun () -> false) ~route answer =
  if not (wanted r) then answer ()
  else
    let asked = { first = []; count = 0; total = 0. } in
    Queries.set asked;
    let t0 = Unix.gettimeofday () in
    let finish a error =
      let ms = (Unix.gettimeofday () -. t0) *. 1000. in
      (* (what follows asks the database too, for who is signed in) *)
      let { first; count; total } = { asked with count = asked.count } in
      let safe ~default f = try f () with _ -> default in
      try record r a ~count ~total ~route:(safe ~default:Json.Null route) ~ms ~queries:(List.rev first) ~error ~user:(safe ~default:Json.Null user) ~impersonating:(safe ~default:false impersonating) with _ -> ()
    in
    match answer () with
    | a ->
        let error = if a.Http.Response.status < 500 then None else match Fail.Last.get () with Some e -> Some (Mask.text_of e) | None -> Some (Printf.sprintf "HTTP %d" a.status) in
        finish a error; a
    | exception e -> let b = Printexc.get_raw_backtrace () in finish (Http.Response.text ~status:500 "") (Some (Mask.text_of e)); Printexc.raise_with_backtrace e b
