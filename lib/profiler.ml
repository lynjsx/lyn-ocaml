(** Studio's profiler: the last requests the app answered in development, each with its SQL and timings. Secrets
    (passwords, tokens, cookies) are masked before anything is kept. Kept in memory and in .lyn-cache/profiler.json,
    so a rebuild doesn't empty it. *)

let most = 80
let mask = "••••••••"
let redact_headers = [ "cookie"; "set-cookie"; "authorization"; "x-csrf-token"; "x-api-key"; "proxy-authorization" ]

let sensitive_keys =
  [ "password"; "password_confirmation"; "passwd"; "pwd"; "passphrase"; "secret"; "token"; "access_token"; "refresh_token"; "api_key"; "apikey"; "private_key"; "credit_card"; "cvv"; "ssn" ]

let sensitive k =
  let k = String.lowercase_ascii k in
  List.mem k sensitive_keys || List.exists (fun s -> String.ends_with ~suffix:("_" ^ s) k) [ "password"; "secret"; "token"; "key" ]

let on = ref false
let file = ref ".lyn-cache/profiler.json"
let lock = Mutex.create ()
let entries : Json.t list ref = ref []

type query = { sql : string; bindings : Sqlite.sql_val list; rows : int; ms : float; at : float }

module Queries = Ctx.Slot (struct type t = query list ref let name = "profiler.queries" end)

(** What Sql tells about each query: kept for the request that made it *)
let trace sql bindings rows ms = match Queries.get () with Some l -> if List.length !l < 200 then l := { sql; bindings; rows; ms; at = Unix.gettimeofday () } :: !l | None -> ()

let load () =
  match In_channel.with_open_bin !file In_channel.input_all with
  | s -> ( match Json.parse s with Ok (Arr l) -> entries := l | _ -> ())
  | exception Sys_error _ -> ()

let save () =
  try
    Sql.mkdir (Filename.dirname !file);
    let tmp = !file ^ ".new" in
    Out_channel.with_open_bin tmp (fun oc -> output_string oc (Json.to_string (Arr !entries)));
    Sys.rename tmp !file
  with Sys_error _ | Unix.Unix_error _ -> ()

let start () =
  on := true;
  file := Filename.concat App.it.cache "profiler.json";
  load ();
  Sql.trace := Some trace

let clear () = Ctx.locked lock (fun () -> entries := []; save ())
let all () = Ctx.locked lock (fun () -> !entries)

let cut n s = if String.length s > n then String.sub s 0 n ^ "…" else s

let rec clean ?(depth = 0) (j : Json.t) : Json.t =
  if depth > 8 then Str "…"
  else
    match j with
    | Obj l -> Obj (List.map (fun (k, v) -> (k, if sensitive k then Json.Str mask else clean ~depth:(depth + 1) v)) l)
    | Arr l -> Arr (List.map (clean ~depth:(depth + 1)) (List.filteri (fun i _ -> i < 100) l))
    | Str s -> Str (cut 1000 s)
    | j -> j

let headers l : Json.t = Obj (List.map (fun (k, v) -> (k, Json.Str (if List.mem (String.lowercase_ascii k) redact_headers then mask else cut 500 v))) l)

let value : Sqlite.sql_val -> Json.t = function
  | Null -> Null | Int i -> Int i | Float f -> Float f | Text s -> Str (cut 200 s) | Blob b -> Str (Printf.sprintf "<%d bytes>" (String.length b))

(** An RPC's values: those whose parameter has a secret's name are masked *)
let rpc_args names (j : Json.t) : Json.t =
  let one (j : Json.t) =
    match (Json.get j "fn", Json.get j "args") with
    | Some (Str fn), Some (Arr args) ->
        let ns = names fn in
        Json.Obj
          [ ("fn", Str fn);
            ( "args",
              Arr (List.mapi (fun i a -> match List.nth_opt ns i with Some n when not (sensitive n) -> clean a | Some _ -> Json.Str mask | None -> ( match a with Json.Int _ | Float _ | Bool _ | Null -> a | _ -> Str mask)) args) ) ]
    | _ -> clean j
  in
  match Json.get j "batch" with Some (Arr l) -> Obj [ ("batch", Arr (List.map one l)) ] | _ -> one j

let secrets_of (j : Json.t) =
  let out = ref [] in
  let rec go k (j : Json.t) = match j with
    | Str s when sensitive k && s <> "" -> out := s :: !out
    | Obj l -> List.iter (fun (k, v) -> go k v) l
    | Arr l -> List.iter (go k) l
    | _ -> ()
  in
  go "" j;
  !out

(** The names of a server function's parameters, as the compiler wrote them *)
let rpc_names : (string -> string list) ref = ref (fun _ -> [])

let record (r : Http.Request.t) (a : Http.Response.t) ~route ~ms ~queries ~error ~user =
  let kind = String.lowercase_ascii (Option.value ~default:"" (Http.Request.header r "content-type")) in
  let body_json = if String.starts_with ~prefix:"application/json" kind then (match Json.parse r.body with Ok j -> Some j | Error _ -> None) else None in
  let is_rpc = r.path = "/_lyn/rpc" in
  let body : Json.t =
    match body_json with
    | Some j when is_rpc -> rpc_args !rpc_names j
    | Some j -> clean j
    | None -> if String.starts_with ~prefix:"application/x-www-form-urlencoded" kind then Obj (List.map (fun (k, v) -> (k, Json.Str (if sensitive k then mask else cut 500 v))) (Http.parse_query r.body)) else if r.body = "" then Null else Str (Printf.sprintf "<%d bytes>" (String.length r.body))
  in
  let secrets =
    (match body_json with Some j -> secrets_of j | None -> [])
    @ List.filter_map (fun (k, v) -> if sensitive k && v <> "" then Some v else None) (Http.parse_query r.body)
  in
  let binding v = match v with Sqlite.Text s when List.mem s secrets -> Json.Str mask | v -> value v in
  let total = List.fold_left (fun t q -> t +. q.ms) 0. queries in
  let akind = String.lowercase_ascii (Option.value ~default:"" (Http.Response.header a "content-type")) in
  let preview : Json.t =
    if String.starts_with ~prefix:"application/json" akind then (match Json.parse a.body with Ok j -> clean j | Error _ -> Str (cut 4096 a.body))
    else if String.starts_with ~prefix:"text/" akind then Str (cut 4096 a.body)
    else Null
  in
  let t = Unix.gettimeofday () in
  let tm = Unix.localtime t in
  let round x = Float.round (x *. 100.) /. 100. in
  let path, query = (r.path, r.query) in
  let entry : Json.t =
    Obj
      [ ("id", Str (Crypto.random_hex 4)); ("time", Str (Printf.sprintf "%02d:%02d:%02d" tm.tm_hour tm.tm_min tm.tm_sec)); ("timestamp", Float t); ("method", Str r.meth);
        ("uri", Str (if query = [] then path else path ^ "?" ^ String.concat "&" (List.map (fun (k, v) -> Http.url_encode k ^ "=" ^ Http.url_encode (if sensitive k then mask else v)) query)));
        ("path", Str path); ("ip", Str (Http.Request.ip r)); ("status", Json.int a.status); ("durationMs", Float (round ms));
        ("memoryMb", Float (round (float_of_int ((Gc.quick_stat ()).heap_words * (Sys.word_size / 8)) /. 1048576.))); ("route", route);
        ( "params",
          Obj [ ("query", Obj (List.map (fun (k, v) -> (k, Json.Str (if sensitive k then mask else v))) query)); ("route", Obj (List.map (fun (k, v) -> (k, Json.Str v)) r.params)); ("body", if is_rpc then Null else body); ("rpc", if is_rpc then body else Null) ] );
        ("headers", headers r.headers); ("context", Obj [ ("user", user); ("isImpersonating", Bool false); ("values", Obj []) ]);
        ("response", Obj [ ("status", Json.int a.status); ("size", Json.int (String.length a.body)); ("headers", headers a.headers); ("preview", preview) ]);
        ("queryCount", Json.int (List.length queries)); ("totalSqlMs", Float (round total));
        ( "queries",
          Arr
            (List.map
               (fun q ->
                 Json.Obj
                   [ ("connection", Str "sqlite"); ("sql", Str (cut 2000 q.sql)); ("bindings", Arr (List.map binding q.bindings)); ("durationMs", Float (Float.round (q.ms *. 1000.) /. 1000.));
                     ("rows", Json.int q.rows); ("time", Float q.at) ])
               (List.filteri (fun i _ -> i < 50) queries)) );
        ("error", match error with Some e -> Str e | None -> Null) ]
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
let around (r : Http.Request.t) ~user ~route answer =
  if not (wanted r) then answer ()
  else
    let l = ref [] in
    Queries.set l;
    let t0 = Unix.gettimeofday () in
    let finish a error = (try record r a ~route:(route ()) ~ms:((Unix.gettimeofday () -. t0) *. 1000.) ~queries:(List.rev !l) ~error ~user:(user ()) with _ -> ()) in
    match answer () with
    | a -> finish a (if a.Http.Response.status >= 500 then Some (Printf.sprintf "HTTP %d" a.status) else None); a
    | exception e -> finish (Http.Response.text ~status:500 "") (Some (Printexc.to_string e)); raise e
