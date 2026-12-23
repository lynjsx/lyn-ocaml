(** `lyno serve`: builds the app, runs it, and does both again when a file changes. It holds the port itself, so a
    visitor who comes in between waits a moment, and one who comes while there is a mistake sees it. *)

open Build

type app = { pid : int; said : string list ref; mutable ended : bool; reader : Thread.t }

let keep n l = List.filteri (fun i _ -> i < n) l

let absolute p = if Filename.is_relative p then Filename.concat (Sys.getcwd ()) p else p

let start exe socket build : app =
  let r, w = Unix.pipe ~cloexec:true () in
  let env = Array.append (Array.of_list (List.filter (fun s -> not (String.starts_with ~prefix:"LYN_SOCKET=" s || String.starts_with ~prefix:"LYN_BUILD=" s || String.starts_with ~prefix:"LYN_GRAPH=" s || String.starts_with ~prefix:"LYN_STUDIO_DATA=" s || String.starts_with ~prefix:"LYN_LYNO=" s)) (Array.to_list (Unix.environment ()))))
    [| "LYN_SOCKET=1"; "LYN_BUILD=" ^ build; "LYN_GRAPH=" ^ absolute (Graph.file "."); "LYN_STUDIO_DATA=" ^ absolute (Studio_data.file "."); "LYN_LYNO=" ^ Sys.executable_name |] in
  let pid = Unix.create_process_env exe [| exe |] env socket Unix.stdout w in
  Unix.close w;
  let said = ref [] in
  let listen () =
    let ic = Unix.in_channel_of_descr r in
    (try
       while true do
         let l = input_line ic in
         if l <> "lyno: ready" then (prerr_endline l; said := keep 40 (l :: !said))
       done
     with End_of_file | Sys_error _ -> ());
    close_in_noerr ic
  in
  { pid; said; ended = false; reader = Thread.create listen () }

let stop a =
  if not a.ended then (
    (try Unix.kill a.pid Sys.sigterm with Unix.Unix_error _ -> ());
    let rec wait n = match Unix.waitpid [ WNOHANG ] a.pid with
      | 0, _ -> if n = 0 then ((try Unix.kill a.pid Sys.sigkill with Unix.Unix_error _ -> ()); ignore (Unix.waitpid [] a.pid)) else (Thread.delay 0.02; wait (n - 1))
      | _ -> ()
      | exception Unix.Unix_error _ -> ()
    in
    wait 150;
    a.ended <- true);
  Thread.join a.reader

(** Files whose change makes a new program: their names and times *)
let snapshot root =
  let out = Buffer.create 1024 in
  let rec walk dir =
    let names = try Sys.readdir (Filename.concat root dir) with Sys_error _ -> [||] in
    Array.sort compare names;
    Array.iter (fun n ->
        let rel = if dir = "" then n else dir ^ "/" ^ n in
        let ext = Filename.extension n in
        if n.[0] <> '.' && n.[0] <> '_' || rel = ".env" then
          match Unix.stat (Filename.concat root rel) with
          | { st_kind = S_DIR; _ } -> if not (dir = "" && List.mem n Project.skipped) then walk rel
          | st -> if Lyn.Source_file.is n || List.mem ext [ ".ml"; ".mli" ] || rel = "lyn.json" || rel = ".env" then Printf.bprintf out "%s %f %d\n" rel st.st_mtime st.st_size
          | exception Unix.Unix_error _ -> ()) names
  in
  walk "";
  Buffer.contents out

(** Answers with the mistakes until told to stop. Only the developer reads them, without passwords and keys (an app that
    stopped may have named one); everybody else reads that something is wrong. *)
let explain socket heading text (over : bool ref) =
  let id = "error-" ^ String.sub (hash text) 0 8 in
  let shown = Lyn.Mask.page text in
  let handle (r : Lyn.Http.Request.t) =
    if not (Lyn.Server.known_host r) then Lyn.Http.Response.text ~status:403 "This server isn't known under that name"
    else if r.path = "/_lyn/hmr" && not (Lyn.Local_visitor.is_local r) then Lyn.Http.Response.text ~status:404 "Not found"
    else if r.path = "/_lyn/hmr" then Lyn.Http.Response.json (Obj [ ("code", Str id); ("css", Str "") ]) |> Lyn.Http.Response.with_header "Cache-Control" "no-store"
    else match List.assoc_opt (let p = "/_lyn/" in if String.starts_with ~prefix:p r.path then String.sub r.path 6 (String.length r.path - 6) else "") Lyn.Runtime_assets.files with
      | Some s -> Lyn.Http.Response.make ~kind:"text/javascript; charset=utf-8" s
      | None when not (Lyn.Local_visitor.is_local r) ->
          if Lyn.Page.wants_html r then Lyn.Page.plain 500 Lyn.Fail.sorry Lyn.Page.elsewhere else Lyn.Http.Response.text ~status:500 Lyn.Fail.sorry
      | None ->
          (* it reloads by itself, as every page does for the developer *)
          Lyn.Http.Response.html ~status:500
            (Printf.sprintf "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\"><title>Lyn error</title><meta name=\"lyn-hmr\" content=\"/_lyn/hmr\"><style>body{font:16px/1.5 system-ui,sans-serif;max-width:70rem;margin:8vh auto;padding:0 1.5rem}pre{white-space:pre-wrap;background:#1c1917;color:#fecaca;padding:1.2rem;border-radius:10px}</style></head><body><h1>%s</h1><pre>%s</pre><script src=\"/_lyn/lyn.js\" data-lyn-runtime></script><script src=\"/_lyn/nav.js\"></script><script src=\"/_lyn/hmr.js\"></script></body></html>" heading (Lyn.Html.escape shown))
  in
  let limits : Lyn.Http.limits = { head = 16384; body = 65536; seconds = 5.; connections = 50 } in
  Lyn.Http.serve ~until:over socket limits handle

let words n = if n = 1 then "1 mistake" else Printf.sprintf "%d mistakes" n

let main root host port =
  Sys.chdir root;
  Lyn.Config.load ".env";
  if Lyn.Config.production () then failwith "serve is for development: `lyno build` makes the program for LYN_ENV=production";
  Sys.set_signal Sys.sigpipe Signal_ignore;
  let settings = Project.load "." in
  List.iter (fun l -> prerr_endline ("lyno: " ^ l)) (Lyn.App.notices settings.config.json);
  let int k d = Lyn.Json.get_int ~default:d settings.config.json k in
  if port = None && Lyn.Config.get "PORT" = None && Lyn.Json.get settings.config.json "port" = None then prerr_endline ("lyno: " ^ Lyn.App.no_port);
  let host = match host with Some h -> h | None -> Lyn.Config.string ~default:(Lyn.Json.get_string ~default:"127.0.0.1" settings.config.json "host") "HOST" in
  let port = match port with Some p -> p | None -> Lyn.Config.int ~default:(int "port" 8080) "PORT" in
  let socket = Lyn.Server.listen host port in
  let port = match Unix.getsockname socket with ADDR_INET (_, p) -> p | _ -> port in
  let app = ref None and errors = ref None in
  let finish _ = (match !app with Some a -> (try Unix.kill a.pid Sys.sigterm with Unix.Unix_error _ -> ()) | None -> ()); exit 0 in
  Sys.set_signal Sys.sigterm (Signal_handle finish);
  Sys.set_signal Sys.sigint (Signal_handle finish);
  let halt () =
    (match !app with Some a -> stop a; app := None | None -> ());
    (match !errors with Some (over, th) -> over := true; Thread.join th; errors := None | None -> ())
  in
  let wrong heading text =
    halt ();
    (* a password that is new in .env since the start isn't shown either *)
    (try Lyn.Config.load ".env" with Failure _ -> ());
    let over = ref false in
    errors := Some (over, Thread.create (fun () -> explain socket heading text over) ())
  in
  let first = ref true in
  let current = ref "" in
  let before = ref "" in
  let build () =
    let t0 = Unix.gettimeofday () in
    (* for Studio's component graph *)
    (try Graph.write "." with Sys_error m -> prerr_endline ("lyno: the component graph can't be written: " ^ m));
    match make "." with
    (* only the first build: the library is looked for once *)
    | exception No_tools m -> prerr_endline ("lyno: " ^ m); exit 1
    | made ->
    (* for Studio: where everything is, and how this build went *)
    (let now = snapshot "." in
     let lines s = List.filter (( <> ) "") (String.split_on_char '\n' s) in
     let old = lines !before in
     let changed = List.length (List.filter (fun l -> not (List.mem l old)) (lines now)) in
     before := now;
     let t1 = Unix.gettimeofday () in
     let tm = Unix.localtime t1 in
     let compile : Lyn.Json.t =
       Obj
         [ ("durationMs", Float (Float.round ((t1 -. t0) *. 100000.) /. 100.)); ("compiledFiles", Lyn.Json.int (min changed (List.length made.project.units))); ("totalFiles", Lyn.Json.int (List.length made.project.units));
           ("time", Str (Printf.sprintf "%02d:%02d:%02d" tm.tm_hour tm.tm_min tm.tm_sec)); ("timestamp", Float t1) ]
     in
     try Studio_data.write ~compile "." made.project with Sys_error m -> prerr_endline ("lyno: Studio's data can't be written: " ^ m));
    match made with
    | { program = Some exe; _ } ->
        let id = String.sub (read_key exe) 0 12 in
        if id <> !current || !app = None then (
          halt ();
          app := Some (start (if Filename.is_relative exe then Filename.concat (Sys.getcwd ()) exe else exe) socket id);
          current := id);
        if !first then Printf.printf "Listening on %s\n%!" (Lyn.Server.show host port)
        else Printf.printf "Built in %.1f s\n%!" (Unix.gettimeofday () -. t0);
        first := false
    | { project; _ } ->
        let l = List.map say project.problems in
        let text = String.concat "\n" l in
        prerr_endline text; Printf.eprintf "%s\n%!" (words (List.length l));
        if !first then Printf.printf "Listening on %s\n%!" (Lyn.Server.show host port);
        first := false; current := "";
        wrong "This doesn't compile yet" text
  in
  let seen = ref (snapshot ".") in
  build ();
  while true do
    Thread.delay 0.25;
    let now = snapshot "." in
    if now <> !seen then (
      (* an editor may be writing still *)
      let rec still s = Thread.delay 0.05; let n = snapshot "." in if n <> s then still n else n in
      seen := still now;
      build ())
    else
      match !app with
      | Some a when not a.ended -> (
          match Unix.waitpid [ WNOHANG ] a.pid with
          | 0, _ -> ()
          | _ -> a.ended <- true; Thread.join a.reader;
              let said = List.rev (keep 12 !(a.said)) in
              prerr_endline "The app stopped. It starts again after the next change."; app := None; current := "";
              wrong "The app stopped" (if said = [] then "It didn't say why." else String.concat "\n" said)
          | exception Unix.Unix_error _ -> ())
      | _ -> ()
  done
