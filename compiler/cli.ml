(** The commands of lyno *)

let version = Lyn.Port_info.version

type command = { name : string; args : string; opts : string list (* with = at the end when a value comes with it *); most : int (* other words *); what : string }

let commands =
  let c name args opts most what = { name; args; opts; most; what } in
  [ c "new" "<dir> [--minimal|--api|--saas] [--ext=lyno|lml]" [ "--default"; "--minimal"; "--api"; "--saas"; "--preset="; "--ext=" ] 1 "a new app; without an option it has sign-in and a dashboard";
    c "serve" "[dir] [--port 8080] [--host 127.0.0.1]" [ "--port="; "--host=" ] 1 "runs it, and again after each change";
    c "check" "[dir]" [] 1 "says what is wrong, with file and line";
    c "build" "[dir]" [] 1 "makes dist/: the program and public/";
    c "test" "[dir]" [] 1 "runs tests/*.ml";
    c "clear" "[dir]" [] 1 "deletes .lyn-cache, where what was compiled is";
    c "graph" "[dir]" [] 1 "the components, their props and contexts, as JSON (Studio draws it)";
    c "migrate" "[dir]" [ "--rollback"; "--back" ] 1 "runs the migrations not run yet (database/migrations)";
    c "migrate:rollback" "[dir]" [] 1 "undoes the last ones it ran together (also: migrate --rollback)";
    c "migrate:status" "[dir]" [] 1 "which have run";
    c "make:page" "<name> [dir]" [] 2 "a new page: about, shop/price-list, teas/[id]";
    c "make:component" "<Name> [dir]" [] 2 "a new component";
    c "make:migration" "<name> [dir]" [] 2 "a new migration: create_notes";
    c "make:crud" "<Model> [field:type ...] [dir]" [ "--fields="; "--auth"; "--public"; "--virtual"; "--force" ] 60 "a page to list, edit and delete the rows of a table, for who is signed in; --public: for everybody";
    c "ui:list" "" [] 0 "the components of the UI kit";
    c "ui:add" "<Name>|--all [dir]" [ "--all" ] 2 "copies one, or all, into the components folder";
    c "schedule:list" "[dir]" [] 1 "the functions with [@schedule]";
    c "schedule:run" "[dir]" [] 1 "runs those that are due in this minute";
    c "queue:work" "[dir] [--once]" [ "--once" ] 1 "does the jobs of the queue";
    c "queue:failed" "[dir]" [] 1 "the jobs that failed for good";
    c "key" "" [] 0 "makes an APP_KEY";
    c "lsp" "" [ "--stdio" ] 0 "for an editor: the mistakes while you type";
    c "version" "" [] 0 "its version";
    c "help" "" [] 0 "this list" ]

let help =
  "lyno " ^ version ^ " - web apps in OCaml and markup\n\n"
  ^ String.concat "" (List.map (fun c -> Printf.sprintf "  lyno %-50s %s\n" (String.trim (c.name ^ " " ^ c.args)) c.what) commands)

let stop m = prerr_endline ("lyno: " ^ m); exit 2

let problems (p : Project.t) =
  List.iter (fun x -> print_endline (Build.say x)) p.problems;
  print_endline (match List.length p.problems with 0 -> "No mistakes" | n -> Serve.words n)

let rec copy from into =
  match (Unix.lstat from).st_kind with
  | S_DIR -> Lyn.Sql.mkdir into; Array.iter (fun n -> if n.[0] <> '.' then copy (Filename.concat from n) (Filename.concat into n)) (Sys.readdir from)
  | S_REG -> let s = Project.read_file from in let oc = open_out_bin into in output_string oc s; close_out oc
  | _ -> Printf.eprintf "left out, since it isn't a file: %s\n" from

(** tests/*.ml in the order of their names, each a module of its own *)
let tests root (_ : Project.t) =
  let dir = Filename.concat root "tests" in
  let names = try List.filter (fun n -> Filename.extension n = ".ml") (List.sort compare (Array.to_list (Sys.readdir dir))) with Sys_error _ -> [] in
  if names = [] then stop "There are no tests: they are tests/*.ml";
  List.mapi (fun i n -> (Printf.sprintf "Test__%d" i, Printf.sprintf "module Test = Lyn.Test;;\n# 1 \"tests/%s\"\n%s" n (Project.read_file (Filename.concat dir n)))) names
  @ [ ("Tests__", "let () = Lyn.Test.main ()\n") ]

(* what copy would take of a folder: paths of files *)
let rec files dir =
  match Sys.readdir dir with
  | exception Sys_error _ -> []
  | names ->
      List.concat_map
        (fun n -> if n.[0] = '.' then [] else let f = Filename.concat dir n in match (Unix.lstat f).st_kind with S_DIR -> files f | S_REG -> [ f ] | _ -> [])
        (List.sort compare (Array.to_list names))

(** What an earlier build copied into dist/ and the app has no more goes: an old migration would still run on the server,
    and an old file would be served. Only those: a file that isn't from a build may be the app's data. *)
let tidy d dist folders =
  let list = Filename.concat (Project.cache_dir d) "dist.txt" in
  let before = try String.split_on_char '\n' (Project.read_file list) with Sys_error _ -> [] in
  let folders = List.filter (fun f -> f <> "" && Filename.is_relative f && not (List.mem ".." (String.split_on_char '/' f))) folders in
  let under root = let n = String.length root + 1 in List.concat_map (fun f -> List.map (fun p -> String.sub p n (String.length p - n)) (files (Filename.concat root f))) folders in
  let now = under d in
  List.iter
    (fun f ->
      if not (List.mem f now) then
        if List.mem f before then Sys.remove (Filename.concat dist f)
        else Printf.eprintf "lyno: dist/%s isn't in the app's folder: remove it, unless the running app made it\n" f)
    (under dist);
  Build.write list (String.concat "\n" now)

(** lyno build: dist/ with the program and what it reads *)
let dist d =
  let m = Build.make d in
  match m.program with
  | None -> problems m.project; exit 1
  | Some exe ->
      let dist = Filename.concat d "dist" in
      Lyn.Sql.mkdir dist;
      let app = Filename.concat dist "app" in
      let oc = open_out_gen [ Open_wronly; Open_creat; Open_trunc; Open_binary ] 0o755 (app ^ ".new") in
      output_string oc (Project.read_file exe); close_out oc;
      Sys.rename (app ^ ".new") app;
      let pub = Lyn.Json.get_string ~default:"public" m.project.config.json "public" in
      if Sys.file_exists (Filename.concat d pub) then copy (Filename.concat d pub) (Filename.concat dist pub);
      (* the migrations run where the program runs *)
      let migrations = Lyn.Json.get_string ~default:"database/migrations" m.project.config.json "migrations" in
      if Filename.is_relative migrations && Sys.file_exists (Filename.concat d migrations) then copy (Filename.concat d migrations) (Filename.concat dist migrations);
      tidy d dist [ pub; migrations ];
      Printf.printf "%s\n" app

(** What was said behind a command: its options with their values, and the other words *)
let read c args =
  let refuse a = stop (Printf.sprintf "%s: %s isn't understood. Usage: lyno %s (see lyno help)" c.name a (String.trim (c.name ^ " " ^ c.args))) in
  let rec go opts words = function
    | [] -> (List.rev opts, List.rev words)
    | a :: rest when a = "" || a.[0] <> '-' -> if List.length words < c.most then go opts (a :: words) rest else refuse a
    | a :: rest -> (
        let name, value = match String.index_opt a '=' with Some i -> (String.sub a 0 i, Some (String.sub a (i + 1) (String.length a - i - 1))) | None -> (a, None) in
        match (value, rest) with
        | None, _ when List.mem name c.opts -> go ((name, "") :: opts) words rest
        | Some v, _ when List.mem (name ^ "=") c.opts -> go ((name, v) :: opts) words rest
        | None, v :: rest when List.mem (name ^ "=") c.opts -> go ((name, v) :: opts) words rest
        | _ -> refuse a)
  in
  go [] [] args

let usage c = stop (Printf.sprintf "Usage: lyno %s %s" c.name c.args)

let json_list : Lyn.Json.t -> Lyn.Json.t list = function Arr l -> l | _ -> []

(** Its settings, as the running app has them *)
let settings d =
  Sys.chdir d;
  Lyn.Config.load ".env";
  let j = match Lyn.Json.parse (Project.read_file "lyn.json") with Ok j -> j | Error e -> failwith ("lyn.json: " ^ e) in
  Lyn.App.set j;
  List.iter (fun l -> prerr_endline ("lyno: " ^ l)) (Lyn.App.notices j)

let migrate d what =
  settings d;
  match what with
  | `Status ->
      (* (looking makes no database) *)
      Lyn.Sql.on_open := (fun () -> ());
      let all = if Lyn.Studio.connected () then json_list (Lyn.Migrator.status ()) else List.map (fun n -> Lyn.Json.Obj [ ("migration", Str n); ("status", Str "pending") ]) (Lyn.Migrator.files ()) in
      List.iter (fun m -> Printf.printf "%-8s %s\n" (Lyn.Json.get_string m "status") (Lyn.Json.get_string m "migration")) all;
      if all = [] then print_endline "No migrations"
  | (`Run | `Back) as what ->
      Lyn.Sql.on_open := (fun () -> ());
      let names = if what = `Back then Lyn.Migrator.rollback () else Lyn.Migrator.migrate () in
      if names = [] then print_endline (if what = `Back then "Nothing to undo" else "Nothing to run")
      else List.iter (fun n -> Printf.printf "%s %s\n" (if what = `Back then "undone" else "ran") n) names

(** Has the app's own program do something: only it knows the app's tasks and jobs *)
let ask d command =
  let m = Build.make d in
  match m.program with
  | None -> problems m.project; exit 1
  | Some exe ->
      let exe = if Filename.is_relative exe then Filename.concat (Sys.getcwd ()) exe else exe in
      Sys.chdir d;
      (* in development, as under lyno serve *)
      if Sys.getenv_opt "LYN_ENV" = None then (Lyn.Config.load ".env"; if Lyn.Config.get "LYN_ENV" = None then Unix.putenv "LYN_ENV" "development");
      Unix.putenv "LYN_COMMAND" command;
      Unix.execv exe [| exe |]

let queue_failed d =
  settings d;
  if Lyn.Sql.path () = ":memory:" then failwith "This app keeps its database in memory, so no other program can see its jobs";
  let l = if Lyn.Studio.connected () && Lyn.Queue.there () then json_list (Lyn.Queue.failed 200) else [] in
  List.iter
    (fun j -> Printf.printf "  %-6d %-28s %d times  %s\n" (Lyn.Json.get_int j "id") (Lyn.Json.get_string j "name") (Lyn.Json.get_int j "attempts") (Lyn.Json.get_string j "error_message"))
    l;
  if l = [] then print_endline "No failed jobs"

(** Deletes what was compiled. Only a cache folder of its own: "cache" in lyn.json may name one with other things in it. *)
let clear d =
  let cache = Project.cache_dir d in
  if Filename.basename cache <> ".lyn-cache" then failwith (Printf.sprintf "lyn.json names %s as the cache folder: delete it yourself if there is nothing else in it" cache);
  let rec remove p =
    match Unix.lstat p with
    | { st_kind = S_DIR; _ } -> Array.iter (fun n -> remove (Filename.concat p n)) (Sys.readdir p); Unix.rmdir p
    | _ -> Unix.unlink p
    | exception Unix.Unix_error (ENOENT, _, _) -> () in
  remove cache;
  Printf.printf "%s is empty\n" cache

let ui_add d name =
  settings d;
  let dir = Lyn.App.it.components in
  let there n = Sys.file_exists (Lyn.Ui_kit.target dir n) in
  let add n = Printf.printf "Added %s\n" (Lyn.Ui_kit.add ~force:false dir n) in
  match name with
  | Some n -> if List.exists (fun (k : Lyn.Ui_kit.kit) -> String.lowercase_ascii k.name = String.lowercase_ascii n && there k.name) Lyn.Ui_kit.catalog then failwith (n ^ " is already there") else add n
  | None -> List.iter (fun (k : Lyn.Ui_kit.kit) -> if there k.name then Printf.printf "%s is already there\n" (Lyn.Ui_kit.target dir k.name) else add k.name) Lyn.Ui_kit.catalog

let run argv =
  (* a folder lyno can't write in (a read-only project, or its cache) is said as such, not as an exception *)
  let unwritable m = stop (m ^ "\n  lyno writes what it builds in lyn.json's \"cache\" folder (.lyn-cache): it has to be a folder lyno may write in") in
  let guarded f = try f () with Build.No_tools m | Failure m -> stop m | Sys_error m -> unwritable m | Unix.Unix_error (e, f, p) -> unwritable (Printf.sprintf "%s %s: %s" f p (Unix.error_message e)) in
  let here f =
    Lyn.Log.quiet := true;
    guarded f
  in
  let name, args = match List.tl (Array.to_list argv) with [] -> ("help", []) | n :: rest -> (n, rest) in
  let name = match name with "--help" | "-h" -> "help" | "--version" | "-v" -> "version" | "dev" -> "serve" | n -> n in
  if name = "demo" then (match args with [ d ] when Sys.file_exists (Filename.concat d "lyn.json") -> here (fun () -> Demo.main d dist) | _ -> stop "demo is for Studio only") else
  let c = match List.find_opt (fun c -> c.name = name) commands with Some c -> c | None -> stop (name ^ " isn't a command. See lyno help") in
  let opts, words = read c args in
  let has o = List.mem_assoc o opts and value o = List.assoc_opt o (List.rev opts) in
  (* the app's folder: a word, this one, or the nearest above it *)
  let folder at = match Where.app (Option.value ~default:"." (List.nth_opt words at)) with Ok d -> d | Error m -> prerr_endline ("lyno: " ^ m); exit 1 in
  match name with
  | "help" -> print_string help
  | "version" -> print_endline version
  | "key" -> print_endline (Lyn.Crypto.random_hex 32)
  | "lsp" -> Lyn.Log.quiet := true; Lsp.main ()
  | "new" ->
      let named = List.filter_map (fun (p, _) -> if has ("--" ^ p) then Some p else None) New.presets @ Option.to_list (value "--preset") in
      (match (words, named) with
       | [ dir ], ([] | [ _ ]) -> here (fun () -> New.make ?ext:(value "--ext") ?preset:(List.nth_opt named 0) dir)
       | _ -> usage c)
  | "serve" ->
      let port = Option.map (fun p -> match int_of_string_opt p with Some n when n >= 0 && n < 65536 -> n | _ -> stop ("not a port: " ^ p)) (value "--port") in
      let d = folder 0 in
      guarded (fun () -> Serve.main d (value "--host") port)
  | "check" ->
      let d = folder 0 in
      here (fun () -> let m = Build.make ~link:false d in problems m.project; exit (if m.project.problems = [] then 0 else 1))
  | "graph" -> let d = folder 0 in here (fun () -> print_endline (Lyn.Json.to_string (Graph.make d)))
  | "build" -> let d = folder 0 in here (fun () -> dist d)
  | "clear" -> let d = folder 0 in here (fun () -> clear d)
  | "migrate" -> let d = folder 0 in here (fun () -> migrate d (if has "--rollback" || has "--back" then `Back else `Run))
  | "migrate:rollback" -> let d = folder 0 in here (fun () -> migrate d `Back)
  | "migrate:status" -> let d = folder 0 in here (fun () -> migrate d `Status)
  | "schedule:list" | "schedule:run" -> let d = folder 0 in here (fun () -> ask d name)
  | "queue:work" -> let d = folder 0 in here (fun () -> ask d (if has "--once" then "queue:work --once" else name))
  | "queue:failed" -> let d = folder 0 in here (fun () -> queue_failed d)
  | "ui:list" -> List.iter (fun (k : Lyn.Ui_kit.kit) -> Printf.printf "  %-12s %s\n" k.name k.description) Lyn.Ui_kit.catalog
  | "ui:add" ->
      if (if has "--all" then List.length words > 1 else words = []) then usage c;
      let d = folder (if has "--all" then 0 else 1) in
      here (fun () -> ui_add d (if has "--all" then None else Some (List.hd words)))
  | "make:page" | "make:component" | "make:migration" ->
      if words = [] then usage c;
      let d = folder 1 in
      here (fun () -> settings d; Make.file name (List.hd words))
  | "make:crud" ->
      let fields, words = List.partition (fun w -> String.contains w ':') words in
      (match words with
       | ([ model ] | [ model; _ ]) when not (has "--auth" && has "--public") ->
           let d = match Where.app (Option.value ~default:"." (List.nth_opt words 1)) with Ok d -> d | Error m -> prerr_endline ("lyno: " ^ m); exit 1 in
           here (fun () -> settings d; Make.crud model ~fields:(String.concat "," (Option.to_list (value "--fields") @ fields)) ~virtual_:(has "--virtual") ~public:(has "--public") ~force:(has "--force"))
       | _ -> usage c)
  | _ (* test *) ->
      let d = folder 0 in
      here (fun () ->
          Unix.putenv "LYN_ENV" "test";
          let m = Build.make ~extra:(tests d) d in
          match m.program with
          | None -> problems m.project; exit 1
          | Some exe ->
              let exe = if Filename.is_relative exe then Filename.concat (Sys.getcwd ()) exe else exe in
              Sys.chdir d;
              Unix.execv exe [| exe |])
