(** The commands of lyno *)

let version = Lyn.Port_info.version

let help = "lyno " ^ version ^ " - web apps in OCaml and markup

  lyno new my-app             makes an app   --ext=lml names its source files .lml instead of .lyno
  lyno serve [folder]         runs it, and again after each change   --port 8080  --host 127.0.0.1
  lyno check [folder]         says what is wrong, with file and line
  lyno graph [folder]         the components, their props and contexts, as JSON (Studio draws it)
  lyno build [folder]         makes dist/: the program and public/
  lyno test [folder]          runs tests/*.ml
  lyno migrate [folder]       runs the migrations not run yet (database/migrations)   --rollback undoes the last batch
  lyno key                    makes an APP_KEY
  lyno lsp                    for an editor: the mistakes while you type
  lyno version
"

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

let run argv =
  let flag name args = let rec go = function a :: v :: rest when a = name -> (Some v, rest) | a :: rest -> let v, r = go rest in (v, a :: r) | [] -> (None, []) in go args in
  let folder = function
    | [] -> "."
    | [ d ] when d <> "" && d.[0] <> '-' -> if Sys.file_exists (Filename.concat d "lyn.json") then d else stop (d ^ " has no lyn.json, so it isn't an app's folder")
    | a :: _ -> stop (a ^ " isn't understood. See lyno help")
  in
  (* a folder lyno can't write in (a read-only project, or its cache) is said as such, not as an exception *)
  let unwritable m = stop (m ^ "\n  lyno writes what it builds in lyn.json's \"cache\" folder (.lyn-cache): it has to be a folder lyno may write in") in
  let guarded f = try f () with Build.No_tools m | Failure m -> stop m | Sys_error m -> unwritable m | Unix.Unix_error (e, f, p) -> unwritable (Printf.sprintf "%s %s: %s" f p (Unix.error_message e)) in
  let here f =
    Lyn.Log.quiet := true;
    guarded f
  in
  match List.tl (Array.to_list argv) with
  | [] | ("help" | "--help" | "-h") :: _ -> print_string help
  | ("version" | "--version") :: _ -> print_endline version
  | "migrate" :: rest ->
      let back = List.mem "--rollback" rest in
      let d = folder (List.filter (( <> ) "--rollback") rest) in
      here (fun () ->
          Sys.chdir d;
          Lyn.Config.load ".env";
          let j = match Lyn.Json.parse (Project.read_file "lyn.json") with Ok j -> j | Error e -> failwith ("lyn.json: " ^ e) in
          Lyn.App.set j;
          List.iter (fun l -> prerr_endline ("lyno: " ^ l)) (Lyn.App.notices j);
          Lyn.Sql.on_open := (fun () -> ());
          let names = if back then Lyn.Migrator.rollback () else Lyn.Migrator.migrate () in
          if names = [] then print_endline (if back then "Nothing to undo" else "Nothing to run")
          else List.iter (fun n -> Printf.printf "%s %s\n" (if back then "undone" else "ran") n) names)
  | [ "key" ] -> print_endline (Lyn.Crypto.random_hex 32)
  | [ "lsp" ] | [ "lsp"; "--stdio" ] -> Lyn.Log.quiet := true; Lsp.main ()
  | "new" :: rest ->
      (* --ext=lml, or --ext lml as the other flags have it *)
      let given, rest = List.partition (String.starts_with ~prefix:"--ext=") rest in
      let ext, rest = match given with g :: _ -> (Some (String.sub g 6 (String.length g - 6)), rest) | [] -> flag "--ext" rest in
      (match rest with
       | [ name ] when name <> "--ext" -> here (fun () -> New.make ?ext name)
       | _ -> stop "lyno new my-app [--ext=lyno|lml]")
  | "serve" :: rest ->
      let port, rest = flag "--port" rest in
      let host, rest = flag "--host" rest in
      let port = Option.map (fun p -> match int_of_string_opt p with Some n when n >= 0 && n < 65536 -> n | _ -> stop ("not a port: " ^ p)) port in
      let d = folder rest in
      guarded (fun () -> Serve.main d host port)
  | "check" :: rest ->
      let d = folder rest in
      here (fun () -> let m = Build.make ~link:false d in problems m.project; exit (if m.project.problems = [] then 0 else 1))
  | "graph" :: rest ->
      let d = folder rest in
      here (fun () -> print_endline (Lyn.Json.to_string (Graph.make d)))
  | "build" :: rest ->
      let d = folder rest in
      here (fun () -> dist d)
  | [ "demo"; d ] -> here (fun () -> Demo.main (folder [ d ]) dist)
  | "test" :: rest ->
      let d = folder rest in
      here (fun () ->
          Unix.putenv "LYN_ENV" "test";
          let m = Build.make ~extra:(tests d) d in
          match m.program with
          | None -> problems m.project; exit 1
          | Some exe ->
              let exe = if Filename.is_relative exe then Filename.concat (Sys.getcwd ()) exe else exe in
              Sys.chdir d;
              Unix.execv exe [| exe |])
  | a :: _ -> stop (a ^ " isn't a command. See lyno help")
