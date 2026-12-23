(** Studio's Online Explorer: components in a GitHub repository (lynjsx/ocaml-components by default), listed from
    its registry.json or its folders, read at one commit, and installed into the app with the commit and sha256
    kept in lyn-ui.lock.json. GitHub is asked with curl (development only, so no TLS library is needed). *)

let max_bytes = 5_242_880
let ttl = 300.
let lock_file = "lyn-ui.lock.json"


let ok_chars extra s = s <> "" && String.for_all (fun c -> match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '.' -> true | c -> String.contains extra c) s

let check_repo repo =
  match String.split_on_char '/' repo with
  | [ o; n ] when ok_chars "" o && ok_chars "" n && o.[0] <> '.' && n.[0] <> '.' -> repo
  | _ -> failwith (Printf.sprintf "Invalid GitHub repository: '%s' (owner/name)" repo)

let check_branch b = if ok_chars "/" b && Http.find b ".." 0 = None && b.[0] <> '/' && b.[0] <> '-' && String.length b <= 200 then b else failwith (Printf.sprintf "Invalid branch: '%s'" b)

let is_sha s = (String.length s = 40 || String.length s = 64) && String.for_all (fun c -> match c with '0' .. '9' | 'a' .. 'f' -> true | _ -> false) s

let safe_path f = f <> "" && f.[0] <> '/' && Http.find f ".." 0 = None && Http.find f "//" 0 = None && ok_chars "/" f && String.length f <= 300
let component_file f = safe_path f && (Filename.check_suffix f ".lyno" || Filename.check_suffix f ".lyn-ui.json")
let asset_file f = component_file f || (safe_path f && Filename.check_suffix f ".md")
let image_file f = safe_path f && List.exists (Filename.check_suffix (String.lowercase_ascii f)) [ ".svg"; ".png"; ".jpg"; ".jpeg"; ".gif"; ".webp" ]

let raw_url repo commit file = Printf.sprintf "https://raw.githubusercontent.com/%s/%s/%s" repo commit (String.concat "/" (List.map Http.url_encode (String.split_on_char '/' file)))

(** Where a program is, by PATH's folders with a whole path: one like "." is where the app runs, and what is there isn't
    asked for *)
let program name =
  let runs p = match Unix.access p [ X_OK ] with () -> not (Sys.is_directory p) | exception Unix.Unix_error _ -> false in
  String.split_on_char ':' (Option.value ~default:"" (Sys.getenv_opt "PATH"))
  |> List.find_map (fun d -> let p = Filename.concat d name in if String.starts_with ~prefix:"/" d && runs p then Some p else None)

(** curl's answer: the status (by -w "\n%{http_code}") and the body *)
let curl args =
  match Unix.open_process_args_full (match program "curl" with Some p -> p | None -> raise (Unix.Unix_error (ENOENT, "", ""))) (Array.append [| "curl" |] args) (Unix.environment ()) with
  | exception Unix.Unix_error (e, _, _) -> failwith (Printf.sprintf "curl can't be run (%s): the Online Explorer needs curl" (Unix.error_message e))
  | (out, inp, err) as p -> (
      close_out_noerr inp;
      let text = In_channel.input_all out in
      let why = In_channel.input_all err in
      ignore (Unix.close_process_full p);
      (* what -w wrote, after the last newline *)
      let code = List.nth (List.rev (String.split_on_char '\n' text)) 0 in
      match int_of_string_opt (String.trim code) with
      | Some n when n > 0 -> (n, String.sub text 0 (max 0 (String.length text - String.length code - 1)))
      | _ -> failwith (Printf.sprintf "GitHub can't be reached: %s" (String.trim why)))

(** GET url: its status and body. Only https, at most 5 MB, 20 s. *)
let fetcher : (string -> int * string) ref =
  ref (fun url ->
      if not (String.starts_with ~prefix:"https://" url) then failwith (Printf.sprintf "Only https addresses: %s" url);
      curl
        [| "-sS"; "-L"; "--proto"; "=https"; "--proto-redir"; "=https"; "--max-redirs"; "3"; "--max-time"; "20"; "--max-filesize"; string_of_int max_bytes; "-H"; "User-Agent: lyn-ocaml-studio";
           "-H"; "Accept: application/vnd.github+json"; "-w"; "\n%{http_code}"; "--"; url |])

(** LYN_GITHUB_BASE=http://127.0.0.1:port: GitHub's two hosts answered by a server on this computer instead (api/... and
    raw/...), for tests of what happens when GitHub is away or answers nonsense. Only outside production, only to
    this computer. *)
let local_base () =
  match Config.get "LYN_GITHUB_BASE" with
  | Some b when (not (Config.production ())) && (String.starts_with ~prefix:"http://127.0.0.1:" b || String.starts_with ~prefix:"http://localhost:" b) -> Some b
  | _ -> None

let local_fetch base url =
  let swap prefix into = if String.starts_with ~prefix url then Some (base ^ into ^ String.sub url (String.length prefix) (String.length url - String.length prefix)) else None in
  match (match swap "https://api.github.com" "/api" with Some u -> Some u | None -> swap "https://raw.githubusercontent.com" "/raw") with
  | None -> failwith (Printf.sprintf "Only GitHub: %s" url)
  | Some u -> curl [| "-sS"; "--proto"; "=http"; "--max-time"; "20"; "--max-filesize"; string_of_int max_bytes; "-w"; "\n%{http_code}"; "--"; u |]

let fetch url = match local_base () with Some b -> local_fetch b url | None -> !fetcher url

let commits : (string, string * float) Hashtbl.t = Hashtbl.create 8

(** The commit a branch points at (a SHA as it is), or None for no such branch or an empty repository *)
let resolve repo branch =
  let repo = check_repo repo and branch = check_branch branch in
  if is_sha (String.lowercase_ascii branch) then Some (String.lowercase_ascii branch)
  else
    let key = repo ^ "@" ^ branch in
    match Hashtbl.find_opt commits key with
    | Some (sha, t) when Unix.gettimeofday () -. t < 60. -> Some sha
    | _ -> (
        let status, body = fetch (Printf.sprintf "https://api.github.com/repos/%s/commits/%s" repo branch) in
        if status = 403 || status = 429 then failwith (Printf.sprintf "GitHub refuses for now (HTTP %d, its rate limit): try again in a while" status);
        if List.mem status [ 404; 409; 422 ] then None
        else
          match (status, Json.parse body) with
          | 200, Ok j -> (
              match Json.get j "sha" with
              | Some (Str sha) when is_sha (String.lowercase_ascii sha) -> let sha = String.lowercase_ascii sha in Hashtbl.replace commits key (sha, Unix.gettimeofday ()); Some sha
              | _ -> failwith (Printf.sprintf "Could not resolve %s@%s to a commit" repo branch))
          | _ -> failwith (Printf.sprintf "Could not resolve %s@%s to a commit (HTTP %d)" repo branch status))

let cache_dir () = App.it.cache

let finish repo branch source (items : Json.t list) commit : Json.t =
  let cats = List.sort_uniq compare (List.filter (( <> ) "") (List.map (fun i -> Json.get_string ~default:"General" i "category") items)) in
  let tags = List.sort_uniq compare (List.filter (( <> ) "") (List.concat_map (fun i -> List.filter_map (fun t -> Option.map (fun t -> String.lowercase_ascii (String.trim t)) (Json.as_string t)) (Json.get_array i "tags")) items)) in
  Obj
    [ ("repo", Str repo); ("branch", Str branch); ("commit", match commit with Some c -> Str c | None -> Null); ("source", Str source); ("empty", Bool (items = [])); ("cached", Bool false);
      ("categories", Arr (List.map (fun s -> Json.Str s) cats)); ("tags", Arr (List.map (fun s -> Json.Str s) tags)); ("items", Arr items) ]

let opt_path ok (j : Json.t) k = match Json.get j k with Some (Str s) when ok (let n = String.length s in if n > 0 && s.[0] = '/' then String.sub s 1 (n - 1) else s) -> Json.Str (if s.[0] = '/' then String.sub s 1 (String.length s - 1) else s) | _ -> Null
let web s = if String.starts_with ~prefix:"https://" s || String.starts_with ~prefix:"http://" s then Json.Str s else Null

let base_name file = let b = Filename.basename file in if Filename.check_suffix b ".lyn-ui.json" then Filename.chop_suffix b ".lyn-ui.json" else Filename.remove_extension b

let item repo commit ~name ~version ~description ~category ~author ~website ~date ~tags ~file ~demo ~docs ~faq ~image : Json.t =
  Obj
    [ ("name", Str name); ("version", Str version); ("description", Str description); ("category", Str category); ("author", Str author); ("website", website);
      ("contributedAt", Str date); ("tags", Arr (List.map (fun t -> Json.Str t) tags)); ("file", Str file); ("demo", demo); ("docs", docs); ("faq", faq); ("image", image);
      ("imageUrl", match image with Str i -> Str (raw_url repo commit i) | _ -> Null); ("kind", Str (if Filename.check_suffix file ".lyn-ui.json" then "bundle" else "lyn")) ]

let from_registry repo commit (data : Json.t) =
  let entries = match data with Arr l -> l | j -> Json.get_array j "components" in
  List.filter_map
    (fun (e : Json.t) ->
      match opt_path component_file e "file" with
      | Str file ->
          let s k d = match Json.get e k with Some (Str v) -> v | _ -> d in
          let contrib = Option.value ~default:(Json.Obj []) (Json.get e "contributor") in
          let c k = match Json.get contrib k with Some (Str v) -> Some v | _ -> None in
          Some
            (item repo commit ~name:(s "name" (base_name file)) ~version:(s "version" "1.0.0") ~description:(s "description" "") ~category:(s "category" "General")
               ~author:(Option.value ~default:(s "author" (List.hd (String.split_on_char '/' repo))) (c "name"))
               ~website:(web (Option.value ~default:(s "website" "") (c "website")))
               ~date:(Option.value ~default:(s "contributedAt" (s "date" "")) (c "date"))
               ~tags:(List.filter_map (function Json.Str t -> Some t | _ -> None) (Json.get_array e "tags"))
               ~file ~demo:(opt_path asset_file e "demo") ~docs:(opt_path asset_file e "docs") ~faq:(opt_path asset_file e "faq") ~image:(opt_path image_file e "image"))
      | _ -> None)
    entries

(** components/<Category>/<Name>/{component,demo,docs,faq,preview}/... and components/<Name>/..., from the tree *)
let from_tree repo commit paths =
  let groups = Hashtbl.create 16 and order = ref [] in
  let segment s = ok_chars "" s in
  List.iter
    (fun p ->
      let parts = String.split_on_char '/' p in
      let place =
        match parts with
        | "components" :: cat :: name :: sec :: _ :: _ when segment cat && segment name && List.mem sec [ "component"; "demo"; "docs"; "faq"; "preview" ] ->
            Some (cat ^ "/" ^ name, name, String.capitalize_ascii (String.map (fun c -> if c = '-' || c = '_' then ' ' else c) cat), sec)
        | ("components" :: name :: sec :: _ :: _ | name :: sec :: _ :: _) when segment name && List.mem sec [ "component"; "demo"; "docs"; "faq"; "preview" ] -> Some (name, name, "Components", sec)
        | _ -> None
      in
      match place with
      | Some (key, name, cat, sec) ->
          let g = match Hashtbl.find_opt groups key with Some g -> g | None -> let g = (name, cat, Hashtbl.create 4) in Hashtbl.replace groups key g; order := key :: !order; g in
          let _, _, parts = g in
          let ok = match sec with "component" -> component_file p | "preview" -> image_file p | _ -> asset_file p in
          if ok && not (Hashtbl.mem parts sec) then Hashtbl.replace parts sec p
      | None -> ())
    paths;
  let owner = List.hd (String.split_on_char '/' repo) in
  List.filter_map
    (fun key ->
      let name, cat, parts = Hashtbl.find groups key in
      match Hashtbl.find_opt parts "component" with
      | None -> None
      | Some file ->
          let get s = match Hashtbl.find_opt parts s with Some p -> Json.Str p | None -> Null in
          let tags = [ String.lowercase_ascii cat; (if Filename.check_suffix file ".lyn-ui.json" then "bundle" else "lyn") ] @ List.filter (fun s -> Hashtbl.mem parts s) [ "demo"; "docs"; "faq" ] in
          Some
            (item repo commit ~name ~version:"1.0.0" ~description:("Component package from " ^ repo) ~category:cat ~author:owner ~website:(Str ("https://github.com/" ^ owner)) ~date:"" ~tags ~file
               ~demo:(get "demo") ~docs:(get "docs") ~faq:(get "faq") ~image:(get "preview")))
    (List.rev !order)

let list ~repo ~branch ~refresh : Json.t =
  let repo = check_repo repo and branch = check_branch branch in
  let cache = Filename.concat (cache_dir ()) ("remote-ui-" ^ Crypto.sha256_hex (repo ^ "@" ^ branch) ^ ".json") in
  let cached =
    if refresh then None
    else
      match Unix.stat cache with
      (* a file from the future isn't fresh; Unix.time has no fraction, so the same second counts as now *)
      | st when Unix.gettimeofday () -. st.st_mtime < ttl && Unix.gettimeofday () +. 1. >= st.st_mtime -> (
          match Json.parse (In_channel.with_open_bin cache In_channel.input_all) with Ok (Obj l) -> Some (Json.Obj (List.map (fun (k, v) -> if k = "cached" then (k, Json.Bool true) else (k, v)) l)) | _ -> None)
      | _ | (exception Unix.Unix_error _) -> None
  in
  match cached with
  | Some j -> j
  | None ->
      let result =
        match resolve repo branch with
        | None -> finish repo branch "github" [] None
        | Some commit -> (
            let status, body = fetch (raw_url repo commit "registry.json") in
            match (status, Json.parse body) with
            | 200, Ok data -> finish repo branch "registry.json" (from_registry repo commit data) (Some commit)
            | _ -> (
                let status, body = fetch (Printf.sprintf "https://api.github.com/repos/%s/git/trees/%s?recursive=1" repo commit) in
                if status = 404 || status = 409 then finish repo branch "github" [] (Some commit)
                else if status <> 200 then failwith (Printf.sprintf "Could not query GitHub repository %s (HTTP %d)" repo status)
                else
                  match Json.parse ~max_d:64 body with
                  | Ok t ->
                      let paths = List.filter_map (fun n -> if Json.get n "type" = Some (Str "blob") then Json.as_string (Option.value ~default:Json.Null (Json.get n "path")) else None) (Json.get_array t "tree") in
                      finish repo branch "github-tree" (from_tree repo commit paths) (Some commit)
                  | Error _ -> failwith (Printf.sprintf "GitHub's answer about %s isn't JSON" repo)))
      in
      (* a folder it can't write in (a read-only project) only means no cache *)
      (try Sql.mkdir (Filename.dirname cache); Out_channel.with_open_bin cache (fun oc -> output_string oc (Json.to_string result)) with Sys_error _ | Unix.Unix_error _ -> ());
      result

(** A remote file as text, at one commit: { file, kind, source, bundle, repo, branch, commit, url, sha256 } *)
let preview ~file ~repo ~branch : Json.t =
  let repo = check_repo repo and branch = check_branch branch in
  let file = if file <> "" && file.[0] = '/' then String.sub file 1 (String.length file - 1) else file in
  if not (asset_file file) then failwith (Printf.sprintf "Invalid remote component file path: '%s'" file);
  let commit = match resolve repo branch with Some c -> c | None -> failwith (Printf.sprintf "%s has no branch or commit '%s'" repo branch) in
  let url = raw_url repo commit file in
  let status, body = fetch url in
  if status <> 200 then failwith (Printf.sprintf "Could not fetch %s from %s (HTTP %d)" file repo status);
  let pinned = [ ("repo", Json.Str repo); ("branch", Str branch); ("commit", Str commit); ("url", Str url); ("sha256", Str (Crypto.sha256_hex body)) ] in
  if Filename.check_suffix file ".lyn-ui.json" then
    let bundle = match Json.parse body with Ok (Obj _ as b) -> Some b | _ -> None in
    let src = match bundle with Some b -> (match Json.get b "source" with Some (Str s) -> s | _ -> body) | None -> body in
    Json.Obj ([ ("file", Json.Str file); ("kind", Str "bundle"); ("source", Str src); ("bundle", match bundle with Some b -> b | None -> Null) ] @ pinned)
  else Json.Obj ([ ("file", Json.Str file); ("kind", Str (if Filename.check_suffix file ".md" then "markdown" else "lyn")); ("source", Str body); ("bundle", Null) ] @ pinned)

let read_lock () = match Json.parse (In_channel.with_open_bin lock_file In_channel.input_all) with Ok (Obj _ as j) -> j | _ -> Obj [ ("components", Obj []) ] | exception Sys_error _ -> Json.Obj [ ("components", Json.Obj []) ]

(** Installs a remote component into dir, at the commit given (or where the branch is now): its path, commit and
    the sha256 of the file written. A file the lock file has from the same commit must hash the same. *)
let install ~file ~repo ~branch ?commit ~force dir =
  if not (component_file file) then failwith (Printf.sprintf "Only .lyno or .lyn-ui.json component files can be installed: '%s'" file);
  let p = preview ~file ~repo ~branch:(match commit with Some c -> c | None -> branch) in
  let s k = Json.get_string p k in
  let lock = read_lock () in
  let entries = match Json.get lock "components" with Some (Obj l) -> l | _ -> [] in
  List.iter
    (fun (_, e) ->
      if Json.get_string e "repo" = s "repo" && Json.get_string e "file" = file && Json.get_string e "commit" = s "commit" && Json.get_string e "sourceSha256" <> s "sha256" then
        failwith (Printf.sprintf "%s from %s@%s doesn't match the sha256 in %s: the download was changed on the way, nothing was installed" file (s "repo") (s "commit") lock_file))
    entries;
  let path =
    if s "kind" = "bundle" then Ui_kit.install ~force dir (match Json.get p "bundle" with Some (Obj _ as b) -> Json.to_string b | _ -> s "source")
    else (
      let name = match Ui_kit.components_in (s "source") with c :: _ -> c | [] -> failwith (Printf.sprintf "%s defines no component" file) in
      let path = Ui_kit.target dir name in
      Ui_kit.write ~force path (s "source");
      path)
  in
  let sha = Crypto.sha256_hex (In_channel.with_open_bin path In_channel.input_all) in
  let tm = Unix.gmtime (Unix.time ()) in
  let entry : Json.t =
    Obj
      [ ("repo", Str (s "repo")); ("branch", Str (check_branch branch)); ("commit", Str (s "commit")); ("file", Str file); ("url", Str (s "url")); ("sourceSha256", Str (s "sha256")); ("sha256", Str sha);
        ("installedAt", Str (Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02dZ" (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday tm.tm_hour tm.tm_min tm.tm_sec)) ]
  in
  let entries = List.sort compare ((path, entry) :: List.remove_assoc path entries) in
  Out_channel.with_open_bin lock_file (fun oc -> output_string oc (Json.to_string (Obj [ ("components", Obj entries) ]) ^ "\n"));
  (path, s "commit", sha)

(* ---- the live demo: code from a repository, built and rendered by processes of their own ---- *)

(** What every answer of ui/remote/demo says, errors too: a sandboxed frame of Studio's, without its origin *)
let sandbox = "sandbox allow-scripts; frame-ancestors 'self'; form-action 'none'; base-uri 'none'"

let demo_headers ?(csp = sandbox ^ "; default-src 'none'; style-src 'unsafe-inline'") (a : Http.Response.t) =
  a
  |> Http.Response.with_header "Content-Security-Policy" csp
  |> Http.Response.with_header "X-Frame-Options" "SAMEORIGIN"
  |> Http.Response.with_header "Referrer-Policy" "no-referrer"
  |> Http.Response.with_header "X-Content-Type-Options" "nosniff"
  |> Http.Response.with_header "Cache-Control" "no-store"

let demo_error status m = demo_headers (Http.Response.text ~status m)

(** Starts argv as a process of its own (lyn_stubs.c): a new session, the three descriptors as its stdin, stdout and
    stderr, cwd, limits (memory, CPU seconds, file size; 0 for none), none of this program's other files. Its pid. *)
external spawn : string array -> string array -> string -> Unix.file_descr * Unix.file_descr * Unix.file_descr -> int * int * int -> int = "lyn_spawn"

(** The environment of a demo's processes: what finds OCaml and lyn, never the app's settings, keys or tokens *)
let allowed_env =
  [ "PATH"; "LANG"; "LC_ALL"; "LC_CTYPE"; "TZ"; "LD_LIBRARY_PATH"; "OCAMLPATH"; "OCAMLFIND_CONF"; "OCAMLLIB"; "CAML_LD_LIBRARY_PATH"; "OPAM_SWITCH_PREFIX"; "OPAMROOT";
    "LYN_HOME"; "LYN_LINK"; "BISECT_FILE"; "BISECT_SILENT" ]

let demo_env home extra =
  Array.of_list
    (List.filter_map (fun k -> match Sys.getenv_opt k with Some v when v <> "" -> Some (k ^ "=" ^ v) | _ -> None) allowed_env
    @ [ "HOME=" ^ home; "TMPDIR=" ^ home; "LYN_ENV=development" ] @ extra)

let folder_name = "lyn-ocaml-demo-"

(** A new folder of the demo's own (a random name), readable by this user only *)
let temp_folder () =
  let d = Filename.concat (Filename.get_temp_dir_name ()) (folder_name ^ Crypto.random_hex 16) in
  Unix.mkdir d 0o700;
  d

(** Does f, and goes on whatever stops it (the system saying no, mostly): for cleaning up, where nothing more can
    be done *)
let quietly f = try f () with _ -> ()

(** Removes a folder and everything in it; a link is removed, never followed *)
let rec remove p =
  match Unix.lstat p with
  | { st_kind = S_DIR; _ } ->
      quietly (fun () -> Unix.chmod p 0o700);
      quietly (fun () -> Array.iter (fun n -> remove (Filename.concat p n)) (Sys.readdir p));
      quietly (fun () -> Unix.rmdir p)
  | _ -> quietly (fun () -> Unix.unlink p)
  | exception Unix.Unix_error _ -> ()

(** Removes the folders of demos whose server was killed before it could: this user's, from more than an hour ago (a demo
    takes some minutes at most) *)
let sweep () =
  let temp = Filename.get_temp_dir_name () in
  let old = Unix.gettimeofday () -. 3600. in
  Array.iter
    (fun n ->
      let d = Filename.concat temp n in
      if String.starts_with ~prefix:folder_name n && String.length n = String.length folder_name + 32 then
        match Unix.lstat d with
        | { st_kind = S_DIR; st_uid; st_mtime; _ } when st_uid = Unix.geteuid () && st_mtime < old -> remove d
        | _ -> ()
        | exception Unix.Unix_error _ -> ())
    (try Sys.readdir temp with Sys_error _ -> [||])

(** The demos' processes and folders there are now. When this program ends (lyno serve starts it again after a change)
    they end with it: nobody else would stop them, or remove what they wrote. *)
type part = Process of int | Folder of string

let parts : part list Atomic.t = Atomic.make []
let rec change f = let l = Atomic.get parts in if not (Atomic.compare_and_set parts l (f l)) then change f
let begins p = change (fun l -> p :: l)
let ended p = change (List.filter (fun q -> q <> p))

let end_them () =
  let l = Atomic.get parts in
  List.iter (function Process pid -> quietly (fun () -> Unix.kill (-pid) Sys.sigkill); quietly (fun () -> ignore (Unix.waitpid [] pid)) | Folder _ -> ()) l;
  (* what the first process started may write for a moment more *)
  let rec away n d = remove d; if n > 0 && Sys.file_exists d then (Unix.sleepf 0.02; away (n - 1) d) in
  List.iter (function Folder d -> away 50 d | Process _ -> ()) l

let () = at_exit end_them

type ran = Ran of bool * string * string | Over of string

(** The memory a process uses, where the system can't be told to keep a limit (macOS); 0 where it is not known *)
external resident : int -> int = "lyn_resident"

(** Runs argv in a process group of its own, in cwd, with env: killed, with everything it started, when it runs
    longer than [seconds] or writes more than [output] bytes. [memory] and [files] are limits the system keeps. What it
    says comes through pipes: there is no file that it could make another of, or that somebody else reads. *)
let run_limited ~cwd ~env ~seconds ~memory ~files ~output argv =
  let ro, wo = Unix.pipe ~cloexec:true () in
  let re, we = try Unix.pipe ~cloexec:true () with e -> Unix.close ro; Unix.close wo; raise e in
  let null = Unix.openfile "/dev/null" [ O_RDONLY; O_CLOEXEC ] 0 in
  let close l = List.iter (fun fd -> quietly (fun () -> Unix.close fd)) l in
  let out = Buffer.create 4096 and err = Buffer.create 256 and chunk = Bytes.create 65536 in
  Fun.protect ~finally:(fun () -> close [ ro; re ]) @@ fun () ->
  match spawn argv env cwd (null, wo, we) (memory, int_of_float seconds * 2, files) with
  | exception Failure m -> close [ wo; we; null ]; Over ("it couldn't be started: " ^ m)
  | pid ->
      begins (Process pid);
      Fun.protect ~finally:(fun () -> ended (Process pid)) @@ fun () ->
      close [ wo; we; null ];
      let t0 = Unix.gettimeofday () in
      let group () = quietly (fun () -> Unix.kill (-pid) Sys.sigkill) in
      let much () = Buffer.length out + Buffer.length err > output in
      (* reads what there is, for at most [wait] seconds; the pipes that aren't at their end *)
      let read wait l =
        match Unix.select l [] [] wait with
        | ready, _, _ ->
            List.filter
              (fun fd -> (not (List.mem fd ready)) || match Unix.read fd chunk 0 (Bytes.length chunk) with 0 -> false | n -> Buffer.add_subbytes (if fd = ro then out else err) chunk 0 n; true | exception Unix.Unix_error _ -> true)
              l
        | exception Unix.Unix_error (EINTR, _, _) -> l
      in
      let too_much = Printf.sprintf "it was stopped: it wrote more than %d bytes" output in
      let rec go l =
        let l = if l = [] then (Unix.sleepf 0.02; l) else read 0.02 l in
        match Unix.waitpid [ WNOHANG ] pid with
        | 0, _ ->
            let why =
              if much () then Some too_much
              else if Unix.gettimeofday () -. t0 > seconds then Some (Printf.sprintf "it was stopped after %g seconds" seconds)
              else if memory > 0 && resident pid > memory then Some (Printf.sprintf "it was stopped: it used more than %d MB of memory" (memory / 1048576))
              else None
            in
            (match why with Some w -> group (); quietly (fun () -> ignore (Unix.waitpid [] pid)); Over w | None -> go l)
        | _, st ->
            (* what it left running goes with it, and what it said last is still in the pipes *)
            group ();
            let rec rest l = if l <> [] && not (much ()) then match Unix.select l [] [] 0. with [], _, _ -> () | _ -> rest (read 0. l) in
            quietly (fun () -> rest l);
            (match st with
             | _ when much () -> Over too_much
             | WEXITED 0 -> Ran (true, Buffer.contents out, Buffer.contents err)
             | WSIGNALED s when s = Sys.sigxfsz -> Over (Printf.sprintf "it was stopped: it wrote a file larger than %d bytes" files)
             | WEXITED _ -> Ran (false, Buffer.contents out, Buffer.contents err)
             | _ -> Over "it was stopped by a signal (out of memory, too much CPU time, or it crashed)")
      in
      go [ ro; re ]

(** One run at a time of each demo: a second waits for the first, as long as the first may take (its build 120
    seconds, its run 10) and a little more *)
let running : (string, unit) Hashtbl.t = Hashtbl.create 8
let running_lock = Mutex.create ()

let one_at_a_time ?(tries = 2700) key f =
  let take () = Ctx.locked running_lock (fun () -> if Hashtbl.mem running key then false else (Hashtbl.replace running key (); true)) in
  let rec wait n = take () || (n > 0 && (Unix.sleepf 0.05; wait (n - 1))) in
  if not (wait tries) then demo_error 500 "This demo is still running from another request: try again in a moment."
  else Fun.protect ~finally:(fun () -> Ctx.locked running_lock (fun () -> Hashtbl.remove running key)) f

let mb = 1024 * 1024

(** Builds the component and its demo with `lyno demo` in a new folder of their own, renders the demo page once
    with the program that made, and removes the folder. Both run as processes of their own (see run_limited), with a list
    of what they may use (Confine, and compiler/demo.ml for the source): the code is from a repository, and whoever can
    push to it can run code here. *)
let demo ~file ~demo ~repo ~branch =
  let repo = check_repo repo and branch = check_branch branch in
  (* the demo is from the commit the component is from *)
  let commit = match resolve repo branch with Some c -> c | None -> failwith (Printf.sprintf "%s has no branch or commit '%s'" repo branch) in
  let c = preview ~file ~repo ~branch:commit and d = preview ~file:demo ~repo ~branch:commit in
  let csrc = Json.get_string c "source" and dsrc = Json.get_string d "source" in
  let comp = match Ui_kit.components_in csrc with x :: _ -> x | [] -> failwith (Printf.sprintf "%s defines no component" file) in
  let demo_name = match Ui_kit.components_in dsrc with x :: _ -> x | [] -> failwith (Printf.sprintf "%s defines no component" demo) in
  match Option.value ~default:"" (Sys.getenv_opt "LYN_LYNO") with
  | "" -> demo_error 500 "The live demo is built by `lyno serve`, and this program wasn't started by it."
  | _ when Confine.missing () <> None -> demo_error 500 ("A demo is code from a repository, and it is run only where the system can keep it from your files and the network. Here it can't: " ^ Option.get (Confine.missing ()) ^ ".")
  | lyno ->
      one_at_a_time (String.concat "\000" [ repo; commit; file; demo ]) (fun () ->
          let dir = temp_folder () in
          begins (Folder dir);
          Fun.protect ~finally:(fun () -> remove dir; ended (Folder dir)) (fun () ->
              let put rel text = let p = Filename.concat dir rel in Sql.mkdir (Filename.dirname p); Out_channel.with_open_bin p (fun oc -> output_string oc text) in
              put "lyn.json" (Json.to_string (Obj [ ("name", Str (comp ^ " demo")) ]));
              put ("ui/components/" ^ Ui_kit.file_name comp ^ ".lyno") csrc;
              put "ui/pages/demo.lyno" (Printf.sprintf "%s\n\n[@route \"GET\", \"/\"]\nlet DemoPage__ () =\n  Page.title %S;\n  <%s />\n" dsrc (comp ^ " demo") demo_name);
              let env = demo_env dir [] in
              let text = function Ran (_, o, e) -> String.trim (o ^ "\n" ^ e) | Over w -> w in
              match run_limited ~cwd:dir ~env ~seconds:120. ~memory:(4096 * mb) ~files:(512 * mb) ~output:(5 * mb) [| lyno; "demo"; dir |] with
              | (Ran (false, _, _) | Over _) as r -> demo_error 500 ((match r with Ran (_, o, _) when Http.find o "This demo isn't built" 0 = Some 0 || Http.find o "It isn't built" 0 = Some 0 -> "" | _ -> "The demo doesn't compile:\n\n") ^ text r)
              | Ran (true, _, _) -> (
                  let exe = Filename.concat dir "dist/app" in
                  let env = demo_env dir [ "LYN_RENDER=/"; Confine.variable ^ "=1"; "LYN_ROOT=" ^ dir; "DATABASE=:memory:" ] in
                  match run_limited ~cwd:dir ~env ~seconds:10. ~memory:(2048 * mb) ~files:0 ~output:(5 * mb) [| exe |] with
                  | (Ran (false, _, _) | Over _) as r -> demo_error 500 ("The demo didn't render:\n\n" ^ text r)
                  | Ran (true, html, _) when Http.find html "<body" 0 = None -> demo_error 500 "The demo didn't render: its program ended without a page."
                  | Ran (true, html, _) ->
                      let nonce = match Http.find html "nonce=\"" 0 with Some i -> (match String.index_from_opt html (i + 7) '"' with Some j -> String.sub html (i + 7) (j - i - 7) | None -> "") | None -> "" in
                      let nonce = if String.for_all (fun ch -> match ch with 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '+' | '/' | '=' | '-' | '_' -> true | _ -> false) nonce then nonce else "" in
                      let html = match Http.find html "<body>" 0 with Some i -> String.sub html 0 i ^ "<body style=\"margin:0;padding:16px;background:#f8fafc;font-family:ui-sans-serif,system-ui,sans-serif\">" ^ String.sub html (i + 6) (String.length html - i - 6) | None -> html in
                      demo_headers
                        ~csp:
                          (Printf.sprintf "%s; default-src 'none'; script-src 'self'%s; style-src 'self' 'unsafe-inline'; img-src 'self' data:; connect-src 'self'" sandbox
                             (if nonce = "" then "" else Printf.sprintf " 'nonce-%s'" nonce))
                        (Http.Response.html html))))
