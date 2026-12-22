(** Studio's Online Explorer: components in a GitHub repository (lynjsx/ocaml-components by default), listed from
    its registry.json or its folders, read at one commit, and installed into the app with the commit and sha256
    kept in lyn-ui.lock.json. GitHub is asked with curl (development only, so no TLS library is needed). *)

let max_bytes = 5_242_880
let ttl = 300.
let lock_file = "lyn-ui.lock.json"

let fail fmt = Printf.ksprintf failwith fmt

let ok_chars extra s = s <> "" && String.for_all (fun c -> match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '.' -> true | c -> String.contains extra c) s

let check_repo repo =
  match String.split_on_char '/' repo with
  | [ o; n ] when ok_chars "" o && ok_chars "" n && o.[0] <> '.' && n.[0] <> '.' -> repo
  | _ -> fail "Invalid GitHub repository: '%s' (owner/name)" repo

let check_branch b = if ok_chars "/" b && Http.find b ".." 0 = None && b.[0] <> '/' && b.[0] <> '-' && String.length b <= 200 then b else fail "Invalid branch: '%s'" b

let is_sha s = (String.length s = 40 || String.length s = 64) && String.for_all (fun c -> match c with '0' .. '9' | 'a' .. 'f' -> true | _ -> false) s

let safe_path f = f <> "" && f.[0] <> '/' && Http.find f ".." 0 = None && Http.find f "//" 0 = None && ok_chars "/" f && String.length f <= 300
let component_file f = safe_path f && (Filename.check_suffix f ".lyno" || Filename.check_suffix f ".lyn-ui.json")
let asset_file f = component_file f || (safe_path f && Filename.check_suffix f ".md")
let image_file f = safe_path f && List.exists (Filename.check_suffix (String.lowercase_ascii f)) [ ".svg"; ".png"; ".jpg"; ".jpeg"; ".gif"; ".webp" ]

let raw_url repo commit file = Printf.sprintf "https://raw.githubusercontent.com/%s/%s/%s" repo commit (String.concat "/" (List.map Http.url_encode (String.split_on_char '/' file)))

(** GET url: its status and body. Only https, at most 5 MB, 20 s. *)
let fetcher : (string -> int * string) ref =
  ref (fun url ->
      if not (String.starts_with ~prefix:"https://" url) then fail "Only https addresses: %s" url;
      let args =
        [| "curl"; "-sS"; "-L"; "--proto"; "=https"; "--proto-redir"; "=https"; "--max-redirs"; "3"; "--max-time"; "20"; "--max-filesize"; string_of_int max_bytes; "-H"; "User-Agent: lyn-ocaml-studio";
           "-H"; "Accept: application/vnd.github+json"; "-w"; "\n%{http_code}"; "--"; url |]
      in
      match Unix.open_process_args_full "curl" args (Unix.environment ()) with
      | exception Unix.Unix_error (e, _, _) -> fail "curl can't be run (%s): the Online Explorer needs curl" (Unix.error_message e)
      | (out, inp, err) as p ->
          close_out_noerr inp;
          let text = In_channel.input_all out in
          let why = In_channel.input_all err in
          ignore (Unix.close_process_full p);
          match String.rindex_opt text '\n' with
          | Some i when String.trim (String.sub text (i + 1) (String.length text - i - 1)) <> "000" ->
              (Option.value ~default:0 (int_of_string_opt (String.trim (String.sub text (i + 1) (String.length text - i - 1)))), String.sub text 0 i)
          | _ -> fail "GitHub can't be reached: %s" (String.trim why))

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
  | None -> fail "Only GitHub: %s" url
  | Some u -> (
      let args = [| "curl"; "-sS"; "--proto"; "=http"; "--max-time"; "20"; "--max-filesize"; string_of_int max_bytes; "-w"; "\n%{http_code}"; "--"; u |] in
      match Unix.open_process_args_full "curl" args (Unix.environment ()) with
      | exception Unix.Unix_error (e, _, _) -> fail "curl can't be run (%s): the Online Explorer needs curl" (Unix.error_message e)
      | (out, inp, err) as p ->
          close_out_noerr inp;
          let text = In_channel.input_all out in
          let why = In_channel.input_all err in
          ignore (Unix.close_process_full p);
          match String.rindex_opt text '\n' with
          | Some i when i + 1 < String.length text && String.trim (String.sub text (i + 1) (String.length text - i - 1)) <> "000" ->
              (Option.value ~default:0 (int_of_string_opt (String.trim (String.sub text (i + 1) (String.length text - i - 1)))), String.sub text 0 i)
          | _ -> fail "GitHub can't be reached: %s" (String.trim why))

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
        if status = 403 || status = 429 then fail "GitHub refuses for now (HTTP %d, its rate limit): try again in a while" status;
        if List.mem status [ 404; 409; 422 ] then None
        else
          match (status, Json.parse body) with
          | 200, Ok j -> (
              match Json.get j "sha" with
              | Some (Str sha) when is_sha (String.lowercase_ascii sha) -> let sha = String.lowercase_ascii sha in Hashtbl.replace commits key (sha, Unix.gettimeofday ()); Some sha
              | _ -> fail "Could not resolve %s@%s to a commit" repo branch)
          | _ -> fail "Could not resolve %s@%s to a commit (HTTP %d)" repo branch status)

let cache_dir () = App.it.cache

let finish repo branch source (items : Json.t list) commit : Json.t =
  let cats = List.sort_uniq compare (List.filter (( <> ) "") (List.map (fun i -> Json.get_string ~default:"General" i "category") items)) in
  let tags = List.sort_uniq compare (List.filter (( <> ) "") (List.concat_map (fun i -> List.filter_map (function Json.Str t -> Some (String.lowercase_ascii (String.trim t)) | _ -> None) (Json.get_array i "tags")) items)) in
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
                else if status <> 200 then fail "Could not query GitHub repository %s (HTTP %d)" repo status
                else
                  match Json.parse ~max_d:64 body with
                  | Ok t ->
                      let paths = List.filter_map (fun n -> if Json.get n "type" = Some (Str "blob") then Json.as_string (Option.value ~default:Json.Null (Json.get n "path")) else None) (Json.get_array t "tree") in
                      finish repo branch "github-tree" (from_tree repo commit paths) (Some commit)
                  | Error _ -> fail "GitHub's answer about %s isn't JSON" repo))
      in
      (try Sql.mkdir (Filename.dirname cache); Out_channel.with_open_bin cache (fun oc -> output_string oc (Json.to_string result)) with Sys_error _ -> ());
      result

(** A remote file as text, at one commit: { file, kind, source, bundle, repo, branch, commit, url, sha256 } *)
let preview ~file ~repo ~branch : Json.t =
  let repo = check_repo repo and branch = check_branch branch in
  let file = if file <> "" && file.[0] = '/' then String.sub file 1 (String.length file - 1) else file in
  if not (asset_file file) then fail "Invalid remote component file path: '%s'" file;
  let commit = match resolve repo branch with Some c -> c | None -> fail "%s has no branch or commit '%s'" repo branch in
  let url = raw_url repo commit file in
  let status, body = fetch url in
  if status <> 200 then fail "Could not fetch %s from %s (HTTP %d)" file repo status;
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
  if not (component_file file) then fail "Only .lyno or .lyn-ui.json component files can be installed: '%s'" file;
  let p = preview ~file ~repo ~branch:(match commit with Some c -> c | None -> branch) in
  let s k = Json.get_string p k in
  let lock = read_lock () in
  let entries = match Json.get lock "components" with Some (Obj l) -> l | _ -> [] in
  List.iter
    (fun (_, e) ->
      if Json.get_string e "repo" = s "repo" && Json.get_string e "file" = file && Json.get_string e "commit" = s "commit" && Json.get_string e "sourceSha256" <> s "sha256" then
        fail "%s from %s@%s doesn't match the sha256 in %s: the download was changed on the way, nothing was installed" file (s "repo") (s "commit") lock_file)
    entries;
  let path =
    if s "kind" = "bundle" then Ui_kit.install ~force dir (match Json.get p "bundle" with Some (Obj _ as b) -> Json.to_string b | _ -> s "source")
    else (
      let name = match Ui_kit.components_in (s "source") with c :: _ -> c | [] -> fail "%s defines no component" file in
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

(* ---- the live demo: the component and its demo, built by lyno into a small app of their own ---- *)

let demo_page ~status body = Http.Response.html ~status body |> Http.Response.with_header "Cache-Control" "no-store" |> Http.Response.with_header "X-Frame-Options" "SAMEORIGIN"

let run_quiet args env =
  let p = Unix.open_process_args_full args.(0) args env in
  let out, inp, err = p in
  close_out_noerr inp;
  let o = In_channel.input_all out and e = In_channel.input_all err in
  let st = Unix.close_process_full p in
  (st = Unix.WEXITED 0, o, e)

(** Builds the component and Demo into .lyn-cache/studio-demos/<hash> with `lyno build`, and renders the demo page
    once. The page's scripts are this server's runtime, and its components' code is in the page under a nonce. *)
let demo ~file ~demo ~repo ~branch =
  let c = preview ~file ~repo ~branch and d = preview ~file:demo ~repo ~branch in
  let csrc = Json.get_string c "source" and dsrc = Json.get_string d "source" in
  let comp = match Ui_kit.components_in csrc with x :: _ -> x | [] -> fail "%s defines no component" file in
  let demo_name = match Ui_kit.components_in dsrc with x :: _ -> x | [] -> fail "%s defines no component" demo in
  match Sys.getenv_opt "LYN_LYNO" with
  | None | Some "" -> demo_page ~status:501 "<!doctype html><p>The live demo is built by <code>lyno serve</code>, and this program wasn't started by it.</p>"
  | Some lyno ->
      let hash = String.sub (Crypto.sha256_hex (String.concat "\000" [ repo; branch; file; demo; csrc; dsrc ])) 0 16 in
      let dir = Filename.concat (Sys.getcwd ()) (Filename.concat (cache_dir ()) ("studio-demos/" ^ hash)) in
      let put rel text = let p = Filename.concat dir rel in Sql.mkdir (Filename.dirname p); Out_channel.with_open_bin p (fun oc -> output_string oc text) in
      put "lyn.json" (Json.to_string (Obj [ ("name", Str (comp ^ " demo")) ]));
      put ("ui/components/" ^ Ui_kit.file_name comp ^ ".lyno") csrc;
      let page = Printf.sprintf "%s\n\n[@route \"GET\", \"/\"]\nlet DemoPage__ () =\n  Page.title %S;\n  <%s />\n" dsrc (comp ^ " demo") demo_name in
      put "ui/pages/demo.lyno" page;
      (* the app's settings are its own; LYN_LINK is how lyno itself links programs *)
      let env = Array.append [| "LYN_ENV=development"; "LYN_SOCKET=" |] (Array.of_list (List.filter (fun s -> not (String.starts_with ~prefix:"LYN_" s) || String.starts_with ~prefix:"LYN_LINK=" s) (Array.to_list (Unix.environment ())))) in
      let built, out, err = run_quiet [| lyno; "build"; dir |] env in
      if not built then
        demo_page ~status:422 (Printf.sprintf "<!doctype html><meta charset=\"utf-8\"><title>Demo</title><h3>The demo doesn't compile</h3><pre>%s</pre>" (Html.escape (String.trim (out ^ "\n" ^ err))))
      else
        let exe = Filename.concat dir "dist/app" in
        let ok, html, err = run_quiet [| exe |] (Array.append [| "LYN_RENDER=/"; "LYN_ROOT=" ^ dir; "DATABASE=:memory:" |] env) in
        if not ok then demo_page ~status:500 (Printf.sprintf "<!doctype html><meta charset=\"utf-8\"><h3>The demo didn't render</h3><pre>%s</pre>" (Html.escape err))
        else
          let nonce = match Http.find html "nonce=\"" 0 with Some i -> (match String.index_from_opt html (i + 7) '"' with Some j -> String.sub html (i + 7) (j - i - 7) | None -> "") | None -> "" in
          let html = match Http.find html "<body>" 0 with Some i -> String.sub html 0 i ^ "<body style=\"margin:0;padding:16px;background:#f8fafc;font-family:ui-sans-serif,system-ui,sans-serif\">" ^ String.sub html (i + 6) (String.length html - i - 6) | None -> html in
          demo_page ~status:200 html
          |> Http.Response.with_header "Content-Security-Policy"
               (Printf.sprintf "default-src 'none'; script-src 'self'%s; style-src 'self' 'unsafe-inline'; img-src 'self' data:; connect-src 'self'; form-action 'none'; base-uri 'none'; frame-ancestors 'self'"
                  (if nonce = "" then "" else Printf.sprintf " 'nonce-%s'" nonce))
