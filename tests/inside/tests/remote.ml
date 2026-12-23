(* Studio's Online Explorer from inside, with GitHub's answers made up here (Remote.fetcher): names it accepts, the
   commit of a branch, the registry and the tree, its cache, previews and installs; and the real fetcher where it
   can't reach GitHub *)

module R = Lyn.Remote

let refused f = match f () with _ -> "" | exception Failure m -> m
let sha c = String.make 40 c
let answers : (string, int * string) Hashtbl.t = Hashtbl.create 16
let asked = ref []

let fake url =
  asked := url :: !asked;
  match Hashtbl.find_opt answers url with Some a -> a | None -> (404, "not here")

let api p = "https://api.github.com/repos/" ^ p
let raw repo commit file = R.raw_url repo commit file
let answer url status body = Hashtbl.replace answers url (status, body)
let commit_of repo branch c = answer (api (Printf.sprintf "%s/commits/%s" repo branch)) 200 (Printf.sprintf {|{"sha":"%s"}|} c)

(* in a folder of its own: the cache and lyn-ui.lock.json are written where the app runs *)
let in_tmp f =
  let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "lyn-inside-remote-%d" (Unix.getpid ())) in
  (try Unix.mkdir dir 0o755 with Unix.Unix_error (EEXIST, _, _) -> ());
  let here = Sys.getcwd () and before = !R.fetcher in
  Sys.chdir dir;
  R.fetcher := fake;
  Hashtbl.reset answers;
  Hashtbl.reset R.commits;
  Fun.protect ~finally:(fun () -> Sys.chdir here; R.fetcher := before; R.remove dir) (fun () -> f dir)

let () = Test.case "repositories, branches and files it accepts" (fun () ->
  Test.same (List.map (fun r -> refused (fun () -> R.check_repo r) = "") [ "o/r"; "O-1/r.x_y"; ".o/r"; "o/.r"; "o"; "o/r/x"; "o/"; "/r"; "ö/r"; "o r/x" ]) [ true; true; false; false; false; false; false; false; false; false ];
  Test.same
    (List.map (fun b -> refused (fun () -> R.check_branch b) = "") [ "main"; "feature/x"; "v1.2"; "a..b"; "/x"; "-x"; String.make 201 'a'; String.make 200 'a'; "a b"; "" ])
    [ true; true; true; false; false; false; false; true; false; false ];
  Test.same (List.map R.is_sha [ sha 'a'; String.make 64 '0'; String.make 39 'a'; String.make 40 'A'; String.make 40 'g' ]) [ true; true; false; false; false ];
  Test.same
    (List.map R.component_file [ "a.lyno"; "x/b.lyn-ui.json"; "/a.lyno"; "../a.lyno"; "a//b.lyno"; "a.md"; "a b.lyno"; String.make 301 'a' ^ ".lyno" ])
    [ true; true; false; false; false; false; false; false ];
  Test.same (List.map R.asset_file [ "a.md"; "a.lyno"; "a.txt" ]) [ true; true; false ];
  Test.same (List.map R.image_file [ "p.PNG"; "p.svg"; "p.webp"; "p.bmp"; "../p.png" ]) [ true; true; true; false; false ];
  Test.same_text (R.raw_url "o/r" (sha 'a') "a b/c#d.lyno") ("https://raw.githubusercontent.com/o/r/" ^ sha 'a' ^ "/a%20b/c%23d.lyno");
  Test.same (List.map R.web [ "https://x"; "http://y"; "javascript:alert(1)"; "" ]) [ Json.Str "https://x"; Str "http://y"; Null; Null ];
  Test.same (List.map R.base_name [ "a/b/card.lyno"; "x.lyn-ui.json"; "plain" ]) [ "card"; "x"; "plain" ])

let () = Test.case "the real fetcher: only https, and GitHub that can't be reached" (fun () ->
  Test.check "http" (Test.contains (refused (fun () -> !R.fetcher "http://api.github.com/x")) "Only https");
  Test.check "nothing listens" (Test.contains (refused (fun () -> R.fetch "https://127.0.0.1:1/x")) "GitHub can't be reached");
  let path = Option.value ~default:"" (Sys.getenv_opt "PATH") in
  Unix.putenv "PATH" "/nonexistent-for-lyn";
  let m = Fun.protect ~finally:(fun () -> Unix.putenv "PATH" path) (fun () -> refused (fun () -> !R.fetcher "https://127.0.0.1:1/x")) in
  Test.check "no curl" (Test.contains m "curl can't be run");
  (* a file of that name where the app runs isn't it, whatever PATH says *)
  in_tmp (fun dir ->
      let p = Filename.concat dir "curl" in
      Out_channel.with_open_bin p (fun oc -> output_string oc "#!/bin/sh\necho started > started\n");
      Unix.chmod p 0o755;
      Unix.putenv "PATH" ".::" ;
      Fun.protect ~finally:(fun () -> Unix.putenv "PATH" path; R.remove p) (fun () ->
          Test.check "no curl either" (Test.contains (refused (fun () -> R.curl [| "--version" |])) "curl can't be run");
          Test.check "not started" (not (Sys.file_exists (Filename.concat dir "started")));
          Test.same (R.program "curl") None;
          Unix.putenv "PATH" (".:" ^ dir);
          Test.same (R.program "curl") (Some p);
          (* a folder isn't a program *)
          Unix.mkdir (Filename.concat dir "folder") 0o755;
          Test.same (R.program "folder") None));
  (* LYN_GITHUB_BASE: this computer only, never in production *)
  let base v = Hashtbl.replace Lyn.Config.file "LYN_GITHUB_BASE" v; R.local_base () in
  Fun.protect ~finally:(fun () -> Hashtbl.remove Lyn.Config.file "LYN_GITHUB_BASE") (fun () ->
      Test.same (List.map base [ "http://127.0.0.1:9"; "http://localhost:9"; "http://example.com"; "https://127.0.0.1:9" ]) [ Some "http://127.0.0.1:9"; Some "http://localhost:9"; None; None ];
      ignore (base "http://127.0.0.1:1");
      Test.check "only GitHub's addresses" (Test.contains (refused (fun () -> R.fetch "https://example.com/x")) "Only GitHub");
      Test.check "and those, at the base" (Test.contains (refused (fun () -> R.fetch "https://api.github.com/x")) "can't be reached");
      let env = Option.value ~default:"" (Sys.getenv_opt "LYN_ENV") in
      Unix.putenv "LYN_ENV" "production";
      let p = Fun.protect ~finally:(fun () -> Unix.putenv "LYN_ENV" env) (fun () -> base "http://127.0.0.1:9") in
      Test.same p None))

let () = Test.case "the commit of a branch" (fun () ->
  in_tmp (fun _ ->
      Test.same (R.resolve "o/r" (String.make 40 'A')) (Some (sha 'a'));
      Test.same !asked [];
      commit_of "o/r" "main" (sha 'b');
      Test.same (R.resolve "o/r" "main") (Some (sha 'b'));
      Test.same (R.resolve "o/r" "main") (Some (sha 'b'));
      Test.same (List.length !asked) 1;
      List.iter (fun (b, st, body) -> answer (api ("o/r/commits/" ^ b)) st body)
        [ ("gone", 404, ""); ("empty", 409, ""); ("odd", 422, ""); ("limited", 403, ""); ("slow", 429, ""); ("nosha", 200, {|{"sha":"nope"}|}); ("junk", 200, "<html>"); ("broken", 500, "") ];
      Test.same (List.map (fun b -> R.resolve "o/r" b) [ "gone"; "empty"; "odd" ]) [ None; None; None ];
      Test.check "rate limited" (List.for_all (fun b -> Test.contains (refused (fun () -> R.resolve "o/r" b)) "refuses for now") [ "limited"; "slow" ]);
      Test.check "no sha" (Test.contains (refused (fun () -> R.resolve "o/r" "nosha")) "Could not resolve o/r@nosha to a commit");
      Test.check "not JSON" (Test.contains (refused (fun () -> R.resolve "o/r" "junk")) "(HTTP 200)");
      Test.check "an error" (Test.contains (refused (fun () -> R.resolve "o/r" "broken")) "(HTTP 500)")))

let () = Test.case "a registry, in both shapes" (fun () ->
  in_tmp (fun _ ->
      let c = sha 'c' in
      commit_of "o/reg" "main" c;
      answer (raw "o/reg" c "registry.json") 200
        {|{"components":[
           {"name":"Card","file":"/cards/card.lyno","version":"2.0.0","category":"Layout","tags":["A"," b ",3],"demo":"cards/demo.lyno","docs":"/cards/README.md","faq":"../x.md","image":"cards/p.png",
            "contributor":{"name":"Ann","website":"https://ann.example","date":"2026-01-02"}},
           {"file":"x/bundle.lyn-ui.json","author":"Bo","website":"javascript:x","date":"2025"},
           {"file":"../evil.lyno"}, {"name":"no file"}, "junk"]}|};
      let l = R.list ~repo:"o/reg" ~branch:"main" ~refresh:false in
      Test.same (Json.get_string l "source", Json.get l "cached", Json.get_string l "commit") ("registry.json", Some (Json.Bool false), c);
      let items = Json.get_array l "items" in
      Test.same (List.map (fun i -> (Json.get_string i "name", Json.get_string i "file", Json.get_string i "kind")) items) [ ("Card", "cards/card.lyno", "lyn"); ("bundle", "x/bundle.lyn-ui.json", "bundle") ];
      let card = List.hd items and b = List.nth items 1 in
      Test.same (Json.get_string card "author", Json.get card "website", Json.get_string card "contributedAt") ("Ann", Some (Json.Str "https://ann.example"), "2026-01-02");
      Test.same (Json.get card "docs", Json.get card "faq", Json.get_string card "imageUrl") (Some (Json.Str "cards/README.md"), Some Json.Null, raw "o/reg" c "cards/p.png");
      Test.same (Json.get_string b "author", Json.get b "website", Json.get_string b "contributedAt", Json.get_string b "version", Json.get_string b "category") ("Bo", Some Json.Null, "2025", "1.0.0", "General");
      Test.same (Json.get_array l "tags", Json.get_array l "categories") ([ Json.Str "a"; Str "b" ], [ Json.Str "General"; Str "Layout" ]);
      (* a registry that is a list; one that has nothing *)
      let d = sha 'd' in
      commit_of "o/list" "main" d;
      answer (raw "o/list" d "registry.json") 200 {|[{"file":"a.lyno"}]|};
      Test.same (List.length (Json.get_array (R.list ~repo:"o/list" ~branch:"main" ~refresh:false) "items")) 1;
      answer (raw "o/list" d "registry.json") 200 {|{"other":1}|};
      Test.same (Json.get (R.list ~repo:"o/list" ~branch:"main" ~refresh:true) "empty") (Some (Json.Bool true))))

let () = Test.case "the tree, when there is no registry" (fun () ->
  in_tmp (fun _ ->
      let c = sha 'e' in
      commit_of "o/tree" "main" c;
      let tree paths = Json.to_string (Obj [ ("tree", Arr (List.map (fun (p, ty) -> Json.Obj [ ("path", Str p); ("type", Str ty) ]) paths @ [ Json.Obj [ ("type", Str "blob") ] ])) ]) in
      answer (api ("o/tree/git/trees/" ^ c ^ "?recursive=1")) 200
        (tree
           [ ("components/form-kit/Button/component/button.lyno", "blob"); ("components/form-kit/Button/component/other.lyno", "blob"); ("components/form-kit/Button/demo/demo.lyno", "blob");
             ("components/form-kit/Button/docs/README.md", "blob"); ("components/form-kit/Button/preview/p.PNG", "blob"); ("components/form-kit/Button/preview/notes.txt", "blob");
             ("components/Badge/component/badge.lyn-ui.json", "blob"); ("Tag/component/tag.lyno", "blob"); ("Tag/faq/faq.md", "blob"); ("Lonely/demo/demo.lyno", "blob");
             ("components/bad name/x/component/x.lyno", "blob"); ("components/X/component", "tree"); ("README.md", "blob"); ("components/Y/component/y.txt", "blob") ]);
      let l = R.list ~repo:"o/tree" ~branch:"main" ~refresh:false in
      Test.same (Json.get_string l "source") "github-tree";
      let items = Json.get_array l "items" in
      Test.same (List.map (fun i -> (Json.get_string i "name", Json.get_string i "category", Json.get_string i "file")) items)
        [ ("Button", "Form kit", "components/form-kit/Button/component/button.lyno"); ("Badge", "Components", "components/Badge/component/badge.lyn-ui.json"); ("Tag", "Components", "Tag/component/tag.lyno") ];
      let button = List.hd items in
      Test.same (Json.get_array button "tags", Json.get button "image") ([ Json.Str "form kit"; Str "lyn"; Str "demo"; Str "docs" ], Some (Json.Str "components/form-kit/Button/preview/p.PNG"));
      Test.same (Json.get_string button "website", Json.get_string button "author") ("https://github.com/o", "o");
      (* the tree's answers that aren't one *)
      let t status body = answer (api ("o/tree/git/trees/" ^ c ^ "?recursive=1")) status body; R.list ~repo:"o/tree" ~branch:"main" ~refresh:true in
      Test.same (Json.get_string (t 404 "") "source", Json.get_string (t 409 "") "source") ("github", "github");
      Test.check "an error" (Test.contains (refused (fun () -> t 502 "")) "(HTTP 502)");
      Test.check "not JSON" (Test.contains (refused (fun () -> t 200 "{")) "isn't JSON");
      (* no such branch: an empty list *)
      answer (api "o/tree/commits/none") 404 "";
      Test.same (Json.get (R.list ~repo:"o/tree" ~branch:"none" ~refresh:false) "commit") (Some Json.Null)))

let () = Test.case "the list's cache: fresh, from the future, broken, refreshed" (fun () ->
  in_tmp (fun _ ->
      let c = sha 'f' in
      commit_of "o/c" "main" c;
      answer (raw "o/c" c "registry.json") 200 {|[{"file":"a.lyno"}]|};
      let first = R.list ~repo:"o/c" ~branch:"main" ~refresh:false in
      let n = List.length !asked in
      let again = R.list ~repo:"o/c" ~branch:"main" ~refresh:false in
      Test.same (Json.get first "cached", Json.get again "cached", List.length !asked) (Some (Json.Bool false), Some (Json.Bool true), n);
      let file = Filename.concat ".lyn-cache" ("remote-ui-" ^ Crypto.sha256_hex "o/c@main" ^ ".json") in
      let t = Unix.gettimeofday () in
      Unix.utimes file (t +. 3600.) (t +. 3600.);
      Test.same (Json.get (R.list ~repo:"o/c" ~branch:"main" ~refresh:false) "cached") (Some (Json.Bool false));
      Out_channel.with_open_bin file (fun oc -> output_string oc "[1]");
      Test.same (Json.get (R.list ~repo:"o/c" ~branch:"main" ~refresh:false) "cached") (Some (Json.Bool false));
      Unix.utimes file (t -. 400.) (t -. 400.);
      Test.same (Json.get (R.list ~repo:"o/c" ~branch:"main" ~refresh:false) "cached") (Some (Json.Bool false));
      (* a cache folder that can't be made: the list all the same *)
      let before = Lyn.App.it.cache in
      Lyn.App.it.cache <- "/nonexistent-for-lyn/cache";
      let l = Fun.protect ~finally:(fun () -> Lyn.App.it.cache <- before) (fun () -> R.list ~repo:"o/c" ~branch:"main" ~refresh:true) in
      Test.same (List.length (Json.get_array l "items")) 1))

let () = Test.case "previews and installs" (fun () ->
  in_tmp (fun dir ->
      let c = sha '1' in
      commit_of "o/p" "main" c;
      answer (raw "o/p" c "a.lyno") 200 "let A () = <p>a</p>\n";
      answer (raw "o/p" c "README.md") 200 "# A";
      answer (raw "o/p" c "b.lyn-ui.json") 200 (Json.to_string (Obj [ ("schema", Str "lyn-ui/v1"); ("name", Str "B"); ("source", Str "let B () = <p>b</p>\n") ]));
      answer (raw "o/p" c "nosource.lyn-ui.json") 200 {|{"name":"N"}|};
      answer (raw "o/p" c "junk.lyn-ui.json") 200 "not json";
      answer (raw "o/p" c "none.lyno") 200 "let x = 1\n";
      let p file = R.preview ~file ~repo:"o/p" ~branch:"main" in
      Test.same (Json.get_string (p "/a.lyno") "file", Json.get_string (p "a.lyno") "kind", Json.get_string (p "a.lyno") "sha256") ("a.lyno", "lyn", Crypto.sha256_hex "let A () = <p>a</p>\n");
      Test.same (Json.get_string (p "README.md") "kind") "markdown";
      Test.same (Json.get_string (p "b.lyn-ui.json") "source", Json.get_string (p "b.lyn-ui.json") "kind") ("let B () = <p>b</p>\n", "bundle");
      Test.same (Json.get_string (p "nosource.lyn-ui.json") "source") {|{"name":"N"}|};
      Test.same (Json.get (p "junk.lyn-ui.json") "bundle", Json.get_string (p "junk.lyn-ui.json") "source") (Some Json.Null, "not json");
      Test.check "a path that isn't one" (Test.contains (refused (fun () -> p "../x.lyno")) "Invalid remote component file path");
      Test.check "not there" (Test.contains (refused (fun () -> p "missing.lyno")) "(HTTP 404)");
      answer (api "o/p/commits/gone") 404 "";
      Test.check "no such branch" (Test.contains (refused (fun () -> R.preview ~file:"a.lyno" ~repo:"o/p" ~branch:"gone")) "has no branch or commit 'gone'");
      (* installs: a component, a bundle; what isn't one; the lock file *)
      let comps = Filename.concat dir "ui/components" in
      let install ?(force = false) ?commit file = R.install ~file ~repo:"o/p" ~branch:"main" ?commit ~force comps in
      Test.check "only components" (Test.contains (refused (fun () -> install "README.md")) "Only .lyno, .lml or .lyn-ui.json");
      Test.check "a file without one" (Test.contains (refused (fun () -> install "none.lyno")) "defines no component");
      Out_channel.with_open_bin R.lock_file (fun oc -> output_string oc "not json");
      let path, commit, _ = install "a.lyno" in
      Test.same (Filename.basename path, commit) ("a.lyno", c);
      let path, _, _ = install ~commit:c "b.lyn-ui.json" in
      Test.same (Filename.basename path) "b.lyno";
      (* the app's extension counts, not the repository's; and a component that is there keeps its file *)
      let it = Lyn.App.it in
      answer (raw "o/p" c "kit/c.lml") 200 "let C () = <p>c</p>\n";
      let name file = let path, _, _ = install file in Filename.basename path in
      Test.same (name "kit/c.lml") "c.lyno";
      Sys.remove (Filename.concat comps "c.lyno");
      it.extension <- "lml";
      Fun.protect ~finally:(fun () -> it.extension <- "lyno") (fun () ->
          Test.same (name "kit/c.lml") "c.lml";
          Test.check "it is there as a.lyno" (Test.contains (refused (fun () -> install "a.lyno")) "a.lyno"));
      Test.check "it is there as c.lml" (Test.contains (refused (fun () -> install "kit/c.lml")) "c.lml");
      List.iter (fun f -> Test.check f (Test.contains (refused (fun () -> install f)) "can be installed")) [ "c.ml"; "c.lml.ml"; "kit/../c.lml"; "c.LML" ];
      Lyn.Ui_kit.(Sys.remove (target comps "C"));
      Sys.remove R.lock_file;
      ignore (install ~force:true "a.lyno"); ignore (install ~force:true "b.lyn-ui.json");
      let lock = R.read_lock () in
      Test.same (List.length (match Json.get lock "components" with Some (Obj l) -> l | _ -> [])) 2;
      Out_channel.with_open_bin R.lock_file (fun oc -> output_string oc {|{"components":[]}|});
      ignore (install ~force:true "a.lyno");
      (* the same commit with other bytes is refused *)
      answer (raw "o/p" c "a.lyno") 200 "let A () = <p>changed</p>\n";
      Test.check "tampered" (Test.contains (refused (fun () -> install ~force:true "a.lyno")) "doesn't match the sha256");
      Sys.remove R.lock_file;
      Test.same (R.read_lock ()) (Json.Obj [ ("components", Json.Obj []) ])))

let () = Test.case "a live demo needs lyno serve, and two components" (fun () ->
  in_tmp (fun _ ->
      let c = sha '2' in
      commit_of "o/d" "main" c;
      answer (raw "o/d" c "card.lyno") 200 "let Card () = <p>card</p>\n";
      answer (raw "o/d" c "demo.lyno") 200 "let Demo () = <Card />\n";
      answer (raw "o/d" c "none.lyno") 200 "let x = 1\n";
      let lyno = Option.value ~default:"" (Sys.getenv_opt "LYN_LYNO") in
      Unix.putenv "LYN_LYNO" "";
      Fun.protect ~finally:(fun () -> Unix.putenv "LYN_LYNO" lyno) (fun () ->
          let a = R.demo ~file:"card.lyno" ~demo:"demo.lyno" ~repo:"o/d" ~branch:"main" in
          Test.same (a.status, Lyn.Http.Response.header a "X-Frame-Options", Lyn.Http.Response.header a "Cache-Control", Lyn.Http.Response.header a "Referrer-Policy") (500, Some "SAMEORIGIN", Some "no-store", Some "no-referrer");
          Test.check "a sandbox of its own, errors too" (match Lyn.Http.Response.header a "Content-Security-Policy" with Some p -> String.starts_with ~prefix:"sandbox allow-scripts;" p | None -> false);
          Test.check "says why" (Test.contains a.body "lyno serve");
          Test.check "the component" (Test.contains (refused (fun () -> R.demo ~file:"none.lyno" ~demo:"demo.lyno" ~repo:"o/d" ~branch:"main")) "none.lyno defines no component");
          Test.check "the demo" (Test.contains (refused (fun () -> R.demo ~file:"card.lyno" ~demo:"none.lyno" ~repo:"o/d" ~branch:"main")) "none.lyno defines no component"))))

(* a lyno whose build runs this shell text in the demo's folder ($2) *)
let fake_lyno dir name text =
  let p = Filename.concat dir name in
  Out_channel.with_open_bin p (fun oc -> output_string oc ("#!/bin/sh\n" ^ text));
  Unix.chmod p 0o755;
  p

(* ... and makes a dist/app that writes this page *)
let lyno_making dir name page =
  fake_lyno dir name (Printf.sprintf "mkdir -p \"$2/dist\"\ncat > \"$2/dist/app\" <<'APP'\n#!/bin/sh\ncat <<'PAGE'\n%s\nPAGE\nAPP\nchmod +x \"$2/dist/app\"\n" page)

let () = Test.case "a live demo: its page, the nonce of its scripts, and each way it can fail" (fun () ->
  in_tmp (fun dir ->
      let c = sha '3' in
      commit_of "o/live" "main" c;
      answer (raw "o/live" c "card.lyno") 200 "let Card () = <p>card</p>\n";
      answer (raw "o/live" c "demo.lyno") 200 "let Demo () = <Card />\n";
      let before = Option.value ~default:"" (Sys.getenv_opt "LYN_LYNO") in
      Fun.protect ~finally:(fun () -> Unix.putenv "LYN_LYNO" before) (fun () ->
          let run lyno = Unix.putenv "LYN_LYNO" lyno; R.demo ~file:"card.lyno" ~demo:"demo.lyno" ~repo:"o/live" ~branch:"main" in
          let csp (a : Lyn.Http.Response.t) = Option.value ~default:"" (Lyn.Http.Response.header a "Content-Security-Policy") in
          let a = run (lyno_making dir "good" {|<html><head><script nonce="aBc+/=_-">x</script></head><body><p>hi</p></body></html>|}) in
          Test.same a.status 200;
          Test.check "the scripts' nonce" (Test.contains (csp a) "script-src 'self' 'nonce-aBc+/=_-';" && String.starts_with ~prefix:"sandbox allow-scripts;" (csp a));
          Test.check "the page, in a body of its own style" (Test.contains a.body "<body style=\"margin:0;padding:16px" && Test.contains a.body "<p>hi</p>");
          let a = run (lyno_making dir "odd" {|<html><script nonce="a;b'">x</script><body><p>x</p></body></html>|}) in
          Test.check "a nonce that isn't one is left out" (a.status = 200 && Test.contains (csp a) "script-src 'self';" && not (Test.contains (csp a) "nonce"));
          let a = run (lyno_making dir "open" {|<html><script nonce="abc></script><body></body>|}) in
          Test.check "and one that isn't closed" (a.status = 200 && not (Test.contains (csp a) "nonce"));
          let a = run (lyno_making dir "nothing" "") in
          Test.check "a program that ends without a page" (a.status = 500 && Test.contains a.body "ended without a page" && Test.contains (csp a) "sandbox");
          let a = run (fake_lyno dir "refused" "echo \"This demo isn't built, because of what it uses:\"\necho 'demo.lyno:1: Sys isnt one'\nexit 1\n") in
          Test.check "a demo that uses what it may not, in the words of lyno demo" (a.status = 500 && String.starts_with ~prefix:"This demo isn't built" a.body && Test.contains a.body "demo.lyno:1: Sys" && not (Test.contains a.body "compile"));
          let a = run (lyno_making dir "plain" {|<html><body><p>no scripts</p></body></html>|}) in
          Test.check "a page without scripts: none" (a.status = 200 && Test.contains (csp a) "script-src 'self';");
          let a = run (fake_lyno dir "broken" "echo 'demo.lyno:3: Card takes no title' >&2\nexit 1\n") in
          Test.check "a demo that doesn't compile" (a.status = 500 && Test.contains a.body "The demo doesn't compile" && Test.contains a.body "Card takes no title");
          let a = run (fake_lyno dir "loud" "head -c 6000000 /dev/zero | tr '\\000' x\n") in
          Test.check "a build that writes too much" (a.status = 500 && Test.contains a.body "The demo doesn't compile" && Test.contains a.body "wrote more than");
          let a = run (fake_lyno dir "crash" "mkdir -p \"$2/dist\"\nprintf '#!/bin/sh\\necho gone >&2\\nexit 3\\n' > \"$2/dist/app\"\nchmod +x \"$2/dist/app\"\n") in
          Test.check "a demo that doesn't render" (a.status = 500 && Test.contains a.body "The demo didn't render" && Test.contains a.body "gone"))))

let () = Test.case "a category with an underscore; a list that can't be kept; a bundle that isn't JSON" (fun () ->
  in_tmp (fun dir ->
      let c = sha '4' in
      commit_of "o/under" "main" c;
      answer (api ("o/under/git/trees/" ^ c ^ "?recursive=1")) 200 {|{"tree":[{"path":"components/data_grid/Grid/component/grid.lyno","type":"blob"}]}|};
      (* where the cache would be is a file: the list is made all the same, and not kept *)
      let cache = Lyn.App.it.cache in
      Lyn.App.it.cache <- Filename.concat dir "not-a-folder";
      Out_channel.with_open_bin Lyn.App.it.cache (fun oc -> output_string oc "x");
      Fun.protect ~finally:(fun () -> Lyn.App.it.cache <- cache) (fun () ->
          let l = R.list ~repo:"o/under" ~branch:"main" ~refresh:false in
          Test.same (List.map (fun i -> Json.get_string i "category") (Json.get_array l "items")) [ "Data grid" ];
          Test.same (Json.get (R.list ~repo:"o/under" ~branch:"main" ~refresh:false) "cached") (Some (Json.Bool false)));
      answer (raw "o/under" c "junk.lyn-ui.json") 200 "not json";
      Test.check "a bundle that isn't JSON isn't installed"
        (refused (fun () -> R.install ~file:"junk.lyn-ui.json" ~repo:"o/under" ~branch:"main" ~force:false (Filename.concat dir "ui/components")) <> "")))
