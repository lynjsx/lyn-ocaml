(* A component's live demo runs code from a repository: in processes of their own (Remote.run_limited), with an
   environment that has none of the app's settings, in a folder of their own that is removed afterwards, one at a
   time per demo *)

module R = Lyn.Remote

let sh ?(seconds = 5.) ?(output = 1_000_000) ?(files = 0) ?(env = [| "PATH=/usr/bin:/bin" |]) ?(cwd = Filename.get_temp_dir_name ()) script =
  R.run_limited ~cwd ~env ~seconds ~memory:0 ~files ~output [| "/bin/sh"; "-c"; script |]

let said = function R.Ran (ok, out, err) -> Printf.sprintf "%b|%s|%s" ok out err | Over w -> "over: " ^ w
let alive pid = match Unix.kill pid 0 with () -> true | exception Unix.Unix_error _ -> false

let () = Test.case "a demo's process: what it says, and how it ends" (fun () ->
  Test.same (said (sh "echo out; echo err >&2")) "true|out\n|err\n";
  Test.same (said (sh "echo no; exit 3")) "false|no\n|";
  (* it reads nothing of ours, and has none of our files: one open here without close-on-exec isn't open there *)
  let fd = Unix.openfile "/dev/null" [ O_RDONLY ] 0 in
  let n : int = Obj.magic fd in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
      Test.same (said (sh (Printf.sprintf "read x || echo nothing; if [ -e /dev/fd/%d ]; then echo open; else echo closed; fi" n))) "true|nothing\nclosed\n|");
  (* in a session of its own *)
  Test.check "a process group of its own" (match sh "ps -o pgid= -p $$; echo $$" with R.Ran (true, out, _) -> (match String.split_on_char '\n' (String.trim out) with [ g; p ] -> String.trim g = String.trim p | _ -> false) | _ -> false);
  (* a program that isn't there *)
  Test.same (said (R.run_limited ~cwd:"/" ~env:[||] ~seconds:5. ~memory:0 ~files:0 ~output:100 [| "/nowhere/at/all" |])) "false||";
  (* both pipes full at once, and one that is closed early *)
  Test.same (match sh "head -c 200000 /dev/zero; head -c 200000 /dev/zero >&2; echo end" with R.Ran (true, o, e) -> (String.length o, String.length e) | r -> raise (Test.Wrong (said r))) (200004, 200000);
  Test.same (said (sh "exec >&- 2>&-; sleep 0.2; exit 4")) "false||")

let () = Test.case "a demo's process is stopped, with what it started" (fun () ->
  let t0 = Unix.gettimeofday () in
  Test.same (said (sh ~seconds:0.3 "sleep 5")) "over: it was stopped after 0.3 seconds";
  Test.check "soon" (Unix.gettimeofday () -. t0 < 3.);
  Test.same (said (sh ~output:1000 "while :; do echo xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx; done")) "over: it was stopped: it wrote more than 1000 bytes";
  (* written all at once, before anyone looked *)
  Test.same (said (sh ~output:1000 "head -c 5000 /dev/zero")) "over: it was stopped: it wrote more than 1000 bytes";
  (* a file larger than it may write: the system stops it *)
  let dir = Filename.concat (Filename.get_temp_dir_name ()) ("lyn-inside-big-" ^ string_of_int (Unix.getpid ())) in
  (try Unix.mkdir dir 0o700 with Unix.Unix_error (EEXIST, _, _) -> ());
  Fun.protect ~finally:(fun () -> R.remove dir) (fun () ->
      Test.same (said (sh ~cwd:dir ~files:1000 "exec head -c 5000 /dev/zero > big")) "over: it was stopped: it wrote a file larger than 1000 bytes");
  Test.same (said (sh "kill -9 $$")) "over: it was stopped by a signal (out of memory, too much CPU time, or it crashed)";
  (* what it left running when it ended goes too *)
  (* also when it still has the pipes: nobody waits for it *)
  let t0 = Unix.gettimeofday () in
  Test.same (said (sh "sleep 30 & echo on")) "true|on\n|";
  Test.check "at once" (Unix.gettimeofday () -. t0 < 3.);
  match sh "sleep 30 > /dev/null 2>&1 & echo $!" with
  | R.Ran (true, out, _) ->
      let pid = int_of_string (String.trim out) in
      let rec gone n = (not (alive pid)) || (n > 0 && (Unix.sleepf 0.05; gone (n - 1))) in
      Test.check "the process it started is gone" (gone 40)
  | r -> raise (Test.Wrong (said r)))

let () = Test.case "a demo's environment and folder" (fun () ->
  Unix.putenv "DEMO_SECRET" "do-not-leak";
  Unix.putenv "OCAMLPATH" "/somewhere/ocaml";
  Fun.protect ~finally:(fun () -> Unix.putenv "DEMO_SECRET" ""; Unix.putenv "OCAMLPATH" "") (fun () ->
      let dir = R.temp_folder () in
      Test.same ((Unix.stat dir).st_perm land 0o777) 0o700;
      Test.check "named for what it is" (String.starts_with ~prefix:R.folder_name (Filename.basename dir));
      let env = Array.to_list (R.demo_env dir [ "EXTRA=1" ]) in
      Test.check "no secret" (not (List.exists (fun e -> String.starts_with ~prefix:"DEMO_SECRET=" e) env));
      Test.check "what finds OCaml" (List.mem "OCAMLPATH=/somewhere/ocaml" env);
      Test.same (List.filter (fun e -> List.exists (fun p -> String.starts_with ~prefix:p e) [ "HOME="; "TMPDIR="; "LYN_ENV="; "EXTRA=" ]) env) [ "HOME=" ^ dir; "TMPDIR=" ^ dir; "LYN_ENV=development"; "EXTRA=1" ];
      Test.same (said (sh ~cwd:dir ~env:(Array.of_list env) "echo \"$DEMO_SECRET|$HOME|$(pwd -P)\"")) (Printf.sprintf "true|%s|%s\n|" ("|" ^ dir) (Unix.realpath dir));
      (* removed afterwards, whatever is in it; a link is removed, not followed *)
      let outside = Filename.temp_file "lyn-inside" ".keep" in
      Unix.mkdir (Filename.concat dir "locked") 0o700;
      Out_channel.with_open_bin (Filename.concat dir "locked/f") (fun oc -> output_string oc "x");
      Unix.chmod (Filename.concat dir "locked") 0o000;
      Unix.symlink outside (Filename.concat dir "link");
      Unix.symlink (Filename.get_temp_dir_name ()) (Filename.concat dir "dirlink");
      R.remove dir;
      Test.same (Sys.file_exists dir, Sys.file_exists outside, Sys.file_exists (Filename.get_temp_dir_name ())) (false, true, true);
      Sys.remove outside;
      R.remove dir))

let () = Test.case "one demo runs once at a time" (fun () ->
  let order = ref [] and lock = Mutex.create () in
  let note s = Mutex.lock lock; order := s :: !order; Mutex.unlock lock in
  let run name = R.one_at_a_time "same demo" (fun () -> note (name ^ " starts"); Unix.sleepf 0.2; note (name ^ " ends"); Lyn.Http.Response.text "ok") in
  let t = Thread.create (fun () -> ignore (run "first")) () in
  Unix.sleepf 0.05;
  let second = run "second" in
  Thread.join t;
  Test.same (second.status, List.rev !order) (200, [ "first starts"; "first ends"; "second starts"; "second ends" ]);
  (* another demo doesn't wait *)
  Test.same (R.one_at_a_time "other demo" (fun () -> Lyn.Http.Response.text "ok")).status 200;
  (* one that is still running after the wait *)
  let t = Thread.create (fun () -> ignore (R.one_at_a_time "slow demo" (fun () -> Unix.sleepf 0.5; Lyn.Http.Response.text "ok"))) () in
  Unix.sleepf 0.05;
  let busy = R.one_at_a_time ~tries:2 "slow demo" (fun () -> Lyn.Http.Response.text "ran") in
  Thread.join t;
  Test.same (busy.status, Test.contains busy.body "still running") (500, true);
  Test.same (Lyn.Http.Response.header busy "Content-Security-Policy") (Some (R.sandbox ^ "; default-src 'none'; style-src 'unsafe-inline'"));
  (* and when the demo fails, the next one isn't kept waiting *)
  (match R.one_at_a_time "failing demo" (fun () -> failwith "boom") with _ -> () | exception Failure _ -> ());
  Test.same (R.one_at_a_time ~tries:0 "failing demo" (fun () -> Lyn.Http.Response.text "ok")).status 200)

let () = Test.case "a demo's process that a signal ends; folders that can't be removed" (fun () ->
  Test.same (said (sh "kill -SEGV $$")) "over: it was stopped by a signal (out of memory, too much CPU time, or it crashed)";
  (* in a folder that can't be written: what is in it stays, and nothing stops *)
  let top = Filename.concat (Filename.get_temp_dir_name ()) ("lyn-locked-" ^ Lyn.Crypto.random_hex 6) in
  Unix.mkdir top 0o700;
  let sub = Filename.concat top "sub" and file = Filename.concat top "file" in
  Unix.mkdir sub 0o700;
  Out_channel.with_open_bin file (fun oc -> output_string oc "x");
  Unix.chmod top 0o500;
  Fun.protect ~finally:(fun () -> Unix.chmod top 0o700; R.remove top) (fun () ->
      R.remove sub;
      R.remove file;
      if Unix.geteuid () <> 0 then Test.check "still there" (Sys.file_exists sub && Sys.file_exists file));
  Test.check "and then gone" (not (Sys.file_exists top)))

let () = Test.case "what a killed server left of its demos goes when the next one starts" (fun () ->
  let ( / ) = Filename.concat and temp = Filename.get_temp_dir_name () in
  let two_hours_ago = Unix.gettimeofday () -. 7200. in
  let old p = Unix.utimes p two_hours_ago two_hours_ago in
  let dir name = Unix.mkdir (temp / name) 0o700; Out_channel.with_open_bin (temp / name / "f") (fun oc -> output_string oc "x"); temp / name in
  let left = R.temp_folder () in
  Unix.mkdir (left / "sub") 0o700;
  let recent = R.temp_folder () in
  (* others' folders, a file and a link of that name stay as they are *)
  let hex = Lyn.Crypto.random_hex 16 in
  let other = dir ("lyn-other-demo-" ^ hex) and longer = dir (R.folder_name ^ hex ^ "-mine") in
  let file = temp / (R.folder_name ^ Lyn.Crypto.random_hex 16) and link = temp / (R.folder_name ^ Lyn.Crypto.random_hex 16) in
  Out_channel.with_open_bin file (fun oc -> output_string oc "x");
  Unix.symlink other link;
  List.iter old [ left; other; longer; file ];
  Fun.protect ~finally:(fun () -> List.iter R.remove [ left; recent; link; other; longer; file ]) (fun () ->
      R.sweep ();
      Test.same (List.map Sys.file_exists [ left; recent; other / "f"; longer / "f"; file; link / "f" ]) [ false; true; true; true; true; true ]);
  (* and no temporary folder at all is no trouble *)
  let before = Filename.get_temp_dir_name () in
  Fun.protect ~finally:(fun () -> Filename.set_temp_dir_name before) (fun () -> Filename.set_temp_dir_name (temp / "lyn-nowhere"); R.sweep ()))
