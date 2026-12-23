(* What a demo of the Online Explorer may do (lib/confine.ml). It holds for good for the process that it is asked in,
   so each case is this program again, with INSIDE_CONFINED saying which: it tries things and prints how they end. *)

module C = Lyn.Confine
module R = Lyn.Remote

let attempt what f = Printf.printf "%s: %s\n%!" what (match f () with () -> "yes" | exception (Sys_error _ | Unix.Unix_error _) -> "no")
let write p = Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_trunc ] 0o600 p (fun oc -> output_string oc "x")
let read p = ignore (In_channel.with_open_bin p In_channel.input_all)
let connect port = let s = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in Fun.protect ~finally:(fun () -> Unix.close s) (fun () -> Unix.connect s (ADDR_INET (Unix.inet_addr_loopback, port)))
let run () =
  let pid = Unix.create_process "/bin/echo" [| "echo" |] Unix.stdin Unix.stderr Unix.stderr in
  match Unix.waitpid [] pid with _, WEXITED 0 -> () | _ -> raise (Sys_error "it ended badly")

(* the other process: folder, a file that isn't in it, a port that somebody listens at, a process *)
let () =
  match String.split_on_char '|' (Option.value ~default:"" (Sys.getenv_opt "INSIDE_CONFINED")) with
  | [ how; dir; outside; port; pid ] ->
      (match C.start ~build:(how = "build") dir [] with
       | () -> ()
       | exception C.Can't why -> Printf.printf "can't: %s\n" why; exit 3);
      let within = Filename.concat dir "within" in
      attempt "reads its folder" (fun () -> read within);
      attempt "reads elsewhere" (fun () -> read outside);
      attempt "lists elsewhere" (fun () -> ignore (Sys.readdir (Filename.dirname outside)));
      attempt "writes in its folder" (fun () -> write (Filename.concat dir "new"));
      attempt "writes over a file of it" (fun () -> write within);
      attempt "writes elsewhere" (fun () -> write (outside ^ ".new"));
      attempt "removes elsewhere" (fun () -> Unix.unlink outside);
      attempt "runs a program" run;
      attempt "connects" (fun () -> connect (int_of_string port));
      attempt "listens" (fun () -> let s = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in Unix.bind s (ADDR_INET (Unix.inet_addr_loopback, 0)); Unix.listen s 1);
      if how <> "build" then attempt "signals another process" (fun () -> Unix.kill (int_of_string pid) 0);
      (* and what a page needs still works *)
      attempt "has random bytes" (fun () -> if String.length (Lyn.Crypto.random_hex 8) <> 16 then raise (Sys_error "none"));
      attempt "knows the time" (fun () -> ignore (Lyn.Browser.today (), Unix.gettimeofday ()); Unix.sleepf 0.001);
      attempt "has a database in memory" (fun () -> ignore (Lyn.Sqlite.open_memory ()));
      attempt "grows" (fun () -> ignore (Array.init 100_000 (fun i -> Bytes.make 64 (Char.chr (i land 255)))); Gc.full_major ());
      exit 0
  | [ "hog" ] ->
      let b = Bytes.make 500_000_000 'x' in
      Unix.sleepf 5.;
      print_char (Bytes.get b 1);
      exit 0
  | _ -> ()

let confined how =
  let temp = Unix.realpath (Filename.get_temp_dir_name ()) in
  let top = Filename.concat temp ("lyn-confined-" ^ Lyn.Crypto.random_hex 6) in
  let dir = Filename.concat top "a \"demo\"" and other = Filename.concat top "other" in
  List.iter (fun d -> Unix.mkdir d 0o700) [ top; dir; other ];
  let outside = Filename.concat other "secret" in
  List.iter write [ outside; Filename.concat dir "within" ];
  let server = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Unix.bind server (ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen server 5;
  let port = match Unix.getsockname server with ADDR_INET (_, p) -> p | ADDR_UNIX _ -> 0 in
  Fun.protect ~finally:(fun () -> Unix.close server; R.remove top) (fun () ->
      let env = [| "PATH=/usr/bin:/bin"; Printf.sprintf "INSIDE_CONFINED=%s|%s|%s|%d|%d" how dir outside port (Unix.getppid ()) |] in
      let r = R.run_limited ~cwd:dir ~env ~seconds:20. ~memory:0 ~files:1_000_000 ~output:100_000 [| Unix.realpath Sys.executable_name |] in
      Test.check "the other file is still there" (Sys.file_exists outside && not (Sys.file_exists (outside ^ ".new")));
      match r with R.Ran (_, out, err) -> (String.trim out, err) | Over w -> ("over: " ^ w, ""))

let works = "has random bytes: yes\nknows the time: yes\nhas a database in memory: yes\ngrows: yes"

let same (out, err) wanted = if out <> wanted then raise (Test.Wrong (Printf.sprintf "%s\n%s" out err))

let () =
  if C.missing () = None then (
    Test.case "what draws a demo reads its folder, and nothing else" (fun () ->
      same (confined "draw")
        ("reads its folder: yes\nreads elsewhere: no\nlists elsewhere: no\nwrites in its folder: no\nwrites over a file of it: no\nwrites elsewhere: no\nremoves elsewhere: no\n\
          runs a program: no\nconnects: no\nlistens: no\nsignals another process: no\n" ^ works));
    Test.case "what builds a demo writes in its folder, runs programs, and has no network" (fun () ->
      same (confined "build")
        ("reads its folder: yes\nreads elsewhere: no\nlists elsewhere: no\nwrites in its folder: yes\nwrites over a file of it: yes\nwrites elsewhere: no\nremoves elsewhere: no\n\
          runs a program: yes\nconnects: no\nlistens: no\n" ^ works)))

let () = Test.case "a demo that takes more memory than it may have" (fun () ->
  match R.run_limited ~cwd:"/" ~env:[| "INSIDE_CONFINED=hog" |] ~seconds:20. ~memory:300_000_000 ~files:0 ~output:100_000 [| Unix.realpath Sys.executable_name |] with
  | R.Ran (true, _, _) -> raise (Test.Wrong "it had it")
  | Over w when C.system () = "macos" -> Test.same_text w "it was stopped: it used more than 286 MB of memory"
  | _ -> () (* (Linux doesn't give it) *))

let () = Test.case "a demo's folder that isn't there" (fun () ->
  match C.start ~build:false "/nowhere/at/all" [] with () -> raise (Test.Wrong "confined") | exception C.Can't why -> Test.same_text why "/nowhere/at/all isn't there")

let () = Test.case "the folders of a build: as they are really called, and none that the demo is in" (fun () ->
  let temp = Unix.realpath (Filename.get_temp_dir_name ()) in
  Test.same (C.paths (temp ^ "/x") [ (temp, C.Run); ("/", C.Read); ("/nowhere/at/all", C.Read); ("/usr", C.Run); ("/usr/../usr/bin", C.Read) ]) [ ("/usr", C.Run); ("/usr/bin", C.Read) ])

let () = Test.case "macOS's profile: names in quotes, and nothing allowed that isn't listed" (fun () ->
  let l = [ ({|/a "b\c|}, C.All); ("/usr", C.Run) ] in
  let draw = C.profile ~build:false l and build = C.profile ~build:true l in
  Test.check "a name can't end its text" (Test.contains draw {|(subpath "/a \"b\\c")|});
  Test.check "a drawing: denied unless listed" (String.starts_with ~prefix:"(version 1)(deny default)" draw && not (Test.contains draw "file-write") && not (Test.contains draw "process-exec") && not (Test.contains draw "network"));
  Test.check "a build: no network, and writes only in its folder" (Test.contains build "(deny network*)" && Test.contains build {|(allow file-write* (literal "/dev/null") (subpath "/a \"b\\c"))|}))

let () = Test.case "a system without a way to confine says so" (fun () ->
  (* (asked only where it is another system's: this process goes on) *)
  let unless system why = if C.system () <> system then Test.check "says why" (why () <> "") in
  unless "linux" C.has_landlock;
  unless "linux" (fun () -> C.landlock [||]);
  unless "linux" (fun () -> C.seccomp true);
  unless "macos" (fun () -> C.sandbox_init "(version 1)");
  Test.check "the memory of a process that isn't there" (R.resident 0 = 0))
