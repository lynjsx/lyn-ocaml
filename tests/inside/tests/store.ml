(* What Studio keeps of mails and runs (lib/activity.ml), where something is wrong with its folder: nothing is kept or
   shown then, and nobody is stopped. (tests/test_activity.mjs has what it does when all is well.) *)

module A = Lyn.Activity
module J = Lyn.Json

let ( / ) = Filename.concat
let write p s = Out_channel.with_open_bin p (fun oc -> output_string oc s)
let mail subject = A.add_mail ~from:"a@x.test" ~to_:[ "b@x.test" ] ~subject ~text:"t" ~html:"" ~headers:[] ~transport:"log"
let subjects () = List.map (fun (_, j) -> J.get_string j "subject") (A.mails ())

(* in a cache folder of its own, as in development *)
let kept f =
  let root = Filename.concat (Filename.get_temp_dir_name ()) ("lyn-store-" ^ Lyn.Crypto.random_hex 6) in
  Unix.mkdir root 0o700;
  let env = Option.value ~default:"" (Sys.getenv_opt "LYN_ENV") and before = !A.cache in
  Unix.putenv "LYN_ENV" "development";
  A.cache := Some root;
  Fun.protect ~finally:(fun () -> A.cache := before; Unix.putenv "LYN_ENV" env; Lyn.Remote.remove root) (fun () -> f root)

let () = Test.case "nothing is kept before Studio was opened, by another environment, or on another computer" (fun () ->
  kept (fun root ->
      mail "too early" A.Sent;
      Test.same (subjects (), Sys.file_exists (root / "studio")) ([], false);
      A.renew ();
      mail "kept" A.Sent;
      A.renew ();
      Test.same (subjects ()) [ "kept" ];
      Unix.putenv "LYN_ENV" "production";
      A.renew ();
      mail "in production" A.Sent;
      Test.same (subjects ()) [];
      Unix.putenv "LYN_ENV" "nonsense";
      Test.same (subjects ()) [];
      Unix.putenv "LYN_ENV" "development";
      Test.same (subjects ()) [ "kept" ];
      let on = root / "studio" / "on.json" in
      List.iter (fun s -> write on s; Test.same (subjects ()) [])
        [ {|{"machine":"another","until":99999999999}|}; {|{"machine":1}|}; "{}"; "[]"; "nonsense"; "" ];
      Test.same (List.length (A.files (root / "studio" / "mail") ".json")) 1;
      (* the day is over: what was kept goes *)
      write on (J.to_string (Obj [ ("machine", Str (A.machine ())); ("until", Int 5L) ]));
      Test.same (subjects ()) [];
      Test.same (A.files (root / "studio" / "mail") ".json") [];
      A.cache := None;
      A.renew ();
      A.clear_mails ();
      Test.same (subjects ()) []))

let () = Test.case "a folder that others can open, or that is something else, isn't used" (fun () ->
  kept (fun root ->
      let studio = root / "studio" in
      write studio "a file";
      A.renew ();
      Test.same (A.folder root "mail") None;
      Sys.remove studio;
      let elsewhere = root / "elsewhere" in
      Unix.mkdir elsewhere 0o700;
      Unix.symlink elsewhere studio;
      A.renew ();
      mail "through a link" A.Sent;
      Test.same (Array.to_list (Sys.readdir elsewhere)) [];
      Sys.remove studio;
      (* one that is too open is closed when it is used again *)
      Unix.mkdir studio 0o755;
      A.renew ();
      Test.same ((Unix.stat studio).st_perm land 0o777) 0o700;
      write (studio / "mail") "a file";
      mail "no folder" A.Sent;
      Test.same (subjects ()) [];
      Sys.remove (studio / "mail");
      mail "there" A.Sent;
      Unix.chmod studio 0o755;
      Test.same (subjects ()) [];
      Unix.chmod studio 0o700;
      Test.same (subjects ()) [ "there" ];
      Test.check "not a folder" (not (A.is_private (root / "nothing")));
      if Unix.geteuid () <> 0 then (
        Unix.chmod studio 0o700;
        Unix.chmod (root / "elsewhere") 0o500;
        Test.same (A.folder (root / "elsewhere") "mail") None;
        Unix.chmod (root / "elsewhere") 0o700)))

let () = Test.case "mails: a failed one without words, files that aren't mails, what a dead process left" (fun () ->
  kept (fun root ->
      A.renew ();
      mail "failed" (A.Failed "");
      mail "why" (A.Failed "smtp://a:b@h no");
      Test.same (List.map (fun (_, j) -> J.get_string j "error") (A.mails ())) [ "smtp://" ^ Lyn.Mask.hidden ^ "@h no"; "The mail wasn't sent" ];
      let dir = root / "studio" / "mail" in
      let now = A.stamp (Unix.gettimeofday ()) in
      List.iter (fun (n, s) -> write (dir / (now ^ n ^ ".json")) s)
        [ ("00000001", "{}"); ("00000002", "[1]"); ("00000003", "nonsense"); ("00000004", {|{"subject":7}|});
          ("00000005", {|{"subject":"x","transport":"t","status":"sent","from":null,"replyTo":null,"error":null,"text":null,"html":null,"to":"no list","cc":[],"bcc":[],"headers":[],"attachments":[],"sentAt":1,"recipients":1,"cut":false}|});
          ("00000006", {|{"subject":"x","transport":"t","status":"sent","from":null,"replyTo":null,"error":null,"text":null,"html":null,"to":[],"cc":[],"bcc":[],"headers":[],"attachments":[],"sentAt":"1","recipients":1,"cut":false}|});
          ("00000007", {|{"subject":"x","transport":"t","status":"sent","from":null,"replyTo":null,"error":null,"text":null,"html":null,"to":[],"cc":[],"bcc":[],"headers":[],"attachments":[],"sentAt":1,"recipients":1,"cut":0}|}) ];
      Test.same (List.length (A.mails ())) 2;
      (* a half-written file goes after a minute; one that Lyn didn't name stays, however old *)
      let half = "0123456789ab.tmp" and old = "ba9876543210.tmp" in
      let theirs = [ "aaaaaaaaaaaaaaaa-01234567.json"; "draft.tmp"; "list.json"; "zzzzzzzzzzzz.tmp" ] in
      List.iter (fun n -> write (dir / n) "x") (half :: old :: theirs);
      List.iter (fun n -> Unix.utimes (dir / n) 1000. 1000.) (old :: theirs);
      ignore (A.mails ());
      Test.same (List.sort compare (List.map Filename.basename (A.files dir ".tmp"))) [ half; "draft.tmp"; "zzzzzzzzzzzz.tmp" ];
      (* also one of what isn't a mail *)
      let studio = root / "studio" in
      write (studio / old) "x"; write (studio / half) "x";
      Unix.utimes (studio / old) 1000. 1000.;
      (* (another process took it away in the meantime) *)
      Unix.symlink (root / "nowhere") (studio / "cccccccccccc.tmp");
      Test.same (List.length (A.mails ())) 2;
      Test.same (List.map Filename.basename (A.files studio ".tmp")) [ half; "cccccccccccc.tmp" ];
      A.clear_mails ();
      Test.same (List.sort compare (Array.to_list (Sys.readdir dir))) theirs;
      List.iter (fun n -> Sys.remove (dir / n)) theirs;
      (* the disk says no: nobody notices *)
      (match A.write_json (root / "nowhere" / "x.json") Null with () -> raise (Test.Wrong "written") | exception Unix.Unix_error _ -> ());
      Unix.mkdir (dir / "taken.json") 0o700;
      (match A.write_json (dir / "taken.json") Null with () -> raise (Test.Wrong "written") | exception Sys_error _ -> ());
      Test.same (List.map Filename.basename (A.files dir ".tmp")) []))

let () = Test.case "runs: one that ended without a word, a task that is gone, a list that is wrong" (fun () ->
  kept (fun root ->
      let error task = match A.runs () task with false, Obj l -> (match List.assoc_opt "error" l with Some (J.Str s) -> s | _ -> "") | true, _ -> "running" | _ -> "nothing" in
      let none = A.run_started "a" in
      A.run_ended none ~tasks:[ "a" ] ~ms:1. None;
      Test.same_text (error "a") "nothing";
      A.renew ();
      let r = A.run_started "a" in
      Test.same_text (error "a") "running";
      A.run_ended r ~tasks:[ "a"; "b" ] ~ms:1.234 (Some "why");
      Test.same_text (error "a") "why";
      (* the process of this one is gone: its file is there, and nobody holds it *)
      let dir = root / "studio" / "runs" in
      write (dir / (A.stamp (Unix.gettimeofday ()) ^ "0a0b0c0d-" ^ A.key "b" ^ ".run")) "1";
      write (dir / (A.stamp 5. ^ "0a0b0c0d-" ^ A.key "a" ^ ".run")) "1";
      write (dir / (A.stamp 5. ^ "0a0b0c0e-" ^ A.key "c" ^ ".run")) "";
      write (dir / "other.run") "1";
      Test.same (List.map error [ "a"; "b"; "c" ]) [ "why"; A.gone; "nothing" ];
      (* the next one to end takes it into the list; a task that isn't there any more is forgotten *)
      A.run_ended (A.run_started "b") ~tasks:[ "b" ] ~ms:1. None;
      Test.same (List.map error [ "a"; "b" ]) [ "nothing"; "" ];
      Test.same (List.map Filename.basename (A.files dir ".run")) [ A.stamp 5. ^ "0a0b0c0e-" ^ A.key "c" ^ ".run"; "other.run" ];
      let at = A.stamp 1e9 ^ "0a0b0c0d" in
      let one task fields = Printf.sprintf {|{"%s":{"at":"%s",%s}}|} (A.key task) at fields in
      List.iter (fun s -> write (root / "studio" / "schedule.json") s; Test.same_text (error "a") "nothing")
        [ "[]"; "nonsense"; one "a" {|"status":"ran","error":"x","durationMs":1|}; one "a" {|"status":"other","error":null,"durationMs":1|}; one "a" {|"status":"ran","error":null,"durationMs":"1"|}; Printf.sprintf {|{"%s":{"at":"short"}}|} (A.key "a");
          Printf.sprintf {|{"%s":{"at":"%s","status":"ran","error":null,"durationMs":1}}|} (A.key "a") (String.make 25 'x') ];
      write (root / "studio" / "schedule.json") (one "a" {|"status":"failed","error":"it","durationMs":null|});
      Test.same_text (error "a") "it";
      (* somebody else has the lock for good: the task goes on *)
      let lock = Unix.openfile (root / "studio" / "schedule.lock") [ O_RDWR; O_CREAT; O_CLOEXEC ] 0o600 in
      Fun.protect ~finally:(fun () -> Unix.close lock) (fun () ->
          Test.check "taken" (A.flock lock true);
          A.run_ended (A.run_started "a") ~tasks:[ "a" ] ~ms:1. None);
      Test.same_text (error "a") "it";
      (* somebody has it for a moment: the run is noted all the same *)
      let lock = Unix.openfile (root / "studio" / "schedule.lock") [ O_RDWR; O_CREAT; O_CLOEXEC ] 0o600 in
      Test.check "taken again" (A.flock lock true);
      let r = A.run_started "a" in
      let other = Thread.create (fun () -> Thread.delay 0.2; Unix.close lock) () in
      A.run_ended r ~tasks:[ "a" ] ~ms:1. (Some "it waited");
      Thread.join other;
      Test.same_text (error "a") "it waited";
      write (root / "studio" / "schedule.json") (one "a" {|"status":"failed","error":"it","durationMs":null|});
      (* Studio isn't open any more when it ends: nothing is noted, and its file goes *)
      let r = A.run_started "a" in
      Unix.putenv "LYN_ENV" "production";
      A.run_ended r ~tasks:[ "a" ] ~ms:1. (Some "in production");
      Unix.putenv "LYN_ENV" "development";
      Test.same_text (error "a") "it";
      Test.same (List.map Filename.basename (A.files dir ".run")) [ A.stamp 5. ^ "0a0b0c0e-" ^ A.key "c" ^ ".run"; "other.run" ];
      if Unix.geteuid () <> 0 then (
        Unix.chmod dir 0o500;
        Test.same (A.run_started "a" = None) true;
        Unix.chmod dir 0o700);
      Lyn.Remote.remove dir;
      write dir "a file";
      Test.same (A.run_started "a" = None) true))
