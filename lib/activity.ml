(** What Studio keeps itself so that its Activity pages have something to show: the last mails, and the last run of each
    scheduled task. In files in the cache folder (.lyn-cache/studio): a dev server is a new process after each change of
    a file, and Run now has a process of its own.

    Mails hold sign-in and reset links and people's addresses, so nothing is kept unless all of this is so: it is
    development; on.json says so, for this computer and a time that isn't over (`lyno serve` writes it, and each request
    that Studio answers makes it last 24 hours from then); and the process is the app's server or a task it runs, not a
    test. Keeping never changes what the app does: every failure here is silent. *)

let seconds = 86_400.
let most_mails = 50
let mail_bytes = 8 * 1024 * 1024
let body_bytes = 256 * 1024
let characters = 1000
let items = 100

(** Set in a process that keeps: the cache folder, whole *)
let cache : string option ref = ref None

(** From now on this process keeps mails and runs, as long as [keeping] finds that it may *)
let start () = cache := Some (if Filename.is_relative App.it.cache then Filename.concat (Sys.getcwd ()) App.it.cache else App.it.cache)

let ( / ) = Filename.concat
let silent f = try f () with _ -> ()
let machine () = Unix.gethostname ()

(* ---- files ---- *)

(** A folder nobody but this user can open, and no link to another *)
let is_private d = match Unix.lstat d with { st_kind = S_DIR; st_uid; st_perm; _ } -> st_uid = Unix.geteuid () && st_perm land 0o077 = 0 | _ -> false | exception Unix.Unix_error _ -> false

(** The store's folder of this name, made if needed; None when there can't be one *)
let folder root name =
  let one d =
    if not (Sys.file_exists d) then (Sql.mkdir (Filename.dirname d); try Unix.mkdir d 0o700 with Unix.Unix_error _ -> ());
    (match Unix.lstat d with { st_kind = S_DIR; st_perm; _ } when st_perm land 0o077 <> 0 -> (try Unix.chmod d 0o700 with Unix.Unix_error _ -> ()) | _ -> () | exception Unix.Unix_error _ -> ());
    is_private d
  in
  let base = root / "studio" in
  if one base && (name = "" || one (base / name)) then Some (if name = "" then base else base / name) else None

let read_json file : Json.t option =
  match In_channel.with_open_bin file In_channel.input_all with s -> Result.to_option (Json.parse s) | exception Sys_error _ -> None

(** Under another name first, so that nobody reads half of it; only this user can read it, from its first byte on *)
let write_json file (j : Json.t) =
  let tmp = Filename.dirname file / (Crypto.random_hex 6 ^ ".tmp") in
  let fd = Unix.openfile tmp [ O_WRONLY; O_CREAT; O_EXCL; O_CLOEXEC ] 0o600 in
  match
    let oc = Unix.out_channel_of_descr fd in
    Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () -> output_string oc (Json.to_string j); close_out oc);
    Sys.rename tmp file
  with
  | () -> ()
  | exception e -> (try Sys.remove tmp with Sys_error _ -> ()); raise e

(** The files of a folder that end so, the oldest first *)
let files dir ending =
  let l = try Sys.readdir dir with Sys_error _ -> [||] in
  Array.sort compare l;
  List.filter_map (fun n -> if String.ends_with ~suffix:ending n then Some (dir / n) else None) (Array.to_list l)

let remove f = try Sys.remove f with Sys_error _ -> ()

(** Those of them that Lyn named: a mail, or one that is being written. The cache folder can be one that others use too *)
let ours dir ending =
  let is p s = String.for_all p s and digit = function '0' .. '9' -> true | _ -> false and hex = function '0' .. '9' | 'a' .. 'f' -> true | _ -> false in
  List.filter
    (fun f ->
      let n = Filename.remove_extension (Filename.basename f) in
      if ending = ".tmp" then String.length n = 12 && is hex n else String.length n = 25 && is digit (String.sub n 0 16) && n.[16] = '-' && is hex (String.sub n 17 8))
    (files dir ending)

(** 16 digits of microseconds: names sort by time *)
let stamp at = Printf.sprintf "%016.0f-" (Float.round (at *. 1e6))

(* ---- whether anything is kept ---- *)

let clear_in root = List.iter remove (ours (root / "studio" / "mail") ".json" @ ours (root / "studio" / "mail") ".tmp")

(** The store's cache folder, or None when this process keeps nothing (which includes: any more) *)
let keeping () =
  match !cache with
  | Some root when (try Config.env () = "development" with Failure _ -> false) -> (
      match read_json (root / "studio" / "on.json") with
      | Some j -> (
          match (Json.get j "machine", Json.get j "until") with
          | Some (Str m), Some (Int until) when m = machine () ->
              if Int64.to_float until > Unix.time () then if is_private (root / "studio") then Some root else None
              else (clear_in root; None (* nobody looks at them any more *))
          | _ -> None (* another computer's: not ours to delete either *))
      | None -> None)
  | _ -> None

(** Says that Studio is in use here, for the next 24 hours *)
let renew () =
  match !cache with
  | Some root when Config.env () = "development" ->
      silent (fun () ->
          let until = Unix.time () +. seconds and file = root / "studio" / "on.json" in
          let fresh = (* (a page of Studio makes several requests) *)
            match read_json file with Some j -> Json.get j "machine" = Some (Str (machine ())) && Float.abs (Json.get_float j "until" -. until) < 60. | None -> false
          in
          if not (fresh && is_private (root / "studio")) then
            match folder root "" with Some _ -> write_json file (Obj [ ("machine", Str (machine ())); ("until", Json.int (int_of_float until)) ]) | None -> ())
  | _ -> ()

(* ---- mails ---- *)

(** What stays of them, the newest first: 50, 8 MiB in all, 24 hours *)
let prune root =
  let dir = root / "studio" / "mail" in
  let now = Unix.gettimeofday () in
  (* of a process that died while it wrote *)
  List.iter (fun f -> match Unix.stat f with { st_mtime; _ } when st_mtime < now -. 60. -> remove f | _ -> () | exception Unix.Unix_error _ -> ()) (ours dir ".tmp" @ ours (root / "studio") ".tmp");
  let oldest = stamp (now -. seconds) in
  let rec go n bytes = function
    | [] -> []
    | f :: rest ->
        let bytes = bytes + (try (Unix.stat f).st_size with Unix.Unix_error _ -> 0) in
        if n >= most_mails || bytes > mail_bytes || Filename.basename f < oldest then (remove f; go n bytes rest) else f :: go (n + 1) bytes rest
  in
  go 0 0 (List.rev (ours dir ".json"))

let short s = Mask.cut characters (fst (Mask.start (4 * characters) s))

type status = Sent | Logged | Failed of string

(** Keeps a message that the mailer handed to its transport *)
let add_mail ~from ~to_ ~subject ~text ~html ~headers ~transport status =
  silent (fun () ->
      match keeping () with
      | None -> ()
      | Some root -> (
          match folder root "mail" with
          | None -> ()
          | Some dir ->
              let at = Unix.gettimeofday () in
              let body s : Json.t * bool = if s = "" then (Null, false) else let s, cut = Mask.start body_bytes s in (Str s, cut) in
              let text, text_cut = body text and html, html_cut = body html in
              let word, error = match status with Sent -> ("sent", Json.Null) | Logged -> ("logged", Null) | Failed m -> ("failed", Str (match Mask.message m with "" -> "The mail wasn't sent" | m -> m)) in
              write_json
                (dir / (stamp at ^ Crypto.random_hex 4 ^ ".json"))
                (Obj
                   [ ("sentAt", Json.int (int_of_float at)); ("from", Str (short from)); ("replyTo", Null); ("to", Arr (List.map (fun a -> Json.Str (short a)) (List.filteri (fun i _ -> i < items) to_)));
                     ("cc", Arr []); ("bcc", Arr []); ("recipients", Json.int (List.length to_)); ("subject", Str (short subject)); ("transport", Str transport); ("status", Str word); ("error", error);
                     ("text", text); ("html", html); ("cut", Bool (text_cut || html_cut));
                     ("headers", Arr (List.map (fun (n, v) -> Json.Obj [ ("name", Str n); ("value", Str (short v)) ]) headers)); ("attachments", Arr []) ]);
              ignore (prune root)))

let is_mail (j : Json.t) =
  let ok k f = match Json.get j k with Some v -> f v | None -> false in
  let text = function Json.Str _ -> true | _ -> false and list = function Json.Arr _ -> true | _ -> false and int = function Json.Int _ -> true | _ -> false in
  let maybe f v = v = Json.Null || f v in
  List.for_all (fun k -> ok k text) [ "subject"; "transport"; "status" ] && List.for_all (fun k -> ok k (maybe text)) [ "from"; "replyTo"; "error"; "text"; "html" ]
  && List.for_all (fun k -> ok k list) [ "to"; "cc"; "bcc"; "headers"; "attachments" ] && ok "sentAt" int && ok "recipients" int && ok "cut" (function Bool _ -> true | _ -> false)

(** The kept mails by id, the newest first, after those that are too old are gone. A file that can't be read, or that
    this version didn't write, is passed over. *)
let mails () =
  match keeping () with
  | None -> []
  | Some root ->
      List.filter_map
        (fun f -> match read_json f with Some j when is_mail j -> Some (Filename.chop_suffix (Filename.basename f) ".json", j) | _ -> None)
        (prune root)

let clear_mails () = match keeping () with Some root -> clear_in root | None -> ()

(* ---- the runs of tasks ---- *)

external flock : Unix.file_descr -> bool -> bool = "lyn_flock"
external seconds : unit -> float = "lyn_seconds"

(** The lock, also when somebody has it for a moment: half a second is enough on a busy computer, and a task isn't held up
    for longer *)
let soon lock =
  let until = seconds () +. 0.5 in
  let rec take () = flock lock true || (seconds () < until && (Thread.delay 0.005; take ())) in
  take ()

(** The name of a task's files *)
let key task = String.sub (Crypto.sha256_hex task) 0 40

type run = { lock : Unix.file_descr; file : string; task : string; at : string }

(** Notes that a task starts. The file is locked as long as this process lives, so a run that never ends isn't taken for
    one that goes on; a program that the task starts doesn't get the lock. *)
let run_started task =
  match Option.bind (keeping ()) (fun root -> folder root "runs") with
  | None -> None
  | Some dir -> (
      let at = stamp (Unix.gettimeofday ()) ^ Crypto.random_hex 4 in
      let file = dir / (at ^ "-" ^ key task ^ ".run") in
      match Unix.openfile file [ O_RDWR; O_CREAT; O_EXCL; O_CLOEXEC ] 0o600 with
      | exception Unix.Unix_error _ -> None
      | lock ->
          (* somebody who looks at the runs can hold it for a moment *)
          if soon lock then (
            (* empty: not locked yet *)
            silent (fun () -> ignore (Unix.write_substring lock "1" 0 1));
            Some { lock; file; task = key task; at })
          else (Unix.close lock; remove file; None))
  | exception _ -> None

(** The runs that have a file: the tasks that run, and those whose process is gone, with their files *)
let marks root =
  let going = ref [] and dead = ref [] in
  List.iter
    (fun file ->
      let b = Filename.basename file in
      if String.length b = 25 + 1 + 40 + 4 && b.[16] = '-' && b.[25] = '-' then
        let at = String.sub b 0 25 and task = String.sub b 26 40 in
        match Unix.openfile file [ O_RDONLY; O_CLOEXEC ] 0 with
        | exception Unix.Unix_error _ -> () (* it ended just now *)
        | fd ->
            Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
                if not (flock fd false) then going := task :: !going
                else if (Unix.fstat fd).st_size > 0 && Sys.file_exists file then dead := (task, at, file) :: !dead))
    (files (root / "studio" / "runs") ".run");
  (!going, !dead)

let gone = "The task's process ended before it finished"
let last ~at ~status ~ms ~error : Json.t = Obj [ ("at", Str at); ("status", Str status); ("durationMs", ms); ("error", error) ]

(** Of each task the run that started last *)
let newest l more =
  List.fold_left
    (fun l (task, (j : Json.t)) ->
      match List.assoc_opt task l with
      | Some old when Json.get_string old "at" >= Json.get_string j "at" -> l
      | _ -> (task, j) :: List.remove_assoc task l)
    l more

let last_runs root =
  match read_json (root / "studio" / "schedule.json") with
  | Some (Obj l) ->
      List.filter
        (fun (_, j) ->
          let at = Json.get_string j "at" in
          String.length at = 25 && String.for_all (fun c -> c >= '0' && c <= '9') (String.sub at 0 16)
          && (match (Json.get j "status", Json.get j "error") with Some (Str "ran"), Some Null | Some (Str "failed"), Some (Str _) -> true | _ -> false)
          && match Json.get j "durationMs" with Some (Null | Int _ | Float _) -> true | _ -> false)
        l
  | _ -> []

let ended dead = List.map (fun (task, at, _) -> (task, last ~at ~status:"failed" ~ms:Null ~error:(Str gone))) dead

(** Notes how a run ended, for the tasks there are: others are forgotten *)
let run_ended run ~tasks ~ms error =
  match run with
  | None -> ()
  | Some r ->
      silent (fun () ->
          match keeping () with
          | None -> ()
          | Some root ->
              let lock = Unix.openfile (root / "studio" / "schedule.lock") [ O_RDWR; O_CREAT; O_CLOEXEC ] 0o600 in
              Fun.protect ~finally:(fun () -> Unix.close lock) (fun () ->
                  if soon lock then (
                    let _, dead = marks root in
                    let status, error = match error with None -> ("ran", Json.Null) | Some m -> ("failed", Json.Str m) in
                    let l = newest (newest (last_runs root) (ended dead)) [ (r.task, last ~at:r.at ~status ~ms:(Float (Float.round (ms *. 100.) /. 100.)) ~error) ] in
                    let there = List.map key tasks in
                    write_json (root / "studio" / "schedule.json") (Obj (List.filter (fun (t, _) -> List.mem t there) l));
                    List.iter (fun (_, _, f) -> remove f) dead)));
      Unix.close r.lock;
      remove r.file

(** What is known of a task's runs: whether one goes on, and the last that ended *)
let runs () =
  match keeping () with
  | None -> fun _ -> (false, Json.Null)
  | Some root ->
      let going, dead = try marks root with _ -> ([], []) in
      let l = newest (last_runs root) (ended dead) in
      fun task ->
        let k = key task in
        ( List.mem k going,
          match List.assoc_opt k l with
          | None -> Json.Null
          | Some j ->
              let get f = Option.value ~default:Json.Null (Json.get j f) in
              Obj [ ("startedAt", Json.int (int_of_string (String.sub (Json.get_string j "at") 0 10))); ("status", get "status"); ("durationMs", get "durationMs"); ("error", get "error") ] )
