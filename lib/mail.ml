(** Mail.send ~to_ ~subject text. In development it is kept, for Studio to show. With MAIL_COMMAND set, such as
    "/usr/sbin/sendmail -t -i", that program gets each message. *)

type message = { id : int; to_ : string; from : string; subject : string; text : string; html : string; at : int }

let ready = ref false
let tables () =
  if not !ready then (
    Sql.batch "CREATE TABLE IF NOT EXISTS lyn_mail (id INTEGER PRIMARY KEY AUTOINCREMENT, receiver TEXT NOT NULL, sender TEXT NOT NULL, subject TEXT NOT NULL, text TEXT NOT NULL, html TEXT NOT NULL, at INTEGER NOT NULL)";
    ready := true)

(** One address, with nothing in it that could be a second header or a second receiver *)
let is_address s =
  let n = String.length s in
  n <= 254 && String.for_all (fun c -> Char.code c > 32 && Char.code c < 127 && not (String.contains ",;:<>()[]\\\"" c)) s
  && match String.split_on_char '@' s with [ a; b ] -> a <> "" && b <> "" && String.contains b '.' && a.[0] <> '-' && not (String.starts_with ~prefix:"." b || String.ends_with ~suffix:"." b) | _ -> false

let line s = String.map (fun c -> if Char.code c < 32 || c = '\127' then ' ' else c) s

let base64 s =
  let abc = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/" in
  let n = String.length s in
  let b = Buffer.create (n * 4 / 3 + 8) in
  let at i = if i < n then Char.code s.[i] else 0 in
  let rec go i =
    if i < n then (
      let x = (at i lsl 16) lor (at (i + 1) lsl 8) lor at (i + 2) in
      Buffer.add_char b abc.[x lsr 18]; Buffer.add_char b abc.[(x lsr 12) land 63];
      Buffer.add_char b (if i + 1 < n then abc.[(x lsr 6) land 63] else '='); Buffer.add_char b (if i + 2 < n then abc.[x land 63] else '=');
      go (i + 3))
  in
  go 0;
  Buffer.contents b

let wrap s =
  let n = String.length s in
  let b = Buffer.create (n + (n / 76) + 1) in
  let rec go i = if i < n then (if i > 0 then Buffer.add_char b '\n'; Buffer.add_substring b s i (min 76 (n - i)); go (i + 76)) in
  go 0;
  Buffer.contents b
let word s = if String.for_all (fun c -> Char.code c < 127) s then s else
  (* pieces of at most 45 bytes that don't cut a character in two *)
  let rec go i acc = if i >= String.length s then List.rev acc else
    let rec cut e = if e < String.length s && Char.code s.[e] land 0xC0 = 0x80 then cut (e - 1) else e in
    let e = cut (min (String.length s) (i + 45)) in go e (("=?UTF-8?B?" ^ base64 (String.sub s i (e - i)) ^ "?=") :: acc) in
  String.concat "\n " (go 0 [])

(** The message as a mail program takes it, and its headers besides From, To and Subject. The texts are base64, so no
    line of theirs means something to it. *)
let source m =
  let encoded = ("Content-Transfer-Encoding", "base64") in
  let kind k = ("Content-Type", k ^ "; charset=utf-8") in
  let lines l = String.concat "" (List.map (fun (k, v) -> k ^ ": " ^ v ^ "\n") l) in
  let part k s = lines [ kind k; encoded ] ^ "\n" ^ wrap (base64 s) ^ "\n" in
  let mime = ("MIME-Version", "1.0") in
  let head more = lines ([ ("From", m.from); ("To", m.to_); ("Subject", word (line m.subject)) ] @ more) ^ "\n" in
  if m.html = "" then let more = [ mime; kind "text/plain"; encoded ] in (head more ^ wrap (base64 m.text) ^ "\n", more)
  else
    let b = "lyn-" ^ Crypto.random_hex 12 in
    let more = [ mime; ("Content-Type", Printf.sprintf "multipart/alternative; boundary=\"%s\"" b) ] in
    (Printf.sprintf "%s--%s\n%s--%s\n%s--%s--\n" (head more) b (part "text/plain" m.text) b (part "text/html" m.html) b, more)

let pipe command text =
  match List.filter (( <> ) "") (String.split_on_char ' ' command) with
  | [] -> ()
  | prog :: _ as argv -> (
      let r, w = Unix.pipe ~cloexec:true () in
      let null = Unix.openfile "/dev/null" [ O_WRONLY; O_CLOEXEC ] 0 in
      let pid = Unix.create_process prog (Array.of_list argv) r null Unix.stderr in
      Unix.close r; Unix.close null;
      let oc = Unix.out_channel_of_descr w in
      (try output_string oc text; close_out oc with Sys_error _ -> close_out_noerr oc);
      match snd (Unix.waitpid [] pid) with WEXITED 0 -> () | _ -> failwith (prog ^ " didn't take the message"))

let send ~to_ ?from ~subject ?(html = "") text =
  let from = match from with Some f -> f | None -> Config.string ~default:"app@localhost.localdomain" "MAIL_FROM" in
  if not (is_address to_) then Fail.refuse "This isn't an e-mail address";
  if not (is_address from) then failwith (Printf.sprintf "MAIL_FROM isn't an address: %S" from);
  let m = { id = 0; to_; from; subject = line subject; text; html; at = int_of_float (Unix.time ()) } in
  (* for Studio's Sent Mail, which development has: a failure before it goes on to the app *)
  let keep ~headers ~transport status = Activity.add_mail ~from ~to_:[ to_ ] ~subject:m.subject ~text ~html ~headers ~transport status in
  let handed ~headers ~transport ok f = match f () with () -> keep ~headers ~transport ok | exception e -> keep ~headers ~transport (Activity.Failed (Mask.text_of e)); raise e in
  match Config.string "MAIL_COMMAND" with
  | "" ->
      if Config.production () then failwith "MAIL_COMMAND isn't set, so no mail goes out";
      handed ~headers:[] ~transport:"log" Activity.Logged (fun () ->
          tables ();
          ignore (Sql.insert "INSERT INTO lyn_mail (receiver, sender, subject, text, html, at) VALUES (?, ?, ?, ?, ?, ?)" [ `Text to_; `Text from; `Text m.subject; `Text text; `Text html; `Int m.at ]);
          ignore (Sql.run "DELETE FROM lyn_mail WHERE id <= (SELECT max(id) FROM lyn_mail) - 200" []))
  | command -> let text, headers = source m in handed ~headers ~transport:"command" Activity.Sent (fun () -> pipe command text)

(** What development kept, the newest first *)
let sent () =
  tables ();
  Sql.all "SELECT * FROM lyn_mail ORDER BY id DESC" []
    (fun r -> { id = Sql.int r "id"; to_ = Sql.text r "receiver"; from = Sql.text r "sender"; subject = Sql.text r "subject"; text = Sql.text r "text"; html = Sql.text r "html"; at = Sql.int r "at" })
