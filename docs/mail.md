# Mail

```ocaml
(* shop/letters.lyno *)
[@job tries=5]
let welcome email name =
  Mail.send ~to_:email ~subject:("Welcome, " ^ name)
    ~html:(Printf.sprintf "<p>Glad you are here.</p>")
    (Printf.sprintf "Hello %s,\nGlad you are here." name)
```

```ocaml
(* ui/api/welcome.lyno *)
open Shop

[@endpoint "POST", "/api/welcome"] [@permission "orders.see"] [@rate_limit 5, 60]
let welcome () =
  let email = Json.get_string (Request.json ()) "email" in
  Validate.need [ ("email", Validate.email email) ];
  ignore (Queue.push (Letters.welcome_job email "Ann"));
  Response.empty 202
```

Send it from a [job](queue-and-schedule.md): then nobody waits, and it is tried again.

While you develop, nothing goes out: [Studio's Sent Mail](studio.md#activity-what-the-app-does-when-nobody-looks) shows what would have, and the table `lyn_mail` has it. In production Lyn gives each message to a
program of yours:

```bash
MAIL_COMMAND="sendmail -t -i"
MAIL_FROM=shop@example.com
```

`msmtp -t` is a small one that talks to a mail service. Without `MAIL_COMMAND`, `Mail.send` fails in production.

One receiver for each message. No attachments. What a visitor typed into `~html` has to be escaped by you, so better leave
it in the text.
