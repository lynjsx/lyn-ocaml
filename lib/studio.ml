(** /_lyn/studio: what the app consists of, its tables, jobs and mail. Only in development, and only for a browser on
    this computer. *)

let menu = [ ("App", [ ("Addresses", "/_lyn/studio"); ("Server functions", "/_lyn/studio/functions"); ("Schedules", "/_lyn/studio/schedules") ]); ("Data", [ ("Tables", "/_lyn/studio/tables"); ("Jobs", "/_lyn/studio/jobs"); ("Mail", "/_lyn/studio/mail") ]) ]

let guards l = String.concat ", " (List.map (function Guard.Auth -> "auth" | Permission p -> "permission " ^ p | Role r -> "role " ^ r | Rate (n, s) -> Printf.sprintf "%d in %d s" n s | Public -> "public") l)

let cell = function Sqlite.Null -> "NULL" | Int i -> Int64.to_string i | Float f -> Ui.float_text f | Text s -> if String.length s > 200 then String.sub s 0 200 ^ "..." else s | Blob s -> Printf.sprintf "%d bytes" (String.length s)

let answer (r : Http.Request.t) =
  let page = Look.page ~name:"Lyn Studio" ~menu ~here:r.path in
  let button what id = Printf.sprintf "<form method=\"post\"><input type=\"hidden\" name=\"id\" value=\"%s\"><button>%s</button></form>" (Html.escape id) what in
  let with_buttons columns rows = "<table><thead><tr>" ^ String.concat "" (List.map (fun c -> "<th>" ^ Html.escape c ^ "</th>") columns) ^ "<th></th></tr></thead><tbody>"
    ^ String.concat "" (List.map (fun (r, b) -> "<tr>" ^ String.concat "" (List.map (fun c -> "<td>" ^ Html.escape c ^ "</td>") r) ^ "<td>" ^ b ^ "</td></tr>") rows) ^ "</tbody></table>" in
  let sent = if r.meth = "POST" then List.assoc_opt "id" (fst (Http.Request.form r)) else None in
  match Page.segs r.path with
  | [ _; _ ] ->
      page "Addresses"
        (Look.table [ "Method"; "Address"; "What"; "Who" ] (List.map (fun (x : Page.route) -> [ x.meth; x.path; x.name; guards x.guards ]) !Page.routes))
  | [ _; _; "functions" ] ->
      page "Server functions the browser may call"
        (Look.table [ "Name"; "Who" ] (List.sort compare (Hashtbl.fold (fun n (f : Rpc.fn) l -> [ n; guards f.guards ] :: l) Rpc.all [])))
  | [ _; _; "schedules" ] ->
      (match sent with Some n -> List.iter (fun (t : Schedule.task) -> if t.name = n then Schedule.run t) !Schedule.tasks | None -> ());
      page "Schedules" (with_buttons [ "When"; "What" ] (List.map (fun (t : Schedule.task) -> ([ t.cron; t.name ], button "Run now" t.name)) !Schedule.tasks))
  | [ _; _; "jobs" ] ->
      (match Option.bind sent int_of_string_opt with Some id -> ignore (Queue.retry id) | None -> ());
      page "Jobs" (with_buttons [ "Id"; "Job"; "Status"; "Tries"; "Error" ]
        (List.map (fun (j : Queue.entry) -> ([ string_of_int j.id; j.job; j.status; string_of_int j.tried; j.error ], if j.status = "failed" then button "Try again" (string_of_int j.id) else "")) (Queue.recent 100)))
  | [ _; _; "mail" ] ->
      page "Mail that would have gone out"
        (String.concat "" (List.map (fun (m : Mail.message) -> Printf.sprintf "<h2>%s</h2><p>To %s</p><pre>%s</pre>" (Html.escape m.subject) (Html.escape m.to_) (Html.escape m.text)) (Mail.sent ())) |> function "" -> "<p>No mail yet.</p>" | s -> s)
  | [ _; _; "tables" ] -> (
      let names = Sql.tables () in
      let links = "<p>" ^ String.concat " &middot; " (List.map (fun t -> Printf.sprintf "<a href=\"?name=%s\">%s</a>" (Html.escape (Http.url_encode t)) (Html.escape t)) names) ^ "</p>" in
      match List.assoc_opt "name" r.query with
      | Some t when List.mem t names ->
          let rows = Sqlite.query (Sql.db ()) (Printf.sprintf "SELECT * FROM \"%s\" LIMIT 100" (String.concat "\"\"" (String.split_on_char '"' t))) [] in
          let columns = match rows with r :: _ -> List.map fst r | [] -> [] in
          page ("Table " ^ t) (links ^ Look.table columns (List.map (fun r -> List.map (fun (_, v) -> cell v) r) rows))
      | _ -> page "Tables" links)
  | _ -> raise Fail.Not_found_page
