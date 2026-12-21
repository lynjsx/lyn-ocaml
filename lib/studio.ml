(** /_lyn/studio: what the app consists of, its tables, jobs and mail. Only in development, and only for a browser on
    this computer. *)

let menu = [ ("App", [ ("Addresses", "/_lyn/studio"); ("Components", "/_lyn/studio/components"); ("Server functions", "/_lyn/studio/functions"); ("Schedules", "/_lyn/studio/schedules") ]); ("Data", [ ("Tables", "/_lyn/studio/tables"); ("Jobs", "/_lyn/studio/jobs"); ("Mail", "/_lyn/studio/mail") ]) ]

let guards l = String.concat ", " (List.map (function Guard.Auth -> "auth" | Permission p -> "permission " ^ p | Role r -> "role " ^ r | Rate (n, s) -> Printf.sprintf "%d in %d s" n s | Public -> "public") l)

let cell = function Sqlite.Null -> "NULL" | Int i -> Int64.to_string i | Float f -> Ui.float_text f | Text s -> if String.length s > 200 then String.sub s 0 200 ^ "..." else s | Blob s -> Printf.sprintf "%d bytes" (String.length s)

(** The Components page: fetches the graph and draws it with studio-graph.js (Studio_graph), the view every Lyn port
    has *)
let components_js =
  {|// Lyn Studio, Components: the component graph, drawn by studio-graph.js
(function () {
  'use strict';
  const box = document.getElementById('lyn-graph');
  const fail = why => {
    const p = document.createElement('p');
    p.className = 'note bad';
    p.textContent = 'The component graph can\'t be shown: ' + why;
    box.replaceChildren(p);
  };
  fetch('/_lyn/studio/api/graph', { headers: { Accept: 'application/json' }, cache: 'no-store' })
    .then(r => r.json().catch(() => ({ error: 'HTTP ' + r.status })).then(d => {
      if (!r.ok || !d || d.error) fail((d && d.error) || 'HTTP ' + r.status);
      else window.LynGraph.mount(box, d);
    }))
    .catch(e => fail(String(e)));
})();
|}

let script s = Http.Response.make ~kind:"text/javascript; charset=utf-8" s |> Http.Response.with_header "Cache-Control" "no-store"

(** What `lyno serve` wrote into .lyn-cache/graph.json for this build: the graph, or {"error": ...} *)
let graph () =
  let no why = Http.Response.make ~status:500 ~kind:"application/json; charset=utf-8" (Json.to_string (Obj [ ("error", Str why) ])) in
  match Sys.getenv_opt "LYN_GRAPH" with
  | None | Some "" -> no "the component graph is made by `lyno serve`, and this program wasn't started by it"
  | Some p -> (
      match In_channel.with_open_bin p In_channel.input_all with
      | s -> Http.Response.make ~status:(if String.starts_with ~prefix:"{\"error\"" s then 500 else 200) ~kind:"application/json; charset=utf-8" s
      | exception Sys_error _ -> no "lyno serve hasn't made the component graph yet")
  |> Http.Response.with_header "Cache-Control" "no-store"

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
  | [ _; _; "components" ] ->
      page ~scripts:[ "/_lyn/studio/graph.js"; "/_lyn/studio/components.js" ] "Components"
        "<p>Each component with its props, what it renders, the layouts around the pages, and who reads or writes each context. Click a box for more; scroll to zoom, drag to move.</p><div id=\"lyn-graph\"><p>Reading the project...</p></div>"
  | [ _; _; "graph.js" ] -> script Shared_ui.studio_graph
  | [ _; _; "components.js" ] -> script components_js
  | [ _; _; "api"; "graph" ] -> graph ()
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
