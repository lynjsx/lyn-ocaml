(** `lyno new`: a small app that does something with a function of its own *)

(** For VS Code: F5 starts `lyno serve` and a Chrome that stops at breakpoints in handlers *)
let vscode = [
  (".vscode/launch.json", {|{
  "version": "0.2.0",
  "configurations": [
    {
      "name": "Lyn: browser only",
      "type": "chrome",
      "request": "launch",
      "url": "http://127.0.0.1:8000",
      "webRoot": "${workspaceFolder}",
      "preLaunchTask": "lyno serve",
      "skipFiles": ["**/_lyn/**"]
    }
  ]
}
|});
  (".vscode/tasks.json", {|{
  "version": "2.0.0",
  "tasks": [
    {
      "label": "lyno serve",
      "type": "shell",
      "command": "lyno serve --reuse",
      "options": { "cwd": "${workspaceFolder}" },
      "isBackground": true,
      "problemMatcher": {
        "owner": "lyn",
        "pattern": { "regexp": "^(__lyn_none__)(\\d+)(.*)$", "file": 1, "line": 2, "message": 3 },
        "background": {
          "activeOnStart": true,
          "beginsPattern": "^__lyn_none__$",
          "endsPattern": "^(Listening|Already running) on "
        }
      }
    }
  ]
}
|});
  (".vscode/settings.json", {|{
  "debug.allowBreakpointsEverywhere": true
}
|});
]

let files name = vscode @ [
  ("lyn.json", Printf.sprintf {|{
  "name": %s,
  "title": %s,
  "version": "0.1.0",
  "styles": ["/app.css"]
}
|} (Lyn.Json.to_string (Str name)) (Lyn.Json.to_string (Str name)));
  (".gitignore", ".lyn-cache/\n/dist/\n/data/\n.env\n");
  ("db.ml", {|(* The app's tables *)
let () =
  Sql.migrate
    [ ("001_notes", "CREATE TABLE notes (id INTEGER PRIMARY KEY, text TEXT NOT NULL)") ]
|});
  ("ui/pages/layout.lyno", {|let Layout ~children () =
  <div class="page">
    <header><a href="/">Home</a></header>
    <main>{children}</main>
  </div>
|});
  ("ui/pages/index.lyno", {|open Db

type note = { id : int; text : string }

let notes () =
  Sql.all "SELECT id, text FROM notes ORDER BY id DESC" [] (fun r ->
      { id = Sql.int r "id"; text = Sql.text r "text" })

[@server] [@public] [@rate_limit 30, 60]
let add_note text =
  let text = String.trim text in
  if text = "" then refuse "Write something first";
  ignore (Sql.insert "INSERT INTO notes (text) VALUES (?)" [ `Text text ]);
  notes ()

[@route "GET", "/"]
let Index () =
  let shown = state (notes ()) in
  let text = state "" in
  let error = state "" in
  let save () =
    try
      shown := add_note !text;
      text := "";
      error := ""
    with Refused why -> error := why
  in
  Page.title "Notes";
  <section>
    <h1>Notes</h1>
    <form onSubmit={fun e -> Event.prevent e; save ()}>
      <input value={text} onInput={fun e -> text := Event.value e} aria-label="A new note" />
      <button>Add</button>
    </form>
    {if !error <> "" then <p class="error">{error}</p>}
    <ul>{List.map (fun n -> <li key={n.id}>{n.text}</li>) !shown}</ul>
  </section>
|});
  ("tests/notes.ml", {|open Ui.Pages

let () =
  Test.case "a note is kept" (fun () ->
      ignore (Index.add_note "Milk");
      Test.same (List.length (Index.notes ())) 1;
      Test.check "the page shows it" (Test.contains (Test.get "/").body "Milk"))

let () =
  Test.case "an empty note is refused" (fun () ->
      Test.same_text (Test.refused (fun () -> Index.add_note "  ")) "Write something first")
|});
  ("public/app.css", {|body { margin: 0; font: 16px/1.6 system-ui, sans-serif; color: #1c1917; }
.page { max-width: 42rem; margin: 0 auto; padding: 1.5rem; }
input, button { font: inherit; padding: .4rem .7rem; }
.error { color: #b91c1c; }
|});
]

let make name =
  let base = Filename.basename name in
  if base = "" || not (String.for_all (fun c -> Lexer.is_id c && c <> '\'' || c = '-' || c = '.') base) || base.[0] = '.' || base.[0] = '-' then failwith "An app's name has letters, digits, - and _";
  if Sys.file_exists name then failwith (name ^ " is there already");
  List.iter (fun (f, text) -> let p = Filename.concat name f in Lyn.Sql.mkdir (Filename.dirname p); let oc = open_out_bin p in output_string oc text; close_out oc) (files base);
  Printf.printf "%s is made. Next:\n\n  cd %s\n  lyno serve\n" name name
