(** `lyno new`: a small app that does something with a function of its own *)

(** The app's name from its folder: my-shop is "My Shop" *)
let title_of base =
  String.concat " " (List.map String.capitalize_ascii (List.filter (( <> ) "") (String.split_on_char ' ' (String.map (fun c -> if c = '-' || c = '_' || c = '.' then ' ' else c) base))))

let files ~ext name = [
  ("lyn.json", Printf.sprintf {|{
  "name": %s,
  "version": "0.1.0",
  "styles": ["/app.css"],
  "pages": "ui/pages",
  "components": "ui/components",
  "extension": "%s",
  "public": "public",
  "cache": ".lyn-cache",
  "navigation": "spa",
  "database": "database/app.sqlite",
  "migrations": "database/migrations",
  "port": 8080
}
|} (Lyn.Json.to_string (Str (title_of name))) ext);
  (".env", Printf.sprintf {|# Settings that stay on this computer: never commit this file.
# lyno serve runs in development; the program lyno build makes runs in production (LYN_ENV=production).
# Signs cookies and links: in production give one of your own (lyno key makes one)
APP_KEY=%s
# The database, when not lyn.json's "database"
# DATABASE=database/app.sqlite
|} (Lyn.Crypto.random_hex 32));
  (".gitignore", ".env\n.lyn-cache/\n/dist/\ndatabase/*.sqlite\ndatabase/*.sqlite-*\nstorage/\n");
  ("database/migrations/001_notes.sql", {|-- The notes the first page keeps. Migrations run in file-name order when the database opens.
CREATE TABLE notes (id INTEGER PRIMARY KEY, text TEXT NOT NULL);

-- down
DROP TABLE notes;
|});
  ("ui/components/note_count." ^ ext, {|(* A component the pages use: <NoteCount count={3} /> *)
let NoteCount ~count () =
  <p class="muted">{if count = 1 then "1 note" else string_of_int count ^ " notes"}</p>
|});
  ("ui/pages/layout." ^ ext, {|let Layout ~children () =
  <div class="page">
    <header><a href="/">Home</a></header>
    <main>{children}</main>
  </div>
|});
  ("ui/pages/index." ^ ext, {|type note = { id : int; text : string }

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
    <NoteCount count={List.length !shown} />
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
.muted { color: #78716c; }
|});
]

let make ?(ext = Lyn.Source_file.default) name =
  if not (List.mem ext Lyn.Source_file.extensions) then failwith (Printf.sprintf "Unknown extension '%s': Lyn's source files end in .lyno or .lml" ext);
  let base = Filename.basename name in
  if base = "" || not (String.for_all (fun c -> Lexer.is_id c && c <> '\'' || c = '-' || c = '.') base) || base.[0] = '.' || base.[0] = '-' then failwith "An app's name has letters, digits, - and _";
  if Sys.file_exists name then failwith (name ^ " is there already");
  List.iter (fun (f, text) -> let p = Filename.concat name f in Lyn.Sql.mkdir (Filename.dirname p); let oc = open_out_bin p in output_string oc text; close_out oc) (files ~ext base);
  Printf.printf "%s is made. Next:\n\n  cd %s\n  lyno serve\n" name name
