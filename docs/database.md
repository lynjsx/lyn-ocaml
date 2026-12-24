# Database

SQLite, in `database/app.sqlite` (lyn.json's `database`). `DATABASE` in the [environment](configuration.md) names another file.

```ocaml
(* db.ml *)
let () =
  Sql.migrate
    [ ("001_teas", "CREATE TABLE teas (id INTEGER PRIMARY KEY, name TEXT NOT NULL, cents INTEGER NOT NULL, stock INTEGER NOT NULL, note TEXT)");
      ("002_orders", "CREATE TABLE orders (id INTEGER PRIMARY KEY, tea INTEGER NOT NULL REFERENCES teas(id), who TEXT NOT NULL, packs INTEGER NOT NULL)") ]

let () =
  Sql.seed "teas" (fun () ->
      List.iter
        (fun (name, cents) -> ignore (Sql.insert "INSERT INTO teas (name, cents, stock) VALUES (?, ?, 40)" [ `Text name; `Int cents ]))
        [ ("Assam", 450); ("Sencha", 600); ("Rooibos", 300) ])
```

- Each change to the tables has a name and runs one time, in order. Add new ones at the end; don't edit old ones.
- `Sql.seed` runs one time for a database.

## Migration files

Changes can be files too: `database/migrations/*.sql` (lyn.json's `migrations`), run in the order of their names when
the database opens, each one time and in a transaction. What stands below a line `-- down` undoes it:

```sql
-- database/migrations/2026_12_24_093000_create_notes.sql
CREATE TABLE notes (id INTEGER PRIMARY KEY, text TEXT NOT NULL);

-- down
DROP TABLE notes;
```

`lyno make:migration create_notes` makes such a file. `lyno migrate` runs those not run yet, `lyno migrate:rollback` undoes the last ones it ran together, and Studio's
Database tab does both. `lyno build` copies the folder into `dist/`.

In production they run when the program starts; under `lyno serve` at the first question to the database. Requests wait for
them. Looking at Studio runs none: it shows which ones wait.

**When one fails**, it is taken back, and every request that needs the database fails until the file is mended, in development
with the file's name and the reason: an app isn't served with half of its tables. Mend the file and load the page again;
those before it stay done. Pages that need no database are served all the while.

## Reading and writing

`open Db` lets `db.ml` run first, so the tables are there.

```ocaml
(* teas.ml *)
open Db

type tea = { id : int; name : string; cents : int; stock : int; note : string option }

let tea r = { id = Sql.int r "id"; name = Sql.text r "name"; cents = Sql.int r "cents"; stock = Sql.int r "stock"; note = Sql.opt Sql.text r "note" }

let all () = Sql.all "SELECT * FROM teas ORDER BY name" [] tea
let find id = Sql.one "SELECT * FROM teas WHERE id = ?" [ `Int id ] tea
let search word = Sql.all "SELECT * FROM teas WHERE name LIKE '%' || ? || '%' ORDER BY name LIMIT 50" [ `Text word ] tea
let count () = Sql.count "SELECT count(*) FROM teas" []
let average () = Sql.one "SELECT avg(cents) AS a FROM teas" [] (fun r -> Sql.float r "a")
let add name cents = Sql.insert "INSERT INTO teas (name, cents, stock) VALUES (?, ?, 0)" [ `Text name; `Int cents ]
let rename id name = ignore (Sql.run "UPDATE teas SET name = ? WHERE id = ?" [ `Text name; `Int id ])
let describe id note = ignore (Sql.run "UPDATE teas SET note = ? WHERE id = ?" [ Sql.null (fun s -> `Text s) note; `Int id ])
```

Values go where a `?` stands, never into the text of the query.

| | |
|---|---|
| `Sql.all`, `Sql.one` | rows; the first row as an option |
| `Sql.insert` | the new row's id |
| `Sql.run` | how many rows it changed |
| `Sql.count` | the first column of the first row, a number |
| `Sql.int`, `Sql.float`, `Sql.text`, `Sql.bool` | a column of a row |
| `Sql.opt Sql.text r "note"` | a column that may be `NULL` |
| `` `Int `Float `Text `Bool `Blob `Null `` | values |

## All or nothing

```ocaml
(* shop/buying.ml *)
let buy ~who tea packs =
  Sql.transaction (fun () ->
      if Sql.run "UPDATE teas SET stock = stock - ? WHERE id = ? AND stock >= ?" [ `Int packs; `Int tea; `Int packs ] = 0 then refuse "Not enough in stock";
      let id = Sql.insert "INSERT INTO orders (tea, who, packs) VALUES (?, ?, ?)" [ `Int tea; `Text who; `Int packs ] in
      Sql.after_commit (fun () -> Log.info "order %d" id);
      id)
```

Any exception, also `refuse`, takes everything back. A transaction inside another one is part of it.

Leave `BEGIN`, `COMMIT` and `ROLLBACK` to it. SQLite can end a transaction itself (`INSERT OR ROLLBACK`); what your function
asks after that is an error, and so is the whole block, so nothing is saved by halves.

`Sql.after_commit` is for what can't be taken back, such as mail.

## On a page

```ocaml
(* ui/pages/shelf.lyno *)
[@route "GET", "/teas"]
let TeasPage ?(word = "") () =
  <section>
    <h1>{Teas.count ()} teas</h1>
    <ul>{List.map (fun (t : Teas.tea) -> <li key={string_of_int t.id}>{t.name}: {Money.show t.cents}</li>) (Teas.search word)}</ul>
    <TeaSearch />
  </section>
```

Ask for what the page shows, not for whole tables: state made of rows travels to the browser with all its fields.

## Backup

```bash
sqlite3 database/app.sqlite ".backup 'backup.db'"
```

Copying the file while the app runs isn't enough: what was written last may stand in `app.sqlite-wal`.

To put a backup back, stop the app, delete `app.sqlite-wal` and `app.sqlite-shm`, and replace `app.sqlite`. An app that runs when
the file is replaced or deleted notices it at its next question, says so in the log, and goes on with the file that is there. `cp` over the file of a running app doesn't replace it, it writes into it: use `mv`.
