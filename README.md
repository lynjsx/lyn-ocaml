# Lyn OCaml

Pages, state and server functions in one `.lyno` (or `.lml`) file: OCaml with HTML in it. No opam packages, no Node.js, one program
at the end.

**[Lyn OCaml on lynjsx.com](https://lynjsx.com/ocaml)** · [Guides](https://lynjsx.com/ocaml/docs) · [Live demos](https://lynjsx.com/ocaml/demo)

```ocaml
(* ui/pages/index.lyno *)
let () = Sql.migrate [ ("001_notes", "CREATE TABLE notes (id INTEGER PRIMARY KEY, text TEXT NOT NULL)") ]

let notes () = Sql.all "SELECT text FROM notes ORDER BY id DESC" [] (fun r -> Sql.text r "text")

[@server] [@public] [@rate_limit 30, 60]
let add_note text =
  if String.trim text = "" then refuse "Write something first";
  ignore (Sql.insert "INSERT INTO notes (text) VALUES (?)" [ `Text text ]);
  notes ()

[@route "GET", "/"]
let Index () =
  let shown = state (notes ()) in
  let text = state "" in
  let error = state "" in
  let add () = try shown := add_note !text; text := ""; error := "" with Refused why -> error := why in
  <section>
    <h1>{List.length !shown} notes</h1>
    <input value={text} onInput={fun e -> text := Event.value e} />
    <button onClick={fun _ -> add ()}>Add</button>
    {if !error <> "" then <p role="alert">{error}</p>}
    <ul>{List.map (fun t -> <li>{t}</li>) !shown}</ul>
  </section>
```

- The server makes the page. The browser gets code for `Index` only, and never for `add_note`.
- The OCaml compiler checks all of it, across both sides.
- A server function that says nothing about who may call it doesn't compile.

## Start

OCaml 4.14 or later, dune, a C compiler and SQLite 3:

```bash
brew install ocaml dune                                                # macOS
sudo apt-get install ocaml ocaml-dune libsqlite3-dev build-essential   # Ubuntu, Debian
```

```bash
git clone https://github.com/lynjsx/lyn-ocaml && cd lyn-ocaml
make
make install PREFIX=$HOME/.local
lyno new my-app && cd my-app && lyno serve
```

Open http://127.0.0.1:8080.

## What is in it

[Pages](docs/pages.md), [components](docs/components.md), [server functions](docs/server-functions.md),
[database](docs/database.md), [accounts and permissions](docs/auth.md), [endpoints](docs/endpoints.md),
[live values](docs/live.md), [jobs and schedules](docs/queue-and-schedule.md), [mail](docs/mail.md),
[files](docs/storage.md), [cache](docs/cache.md), [admin pages](docs/admin.md), [Studio](docs/studio.md),
[tests](docs/testing.md), [one program to deploy](docs/deploying.md). [All guides](docs/README.md).

This is version 0.3.0, an early one. [Limits](docs/limits.md) says what isn't there and where it was tried.

## Examples

```bash
lyno serve examples/site      # a tea shop
lyno serve examples/kanban    # a sprint board
lyno serve examples/roster    # shifts
lyno serve examples/coop      # a savings cooperative
```

## Working on Lyn

```bash
make test           # every suite; needs Node.js 22 or later, and Chrome
make check-demos
npm install && make runtime    # after a change in runtime/*.js
```

`compiler/` reads `.lyno`, `lib/` is what an app is built with, `runtime/` is the browser's part.

MIT license. Security problems: [SECURITY.md](SECURITY.md).
