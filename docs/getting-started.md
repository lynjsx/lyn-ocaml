# Getting started

You need OCaml 4.14 or later, dune 3.0 or later, a C compiler and SQLite 3. No opam packages.

```bash
brew install ocaml dune                                            # macOS, with Xcode's command line tools
sudo apt-get install ocaml ocaml-dune libsqlite3-dev build-essential   # Ubuntu, Debian
```

```bash
git clone https://github.com/lynjsx/lyn-ocaml && cd lyn-ocaml
make
make install PREFIX=$HOME/.local        # puts lyno into ~/.local/bin
lyno new my-app
cd my-app
lyno serve
```

Open http://127.0.0.1:8000. `serve` compiles the app again when a file changes, and shows a mistake in the browser.

## A page

```ocaml
(* ui/pages/index.lyno *)
[@server] [@public]
let greet name =
  let name = String.trim name in
  if name = "" then refuse "Who are you?";
  "Hello, " ^ name

[@route "GET", "/"]
let Index () =
  let name = state "" in
  let answer = state "" in
  let ask () = try answer := greet !name with Refused why -> answer := why in
  <section>
    <h1>It works</h1>
    <input value={name} onInput={fun e -> name := Event.value e} aria-label="Name" />
    <button onClick={fun _ -> ask ()}>Greet</button>
    <p>{answer}</p>
  </section>
```

- `Index` is a component: a function with a capital letter that gives markup.
- `state` is a value that the browser may change. What shows it follows.
- `greet` runs on the server. The browser gets its answer, never its code.

## The files of a new app

| | |
|---|---|
| `lyn.json` | name, title, styles, roles: [Settings](configuration.md) |
| `.env` | secrets; not in git |
| `db.ml` | the tables: [Database](database.md) |
| `ui/pages/layout.lyno` | goes around every page |
| `ui/pages/index.lyno` | the page at `/` |
| `tests/notes.ml` | run by `lyno test`: [Testing](testing.md) |
| `public/` | served as it is |
| `.vscode/` | F5 in VS Code stops at breakpoints in handlers: [Debug in VS Code](editors.md#debug-in-vs-code) |

## Next

- [Pages and addresses](pages.md), [Components](components.md), [Server functions](server-functions.md)
- [Database](database.md), [Signing in](auth.md)
- `lyno serve examples/kanban` in the folder of Lyn: a whole app
