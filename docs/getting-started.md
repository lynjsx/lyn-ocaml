# Getting started

## What you need

OCaml 4.14 or later, dune 3.0 or later, a C compiler and SQLite 3. No opam packages.

```bash
sudo apt-get update && sudo apt-get install -y git ocaml ocaml-dune libsqlite3-dev build-essential   # Ubuntu 24.04, Debian 12
xcode-select --install; brew install ocaml dune                                                      # macOS
```

## The first app

```bash
git clone https://github.com/lynjsx/lyn-ocaml
make -C lyn-ocaml install PREFIX="$HOME/.local"       # puts lyno into ~/.local/bin
export PATH="$HOME/.local/bin:$PATH"                   # and this line into ~/.profile or ~/.zprofile
lyno new my-app
cd my-app
lyno serve
```

Open http://127.0.0.1:8080. Sign up at `/register`, and you see your `/dashboard`. Studio, the developer's tools, is at `/_lyn/studio`.
`serve` compiles the app again when a file changes, and shows a mistake in the browser. The tables of `database/migrations` are made by
themselves when the app opens its database.

`lyno new` prints the same steps. Other kinds of app: `--minimal` is one page, `--api` has endpoints only, `--saas` adds projects and
settings that belong to each account ([`lyno new`](cli.md#lyno-new)).

## A page

Put this into the new app in place of its `ui/pages/index.lyno`:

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
| `lyn.json` | name, styles, roles: [Settings](configuration.md) |
| `.env` | secrets; not in git |
| `database/migrations/*.sql` | the tables: [Database](database.md) |
| `ui/account.lyno` | signing up, in and out: [Signing in](auth.md) |
| `ui/pages/index.lyno` | the page at `/`; `login`, `register` and `dashboard` are beside it |
| `ui/pages/layout.lyno` | goes around every page |
| `ui/pages/not_found.lyno` | the page for a wrong address |
| `ui/components/` | what the pages use |
| `tests/*.ml` | run by `lyno test`: [Testing](testing.md) |
| `public/` | served as it is |

## Next

- `lyno make:crud Product name:string price:float` makes a table and a page for its rows: [make:crud](cli.md#lyno-makecrud)
- [Pages and addresses](pages.md), [Components](components.md), [Server functions](server-functions.md)
- [Database](database.md), [Signing in](auth.md)
- `lyno serve examples/kanban` in the folder of Lyn: a whole app
