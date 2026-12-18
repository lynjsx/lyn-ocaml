# Files and their names

Every `.ml` and `.lyno` file is a module, and its folders are part of the name:

| file | module |
|---|---|
| `db.ml` | `Db` |
| `shop/prices.ml` | `Shop.Prices` |
| `ui/pages/index.lyno` | `Ui.Pages.Index` |

```ocaml
(* shop/prices.ml *)
let with_tax cents = cents * 112 / 100
let label cents = Printf.sprintf "$%d.%02d" (cents / 100) (cents mod 100)
```

```ocaml
(* ui/pages/prices.lyno *)
open Shop

[@route "GET", "/prices"]
let PricesPage () =
  let cents = state 1000 in
  <p>{Prices.label (Prices.with_tax !cents)} <button onClick={fun _ -> cents := !cents + 500}>More</button></p>
```

`open` works as in OCaml. Functions without anything of the server in them, like these two, run in the browser as well.

## Components

`<Panel>` is found wherever it stands in `ui/`. When two files have a component of one name, write the module:
`<Ui.Components.Panel.Panel title="x">`. `lyno check` says when that is needed.

Share a component between apps by copying its file, or with a folder that is a git submodule.

## The order

You don't write it down anywhere: Lyn finds out which file needs which. Two files can't need each other.
Code at the top of a file, such as `let () = Sql.migrate ...`, runs once when the program starts.

## What isn't compiled

`public`, `dist`, `data`, `tests` and `node_modules` in the app's folder, and names that start with `.` or `_`.
A file directly in the app can't have the name of a module of OCaml or Lyn: not `list.ml`, not `sql.ml`.
Inside a folder the nearest name wins: in `ui/pages/teas.lyno`, `Teas` is that file itself, not `teas.ml`.
`.mli` files aren't supported.

## Plain OCaml and markup

- `.ml`: OCaml, without markup.
- `.lyno`: OCaml with markup, components and annotations such as `[@route]`. An annotation stands above a `let`.
