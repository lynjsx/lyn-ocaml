# Messages of the compiler

`lyno check` gives them as `file:line: message`. Those about types come from OCaml itself.

| it says | do this |
|---|---|
| `is called by the browser, and nothing says who may` | put `[@public]`, `[@auth]`, `[@permission "x"]` or `[@role "x"]` above the server function |
| `No role has the permission` | correct the name, or give it to a role in `lyn.json` |
| `... isn't there in the browser` | do that part in a `[@server]` function |
| `... can't run in the browser` | the function uses something of the server; the message says what |
| `State changes when something happens` | move `x := ...` into a handler |
| `is computed in the component body and also changed in an event handler` | change it in one place: [State that the component computes](components.md#state-that-the-component-computes) |
| `can't be computed here` | write `x := ...` on its own, in an `if` or in a `match`; not in a loop |
| `which the body computes further down` | move the function below the line that computes the variable |
| `State belongs at the start of a component` | make a component of the part |
| `is the server's: only state ... can change` | `let n = state 0` instead of `ref 0` |
| `The server can't be asked from inside this function` | ask once with the whole list, or use `List.iter` |
| `There is no component <X>` | the name, or it is missing in `ui/` |
| `There is more than one <X>` | write the module before it: `<Ui.Components.Card.Card>` |
| `needs the attribute` | it is a `~label` of the component |
| `say it` | OCaml doesn't know the type: `state ([] : string list)` |
| `Unbound record field` | say the type: `fun (t : Teas.tea) -> t.name` |
| `These files need each other` | move what both need into a third file |

## Types across a list

OCaml reads from left to right. In `List.map (fun t -> t.name) teas` it doesn't know `t` yet when the type is of another
file. Say it:

```ocaml
(* shop/names.ml *)
let names teas = List.map (fun (t : Teas.tea) -> t.name) teas
```

## When it seems wrong

Delete `.lyn-cache` in the app and try again. If that helps, please report it: it shouldn't.
