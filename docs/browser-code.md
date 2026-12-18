# What works in the browser

Handlers, and markup that follows state, are translated to JavaScript. Everything else runs on the server, in OCaml.

```ocaml
(* ui/components/workbench.lyno *)
let rec sum = function [] -> 0 | x :: rest -> x + sum rest

let Workbench () =
  let numbers = state [ 3; 1; 2 ] in
  let note = state "" in
  let sort () =
    numbers := List.sort compare !numbers;
    note := Printf.sprintf "%d numbers, %d together, first %s" (List.length !numbers) (sum !numbers)
        (match !numbers with x :: _ -> string_of_int x | [] -> "none")
  in
  let fill () = for i = 4 to 6 do numbers := !numbers @ [ i ] done in
  <div>
    <button onClick={fun _ -> fill ()}>Fill</button>
    <button onClick={fun _ -> sort ()}>Sort</button>
    <p>{String.concat " " (List.map string_of_int !numbers)}</p>
    <p>{note}</p>
  </div>
```

## The language

`let`, `let rec`, `fun`, `function`, `if`, `match` with guards, `try ... with`, `raise`, `for`, `while`, records, variants, tuples,
lists, arrays, options, labels, `|>`, `@@`, `^`, `@`, and functions of your own from `.ml` and `.lyno` files.

## The library

| | |
|---|---|
| `List` | `length nth nth_opt hd tl rev append concat init iter iteri map mapi filter filteri filter_map concat_map fold_left fold_right for_all exists mem find find_opt find_map find_index partition assoc assoc_opt mem_assoc remove_assoc split combine sort stable_sort sort_uniq map2 iter2 equal` |
| `Array` | `length get to_list of_list map mapi iter iteri fold_left append concat make init sub exists for_all mem` |
| `String` | `length get sub concat cat trim make uppercase_ascii lowercase_ascii capitalize_ascii uncapitalize_ascii split_on_char contains index_opt starts_with ends_with equal compare map iter for_all exists escaped` |
| `Char`, `Int`, `Float`, `Bool`, `Fun` | the usual ones, such as `Char.code`, `Float.round`, `Fun.id` |
| `Option`, `Result` | `value map bind is_some is_none iter to_list get`, `is_ok map_error to_option` ... |
| `Printf.sprintf` | with the format written out |
| without a module | `compare min max abs fst snd not float_of_int int_of_float string_of_int int_of_string_opt sqrt floor ceil` ... |

`Hashtbl`, `Map`, `Buffer`, `Str`, `Unix` and files are for the server. Using them in a handler is an error with its line.

## The page

```ocaml
(* ui/components/browser_tools.lyno *)
let BrowserTools () =
  let said = state "" in
  <div>
    <button onClick={fun _ -> if Browser.confirm "Sure?" then said := "sure"}>Ask</button>
    <button onClick={fun _ -> Browser.copy "LX-204"; said := "copied"}>Copy</button>
    <button onClick={fun _ -> Browser.after 1000 (fun () -> said := "a second later")}>Wait</button>
    <button onClick={fun _ -> Browser.navigate "/about"}>About</button>
    <button onClick={fun _ -> Browser.open_dialog "more"}>More</button>
    <dialog id="more"><p>Today is {Browser.today ()}</p><button onClick={fun _ -> Browser.close_dialog "more"}>Close</button></dialog>
    <p>{said}</p>
  </div>
```

| | |
|---|---|
| `Browser.navigate "/x"` | another page; the layout stays |
| `Browser.load "/x"` | loads it anew: after signing in or out |
| `Browser.refresh ()`, `Browser.reload ()` | this page again: only its values, or all of it |
| `Browser.confirm`, `Browser.alert` | a question, a message |
| `Browser.focus "name"`, `Browser.open_dialog "more"`, `Browser.close_dialog "more"` | the `id` of an element |
| `Browser.after 1000 (fun () -> ...)` | later, in milliseconds |
| `Browser.storage_get`, `Browser.storage_set` | kept in this browser |
| `Browser.copy`, `Browser.print`, `Browser.log`, `Browser.today` | |
| `Browser.upload "/address" file` | [Storing files](storage.md) |
| `Event.value`, `Event.checked`, `Event.key`, `Event.shift`, `Event.ctrl` | what the event says |
| `Event.prevent`, `Event.stop` | not what the browser does by itself; not for the parents |
| `Event.field`, `Event.fields`, `Event.reset`, `Event.files` | of a form or a file field |
| `Event.set_data`, `Event.data` | what is dragged |

## Where it differs

- Whole numbers are exact up to 9007199254740991.
- `String.length` counts bytes on both sides. `String.map` and `String.iter` go letter by letter in the browser.
- `=` compares values; `==` isn't there.
- A server function can be called in a handler, and in a function that a handler calls by its name; also inside `List.iter`, but not
  inside `List.map` or a `fun` that you give to something else.
- Records are copied: `x := { !x with name }`, not `!x.name <- ...`.

## Your own JavaScript

Put it into `public/` and name it in `lyn.json`: `"scripts": ["/chart.js"]`. It runs on every page, after Lyn's.
