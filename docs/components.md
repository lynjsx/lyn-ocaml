# Components, state and events

```ocaml
(* ui/components/tickets.lyno *)
[@server] [@public]
let order_tickets quantity =
  if quantity < 1 || quantity > 20 then refuse "Order between 1 and 20 tickets";
  Printf.sprintf "Ordered: %d" quantity

let Tickets ?(price = 25) () =
  let quantity = state 2 in
  let answer = state "" in
  <section>
    <button disabled={!quantity = 0} onClick={fun _ -> decr quantity}>-</button>
    {" "}{quantity}{" "}
    <button onClick={fun _ -> incr quantity}>+</button>
    <p>Total: ${!quantity * price}</p>
    <button onClick={fun _ -> try answer := order_tickets !quantity with Refused why -> answer := why}>Order</button>
    <p>{answer}</p>
  </section>
```

Another file uses it by its name:

```ocaml
(* ui/pages/tickets.lyno *)
[@route "GET", "/tickets"]
let TicketsPage () = <main><h1>Tickets</h1><Tickets price={30} /></main>
```

## State

- `let n = state 0 in` at the start of a component. Read it with `!n`, change it with `n := 1` in a handler.
- `{n}` in markup shows it; `value={n}` too.
- Any type that can travel: numbers, texts, lists, options, tuples, records, variants. Not functions.
- OCaml has to know the type: `state ([] : string list)`.

What is worked out from state follows it:

```ocaml
(* ui/components/basket.lyno *)
type line = { name : string; packs : int }

let Basket () =
  let lines = state [ { name = "Assam"; packs = 1 } ] in
  let packs = List.fold_left (fun n l -> n + l.packs) 0 !lines in
  let more name = lines := List.map (fun l -> if l.name = name then { l with packs = l.packs + 1 } else l) !lines in
  <div>
    <ul>{List.map (fun l -> <li key={l.name}>{l.name}: {l.packs} <button onClick={fun _ -> more l.name}>More</button></li>) !lines}</ul>
    <button onClick={fun _ -> lines := !lines @ [ { name = "Sencha"; packs = 1 } ]}>Add Sencha</button>
    <p>{packs} packs</p>
  </div>
```

`key` is a text. It keeps what belongs to a line when the list changes.

### State that the component computes

The component's body may also give a state variable its value. Then the variable is computed: it has a new value each time
something it reads changes, on the server and in the browser.

```ocaml
(* ui/components/stock.lyno *)
let Stock () =
  let count = state 0 in
  let level = state "low" in
  if !count > 2 then level := "high";
  <p>{count} packs, {level} <button onClick={fun _ -> incr count}>Add</button></p>
```

- This is the same as `let level = if !count > 2 then "high" else "low" in`. Read it with `!level` or `level`.
- Write `x := ...`, `incr x` or `decr x` on its own, in an `if` or in a `match`, before the markup. Not in a loop.
- A value that reads no state is worked out one time, on the server.
- Either the body or the handlers change a variable, not both. When handlers change it, compute a second variable from it.
- `context`, `live` and `call` can't be computed.

## Attributes and children

```ocaml
(* ui/components/panel.lyno *)
let Panel ~title ?(level = 1) ~children () =
  <section class={Printf.sprintf "panel level-%d" level}><h2>{title}</h2>{children}</section>

let Stepper ~(value : int) ~onStep () =
  <span><button onClick={fun _ -> onStep (-1)}>Less</button>{value}<button onClick={fun _ -> onStep 1}>More</button></span>

let Steps () =
  let n = state 1 in
  <Panel title="Steps" level={2}>
    <Stepper value={!n} onStep={fun by -> n := !n + by} />
  </Panel>
```

`~title` is needed, `?level` may be left out. A function is given as `on...`.

## Markup

```ocaml
(* ui/components/markup.lyno *)
let Markup ~trusted_html () =
  let done_ = state false in
  let width = 40 in
  <>
    <p class={classes [ ("task", true); ("done", !done_) ]} style={Printf.sprintf "width:%d%%" width}>Two{" "}words</p>
    <input type="checkbox" checked={!done_} onChange={fun e -> done_ := Event.checked e} />
    {if !done_ then <b>Done</b>}
    {List.map (fun s -> <i>{s}</i>) [ "a"; "b" ]}
    {Some "shown"}{(None : string option)}
    <label for="x">As HTML writes it</label>
    <article html={trusted_html} />
    <!-- not in the page -->
  </>
```

Text is escaped, and an address like `javascript:...` becomes `about:blank`. `html={...}` writes HTML as it is: only for HTML that you
made, never for what a visitor typed.

## Events

`onClick`, `onInput`, `onChange`, `onSubmit`, `onKeyDown`, `onDragStart` and all the others take a function:

```ocaml
(* ui/components/search_box.lyno *)
let SearchBox () =
  let word = state "" in
  let said = state "" in
  let search () = said := "You look for " ^ !word in
  <div>
    <input type="search" value={word}
      onInput={fun e -> word := Event.value e}
      onKeyDown={fun e -> if Event.key e = "Enter" then search () else if Event.key e = "Escape" then word := ""} />
    <output>{said}</output>
  </div>
```

[What works in the browser](browser-code.md) has everything a handler can do.

## Who may see it

```ocaml
(* ui/components/tools.lyno *)
let Tools () =
  <div>
    <button permission="teas.edit">Edit</button>
    {if allowed "orders.see" then <a href="/orders">Orders</a>}
  </div>
```

The server leaves it out for who doesn't have the permission. The function behind the button needs a guard of its own.
