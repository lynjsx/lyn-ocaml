# Server functions

`[@server]` above a function: the browser may call it, and its code stays on the server.

```ocaml
(* ui/components/loan_check.lyno *)
[@server] [@public]
let check_loan amount = if amount >= 5000 then "This loan needs a co-maker" else "No co-maker needed"

let LoanCheck () =
  let loan = state 1000 in
  let answer = state "" in
  <p>
    {loan} to borrow
    <button onClick={fun _ -> loan := !loan + 1000}>More</button>
    <button onClick={fun _ -> answer := check_loan !loan}>Ask</button>
    <strong>{answer}</strong>
  </p>
```

The handler waits for the answer and goes on; the page doesn't stop. Arguments and answers can be any type that travels,
also records and variants of your own. A value of another type is refused before your function runs.

## Who may call it

One of these above each function that the browser calls, or `lyno check` refuses it:

```ocaml
(* ui/actions/notes.lyno *)
[@server] [@public]
let time () = Browser.today ()

[@server] [@auth]
let my_name () = (Auth.need_user ()).name

[@server] [@permission "teas.edit"]
let rename id name = Teas.rename id name

[@server] [@role "admin"] [@rate_limit 10, 60]
let recount () = List.length (Teas.all ())
```

- `[@public]` everybody, `[@auth]` who is signed in, `[@permission]`, `[@role]`.
- `[@rate_limit 10, 60]`: 10 times in 60 seconds from one address, also when they sign in with another account. Of an IPv6
  address the first half counts, since whoever has one has all that begin so.
- A function that no browser code calls can't be called from outside, whatever stands above it.

## Is it theirs?

A guard says who may call, not which row they may touch. Put the owner into the `WHERE`:

```ocaml
(* ui/actions/orders.lyno *)
[@server] [@auth]
let cancel_order id =
  let me = Auth.need_user () in
  if Sql.run "DELETE FROM orders WHERE id = ? AND who = ?" [ `Int id; `Text me.id ] = 0 then refuse "This isn't your order"
```

```ocaml
(* ui/components/my_tools.lyno *)
open Ui.Actions

let MyTools () =
  let said = state "" in
  let rename () = try Notes.rename 1 "Assam Gold"; said := "Renamed" with Refused why -> said := why in
  <div>
    <button onClick={fun _ -> said := "It is " ^ Notes.time ()}>Time</button>
    <button onClick={fun _ -> try said := Notes.my_name () with Refused why -> said := why}>Who am I?</button>
    <button onClick={fun _ -> rename ()}>Rename</button>
    <button onClick={fun _ -> try said := string_of_int (Notes.recount ()) with Refused why -> said := why}>Count</button>
    <button onClick={fun _ -> try Orders.cancel_order 1; said := "Cancelled" with Refused why -> said := why}>Cancel</button>
    <p>{said}</p>
  </div>
```

## Saying no

`refuse "..."` stops the function, and the visitor may read the text: `with Refused why` gets it. Not being signed in, a
missing permission and a rate limit arrive there too.

Any other exception is written to the log, and the browser only hears "Something went wrong". While you develop, a browser
on [this computer](security.md#this-computer) hears what it was and on which line, without passwords and keys. `with _ ->`
catches all.

## Asking when the page opens

```ocaml
(* ui/components/tea_search.lyno *)
[@server] [@public] [@rate_limit 60, 60]
let search_teas word = Teas.search word

let TeaSearch () =
  let word = state "" in
  let found = call (fun () -> search_teas !word) in
  <section>
    <input type="search" value={word} onInput={fun e -> word := Event.value e; found.run ()} />
    {if found.loading then <p>One moment</p>}
    {match found.error, found.data with
     | Some why, _ -> <p role="alert">{why}</p>
     | None, Some [] -> <p>No such tea</p>
     | None, Some teas -> <ul>{List.map (fun (t : Teas.tea) -> <li key={string_of_int t.id}>{t.name}</li>) teas}</ul>
     | None, None -> Ui_parts.nothing}
  </section>
```

```ocaml
(* ui_parts.ml *)
let nothing = ""
```

- `call` asks when the page opens, and `found.run ()` asks again. When answers cross, the last question wins.
- `call ~later:true (fun () -> ...)` waits for the first `run ()`.
- `found.data`, `found.error`: options. `found.loading`: a bool. `found.code`: the HTTP status of an error.

What the page can read while it is made needs no `call`: `let teas = Teas.all () in`.

## From outside

The browser sends `POST /_lyn/rpc` with `Content-Type: application/json` and `X-Lyn-Rpc: 1`:

```json
{ "fn": "Ui.Components.Loan_check.check_loan", "args": [6000] }
```

For other programs write an [endpoint](endpoints.md).
