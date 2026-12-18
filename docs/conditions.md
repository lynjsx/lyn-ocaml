# Conditions: if and match

They follow state, also around a whole component:

```ocaml
(* ui/components/quote.lyno *)
[@server] [@public]
let quote packs = if packs >= 5 then "Free delivery" else "Delivery for $4"

let Quote () =
  let packs = state 1 in
  let answer = state "" in
  if !answer <> "" then
    <p><strong>{answer}</strong> <button onClick={fun _ -> answer := ""}>Change</button></p>
  else
    <p>
      {packs} packs
      <button onClick={fun _ -> incr packs}>More</button>
      <button onClick={fun _ -> answer := quote !packs}>Ask</button>
    </p>
```

```ocaml
(* ui/components/parcel.lyno *)
type status = Packed | Sent of string | Lost

let Parcel () =
  let status = state Packed in
  <div>
    {match !status with
     | Packed -> <button onClick={fun _ -> status := Sent "LX-204"}>Send</button>
     | Sent code when String.length code > 3 -> <p>On its way: {code}</p>
     | Sent _ | Lost -> <p>Ask us</p>}
  </div>
```

## Only for some visitors

```ocaml
(* ui/components/offer.lyno *)
let Offer ~cost () =
  let open_ = state false in
  <div>
    <button onClick={fun _ -> open_ := not !open_}>Details</button>
    {if !open_ && allowed "teas.edit" then <p>We pay {cost}</p>}
  </div>
```

- A visitor without `teas.edit` gets neither the text nor `cost`: not in the HTML, and not in the data for the browser.
- A visitor with it gets `cost` with the page, before the click: the browser needs it to draw the text.

The server decides conditions without state and sends only what is left. Two things it can't know:

- A value that you give to a function or to another component is sent, also when that function looks at it only sometimes.
- What a function elsewhere in the app says in a condition on state isn't known to the server: it sends what both
  answers need. Put the question for the server outside: `let mine = is_mine order in ... {if mine then ...}`.

When it matters, look at the source of the page: the data stands in `<script type="application/json">`. Or let a
[server function](server-functions.md) give the secret when somebody asks for it.

## No state in there

`state`, `context`, `live` and `call` stand at the start of a component, not inside an `if` or a list. Make a component of
the part instead.
