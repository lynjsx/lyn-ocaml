# Forms

```ocaml
(* ui/pages/join.lyno *)
[@server] [@public] [@rate_limit 10, 60]
let join name email =
  Validate.need [ ("Name", Validate.required name); ("E-mail", Validate.email email) ];
  "Welcome, " ^ String.trim name

[@route "GET", "/join"]
let Join () =
  let answer = state "" in
  let error = state "" in
  let busy = state false in
  let send e =
    Event.prevent e;
    busy := true;
    error := "";
    (try answer := join (Event.field e "name") (Event.field e "email"); Event.reset e
     with Refused why -> error := why);
    busy := false
  in
  <form onSubmit={send}>
    <label>Name <input name="name" required /></label>
    <label>E-mail <input name="email" type="email" required /></label>
    <button disabled={!busy}>{if !busy then "One moment" else "Join"}</button>
    {if !error <> "" then <p role="alert">{error}</p>}
    <p>{answer}</p>
  </form>
```

`Event.field e "name"` reads a field when the form is sent. `Event.fields e` has all of them.

## Fields with state

When something follows each key:

```ocaml
(* ui/components/order_form.lyno *)
let OrderForm () =
  let name = state "" in
  let size = state "small" in
  let gift = state false in
  <div>
    <input value={name} onInput={fun e -> name := Event.value e} />
    <select value={size} onChange={fun e -> size := Event.value e}>
      <option value="small">Small</option>
      <option value="large">Large</option>
    </select>
    <label><input type="checkbox" checked={!gift} onChange={fun e -> gift := Event.checked e} /> A gift</label>
    <p>{String.length !name}/40, {size}{if !gift then ", wrapped" else ""}</p>
  </div>
```

What a visitor typed, ticked or chose in an `<input>` or `<textarea>` before the page's JavaScript ran stays when it starts.
The state doesn't know it yet, and the next time the browser makes that markup again it shows the state: so give each
field with a `value` a handler that stores what it holds, as above. A `<select>` shows the state from the start.

## Without JavaScript

A form can go to an [endpoint](endpoints.md):

```ocaml
(* ui/pages/contact.lyno *)
[@route "GET", "/contact"]
let Contact () =
  <form method="post" action="/contact/send">
    <input name="email" /><textarea name="text"></textarea><button>Send</button>
  </form>

[@endpoint "POST", "/contact/send"] [@public] [@rate_limit 5, 60]
let send () =
  let field name = Option.value ~default:"" (Request.form name) in
  Validate.need [ ("E-mail", Validate.email (field "email")); ("Text", Validate.required (field "text")) ];
  Response.redirect "/about"
```

Files: see [Storing files](storage.md). Rules: see [Validation](validation.md).
