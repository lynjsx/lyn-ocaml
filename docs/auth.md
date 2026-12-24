# Signing in and permissions

The app has the accounts; Lyn has sessions, passwords, roles and guards.

## Accounts

```ocaml
(* accounts.ml *)
let () =
  Sql.migrate
    [ ("accounts_001", "CREATE TABLE users (id INTEGER PRIMARY KEY, email TEXT NOT NULL UNIQUE, name TEXT NOT NULL, role TEXT NOT NULL, hash TEXT NOT NULL)") ]

let add email name role password =
  Sql.insert "INSERT INTO users (email, name, role, hash) VALUES (?, ?, ?, ?)" [ `Text email; `Text name; `Text role; `Text (Auth.hash password) ]

let user r = Auth.user ~id:(string_of_int (Sql.int r "id")) ~name:(Sql.text r "name") ~email:(Sql.text r "email") ~role:(Sql.text r "role") ()

(* Lyn asks this for every request of somebody who is signed in *)
let () = Auth.users (fun id -> Sql.one "SELECT * FROM users WHERE id = ?" [ `Text id ] user)

(* The first account. Give ADMIN_PASSWORD when you start the app for the first time. *)
let () =
  Sql.seed "admin" (fun () ->
      match Config.get "ADMIN_PASSWORD" with
      | Some password -> ignore (add "ann@example.com" "Ann" "admin" password)
      | None -> Log.warn "ADMIN_PASSWORD isn't set: there is no admin")
```

A user who isn't found any more, or got another role, is that at the next request.

## Signing in

```ocaml
(* ui/pages/login.lyno *)
[@server] [@public] [@rate_limit 10, 60]
let sign_in email password =
  let found = Sql.one "SELECT * FROM users WHERE email = ?" [ `Text (String.trim email) ] (fun r -> (Accounts.user r, Sql.text r "hash")) in
  if not (Auth.check password (Option.map snd found)) then refuse "Wrong e-mail address or password";
  Auth.login (fst (Option.get found))

[@server] [@auth]
let sign_out () = Auth.logout ()

[@route "GET", "/login"]
let Login ?(next = "/") () =
  (* only to a page of this app: anybody can write a link to /login?next=... *)
  let next = if String.starts_with ~prefix:"/" next && not (String.starts_with ~prefix:"//" next) && String.for_all (fun c -> c > ' ' && c <> '\\') next then next else "/" in
  let error = state "" in
  let send e =
    Event.prevent e;
    try sign_in (Event.field e "email") (Event.field e "password"); Browser.load next
    with Refused why -> error := why
  in
  <form onSubmit={send}>
    <input name="email" type="email" aria-label="E-mail" />
    <input name="password" type="password" aria-label="Password" />
    <button>Sign in</button>
    <p role="alert">{error}</p>
  </form>

let SignOut () = <button onClick={fun _ -> sign_out (); Browser.load "/"}>Sign out</button>
```

`Auth.check password None` takes as long as a real check, so nobody learns which addresses have an account.
A session ends 12 hours after its last request, and after 7 days at the latest.

## Roles

In `lyn.json`:

```json
{
  "name": "shop",
  "login": "/login",
  "roles": {
    "admin": ["orders.see", "orders.ship", "teas.*", "admin.see"],
    "staff": ["orders.see", "teas.edit"],
    "guest": []
  }
}
```

`teas.*` is every permission that starts with `teas.`, and `*` is all of them. A permission in the code that no role has
is an error of `lyno check`: most often it is misspelled.

## Who may

```ocaml
(* ui/pages/desk.lyno *)
[@server] [@permission "orders.ship"]
let ship id = if id < 1 then refuse "Which one?" else Printf.sprintf "Order %d is on its way" id

[@route "GET", "/desk"] [@auth]
let Desk () =
  let me = Auth.need_user () in
  let said = state "" in
  <section>
    <h1>Hello, {me.name}</h1>
    {if has_role "admin" then <p>You are the admin</p>}
    <button permission="orders.ship" onClick={fun _ -> said := ship 7}>Ship</button>
    <p>{said}</p>
    <SignOut />
  </section>
```

| | |
|---|---|
| `[@auth]`, `[@permission "x"]`, `[@role "x"]` | above a page, an endpoint or a server function; `[@permission]` and `[@role]` above an admin page too |
| `permission="x"` | on a tag: only who has it gets the tag |
| `allowed "x"`, `has_role "x"` | a bool |
| `Auth.current ()` | the user, or `None` |
| `Auth.need_user ()`, `Auth.need "x"` | stop with 401 or 403 |

Hiding a button protects nothing. The guard above the function does.

A user can have permissions besides those of the role: `Auth.user ~permissions:[ "teas.edit" ] ...`.

## Out everywhere

```ocaml
(* ui/actions/password.lyno *)
[@server] [@auth] [@rate_limit 5, 60]
let change_password old fresh =
  let me = Auth.need_user () in
  let hash = Sql.one "SELECT hash FROM users WHERE id = ?" [ `Text me.id ] (fun r -> Sql.text r "hash") in
  if not (Auth.check old hash) then refuse "The old password is wrong";
  Validate.need [ ("Password", Validate.at_least 10 fresh) ];
  ignore (Sql.run "UPDATE users SET hash = ? WHERE id = ?" [ `Text (Auth.hash fresh); `Text me.id ]);
  Auth.logout_everywhere me.id;
  Auth.login me

let ChangePassword () =
  let said = state "" in
  let send e =
    Event.prevent e;
    try change_password (Event.field e "old") (Event.field e "new"); said := "Changed" with Refused why -> said := why
  in
  <form onSubmit={send}><input name="old" type="password" /><input name="new" type="password" /><button>Change</button><p>{said}</p></form>
```

## Tokens

For programs that use your [endpoints](endpoints.md):

```ocaml
(* ui/pages/tokens.lyno *)
[@server] [@auth] [@rate_limit 5, 60]
let new_token () = Auth.make_token ~name:"till" ~days:30 (Auth.need_user ()).id

[@server] [@auth]
let drop_token () = Auth.drop_tokens ~name:"till" (Auth.need_user ()).id

[@route "GET", "/tokens"] [@auth]
let TokensPage () =
  let token = state "" in
  <p>
    <button onClick={fun _ -> token := new_token ()}>New token</button>
    <button onClick={fun _ -> ignore (drop_token ()); token := ""}>Drop it</button>
    <code>{token}</code>
  </p>
```

Show it one time: only its hash is kept. The program sends `Authorization: Bearer lyn_...` and is that user.

There is no sign-in with Google and the like, no second factor and no ready "forgot password": build the last one with
`Crypto.random_token`, [mail](mail.md) and a table.
