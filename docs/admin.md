# Admin pages

`/_lyn/admin` is the Admin Console: the same page in every Lyn port. Your functions are its panels:

```ocaml
(* ui/panels/shop.lyno *)
let () = Admin.group "Shop" ~icon:"box" ~order:1 ~description:"Teas and orders" ()

[@admin group="Shop", title="Today", order=1] [@permission "admin.see"]
let today () =
  Admin.stats [ ("Teas", string_of_int (Teas.count ())); ("Orders", string_of_int (Sql.count "SELECT count(*) FROM orders" [])) ]

[@admin group="Shop", title="Stock", order=2, columns="Tea,Stock"] [@permission "admin.see"]
let stock ?(word = "") ?(least = 0) () =
  Admin.table [ "Tea"; "Stock" ]
    (List.filter_map (fun (t : Teas.tea) -> if t.stock >= least then Some [ t.name; string_of_int t.stock ] else None) (Teas.search word))

[@admin group="Shop", title="Stock as bars", order=3] [@permission "admin.see"]
let bars () = Admin.chart (List.map (fun (t : Teas.tea) -> (t.name, float_of_int t.stock)) (Teas.all ()))

[@admin group="Shop", title="Add a tea", kind="action", order=4, confirm="Add this tea?"] [@permission "teas.edit"]
let add_tea ~name ~(cents : int) () =
  Validate.need [ ("name", Validate.required name); ("cents", Validate.between 1 100_000 cents) ];
  Admin.done_ (Printf.sprintf "%s is number %d" name (Teas.add name cents))

[@admin group="Shop", title="Import teas", view="import", columns="name,cents", order=5] [@permission "teas.edit"]
let import_teas ~csv () =
  let rows = Admin.csv csv in
  List.iter (fun r -> ignore (Teas.add (List.assoc "name" r) (int_of_string (List.assoc "cents" r)))) rows;
  Admin.stats [ ("Imported", string_of_int (List.length rows)) ]

[@admin group="Help", title="How to"] [@role "admin"]
let help () = Admin.text "Ask Ann."
```

- Each panel needs `[@permission]` or `[@role]`; `[@auth]` and `[@rate_limit]` may be added. Who doesn't pass them
  doesn't see the panel, and running it answers 403.
- The labelled parameters are the panel's form: `~name` is required, `?name` isn't. An `int` or `float` is a number,
  a `bool` a checkbox, a `string` a line of text (a password, e-mail or date field by its name; a text box for
  `notes`, `description`, `csv` ...). An empty field is one that wasn't given.
- `refuse "name: is taken"` or `Validate.need` shows the message beside the field (the text before `:` names it).
- `kind="action"` runs only when its button is pressed.

## `[@admin ...]`

| | |
|---|---|
| `group` | the tab: `"General"` without one |
| `title` | needed |
| `kind` | `"panel"`, or `"action"` |
| `view` | how the result is shown: `table`, `stats`, `chart`, `log`, `detail`, `form`, `import`, `action` or `custom`. Without it: what the function gives (`Admin.table` is a table ...) |
| `order` | the place in its tab, 100 without it |
| `description`, `icon`, `confirm` | a line under the title, an icon of the page, a question before it runs |
| `columns` | `"name,email"`: the order of a table's columns, and the header of an import's template |

What a panel gives:

| | |
|---|---|
| `Admin.table columns rows` | a table: rows of strings. The page can sort it, search it and save it as CSV |
| `Admin.stats [ (name, value) ]`, `Admin.detail [ (name, value) ]` | numbers; one record |
| `Admin.chart [ (name, float) ]` | bars |
| `Admin.text s` | text, as a log |
| `Admin.done_ s` | what an action did |
| `Admin.json j` | any JSON |

`Admin.csv text` reads CSV (a header line, quotes, line ends inside quotes) into rows of `(column, value)`. An import
panel takes `~csv`: the page sends the file the user chose, or pasted, as text.

A panel that isn't a function of a `.lyno` file:

```ocaml
(* operations.ml *)
let () =
  Admin.register "flush_cache" ~group:"Operations" ~title:"Empty the cache" ~view:"action" ~confirm:"Empty it now?"
    ~permission:"admin.see" ~params:[ ("tag", "string", false) ]
    (fun args -> Admin.done_ ("Emptied " ^ Option.value ~default:"all" (List.assoc_opt "tag" args)))
```

A folder `ui/admin/` would be the module `Admin` and hide Lyn's: put panels in another one, such as `ui/panels/`.

## Who gets in

The console asks who is there when the app has accounts: `Auth.users`, a `users` table, `Admin.authenticate`, or
`LYN_ADMIN_PASSWORD` in `.env`. Its own sign-in page is at `/_lyn/admin/login`:

| | |
|---|---|
| `Admin.authenticate (fun ~email ~password -> ...)` | checks a password: `Some user` or `None` |
| `LYN_ADMIN_PASSWORD` (or `LYN_ADMIN_PASSWORD_HASH`, made by `Auth.hash`), `LYN_ADMIN_USER` | one account of its own, `admin` without a name; it may use every panel |
| a `users` table | with `email` (or `username`), a `password_hash`, `password` or `hash` column, and a `role` of `admin`, `super`, `superadmin`, `super_admin` or `owner` |

Who is signed in to the app itself is let in too, when they may use a panel. Somebody who may use none gets 403.
`Admin.protect (fun r -> ...)` replaces all of this with a guard of your own: only a request it says `true` to gets in.

Without `LYN_ADMIN_PASSWORD`, an authenticator or a guard, in development, only a browser on the same computer gets in
([This computer](security.md#this-computer)), also to sign in with the users table. In production the console of an app
without accounts or a guard answers 403.

**When the database doesn't answer**, nobody can say who may get in, so the console stays closed, for you too: its pages answer 403
and its calls 503, and the reason is in the server's log. What doesn't need the accounts goes on: `LYN_ADMIN_PASSWORD`,
`Admin.authenticate` and `Admin.protect`, as long as your function doesn't ask the database either. Who gets in that way sees the
panels they may use, and Access Control without permissions, roles and groups. A database without a `users` table is no such
case.

Signing in is limited to 10 tries a minute from one address, and 20 in five minutes for one account from addresses that
haven't signed in to it before. The console's session (the `lyn_admin` cookie) ends after 12 hours without use, and
when the account's password or role changes. On localhost, in development, when nothing else decides who gets in, the sign-in page lists the
accounts with an administrator's role to sign in with one click. That session works only from this computer, and ends when
a password, an authenticator or a guard is set.

The host name (DNS rebinding: another site's page reaching this machine under a name of its own) has to be `localhost`,
`*.localhost`, an IP address, or one in `LYN_ADMIN_HOSTS` (comma-separated; `Admin.allow_hosts [ ... ]` in code). That
holds in development, also with `LYN_ADMIN_PASSWORD`, and on a server whose only sign-in is the users table. With a
guard or an authenticator, or `LYN_ADMIN_PASSWORD` on a server, the name is checked only against `LYN_ADMIN_HOSTS`, if
it lists any. A refusal is `403` and names the setting:

```text
Lyn Admin does not answer to Host 'shop.example'. Add LYN_ADMIN_HOSTS=shop.example to .env, or pass it to Admin.allow_hosts.
```

The console's calls take a JSON object: anything else (a list, a text, broken JSON) is `400`; a field of the wrong type
(a list where a name goes, an id that isn't a positive whole number) is `422` and names the field.

## Access Control

The console's **Access Control** tab shows every permission the app names (`[@permission]`, `permission="..."` in
markup, `allowed "..."` in code, lyn.json's `roles`), and keeps roles and user groups in the app's database:

- A user has the permissions of their lyn.json role, of the database role whose slug is their `role`, and of the roles
  of their groups. `Auth.allowed`, `[@permission]` and `permission="..."` count all of them.
- **Inspect** shows one user's groups, roles and permissions, and whether they have a given one.
- It is for administrators and who has `admin.rbac`. Somebody who isn't an administrator may only hand out the
  permissions they have.

The **Docs** tab explains all of this with examples, in OCaml.
