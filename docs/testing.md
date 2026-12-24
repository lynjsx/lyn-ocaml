# Testing

`lyno test` runs the files in `tests/` with an empty database in memory.

```ocaml
(* tests/teas.ml *)
let ann = Auth.user ~id:"1" ~name:"Ann" ~role:"admin" ()

let () =
  Test.case "a tea is found by a part of its name" (fun () ->
      Test.same (List.map (fun (t : Teas.tea) -> t.name) (Teas.search "enc")) [ "Sencha" ])

let () =
  Test.case "nobody buys more than there is" (fun () ->
      Test.same_text (Test.refused (fun () -> Shop.Buying.buy ~who:"1" 1 1000)) "Not enough in stock";
      Test.same (Option.get (Teas.find 1)).stock 40)

let () =
  Test.case "pages and endpoints" (fun () ->
      Test.check "the list" (Test.contains (Test.get "/teas").body "Sencha");
      Test.same (Test.get "/orders").status 303; (* to the sign-in page *)
      Test.as_user ann (fun () -> Test.same (Test.get "/orders").status 200);
      Test.same (Test.post "/contact/send" [ ("email", "a@example.com"); ("text", "Hi") ]).status 303)

let () =
  Test.case "a function that asks who is there" (fun () ->
      Test.as_user ann (fun () -> Test.inside (fun () -> Test.same_text (Ui.Actions.Notes.my_name ()) "Ann")))

let () =
  Test.case "a job" (fun () ->
      ignore (Queue.push (Shop.Letters.welcome_job "bob@example.com" "Bob"));
      Test.check "it ran" (Queue.work () >= 1);
      Test.same_text (List.hd (Mail.sent ())).subject "Welcome, Bob")
```

```bash
lyno test
```

- The tests run one after the other in one program, and share the database.
- `Test.get` and `Test.post` go through everything that a request goes through, without the network.
- `Test.inside` runs something as if a request had come. Guards above a server function aren't asked when you call it from OCaml:
  test them with `Test.get`, or over HTTP.
- A type checks much, but not a click. For that use a browser tool such as Playwright with `lyno serve`.

## In GitHub Actions

```yaml
- run: sudo apt-get update && sudo apt-get install -y ocaml ocaml-dune libsqlite3-dev build-essential
- run: git clone --depth 1 -b v0.4.0 https://github.com/lynjsx/lyn-ocaml /tmp/lyn && make -C /tmp/lyn install PREFIX=/tmp/lyno
- run: /tmp/lyno/bin/lyno check . && /tmp/lyno/bin/lyno test
```
