# Endpoints

For other programs, downloads and plain forms. An endpoint gives a `Response`:

```ocaml
(* ui/api/tea_list.lyno *)
let tea_json (t : Teas.tea) = Json.obj [ ("id", Json.int t.id); ("name", Json.str t.name); ("cents", Json.int t.cents) ]

[@endpoint "GET", "/api/teas"] [@public] [@rate_limit 100, 60]
let list ?(word = "") () = Response.json (Json.arr (List.map tea_json (Teas.search word)))

[@endpoint "GET", "/api/teas/:id"] [@public]
let show ~(id : int) () = match Teas.find id with Some t -> Response.json (tea_json t) | None -> Page.not_found ()

[@endpoint "POST", "/api/teas"] [@permission "teas.edit"]
let create () =
  let body = Request.json () in
  let name = Json.get_string body "name" and cents = Json.get_int body "cents" in
  Validate.need [ ("name", Validate.required name); ("cents", Validate.between 1 100_000 cents) ];
  Response.json ~status:201 (Json.obj [ ("id", Json.int (Teas.add name cents)) ])

[@endpoint "GET", "/api/teas.csv"] [@public]
let csv () =
  Response.csv ~name:"teas.csv" ([ "Name"; "Cents" ] :: List.map (fun (t : Teas.tea) -> [ t.name; string_of_int t.cents ]) (Teas.all ()))
```

`GET`, `POST`, `PUT`, `PATCH`, `DELETE`. Values of the address and the query work as for [pages](pages.md).
An endpoint without a guard is for everybody.

## The request

```ocaml
(* ui/api/echo.lyno *)
[@endpoint "POST", "/api/echo"] [@public]
let echo () =
  let agent = Option.value ~default:"nobody" (Request.header "User-Agent") in
  Response.text (Printf.sprintf "%s %s from %s by %s: %s" (Request.meth ()) (Request.path ()) (Request.ip ()) agent (Request.body ()))
```

| | |
|---|---|
| `Request.query "word"`, `Request.form "name"` | an option |
| `Request.forms "size"` | all values of one name |
| `Request.file "photo"` | [Storing files](storage.md) |
| `Request.json ()` | the body; 422 when it isn't JSON |

## The answer

```ocaml
(* ui/api/answers.lyno *)
[@endpoint "GET", "/api/robots"] [@public]
let robots () = Response.text "User-agent: *" |> Response.with_header "Cache-Control" "max-age=3600"

[@endpoint "DELETE", "/api/nothing"] [@public]
let nothing () = Response.empty 204

[@endpoint "GET", "/api/help"] [@public]
let help () = Response.redirect "/about"

[@endpoint "GET", "/api/note"] [@public]
let note () = Response.download ~name:"note.txt" "Buy milk"

[@endpoint "GET", "/api/partner"] [@public]
let partner () = Response.redirect_away "https://example.com/"
```

`refuse "..."` answers 422, `Page.not_found ()` 404.

## For programs

Another program signs in with a token: see [Tokens](auth.md#tokens).

```bash
curl -H "Authorization: Bearer lyn_..." -d '{"name":"Rooibos","cents":300}' http://127.0.0.1:8000/api/teas
```

A browser on another site can't send anything to an endpoint that changes something. One that has to take such calls says
so, and checks itself who sends them:

```ocaml
(* ui/api/hooks.lyno *)
[@endpoint "POST", "/api/paid", cross_site=true] [@public] [@rate_limit 60, 60]
let paid () =
  let sign = Crypto.hmac_sha256_hex ~key:(Config.string ~default:"only for this guide" "PAYMENT_SECRET") (Request.body ()) in
  if not (Crypto.constant_time_eq sign (Option.value ~default:"" (Request.header "X-Signature"))) then refuse "Wrong signature";
  Response.text "ok"
```

`/_lyn/health` answers `ok` while the app runs.
