# JSON, dates and money

## JSON

```ocaml
(* ui/api/samples.lyno *)
[@endpoint "GET", "/api/order-example"] [@public]
let order () =
  Response.json
    (Json.obj
       [ ("id", Json.int 7); ("paid", Json.bool true); ("total", Json.float 12.5); ("who", Json.str "Ann");
         ("lines", Json.arr [ Json.str "Assam" ]); ("note", Json.Null) ])

[@endpoint "POST", "/api/read-example"] [@public]
let read () =
  let body = Request.json () in
  let name = Json.get_string body "name" and packs = Json.get_int ~default:1 body "packs" in
  let tags = List.filter_map Json.as_string (Json.get_array body "tags") in
  Response.text (Printf.sprintf "%s x%d (%s)" name packs (String.concat ", " tags))
```

The first one answers:

```json
{ "id": 7, "paid": true, "total": 12.5, "who": "Ann", "lines": ["Assam"], "note": null }
```

```ocaml
(* shop/import.ml *)
let names text =
  match Json.parse text with
  | Ok j -> List.map (fun t -> Json.get_string t "name") (Json.get_array j "teas")
  | Error why -> refuse ("This isn't JSON: " ^ why)

let saved names = Json.to_string (Json.obj [ ("teas", Json.arr (List.map (fun n -> Json.obj [ ("name", Json.str n) ]) names)) ])
```

Between a page and a server function you need none of this: values travel by themselves.

## Dates

Lyn has no type of its own for them. Texts as `2026-12-31` sort and compare as dates do, also in the browser, and
`<input type="date">` gives them.

```ocaml
(* dates.ml *)
let day (t : Unix.tm) = Printf.sprintf "%04d-%02d-%02d" (t.tm_year + 1900) (t.tm_mon + 1) t.tm_mday
let today () = day (Unix.localtime (Unix.time ()))

(* Also with a negative number *)
let add_days date n =
  Scanf.sscanf date "%4d-%2d-%2d" (fun y m d ->
      let t : Unix.tm = { tm_year = y - 1900; tm_mon = m - 1; tm_mday = d + n; tm_hour = 12; tm_min = 0; tm_sec = 0; tm_wday = 0; tm_yday = 0; tm_isdst = false } in
      day (snd (Unix.mktime t)))

let monday date =
  Scanf.sscanf date "%4d-%2d-%2d" (fun y m d ->
      let t : Unix.tm = { tm_year = y - 1900; tm_mon = m - 1; tm_mday = d; tm_hour = 12; tm_min = 0; tm_sec = 0; tm_wday = 0; tm_yday = 0; tm_isdst = false } in
      add_days date (-((snd (Unix.mktime t)).tm_wday + 6) mod 7))
```

`Browser.today ()` is today in a handler and on the server.

## Money

Whole cents in an `int`, never a `float`:

```ocaml
(* money.ml *)
let show cents = Printf.sprintf "%s$%d.%02d" (if cents < 0 then "-" else "") (abs cents / 100) (abs cents mod 100)

(* 2.5% of it, rounded *)
let percent cents p = int_of_float (Float.round (float_of_int cents *. p /. 100.))

(* What somebody typed: "12.50" *)
let read text =
  match float_of_string_opt (String.trim text) with
  | Some x when x >= 0. && x < 1e9 -> int_of_float (Float.round (x *. 100.))
  | _ -> refuse "This isn't an amount"
```

These three work in the browser as well:

```ocaml
(* ui/pages/price.lyno *)
[@route "GET", "/price"]
let PricePage () =
  let typed = state "12.50" in
  let cents = try Money.read !typed with Refused _ -> 0 in
  <p>
    <input value={typed} onInput={fun e -> typed := Event.value e} />
    <output>{Money.show (cents + Money.percent cents 10.)}</output> with 10% on top
  </p>
```
