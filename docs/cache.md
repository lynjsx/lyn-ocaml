# Cache

```ocaml
(* shop/stats.ml *)
let totals : (string, int) Cache.t = Cache.make ~seconds:60 ()

let orders_of who = Cache.get totals who (fun () -> Sql.count "SELECT count(*) FROM orders WHERE who = ?" [ `Text who ])

let changed who = Cache.forget totals who
```

```ocaml
(* ui/api/stats.lyno *)
open Shop

[@endpoint "GET", "/api/orders-of/:who"] [@public]
let orders_of ~who () = Response.text (string_of_int (Stats.orders_of who))

[@endpoint "POST", "/api/stats/forget/:who"] [@public]
let forget ~who () = Stats.changed who; Response.empty 204
```

| | |
|---|---|
| `Cache.make ~seconds:60 ~most:500 ()` | a cache; the key and the value can have any type |
| `Cache.get c key f` | what is kept, or the answer of `f`, which is kept then |
| `Cache.find c key`, `Cache.put c key value` | by hand |
| `Cache.forget c key`, `Cache.clear c` | |

It is in the memory of the program: gone after a restart. Make the user part of the key when the answer is only for them.
