# Admin pages

A function becomes a page at `/_lyn/admin`:

```ocaml
(* ui/panels/shop.lyno *)
[@admin group="Shop", title="Today", order=1] [@permission "admin.see"]
let today () =
  Admin.stats [ ("Teas", string_of_int (Teas.count ())); ("Orders", string_of_int (Sql.count "SELECT count(*) FROM orders" [])) ]

[@admin group="Shop", title="Stock", order=2] [@permission "admin.see"]
let stock ?(word = "") ?(least = 0) () =
  Admin.table [ "Tea"; "Stock" ]
    (List.filter_map (fun (t : Teas.tea) -> if t.stock >= least then Some [ t.name; string_of_int t.stock ] else None) (Teas.search word))

[@admin group="Shop", title="Stock as bars", order=3] [@permission "admin.see"]
let bars () = Admin.chart (List.map (fun (t : Teas.tea) -> (t.name, float_of_int t.stock)) (Teas.all ()))

[@admin group="Shop", title="Add a tea", kind="action", order=4] [@permission "teas.edit"]
let add_tea ~name ~(cents : int) () =
  Validate.need [ ("name", Validate.required name); ("cents", Validate.between 1 100_000 cents) ];
  Admin.done_ (Printf.sprintf "%s is number %d" name (Teas.add name cents))

[@admin group="Help", title="How to"] [@role "admin"]
let help () = Admin.text "Ask Ann."
```

- The parameters of the function are the fields above it.
- `kind="action"` runs only when its button is pressed; another page can't start it.
- Each needs `[@permission]` or `[@role]`, in development too. Who passes none of them gets 404, and a guest goes to the sign-in page.

The fields are single lines. For more than that, write a page of your own.
