let () = Test.case "products are found by name and note" (fun () ->
  Test.same (List.map (fun (p : Catalog.product) -> p.sku) (Catalog.search ~sort:"price" "TEA")) [ "black-tea"; "green-tea"; "teapot" ])

let () = Test.case "delivery is free from five items" (fun () ->
  Test.same_text (Ui.Components.Delivery_quote.quote_delivery 5) "Free delivery in 2 days";
  Test.same_text (Test.refused (fun () -> Ui.Components.Delivery_quote.quote_delivery 0)) "Between 1 and 100 items")

let () = Test.case "an old address leads to the new one" (fun () ->
  Test.same (Test.get "/products/tea").status 303;
  Test.same (Test.get "/products/nothing").status 404)
