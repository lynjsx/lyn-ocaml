(* What the shop sells. Prices are in cents. *)
type product = { sku : string; name : string; price : int; note : string }

let all =
  [ { sku = "green-tea"; name = "Green tea"; price = 450; note = "Sencha, 100g tin." };
    { sku = "black-tea"; name = "Black tea"; price = 390; note = "Assam, 100g tin." };
    { sku = "mug"; name = "Stoneware mug"; price = 1200; note = "Dishwasher-safe, 300ml." };
    { sku = "teapot"; name = "Teapot"; price = 3400; note = "Cast iron, 600ml, with strainer." } ]

let find sku = List.find_opt (fun p -> p.sku = sku) all
let usd cents = Printf.sprintf "$%d.%02d" (cents / 100) (cents mod 100)

let search ~sort q =
  let q = String.lowercase_ascii (String.trim q) in
  let fits p = contains (String.lowercase_ascii (p.name ^ " " ^ p.note ^ " " ^ p.sku)) q in
  let by a b = if sort = "price" then compare a.price b.price else compare a.name b.name in
  List.sort by (List.filter fits all)
