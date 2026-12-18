# State that components share

`context "name" first` is state that all components on the page have together. It stays when a link changes the page.

```ocaml
(* ui/components/cart.lyno *)
let cart_empty : (string * int) list = []

let AddToCart ~sku () =
  let cart = context "cart" cart_empty in
  let mine = Option.value ~default:0 (List.assoc_opt sku !cart) in
  <button onClick={fun _ -> cart := (sku, mine + 1) :: List.remove_assoc sku !cart}>Add {sku} ({mine})</button>

let CartCount () =
  let cart = context "cart" cart_empty in
  <span class="cart">Cart: {List.fold_left (fun n (_, k) -> n + k) 0 !cart}</span>
```

```ocaml
(* ui/pages/cart.lyno *)
[@route "GET", "/cart"]
let CartPage () = <div><CartCount /><AddToCart sku="assam" /><AddToCart sku="sencha" /></div>
```

- The name says which state it is. The type and the first value have to be the same everywhere.
- It lives in the page: a reload starts again. Keep something longer with `Browser.storage_set`, or on the server.

## Kept in the browser

```ocaml
(* ui/components/theme.lyno *)
let Theme () =
  let theme = context "theme" "light" in
  let choose t = theme := t; Browser.storage_set "theme" t in
  <p>
    <button onClick={fun _ -> choose (if !theme = "light" then "dark" else "light")}>{theme}</button>
    <button onClick={fun _ -> theme := Option.value ~default:"light" (Browser.storage_get "theme")}>As last time</button>
  </p>
```

State in an address, so that it can be shared, is a [value of the page](pages.md): `Browser.navigate "/teas?word=green"`.
