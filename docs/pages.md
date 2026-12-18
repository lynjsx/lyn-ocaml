# Pages and addresses

A page is a component with `[@route]`. It may stand in any `.lyno` file of `ui/`.

```ocaml
(* ui/pages/about.lyno *)
[@route "GET", "/about"]
let About () =
  Page.title "About us";
  Page.description "Who we are";
  <section><h1>About us</h1><p>Open since 1999.</p></section>
```

## Values from the address

```ocaml
(* ui/pages/archive.lyno *)
[@route "GET", "/archive/:year"]
let Archive ~(year : int) ?(page = 1) ?word () =
  if year < 1999 then Page.not_found ();
  Page.title (Printf.sprintf "%d" year);
  <section>
    <h1>{year}, page {page}</h1>
    {match word with Some w -> <p>Only {w}</p> | None -> <p>Everything</p>}
    <a href={Printf.sprintf "/archive/%d?page=%d" year (page + 1)}>Next</a>
  </section>
```

`:year` gives `~year`. An optional value comes from the query: `/archive/2024?page=2&word=tea`.
They are `string`, `int`, `float` or `bool`. `/archive/abc` isn't a year, so it is a 404.

`/teas/new` comes before `/teas/:id`.

## Layouts

`Layout` in `ui/pages/layout.lyno` goes around all pages of its folder and the folders in it:

```ocaml
(* ui/pages/layout.lyno *)
let Layout ~children () =
  <div class="site">
    <nav><a href="/">Home</a> <a href="/about">About</a></nav>
    <main>{children}</main>
  </div>
```

A link changes only the page inside. The layout stays, with its state. The link to the open page gets
`aria-current="page"`:

```css
nav a[aria-current="page"] { font-weight: bold; }
```

`<a href="/report.pdf" data-reload>` lets the browser load an address itself: for downloads.

## Not found

```ocaml
(* ui/pages/not_found.lyno *)
let NotFound () =
  Page.title "Not found";
  <section><h1>Nothing here</h1><p>There is no page at {Request.path ()}.</p></section>
```

`Page.not_found ()` shows it too, with status 404.

## Going elsewhere

```ocaml
(* ui/pages/old.lyno *)
[@route "GET", "/old"]
let Old () =
  Page.redirect "/about";
  <p>We moved</p>

[@route "GET", "/closed"]
let Closed () =
  Page.status 503;
  Page.meta "robots" "noindex";
  <p>Back on Monday</p>
```

`Page.redirect` stays on this site.

## Who may open it

```ocaml
(* ui/pages/orders.lyno *)
[@route "GET", "/orders"] [@permission "orders.see"]
let Orders () = <h1>Orders</h1>
```

A guest goes to `login` of `lyn.json`, with `?next=/orders`. Who may not see it gets 403.
[Signing in and permissions](auth.md) has the other guards.

## Code for the browser

A page without state and events sends no code of its own. With `"navigation": "full"` in `lyn.json` the built app sends no
JavaScript at all with such a page.
