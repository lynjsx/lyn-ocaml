// An app with a bit of everything, asked over HTTP and used in a browser: its own OCaml runs on the server.
import { app, serve, ask, rpc, chrome, check, same, done, sleep, freePort } from './lib.mjs';
import fs from 'node:fs';
import path from 'node:path';

const dir = app('everything', {
  'lib/money.ml': `type t = { cents : int; currency : string }
let show m = Printf.sprintf "%d.%02d %s" (m.cents / 100) (m.cents mod 100) m.currency
let times n m = { m with cents = n * m.cents }
`,
  'shop/stock.ml': `type size = S | M | Custom of int
type item = { id : int; name : string; price : Lib.Money.t; size : size; note : string option }
let () = Sql.migrate [ ("001", "CREATE TABLE items (id INTEGER PRIMARY KEY, name TEXT NOT NULL, cents INTEGER NOT NULL, note TEXT)"); ("002", "CREATE TABLE log (line TEXT NOT NULL)") ]
let () = Sql.seed "items" (fun () ->
  List.iter (fun (n, c) -> ignore (Sql.insert "INSERT INTO items (name, cents) VALUES (?, ?)" [ \`Text n; \`Int c ])) [ ("Cup", 450); ("Plate", 1299); ("Bowl", 80) ])
let item r = { id = Sql.int r "id"; name = Sql.text r "name"; price = { Lib.Money.cents = Sql.int r "cents"; currency = "EUR" }; size = (if Sql.int r "id" = 2 then Custom 7 else M); note = Sql.opt Sql.text r "note" }
let all () = Sql.all "SELECT * FROM items ORDER BY id" [] item
let find id = Sql.one "SELECT * FROM items WHERE id = ?" [ \`Int id ] item
let log s = Sql.run "INSERT INTO log (line) VALUES (?)" [ \`Text s ]
let lines () = Sql.all "SELECT line FROM log ORDER BY rowid" [] (fun r -> Sql.text r "line")
`,
  'ui/parts/card.lyno': `let Card ~title ?(tone = "plain") ~children () =
  <section class={"card " ^ tone}><h2>{title}</h2>{children}</section>
`,
  'ui/parts/counter.lyno': `(* an island inside another page, with its own state *)
let Counter ?(from = 0) ~label () =
  let n = state from in
  <div class="counter"><button onClick={fun _ -> incr n}>{label}</button><output>{n}</output>{if !n > from + 1 then <em>many</em>}</div>
`,
  'ui/parts/row.lyno': `open Shop.Stock
(* made by the browser: it's given a function *)
let Row ~item ~chosen ~onPick () =
  let open_ = state false in
  <li class={if chosen then "chosen" else ""}>
    <button class="pick" onClick={fun _ -> onPick item.id}>{item.name}</button>
    <button class="more" onClick={fun _ -> open_ := not !open_}>more</button>
    {if !open_ then <small>{Lib.Money.show item.price} {match item.size with S -> "small" | M -> "middle" | Custom n -> Printf.sprintf "%d cm" n}</small>}
  </li>
`,
  'ui/pages/layout.lyno': `let Layout ~children () = <div id="layout"><nav><a href="/">Home</a> <a href="/items/2">Two</a></nav>{children}</div>
`,
  'ui/pages/items/layout.lyno': `let Layout ~children () = <div id="inner">{children}</div>
`,
  'ui/pages/not_found.lyno': `let NotFound () = Page.title "Lost"; <p id="lost">Nothing here</p>
`,
  'ui/pages/items/show.lyno': `open Shop
[@route "GET", "/items/:id"]
let Show ~id ?(tab = "info") () =
  match Stock.find id with
  | None -> Page.not_found ()
  | Some item ->
    Page.title item.name;
    Page.description ("All about " ^ item.name);
    <article><h1>{item.name}</h1><p id="tab">{tab}</p></article>

[@route "GET", "/items/new"]
let Make () = <h1>A new one</h1>
`,
  'ui/pages/index.lyno': `open Shop

[@server] [@public]
let total ids : Lib.Money.t =
  List.fold_left (fun m (i : Stock.item) -> if List.mem i.id ids then { m with Lib.Money.cents = m.Lib.Money.cents + i.price.cents } else m) { cents = 0; currency = "EUR" } (Stock.all ())

[@server] [@public]
let search ?(limit = 10) ~words () =
  if words = "boom" then failwith "a secret detail";
  if words = "no" then refuse "Not that word";
  List.filteri (fun i _ -> i < limit) (List.filter (fun (i : Stock.item) -> String.starts_with ~prefix:(String.lowercase_ascii words) (String.lowercase_ascii i.name)) (Stock.all ()))

[@job tries=2] 
let send_bill (item : Stock.item) n = Stock.log (Printf.sprintf "bill %s x%d" item.name n)

[@server] [@public]
let order id n =
  match Stock.find id with
  | None -> refuse "There is no such item"
  | Some item -> Queue.push (send_bill_job item n); Live.send "orders"; List.length (Stock.lines ())

[@server] [@public]
let lines () = Stock.lines ()

[@schedule "0 3 * * *"]
let nightly () = Stock.log "night"

[@endpoint "GET", "/api/items/:id"]
let api ~id () = match Stock.find id with Some i -> Response.json (Json.Obj [ ("name", Str i.name) ]) | None -> Page.not_found ()

[@endpoint "POST", "/api/echo"]
let echo () = Response.text (String.uppercase_ascii (Request.current ()).body)

(* not called by browser code: nobody can ask for it *)
[@server] [@public]
let hidden () = "hidden"

[@route "GET", "/"]
let Index () =
  let items = Stock.all () in
  let chosen = state [] in
  let words = state "" in
  let error = state "" in
  let sum = state "" in
  let found = call (fun () -> search ~words:!words ()) in
  let log = live "orders" (lines ()) in
  let theme = context "theme" "light" in
  let pick id =
    chosen := if List.mem id !chosen then List.filter (( <> ) id) !chosen else id :: !chosen;
    sum := Lib.Money.show (total !chosen)
  in
  let count = List.length !chosen in
  Page.title (Printf.sprintf "%d chosen" count);
  <main>
    <Card title="Static"><p>first</p></Card>
    <Card title={Printf.sprintf "Chosen %d" count} tone="big"><b id="sum">{sum}</b></Card>
    <Counter label="one" />
    <Counter label="two" from={5} />
    <ul id="rows">{List.map (fun (item : Stock.item) -> <Row key={item.id} item={item} chosen={List.mem item.id !chosen} onPick={pick} />) items}</ul>
    <input id="words" value={words} onInput={fun e -> words := Event.value e; found.run ()} />
    <p id="found">{if found.loading then "..." else match found.error, found.data with Some e, _ -> "error: " ^ e | _, Some l -> String.concat "," (List.map (fun (i : Stock.item) -> i.name) l) | _ -> "nothing"}</p>
    <button id="order" onClick={fun _ -> try ignore (order 1 (List.length !chosen)); error := "ok" with Refused m -> error := m}>order</button>
    <button id="wrong" onClick={fun _ -> try ignore (order 99 1) with Refused m -> error := m}>wrong</button>
    <p id="error">{error}</p>
    <ol id="log">{List.map (fun l -> <li>{l}</li>) !log}</ol>
    <button id="theme" onClick={fun _ -> theme := if !theme = "light" then "dark" else "light"}>{theme}</button>
  </main>
`,
  'ui/pages/careful.lyno': `[@server] [@public]
let take n = ignore (Sql.insert "INSERT INTO log (line) VALUES (?)" [ \`Text (Printf.sprintf "took %d" n) ]); n
let again () = take 3

[@route "GET", "/careful"]
let Careful () =
  let said = state "" in
  let a _ = said := (match take 0 with 0 -> "none" | n -> Printf.sprintf "%d" n) in
  let b _ = if take 1 = 1 then said := "one" in
  let c _ = if again () = 3 then said := "three" else said := "other" in
  let d _ = match Browser.confirm "Sure?" with true -> said := "sure" | false -> said := "not sure" in
  <div id="careful"><button id="a" onClick={a}>a</button><button id="b" onClick={b}>b</button><button id="c" onClick={c}>c</button><button id="d" onClick={d}>d</button><output>{said}</output></div>
`,
  'ui/pages/panels.lyno': `open Shop
[@admin group="Shop", title="Stock"] [@permission "stock.see"]
let stock ?(least = 0) () = Admin.table [ "Name"; "Cents" ] (List.filter_map (fun (i : Stock.item) -> if i.price.cents >= least then Some [ i.name; string_of_int i.price.cents ] else None) (Stock.all ()))
`,
}, { roles: { boss: ['*'], clerk: ['stock.see'] } });
fs.rmSync(path.join(dir, 'data'), { recursive: true, force: true });
const s = await serve(dir, await freePort(), { env: { LYN_ENV: 'development' } });
const home = await ask(s, '/', { headers: { Accept: 'text/html' } });
if (!check(home.status === 200 && home.text.includes('id="rows"'), 'the page is there', home.text.slice(0, 4000))) { await s.stop(); done('app'); process.exit(); }

// ---- over HTTP ----
const html = { headers: { Accept: 'text/html' } };
const two = await ask(s, '/items/2?tab=more', html);
check(/<title>Plate<\/title>/.test(two.text) && /<h1>Plate<\/h1><p id="tab">more<\/p>/.test(two.text), 'a page with a value from its address', two.text);
check(two.text.indexOf('id="layout"') < two.text.indexOf('id="inner"') && two.text.includes('id="inner"'), 'it is in both layouts, the outer one first');
check(two.text.includes('content="All about Plate"'), 'its description');
check((await ask(s, '/items/new', html)).text.includes('A new one'), 'a fixed address comes before one with a value');
for (const u of ['/items/77', '/items/x', '/items/2x', '/nowhere']) { const r = await ask(s, u, html); same([r.status, r.text.includes('id="lost"')], [404, true], `${u} is the app's own 404`); }
same((await ask(s, '/api/items/1')).json, { name: 'Cup' }, 'an endpoint');
same((await rpc(s, 'Ui.Pages.Index.search', [null, 'boom', null], '', { 'X-Forwarded-For': '192.0.2.7' })).json, { ok: false, error: 'Something went wrong' }, 'what an exception said isn\'t for a visitor from elsewhere');
same((await ask(s, '/api/items/44')).status, 404, 'an endpoint says not found');
same((await ask(s, '/api/echo', { method: 'POST', body: 'abc' })).text, 'ABC', 'an endpoint reads the body');
same((await ask(s, '/api/echo', { method: 'DELETE' })).status, 405, 'another method is refused');
same((await rpc(s, 'Ui.Pages.Index.total', [[1, 2]])).json?.result, { cents: 1749, currency: 'EUR' }, 'a function over HTTP gives a record');
same((await rpc(s, 'Ui.Pages.Index.search', [null, 'b', null])).json?.result?.length, 1, 'labels and optional values travel in order');
for (const f of ['hidden', 'send_bill', 'nightly', 'api', 'nope']) same((await rpc(s, `Ui.Pages.Index.${f}`, [])).status, 404, `${f} isn't to be called`);

// ---- in the browser ----
const took = async () => (await rpc(s, 'Ui.Pages.Index.lines', [null])).json.result.filter(l => l.startsWith('took'));
await ask(s, '/careful', html);
same(await took(), [], "making a page doesn't do what its handlers do");

const c = await chrome(await freePort());
if (c) {
  const p = await c.page(), other = await c.page();
  await other.go(`${s.base}/`);
  await p.go(`${s.base}/`);
  const text = q => p.js(`document.querySelector(${JSON.stringify(q)})?.textContent`);
  const click = q => p.js(`document.querySelector(${JSON.stringify(q)}).click()`);
  await p.until(`document.querySelector('#found').textContent === 'Cup,Plate,Bowl'`, 'a call starts by itself');
  same(await p.js(`document.title`), '0 chosen', 'the first title');
  await click('#rows li:nth-child(2) .pick');
  await p.until(`document.querySelector('#sum').textContent === '12.99 EUR'`, 'the sum');
  same([await p.js(`document.title`), await text('.card.big h2'), await p.js(`document.querySelector('#rows li:nth-child(2)').className`)], ['1 chosen', 'Chosen 1', 'chosen'], 'title, component and class follow state');
  await click('#rows li:nth-child(2) .more'); await click('#rows li:nth-child(1) .more');
  same([await text('#rows li:nth-child(1) small'), await text('#rows li:nth-child(2) small')], ['4.50 EUR middle', '12.99 EUR 7 cm'], 'a row has state of its own; an app type with its values is right there');
  await click('#rows li:nth-child(1) .pick');
  await p.until(`document.querySelector('#sum').textContent === '17.49 EUR'`);
  same(await text('#rows li:nth-child(2) small'), '12.99 EUR 7 cm', 'it keeps it when the list is made again');
  await click('.counter:nth-of-type(1) button'); await click('.counter:nth-of-type(1) button'); await click('.counter:nth-of-type(2) button');
  same(await p.js(`Array.from(document.querySelectorAll('.counter output')).map(x => x.textContent)`), ['2', '6'], 'two of one component each count for themselves');
  same(await p.js(`Array.from(document.querySelectorAll('.counter em')).length`), 1, 'an if in one of them');
  const type = t => p.js(`(() => { const i = document.querySelector('#words'); i.value = ${JSON.stringify(t)}; i.dispatchEvent(new Event('input', { bubbles: true })); })()`);
  await type('cu'); await p.until(`document.querySelector('#found').textContent === 'Cup'`, 'run makes the call again');
  await type('no'); await p.until(`document.querySelector('#found').textContent === 'error: Not that word'`, 'a refusal is shown');
  await type('boom'); await p.until(`document.querySelector('#found').textContent.startsWith('error: ') && !document.querySelector('#found').textContent.includes('Not that')`, 'an exception is shown as an error');
  same(await text('#found'), 'error: a secret detail (ui/pages/index.lyno:9)', 'with what it said, for the developer');
  await click('#wrong'); await p.until(`document.querySelector('#error').textContent === 'There is no such item'`, 'Refused is caught in a handler');
  await click('#theme'); same(await text('#theme'), 'dark', 'context');
  // The link comes before the first order: a live value asks again after one, and an answer that arrives when the page has
  // changed still writes the title of the page that is gone (runtime/lyn.js, the same in every port)
  same(await p.js(`(async () => { document.querySelector('nav a[href="/items/2"]').click(); for (let i = 0; i < 100 && !(document.querySelector('article') && document.title === 'Plate'); i++) await new Promise(r => setTimeout(r, 20)); return [document.title, !!document.querySelector('#layout'), document.querySelector('h1')?.textContent]; })()`), ['Plate', true, 'Plate'], 'a link changes the page');
  await p.js(`history.back()`);
  await p.until(`!!document.querySelector('#rows')`, 'and back');
  await click('#rows li:nth-child(3) .pick');
  await p.until(`document.title === '1 chosen'`, 'the page works again after that');
  await click('#rows li:nth-child(1) .pick'); await p.until(`document.title === '2 chosen'`);
  await click('#order'); await p.until(`document.querySelector('#error').textContent === 'ok'`, 'an order');
  await p.until(`document.querySelector('#log').textContent.includes('')`);
  for (let i = 0; i < 100 && !(await rpc(s, 'Ui.Pages.Index.lines', [null])).json?.result?.length; i++) await sleep(50);
  same((await rpc(s, 'Ui.Pages.Index.lines', [null])).json?.result, ['bill Cup x2'], 'the job ran with its values');
  await click('#order');
  await other.until(`document.querySelector('#log').textContent.includes('bill Cup x2')`, 'another visitor sees it live');
  same(p.errors.filter(e => !/Not that word|There is no such item|500|422|a secret detail/.test(e)), [], 'no errors in the browser');
  const q = await c.page();
  await q.go(`${s.base}/careful`);
  await q.js(`window.confirm = () => true`);
  for (const [id, text] of [['a', 'none'], ['b', 'one'], ['c', 'three'], ['d', 'sure']]) { await q.js(`document.querySelector('#${id}').click()`); await q.until(`document.querySelector('#careful output').textContent === '${text}'`, `a condition that asks: ${id}`); }
  same(await took(), ['took 0', 'took 1', 'took 3'], 'each was asked once');
  await c.close();
}
await s.stop();
done('app');
