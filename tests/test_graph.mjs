// Studio's component graph: lyno graph, and /_lyn/studio/components with /_lyn/studio/api/graph. node tests/test_graph.mjs
import fs from 'node:fs';
import path from 'node:path';
import { ROOT, TMP, app, ask, check, done, run, same, serve, freePort } from './lib.mjs';

const files = {
  'ui/components/panel.lyno': `let Card ~title () = <li>{title}</li>

let Panel ~(title : string) ?(level = 1) ?note ~children () =
  <section class={Printf.sprintf "level-%d" level}>
    <h2>{title}</h2>
    {match note with Some n -> <p>{n}</p> | None -> <p>No note</p>}
    {children}
  </section>
`,
  'ui/components/cart.lyno': `let cart_empty : (string * int) list = []

let AddToCart ~sku () =
  let cart = context "cart" cart_empty in
  <button onClick={fun _ -> cart := (sku, 1) :: !cart}>Add {sku}</button>

let CartCount () =
  let cart = context "cart" cart_empty in
  <span>Cart: {List.length !cart}</span>
`,
  'ui/pages/layout.lyno': `let Layout ~children () =
  <div><header><CartCount /></header>{children}</div>
`,
  'ui/pages/index.lyno': `[@route "GET", "/"]
let Index () =
  let teas = [ "Assam"; "Sencha" ] in
  <main>
    <Panel title="Teas" level={2}>
      <ul>{List.map (fun t -> <Card key={t} title={t} />) teas}</ul>
    </Panel>
    <AddToCart sku="assam" />
  </main>
`,
};
const dir = app('graph', { ...files, 'ui/broken.lyno': 'let Broken () =\n  <div>\n' });
const LYNO_GRAPH = async d => { const r = await run(['graph', d]); check(r.code === 0, 'lyno graph ends well', r.out); return JSON.parse(r.out); };

// ---- lyno graph ----
const g = await LYNO_GRAPH(dir);
const by = Object.fromEntries(g.components.map(c => [c.id, c]));
same(g.components.map(c => c.id), ['Ui.Components.Cart.AddToCart', 'Ui.Components.Cart.CartCount', 'Ui.Components.Panel.Card', 'Ui.Components.Panel.Panel', 'Ui.Pages.Index.Index', 'Ui.Pages.Layout.Layout'],
  'every component, by file and line, and the broken file leaves the others drawn');
same(g.problems.length, 1, 'the file that can\'t be read is a problem', g.problems);
same([g.problems[0]?.file, typeof g.problems[0]?.line, typeof g.problems[0]?.message], ['ui/broken.lyno', 'number', 'string'], 'with its file, line and message');
same(by['Ui.Components.Panel.Panel'].props, [
  { name: 'title', type: 'string', required: true, default: null },
  { name: 'level', type: '', required: false, default: '1' },
  { name: 'note', type: '', required: false, default: null },
  { name: 'children', type: '', required: true, default: null },
], 'props in their order, with the type and the default as written');
same([by['Ui.Components.Panel.Panel'].name, by['Ui.Components.Panel.Panel'].file, by['Ui.Components.Panel.Panel'].line, by['Ui.Components.Panel.Panel'].kind], ['Panel', 'ui/components/panel.lyno', 3, 'component'], 'name, file, line and kind');
const index = by['Ui.Pages.Index.Index'];
same([index.kind, index.route, index.layouts, index.line], ['page', '/', ['Ui.Pages.Layout.Layout'], 2], 'a page has its address and its layouts, and its line is the name\'s, after [@route]');
same(index.renders, [
  { component: 'Ui.Components.Panel.Panel', tag: 'Panel', props: ['title', 'level', 'children'], line: 5 },
  { component: 'Ui.Components.Panel.Card', tag: 'Card', props: ['title'], line: 6 },
  { component: 'Ui.Components.Cart.AddToCart', tag: 'AddToCart', props: ['sku'], line: 8 },
], 'what it renders, a tag in a List.map too, with the props it gives (key is Lyn\'s)');
same([by['Ui.Pages.Layout.Layout'].kind, by['Ui.Pages.Layout.Layout'].renders.map(r => r.component)], ['layout', ['Ui.Components.Cart.CartCount']], 'the layout');
same(by['Ui.Components.Cart.AddToCart'].contexts, [{ id: 'client:cart', key: 'cart', kind: 'client', access: 'write', variable: 'cart' }], 'a handler that changes a context writes it');
same(by['Ui.Components.Cart.CartCount'].contexts, [{ id: 'client:cart', key: 'cart', kind: 'client', access: 'read', variable: 'cart' }], 'and one that only shows it reads it');
same(g.contexts, [{ id: 'client:cart', key: 'cart', kind: 'client', default: 'cart_empty', readers: ['Ui.Components.Cart.AddToCart', 'Ui.Components.Cart.CartCount'], writers: ['Ui.Components.Cart.AddToCart'] }], 'the contexts, with who reads and who writes');

// ---- Studio ----
fs.rmSync(path.join(dir, 'ui/broken.lyno'));
const s = await serve(dir, await freePort(), { env: { LYN_ENV: 'development' } });
try {
  const page = await ask(s, '/_lyn/studio', { headers: { Accept: 'text/html' } });
  same(page.status, 200, 'Studio answers');
  const view = fs.readFileSync(path.join(ROOT, 'lib/ui/studio-graph.js'), 'utf8');
  check(page.text.includes(view) && !page.text.includes('__STUDIO_GRAPH_JS__'), 'with the graph view in its page, as lib/ui/studio-graph.js has it');
  fs.writeFileSync(path.join(TMP, 'studio-graph.js'), view);
  same((await run(['--check', path.join(TMP, 'studio-graph.js')], { bin: process.execPath })).code, 0, 'the view is JavaScript');
  const api = await ask(s, '/_lyn/studio/api/graph');
  same([api.status, /json/.test(api.headers['content-type'])], [200, true], 'the graph answers as JSON');
  same(api.json, { ...g, problems: [] }, 'the same graph as lyno graph');
  same((await ask(s, '/_lyn/studio/api/graph', { headers: { 'X-Forwarded-For': '1.2.3.4' } })).status, 403, 'not through a proxy, like the rest of Studio');
  fs.writeFileSync(path.join(dir, 'ui/components/badge.lyno'), 'let Badge ~label () = <b>{label}</b>\n');
  let seen = false;
  for (let i = 0; i < 300 && !seen; i++) { seen = (await ask(s, '/_lyn/studio/api/graph')).json?.components?.some(c => c.id === 'Ui.Components.Badge.Badge'); if (!seen) await new Promise(r => setTimeout(r, 50)); }
  check(seen, 'a new component is in the graph after the next build');
} finally {
  await s.stop();
}
done('graph');
