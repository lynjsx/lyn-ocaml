// Studio's CRUD generator: every kind of field, the two layouts, signed-in only, fields from a table that is there,
// names it can't use; what it writes compiles, and its server functions list, save and delete rows.
import fs from 'node:fs';
import path from 'node:path';
import { app, ask, check, done, freePort, rpc, run, same, serve } from './lib.mjs';

const dir = app('crud', {
  'ui/pages/index.lyno': '[@route "GET", "/"]\nlet Index () = <p>crud</p>\n',
  'accounts.ml': 'let () = Auth.users (fun id -> if id = "1" then Some (Auth.user ~id ~name:"ann" ~role:"clerk" ()) else None)\n',
  'database/migrations/001_things.sql': 'CREATE TABLE things (id INTEGER PRIMARY KEY, title TEXT, qty INTEGER, price REAL, cost NUMERIC, done BOOLEAN, due DATE, email TEXT, "Bad Name" TEXT);\n\n-- down\nDROP TABLE things;\n',
}, { name: 'crud' });
const S = { 'X-Lyn-Studio': '1', 'Content-Type': 'application/json' };
const s = await serve(dir, await freePort(), { env: { LYN_ENV: '' } });
const crud = body => ask(s, '/_lyn/studio/api/ui/crud', { method: 'POST', headers: S, body: JSON.stringify(body) });
try {
  const notYet = await ask(s, '/_lyn/studio/api/migrations/run', { method: 'POST', headers: S, body: '{}' });
  same([notYet.status, notYet.json.error], [400, 'Database is not connected'], 'no database yet: nothing to run them on');
  same(fs.existsSync(path.join(dir, 'database/app.sqlite')), false, 'and asking made none');
  const posts = await crud({ model: 'BlogPost', fields: 'title:string, body:text, views:int, rating:float, live:bool, published:date, contact:email, type:string, end, id:int' });
  same(posts.json, { ok: true, path: 'ui/pages/blog_posts.lyno', component: 'Ui.Pages.Blog_posts.BlogPostsPage', table: 'blog_posts', route: '/blog_posts', mode: 'Paginated DataTable' }, 'every kind of field, and OCaml\'s own words as names');
  const cats = await crud({ model: 'city', virtual: true, auth: true });
  same([cats.json.table, cats.json.mode, cats.json.component], ['cities', 'VirtualList', 'Ui.Pages.Cities.CitiesPage'], 'a list of what is in view, for who is signed in, with a name field');
  check(/\[@route "GET", "\/cities"\] \[@auth\]/.test(fs.readFileSync(path.join(dir, 'ui/pages/cities.lyno'), 'utf8')), 'its page asks who is there');
  for (const [model, table] of [['Day', 'days'], ['Address', 'address'], ['order-item', 'order_items'], ['Big Box', 'big_boxs']]) same((await crud({ model, force: true })).json.table, table, `${model} is the table ${table}`);

  for (const [body, re] of [
    [{}, /required/], [{ model: '  ' }, /required/], [{ model: '9lives' }, /isn't a name for a table/], [{ model: '_' }, /isn't a name for a table/],
    [{ model: 'Pot', fields: 'Title:string' }, /isn't a field name/], [{ model: 'Pot', fields: 'size:money' }, /isn't a type/], [{ model: 'Pot', fields: 'a, a:int' }, /twice/],
    [{ model: 'Pot', fields: '_:int' }, /isn't a field name/], [{ model: 'BlogPost' }, /is there already/],
  ]) {
    const r = await crud(body);
    check(r.status >= 400 && re.test(r.json.error), `refused: ${JSON.stringify(body)}`, r.json);
  }
  fs.symlinkSync(path.join(dir, 'ui/pages/index.lyno'), path.join(dir, 'ui/pages/links.lyno'));
  check(/symbolic link/.test((await crud({ model: 'link', force: true })).json.error), 'not through a link');
  fs.rmSync(path.join(dir, 'ui/pages/links.lyno'));
  fs.rmSync(path.join(dir, 'ui/pages/big_boxs.lyno'));

  // what it wrote compiles, and works
  // lyno check, twice at once, while lyno serve puts the program together again in the same .lyn-cache/build
  const checked = await Promise.all([run(['check', dir]), run(['check', dir])]);
  same(checked.map(c => c.out.trim()), ['No mistakes', 'No mistakes'], 'the pages it wrote compile, with other builds of the folder going on', checked.map(c => c.out));
  const page = async p => { for (let i = 0; i < 1200; i++) { const r = await ask(s, p, { headers: { Accept: 'text/html' } }).catch(() => null); if (r?.status === 200 && r.text.includes('<table') ) return r; await new Promise(t => setTimeout(t, 100)); } return ask(s, p); };
  same((await page('/blog_posts')).status, 200, 'a page');
  // the page's program opened the database, and the migrations ran then
  const tables = (await ask(s, '/_lyn/studio/api/db/tables')).json;
  check(tables.connected && ['things', 'blog_posts'].every(t => tables.tables.some(x => x.name === t)), 'its table and the migration\'s are there', tables);
  const again = await ask(s, '/_lyn/studio/api/migrations/run', { method: 'POST', headers: S, body: '{}' });
  same([again.status, again.json.applied, again.json.migrations.find(m => m.migration === '001_things.sql')?.status], [200, [], 'ran'], 'nothing left to run', again.json);
  same((await crud({ model: 'things' })).json.table, 'things', 'the fields of a table that is there');
  const things = fs.readFileSync(path.join(dir, 'ui/pages/things.lyno'), 'utf8');
  check(things.includes('type thing = { id : int; title : string; qty : int; price : float; cost : float; done_ : bool; due : string; email : string }') && !things.includes('Bad Name'), 'by their SQL types; a column that isn\'t a name is left out', things.slice(0, 900));
  const M = 'Ui.Pages.Blog_posts.';
  const form = { title: 'Hello', body: 'Long text', views: '7', rating: '4.5', live: '1', published: '2026-12-22', contact: 'ann@example.com', type: 'note', end: 'x' };
  const asList = o => Object.entries(o);
  const saved = await rpc(s, M + 'save_blog_post', [0, asList(form)]);
  same([saved.status, saved.json.result], [200, 1], 'a row is made', saved.json);
  const bad = await rpc(s, M + 'save_blog_post', [0, asList({ ...form, title: '', views: 'many', rating: 'x', contact: 'nope', published: 'someday' })]);
  same(bad.status, 422, 'what isn\'t right is refused', bad.json);
  const listed = await rpc(s, M + 'list_blog_posts', ['Hel', 'views', 'DESC', 1, 15]);
  same([listed.status, listed.json.result?.blog_posts_total], [200, 1], 'and found', listed.json);
  const row = listed.json.result.blog_posts_rows[0];
  same((await rpc(s, M + 'list_blog_posts', ['', 'nope; DROP TABLE blog_posts', 'sideways', -3, 100000])).status, 200, 'a sort and a page that aren\'t ones are the defaults');
  same((await rpc(s, M + 'delete_blog_post', [row.id])).status, 200, 'and deleted');
  same((await rpc(s, M + 'delete_blog_post', [row.id])).status, 422, 'not twice');
  same((await rpc(s, 'Ui.Pages.Cities.list_cities', ['', 'name', 'ASC', 1, 1000])).status, 401, 'the signed-in-only list');
  same((await page('/things')).status, 200, 'the page of a table that was there');
} finally { await s.stop(); }
done('crud');
