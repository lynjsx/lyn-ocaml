// Studio's CRUD generator: every kind of field, the two layouts, signed-in only, fields from a table that is there,
// names it can't use; what it writes compiles, and its server functions list, save and delete rows.
import fs from 'node:fs';
import path from 'node:path';
import { app, ask, check, done, freePort, rpc, run, same, serve } from './lib.mjs';

const dir = app('crud', {
  'ui/pages/index.lyno': '[@route "GET", "/"]\nlet Index () = <p>crud</p>\n',
  'accounts.ml': 'let () = Auth.users (fun id -> if id = "1" then Some (Auth.user ~id ~name:"ann" ~role:"clerk" ()) else None)\n',
  // a table with the name of a word of SQL, numbers past those of a browser and of OCaml, texts with spaces around them,
  // a trigger that leaves rows out, and ids that a browser would round
  'database/migrations/002_order.sql': `CREATE TABLE "order" (id INTEGER PRIMARY KEY, name TEXT NOT NULL, stamp INTEGER, serial BIGINT);
INSERT INTO "order" VALUES (1, '  two spaces', 9007199254740993, 9223372036854775807), (2, 'b', -9007199254740993, 5), (3, 'c', 10, NULL);
CREATE TRIGGER no_ghosts BEFORE INSERT ON "order" WHEN NEW.name = 'ghost' BEGIN SELECT RAISE(IGNORE); END;
CREATE TABLE far_ids (id INTEGER PRIMARY KEY, name TEXT);
INSERT INTO far_ids VALUES (9007199254740993, 'a');`,
  'database/migrations/001_things.sql': `CREATE TABLE things (id INTEGER PRIMARY KEY, title TEXT, qty INTEGER, price REAL, cost NUMERIC, done BOOLEAN, due DATE, email TEXT, "Bad Name" TEXT);\nINSERT INTO things (title) VALUES (NULL);\nINSERT INTO things VALUES (2, 'Tab le', 7, 12345678901.55, 0.1, 0, '2026-12-24', NULL, NULL);\nCREATE TABLE odd (id INTEGER PRIMARY KEY, name TEXT NOT NULL, note TEXT NOT NULL DEFAULT \'\', code STRING, at DATETIME);\nINSERT INTO odd VALUES (1, 'one', '', '+63917', 5);\nCREATE TABLE users (id INTEGER PRIMARY KEY, name TEXT NOT NULL, email TEXT, password_hash TEXT NOT NULL, api_token TEXT);\nINSERT INTO users VALUES (1, 'Ann', 'ann@example.com', 'HASH-of-ann', 'TOKEN-of-ann');\nCREATE TABLE members (id INTEGER PRIMARY KEY, name TEXT NOT NULL, password_hash TEXT NOT NULL DEFAULT \'HASH-first\', role TEXT NOT NULL DEFAULT \'ROLE-member\', is_admin INTEGER NOT NULL DEFAULT 0, permissions TEXT NOT NULL DEFAULT \'PERM-none\');\nINSERT INTO members VALUES (1, \'Ann\', \'HASH-of-ann\', \'ROLE-boss\', 1, \'PERM-all\');\nCREATE TABLE codes (code TEXT PRIMARY KEY, name TEXT);\nCREATE TABLE lists (id INTEGER PRIMARY KEY, name TEXT NOT NULL);\n\n-- down\nDROP TABLE things;\n`,
}, { name: 'crud' });
const S = { 'X-Lyn-Studio': '1', 'Content-Type': 'application/json' };
const s = await serve(dir, await freePort(), { env: { LYN_ENV: '' } });
// an option as the page's code has it: {"$": "Some", "a": [x]} is x
const plain = rows => rows.map(r => Object.fromEntries(Object.entries(r).map(([k, v]) => [k, v?.$ === 'None' ? null : v?.$ === 'Some' ? v.a[0] : v])));
const crud = body => ask(s, '/_lyn/studio/api/ui/crud', { method: 'POST', headers: S, body: JSON.stringify(body) });
try {
  const notYet = await ask(s, '/_lyn/studio/api/migrations/run', { method: 'POST', headers: S, body: '{}' });
  same([notYet.status, notYet.json.error], [400, 'Database is not connected'], 'no database yet: nothing to run them on');
  same(fs.existsSync(path.join(dir, 'database/app.sqlite')), false, 'and asking made none');
  // a table that is still only in a migration: the database is made for it, or its page would have fields of its own
  const order = await crud({ model: 'order', fields: undefined });
  same([order.json.table, order.json.error], ['order', undefined], 'the page of a table that no program has made yet');
  check(fs.readFileSync(path.join(dir, 'ui/pages/order.lyno'), 'utf8').includes('stamp : string option; serial : string option }'), 'has the table\'s columns; numbers past a browser\'s are texts in it');
  const far = await crud({ model: 'far_ids' });
  check(far.status >= 400 && /ids past 9007199254740991/.test(far.json.error), 'ids that a browser rounds: no page, it would change another row', far.json);
  const posts = await crud({ model: 'BlogPost', fields: 'title:string, body:text, views:int, rating:float, live:bool, published:date, contact:email, type:string, end, id:int' });
  const migration = 'database/migrations/' + fs.readdirSync(path.join(dir, 'database/migrations')).find(f => f.endsWith('_create_blog_posts.sql'));
  check(/^database\/migrations\/\d{4}_\d\d_\d\d_\d{6}_create_blog_posts\.sql$/.test(migration) && fs.readFileSync(path.join(dir, migration), 'utf8').includes('CREATE TABLE "blog_posts"'), 'a migration makes the table', posts.json);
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
  const made = await crud({ model: 'things' });
  same([made.json.table, made.json.leftOut?.map(l => l.name)], ['things', ['Bad Name']], 'the fields of a table that is there, and which column it leaves out');
  const things = fs.readFileSync(path.join(dir, 'ui/pages/things.lyno'), 'utf8');
  check(things.includes('type thing = { id : int; title : string option; qty : int option; price : float option; cost : float option; done_ : bool option; due : string option; email : string option }') && things.includes('   Bad Name: its name') && !things.includes('Sql.migrate'), 'by their SQL types; a column that isn\'t a name is left out, and named; the table isn\'t made again', things.slice(0, 900));
  check(/for the role admin, and lyn.json has no such role/.test((await crud({ model: 'User' })).json.error), 'the page of the accounts is for administrators, whom this app does not have');
  for (const [model, table] of [['odd', 'odd'], ['User', 'users'], ['lists', 'lists']]) same((await crud({ model, public: true })).json.table, table, `${model}: the table ${table} that is there`);
  const users = fs.readFileSync(path.join(dir, 'ui/pages/users.lyno'), 'utf8');
  check(/^   password_hash: its name is a secret's.*NOT NULL.*a new row can't be saved/m.test(users) && /^   api_token: its name is a secret's/m.test(users) && users.match(/password_hash|api_token/g).length === 2, 'columns of secrets are named in a comment, and nowhere else', users.slice(0, 1200));
  same((await crud({ model: 'member' })).json.leftOut?.map(l => l.name), ['password_hash', 'role', 'is_admin', 'permissions'], 'what decides who may do what is left out too');
  for (const [body, re] of [[{ model: 'codes' }, /The table codes has no column id INTEGER PRIMARY KEY/], [{ model: 'odd', fields: 'nmae', force: true }, /The table odd is there already and has no column nmae/]]) {
    const r = await crud(body);
    check(r.status >= 400 && re.test(r.json.error), `refused: ${JSON.stringify(body)}`, r.json);
  }
  // (as version 0.3.0 wrote it: a new table has a migration now)
  const cities = path.join(dir, 'ui/pages/cities.lyno'), before = 'let () =\n  Sql.migrate\n    [ ( "crud_cities_001",\n        "CREATE TABLE IF NOT EXISTS \\"cities\\" (id INTEGER PRIMARY KEY, \\"name\\" TEXT NOT NULL DEFAULT \'\')" ) ]\n\n';
  fs.writeFileSync(cities, fs.readFileSync(cities, 'utf8').replace(/^type /m, () => before + 'type '));
  same([(await crud({ model: 'city', virtual: true, auth: true, force: true })).status, fs.readFileSync(path.join(dir, 'ui/pages/cities.lyno'), 'utf8').includes(before)], [200, true], 'written anew, a page keeps what made its table: another computer needs it');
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
  same((await page('/things')).status, 200, 'the page of a table that was there, whose rows have NULLs');
  const T = 'Ui.Pages.Things.', things_ = async () => plain((await rpc(s, T + 'list_things', ['', 'id', 'ASC', 1, 15])).json.result.things_rows);
  const [empty, full] = await things_();
  same(empty, { id: 1, title: null, qty: null, price: null, cost: null, done_: null, due: null, email: null }, 'NULL is read as nothing');
  // a form sends every field, as its page wrote it: with the name changed, the others are what they were
  const form2 = { title: 'Table', qty: '7', price: '12345678901.55', cost: '0.1', done: '0', due: '2026-12-24', email: '' };
  same((await rpc(s, T + 'save_thing', [2, asList(form2)])).status, 200, 'a row is saved with what was empty left empty');
  same((await things_())[1], { ...full, title: 'Table' }, 'and only what was changed is changed');
  same((await rpc(s, T + 'save_thing', [1, asList({ title: '', qty: '', price: '', cost: '', done: '', due: '', email: '' })])).status, 200, 'nothing has to be filled in that may be NULL');
  same((await things_())[0], empty, 'and stays NULL');
  check((await page('/things')).text.includes('12345678901.55'), 'a number is shown with all its digits');
  for (const [k, vs] of [['qty', ['0x10', '1_000', '0b11', '1.5', '٣', '-']], ['price', ['0x1p3', '1_0', 'nan', 'inf', '1e999', 'e']], ['due', ['24.12.2026']], ['email', ['nobody']]])
    for (const v of vs) same((await rpc(s, T + 'save_thing', [2, asList({ ...form2, [k]: v })])).status, 422, `${k}: ${v} isn't one`);
  for (const [k, v, want] of [['qty', ' -08 ', -8], ['price', '-1.5e3', -1500]]) { await rpc(s, T + 'save_thing', [2, asList({ ...form2, [k]: v })]); same((await things_())[1][k], want, `${k}: "${v}"`); }
  same((await page('/odd')).status, 200, 'the page of a table with a singular name');
  const O = 'Ui.Pages.Odd.';
  const [odd] = plain((await rpc(s, O + 'list_odd', ['', 'id', 'ASC', 1, 15])).json.result.odd_rows);
  same([odd.name, odd.note, odd.at], ['one', '', '5'], 'a text is a text, whatever SQLite keeps it as');
  same([(await rpc(s, O + 'save_odd', [1, asList({ name: 'two', note: '', code: '', at: '' })])).status, (await rpc(s, O + 'save_odd', [1, asList({ name: '', note: '', code: '', at: '' })])).status], [200, 422], 'a column with a default may stay empty; one without may not');
  same((await page('/users')).status, 200, 'the page of the users');
  const U = await rpc(s, 'Ui.Pages.Users.list_users', ['', 'id', 'ASC', 1, 15]);
  same([plain(U.json.result.users_rows), /HASH|TOKEN/.test(U.text + (await page('/users')).text)], [[{ id: 1, name: 'Ann', email: 'ann@example.com' }], false], 'no hash and no token in what a visitor gets');
  same((await rpc(s, 'Ui.Pages.Users.list_users', ['HASH', 'password_hash', 'ASC', 1, 15])).json.result.users_total, 0, 'nor by searching for it');
  same((await page('/lists')).status, 200, 'a table whose rows have the name of a type of OCaml');
  // every answer of the page and of its functions, read as it was sent, and what can be saved through them
  const mem = (fn, args) => rpc(s, 'Ui.Pages.Members.' + fn, args);
  const sent = { name: 'Bea', password_hash: 'HASH-mine', role: 'ROLE-mine', is_admin: '1', permissions: 'PERM-mine' };
  const answers = [
    await page('/members'), await mem('list_members', ['', 'id', 'ASC', 1, 15]), await mem('list_members', ['', 'role', 'ASC', 1, 15]),
    await mem('save_member', [1, asList(sent)]), await mem('save_member', [0, asList(sent)]), await page('/members'), await mem('save_member', [1, asList({ ...sent, name: '' })]),
    await mem('save_member', [99, asList(sent)]), await mem('list_members', ['ROLE', 'id', 'ASC', 1, 15]), await mem('delete_member', [99]),
  ];
  same(answers.map(a => a.status), [200, 200, 200, 200, 200, 200, 422, 422, 200, 422], 'the page of the members and its functions answer');
  same(answers.map(a => a.text.match(/HASH-|ROLE-|PERM-|password_hash|is_admin|permissions/)?.[0]).filter(Boolean), [], 'none of them sends a hash, a role or a permission, or names its column');
  same([answers[1].json.result.members_rows, answers[3].json.result, answers[4].json.result, answers[8].json.result.members_total], [[{ id: 1, name: 'Ann' }], 1, 2, 0], 'rows of the page\'s own columns, and the id of what was saved');
  const kept = await ask(s, '/_lyn/studio/api/db/query', { method: 'POST', headers: S, body: JSON.stringify({ sql: 'SELECT name, substr(password_hash, 1) AS a, role, is_admin, permissions FROM members ORDER BY id' }) });
  same(kept.json.rows?.map(r => Object.values(r)), [['Bea', 'HASH-of-ann', 'ROLE-boss', 1, 'PERM-all'], ['Bea', 'HASH-first', 'ROLE-member', 0, 'PERM-none']], 'and what is sent for these columns isn\'t saved', kept.json);
  // the table called order, with what a browser or OCaml would change
  const R = 'Ui.Pages.Order.', orders = async (by = 'id') => plain((await rpc(s, R + 'list_order', ['', by, 'ASC', 1, 15])).json.result.order_rows);
  same((await page('/order')).status, 200, 'the page of a table called order');
  const first = { id: 1, name: '  two spaces', stamp: '9007199254740993', serial: '9223372036854775807' };
  same((await orders())[0], first, 'big numbers with all their digits');
  same((await orders('stamp')).map(r => r.id), [2, 3, 1], 'and in order as numbers');
  const { id: _, ...asShown } = first, saveOrder = (id, more) => rpc(s, R + 'save_order', [id, asList({ ...asShown, ...more })]);
  same([(await saveOrder(1, {})).json.result, (await orders())[0]], [1, first], 'a form that nobody changed changes nothing: no digit and no space');
  same((await saveOrder(1, { serial: '9223372036854775808' })).status, 422, 'a number past SQLite\'s own is refused');
  for (const v of ['0x10', '1_000', '1.5']) same((await saveOrder(1, { stamp: v })).status, 422, `${v} isn't a whole number`);
  const ghost = await saveOrder(0, { name: 'ghost' });
  same([ghost.status, ghost.json.error, (await orders()).length], [422, 'The database didn\'t take this row', 3], 'a row that a trigger leaves out isn\'t told as saved');
  same([(await saveOrder(0, { name: 'd', stamp: '', serial: '7' })).json.result, (await orders())[3]], [4, { id: 4, name: 'd', stamp: null, serial: '7' }], 'one that it takes has its id');
  same([(await rpc(s, R + 'delete_order', [4])).status, (await orders()).length], [200, 3], 'and can be deleted');
  // named by the developer, it is taken
  same((await crud({ model: 'users', fields: 'name, api_token', force: true, public: true })).json.leftOut?.map(l => l.name), ['password_hash'], 'a secret that the developer names is taken; what a new row needs is named');
  check(fs.readFileSync(path.join(dir, 'ui/pages/users.lyno'), 'utf8').includes('api_token : string option'), 'as named');
} finally { await s.stop(); }
done('crud');
