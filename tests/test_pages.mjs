// Studio's and the Admin Console's pages, used as a person does: the cases are in tests/pages, which run the pages with what
// this port really answers about an app that has something in every section. All of them run in the small DOM of dom.js, those of
// activity.js once more in jsdom (`npm ci --ignore-scripts` in tests/pages), which reads and writes HTML as browsers do.
// node tests/test_pages.mjs
import fs from 'node:fs';
import http from 'node:http';
import path from 'node:path';
import { ROOT, TMP, app, ask, check, done, rpc, run, same, serve, freePort } from './lib.mjs';

const PORT = await freePort(), HUB = await freePort(), COMMIT = 'a1b2c3d4'.repeat(5), LIBRARY = 'components/Feedback/StatusBadge/', REPO = 'lynjsx/ocaml-components';
const RAW = `/raw/${REPO}/${COMMIT}/`;
const has = {
  [`/api/repos/${REPO}/commits/main`]: JSON.stringify({ sha: COMMIT }),
  [`${RAW}registry.json`]: JSON.stringify({ components: [{ name: 'StatusBadge', version: '1.1.0', category: 'Feedback', author: 'Jane Dev', website: 'https://janedev.example', contributedAt: '2026-12-10', description: 'A small pill', tags: ['badge', 'status'],
    file: `${LIBRARY}component/status_badge.lyno`, demo: `${LIBRARY}demo/demo.lyno`, docs: `${LIBRARY}docs/README.md`, faq: `${LIBRARY}faq/FAQ.md`, image: `${LIBRARY}preview.png` }] }),
  [`${RAW}${LIBRARY}component/status_badge.lyno`]: 'let StatusBadge ~label () = <span>{label}</span>\n',
  [`${RAW}${LIBRARY}demo/demo.lyno`]: 'let Demo () = <StatusBadge label="Online" />\n',
  [`${RAW}${LIBRARY}docs/README.md`]: '# StatusBadge\n\nA **pill**.\n',
  [`${RAW}${LIBRARY}faq/FAQ.md`]: '## Why?\n\nBecause.\n',
};
const hub = http.createServer((q, r) => { const text = has[q.url]; r.writeHead(text === undefined ? 404 : 200); r.end(text ?? '{}'); }).listen(HUB, '127.0.0.1');
await new Promise(r => hub.once('listening', r));

const dir = app('pages', {
  '.env': 'APP_NAME=Shop\nMAIL_FROM=shop@example.com\nAPP_KEY=0123456789abcdef0123456789abcdef\n',
  'accounts.ml': `
let () = Sql.migrate [ ("users_001", "CREATE TABLE users (id INTEGER PRIMARY KEY, name TEXT, email TEXT, role TEXT, password TEXT)") ]
let user r = Auth.user ~id:(string_of_int (Sql.int r "id")) ~name:(Sql.text r "name") ~email:(Sql.text r "email") ~role:(Sql.text r "role") ()
let () = Auth.users (fun id -> Sql.one "SELECT * FROM users WHERE id = ?" [ \`Text id ] user)
let () = Sql.seed "people" (fun () -> Sql.batch "INSERT INTO users VALUES (1,'Ada','ada@example.com','admin','x'), (2,'Bob','bob@example.com','editor','x'), (3,'Cy','cy@example.com','viewer','x')")
let () = Admin.group "Cards" ~icon:"tasks" ~order:1 ~description:"Every card" ()
let () = Admin.register "rebuild" ~group:"Maintenance" ~title:"Rebuild the index" ~view:"action" ~role:"admin" (fun _ -> Admin.done_ "rebuilt")
let () = Mesh.register "billing" "http://127.0.0.1:1" ~prefixes:[ "Billing." ] ()
let cards : (string, string) Cache.t = Cache.make ~name:"cards" ~seconds:600 ()
`,
  'work.lyno': `
[@schedule "0 3 * * *"]
let clean_up () = ()
[@schedule "0 0 31 2 *"]
let report () = failwith "No space left"
[@job queue="fails", tries=1]
let fails (n : int) = if n > 0 then failwith "No paper"
[@job queue="counts"]
let counts (_ : int) = Queue.progress 50 "Half"
[@job queue="waits"]
let waits (_ : int) = ()
[@endpoint "POST", "/api/start"] [@public]
let start () =
  ignore (Queue.push (fails_job 1));
  ignore (Queue.push (counts_job 2));
  ignore (Queue.push ~after:3600. (waits_job 3));
  ignore (Cache.get Accounts.cards "all" (fun () -> "[1, 2]"));
  ignore (Cache.get Accounts.cards "kept" (fun () -> "[1]"));
  Response.text "ok"
[@endpoint "POST", "/api/tell"] [@public]
let tell () =
  Live.send "</script>";
  Live.send "job:17";
  Live.send "orders";
  Mail.send ~to_:"ann@example.com" ~subject:"Your order" ~html:"<h1>Hello</h1><p><a href=\\"https://shop.example/reset?token=abc\\">Choose a new password</a></p>" "It is on its way";
  Response.text "ok"
[@endpoint "POST", "/api/lost"] [@public]
let lost () =
  (try Mail.send ~to_:"eve@example.com" ~subject:"" "Hi" with _ -> ());
  Response.text "ok"
`,
  'after.ml': 'let () = ignore Work.clean_up; Lyn.Schedule.add "odd" "not a cron" ignore\n',
  'ui/pages/layout.lyno': `let Layout ~children () =
  let cart = context "cart" 0 in
  <main><span>{cart}</span>{children}</main>
`,
  'ui/pages/index.lyno': `
[@server] [@public]
let save_card ~(title : string) ?(copies = 1) () = ignore copies; title
[@admin group="Cards", title="Save a card", kind="action", confirm="Sure?"] [@permission "cards.view"]
let save ~title ?(copies = 1) () = ignore copies; Admin.done_ title

[@admin group="Cards", title="All cards", columns="title,n"] [@permission "cards.view"]
let cards ?(status = "") () = ignore status; Admin.table [ "title"; "n" ] [ [ "One"; "5" ]; [ "Two"; "7" ] ]
[@admin group="Cards", title="Import cards", view="import", columns="title,n"] [@permission "cards.view"]
let import_cards ~csv () = Admin.detail [ ("imported", string_of_int (List.length (Admin.csv csv))) ]
[@admin group="Reports", title="Numbers"] [@permission "cards.view"]
let card_numbers () = Admin.stats [ ("cards", "2"); ("open", "yes") ]
[@endpoint "GET", "/api/cards"] [@auth]
let api () = Response.text "[]"

let Buy () =
  let cart = context "cart" 0 in
  let left = state 1 in
  let saved = state "" in
  <button onClick={fun _ -> saved := save_card ~title:"x" ~copies:1 (); cart := cart + 1; left := left - 1}>Add {left}{saved}</button>

[@route "GET", "/"]
let Index () = <section><Card title="Cart"><Buy /></Card></section>
`,
  'ui/components/card.lyno': 'let Card ~title ~children () = <div permission="cards.view"><h2>{title}</h2>{children}</div>\n',
  'database/migrations/2026_01_01_000001_create_notes.sql': 'CREATE TABLE notes (id INTEGER PRIMARY KEY, body TEXT);\n-- down\nDROP TABLE notes;\n',
}, { name: 'Shop', roles: { admin: ['*'], editor: ['cards.view'], viewer: [] } });

const preview = async read => { for (const f of ['component/status_badge.lyno', 'demo/demo.lyno', 'docs/README.md', 'faq/FAQ.md']) await read(`ui/remote/preview?file=${LIBRARY}${f}&repo=${REPO}&branch=${COMMIT}`); };
const until = async (what, f) => { for (let i = 0; i < 400; i++) { if (await f()) return; await new Promise(r => setTimeout(r, 50)); } check(false, `in time: ${what}`); };

/** Every answer the pages read, by the address they ask (without the API's prefix) */
async function answers(start) {
  const headers = { 'X-Lyn-Studio': '1', 'X-Lyn-Admin': '1', 'Content-Type': 'application/json', 'Sec-Fetch-Site': 'same-origin' };
  const send = async (url, body, cookie = '') => {
    const text = body && JSON.stringify(body);
    const r = await ask(s, encodeURI(url), { headers: { ...headers, ...(cookie ? { Cookie: cookie } : {}), ...(body ? { 'Content-Length': Buffer.byteLength(text) } : {}) }, ...(body ? { method: 'POST', body: text } : {}) });
    check(r.status === 200, `${url} answers`, `${r.status} ${r.text.slice(0, 300)}`);
    return r;
  };
  const studio = {}, admin = {}, read = async a => { studio[a] = (await send(`/_lyn/studio/api/${a}`)).json; };
  await start({ MAIL_COMMAND: '/usr/bin/false' });
  await send('/api/lost', {});
  const role = (await send('/_lyn/admin/api/dev-login', { id: 1 })).cookie;
  await send('/_lyn/admin/api/rbac/permissions', { key: 'cards.print', label: 'Print cards', group: 'Cards', description: 'On paper' }, role);
  const editors = (await send('/_lyn/admin/api/rbac/roles', { name: 'Editors', description: 'Who edit', permissions: ['cards.view', 'cards.print'] }, role)).json.role;
  await send('/_lyn/admin/api/rbac/groups', { name: 'Desk', description: 'The desk', roleIds: [editors.id], memberIds: ['2'] }, role);
  await s.stop();
  await start({});
  await send('/_lyn/studio/api/migrations');
  await send('/api/start', {});
  await until('the jobs are done', async () => { const q = (await ask(s, '/_lyn/studio/api/queue', { headers })).json; return q?.failed?.length === 1 && q.jobs.length === 1; });
  await send('/api/tell', {});
  for (const id of ['Work.clean_up', 'Work.report']) await send('/_lyn/studio/api/schedules/run', { id });
  await ask(s, '/?q=1');
  await rpc(s, 'Ui.Pages.Index.save_card', ['x', 1, null]);
  await ask(s, '/api/cards');
  for (const a of ['overview', 'routes', 'services', 'middlewares', 'impersonation', 'db/tables', 'db/rows?table=users&page=1', 'migrations', 'queue', 'live', 'schedules', 'mail', 'cache', 'ui/catalog', `ui/remote?repo=${REPO}&branch=main`, 'graph', 'diagnostics']) await read(a);
  for (const m of studio.mail.messages) await read(`mail/message?id=${m.id}`);
  await preview(read);
  await read('profiler');
  const signed = await send('/_lyn/admin/api/dev-login', { id: 1 });
  admin['dev-login'] = signed.json;
  for (const a of ['schema', 'docs', 'rbac', 'rbac/inspect?userId=2&check=cards.view']) admin[a] = (await send(`/_lyn/admin/api/${a}`, undefined, signed.cookie)).json;
  return { studio, admin };
}

let s;
const env = { LYN_ENV: '', MAIL_COMMAND: '', LYN_GITHUB_BASE: `http://127.0.0.1:${HUB}` };
const file = path.join(TMP, 'pages-answers.json');
try { fs.writeFileSync(file, JSON.stringify(await answers(async more => { s = await serve(dir, PORT, { env: { ...env, ...more } }); }))); } finally { await s.stop(); }

// Each view that the features allow, opened with the answers: of the app above, and of one that has nothing
async function smoke(what, answersFile, least) {
  const r = await run([path.join(ROOT, 'tests/pages/smoke.js'), answersFile, path.join(ROOT, 'lib/ui')], { bin: process.execPath });
  const views = Number(/^(\d+) views, nothing wrong$/m.exec(r.out)?.[1]);
  check(r.code === 0 && views >= least, `${what}: every view opens, and nothing is wrong in it`, r.out.slice(0, 3000));
}
await smoke('an app with something everywhere', file, 70);
const bare = app('pages-nothing', { 'ui/pages/index.lyno': '[@route "GET", "/"]\nlet Index () = <p>Hello</p>\n' }, { name: 'nothing' });
s = await serve(bare, PORT, { env });
try {
  const headers = { 'X-Lyn-Studio': '1', 'X-Lyn-Admin': '1', 'Sec-Fetch-Site': 'same-origin' }, nothing = { studio: {}, admin: {} };
  for (const a of ['overview', 'routes', 'services', 'middlewares', 'impersonation', 'graph', 'db/tables', 'migrations', 'queue', 'live', 'schedules', 'mail', 'cache', 'ui/catalog', `ui/remote?repo=${REPO}&branch=main`, 'diagnostics', 'profiler']) nothing.studio[a] = (await ask(s, `/_lyn/studio/api/${a}`, { headers })).json;
  await preview(async a => { nothing.studio[a] = (await ask(s, encodeURI(`/_lyn/studio/api/${a}`), { headers })).json; });
  for (const a of ['schema', 'docs', 'rbac']) nothing.admin[a] = (await ask(s, `/_lyn/admin/api/${a}`, { headers })).json;
  check(!fs.existsSync(path.join(bare, 'database')), 'reading makes no database');
  const nothingFile = path.join(TMP, 'pages-nothing.json');
  fs.writeFileSync(nothingFile, JSON.stringify(nothing));
  await smoke('an app with nothing', nothingFile, 30);
} finally { await s.stop(); hub.close(); hub.closeAllConnections(); }

const casesOf = (...files) => files.flatMap(f => [...fs.readFileSync(path.join(ROOT, 'tests/pages', f), 'utf8').matchAll(/^ {2,4}async (\w+)\(\) \{$/gm)].map(m => m[1])).sort();
async function pages(cases, dom, ...only) {
  const r = await run([path.join(ROOT, 'tests/pages/pages.js'), path.join(ROOT, 'lib/ui'), file, ...only], { bin: process.execPath, env: { LYN_TEST_DOM: dom } });
  const seen = [];
  for (const line of r.out.split('\n').filter(Boolean)) {
    let c; try { c = JSON.parse(line); } catch { check(false, `${dom}: a case per line`, line.slice(0, 1000)); continue; }
    seen.push(c.name);
    check(c.ok, `${dom}: ${c.name}`, String(c.message).slice(0, 1500));
  }
  same(seen.sort(), cases, `${dom}: every case ran`);
}
const activity = casesOf('activity.js');
check(activity.length > 10, 'the cases are found');
await pages([...casesOf('pages.js', 'access.js'), ...activity].sort(), './dom.js');
if (fs.existsSync(path.join(ROOT, 'tests/pages/node_modules/jsdom'))) await pages(activity, './jsdom.js', 'activity');
else if (process.env.CI) check(false, 'CI has jsdom: npm ci --ignore-scripts in tests/pages');
else console.log('  no jsdom here (npm ci --ignore-scripts in tests/pages): the cases of activity.js ran in dom.js only');
done('The shared pages in use');
