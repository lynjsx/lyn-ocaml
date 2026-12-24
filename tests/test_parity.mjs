// Studio, the Admin Console and the project layout are the same as in every Lyn port: the shared pages byte for
// byte, the API of lyn-php's docs/studio-api.md with its guards and shapes, lyno new's layout and lyn.json's keys,
// and what happens at the edges. node tests/test_parity.mjs (LYN_PHP=<lyn-php checkout> compares with its files too)
import { execFileSync } from 'node:child_process';
import crypto from 'node:crypto';
import fs from 'node:fs';
import http from 'node:http';
import path from 'node:path';
import { LYNO, ROOT, TMP, app, ask as plainAsk, check, done, run, same, serve, sleep, freePort } from './lib.mjs';
import { SHAPES, problems as shapeProblems } from './shapes.mjs';

// with its length, as a browser sends it: node sends a DELETE's body without one, so no server would read it
// and every answer of 200 compared with the contract's shapes (tests/studio-api.shapes)
const unlike = new Set(), answered = new Set();
const ask = async (s, url, o = {}) => {
  const r = await plainAsk(s, url, o.body === undefined ? o : { ...o, headers: { 'Content-Length': Buffer.byteLength(o.body), ...o.headers } });
  const action = url.match(/^\/_lyn\/(?:studio|admin)\/api\/([^?]+)/)?.[1];
  if (action && SHAPES[action] && r.status === 200 && r.json !== undefined) {
    answered.add(action);
    for (const p of shapeProblems(r.json, SHAPES[action], action)) unlike.add(p);
  }
  return r;
};

const UI = path.join(ROOT, 'lib/ui');
const read = f => fs.readFileSync(path.join(UI, f), 'utf8');
const sha = text => crypto.createHash('sha256').update(text).digest('hex');

// ---- the shared files ----
const SHARED = { // lyn-php's src/Dev/ui at 049105a (branch studio-pages)
  'studio.html': '1af507295f019ce5d2013dccbcea52c4df0565350ab44c1b7bfd67b395355c7c',
  'studio-graph.js': '7fa92d536a4584e9d39c6a51505d993c2cf44e47338fc7f1133c532c4e035125',
  'admin.html': 'f9b534977f4673dbffa9e72bfd425f4fba7b3fb0e84acf7d586c30bf368269ec',
  'admin-login.html': '5220f7b6c6574481085bf999c6433bf12d7172de22af5c00d9eecd8f4c4ddc14',
  'admin-forbidden.html': '0bed1b8ecdfe8ff33415ce8d042afc007ca486075eadeed1a5bd02b8ab32e16a',
};
same(fs.readdirSync(UI).sort(), Object.keys(SHARED).sort(), 'lib/ui has the five shared files and nothing else');
for (const [f, h] of Object.entries(SHARED)) same(sha(fs.readFileSync(path.join(UI, f))), h, `${f} is lyn-php's, byte for byte`);
if (process.env.LYN_PHP) for (const f of Object.keys(SHARED)) same(sha(fs.readFileSync(path.join(UI, f))), sha(fs.readFileSync(path.join(process.env.LYN_PHP, 'src/Dev/ui', f))), `${f} is the one in LYN_PHP`);
check(Object.keys(SHARED).every(f => !read(f).includes('\r')), 'with LF line ends');

/** Every inline script of a page, checked by node --check */
async function scriptsAreJs(html, what) {
  const scripts = [...html.matchAll(/<script(?![^>]*\bsrc=)[^>]*>([^]*?)<\/script>/g)].map(m => m[1]).filter(s => s.trim());
  check(scripts.length > 0, `${what} has scripts`);
  for (const [i, code] of scripts.entries()) {
    const f = path.join(TMP, `page-script-${i}.js`);
    fs.writeFileSync(f, code);
    const r = await run(['--check', f], { bin: process.execPath });
    check(r.code === 0, `${what}: script ${i + 1} is JavaScript`, r.out);
  }
}
/** The texts a page takes from the API: T('key') */
const asked = page => [...new Set([...read(page).matchAll(/T\('(\w+)'\)/g)].map(m => m[1]))].sort();
const scriptJson = v => JSON.stringify(v).replace(/[<>&']/g, c => '\\u00' + c.charCodeAt(0).toString(16).toUpperCase().padStart(2, '0')).replace(/\\"/g, '\\u0022');
const html = s => s.replace(/[&<>"']/g, c => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' })[c]);
/** The file with its placeholders filled in one pass, as the contract says */
const filled = (f, vars) => read(f).replace(new RegExp(Object.keys(vars).join('|'), 'g'), k => vars[k]);

// ---- lyno new ----
const made = path.join(TMP, 'parity new'); // a path with a space
fs.rmSync(made, { recursive: true, force: true });
fs.mkdirSync(made, { recursive: true });
const newApp = async name => run(['new', name], { cwd: made });
same((await newApp('my-shop')).code, 0, 'lyno new');
const shop = path.join(made, 'my-shop');
const files = dir => fs.readdirSync(dir, { recursive: true }).filter(f => fs.statSync(path.join(dir, f)).isFile()).sort();
same(files(shop), ['.env', '.gitignore', 'database/migrations/.gitkeep', 'database/migrations/2026_01_01_000001_create_users.sql', 'database/migrations/2026_01_01_000002_create_notes.sql', 'lyn.json', 'public/app.css', 'tests/account.ml', 'tests/notes.ml', 'tests/pages.ml', 'ui/account.lyno', 'ui/components/note_count.lyno', 'ui/components/notes.lyno', 'ui/pages/dashboard.lyno', 'ui/pages/index.lyno', 'ui/pages/layout.lyno', 'ui/pages/login.lyno', 'ui/pages/not_found.lyno', 'ui/pages/register.lyno'], 'it writes the standard layout, and no app/ (OCaml needs no code entry)');
const lynJson = JSON.parse(fs.readFileSync(path.join(shop, 'lyn.json'), 'utf8'));
same(lynJson, { name: 'My Shop', version: '0.1.0', styles: ['/app.css'], pages: 'ui/pages', components: 'ui/components', extension: 'lyno', public: 'public', cache: '.lyn-cache', navigation: 'spa', database: 'database/app.sqlite', migrations: 'database/migrations', login: '/login', roles: { admin: ['*'], member: [] }, port: 8080 }, 'lyn.json has every standard key, and the name from the folder');
const env = fs.readFileSync(path.join(shop, '.env'), 'utf8');
const key = env.match(/^APP_KEY=([0-9a-f]{64})$/m)?.[1];
check(key, '.env has a random APP_KEY', env);
same(fs.readFileSync(path.join(shop, '.gitignore'), 'utf8').split('\n').filter(Boolean), ['.env', '.lyn-cache/', '/dist/', '/build/', '*.sqlite', '*.sqlite-*', '/storage/', '/data/', '*.log', '.DS_Store'], '.gitignore');
same((await newApp('other-shop')).code, 0, 'another one');
check(fs.readFileSync(path.join(made, 'other-shop/.env'), 'utf8').match(/^APP_KEY=(\w+)$/m)[1] !== key, 'with a key of its own');
check(/has files in it already/.test((await newApp('my-shop')).out), 'not into a folder that has files');
fs.mkdirSync(path.join(made, 'empty'));
same([(await newApp('empty')).code, fs.existsSync(path.join(made, 'empty/lyn.json'))], [0, true], 'into an empty one');
check(/cd 'a b'/.test((await newApp('a b')).out), 'a name with a space is quoted in the steps');
{
  const r = await newApp('tea_shop.v2');
  same([r.code, JSON.parse(fs.readFileSync(path.join(made, 'tea_shop.v2', 'lyn.json'), 'utf8')).name], [0, 'Tea Shop V2'], 'a name with _ and . : its words', r.out);
}
same((await run(['check', shop])).out.trim(), 'No mistakes', 'what it made compiles');
check(/6 passed, 0 failed/.test((await run(['test', shop])).out), 'and its tests pass');
same((await run(['migrate', shop])).out.trim(), 'ran 2026_01_01_000001_create_users.sql\nran 2026_01_01_000002_create_notes.sql', 'lyno migrate');
same((await run(['migrate', shop])).out.trim(), 'Nothing to run', 'twice: nothing more');
check(fs.existsSync(path.join(shop, 'database/app.sqlite')), 'into database/app.sqlite');
same((await run(['migrate', '--rollback', shop])).out.trim(), 'undone 2026_01_01_000002_create_notes.sql\nundone 2026_01_01_000001_create_users.sql', 'and back');
same((await run(['migrate', '--rollback', shop])).out.trim(), 'Nothing to undo', 'and nothing more');
{
  // lyno without its library beside it: said, for each command
  const alone = path.join(TMP, 'lyno-alone');
  fs.rmSync(alone, { recursive: true, force: true });
  fs.mkdirSync(path.join(alone, 'bin'), { recursive: true });
  fs.copyFileSync(LYNO, path.join(alone, 'bin', 'lyno'));
  fs.chmodSync(path.join(alone, 'bin', 'lyno'), 0o755);
  for (const cmd of [['check', shop], ['serve', shop, '--port', '0']]) {
    const r = await run(cmd, { bin: path.join(alone, 'bin', 'lyno'), env: { LYN_HOME: '' } });
    check(r.code !== 0 && /The library lyn isn't beside lyno/.test(r.out), `lyno ${cmd[0]} without its library`, r.out);
  }
  fs.rmSync(alone, { recursive: true, force: true });
  // a cache folder that can't be one: said as a folder lyno can't write in, not as an exception
  const json = fs.readFileSync(path.join(shop, 'lyn.json'), 'utf8');
  fs.writeFileSync(path.join(shop, 'lyn.json'), JSON.stringify({ ...JSON.parse(json), cache: '/dev/null/lyn-cache' }));
  for (const cmd of [['check', shop], ['serve', shop, '--port', '0']]) {
    const r = await run(cmd);
    check(r.code === 2 && /it has to be a folder lyno may write in/.test(r.out) && !/Fatal error/.test(r.out), `lyno ${cmd[0]} with a cache that can't be a folder`, r.out);
  }
  // a cache whose build folder is there, and read-only
  const ro = path.join(TMP, 'read-only-cache');
  if (fs.existsSync(path.join(ro, 'build'))) fs.chmodSync(path.join(ro, 'build'), 0o755);
  fs.rmSync(ro, { recursive: true, force: true });
  fs.mkdirSync(path.join(ro, 'build'), { recursive: true });
  fs.chmodSync(path.join(ro, 'build'), 0o555);
  fs.writeFileSync(path.join(shop, 'lyn.json'), JSON.stringify({ ...JSON.parse(json), cache: ro }));
  try {
    for (const cmd of [['check', shop], ['serve', shop, '--port', '0']]) {
      const r = await run(cmd);
      check(r.code === 2 && /build\/.*Permission denied/.test(r.out) && /it has to be a folder lyno may write in/.test(r.out) && !/Fatal error/.test(r.out), `lyno ${cmd[0]} with a read-only build folder`, r.out);
    }
  } finally { fs.chmodSync(path.join(ro, 'build'), 0o755); }
  fs.writeFileSync(path.join(shop, 'lyn.json'), json);
}
{
  // a lyn.json that isn't JSON: said in one line, and nothing runs
  const json = fs.readFileSync(path.join(shop, 'lyn.json'), 'utf8');
  fs.writeFileSync(path.join(shop, 'lyn.json'), '{"name": ');
  const r = await run(['migrate', shop]);
  fs.writeFileSync(path.join(shop, 'lyn.json'), json);
  check(r.code === 2 && /^lyno: lyn\.json: /.test(r.out) && r.out.trim().split('\n').length === 1, 'lyno migrate with a broken lyn.json', r.out);
}
same((await run(['build', shop])).code, 0, 'lyno build');
check(fs.existsSync(path.join(shop, 'dist/database/migrations/2026_01_01_000002_create_notes.sql')), 'with the migrations beside the program');
// Windows line ends in a migration and in .env
fs.writeFileSync(path.join(shop, '.env'), env.replace(/\n/g, '\r\n') + 'DATABASE=database/crlf.sqlite\r\n');
fs.writeFileSync(path.join(shop, 'database/migrations/2026_01_01_000003_crlf.sql'), 'CREATE TABLE crlf (id INTEGER PRIMARY KEY);\r\n\r\n-- down\r\nDROP TABLE crlf;\r\n');
same((await run(['migrate', shop])).out.trim(), 'ran 2026_01_01_000001_create_users.sql\nran 2026_01_01_000002_create_notes.sql\nran 2026_01_01_000003_crlf.sql', 'a migration with Windows line ends runs');
same((await run(['migrate', '--rollback', shop])).out.trim(), 'undone 2026_01_01_000003_crlf.sql\nundone 2026_01_01_000002_create_notes.sql\nundone 2026_01_01_000001_create_users.sql', 'and is undone');
same(fs.readdirSync(path.join(shop, 'database')).filter(f => f.endsWith('.sqlite')).sort(), ['app.sqlite', 'crlf.sqlite'], 'a .env with Windows line ends: DATABASE without the \\r');

// ---- lyn.json: old keys, wrong ones, broken ones ----
const oldApp = app('parity-old', { 'ui/pages/index.lyno': '[@route "GET", "/"]\nlet Index () = <p>old</p>\n', 'data/.keep': '' }, { name: 'old', title: 'Old Shop', navigation: 'full' });
const checked = await run(['check', oldApp]);
same(checked.out.trim(), 'No mistakes', 'an app of before still compiles');
for (const [what, json, re] of [
  ['invalid JSON', '{"name": ', /This isn't JSON/], ['not an object', '[]', /has to be an object/], ['an unknown key', '{"name":"x","colour":"red"}', /`colour` isn't a setting/],
  ['a port that is text', '{"name":"x","port":"80"}', /`port` is a number/], ['a port too big', '{"name":"x","port":70000}', /`port` is a number/], ['a name that is a number', '{"name":5}', /`name` is a text/],
  ['styles that aren\'t a list', '{"name":"x","styles":"/a.css"}', /`styles` is a list/], ['another navigation', '{"name":"x","navigation":"fast"}', /`navigation` is/],
]) {
  fs.writeFileSync(path.join(oldApp, 'lyn.json'), json);
  const r = await run(['check', oldApp]);
  check(r.code !== 0 && re.test(r.out), `lyno check says what is wrong with lyn.json: ${what}`, r.out);
}
fs.writeFileSync(path.join(oldApp, 'lyn.json'), JSON.stringify({ name: 'old', title: 'Old Shop', navigation: 'full' }));
fs.mkdirSync(path.join(oldApp, 'data/files'), { recursive: true });

// ---- the app the API is asked about ----
const NAME = 'Tea & "Co" <b>\'s</b>';
const T = 'tëst "q" </script>';
const sqlName = '"' + T.replaceAll('"', '""') + '"';
const ml = text => JSON.stringify(text); // an OCaml string literal, for these texts
const dir = app('parity', {
  'accounts.ml': `let () =
  Sql.migrate
    [ ("users_001", "CREATE TABLE users (id INTEGER PRIMARY KEY, email TEXT NOT NULL UNIQUE, name TEXT NOT NULL, role TEXT NOT NULL, password_hash TEXT NOT NULL)");
      ("edges_001", ${ml(`CREATE TABLE nopk (a TEXT, b BLOB, c REAL); CREATE TABLE ${sqlName} ("émoji 🍵" TEXT, "line\nend" TEXT); CREATE TABLE many (id INTEGER PRIMARY KEY, n INTEGER); CREATE TABLE empty (id INTEGER PRIMARY KEY)`)}) ]

let user r = Auth.user ~id:(string_of_int (Sql.int r "id")) ~name:(Sql.text r "name") ~email:(Sql.text r "email") ~role:(Sql.text r "role") ()
let () = Auth.users (fun id -> Sql.one "SELECT * FROM users WHERE id = ?" [ \`Text id ] user)

let () =
  Sql.seed "people" (fun () ->
      List.iter (fun (e, n, r) -> ignore (Sql.insert "INSERT INTO users (email, name, role, password_hash) VALUES (?, ?, ?, ?)" [ \`Text e; \`Text n; \`Text r; \`Text (Auth.hash (n ^ "-pass")) ]))
        [ ("ann@example.com", "ann", "admin"); ("carl@example.com", "carl", "clerk"); ("vic@example.com", "vic", "viewer"); ("dee@example.com", "dee", "admin") ];
      ignore (Sql.insert "INSERT INTO nopk (a, b, c) VALUES (NULL, ?, 1.5)" [ \`Blob "\\000\\001\\002" ]);
      ignore (Sql.insert ${ml(`INSERT INTO ${sqlName} VALUES ('🍵 "x" </script>', 'a' || char(10) || 'b')`)} []);
      for i = 1 to 250 do ignore (Sql.insert "INSERT INTO many (n) VALUES (?)" [ \`Int i ]) done)

let prices : (string, string) Cache.t = Cache.make ~name:"prices" ~seconds:600 ()
`,
  'signin.lyno': `[@server] [@public] let sign_in email password =
  let found = Sql.one "SELECT * FROM users WHERE email = ?" [ \`Text email ] (fun r -> (Accounts.user r, Sql.text r "password_hash")) in
  if not (Auth.check password (Option.map snd found)) then refuse "no";
  Auth.login (fst (Option.get found))
`,
  'ui/pages/index.lyno': `[@endpoint "GET", "/api/ping"] [@public]
let ping () = Response.text "pong"

[@server] [@auth] [@permission "orders.see"]
let total ~(year : int) ?(note = "") () = year + String.length note

[@server] [@public] let login_check ~password () = String.length password

[@job queue="slow", tries=1]
let fail_job (n : int) = if n > 0 then failwith "it fails"

[@server] [@public] let push_failing () = Queue.push (fail_job_job 1)

(* browser code that calls them: only those are served *)
let Calls () =
  let n = state 0 in
  <div>
    <button onClick={fun _ -> n := total ~year:2026 () + login_check ~password:"x" () + push_failing ()}>go</button>
    <button onClick={fun _ -> Signin.sign_in "a" "b"}>in</button>
    <i>{n}</i>
  </div>

[@route "GET", "/"]
let Index () = <main><p>{Cache.get Accounts.prices "tea" (fun () -> "4")}</p><Calls /></main>
`,
  'ui/panels/shop.lyno': `let () = Admin.group "Shop" ~icon:"box" ~order:2 ~description:"Teas" ()

[@admin group="Shop", title="Numbers", order=1] [@permission "orders.see"]
let numbers () = Admin.stats [ ("Users", string_of_int (Sql.count "SELECT count(*) FROM users" [])) ]

[@admin group="Shop", title="People", columns="name,role"] [@permission "orders.see"]
let people ?(word = "") () = Admin.table [ "name"; "role" ] (Sql.all "SELECT name, role FROM users WHERE name LIKE '%' || ? || '%' ORDER BY id" [ \`Text word ] (fun r -> [ Sql.text r "name"; Sql.text r "role" ]))

[@admin group="Shop", title="Echo", kind="action"] [@permission "orders.see"]
let echo ~(n : int) ~text ?(flag = false) () =
  if text = "bad" then refuse "text: is bad";
  Admin.detail [ ("n", string_of_int n); ("text", text); ("flag", string_of_bool flag) ]

[@admin group="Shop", title="Import", view="import"] [@permission "orders.see"]
let import ~csv () = Admin.json (Json.Arr (List.map (fun r -> Json.Obj (List.map (fun (k, v) -> (k, Json.Str v)) r)) (Admin.csv csv)))

[@admin group="Shop", title="Bars"] [@permission "orders.see"]
let bars () = Admin.chart [ ("a", 1.5); ("b", 2.) ]

[@admin group="Owners", title="Card"] [@role "admin"]
let card () = Admin.detail [ ("tea", "green") ]

[@admin group="Owners", title="Secret", description="Only for the owner"] [@role "admin"]
let secret () = Admin.text "line 1\\nline 2"

[@admin group="Owners", title="Broken"] [@role "admin"]
let broken () : Admin.view = failwith "hunter2"

let () = Admin.register "wipe" ~group:"Owners" ~title:"Wipe" ~view:"action" ~confirm:"Sure?" ~role:"admin" ~params:[ ("what", "string", true) ] (fun args -> Admin.done_ ("wiped " ^ List.assoc "what" args))
`,
  'ui/components/badge.lyno': 'let Badge ~text () = <span class="badge">{text}</span>\n',
  // the places a permission is named: on a component, on a tag, in the code, and on a tag it can't tell
  'ui/components/guarded.lyno': `let Note ~text () = <em>{text}</em>
let Guarded () =
  <div>
    <Note text="report" permission="reports.see" />
    <section permission="reports.edit">{if Auth.allowed "reports.edit" then "yes" else "no"}</section>
    <button onClick={fun _ -> ()} permission="reports.run">run</button>
  </div>
`,
  'database/migrations/001_things.sql': 'CREATE TABLE things (id INTEGER PRIMARY KEY, name TEXT);\n\n-- down\nDROP TABLE things;\n',
  'database/migrations/002_more.sql': 'CREATE TABLE more (id INTEGER PRIMARY KEY);\n\n-- down\nDROP TABLE more;\n',
  '.env': 'SECRET_TOKEN=abc123-very-secret\nPLAIN=hello\n',
}, { name: NAME, roles: { admin: ['*'], clerk: ['orders.see', 'admin.rbac'], viewer: [] } });
const outside = path.join(TMP, 'parity-outside.lyno');
fs.writeFileSync(outside, 'let Outside () = <p>outside</p>\n');
for (const link of ['outside.lyno', 'pagination.lyno']) fs.symlinkSync(outside, path.join(dir, 'ui/components', link));
for (const d of ['database', '.lyn-cache']) fs.rmSync(path.join(dir, d, d === 'database' ? 'app.sqlite' : ''), { recursive: true, force: true });

// what lyno serve hands its app is its own, not what it was given itself (a lyno started by another one's app)
const s = await serve(dir, await freePort(), { env: { LYN_ENV: '', LYN_SOCKET: '9', LYN_BUILD: 'outer', LYN_GRAPH: '/nowhere/graph.json', LYN_STUDIO_DATA: '/nowhere/studio.json', LYN_LYNO: '/nowhere/lyno' } });
const S = { 'X-Lyn-Studio': '1', 'Content-Type': 'application/json' };
const studio = (action, { method = 'GET', body, headers = {} } = {}) => ask(s, '/_lyn/studio/api/' + action, { method, body: body === undefined ? undefined : typeof body === 'string' ? body : JSON.stringify(body), headers: { ...(method === 'POST' ? S : {}), ...headers } });
const post = (action, body = {}, headers = {}) => studio(action, { method: 'POST', body, headers });
try {
  // the page
  const page = await ask(s, '/_lyn/studio');
  if (page.status !== 200) { console.log(page.text.replace(/<[^>]+>/g, ' ').slice(0, 2000)); process.exit(1); }
  same(page.text, filled('studio.html', { __STUDIO_GRAPH_JS__: read('studio-graph.js') }), 'the Studio page is studio.html with the graph view in it, and nothing else changed');
  same([page.status, page.headers['content-type'], page.headers['cache-control'], page.headers['x-content-type-options'], page.headers['x-frame-options'], page.headers['referrer-policy']],
    [200, 'text/html; charset=utf-8', 'no-store', 'nosniff', 'DENY', 'no-referrer'], 'with the headers of the contract');
  const csp = page.headers['content-security-policy'];
  check(/default-src 'none'/.test(csp) && /script-src 'unsafe-inline'/.test(csp) && /img-src 'self' data: https:\/\/raw\.githubusercontent\.com/.test(csp) && /frame-ancestors 'none'/.test(csp) && !/script-src[^;]*https?:/.test(csp), 'and a policy that allows only what the page needs', csp);
  check(!/unsafe-inline/.test((await ask(s, '/')).headers['content-security-policy'] || ''), 'the app\'s own pages keep their strict policy');
  await scriptsAreJs(page.text, 'Studio');
  same([(await ask(s, '/_lyn/studio/', { method: 'HEAD' })).status, (await ask(s, '/_lyn/studio', { method: 'POST' })).status, (await ask(s, '/_lyn/studio/nope')).status], [200, 405, 404], 'HEAD, POST and another path');

  // the guards of every request
  same([(await studio('overview', { headers: { Host: 'evil.example' } })).status, (await studio('overview', { headers: { 'Sec-Fetch-Site': 'cross-site' } })).status,
    (await studio('overview', { headers: { Origin: 'http://evil.example' } })).status, (await studio('overview', { headers: { Origin: 'null' } })).status, (await studio('overview', { headers: { 'X-Forwarded-For': '1.2.3.4' } })).status],
  [403, 403, 403, 200, 403], 'Host, cross-site, Origin (null is no origin) and a proxy');
  same((await studio('overview', { headers: { Host: `app.localhost:${s.port}` } })).status, 200, 'a *.localhost name is this computer');
  same((await studio('nope')).json, { error: 'Unknown studio endpoint' }, 'an unknown action');
  const mutations = ['impersonation/start', 'impersonation/stop', 'env/reveal', 'db/query', 'migrations/run', 'migrations/rollback', 'queue/work', 'queue/retry', 'queue/forget', 'cache/forget', 'cache/flush', 'profiler/clear', 'ui/remote/install', 'ui/add', 'ui/crud', 'ui/export', 'ui/install', 'live/send', 'schedules/run', 'mail/clear'];
  for (const a of mutations) {
    const g = await studio(a);
    same([g.status, g.headers.allow], [405, 'POST'], `${a}: only POST`);
    same((await post(a, {}, { 'X-Lyn-Studio': '' })).status, 403, `${a}: only with X-Lyn-Studio`);
    same((await post(a, {}, { 'Sec-Fetch-Site': 'cross-site' })).status, 403, `${a}: not from another site`);
    same((await post(a, {}, { Origin: 'http://evil.example' })).status, 403, `${a}: not from another origin`);
  }
  for (const a of ['ui/remote', 'ui/remote/preview', 'live', 'mail', 'mail/message']) same((await studio(a)).status, 403, `${a} is a Studio call`);
  same([(await studio('ui/remote/demo')).status, (await studio('ui/remote/demo', { headers: { 'Sec-Fetch-Site': 'same-site' } })).status], [403, 403], 'ui/remote/demo only inside Studio');

  // overview
  const o = (await studio('overview')).json;
  for (const k of ['root', 'navigation', 'filesCount', 'componentsCount', 'pagesCount', 'endpointsCount', 'serverFunctionsCount', 'dbConnected', 'dbDriver', 'tablesCount', 'recentRequests', 'recentErrors', 'lastCompile', 'env', 'framework', 'features', 'text']) check(k in o, `overview has ${k}`);
  same([o.framework.id, o.framework.lang, o.framework.fileExt, o.features.length], ['lyn-ocaml', 'ocaml', '.lyno', 28], 'the framework, and the 28 features it has');
  same(['db.connections', 'activity.workflows', 'activity.traces'].filter(f => o.features.includes(f)), [], 'one connection, no workflows and no traces: not listed');
  same(Object.keys(o.text).sort(), asked('studio.html').filter(k => !['workflowsEmpty', 'tracesEmpty'].includes(k)), 'and every text studio.html asks for on the pages it has');
  check(Object.values(o.text).every(t => typeof t === 'string' && t && !/\$app|<\?php|#\[/.test(t)), 'in OCaml', o.text);
  const secret = o.env.find(e => e.key === 'SECRET_TOKEN'), plainEnv = o.env.find(e => e.key === 'PLAIN');
  check(secret && !JSON.stringify(o).includes('abc123-very-secret') && plainEnv?.value === 'hello', '.env: a secret is masked, the rest shown', o.env);
  same((await post('env/reveal', { key: 'SECRET_TOKEN' })).json, { key: 'SECRET_TOKEN', value: 'abc123-very-secret' }, 'env/reveal');
  same([(await post('env/reveal', { key: 'PATH' })).status, (await post('env/reveal', {})).status, (await post('env/reveal', '{"key":')).status, (await post('env/reveal', '[1]')).status, (await post('env/reveal', { key: ['PATH'] })).status], [404, 404, 400, 400, 422], 'only what .env set; a missing key; a body that isn\'t an object; a key that is a list');

  // routes, graph, middlewares, services, diagnostics
  const routes = (await studio('routes')).json;
  check(routes.pages.some(p => p.path === '/' && p.method === 'GET') && routes.endpoints.some(e => e.path === '/api/ping'), 'routes: pages and endpoints', routes);
  const total = routes.serverFunctions.find(f => /total$/.test(f.function));
  same(total && [total.params, total.attributes.includes('[@permission "orders.see"]')], [[{ name: 'year', type: 'int', optional: false }, { name: 'note', type: 'string', optional: true }], true], 'a server function: its parameters and guards');
  check(Array.isArray((await studio('graph')).json.components), 'graph');
  const mw = (await studio('middlewares')).json;
  check(Array.isArray(mw.global) && mw.builtin.length > 3 && mw.routes.some(r => r.kind === 'rpc' && r.protected), 'middlewares', mw);
  same((await studio('services')).json, { self: 'app', services: [] }, 'services: none');
  same((await studio('diagnostics')).json.problems, [], 'diagnostics');

  // the database
  const tables = (await studio('db/tables')).json;
  same([tables.connected, tables.driver], [true, 'sqlite'], 'db/tables');
  check(tables.tables.some(t => t.name === T), 'a table whose name has quotes, </script> and more', tables.tables.map(t => t.name));
  const odd = await studio('db/rows?table=' + encodeURIComponent(T));
  same([odd.status, odd.json.items], [200, [{ 'émoji 🍵': '🍵 "x" </script>', 'line\nend': 'a\nb' }]], 'its rows, with such column names and values');
  const nopk = (await studio('db/rows?table=nopk')).json;
  same(nopk.items, [{ a: null, b: '<3 bytes>', c: 1.5 }], 'NULL, a blob and a table without a primary key');
  const many = (await studio('db/rows?table=many&page=3&perPage=500')).json;
  same([many.total, many.perPage, many.page, many.items.length, many.items[0].id, many.lastPage, many.hasMore], [250, 100, 3, 50, 201, 3, false], 'more than 200 rows: pages of at most 100');
  same((await studio('db/rows?table=many&page=-4&perPage=abc')).json.page, 1, 'a page that isn\'t one');
  same([(await studio('db/rows?table=empty')).json.items, (await studio('db/rows?table=nope')).status, (await studio('db/rows')).status, (await studio('db/rows?table=' + encodeURIComponent('many; DROP TABLE many'))).status], [[], 404, 404, 404], 'an empty table, an unknown one, none, and SQL as a name');
  const q = await post('db/query', { sql: 'SELECT n FROM many' });
  same([q.json.type, q.json.rows.length, q.json.count], ['select', 200, 250], 'db/query: the first 200 rows');
  const big = await post('db/query', { sql: 'SELECT 9007199254740993 AS big, -9223372036854775807 AS least, \'</script>\' AS s' });
  same(big.json.rows, [{ big: '9007199254740993', least: '-9223372036854775807', s: '</script>' }], 'numbers beyond 2^53 are texts, written whole', big.text);
  const edge = await post('db/query', { sql: 'SELECT 9007199254740991 AS a, -9007199254740991 AS b, 9007199254740992 AS c' });
  same(edge.json.rows, [{ a: 9007199254740991, b: -9007199254740991, c: '9007199254740992' }], 'and those up to 2^53 - 1 numbers');
  for (const [sql, why] of [['DELETE FROM many', 'it changes the database'], ['SELECT 1; SELECT 2', 'it is more than one statement'], ['  ', null]]) {
    const r = await post('db/query', { sql });
    if (why) same([r.status, r.json.error], [403, `Not run, because ${why}. To run it anyway, enable "Allow write queries"`], `db/query refuses: ${why}`);
    else same(r.status, 400, 'db/query without SQL');
  }
  same([(await post('db/query', { sql: 'SELECT nope FROM nowhere' })).status, (await post('db/query', { sql: 7 })).status, (await post('db/query', 'not json')).status], [500, 403, 400], 'SQL that is wrong, a number, or no JSON');
  same((await post('db/query', { sql: 'UPDATE many SET n = n + 1 WHERE id <= 3', allowWrite: true })).json.affected, 3, 'a write, when allowed');

  // migrations, twice at once
  const mig = (await studio('migrations')).json;
  same([mig.connected, mig.directory, mig.migrations.filter(m => /\.sql$/.test(m.migration)).map(m => [m.migration, m.status])], [true, 'database/migrations', [['001_things.sql', 'ran'], ['002_more.sql', 'ran']]], 'migrations: the files ran when the database opened');
  const back = await Promise.all([post('migrations/rollback'), post('migrations/rollback')]);
  same(back.map(r => r.status), [200, 200], 'two rollbacks at once');
  same(back.flatMap(r => r.json.rolledBack).sort(), ['001_things.sql', '002_more.sql'], 'undo the batch one time');
  const runs = await Promise.all([post('migrations/run'), post('migrations/run')]);
  same([runs.map(r => r.status), runs.flatMap(r => r.json.applied).sort()], [[200, 200], ['001_things.sql', '002_more.sql']], 'two runs at once run each file one time');

  // the queue: a failed job, retried twice at once, forgotten
  const qa = (await studio('queue')).json;
  for (const k of ['connected', 'initialized', 'stats', 'jobs', 'failed', 'progress']) check(k in qa, `queue has ${k}`);
  const push = () => ask(s, '/_lyn/rpc', { method: 'POST', body: JSON.stringify({ fn: 'Ui.Pages.Index.push_failing', args: [null] }), headers: { 'Content-Type': 'application/json', 'X-Lyn-Rpc': '1' } });
  same((await push()).status, 200, 'a job is pushed');
  let failed = [];
  for (let i = 0; i < 100 && failed.length === 0; i++) { await post('queue/work', { queue: 'slow', maxJobs: 1000 }); failed = (await studio('queue')).json.failed; if (!failed.length) await sleep(50); }
  same([failed.length, failed[0]?.queue, /it fails/.test(failed[0]?.error_message || '')], [1, 'slow', true], 'queue/work, with maxJobs beyond 100: the job fails', failed);
  for (const k of ['id', 'queue', 'name', 'payload', 'exception_class', 'error_message']) check(failed[0] && k in failed[0], `a failed job has ${k}`);
  same([(await post('queue/retry', {})).status, (await post('queue/forget', { all: false })).status, (await post('queue/retry', { id: 'abc' })).status, (await post('queue/forget', { id: -1 })).status, (await post('queue/retry', { id: [1] })).status],
    [400, 400, 404, 404, 422], 'retry and forget need an id or all; an id no failed job has; an id that is a list');
  same((await post('queue/retry', { id: String(failed[0].id) + 'x' })).status, 404, 'an id is compared as text: "7x" isn\'t 7');
  const retries = await Promise.all([post('queue/retry', { id: failed[0].id }), post('queue/retry', { id: failed[0].id })]);
  same(retries.map(r => r.status).sort(), [200, 404], 'one job retried twice at once: one time');
  same(retries.find(r => r.status === 200)?.json.jobId, failed[0].id, 'its id sent back as it came');
  same((await post('queue/retry', { all: true })).json.ok, true, 'retry all');
  await push();
  for (let i = 0; i < 100 && (await studio('queue')).json.failed.length < 2; i++) { await post('queue/work', { queue: 'slow' }); await sleep(50); }
  same((await post('queue/forget', { all: true })).json.removed >= 1, true, 'forget the failed ones');
  same((await post('queue/forget', { id: 999999 })).status, 404, 'forgetting a job that isn\'t there');

  // the cache
  await ask(s, '/');
  const c1 = (await studio('cache')).json;
  same([c1.store, c1.listed, c1.entries.map(e => e.key)], ['memory', true, ['prices: tea']], 'cache: the keys');
  check(!JSON.stringify(c1).includes('"4"'), 'never the values');
  same([(await post('cache/forget', {})).status, (await post('cache/forget', { key: 'prices: tea' })).json.ok, (await post('cache/forget', { key: 'prices: tea' })).json.ok, (await post('cache/forget', { key: 'nope' })).json.ok], [422, true, false, false], 'cache/forget');
  await ask(s, '/');
  same([(await post('cache/flush')).json, (await studio('cache')).json.entries], [{ ok: true }, []], 'cache/flush');

  // the profiler: what it keeps, masked
  await post('profiler/clear');
  await ask(s, '/_lyn/rpc', { method: 'POST', body: JSON.stringify({ fn: 'Ui.Pages.Index.login_check', args: ['hunter22', null] }), headers: { 'Content-Type': 'application/json', 'X-Lyn-Rpc': '1', Cookie: 'lyn_session=abcdefghijklmnopqrstuvwxyz' } });
  await ask(s, '/?password=topsecret&q=1');
  const prof = (await studio('profiler')).json.entries;
  same(prof.map(e => e.path), ['/', '/_lyn/rpc'], 'profiler: newest first, not Studio\'s own requests');
  check(!JSON.stringify(prof).includes('hunter22') && !JSON.stringify(prof).includes('topsecret') && !JSON.stringify(prof).includes('abcdefghijklmnop'), 'passwords and cookies are masked', JSON.stringify(prof).slice(0, 2000));
  same([prof[1].route?.kind, prof[1].route?.handler, prof[0].route?.kind, prof[0].route?.pattern], ['rpc', 'Ui.Pages.Index.login_check', 'page', '/'], 'with the route of each');
  for (const k of ['id', 'time', 'timestamp', 'method', 'uri', 'path', 'ip', 'status', 'durationMs', 'memoryMb', 'route', 'params', 'headers', 'context', 'response', 'queryCount', 'totalSqlMs', 'queries', 'error']) check(k in prof[0], `a profile has ${k}`);
  same((await post('profiler/clear')).json, { ok: true }, 'profiler/clear');

  // impersonation
  const imp = (await studio('impersonation')).json;
  same([imp.currentUser, imp.isImpersonating, imp.accounts.map(a => a.name)], [null, false, ['ann', 'carl', 'vic', 'dee']], 'impersonation: the accounts');
  check(!JSON.stringify(imp).includes('pbkdf2'), 'without their passwords');
  same([(await post('impersonation/start', {})).status, (await post('impersonation/start', { id: '9999' })).status, (await post('impersonation/start', { email: 'nobody@example.com' })).status, (await post('impersonation/start', { id: { a: 1 } })).status], [400, 404, 404, 422], 'nobody, somebody who isn\'t there, an id that is an object');
  const as = await post('impersonation/start', { email: 'CARL@example.com' });
  same([as.json.ok, as.json.currentUser?.name, as.json.isImpersonating], [true, 'carl', true], 'signs in as carl, by e-mail');
  same((await ask(s, '/_lyn/rpc', { method: 'POST', body: JSON.stringify({ fn: 'Ui.Pages.Index.total', args: [2026, null, null] }), headers: { 'Content-Type': 'application/json', 'X-Lyn-Rpc': '1', Cookie: as.cookie } })).json, { ok: true, result: 2026 }, 'and is carl');
  same((await post('impersonation/stop', {}, { Cookie: as.cookie })).json.isImpersonating, false, 'and back');

  // the UI kit and the generators
  const cat = (await studio('ui/catalog')).json;
  same([cat.catalog.map(c => c.name).sort(), cat.componentsDir, cat.componentsNamespace], [['CrudPanel', 'DataTable', 'Pagination', 'VirtualList'], 'ui/components', 'Ui.Components'], 'ui/catalog');
  const adds = await Promise.all([post('ui/add', { name: 'DataTable' }), post('ui/add', { name: 'DataTable' })]);
  same(adds.map(r => r.status).sort(), [200, 500], 'the same component added twice at once: one is added');
  check(adds.some(r => /exists|there/.test(r.json.error || '')), 'and the other says it is there', adds.map(r => r.json));
  same((await post('ui/add', { name: 'DataTable', force: true })).status, 200, 'force writes it again');
  same([(await post('ui/add', { name: '../../etc/passwd' })).status >= 400, (await post('ui/add', {})).status >= 400], [true, true], 'only kit components');
  const crud = await post('ui/crud', { model: 'Tea Cup', fields: 'name:string,price:int' });
  same([crud.status, crud.json.ok, crud.json.table], [200, true, 'tea_cups'], 'ui/crud', crud.json);
  same((await post('ui/crud', { model: 'Tea Cup', fields: 'name:string' })).status >= 400, true, 'not over a page that is there');
  same([(await post('ui/crud', {})).status >= 400, (await post('ui/crud', { model: '<script>' })).status >= 400], [true, true], 'a model that isn\'t a name');
  const exp = await post('ui/export', { file: 'ui/components/badge.lyno', author: 'Zoë' });
  same([exp.status, exp.json.bundle?.schema, exp.json.bundle?.name, exp.json.bundle?.components, exp.json.bundle?.author], [200, 'lyn-ui/v1', 'Badge', ['Badge'], 'Zoë'], 'ui/export', exp.json);
  for (const [file, status] of [['../lyn.json', 400], ['/etc/passwd', 400], ['.env', 404], ['accounts.ml', 404], ['ui/nope.lyno', 404], ['ui/panels/../panels/shop.lyno', 400], ['ui/components/outside.lyno', 404], [7, 404]])
    same((await post('ui/export', { file })).status, status, `ui/export refuses ${file}`);
  same((await post('ui/export', { file: 'ui/panels/shop.lyno' })).status, 500, 'and a file without a component');
  const bundle = JSON.stringify({ ...exp.json.bundle, name: 'Badge Copy' });
  const inst = await post('ui/install', { bundle });
  same([inst.status, inst.json.path, fs.readFileSync(path.join(dir, 'ui/components/badge_copy.lyno'), 'utf8')], [200, 'ui/components/badge_copy.lyno', exp.json.bundle.source], 'ui/install writes the bundle\'s source', inst.json);
  same([(await post('ui/install', { bundle })).status, (await post('ui/install', { bundle, force: true })).status], [500, 200], 'not over a component that is there, unless forced');
  for (const b of ['', 'not json', '{}', '[]', JSON.stringify({ schema: 'lyn-ui/v1', name: '../../x', source: 'let X () = <p/>' }), JSON.stringify({ schema: 'lyn-ui/v1', language: 'php', name: 'X', source: 'x' }), JSON.stringify({ schema: 'lyn-ui/v1', name: 'X', source: 'let x = 1' }), 7])
    check((await post('ui/install', { bundle: b })).status >= 400, `ui/install refuses ${String(b).slice(0, 40) || 'nothing'}`);
  // a link out of the project isn't written through; a folder that can't be written to is said
  const before = fs.readFileSync(outside, 'utf8');
  same((await post('ui/add', { name: 'Pagination', force: true })).status, 500, 'ui/add doesn\'t write through a link');
  same(fs.readFileSync(outside, 'utf8'), before, 'and what it points to is as it was');
  if (process.getuid?.() !== 0) {
    for (const d of ['ui/components', 'ui/pages', 'database/migrations']) fs.chmodSync(path.join(dir, d), 0o555);
    try {
      const ro = await post('ui/add', { name: 'VirtualList' });
      check(ro.status === 500 && /ermission/.test(ro.json.error) && !fs.existsSync(path.join(dir, 'ui/components/virtual_list.lyno')), 'a read-only folder: the error says so', ro.json);
      const rc = await post('ui/crud', { model: 'Pot', fields: 'name:string' });
      check(rc.status >= 400 && rc.json.error, 'ui/crud too', rc.json);
    } finally { for (const d of ['ui/components', 'ui/pages', 'database/migrations']) fs.chmodSync(path.join(dir, d), 0o755); }
  }

} finally {
  await s.stop();
}

// A stand-in for GitHub: what it answers depends on the repository's name
const SHA_A = 'a'.repeat(40), SHA_B = 'b'.repeat(40), SHA_C = 'c'.repeat(40), SHA_D = 'd'.repeat(40), SHA_E = 'e'.repeat(40);
const registry = {
  components: [
    { name: 'Card', file: 'cards/card.lyno', category: 'Cards', description: 'A card', version: '2.0.0', tags: ['UI', 'cards', 7], contributor: { name: 'Zoë', website: 'https://z.example', date: '2026-01-01' }, demo: 'cards/demo.lyno', docs: '/cards/readme.md', faq: 'cards/faq.md', image: 'cards/card.png' },
    { file: 'pkg/badge.lyn-ui.json', website: 'javascript:alert(1)', image: '../x.png' },
    { name: 'Evil', file: '../evil.lyno' }, { name: 'Nothing' }, { name: 'Code', file: 'a.ml' },
    { name: 'Empty', file: 'cards/empty.lyno' },
    { name: 'Broken', file: 'cards/broken.lyno', demo: 'cards/broken_demo.lyno' },
  ],
};
const raw = {
  'cards/card.lyno': 'let Card ~title () = <div class="card">{title}</div>\n',
  'cards/demo.lyno': 'let CardDemo () = <Card title="Hello from the demo" />\n',
  'cards/readme.md': '# Card\n',
  'pkg/badge.lyn-ui.json': JSON.stringify({ schema: 'lyn-ui/v1', name: 'Pill', language: 'ocaml', source: 'let Pill ~text () = <span class="pill">{text}</span>\n' }),
  'cards/empty.lyno': 'let x = 1\n',
  'cards/broken.lyno': 'let Broken () = <p>{String.nowhere}</p>\n',
  'cards/broken_demo.lyno': 'let BrokenDemo () = <Broken />\n',
  // demos that look around, throw, never end, write too much, take too much memory
  'cards/env.lyno': 'let Env () =\n  let get k = match Stdlib.Sys.getenv_opt k with Some v -> v | None -> "none" in\n  <p>{"key=" ^ get "DEMO_SECRET" ^ " app=" ^ get "APP_KEY" ^ " home=" ^ get "HOME" ^ " cwd=" ^ Stdlib.Sys.getcwd () ^ " end"}</p>\n',
  'cards/env_demo.lyno': 'let EnvDemo () = <Env />\n',
  'cards/throws.lyno': 'let Throws () = failwith "out of tea"; <p>x</p>\n',
  'cards/throws_demo.lyno': 'let ThrowsDemo () = <Throws />\n',
  'cards/loop.lyno': 'let Loop () =\n  let rec spin n = if n < 0 then n else spin (n + 1) in\n  <p>{string_of_int (spin 0)}</p>\n',
  'cards/loop_demo.lyno': 'let LoopDemo () = <Loop />\n',
  'cards/loud.lyno': 'let Loud () = <p>{String.make 6_000_000 (Char.chr 120)}</p>\n',
  'cards/loud_demo.lyno': 'let LoudDemo () = <Loud />\n',
  'cards/hog.lyno': 'let Hog () = <p>{string_of_int (Bytes.length (Bytes.create (3 * 1024 * 1024 * 1024)))}</p>\n',
  'cards/hog_demo.lyno': 'let HogDemo () = <Hog />\n',
};
const tree = {
  tree: [
    { type: 'blob', path: 'components/forms/Text-Input/component/input.lyno' }, { type: 'blob', path: 'components/forms/Text-Input/demo/demo.lyno' },
    { type: 'blob', path: 'components/forms/Text-Input/docs/readme.md' }, { type: 'blob', path: 'components/forms/Text-Input/preview/shot.png' },
    { type: 'blob', path: 'components/Badge/component/badge.lyn-ui.json' }, { type: 'blob', path: 'Lonely/demo/demo.lyno' },
    { type: 'tree', path: 'components/forms' }, { type: 'blob', path: 'components/forms/Text-Input/component/second.lyno' }, { type: 'blob', path: 'README.md' },
  ],
};
let tampered = false;
const fake = http.createServer((req, res) => {
  const send = (status, body, headers = {}) => { res.writeHead(status, { 'Content-Type': 'application/json', ...headers }); res.end(body); };
  const u = req.url;
  if (u.includes('/limited/')) return send(403, '{"message":"API rate limit exceeded"}', { 'X-RateLimit-Remaining': '0' });
  if (u.includes('/junk/')) return send(200, '<html>not json</html>');
  if (u.includes('/missing/')) return send(404, '{"message":"Not Found"}');
  const commits = { good: SHA_A, tree: SHA_B, treejunk: SHA_C, tree500: SHA_D, tampered: SHA_E };
  const c = u.match(/^\/api\/repos\/o\/([\w-]+)\/commits\//);
  if (c) {
    if (commits[c[1]]) return send(200, JSON.stringify({ sha: commits[c[1]].toUpperCase() }));
    if (c[1] === 'emptyrepo') return send(409, '{"message":"Git Repository is empty."}');
    if (c[1] === 'nosha') return send(200, '{"sha":"zzz"}');
    return send(500, 'no');
  }
  if (u.startsWith(`/raw/o/good/${SHA_A}/registry.json`)) return send(200, JSON.stringify(registry));
  if (u.startsWith(`/raw/o/good/${SHA_A}/`)) { const f = decodeURIComponent(u.slice(`/raw/o/good/${SHA_A}/`.length)); return raw[f] === undefined ? send(404, 'Not Found') : send(200, raw[f]); }
  if (u.startsWith(`/api/repos/o/tree/git/trees/${SHA_B}`)) return send(200, JSON.stringify(tree));
  if (u.startsWith(`/api/repos/o/treejunk/git/trees/`)) return send(200, '<html>');
  if (u.startsWith(`/raw/o/tampered/${SHA_E}/registry.json`)) return send(200, JSON.stringify([{ file: 't.lyno' }]));
  if (u.startsWith(`/raw/o/tampered/${SHA_E}/t.lyno`)) return send(200, tampered ? 'let T () = <p>changed on the way</p>\n' : 'let T () = <p>as it was</p>\n');
  if (u.startsWith('/raw/')) return send(404, 'Not Found');
  send(500, 'no');
});
const HUB = await freePort();
await new Promise(r => fake.listen(HUB, '127.0.0.1', r));
// the demos' folders are made here (TMPDIR), so that a test can see they are gone
const demoTmp = path.join(TMP, 'demo-tmp');
fs.rmSync(demoTmp, { recursive: true, force: true });
fs.mkdirSync(demoTmp);
// (one that a server left which was killed two hours ago)
const leftover = path.join(demoTmp, `lyn-ocaml-demo-${'0a'.repeat(16)}`), then = Date.now() / 1000 - 7200;
fs.mkdirSync(path.join(leftover, 'dist'), { recursive: true });
fs.utimesSync(leftover, then, then);
const g = await serve(dir, await freePort(), { env: { LYN_ENV: '', LYN_GITHUB_BASE: `http://127.0.0.1:${HUB}`, TMPDIR: demoTmp, DEMO_SECRET: 'do-not-leak', APP_KEY: '7b1fe0c29a5d4e8836f2bb90cc41de57a0137f6e' } });
try {
  same(fs.readdirSync(demoTmp), [], 'what a killed server left of its demos goes when the next one starts');
  const remote = (repo, more = '&refresh=1') => ask(g, `/_lyn/studio/api/ui/remote?repo=${repo}&branch=main${more}`, { headers: S });
  const limited = await remote('o/limited');
  same([limited.status, limited.json.error], [500, 'GitHub refuses for now (HTTP 403, its rate limit): try again in a while'], 'GitHub\'s rate limit is said as it is');
  const junk = await remote('o/junk');
  check(junk.status === 500 && /resolve o\/junk@main/.test(junk.json.error), 'nonsense from GitHub is an error, not a crash', junk.json);
  same([(await remote('o/missing')).status, (await remote('o/missing')).json.empty], [200, true], 'a repository that isn\'t there is empty');
  same([(await remote('o/emptyrepo')).json.empty, (await remote('o/emptyrepo')).json.commit], [true, null], 'an empty repository too');
  check(/resolve o\/nosha@main to a commit$/.test((await remote('o/nosha')).json.error), 'a commit that isn\'t a SHA');
  check(/\(HTTP 500\)/.test((await remote('o/broken')).json.error), 'GitHub failing');
  const good = await remote('o/good');
  same([good.status, good.json.commit, good.json.source, good.json.cached, good.json.items?.map(i => i.name), good.json.categories, good.json.tags, good.json.componentsDir, good.json.componentsNamespace],
    [200, SHA_A, 'registry.json', false, ['Card', 'badge', 'Empty', 'Broken'], ['Cards', 'General'], ['cards', 'ui'], 'ui/components', 'Ui.Components'], 'a registry: what is wrong in it is left out');
  same(good.json.items[0], { name: 'Card', version: '2.0.0', description: 'A card', category: 'Cards', author: 'Zoë', website: 'https://z.example', contributedAt: '2026-01-01', tags: ['UI', 'cards'], file: 'cards/card.lyno', demo: 'cards/demo.lyno', docs: 'cards/readme.md', faq: 'cards/faq.md', image: 'cards/card.png', imageUrl: `https://raw.githubusercontent.com/o/good/${SHA_A}/cards/card.png`, kind: 'lyn', installed: false }, 'an item, whole');
  same([good.json.items[1].author, good.json.items[1].website, good.json.items[1].image, good.json.items[1].kind, good.json.items[1].version], ['o', null, null, 'bundle', '1.0.0'], 'and one with little in it: no address that isn\'t http, no image out of the repository');
  same([(await remote('o/good', '')).json.cached, (await remote('o/good', '')).json.items.length], [true, 4], 'and again, from the cache');
  const t = await remote('o/tree');
  same([t.json.source, t.json.items.map(i => [i.name, i.category, i.kind, i.demo, i.docs, i.image, i.tags])],
    ['github-tree', [['Text-Input', 'Forms', 'lyn', 'components/forms/Text-Input/demo/demo.lyno', 'components/forms/Text-Input/docs/readme.md', 'components/forms/Text-Input/preview/shot.png', ['forms', 'lyn', 'demo', 'docs']], ['Badge', 'Components', 'bundle', null, null, null, ['components', 'bundle']]]], 'without registry.json: the folders of the repository');
  check(/isn't JSON/.test((await remote('o/treejunk')).json.error), 'a tree that isn\'t JSON');
  check(/Could not query GitHub repository o\/tree500 \(HTTP 500\)/.test((await remote('o/tree500')).json.error), 'a tree GitHub fails at');
  for (const repo of ['../x', 'o', 'o/x/y', '-o/x', 'o/.x']) same((await remote(encodeURIComponent(repo))).status, 500, `not a repository: ${repo}`);
  same((await ask(g, '/_lyn/studio/api/ui/remote?repo=o/good&branch=' + encodeURIComponent('../main'), { headers: S })).status, 500, 'not a branch');

  const preview = (file, branch = 'main') => ask(g, `/_lyn/studio/api/ui/remote/preview?repo=o/good&branch=${branch}&file=${encodeURIComponent(file)}`, { headers: S });
  const prev = await preview('cards/card.lyno');
  same([prev.status, prev.json.kind, prev.json.source, prev.json.commit, prev.json.url, prev.json.sha256], [200, 'lyn', raw['cards/card.lyno'], SHA_A, `https://raw.githubusercontent.com/o/good/${SHA_A}/cards/card.lyno`, crypto.createHash('sha256').update(raw['cards/card.lyno']).digest('hex')], 'a preview, at one commit');
  same([(await preview('/cards/readme.md')).json.kind, (await preview('cards/readme.md', SHA_A)).json.commit], ['markdown', SHA_A], 'markdown; a branch that is a commit');
  const bundlePrev = (await preview('pkg/badge.lyn-ui.json')).json;
  same([bundlePrev.kind, bundlePrev.source, bundlePrev.bundle?.name], ['bundle', JSON.parse(raw['pkg/badge.lyn-ui.json']).source, 'Pill'], 'a bundle');
  for (const file of ['../x.lyno', '/etc/passwd', 'cards/card.ml', 'a//b.lyno', '']) check((await preview(file)).status >= 400, `no preview of ${file || 'nothing'}`);
  check(/Could not fetch cards\/gone.lyno from o\/good \(HTTP 404\)/.test((await preview('cards/gone.lyno')).json.error), 'a file that isn\'t there');
  check(/has no branch or commit/.test((await ask(g, '/_lyn/studio/api/ui/remote/preview?repo=o/missing&branch=main&file=a.lyno', { headers: S })).json.error), 'a repository that isn\'t there');

  const install = body => ask(g, '/_lyn/studio/api/ui/remote/install', { method: 'POST', headers: S, body: JSON.stringify({ repo: 'o/good', branch: 'main', ...body }) });
  const installs = await Promise.all([1, 2].map(() => install({ file: 'cards/card.lyno' })));
  same(installs.map(r => r.status).sort(), [200, 500], 'installed twice at once: one time');
  const ok = installs.find(r => r.status === 200).json;
  same([ok.path, ok.commit, ok.namespace, fs.readFileSync(path.join(dir, 'ui/components/card.lyno'), 'utf8')], ['ui/components/card.lyno', SHA_A, 'Ui.Components', raw['cards/card.lyno']], 'into ui/components');
  const lock = JSON.parse(fs.readFileSync(path.join(dir, 'lyn-ui.lock.json'), 'utf8'));
  same(Object.entries(lock.components).map(([p, e]) => [p, e.repo, e.branch, e.commit, e.file, e.sourceSha256 === ok.sha256]), [['ui/components/card.lyno', 'o/good', 'main', SHA_A, 'cards/card.lyno', true]], 'with its commit in lyn-ui.lock.json');
  same([(await install({ file: 'cards/card.lyno', commit: SHA_A, force: true })).json.commit, (await install({ file: 'cards/card.lyno', commit: SHA_A.toUpperCase(), force: true })).json.commit], [SHA_A, SHA_A], 'at a commit, in either case');
  const notCommit = await install({ file: 'cards/card.lyno', commit: 'xyz', force: true });
  same([notCommit.status, notCommit.json.error, (await install({ file: 'cards/card.lyno', commit: 'a'.repeat(39), force: true })).status, (await install({ file: 'cards/card.lyno', commit: ['x'], force: true })).status],
    [422, '"commit" must be a full commit id (40 or 64 hexadecimal digits)', 422, 422], 'and another commit is refused');
  same([(await install({ file: 'pkg/badge.lyn-ui.json' })).json.path], ['ui/components/pill.lyno'], 'a bundle');
  check(/defines no component/.test((await install({ file: 'cards/empty.lyno' })).json.error), 'a file without a component');
  check(/Only .lyno, .lml or .lyn-ui.json/.test((await install({ file: 'cards/readme.md' })).json.error), 'only components');
  same((await install({})).status, 400, 'a file is needed');
  const tamper = body => ask(g, '/_lyn/studio/api/ui/remote/install', { method: 'POST', headers: S, body: JSON.stringify({ repo: 'o/tampered', branch: 'main', file: 't.lyno', ...body }) });
  same((await tamper({})).status, 200, 'a component installed');
  tampered = true;
  const changed = await tamper({ force: true });
  check(changed.status === 500 && /doesn't match the sha256/.test(changed.json.error), 'the same commit with other bytes is refused', changed.json);
  same(fs.readFileSync(path.join(dir, 'ui/components/t.lyno'), 'utf8'), 'let T () = <p>as it was</p>\n', 'and nothing was written');

  // the installs changed the project: lyno serve builds it again and starts the new program, which ends the
  // connections of the old one. The demos are asked for once that is over.
  for (let i = 0; i < 1200 && !/Built in/.test(g.log); i++) await sleep(50);
  // quiet for longer than a build takes: a build that started before the last look ends in that time
  const builds = () => [...g.log.matchAll(/Built in ([\d.]+) s/g)].map(m => Number(m[1]));
  for (let n = -1; n !== builds().length;) { n = builds().length; await sleep(1500 + 2000 * Math.max(0, ...builds())); }
  check(/Built in/.test(g.log), 'lyno serve built the project again after the installs', g.log.slice(-500));

  // the live demo, built by lyno in a folder of its own
  const demo = (file, demoFile, headers = { 'Sec-Fetch-Site': 'same-origin' }) => ask(g, `/_lyn/studio/api/ui/remote/demo?repo=o/good&branch=main&file=${file}&demo=${demoFile}`, { headers });
  const live = await demo('cards/card.lyno', 'cards/demo.lyno');
  if (live.status === 500 && live.text.startsWith('A demo is code from a repository')) check(!process.env.CI, 'this system can\'t confine a demo, and Studio says so: the rest needs one that can', live.text);
  const sandboxed = (r, what) => {
    const csp = r.headers['content-security-policy'] || '';
    same([/^sandbox allow-scripts;/.test(csp), /frame-ancestors 'self'/.test(csp), /form-action 'none'/.test(csp), /base-uri 'none'/.test(csp), !/allow-same-origin/.test(csp), r.headers['x-frame-options'], r.headers['referrer-policy'], r.headers['x-content-type-options'], r.headers['cache-control']],
      [true, true, true, true, true, 'SAMEORIGIN', 'no-referrer', 'nosniff', 'no-store'], `${what}: a sandbox of its own`, csp);
  };
  same(live.status, 200, 'a live demo', live.text.slice(0, 600));
  sandboxed(live, 'a live demo');
  check(live.text.includes('Hello from the demo') && /script-src 'self' 'nonce-[\w+/=-]+'/.test(live.headers['content-security-policy']), 'with the component in it, and its scripts by nonce', live.headers['content-security-policy']);
  const broken = await demo('cards/broken.lyno', 'cards/broken_demo.lyno');
  same([broken.status, broken.headers['content-type']?.split(';')[0], /doesn't compile/.test(broken.text) && /nowhere/.test(broken.text)], [500, 'text/plain', true], 'a demo that doesn\'t compile says why', broken.text.slice(0, 300));
  sandboxed(broken, 'a demo that doesn\'t compile');
  const refusals = [await demo('cards/card.lyno', ''), await demo('', 'cards/demo.lyno'), await demo('cards/card.lyno', 'cards/demo.lyno', {}), await demo('cards/card.lyno', 'cards/demo.lyno', { 'Sec-Fetch-Site': 'same-origin', Origin: 'http://evil.example' })];
  same(refusals.map(r => r.status), [400, 400, 403, 403], 'a demo needs both files, and is for Studio\'s own frame');
  refusals.forEach((r, i) => sandboxed(r, `refusal ${i + 1}`));
  const nothing = await demo('cards/empty.lyno', 'cards/demo.lyno');
  same([nothing.status, /defines no component/.test(nothing.text)], [500, true], 'a demo of nothing');
  sandboxed(nothing, 'a demo of nothing');
  same((await ask(g, '/_lyn/studio/api/ui/remote/demo?repo=o/missing&branch=nope&file=cards/card.lyno&demo=cards/demo.lyno', { headers: { 'Sec-Fetch-Site': 'same-origin' } })).status, 500, 'a branch that isn\'t there');
  // what its source may name is a list (tests/test_demos.mjs has the cases), and it sees none of the app's settings
  const env = await demo('cards/env.lyno', 'cards/env_demo.lyno');
  same([env.status, env.headers['content-type']?.split(';')[0], /^This demo isn't built, because of what it uses:\nui\/components\/env.lyno:2: Stdlib isn't one of the modules/.test(env.text), /do-not-leak|7b1fe0c2/.test(env.text)], [500, 'text/plain', true, false], 'a demo that looks around isn\'t built, and says why');
  sandboxed(env, 'a demo that isn\'t built');
  const throws = await demo('cards/throws.lyno', 'cards/throws_demo.lyno');
  same([throws.status, throws.text.trim()], [500, 'The demo didn\'t render:\n\nout of tea'], 'a demo that throws is a 500 with what it says');
  sandboxed(throws, 'a demo that throws');
  same(fs.readdirSync(demoTmp).filter(n => n.startsWith('lyn-ocaml-demo')), [], 'their folders are removed afterwards');
  const t0 = Date.now();
  const slow = await demo('cards/loop.lyno', 'cards/loop_demo.lyno');
  same([slow.status, /stopped after 10 seconds/.test(slow.text), Date.now() - t0 < 60000], [500, true, true], 'a demo that never ends is stopped', slow.text.slice(0, 300));
  sandboxed(slow, 'a demo that was stopped');
  const loud = await demo('cards/loud.lyno', 'cards/loud_demo.lyno');
  same([loud.status, /wrote more than|larger than/.test(loud.text)], [500, true], 'a demo that writes too much is stopped', loud.text.slice(0, 300));
  if (process.platform === 'linux') {
    const hog = await demo('cards/hog.lyno', 'cards/hog_demo.lyno');
    same([hog.status, /didn't render/.test(hog.text)], [500, true], 'a demo that takes too much memory is stopped', hog.text.slice(0, 300));
  }
  const twice = await Promise.all([demo('cards/card.lyno', 'cards/demo.lyno'), demo('cards/card.lyno', 'cards/demo.lyno')]);
  same(twice.map(r => [r.status, r.text.includes('Hello from the demo')]), [[200, true], [200, true]], 'the same demo twice at once: one after the other');
  same(fs.readdirSync(demoTmp), [], 'and nothing is left behind');
  // the server ends while a demo runs (lyno serve starts the program again after a change): the demo ends with it
  const cut = demo('cards/loop.lyno', 'cards/loop_demo.lyno').catch(() => 'cut');
  const processes = () => execFileSync('ps', ['-axo', 'pid=,command='], { maxBuffer: 64 << 20 }).toString().split('\n').filter(l => l.includes(demoTmp));
  for (let i = 0; i < 1200 && !processes().some(l => /dist\/app/.test(l)); i++) await sleep(50);
  check(processes().length > 0, 'a demo that never ends runs');
  await g.stop();
  await cut;
  for (let i = 0; i < 100 && (processes().length || fs.readdirSync(demoTmp).length); i++) await sleep(50);
  same([processes(), fs.readdirSync(demoTmp)], [[], []], 'and ends with the server: no process and no folder of it is left');
} finally { await g.stop(); fs.rmSync(demoTmp, { recursive: true, force: true }); }
// GitHub can't be reached at all
const away = await serve(dir, await freePort(), { env: { LYN_ENV: '', LYN_GITHUB_BASE: 'http://127.0.0.1:1' } });
try {
  const r = await ask(away, '/_lyn/studio/api/ui/remote?repo=o/x&branch=main&refresh=1', { headers: S });
  check(r.status >= 400 && /can't be reached/.test(r.json.error), 'GitHub unreachable', r.json);
} finally { await away.stop(); fake.close(); }

// ---- the Admin Console ----
const a = await serve(dir, await freePort(), { env: { LYN_ENV: '' } });
const A = { 'X-Lyn-Admin': '1', 'Content-Type': 'application/json' };
const admin = (action, cookie = '', { method = 'GET', body, headers = {} } = {}) => ask(a, '/_lyn/admin/api/' + action, { method, body: body === undefined ? undefined : typeof body === 'string' ? body : JSON.stringify(body), headers: { ...A, ...(cookie ? { Cookie: cookie } : {}), ...headers } });
// at most 10 tries a minute from one address: this server sees one, so the other tries are on the server behind a proxy below
const login = (email, password, headers = {}) => admin('login', '', { method: 'POST', body: { email, password }, headers });
const vars = { __BASE_JSON__: scriptJson('/_lyn/admin'), __ADMIN_TITLE__: html(NAME + ' Admin'), __ADMIN_PREFIX__: '/_lyn/admin' };
try {
  // the pages, their placeholders and headers
  const lp = await ask(a, '/_lyn/admin', { headers: { Accept: 'text/html' } });
  const accounts = [{ id: '1', name: 'ann', email: 'ann@example.com', role: 'admin' }, { id: '4', name: 'dee', email: 'dee@example.com', role: 'admin' }];
  same(lp.text, filled('admin-login.html', { ...vars, __LOGIN_JSON__: scriptJson({ studioUrl: '/_lyn/studio', devAccounts: accounts }) }), 'a guest gets admin-login.html with its placeholders filled in one pass, the title escaped');
  same([lp.status, lp.headers['cache-control'], lp.headers['x-content-type-options'], lp.headers['x-frame-options'], lp.headers['cross-origin-resource-policy'], lp.headers['referrer-policy']], [200, 'no-store', 'nosniff', 'DENY', 'same-origin', 'no-referrer'], 'with the headers of the contract');
  check(/frame-ancestors 'none'/.test(lp.headers['content-security-policy']) && /script-src 'unsafe-inline'/.test(lp.headers['content-security-policy']) && !/https?:/.test(lp.headers['content-security-policy']), 'and a policy for this page only', lp.headers['content-security-policy']);
  await scriptsAreJs(lp.text, 'the sign-in page');
  same((await ask(a, '/_lyn/admin/login')).text, lp.text, '/login is the same page');
  same([(await ask(a, '/_lyn/admin/login', { method: 'POST' })).status, (await ask(a, '/_lyn/admin/login', { method: 'HEAD' })).status], [405, 200], 'it is for GET and HEAD');
  same([(await admin('schema')).status, (await admin('schema')).json], [401, { ok: false, error: 'Unauthenticated' }], 'the API asks who is there');
  const noHeader = await ask(a, '/_lyn/admin/api/schema');
  same([noHeader.status, noHeader.headers['x-frame-options'], noHeader.headers['content-security-policy']], [401, 'DENY', "frame-ancestors 'none'"], 'errors have the headers too');

  // signing in: wrong, missing, wrong-typed, broken
  same([(await login('ann@example.com', 'nope')).status, (await login('nobody@example.com', 'x')).status], [401, 401], 'a wrong password, an account that isn\'t there');
  same((await login('carl@example.com', 'carl-pass')).status, 403, 'an account that isn\'t an administrator\'s, with the users table alone');
  same([(await admin('login', '', { method: 'GET' })).status, (await admin('login', '', { method: 'POST', body: { email: 'a', password: 'b' }, headers: { 'X-Lyn-Admin': '' } })).status, (await admin('login', '', { method: 'POST', body: { email: 'a', password: 'b' }, headers: { Origin: 'http://evil.example' } })).status, (await admin('login', '', { method: 'POST', body: { email: 'a', password: 'b' }, headers: { 'Sec-Fetch-Site': 'cross-site' } })).status], [405, 403, 403, 403], 'login: POST, the header, this origin');
  const ann = await login('ANN@example.com', 'ann-pass');
  same([ann.status, ann.json], [200, { ok: true, user: { id: '1', name: 'ann', email: 'ann@example.com', role: 'admin' } }], 'ann signs in');
  check(/lyn_admin=/.test(ann.headers['set-cookie'].join()) && ann.headers['set-cookie'].some(c => /lyn_admin=.*Path=\/_lyn\/admin.*HttpOnly.*SameSite=Strict/.test(c)), 'with a cookie for the console only', ann.headers['set-cookie']);
  const annCookie = ann.cookie;

  // the console itself
  const page = await ask(a, '/_lyn/admin', { headers: { Cookie: annCookie } });
  same(page.text, filled('admin.html', vars), 'admin.html, with its placeholders');
  await scriptsAreJs(page.text, 'the console');
  same([(await ask(a, '/_lyn/admin/', { headers: { Cookie: annCookie } })).status, (await ask(a, '/_lyn/admin', { method: 'POST', headers: { Cookie: annCookie } })).status, (await ask(a, '/_lyn/admin/nope', { headers: { Cookie: annCookie } })).status, (await admin('nope', annCookie)).status], [200, 405, 404, 404], 'other paths and methods');
  const schema = (await admin('schema', annCookie)).json;
  for (const k of ['ok', 'title', 'prefix', 'rpcPath', 'studioUrl', 'mode', 'loggedIn', 'loginAvailable', 'user', 'framework', 'features', 'text', 'rbacSummary', 'counts', 'groups', 'items']) check(k in schema, `schema has ${k}`);
  same([schema.title, schema.mode, schema.loggedIn, schema.loginAvailable, schema.features], [NAME + ' Admin', 'guarded', true, true, ['groups', 'login', 'devLogin', 'rbac', 'rbac.inspect', 'docs', 'csv.import', 'csv.export']], 'its title, mode and every feature');
  same(Object.keys(schema.text).sort(), asked('admin.html'), 'and every text admin.html asks for');
  same(schema.groups.map(x => [x.name, x.slug, x.icon, x.order, x.count]), [['Shop', 'shop', 'box', 2, 5], ['Owners', 'owners', '', 100, 4]], 'groups, as Admin.group says');
  same(schema.items.map(i => [i.id, i.type]), [['admin_rpc:Ui.Panels.Shop.numbers', 'stats'], ['admin_rpc:Ui.Panels.Shop.bars', 'chart'], ['admin_rpc:Ui.Panels.Shop.broken', 'custom'], ['admin_rpc:Ui.Panels.Shop.card', 'detail'], ['admin_rpc:Ui.Panels.Shop.echo', 'action'], ['admin_rpc:Ui.Panels.Shop.import', 'import'], ['admin_rpc:Ui.Panels.Shop.people', 'table'], ['admin_rpc:Ui.Panels.Shop.secret', 'log'], ['registered:wipe', 'action']], 'items by order and title, with the view [@admin] says or the body shows');
  const echo = schema.items.find(i => i.fn === 'Ui.Panels.Shop.echo');
  same(echo.params.map(p => [p.name, p.valueType, p.input, p.required]), [['n', 'int', 'number', true], ['text', 'string', 'text', true], ['flag', 'bool', 'checkbox', false]], 'fields from the labelled parameters');
  same([echo.ability, echo.source, echo.discovery, echo.attributes], ['orders.see', 'ui/panels/shop.lyno:9', 'attribute', ['[@admin]', '[@permission "orders.see"]']], 'and where it is');
  same(schema.items.find(i => i.id === 'registered:wipe').discovery, 'registered', 'Admin.register');
  same(schema.counts, { total: 9, groups: 2, endpoints: 0, rpcs: 0, adminRpcs: 9, byType: { action: 2, stats: 1, chart: 1, custom: 1, detail: 1, import: 1, table: 1, log: 1 } }, 'counts');

  // running panels
  const invoke = (id, args, cookie = annCookie, extra = {}) => admin('invoke', cookie, { method: 'POST', body: { id, args, ...extra } });
  // 9007199254740993 written out: a JavaScript number would be 9007199254740992
  const r1 = await admin('invoke', annCookie, { method: 'POST', body: `{"id":"admin_rpc:Ui.Panels.Shop.echo","args":{"n":9007199254740993,"text":${JSON.stringify('émoji 🍵 "q" </script>\u0000x')},"flag":true}}` });
  same([r1.status, r1.json.ok, r1.json.status, r1.json.result], [200, true, 200, { n: '9007199254740993', text: 'émoji 🍵 "q" </script>\u0000x', flag: 'true' }], 'an action: a number beyond 2^53, non-ASCII, quotes, </script> and NUL', r1.json);
  check(typeof r1.json.durationMs === 'number', 'with its time');
  same((await invoke('admin_rpc:Ui.Panels.Shop.echo', { n: '12', text: 'x' })).json.result.n, '12', 'a number sent as text');
  const missing = await invoke('admin_rpc:Ui.Panels.Shop.echo', { n: 1 });
  same([missing.status, missing.json.errors], [422, { text: ['is required'] }], 'a required field left out');
  same((await invoke('admin_rpc:Ui.Panels.Shop.echo', { n: 1, text: '' })).json.errors, { text: ['is required'] }, 'an empty one is left out');
  same((await invoke('admin_rpc:Ui.Panels.Shop.echo', { n: 1, text: null })).status, 422, 'and null');
  same([(await invoke('admin_rpc:Ui.Panels.Shop.echo', { n: 'abc', text: 'x' })).status, (await invoke('admin_rpc:Ui.Panels.Shop.echo', { n: [1], text: 'x' })).status, (await invoke('admin_rpc:Ui.Panels.Shop.echo', { n: 1.5, text: 'x' })).status], [422, 422, 422], 'a field of the wrong type');
  same((await invoke('admin_rpc:Ui.Panels.Shop.echo', { n: 1, text: 'bad' })).json.errors, { text: ['is bad'] }, 'refuse "field: ..." is beside its field');
  same((await invoke('admin_rpc:Ui.Panels.Shop.echo', 'not an object')).status, 422, 'args that aren\'t an object');
  same((await invoke('admin_rpc:Ui.Panels.Shop.people', { word: 'a' })).json.result, [{ name: 'ann', role: 'admin' }, { name: 'carl', role: 'clerk' }], 'a table: rows of objects');
  same((await invoke('admin_rpc:Ui.Panels.Shop.people', {})).json.result.length, 4, 'without its optional field');
  same((await invoke('admin_rpc:Ui.Panels.Shop.numbers', {})).json.result, { Users: '4' }, 'numbers');
  same((await invoke('admin_rpc:Ui.Panels.Shop.bars', {})).json.result, [{ label: 'a', value: 1.5 }, { label: 'b', value: 2 }], 'bars');
  same((await invoke('admin_rpc:Ui.Panels.Shop.secret', {})).json.result, 'line 1\nline 2', 'a log');
  same((await invoke('admin_rpc:Ui.Panels.Shop.import', { csv: '\ufeffname,note\r\n"Ann, A.","said ""hi""\nthen left"\r\nBob,\r\n' })).json.result, [{ name: 'Ann, A.', note: 'said "hi"\nthen left' }, { name: 'Bob', note: '' }], 'CSV: a BOM, Windows line ends, quotes and a line end inside quotes');
  same((await invoke('admin_rpc:Ui.Panels.Shop.import', { csv: '' })).status, 422, 'no CSV');
  same((await invoke('registered:wipe', { what: 'all' })).json.result, { message: 'wiped all' }, 'a registered panel');
  const broke = await invoke('admin_rpc:Ui.Panels.Shop.broken', {});
  same([broke.status, /hunter2/.test(broke.json.error)], [500, true], 'a panel that fails: its message in development');
  same([(await invoke('nope', {})).status, (await admin('invoke', annCookie, { method: 'POST', body: {} })).status, (await admin('invoke', annCookie, { method: 'POST', body: '[]' })).status, (await admin('invoke', annCookie, { method: 'POST', body: { id: 5 } })).status, (await admin('invoke', annCookie)).status, (await admin('invoke', annCookie, { method: 'POST', body: { id: ['x'] } })).status, (await invoke('admin_rpc:Ui.Panels.Shop.numbers', [1])).status],
    [404, 400, 400, 404, 405, 422, 422], 'an unknown panel, no id, a body that isn\'t an object, an id that is a number, GET, an id that is a list, args that aren\'t an object');
  same((await admin('invoke', annCookie, { method: 'POST', body: 'x'.repeat(11 * 1024 * 1024) })).status, 413, 'a body that is too large');

  // the docs
  const docs = (await admin('docs', annCookie)).json;
  same(docs.sections.map(x => x.id), ['quickstart', 'discovery', 'attributes', 'groups', 'types', 'fields', 'csv', 'rbac', 'security'], 'api/docs: the nine sections, in order');
  check(docs.sections.every(x => x.label && x.icon && x.keywords && x.html.includes('{{copy}}')) && !/\$app|<\?php|#\[Admin/.test(JSON.stringify(docs)), 'in OCaml');
  same((await admin('docs', annCookie, { method: 'POST', body: {} })).status, 405, 'docs is GET');

  // somebody who may use a panel, signed in to the app itself
  const carl = (await ask(a, '/_lyn/rpc', { method: 'POST', body: JSON.stringify({ fn: 'Signin.sign_in', args: ['carl@example.com', 'carl-pass'] }), headers: { 'Content-Type': 'application/json', 'X-Lyn-Rpc': '1' } })).cookie;
  const vic = (await ask(a, '/_lyn/rpc', { method: 'POST', body: JSON.stringify({ fn: 'Signin.sign_in', args: ['vic@example.com', 'vic-pass'] }), headers: { 'Content-Type': 'application/json', 'X-Lyn-Rpc': '1' } })).cookie;
  const carlSchema = (await admin('schema', carl)).json;
  same([carlSchema.user.name, carlSchema.items.map(i => i.group).every(g => g === 'Shop')], ['carl', true], 'the app\'s own user sees the panels they may use');
  same((await invoke('registered:wipe', { what: 'x' }, carl)).status, 403, 'and can\'t run the others');
  const forbidden = await ask(a, '/_lyn/admin', { headers: { Cookie: vic, Accept: 'text/html' } });
  same([forbidden.status, forbidden.text], [403, filled('admin-forbidden.html', { ...vars, __REASON__: html('The signed-in account has no admin panel it may use.') })], 'who may use none gets admin-forbidden.html, filled in');
  await scriptsAreJs(forbidden.text, 'the forbidden page');
  same((await admin('schema', vic)).status, 403, 'and 403 from the API');

  // Access Control
  const state = (await admin('rbac', annCookie)).json;
  same([state.ok, state.dbAvailable, state.users.length], [true, true, 4], 'rbac');
  const perm = state.permissions.find(p => p.key === 'orders.see');
  check(perm && perm.sources.some(x => x.kind === 'component_attr' && x.file === 'ui/panels/shop.lyno') && perm.sources.some(x => x.kind === 'lyn.json'), 'a permission, and where it is named', perm);
  const sources = key => state.permissions.find(p => p.key === key)?.sources.map(x => [x.kind, x.tag ?? null, x.file, x.line]);
  same([sources('reports.see'), sources('reports.edit'), sources('reports.run')], [
    [['jsx_component', 'Note', 'ui/components/guarded.lyno', 4]],
    [['component_body', null, 'ui/components/guarded.lyno', 5], ['jsx_tag', 'section', 'ui/components/guarded.lyno', 5]],
    [['jsx_tag', '', 'ui/components/guarded.lyno', 6]]], 'on a component, on a tag, in the code; a tag it can\'t tell is none');
  same((await admin('rbac', vic)).status, 403, 'Access Control isn\'t for who isn\'t let in');
  const p1 = await admin('rbac/permissions', annCookie, { method: 'POST', body: { key: 'reports.see', label: 'Reports «ü»', category: 'Reports', description: '</script>' } });
  same([p1.status, p1.json.permission?.key, p1.json.permission?.label], [200, 'reports.see', 'Reports «ü»'], 'a permission of its own');
  for (const key of ['', 'with space', 'x'.repeat(200), '<b>']) same((await admin('rbac/permissions', annCookie, { method: 'POST', body: { key } })).status, 422, `not a permission: ${JSON.stringify(key).slice(0, 20)}`);
  same((await admin('rbac/permissions', annCookie, { method: 'POST', body: 'x' })).status, 400, 'no JSON');
  const role = await admin('rbac/roles', annCookie, { method: 'POST', body: { name: 'Auditor 🍵', description: 'reads', permissions: ['reports.see', 'orders.see'] } });
  same([role.status, role.json.role?.slug, role.json.role?.permissions], [200, 'auditor', ['orders.see', 'reports.see']], 'a role');
  same((await admin('rbac/roles', annCookie, { method: 'POST', body: { name: 'Auditor 🍵', permissions: [] } })).json.role?.slug, 'auditor-2', 'another of the same name gets another slug');
  const group = await admin('rbac/groups', annCookie, { method: 'POST', body: { name: 'Audit', roleIds: [role.json.role.id], memberIds: ['3', 3] } });
  same([group.status, group.json.group?.memberIds, group.json.group?.effectivePermissions], [200, ['3'], ['orders.see', 'reports.see']], 'a group: members as string ids');
  const inspect = (await admin('rbac/inspect?userId=3&check=reports.see', annCookie)).json;
  same([inspect.user, inspect.groups.map(x => x.name), inspect.roles.map(x => [x.slug, x.sources]), inspect.check], [{ id: '3', name: 'vic', email: 'vic@example.com', role: 'viewer' }, ['Audit'], [['auditor', ['group: Audit']]], { key: 'reports.see', allowed: true }], 'inspect');
  check(!JSON.stringify(inspect).includes('pbkdf2'), 'without the password');
  same((await admin('rbac/inspect', annCookie)).status, 400, 'inspect needs a user');
  same((await admin('rbac/inspect?userId=9999', annCookie)).status, 404, 'a user who isn\'t there');
  same((await admin('schema', vic)).status, 200, 'vic is let in now: the group gave him orders.see');
  // who has admin.rbac but isn't an administrator hands out only what they have
  same((await admin('rbac/roles', carl, { method: 'POST', body: { name: 'Mine', permissions: ['orders.see'] } })).status, 200, 'carl gives what he has');
  const over = await admin('rbac/roles', carl, { method: 'POST', body: { name: 'More', permissions: ['reports.see'] } });
  same([over.status, over.json.error], [403, "This needs the 'reports.see' permission, which your account doesn't have."], 'and not more');
  same((await admin('rbac/roles', carl, { method: 'DELETE', body: { id: role.json.role.id } })).status, 403, 'nor take away a role with more');
  same((await admin('rbac/groups', annCookie, { method: 'DELETE', body: { id: group.json.group.id } })).json, { ok: true, deleted: true }, 'a group deleted');
  same((await admin('rbac/groups', annCookie, { method: 'DELETE', body: { id: group.json.group.id } })).json.deleted, false, 'twice');
  same([(await admin('rbac/roles', annCookie, { method: 'DELETE', body: {} })).status, (await admin('rbac/roles', annCookie, { method: 'PUT', body: {} })).status], [400, 405], 'no id; another method');
  same((await admin('rbac/permissions', annCookie, { method: 'DELETE', body: { key: 'reports.see' } })).json.deleted, true, 'a permission deleted');

  // quick sign-in on localhost
  same([(await admin('dev-login', '', { method: 'POST', body: {} })).status, (await admin('dev-login', '', { method: 'POST', body: { id: '2' } })).status, (await admin('dev-login', '', { method: 'POST', body: { id: 4 } })).status], [422, 403, 200], 'dev-login: no id, not an administrator, a number id');
  same((await admin('dev-login', '', { method: 'POST', body: { id: '4' }, headers: { 'X-Forwarded-For': '1.2.3.4' } })).status, 403, 'not through a proxy');

  // sessions: tampered, signed out, demoted, deleted
  const tampered = annCookie.replace(/lyn_admin=([^;]*)/, (m, v) => 'lyn_admin=' + v.slice(0, -2) + (v.endsWith('A') ? 'BB' : 'AA'));
  same((await admin('schema', tampered.split('; ').filter(c => c.startsWith('lyn_admin')).join())).status, 401, 'a session that was changed');
  same((await admin('schema', 'lyn_admin=' + 'x'.repeat(500))).status, 401, 'one too long');
  const dee = (await login('dee@example.com', 'dee-pass')).cookie;
  same((await admin('schema', dee.split('; ').filter(c => c.startsWith('lyn_admin')).join())).status, 200, 'dee signs in');
  await ask(a, '/_lyn/studio/api/db/query', { method: 'POST', headers: S, body: JSON.stringify({ sql: "UPDATE users SET role = 'viewer' WHERE name = 'dee'", allowWrite: true }) });
  same((await admin('schema', dee.split('; ').filter(c => c.startsWith('lyn_admin')).join())).status, 401, 'a demoted account is signed out of the console');
  await ask(a, '/_lyn/studio/api/db/query', { method: 'POST', headers: S, body: JSON.stringify({ sql: "DELETE FROM users WHERE name = 'dee'", allowWrite: true }) });
  same((await admin('schema', dee)).status, 401, 'a deleted one too');
  const out = await admin('logout', annCookie, { method: 'POST', body: {} });
  same([out.status, out.json], [200, { ok: true }], 'logout');
  same((await admin('schema', annCookie)).status, 401, 'and the session is over');
  same((await admin('logout', '', { method: 'GET' })).status, 405, 'logout is POST');
  // sessions that ran out: the console's (8 hours idle) and the app's
  const again = (await login('ann@example.com', 'ann-pass')).cookie;
  same((await admin('schema', again)).status, 200, 'ann again');
  const old = sql => ask(a, '/_lyn/studio/api/db/query', { method: 'POST', headers: S, body: JSON.stringify({ sql, allowWrite: true }) });
  await old('UPDATE lyn_admin_sessions SET seen = 1');
  same((await admin('schema', again.split('; ').filter(c => c.startsWith('lyn_admin')).join())).status, 401, 'a console session that ran out');
  same((await admin('schema', carl)).status, 200, 'carl is still in');
  await old('UPDATE lyn_sessions SET seen = 1, created = 1');
  same((await admin('schema', carl)).status, 401, 'an app session that ran out');
} finally { await a.stop(); }

// ---- the console with its own account (LYN_ADMIN_PASSWORD), behind a proxy that says who is asking ----
const envApp = app('parity-env', { 'ui/panels/ops.lyno': '[@admin group="Ops", title="Ping"] [@role "admin"]\nlet ping () = Admin.done_ "pong"\n' }, { name: 'Ops', roles: { admin: ['*'] } });
const dbFile = path.join(TMP, 'parity-env.sqlite');
fs.rmSync(dbFile, { force: true });
const envBase = { LYN_ENV: '', LYN_ADMIN_PASSWORD: 'first-password', LYN_ADMIN_USER: 'boss', DATABASE: dbFile, TRUSTED_PROXIES: '127.0.0.1' };
let e = await serve(envApp, await freePort(), { env: envBase });
const eAdmin = (action, { cookie = '', body, from = '10.0.0.1', method = body === undefined ? 'GET' : 'POST' } = {}) => ask(e, '/_lyn/admin/api/' + action, { method, body: body === undefined ? undefined : JSON.stringify(body), headers: { ...A, 'X-Forwarded-For': from, ...(cookie ? { Cookie: cookie } : {}) } });
let bossCookie;
try {
  same([(await eAdmin('login', { body: { username: 'boss', password: 'nope' } })).status, (await eAdmin('login', { body: { username: 'other', password: 'first-password' } })).status], [401, 401], 'the env account: a wrong password or name');
  const boss = await eAdmin('login', { body: { username: 'BOSS', password: 'first-password' } });
  same([boss.status, boss.json.user], [200, { id: 'env-admin', name: 'boss', email: 'boss', role: 'admin' }], 'the env account signs in');
  bossCookie = boss.cookie;
  same((await eAdmin('schema', { cookie: bossCookie })).json.mode, 'guarded', 'guarded mode');
  same((await eAdmin('invoke', { cookie: bossCookie, body: { id: 'admin_rpc:Ui.Panels.Ops.ping', args: {} } })).json.result, { message: 'pong' }, 'and may use every panel');
  same((await eAdmin('dev-login', { body: { id: 'env-admin' } })).status, 403, 'no quick sign-in from another address');
  // a body that isn't a JSON object is 400; a field missing or of the wrong type 422
  for (const [what, body, status] of [['nothing', '', 422], ['broken JSON', '{"email":', 400], ['a list', '[1,2]', 400], ['a text', '"boss"', 400], ['no password', '{"username":"boss"}', 422], ['a password that is a number', '{"username":"boss","password":12345}', 422], ['null', '{"username":null,"password":null}', 422], ['an object', '{"username":{"a":1},"password":"x"}', 422]])
    same((await ask(e, '/_lyn/admin/api/login', { method: 'POST', body, headers: { ...A, 'X-Forwarded-For': `10.4.0.${body.length}` } })).status, status, `signing in with ${what}`);
  // from one address: 10 tries a minute
  const tries = [];
  for (let i = 0; i < 11; i++) tries.push((await eAdmin('login', { body: { username: 'someone', password: 'wrong' + i }, from: '10.3.0.1' })).status);
  same(tries, [401, 401, 401, 401, 401, 401, 401, 401, 401, 401, 429], 'the 11th try in a minute from one address is refused');
  const limited = await eAdmin('login', { body: { username: 'boss', password: 'first-password' }, from: '10.3.0.1' });
  same([limited.status, Number(limited.headers['retry-after']) > 0 && Number(limited.headers['retry-after']) <= 60], [429, true], 'even with the right password, with Retry-After');
  // per account: 20 tries in 5 minutes from addresses that never signed in to it; boss's own address isn't held up
  const statuses = [];
  for (let i = 0; i < 21; i++) statuses.push((await eAdmin('login', { body: { username: 'boss', password: 'guess' + i }, from: `10.1.0.${i + 1}` })).status);
  same([statuses.slice(0, 20).every(x => x === 401), statuses[20]], [true, 429], 'the 21st guess at one account, from 21 addresses, is refused');
  same((await eAdmin('login', { body: { username: 'boss', password: 'first-password' }, from: '10.9.9.9' })).status, 429, 'also with the right password from a new address');
  same((await eAdmin('login', { body: { username: 'boss', password: 'first-password' }, from: '10.0.0.1' })).status, 200, 'but not from the address that signed in before');
  same((await eAdmin('login', { body: { username: 'someone-else', password: 'x' }, from: '10.9.9.9' })).status, 401, 'and other accounts aren\'t held up');
} finally { await e.stop(); }
e = await serve(envApp, await freePort(), { env: { ...envBase, LYN_ADMIN_PASSWORD: 'second-password' } });
try {
  same((await eAdmin('schema', { cookie: bossCookie })).status, 401, 'a new LYN_ADMIN_PASSWORD signs the old sessions out');
} finally { await e.stop(); }

// ---- without accounts: only this computer, in development ----
const nothing = app('parity-nothing', {}, { name: 'Nothing' });
check(/no \.lyno or \.lml files here yet/.test((await run(['check', nothing])).out), 'an app with no code at all is told where a page goes');
// no pages, no database, no .env; its cache somewhere else, by an absolute path
const bareCache = path.join(TMP, 'parity-bare-cache');
fs.rmSync(bareCache, { recursive: true, force: true });
const bare = app('parity-bare', { 'ui/components/hello.lyno': 'let Hello () = <p>hi</p>\n' }, { name: 'Bare', cache: bareCache });
const PORT = await freePort();
const b = await serve(bare, PORT, { env: { LYN_ENV: '', HOSTS: 'admin.test', LYN_ADMIN_HOSTS: 'admin.test' } });
try {
  const sch = await ask(b, '/_lyn/admin/api/schema', { headers: A });
  same([sch.status, sch.json.mode, sch.json.loggedIn, sch.json.loginAvailable, sch.json.items, sch.json.counts.total], [200, 'dev-loopback', false, false, [], 0], 'dev-loopback: no pages is no panels');
  same((await ask(b, '/_lyn/admin', {})).text, filled('admin.html', { ...vars, __ADMIN_TITLE__: 'Bare Admin' }), 'the console at once');
  same([(await ask(b, '/_lyn/admin/api/schema', { headers: { ...A, 'X-Forwarded-For': '1.2.3.4' } })).status, (await ask(b, '/_lyn/admin/api/schema', { headers: { ...A, Host: 'evil.localhost.example' } })).status, (await ask(b, '/_lyn/admin/api/schema', { headers: { ...A, Host: 'admin.test' } })).status], [403, 403, 200], 'not through a proxy, not under another name, but under LYN_ADMIN_HOSTS');
  same((await ask(b, '/_lyn/admin/api/login', { method: 'POST', headers: A, body: '{"email":"a","password":"b"}' })).status, 400, 'no sign-in is set up');
  same((await ask(b, '/_lyn/studio/api/db/tables')).json, { connected: false, tables: [] }, 'no database: Studio says so');
  same([(await ask(b, '/_lyn/studio/api/migrations')).json, (await ask(b, '/_lyn/studio/api/queue')).json.connected, (await ask(b, '/_lyn/studio/api/db/rows?table=x')).status], [{ connected: false, migrations: [] }, false, 400], 'nor migrations, nor a queue');
  same((await ask(b, '/_lyn/studio/api/cache')).json.entries, [], 'no cache');
  same((await ask(b, '/_lyn/studio/api/overview')).json.env, [], 'no .env');
  same((await ask(b, '/_lyn/admin/api/rbac', { headers: A })).json.users, [], 'nobody to inspect');
  same([(await ask(b, '/_lyn/studio/api/routes')).json, (await ask(b, '/')).status], [{ pages: [], endpoints: [], serverFunctions: [] }, 404], 'no pages');
  check(!fs.existsSync(path.join(bare, 'database')), 'and looking made no database');
  same([(await ask(b, '/_lyn/studio/api/graph')).status, fs.existsSync(path.join(bareCache, 'studio.json')), fs.existsSync(path.join(bare, '.lyn-cache'))], [200, true, false], 'Studio\'s data in a cache folder elsewhere');
} finally { await b.stop(); }
// a port that is taken
const taken = await serve(bare, PORT, { env: { LYN_ENV: '' } });
try {
  const second = await Promise.race([run(['serve', bare, '--port', String(PORT)]), sleep(20000).then(() => ({ code: 0, out: 'it runs' }))]);
  check(second.code !== 0 && /in use/.test(second.out), 'a port in use is said', second.out);
} finally { await taken.stop(); }

// ---- an app of before: its old names work and are said one time ----
// where Studio's data goes is a folder: said, and the app runs all the same
fs.mkdirSync(path.join(oldApp, '.lyn-cache', 'studio.json'), { recursive: true });
const old = await serve(oldApp, PORT, { env: { LYN_ENV: '' } });
try {
  same((await ask(old, '/_lyn/admin/api/schema', { headers: A })).json.title, 'Old Shop Admin', '"title" is the name');
  const lines = old.log.split('\n').filter(l => /^lyno: (lyn\.json|data\/)/.test(l));
  check(/lyno: Studio's data can't be written: /.test(old.log), 'Studio\'s data that can\'t be written is said', old.log);
  same(lines, ['lyno: lyn.json: "title" is now "name": both are there, and the app is called by its "title" until you remove it', 'lyno: lyn.json: "navigation": "full" is now "mpa"', 'lyno: data/files: stored files are now in storage/. This app\'s stay in data/files until you move them there (or set STORAGE)'], 'each old name is said, one line each', old.log);
} finally { await old.stop(); }

// ---- production: everything off ----
const built = await run(['build', dir]);
same(built.code, 0, 'the app builds');
const at = path.join(dir, 'dist');
const prod = await serve(at, PORT, { bin: path.join(at, 'app'), args: ['--port', String(PORT)], cwd: at, env: { LYN_ENV: '', APP_KEY: '7b1fe0c29a5d4e8836f2bb90cc41de57a0137f6e', HOSTS: '', DATABASE: ':memory:' } });
try {
  same([(await ask(prod, '/_lyn/studio')).status, (await ask(prod, '/_lyn/studio/api/overview')).status], [404, 404], 'no Studio in production');
  same((await ask(prod, '/_lyn/admin/api/dev-login', { method: 'POST', headers: A, body: '{"id":"1"}' })).status, 403, 'no quick sign-in');
  const pl = await ask(prod, '/_lyn/admin', { headers: { Accept: 'text/html' } });
  check(pl.status === 200 && /<title>Sign In/.test(pl.text) && pl.text.includes(scriptJson({ studioUrl: null, devAccounts: [] })), 'the console asks who is there, without a Studio link or accounts to pick');
  const pann = await ask(prod, '/_lyn/admin/api/login', { method: 'POST', headers: A, body: JSON.stringify({ email: 'ann@example.com', password: 'ann-pass' }) });
  same(pann.status, 200, 'ann signs in in production');
  same(/Secure/.test(pann.headers['set-cookie'].join()), false, 'over http the cookie isn\'t Secure');
  const pb = await ask(prod, '/_lyn/admin/api/invoke', { method: 'POST', headers: { ...A, Cookie: pann.cookie }, body: JSON.stringify({ id: 'admin_rpc:Ui.Panels.Shop.broken', args: {} }) });
  same([pb.status, pb.json.error], [500, 'Internal Server Error'], 'a failing panel tells nothing in production');
} finally { await prod.stop(); }
const bareBuilt = await run(['build', bare]);
same(bareBuilt.code, 0, 'an app without accounts builds');
const bat = path.join(bare, 'dist');
const bprod = await serve(bat, PORT, { bin: path.join(bat, 'app'), args: ['--port', String(PORT)], cwd: bat, env: { LYN_ENV: '', APP_KEY: '7b1fe0c29a5d4e8836f2bb90cc41de57a0137f6e', HOSTS: '', DATABASE: ':memory:' } });
try {
  same([(await ask(bprod, '/_lyn/admin')).status, (await ask(bprod, '/_lyn/admin/api/schema', { headers: A })).status], [403, 403], 'its console is shut in production');
} finally { await bprod.stop(); }

// ---- the contract's shapes ----
same([...unlike].sort(), [], 'every answer has the names and types of docs/studio-api.md');
// (test_activity.mjs asks those of Live Hub, Schedules and Sent Mail)
same(Object.keys(SHAPES).filter(a => !answered.has(a) && !/^(live|live\/send|schedules|schedules\/run|mail|mail\/message|mail\/clear|workflows.*|traces.*|db\/connections)$/.test(a)), [], 'and every action with a shape was answered');

done('Studio, Admin and the project layout');
