// A new app works from the first command: what `lyno new` and `make:crud` print is done here, word by word, and then a
// visitor signs up. Also the names of new files, unknown options, and folders without an app.
// make && node tests/test_new_app.mjs
import fs from 'node:fs';
import path from 'node:path';
import { spawn, spawnSync } from 'node:child_process';
import { ask, check, done, freePort, LYNO, rpc, run, same, serve as start, sleep, TMP } from './lib.mjs';

const serve = async (dir, options) => start(dir, await freePort(), options);

const EXT = '.lyno', at = path.join(TMP, 'new app'); // (a blank in it, so that every printed path needs its quotes)
fs.rmSync(at, { recursive: true, force: true });
fs.mkdirSync(at, { recursive: true });
const sh = (command, cwd = at, env = {}) => { const r = spawnSync('sh', ['-c', command], { cwd, env: { ...process.env, ...env }, encoding: 'utf8', timeout: 300000 }); return { code: r.status, out: r.stdout + r.stderr }; };
/** The lines that a command says to type */
const steps = out => out.split('\n').filter(l => l.startsWith('  ') && !l.includes('UPDATE ')).map(l => l.trim());
const files = dir => fs.readdirSync(dir, { recursive: true }).filter(f => !f.startsWith('.lyn-cache') && fs.statSync(path.join(dir, f)).isFile()).sort();
const json = r => r.json ?? r.text;
const API = 'Ui.Account.';
const KEY = '0123456789abcdef9876543210fedcbaa1b2c3d4e5f60718293a4b5c6d7e8f90';

// ---------------------------------------------------------------------------------------------------------------------
// The four presets: every printed step works
// ---------------------------------------------------------------------------------------------------------------------
const COMMON = ['.env', '.gitignore', 'database/migrations/.gitkeep', 'lyn.json'];
const PAGES = ['public/app.css', 'tests/pages.ml', 'ui/pages/index', 'ui/pages/layout', 'ui/pages/not_found'];
const SIGN_IN = ['database/migrations/2026_01_01_000001_create_users.sql', 'tests/account.ml', 'ui/account', 'ui/pages/dashboard', 'ui/pages/login', 'ui/pages/register'];
const HAS = {
  default: [...COMMON, ...PAGES, ...SIGN_IN, 'database/migrations/2026_01_01_000002_create_notes.sql', 'tests/notes.ml', 'ui/components/note_count', 'ui/components/notes'], minimal: [...COMMON, ...PAGES], api: [...COMMON, 'tests/ping.ml', 'ui/api/ping'],
  saas: [...COMMON, ...PAGES, ...SIGN_IN, 'database/migrations/2026_01_01_000002_create_projects.sql', 'tests/projects.ml', 'ui/pages/projects', 'ui/pages/settings'],
};
for (const [preset, args] of Object.entries({ default: '', minimal: ' --minimal', api: ' --preset=api', saas: ' --saas' })) {
  const name = `it's ${preset}`, dir = path.join(at, name), made = await run(['new', name, ...args.split(' ').filter(Boolean)], { cwd: at });
  check(made.code === 0, `new${args}`, made.out);
  same(files(dir), HAS[preset].map(f => f.startsWith('ui/') ? f + EXT : f).sort(), `new${args}: its files`);
  same(fs.statSync(path.join(dir, '.env')).mode & 0o777, 0o600, `new${args}: only you read .env`);
  const todo = steps(made.out), sign = ['default', 'saas'].includes(preset);
  same([todo.length, todo[0], todo.at(-1).endsWith(' serve'), ], [2, `cd 'it'\\''s ${preset}'`, true], `new${args}: the steps`);
  const before = sh(todo.slice(0, -1).join(' && '));
  check(before.code === 0, `new${args}: the steps before the last one work as printed`, before.out);
  const checked = sh(`${todo[0]} && ${todo.at(-1).replace(/ serve$/, ' check')}`);
  check(checked.code === 0, `new${args}: no mistakes`, checked.out);
  const own = sh(`${todo[0]} && ${todo.at(-1).replace(/ serve$/, ' test')}`);
  check(own.code === 0 && /[1-9] passed, 0 failed/.test(own.out), `new${args}: its own tests pass`, own.out);
  const s = await serve(dir);
  const first = await ask(s, preset === 'api' ? '/api/ping' : '/');
  same(first.status, 200, `new${args}: the address that it names answers`);
  if (preset !== 'api') check(/<title>It(&#39;|&#x27;|')s [A-Z]/.test(first.text), `new${args}: the page has the app's name`, first.text.slice(0, 300));
  else {
    same(json(await ask(s, '/api/greet', { method: 'POST', body: '{"name":"Ann"}', headers: { 'Content-Type': 'application/json' } })), { message: 'Hello, Ann' }, 'api: a POST');
    same((await ask(s, '/api/greet', { method: 'POST', body: '{}', headers: { 'Content-Type': 'application/json' } })).status, 422, 'api: a POST without a name');
  }
  same((await ask(s, '/nowhere')).status, 404, `new${args}: a wrong address`);
  if (sign) await signing(s, preset);
  await s.stop();
  const git = sh('git init -q && git add -A && git status --porcelain', dir);
  check(!/\.env|cache|sqlite|storage/.test(git.out), `new${args}: git takes only the app`, git.out);
}

/** Signing up, in and out, and who sees what */
async function signing(s, preset) {
  for (const p of ['/dashboard', ...(preset === 'saas' ? ['/projects', '/settings'] : [])]) {
    const r = await ask(s, p, { headers: { Accept: 'text/html' } });
    same([r.status, r.headers.location], [303, `/login?next=${encodeURIComponent(p)}`], `${preset}: ${p} needs a sign-in`);
  }
  for (const [why, given] of Object.entries({ 'a short password': ['Ann', 'ann@example.com', 'short12'], 'no address': ['Ann', 'ann', 'long enough'], 'no name': ['', 'ann@example.com', 'long enough'] }))
    { const r = await rpc(s, `${API}register`, given); check(r.status === 422 && !r.cookie, `${preset}: signing up with ${why}`, r.text); }
  const ann = await rpc(s, `${API}register`, ['Ann', 'Ann@example.com', 'long enough']);
  check(ann.status === 200 && ann.cookie, `${preset}: signing up`, ann.text);
  const twice = await rpc(s, `${API}register`, ['Eve', 'ann@example.com', 'another one']);
  check(twice.status === 422 && twice.text.includes('already') && !twice.cookie.includes('='), `${preset}: an address has one account, whatever its capitals`, twice.text);
  const board = await ask(s, '/dashboard', { headers: { Cookie: ann.cookie } });
  check(board.status === 200 && board.text.includes('Hello, Ann'), `${preset}: the dashboard`, board.text.slice(0, 300));
  same([(await ask(s, '/login', { headers: { Cookie: ann.cookie } })).headers.location, (await ask(s, '/register', { headers: { Cookie: ann.cookie } })).headers.location], ['/dashboard', '/dashboard'], `${preset}: who is signed in needs no form`);
  for (const [next, goes] of [['/settings?a=1', '/settings?a=1'], ['//other.example', '/dashboard'], ['https://other.example', '/dashboard'], ['/\t/other.example', '/dashboard'], ['/\\other.example', '/dashboard']])
    same((await ask(s, `/login?next=${encodeURIComponent(next)}`, { headers: { Cookie: ann.cookie } })).headers.location, goes, `${preset}: after /login to ${JSON.stringify(next)}`);
  const wrong = await rpc(s, `${API}sign_in`, ['ann@example.com', 'long enoughx']), nobody = await rpc(s, `${API}sign_in`, ['bob@example.com', 'long enoughx']);
  same([wrong.status, wrong.text, wrong.cookie], [422, nobody.text, nobody.cookie], `${preset}: a wrong password and no account are told the same`);
  if (preset === 'saas') await projects(s, ann.cookie);
  const out = await rpc(s, `${API}sign_out`, [], ann.cookie);
  same((await ask(s, '/dashboard', { headers: { Cookie: out.cookie, Accept: 'text/html' } })).status, 303, `${preset}: signed out`);
  const again = await rpc(s, `${API}sign_in`, ['ann@example.com', preset === 'saas' ? 'quite another' : 'long enough']);
  check(again.status === 200 && again.cookie, `${preset}: signed in again`, again.text);
  let limited = 0;
  for (let i = 0; i < 12; i++) limited += (await rpc(s, `${API}sign_in`, ['ann@example.com', `guess ${i}`])).status === 429;
  check(limited > 0, `${preset}: the tries are counted`);
}

async function projects(s, ann) {
  const P = 'Ui.Pages.Projects.', S = 'Ui.Pages.Settings.';
  for (const [fn, args] of [[`${P}add_project`, ['x']], [`${P}delete_project`, [1]], [`${S}rename_me`, ['x']], [`${S}change_password`, ['long enough', 'quite another']]])
    same((await rpc(s, fn, args)).status, 401, `saas: ${fn} needs a sign-in`);
  const bob = (await rpc(s, `${API}register`, ['Bob', 'bob@example.com', 'long enough'])).cookie;
  const mine = json(await rpc(s, `${P}add_project`, ['Secret plan'], ann)).result;
  same(mine.map(p => p.name), ['Secret plan'], 'saas: a project');
  same((await rpc(s, `${P}add_project`, [''], ann)).status, 422, 'saas: a project without a name');
  check(!(await ask(s, '/projects', { headers: { Cookie: bob } })).text.includes('Secret plan'), "saas: nobody sees another's projects");
  same((await rpc(s, `${P}delete_project`, [mine[0].id], bob)).status, 422, "saas: nobody deletes another's project");
  check((await ask(s, '/projects', { headers: { Cookie: ann } })).text.includes('Secret plan'), 'saas: it is still there');
  same(json(await rpc(s, `${P}delete_project`, [mine[0].id], ann)).result, [], 'saas: deleted');
  same((await rpc(s, `${S}rename_me`, ['Anna'], ann)).status, 200, 'saas: another name');
  check((await ask(s, '/settings', { headers: { Cookie: ann } })).text.includes('Anna'), 'saas: the settings show it');
  same((await rpc(s, `${S}rename_me`, [''], ann)).status, 422, 'saas: no name');
  same([(await rpc(s, `${S}change_password`, ['wrong', 'quite another'], ann)).status, (await rpc(s, `${S}change_password`, ['long enough', 'short'], ann)).status], [422, 422], 'saas: a new password needs the old one, and 8 characters');
  same((await rpc(s, `${S}change_password`, ['long enough', 'quite another'], ann)).status, 200, 'saas: a new password');
  same((await ask(s, '/dashboard', { headers: { Cookie: ann, Accept: 'text/html' } })).status, 303, 'saas: it signs out everywhere');
}

const shop = path.join(at, "it's default");

// ---------------------------------------------------------------------------------------------------------------------
// make:crud ends in a page that works
// ---------------------------------------------------------------------------------------------------------------------
const crud = await run(['make:crud', 'Product', '--fields=name:string,price:float'], { cwd: shop });
check(crud.code === 0 && crud.out.includes('/products'), 'make:crud', crud.out);
const todo = steps(crud.out);
same([todo.length, todo[0].endsWith(' migrate'), todo[1].endsWith(' serve')], [2, true, true], 'make:crud: the steps');
check(sh(todo[0], shop).code === 0, 'make:crud: its migration runs as printed');
const sql = fs.readdirSync(path.join(shop, 'database/migrations')).find(f => f.endsWith('_create_products.sql'));
check(/"name" TEXT[^]*"price" REAL/.test(fs.readFileSync(path.join(shop, 'database/migrations', sql), 'utf8')), 'make:crud: the table has the fields');
const users = await run(['make:crud', 'User'], { cwd: shop }), open = await run(['make:crud', 'Tea', 'name:string', 'grams:int', '--public'], { cwd: path.join(shop, 'ui/pages') });
check(users.code === 0 && users.out.includes('role admin') && open.code === 0 && open.out.includes('Everybody may open it'), 'make:crud says who may open the page; from a folder in the app, too', users.out + open.out);
check((await run(['migrate'], { cwd: shop })).code === 0, 'the migration of teas');
{
  const s = await serve(shop), cookie = (await rpc(s, `${API}register`, ['Cy', 'cy@example.com', 'long enough'])).cookie;
  const get = async (p, who = '') => { const r = await ask(s, p, { headers: { Accept: 'text/html', ...(who ? { Cookie: who } : {}) } }); return [r.status, r.headers.location ?? '']; };
  same([await get('/products'), await get('/users'), await get('/teas')], [[303, '/login?next=%2Fproducts'], [303, '/login?next=%2Fusers'], [200, '']], 'signed out: only the public page');
  same([await get('/products', cookie), await get('/users', cookie)], [[200, ''], [403, '']], 'signed in: the accounts are for administrators');
  same((await rpc(s, 'Ui.Pages.Products.save_product', [0, [['name', 'Mug'], ['price', '12.5']]])).status, 401, 'signed out: no row is added');
  same(json(await rpc(s, 'Ui.Pages.Products.save_product', [0, [['name', 'Mug'], ['price', '12.5']]], cookie)).result, 1, 'signed in: a row is added');
  same((await rpc(s, 'Ui.Pages.Users.delete_user', [1], cookie)).status, 403, 'nobody but an administrator deletes an account');
  const role = users.out.match(/UPDATE .*/)[0].replace('you@example.com', 'cy@example.com');
  const studio = { 'X-Lyn-Studio': '1', 'Content-Type': 'application/json' };
  const ran = await ask(s, '/_lyn/studio/api/db/query', { method: 'POST', headers: studio, body: JSON.stringify({ sql: role, allowWrite: true }) });
  check(ran.status === 200, 'the printed statement runs in Studio', ran.text);
  same(await get('/users', cookie), [200, ''], 'and then the page of the accounts opens');
  await s.stop();
}
const refused = {
  'an unknown type': [['Cup', 'name:strin'], 'strin'], 'a page that is there': [['Product'], '--force'], 'an unknown option': [['Cup', 'name', '--foo'], '--foo'],
  'both': [['Cup', 'name:string', '--auth', '--public'], 'Usage'], 'no name': [[], 'Usage'], 'no fields': [['Cup'], 'fields'], 'too many words': [['Cup', '.', 'x', 'y'], 'Usage'],
};
const was = files(shop);
for (const [why, [args, says]] of Object.entries(refused)) { const r = await run(['make:crud', ...args], { cwd: shop }); check(r.code === 2 && r.out.includes(says), `make:crud refuses ${why}`, r.out); }
same(files(shop), was, 'and writes nothing');
await run(['make:crud', 'Cup', '--fields=name:string', '--auth'], { cwd: shop });
check((await run(['make:crud', 'Cup', '--fields=name:string', '--force'], { cwd: shop })).code === 0, 'make:crud --force writes it again');
check(fs.readFileSync(path.join(shop, `ui/pages/cups${EXT}`), 'utf8').includes('[@auth]'), 'make:crud --auth');
const bare = path.join(at, "it's minimal"), alone = await run(['make:crud', 'Cup', 'name:string'], { cwd: bare });
check(alone.code === 0 && alone.out.includes('nobody can sign in yet'), 'make:crud in an app without a sign-in says so', alone.out);

// ---------------------------------------------------------------------------------------------------------------------
// Other new files, and the order of migrations
// ---------------------------------------------------------------------------------------------------------------------
const make = async (...args) => (await run(args, { cwd: bare }));
for (const a of ['zebra', 'create_notes', 'add_color', 'create_kites_table']) check((await make('make:migration', a)).code === 0, `make:migration ${a}`);
const order = fs.readdirSync(path.join(bare, 'database/migrations')).filter(f => f.endsWith('.sql')).sort();
same(order.map(f => f.slice(18, -4)), ['create_cups', 'zebra', 'create_notes', 'add_color', 'create_kites_table'], 'migrations of one second run in the order in which they were made');
check(order.every(f => /^\d{4}_\d\d_\d\d_\d{6}_/.test(f)) && Math.abs(Date.UTC(...order[0].slice(0, 10).split('_').map((n, i) => n - (i === 1)), order[0].slice(11, 13), order[0].slice(13, 15)) - Date.now()) < 180000, 'their names are in UTC', order);
fs.writeFileSync(path.join(bare, 'database/migrations/2099_12_31_235959_far.sql'), '-- nothing\n-- down\n-- nothing\n');
await make('make:migration', 'after_it');
check(fs.existsSync(path.join(bare, 'database/migrations/2100_01_01_000000_after_it.sql')), 'a new one is later than the newest');
same([(await make('migrate:status')).out.split('\n').filter(l => l.startsWith('pending')).length, (await make('migrate')).code, (await make('migrate:status')).out.includes('pending')], [7, 0, false], 'migrate:status and migrate');
const back = await make('migrate:rollback');
check(back.code === 0 && back.out.split('\n').filter(l => l.startsWith('undone')).length === 7 && (await make('migrate:status')).out.includes('pending'), 'migrate:rollback', back.out);
same([(await make('migrate:rollback')).out.trim(), (await make('migrate')).code], ['Nothing to undo', 0], 'nothing more to undo');
for (const a of [['make:page', 'about'], ['make:page', 'shop/price-list'], ['make:page', 'teas/[id]'], ['make:component', 'PriceTag']]) { const r = await make(...a); check(r.code === 0 && r.out.startsWith('Made ui/'), a.join(' '), r.out); }
for (const a of [['make:page', 'about'], ['make:page', '../x'], ['make:page', 'a//b'], ['make:page', 'teas/[i-d]'], ['make:page'], ['make:component', 'PriceTag'], ['make:component', 'a/b'], ['make:component', 'a__b'], ['make:component'], ['make:migration', 'a b'], ['make:migration'], ['ui:add'], ['ui:add', '--all', '.', 'x'], ['ui:add', 'Nothing']])
  same((await make(...a)).code, 2, `refused: ${a.join(' ')}`);
for (const a of [['make:page', 'x'.repeat(201)], ['make:migration', ''], ['make:migration', 'x'.repeat(101)], ['make:crud', 'Tea', 'name:string', '--auth', '--public'], ['check', '']]) check((await make(...a)).code > 0, `refused: ${a.join(' ').slice(0, 40)}`);
for (const a of [['make:page', 'page_2'], ['make:migration', 'Add2'], ['ui:add', 'Pagination']]) same((await make(...a)).code, 0, a.join(' '));
check(/<h1>Page 2</.test(fs.readFileSync(path.join(bare, `ui/pages/page_2${EXT}`), 'utf8')), 'its title has a blank for _');
same((await make('ui:add', 'Pagination')).code, 2, 'ui:add: one that is there');
fs.rmSync(path.join(bare, fs.readdirSync(bare, { recursive: true }).find(f => /ui\/components\/pagination\.lyno$/i.test(f))));
check((await make('ui:list')).out.trim().split('\n').length === 4, 'ui:list');
const kit = await make('ui:add', '--all'), more = await make('ui:add', '--all');
check(kit.code === 0 && kit.out.split('Added').length === 5 && more.code === 0 && more.out.split('already there').length === 5, 'ui:add --all, also twice', kit.out + more.out);
const whole = await make('check');
check(whole.code === 0, 'all of it compiles', whole.out);
{
  const s = await serve(bare);
  same([(await ask(s, '/about')).status, (await ask(s, '/shop/price-list')).status, (await ask(s, '/teas/7')).status], [200, 200, 200], 'the new pages answer');
  await s.stop();
}
fs.chmodSync(path.join(bare, 'database/migrations'), 0o555); fs.chmodSync(path.join(bare, 'ui/pages'), 0o555);
if (process.getuid() !== 0) same([(await make('make:migration', 'x')).code, (await make('make:page', 'y')).code], [2, 2], 'a folder that nobody may write to');
fs.chmodSync(path.join(bare, 'database/migrations'), 0o755); fs.chmodSync(path.join(bare, 'ui/pages'), 0o755);

// ---------------------------------------------------------------------------------------------------------------------
// The clock and the queue
// ---------------------------------------------------------------------------------------------------------------------
same([(await make('schedule:list')).out.trim(), (await make('schedule:run')).out.trim(), (await make('queue:failed')).out.trim()], ['No scheduled tasks', 'No scheduled tasks', 'No failed jobs'], 'empty lists say so');
const tasks = text => fs.writeFileSync(path.join(bare, `ui/tasks${EXT}`), text);
tasks(`[@schedule "* * * * *"]
let every_minute () = Sql.batch "CREATE TABLE IF NOT EXISTS ran (x INTEGER); INSERT INTO ran VALUES (1)"

[@job]
let breaks () = failwith "It broke"

[@schedule "0 0 30 2 *"]
let never () = breaks ()
`);
const list = await make('schedule:list'), ran = await make('schedule:run');
check(list.code === 0 && /every_minute/.test(list.out) && /never/.test(list.out), 'schedule:list', list.out);
check(ran.code === 0 && /^ran +.*every_minute/m.test(ran.out), 'schedule:run', ran.out);
tasks(`[@schedule "* * * * *"]\nlet each_minute () = failwith "no"\n`);
check((await make('schedule:run')).code === 1, 'schedule:run: a task that fails');
tasks(`[@schedule "0 0 30 2 *"]\nlet never () = ()\n`);
same((await make('schedule:run')).out.trim(), 'Nothing is due in this minute', 'schedule:run: nothing is due');
tasks('let () = Lyn.Schedule.add "broken" "every now and then" (fun () -> ())\n');
check(/broken .*isn't a time/.test((await make('schedule:list')).out) && (await make('schedule:run')).out.includes('Nothing is due'), "a time that is none, which the app's own code gave");
{
  const r = await run(['schedule:list'], { cwd: bare, env: { LYN_ENV: 'production', APP_KEY: KEY } });
  check(r.code === 0 && r.out.includes('broken'), 'schedule:list in production', r.out);
  check((await run(['schedule:list'], { cwd: bare, env: { LYN_ENV: 'production', APP_KEY: '' } })).code !== 0, 'and not without a key there');
}
tasks('let x = <\n');
same((await make('schedule:run')).code, 1, 'an app that does not compile');
tasks(`[@job]
let hello name = Sql.batch (Printf.sprintf "CREATE TABLE IF NOT EXISTS hellos (x TEXT); INSERT INTO hellos VALUES ('%s')" name)

[@route "GET", "/hellos"] [@public]
let hellos () = Response.text (Printf.sprintf "%d" (Sql.count "SELECT count(*) FROM hellos" []))

[@route "GET", "/put"] [@public]
let put () = ignore (Queue.push (hello_job "you")); Response.text "put"
`);
{
  // (the server has no worker of its own here, or it would do the job first)
  const s = await serve(bare, { env: { QUEUE_WORKERS: '0' } });
  same((await ask(s, '/put')).text, 'put', 'a job is waiting');
  const w = spawn(LYNO, ['queue:work'], { cwd: bare }), log = [];
  const ended = new Promise(r => w.on('close', r));
  w.stdout.on('data', d => log.push(d));
  let n = '';
  for (const t = Date.now(); n !== '1' && Date.now() - t < 60000; await sleep(100)) n = (await ask(s, '/hellos')).text; // (an error until the job has made the table)
  w.kill('SIGTERM');
  same([n, await ended, log.join('').trim()], ['1', 0, 'Doing the jobs. Ctrl+C ends it'], 'queue:work does what waits until it is stopped');
  await s.stop();
  same((await make('queue:work', '--once')).out.trim(), 'No jobs are due', 'queue:work --once: none is left');
  tasks(`[@job tries=1]
let hello name = if name = "nobody" then failwith "There is nobody"

[@route "GET", "/put"] [@public]
let put () = ignore (Queue.push (hello_job "you")); Response.text "put"

[@route "GET", "/bad"] [@public]
let bad () = ignore (Queue.push (hello_job "nobody")); Response.text "bad"
`);
  const t = await serve(bare, { env: { QUEUE_WORKERS: '0' } });
  await ask(t, '/put');
  const one = (await make('queue:work', '--once')).out.trim();
  await ask(t, '/put'); await ask(t, '/bad');
  const two = (await make('queue:work', '--once')).out.trim().split('\n').at(-1);
  await t.stop();
  same([one, two], ['1 job done', '2 jobs done'], 'queue:work --once says how many');
  const failed = await make('queue:failed');
  check(failed.code === 0 && /hello +1 times /.test(failed.out), 'queue:failed', failed.out);
}
{
  const exe = fs.readdirSync(path.join(bare, '.lyn-cache'), { recursive: true }).map(f => path.join(bare, '.lyn-cache', f)).find(f => fs.statSync(f).isFile() && (fs.statSync(f).mode & 0o100) && !/\.\w+$/.test(f));
  const r = await run([], { bin: exe, cwd: bare, env: { LYN_COMMAND: 'nonsense' } });
  check(r.code !== 0 && r.out.includes('LYN_COMMAND names no command: nonsense'), "a command that the app's program doesn't know", r.out);
}
fs.rmSync(path.join(bare, `ui/tasks${EXT}`));
const config = JSON.parse(fs.readFileSync(path.join(bare, 'lyn.json'), 'utf8'));
fs.writeFileSync(path.join(bare, 'lyn.json'), JSON.stringify({ ...config, database: ':memory:' }));
for (const c of ['queue:failed', 'queue:work']) { const r = await make(c); check(r.code !== 0 && r.out.includes('keeps its database in memory'), `${c}: a database in memory`, r.out); }
fs.writeFileSync(path.join(bare, 'lyn.json'), JSON.stringify({ ...config, cache: 'other' }));
fs.mkdirSync(path.join(bare, 'other'));
fs.writeFileSync(path.join(bare, 'other/mine.txt'), 'mine');
{ const r = await make('clear'); check(r.code === 2 && r.out.includes('delete it yourself') && fs.existsSync(path.join(bare, 'other/mine.txt')), 'clear leaves a cache folder with another name alone', r.out); }
fs.writeFileSync(path.join(bare, 'lyn.json'), JSON.stringify(config));
{
  const r = await make('clear');
  check(r.code === 0 && r.out.includes('is empty') && !fs.existsSync(path.join(bare, '.lyn-cache')) && fs.existsSync(path.join(bare, 'ui/pages')), 'clear deletes what was compiled, and nothing else', r.out);
  same((await make('clear')).code, 0, 'also when there is nothing');
}

// ---------------------------------------------------------------------------------------------------------------------
// What isn't known is refused, and a folder without an app gets nothing
// ---------------------------------------------------------------------------------------------------------------------
const empty = path.join(at, 'empty');
fs.mkdirSync(empty);
for (const c of ['check', 'serve', 'dev', 'build', 'migrate', 'migrate:status', 'clear', 'test', 'make:page x', 'make:component X', 'make:migration x', 'make:crud X a:int', 'ui:add Pagination', 'schedule:run', 'queue:work']) {
  const r = await run(c.split(' '), { cwd: empty });
  check(r.code === 1 && /There is no lyn\.json in .*empty or above: .* new my-app makes an app/.test(r.out), `${c} without an app`, r.out);
}
same(fs.readdirSync(empty), [], 'nothing was made there');
check(/There is no folder/.test((await run(['check', 'nowhere'], { cwd: empty })).out) && !fs.existsSync(path.join(empty, 'nowhere')), 'a folder that is not there');
for (const a of [['nosuch'], ['new', 'x', '--blog'], ['new', 'x', '--preset=blog'], ['new', 'x', '--saas', '--api'], ['new', 'x', '--saas=1'], ['new', 'x', '--preset'], ['new', 'x', 'y'], ['new'], ['check', '--foo'], ['serve', '--port'], ['version', 'x'], ['new', 'x', '--ext=foo'], ['serve', '--port=x']]) {
  const r = await run(a, { cwd: empty });
  check(r.code === 2 && r.out.length > 10, `refused: ${a.join(' ').slice(0, 40)}`, r.out);
}
same(fs.readdirSync(empty), [], 'nothing was made there either');
{
  // an app without migrations; one whose folder has a .gitignore; names that are fine for the shell, and what isn't a folder
  const none = path.join(at, 'A%1+b=c,d@e:f');
  fs.mkdirSync(none);
  fs.writeFileSync(path.join(none, '.gitignore'), 'mine\n.env');
  same(steps((await run(['new', path.basename(none), '--minimal'], { cwd: at })).out)[0], 'cd A%1+b=c,d@e:f', 'a name that needs no quotes');
  const ignored = fs.readFileSync(path.join(none, '.gitignore'), 'utf8').split('\n');
  check(ignored[0] === 'mine' && ignored.filter(l => l === '.env').length === 1 && ignored.includes('.lyn-cache/'), "a repository's own .gitignore stays, with what Lyn needs below it", ignored);
  for (const [name, had] of [['one', ''], ['two', 'mine\n']]) {
    const dir = path.join(at, name);
    fs.mkdirSync(dir);
    fs.writeFileSync(path.join(dir, '.gitignore'), had);
    same([(await run(['new', dir, '--api'])).code, fs.readFileSync(path.join(dir, '.gitignore'), 'utf8').startsWith(`${had}.env\n`)], [0, true], `a .gitignore with ${JSON.stringify(had)} in it`);
  }
  same((await run(['migrate:status'], { cwd: none })).out.trim(), 'No migrations', 'migrate:status without any');
  same((await run(['make:crud', 'Cup', path.join(at, 'one'), '--fields=name:string'])).code, 0, 'make:crud with the folder behind the name');
  check((await run(['make:crud', 'Zebra'], { cwd: none })).out.includes('There is no such table: give its fields'), 'make:crud for a table that is not there');
  same((await run(['migrate', '--back'], { cwd: none })).out.trim(), 'Nothing to undo', 'migrate --back');
  fs.rmSync(path.join(none, 'database/migrations'), { recursive: true });
  same((await run(['make:migration', 'first'], { cwd: none })).code, 0, 'make:migration makes the folder');
  const set = JSON.parse(fs.readFileSync(path.join(none, 'lyn.json'), 'utf8'));
  fs.writeFileSync(path.join(none, 'lyn.json'), JSON.stringify({ ...set, login: '/enter' }));
  check(/Sign in at http:\/\/127\.0\.0\.1:8080\/enter/.test((await run(['make:crud', 'Tea', 'name:string'], { cwd: none })).out), 'make:crud in an app with a sign-in page of its own');
  const file = path.join(at, 'a file');
  fs.writeFileSync(file, 'x');
  check((await run(['new', file])).out.includes("isn't a folder") && (await run(['check', file])).out.includes("isn't a folder"), 'a file is no folder');
  same([(await run(['new', ''])).code, (await run(['--help'])).code, (await run(['-h'])).code, (await run(['--version'])).code, (await run(['-v'])).code], [2, 0, 0, 0, 0], 'new without a name, and the short ways to ask');
}
const help = (await run(['help'])).out;
for (const c of 'new serve check build clear migrate migrate:rollback migrate:status make:page make:component make:migration make:crud ui:list ui:add schedule:list schedule:run queue:work queue:failed version help'.split(' ')) check(new RegExp(`lyno ${c} `).test(help), `help names ${c}`);
fs.writeFileSync(path.join(empty, 'notes.txt'), 'mine');
check((await run(['new', '.'], { cwd: empty })).out.includes('has files in it already') && !fs.existsSync(path.join(empty, 'lyn.json')), 'new in a folder with files');
fs.rmSync(path.join(empty, 'notes.txt'));
fs.mkdirSync(path.join(empty, '.git'));
const here = await run(['new', '.', '--minimal'], { cwd: empty });
check(here.code === 0 && steps(here.out).length === 1, 'new in this folder, with only .git in it: no cd', here.out);

// The plain name when it is this program on the PATH, also by a link; another program of that name isn't it
const bin = path.join(at, 'bin'), other = path.join(at, 'other');
fs.mkdirSync(bin); fs.mkdirSync(other);
fs.symlinkSync(LYNO, path.join(bin, 'lyno'));
fs.writeFileSync(path.join(other, 'lyno'), '#!/bin/sh\nexit 9\n', { mode: 0o755 });
same(steps(sh('lyno new linked --minimal', at, { PATH: `${bin}:${process.env.PATH}` }).out), ['cd linked', 'lyno serve'], 'a link on the PATH');
check(steps(sh(`${JSON.stringify(LYNO)} new hidden --minimal`, at, { PATH: `${other}:${bin}:${process.env.PATH}` }).out)[1].startsWith('/') || LYNO.includes(' '), 'another lyno comes first on the PATH');

// Moved with its cache, it builds again
fs.renameSync(path.join(at, 'linked'), path.join(at, 'moved'));
{
  const s = await serve(path.join(at, 'moved'));
  same((await ask(s, '/')).status, 200, 'an app that was moved');
  await s.stop();
}
// What `build` made is in production unless somebody says otherwise, and wants a key there
{
  const built = await run(['build'], { cwd: shop });
  check(built.code === 0, 'build', built.out);
  const out = path.join(shop, 'dist'), bin = path.join(out, fs.readdirSync(out).find(f => fs.statSync(path.join(out, f)).isFile() && fs.statSync(path.join(out, f)).mode & 0o100));
  fs.rmSync(path.join(out, '.env'), { force: true });
  const none = { LYN_ENV: '', APP_KEY: '', PORT: String(await freePort()) }, env = { ...none, APP_KEY: '0123456789abcdef'.repeat(4) };
  const refused = await run([], { bin, env: none, cwd: out });
  check(refused.code !== 0 && refused.out.includes('APP_KEY'), 'a built app without a key does not start', refused.out);
  const s = await start(out, Number(env.PORT), { bin, args: [], env, cwd: out });
  same([(await ask(s, '/')).status, (await ask(s, '/_lyn/studio')).status], [200, 404], 'it runs in production by default: no Studio');
  check(/<title>It(&#39;|&#x27;|')s Default/.test((await ask(s, '/')).text), 'and has its name', s.log);
  await s.stop();
}
// The first pages of the guide and the README, pasted into a new app
for (const [doc, fn, says] of [['docs/getting-started.md', 'greet', 'Hello, Ann'], ['README.md', 'add_note', ['Ann']]]) {
  const page = fs.readFileSync(new URL(`../${doc}`, import.meta.url), 'utf8').match(/```ocaml\n(\(\* ui\/pages\/index\.lyno \*\)\n[^]*?)```/)[1];
  const pasted = path.join(at, 'pasted', path.basename(doc, '.md'));
  await run(['new', pasted]);
  fs.writeFileSync(path.join(pasted, 'ui/pages/index.lyno'), page);
  const tested = await run(['test', pasted]), s = await serve(pasted);
  check(/6 passed, 0 failed/.test(tested.out), `${doc}: the app's own tests still pass`, tested.out);
  same([(await ask(s, '/')).status, json(await rpc(s, `Ui.Pages.Index.${fn}`, ['Ann'])).result], [200, says], `${doc}: its first page works in a new app`);
  await s.stop();
}
done('A new app');
