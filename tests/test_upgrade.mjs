// An app of v0.2.2 with its database, on this version: its accounts, sessions, tokens, jobs, schedules and migrations go
// on. The database is made here as v0.2.2 made it. And two programs of an app at once, as when a new version is put in the
// place of an old one. node tests/test_upgrade.mjs
import { execFileSync } from 'node:child_process';
import crypto from 'node:crypto';
import fs from 'node:fs';
import path from 'node:path';
import { app, ask, check, done, freePort, rpc, run, same, serve, sleep } from './lib.mjs';

const sha = t => crypto.createHash('sha256').update(t).digest('hex');
const text = t => `'${String(t).replaceAll("'", "''")}'`;
const files = {
  'db.ml': `let () =
  Sql.migrate
    [ ("001_users", "CREATE TABLE users (id INTEGER PRIMARY KEY, name TEXT NOT NULL, email TEXT NOT NULL UNIQUE, role TEXT NOT NULL, password_hash TEXT NOT NULL)");
      ("002_orders", "CREATE TABLE orders (id INTEGER PRIMARY KEY, what TEXT NOT NULL)") ];
  Sql.seed "first orders" (fun () -> ignore (Sql.run "INSERT INTO orders (what) VALUES ('seeded')" []))
`,
  'accounts.ml': `let () = Auth.users (fun id ->
  Sql.one "SELECT * FROM users WHERE CAST(id AS TEXT) = ?" [ \`Text id ] (fun r -> Auth.user ~id ~name:(Sql.text r "name") ~role:(Sql.text r "role") ()))
`,
  'ui/work.lyno': `[@job] let note text = ignore (Sql.run "INSERT INTO orders (what) VALUES (?)" [ \`Text text ])
[@job tries=1] let slow text = ignore (Sql.run "INSERT INTO orders (what) VALUES (?)" [ \`Text (text ^ " begins") ]); Thread.delay 3.; ignore (Sql.run "INSERT INTO orders (what) VALUES (?)" [ \`Text (text ^ " ends") ])
[@server] [@public] let start text = Queue.push (slow_job text)
[@server] [@public] let orders () = Sql.all "SELECT what FROM orders ORDER BY id" [] (fun r -> Sql.text r "what")
[@server] [@public] let jobs () = List.map (fun (j : Queue.entry) -> Printf.sprintf "%d %s: %s" j.id j.status j.error) (List.rev (Queue.recent 20))
[@server] [@permission "orders.see"] let secret () = Auth.need_user () |> fun u -> u.name
`,
  'ui/index.lyno': `[@route "GET", "/"]
let Index () = let l = live "orders" (Work.orders ()) in <main><p>{String.concat "," l}</p><b permission="orders.see">for the boss</b>
  <button onClick={fun _ -> ignore (Work.start "a"); ignore (Work.jobs ()); ignore (Work.secret ())}>go</button></main>
`,
  '.env': `APP_KEY=${'0123456789abcdef'.repeat(4)}\n`,
};
const config = { name: 'shop', title: 'Old Shop', roles: { admin: ['*'], clerk: ['orders.see'] } };
const HTML = { Accept: 'text/html' }, S = { 'X-Lyn-Studio': '1', 'Content-Type': 'application/json' }, A = { 'X-Lyn-Admin': '1', 'Content-Type': 'application/json' };
const env = { LYN_ENV: '', DATABASE: '', LYN_ADMIN_PASSWORD: '', LYN_ADMIN_PASSWORD_HASH: '', LYN_ADMIN_USER: '', LYN_ADMIN_EMAIL: '' };
const sqlite = (f, sql) => execFileSync('sqlite3', [f], { input: sql }).toString().trim();

/** What v0.2.2 leaves in data/app.db */
function made(f) {
  const now = Math.floor(Date.now() / 1000), salt = Buffer.from('0123456789abcdef');
  const hash = `$lyn$pbkdf2-sha256$600000$${salt.toString('base64url')}$${crypto.pbkdf2Sync('old pass', salt, 600000, 32, 'sha256').toString('base64url')}`;
  fs.mkdirSync(path.dirname(f), { recursive: true });
  sqlite(f, `PRAGMA journal_mode = WAL;
CREATE TABLE lyn_migrations (name TEXT PRIMARY KEY, at INTEGER NOT NULL);
CREATE TABLE users (id INTEGER PRIMARY KEY, name TEXT NOT NULL, email TEXT NOT NULL UNIQUE, role TEXT NOT NULL, password_hash TEXT NOT NULL);
CREATE TABLE orders (id INTEGER PRIMARY KEY, what TEXT NOT NULL);
INSERT INTO lyn_migrations VALUES ('001_users', ${now}), ('002_orders', ${now});
CREATE TABLE lyn_seeds (name TEXT PRIMARY KEY, at INTEGER NOT NULL);
INSERT INTO lyn_seeds VALUES ('first orders', ${now});
INSERT INTO orders (what) VALUES ('seeded');
INSERT INTO users VALUES (1, 'Ann', 'ann@example.com', 'admin', ${text(hash)}), (2, 'Bob', 'bob@example.com', 'clerk', ${text(hash)});
CREATE TABLE lyn_sessions (hash TEXT PRIMARY KEY, user TEXT NOT NULL, created INTEGER NOT NULL, seen INTEGER NOT NULL);
CREATE TABLE lyn_tokens (hash TEXT PRIMARY KEY, user TEXT NOT NULL, name TEXT NOT NULL, created INTEGER NOT NULL, expires INTEGER NOT NULL);
INSERT INTO lyn_sessions VALUES (${text(sha('session-of-bob-0123456789012345678901234567'))}, '2', ${now - 60}, ${now - 60});
INSERT INTO lyn_tokens VALUES (${text(sha('lyn_token-of-bob'))}, '2', 'phone', ${now}, ${now + 86400});
CREATE TABLE lyn_jobs (id INTEGER PRIMARY KEY AUTOINCREMENT, name TEXT NOT NULL, queue TEXT NOT NULL, args TEXT NOT NULL, status TEXT NOT NULL, tries INTEGER NOT NULL, due REAL NOT NULL, error TEXT NOT NULL, created INTEGER NOT NULL, progress INTEGER NOT NULL DEFAULT 0, note TEXT NOT NULL DEFAULT '');
CREATE INDEX lyn_jobs_due ON lyn_jobs (status, due);
INSERT INTO lyn_jobs (name, queue, args, status, tries, due, error, created) VALUES
  ('Ui.Work.note', 'default', '["waited"]', 'waiting', 0, ${now - 5}, '', ${now}), ('Ui.Work.note', 'default', '["was cut off"]', 'running', 1, ${now - 4}, '', ${now}),
  ('Ui.Work.note', 'default', '["x"]', 'failed', 3, ${now - 3}, 'no answer from redis://app:PW9@h', ${now}), ('Ui.Work.note', 'default', '["tried once"]', 'waiting', 1, ${now + 3600}, 'no such order', ${now});
CREATE TABLE lyn_schedule (name TEXT PRIMARY KEY, minute INTEGER NOT NULL);
INSERT INTO lyn_schedule VALUES ('Work.nightly', 28000000);
CREATE TABLE lyn_mail (id INTEGER PRIMARY KEY AUTOINCREMENT, receiver TEXT NOT NULL, sender TEXT NOT NULL, subject TEXT NOT NULL, text TEXT NOT NULL, html TEXT NOT NULL, at INTEGER NOT NULL);
INSERT INTO lyn_mail (receiver, sender, subject, text, html, at) VALUES ('ann@example.com', 'shop@example.com', 'Hello', 'Hi', '', ${now});
`);
}

const dir = app('upgrade', files, config);
const at = (...p) => path.join(dir, ...p), old = at('data/app.db');
if (process.env.LYN_OLD) { // with the lyno of v0.2.2: the tables above are what it makes
  const s = await serve(dir, await freePort(), { bin: process.env.LYN_OLD, env });
  await ask(s, '/', { headers: HTML }); await s.stop();
  const real = f => sqlite(f, "SELECT sql FROM sqlite_master WHERE sql <> '' ORDER BY name").replaceAll('IF NOT EXISTS ', '').split('\n').filter(l => !/sqlite_sequence/.test(l));
  const theirs = real(old), mine = at('mine.db'); made(mine);
  same(theirs.filter(l => !real(mine).includes(l)), [], 'v0.2.2 makes these tables');
  fs.rmSync(at('data'), { recursive: true }); fs.rmSync(at('.lyn-cache'), { recursive: true });
}
made(old);
let s = await serve(dir, await freePort(), { env });
const until = async (what, f, ms = 30000) => { for (const t = Date.now(); Date.now() - t < ms; await sleep(100)) if (await f().catch(() => false)) return check(true, what); check(false, `in time: ${what}`, s.log.slice(-900)); };
const orders = async () => (await rpc(s, 'Ui.Work.orders', [null])).json.result;
try {
  const bob = 'lyn_session=session-of-bob-0123456789012345678901234567';
  const home = await ask(s, '/', { headers: { ...HTML, Cookie: bob } });
  check(home.status === 200 && home.text.includes('for the boss') && home.text.includes('seeded'), 'who was signed in still is, with what the role may see', home.text.slice(0, 400));
  check(!(await ask(s, '/', { headers: HTML })).text.includes('for the boss'), 'and nobody else');
  same([(await rpc(s, 'Ui.Work.secret', [null], '', { Authorization: 'Bearer lyn_token-of-bob' })).json, (await rpc(s, 'Ui.Work.secret', [null])).status], [{ ok: true, result: 'Bob' }, 401], 'a token works on');
  await until('the job that waited and the one that was cut off are done', async () => { const l = await orders(); return l.includes('waited') && l.includes('was cut off'); });
  same((await orders()).filter(o => o === 'seeded').length, 1, 'no migration and no seed ran again');
  same((await rpc(s, 'Ui.Work.jobs', [null])).json.result, ['1 done: ', '2 done: ', '3 failed: The job failed', '4 waiting: The job failed'], 'what a page can read of a failed job is that it failed');
  const q = (await ask(s, '/_lyn/studio/api/queue', { headers: S })).json;
  same([JSON.stringify(q).includes('no answer from redis://••••••••@h'), JSON.stringify(q).includes('no such order'), JSON.stringify(q).includes('PW9')], [true, true, false], 'Studio has the reasons');
  same((await ask(s, '/_lyn/studio/api/queue/retry', { method: 'POST', headers: S, body: '{"id": 3}' })).status, 200, 'the failed one is tried again');
  await until('and is done', async () => (await orders()).includes('x'));
  const admin = (a, body, Cookie = '') => ask(s, '/_lyn/admin/api/' + a, { method: body ? 'POST' : 'GET', headers: { ...A, Cookie }, body: body && JSON.stringify(body) });
  same([(await admin('schema')).status, (await admin('login', { email: 'bob@example.com', password: 'old pass' })).status], [401, 403], 'the Admin Console asks who is there; a clerk is none of its administrators');
  const ann = await admin('login', { email: 'ann@example.com', password: 'old pass' });
  const schema = await admin('schema', undefined, ann.cookie);
  same([ann.status, schema.status, schema.json.title, schema.json.loggedIn], [200, 200, 'Old Shop Admin', true], 'an administrator signs in with the old password');
  same((await admin('rbac/roles', undefined, ann.cookie)).status < 500, true, 'and Access Control makes its tables beside the old ones');
  check(s.log.includes('data/app.db: the database is now database/app.sqlite'), 'the log says where a database is now');
} finally { await s.stop(); }

// the new layout, with a migration in a file
fs.mkdirSync(at('database/migrations'), { recursive: true });
for (const e of ['', '-wal', '-shm']) if (fs.existsSync(old + e)) fs.renameSync(old + e, at('database/app.sqlite' + e));
fs.writeFileSync(at('database/migrations/003_paid.sql'), "ALTER TABLE orders ADD COLUMN paid INTEGER NOT NULL DEFAULT 0;\n");
same((await run(['migrate', dir], { env })).out.trim().split('\n').pop(), 'ran 003_paid.sql', 'lyno migrate runs the first migration that is a file');
const db = at('database/app.sqlite');
same(sqlite(db, "SELECT count(*), sum(paid) FROM orders WHERE what = 'waited'; SELECT count(*) FROM lyn_sessions WHERE user = '2'"), '1|0\n1', 'and everything else is still there');

// ---- two programs at once ----
same((await run(['build', dir], { env })).code, 0, 'lyno build');
const program = async () => { const port = await freePort(); return serve(dir, port, { bin: at('dist/app'), args: ['--port', String(port)], cwd: dir, env: { ...env, LYN_ENV: 'development' } }); };
const kept = () => sqlite(db, "SELECT group_concat(what || '') FROM (SELECT what FROM orders WHERE what LIKE '% begins' OR what LIKE '% ends' ORDER BY id)");
const first = s = await program();
await rpc(first, 'Ui.Work.start', ['one']);
await until('a job runs in the first', async () => kept() === 'one begins');
const second = await program();
await sleep(3500);
same(kept(), 'one begins,one ends', 'a second program that starts leaves it alone: it runs once');
// the first is killed in the middle of another: the second takes it up
await rpc(first, 'Ui.Work.start', ['two']);
await until('another one runs', async () => /two begins/.test(kept()));
const who = Number(sqlite(db, "SELECT owner FROM lyn_jobs WHERE status = 'running'"));
check(who > 0, 'with the number of the program that runs it');
const runs = first.process.pid;
if (sqlite(db, `SELECT count(*) FROM lyn_jobs WHERE status = 'running' AND owner = ${who}`) === '1') { process.kill(runs, 'SIGKILL'); process.kill(second.process.pid, 'SIGKILL'); }
await sleep(300);
const third = s = await program();
await until('what a stop cut off is done by the next program', async () => (kept().match(/two begins/g) || []).length === 2 && /two ends/.test(kept()));
// one that ends while another goes on: that one looks for such jobs from time to time, not only when it starts
const thirds = sqlite(db, "SELECT max(owner) FROM lyn_jobs WHERE status = 'done' AND args = '[\"two\"]'");
const fourth = await program();
for (let n = 0, killed = false; n < 12 && !killed; n++) {
  const job = `job${n}`;
  await rpc(fourth, 'Ui.Work.start', [job]);
  await until(`${job} runs in one of the two`, async () => kept().includes(`${job} begins`));
  if (sqlite(db, `SELECT count(*) FROM lyn_jobs WHERE status = 'running' AND owner = ${thirds}`) === '1') {
    killed = true;
    process.kill(third.process.pid, 'SIGKILL');
    s = fourth;
    await until('a program that goes on takes up what another left', async () => kept().split(`${job} begins`).length === 3 && kept().includes(`${job} ends`));
  } else await until(`${job} ends`, async () => kept().includes(`${job} ends`));
}
await fourth.stop(); await third.stop(); await first.stop(); await second.stop();
same(sqlite(db, "SELECT count(*) FROM lyn_jobs WHERE status = 'running'"), '0', 'and none is left running');
done('An app of before, and two programs at once');
