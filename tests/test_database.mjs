// The database when something is wrong with it: a migration that fails or takes long, a file that can't be read, one that
// is replaced while the app runs, a statement without an end; how DATABASE and .env are read; and who gets into the Admin
// Console meanwhile. node tests/test_database.mjs
import { execFileSync } from 'node:child_process';
import fs from 'node:fs';
import path from 'node:path';
import { TMP, app, ask, check, done, freePort, rpc, run, same, serve, sleep } from './lib.mjs';

const KEY = '0123456789abcdef0123456789abcdef';
const HTML = { Accept: 'text/html' }, S = { 'X-Lyn-Studio': '1', 'Content-Type': 'application/json' }, A = { 'X-Lyn-Admin': '1', 'Content-Type': 'application/json' };
const FAR = { ...HTML, 'X-Forwarded-For': '192.0.2.7' };
const dir = app('database', {
  'boot.ml': `
let guard = Config.string "GUARD"
let () = if guard <> "" then Admin.protect (fun _ -> match guard with "yes" -> true | "throws" -> failwith "the guard broke" | _ -> Sql.count "SELECT count(*) FROM users" [] > 0)
let () = if Config.string "FINDER" <> "" then Auth.users (fun id ->
  Sql.one "SELECT * FROM users WHERE CAST(id AS TEXT) = ?" [ \`Text id ] (fun r -> Auth.user ~id ~name:(Sql.text r "name") ~role:(Sql.text r "role") ()))
let () = if Config.string "CHECKED" <> "" then Admin.authenticate (fun ~email ~password -> if password = "open sesame" then Some (Auth.user ~id:"7" ~name:email ~role:"admin" ()) else None)
let () = Admin.register "names" ~group:"Shop" ~title:"Names" ~permission:"names.see" (fun _ -> Admin.text "Ann")
`,
  'ui/pages/index.lyno': `
let count () = Sql.count "SELECT count(*) FROM notes" []
[@server] [@public] let add text = ignore (Sql.insert "INSERT INTO notes (text) VALUES (?)" [ \`Text text ]); count ()
[@server] [@public] let enter id = match Auth.find id with Some u -> Auth.login u | None -> refuse "nobody"
[@endpoint "GET", "/plain"] [@public] let plain () = Response.text "plain"
[@endpoint "GET", "/late"] [@public] let late () = Response.text (string_of_int (Sql.count "SELECT count(*) FROM late" []))
[@endpoint "GET", "/slow"] [@public] let slow () = Response.text (string_of_int (Sql.count "WITH RECURSIVE c(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM c WHERE x < 6000000) SELECT count(*) FROM c" []))
[@route "GET", "/"] let Index () = let n = state (count ()) in <main><h1>{n} notes</h1><button onClick={fun _ -> n := add "x"; enter "1"}>go</button></main>
[@route "GET", "/perm"] let Perm () = <main><p permission="names.see">for some</p><i>for all</i></main>
[@server] [@public] let one () = "one"
[@route "GET", "/live"] let Live_ () = let n = live "n" (one ()) in <main><i>{n} for all</i></main>
[@route "GET", "/mine"] [@auth] let Mine () = <main>mine</main>
`,
  'database/migrations/001_notes.sql': "CREATE TABLE notes (id INTEGER PRIMARY KEY, text TEXT NOT NULL);\nCREATE TABLE users (id INTEGER PRIMARY KEY, name TEXT NOT NULL, email TEXT, role TEXT NOT NULL, password_hash TEXT NOT NULL);\nINSERT INTO users VALUES (1, 'Ann', 'ann@example.com', 'admin', 'x');\n",
  '.env': `APP_KEY=${KEY}\n`,
}, { name: 'Database', roles: { admin: ['names.see'] } });
const env = { LYN_ENV: '', DATABASE: '', GUARD: '', FINDER: '', CHECKED: '', LYN_ADMIN_PASSWORD: '', LYN_ADMIN_PASSWORD_HASH: '', LYN_ADMIN_USER: '', LYN_ADMIN_EMAIL: '', HOSTS: '', TRUSTED_PROXIES: '' };
const at = (...p) => path.join(dir, ...p);
same((await run(['build', dir], { env })).code, 0, 'lyno build');
const bin = at('dist/app'), file = at('try.sqlite'), migrations = at('database/migrations');
const sqlite = (f, sql) => execFileSync('sqlite3', [f, sql]).toString().trim();
const remove = f => { for (const e of ['', '-wal', '-shm', '-journal']) fs.rmSync(f + e, { force: true }); };
const JUNK = 'x'.repeat(8192), NOT_ONE = 'file is not a database';
let s;
/** The program lyno build made, in the app's folder: production, unless LYN_ENV says otherwise */
const alone = async (more, f, cwd = dir) => {
  const port = await freePort();
  s = await serve(cwd, port, { bin, args: ['--port', String(port)], cwd, env: { ...env, DATABASE: file, ...more } });
  try { return await f(); } finally { await s.stop(); }
};
const get = (url, headers = HTML) => ask(s, url, { headers });
const post = (url, headers, body = {}) => ask(s, url, { method: 'POST', headers, body: JSON.stringify(body) });
const studio = (action, body) => body ? post('/_lyn/studio/api/' + action, S, body) : get('/_lyn/studio/api/' + action, S);
const admin = (action, body, cookie = '') => body ? post('/_lyn/admin/api/' + action, { ...A, Cookie: cookie }, body) : get('/_lyn/admin/api/' + action, { ...A, Cookie: cookie });
const until = async (what, f, ms = 20000) => { for (const t = Date.now(); Date.now() - t < ms; await sleep(50)) if (await f()) return check(true, what); check(false, `in time: ${what}`, s.log.slice(-800)); };
const DEV = { LYN_ENV: 'development' };

// ---- a migration that fails is said at every request that needs the database, until it is mended ----
const bad = path.join(migrations, '002_late.sql');
fs.writeFileSync(bad, 'CREATE TABLE late (id INTEGER PRIMARY KEY);\nCREATE TABEL more (id INTEGER);\n');
remove(file);
await alone(DEV, async () => {
  for (const time of ['first', 'second', 'third']) {
    const r = await get('/');
    check(r.status === 500 && r.text.includes('002_late.sql: SQLite exec error: near \\&quot;TABEL\\&quot;'), `the ${time} request says which file failed, and why`, r.text.slice(0, 900));
  }
  const far = await get('/', FAR);
  check(far.status === 500 && !/002_late|TABEL|SQLite/.test(far.text) && /Something went wrong/.test(far.text), 'a visitor from elsewhere reads only that something went wrong', far.text);
  check(/002_late/.test((await rpc(s, 'Ui.Pages.Index.add', ['x'])).json.error), 'a server function says it too');
  same((await get('/plain')).text, 'plain', 'what needs no database is served');
  same((await studio('migrations')).json.migrations.map(m => [m.migration, m.status]), [['001_notes.sql', 'ran'], ['002_late.sql', 'pending']], 'Studio shows which one waits');
  const r = await studio('migrations/run', {});
  check(r.status === 500 && r.json.error.startsWith('002_late.sql: '), 'and says why it fails', r.text);
  fs.writeFileSync(bad, 'CREATE TABLE late (id INTEGER PRIMARY KEY);\n');
  same([(await get('/late')).text, (await get('/')).status], ['0', 200], 'once the file is mended the app goes on, without a new start');
});
fs.writeFileSync(bad, 'CREATE TABEL more (id INTEGER);\n');
remove(file);
await alone({ APP_KEY: KEY }, async () => {
  await until('the built program says it at its start, before anybody asks', () => /002_late\.sql: SQLite/.test(s.log));
  for (let i = 0; i < 2; i++) { const r = await get('/'); check(r.status === 500 && !/002_late|SQLite/.test(r.text), 'and in production the visitor reads that something went wrong, each time', r.text); }
});

// ---- requests wait while one runs ----
fs.writeFileSync(bad, 'CREATE TABLE slow AS WITH RECURSIVE c(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM c WHERE x < 5000000) SELECT count(*) AS n FROM c;\nCREATE TABLE late (id INTEGER PRIMARY KEY);\n');
remove(file);
await alone(DEV, async () => {
  const over = [];
  const asked = Array.from({ length: 6 }, () => get('/late').then(r => { over.push('late'); return [r.status, r.text]; }));
  await sleep(150);
  const plain = await get('/plain'); over.push('plain');
  same([plain.text, over[0]], ['plain', 'plain'], 'a page that needs no database is served meanwhile');
  same(await Promise.all(asked), Array(6).fill([200, '0']), 'every request that came while a migration ran waited for it');
});
// two programs that start at once run each once
fs.writeFileSync(bad, 'CREATE TABLE slow AS WITH RECURSIVE c(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM c WHERE x < 2000000) SELECT count(*) AS n FROM c;\n');
remove(file);
{
  const both = await Promise.all([0, 1].map(() => run(['migrate', dir], { env: { ...env, DATABASE: file } })));
  same([both.map(r => r.code), both.map(r => r.out.trim()).join('\n').split('\n').filter(l => l.startsWith('ran ')).sort()], [[0, 0], ['ran 001_notes.sql', 'ran 002_late.sql']], 'lyno migrate twice at once: each file runs one time', both);
}
fs.rmSync(bad);

// ---- each run is a batch of its own ----
{
  remove(file);
  const migrate = (...args) => run(['migrate', ...args, dir], { env: { ...env, DATABASE: file } });
  await migrate();
  fs.writeFileSync(bad, 'CREATE TABLE late (id INTEGER PRIMARY KEY);\n-- down\nDROP TABLE late;\n');
  same((await migrate()).out.trim(), 'ran 002_late.sql', 'a second run');
  same((await migrate('--rollback')).out.trim(), 'undone 002_late.sql', 'is undone alone');
  same(sqlite(file, "SELECT group_concat(name) FROM (SELECT name FROM sqlite_master WHERE type = 'table' AND name IN ('notes', 'late', 'users') ORDER BY name)"), 'notes,users', 'and the tables of the first stay');
}

// ---- looking at Studio runs no migration and changes nothing ----
remove(file);
sqlite(file, 'CREATE TABLE old (id INTEGER)');
await alone(DEV, async () => {
  for (const a of ['overview', 'db/tables', 'db/rows?table=old', 'migrations', 'queue', 'impersonation', 'ui/catalog', 'live', 'schedules']) same((await studio(a)).status, 200, `${a} of a database that waits for its migrations`);
  same((await studio('db/query', { sql: 'SELECT count(*) AS n FROM old' })).json.rows, [{ n: 0 }], 'the SQL Runner reads it');
  same([(await studio('overview')).json.tablesCount, (await studio('migrations')).json.migrations.map(m => m.status)], [1, ['pending', 'pending']], 'they still wait');
  same([sqlite(file, "SELECT group_concat(name) FROM sqlite_master"), sqlite(file, 'PRAGMA journal_mode'), fs.existsSync(file + '-wal')], ['old', 'delete', false], 'the file is as it was');
  same((await studio('migrations/run', {})).json.applied, ['001_notes.sql', '002_late.sql'], 'Run runs them, and names them');
  same((await studio('migrations/rollback', {})).json.rolledBack, undefined, 'the first of them has no -- down part');
  same((await get('/')).status, 200, 'and the app has its tables');
});
fs.rmSync(bad);

// ---- a statement without an end ----
remove(file);
const ENDLESS = 'WITH RECURSIVE c(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM c)';
await alone(DEV, async () => {
  await get('/');
  const t0 = Date.now(), ended = {};
  const read = studio('db/query', { sql: `${ENDLESS} SELECT count(*) FROM c` }).then(r => { ended.read = Date.now() - t0; return r; });
  await sleep(300);
  same([(await get('/')).status, (await get('/plain')).status, ended.read], [200, 200, undefined], 'while the SQL Runner reads without an end, the app answers, also from its database');
  const r = await read;
  check(r.status === 422 && /^Stopped after 10 seconds/.test(r.json.error) && ended.read >= 9000 && ended.read < 20000, 'it is stopped after ten seconds', [r.text, ended.read]);
  const w = studio('db/query', { sql: `CREATE TABLE much AS ${ENDLESS} SELECT x FROM c WHERE x < 0`, allowWrite: true });
  await sleep(300);
  same((await get('/plain')).status, 200, 'while one writes, a page that needs no database is served');
  const wr = await w;
  check(wr.status === 422 && /^Stopped after 10 seconds/.test(wr.json.error), 'and it is stopped too', wr.text);
  same([(await rpc(s, 'Ui.Pages.Index.add', ['a'])).json, (await studio('db/tables')).json.tables.some(t => t.name === 'much')], [{ ok: true, result: 1 }, false], 'nothing of it is kept, and the app writes on');
  const many = await studio('db/query', { sql: `${ENDLESS} SELECT x FROM c LIMIT 300000` });
  same([many.status, many.json.rows.length, many.json.count, many.json.rows[199]], [200, 200, 300000, { x: 200 }], 'of many rows the first 200 are shown, and all are counted');
  let slow = false;
  const visitor = get('/slow').then(r => { slow = true; return r.text; });
  await sleep(100);
  same([(await get('/plain')).text, slow], ['plain', false], "a visitor's slow query holds up no page that needs no database");
  same(await visitor, '6000000', 'and has its answer');
});
{
  // the server is told to stop in the middle of one: lyno serve and the app both end
  const port = await freePort();
  s = await serve(dir, port, { env: { ...env, DATABASE: file } });
  const ids = () => execFileSync('ps', ['-ax', '-o', 'pid=,command=']).toString().split('\n').filter(l => /tmp\/database\/(\.\/)?\.lyn-cache\/build\/app/.test(l)).map(l => Number(l.trim().split(' ')[0]));
  same(ids().length, 1, 'the app runs');
  const cut = studio('db/query', { sql: `${ENDLESS} SELECT count(*) FROM c` }).catch(() => 'cut off');
  await sleep(300);
  await s.stop();
  for (let i = 0; i < 40 && ids().length; i++) await sleep(50);
  same([await cut, ids()], ['cut off', []], 'and ends with lyno serve, also in the middle of a statement without an end');
  for (const id of ids()) process.kill(id, 'SIGKILL');
}

// ---- the file is replaced while the app runs ----
{
  remove(file);
  const backup = at('backup.sqlite');
  remove(backup);
  await alone(DEV, async () => {
    for (const t of ['a', 'b', 'c']) await rpc(s, 'Ui.Pages.Index.add', [t]);
    sqlite(backup, `${fs.readFileSync(path.join(migrations, '001_notes.sql'), 'utf8')} CREATE TABLE lyn_schema_migrations (id INTEGER PRIMARY KEY AUTOINCREMENT, migration TEXT NOT NULL UNIQUE, batch INTEGER NOT NULL, ran_at TEXT NOT NULL DEFAULT (datetime('now'))); INSERT INTO lyn_schema_migrations (migration, batch) VALUES ('001_notes.sql', 1); INSERT INTO notes (text) VALUES ('kept')`);
    fs.renameSync(backup, file);
    same((await rpc(s, 'Ui.Pages.Index.add', ['new'])).json, { ok: true, result: 2 }, 'after a backup is put back, the app reads and writes the file that is there');
    same(sqlite(file, 'SELECT group_concat(text) FROM notes; PRAGMA integrity_check'), 'kept,new\nok', 'what it wrote is in it, and nothing of the old one');
    check(/was replaced or deleted: it is opened anew/.test(s.log), 'the log says so');
    remove(file);
    same([(await rpc(s, 'Ui.Pages.Index.add', ['anew'])).json, fs.existsSync(file)], [{ ok: true, result: 1 }, true], 'after it was deleted, a new one is made, with its tables');
  });
}

// ---- DATABASE as an address ----
{
  const where = at('addresses');
  fs.rmSync(where, { recursive: true, force: true });
  fs.mkdirSync(path.join(where, 'database'), { recursive: true });
  fs.cpSync(migrations, path.join(where, 'database/migrations'), { recursive: true });
  const real = path.join(where, 'database/app.sqlite');
  sqlite(real, fs.readFileSync(path.join(migrations, '001_notes.sql'), 'utf8').replace(/CREATE TABLE notes[^\n]*\n/, ''));
  fs.rmSync(path.join(where, 'database/migrations'), { recursive: true });
  for (const DATABASE of ['database/app.sqlite', 'sqlite:database/app.sqlite', 'SQLite3:database/app.sqlite', 'sqlite://database/app.sqlite', 'file:database/app.sqlite', 'file:database%2Fapp.sqlite', `sqlite://${real}`, `file://${real}`])
    await alone({ ...DEV, DATABASE }, async () => {
      same([(await admin('schema')).status, (await studio('overview')).json.dbConnected], [401, true], `DATABASE=${DATABASE.replace(where, '/srv/shop')}: the console asks who is there, and Studio is connected`);
    }, where);
  same([fs.readdirSync(where).filter(f => f !== '.lyn-cache'), fs.readdirSync(path.join(where, 'database')).filter(f => !f.startsWith('app.sqlite'))], [['database'], []], 'and no other file is made');
  for (const [DATABASE, why] of [['postgres://app:S3cr/et@1@db.example/shop', /DATABASE is an address of postgres, and Lyn OCaml keeps its data in SQLite/], ['file:app.sqlite?mode=ro', /DATABASE has options/], ['sqlite:', /DATABASE names no file/]]) {
    const r = await run(['--port', '0'], { bin, cwd: where, env: { ...env, ...DEV, DATABASE } });
    check(r.code === 1 && why.test(r.out) && !r.out.includes('S3cr'), `DATABASE=${DATABASE.split('@')[0]} stops the start with the reason`, r.out);
  }
  fs.rmSync(where, { recursive: true, force: true });
}

// ---- the Admin Console while its accounts can't be read (contract point 25) ----
remove(file);
fs.writeFileSync(file, JUNK);
const UNREAD = /Who may get in can.{1,6}t be read, because the database doesn.{1,6}t answer/;
const COOKIES = 'lyn_session=0123456789012345678901234567; lyn_admin=0123456789012345678901234567';
for (const [who, more] of [['the developer', DEV], ['the developer, with accounts of the app\'s own', { ...DEV, FINDER: '1' }], ['a visitor in production', { APP_KEY: KEY }]])
  for (const Cookie of ['', COOKIES]) await alone(more, async () => {
    const what = `${who}${Cookie ? ', with old cookies' : ''}`;
    for (const url of ['/_lyn/admin', '/_lyn/admin/login']) {
      const r = await get(url, { ...HTML, Cookie });
      check(r.status === 403 && UNREAD.test(r.text) && !r.text.includes(NOT_ONE), `${what}: ${url} is the forbidden page with the reason`, r.text.slice(-300));
    }
    for (const [a, b] of [['schema'], ['rbac'], ['invoke', { id: 'x' }], ['login', { email: 'ann@example.com', password: 'x' }], ['dev-login', { id: '1' }]]) {
      if (a === 'dev-login' && more.APP_KEY) continue; // never in production
      const r = await admin(a, b, Cookie);
      check(r.status === 503 && r.json.ok === false && UNREAD.test(r.json.error) && !r.text.includes(NOT_ONE), `${what}: ${a} is a 503 without the driver's words`, r.text);
    }
    check(s.log.includes(`admin: who may get in can't be read: SQLite open error: ${NOT_ONE}`), 'the log has them');
  });
const zero = { permissions: 0, roles: 0, groups: 0 };
for (const Cookie of ['', COOKIES]) await alone({ ...DEV, GUARD: 'yes' }, async () => {
  const page = await get('/_lyn/admin', { ...HTML, Cookie }), r = await admin('schema', undefined, Cookie);
  same([page.status, r.status, r.json.rbacSummary, r.json.items], [200, 200, zero, []], `a guard that doesn't need the database lets in${Cookie ? ', also with old cookies' : ''}: nothing of Access Control, and no panel whose permission can't be looked up`);
  same((await admin('invoke', { id: 'registered:names' }, Cookie)).status, 403, 'nor does one run');
});
await alone({ ...DEV, GUARD: 'asks' }, async () => {
  same([(await admin('schema')).status, (await get('/_lyn/admin')).status], [503, 403], 'a guard that asks the database: closed, with the reason');
});
for (const more of [{ LYN_ADMIN_PASSWORD: 'correct horse' }, { CHECKED: '1' }]) await alone({ APP_KEY: KEY, ...more }, async () => {
  const what = more.CHECKED ? "the app's own check" : 'LYN_ADMIN_PASSWORD';
  same([(await get('/_lyn/admin')).status, (await admin('schema')).status], [200, 401], `${what}: the sign-in page is there`);
  same((await admin('login', { email: 'admin', password: 'wrong' })).status, 401, 'a wrong password is wrong');
  const right = await admin('login', { email: 'admin', password: more.CHECKED ? 'open sesame' : 'correct horse' });
  same(right.status, 200, `${what} signs in without the database`);
  const r = await admin('schema', undefined, right.cookie);
  same([r.status, r.json.loggedIn, r.json.rbacSummary, r.json.items.length], [200, true, zero, 1], 'and the console opens');
  same((await admin('schema', undefined, right.cookie.replace(/=...../, '=xxxxx'))).status, 401, 'for that session only');
  await admin('logout', {}, right.cookie);
  same((await admin('schema', undefined, right.cookie)).status, 401, 'until it signs out');
});
remove(file);
await alone({ ...DEV, GUARD: 'throws' }, async () => {
  const r = await get('/_lyn/admin');
  check(r.status === 403 && /rejected by the configured admin guard/.test(r.text) && !/broke/.test(r.text), 'a guard that fails lets nobody in', r.text.slice(-300));
  check(/admin guard: the guard broke/.test(s.log), 'and the log says what it failed with', s.log);
});
await alone(DEV, async () => { same((await admin('schema')).status, 200, 'without a database the console is open to the developer: there are no accounts'); });

// ---- pages while the database is down, for a visitor with a session ----
remove(file);
await alone({ ...DEV, FINDER: '1' }, async () => {
  const cookie = (await rpc(s, 'Ui.Pages.Index.enter', ['1'])).cookie;
  check(cookie.startsWith('lyn_session=') && /for some/.test((await get('/perm', { ...HTML, Cookie: cookie })).text), 'an administrator sees what a permission shows');
  same((await get('/mine', { ...HTML, Cookie: cookie })).status, 200, 'and a page for who is signed in');
  remove(file);
  fs.writeFileSync(file, JUNK);
  for (const Cookie of ['', cookie]) for (const url of ['/perm', '/live', '/plain', '/nowhere']) {
    const r = await get(url, { ...HTML, Cookie });
    check(r.status === (url === '/nowhere' ? 404 : 200) && !/for some/.test(r.text), `${url} ${Cookie ? 'with a session' : 'without one'} while the database is down`, [r.status, r.text.slice(-300)]);
  }
  same((await get('/mine', { ...HTML, Cookie: cookie })).status, 500, 'a guard is an error, never a yes or a no');
  same(s.log.match(/who is signed in can't be read/g)?.length, 1, 'the log says it once a minute, not at each page');
});
remove(file);

// ---- .env ----
{
  const at_ = at('env'), text = `APP_KEY=${KEY}\nLYN_ENV=production\n`;
  const utf16 = Buffer.concat([Buffer.from([0xff, 0xfe]), Buffer.from(text, 'utf16le')]);
  fs.rmSync(at_, { recursive: true, force: true });
  fs.mkdirSync(at_);
  fs.writeFileSync(path.join(at_, 'lyn.json'), '{"name": "Env"}');
  fs.mkdirSync(path.join(at_, 'ui'));
  fs.writeFileSync(path.join(at_, 'ui/index.lyno'), '[@route "GET", "/"] let Index () = <p>hello</p>');
  const said = async (bytes, mode = 0o600) => {
    fs.rmSync(path.join(at_, '.env'), { force: true });
    fs.writeFileSync(path.join(at_, '.env'), bytes);
    fs.chmodSync(path.join(at_, '.env'), mode);
    // it ends by itself: nothing here may start in development
    return run(['serve', at_, '--port', '0'], { env: { ...env, LYN_ENV: undefined } });
  };
  const PROD = /serve is for development/;
  for (const [what, bytes, re] of [['a byte order mark', '\ufeff' + text.split('\n').reverse().join('\n').trim(), PROD], ['line ends of an old Mac', text.replace(/\n/g, '\r'), PROD], ['Windows line ends', text.replace(/\n/g, '\r\n'), PROD],
    ['quotes and a comment', `LYN_ENV="production" # live\n`, PROD], ['a tab before the comment', `LYN_ENV=production\t# live\n`, PROD], ['a letter in Latin-1', Buffer.from('NAME=caf\xe9\nLYN_ENV=production', 'latin1'), PROD], ['a name nobody knows', 'LYN_ENV=staging\n', PROD],
    ['UTF-16', utf16, /\.env isn't a text in UTF-8/], ['a quote that isn\'t closed', 'A=1\nB="x\n', /\.env, line 2: B can't be read, its quote isn't closed/], ['text behind a closing quote', "B='x'y\n", /\.env, line 1: B can't be read, there is more behind its closing quote/]]) {
    const r = await said(bytes);
    check(r.code === 2 && re.test(r.out), `.env with ${what} never starts lyno serve in development`, r.out);
  }
  if (process.getuid() !== 0) { const r = await said(text, 0o000); check(r.code === 2 && /\.env can't be read: .*Permission denied/.test(r.out), 'nor one that can\'t be read', r.out); }
  fs.rmSync(at_, { recursive: true, force: true });
}
for (const f of [file]) remove(f);
done('A database with something wrong');
