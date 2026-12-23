// What an attacker would try, against the app `lyno build` made (production) and against `lyno serve` (development).
import { app, serve, run, ask, rpc, check, same, done, sleep, TMP, freePort } from './lib.mjs';
import fs from 'node:fs';
import net from 'node:net';
import os from 'node:os';
import path from 'node:path';

const dir = app('security', {
  'users.ml': `let () = Sql.migrate [ ("001", "CREATE TABLE users (id INTEGER PRIMARY KEY, name TEXT NOT NULL, role TEXT NOT NULL, hash TEXT NOT NULL)");
  ("002", "CREATE TABLE notes (owner INTEGER NOT NULL REFERENCES users (id) DEFERRABLE INITIALLY DEFERRED)") ]
let () = Sql.seed "users" (fun () -> List.iter (fun (n, r) -> ignore (Sql.insert "INSERT INTO users (name, role, hash) VALUES (?, ?, ?)" [ \`Text n; \`Text r; \`Text (Auth.hash (n ^ "-password")) ])) [ ("ann", "boss"); ("bob", "clerk"); ("cas", "guard") ])
let user r = Auth.user ~id:(string_of_int (Sql.int r "id")) ~name:(Sql.text r "name") ~role:(Sql.text r "role") ()
let () = Auth.users (fun id -> Sql.one "SELECT * FROM users WHERE id = ?" [ \`Text id ] user)
`,
  'ui/index.lyno': `[@server] [@public] [@rate_limit 8, 60]
let sign_in name password =
  let found = Sql.one "SELECT * FROM users WHERE name = ?" [ \`Text name ] (fun r -> (Users.user r, Sql.text r "hash")) in
  if Auth.check password (Option.map snd found) then (Auth.login (fst (Option.get found)); true) else refuse "The name or the password is wrong"
[@server] [@public] let sign_out () = Auth.logout ()
[@server] [@public] let who () = match Auth.current () with Some u -> u.name ^ " " ^ u.role | None -> "nobody"
[@server] [@auth] let own () = "own"
[@server] [@permission "orders.edit"] let edit () = "edited"
[@server] [@permission "orders.see"] let see () = "seen"
[@server] [@role "boss"] [@role "guard"] let gate () = "open"
[@server] [@public] [@rate_limit 3, 60] let few () = "ok"
[@server] [@public] let broken () : string = failwith "the password of the database is hunter2"
[@server] [@public] let number (n : int) = n + 1
[@server] [@public] let file_for key = Storage.put key "<svg onload=alert(1)>"; Storage.url key
[@server] [@public] let write_to address subject = Mail.send ~to_:address ~subject "Hello"
[@server] [@public] let mails () = List.length (Mail.sent ())
[@server] [@public] let set_role name role = Sql.run "UPDATE users SET role = ? WHERE name = ?" [ \`Text role; \`Text name ]
[@server] [@public] let remove name = Sql.run "DELETE FROM users WHERE name = ?" [ \`Text name ]
[@server] [@public] let wait_idle seconds = Sql.run "UPDATE lyn_sessions SET seen = seen - ?" [ \`Int seconds ]
[@server] [@public] let hash_of name = Option.get (Sql.one "SELECT hash FROM users WHERE name = ?" [ \`Text name ] (fun r -> Sql.text r "hash"))
[@server] [@public] let sessions () = Sql.all "SELECT hash FROM lyn_sessions" [] (fun r -> Sql.text r "hash")
[@server] [@public] let news () = Live.send "orders"
[@server] [@public] let token () = match Auth.current () with Some u -> Auth.make_token ~name:"t" u.id | None -> refuse "no"
[@server] [@public] let everywhere () = match Auth.current () with Some u -> Auth.logout_everywhere u.id | None -> ()
[@server] [@public] let total (l : int list) = List.length l
[@server] [@public] let orphan () = Sql.transaction (fun () -> Sql.run "INSERT INTO notes (owner) VALUES (99)" [])
[@server] [@public] let not_called () = "not called"
let helper () = "helper"

[@endpoint "POST", "/api/change"] [@auth] let change () = Response.text "changed"
[@endpoint "POST", "/api/hook", cross_site=true] let hook () = Response.text "hooked"
[@endpoint "GET", "/api/csv"] let csv () = Response.csv ~name:"a\\"b\\r\\nX: y.csv" [ [ "=1+1"; "-5"; "@x"; "a,b"; "say \\"x\\"" ] ]
[@endpoint "GET", "/api/broken"] let api_broken () : Response.t = failwith "hunter2"
[@endpoint "GET", "/api/away"] let away ~next () = Response.redirect next
[@endpoint "GET", "/api/by-hand"] [@public] let by_hand ~next () = Response.text ~status:302 "" |> Response.with_header "location" next
[@endpoint "GET", "/api/header"] let header ~v () = Response.text "x" |> Response.with_header "X-Mine" v
[@endpoint "POST", "/api/size"] let size () = Response.text (string_of_int (String.length (Request.body ())))
[@endpoint "POST", "/api/upload"] let upload () = match Request.file "f" with Some f -> Response.text (f.name ^ " " ^ f.kind) | None -> Response.text "none"

[@route "GET", "/"]
let Index ?(q = "") () =
  let t = state "" in
  let items = live "orders" (who ()) in
  let all () =
    ignore (sign_in "" ""); sign_out (); ignore (who ()); ignore (own ()); ignore (edit ()); ignore (see ()); ignore (gate ()); ignore (few ()); ignore (broken ());
    ignore (number 1); ignore (file_for ""); write_to "" ""; ignore (mails ()); ignore (set_role "" ""); ignore (remove ""); ignore (wait_idle 1); ignore (hash_of ""); ignore (sessions ()); news (); ignore (token ()); everywhere (); ignore (total []); ignore (orphan ())
  in
  <main><button onClick={fun _ -> all ()}>x</button>
    <p id="q" title={q}>{q}</p><a id="link" href={q}>l</a><input value={t} onInput={fun e -> t := Event.value e ^ q} /><i>{items}{Request.ip ()}</i>
    <textarea>{q}</textarea></main>

[@route "GET", "/mine"] [@auth] let Mine () = Page.title "Mine"; <p>mine</p>
[@route "GET", "/orders"] [@permission "orders.edit"] let Orders () = <p>orders</p>
[@route "GET", "/sign-in"] let Sign_in () = <p>sign in</p>
[@route "GET", "/broken"] let Broken () = failwith "hunter2"
[@route "GET", "/go"] let Go ~next () = Page.redirect next; <p>gone</p>
[@route "GET", "/form"] let Form ?(q = "") () =
  <form><textarea value={q} name="a" /><textarea value={true} name="b" /><textarea value={(None : string option)} name="c">old</textarea><textarea value={5} name="d" />
    <select value={q} name="e"><option value="x" selected>X</option><option value={"\n<y>"}>Y</option><option value={"\n<y>"}>Y2</option></select></form>
[@route "GET", "/n/:id"] let N ~(id : int) () = <p>{id}</p>
[@route "GET", "/slow/:name"] let Slow ~name () = Page.title name; Thread.delay 0.05; <p>{name} {who ()}</p>

[@admin group="<b>Shop</b>", title="<img src=x onerror=alert(1)>"] [@permission "orders.see"] let panel ?search () = Admin.table [ "<i>N</i>" ] [ [ Option.value ~default:"<script>alert(1)</script>" search ] ]
[@admin group="Shop", title="Wipe", kind="action"] [@role "boss"] let wipe ~sure () = Admin.done_ ("wiped " ^ sure)
`,
  'public/ok.txt': 'ok', 'public/.hidden': 'hidden', '.env': 'SECRET_THING=hunter2\n',
}, { login: '/sign-in', roles: { boss: ['*'], clerk: ['orders.see'], guard: [] } });
fs.writeFileSync(path.join(TMP, 'outside.txt'), 'outside');
fs.symlinkSync(path.join(TMP, 'outside.txt'), path.join(dir, 'public/link.txt'));

const built = await run(['build', dir]);
if (!check(built.code === 0, 'the app compiles', built.out)) { done('security'); process.exit(); }
check(/link\.txt/.test(built.out) && !fs.existsSync(path.join(dir, 'dist/public/link.txt')), 'a link out of public/ isn\'t copied into the build', built.out);
fs.symlinkSync(path.join(TMP, 'outside.txt'), path.join(dir, 'dist/public/link.txt'));
const at = path.join(dir, 'dist'), bin = path.join(at, 'app');
const KEY = '7b1fe0c29a5d4e8836f2bb90cc41de57a0137f6e';
const base = { APP_KEY: KEY, HOSTS: 'shop.example', LYN_ADMIN_HOSTS: 'shop.example', LYN_ENV: '', MAIL_COMMAND: '/bin/cat', REQUEST_SECONDS: '2', MAX_CONNECTIONS: '40' };
const PORT = await freePort();
const start = (env = {}) => serve(at, PORT, { bin, args: ['--port', String(PORT)], cwd: at, env: { ...base, ...env } });

// ---- it doesn't start with the doors open ----
for (const [what, env, re] of [['no key', { APP_KEY: '' }, /APP_KEY is missing/], ['a weak key', { APP_KEY: 'a'.repeat(50) }, /too easy/], ['a setting that isn\'t a number', { MAX_BODY: '10MB' }, /MAX_BODY/]]) {
  const r = await Promise.race([run(['--port', String(PORT)], { bin, cwd: at, env: { ...base, ...env } }), sleep(20000).then(() => ({ code: 0, out: 'it runs' }))]);
  check(r.code !== 0 && re.test(r.out), `it doesn't start with ${what}`, r.out);
}

let s = await start();
const H = { Host: 'shop.example' }, HTML = { ...H, Accept: 'text/html' };
const get = (url, headers = {}) => ask(s, url, { headers: { ...HTML, ...headers } });
const f = (name, args = [null], cookie = '', headers = {}) => rpc(s, `Ui.Index.${name}`, args, cookie, { ...H, ...headers });
const login = async (name, cookie = '') => (await f('sign_in', [name, `${name}-password`], cookie)).cookie;

// ---- production is production without being told ----
same((await get('/_lyn/studio')).status, 404, 'the built program has no Studio, with LYN_ENV left out');
same((await get('/_lyn/hmr')).status, 404, 'nor hot reloading');
await s.stop();
s = await start({ LYN_ENV: 'Prodution' });
same([(await get('/_lyn/studio')).status, (await get('/_lyn/hmr')).status], [404, 404], 'a LYN_ENV that is misspelled is production');
same(s.log.match(/LYN_ENV is \"prodution\", which isn't a name Lyn knows[^\n]*this runs as production/g)?.length, 1, 'and the log says so, once');
await s.stop();
s = await start({ LYN_ENV: ' Prod ' });
check((await get('/_lyn/studio')).status === 404 && !/isn't a name/.test(s.log), 'prod, in any case and with spaces, is known');
same((await ask(s, '/', { headers: { Host: 'evil.example' } })).status, 403, 'another host name is refused');
for (const [what, r] of [['a page', await get('/broken')], ['an endpoint', await get('/api/broken')], ['a function', await f('broken')]])
  check(r.status === 500 && !/hunter2|Failure|\.ml|\.lyno/.test(r.text) && /Something went wrong/.test(r.text), `${what} that fails tells the visitor nothing more`, r.text);
check(/hunter2/.test(s.log), 'the log has the reason');

// ---- functions ----
const unknown = await f('nope');
for (const n of ['not_called', 'helper', 'change', 'panel', 'Index', 'users']) {
  const r = await f(n);
  same([r.status, r.text], [404, unknown.text], `${n} isn't a function to call, and looks like one that doesn't exist`);
}
check(!unknown.text.includes('nope'), 'the answer doesn\'t repeat the name');
same((await f('who', [null], '', { 'X-Lyn-Rpc': '' })).status, 403, 'a call without Lyn\'s header');
same((await f('who', [null], '', { 'Sec-Fetch-Site': 'cross-site' })).status, 403, 'a call from another site');
same((await f('who', [null], '', { 'Sec-Fetch-Site': 'same-site' })).status, 403, 'a call from a neighbour\'s subdomain');
same((await f('who', [null], '', { Origin: 'https://evil.example' })).status, 403, 'a call with another origin');
same((await f('who', [null], '', { 'Content-Type': 'text/plain' })).status, 415, 'a call that isn\'t JSON');
same((await get('/_lyn/rpc')).status, 405, 'a call with GET');
for (const a of [[], ['1'], [1.5], [null], [{}], [[1]], [1, 2], [1e300]]) same((await f('number', a)).status, 400, `number takes an int, not ${JSON.stringify(a)}`);
same((await f('number', [41])).json, { ok: true, result: 42 }, 'and an int is fine');
for (const body of ['', '{', '[]', '{"fn":1}', '{"fn":"Ui.Index.who","args":{}}', '"x"', `{"batch":[${Array(101).fill('{}')}]}`, '['.repeat(100000)])
  check((await ask(s, '/_lyn/rpc', { method: 'POST', body, headers: { ...H, 'Content-Type': 'application/json', 'X-Lyn-Rpc': '1' } })).status === 400, `a call that makes no sense: ${body.slice(0, 30)}`);

// ---- who may what ----
const ann = await login('ann'), bob = await login('bob'), cas = await login('cas');
same([(await f('who', [null], ann)).json.result, (await f('who', [null], bob)).json.result, (await f('who')).json.result], ['ann boss', 'bob clerk', 'nobody'], 'signing in');
const want = { own: [401, 200, 200, 200], edit: [401, 200, 403, 403], see: [401, 200, 200, 403], gate: [401, 200, 403, 200] };
for (const [n, w] of Object.entries(want)) { const got = []; for (const c of ['', ann, bob, cas]) got.push((await f(n, [null], c)).status); same(got, w, `${n}: visitor, boss, clerk, guard`); }
same([(await get('/orders', { Cookie: bob })).status, (await get('/orders', { Cookie: ann })).status], [403, 200], 'a page with a permission');
const away = await get('/mine?x=1');
same([away.status, away.headers.location], [303, '/sign-in?next=%2Fmine%3Fx%3D1'], 'a page for who is signed in sends to the login');
{ const r = []; for (let i = 0; i < 5; i++) r.push((await f('few')).status); same(r, [200, 200, 200, 429, 429], 'a rate limit'); }
same((await f('few', [null], '', { 'X-Forwarded-For': '9.9.9.9' })).status, 429, 'an invented address doesn\'t get round it');
same((await f('sign_in', ['ann', 'wrong'])).status, 422, 'a wrong password');
check((await f('hash_of', ['ann'])).json.result.startsWith('$lyn$pbkdf2-sha256$600000$'), 'passwords: PBKDF2-SHA256, 600,000 rounds');

// ---- sessions ----
const raw = (await ask(s, '/_lyn/rpc', { method: 'POST', body: JSON.stringify({ fn: 'Ui.Index.sign_in', args: ['ann', 'ann-password'] }), headers: { ...H, 'Content-Type': 'application/json', 'X-Lyn-Rpc': '1', Cookie: 'lyn_session=' + 'a'.repeat(43) } })).headers['set-cookie'][0];
check(/HttpOnly/.test(raw) && /SameSite=Lax/.test(raw) && !raw.includes('a'.repeat(43)), 'the cookie is the server\'s own, and no script reads it', raw);
const hashes = (await f('sessions')).json.result, token = ann.split('=')[1];
check(hashes.length >= 3 && !hashes.includes(token), 'the database keeps hashes of sessions, not what is in the cookie');
same((await f('who', [null], `lyn_session=${hashes[0]}`)).json.result, 'nobody', 'and a hash isn\'t a session');
const ann2 = await login('ann', ann);
same([(await f('who', [null], ann)).json.result, (await f('who', [null], ann2)).json.result], ['nobody', 'ann boss'], 'signing in again ends the session before it');
await f('set_role', ['bob', 'boss']);
same((await f('edit', [null], bob)).status, 200, 'a new role counts at once');
await f('set_role', ['bob', 'clerk']);
same((await f('edit', [null], bob)).status, 403, 'and so does losing it');
const bearer = { Authorization: `Bearer ${(await f('token', [null], bob)).json.result}` };
same([(await f('who', [null], '', bearer)).json.result, (await f('who', [null], '', { Authorization: 'Bearer lyn_x' })).json.result], ['bob clerk', 'nobody'], 'a token for a program');
await s.stop(); s = await start();
same((await f('who', [null], ann2)).json.result, 'ann boss', 'a session outlives a restart');
await f('sign_out', [null], ann2);
same((await f('who', [null], ann2)).json.result, 'nobody', 'signing out ends it on the server');
await s.stop(); s = await start();
same((await f('who', [null], ann2)).json.result, 'nobody', 'also after a restart');
await f('remove', ['cas']);
same((await f('who', [null], cas)).json.result, 'nobody', 'who is removed is out at once');
await f('wait_idle', [13 * 3600]);
same((await f('who', [null], bob)).json.result, 'nobody', 'a session nobody used for 12 hours is over');
const bob2 = await login('bob');
await f('everywhere', [null], bob2);
same([(await f('who', [null], bob2)).json.result, (await f('who', [null], '', bearer)).json.result], ['nobody', 'nobody'], 'signing out everywhere ends sessions and tokens');

// ---- requests from other sites ----
const ann3 = await login('ann');
const post = (url, headers = {}, body = '') => ask(s, url, { method: 'POST', body, headers: { ...H, ...headers } });
same([(await post('/api/change', { Cookie: ann3 })).status, (await post('/api/change', { Cookie: ann3, Origin: 'https://evil.example' })).status, (await post('/api/change', { Cookie: ann3, 'Sec-Fetch-Site': 'cross-site' })).status, (await post('/api/change', { Cookie: ann3, Origin: 'null' })).status], [200, 403, 403, 403], 'a form on another site can\'t use the visitor\'s cookie');
same((await post('/api/hook', { Origin: 'https://pay.example' })).status, 200, 'an endpoint that says cross_site=true takes it');

// ---- admin ----
const guestConsole = await get('/_lyn/admin');
check(guestConsole.status === 200 && guestConsole.text.includes('<title>Sign In'), 'the console asks a guest who is there', guestConsole.text.slice(0, 300));
same((await get('/_lyn/admin', { Cookie: await login('bob') })).status, 200, 'and lets in who may use a panel');
const bob3 = await login('bob');
const AH = { 'X-Lyn-Admin': '1', 'Content-Type': 'application/json' };
const adminApi = (url, cookie, { method = 'GET', body, headers = {} } = {}) => ask(s, '/_lyn/admin/api/' + url, { method, body, headers: { ...H, ...AH, Cookie: cookie, ...headers } });
const invoke = (fn, args, cookie, headers) => adminApi('invoke', cookie, { method: 'POST', body: JSON.stringify({ id: `admin_rpc:Ui.Index.${fn}`, args }), headers });
const schema = (await adminApi('schema', bob3)).json;
same(schema.items.map(i => [i.title, i.group]), [['<img src=x onerror=alert(1)>', '<b>Shop</b>']], 'titles and groups are data, and a panel that isn\'t yours isn\'t there');
const cells = await invoke('panel', {}, bob3);
same([cells.headers['content-type'].split(';')[0], cells.headers['x-content-type-options'], cells.json.result], ['application/json', 'nosniff', [{ '<i>N</i>': '<script>alert(1)</script>' }]], 'cells are JSON, never markup');
same((await invoke('wipe', { sure: 'yes' }, bob3)).status, 403, 'nor can it be run');
same((await invoke('wipe', { sure: 'yes' }, ann3, { 'X-Lyn-Admin': '' })).status, 403, 'an action needs the console\'s header');
same((await invoke('wipe', { sure: 'yes' }, ann3, { Origin: 'https://evil.example' })).status, 403, 'another site can\'t run it');
same((await invoke('wipe', { sure: 'yes' }, ann3, { 'Sec-Fetch-Site': 'cross-site' })).status, 403, 'nor a page of another site that hides its origin');
same((await adminApi('invoke', ann3)).status, 405, 'an address alone doesn\'t run an action');
same((await invoke('wipe', { sure: 'yes' }, ann3)).json.result, { message: 'wiped yes' }, 'the console does');
same((await adminApi('schema', '')).status, 401, 'the API asks who is there');
for (const k of ['cache-control', 'x-frame-options', 'cross-origin-resource-policy', 'referrer-policy']) check(guestConsole.headers[k], `the console's answers have ${k}`);

// ---- what goes into a page ----
const bad = `"><script>alert(1)</script><!--</script>`;
const p = await get('/?q=' + encodeURIComponent(bad));
check(!p.text.includes('<script>alert') && p.text.split('</script>').length === p.text.split('<script').length, 'text, attributes, textareas and state are escaped', p.text);
check((await get('/?q=' + encodeURIComponent(' java\nscript:alert(1)'))).text.includes('href="about:blank"'), 'a javascript: address isn\'t a link', (await get('/?q=' + encodeURIComponent('javascript:alert(1)'))).text.match(/<a id="link[^>]*>/)?.[0]);
const csp = p.headers['content-security-policy'], nonce = csp.match(/'nonce-(\w+)'/)[1];
check(!/unsafe/.test(csp) && [...p.text.matchAll(/<script(?! type="application\/json")[^>]*>/g)].every(m => m[0].includes(nonce)), 'scripts run only with the page\'s nonce', csp);
check((await get('/')).headers['content-security-policy'] !== csp, 'which is new each time');
same([p.headers['x-content-type-options'], p.headers['x-frame-options'], p.headers['cache-control']], ['nosniff', 'SAMEORIGIN', 'private, no-store'], 'the other headers');
for (const u of ['/n/1%0a', '/n/0x10', '/n/1e3', '/n/99999999999999999999', '/n/%31%00', '/n/+1', '/n/1_0']) same((await get(u)).status, 404, `${u} isn't a number`);
same((await get('/n/12')).status, 200, '/n/12 is');

// ---- addresses, files ----
// (as the address is sent: a character that a server leaves out of a header would make another address of what was checked)
const elsewhere = ['//evil.example', 'https://evil.example', 'http:/evil.example', 'http:evil.example', '/\\evil.example', '\\\\evil.example', 'javascript:alert(1)', '', 'evil.example', ' //evil.example', ' /mine', '/mine evil',
  ...['\t', '\n', '\r', '\r\n', '\0', '\x01', '\x0b', '\x1f', '\x7f'].flatMap(c => [`/${c}/evil.example`, `${c}//evil.example`, `/mine${c}`, `/${c}\\evil.example`])];
for (const at of ['/api/away', '/go']) for (const u of elsewhere) { const r = await get(`${at}?next=${encodeURIComponent(u)}`); check(r.status === 500 && !r.headers.location, `${at}: no redirect to ${JSON.stringify(u)}`, [r.status, r.headers.location]); }
for (const at of ['/api/away', '/go']) for (const u of ['/mine', '/', '/a?b=//evil.example&c=http://x', '/a//b', '/@evil.example', '/%09/evil.example']) same((await get(`${at}?next=${encodeURIComponent(u)}`)).headers.location, u, `${at}: ${u} is within the site`);
// a character beyond ASCII is percent-encoded: were it cut to one byte, U+010A would be a line break and U+012F a slash (read from the connection itself)
const whole = url => new Promise(r => { const c = net.connect(PORT, '127.0.0.1'), all = []; c.on('connect', () => c.write(`GET ${url} HTTP/1.1\r\nHost: shop.example\r\nAccept: text/html\r\nConnection: close\r\n\r\n`)); c.on('data', d => all.push(d)); c.on('close', () => r(Buffer.concat(all).toString('latin1'))); });
for (const at of ['/api/away', '/go', '/api/by-hand'])
  for (const [next, goes] of [['/%C4%8D', '/%C4%8D'], ['/%C4%AF/other.example', '/%C4%AF/other.example'], ['/x%C4%8D%C4%8ASet-Cookie:a=1', '/x%C4%8D%C4%8ASet-Cookie:a=1'], ['/%F0%9F%8D%B5?q=%2520%C3%A9', '/%F0%9F%8D%B5?q=%20%C3%A9'], ['/%FF', '/%FF']]) {
    const head = (await whole(`${at}?next=${next}`)).split('\r\n\r\n')[0];
    same([head.split('\r\n').filter(l => /^location:/i.test(l)).map(l => l.replace(/^l/, 'L')), /[^\r\n\x20-\x7e]/.test(head), /^set-cookie: a=1/im.test(head)], [[`Location: ${goes}`], false, false], `${at}: next=${next}`);
  }
for (const next of ['%C4%8D%C4%8A', '%C4%AF%C4%AF/other.example']) check(!/^location:/im.test(await whole(`/api/away?next=${next}`)), `no redirect to ${next}`);
// a form as it is served, without any script: what a browser's parser makes of it is what was asked for
const area = (page, name) => page.match(new RegExp(`<textarea name="${name}">([^]*?)</textarea>`))?.[1].replace(/\r\n?/g, '\n').replace(/^\n/, '').replaceAll('&lt;', '<').replaceAll('&gt;', '>');
const form = (await get('/form?q=' + encodeURIComponent('\n<y>'))).text;
same(['a', 'b', 'c', 'd'].map(n => area(form, n)), ['\n<y>', '1', '', '5'], 'the text of a <textarea value={...}>, its first line break too');
same([...form.matchAll(/<option[^>]*?( selected[^>]*)?>([^<]*)/g)].filter(m => m[1]).map(m => m[2]), ['Y'], '<select value={...}>: that option, once, and no other');
same([area((await get('/form')).text, 'a'), area((await get('/form?q=%0D%0Aa')).text, 'a')], ['', '\na'], 'an empty one, and a Windows line break');
const split = await get('/api/header?v=' + encodeURIComponent('a\r\nSet-Cookie: x=1')); check(!split.headers['set-cookie'] && split.status === 500, 'a header can\'t be two');
const csv = await get('/api/csv');
same(csv.text, `'=1+1,-5,'@x,"a,b","say ""x"""\r\n`, 'CSV: no formulas, numbers stay numbers');
check(/^attachment; filename="[\w.-]+"$/.test(csv.headers['content-disposition']), 'a safe file name', csv.headers['content-disposition']);
same((await get('/ok.txt')).text, 'ok', 'a public file');
for (const u of ['/.hidden', '/link.txt', '/../.env', '/%2e%2e/.env', '/..%2f.env', '/%2e%2e%2fapp', '/ok.txt%00.css', '/..%5c.env', '/.env', '/data/app.db', '/lyn.json']) { const r = await rawAsk(`GET ${u} HTTP/1.1\r\nHost: shop.example\r\nConnection: close\r\n\r\n`); check(/^HTTP\/1.1 4\d\d/.test(r) && !/outside|hunter2|SQLite/.test(r), `${u} isn't served`, r.slice(0, 200)); }
const url = (await f('file_for', ['notes/a.svg'])).json.result;
const file = await get(url);
check(file.status === 200 && /attachment/.test(file.headers['content-disposition']) && /sandbox/.test(file.headers['content-security-policy']), 'a stored file comes as a download that runs nothing', JSON.stringify(file.headers));
same([(await get(url.replace('a.svg', 'b.svg'))).status, (await get(url.replace(/until=\d+/, m => m + '0'))).status, (await get(url.replace(/sign=./, 'sign=0').replace(/sign=0/, 'sign=1'))).status === 200 && !/sign=1/.test(url), (await get(url.split('?')[0])).status], [404, 404, false, 404], 'only with its signature, until its time');
for (const k of ['../x', '/etc/x', 'a/../../x', '.env', 'a//b', 'a\nb', 'a\0b']) same((await f('file_for', [k])).status, 500, `${JSON.stringify(k)} isn't a key`);
const up = (name, type) => ask(s, '/api/upload', { method: 'POST', headers: { ...H, 'Content-Type': 'multipart/form-data; boundary=XX' }, body: `--XX\r\nContent-Disposition: form-data; name="f"; filename="${name}"\r\nContent-Type: ${type}\r\n\r\n<svg>\r\n--XX--\r\n` });
same([(await up('../../etc/pass wd.svg', 'image/png')).text, (await up('..', 'x/y')).text], ['pass_wd.svg application/octet-stream', 'file application/octet-stream'], 'an upload\'s name is made safe, and what it says it is isn\'t believed');
{ const t = Date.now(), r = await up('.'.repeat(1500000) + 'a', 'x/y'); same([r.text, Date.now() - t < 5000], ['a application/octet-stream', true], 'a name of 1,500,000 dots costs no time'); }
for (const a of ['a@b.c\nBcc: x@y.z', 'a@b.c,x@y.z', '-oQ/tmp@x.y', 'a b@c.d', 'no']) same((await f('write_to', [a, 'x'])).status, 422, `mail: ${JSON.stringify(a)} isn't an address`);
same((await f('write_to', ['a@b.c', 'Hi\r\nBcc: x@y.z'])).status, 200, 'a subject with a line break is sent as one line');

// ---- HTTP itself ----
function rawAsk(text, wait = 4000) {
  return new Promise(r => {
    const c = net.connect(PORT, '127.0.0.1'); let out = '';
    c.on('connect', () => c.write(text)); c.on('data', d => out += d); c.on('error', () => r(out)); c.on('close', () => r(out));
    setTimeout(() => { c.destroy(); r(out); }, wait).unref();
  });
}
const P = 'POST /api/size HTTP/1.1\r\nHost: shop.example\r\nConnection: close\r\n';
for (const [what, text, status] of [
  ['two lengths', `${P}Content-Length: 3\r\nContent-Length: 4\r\n\r\nabcd`, 400],
  ['a length and chunks', `${P}Content-Length: 3\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n`, 400],
  ['a length with a sign', `${P}Content-Length: +3\r\n\r\nabc`, 400],
  ['a length that is too long', `${P}Content-Length: 99999999999999999999\r\n\r\n`, 400],
  ['chunks with a name of their own', `${P}Transfer-Encoding: xchunked\r\n\r\n`, 501],
  ['a chunk that isn\'t one', `${P}Transfer-Encoding: chunked\r\n\r\n-1\r\nabc\r\n0\r\n\r\n`, 400],
  ['a huge chunk', `${P}Transfer-Encoding: chunked\r\n\r\nFFFFFFF\r\n`, 413],
  ['a header on two lines', `${P}X-A: a\r\n b\r\nContent-Length: 0\r\n\r\n`, 400],
  ['a space before the colon', `${P}Content-Length : 3\r\n\r\nabc`, 400],
  ['a lone line feed', 'GET / HTTP/1.1\nHost: shop.example\n\n', 0],
  ['two hosts', 'GET / HTTP/1.1\r\nHost: shop.example\r\nHost: evil.example\r\nConnection: close\r\n\r\n', 400],
  ['no host', 'GET / HTTP/1.1\r\nConnection: close\r\n\r\n', 400],
  ['a whole address', 'GET http://evil.example/ HTTP/1.1\r\nHost: shop.example\r\n\r\n', 400],
  ['a large head', `GET / HTTP/1.1\r\nHost: shop.example\r\nX: ${'a'.repeat(20000)}\r\n\r\n`, 431],
  ['many headers', `GET / HTTP/1.1\r\nHost: shop.example\r\n${'X: a\r\n'.repeat(200)}\r\n`, 431],
  ['a large body', `${P}Content-Length: 99999999\r\n\r\n`, 413],
]) { const r = await rawAsk(text, 5000); check(status === 0 ? !r.startsWith('HTTP/1.1 200') : r.startsWith(`HTTP/1.1 ${status}`), `${what}: ${status || 'no page'}`, r.slice(0, 120)); }
for (const n of [10, 8191, 8192, 8193, 70000, 3000000]) same((await post('/api/size', {}, 'x'.repeat(n))).text, String(n), `a body of ${n} bytes`);
check((await rawAsk(`${P}Transfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n2\r\nde\r\n0\r\n\r\n`)).endsWith('\r\n\r\n5'), 'chunks');
{
  // each of them a byte: the time must grow with their number, not with its square
  const n = 400000, from = Date.now(), r = await rawAsk(`${P}Transfer-Encoding: chunked\r\n\r\n${'1\r\na\r\n'.repeat(n)}0\r\n\r\n`, 15000);
  check(r.endsWith(`\r\n\r\n${n}`), `${n} chunks of one byte are read`, `${r.slice(0, 100)} after ${Date.now() - from} ms`);
}
// ---- values that are too much, and a transaction that can't be saved ----
same((await f('total', [Array(1500000).fill(1)])).json.result, 1500000, 'a list of 1.5 million numbers doesn\'t use up the stack');
for (const n of ['-9223372036854775808', '9223372036854775807', '-9007199254740994']) same((await ask(s, '/_lyn/rpc', { method: 'POST', headers: { ...H, 'Content-Type': 'application/json', 'X-Lyn-Rpc': '1' }, body: `{"fn":"Ui.Index.number","args":[${n}]}` })).status, 400, `${n} isn't a number the browser could have sent`);
same([(await f('orphan')).status, (await f('orphan')).status, (await f('set_role', ['cas', 'guard'])).status], [500, 500, 200], 'a transaction that can\'t be saved is undone');
same((await f('orphan')).status, 500, 'and again');
check(!/within a transaction/.test(s.log), 'without one that stays open', s.log.slice(-300));
check((await rawAsk(`POST /api/size HTTP/1.1\r\nHost: shop.example\r\nContent-Length: 3\r\n\r\nabcGET /ok.txt HTTP/1.1\r\nHost: shop.example\r\nConnection: close\r\n\r\n`)).endsWith('ok'), 'two requests in one go are two');
const t0 = Date.now(), slow = await rawAsk('GET / HTTP/1.1\r\nHost: sh', 9000);
check(/^HTTP\/1.1 408/.test(slow) && Date.now() - t0 < 5000, 'a request that doesn\'t go on is ended', `${slow.slice(0, 60)} after ${Date.now() - t0} ms`);
// many at once, each with its own answer
const [a1, b1] = [await login('ann'), await login('bob')];
const many = await Promise.all(Array.from({ length: 36 }, async (_, i) => { const n = `n${i}`, r = await get(`/slow/${n}`, { Cookie: i % 3 === 0 ? a1 : i % 3 === 1 ? b1 : '' }); return r.text.includes(`<title>${n}</title>`) && r.text.includes(`<p>${n} ${['ann boss', 'bob clerk', 'nobody'][i % 3]}</p>`); }));
same(many.filter(x => !x).length, 0, '36 visitors at once each get their own page');
const held = []; for (let i = 0; i < 40; i++) { const c = net.connect(PORT, '127.0.0.1'); c.on('error', () => {}); held.push(c); }
await sleep(300);
check(/^HTTP\/1.1 503/.test(await rawAsk('GET / HTTP/1.1\r\nHost: shop.example\r\nConnection: close\r\n\r\n', 1500)), 'more connections than there may be are told so');
held.forEach(c => c.destroy());
let back; for (let i = 0; i < 100 && !back; i++) { try { back = (await get('/ok.txt')).status === 200; } catch { /* not yet */ } if (!back) await sleep(50); }
check(back, 'and then the server goes on');

// ---- live ----
const channel = (html) => html.match(/"channel":"(\w+)"/)?.[1];
const mine = channel((await get('/', { Cookie: a1 })).text), theirs = channel((await get('/', { Cookie: b1 })).text);
check(mine && mine !== theirs && !/orders/.test(mine), 'a channel\'s name is each visitor\'s own');
const since = (await get('/_lyn/live?channels=x&since=0')).json.cursor;
await f('news');
const ev = async (names, cookie) => (await get(`/_lyn/live?channels=${names}&since=${since}`, { Cookie: cookie })).json.events.map(e => e.channel);
same([await ev(mine, a1), await ev(mine, b1), await ev('orders', a1), await ev(mine, '')], [[mine], [], [], []], 'a name taken from another visitor, or guessed, follows nothing');
// a page stays open while the server starts again: runtime/live.js ignores numbers that are lower than what it has seen
const live = async (from, tag = '') => { const r = await get(`/_lyn/live?channels=${mine}&since=${from}`, { Cookie: a1, 'If-None-Match': tag }); return { ...r, to: r.json?.cursor, tag: r.headers.etag, told: r.json?.events.length }; };
for (let i = 0; i < 5; i++) await f('news');
const before = await live(since);
await s.stop();
s = await start();
const again = await live(before.to);
check(again.told === 1 && again.to > before.to, 'after a restart an open page is told once that it may have missed something', [before.to, again.text]);
const quiet = await live(again.to, again.tag);
await f('news');
const news = await live(again.to, again.tag);
check(quiet.status === 304 && news.told === 1 && news.to > again.to, 'and hears of what happens then', [quiet.status, again.to, news.text]);
await s.stop();

// ---- development ----
const d = await serve(dir, PORT, { env: { HOSTS: '' } });
const dev = (url, headers) => ask(d, url, { headers: { Accept: 'text/html', ...headers } });
same((await dev('/_lyn/studio', { Host: `localhost:${PORT}` })).status, 200, 'Studio is there in development');
for (const u of ['/', '/_lyn/studio', '/_lyn/studio/api/db/rows?table=users', '/_lyn/admin', '/_lyn/hmr']) same((await dev(u, { Host: `evil.example:${PORT}` })).status, 403, `${u} under a name that another site made point here`);
for (const [h, v] of [['X-Forwarded-For', '1.2.3.4'], ['X-Real-IP', '1.2.3.4'], ['CF-Connecting-IP', '1.2.3.4'], ['True-Client-IP', '1.2.3.4'], ['X-Client-IP', '1.2.3.4'], ['X-Cluster-Client-IP', '1.2.3.4'], ['Fly-Client-IP', '1.2.3.4'], ['Forwarded', 'for=1.2.3.4'], ['X-Forwarded-Host', 'evil.example']])
  same((await dev('/_lyn/studio', { Host: 'localhost', [h]: v })).status, 403, `no Studio through a proxy (${h})`);
same((await dev('/_lyn/studio', { Host: 'localhost', 'X-Forwarded-For': '127.0.0.1' })).status, 200, 'but through a proxy on this computer that names only it (tests/test_visitor.mjs has the rest)');
same((await ask(d, '/_lyn/studio/api/cache/flush', { method: 'POST', headers: { Host: 'localhost', Origin: 'https://evil.example', 'X-Lyn-Studio': '1' } })).status, 403, 'nor for a form on another site');
await d.stop();
const lan = Object.values(os.networkInterfaces()).flat().find(i => i.family === 'IPv4' && !i.internal)?.address;
if (lan) {
  const w = await serve(dir, PORT, { args: ['serve', dir, '--port', String(PORT), '--host', '0.0.0.0'], env: { HOSTS: '' } });
  const from = (url) => new Promise(r => { const c = net.connect(PORT, lan); let o = ''; c.on('connect', () => c.write(`GET ${url} HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n`)); c.on('data', x => o += x); c.on('error', () => r('error')); c.on('close', () => r(o)); });
  const st = await from('/_lyn/studio');
  check(/^HTTP\/1.1 403/.test(st), 'with --host 0.0.0.0, Studio is still only for this computer', st.slice(0, 100));
  const adm = await from('/_lyn/admin');
  check(/^HTTP\/1.1 403/.test(adm) && /restricted to localhost/.test(adm), 'and the console too, while only the users table signs in (LYN_ADMIN_PASSWORD signs in from elsewhere)', adm.slice(0, 300));
  await w.stop();
} else console.log('  left out: this computer has no other address, so --host 0.0.0.0 wasn\'t tested');
done('security');
