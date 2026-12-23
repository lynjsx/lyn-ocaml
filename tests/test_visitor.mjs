// Who is on this computer (lib/local_visitor.ml): Studio, hot reloading, the Admin Console without a password and its
// quick sign-in answer nobody else. First the rule by itself, then over real sockets to `lyno serve`, with what tunnels
// and proxies send. node tests/test_visitor.mjs
import fs from 'node:fs';
import net from 'node:net';
import os from 'node:os';
import path from 'node:path';
import { app, check, done, freePort, run, same, serve, sleep } from './lib.mjs';

const PORT = await freePort();
const dir = app('visitor', {
  'ui/index.lyno': '[@route "GET", "/"]\nlet Home () = <p>home</p>\n',
  // (Studio's Run now runs the task in a process of its own: a count that both can see)
  'jobs.ml': 'let file = "runs.txt"\nlet ran () = Out_channel.with_open_gen [ Open_append; Open_creat ] 0o600 file (fun c -> output_char c \'x\')\nlet runs () = if Sys.file_exists file then (Unix.stat file).st_size else 0\n',
  'ui/tasks.lyno': '[@schedule "0 3 * * *"]\nlet tidy () = Jobs.ran ()\n[@endpoint "GET", "/runs"] [@public]\nlet count () = Response.text (string_of_int (Jobs.runs ()))\n',
  'tests/rule.ml': String.raw`module V = Lyn.Local_visitor
let req ?(peer = "127.0.0.1") headers = Lyn.Http.Request.make ~peer ~headers "GET" "/"
let all want l = List.iter (fun h -> Test.check (String.concat "; " (List.map (fun (k, v) -> k ^ ": " ^ v) h)) (V.is_local (req (("Host", "localhost:8000") :: h)) = want)) l

let () = Test.case "addresses" (fun () ->
  List.iter (fun a -> Test.check (a ^ " is this computer") (V.is_loopback a))
    [ "127.0.0.1"; "127.8.9.10"; "127.255.255.255"; "::1"; "0:0:0:0:0:0:0:1"; "::ffff:127.0.0.1"; "::FFFF:127.1.2.3"; "::ffff:7f00:1" ];
  List.iter (fun a -> Test.check ("'" ^ a ^ "' isn't") (not (V.is_loopback a)))
    [ ""; "128.0.0.1"; "10.0.0.1"; "0.0.0.0"; "::"; "::2"; "::ffff:10.0.0.1"; "2001:db8::1"; "127.0.0.1.evil.test"; "127.evil.example"; "127.0.0.evil"; "127.1"; "2130706433"; "0x7f.0.0.1"; "127.0.0.0x1";
      "127.0.0.01"; "0177.0.0.1"; "127.0.0.256"; "127.0.0.-1"; "127.0.0"; "127..0.1"; "[::1]"; "::1%lo0"; "::1%"; "::127.0.0.1"; "::ffff:127.1"; "::ffff:127.0.0.1.1"; "1::2::3"; ":"; "g::1"; "unknown";
      "local"; "localhost"; " 127.0.0.1"; "127.0.0.1\n"; "127.0.0.1\x00"; "127.0.0.1\xff" ])

let () = Test.case "the address that connected decides first" (fun () ->
  Test.same (List.map (fun peer -> V.is_local (req ~peer [])) [ "127.0.0.1"; "127.0.0.2"; "::1"; ""; "local"; "unknown"; "10.0.0.1"; "192.168.1.20" ]) [ true; true; true; false; false; false; false; false ];
  Test.same (V.is_local (req ~peer:"192.168.1.20" [ ("Host", "localhost"); ("X-Forwarded-For", "127.0.0.1") ])) false;
  Test.check "it says so" (Test.contains (Option.get (V.elsewhere (req ~peer:"192.168.1.20" []))) "another computer"))

let () = Test.case "every header that names an address" (fun () ->
  all false (List.map (fun k -> [ (k, "203.0.113.9") ])
    [ "X-Forwarded-For"; "X-Real-IP"; "CF-Connecting-IP"; "True-Client-IP"; "X-Client-IP"; "X-Cluster-Client-IP"; "Fly-Client-IP"; "X-Original-Forwarded-For"; "X_Forwarded_For"; "X.Forwarded.For"; "x-forwarded_for"; "CF_Connecting_IP"; "Forwarded-For" ]);
  all false (List.map (fun v -> [ ("X-Forwarded-For", v) ])
    [ "127.0.0.1, 203.0.113.9"; "203.0.113.9, 127.0.0.1"; "203.0.113.9:4000,127.0.0.1"; "2001:db8::7"; "[2001:db8::7]:4711"; "unknown"; "_hidden"; "localhost"; "127.1"; "::1%lo0"; "127.0.0.1:"; "127.0.0.1:8a"; "[::1]x"; "[::1";
      "[]:80"; "[[::1]]"; "::1]"; ":80"; "127.0.0.1 203.0.113.9"; "127.0.0.1:80 203.0.113.9"; "\"127.0.0.1"; "\"127.0.0.12"; "\"127.0.0.1\"x"; "127.0.0.1\xff"; "127.0.0.1;203.0.113.9" ]);
  all true (List.map (fun v -> [ ("X-Forwarded-For", v) ])
    [ "127.0.0.1"; "::1"; "127.0.0.1:5000, [::1]:80, ::ffff:127.0.0.9, 127.255.0.1"; "\"127.0.0.1\", \" ::1 \""; "[::1]"; "127.0.0.1,, " ]);
  (* every line counts, and one's own can't hide the proxy's *)
  all false [ [ ("X-Forwarded-For", "127.0.0.1"); ("X-Forwarded-For", "203.0.113.9") ]; [ ("X-Forwarded-For", "203.0.113.9"); ("X-Forwarded-For", "127.0.0.1") ];
    [ ("X_Forwarded_For", "127.0.0.1"); ("X-Forwarded-For", "203.0.113.9") ]; [ ("X-Forwarded-For", "127.0.0.1"); ("CF-Connecting-IP", "203.0.113.9") ] ])

let () = Test.case "Forwarded" (fun () ->
  all false (List.map (fun v -> [ ("Forwarded", v) ])
    [ "for=203.0.113.9"; "For = 203.0.113.9"; "proto=https;for=\"[2001:db8::7]:4711\""; "for=127.0.0.1, for=203.0.113.9"; "for=127.0.0.1;by=127.0.0.1,proto=https;FOR=203.0.113.9"; "for=unknown";
      "for=127.0.0.1 203.0.113.9"; "for=\"127.0.0.1\"x"; "for=\"127.0.0.1\" 203.0.113.9"; "for=\"127.0.0.1:, for=\"203.0.113.9:4711\";host=\"localhost\""; "for=\"127.0.0.1:, for=203.0.113.9"; "for=\"[::1], for=\"[2001:db8::7]:4711\"" ]);
  (* read from end to end: what could hide the proxy's part isn't local *)
  all false (List.map (fun v -> [ ("Forwarded", v) ])
    [ "for=127.0.0.1, proto=https for=203.0.113.9"; "for=127.0.0.1;by=\"x, for=203.0.113.9"; "for=127.0.0.1 x"; "for=127.0.0.1;proto=\"https\" for=203.0.113.9"; "for=127.0.0.1, for"; "for=127.0.0.1, =x"; "for=127.0.0.1;by=";
      "for="; "for=127.0.0.1, for=\"\""; "for=127.0.0.1;b y=c"; "for=127.0.0.1;by=a\"b"; "for=127.0.0.1;by=\"a\\\"b\""; "for=127.0.0.1\x00"; "for=127.0.0.1, x\xff=y"; "for=127.0.0.1;by=\x01" ]);
  all false (List.map (fun v -> [ ("Forwarded", v) ])
    [ "for=127.0.0.1;host=abc.example-tunnel.dev"; "for=127.0.0.1;host=\"abc.example-tunnel.dev:443\""; "for=127.0.0.1;host=localhost, for=127.0.0.1;HOST=other.test"; "for=127.0.0.1;host=localhost:80@other.test" ]);
  all true (List.map (fun v -> [ ("Forwarded", v) ])
    [ "for=127.0.0.1"; "for=\"[::1]:4711\";proto=http"; "by=203.0.113.1;for=127.0.0.1;host=localhost:8000"; "FOR = 127.0.0.1 ; proto=https , for=\" [::1] \",;"; "for=127.0.0.1;host=\"app.localhost\"" ]);
  Test.check "the name that was asked for" (V.is_local (req [ ("Host", "myapp.test"); ("Forwarded", "for=127.0.0.1;host=MyApp.test:443") ])))

let () = Test.case "a Host of this computer, read whole" (fun () ->
  List.iter (fun h -> Test.check h (V.is_local_host h)) [ "localhost"; "LOCALHOST:8080"; "a.localhost"; "127.0.0.1:80"; "[::1]"; "[::1]:80"; "::1"; " localhost " ];
  List.iter (fun h -> Test.check ("'" ^ h ^ "' isn't") (not (V.is_local_host h)))
    [ ""; ":80"; "[]"; "[::1"; "[::1].evil.example"; "[::1]:80@evil.test"; "localhost:80@evil.test"; "evil@localhost"; "evil.test/.localhost"; ".localhost"; "localhost:"; "localhost.evil.test"; "evillocalhost"; "192.168.1.5"; "0.0.0.0"; "[localhost]"; "[127.0.0.1]:80"; "[app.localhost]"; "evil test.localhost" ];
  Test.same (List.map (fun h -> V.asks_for_this_computer (req h)) [ [ ("Host", "  ") ]; []; [ ("Host", "example.com") ]; [ ("Host", "app.localhost:8080") ] ]) [ true; true; false; true ];
  Test.same (V.reason (req [])) "";
  Test.check "why, for a refusal" (Test.contains (V.reason (req [ ("X-Real-IP", "203.0.113.9") ])) ": a proxy or tunnel passed it on for a visitor elsewhere (x-real-ip: 203.0.113.9)"))

let () = Test.case "X-Forwarded-Host" (fun () ->
  let here = ("X-Forwarded-For", "127.0.0.1") in
  all false (List.map (fun v -> [ here; ("X-Forwarded-Host", v) ]) [ "abc.example-tunnel.dev"; "localhost, abc.example-tunnel.dev"; "127.evil.example"; "localhost.evil.test"; "evillocalhost"; "localhost:80.evil.test"; "[::1"; "192.168.1.5"; "[localhost]"; "[127.0.0.1]" ]);
  all false [ [ here; ("X.Forwarded.Host", "abc.example-tunnel.dev") ]; [ here; ("X-Forwarded-Host", "localhost"); ("X-Forwarded-Host", "abc.example-tunnel.dev") ] ];
  all true (List.map (fun v -> [ here; ("X-Forwarded-Host", v) ]) [ "localhost:8000"; "LOCALHOST"; "app.localhost"; "127.0.0.1:8000"; "[::1]:8000"; "\"localhost\""; "" ]);
  (* the name that was asked for: a local proxy that keeps it *)
  let named h = V.is_local (req [ ("Host", "MyApp.test:8000"); here; ("X-Forwarded-Host", h) ]) in
  Test.same (named "myapp.test", named "myapp.TEST:443", named "localhost:8000", named "other.test") (true, true, true, false);
  Test.same (V.is_local (req [ here; ("X-Forwarded-Host", "other.test") ])) false;
  (* two that are the same and no name *)
  List.iter (fun h -> Test.check h (not (V.is_local (req [ ("Host", h); here; ("X-Forwarded-Host", h) ])))) [ "[other.test]"; "other.test/.x"; "other.test:80@localhost"; "*.localhost" ])

let () = Test.case "passed on, without saying for whom" (fun () ->
  let passed = [ ("Via", "1.1 proxy"); ("X-Forwarded-Proto", "https"); ("X-Forwarded-Port", "443"); ("X-Forwarded-Host", "localhost"); ("X-Forwarded-For", ""); ("X-Real-IP", " , "); ("Forwarded", "proto=https;by=203.0.113.1") ] in
  all false (List.map (fun h -> [ h ]) passed);
  all true (List.map (fun h -> [ h; ("X-Forwarded-For", "127.0.0.1") ]) passed);
  all true [ []; [ ("X-Forwarded", "x") ]; [ ("Origin", "http://localhost:8000"); ("Sec-Fetch-Site", "same-origin"); ("Accept", "text/html") ] ];
  Test.check "it says what it saw" (Test.contains (Option.get (V.elsewhere (req [ ("Via", "1.1 proxy") ]))) "without the visitor's address (it sent via)"))

let () = Test.case "what a refusal says" (fun () ->
  let why v = Option.get (V.elsewhere (req [ ("CF-Connecting-IP", v) ])) in
  Test.check "the header" (Test.contains (why "203.0.113.9") "(cf-connecting-ip: 203.0.113.9)");
  Test.check "never long" (String.length (why (String.make 5000 '9')) < 250);
  Test.check "only what can be printed" (Test.contains (why "\xff\x1b[31mx~") "cf-connecting-ip: ??[31mx~)"))
`,
}, { roles: {} });

const unit = await run(['test', dir]);
const cases = unit.out.split('\n').filter(l => /^(ok|FAIL)/.test(l));
check(unit.code === 0 && cases.length >= 7, `the rule by itself: ${cases.length} cases`, unit.out);

/** One request, its header lines sent exactly as they are: status and text */
const raw = (lines, { path = '/_lyn/studio', url = path, host = `localhost:${PORT}`, method = 'GET', body = '', to = '127.0.0.1' } = {}) => new Promise(answer => {
  const c = net.connect(PORT, to);
  let out = '';
  const end = () => answer({ status: Number(out.split(' ')[1] || 0), text: out });
  c.setTimeout(20000, () => c.destroy());
  c.on('connect', () => c.write(Buffer.from([`${method} ${url} HTTP/1.1`, `Host: ${host}`, 'Accept: text/html', 'X-Lyn-Studio: 1', 'X-Lyn-Admin: 1', 'Connection: close', ...(body ? ['Content-Type: application/json', `Content-Length: ${body.length}`] : []), ...lines].join('\r\n') + '\r\n\r\n' + body, 'latin1')));
  c.on('data', d => out += d.toString('latin1'));
  c.on('error', end);
  c.on('close', end);
});
const tunnels = {
  ...Object.fromEntries(['X-Forwarded-For', 'X-Real-IP', 'CF-Connecting-IP', 'True-Client-IP', 'X-Client-IP', 'X-Cluster-Client-IP', 'Fly-Client-IP', 'X-Original-Forwarded-For', 'X_Forwarded_For'].map(h => [h, [`${h}: 203.0.113.9`]])),
  'Forwarded': ['Forwarded: for="[2001:db8::7]:4711";proto=https'],
  'X-Forwarded-Host': ['X-Forwarded-For: 127.0.0.1', 'X-Forwarded-Host: abc.example-tunnel.dev'],
  'a visitor who says 127.0.0.1': ['X-Forwarded-For: 127.0.0.1, 203.0.113.9'],
  'two lines, the tunnel\'s second': ['X-Forwarded-For: 127.0.0.1', 'X-Forwarded-For: 203.0.113.9'],
  'two lines, the tunnel\'s first': ['X-Forwarded-For: 203.0.113.9', 'X-Forwarded-For: 127.0.0.1'],
  'a quote the visitor left open': ['Forwarded: for="127.0.0.1:, for="203.0.113.9:4711";host="localhost"'],
  'Via alone': ['Via: 1.1 proxy'], 'X-Forwarded-Proto alone': ['X-Forwarded-Proto: https'],
};
const local = {
  'nothing': [], 'a proxy here': ['X-Forwarded-For: 127.0.0.1', `X-Forwarded-Host: localhost:${PORT}`, 'X-Forwarded-Proto: http', 'Via: 1.1 proxy'],
  'IPv6 and ports': ['X-Forwarded-For: [::1]:5000, 127.0.0.1:80', 'Forwarded: for="[::1]:4711"'],
};
const studio = ['', '/api/overview', '/api/graph', '/api/routes', '/api/schedules', '/api/live', '/api/mail', '/api/db/tables', '/api/queue'].map(p => `/_lyn/studio${p}`);
const hot = text => [text.includes('name="lyn-hmr"'), text.includes('/_lyn/hmr.js')];
const env = { LYN_ENV: 'development', HOSTS: '', TRUSTED_PROXIES: '' };

let s = await serve(dir, PORT, { env: { ...env, HOSTS: 'abc.example-tunnel.dev', LYN_STUDIO_HOSTS: 'abc.example-tunnel.dev' } });
try {
  for (const [what, lines] of Object.entries(local)) {
    for (const url of studio) same((await raw(lines, { url })).status, 200, `${url} at this computer: ${what}`);
    same((await raw(lines, { url: '/_lyn/hmr' })).status, 200, `hot reloading at this computer: ${what}`);
    same(hot((await raw(lines, { url: '/' })).text), [true, true], `and the page asks for it: ${what}`);
  }
  for (const host of [undefined, 'abc.example-tunnel.dev']) for (const [what, lines] of Object.entries(tunnels)) {
    if (host && what === 'X-Forwarded-Host') continue; // the name that was asked for: a proxy here that keeps it
    same((await raw(lines, { host })).status, 403, `no Studio for a tunnel's visitor at ${host || 'localhost'}: ${what}`);
    same((await raw(lines, { host, url: '/_lyn/hmr' })).status, 404, `no hot reloading: ${what}`);
    const page = await raw(lines, { host, url: '/' });
    same([page.status, page.text.includes('home'), page.text.includes('/_lyn/lyn.js'), ...hot(page.text)], [200, true, true, false, false], `the page itself is there, and doesn't ask for it: ${what}`);
  }
  for (const url of studio) same((await raw(tunnels['CF-Connecting-IP'], { url })).status, 403, `${url} isn't for a tunnel's visitor`);
  const no = (await raw(tunnels['CF-Connecting-IP'])).text;
  check(no.includes('cf-connecting-ip: 203.0.113.9') && /^Content-Type: application\/json/m.test(no), 'the refusal says which header told', no);
  // the buttons of Studio
  const press = lines => raw(lines, { url: '/_lyn/studio/api/schedules/run', method: 'POST', body: '{"id":"Ui.Tasks.tidy"}' });
  const runs = async () => (await raw([], { url: '/runs' })).text.split('\r\n\r\n')[1];
  same([(await press(tunnels['Fly-Client-IP'])).status, await runs()], [403, '0'], 'a tunnel\'s visitor runs no schedule');
  same((await raw(tunnels['X-Forwarded-Host'], { host: 'abc.example-tunnel.dev' })).status, 200, 'a proxy here that keeps the name of the app');
  same([(await press([])).status, await runs()], [200, '1'], 'the developer does');
  // Host and origin are checked as before
  same([(await raw([], { host: '127.evil.example' })).status, (await raw([], { host: 'local\xffhost' })).status, (await raw(['Sec-Fetch-Site: cross-site'], { url: '/_lyn/studio/api/schedules/run', method: 'POST', body: '{"id":"Ui.Tasks.tidy"}' })).status], [403, 403, 403], 'a name that only starts like an address, one that isn\'t text, a form on another site');
  // while the app doesn't compile, the server answers by itself
  fs.writeFileSync(path.join(dir, 'ui/index.lyno'), '[@route "GET", "/"]\nlet Home () = <p>{nothing_like_this}</p>\n');
  let wrong;
  for (let i = 0; i < 600; i++) { wrong = await raw([], { url: '/' }); if (wrong.text.includes('compile yet')) break; await sleep(50); }
  same([wrong.status, ...hot(wrong.text)], [500, true, true], 'the page with the mistakes reloads by itself');
  check(/"code":"error-/.test((await raw([], { url: '/_lyn/hmr' })).text), 'at this computer');
  const far = await raw(tunnels['X-Real-IP'], { url: '/' });
  same([far.status, ...hot(far.text), (await raw(tunnels['X-Real-IP'], { url: '/_lyn/hmr' })).status, (await raw([], { url: '/_lyn/hmr', host: 'evil.example' })).status], [500, false, false, 404, 403], 'and not elsewhere');
} finally { await s.stop(); }
fs.writeFileSync(path.join(dir, 'ui/index.lyno'), '[@route "GET", "/"]\nlet Home () = <p>home</p>\n');

// TRUSTED_PROXIES says whose word counts for the visitor's address; it makes nobody local
const lan = Object.values(os.networkInterfaces()).flat().find(i => i.family === 'IPv4' && !i.internal)?.address;
s = await serve(dir, PORT, { env: { ...env, TRUSTED_PROXIES: '127.0.0.1' } });
try {
  same([(await raw([])).status, (await raw(['X-Forwarded-For: 203.0.113.9'])).status, (await raw(['X-Forwarded-For: 127.0.0.1'])).status], [403, 403, 200], 'a trusted proxy here has to say that the visitor is here too');
  check((await raw([])).text.includes('TRUSTED_PROXIES'), 'and the refusal says so');
} finally { await s.stop(); }

// from the network: also when that address is a trusted proxy, whose X-Forwarded-For is the visitor's address elsewhere.
// (An app without browser code and with full page loads has the runtime only for hot reloading.)
const plain = app('visitor-plain', { 'ui/index.lyno': '[@route "GET", "/"]\nlet Home () = <p>home</p>\n' }, { navigation: 'full' });
if (lan) {
  s = await serve(plain, PORT, { args: ['serve', plain, '--port', String(PORT), '--host', '0.0.0.0'], env: { ...env, TRUSTED_PROXIES: lan } });
  try {
    for (const lines of [[], ['X-Forwarded-For: 127.0.0.1'], ['X-Real-IP: ::1', 'Forwarded: for=127.0.0.1']]) {
      const page = await raw(lines, { to: lan, url: '/' });
      same([(await raw(lines, { to: lan })).status, (await raw(lines, { to: lan, url: '/_lyn/hmr' })).status, page.status, page.text.includes('<script'), ...hot(page.text)], [403, 404, 200, false, false, false], `from the network, with ${lines.join(', ') || 'nothing'}`);
    }
    same([(await raw([])).status, (await raw([], { url: '/_lyn/hmr' })).status, ...hot((await raw([], { url: '/' })).text)], [200, 200, true, true], 'and at this computer all of it');
  } finally { await s.stop(); }
} else console.log('  left out: this computer has no other address, so --host 0.0.0.0 wasn\'t tested');

const shop = app('visitor-console', {
  'ui/pages/index.lyno': '[@route "GET", "/"]\nlet Home () =\n  let ip = Request.ip () in\n  let users = Sql.count "SELECT count(*) FROM users" [] in\n  <h1>from {ip}. {users} users</h1>\n',
  'database/migrations/001_users.sql': "CREATE TABLE users (id INTEGER PRIMARY KEY, name TEXT, email TEXT, password_hash TEXT, role TEXT);\nINSERT INTO users VALUES (1, 'Maya', 'maya@example.com', 'x', 'admin');\n",
}, { name: 'Visitor' });
const status = answer => answer.status;
const cookieOf = answer => (answer.text.match(/^Set-Cookie: (lyn_admin=[^;]*)/mi) || [])[1] || '';
let quickCookie = '';
s = await serve(shop, PORT, { env: { LYN_ENV: 'development', HOSTS: '', LYN_ADMIN_PASSWORD: '', LYN_ADMIN_PASSWORD_HASH: '' } });
try {
  // ---- the Admin Console: the app's users table is its only sign-in, so only this computer gets in ----
  // (the database opens, and its migrations run, when something first uses it)
  check((await raw([], { path: '/' })).text.includes('1 users'), 'the users table is made');
  same(status(await raw([], { path: '/_lyn/admin/api/schema' })), 401, 'the console asks who is there');
  for (const [what, lines] of Object.entries(tunnels)) same(status(await raw(lines, { path: '/_lyn/admin/api/schema' })), 403, `no console for a tunnel's visitor: ${what}`);
  const login = await raw([], { path: '/_lyn/admin/login' });
  check(login.text.includes('maya@example.com'), 'the quick sign-in lists the administrators, here');
  for (const [what, lines, host] of [['a tunnel', tunnels['X-Forwarded-For']], ['Host rewritten', tunnels['Forwarded']], ['DNS rebinding', [], 'evil.test'], ['a LAN name', [], '192.168.1.5']]) {
    check(!(await raw(lines, { path: '/_lyn/admin/login', host })).text.includes('maya@example.com'), `not for ${what}`);
    same(status(await raw(lines, { path: '/_lyn/admin/api/dev-login', method: 'POST', body: '{"id":1}', host })), 403, `no quick sign-in for ${what}`);
  }
  const quick = await raw([], { path: '/_lyn/admin/api/dev-login', method: 'POST', body: '{"id":1}' });
  quickCookie = cookieOf(quick);
  same([status(quick), !!quickCookie, /lyn_session=/.test(quick.text)], [200, true, false], 'the quick sign-in, here: the console\'s session only');
  same(status(await raw([`Cookie: ${quickCookie}`], { path: '/_lyn/admin/api/schema' })), 200, 'its session works here');
  same(status(await raw([`Cookie: ${quickCookie}`, 'X-Forwarded-For: 203.0.113.9'], { path: '/_lyn/admin/api/schema' })), 403, 'and not through a tunnel');

  // what this server doesn't read as headers isn't let in either
  same([status(await raw(['X-A: b', ' c', 'X-Forwarded-For: 203.0.113.9'])), status(await raw(['X-A', 'X-Forwarded-For: 203.0.113.9']))], [400, 400], 'a folded line, a line without a colon');
  for (const [what, lines, host, want] of [['a Host', [], 'local\xffhost', 403], ['an Origin', ['Origin: http://\xff\xfe.test'], undefined, 403], ['a Sec-Fetch-Site', ['Sec-Fetch-Site: same-\xc3'], undefined, 403], ['a NUL', ['X-Forwarded-For: 127.0.0.1\0'], undefined, 400], ['a Host with NUL', [], 'localhost\0.evil', 400]])
    for (const path of ['/_lyn/studio', '/_lyn/admin/api/schema']) same(status(await raw(lines, { path, host })), want, `${what} that isn't text at ${path}`);
  for (const host of ['[::1].evil.example', 'localhost:80@evil.example', 'evil@localhost'])
    for (const path of ['/', '/_lyn/studio', '/_lyn/admin/login']) same(status(await raw([], { path, host })), 403, `${host} is no name of this computer at ${path}`);
  for (const [value, want] of [['same-origin', 200], ['same-site', 200], ['none', 200], ['cross-site', 403], ['bogus', 403], ['same-origin, cross-site', 403]])
    same(status(await raw([`Sec-Fetch-Site: ${value}`], { path: '/_lyn/studio/api/overview' })), want, `Studio with Sec-Fetch-Site: ${value}`);
} finally { await s.stop(); }

s = await serve(shop, PORT, { env: { LYN_ENV: 'development', HOSTS: '', TRUSTED_PROXIES: '127.0.0.1', LYN_ADMIN_PASSWORD: '', LYN_ADMIN_PASSWORD_HASH: '' } });
try {
  const from = async lines => ((await raw(lines, { path: '/' })).text.match(/from ([^<]*)\./) || [])[1];
  same([await from(['X-Forwarded-For: 203.0.113.9']), await from(['X-Forwarded-For: 1.1.1.1', 'X-Forwarded-For: 203.0.113.9']), await from([])], ['203.0.113.9', '203.0.113.9', '127.0.0.1'], 'the visitor\'s address, from the proxy\'s line, not the visitor\'s');
  // the proxy is trusted for the address, never for being this computer
  same(status(await raw(['X-Forwarded-For: 203.0.113.9'])), 403, 'TRUSTED_PROXIES makes no one local');
} finally { await s.stop(); }

// ---- a password set since ends the quick session ----
s = await serve(shop, PORT, { env: { LYN_ENV: 'development', HOSTS: 'abc.example-tunnel.dev', LYN_ADMIN_PASSWORD: 'supersecret', LYN_ADMIN_HOSTS: '' } });
try {
  // in development a password doesn't stop another site's page from reaching this machine under a name of its own
  const refused = await raw(tunnels['X-Forwarded-For'], { path: '/_lyn/admin/api/login', method: 'POST', body: '{"email":"admin","password":"supersecret"}', host: 'abc.example-tunnel.dev' });
  same(status(refused), 403, 'with a password, a tunnel\'s name still has to be allowed');
  check(refused.text.includes("Lyn Admin does not answer to Host 'abc.example-tunnel.dev'. Add LYN_ADMIN_HOSTS=abc.example-tunnel.dev"), 'and it says how', refused);
} finally { await s.stop(); }
s = await serve(shop, PORT, { env: { LYN_ENV: 'development', HOSTS: 'abc.example-tunnel.dev', LYN_ADMIN_PASSWORD: 'supersecret', LYN_ADMIN_HOSTS: 'abc.example-tunnel.dev' } });
try {
  same(status(await raw([`Cookie: ${quickCookie}`], { path: '/_lyn/admin/api/schema' })), 401, 'a password set since ends the quick sign-in\'s session');
  check(!(await raw([], { path: '/_lyn/admin/login' })).text.includes('maya@example.com'), 'and nobody is listed');
  same(status(await raw([], { path: '/_lyn/admin/api/dev-login', method: 'POST', body: '{"id":1}' })), 403, 'nor signed in that way');
  const signIn = await raw(tunnels['X-Forwarded-For'], { path: '/_lyn/admin/api/login', method: 'POST', body: '{"email":"admin","password":"supersecret"}', host: 'abc.example-tunnel.dev' });
  same(status(signIn), 200, 'the password works through a tunnel');
  same(status(await raw([...tunnels['X-Forwarded-For'], `Cookie: ${cookieOf(signIn)}`], { path: '/_lyn/admin/api/schema', host: 'abc.example-tunnel.dev' })), 200, 'and so does its session');
} finally { await s.stop(); }

// ---- from the network, with --host 0.0.0.0 ----
if (lan) {
  // the LAN address a trusted proxy: what it says about the visitor (127.0.0.1) is the request's address, never
  // what makes the visitor local
  s = await serve(shop, PORT, { args: ['serve', shop, '--port', String(PORT), '--host', '0.0.0.0'], env: { LYN_ENV: 'development', HOSTS: '', LYN_ADMIN_PASSWORD: '', LYN_ADMIN_PASSWORD_HASH: '', TRUSTED_PROXIES: lan } });
  try {
    for (const lines of [[], ['X-Forwarded-For: 127.0.0.1']]) {
      const what = lines.length ? ', saying 127.0.0.1' : '';
      same(status(await raw(lines, { to: lan })), 403, `Studio from ${lan}${what}`);
      same(status(await raw(lines, { to: lan, path: '/_lyn/admin/api/schema' })), 403, `the console from ${lan}${what}`);
      same(status(await raw(lines, { to: lan, path: '/_lyn/admin/api/dev-login', method: 'POST', body: '{"id":1}' })), 403, `the quick sign-in from ${lan}${what}`);
    }
    same(status(await raw([])), 200, 'and Studio still here');
  } finally { await s.stop(); }
} else console.log('  left out: this computer has no other address, so --host 0.0.0.0 wasn\'t tested');
done('visitor');
