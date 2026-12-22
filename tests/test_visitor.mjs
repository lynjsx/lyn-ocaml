// Who is on this computer, over real sockets to the server `lyno serve` starts: Studio, the Admin Console without a
// password and its quick sign-in are refused to a tunnel's or a proxy's visitors (they connect from 127.0.0.1 too), in
// every header, every spelling and every line, and from the network with --host 0.0.0.0. The same cases as lyn-php's
// tests/LocalVisitorTest.php testRealRequests.
import net from 'node:net';
import os from 'node:os';
import { app, check, done, same, serve, sleep } from './lib.mjs';

const PORT = 24781;
const dir = app('visitor', {
  'ui/pages/index.lyno': '[@route "GET", "/"]\nlet Home () =\n  let ip = Request.ip () in\n  let users = Sql.count "SELECT count(*) FROM users" [] in\n  <h1>from {ip}. {users} users</h1>\n',
  'database/migrations/001_users.sql': "CREATE TABLE users (id INTEGER PRIMARY KEY, name TEXT, email TEXT, password_hash TEXT, role TEXT);\nINSERT INTO users VALUES (1, 'Maya', 'maya@example.com', 'x', 'admin');\n",
}, { name: 'Visitor' });

/** One request, its header lines sent exactly as they are: the answer, '' without one */
const raw = (port, lines, { path = '/_lyn/studio/api/overview', host = `localhost:${port}`, method = 'GET', body = '', to = '127.0.0.1' } = {}) => new Promise(done => {
  const c = net.connect(port, to);
  let out = '';
  c.setTimeout(20000, () => c.destroy());
  // byte for byte (latin1): '\xff' is the byte 0xff, not its UTF-8
  const head = [`${method} ${path} HTTP/1.1`, ...(host === null ? [] : [`Host: ${host}`]), 'X-Lyn-Studio: 1', 'X-Lyn-Admin: 1', 'Connection: close', ...(body ? ['Content-Type: application/json', `Content-Length: ${Buffer.byteLength(body)}`] : []), ...lines];
  c.on('connect', () => c.write(Buffer.from(head.join('\r\n') + '\r\n\r\n' + body, 'latin1')));
  c.on('data', d => out += d.toString('latin1'));
  c.on('error', () => done(out));
  c.on('close', () => done(out));
});
const status = answer => Number(answer.split(' ')[1] || 0);
const cookieOf = answer => (answer.match(/^Set-Cookie: (lyn_admin=[^;]*)/mi) || [])[1] || '';

const tunnels = {
  'X-Forwarded-For': ['X-Forwarded-For: 203.0.113.9'], 'X-Real-IP': ['X-Real-IP: 203.0.113.9'], 'CF-Connecting-IP': ['CF-Connecting-IP: 203.0.113.9'],
  'True-Client-IP': ['True-Client-IP: 203.0.113.9'], 'X-Client-IP': ['X-Client-IP: 203.0.113.9'], 'X-Cluster-Client-IP': ['X-Cluster-Client-IP: 203.0.113.9'],
  'Fly-Client-IP': ['Fly-Client-IP: 203.0.113.9'], 'Forwarded': ['Forwarded: for="[2001:db8::7]:4711";proto=https'], 'X-Forwarded-Host': ['X-Forwarded-Host: abc.example-tunnel.dev'],
  'a visitor who says 127.0.0.1': ['X-Forwarded-For: 127.0.0.1, 203.0.113.9'], 'unknown': ['X-Forwarded-For: unknown'],
  'a quote the visitor left open': ['Forwarded: for="127.0.0.1:, for="203.0.113.9:4711";host="localhost"'],
  'two lines, the tunnel\'s second': ['X-Forwarded-For: 127.0.0.1', 'X-Forwarded-For: 203.0.113.9'],
  'two lines, the tunnel\'s first': ['X-Forwarded-For: 203.0.113.9', 'X-Forwarded-For: 127.0.0.1'],
};
const local = { 'nothing': [], 'a local proxy': ['X-Forwarded-For: 127.0.0.1', `X-Forwarded-Host: localhost:${PORT}`, 'X-Forwarded-Proto: http'], 'IPv6 and ports': ['X-Forwarded-For: [::1]:5000, 127.0.0.1:80', 'Forwarded: for="[::1]:4711"'], 'Via alone': ['Via: 1.1 proxy'] };

let s = await serve(dir, PORT, { env: { LYN_ENV: 'development', HOSTS: '', LYN_ADMIN_PASSWORD: '', LYN_ADMIN_PASSWORD_HASH: '' } });
let quickCookie = '';
try {
  // ---- Studio ----
  for (const [what, lines] of Object.entries(local)) same(status(await raw(PORT, lines)), 200, `Studio, at this computer: ${what}`);
  for (const [what, lines] of Object.entries(tunnels)) {
    const a = await raw(PORT, lines);
    same(status(a), 403, `no Studio for a tunnel's visitor: ${what}`);
  }
  check((await raw(PORT, tunnels['CF-Connecting-IP'])).includes('Cf-Connecting-Ip: 203.0.113.9'), 'and it says which header told');
  for (const name of ['X_Forwarded_For', 'X.Forwarded.For', 'x-forwarded_for']) {
    same(status(await raw(PORT, ['X-Forwarded-For: 203.0.113.9', `${name}: 127.0.0.1`])), 403, `${name} after the tunnel's`);
    same(status(await raw(PORT, [`${name}: 127.0.0.1`, 'X-Forwarded-For: 203.0.113.9'])), 403, `${name} before the tunnel's`);
    same(status(await raw(PORT, [`${name}: 203.0.113.9`])), 403, `${name} alone`);
  }
  // what this server doesn't read as headers isn't let in either
  same([status(await raw(PORT, ['X-A: b', ' c', 'X-Forwarded-For: 203.0.113.9'])), status(await raw(PORT, ['X-A', 'X-Forwarded-For: 203.0.113.9']))], [400, 400], 'a folded line, a line without a colon');
  // a Host, Origin or Sec-Fetch-Site that isn't text, or holds NUL, is refused, not a 500
  // (bytes that aren't UTF-8 reach Studio, which refuses them with 403; a NUL the server doesn't read as a header: 400)
  for (const [what, lines, host, want] of [['a Host', [], 'local\xffhost', 403], ['an Origin', ['Origin: http://\xff\xfe.test'], undefined, 403], ['a Sec-Fetch-Site', ['Sec-Fetch-Site: same-\xc3'], undefined, 403], ['a NUL', ['X-Forwarded-For: 127.0.0.1\0'], undefined, 400], ['a Host with NUL', [], 'localhost\0.evil', 400]]) {
    for (const path of ['/_lyn/studio', '/_lyn/admin/api/schema']) {
      const a = await raw(PORT, lines, host === undefined ? { path } : { host, path });
      same(status(a), want, `${what} that isn't text at ${path}`, a.slice(0, 200));
    }
  }
  // Sec-Fetch-Site: what browsers send about their own pages, nothing else
  for (const [value, want] of [['same-origin', 200], ['same-site', 200], ['none', 200], ['cross-site', 403], ['bogus', 403], ['same-origin, cross-site', 403]])
    same(status(await raw(PORT, [`Sec-Fetch-Site: ${value}`])), want, `Studio with Sec-Fetch-Site: ${value}`);

  // ---- the Admin Console: the app's users table is its only sign-in, so only this computer gets in ----
  // (the database opens, and its migrations run, when something first uses it)
  check((await raw(PORT, [], { path: '/' })).includes('1 users'), 'the users table is made');
  same(status(await raw(PORT, [], { path: '/_lyn/admin/api/schema' })), 401, 'the console asks who is there');
  for (const [what, lines] of Object.entries(tunnels)) same(status(await raw(PORT, lines, { path: '/_lyn/admin/api/schema' })), 403, `no console for a tunnel's visitor: ${what}`);
  const login = await raw(PORT, [], { path: '/_lyn/admin/login' });
  check(login.includes('maya@example.com'), 'the quick sign-in lists the administrators, here');
  for (const [what, lines, host] of [['a tunnel', tunnels['X-Forwarded-For']], ['Host rewritten', tunnels['Forwarded']], ['DNS rebinding', [], 'evil.test'], ['a LAN name', [], '192.168.1.5']]) {
    check(!(await raw(PORT, lines, { path: '/_lyn/admin/login', host })).includes('maya@example.com'), `not for ${what}`);
    same(status(await raw(PORT, lines, { path: '/_lyn/admin/api/dev-login', method: 'POST', body: '{"id":1}', host })), 403, `no quick sign-in for ${what}`);
  }
  const quick = await raw(PORT, [], { path: '/_lyn/admin/api/dev-login', method: 'POST', body: '{"id":1}' });
  quickCookie = cookieOf(quick);
  same([status(quick), !!quickCookie, /lyn_session=/.test(quick)], [200, true, false], 'the quick sign-in, here: the console\'s session only');
  same(status(await raw(PORT, [`Cookie: ${quickCookie}`], { path: '/_lyn/admin/api/schema' })), 200, 'its session works here');
  same(status(await raw(PORT, [`Cookie: ${quickCookie}`, 'X-Forwarded-For: 203.0.113.9'], { path: '/_lyn/admin/api/schema' })), 403, 'and not through a tunnel');

  // ---- the address rate limits count: the last that the proxy added, in every line ----
} finally { await s.stop(); }

s = await serve(dir, PORT, { env: { LYN_ENV: 'development', HOSTS: '', TRUSTED_PROXIES: '127.0.0.1', LYN_ADMIN_PASSWORD: '', LYN_ADMIN_PASSWORD_HASH: '' } });
try {
  const from = async lines => ((await raw(PORT, lines, { path: '/' })).match(/from ([^<]*)\./) || [])[1];
  same([await from(['X-Forwarded-For: 203.0.113.9']), await from(['X-Forwarded-For: 1.1.1.1', 'X-Forwarded-For: 203.0.113.9']), await from([])], ['203.0.113.9', '203.0.113.9', '127.0.0.1'], 'the visitor\'s address, from the proxy\'s line, not the visitor\'s');
  // the proxy is trusted for the address, never for being this computer
  same(status(await raw(PORT, ['X-Forwarded-For: 203.0.113.9'])), 403, 'TRUSTED_PROXIES makes no one local');
} finally { await s.stop(); }

// ---- a password set since ends the quick session ----
s = await serve(dir, PORT, { env: { LYN_ENV: 'development', HOSTS: 'abc.example-tunnel.dev', LYN_ADMIN_PASSWORD: 'supersecret', LYN_ADMIN_HOSTS: '' } });
try {
  // in development a password doesn't stop another site's page from reaching this machine under a name of its own
  const refused = await raw(PORT, tunnels['X-Forwarded-For'], { path: '/_lyn/admin/api/login', method: 'POST', body: '{"email":"admin","password":"supersecret"}', host: 'abc.example-tunnel.dev' });
  same(status(refused), 403, 'with a password, a tunnel\'s name still has to be allowed');
  check(refused.includes("Lyn Admin does not answer to Host 'abc.example-tunnel.dev'. Add LYN_ADMIN_HOSTS=abc.example-tunnel.dev"), 'and it says how', refused);
} finally { await s.stop(); }
s = await serve(dir, PORT, { env: { LYN_ENV: 'development', HOSTS: 'abc.example-tunnel.dev', LYN_ADMIN_PASSWORD: 'supersecret', LYN_ADMIN_HOSTS: 'abc.example-tunnel.dev' } });
try {
  same(status(await raw(PORT, [`Cookie: ${quickCookie}`], { path: '/_lyn/admin/api/schema' })), 401, 'a password set since ends the quick sign-in\'s session');
  check(!(await raw(PORT, [], { path: '/_lyn/admin/login' })).includes('maya@example.com'), 'and nobody is listed');
  same(status(await raw(PORT, [], { path: '/_lyn/admin/api/dev-login', method: 'POST', body: '{"id":1}' })), 403, 'nor signed in that way');
  const signIn = await raw(PORT, tunnels['X-Forwarded-For'], { path: '/_lyn/admin/api/login', method: 'POST', body: '{"email":"admin","password":"supersecret"}', host: 'abc.example-tunnel.dev' });
  same(status(signIn), 200, 'the password works through a tunnel');
  same(status(await raw(PORT, [...tunnels['X-Forwarded-For'], `Cookie: ${cookieOf(signIn)}`], { path: '/_lyn/admin/api/schema', host: 'abc.example-tunnel.dev' })), 200, 'and so does its session');
} finally { await s.stop(); }

// ---- from the network, with --host 0.0.0.0 ----
const lan = Object.values(os.networkInterfaces()).flat().find(i => i.family === 'IPv4' && !i.internal)?.address;
if (lan) {
  // the LAN address a trusted proxy: what it says about the visitor (127.0.0.1) is the request's address, never
  // what makes the visitor local
  s = await serve(dir, PORT, { args: ['serve', dir, '--port', String(PORT), '--host', '0.0.0.0'], env: { LYN_ENV: 'development', HOSTS: '', LYN_ADMIN_PASSWORD: '', LYN_ADMIN_PASSWORD_HASH: '', TRUSTED_PROXIES: lan } });
  try {
    for (const lines of [[], ['X-Forwarded-For: 127.0.0.1']]) {
      const what = lines.length ? ', saying 127.0.0.1' : '';
      same(status(await raw(PORT, lines, { to: lan })), 403, `Studio from ${lan}${what}`);
      same(status(await raw(PORT, lines, { to: lan, path: '/_lyn/admin/api/schema' })), 403, `the console from ${lan}${what}`);
      same(status(await raw(PORT, lines, { to: lan, path: '/_lyn/admin/api/dev-login', method: 'POST', body: '{"id":1}' })), 403, `the quick sign-in from ${lan}${what}`);
    }
    same(status(await raw(PORT, [])), 200, 'and Studio still here');
  } finally { await s.stop(); }
} else console.log('  left out: this computer has no other address, so --host 0.0.0.0 wasn\'t tested');
await sleep(0);
done('visitor');
