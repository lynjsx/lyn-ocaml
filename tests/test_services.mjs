// Services (Mesh): a call to a server function of another Lyn app goes there, signed, as the same user; Studio's
// Services tab lists them; a service that is away or answers nonsense is said so.
import http from 'node:http';
import { app, ask, check, done, freePort, rpc, same, serve } from './lib.mjs';

const SECRET = 's3cret-of-the-services-0123456789';
const accounts = `let () = Auth.users (fun id -> if id = "7" then Some (Auth.user ~id ~name:"ann" ~role:"clerk" ()) else None)\n`;

// the service that is called
const billing = app('svc-billing', {
  'accounts.ml': accounts,
  'billing.lyno': `[@server] [@public] let total (n : int) = n * 2

[@server] [@auth] let whoami () = match Auth.current () with Some u -> u.name | None -> "nobody"

let Calls () =
  let n = state 0 in
  let who = state "" in
  <div><button onClick={fun _ -> n := total 1}>t</button><button onClick={fun _ -> who := whoami ()}>w</button><i>{n}</i><b>{who}</b></div>

[@route "GET", "/"]
let Index () = <main><Calls /></main>
`,
}, { name: 'billing' });

const BILLING = await freePort(), JUNK = await freePort();
// the app that calls it, and two that can't be called
const front = app('svc-front', {
  'accounts.ml': accounts + `
let () = Mesh.register "billing" "http://127.0.0.1:${BILLING}" ~prefixes:[ "Billing." ] ()
let () = Mesh.register "junk" "http://127.0.0.1:${JUNK}" ~prefixes:[ "Junk." ] ~retries:0 ()
let () = Mesh.register "away" "http://127.0.0.1:1, http://127.0.0.1:2/base" ~prefixes:[ "Away." ] ~timeout:1 ~retries:2 ()
`,
  'ui/pages/index.lyno': `[@server] [@public] let sign_in () = Auth.login (Auth.user ~id:"7" ~name:"ann" ~role:"clerk" ())

let Go () = <button onClick={fun _ -> sign_in ()}>in</button>

[@route "GET", "/"]
let Index () = <main><Go /></main>
`,
}, { name: 'front' });

const junk = http.createServer((req, res) => { res.writeHead(200, { 'Content-Type': 'text/html' }); res.end('<html>no</html>'); });
await new Promise(r => junk.listen(JUNK, '127.0.0.1', r));
const env = name => ({ LYN_ENV: '', LYN_SERVICE_SECRET: SECRET, LYN_SERVICE_NAME: name });
const b = await serve(billing, BILLING, { env: env('billing') });
const f = await serve(front, await freePort(), { env: env('front') });
try {
  const listed = (await ask(f, '/_lyn/studio/api/services')).json;
  same(listed, {
    self: 'front',
    services: [
      { name: 'billing', url: `http://127.0.0.1:${BILLING}`, urls: [`http://127.0.0.1:${BILLING}`], replicas: 1, prefixes: ['Billing.'], timeoutSeconds: 10, retries: 1, signed: true },
      { name: 'junk', url: `http://127.0.0.1:${JUNK}`, urls: [`http://127.0.0.1:${JUNK}`], replicas: 1, prefixes: ['Junk.'], timeoutSeconds: 10, retries: 0, signed: true },
      { name: 'away', url: 'http://127.0.0.1:1', urls: ['http://127.0.0.1:1', 'http://127.0.0.1:2/base'], replicas: 2, prefixes: ['Away.'], timeoutSeconds: 1, retries: 2, signed: true },
    ],
  }, 'Studio lists the services');

  same((await rpc(f, 'Billing.total', [21])).json, { ok: true, result: 42 }, 'a call goes to the service');
  // (the app that calls is on this computer too, but whoever asks it may be anywhere)
  const wrong = await rpc(f, 'Billing.total', ['x'], '', { 'X-Forwarded-For': '192.0.2.7' }), here = await rpc(f, 'Billing.total', ['x']);
  same([wrong, here].map(r => [r.status, r.json.error]), Array(2).fill([400, 'The server didn\'t understand this']), 'values of the wrong type: nobody reads which');
  check(b.log.includes('Wrong values for Billing.total: expected an int, got a string'), 'but the service\'s own terminal says it', b.log.slice(-500));
  same((await rpc(f, 'Billing.whoami', [null])).status, 401, 'as nobody');
  const ann = (await rpc(f, 'Ui.Pages.Index.sign_in', [null])).cookie;
  same((await rpc(f, 'Billing.whoami', [null], ann)).json, { ok: true, result: 'ann' }, 'as the user signed in here');
  same((await ask(f, '/_lyn/rpc', { method: 'POST', body: JSON.stringify({ batch: [{ fn: 'Billing.total', args: [1] }, { fn: 'Billing.total', args: [2] }] }), headers: { 'Content-Type': 'application/json', 'X-Lyn-Rpc': '1' } })).json.results.map(r => r.result), [2, 4], 'in a batch too');
  const j = await rpc(f, 'Junk.anything', []);
  same([j.status, j.json], [502, { ok: false, error: "junk didn't answer in JSON" }], 'a service that answers nonsense');
  const away = await rpc(f, 'Away.anything', []);
  same([away.status, away.json], [503, { ok: false, error: "away can't be reached" }], 'a service that is away, after its tries');
  same((await rpc(f, 'Nobody.anything', [])).status, 404, 'a function nobody has');

  // the service checks who calls
  const call = (headers, body = JSON.stringify({ fn: 'Billing.total', args: [5] })) => ask(b, '/_lyn/rpc', { method: 'POST', body, headers: { 'Content-Type': 'application/json', ...headers } });
  same((await call({})).status, 403, 'not without X-Lyn-Rpc or a signature');
  same((await call({ 'X-Lyn-Service': 'front', 'X-Lyn-Service-Time': String(Math.floor(Date.now() / 1000)), 'X-Lyn-Service-Signature': 'f'.repeat(64) })).json, { ok: false, error: "The signature of this service call isn't right" }, 'not with a wrong signature');
  same((await call({ 'X-Lyn-Service': 'front' })).status, 403, 'nor without one');
  same((await call({ 'X-Lyn-Rpc': '1' })).json, { ok: true, result: 10 }, 'the site itself may');
} finally { await f.stop(); await b.stop(); junk.close(); }

// a signature that is too old, made here as the services make it
const crypto = await import('node:crypto');
const b2 = await serve(billing, BILLING, { env: env('billing') });
try {
  const body = JSON.stringify({ fn: 'Billing.total', args: [5] });
  const signed = (time, secret = SECRET) => ({ 'Content-Type': 'application/json', 'X-Lyn-Service': 'front', 'X-Lyn-Service-Time': String(time), 'X-Lyn-Service-User': '', 'X-Lyn-Service-Signature': crypto.createHmac('sha256', secret).update(['' + time, 'front', '', body].join('\n')).digest('hex') });
  const now = Math.floor(Date.now() / 1000);
  same((await ask(b2, '/_lyn/rpc', { method: 'POST', body, headers: signed(now) })).json, { ok: true, result: 10 }, 'a signed call');
  same((await ask(b2, '/_lyn/rpc', { method: 'POST', body, headers: signed(now - 600) })).status, 403, 'not ten minutes later');
  same((await ask(b2, '/_lyn/rpc', { method: 'POST', body, headers: signed(now, 'another-secret-0123456789') })).status, 403, 'not with another secret');
} finally { await b2.stop(); }
// without LYN_SERVICE_SECRET, a signature counts for nothing
const b3 = await serve(billing, BILLING, { env: { LYN_ENV: '' } });
try {
  same((await ask(b3, '/_lyn/rpc', { method: 'POST', body: '{"fn":"Billing.total","args":[1]}', headers: { 'Content-Type': 'application/json', 'X-Lyn-Service': 'front', 'X-Lyn-Service-Time': '1', 'X-Lyn-Service-Signature': 'x' } })).status, 403, 'a service without the secret takes no signed calls');
} finally { await b3.stop(); }

// an address that isn't http://
const bad = app('svc-bad', { 'ui/pages/index.lyno': '[@route "GET", "/"]\nlet Index () = <p>x</p>\n', 'services.ml': 'let () = Mesh.register "x" "https://x.example" ()\n' }, { name: 'bad' });
const bs = await serve(bad, BILLING, { env: { LYN_ENV: '' } });
try {
  check(/isn&#39;t an http:\/\/ address|isn't an http:\/\/ address/.test((await ask(bs, '/', { headers: { Accept: 'text/html' } })).text), 'Mesh.register refuses another kind of address, and the app says why');
} finally { await bs.stop(); }

done('services');
