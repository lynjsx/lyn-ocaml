// What a server that is developed on tells of what went wrong, and to whom: the developer, in a browser on this
// computer, reads what it was, without passwords and keys; everybody else reads that something went wrong, and where the
// details are. (tests/inside/tests/told.ml has the same from inside, also for a visitor on another computer.)
// And what a middleware says no to, and what a live page asks from. node tests/test_errors.mjs
import fs from 'node:fs';
import path from 'node:path';
import { app, ask, check, done, freePort, rpc, same, serve, sleep } from './lib.mjs';

const KEY = 'zq7"wv8\\uk9é';
const lost = 'no answer from redis://app:hunter2@db.example:6379';
const index = `exception Lost of string

[@route "GET", "/"]
let Home () = <p>home</p>

[@route "GET", "/failed"]
let Failed () = <p>{failwith ("${lost} with " ^ Config.string "PAY_KEY")}</p>

[@route "GET", "/raised"]
let Raised () =
  let tell what = raise (Lost what) in
  <p>{tell "nothing"}</p>

[@endpoint "GET", "/api/failed"] [@public]
let api () = Response.text (failwith "${lost}")

[@server] [@public]
let save (n : int) = n + 1
[@server] [@public]
let fail () : int = failwith "${lost}"

[@server] [@public]
let sign_in () = Auth.login Gate.ann

let Buttons () = let n = state 0 in <button onClick={fun _ -> sign_in (); n := save !n; n := fail ()}>{n}</button>

(* somebody votes just when these have been read, and before the page is made *)
[@server] [@public]
let votes () = Live.send "votes"; 1
[@server] [@public]
let others () = Live.send "others"; 2

[@route "GET", "/votes"]
let Votes () =
  let a = live "votes" (votes ()) in
  let b = live "others" (others ()) in
  <p>{!a} {!b}</p>

[@admin group="Shop", title="Broken"] [@permission "shop.see"]
let broken () = Admin.text (failwith "${lost}")
`;
/** Fails in each of these places in turn (/lines?at=1 ...): the error names the line that it is on */
const lines = `[@server] [@public]
let before at = 1 + Fails.boom at 1

[@server] [@public]
let last at =
  let l = [ 1; 2; 3 ] in
  List.length l + Fails.boom at 13

let Small ~(at : int) ~(n : int) () =
  let twice =
    2 * Fails.boom at 2 in
  let opened = state (Fails.boom at 3) in
  Page.title
    (string_of_int (!opened + Fails.boom at 19));
  <p
    class="small"
    title={string_of_int
      (Fails.boom at 4)}>
    one line
    another, and {twice + n}
    {string_of_int (1 + Fails.boom at 5)}
    {match at with
     | 100 -> string_of_int
       !opened
     | n when Fails.boom at 26 = n + 1 -> "never"
     | _ -> "text"}
    <button onClick={fun _ -> opened := last !opened}>{opened}</button>
  </p>

let Inner ~(at : int) () =
  let word = state "none" in
  match Fails.boom at 18 with
  | 0 -> <b>nothing</b>
  | _ -> <b onClick={fun _ -> word := "some"}>{word}</b>

let after at =
  let n = Fails.boom at 6 in
  n + 1

[@server] [@public]
let fresh at = 1 + Fails.boom at 20

let note at = if at >= 0 then
    let n = Fails.boom at 22 in
    <i>{string_of_int n}</i>

[@endpoint "GET", "/api/lines"] [@public]
let api () =
  let at = int_of_string (Option.value ~default:"0" (Request.query "at")) in
  Response.text (string_of_int (1 + Fails.boom at 7))

[@route "GET", "/lines"]
let Lines ?(at = 0) () =
  let a = before at in
  let b = after at in
  let pair = { Fails.one =
      Fails.boom at 14; two = 2 } in
  let sum = Fails.sum {
      Fails.one = 1;
      two = 2;
    } (Fails.boom at 21) in
  let told =
    live ("lines" ^ string_of_int (Fails.boom at 25))
      (fresh at) in
  <>
    <h1>
      Lines
    </h1>
    {if a > 0 && Fails.boom at 8 > 0 then
      <p>yes</p>
    else
      <p>no</p>}
    <ul>
      {List.map (fun i ->
        <li>
          {string_of_int (i + Fails.boom at 9)}
        </li>) [ 1; 2 ]}
    </ul>
    <Small at={at} n={1 +
      Fails.boom at 10} />
    {match b with
     | 0 -> <i>none</i>
     | _ ->
       <i>{string_of_int (1 + Fails.boom at 11)}</i>}
    {if List.length [ pair.two ]
        < Fails.boom at 15 then <i>more</i> else <i>less</i>}
    {if at < 0 then
      <p>below</p>
    else
      match Fails.boom at 16 with
      | 0 -> <i>no</i>
      | _ -> <i>yes</i>}
    {match at with
     | 100 ->
       <p>
         {string_of_int pair.one}
       </p>
     | n when Fails.boom at 17 = n + 1 -> <i>never</i>
     | _ ->
       <Inner at={at} />}
    {if at < 0 then <i>below</i> else
      let n = Fails.boom at 23 in
      <i>{string_of_int n}</i>}
    {if at < 0 then <i>below</i> else (
      ignore (Fails.boom at 24);
      <i>above</i>)}
    {note at}
    <p>{!told} {string_of_int sum}</p>
    <p>the end {string_of_int (1 + Fails.boom at 12)}</p>
  </>
`;
/** What fails in a function's last call leaves no place in it: the line of the function is named */
const lasts = `[@server]
[@public]
let save (n : int) : int = failwith ("last " ^ string_of_int n)

[@endpoint "GET", "/last/:id"]
[@public]
let show ~id : Response.t = failwith ("last " ^ id)

[@route "GET", "/last"]
let Last () = failwith "last page"
`;
const dir = app('errors', {
  'ui/lines.lyno': lines,
  'ui/lasts.lyno': lasts,
  'ui/saves.lyno': `[@route "GET", "/saves"]\nlet Saves () = let n = state 0 in <b onClick={fun _ -> n := Lasts.save 1}>{n}</b>\n`,
  'fails.ml': 'type pair = { one : int; two : int }\nlet sum p n = p.one + p.two + n\nlet boom at n = if at = n then failwith (Printf.sprintf "boom %d" n) else n\n',
  '.env': `PAY_KEY='${KEY}'\n`,
  'ui/index.lyno': index,
  'gate.ml': `let ann = Auth.user ~id:"1" ~name:"Ann" ~role:"boss" ()
let () = Auth.users (fun id -> if id = "1" then Some ann else None)
let () = Admin.protect (fun _ -> true)
let () = Middleware.use ~name:"gate" (fun next r ->
  match Request.header "X-Try" with
  | Some "sign-in" -> ignore (Auth.need_user ()); next r
  | Some "refused" -> refuse "The gate says no"
  | Some "lost" -> Page.not_found ()
  | Some "failed" -> failwith "gate: ${lost}"
  | _ -> next r)
`,
}, { roles: { boss: ['shop.see'] } });
const s = await serve(dir, await freePort(), { env: { LYN_ENV: '', HOSTS: '' } });
const page = { Accept: 'text/html' }, passedOn = { 'X-Forwarded-For': '192.0.2.7' };
const where = 'The details are in the terminal, and in a browser on the developer&#39;s computer.';
const secrets = ['hunter2', 'zq7', 'wv8', 'uk9'], details = ['no answer', 'db.example', 'Failure', 'Lost', '.lyno', '.ml', 'line ', 'Ui.Index', 'expected an int'];
const some = (text, l) => l.filter(w => text.includes(w));
/** What a visitor elsewhere reads: the status, and nothing of what it was */
const nothingSaid = (r, status, what) => same([r.status, some(r.text, [...details, ...secrets])], [status, []], what);
try {
  // ---- pages ----
  const here = await ask(s, '/failed', { headers: page });
  same([here.status, some(here.text, ['no answer from redis://', '@db.example:6379', 'Failure', 'ui/index.lyno', 'line 7']).length, some(here.text, secrets), here.text.includes(where)], [500, 5, [], false], 'the developer reads what it was, where, and no password');
  const raised = await ask(s, '/raised', { headers: page });
  check(raised.status === 500 && raised.text.includes('Lost(') && /ui\/index\.lyno[^\n]*line 11/.test(raised.text), 'an exception of the app\'s own says where it was raised', raised.text);
  for (const url of ['/failed', '/raised']) {
    const there = await ask(s, url, { headers: { ...page, ...passedOn } });
    nothingSaid(there, 500, `${url}: a visitor of a tunnel reads nothing of it`);
    check(there.text.includes('Something went wrong') && there.text.includes(where), 'but where the details are', there.text);
  }
  // ---- the line it was on ----
  const lineOf = n => lines.split('\n').findIndex(l => new RegExp(`boom at ${n}\\b`).test(l)) + 1;
  /** The places in the file that the text names after "boom <n>", the innermost first */
  const places = (text, n) => [...text.split(`boom ${n}&quot;`).pop().split(`boom ${n}"`).pop().matchAll(/ui\/lines\.lyno(?:&quot;|")(?: \(inlined\))?, lines? (\d+)/g)].map(m => Number(m[1]));
  const named = (text, n) => places(text, n)[0] ?? 0;
  same((await ask(s, '/lines', { headers: page })).status, 200, 'a page that can fail in many places, and doesn\'t');
  const all = Array.from({ length: 26 }, (_, i) => i + 1), told = {}, logged = {};
  // (7 is in an endpoint and 13 in a server function, which say it in one line)
  for (const n of all) {
    const from = s.log.length;
    const r = n === 7 ? await ask(s, '/api/lines?at=7') : n === 13 ? await rpc(s, 'Ui.Lines.last', [13]) : await ask(s, `/lines?at=${n}`, { headers: page });
    if (r.status !== 500) check(false, `it fails at ${n}`, r.text);
    for (let i = 0; i < 100 && !named(s.log.slice(from), n); i++) await sleep(20);
    logged[n] = named(s.log.slice(from), n);
    told[n] = [7, 13].includes(n) ? Number(r.text.match(new RegExp(`boom ${n} \\(ui/lines\\.lyno:(\\d+)\\)`))?.[1] ?? 0) : named(r.text, n);
  }
  const right = l => Object.fromEntries(l.map(n => [n, lineOf(n)]));
  same(told, right(all), 'the page names the line that it was on: in a function, in a component, in its markup, and after it');
  same(logged, right(all), 'and the terminal too, also for an endpoint and a server function');
  const tags = { 2: '<Small at={at}', 18: '<Inner at={at}', 20: '(fresh at) in' };
  for (const n of [2, 18, 20]) same(places((await ask(s, `/lines?at=${n}`, { headers: page })).text, n)[1], lines.split('\n').findIndex(l => l.includes(tags[n])) + 1, `with where it was asked for: ${tags[n]}`);
  same([(await rpc(s, 'Ui.Lasts.save', [1])).json?.error, (await ask(s, '/last/2')).text, (await ask(s, '/last')).text], ['last 1 (ui/lasts.lyno:3)', 'last 2 (ui/lasts.lyno:7)', 'last page (ui/lasts.lyno:10)'], 'what fails in the last call of a function is on the function\'s line');
  // ---- what isn't a page ----
  const masked = 'no answer from redis://••••••••@db.example:6379', at = text => index.split('\n').findIndex(l => l.includes(text)) + 1;
  for (const [who, more, api, fail] of [['the developer', {}, `${masked} (ui/index.lyno:${at('let api ()')})`, `${masked} (ui/index.lyno:${at('let fail ()')})`], ['a visitor of a tunnel', passedOn, 'Something went wrong', 'Something went wrong']]) {
    const a = await ask(s, '/api/failed', { headers: more }), f = await rpc(s, 'Ui.Index.fail', [null], '', more);
    same([a.status, a.text], [500, api], `an endpoint that a program asks: ${who}`);
    same([f.status, f.json], [500, { ok: false, error: fail }], `a server function: ${who}`);
  }
  same((await rpc(s, 'Ui.Index.save', ['x'])).json, { ok: false, error: 'Wrong values for Ui.Index.save: expected an int, got a string' }, 'values of the wrong type: the developer reads which');
  const wrong = await rpc(s, 'Ui.Index.save', ['x'], '', passedOn);
  same([wrong.status, wrong.json], [400, { ok: false, error: 'The server didn\'t understand this' }], 'and nobody else');
  // ---- the Admin Console, where the app's own guard lets everybody in ----
  const { cookie } = await rpc(s, 'Ui.Index.sign_in', [null]);
  const panel = more => ask(s, '/_lyn/admin/api/invoke', { method: 'POST', headers: { 'X-Lyn-Admin': '1', 'Content-Type': 'application/json', Cookie: cookie, ...more }, body: JSON.stringify({ id: 'admin_rpc:Ui.Index.broken' }) });
  const mine = await panel({}), theirs = await panel(passedOn);
  same([mine.status, mine.json.error], [500, 'no answer from redis://••••••••@db.example:6379'], 'a panel that fails: the developer reads why');
  same([theirs.status, theirs.json.error], [500, 'Internal Server Error'], 'somebody that the guard lets in doesn\'t');
  // ---- a middleware says no as a page does ----
  for (const [what, status, text] of [['sign-in', 401, 'Sign in first'], ['refused', 422, 'The gate says no'], ['lost', 404, 'There is no such page'], ['failed', 500, 'Something went wrong']]) {
    const a = await ask(s, '/', { headers: { ...page, ...passedOn, 'X-Try': what } });
    same([a.status, a.text.includes(text), some(a.text, [...details, ...secrets])], [status, true, []], `a middleware: ${what}`);
    check(/^text\/html/.test(a.headers['content-type']) && a.text.includes('<h1>'), 'is a page', a.text);
  }
  check((await ask(s, '/', { headers: { ...page, 'X-Try': 'failed' } })).text.includes('gate: no answer'), 'the developer reads what the middleware failed with');
  const kept = (await ask(s, '/_lyn/studio/api/profiler', { headers: { 'X-Lyn-Studio': '1' } })).json.entries;
  const last = kept.find(r => r.path === '/' && r.status === 500);
  same(last?.error, 'gate: no answer from redis://••••••••@db.example:6379', 'and so does Studio\'s profiler');
  // ---- the terminal ----
  for (const what of ['Ui.Index.Failed: Failure("no answer', 'Ui.Index.api: Failure("no answer', 'Ui.Index.fail: Failure("no answer', 'admin Ui.Index.broken: no answer', 'Wrong values for Ui.Index.save: expected an int', 'gate: no answer']) check(s.log.includes(what), `the terminal has it: ${what}`, s.log.slice(-1500));
  check(/admin Ui\.Index\.broken: [^\n]*ui\/index\.lyno/.test(s.log) && /Ui\.Index\.Raised: [^\n]*Lost\("nothing"\)[^\n]*ui\/index\.lyno[^\n]*line 11/.test(s.log), 'and where it was');

  // ---- a change while a page is made ----
  const votes = await ask(s, '/votes', { headers: page });
  const live = [...votes.text.replaceAll('&quot;', '"').matchAll(/"channel":"([0-9a-f]{32})","rpc":"Ui\.Index\.(\w+)"[^{}]*?"cursor":(\d+)/g)].map(m => ({ channel: m[1], fn: m[2], cursor: Number(m[3]) }));
  same([live.map(l => l.fn).sort(), new Set(live.map(l => l.cursor)).size], [['others', 'votes'], 1], 'a page has one number for all that is live on it');
  const since = Math.min(...live.map(l => l.cursor)), news = (await ask(s, `/_lyn/live?channels=${live.map(l => l.channel).join(',')}&since=${since}`)).json;
  same([news.events.map(e => live.find(l => l.channel === e.channel)?.fn).sort(), news.cursor > since], [['others', 'votes'], true], 'so it hears of a change that came while a value was read');

  // ---- what doesn't compile, and an app that stops ----
  const write = text => fs.writeFileSync(path.join(dir, 'ui/index.lyno'), text);
  const until = async (f, what) => { for (let i = 0; i < 600; i++) { if (await f().catch(() => false)) return check(true, what); await sleep(50); } check(false, what, s.log.slice(-600)); };
  const text = async (more = {}) => (await ask(s, '/', { headers: { ...page, ...more } })).text;
  write('[@route "GET", "/"]\nlet Home () = <p>{1 + "hunter2"}</p>\n');
  await until(async () => /ui\/index\.lyno:2: /.test(await text()), 'the developer reads what doesn\'t compile, with its line');
  const broken = await ask(s, '/', { headers: { ...page, ...passedOn } });
  nothingSaid(broken, 500, 'nobody else does');
  check(broken.text.includes(where) && !broken.text.includes('hmr'), 'they read where it is', broken.text);
  same([(await ask(s, '/', { headers: passedOn })).text, (await ask(s, '/_lyn/hmr', { headers: passedOn })).status], ['Something went wrong', 404], 'also a program, and hot reloading');
  // (a key that is new in .env since lyno serve began)
  fs.writeFileSync(path.join(dir, '.env'), 'PAY_KEY=mn4op5qr6\n');
  write(`[@route "GET", "/"]\nlet Home () = <p>x</p>\nlet () = failwith ("${lost} with " ^ Config.string "PAY_KEY")\n`);
  await until(async () => (await text()).includes('<h1>The app stopped</h1>'), 'an app that stops at its start says so to the developer');
  const stopped = await text();
  same([some(stopped, ['no answer from redis://••••••••@db.example:6379 with ••••••••']).length, some(stopped, [...secrets, 'mn4op5qr6'])], [1, []], 'with why, and without its passwords');
  nothingSaid(await ask(s, '/', { headers: { ...page, ...passedOn } }), 500, 'and to nobody else');
  check(/The app stopped\./.test(s.log) && s.log.includes('Fatal error'), 'the terminal has it', s.log.slice(-600));
  write('[@route "GET", "/"]\nlet Home () = <p>x</p>\nlet () = exit 3\n');
  await until(async () => (await text()).includes('It didn&#39;t say why.'), 'one that says nothing');
  write('[@route "GET", "/"]\nlet Home () = <p>well again</p>\n');
  await until(async () => (await text(passedOn)).includes('well again'), 'and it runs again');
} finally { await s.stop(); }

// ---- the app as it runs in production ----
const p = await serve(dir, await freePort(), { env: { LYN_ENV: 'test', HOSTS: '' } });
try {
  fs.writeFileSync(path.join(dir, 'ui/index.lyno'), index);
  for (let i = 0; i < 600 && (await ask(p, '/raised', { headers: page }).catch(() => ({}))).status !== 500; i++) await sleep(50);
  const r = await ask(p, '/failed', { headers: page });
  nothingSaid(r, 500, 'where nobody develops, the developer reads no more than others');
  check(!r.text.includes(where), 'and isn\'t sent to the terminal');
} finally { await p.stop(); }

// ---- the app and its cache are reached through links (a release folder, macOS's /var) ----
const real = app('linked-real', { 'ui/index.lyno': '[@route "GET", "/"]\nlet Home () =\n  <p\n    class="x">\n    {failwith "here"}\n  </p>\n' });
const [elsewhere, link] = [`${real}-cache`, `${real}-link`];
for (const old of [elsewhere, link]) fs.rmSync(old, { recursive: true, force: true });
fs.mkdirSync(elsewhere); fs.symlinkSync(elsewhere, path.join(real, '.lyn-cache')); fs.symlinkSync(real, link);
const l = await serve(link, await freePort());
try {
  const r = await ask(l, '/', { headers: page });
  same([r.status, some(r.text, ['here', 'ui/index.lyno&quot;, line 5']).length], [500, 2], 'an error names its line when the folder and the cache are links');
  check(!r.text.includes('.lyn-cache'), 'and not a compiled file', r.text.replace(/<style[^]*?<\/style>/g, ''));
} finally { await l.stop(); }
done('what is told of errors');
