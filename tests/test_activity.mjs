// Studio's Activity: Live Hub, Schedules and Run now, Sent Mail; what is kept of them, where and for how long; and a
// database that can't be read. What a page shows of it all is in test_pages.mjs. node tests/test_activity.mjs
import { spawn } from 'node:child_process';
import fs from 'node:fs';
import net from 'node:net';
import os from 'node:os';
import path from 'node:path';
import { TMP, app, ask as plainAsk, check, done, rpc, run, same, serve, sleep, freePort } from './lib.mjs';
import { SHAPES, problems } from './shapes.mjs';

const PORT = await freePort(), HIDDEN = '••••••••', DOTS = '…';
const unlike = new Set(), answered = new Set();
let s;
const ask = async (url, o = {}) => {
  const r = await plainAsk(s, url, o.body === undefined ? o : { ...o, headers: { 'Content-Length': Buffer.byteLength(o.body), ...o.headers } });
  const action = url.match(/^\/_lyn\/studio\/api\/([^?]+)/)?.[1];
  if (action && SHAPES[action] && r.status === 200) { answered.add(action); for (const p of problems(r.json, SHAPES[action], action)) unlike.add(p); }
  return r;
};
const S = { 'X-Lyn-Studio': '1', 'Content-Type': 'application/json' };
const get = (action, headers = S) => ask('/_lyn/studio/api/' + action, { headers });
const post = (action, body = {}, headers = S) => ask('/_lyn/studio/api/' + action, { method: 'POST', headers, body: typeof body === 'string' ? body : JSON.stringify(body) });
const until = async (what, f, ms = 20000) => { for (const t = Date.now(); Date.now() - t < ms; await sleep(50)) { const x = await f(); if (x) return x; } check(false, `in time: ${what}`); };
const call = async (fn, args = [null]) => (await rpc(s, 'Ui.Pages.Index.' + fn, args)).json;

const dir = app('activity', {
  'work.lyno': `
let () = Sql.migrate [ ("runs_001", "CREATE TABLE runs (id INTEGER PRIMARY KEY, name TEXT NOT NULL, note TEXT NOT NULL)") ]
let () = if Sys.file_exists "broken" then exit 4
let ran ?(note = "") name = ignore (Sql.insert "INSERT INTO runs (name, note) VALUES (?, ?)" [ \`Text name; \`Text note ])
let runs name = Sql.count "SELECT count(*) FROM runs WHERE name = ?" [ \`Text name ]

[@schedule "0 3 * * *"]
let sweep () = print_endline "swept to the output"; Log.info "swept"; ran "sweep"

[@schedule "*/10 * * * *"]
let fails () = ran "fails"; failwith "no answer from redis://app:S3cr/et@1@cache.example:6379"

[@schedule "0 4 * * *"]
let silent () = raise (Failure "")

[@schedule "0 4 * * *"]
let quits () = ran "quits"; exit 3

[@schedule "0 4 * * *"]
let crashes () = ran "crashes"; ignore (Unix.create_process "/bin/sleep" [| "sleep"; "20" |] Unix.stdin Unix.stdout Unix.stderr); Unix.kill (Unix.getpid ()) Sys.sigkill

[@schedule "0 4 * * *"]
let slow () = ran "slow"; while Sys.file_exists ".env" && not (Sys.file_exists "go") do Unix.sleepf 0.02 done; ran "slow is over"

[@schedule "0 4 1 1 1"]
let asks () =
  let who = match Auth.current () with Some u -> u.id | None -> "nobody" in
  ran "asks" ~note:(Printf.sprintf "%s, %s, %s" who (match Lyn.Request.Slot.get () with Some _ -> "a request" | None -> "no request") (Option.value ~default:"none" (Sys.getenv_opt "LYN_RUN_TASK")))

[@schedule "0 0 31 2 *"]
let never () = ran "never"

[@schedule "0 0 29 2 *"]
let leap () = at_exit (fun () -> Live.send "as it ends"); ran "leap"

[@schedule "0 4 * * *"]
let leaves () = Sql.batch "BEGIN"; ran "leaves"

[@schedule "0 4 * * *"]
let tells () =
  Live.send "from the task";
  Mail.send ~to_:"ann@example.com" ~subject:"From the task" "Hello";
  ran "tells"

[@schedule "* * * * *"]
let minutely () = ran "minutely"

let () =
  Lyn.Schedule.add "by hand" "not a cron" (fun () -> ran "by hand");
  Lyn.Schedule.add "twice" "0 5 * * *" (fun () -> ran "twice" ~note:"first");
  Lyn.Schedule.add "twice" "0 5 * * *" (fun () -> ran "twice" ~note:"second")

[@job tries=1]
let letter to_ =
  Queue.progress 50 "app:S3cr/et@1@mail.example is slow";
  Mail.send ~to_ ~subject:"A letter from a job" "Hello from the job";
  if to_ = "bad@example.com" then failwith "smtp://app:S3cr/et@1@mail.example said no"
`,
  'ui/pages/index.lyno': `
[@server] [@public] let runs name = Work.runs name
[@server] [@public] let note name = Option.value ~default:"" (Sql.one "SELECT note FROM runs WHERE name = ? ORDER BY id DESC LIMIT 1" [ \`Text name ] (fun r -> Sql.text r "note"))
[@server] [@public] let tell channel = Live.send channel
[@server] [@public] let push to_ = Queue.push (Work.letter_job to_)
[@server] [@public] let tell_late channel = Sql.transaction (fun () -> Live.send channel; List.length (Lyn.Live.kept ()))
[@server] [@public] let send to_ subject html n =
  let text = String.concat "" (List.init n (fun i -> if i mod 1000 = 999 then "\\xff" else "x")) in
  let html = if html = "big" then "<p>" ^ String.concat "" (List.init 60000 (fun _ -> "éé é")) ^ "</p>" else html in
  Mail.send ~to_ ~subject ~html text
[@server] [@public] let table () = Sql.count "SELECT count(*) FROM lyn_mail" []
[@route "GET", "/"]
let Index () =
  let n = state 0 in
  <main><button onClick={fun _ -> n := runs "x" + push "a" + table () + tell_late "x"; ignore (note "x"); tell "x"; send "a" "b" "c" 1}>{n}</button></main>
`,
  '.env': 'APP_KEY=0123456789abcdef0123456789abcdef\nPARTNER_SECRET=partner-pass-1\n',
}, { name: 'Activity' });
const store = path.join(dir, '.lyn-cache/studio'), mode = f => (fs.statSync(f).mode & 0o777).toString(8);
const start = async (env = {}) => { s = await serve(dir, PORT, { env: { LYN_ENV: '', MAIL_COMMAND: '', ...env } }); };
const sent = async () => (await get('mail')).json.messages;
const task = async id => (await get('schedules')).json.tasks.find(t => t.id === id);

await start();
try {
  // ---- who may ask, and what is wrong with a question ----
  for (const a of ['live/send', 'schedules/run', 'mail/clear']) {
    const g = await get(a);
    same([g.status, g.headers.allow, (await post(a, {}, { ...S, 'X-Lyn-Studio': '' })).status, (await post(a, {}, { ...S, Origin: 'http://evil.example' })).status, (await post(a, '[1]')).status], [405, 'POST', 403, 403, a === 'mail/clear' ? 200 : 400], `${a} is a mutation`);
  }
  for (const a of ['live', 'mail', 'mail/message?id=x']) same([(await get(a, {})).status, (await get(a, { ...S, 'Sec-Fetch-Site': 'cross-site' })).status], [403, 403], `${a} is a Studio call`);
  same((await get('schedules', {})).status, 200, 'schedules is a read');
  for (const a of ['db/connections', 'workflows', 'workflows/run?id=1', 'traces', 'traces/trace?id=1', 'traces/clear']) { const r = await get(a); same([r.status, r.json], [404, { error: 'Unknown studio endpoint' }], `${a}: not in this port`); }
  same([await post('live/send'), await post('live/send', { channel: ' ' }), await post('live/send', { channel: ['x'] }), await post('live/send', { channel: 'x', payload: '{}' }), await post('live/send', { channel: 'x', payload: {} })].map(r => [r.status, r.json.error]),
    [[400, 'A channel is required'], [400, 'A channel is required'], [422, 'channel: has to be a text'], [422, 'Channels carry no payload here'], [422, 'payload: has to be a text']], 'live/send: what is missing or wrong');
  same([await post('schedules/run'), await post('schedules/run', { id: '' }), await post('schedules/run', { id: 'Work.nope' }), await post('schedules/run', { id: 0 }), await post('schedules/run', { id: '0' }), await post('schedules/run', { id: [1] })].map(r => [r.status, r.json.error]),
    [[400, 'An id is required'], [400, 'An id is required'], [404, 'No task has this id'], [404, 'No task has this id'], [404, 'No task has this id'], [422, 'id: has to be a number or a text']], 'schedules/run: what is missing or wrong');
  same([await get('mail/message'), await get('mail/message?id='), await get('mail/message?id=nope'), await get('mail/message?id=../../.env'), await get('mail/message?id=..%2F..%2F.env')].map(r => [r.status, r.json.error]),
    [[400, 'An id is required'], [400, 'An id is required'], [404, 'This mail is no longer kept'], [404, 'This mail is no longer kept'], [404, 'This mail is no longer kept']], 'mail/message: what is missing, or no mail');
  // the connection an action is asked for: there is one
  const LONG = 'é'.repeat(150);
  for (const [a, send] of [['db/tables', false], ['db/rows', false], ['migrations', false], ['db/query', true], ['migrations/run', true], ['migrations/rollback', true]]) {
    const of = name => send ? post(a, { connection: name }) : get(`${a}?connection=${encodeURIComponent(name)}`);
    same([(await of('reports')).status, (await of('reports')).json.error, (await of(LONG)).json.error], [404, 'No connection is called "reports"', `No connection is called "${'é'.repeat(100)}${DOTS}"`], `${a}: a connection that isn't there`);
    check(!/No connection/.test((await of('default')).text) && !/No connection/.test((await of('')).text), `${a}: "default" is the one there is`);
    if (send) same((await post(a, { connection: ['x'] })).json.error, 'connection: has to be a text', `${a}: a connection that is a list`);
  }
  same((await post('migrations/run', {})).status, 200, 'the migrations are as they were');

  // ---- events ----
  await post('mail/clear');
  let live = (await get('live')).json;
  same([live.transport, live.scope, live.history, live.payloads, live.error, live.channels, live.events], ['memory', 'process', 'all', false, null, [], []], 'before anything was sent: nothing');
  for (const c of ['orders', 'job:17', 'orders', '</script> "é"\u0000']) same((await call('tell', [c])).ok, true, 'the app sends ' + c);
  same((await post('live/send', { channel: '  by hand ' })).json, { ok: true, registered: true }, 'live/send');
  live = (await get('live')).json;
  same(live.channels, ['by hand', '</script> "é"\u0000', 'orders', 'job:17'].map(name => ({ name, pattern: false, subscribers: null })), 'the channels, the latest event first');
  same(live.events.map(e => [e.channel, e.event, e.payload]), [['by hand', null, null], ['</script> "é"\u0000', null, null], ['orders', null, null], ['job:17', null, null], ['orders', null, null]], 'the events, newest first');
  check(live.events.every((e, i) => i === 0 || e.id < live.events[i - 1].id) && live.events.every(e => Math.abs(e.createdAt - Date.now() / 1000) < 60), 'numbered, with their time');
  same((await call('tell_late', ['late'])).result, 5, 'in a transaction it waits');
  same((await get('live')).json.events[0].channel, 'late', 'and is there when that is saved');
  for (let i = 0; i < 60; i++) await call('tell', ['many ' + i]);
  live = (await get('live')).json;
  same([live.events.length, live.events[0].channel, live.events[49].channel, live.channels.length], [50, 'many 59', 'many 10', 65], '60 more: the last 50, and every channel that has one');

  // ---- tasks ----
  let tasks = (await get('schedules')).json;
  same([tasks.scope, tasks.tasks.map(t => t.id)], ['process', ['by hand', 'twice', 'twice#2', 'Work.sweep', 'Work.fails', 'Work.silent', 'Work.quits', 'Work.crashes', 'Work.slow', 'Work.asks', 'Work.never', 'Work.leap', 'Work.leaves', 'Work.tells', 'Work.minutely']], 'the tasks, as they were added, each with an id of its own');
  const by = id => tasks.tasks.find(t => t.id === id);
  same([by('Work.sweep').expression, by('Work.sweep').timezone, by('Work.sweep').description, by('Work.sweep').running, by('Work.sweep').problem, by('Work.sweep').lastRun], ['0 3 * * *', null, null, false, null, null], 'a task that never ran');
  const at = id => new Date(by(id).nextRun * 1000), now = Date.now();
  check(at('Work.sweep').getHours() === 3 && at('Work.sweep').getMinutes() === 0 && at('Work.sweep') > now && at('Work.sweep') - now <= 25 * 3600e3, 'its next run: the next three o\'clock here', at('Work.sweep'));
  check(by('Work.fails').nextRun % 600 === 0 && at('Work.fails') - now <= 600e3, 'every ten minutes: within ten');
  check(at('Work.asks') - now > 0 && at('Work.asks') - now < 366 * 86400e3 && at('Work.asks').getMonth() === 0 && (at('Work.asks').getDate() === 1 || at('Work.asks').getDay() === 1), 'a day and a weekday: either is enough');
  same([by('Work.never').nextRun, by('Work.never').problem, by('by hand').nextRun], [null, null, null], '31 February never comes');
  check(at('Work.leap').getMonth() === 1 && at('Work.leap').getDate() === 29, '29 February does, also when it is years away');
  same(by('by hand').problem, 'not a cron: it has five parts: minute, hour, day, month, weekday', 'an expression that can\'t be read says why');
  same([by('by hand').lastRun.status, by('by hand').lastRun.error], ['failed', by('by hand').problem], 'and the scheduler has said so');

  // Run now
  const go = async id => { const r = await post('schedules/run', { id }); return [r.status, r.json.ok, r.json.status, r.json.error]; };
  same(await go('Work.sweep'), [200, true, 'ran', null], 'Run now');
  same((await call('runs', ['sweep'])).result, 1, 'it ran once');
  await until('its output in the server\'s log', () => /swept to the output/.test(s.log));
  let t = await task('Work.sweep');
  same([t.running, t.lastRun.status, t.lastRun.error, typeof t.lastRun.durationMs, Math.abs(t.lastRun.startedAt - Date.now() / 1000) < 60], [false, 'ran', null, 'number', true], 'and is its last run');
  same(await go('Work.fails'), [200, false, 'failed', `no answer from redis://${HIDDEN}@cache.example:6379`], 'a task that fails: 200 with its message, without the password');
  same((await task('Work.fails')).lastRun.error, `no answer from redis://${HIDDEN}@cache.example:6379`, 'the same in the list');
  same(await go('Work.silent'), [200, false, 'failed', 'The task failed'], 'one that says nothing');
  same(await go('Work.quits'), [200, false, 'failed', 'The task ended its process (exit code 3)'], 'one that ends its process');
  same([(await task('Work.quits')).lastRun.status, (await task('Work.quits')).lastRun.error, (await task('Work.quits')).lastRun.durationMs], ['failed', 'The task\'s process ended before it finished', null], 'the server is still there, and knows');
  for (let i = 1; i <= 2; i++) {
    const t0 = Date.now();
    same(await go('Work.crashes'), [200, false, 'failed', 'The task ended its process (it was killed)'], i === 1 ? 'one that dies' : 'again, while a program that it started goes on');
    check(Date.now() - t0 < 10000, 'nobody waits for that program');
  }
  same((await call('runs', ['crashes'])).result, 2, 'it ran both times');
  same(await go('Work.asks'), [200, true, 'ran', null], 'a task that asks who is signed in');
  same((await call('note', ['asks'])).result, 'nobody, no request, ', 'nobody, and there is no request');
  same(await go('Work.leaves'), [200, false, 'failed', 'It left a transaction open: what it wrote in it was rolled back'], 'one that leaves a transaction open');
  same((await call('runs', ['leaves'])).result, 0, 'what it wrote isn\'t kept');
  same([await go('by hand'), await go('twice#2'), await go('twice')], [[200, true, 'ran', null], [200, true, 'ran', null], [200, true, 'ran', null]], 'one whose expression is wrong, and two of one name');
  same((await call('note', ['twice'])).result, 'first', 'each its own');
  same(await go('Work.tells'), [200, true, 'ran', null], 'one that sends an event and a mail');
  same([(await get('live')).json.events[0].channel, (await sent()).map(m => m.subject)], ['from the task', ['From the task']], 'both are there, though it ran in another process');

  same(await go('Work.leap'), [200, true, 'ran', null], 'one that has something to say as it ends');
  await until('that comes too, after its result', async () => (await get('live')).json.events.some(e => e.channel === 'as it ends'));
  fs.writeFileSync(path.join(dir, 'broken'), '');
  same(await go('Work.sweep'), [200, false, 'failed', 'The task ended its process (exit code 4)'], 'a program that ends before it comes to its task');
  same([(await task('Work.sweep')).lastRun.status, (await task('Work.sweep')).lastRun.error], ['failed', 'The task ended its process (exit code 4)'], 'is a run that failed too');
  fs.rmSync(path.join(dir, 'broken'));
  // the program itself is gone, as when a new one is being put in its place
  const program = path.join(dir, '.lyn-cache/build/app');
  fs.renameSync(program, program + '.away');
  const away = await go('Work.sweep');
  fs.renameSync(program + '.away', program);
  same([away.slice(0, 3), away[3].endsWith(".lyn-cache/build/app can't be started"), (await task('Work.sweep')).lastRun.error === away[3]], [[200, false, 'failed'], true, true], 'a program that is gone: failed, and it says which', away[3]);
  same(await go('Work.sweep'), [200, true, 'ran', null], 'once it is back, the task runs');

  // twice at once: one effect; two different ones run beside each other
  const slow = Promise.allSettled([post('schedules/run', { id: 'Work.slow' }), post('schedules/run', { id: 'Work.slow' })]); // the server that they ask is replaced meanwhile
  await until('it runs', async () => (await task('Work.slow')).running && (await call('runs', ['slow'])).result);
  await sleep(300);
  same((await call('runs', ['slow'])).result, 1, 'twice at once: it runs once');
  same(await go('Work.sweep'), [200, true, 'ran', null], 'another one runs meanwhile');
  same(await go('Work.slow'), [200, false, 'skipped', 'Not run: it is still running'], 'a third time: skipped');
  // the dev server is made anew after a change of a file: the task goes on, and isn't started again
  const old = s.log.length;
  fs.appendFileSync(path.join(dir, 'work.lyno'), '\nlet changed = 1\n');
  await until('it is built again', () => /Built in/.test(s.log.slice(old)), 60000);
  same([(await task('Work.slow')).running, await go('Work.slow')], [true, [200, false, 'skipped', 'Not run: it is still running']], 'the new server knows that it still runs');
  fs.writeFileSync(path.join(dir, 'go'), '');
  await until('it ended', async () => !(await task('Work.slow')).running);
  await slow;
  same([(await call('runs', ['slow'])).result, (await call('runs', ['slow is over'])).result, (await task('Work.slow')).lastRun.status], [1, 1, 'ran'], 'once, to its end');
  same(await go('Work.slow'), [200, true, 'ran', null], 'and it can run again');

  // in the minute the scheduler ran it in, and before it does
  await until('the scheduler ran the task of every minute', async () => (await call('runs', ['minutely'])).result > 0, 70000);
  const before = (await call('runs', ['minutely'])).result;
  same([await go('Work.minutely'), (await call('runs', ['minutely'])).result >= before + 1], [[200, true, 'ran', null], true], 'Run now in the minute that the scheduler ran it in');

  // ---- mail ----
  await post('mail/clear');
  same([(await call('send', ['ann@example.com', 'Hello Ann\r\nBcc: eve@example.com', '<p>Hi</p>', 5])).ok, (await call('send', ['bob@example.com', '', '', 0])).ok], [true, true], 'two mails, without MAIL_COMMAND');
  let mails = await sent();
  same(mails.map(m => [m.to, m.recipients, m.subject, m.transport, m.status, m.error]), [[['bob@example.com'], 1, '', 'log', 'logged', null], [['ann@example.com'], 1, 'Hello Ann  Bcc: eve@example.com', 'log', 'logged', null]], 'listed, the newest first: only written down');
  let m = (await get('mail/message?id=' + mails[1].id)).json;
  same([m.from, m.replyTo, m.cc, m.bcc, m.text, m.html, m.cut, m.headers, m.attachments], ['app@localhost.localdomain', null, [], [], 'xxxxx', '<p>Hi</p>', false, [], []], 'one of them');
  m = (await get('mail/message?id=' + mails[0].id)).json;
  same([m.text, m.html], [null, null], 'an empty one has no text');
  const table = (await call('table')).result;
  same([(await post('mail/clear')).json, await sent(), (await call('table')).result], [{ ok: true }, [], table], 'mail/clear empties the list, not the app\'s table lyn_mail');
  same((await call('send', ['not an address', 'x', '', 1])).ok, false, 'one that is refused');
  same(await sent(), [], 'was never handed over');
  // from a job, which the server's worker sends; the job's message and error without the password
  await call('push', ['bad@example.com']);
  const failed = await until('the job failed', async () => (await get('queue')).json.failed[0]);
  same([failed.error_message, (await get('queue')).json.progress[0].message, (await sent()).map(x => x.subject)], [`smtp://${HIDDEN}@mail.example said no`, `${HIDDEN}@mail.example is slow`, ['A letter from a job']], 'a mail from a job');

  // the files: for this user only, and there after a restart
  same([mode(store), mode(path.join(store, 'mail')), mode(path.join(store, 'on.json')), mode(path.join(store, 'schedule.json')), mode(path.join(store, 'schedule.lock'))], ['700', '700', '600', '600', '600'], 'folders 0700, files 0600');
  check(fs.readdirSync(path.join(store, 'mail')).every(f => /^\d{16}-[0-9a-f]{8}\.json$/.test(f) && mode(path.join(store, 'mail', f)) === '600'), 'each mail a file', fs.readdirSync(path.join(store, 'mail')));
  same(fs.readdirSync(path.join(store, 'runs')), [], 'no run is left');
  const on = JSON.parse(fs.readFileSync(path.join(store, 'on.json')));
  check(on.machine === os.hostname() && Math.abs(on.until - Date.now() / 1000 - 86400) < 120, 'on.json: this computer, for a day from now', on);
  await s.stop();
  await start();
  same([(await sent()).map(x => x.subject), (await task('Work.fails')).lastRun.status, (await task('twice#2')).lastRun.status], [['A letter from a job'], 'failed', 'ran'], 'after a restart the mails and the last runs are still there');

  // limits
  await call('send', ['ann@example.com', 'é'.repeat(1500), 'big', 0]);
  m = (await get('mail/message?id=' + (await sent())[0].id)).json;
  same([m.cut, m.html.endsWith(DOTS), Buffer.byteLength(m.html) <= 256 * 1024 + 3, m.html.includes('\ufffd'), [...m.subject].length], [true, true, true, false, 1001], '360 KB of HTML and a long subject: cut, between two characters');
  same((await call('send', ['ann@example.com', 'twelve million bytes', '', 12_000_000])).ok, true, '12 MB, not all of it UTF-8: it is sent');
  m = (await get('mail/message?id=' + (await sent())[0].id)).json;
  same([m.subject, m.cut, m.text.length < 256 * 1024 + 2, m.text.startsWith('xxx'), m.text.includes('\ufffd')], ['twelve million bytes', true, true, true, true], 'and kept in part');
  for (let i = 0; i < 55; i++) await call('send', ['ann@example.com', 'mail ' + i, '', 3]);
  mails = await sent();
  same([mails.length, mails[0].subject, mails[49].subject, fs.readdirSync(path.join(store, 'mail')).length], [50, 'mail 54', 'mail 5', 50], 'the last 50');
  // files that aren't mails, too old ones, half ones
  const put = (name, text) => fs.writeFileSync(path.join(store, 'mail', name), text, { mode: 0o600 });
  const stamp = t => String(Math.round(t * 1e6)).padStart(16, '0'), kept = fs.readFileSync(path.join(store, 'mail', fs.readdirSync(path.join(store, 'mail')).sort().at(-1)), 'utf8');
  await post('mail/clear');
  put(`${stamp(Date.now() / 1000)}-aaaaaaaa.json`, kept);
  put(`${stamp(Date.now() / 1000 - 90000)}-bbbbbbbb.json`, kept);
  put(`${stamp(Date.now() / 1000)}-cccccccc.json`, '{"subject": ');
  put(`${stamp(Date.now() / 1000)}-dddddddd.json`, '{"subject": 5}');
  put('0123deadbeef.tmp', 'half'); fs.utimesSync(path.join(store, 'mail/0123deadbeef.tmp'), 1, 1);
  put('list.json', '[]');
  same([(await sent()).map(x => x.id.slice(17)), fs.readdirSync(path.join(store, 'mail')).filter(f => /bbbb|beef|list/.test(f))], [['aaaaaaaa'], ['list.json']], 'a mail of yesterday is deleted, a file that isn\'t one passed over');
  fs.rmSync(path.join(store, 'mail/list.json'));
  for (let i = 0; i < 4; i++) put(`${stamp(Date.now() / 1000 - 100 + i)}-0000000${i}.json`, JSON.stringify({ ...JSON.parse(kept), text: 'x'.repeat(3e6) }));
  same((await sent()).map(x => x.id.slice(17)), ['aaaaaaaa', '00000003', '00000002'], '8 MiB in all: the oldest go first');

  // ---- reading changes nothing ----
  const db = path.join(dir, 'database/app.sqlite'), schema = async () => (await run(['-batch', db, 'SELECT type, name, sql FROM sqlite_master ORDER BY name; PRAGMA journal_mode'], { bin: 'sqlite3' })).out;
  const was = await schema();
  for (const a of ['overview', 'routes', 'impersonation', 'db/tables', 'db/rows?table=runs', 'migrations', 'queue', 'live', 'schedules', 'mail', 'cache', 'ui/catalog', 'diagnostics', 'profiler', 'graph', 'services', 'middlewares']) same((await get(a, { ...S, Cookie: 'lyn_session=' + 'a'.repeat(40) })).status, 200, a);
  same(await schema(), was, 'after every read the database has the tables it had');
  const d = (await get('diagnostics')).json;
  same([d.checked.map(c => c.file).sort(), d.checked.every(c => c.errors === 0 && c.warnings === 0), d.files], [['ui/pages/index.lyno', 'work.lyno'], true, 2], 'diagnostics: each file');
} finally { await s.stop(); }

// ---- where nothing is kept ----
const keep = path.join(store, 'on.json'), clear = () => { for (const f of fs.readdirSync(path.join(store, 'mail'))) fs.rmSync(path.join(store, 'mail', f)); };
const mailFiles = () => fs.readdirSync(path.join(store, 'mail')).length;
clear();
same((await run(['build', dir])).code, 0, 'lyno build');
/** The built program, by itself: without lyno serve */
const alone = async (env, f, of = dir) => {
  s = await serve(of, PORT, { bin: path.join(of, 'dist/app'), args: ['--port', String(PORT)], cwd: of, env: { LYN_ENV: '', APP_KEY: '0123456789abcdef0123456789abcdef', HOSTS: '', MAIL_COMMAND: '/bin/cat', DATABASE: path.join(of, 'database/alone.sqlite'), ...env } });
  try { await f(); } finally { await s.stop(); }
};
const mailed = async to => { const r = await call('send', [to, 'x', '', 1]); same(r.ok, true, `a mail to ${to} goes out`); };
const day = Math.round(Date.now() / 1000) + 86400;
fs.writeFileSync(keep, JSON.stringify({ machine: os.hostname(), until: day }), { mode: 0o600 });
await alone({ LYN_ENV: 'production' }, async () => { await mailed('a@example.com'); });
const nobody = await run([], { bin: path.join(dir, 'dist/app'), cwd: dir, env: { LYN_ENV: 'production', APP_KEY: '0123456789abcdef0123456789abcdef', LYN_RUN_TASK: 'nobody' } });
same([nobody.code, /there is no scheduled task nobody/.test(nobody.out)], [1, true], 'a task that isn\'t there any more');
same(mailFiles(), 0, 'in production nothing is kept, although on.json is there');
await alone({}, async () => { await mailed('a@example.com'); });
same(mailFiles(), 0, 'nor by a program that isn\'t told where it is (that is production)');
fs.writeFileSync(keep, JSON.stringify({ machine: 'another', until: day }), { mode: 0o600 });
await alone({ LYN_ENV: 'development' }, async () => { await mailed('a@example.com'); same(mailFiles(), 0, 'nor with a folder that came from another computer'); });
fs.writeFileSync(keep, JSON.stringify({ machine: os.hostname(), until: 1000 }), { mode: 0o600 });
fs.writeFileSync(path.join(store, 'mail/0000000000000001-aaaaaaaa.json'), '{}');
await alone({ LYN_ENV: 'development' }, async () => {
  await mailed('a@example.com');
  same(mailFiles(), 0, 'nor when nobody looked for a day: what was there is deleted');
  // Studio was opened: from then on
  const overview = (await get('overview')).json;
  check(overview.features.includes('activity.mail'), 'Sent Mail is there in development');
  await mailed('b@example.com');
  const [x] = await sent();
  same([x.transport, x.status, x.error], ['command', 'sent', null], 'a mail that a program took');
  same((await get('mail/message?id=' + x.id)).json.headers.map(h => h.name), ['MIME-Version', 'Content-Type', 'Content-Transfer-Encoding'], 'with the headers it was given');
});
await alone({ LYN_ENV: 'development', MAIL_COMMAND: '/usr/bin/false' }, async () => {
  same((await call('send', ['c@example.com', 'x', '<b>x</b>', 1])).ok, false, 'a program that doesn\'t take it: the app hears it');
  const [x] = await sent();
  same([x.to, x.status, x.error], [['c@example.com'], 'failed', '/usr/bin/false didn\'t take the message'], 'and the list too');
  check((await get('mail/message?id=' + x.id)).json.headers.some(h => h.name === 'Content-Type' && /multipart\/alternative/.test(h.value)), 'text and HTML');
  fs.chmodSync(path.join(store, 'mail'), 0o500);
});
if (process.getuid() !== 0) {
  fs.chmodSync(store, 0o500);
  try { await alone({ LYN_ENV: 'development' }, async () => { await mailed('d@example.com'); }); } finally { fs.chmodSync(store, 0o700); }
}
fs.chmodSync(path.join(store, 'mail'), 0o700);

// ---- a database that can't be read ----
const down = app('activity-down', {
  'work.lyno': '[@schedule "0 3 * * *"]\nlet sweep () = ignore @@ Sql.run "INSERT INTO runs (name) VALUES (?)" [ `Text "x" ]\n[@job]\nlet work (name : string) = Log.info "%s" name\n',
  'ui/pages/index.lyno': `
[@server] [@public] let send to_ = Mail.send ~to_ ~subject:"x" "y"
[@server] [@public] let later name = ignore (Queue.push (Work.work_job name))
[@route "GET", "/"]
let Index () = <main><button onClick={fun _ -> send "a"}>x</button><button onClick={fun _ -> later "a"}>y</button></main>
`,
}, { name: 'Down' });
same((await run(['build', down])).code, 0, 'lyno build');
const junk = path.join(down, 'junk.sqlite');
fs.writeFileSync(junk, 'x'.repeat(8192));
await alone({ LYN_ENV: 'development', DATABASE: junk, MAIL_COMMAND: '' }, async () => {
  const o = await get('overview');
  same([o.status, o.json.dbConnected, o.json.dbDriver, o.json.tablesCount, o.json.pagesCount], [200, false, 'sqlite', 0, 1], 'overview is there all the same');
  const no = 'SQLite open error: file is not a database';
  for (const a of ['db/tables', 'db/rows?table=x', 'migrations', 'queue', 'impersonation']) { const r = await get(a); same([r.status, r.json.error], [500, no], `${a}: 500 with the reason`); }
  for (const [a, b] of [['db/query', { sql: 'SELECT 1' }], ['migrations/run', {}], ['migrations/rollback', {}], ['queue/work', {}], ['queue/retry', { all: true }], ['queue/forget', { id: 1 }], ['impersonation/start', { id: '1' }]]) { const r = await post(a, b); same([r.status, r.json.error], [500, no], `${a}: 500 with the reason`); }
  for (const a of ['live', 'schedules', 'mail', 'cache', 'ui/catalog', 'routes', 'diagnostics']) same((await get(a)).status, 200, `${a} needs no database`);
  same([(await post('schedules/run', { id: 'Work.sweep' })).json.error, (await call('send', ['e@example.com'])).ok, (await sent())[0].error], [no, false, no], 'a task and a mail say it too');
  const admin = await ask('/_lyn/admin/api/schema', { headers: { 'X-Lyn-Admin': '1' } });
  check(admin.status === 503 && admin.json.ok === false && /can't be read/.test(admin.json.error) && !admin.text.includes('SQLite'), 'the Admin Console lets nobody in', admin.text);
  // it is tried again: no restart. The queue tries every 2 seconds: its first new try finds the file as it was too
  await sleep(2300);
  fs.rmSync(junk);
  await run(['-batch', junk, 'CREATE TABLE back (x)'], { bin: 'sqlite3' });
  same([(await get('overview')).json.dbConnected, (await get('db/tables')).json.tables.map(t => t.name)], [true, ['back']], 'once it is back, so is Studio');
  same((await call('later', ['tea'])).ok, true, 'a job is taken');
  await until('the queue works too, without a restart', () => /\btea\b/.test(s.log));
  same((await get('queue')).json.stats.pending, 0, 'and has nothing more to do');
  // a listed table that can't be read
  same((await post('db/query', { sql: "CREATE VIRTUAL TABLE broken USING fts5(x, content='missing')", allowWrite: true })).status, 200, 'a table over one that isn\'t there');
  const r = await get('db/rows?table=broken');
  same([r.status, /missing/.test(r.json.error)], [500, true], 'its rows: 500, not 404 and not an empty list');
  const b = (await get('db/tables')).json.tables.find(t => t.name === 'broken');
  same([b.rows, /missing/.test(b.error)], [null, true], 'the list is there, and says it of that table');
  // the queue's table goes while the app runs: the log says why, once in 2 seconds, and the app goes on
  same((await post('db/query', { sql: 'DROP TABLE lyn_jobs', allowWrite: true })).status, 200, 'the queue\'s table is dropped');
  const lines = () => s.log.split('\n').filter(l => /queue: .*no such table: lyn_jobs/.test(l) && !l.includes('Failure('));
  await until('the log says it', () => lines().length >= 1);
  await sleep(1000);
  check(lines().length <= 2, 'not more often than that', lines());
  await until('and tries again', () => lines().length >= 2);
  const q = await get('queue'), w = await post('queue/work');
  same([(await ask('/')).status, q.status, q.json.stats.pending, w.status, /no such table: lyn_jobs/.test(w.json.error)], [200, 200, 0, 500, true], 'the pages are served; Studio has no jobs to show, and says why none can be run');
}, down);
const bare = app('activity-bare', { 'ui/pages/index.lyno': '[@route "GET", "/"]\nlet Index () = <p>x</p>\n' }, { name: 'bare' });
s = await serve(bare, PORT, { env: { LYN_ENV: '' } });
try {
  for (const a of ['db/query', 'migrations/run', 'migrations/rollback', 'queue/work', 'queue/retry', 'queue/forget']) { const r = await post(a); same([r.status, r.json.error], [400, 'Database is not connected'], `${a} without a database`); }
  same([(await get('db/rows?table=x')).status, (await get('db/tables')).json, (await get('overview')).json.dbDriver, (await get('schedules')).json.tasks, (await get('mail')).json.messages], [400, { connected: false, tables: [] }, null, [], []], 'nothing there, and nothing wrong');
  check(!fs.existsSync(path.join(bare, 'database')), 'looking didn\'t make one');
} finally { await s.stop(); }

// ---- another process holds the database: whoever waits for it holds up nobody else ----
await alone({ LYN_ENV: 'development' }, async () => {
  await call('push', ['a@example.com']);
  const other = spawn('sqlite3', ['-batch', path.join(dir, 'database/alone.sqlite')], { stdio: ['pipe', 'pipe', 'inherit'] });
  try {
    const locked = new Promise(r => other.stdout.once('data', r));
    other.stdin.write('BEGIN IMMEDIATE;\nSELECT 1;\n');
    await locked;
    const write = call('push', ['b@example.com']);
    await sleep(100);
    const t0 = Date.now();
    same((await ask('/_lyn/health')).text, 'ok', 'a page that needs no database');
    check(Date.now() - t0 < 1000, 'is answered at once', Date.now() - t0);
    other.stdin.write('COMMIT;\n');
    same((await write).ok, true, 'and the write goes on when the other is ready');
  } finally { other.kill(); }
});

// ---- a port somebody else is on, on every address ----
const everywhere = net.createServer().listen(PORT, '0.0.0.0');
await new Promise(r => everywhere.once('listening', r));
const taken = await run(['serve', bare, '--port', String(PORT)]);
everywhere.close();
same([taken.code !== 0, taken.out.includes(`Port ${PORT} is in use`)], [true, true], 'a port in use on every address is in use');

same([...unlike], [], 'every answer has the shape of the contract');
same(['live', 'live/send', 'schedules', 'schedules/run', 'mail', 'mail/message', 'mail/clear'].filter(a => !answered.has(a)), [], 'and every action was answered');
done('Activity, and a database that is down');
