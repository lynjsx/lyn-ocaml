// Breakpoints in handlers: the source maps that `lyno serve` sends, the files that `lyno new` writes for VS Code, and
// `lyno serve --reuse`. Maps are read here, not tried in a debugger. node tests/test_debugging.mjs
import fs from 'node:fs';
import path from 'node:path';
import vm from 'node:vm';
import { pathToFileURL } from 'node:url';
import { ROOT, TMP, app, ask, check, done, run, same, serve, sleep } from './lib.mjs';

const helper = `let secret = "SERVER ONLY"
let twice n =
  let m = n * 2 in
  if m > 100 then 100
  else m
`;
const page = `let hidden () = "NOT SENT"

[@server] [@public]
let save n = Printf.sprintf "SERVER ONLY %d" n

let Other ~(start : int) () =
  let n = state start in
  <i onClick={fun _ ->
    n := 2}>{n}</i>

[@route "GET", "/"]
let Home () =
  let count = state 0 in
  let said = state "" in
  let level = state "low" in
  if !count > 2 then level := "high";
  let add n =
    count := !count + n;
    if !count > 4 then
      count := 0
    else if !count = 3 then (
      said := "three";
      said := !said ^ "!"
    )
  in
  let ask () =
    try
      said := save !count
    with Refused why ->
      said := why
  in
  <main title={hidden ()}>
    <button id="a" onClick={fun _ -> add 1}>{count}</button>
    <button id="b" onClick={fun _ ->
      let next = Helper.twice !count in
      match next with
      | 0 ->
        said := "none"
      | k ->
        for i = 1 to k do
          count := i
        done}>{level}</button>
    <button id="c" onClick={ask}>{said}</button>
    <Other start={1} />
    {if !count > 2 then <Other start={3} />}
  </main>
`;
const dir = app('debug me', { 'helper.ml': helper, 'ui/pages/index.lyno': page });

// ---- a map, read: for each line of the code its line in the source, 0 for none ----
const B64 = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/';
function vlq(s) {
  const out = [];
  for (let i = 0, v = 0, shift = 0; i < s.length; i++) { const d = B64.indexOf(s[i]); v += (d & 31) << shift; if (d & 32) shift += 5; else { out.push(v & 1 ? -(v >> 1) : v >> 1); v = shift = 0; } }
  return out;
}
function decode(script) {
  const map = JSON.parse(Buffer.from(script.match(/sourceMappingURL=data:application\/json;charset=utf-8;base64,(\S+)/)[1], 'base64'));
  let at = 1;
  const places = map.mappings.split(';').map(s => { const v = vlq(s); if (v.length < 4) return 0; same([v[0], v[1], v[3]], [0, 0, 0], 'a place is a line'); return at += v[2]; });
  return { map, lines: script.split('\n').map((code, i) => [places[i] || 0, code]) };
}
const scripts = html => [...html.matchAll(/<script data-lyn-components[^>]*>([^]*?)<\/script>/g)].map(m => m[1]);
const html = { Accept: 'text/html' };

const s = await serve(dir, 8788);
const sent = scripts((await ask(s, '/', { headers: html })).text);
const named = Object.fromEntries(sent.map(x => [x.match(/\/\/# sourceURL=(\S+)\n/)?.[1], x]));
same(Object.keys(named).sort(), ['lyn:///Helper.twice.js', 'lyn:///Ui.Pages.Index.Home.page.js', 'lyn:///Ui.Pages.Index.Other.js', 'lyn:///Ui.Pages.Index.Other.page.js'], 'each component and function is a script of its own');
const home = decode(named['lyn:///Ui.Pages.Index.Home.page.js']), twice = decode(named['lyn:///Helper.twice.js']);
const text = page.split('\n'), line = what => text.findIndex(l => l.trim() === what) + 1;
for (const [what, code] of [['count := !count + n;', 's.count='], ['count := 0', 's.count=0'], ['said := "three";', 's.said="three"'], ['said := !said ^ "!"', 's.said='], ['said := save !count', 'L.ask("Ui.Pages.Index.save"'], ['said := why', 's.said='],
  ['let next = Helper.twice !count in', 'F["Helper.twice"]'], ['match next with', 'const x'], ['said := "none"', 's.said="none"'], ['for i = 1 to k do', 'for('], ['count := i', 's.count=']])
  check(home.lines.some(([n, c]) => n === line(what) && c.includes(code)), `${what}: its code says line ${line(what)}`, home.lines.filter(([n]) => n === line(what)));
check(home.lines.some(([n, c]) => n === text.findIndex(l => l.includes('onClick={ask}')) + 1 && c.includes('f_ask')), 'a handler that is only a name');
same([2, 3, 4, 5].map(n => twice.lines.some(([m]) => m === n)), [false, true, true, true], 'a function of another file');
for (const [name, script] of Object.entries(named)) {
  const { map, lines } = decode(script);
  same(lines.filter(([n, c]) => n && /__lyn|\bC\[|F\["[^"]*"\]=|const [dfm]_\w+=(?:async)?(?:\(s,p|L\.lazy)|render|texts:|blocks:/.test(c)), [], `${name}: no handler shares a line with code that runs while the page loads`);
  same(map.sources, [pathToFileURL(path.join(fs.realpathSync(dir), name.includes('Helper') ? 'helper.ml' : 'ui/pages/index.lyno')).href], `${name}: the file`);
  const whole = (name.includes('Helper') ? helper : page).split('\n');
  same(map.sourcesContent[0].split('\n').filter((l, i) => l !== '' && l !== whole[i]), [], `${name}: its text, at its lines`);
  check(lines.every(([n]) => !n || map.sourcesContent[0].split('\n')[n - 1] === whole[n - 1]), `${name}: every line that a place is on`);
  check(!/SERVER ONLY|NOT SENT|let save|let hidden/.test(Buffer.from(JSON.stringify(map)).toString()), `${name}: nothing of what only the server does`);
}
check(home.lines.some(([, c]) => c.includes('(s.count>2)')), 'state that the body computes is in it');

// ---- it runs: the scripts as they are sent ----
const parts = {};
const L = { eq: (a, b) => a === b, compare: (a, b) => a < b ? -1 : a > b ? 1 : 0, ask: async (f, [n]) => `${f} ${n}`, exn: x => x };
const world = { __lyn: { guard: (n, f) => f(), register: (n, p) => { parts[n] = p; } }, __pe: { ml: { L, F: {}, K: {}, C: {}, $: (p, n) => p[n] } } };
vm.createContext(world);
const order = sent.slice().sort((a, b) => b.includes('F["Helper.twice"]=') - a.includes('F["Helper.twice"]='));
for (const x of order) vm.runInContext(x, world);
const state = { count: 0, said: '' }, click = parts['Ui.Pages.Index.Home'].events.map(e => e.fn), seen = [];
for (let i = 0; i < 5; i++) { click[0](state, {}, {}); seen.push(state.count + state.said); }
same(seen, ['1', '2', '3three!', '4three!', '0three!'], 'the code with lines of its own does the same');
click[1](state, {}, {}); same(state.said, 'none', 'a match'); state.count = 3; click[1](state, {}, {}); same(state.count, 6, 'a loop');
await click[2](state, {}, {}); same(state.said, 'Ui.Pages.Index.save 6', 'a call of the server');

// ---- serve --reuse ----
const hmr = await ask(s, '/_lyn/hmr'), id = hmr.headers['x-lyn-project'];
check(/^[0-9a-f]{16}$/.test(id), 'the address for reloading says which project it is, as a hash', id);
same((await ask(s, '/')).headers['x-lyn-project'], undefined, 'and nothing else does');
const again = (d, ...more) => run(['serve', d, '--port', '8788', ...more]);
const fresh = path.join(TMP, 'debug-new');
fs.rmSync(fresh, { recursive: true, force: true });
same((await run(['new', fresh])).code, 0, 'lyno new');
const [mine, other, plain] = await Promise.all([again(dir, '--reuse'), again(fresh, '--reuse'), again(dir)]);
same([mine.code, mine.out], [0, 'Already running on http://127.0.0.1:8788\n'], '--reuse: the same project');
check(other.code !== 0 && /Port 8788 is in use by another server/.test(other.out) && !/Listening|running/.test(other.out), '--reuse: another project', other.out);
check(plain.code !== 0 && /Port 8788 is in use/.test(plain.out) && !/Listening/.test(plain.out), 'without --reuse the port is taken', plain.out);
fs.writeFileSync(path.join(dir, 'helper.ml'), 'let twice n = n + "a"\n');
for (let i = 0; i < 400 && (await ask(s, '/', { headers: html })).status !== 500; i++) await sleep(50);
same([(await ask(s, '/', { headers: html })).status, (await again(dir, '--reuse')).code], [500, 0], '--reuse: also while the app has a mistake');
fs.writeFileSync(path.join(dir, 'helper.ml'), helper);
await s.stop();

// ---- what `lyno new` writes ----
const read = f => JSON.parse(fs.readFileSync(path.join(fresh, '.vscode', f), 'utf8'));
const launch = read('launch.json'), tasks = read('tasks.json');
same(launch.configurations.map(c => [c.name, c.type, c.url, c.skipFiles]), [['Lyn: browser only', 'chrome', 'http://127.0.0.1:8000', ['**/_lyn/**']]], 'launch.json');
same(launch.configurations.map(c => c.preLaunchTask).filter(t => !tasks.tasks.some(x => x.label === t)), [], 'its tasks are in tasks.json');
same(read('settings.json'), { 'debug.allowBreakpointsEverywhere': true }, 'settings.json');
const task = tasks.tasks[0], ready = new RegExp(task.problemMatcher.background.endsPattern, 'm'), never = new RegExp(task.problemMatcher.background.beginsPattern, 'm');
same([task.command, task.isBackground], ['lyno serve --reuse', true], 'the task');
const free = await serve(fresh, 8789, { args: [...task.command.split(' ').slice(1), '--port', '8789'], cwd: fresh, env: { DATABASE: ':memory:' } });
check(ready.test(free.log) && !never.test(free.log), '--reuse: a free port, and the task sees that the server runs', free.log);
await free.stop();
check(ready.test(mine.out) && !ready.test(other.out) && !ready.test(plain.out), 'and that it ran already, but not that it failed');
const docs = fs.readFileSync(path.join(ROOT, 'docs/editors.md'), 'utf8');
for (const f of ['launch.json', 'tasks.json']) check(docs.includes(fs.readFileSync(path.join(fresh, '.vscode', f), 'utf8')), `docs/editors.md has the same ${f}`);

// ---- a program for visitors ----
same((await run(['build', dir])).code, 0, 'lyno build');
const program = fs.readFileSync(path.join(dir, 'dist/app'));
for (const x of ['sourceMappingURL=data', 'sourceURL=lyn', dir]) check(!program.includes(x), `nothing of it is in the program: ${x.slice(0, 20)}`);
const env = { LYN_ENV: 'production', APP_KEY: '1a2b3c4d5e6f7a8b'.repeat(4), HOSTS: 'shop.example', LYN_DEBUG: path.join(dir, '.lyn-cache/debug.json') };
const d = await serve(dir, 8790, { bin: path.join(dir, 'dist/app'), args: ['--port', '8790'], cwd: dir, env });
const live = (await ask(d, '/', { headers: { ...html, Host: 'shop.example' } })).text;
check(!/sourceMappingURL|sourceURL|[\u0001\u0002]/.test(live), 'its pages have no map');
same(scripts(live).length, 1, 'and one script');
const joined = sent.map(x => x.replace(/\n\/\/# source[^]*/, '').replace(/\n/g, '')).join('');
same(scripts(live)[0].replace(/\n/g, ''), joined, 'with the same code, apart from its lines');
same((await ask(d, '/_lyn/hmr', { headers: { Host: 'shop.example' } })).headers['x-lyn-project'], undefined, 'and it doesn\'t say which project it is');
await d.stop();
done('debugging');
