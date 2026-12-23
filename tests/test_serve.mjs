// lyno serve follows changes, shows mistakes and comes back; lyno build makes a program that runs by itself.
import { app, serve, run, ask, rpc, chrome, check, same, done, sleep, ROOT, TMP, freePort } from './lib.mjs';
import fs from 'node:fs';
import net from 'node:net';
import path from 'node:path';

const page = (word, extra = '') => `${extra}[@server] [@public]
let greet name = Words.hello ^ " " ^ name

[@route "GET", "/"]
let Index () =
  let said = state "" in
  let n = state 0 in
  <main><h1>${word}</h1><button onClick={fun _ -> incr n; said := greet "you"}>go</button><p>{said}</p><i>{n}</i></main>
`;
const files = { 'words.ml': 'let hello = "Hello"\n', 'ui/index.lyno': page('One'), 'public/app.css': 'h1 { color: red }\n' };
const dir = app('serving', files, { styles: ['/app.css'] });
const write = (f, t) => fs.writeFileSync(path.join(dir, f), t);
const s = await serve(dir, await freePort());
const c = await chrome(await freePort());
const p = c && await c.page();
const html = async () => (await ask(s, '/', { headers: { Accept: 'text/html' } })).text;
// while the program is put together again, a connection can be cut: that is a no, and it asks again
const until = async (f, what) => { for (let i = 0; i < 300; i++) { if (await f().catch(() => false)) return check(true, what); await sleep(50); } check(false, what, s.log.slice(-600)); };
if (p) {
  await p.go(`${s.base}/`);
  await p.js(`document.querySelector('button').click()`);
  await p.until(`document.querySelector('p').textContent === 'Hello you'`);
}
write('ui/index.lyno', page('Two'));
await until(async () => (await html()).includes('<h1>Two</h1>'), 'a change is built and served');
if (p) {
  await p.until(`document.querySelector('h1').textContent === 'Two'`, 'the open page follows the change');
  same(await p.js(`document.querySelector('i').textContent`), '1', 'and keeps its state');
}
write('words.ml', 'let hello = 12\n');
await until(async () => /ui\/index\.lyno:2: .*int.*string/.test(await html()), 'a mistake is shown, at the file and line where it is');
same((await ask(s, '/')).status, 500, 'with status 500');
if (p) await p.until(`document.body.textContent.includes('ui/index.lyno:2')`, 'in the open page too');
write('words.ml', 'let hello = "Hi"\n');
await until(async () => (await html()).includes('<h1>Two</h1>'), 'and gone when it is repaired');
same((await rpc(s, 'Ui.Index.greet', ['x'])).json, { ok: true, result: 'Hi x' }, 'the server runs the new function');
if (p) {
  await p.until(`document.querySelector('h1')?.textContent === 'Two'`, 'the open page comes back');
  await p.js(`document.querySelector('button').click()`);
  await p.until(`document.querySelector('p').textContent === 'Hi you'`, 'and works');
}
write('ui/second.lyno', '[@route "GET", "/second"]\nlet Second () = <p>new file</p>\n');
await until(async () => (await ask(s, '/second')).text.includes('new file'), 'a new file is a new page');
// a mistake in an attribute: Studio's data says where, and leaves out what it is on
write('ui/second.lyno', '[@role] [@server]\nlet nope () = 1\n');
const studioData = () => JSON.parse(fs.readFileSync(path.join(dir, '.lyn-cache/studio.json'), 'utf8'));
await until(async () => studioData().problems.some(p => p.file === 'ui/second.lyno' && p.message.includes('takes one name in quotes')), 'Studio\'s data has the mistake, where it is');
check(!studioData().serverFunctions.some(f => /nope$/.test(f.function)), 'and not the function it is on');
write('ui/second.lyno', 'let () = failwith "not today"\n');
await until(async () => /The app stopped[\s\S]*not today/.test(await html()), 'an app that stops at its start says why');
fs.rmSync(path.join(dir, 'ui/second.lyno'));
await until(async () => (await html()).includes('<h1>Two</h1>'), 'and runs again');
write('public/app.css', 'h1 { color: blue }\n');
await until(async () => (await ask(s, '/app.css')).text.includes('blue'), 'a style is changed without a build');
if (p) await p.until(`getComputedStyle(document.querySelector('h1')).color === 'rgb(0, 0, 255)'`, 'the open page takes it');
const pid = s.process.pid;
await s.stop();
await sleep(300);
let left = true; try { await ask(s, '/'); } catch { left = false; }
check(!left, 'nothing is left running after it stops', String(pid));

// ---- build ----
const b = await run(['build', dir], { env: { LYN_ENV: 'production' } });
same([b.code, fs.existsSync(path.join(dir, 'dist/app')), fs.existsSync(path.join(dir, 'dist/public/app.css'))], [0, true, true], 'build makes a program and its files');
const away = path.join(TMP, 'deployed');
fs.rmSync(away, { recursive: true, force: true });
fs.cpSync(path.join(dir, 'dist'), away, { recursive: true });
const env = { LYN_ENV: 'production', APP_KEY: '0123456789abcdef'.repeat(4).replace(/0/g, 'z'), HOSTS: 'shop.example' };
const PORT = await freePort();
const d = await serve(away, PORT, { bin: path.join(away, 'app'), args: ['--port', String(PORT)], cwd: away, env });
const own = { Host: 'shop.example', Accept: 'text/html' };
const home = await ask(d, '/', { headers: own });
check(home.status === 200 && home.text.includes('<h1>Two</h1>'), 'the program runs in another folder, without the sources', home.text.slice(0, 300));
check(!home.text.includes('lyn-hmr') && !home.text.includes('/hmr.js'), 'without what is for development');
same((await ask(d, '/app.css', { headers: own })).text.trim(), 'h1 { color: blue }', 'with its public files');
const program = fs.readFileSync(path.join(away, 'app'));
same([dir, fs.realpathSync(dir), ROOT, fs.realpathSync(ROOT)].filter(d => program.includes(d)), [], 'the program has no path of this computer in it: not the app\'s, not the one of Lyn\'s sources');
await d.stop();
const weak = await run(['--port', String(PORT)], { bin: path.join(away, 'app'), cwd: away, env: { LYN_ENV: 'production', HOSTS: 'x.example' } });
check(weak.code !== 0 && /APP_KEY/.test(weak.out), 'it doesn\'t start in production without an APP_KEY', weak.out);
// The page for what isn't found is inside the layout: a change below the layout builds it anew too
const inner = app('inner', { 'shop.ml': 'let name = "A"\n', 'ui/layout.lyno': 'let Layout ~children () = <div>{Shop.name}{children}</div>\n', 'ui/a_page.lyno': '[@route "GET", "/"]\nlet Page_ () = <p>One</p>\n', 'ui/not_found.lyno': 'let NotFound () = <p>None</p>\n' });
same((await run(['build', inner])).code, 0, 'a small app');
fs.writeFileSync(path.join(inner, 'shop.ml'), 'type t = A | B\nlet more = [ A; B ]\nlet name = "B"\n');
const again = await run(['build', inner]);
same(again.code, 0, `a change below the layout: ${again.out}`);

// ---- a port that nothing names ----
{
  const bare = app('no-port', { 'ui/a.lyno': '[@route "GET", "/"]\nlet A () = <p>1</p>\n' }), named = app('port', { 'ui/a.lyno': '[@route "GET", "/"]\nlet A () = <p>1</p>\n' }, { port: 8000 });
  for (const d of [bare, named]) same((await run(['build', d])).code, 0, `${path.basename(d)}: built`);
  // (an address that no computer has: it ends before it listens)
  const nowhere = { HOST: '203.0.113.7', PORT: undefined, LYN_ENV: '', APP_KEY: env.APP_KEY };
  const said = async (d, more = {}, args = []) => {
    const built = await run(args, { bin: path.join(d, 'dist/app'), cwd: d, env: { ...nowhere, ...more } }), served = await run(['serve', d, ...args], { env: { ...nowhere, ...more } });
    return [built, served].map(r => /^lyno: lyn\.json names no "port", so it is 8080 \(it was 8000 before\)/m.test(r.out));
  };
  same([await said(bare), await said(named), await said(bare, { PORT: '8000' }), await said(bare, {}, ['--port', '8000'])], [[true, true], [false, false], [false, false], [false, false]], 'that it is 8080 now is said when neither lyn.json, PORT nor --port names one');
  // a server that is full: who comes too late reads that, also when their request is long
  const port = await freePort();
  const full = await serve(bare, port, { bin: path.join(bare, 'dist/app'), args: ['--port', String(port)], cwd: bare, env: { LYN_ENV: 'development', MAX_CONNECTIONS: '2' } });
  const idle = [net.connect(port, '127.0.0.1'), net.connect(port, '127.0.0.1')];
  await sleep(300);
  const late = () => new Promise(end => {
    let text = '';
    const c = net.connect(port, '127.0.0.1');
    c.on('data', d => text += d).on('error', () => {}).on('close', () => end(text));
    c.write('POST / HTTP/1.1\r\nHost: localhost\r\nContent-Length: 3000000\r\n\r\n' + 'x'.repeat(3000000));
  });
  const told = await Promise.all(Array.from({ length: 8 }, late));
  same(told.map(t => [t.split(' ')[1], /Retry-After: 2/i.test(t), t.endsWith('try again in a moment')]), Array(8).fill(['503', true, true]), 'one visitor too many reads so, whole');
  // more at once than it waits for: each is told, also those that say nothing and don't leave
  const silent = await Promise.all(Array.from({ length: 48 }, () => new Promise(end => {
    let text = '';
    net.connect({ port, host: '127.0.0.1', allowHalfOpen: true }).on('data', d => text += d).on('error', () => {}).on('end', function () { this.end(); end(text); });
  })));
  same(silent.filter(t => !/^HTTP\/1\.1 503 /.test(t) || !t.endsWith('try again in a moment')), [], 'and so do 48 at once');
  for (const c of idle) c.destroy();
  await sleep(300);
  same((await ask(full, '/')).status, 200, 'and there is room again');
  await full.stop();
  check(/--port 8080/.test((await run(['help'])).out), 'lyno help names it');
  for (const [args, why] of [[['--port', 'eighty'], /not a port: eighty/], [['--port', '65536'], /not a port: 65536/], [['--prot', '80'], /--prot isn't understood\. There are --port 8080 and --host 127\.0\.0\.1/]]) {
    const r = await run(args, { bin: path.join(bare, 'dist/app'), cwd: bare, env: { LYN_ENV: 'development' } });
    check(r.code !== 0 && why.test(r.out), `the program doesn't start with ${args.join(' ')}`, r);
  }
}

// ---- what is gone from the app is gone from what is built ----
{
  const gone = app('gone', { 'ui/a.lyno': '[@route "GET", "/"]\nlet A () = <p>{Lib.Helper.word}</p>\n', 'lib/helper.ml': 'let word = "x"\n', 'public/a.css': 'a {}', 'public/deep/b.css': 'b {}', 'database/migrations/001_a.sql': 'CREATE TABLE a (n);', 'database/migrations/002_wrong.sql': 'CREATE TABLE b (n);' });
  const has = f => fs.existsSync(path.join(gone, 'dist', f));
  same((await run(['build', gone])).code, 0, 'an app with a module, files and migrations');
  for (const f of ['public/deep/b.css', 'database/migrations/002_wrong.sql', 'public/a.css']) fs.rmSync(path.join(gone, f));
  fs.writeFileSync(path.join(gone, 'public/c.css'), 'c {}');
  fs.writeFileSync(path.join(gone, 'dist/public/upload.txt'), 'the running app made this');
  fs.writeFileSync(path.join(gone, 'dist/database/app.sqlite'), '');
  const r = await run(['build', gone]);
  same(['public/a.css', 'public/deep/b.css', 'public/c.css', 'database/migrations/001_a.sql', 'database/migrations/002_wrong.sql'].map(has), [false, false, true, true, false], 'the next build takes them out of dist/ too');
  same([has('public/upload.txt'), has('database/app.sqlite'), r.out.split('\n').filter(l => l.startsWith('lyno: dist/'))], [true, true, ["lyno: dist/public/upload.txt isn't in the app's folder: remove it, unless the running app made it"]], 'a file that no build put there stays, and is said');
  fs.rmSync(path.join(gone, 'lib/helper.ml'));
  const c2 = await run(['check', gone]);
  check(c2.code === 1 && /ui\/a\.lyno:2: Unbound module Lib/.test(c2.out), 'a module that is gone is missed where it is used', c2.out);
  fs.writeFileSync(path.join(gone, 'ui/a.lyno'), '[@route "GET", "/"]\nlet A () = <p>{Database.Queries.word}</p>\n');
  fs.writeFileSync(path.join(gone, 'database/queries.ml'), 'let word = "x"\n');
  const c3 = await run(['check', gone]);
  check(/ui\/a\.lyno:2: Unbound module Database: the folder database\/ isn't for the app's code, so its files aren't read\. Put them in another one/.test(c3.out), 'code in a folder that is for something else: why it isn\'t found', c3.out);
}

if (c) { same(p.errors.filter(e => !/500|Failed to load|WebSocket|fetch/i.test(e)), [], 'no errors in the browser'); await c.close(); }
done('serve and build');
