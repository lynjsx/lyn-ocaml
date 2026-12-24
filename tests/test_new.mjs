// lyno new, and the app it makes: checked, tested, built, and used in a browser; and a schedule that comes due
import fs from 'node:fs';
import path from 'node:path';
import { TMP, app, ask, check, chrome, done, run, rpc, same, serve, sleep, freePort } from './lib.mjs';

const dir = path.join(TMP, 'new-app');
fs.rmSync(dir, { recursive: true, force: true });
same((await run(['new', dir])).code, 0, 'lyno new');
check(/is there already/.test((await run(['new', dir])).out), 'not over another folder');
check(/letters/.test((await run(['new', path.join(TMP, 'a b')])).out), 'a name');
same((await run(['check', dir])).out.trim(), 'No mistakes', 'lyno check');
check(/2 passed, 0 failed/.test((await run(['test', dir])).out), 'lyno test');
same((await run(['build', dir])).code, 0, 'lyno build');
check(/^[0-9a-f]{64}$/.test((await run(['key'])).out.trim()), 'lyno key');
const version = JSON.parse(fs.readFileSync(new URL('../package.json', import.meta.url), 'utf8')).version;
check((await run(['version'])).out.trim() === version && /lyno new/.test((await run([])).out), 'lyno version, and help');
check((await run(['nonsense'])).code === 2, 'a command that is not there');

// A job every minute: due at the next full minute at most
const ticks = app('ticks', {
  'ticks.lyno': `let file = "data/ticks.txt"\n[@schedule "* * * * *"]\nlet tick () = let oc = open_out_gen [ Open_append; Open_creat ] 0o600 file in Printf.fprintf oc "%d\\n" (int_of_float (Unix.gettimeofday ()) / 60); close_out oc\n`,
  'ui/pages/index.lyno': `[@route "GET", "/"]\nlet Index () = <p>ticks</p>\n`,
  'data/.keep': '',
});
const s = await serve(dir, await freePort(), { env: { DATABASE: ':memory:' } });
const clock = await serve(ticks, await freePort(), { env: { DATABASE: ':memory:' }, cwd: ticks });
const c = await chrome(await freePort());
if (c) {
  const p = await c.page();
  await p.go(s.base + '/');
  await p.type('input', 'Milk & <honey>');
  await p.click('Add');
  await p.until(`document.querySelector('li')?.textContent === 'Milk & <honey>'`, 'a note');
  await p.click('Add');
  await p.until(`document.querySelector('.error')?.textContent === 'Write something first'`, 'and an empty one');
  same(p.errors.filter(e => !/422/.test(e)), [], 'no errors in the browser');
  await c.close();
} else same((await rpc(s, 'Ui.Pages.Index.add_note', ['Milk'])).status, 200, 'a note');
same((await ask(s, '/app.css')).status, 200, 'its style');
await s.stop();
const file = path.join(ticks, 'data/ticks.txt');
for (let i = 0; i < 660 && !fs.existsSync(file); i++) await sleep(100);
const minutes = fs.existsSync(file) ? fs.readFileSync(file, 'utf8').trim().split('\n') : [];
check(minutes.length > 0 && new Set(minutes).size === minutes.length, 'a schedule runs when its minute comes, once', minutes.join(' '));
await clock.stop();
done('new');
