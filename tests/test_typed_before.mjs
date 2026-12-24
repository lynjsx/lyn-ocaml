// What a visitor typed or chose in a served page before its scripts ran, in inputs inside a block: it stays when the
// server wrote the input for the state's value. The page is served by an app and used in jsdom (tests/pages/typed-before.js).
import { spawnSync } from 'node:child_process';
import crypto from 'node:crypto';
import fs from 'node:fs';
import path from 'node:path';
import { ROOT, app, ask, check, done, run, same, serve, freePort } from './lib.mjs';

/** Each input, in a block's own markup ({in}: keep) and in markup within that (deep) */
const FIELDS = `
        <input id="{in}-text" value={!text} onInput={fun e -> text := Event.value e} />
        <input id="{in}-search" type="search" value={!text} />
        <input id="{in}-email" type="email" value={!mail} />
        <input id="{in}-number" type="number" value={!num} onInput={fun e -> num := int_of_string (Event.value e)} />
        <input id="{in}-range" type="range" value={!num} />
        <input id="{in}-date" type="date" value={!day} />
        <input id="{in}-null" value={!none} />
        <input id="{in}-false" value={!no} />
        <input id="{in}-zero" value={!zero} />
        <input id="{in}-true" value={!yes} />
        <input id="{in}-free" type="range" />
        <input id="{in}-hidden" type="hidden" value={!text} />
        <input id="{in}-file" type="file" />
        <input id="{in}-on" type="checkbox" value={!text} checked={!yes} onChange={fun e -> yes := Event.checked e} />
        <input id="{in}-off" type="checkbox" value={!none} checked={!no} />
        <input id="{in}-left" type="checkbox" checked={!yes} />
        <input id="{in}-alone" type="radio" value={!none} checked={!yes} />
        <input id="{in}-a" type="radio" name="{in}" value="a" checked={!pick = "a"} />
        <input id="{in}-b" type="radio" name="{in}" value="b" checked={!pick = "b"} />
        <input id="{in}-c" type="radio" name="{in}" value="c" checked={!pick = "c"} />`;
const f = where => FIELDS.replaceAll('{in}', where);
const dir = app('typed-before', { 'ui/pages/index.lyno': `[@route "GET", "/"]
let Index () =
  let n = state 0 in
  let shown = state true in
  let text = state "saved" in
  let mail = state "saved@example.com" in
  let num = state 5 in
  let day = state "2026-01-02" in
  let none = state (None : string option) in
  let no = state false in
  let zero = state 0 in
  let yes = state true in
  let pick = state "a" in
  let rows = state [ 1; 2; 3 ] in
  <form>
    <p id="n">{!n}</p>
    <div>{if !shown then <section>{!n}${f('keep')}<input id="both-keep" type="radio" name="both" checked={!pick = "b"} /></section> else <></>}</div>
    <div>{if !shown then <section><b>x</b><i>{!n}</i>{if !n >= 0 then <u>${f('deep')}<input id="both-deep" type="radio" name="both" checked={!pick = "a"} /></u> else <></>}</section> else <></>}</div>
    <div>{if !shown then <section>{!n} of {!num} <input id="mixed" value={!text} /> {!zero} left, {!n} seen <input id="mixed-end" value={!text} /></section> else <></>}</div>
    <ul>{List.map (fun r -> <li key={r}><b>{!n}</b>{if r > 0 then <u><input id={"row-" ^ string_of_int r} type="radio" name="row" checked={r = !zero + 1} /></u> else <></>}</li>) !rows}</ul>
  </form>
` });
same((await run(['build', dir])).code, 0, 'the app is built');
const PORT = await freePort();
const s = await serve(dir, PORT, { bin: path.join(dir, 'dist/app'), args: [], env: { PORT: String(PORT), APP_KEY: '0123456789abcdef'.repeat(4), LYN_ENV: 'production', DATABASE: ':memory:' } });
let html;
try {
  html = (await ask(s, '/')).text;
  // its scripts in it, in the place of their addresses
  for (const [all, src] of [...html.matchAll(/<script src="([^"]*)"[^>]*><\/script>/g)]) {
    const script = await ask(s, src);
    same(script.status, 200, src.split('?')[0]);
    html = html.replace(all, () => `<script>${script.text.replaceAll('</script', '<\\/script')}</script>`);
  }
} finally { await s.stop(); }
check(html.includes('<input id="keep-text" value="saved"') && !/<script[^>]*\ssrc=/.test(html), 'the page as it is served, whole');
const file = path.join(dir, 'page.html');
fs.writeFileSync(file, html);
if (fs.existsSync(path.join(ROOT, 'tests/pages/node_modules/jsdom'))) {
  const r = spawnSync(process.execPath, [path.join(ROOT, 'tests/pages/typed-before.js'), file], { encoding: 'utf8', timeout: 120000 });
  const cases = r.stdout.split('\n').filter(l => /^(ok|FAIL) /.test(l));
  for (const l of cases) check(l.startsWith('ok '), l.split(':')[0], r.stdout);
  same([r.status, cases.length], [0, 8], 'every case ran');
} else check(!process.env.CI, 'CI has jsdom (npm ci --ignore-scripts in tests/pages)');

// The program has the runtime that is in runtime/, and runtime/dist is made of it (runtime/build.mjs does all three)
const read = f => fs.readFileSync(path.join(ROOT, f), 'utf8'), assets = read('lib/runtime_assets.ml');
for (const [name, hash] of Object.entries(JSON.parse(read('runtime/dist/manifest.json')).sources)) {
  same([crypto.createHash('sha256').update(read(`runtime/${name}`)).digest('hex'), assets.includes(`("${name}", {lynasset|${read(`runtime/dist/${name}`)}|lynasset})`)], [hash, true], `runtime/${name}, its short form and the program's`);
}
done('typed before');
