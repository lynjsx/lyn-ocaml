// Source files end in .lyno or .lml: both are read, side by side, and "extension" in lyn.json says which one the
// generators write. Pages, layouts, endpoints, server functions and components across the two, a component in two files,
// the setting, lyno new --ext, Studio's generators, a rename while lyno serve runs, and the editor.
// node tests/test_extensions.mjs
import { spawn } from 'node:child_process';
import fs from 'node:fs';
import path from 'node:path';
import { pathToFileURL } from 'node:url';
import { LYNO, TMP, app, ask, check, done, freePort, rpc, run, running, same, serve, sleep } from './lib.mjs';

const both = {
  'ui/pages/layout.lml': 'let Layout ~children () = <main id="own">{children}</main>\n',
  'ui/pages/index.lyno': '[@route "GET", "/"]\nlet Index () = <Fresh text="from lyno" />\n',
  'ui/pages/post.lml': '[@route "GET", "/post/:slug"]\nlet Post ~slug () = <Old text={slug} />\n\n[@route "GET", "/fails"]\nlet Fails () =\n  let n = List.length [ 1 ] in\n  <p>{string_of_int (n + List.hd (List.filter (fun x -> x > n) [ 1 ]))}</p>\n',
  'ui/pages/not_found.lml': 'let NotFound () = <p>nothing here</p>\n',
  'ui/api.lml': '[@endpoint "GET", "/api/price"] [@public]\nlet price () = Response.text (string_of_int (Prices.tea + 1))\n',
  'ui/components/fresh.lml': '[@server] [@public]\nlet twice (n : int) = n * 2\n\nlet Fresh ~(text : string) () =\n  let n = state 1 in\n  <b onClick={fun _ -> n := twice !n}>Fresh: {text} {n}</b>\n',
  'ui/components/old.lyno': 'let Old ~(text : string) () = let n = state 0 in <b onClick={fun _ -> n := Fresh.twice !n}>Old: {text} {n}</b>\n',
  // (none of these is a source)
  'ui/components/notes.lml.txt': 'not a source', 'ui/components/old.lml~': 'let', 'ui/components/loud.LML': 'let', 'ui/components/.lml': 'let',
  'prices.ml': 'let tea = 4\n',
};
const dir = app('extensions', both);
const at = (d, f) => path.join(d, f), read = f => fs.readFileSync(f, 'utf8');
same((await run(['check', dir])).out.trim(), 'No mistakes', 'an app of both');
let s = await serve(dir, await freePort());
const until = async (f, what) => { for (let i = 0; i < 1200; i++) { if (await f().catch(() => false)) return check(true, what); await sleep(50); } check(false, what, s.log.slice(-800)); };
const text = async url => (await ask(s, url, { headers: { Accept: 'text/html' } })).text;
const plain = async url => (await text(url)).replace(/<!--.*?-->/g, '');
const studio = async (what, body) => { const r = await ask(s, `/_lyn/studio/api/${what}`, { method: body ? 'POST' : 'GET', headers: { 'X-Lyn-Studio': '1', 'Content-Type': 'application/json' }, body: body && JSON.stringify(body) }); return { status: r.status, ...r.json }; };
try {
  const home = await plain('/');
  check(home.includes('<main id="own">') && home.includes('Fresh: from lyno'), 'a .lyno page, with a layout and a component of .lml files', home);
  check((await plain('/post/hello')).includes('Old: hello'), 'a .lml page with a component of a .lyno file');
  const lost = await ask(s, '/nothing', { headers: { Accept: 'text/html' } });
  same([lost.status, lost.text.includes('nothing here')], [404, true], 'the 404 page of a .lml file');
  same([(await ask(s, '/api/price')).text, (await rpc(s, 'Ui.Components.Fresh.twice', [4])).json], ['5', { ok: true, result: 8 }], 'an endpoint and a server function');
  check(/ui\/pages\/post\.lml(?:&quot;|"), line 7/.test(await text('/fails')), 'an error names the .lml file and its line', await text('/fails'));
  const o = await studio('overview'), files = await studio('ui/catalog');
  same([o.framework?.fileExt, files.files?.filter(f => /old|fresh|notes/.test(f))], ['.lyno', ['ui/components/fresh.lml', 'ui/components/old.lyno']], 'Studio has both, and the default extension');
  const out = await studio('ui/export', { file: 'ui/components/fresh.lml' });
  same([out.status, out.bundle?.name], [200, 'Fresh'], 'Studio exports a .lml component', out);
  same([(await studio('ui/export', { file: 'prices.ml' })).status, (await studio('ui/export', { file: 'ui/components/notes.lml.txt' })).status], [404, 404], 'and nothing else');

  // ---- a change, and a rename, while lyno serve runs ----
  fs.writeFileSync(at(dir, 'ui/components/fresh.lml'), both['ui/components/fresh.lml'].replace('Fresh:', 'Fresher:'));
  await until(async () => (await plain('/')).includes('Fresher: from lyno'), 'a save of a .lml file is seen');
  fs.renameSync(at(dir, 'ui/components/old.lyno'), at(dir, 'ui/components/old.lml'));
  fs.renameSync(at(dir, 'ui/pages/index.lyno'), at(dir, 'ui/pages/index.lml'));
  await until(async () => { const f = (await studio('ui/catalog')).files; return f.includes('ui/components/old.lml') && !f.includes('ui/components/old.lyno'); }, 'a rename is seen');
  check((await plain('/post/hi')).includes('Old: hi') && (await plain('/')).includes('Fresher: from lyno'), 'it changes no address');
  same(fs.readdirSync(at(dir, '.lyn-cache/build')).filter(f => /lyno|lml/.test(f)), [], 'what is compiled has no second name');

  // ---- a component in two files ----
  fs.writeFileSync(at(dir, 'ui/components/old.lyno'), both['ui/components/old.lyno']);
  const twice = (await run(['check', dir])).out;
  check(/ui\/components\/old\.lyno:1: ui\/components\/old\.lml is the module Ui\.Components\.Old too/.test(twice), 'the same name in both is a mistake that names both files', twice);
  fs.rmSync(at(dir, 'ui/components/old.lyno'));
} finally { await s.stop(); }

// ---- what is wrong in a .lml file, and what belongs in one ----
const bad = app('extensions-bad', { 'ui/pages/index.lml': '[@route "GET", "/"]\nlet Index () =\n  <p>{Shop.nme}</p>\n', 'shop.ml': 'let name = 1\n' });
check(/^ui\/pages\/index\.lml:3: Unbound value Shop\.nme/m.test((await run(['check', bad])).out), 'a mistake is told with its file and line');
fs.writeFileSync(at(bad, 'shop.ml'), 'let name = 1\n[@server] [@public]\nlet nme = 1\n');
check(/shop\.ml:2: \[@server\] belongs in a \.lyno or \.lml file/.test((await run(['check', bad])).out), 'an .ml file is none of them');
check(/There are no \.lyno or \.lml files here yet/.test((await run(['check', app('extensions-none', { 'readme.txt': 'x' })])).out), 'an app without any');

// ---- the setting ----
for (const [extension, says] of [['lyno', false], ['lml', false], ['ml', true], ['.lml', true], ['LML', true], ['', true], [7, true], [['lml'], true], [null, true]]) {
  const { out } = await run(['check', app('extensions-set', { 'ui/pages/index.lml': '[@route "GET", "/"]\nlet Index () = <p>x</p>\n' }, { extension })]);
  same([out.includes('`extension` is "lyno" or "lml"'), out.trim() === 'No mistakes'], [says, !says], `"extension": ${JSON.stringify(extension)}`);
}

// ---- lyno new ----
const fresh = at(TMP, 'extensions-new');
fs.rmSync(fresh, { recursive: true, force: true });
for (const [wrong, ...more] of [['ml'], ['.lml'], [''], ['../x'], ['LML']]) {
  const r = await run(['new', fresh, `--ext=${wrong}`, ...more]);
  same([r.code, r.out.includes(`Unknown extension '${wrong}': Lyn's source files end in .lyno or .lml`), fs.existsSync(fresh)], [2, true, false], `--ext=${wrong} is refused before anything is written`);
}
for (const args of [['new'], ['new', '--ext'], ['new', fresh, 'more']]) same([/[Uu]sage: lyno new <dir> .*\[--ext=lyno\|lml\]/.test((await run(args)).out), fs.existsSync(fresh)], [true, false], `lyno ${args.length > 1 ? 'new, wrongly' : 'new'}`);
same((await run(['new', '--ext=lml', fresh])).code, 0, 'lyno new --ext=lml');
const sources = d => fs.readdirSync(d, { recursive: true }).map(String).filter(f => /\.(lyno|lml)$/.test(f) && !f.startsWith('.lyn-cache')).sort();
same(sources(fresh), ['ui/account.lml', 'ui/components/note_count.lml', 'ui/components/notes.lml', ...['dashboard', 'index', 'layout', 'login', 'not_found', 'register'].map(p => `ui/pages/${p}.lml`)], 'its files end in .lml');
const keys = Object.keys(JSON.parse(read(at(fresh, 'lyn.json'))));
same([JSON.parse(read(at(fresh, 'lyn.json'))).extension, keys.indexOf('extension')], ['lml', keys.indexOf('components') + 1], 'and lyn.json says so');
same((await run(['check', fresh])).out.trim(), 'No mistakes', 'it compiles');
check(/6 passed, 0 failed/.test((await run(['test', fresh])).out), 'and its tests pass');
const usual = at(TMP, 'extensions-usual'), apart = at(TMP, 'extensions-apart');
for (const d of [usual, apart]) fs.rmSync(d, { recursive: true, force: true });
await run(['new', usual]);
same([JSON.parse(read(at(usual, 'lyn.json'))).extension, sources(usual).length, sources(usual).every(f => f.endsWith('.lyno'))], ['lyno', 9, true], 'without --ext they end in .lyno');
await run(['new', apart, '--ext', 'lml']);
same(sources(apart), sources(fresh), 'the flag may be apart from its value');

// ---- Studio's generators write what lyn.json says ----
s = await serve(fresh, await freePort());
try {
  same((await studio('overview')).framework?.fileExt, '.lml', 'Studio knows the project\'s extension');
  const add = await studio('ui/add', { name: 'DataTable' });
  same([add.status, add.path], [200, 'ui/components/data_table.lml'], 'a component of the kit', add);
  await studio('ui/add', { name: 'Pagination' });
  const crud = await studio('ui/crud', { model: 'Gadget', fields: 'name:string' });
  same([crud.status, crud.path], [200, 'ui/pages/gadgets.lml'], 'a CRUD page', crud);
  check(read(at(fresh, 'ui/pages/gadgets.lml')).startsWith('(* ui/pages/gadgets.lml: made by'), 'which names itself');
  const bundle = JSON.stringify({ schema: 'lyn-ui/v1', name: 'Chip', source: 'let Chip () = <i>chip</i>\n' });
  same((await studio('ui/install', { bundle })).path, 'ui/components/chip.lml', 'a bundle');
  // what is there with the other extension is that component
  fs.renameSync(at(fresh, 'ui/components/chip.lml'), at(fresh, 'ui/components/chip.lyno'));
  fs.renameSync(at(fresh, 'ui/pages/gadgets.lml'), at(fresh, 'ui/pages/gadgets.lyno'));
  fs.renameSync(at(fresh, 'ui/components/data_table.lml'), at(fresh, 'ui/components/data_table.lyno'));
  await until(async () => (await studio('ui/catalog')).files.includes('ui/components/data_table.lyno'), 'the server runs the renamed files');
  same((await studio('ui/catalog')).catalog.filter(k => k.installed).map(k => k.name).sort(), ['DataTable', 'Pagination'], 'the kit\'s list has it as installed');
  const again = [await studio('ui/install', { bundle }), await studio('ui/add', { name: 'DataTable' }), await studio('ui/crud', { model: 'Gadget', fields: 'name:string' })];
  same(again.map(r => [r.status, /(chip|data_table|gadgets)\.lyno/.test(r.error)]), [[500, true], [500, true], [500, true]], 'no second file beside it', again);
  const forced = [await studio('ui/install', { bundle, force: true }), await studio('ui/add', { name: 'DataTable', force: true }), await studio('ui/crud', { model: 'Gadget', fields: 'name:string', force: true })];
  same(forced.map(r => r.path), ['ui/components/chip.lyno', 'ui/components/data_table.lyno', 'ui/pages/gadgets.lyno'], 'forced, it is written where it is');
  same(sources(fresh).filter(f => /chip|data_table|gadgets/.test(f)), ['ui/components/chip.lyno', 'ui/components/data_table.lyno', 'ui/pages/gadgets.lyno'], 'one file each');
} finally { await s.stop(); }
same((await run(['check', fresh])).out.trim(), 'No mistakes', 'all that was generated compiles');

// ---- the editor ----
const lsp = spawn(LYNO, ['lsp'], { stdio: ['pipe', 'pipe', 'inherit'] });
running.add(lsp);
const closed = new Promise(r => lsp.on('close', () => { running.delete(lsp); r(); }));
let heard = '';
lsp.stdout.on('data', d => heard += d);
const tell = m => { const b = Buffer.from(JSON.stringify({ jsonrpc: '2.0', ...m })); lsp.stdin.write(`Content-Length: ${b.length}\r\n\r\n`); lsp.stdin.write(b); };
const shown = async (f, want, what) => {
  const uri = pathToFileURL(at(dir, f)).href;
  for (let i = 0; i < 800; i++) {
    const last = [...heard.matchAll(/\{"jsonrpc".*?(?=Content-Length|$)/gs)].map(m => { try { return JSON.parse(m[0]); } catch { return {}; } }).filter(m => m.params?.uri === uri).pop();
    if (last && want(last.params.diagnostics)) return check(true, what);
    await sleep(25);
  }
  check(false, what, heard.slice(-800));
};
tell({ id: 1, method: 'initialize', params: {} });
const open = (f, t) => tell({ method: 'textDocument/didOpen', params: { textDocument: { uri: pathToFileURL(at(dir, f)).href, text: t } } });
open('ui/components/fresh.lml', both['ui/components/fresh.lml'].replace('</b>', '</i>'));
await shown('ui/components/fresh.lml', l => l.length > 0 && l[0].range.start.line === 5, 'a mistake in a .lml file, at its line');
open('ui/components/fresh.lml', both['ui/components/fresh.lml'].replace('let Fresh ~(text : string)', 'let Fresh ~(txt : string)').replace('{text}', '{txt}'));
await shown('ui/pages/index.lml', l => l.some(d => /text/.test(d.message)), 'and one that it makes in another file');
tell({ id: 2, method: 'shutdown' }); tell({ method: 'exit' });
await closed;
done('two extensions');
