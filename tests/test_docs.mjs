// The documentation is true: what it names exists, its links lead somewhere, and its reference is whole.
// Its OCaml is compiled and run by test_guides.mjs. node tests/test_docs.mjs
import fs from 'node:fs';
import path from 'node:path';
import { ROOT, app, check, done, run, same } from './lib.mjs';

const read = f => fs.readFileSync(path.join(ROOT, f), 'utf8');
const docs = ['README.md', 'SECURITY.md', 'llms.txt', ...fs.readdirSync(path.join(ROOT, 'docs')).map(f => `docs/${f}`)];
const ml = dir => fs.readdirSync(path.join(ROOT, dir)).filter(f => f.endsWith('.ml') && f !== 'runtime_assets.ml').map(f => read(`${dir}/${f}`)).join('\n');
const source = ml('lib') + ml('compiler');

// ---- what each module has ----
const of = text => new Set([...text.matchAll(/^\s{0,2}let (?:rec )?([a-z]\w*)/gm)].map(m => m[1]));
const http = read('lib/http.ml');
const inner = (from, to) => of(http.slice(http.indexOf(`module ${from} = struct`), http.indexOf(to)).replace(/^ {3,}.*$/gm, ''));
const has = { Request: new Set([...of(read('lib/request.ml')), ...inner('Request', 'module Response')]), Response: inner('Response', 'module Static') };
for (const m of ['Page', 'Auth', 'Sql', 'Queue', 'Mail', 'Storage', 'Cache', 'Json', 'Validate', 'Live', 'Admin', 'Crypto', 'Config', 'Log', 'Test', 'Browser', 'Event'])
  has[m] = of(read(`lib/${m.toLowerCase()}.ml`).replace(/^ {1,}let .*$/gm, ''));

const known = { commands: ['new', 'serve', 'check', 'graph', 'build', 'test', 'migrate', 'clear', 'migrate:rollback', 'migrate:status', 'make:page', 'make:component', 'make:migration', 'make:crud', 'ui:list', 'ui:add', 'schedule:list', 'schedule:run', 'queue:work', 'queue:failed', 'dev', 'key', 'lsp', 'version', 'help'], annotations: ['server', 'route', 'endpoint', 'job', 'schedule', 'admin', 'auth', 'permission', 'role', 'rate_limit', 'public'] };
same(known.commands.filter(c => !new RegExp(`\\[? ?"${c}"`).test(read('compiler/cli.ml'))), [], 'the commands this test knows are the program\'s');
same(known.annotations.filter(a => !read('compiler/project.ml').includes(`"${a}"`)), [], 'and the annotations are the compiler\'s');

for (const f of docs) {
  const text = read(f);
  same([...new Set([...text.matchAll(/\b([A-Z][a-z]+)\.([a-z]\w*)/g)].filter(([, m, x]) => has[m] && x !== 't' && !has[m].has(x)).map(m => m[0]))], [], `${f}: every function exists`);
  same([...new Set([...text.matchAll(/^(?:.*(?:&& |: |`))?(?:\S*\/)?lyno ([a-z][a-z:]*)/gm)].map(m => m[1]))].filter(c => !known.commands.includes(c)), [], `${f}: every command exists`);
  same([...new Set([...text.matchAll(/\[@([a-z_]+)/g)].map(m => m[1]))].filter(a => !known.annotations.includes(a)), [], `${f}: every annotation exists`);
  if (f !== 'SECURITY.md') same([...new Set(text.match(/\b(?:LYN|APP|MAIL|MAX|QUEUE|TRUSTED|REQUEST)_[A-Z_]+\b/g) || [])].filter(c => !source.includes(`"${c}"`)), [], `${f}: every setting exists`);
  check(!/\/Volumes\/|\/Users\/|\/private\/|\/opt\/homebrew/.test(text), `${f}: no path of somebody's computer`);
  for (const [, to, , at] of text.matchAll(/\]\(([^)#:]*)(#([^)]+))?\)/g)) {
    const file = to ? path.join(path.dirname(f), to) : f;
    if (!check(fs.existsSync(path.join(ROOT, file)), `${f}: link to ${to}`) || !at) continue;
    check(read(file).split('\n').some(l => /^#+ /.test(l) && l.replace(/^#+ /, '').toLowerCase().replace(/[^a-z0-9 -]/g, '').replaceAll(' ', '-') === at), `${f}: link to ${to}#${at}`);
  }
}

// ---- nothing is left out ----
const inside = { // used by Lyn itself, and by nobody else
  Page: 'segs is_param order put add endpoint missing not_found_page matches value p_int p_float p_bool p_string arg opt version asset order_of development for_developer developer told elsewhere origin csp document slot render plain none wants_html sign_in_first guarded answer routes',
  Auth: 'exist roles finder cookie idle longest ready tables now find session bearer covers sign_in not_yours secure set_cookie drop nobody lister user_json has_table columns table_accounts first all_accounts accounts_with_role in_table one_account with_id account table_account account_by_email imp_ready imp_tables session_hash impersonator impersonating impersonate stop_impersonating unreadable missing shown',
  Sql: 'without_leftovers ensure are_there has_table column_names mkdir path lock opened there db arg cell bad steps file on_open trace timed file_of me opening left lookers looks only_looking known let_go check using looking is_there', Queue: 'there shown defs register ready tables entry work_one start now stats payload iso most_tries waiting failed progresses work_some retry_all forget forget_failed secs retry_id forget_id columns job_failed bring_up_to_date me me_lock lock_at identity my_number lives unwritten unwritten_lock write write_rest settle take_back reason shown_reason', Mail: 'ready tables line base64 wrap word source pipe',
  Storage: 'root default decide key_ok check file get_file sign answer', Cache: 'caches registry_lock show_key size all_caches entries forget_entry flush_all', Json: 'max_depth float_text sanitize_utf8 escape_string write_buf to_script_json skip_ws parse_hex4 parse_string parse_number parse_value',
  Validate: 'letters', Live: 'add kept lock keep clock cursor gone events last begins now name answer', Admin: 'panels add passes sort to_json views groups_info guard authenticator hosts',
  Crypto: 'sha256_raw hmac_sha256_raw pbkdf2_hmac_sha256 default_pbkdf2_iterations hash_password verify_password', Config: 'file load fallback env made key unread is_space decode latin1 value_of parse warned', Log: 'lock quiet line last now_and_then',
  Test: 'cases who main', Browser: 'only', Event: 'only', Request: 'current parts cross_site cookie proxies behind_proxy https make', Response: 'sent header make csv_cell reason is_token add_header',
};
const reference = read('docs/reference.md');
for (const [m, names] of Object.entries(has)) same([...names].filter(n => !inside[m].split(' ').includes(n) && !new RegExp(`\`${m}\\.${n}\\b`).test(reference)), [], `docs/reference.md has all of ${m}`);
const settings = read('docs/configuration.md'), config = [...new Set([...source.matchAll(/Config\.(?:string|int|get) (?:~default:\S+ |~default:\([^)]*\) )?"([A-Z_]+)"/g)].map(m => m[1]))];
check(config.length >= 12, 'the settings were found', config);
same(config.filter(c => c !== 'LYN_BUILD' && !settings.includes('`' + c + '`')), [], 'docs/configuration.md has every setting of the environment');
const keys = source.match(/let known = \[([^\]]*)\]/)[1].match(/\w+/g);
same(keys.filter(k => !settings.includes(`"${k}"`)), [], 'and every one of lyn.json');
for (const c of known.commands) check(read('docs/cli.md').includes(`lyno ${c}`), `docs/cli.md has ${c}`);
const said = source.replaceAll('\\"', '"');
for (const [, what] of read('docs/mistakes.md').matchAll(/^\| `([^`]+)` \|/gm)) for (const part of what.split('...').map(s => s.replaceAll('<X>', '').trim()).filter(Boolean)) if (part !== 'Unbound record field') check(said.includes(part), `the compiler says: ${part}`);
const linked = read('docs/README.md');
same(docs.filter(f => f.startsWith('docs/') && f !== 'docs/README.md' && !linked.includes(`](${f.slice(5)})`)), [], 'docs/README.md links to every guide');
check(docs.length - 4 >= 25, 'the guides are there', docs.length);

// ---- README, SECURITY and llms.txt have programs of their own ----
let programs = 0;
for (const f of ['README.md', 'llms.txt']) {
  const files = {};
  for (const [, code] of read(f).matchAll(/```ocaml\n([^]*?)```/g)) { programs++; const p = code.match(/^\(\* (\S+) \*\)\n/)?.[1]; if (check(p, `${f}: a program says its file`, code)) files[p] = (files[p] || '') + code; }
  const r = await run(['check', app(`docs-${f.replace('.', '-')}`, files, { roles: { admin: ['teas.edit'] } })]);
  check(r.code === 0, `${f}: its programs compile`, r.out);
}
check(programs >= 2, 'they were found', programs);
for (const f of docs) for (const [, code] of read(f).matchAll(/```json\n([^]*?)```/g)) {
  let j; try { j = JSON.parse(code); } catch { /* it isn't */ }
  if (check(j, `${f}: JSON`, code) && j.roles) { const { name, ...rest } = j; const r = await run(['check', app('docs-json', { 'a.ml': 'let x = 1\n' }, rest)]); check(r.code === 0, `${f}: its lyn.json`, r.out); }
}
done('Documentation');
