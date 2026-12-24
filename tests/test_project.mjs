// lyn.json and the project's folder as lyno sees them: every setting of the right type and of a wrong one, no
// lyn.json, a cache folder elsewhere, [@admin] views, lyno migrate's own reading of lyn.json, a folder lyno can't
// write in, and the port lyno serve takes when it isn't told one
import fs from 'node:fs';
import path from 'node:path';
import { TMP, app, ask, check, done, run, same, serve, freePort } from './lib.mjs';

const index = { 'ui/pages/index.lyno': '[@route "GET", "/"]\nlet Index () = <p>project</p>\n' };
const lyno = (...args) => run(args);

// every setting, of its type
const cache = path.join(TMP, 'project-cache-elsewhere');
fs.rmSync(cache, { recursive: true, force: true });
const right = app('project-right', index, {
  sources: ['ui'], pages: 'ui/pages', components: 'ui/components', public: 'public', cache, navigation: 'mpa', bootstrap: 'app.ml', database: 'database/app.sqlite',
  migrations: 'database/migrations', port: 8080, version: '1.0.0', lang: 'en', styles: ['/app.css'], scripts: ['/app.js'], icon: '/icon.png', roles: {}, login: '/login', head: '<meta name="x">', host: '127.0.0.1',
});
let r = await lyno('check', right);
same(r.out.trim(), 'No mistakes', 'every setting, each of its type', r.out);
check(fs.existsSync(path.join(cache, 'build')), 'a cache folder elsewhere, named by its whole path, is where the build goes');
for (const navigation of ['spa', 'ssr', 'full']) {
  fs.writeFileSync(path.join(right, 'lyn.json'), JSON.stringify({ name: 'n', navigation, sources: { ui: 'ui' } }));
  r = await lyno('check', right);
  check(!/navigation/.test(r.out.replace(/"navigation": "full" is now "mpa"/, '')), `navigation ${navigation}`, r.out);
}

// a cache folder with other files in it, as the app's own is with "cache": ".": a build deletes only what lyno compiled
{
  const own = { '.shared/build/Server.key': '-----BEGIN PRIVATE KEY-----', '.shared/build/Server.o': 'mine', '.shared/build/Notes.types': 'mine', '.shared/build/Short.key': 'a1b2', '.shared/build/Secret.key': 'z'.repeat(32), '.shared/build/notes.txt': 'mine', '.shared/studio/mail/list.json': '[]' };
  const dir = app('project-own-cache', { ...index, 'ui/pages/gone.lyno': '[@route "GET", "/gone"]\nlet Gone () = <p>gone</p>\n', ...own }, { cache: '.shared' });
  same((await lyno('check', dir)).out.trim(), 'No mistakes', 'a shared cache folder');
  const made = f => fs.existsSync(path.join(dir, '.shared/build', `Ui__Pages__Gone.${f}`)), first = made('key') && made('types') && made('o');
  fs.rmSync(path.join(dir, 'ui/pages/gone.lyno'));
  same((await lyno('check', dir)).out.trim(), 'No mistakes', 'and without one of its pages');
  same([first, made('key'), made('types'), made('o')], [true, false, false, false], 'what was compiled of it is gone');
  same(Object.entries(own).filter(([f, text]) => !fs.existsSync(path.join(dir, f)) || fs.readFileSync(path.join(dir, f), 'utf8') !== text).map(([f]) => f), [], 'and every file of the app is there');
}

// every setting, of a type it can't be
const wrong = app('project-wrong', index, {
  name: 1, pages: [], components: {}, public: true, cache: 2, bootstrap: null, database: 3, migrations: 4, version: 5, lang: 6, title: 7, icon: 8, login: 9, head: 10, host: 11,
  port: 70000, navigation: 'sideways', styles: '/a.css', scripts: [1], sources: 'ui', colour: 'blue',
});
r = await lyno('check', wrong);
for (const k of ['name', 'pages', 'components', 'public', 'cache', 'bootstrap', 'database', 'migrations', 'version', 'lang', 'title', 'icon', 'login', 'head', 'host'])
  check(r.out.includes(`\`${k}\` is a text in quotes`), `${k} of a wrong type`, r.out);
check(/`port` is a number from 0 to 65535/.test(r.out) && /`navigation` is "spa" or "mpa"/.test(r.out), 'port and navigation', r.out);
check(/`styles` is a list of addresses/.test(r.out) && /`scripts` is a list of addresses/.test(r.out) && /`sources` is a list of folders/.test(r.out), 'styles, scripts, sources', r.out);
check(/`colour` isn't a setting/.test(r.out), 'a setting that isn\'t one', r.out);
for (const port of ['"80"', '-1', '1.5']) {
  fs.writeFileSync(path.join(wrong, 'lyn.json'), `{"name":"w","port":${port}}`);
  check(/`port` is a number/.test((await lyno('check', wrong)).out), `port ${port}`);
}

// no lyn.json, one that isn't an object, one that isn't JSON
const none = app('project-none', index);
fs.rmSync(path.join(none, 'lyn.json'));
check(/There is no lyn.json in .*project-none or above/.test((await lyno('check', none)).out), 'no lyn.json in the folder named');
check(/There is no lyn.json in .*project-none or above/.test((await run(['check'], { cwd: none })).out), 'nor in the folder lyno runs in');
fs.writeFileSync(path.join(none, 'lyn.json'), '[1]');
check(/It has to be an object/.test((await lyno('check', none)).out), 'a lyn.json that is a list');
fs.writeFileSync(path.join(none, 'lyn.json'), '{"name": ');
r = await lyno('check', none);
check(/This isn't JSON/.test(r.out) && fs.existsSync(path.join(none, '.lyn-cache')), 'a lyn.json that isn\'t JSON: the cache is where it would be', r.out);

// an admin panel's view that isn't one
const admin = app('project-admin', { ...index, 'ui/admin.lyno': '[@admin group="Shop", title="Orders", view="tabel"] [@permission "orders.see"]\nlet orders () = Admin.text "x"\n' });
r = await lyno('check', admin);
check(/"tabel" isn't a view of the Admin Console: table, stats/.test(r.out) && /table\?/.test(r.out), 'an [@admin] view that isn\'t one, and the one it is near', r.out);

// lyno migrate reads lyn.json itself
const mig = app('project-migrate', { ...index, 'database/migrations/001_a.sql': 'CREATE TABLE a (id INTEGER);\n-- down\nDROP TABLE a;\n' }, { title: 'Old', navigation: 'full' });
r = await lyno('migrate', mig);
check(/"title" is now "name"/.test(r.out) && /"full" is now "mpa"/.test(r.out) && /ran 001_a.sql/.test(r.out), 'lyno migrate: the notices of old keys, then the migrations', r.out);
const last = async (...a) => (await lyno(...a)).out.trim().split('\n').pop();
same(await last('migrate', mig), 'Nothing to run', 'and again: nothing');
same(await last('migrate', mig, '--rollback'), 'undone 001_a.sql', 'undone');
same(await last('migrate', mig, '--rollback'), 'Nothing to undo', 'and again: nothing to undo');
fs.writeFileSync(path.join(mig, 'lyn.json'), '{"name": ');
r = await lyno('migrate', mig);
check(r.code !== 0 && /lyno: lyn.json: /.test(r.out), 'lyno migrate with a lyn.json that isn\'t JSON', r.out);

// a project lyno can't write in: said as such
const ro = app('project-readonly', index);
const chmod = (dir, mode) => { for (const e of fs.readdirSync(dir, { withFileTypes: true })) if (e.isDirectory()) chmod(path.join(dir, e.name), mode); fs.chmodSync(dir, mode); };
chmod(ro, 0o555);
try {
  r = await lyno('check', ro);
  check(r.code !== 0 && /Permission denied/.test(r.out) && /it has to be a folder lyno may write in/.test(r.out) && !/Fatal error/.test(r.out), 'a read-only project: what lyno can\'t do, and no exception', r.out);
  r = await run(['serve', ro, '--port', String(await freePort())]);
  check(r.code !== 0 && /it has to be a folder lyno may write in/.test(r.out), 'lyno serve in it too', r.out);
} finally { chmod(ro, 0o755); }

// lyno serve's port: PORT, else lyn.json's
const PORT = await freePort(), OTHER = await freePort();
const portApp = app('project-port', index, { port: PORT });
let s = await serve(portApp, PORT, { args: ['serve', portApp] });
same((await ask(s, '/')).status, 200, 'lyn.json\'s port');
await s.stop();
s = await serve(portApp, OTHER, { args: ['serve', portApp], env: { PORT: String(OTHER) } });
same((await ask(s, '/')).status, 200, 'PORT before lyn.json\'s');
await s.stop();
r = await run(['serve', portApp, '--port', 'eighty']);
check(r.code !== 0 && /not a port: eighty/.test(r.out), 'a port that isn\'t one', r.out);
done('project');
