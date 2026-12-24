// What the guides promise happens: all their programs stand in one app, and that app is tested, asked and clicked.
// node tests/test_guides.mjs
import fs from 'node:fs';
import path from 'node:path';
import crypto from 'node:crypto';
import { ROOT, app, ask, check, chrome, done, rpc, run, same, serve, sleep, freePort } from './lib.mjs';

const read = f => fs.readFileSync(path.join(ROOT, 'docs', f), 'utf8');
const files = { 'lyn.json': JSON.stringify({ ...JSON.parse(read('auth.md').match(/```json\n([^]*?)```/)[1]), title: 'Guides', styles: ['/app.css'] }), 'public/app.css': 'body{margin:0}', 'public/report.txt': 'all' };
let programs = 0;
for (const f of fs.readdirSync(path.join(ROOT, 'docs')).sort()) for (const [, code] of read(f).matchAll(/```ocaml\n([^]*?)```/g)) {
  programs++;
  const p = code.match(/^\(\* (\S+\.(?:ml|lyno)) \*\)\n/)?.[1];
  if (check(p, `${f}: a program says its file`, code.slice(0, 80))) { check(!files[p], `${f}: ${p} is there one time`); files[p] = code; }
}
check(programs >= 50, 'the programs were found', programs);
// components that no page of the guides shows
const shown = { order: 'OrderForm', basket: 'Basket', steps: 'Steps', markup: 'Markup trusted_html="<b>bold</b>"', words: 'SearchBox', tools: 'Tools', quote: 'Quote', parcel: 'Parcel', offer: 'Offer cost={"1234 cents"}', theme: 'Theme', bench: 'Workbench', browser: 'BrowserTools', loan: 'LoanCheck', mine: 'MyTools', password: 'ChangePassword' };
files['ui/shown.lyno'] = Object.entries(shown).map(([p, c]) => `[@route "GET", "/show/${p}"]\nlet Show_${p} () = <div id="here"><${c} /></div>\n`).join('\n');
const dir = app('guides', files);
for (const d of ['data', 'database', 'storage']) fs.rmSync(path.join(dir, d), { recursive: true, force: true });

const compiled = await run(['check', dir]);
if (!check(compiled.code === 0, 'all programs of the guides compile together', compiled.out)) { done('Guides'); process.exit(); }
const own = await run(['test', dir]);
check(own.code === 0, 'the tests in testing.md pass', own.out);

const ENV = { LYN_ENV: 'development', ADMIN_PASSWORD: 'correct horse', SHOP_EMAIL: 'me@example.com' };
const plain = html => html.replace(/<!--.*?-->/g, '');
const JSONH = { 'Content-Type': 'application/json' }, FORM = { 'Content-Type': 'application/x-www-form-urlencoded' };
let s, c;
try {
  s = await serve(dir, await freePort(), { env: ENV });
  const get = async (url, cookie = '', headers = {}) => { const r = await ask(s, url, { headers: { Accept: 'text/html', ...(cookie ? { Cookie: cookie } : {}), ...headers } }); return { ...r, text: plain(r.text) }; };
  const post = (url, body, headers = {}) => ask(s, url, { method: 'POST', body, headers });
  const f = (name, args, cookie) => rpc(s, name, args.length ? args : [null], cookie);

  // getting-started.md, pages.md
  same((await f('Ui.Pages.Index.greet', [' Ann '])).json, { ok: true, result: 'Hello, Ann' }, 'greet');
  same([(await f('Ui.Pages.Index.greet', [''])).status, (await f('Ui.Pages.Index.greet', [''])).json.error], [422, 'Who are you?'], 'and its refusal');
  const about = (await get('/about')).text;
  check(/<title>About us<\/title>/.test(about) && /content="Who we are"/.test(about) && /<nav>/.test(about), 'title, description, layout', about);
  check(!/data-lyn-components/.test(about), 'a page without state sends no code of its own');
  check(/2024, page 2/.test((await get('/archive/2024?page=2&word=tea')).text) && /Only tea/.test((await get('/archive/2024?word=tea')).text) && /Everything/.test((await get('/archive/2024')).text), 'values from the address');
  for (const u of ['/archive/abc', '/archive/1990', '/nowhere']) { const r = await get(u); check(r.status === 404 && /Nothing here/.test(r.text) && r.text.includes(u), `${u}: not found`); }
  same([(await get('/old')).headers.location, (await get('/closed')).status, /name="robots" content="noindex"/.test((await get('/closed')).text)], ['/about', 503, true], 'going elsewhere, a status, a meta');
  same([(await get('/orders')).status, (await get('/orders')).headers.location], [303, '/login?next=%2Forders'], 'a guest goes to the sign-in page');

  // auth.md
  same((await f('Ui.Pages.Login.sign_in', ['ann@example.com', 'wrong'])).json.error, 'Wrong e-mail address or password', 'a wrong password');
  same((await f('Ui.Pages.Login.sign_in', ['nobody@example.com', 'wrong'])).json.error, 'Wrong e-mail address or password', 'an unknown account');
  let ann = (await f('Ui.Pages.Login.sign_in', ['ann@example.com', 'correct horse'])).cookie;
  check(/Hello, Ann/.test((await get('/desk', ann)).text) && /You are the admin/.test((await get('/desk', ann)).text) && /Ship/.test((await get('/desk', ann)).text), 'signed in');
  same((await get('/orders', ann)).status, 200, 'a page with a permission');
  same([(await f('Ui.Pages.Desk.ship', [7])).status, (await f('Ui.Pages.Desk.ship', [7], ann)).json.result], [401, 'Order 7 is on its way'], 'a function with a permission');
  const token = (await f('Ui.Pages.Tokens.new_token', [], ann)).json.result, bearer = { Authorization: `Bearer ${token}` };
  same((await post('/api/teas', '{"name":"Oolong","cents":700}', { ...JSONH, ...bearer })).status, 201, 'a program with a token');
  same((await post('/api/teas', '{"name":"Oolong","cents":700}', JSONH)).status, 401, 'and one without');
  same([(await f('Ui.Pages.Tokens.drop_token', [], ann)).json.result, (await post('/api/teas', '{}', { ...JSONH, ...bearer })).status], [1, 401], 'a dropped token');
  same((await f('Ui.Actions.Password.change_password', ['nope', 'a longer horse'], ann)).json.error, 'The old password is wrong', 'a new password needs the old one');
  const before = ann;
  ann = (await f('Ui.Actions.Password.change_password', ['correct horse', 'a longer horse'], ann)).cookie;
  same([(await get('/desk', before)).status, (await get('/desk', ann)).status], [303, 200], 'it ends the other sessions');

  // server-functions.md
  same([(await f('Ui.Components.Loan_check.check_loan', [6000])).json.result, (await f('Ui.Components.Loan_check.check_loan', ['x'])).status], ['This loan needs a co-maker', 400], 'a function, and a value of another type');
  same([(await f('Ui.Actions.Notes.my_name', [], ann)).json.result, (await f('Ui.Actions.Notes.my_name', [])).status, (await f('Ui.Actions.Notes.recount', [], ann)).json.result], ['Ann', 401, 4], 'auth and role');
  same((await f('Ui.Actions.Orders.cancel_order', [1], ann)).json.error, "This isn't your order", 'whose row it is');
  same((await f('Ui.Components.Tea_search.search_teas', ['enc'])).json.result.map(t => t.name), ['Sencha'], 'search_teas');

  // endpoints.md
  same([(await ask(s, '/api/teas')).json.map(t => t.name), (await ask(s, '/api/teas?word=oo')).json.length, (await ask(s, '/api/teas/2')).json], [['Assam', 'Oolong', 'Rooibos', 'Sencha'], 2, { id: 2, name: 'Sencha', cents: 600 }], 'endpoints');
  same([(await ask(s, '/api/teas/99')).status, (await ask(s, '/api/teas', { method: 'DELETE' })).status], [404, 405], 'not there, and another method');
  same([(await post('/api/teas', '{"cents":1}', { ...JSONH, Cookie: ann })).status, (await post('/api/teas', '{', { ...JSONH, Cookie: ann })).status], [422, 422], 'a missing field, and no JSON');
  const csv = await ask(s, '/api/teas.csv');
  check(/attachment; filename="teas.csv"/.test(csv.headers['content-disposition']) && /^Name,Cents\r\nAssam,450/.test(csv.text), 'a download', csv.text);
  same((await post('/api/echo', 'hi', { 'User-Agent': 'test' })).text, 'POST /api/echo from 127.0.0.1 by test: hi', 'the request');
  const robots = await ask(s, '/api/robots');
  same([robots.text, robots.headers['cache-control'], (await ask(s, '/api/nothing', { method: 'DELETE' })).status, (await ask(s, '/api/help')).headers.location, (await ask(s, '/api/note')).text, (await ask(s, '/api/partner')).headers.location], ['User-agent: *', 'max-age=3600', 204, '/about', 'Buy milk', 'https://example.com/'], 'the answers');
  const sign = crypto.createHmac('sha256', 'only for this guide').update('paid').digest('hex');
  same([(await post('/api/paid', 'paid', { 'X-Signature': sign, Origin: 'https://pay.example' })).status, (await post('/api/paid', 'paid', { 'X-Signature': 'x' })).status], [200, 422], 'a hook with a signature');
  same((await ask(s, '/_lyn/health')).text, 'ok', 'health');
  same([(await ask(s, '/api/private.txt')).status, (await ask(s, '/api/private.txt', { headers: { Cookie: ann } })).headers['cache-control']], [401, 'no-store'], 'a header of your own');

  // forms.md, validation.md
  same([(await post('/contact/send', 'email=a%40b.co&text=hi', FORM)).headers.location, (await post('/contact/send', 'email=a%40b.co&text=', FORM)).status, (await post('/contact/send', 'email=a%40b.co&text=hi', { ...FORM, Origin: 'https://elsewhere.example' })).status], ['/about', 422, 403], 'a form without JavaScript');
  same((await f('Ui.Pages.Member.save_member', ['Ann', 'a@b.co', 12, 'free'])).json.error, 'Age: From 18 to 120', 'the first thing that is wrong');
  same((await f('Ui.Pages.Member.save_member', ['Ann', 'a@b.co', 30, 'gold'])).json.error, 'Plan: Choose one of the list', 'one of a list');
  same((await f('Ui.Pages.Signup.check_signup', ['a@b.co', 'short', '12345a'])).json.result, [['password', 'At least 8 characters'], ['number', 'Six digits']], 'all errors');

  // json-dates-money.md
  same((await ask(s, '/api/order-example')).json, JSON.parse(read('json-dates-money.md').match(/```json\n([^]*?)```/)[1]), 'the JSON in the guide');
  same((await post('/api/read-example', '{"name":"Assam","tags":["a",1,"b"]}', JSONH)).text, 'Assam x1 (a, b)', 'reading JSON');
  check(/<output>\$13\.75<\/output>/.test((await get('/price')).text), 'money');

  // database.md, cache.md, files.md
  check(/4 teas/.test((await get('/teas')).text) && /Assam: \$4\.50/.test((await get('/teas?word=ass')).text) && !/Sencha: /.test((await get('/teas?word=ass')).text), 'rows on a page');
  same((await ask(s, '/api/orders-of/1')).text, '0', 'a cached answer');
  check(/\$11\.20/.test((await get('/prices')).text), 'a function of another file');

  // queue-and-schedule.md, mail.md, storage.md, admin.md, studio.md
  same([(await post('/api/welcome', '{"email":"bob@example.com"}', { ...JSONH, Cookie: ann })).status, (await post('/api/welcome', '{"email":"no"}', { ...JSONH, Cookie: ann })).status], [202, 422], 'a job with mail');
  let mail = '';
  for (let i = 0; i < 100 && !/bob@example/.test(mail); i++) { await sleep(50); mail = (await get('/_lyn/studio/api/db/rows?table=lyn_mail')).text; }
  check(/Welcome, Ann/.test(mail) && /bob@example\.com/.test(mail) && /Glad you are here/.test(mail), 'Studio shows the mail', mail.slice(-600));
  const id = (await f('Ui.Pages.Report.start_report', [], ann)).json.result;
  let state = '';
  for (let i = 0; i < 100 && state !== 'done 100%'; i++) { await sleep(50); state = (await f('Ui.Pages.Report.report_state', [id], ann)).json.result; }
  same(state, 'done 100%', 'how far a job is');
  same(fs.readFileSync(path.join(dir, 'storage/reports/last.txt'), 'utf8'), 'Orders: 5 rows', 'what it stored');
  const photo = (name, bytes) => ask(s, '/photos/upload', { method: 'POST', headers: { Cookie: ann, 'Content-Type': 'multipart/form-data; boundary=x' }, body: Buffer.concat([Buffer.from(`--x\r\nContent-Disposition: form-data; name="file"; filename="${name}"\r\nContent-Type: image/png\r\n\r\n`), bytes, Buffer.from('\r\n--x--\r\n')]) });
  const png = Buffer.from('iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg==', 'base64');
  same([(await photo('cup.png', png)).text, (await photo('fake.png', Buffer.from('<script>'))).status], ['cup.png', 422], 'an upload, and one that isn\'t what it says');
  const [[name, url]] = (await f('Ui.Pages.Photos.photos', [], ann)).json.result;
  const kept = await ask(s, url);
  same([name, kept.status, kept.headers['content-type'], (await ask(s, url.replace(/until=\d/, 'until=9'))).status], ['cup.png', 200, 'image/png', 404], 'a signed address');
  const console_ = (await get('/_lyn/admin'));
  check(console_.status === 200 && /Sign in/i.test(console_.text) && /admin-login|login/.test(console_.text), 'the console asks who is there');
  const AH = { 'X-Lyn-Admin': '1', ...JSONH, Cookie: ann };
  const schema = (await ask(s, '/_lyn/admin/api/schema', { headers: AH })).json;
  same(schema.items.filter(i => i.group === 'Shop').map(i => [i.fn.split('.').pop(), i.type]), [['today', 'stats'], ['stock', 'table'], ['bars', 'chart'], ['add_tea', 'action'], ['import_teas', 'import']], 'admin.md\'s panels, with their views');
  const invoke = (fn, args) => ask(s, '/_lyn/admin/api/invoke', { method: 'POST', headers: AH, body: JSON.stringify({ id: `admin_rpc:Ui.Panels.Shop.${fn}`, args }) });
  same((await invoke('today', {})).json.result.Teas, '4', 'admin pages: numbers');
  const stock = (await invoke('stock', { word: 'sen', least: 1 })).json.result;
  check(stock.some(r => r.Tea === 'Sencha') && !stock.some(r => r.Tea === 'Assam'), 'a table, with the fields as arguments', stock);
  check((await invoke('bars', {})).json.result.every(b => typeof b.label === 'string' && typeof b.value === 'number'), 'bars');
  same((await invoke('help', {})).json.result, 'Ask Ann.', 'a text');
  same((await invoke('add_tea', { name: 'Pu-erh', cents: 900 })).json.result, { message: 'Pu-erh is number 5' }, 'an action');
  const refused = await invoke('add_tea', { name: '', cents: 900 });
  same([refused.status, Object.keys(refused.json.errors)], [422, ['name']], 'and its refusal, beside the field');
  same((await invoke('import_teas', { csv: 'name,cents\n"Earl Grey, strong",500\n' })).json.result, { Imported: '1' }, 'an import from CSV');
  same((await ask(s, '/_lyn/studio/api/routes')).json.serverFunctions.some(f => /check_loan/.test(f.function)), true, 'Studio: server functions');
  same((await ask(s, '/_lyn/studio/api/routes')).json.pages.some(p => p.path === '/archive/:year'), true, 'Studio: pages');
  check((await ask(s, '/_lyn/studio/api/db/rows?table=teas')).text.includes('Pu-erh'), 'Studio: a table');
  check((await ask(s, '/_lyn/studio/api/queue')).text.includes('write_report') || (await ask(s, '/_lyn/studio/api/db/rows?table=lyn_jobs')).text.includes('write_report'), 'Studio: jobs');
  check((await ask(s, '/_lyn/studio/api/schedules')).json.tasks.length > 0, 'Studio: schedules');
  const graph = (await ask(s, '/_lyn/studio/api/graph')).json, cart = graph.contexts.find(x => x.id === 'client:cart');
  same([cart?.writers.includes('Ui.Components.Cart.AddToCart'), cart?.readers.includes('Ui.Components.Cart.CartCount'), cart?.writers.includes('Ui.Components.Cart.CartCount'), graph.problems],
    [true, true, false, []], 'Studio\'s component graph: context.md\'s cart', JSON.stringify(cart));
  same(graph.components.find(x => x.id === 'Ui.Pages.Cart.CartPage')?.renders.map(r => r.component), ['Ui.Components.Cart.CartCount', 'Ui.Components.Cart.AddToCart', 'Ui.Components.Cart.AddToCart'], 'and what the cart page renders');

  // conditions.md
  const guest = (await ask(s, '/show/offer')).text, boss = (await ask(s, '/show/offer', { headers: { Cookie: ann } })).text;
  check(!guest.includes('1234 cents') && !/We pay/.test(guest.replace(/<script data-lyn-components[^]*?<\/script>/, '')) && boss.includes('1234 cents'), 'a guest gets no cost, not in the data either', guest.match(/<script type="application\/json"[^]*?<\/script>/g)?.join('\n'));
  check(!/Edit|\/orders"/.test((await get('/show/tools')).text) && /Edit/.test((await get('/show/tools', ann)).text), 'a tag with a permission');

  c = await chrome(await freePort());
  if (c) {
    const p = await c.page();
    const here = () => p.js(`document.querySelector('#here')?.innerText.replace(/\\s+/g, ' ').trim()`);
    const go = u => p.go(s.base + u), now = (t, what = t) => p.until(`document.body.innerText.replace(/\\s+/g, ' ').includes(${JSON.stringify(t)})`, what);
    await go('/');
    await p.type('input', 'Bob'); await p.click('Greet'); await now('Hello, Bob');
    await p.click('About'); await now('Open since 1999');
    same(await p.js(`document.querySelector('nav a[aria-current="page"]').textContent`), 'About', 'the link to the open page');
    await go('/tickets'); await p.click('+'); await now('Total: $90'); await p.click('Order'); await now('Ordered: 3');
    await go('/show/basket'); await p.click('More'); await p.click('Add Sencha'); await now('3 packs');
    await go('/show/steps'); await p.click('More'); check(/Steps Less2More/.test(await here()), 'a function as an attribute', await here());
    await go('/show/markup'); check(/Two words/.test(await here()) && /shown/.test(await here()) && !/not in the page/.test(await here()), 'markup', await here());
    await p.js(`document.querySelector('#here input').click()`); await now('Done'); check(await p.js(`document.querySelector('#here p').className === 'task done' && document.querySelector('#here article b').textContent === 'bold'`), 'classes and html');
    await go('/show/words'); await p.type('input', 'tea'); await p.js(`document.querySelector('input').dispatchEvent(new KeyboardEvent('keydown', { key: 'Enter', bubbles: true }))`); await now('You look for tea');
    await go('/show/quote'); await p.click('More'); await p.click('Ask'); await now('Delivery for $4'); await p.click('Change'); await now('2 packs');
    await go('/show/parcel'); await p.click('Send'); await now('On its way: LX-204');
    await go('/cart'); await p.click('Add assam (0)'); await p.click('Add sencha (0)'); await now('Cart: 2');
    await go('/show/theme'); await p.click('light'); await now('dark'); await go('/show/theme'); await now('light'); await p.click('As last time'); await now('dark');
    await go('/show/bench'); await p.click('Fill'); await p.click('Sort'); await now('1 2 3 4 5 6'); await now('6 numbers, 21 together, first 1');
    await go('/show/browser'); await p.js('window.confirm = () => true'); await p.click('Ask'); await now('sure'); await p.click('Wait'); await now('a second later');
    await p.click('More'); check(await p.js(`document.querySelector('dialog').open`), 'a dialog'); await p.click('Close'); check(!(await p.js(`document.querySelector('dialog').open`)), 'and closed'); await p.click('About'); await now('Open since 1999');
    await go('/show/loan'); await p.click('Ask'); await now('No co-maker needed');
    await go('/show/mine'); await p.click('Who am I?'); await now('Sign in first');
    await go('/teas'); await now('Rooibos'); await p.type('input', 'zzz'); await now('No such tea');
    await go('/join'); await p.type('[name=name]', ' Ann '); await p.type('[name=email]', 'a@b.co'); await p.click('Join'); await now('Welcome, Ann');
    await go('/show/order'); await p.type('input', 'Bob'); await p.type('select', 'large'); await p.js(`document.querySelector('#here [type=checkbox]').click()`); await now('3/40, large, wrapped');
    await go('/member'); await p.click('Save'); await now('Name: Fill this in');
    await go('/signup'); await p.type('[name=email]', 'x'); await p.click('Send'); await now('Six digits');
    await go('/price'); await p.type('input', '20'); await now('$22.00');
    await go('/prices'); await p.click('More'); await now('$16.80');
    const other = await c.page(); await other.go(`${s.base}/votes`);
    await go('/votes'); await p.click('Assam'); await now('Assam: 1'); await other.until(`document.body.innerText.includes('Assam: 1')`, 'another visitor sees the vote');
    await go('/login?next=/desk'); await p.type('[name=email]', 'ann@example.com'); await p.type('[name=password]', 'a longer horse'); await p.click('Sign in'); await now('Hello, Ann', 'signing in');
    await p.click('Ship'); await now('Order 7 is on its way');
    await go('/report'); await p.click('Start'); await sleep(1200); await p.click('How far?'); await now('done 100%');
    await go('/photos'); await now('cup.png');
    await go('/tokens'); await p.click('New token'); await now('lyn_');
    await go('/show/password'); await p.type('[name=old]', 'x'); await p.type('[name=new]', 'y'); await p.click('Change'); await now('The old password is wrong');
    await go('/desk'); await p.click('Sign out'); await now('It works');
    same(p.errors.filter(e => !/40[13]|422|Failed to load/.test(e)), [], 'no errors in the browser');
  }
} catch (e) { check(false, 'the guides work to the end', `${e.stack}\n${s?.log.slice(-1500) ?? ''}`); } finally { await c?.close(); await s?.stop(); }
done('Guides');
