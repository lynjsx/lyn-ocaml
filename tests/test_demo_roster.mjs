// The shift roster in a real browser: as a visitor, and as each role
import { serve, run, ask, rpc, chrome, check, same, done, ROOT, TMP, freePort } from './lib.mjs';
import fs from 'node:fs';
import path from 'node:path';

const dir = path.join(ROOT, 'examples/roster'), A = 'Ui.Actions.';
const t = await run(['test', dir]);
check(t.code === 0, 'its own tests', t.out);
const store = path.join(TMP, 'roster-store');
fs.rmSync(store, { recursive: true, force: true });
const s = await serve(dir, await freePort(), { env: { DATABASE: ':memory:', STORAGE: store } });
const html = { headers: { Accept: 'text/html' } };

for (const u of ['/', '/requests', '/staff', '/analytics', '/jobs/1']) { const r = await ask(s, u, html); same([r.status, (r.headers.location || '').split('?')[0]], [303, '/login'], `${u} without signing in`); }
for (const u of ['/api/payroll/1', '/api/forecast']) same((await ask(s, u)).status, 401, `${u} without signing in`);
const d = '2030-01-07';
const functions = { 'Shifts.load_week': [''], 'Shifts.week_cost': [''], 'Shifts.judge_shift': [1, d, '07:00', '15:00', 30, 0], 'Shifts.save_shift': [0, 1, 1, d, '07:00', '15:00', 30, 'morning', 'draft', ''], 'Shifts.delete_shift': [1], 'Shifts.claim_shift': [1],
  'Shifts.publish_week': [''], 'Shifts.copy_week': [''], 'Requests.count_pending': [null], 'Requests.load_requests': [null], 'Requests.ask_swap': [1, 0, 'a'], 'Requests.ask_off': [d, d, 'pto', 'a'], 'Requests.review_swap': [1, true], 'Requests.review_off': [2, true],
  'Staff.load_staff': [null], 'Staff.save_employee': [0, 'A', 'a@b.example', 1, 'staff', 'a', 30.5, 40, ''], 'Staff.set_active': [3, false], 'Work.job_progress': [1], 'Work.start_fill': [''], 'Work.start_payroll': [''], 'Account.sign_out': [null] };
for (const [f, args] of Object.entries(functions)) same((await rpc(s, A + f, args)).status, 401, `${f} without signing in`);
for (const f of ['Ui.Components.Shift_check.check_shift_length', 'Ui.Pages.Analytics.load_report']) same((await rpc(s, f, [f.includes('report') ? '' : 4])).status, 401, `${f} without signing in`);

const login = async who => { const r = await rpc(s, A + 'Account.sign_in', [`${who}@shiftgrid.example`, 'demo1234']); same(r.status, 200, `${who} signs in`); return r.cookie; };
const elena = await login('elena'), marcus = await login('marcus'), priya = await login('priya'), devon = await login('devon');
const denied = async (cookie, who, list) => { for (const f of list) same((await rpc(s, A + f, functions[f], cookie)).status, 403, `${f} by ${who}`); };
await denied(priya, 'staff', ['Shifts.week_cost', 'Shifts.judge_shift', 'Shifts.save_shift', 'Shifts.delete_shift', 'Shifts.publish_week', 'Shifts.copy_week', 'Requests.review_swap', 'Requests.review_off', 'Staff.save_employee', 'Staff.set_active', 'Work.start_fill', 'Work.start_payroll']);
await denied(marcus, 'a lead', ['Staff.save_employee', 'Staff.set_active']);
for (const [c, who, st] of [[priya, 'staff', 403], [marcus, 'a lead', 200]]) for (const u of ['/analytics', '/api/forecast']) same((await ask(s, u, { headers: { ...html.headers, Cookie: c } })).status, st, `${u} for ${who}`);
// What staff get has no pay, no drafts and no requests of others
const staffPage = (await ask(s, '/staff', { headers: { ...html.headers, Cookie: priya } })).text;
check(!/"rate":\s*\[?\d/.test(staffPage) && !staffPage.includes('/h</strong>'), 'no rates in the page for staff');
check((await ask(s, '/staff', { headers: { ...html.headers, Cookie: marcus } })).text.includes('$42.00/h'), 'a lead sees rates');
const get = async (f, cookie) => JSON.stringify((await rpc(s, A + f, functions[f], cookie)).json);
check(!(await get('Shifts.load_week', priya)).includes('draft') && (await get('Shifts.load_week', marcus)).includes('draft'), 'staff get no drafts');
check(!(await get('Requests.load_requests', priya)).includes('Dental') && (await get('Requests.load_requests', marcus)).includes('Dental'), "staff don't get the reasons of others");
check(/isn't yours/.test((await rpc(s, A + 'Requests.ask_swap', [1, 0, 'a'], priya)).text), "no swap of somebody else's shift");
check(/your own role/.test((await rpc(s, A + 'Staff.save_employee', [1, 'Elena Vance', 'elena@shiftgrid.example', 1, 'staff', 'a', 48.5, 40, ''], elena)).text), 'nobody changes their own role');

const c = await chrome(await freePort());
if (c) {
  const p = await c.page();
  const shots = process.env.SHOTS, shot = async n => { if (shots) await p.shot(path.join(shots, `roster-${n}.png`)); };
  const cell = (name, day) => `tr[data-name="${name}"] td[data-day=${day}]`, card = name => `.staff-card[data-name="${name}"]`;
  const toast = text => p.until(`document.querySelector('.toast')?.textContent.includes(${JSON.stringify(text)})`, `the message: ${text}`);
  const enter = async who => { await p.go('about:blank'); await p.as(s, ''); await p.go(s.base + '/login'); await p.js(`[...document.querySelectorAll('.demo-btn')].find(b => b.textContent.startsWith('${who}')).click()`); await p.until(`!!document.querySelector('.roster-table')`, `${who} is in`); };
  await p.go(s.base + '/staff');
  await p.until(`location.pathname === '/login'`);
  await shot('login');
  await p.click('Sign In');
  await p.until(`location.pathname === '/staff' && !!document.querySelector('.sidebar')`, 'back where the visitor wanted to go');
  await shot('staff');
  // The shared component
  for (let i = 0; i < 5; i++) await p.click('More');
  await p.click('Check the rules');
  await p.until(`document.querySelector('.panel strong').textContent === 'Too long: split this shift'`, 'a long shift');
  await p.click('Change');
  await p.until(`document.querySelector('.panel').textContent.includes('9 hours')`);
  await p.click('Less'); await p.click('Check the rules');
  await p.until(`document.querySelector('.panel strong').textContent === 'Allowed, with a 30-minute break'`, 'a shift that is allowed');
  // The staff: search, a new one, a change, away and back
  await p.type('[aria-label=Search]', 'ventil');
  await p.until(`document.querySelectorAll('.staff-card').length === 2`, 'the search');
  await p.type('[aria-label=Search]', '');
  await p.click('+ Add Employee');
  await p.until(`!!document.querySelector('.modal-card')`);
  await p.type('[name=name]', 'Nia <New>'); await p.type('[name=email]', 'elena@shiftgrid.example'); await p.type('[name=title]', 'Nurse'); await p.type('[name=rate]', '33.5');
  await p.click('Save Employee');
  await p.until(`document.querySelector('.modal-card .alert-danger')?.textContent.includes('already')`, 'an address that is taken');
  await p.type('[name=email]', 'nia@shiftgrid.example');
  await p.click('Save Employee');
  await p.until(`document.querySelector('${card('Nia <New>')}')?.textContent.includes('$33.50/h')`, 'a new employee');
  await p.click('Deactivate', card('Nia <New>'));
  await p.until(`!!document.querySelector('${card('Nia <New>')}.inactive')`, 'somebody left');
  // The week: the rules, a new shift, a change, publishing
  await p.click('▦Weekly Roster');
  await p.until(`!!document.querySelector('.roster-table')`);
  await shot('week');
  await p.click('+', cell('Elena Vance', 'Mon'));
  await p.until(`!!document.querySelector('.modal-card')`);
  await p.type('[name=first]', '09:00');
  await p.until(`document.querySelector('.modal-card .alert-danger')?.textContent.includes('Overlaps')`, 'the rules say no');
  check(await p.js(`document.querySelector('.modal-card [type=submit]').disabled`), 'it cannot be saved');
  await shot('shift');
  await p.click('Cancel');
  await p.click('+', cell('Elena Vance', 'Sat'));
  await p.until(`!!document.querySelector('.modal-card')`);
  await p.type('[name=notes]', 'By the test');
  await p.js(`document.querySelector('.modal-card form').requestSubmit()`);
  await p.until(`document.querySelector('${cell('Elena Vance', 'Sat')}').textContent.includes('By the test') && !document.querySelector('.modal-card')`, 'a new shift, and the form is closed');
  await p.js(`document.querySelector('${cell('Elena Vance', 'Sat')} .shift-pill').click()`);
  await p.until(`!!document.querySelector('.modal-card')`);
  await p.click('Delete');
  await p.until(`!document.querySelector('${cell('Elena Vance', 'Sat')}').textContent.includes('By the test')`, 'a shift less');
  await p.click('⚡ Auto-Fill Open Shifts');
  await p.until(`!!document.querySelector('.alert-ok a')`);
  await p.until(`document.querySelectorAll('.shift-open').length < 5`, 'open shifts are filled while the page is open');
  await p.js(`[...document.querySelectorAll('button')].find(b => b.textContent.startsWith('✓ Publish')).click()`);
  await toast('Published');
  await p.until(`!document.querySelector('.shift-draft')`, 'no drafts any more');
  await p.click('ICU');
  await p.until(`document.querySelectorAll('tbody tr').length === 4`, 'one department');
  await p.click('All Depts');
  await p.click('Coverage');
  await p.until(`document.querySelectorAll('.cov-card').length === 7`, 'the other view');
  await shot('coverage');
  await p.click('Grid');
  await p.click('Next →');
  await p.until(`location.search.startsWith('?week=') && document.querySelectorAll('tbody .shift-pill').length === 0`, 'the next week is empty');
  await p.click('⧉ Copy Prev Week');
  await p.until(`document.querySelectorAll('tbody .shift-pill').length > 40`, 'a copy of the week before');
  // Payroll
  await p.click('◩Budget & Payroll');
  await p.until(`!!document.querySelector('.budget-row')`);
  await p.click('⤓ Export Payroll CSV');
  await p.until(`document.querySelector('.req-card')?.textContent.includes('12 employees are in the file')`, 'the file is ready');
  await shot('payroll');
  await p.click('Open');
  await p.until(`!!document.querySelector('.job-box a')`);
  const file = await p.js(`document.querySelector('.job-box a').getAttribute('href')`);
  check((await p.js(`fetch('${file}').then(r => r.text())`)).startsWith('Employee,Department,Job,Rate'), 'the file');
  same((await ask(s, file, { headers: { Cookie: marcus } })).status, 404, "somebody else's file");
  // Staff ask, a lead decides
  await enter('Priya Nair');
  same([await p.has('+ New Shift'), await p.has('Budget & Payroll', '.sidebar'), await p.has('Admin', '.sidebar-tools'), await p.has('Staff View')], [false, false, false, true], 'what staff see');
  await shot('staff-view');
  await p.click('⇄Swaps & Time Off1');
  await p.until(`!!document.querySelector('[name=swap_reason]')`);
  same(await p.js(`document.querySelectorAll('.req-card').length`), 1, 'only their own request');
  await p.type('[name=reason]', 'A trip');
  await p.type('[name=last]', '2020-01-01');
  await p.click('Submit Time-Off Request');
  await p.until(`document.querySelector('.alert-danger')?.textContent.includes('before the first')`, 'wrong days are said');
  await p.type('[name=last]', '2035-01-01');
  await p.click('Submit Time-Off Request');
  await p.until(`document.querySelectorAll('.req-card').length === 2`, 'the request is in');
  await enter('Marcus Reyes');
  same([await p.has('+ New Shift'), await p.has('Budget & Payroll', '.sidebar'), await p.has('Admin', '.sidebar-tools')], [true, true, false], 'what a lead sees');
  await p.go(s.base + '/requests');
  await shot('requests');
  await p.click('Approve', '.req-card[data-who="Priya Nair"]');
  await toast('The days off are approved');
  await p.click('Reject', '.req-card[data-who="Priya Nair"]');
  await toast('The swap is rejected');
  await p.until(`document.querySelector('.nav-badge').textContent === '3'`, 'the number in the menu follows');
  await p.click('All');
  await p.until(`document.querySelector('.req-card[data-who="Priya Nair"]').textContent.includes('Reviewed by Marcus Reyes')`, 'who decided');
  await p.click('☾ Switch to Dark');
  await shot('requests-dark');
  await p.go(s.base + '/staff');
  check(!(await p.has('+ Add Employee')), 'a lead changes no employees');
  // Who is made inactive is signed out
  await rpc(s, A + 'Staff.set_active', [4, false], elena);
  same((await rpc(s, A + 'Shifts.load_week', [''], devon)).status, 401, 'who left is signed out');
  same(p.errors.filter(e => !/404/.test(e)), [], 'no errors in the browser');
  await c.close();
}
await s.stop();
done('demo: roster');
