// The cooperative in a real browser: as a visitor, as an applicant, and as each role
import { serve, run, ask, rpc, chrome, check, same, done, ROOT, freePort } from './lib.mjs';
import path from 'node:path';

const dir = path.join(ROOT, 'examples/coop'), A = 'Ui.Actions.';
const t = await run(['test', dir]);
check(t.code === 0, 'its own tests', t.out);
const s = await serve(dir, await freePort(), { env: { DATABASE: ':memory:' } });
const html = { headers: { Accept: 'text/html' } };
const as = cookie => ({ headers: { ...html.headers, Cookie: cookie } });

const pages = ['/', '/balances', '/savings', '/loans', '/appliances', '/store', '/raffles', '/approvals', '/employees', '/board', '/petty-cash'];
const desk = ['/approvals', '/employees', '/board', '/petty-cash'];
for (const u of [...pages, '/pending']) { const r = await ask(s, u, html); same([r.status, (r.headers.location || '').split('?')[0]], [303, '/login'], `${u} without signing in`); }
same((await ask(s, '/export/ledger.csv')).status, 401, 'the ledger without signing in');
const functions = { 'Account.sign_out': [null], 'Account.my_application': [null], 'Overview.load_dashboard': [null], 'Overview.load_balances': [null], 'Overview.load_badges': [null], 'Deposits.load_savings': [null], 'Deposits.deposit': [0, 'savings', 10000, ''], 'Deposits.withdraw': ['savings', 10000, ''], 'Deposits.transfer': ['savings', 'capital', 10000],
  'Credit.load_loans': [null], 'Credit.quote': [1, 2000000, 12], 'Credit.apply': [2, 500000, 3, 'a', [1]], 'Credit.answer_co_maker': [3, true], 'Credit.repay': [1, true], 'Mart.load_store': [null], 'Mart.place_order': [[[6, 1]], 'cash', '', 12, 0, 0], 'Draws.load_raffles': [null] };
const staff = { 'Deposits.post_dividends': [2.5, 4.5], 'Credit.review': [1, true], 'Credit.pay_out': [1], 'Mart.hand_over': [1], 'Mart.add_product': ['a', 'a', 'Groceries', 200, 200, 1], 'Draws.new_raffle': ['a', '', '2030-01-01', 'a'], 'Draws.give_tickets': [1, 1, 1, 'a'], 'Draws.give_to_all': [1], 'Draws.draw': [1],
  'Fund.load_fund': [null], 'Fund.ask': ['a', 'a', 10000, 'a', ''], 'Fund.decide': [3, true], 'Fund.hand_out': [3], 'Fund.settle': [2, 100, 'a'], 'Fund.refill': [10000, ''], 'Desk.load_desk': [null], 'Desk.decide_member': [7, true], 'Desk.load_staff': [null], 'Desk.add_terms': ['a', 'a', 5.5, false], 'Council.load_board': [null] };
const board = { 'Credit.vote_loan': [3, true], 'Council.vote': [2, true], 'Council.propose': ['a', 'a', 'a'], 'Desk.set_role': [3, 'staff', 'a', 0] };
for (const [f, args] of Object.entries({ ...functions, ...staff, ...board })) same((await rpc(s, A + f, args)).status, 401, `${f} without signing in`);
same((await rpc(s, 'Ui.Components.Co_maker_check.check_co_maker', [5000])).status, 401, 'the co-maker check without signing in');

const login = async who => { const r = await rpc(s, A + 'Account.sign_in', [`${who}@coop.example`, 'coop1234']); same(r.status, 200, `${who} signs in`); return r.cookie; };
const elena = await login('elena'), marco = await login('marco'), carla = await login('carla'), sofia = await login('sofia'), lia = await login('lia');
const denied = async (cookie, who, list) => { for (const [f, args] of Object.entries(list)) same((await rpc(s, A + f, args, cookie)).status, 403, `${f} by ${who}`); };
const { 'Account.sign_out': _1, 'Account.my_application': _2, ...members } = functions;
await denied(lia, 'an applicant', { ...members, ...staff, ...board });
await denied(carla, 'a member', { ...staff, ...board });
await denied(marco, 'staff', board);
for (const u of pages.slice(1)) same((await ask(s, u, as(lia))).status, 403, `${u} for an applicant`);
same((await ask(s, '/', as(lia))).headers.location, '/pending', 'an applicant goes to their application');
for (const u of pages) { same((await ask(s, u, as(carla))).status, desk.includes(u) ? 403 : 200, `${u} for a member`); same((await ask(s, u, as(marco))).status, 200, `${u} for staff`); same((await ask(s, u, as(elena))).status, 200, `${u} for the chair`); }

// Nothing of others reaches a member
const text = async (u, c) => (await ask(s, u, as(c))).text;
check(!(await text('/store', carla)).includes('Sofia Cruz</td>') && !(await text('/store', carla)).includes('"41 Shaw'), "a member doesn't get the orders of others");
check((await text('/store', marco)).includes('Sofia Cruz</td>'), 'the staff does');
check(!(await text('/', sofia)).includes('LN-0003 to the board') === false, 'the staff sees what happens');
check(!(await text('/', carla)).includes('LN-0003 to the board'), "a member doesn't");
check(!(await text('/employees', marco)).includes('₱32,000.00') && (await text('/employees', elena)).includes('₱32,000.00'), 'salaries go only to the board');
check(/There is no such loan/.test((await rpc(s, A + 'Credit.repay', [1, true], marco)).text), "somebody else's loan");
check((await rpc(s, A + 'Deposits.deposit', [2, 'savings', 10000, ''], carla)).status === 403, "somebody else's account");
const csv = await ask(s, '/export/ledger.csv', as(carla));
check(/attachment/.test(csv.headers['content-disposition']) && csv.text.includes('LN-0001') && !csv.text.includes('OPENING'), "the ledger has one's own entries");
same((await ask(s, '/api/v1/loan-quote?principal=3000000&months=6')).json.monthly, 517645, 'a quote for other programs');
same((await ask(s, '/api/v1/loan-quote?principal=1&months=6')).status, 422, 'a quote that cannot be');
same((await ask(s, '/api/v1/products')).json.length, 8, 'products for other programs');
same([(await ask(s, '/_lyn/admin', as(elena))).status, (await ask(s, '/_lyn/admin', as(marco))).status], [200, 403], 'the console is for the board');

const c = await chrome(await freePort());
if (c) {
  const p = await c.page();
  const shots = process.env.SHOTS, shot = async n => { if (shots) await p.shot(path.join(shots, `coop-${n}.png`)); };
  const said = (t, what = t) => p.until(`document.querySelector('.alert-success')?.textContent.includes(${JSON.stringify(t)})`, what);
  const wrong = (t, what = t) => p.until(`document.querySelector('.alert-danger')?.textContent.includes(${JSON.stringify(t)})`, what);
  const enter = async who => { await p.go('about:blank'); await p.as(s, ''); await p.go(s.base + '/login'); await p.js(`[...document.querySelectorAll('.demo-btn')].find(b => b.textContent.startsWith('${who}')).click()`); await p.until(`document.querySelector('.user-chip-name')?.textContent === '${who}'`, `${who} is in`); };
  const visit = async (u, wait = '.content') => { await p.js(`document.querySelector('.sidebar a[href="${u}"]').click()`); await p.until(`location.pathname === '${u}' && !!document.querySelector('.sidebar a[href="${u}"][aria-current=page]') && !!document.querySelector('${wait}')`, `${u} opens`); };
  const choose = (selector, value) => p.js(`(() => { const e = document.querySelector(${JSON.stringify(selector)}); e.value = ${JSON.stringify(String(value))}; e.dispatchEvent(new Event('change', { bubbles: true })); })()`);
  const row = t => `[...document.querySelectorAll('tr')].find(r => r.textContent.includes(${JSON.stringify(t)}))`;
  const inRow = (t, button) => p.js(`[...${row(t)}.querySelectorAll('button')].find(b => b.textContent.trim() === ${JSON.stringify(button)}).click()`);
  const menu = () => p.js(`[...document.querySelectorAll('.nav-link')].map(a => a.getAttribute('href'))`);

  // A visitor applies, and waits
  await p.go(s.base + '/loans');
  await p.until(`location.pathname === '/login'`);
  await shot('login');
  await p.type('[name=email]', 'elena@coop.example'); await p.type('[name=password]', 'wrong'); await p.click('Sign In');
  await wrong('is wrong', 'a wrong password');
  await p.click('Apply for Coop Membership');
  await p.until(`!!document.querySelector('[name=pledge]')`);
  await shot('signup');
  await p.type('[name=name]', 'Nia <New>'); await p.type('[name=email]', 'carla@coop.example'); await p.type('[name=password]', 'longenough'); await p.type('[name=pledge]', '2500.50');
  await p.js(`document.querySelector('form').noValidate = true`);
  await p.click('Submit Membership Application');
  await wrong('already', 'an address that is taken');
  await p.type('[name=email]', 'nia@coop.example'); await p.click('Submit Membership Application');
  await p.until(`location.pathname === '/pending' && document.body.innerText.includes('₱2,500.50')`, 'the application');
  await shot('pending');

  // A member
  await enter('Carla Mendoza');
  same(await menu(), pages.filter(u => !desk.includes(u)), 'the menu of a member');
  await shot('dashboard-member');
  await p.click('Accept');
  await said('You are a co-maker now');
  await p.until(`!document.querySelector('.nav-pill')`, 'the number in the menu follows');
  await visit('/loans');
  for (let i = 0; i < 4; i++) await p.click('More');
  await p.click('Ask the co-op');
  await p.until(`[...document.querySelectorAll('.card strong')].some(e => e.textContent === 'This loan needs a co-maker')`, 'the shared component');
  await p.click('Change');
  await p.until(`document.body.innerText.includes('₱5,000 to borrow')`);
  await p.type('[name=principal]', '10000'); await p.type('[name=months]', '6');
  await p.click('Compute Live Quote');
  await p.until(`document.querySelector('.quote')?.textContent.includes('₱1,725.48')`, 'a quote');
  await p.type('[name=purpose]', 'A desk');
  await choose('[name=first]', 2);
  await p.click('Submit Loan Application');
  await wrong('needs 2 co-makers');
  await choose('[name=second]', 6);
  await p.click('Submit Loan Application');
  await said('Your application is LN-0004');
  await p.click('Pay via Savings');
  await said('Paid ₱5,176.4');
  await shot('loans');
  await visit('/savings');
  same(await p.js(`[!!document.querySelector('[name=who]'), !!document.querySelector('[name=savings_rate]')]`), [false, false], "a member's forms");
  await p.type('[name=amount]', '250.75'); await p.click('Post Deposit');
  await said('The deposit is recorded');
  await p.until(`${row('DEP-')}?.textContent.includes('₱250.75')`, 'the entry');
  await p.type('[name=out]', '999999'); await p.click('Withdraw');
  await wrong('is needed', 'too much');
  await p.click('Transfer Now');
  await said('The transfer is done');
  await shot('savings');
  await visit('/balances');
  await p.click('Time Deposit');
  await p.until(`document.querySelector('.content').innerText.includes('Showing 1 entries')`, 'one account');
  await shot('balances');
  check((await p.js(`fetch(document.querySelector('a[href$=".csv"]').getAttribute('href')).then(r => r.text())`)).startsWith('Date,Reference,Account'), 'the file');
  await visit('/store');
  await p.click('Groceries');
  await p.until(`document.querySelectorAll('tr[data-sku]').length === 2`, 'one kind of goods');
  await p.click('+ Cart', 'tr[data-sku="GRO-OIL-05"]'); await p.click('+ Cart', 'tr[data-sku="GRO-OIL-05"]'); await p.click('+ Cart', 'tr[data-sku="GRO-RICE-25"]');
  await p.until(`document.querySelector('.topbar').innerText.includes('Cart: 3')`);
  await p.js(`document.querySelector('[aria-label^="One less: Coop Harvest"]').click()`);
  await p.until(`document.querySelector('form').innerText.includes('₱1,965.00')`, 'the total');
  await choose('[name=payment]', 'cash'); await choose('[name=delivery]', 'delivery');
  await p.type('[name=address]', '1 Main St');
  await shot('store');
  await p.js(`document.querySelector('form').requestSubmit()`);
  await said('Your order is ORD-0003');
  same(await p.js(`document.querySelector('tr[data-sku="GRO-OIL-05"] td:nth-child(3)').textContent`), '41', 'the stock');
  await visit('/appliances');
  await p.js(`[...${row('TurboWash')}.querySelectorAll('button')][0].click()`);
  await p.type('[name=down]', '1800');
  await p.click('Preview Installment');
  await p.until(`document.querySelector('.quote')?.textContent.includes('₱1,375.00')`, 'the installment');
  await choose('[name=maker]', 2);
  await p.click('Apply for Appliance Loan');
  await said('ORD-0004');
  await shot('appliances');
  await visit('/raffles');
  check(!(await p.has('Draw Winner')), "a member doesn't draw");

  // The staff
  await enter('Marco Reyes');
  same(await menu(), pages, 'the menu of the staff');
  check(!(await p.has('Admin', '.sidebar-footer')), 'no console for the staff');
  await visit('/loans');
  await inRow('₱15,000.00', 'Accept');
  await said('You are a co-maker now');
  await visit('/approvals');
  await shot('approvals');
  await inRow('COOP-008', 'Approve & Activate');
  await said('The member is in');
  await inRow('LN-0005', 'Approve');
  await said('The review is recorded');
  await inRow('LN-0005', 'Disburse Funds');
  await said('The loan is paid out');
  check(!(await p.has('Vote Approve')), 'the staff has no vote');
  await inRow('PCV-003', 'Approve'); await said('The voucher is approved');
  await inRow('PCV-003', 'Disburse'); await said('handed out');
  await visit('/petty-cash');
  await p.until(`document.querySelector('.topbar').innerText.includes('₱16,050.00')`, 'the fund');
  await inRow('PCV-003', 'Liquidate');
  await p.until(`!!document.querySelector('[name=spent]')`);
  await p.type('[name=spent]', '2000'); await p.type('[name=bill]', 'OR-1'); await p.click('Settle Voucher');
  await p.until(`document.querySelector('.topbar').innerText.includes('₱16,450.00')`, 'what is left comes back');
  await p.type('[name=payee]', 'Courier'); await p.type('[name=purpose]', 'A parcel'); await p.click('Submit Voucher');
  await said("somebody else's approval");
  check((await p.js(`${row('PCV-004')}.innerText`)).includes('somebody else decides'), 'not their own voucher');
  await p.type('input[name=refill]', '9000'); await p.click('Replenish Fund');
  await wrong('at most', 'the ceiling');
  await shot('petty-cash');
  await visit('/store');
  await inRow('ORD-0003', 'Mark Completed');
  await said('handed over');
  await visit('/raffles');
  await p.click('Bulk Issue (₱5k/stub)');
  await said('Gave');
  await p.click('🎲 Draw Winner');
  await said(' wins ');
  await shot('raffles');
  await visit('/employees');
  check(!(await p.has('Monthly Salary')), 'no salaries for the staff');
  await p.type('[name=name]', 'Educational Loan'); await p.click('Save Loan Config');
  await p.until(`!!${row('EDU')}`, 'a new loan product');
  await p.type('input[name=item]', 'Coffee'); await p.click('Add Store Item');
  await said('The product is in the store');
  await visit('/savings');
  await p.click('Distribute Interest & Dividends');
  await said('of interest and dividends');
  check(await p.js(`[...document.querySelectorAll('button')].find(b => b.textContent.startsWith('Distribute')).disabled`), 'once a year');

  // The board
  await enter('David Lim');
  await visit('/board');
  await p.js(`[...document.querySelectorAll('[data-queue=loans] button')].find(b => b.textContent === 'Approve').click()`);
  await said('Your vote is recorded');
  await p.until(`${row('LN-0003')}.innerText.includes('Approved')`, 'a quorum');
  await p.type('[name=title]', 'A <motion>'); await p.type('[name=summary]', 'Because'); await p.click('File Motion');
  await p.until(`${row('RES-04')}?.innerText.includes('You voted')`, 'a motion');
  await shot('board');
  await visit('/employees');
  await choose('[name=who]', 3); await p.type('[name=title]', 'Cashier'); await p.type('[name=salary]', '21000'); await p.click('Save Role');
  await p.until(`${row('Cashier')}?.innerText.includes('₱21,000.00')`, 'a new role');
  await shot('employees');
  same((await ask(s, '/approvals', as(carla))).status, 200, 'and it counts at once');
  // Who was accepted is a member now
  await p.go('about:blank'); await p.as(s, ''); await p.go(s.base + '/login');
  await p.type('[name=email]', 'nia@coop.example'); await p.type('[name=password]', 'longenough'); await p.click('Sign In');
  await p.until(`document.querySelector('.user-chip-name')?.textContent === 'Nia <New>' && document.querySelector('.topbar').innerText.includes('₱2,')`, 'the new member');
  await p.go(s.base + '/nowhere');
  check(await p.has('404 - Page Not Found'), 'a page that is not there');
  same(p.errors.filter(e => !/404|401|422/.test(e)), [], 'no errors in the browser');
  await c.close();
}
await s.stop();
done('demo: coop');
