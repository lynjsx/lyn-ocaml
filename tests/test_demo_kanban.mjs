// The sprint board in a real browser: as a visitor, and as each role
import { serve, run, ask, rpc, chrome, check, same, done, ROOT, TMP, freePort } from './lib.mjs';
import fs from 'node:fs';
import path from 'node:path';

const dir = path.join(ROOT, 'examples/kanban'), A = 'Ui.Actions.';
const t = await run(['test', dir]);
check(t.code === 0, 'its own tests', t.out);
const store = path.join(TMP, 'kanban-store');
fs.rmSync(store, { recursive: true, force: true });
const s = await serve(dir, await freePort(), { env: { DATABASE: ':memory:', STORAGE: store } });
const html = { headers: { Accept: 'text/html' } };

// Nobody: every page leads to the sign-in page, every function says no
for (const u of ['/', '/sprints', '/team', '/insights', '/jobs/1']) { const r = await ask(s, u, html); same([r.status, (r.headers.location || '').split('?')[0]], [303, '/login'], `${u} without signing in`); }
for (const u of ['/api/files/1', '/api/exports/1']) same((await ask(s, u)).status, 401, `${u} without signing in`);
const functions = { [A + 'Tasks.load_board']: ['SFL'], [A + 'Tasks.open_task']: [1], [A + 'Tasks.create_task']: [1, 1, 0, 'x'], [A + 'Tasks.move_task']: [1, 1, 0], [A + 'Tasks.save_task']: [1, 'a', '', 1, 0, 'low', 'bug', 1, 0, '', ''],
  [A + 'Tasks.delete_task']: [1], [A + 'Tasks.add_check']: [1, 'a'], [A + 'Tasks.tick_check']: [1, 1], [A + 'Tasks.add_comment']: [1, 'a'], [A + 'Tasks.save_column']: [1, 0, 'a', '#000000', 0],
  [A + 'Sprints.create_sprint']: [1, 'a', '', '2026-01-01', '2026-01-02'], [A + 'Sprints.set_status']: [2, 'completed'], [A + 'Sprints.schedule_task']: [1, 2], [A + 'Work.start_balance']: [1], [A + 'Work.start_export']: [1],
  [A + 'Work.run_clock']: [], [A + 'Work.job_progress']: [1], [A + 'Team.load_team']: [], [A + 'Team.send_digest']: ['a@b.example'], 'Ui.Components.Size_check.check_task_size': [3], 'Ui.Pages.Insights.activity': [], 'Ui.Pages.Insights.my_jobs': [], [A + 'Account.sign_out']: [] };
for (const [f, args] of Object.entries(functions)) same((await rpc(s, f, args)).status, 401, `${f} without signing in`);

const login = async (who) => { const r = await rpc(s, A + 'Account.sign_in', [`${who}@sprintflow.example`, 'demo1234']); same(r.status, 200, `${who} signs in`); return r.cookie; };
same((await rpc(s, A + 'Account.sign_in', ['maya@sprintflow.example', 'wrong'])).status, 422, 'a wrong password');
const maya = await login('maya'), devon = await login('devon'), aria = await login('aria'), leo = await login('leo');
const denied = async (cookie, who, list) => { for (const f of list) same((await rpc(s, A + f, functions[A + f], cookie)).status, 403, `${f} by ${who}`); };
await denied(leo, 'a viewer', ['Tasks.create_task', 'Tasks.move_task', 'Tasks.save_task', 'Tasks.delete_task', 'Tasks.add_check', 'Tasks.tick_check', 'Tasks.add_comment', 'Tasks.save_column', 'Sprints.create_sprint', 'Sprints.set_status', 'Sprints.schedule_task', 'Work.start_balance', 'Work.start_export', 'Work.run_clock', 'Team.send_digest']);
await denied(aria, 'a developer', ['Tasks.delete_task', 'Tasks.save_column', 'Sprints.create_sprint', 'Sprints.set_status', 'Work.start_balance', 'Work.start_export', 'Team.send_digest']);
for (const [c, who, st] of [[leo, 'a viewer', 403], [aria, 'a developer', 403], [devon, 'a lead', 200]]) same((await ask(s, '/insights', { headers: { ...html.headers, Cookie: c } })).status, st, `the insights for ${who}`);
for (const [c, who, st] of [[devon, 'a lead', 403], [maya, 'an admin', 200]]) same((await ask(s, '/_lyn/admin', { headers: { ...html.headers, Cookie: c } })).status, st, `the admin page for ${who}`);
for (const [args, what] of [[['', 1, 0, ''], 'no title'], [[1, 6, 0, 'x'], "another project's column"], [[1, 1, 4, 'x'], "another project's sprint"]]) check((await rpc(s, A + 'Tasks.create_task', args, maya)).status >= 400, `create_task refuses ${what}`);

const c = await chrome(await freePort());
if (c) {
  const p = await c.page();
  const shots = process.env.SHOTS, shot = async n => { if (shots) await p.shot(path.join(shots, `kanban-${n}.png`)); };
  const column = name => `[data-col="${name}"]`, card = code => `[data-task="${code}"]`;
  const open = async (url, cookie) => { await p.go('about:blank'); await p.as(s, cookie); await p.go(s.base + url); };
  // A visitor signs in
  await p.go(s.base + '/sprints');
  await p.until(`location.pathname === '/login'`);
  await shot('login');
  await p.type('[type=password]', 'nope');
  await p.click('Sign In');
  await p.until(`document.querySelector('.alert-danger')?.textContent.includes('wrong')`, 'a wrong password is said');
  await p.type('[type=password]', 'demo1234');
  await p.click('Sign In');
  await p.until(`location.pathname === '/sprints' && !!document.querySelector('.sidebar')`, 'back where the visitor wanted to go');
  await p.click('Kanban Board'.replace(/^/, '◫'));
  await p.until(`!!document.querySelector('.kanban-board')`);
  await shot('board');
  // Filters
  await p.click('Urgent');
  await p.until(`document.querySelectorAll('.task-card').length === 3`, 'the filter on urgent');
  await p.click('All Priorities');
  await p.type('[aria-label=Search]', 'sfl-1');
  await p.until(`[...document.querySelectorAll('.task-code')].every(e => e.textContent.startsWith('SFL-1')) && document.querySelectorAll('.task-card').length === 6`, 'the search');
  await p.type('[aria-label=Search]', '');
  await p.type('[aria-label=Sprint]', 'backlog');
  await p.until(`document.querySelectorAll('.task-card').length === 2`, 'the backlog only');
  await p.type('[aria-label=Sprint]', 'all');
  // Drag and drop, and the buttons
  await p.drag(card('SFL-1'), column('Review'));
  await p.until(`!!document.querySelector('${column('Review')} ${card('SFL-1')}')`, 'a card in another column');
  await p.until(`document.querySelector('.toast')?.textContent.includes('Moved SFL-1 to Review')`, 'what happened');
  await p.drag(card('SFL-1'), card('SFL-4'));
  await p.until(`document.querySelector('${column('Review')} article').dataset.task === 'SFL-1'`, 'a card before another');
  await p.click('Move left', card('SFL-1'));
  await p.until(`!!document.querySelector('${column('In Progress')} ${card('SFL-1')}')`, 'the button to the left');
  // Quick add, the drawer, a file, a comment
  await p.click('+ New Task');
  await p.until(`!!document.querySelector('[name=quick]')`);
  await p.type('[name=quick]', 'Try <b>it</b>');
  await p.click('Add');
  await p.until(`document.querySelector('${column('Todo')}').textContent.includes('Try <b>it</b>')`, 'a new card');
  await p.js(`document.querySelector('${card('SFL-15')}').click()`);
  await p.until(`!!document.querySelector('.drawer-panel')`, 'the drawer');
  await shot('drawer');
  await p.type('[name=step]', 'First step');
  await p.js(`document.querySelector('[name=step]').form.requestSubmit()`);
  await p.until(`document.querySelector('.checklist').textContent.includes('First step')`, 'a step');
  await p.js(`document.querySelector('.checklist input').click()`);
  await p.until(`!!document.querySelector('.check-row.done') && !!document.querySelector('${card('SFL-15')} .meta-done')`, 'it is done');
  await p.type('[name=comment]', 'Well done');
  await p.click('Post');
  await p.until(`document.querySelector('.comment-list').textContent.includes('Maya Lin')`, 'a comment');
  await p.js(`(() => { const d = new DataTransfer(); d.items.add(new File(['hello'], 'note.txt', { type: 'text/plain' })); const i = document.querySelector('[name=file]'); i.files = d.files; i.dispatchEvent(new Event('change', { bubbles: true })); })()`);
  await p.until(`document.querySelector('.att-list')?.textContent.includes('note.txt')`, 'a file');
  same(await p.js(`fetch(document.querySelector('.att-item').href).then(r => r.text())`), 'hello', 'the file comes back');
  await p.type('[name=title]', 'Tried it');
  await p.type('[name=priority]', 'high');
  await p.type('[name=points]', '5');
  await p.type('[name=assignee]', '4');
  await p.click('Save Changes');
  await p.until(`!document.querySelector('.drawer-panel') && document.querySelector('${card('SFL-15')}').textContent.includes('Tried it') && document.querySelector('${card('SFL-15')} .pts-pill').textContent === '5pt'`, 'the task is saved');
  await p.js(`window.confirm = () => true; document.querySelector('${card('SFL-15')}').click()`);
  await p.until(`!!document.querySelector('.drawer-panel')`);
  await p.click('Delete Task');
  await p.until(`!document.querySelector('${card('SFL-15')}')`, 'the task is gone');
  // Columns
  await p.click('+ Add Column');
  await p.until(`!!document.querySelector('.modal-card')`);
  await p.type('.modal-card [name=name]', 'Testing');
  await p.type('.modal-card [name=most]', '2');
  await p.click('Create Column');
  await p.until(`document.querySelector('${column('Testing')} .col-count')?.textContent === '0/2'`, 'a new column');
  // The theme, and that it stays from page to page
  await p.click('☾ Dark Theme');
  await p.click('⟳Sprints & Backlog');
  await p.until(`!!document.querySelector('.sprint-stack')`);
  check(await p.js(`!!document.querySelector('.dark .sprint-stack')`), 'the dark theme stays');
  await shot('sprints-dark');
  await p.click('☀ Light Theme');
  await shot('sprints');
  await p.drag(card('SFL-9'), '[data-sprint="Sprint 16 - Scale"]');
  await p.until(`!!document.querySelector('[data-sprint="Sprint 16 - Scale"] ${card('SFL-9')}')`, 'a task in a sprint');
  await p.click('+ New Sprint');
  await p.until(`!!document.querySelector('.modal-card')`);
  await p.type('.modal-card [name=name]', 'Sprint 17');
  await p.type('.modal-card [name=last]', '2020-01-01');
  await p.click('Create Sprint');
  await p.until(`document.querySelector('.modal-card .alert-danger')?.textContent.includes('before the start')`, 'a wrong end is said');
  await p.type('.modal-card [name=last]', '2030-01-01');
  await p.click('Create Sprint');
  await p.until(`!!document.querySelector('[data-sprint="Sprint 17"]')`, 'a new sprint');
  await p.click('Complete Sprint');
  await p.until(`!document.querySelector('.sprint-stack').innerText.includes('Complete Sprint')`, 'the sprint is over');
  await p.click('⚡ Auto-Balance Unassigned');
  await p.until(`!!document.querySelector('.alert-ok a')`);
  await p.click('Follow it');
  await p.until(`document.querySelector('.job-box')?.textContent.includes('Gave ') && document.querySelector('.job-box').textContent.includes('100%')`, 'the job is followed to its end');
  await shot('job');
  // The insights, and the shared component
  await p.click('◩Insights & Clock');
  await p.until(`!!document.querySelector('.bar-list')`);
  for (let i = 0; i < 7; i++) await p.click('More');
  await p.until(`document.querySelector('.page .panel').textContent.includes('8 points')`, 'eight points');
  await p.click('Check the size');
  await p.until(`document.querySelector('.page .panel strong').textContent === 'Split this task'`, 'the server says what it thinks');
  await p.click('Change');
  await p.until(`document.querySelector('.page .panel').textContent.includes('8 points')`, 'and is asked again');
  await p.click('Less'); await p.click('Check the size');
  await p.until(`document.querySelector('.page .panel strong').textContent === 'Fits in one sprint'`, 'a small task');
  await p.click('⤓ Export Project CSV');
  await p.until(`document.body.innerText.includes('Export as CSV (100%)')`, 'the export is ready');
  await p.click('▶ Run Now');
  await p.until(`document.querySelector('.activity-list').textContent.includes('Clock')`, 'what the clock does');
  await shot('insights');
  await p.click('Inspect');
  await p.until(`!!document.querySelector('.job-box a')`);
  const file = await p.js(`document.querySelector('.job-box a').getAttribute('href')`);
  check((await p.js(`fetch('${file}').then(r => r.text())`)).startsWith('Code,Title,Column'), 'the file of the export');
  same((await ask(s, file, { headers: { Cookie: devon } })).status, 404, "somebody else's export");
  same((await rpc(s, A + 'Work.job_progress', [Number(file.split('/').pop())], devon)).status, 404, "somebody else's job");
  // The team
  await p.click('◎Team & Digest');
  await p.until(`document.querySelectorAll('.team-grid article').length === 6`);
  await shot('team');
  await p.click('✉ Send Digest Email');
  await p.until(`document.querySelector('.toast')?.textContent.includes('Sent the digest to maya@')`, 'the digest');
  await p.click('Sign Out');
  await p.until(`location.pathname === '/login'`, 'signing out');
  // Each role sees what it may do
  const sees = { maya: [true, true, true], devon: [true, true, true], aria: [false, true, false], leo: [false, false, false] };
  for (const [who, want] of Object.entries(sees)) {
    await open('/login', '');
    await p.js(`[...document.querySelectorAll('.demo-btn')].find(b => b.textContent.toLowerCase().startsWith('${who}')).click()`);
    await p.until(`!!document.querySelector('.kanban-board')`, `${who} signs in with the button`);
    same([await p.has('+ Add Column'), await p.has('+ New Task'), await p.has('Insights & Clock', '.sidebar')], want, `what ${who} sees`);
    same(await p.has('Admin', '.sidebar-tools'), who === 'maya', `the link to the admin page for ${who}`);
    await p.js(`document.querySelector('${card('SFL-2')}').click()`);
    await p.until(`!!document.querySelector('.drawer-panel')`);
    same([await p.has('Save Changes'), await p.has('Delete Task')], [who !== 'leo', who === 'maya' || who === 'devon'], `the drawer for ${who}`);
    if (who === 'leo') await shot('viewer');
  }
  // What somebody else does shows by itself
  await rpc(s, A + 'Tasks.create_task', [1, 1, 0, 'From elsewhere'], devon);
  await p.until(`document.querySelector('.kanban-board').textContent.includes('From elsewhere')`, 'a change by somebody else');
  await open('/nothing-here', maya);
  check(await p.has('404 - Page Not Found'), 'a page that is not there');
  same(p.errors.filter(e => !/404/.test(e)), [], 'no errors in the browser');
  await c.close();
}
await s.stop();
done('demo: kanban');
