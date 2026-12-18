// lyno lsp: what an editor gets, also for text that isn't saved
import { spawn } from 'node:child_process';
import fs from 'node:fs';
import path from 'node:path';
import { pathToFileURL } from 'node:url';
import { LYNO, app, check, done, running, same, sleep } from './lib.mjs';

const good = `[@route "GET", "/"]\nlet Index () =\n  <h1>Tea é</h1>\n`;
const dir = app('lsp app', { 'ui/pages/index.lyno': good, 'prices.ml': 'let tea = 4\n' });
const uri = f => pathToFileURL(path.join(dir, f)).href;
const p = spawn(LYNO, ['lsp'], { stdio: ['pipe', 'pipe', 'inherit'] });
running.add(p);
const closed = new Promise(r => p.on('close', code => { running.delete(p); r(code); }));
let left = Buffer.alloc(0);
const messages = [], shown = {};
p.stdout.on('data', d => {
  left = Buffer.concat([left, d]);
  for (;;) {
    const m = left.toString('latin1').match(/^Content-Length: (\d+)\r\n\r\n/);
    if (!m || left.length < m[0].length + Number(m[1])) return;
    const j = JSON.parse(left.subarray(m[0].length, m[0].length + Number(m[1])).toString());
    left = left.subarray(m[0].length + Number(m[1]));
    messages.push(j);
    if (j.method) shown[path.basename(decodeURI(j.params.uri))] = j.params.diagnostics;
  }
});
const tell = m => { const b = Buffer.from(JSON.stringify({ jsonrpc: '2.0', ...m })); p.stdin.write(`Content-Length: ${b.length}\r\n\r\n`); p.stdin.write(b); };
const until = async (f, what) => { for (let i = 0; i < 400; i++) { if (f()) return check(true, what); await sleep(25); } check(false, what, { shown, messages }); };
const doc = (method, f, more) => tell({ method: `textDocument/${method}`, params: { textDocument: { uri: uri(f), ...more?.doc }, ...more } });

tell({ id: 1, method: 'initialize', params: {} });
await until(() => messages.find(m => m.id === 1)?.result.capabilities.textDocumentSync.change === 1, 'it starts');
tell({ method: 'initialized', params: {} });
doc('didOpen', 'ui/pages/index.lyno', { doc: { text: good } });
doc('didChange', 'ui/pages/index.lyno', { contentChanges: [{ text: good + 'let more = Prices.tee\n' }] });
await until(() => shown['index.lyno']?.length === 1, 'a mistake in text that is not saved');
const d = shown['index.lyno']?.[0];
check(d?.range.start.line === 3 && /tee/.test(d.message), 'at its line', d);
same(fs.readFileSync(path.join(dir, 'ui/pages/index.lyno'), 'utf8'), good, 'the file stays as it is');
doc('didOpen', 'prices.ml', { doc: { text: 'let tea = 4\nlet tee = 5\n' } });
await until(() => shown['index.lyno']?.length === 0, 'another open file makes it right');
doc('didClose', 'prices.ml');
await until(() => shown['index.lyno']?.length === 1, 'and what is on the disk counts again');
doc('didChange', 'ui/pages/index.lyno', { contentChanges: [{ text: '[@route "GET", "/"]\nlet Index () =\n  <h1>Tea</h2>\n' }] });
await until(() => shown['index.lyno']?.[0]?.range.start.line === 2, 'a tag that closes another');
tell({ id: 2, method: 'textDocument/hover', params: {} });
await until(() => messages.find(m => m.id === 2)?.error.code === -32601, 'what it does not do');
tell({ id: 3, method: 'shutdown' });
await until(() => messages.some(m => m.id === 3), 'shutdown');
tell({ method: 'exit' });
same(await closed, 0, 'it ends');
done('editors');
