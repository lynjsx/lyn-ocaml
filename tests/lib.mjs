// What the tests in this folder share: a server on a free port, requests, and a headless Chrome.
import { spawn } from 'node:child_process';
import fs from 'node:fs';
import http from 'node:http';
import net from 'node:net';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

export const ROOT = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');
export const LYNO = process.env.LYNO || path.join(ROOT, '_build/default/bin/main.exe');
export const TMP = path.join(ROOT, 'build/tmp');
export const running = new Set();
fs.mkdirSync(TMP, { recursive: true });
export const sleep = ms => new Promise(r => setTimeout(r, ms));

/** Writes an app into build/tmp/<name>: { 'ui/pages/index.lyno': '...' } */
export function app(name, files, config = {}) {
  const dir = path.join(TMP, name);
  fs.rmSync(dir, { recursive: true, force: true });
  for (const [file, text] of Object.entries({ 'lyn.json': JSON.stringify({ name, ...config }), ...files })) {
    fs.mkdirSync(path.dirname(path.join(dir, file)), { recursive: true });
    fs.writeFileSync(path.join(dir, file), text);
  }
  return dir;
}

export function run(args, options = {}) {
  return new Promise(done => {
    const p = spawn(options.bin || LYNO, args, { cwd: options.cwd || ROOT, env: { ...process.env, ...options.env } });
    let out = '';
    running.add(p);
    p.stdout.on('data', d => out += d);
    p.stderr.on('data', d => out += d);
    p.on('close', code => { running.delete(p); done({ code, out }); });
  });
}

const given = new Set();
const somebodyAt = port => new Promise(r => { const c = net.connect(port, '127.0.0.1', () => { c.destroy(); r(true); }); c.on('error', () => r(false)); });
/** A port where nobody listens, another one each time: the tests of another project may run beside these. It is below
    those that a computer gives to its outgoing connections. */
export async function freePort() {
  for (;;) {
    const port = 20000 + Math.floor(Math.random() * 12000);
    if (!given.has(port) && !await somebodyAt(port)) { given.add(port); return port; }
  }
}

// A test that stops half-way leaves no server and no Chrome on their ports for the next one
process.on('exit', () => running.forEach(p => p.kill()));
for (const signal of ['SIGINT', 'SIGTERM', 'SIGHUP']) process.on(signal, () => process.exit(1));

export async function serve(dir, port, options = {}) {
  const p = spawn(options.bin || LYNO, options.args || ['serve', dir, '--port', String(port)], { cwd: options.cwd || ROOT, env: { ...process.env, ...options.env } });
  running.add(p);
  const s = { port, base: `http://127.0.0.1:${port}`, log: '', process: p, ended: null };
  p.stdout.on('data', d => s.log += d);
  p.stderr.on('data', d => s.log += d);
  const closed = new Promise(r => p.on('close', code => { s.ended = code; running.delete(p); r(); }));
  s.stop = async () => { if (s.ended === null) p.kill('SIGTERM'); await closed; };
  // 20 s; under make coverage (BISECT_FILE) the program is put together more slowly
  for (let i = 0; i < (process.env.BISECT_FILE ? 3600 : 400); i++) {
    if (s.ended !== null) throw new Error(`the server of ${dir} ended with ${s.ended}:\n${s.log}`);
    // "Listening" too: the answer could come from another server on that port
    if (s.log.includes('Listening on')) try { await ask(s, '/_lyn/health'); return s; } catch { /* not yet */ }
    await sleep(50);
  }
  await s.stop();
  throw new Error(`the server of ${dir} doesn't answer:\n${s.log}`);
}

/** A request with any header, also Host, which fetch() doesn't let through */
export function ask(s, url, { method = 'GET', headers = {}, body } = {}) {
  return new Promise((done, fail) => {
    const r = http.request({ host: '127.0.0.1', port: s.port, path: url, method, headers, agent: false, timeout: 30000 }, res => {
      if (/event-stream/.test(res.headers['content-type'])) { done({ status: res.statusCode, headers: res.headers, text: '', cookie: '' }); r.destroy(); return; } // it wouldn't end
      const parts = [];
      res.on('data', d => parts.push(d));
      res.on('end', () => {
        const text = Buffer.concat(parts).toString();
        let json; try { json = JSON.parse(text); } catch { /* not JSON */ }
        done({ status: res.statusCode, headers: res.headers, text, json, cookie: (res.headers['set-cookie'] || []).map(c => c.split(';')[0]).join('; ') });
      });
    });
    // which request, and the end of what the server said: a connection closed without an answer says nothing else
    r.on('error', e => fail(new Error(`${method} ${url}: ${e.message}${s.log ? '\n--- the server said, at the end:\n' + s.log.slice(-3000) : ''}`)));
    r.on('timeout', () => r.destroy(new Error('no answer within 30 s')));
    r.end(body);
  });
}

export const rpc = (s, fn, args = [], cookie = '', headers = {}) => ask(s, '/_lyn/rpc', {
  method: 'POST', body: JSON.stringify({ fn, args }),
  headers: { 'Content-Type': 'application/json', 'X-Lyn-Rpc': '1', ...(cookie ? { Cookie: cookie } : {}), ...headers },
});

// CHROME=none: no browser, as on a computer without one (not in CI)
const CHROME = process.env.CHROME === 'none' && !process.env.CI ? undefined : [process.env.CHROME, '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome', '/usr/bin/google-chrome', '/usr/bin/chromium', '/usr/bin/chromium-browser'].find(f => f && fs.existsSync(f));

/** A headless Chrome, or null when there is none on this computer; in CI that is an error, so nothing is left out unseen */
export async function chrome(port) {
  if (!CHROME) {
    if (process.env.CI) throw new Error('There is no Chrome: set CHROME to its path');
    console.log('  no Chrome here: what needs a browser is LEFT OUT');
    return null;
  }
  const dir = fs.mkdtempSync(path.join(TMP, 'chrome-'));
  const p = spawn(CHROME, ['--headless=new', `--remote-debugging-port=${port}`, `--user-data-dir=${dir}`, '--no-first-run', '--disable-gpu', '--disable-background-networking', '--disable-background-timer-throttling', '--disable-renderer-backgrounding', 'about:blank'], { stdio: 'ignore' });
  running.add(p);
  const sockets = [], closed = new Promise(r => p.on('close', () => { running.delete(p); r(); }));
  for (let i = 0; ; i++) {
    try { await fetch(`http://127.0.0.1:${port}/json/version`); break; } catch { if (i > 600) throw new Error('Chrome does not start'); await sleep(100); }
  }
  return {
    async page() {
      const t = await (await fetch(`http://127.0.0.1:${port}/json/new?about:blank`, { method: 'PUT' })).json();
      const ws = new WebSocket(t.webSocketDebuggerUrl);
      sockets.push(ws);
      await new Promise(r => ws.addEventListener('open', r));
      let id = 0;
      const waiting = new Map(), errors = [], loads = [];
      const send = (method, params = {}) => new Promise(r => { waiting.set(++id, r); ws.send(JSON.stringify({ id, method, params })); });
      ws.addEventListener('message', m => {
        const d = JSON.parse(m.data);
        if (d.id) { waiting.get(d.id)?.(d); waiting.delete(d.id); }
        else if (d.method === 'Runtime.exceptionThrown') errors.push(d.params.exceptionDetails.exception?.description || d.params.exceptionDetails.text);
        else if (d.method === 'Runtime.consoleAPICalled' && d.params.type === 'error') errors.push(d.params.args.map(a => a.value ?? a.description).join(' '));
        else if (d.method === 'Page.loadEventFired') loads.splice(0).forEach(r => r());
      });
      await send('Runtime.enable');
      await send('Page.enable');
      if (process.env.SLOW) { // SLOW=10 finds tests that only pass on a fast computer
        await send('Emulation.setCPUThrottlingRate', { rate: Number(process.env.SLOW) });
        await send('Network.enable');
        await send('Network.emulateNetworkConditions', { offline: false, latency: 10 * process.env.SLOW, downloadThroughput: -1, uploadThroughput: -1 });
      }
      // A page that a link brought is there a moment before its buttons work
      await send('Page.addScriptToEvaluateOnNewDocument', { source: `addEventListener('lyn:navigate', e => queueMicrotask(() => { window.onItsWay = !e.defaultPrevented; }), true); addEventListener('lyn:navigated', () => { window.onItsWay = false; }, true);` });
      const js = async e => {
        const { result: r, error } = await send('Runtime.evaluate', { expression: e, awaitPromise: true, returnByValue: true });
        if (!r) throw Object.assign(new Error(error.message), { leaving: true }); // the page went away while it was asked
        if (r.exceptionDetails) throw new Error(r.exceptionDetails.exception?.description || r.exceptionDetails.text);
        return r.result.value;
      };
      return {
        errors, js,
        async go(url) { const l = new Promise(r => loads.push(r)); await send('Page.navigate', { url }); await l; },
        /** Clicks the first button or link with this text (or title), inside `within` */
        click: (text, within = 'body') => js(`(() => { const all = [...document.querySelectorAll(${JSON.stringify(within)} + ' :is(button,a,label,article)')];
          const b = all.find(b => b.textContent.trim() === ${JSON.stringify(text)} || b.title === ${JSON.stringify(text)}); if (!b) throw new Error('nothing to click: ' + ${JSON.stringify(text)}); b.click(); })()`),
        /** Types into, or chooses in, what the selector finds */
        type: (selector, value) => js(`(() => { const i = document.querySelector(${JSON.stringify(selector)}); if (!i) throw new Error('no ' + ${JSON.stringify(selector)});
          i.value = ${JSON.stringify(String(value))}; i.dispatchEvent(new Event('input', { bubbles: true })); i.dispatchEvent(new Event('change', { bubbles: true })); })()`),
        /** Drags one element onto another, as a mouse would */
        drag: (from, to) => js(`(async () => { const a = document.querySelector(${JSON.stringify(from)}), b = document.querySelector(${JSON.stringify(to)}), d = new DataTransfer();
          const say = (el, type) => el.dispatchEvent(new DragEvent(type, { bubbles: true, cancelable: true, dataTransfer: d }));
          say(a, 'dragstart'); await 0; say(b, 'dragover'); await 0; say(b, 'drop'); say(a, 'dragend'); })()`),
        has: (text, selector = 'body') => js(`(document.querySelector(${JSON.stringify(selector)})?.innerText || '').includes(${JSON.stringify(text)})`),
        async shot(file, width = 1280, height = 900) {
          await send('Emulation.setDeviceMetricsOverride', { width, height, deviceScaleFactor: 1, mobile: false });
          fs.writeFileSync(file, Buffer.from((await send('Page.captureScreenshot')).result.data, 'base64'));
        },
        /** Who the browser is for the server: a cookie as ask() gives it, or '' for nobody */
        async as(s, cookie) {
          await send('Network.clearBrowserCookies');
          if (cookie) { const i = cookie.indexOf('='); await send('Network.setCookie', { url: s.base, name: cookie.slice(0, i), value: cookie.slice(i + 1), httpOnly: true }); }
        },
        /** Waits until the page is loaded, so that its buttons work, and the expression is true */
        async until(e, what = e) { for (let i = 0; i < 200; i++) { try { if (await js(`document.readyState === 'complete' && !window.onItsWay && !!(${e})`)) return; } catch (x) { if (!x.leaving) throw x; } await sleep(25); } throw new Error(`never came true: ${what}`); },
      };
    },
    async close() {
      sockets.forEach(ws => ws.close());
      p.kill();
      await closed;
      // Chrome's other processes end a little later and may still write
      for (let i = 0; i < 40; i++) { try { fs.rmSync(dir, { recursive: true, force: true }); return; } catch { await sleep(100); } }
    },
  };
}

let passed = 0;
const failures = [];
export function check(ok, what, detail = '') {
  if (ok) { passed++; return true; }
  failures.push(what);
  console.log(`  FAIL ${what}${detail === '' ? '' : `\n       ${typeof detail === 'string' ? detail : JSON.stringify(detail)}`}`);
  return false;
}
export const same = (got, want, what) => check(JSON.stringify(got) === JSON.stringify(want), what, `got  ${JSON.stringify(got)}\n       want ${JSON.stringify(want)}`);
export function done(title) {
  console.log(`${title}: ${passed} passed, ${failures.length} failed`);
  process.exitCode = failures.length ? 1 : 0;
}
