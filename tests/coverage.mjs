// What `make coverage` measured with bisect_ppx: the library, the compiler, and the code this branch changed in
// them. bisect_ppx counts points (each expression a branch can reach); a line counts only when every point on it
// ran. Both are shown; below a minimum of points it fails.
//   node tests/coverage.mjs _coverage/<run> [--lines] [--points]
//   --lines lists the changed lines with a point no test ran; --points shows each such point, where it is in its line
import { execFileSync } from 'node:child_process';
import fs from 'node:fs';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

const ROOT = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');
// just under what was measured: a change that runs less code fails here
const MIN = { library: Number(process.env.COVERAGE_MIN_LIBRARY ?? 0), changed: Number(process.env.COVERAGE_MIN_CHANGED ?? 0) };
const BASE = process.env.COVERAGE_BASE || 'origin/main';
const dir = path.resolve(ROOT, process.argv.slice(2).find(a => !a.startsWith('--')) || '_coverage');

/** bisect*.coverage: "BISECT-COVERAGE-4 <files> (<len> <name> <n> <offsets...> <n> <counts...>)*", added up */
const points = new Map(); // file -> { offsets, counts }
const dropped = []; // a source measured with other points than the first time: made from another version of it
for (const f of fs.readdirSync(dir).filter(f => f.endsWith('.coverage'))) {
  const text = fs.readFileSync(path.join(dir, f), 'latin1');
  let i = 0;
  const word = () => { while (text[i] === ' ') i++; const j = text.indexOf(' ', i); const w = text.slice(i, j < 0 ? undefined : j); i = j < 0 ? text.length : j; return w; };
  if (word() !== 'BISECT-COVERAGE-4') continue;
  const files = Number(word());
  for (let k = 0; k < files; k++) {
    const len = Number(word()); i++;
    const name = text.slice(i, i + len).replace(/^.*?(lib|compiler|bin)\//, '$1/'); i += len;
    const offsets = Array.from({ length: Number(word()) }, () => Number(word()));
    const counts = Array.from({ length: Number(word()) }, () => Number(word()));
    const had = points.get(name);
    if (had && had.offsets.length === offsets.length) counts.forEach((c, n) => had.counts[n] += c);
    else if (!had) points.set(name, { offsets, counts });
    else dropped.push(`${f}: ${name} (${offsets.length} points, not ${had.offsets.length})`);
  }
}
if (!points.size) { console.log(`No coverage files in ${dir}`); process.exit(1); }
if (dropped.length) console.log(`Left out, measured from another version of the source:\n  ${dropped.join('\n  ')}`);

/** The lines of each file that this branch added or changed, from git diff */
function changed() {
  const base = execFileSync('git', ['merge-base', BASE, 'HEAD'], { cwd: ROOT }).toString().trim();
  const diff = execFileSync('git', ['diff', '-U0', base, '--', 'lib', 'compiler', 'bin'], { cwd: ROOT, maxBuffer: 64 << 20 }).toString();
  const out = new Map();
  let file = null;
  for (const line of diff.split('\n')) {
    const f = line.match(/^\+\+\+ b\/(.*)/);
    if (f) { file = f[1]; continue; }
    const h = line.match(/^@@ -\d+(?:,\d+)? \+(\d+)(?:,(\d+))? @@/);
    if (h && file) {
      const from = Number(h[1]), n = h[2] === undefined ? 1 : Number(h[2]);
      if (!out.has(file)) out.set(file, new Set());
      for (let k = from; k < from + n; k++) out.get(file).add(k);
    }
  }
  return out;
}
const mine = changed();

const rows = [];
for (const [name, { offsets, counts }] of [...points].sort()) {
  // made by dune (lib/shared_ui.ml and others): in _build
  const source = [path.join(ROOT, name), path.join(ROOT, '_build/default', name)].filter(f => fs.existsSync(f)).map(f => fs.readFileSync(f, 'latin1'))[0] ?? '';
  const starts = [0];
  for (let k = 0; k < source.length; k++) if (source[k] === '\n') starts.push(k + 1);
  const lineOf = o => { let lo = 0, hi = starts.length - 1; while (lo < hi) { const m = (lo + hi + 1) >> 1; if (starts[m] <= o) lo = m; else hi = m - 1; } return lo + 1; };
  const r = { name, points: 0, run: 0, lines: new Map(), minePoints: 0, mineRun: 0, missed: new Set(), where: [] };
  offsets.forEach((o, n) => {
    const line = lineOf(o), ran = counts[n] > 0, isMine = mine.get(name)?.has(line);
    r.points++; if (ran) r.run++;
    r.lines.set(line, (r.lines.get(line) ?? true) && ran);
    if (isMine) { r.minePoints++; if (ran) r.mineRun++; else { r.missed.add(line); r.where.push(`${name}:${line}:${o - starts[line - 1]}: ${source.slice(o, o + 60).split('\n')[0]}`); } }
  });
  r.lineCount = r.lines.size; r.linesRun = [...r.lines.values()].filter(Boolean).length;
  r.mineLines = [...r.lines.keys()].filter(l => mine.get(name)?.has(l)); r.mineLinesRun = r.mineLines.filter(l => r.lines.get(l)).length;
  rows.push(r);
}
const pct = (a, b) => (b ? 100 * a / b : 100);
const col = (a, b) => `${pct(a, b).toFixed(2).padStart(6)} % ${String(a).padStart(5)}/${String(b).padEnd(5)}`;
console.log(`${'file'.padEnd(26)} ${'points'.padEnd(22)} ${'lines'.padEnd(22)} | changed: ${'points'.padEnd(22)} lines`);
for (const r of rows) console.log(`${r.name.padEnd(26)} ${col(r.run, r.points)} ${col(r.linesRun, r.lineCount)} | ${r.minePoints ? `${col(r.mineRun, r.minePoints)} ${col(r.mineLinesRun, r.mineLines.length)}` : ''}`);
const total = list => list.reduce((a, r) => ({ p: a.p + r.points, pr: a.pr + r.run, l: a.l + r.lineCount, lr: a.lr + r.linesRun, mp: a.mp + r.minePoints, mpr: a.mpr + r.mineRun, ml: a.ml + r.mineLines.length, mlr: a.mlr + r.mineLinesRun }), { p: 0, pr: 0, l: 0, lr: 0, mp: 0, mpr: 0, ml: 0, mlr: 0 });
const lib = total(rows.filter(r => r.name.startsWith('lib/'))), comp = total(rows.filter(r => !r.name.startsWith('lib/'))), all = total(rows);
console.log(`\n${'library (lib/)'.padEnd(26)} ${col(lib.pr, lib.p)} ${col(lib.lr, lib.l)}`);
console.log(`${'compiler (compiler/, bin/)'.padEnd(26)} ${col(comp.pr, comp.p)} ${col(comp.lr, comp.l)}`);
console.log(`${'changed on this branch'.padEnd(26)} ${col(all.mpr, all.mp)} ${col(all.mlr, all.ml)}`);
if (process.argv.includes('--lines')) for (const r of rows) if (r.missed.size) console.log(`${r.name}: ${[...r.missed].sort((a, b) => a - b).join(' ')}`);
if (process.argv.includes('--points')) for (const r of rows) for (const w of r.where) console.log(w);

let bad = false;
if (pct(lib.pr, lib.p) < MIN.library) { console.log(`The library's coverage, ${pct(lib.pr, lib.p).toFixed(2)} % of points, is below ${MIN.library} %`); bad = true; }
if (pct(all.mpr, all.mp) < MIN.changed) { console.log(`The changed code's coverage, ${pct(all.mpr, all.mp).toFixed(2)} % of points, is below ${MIN.changed} %`); bad = true; }
process.exit(bad ? 1 : 0);
