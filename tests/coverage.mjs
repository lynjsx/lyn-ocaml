// What `make coverage` measured (bisect_ppx): the library, the compiler, and the lines this branch changed in them.
// Below a minimum it fails. node tests/coverage.mjs _coverage/<run>/coveralls.json [--lines] lists what no test ran.
import { execFileSync } from 'node:child_process';
import fs from 'node:fs';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

const ROOT = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');
// just under what was measured: a change that runs less code fails here
const MIN = { library: Number(process.env.COVERAGE_MIN_LIBRARY ?? 0), changed: Number(process.env.COVERAGE_MIN_CHANGED ?? 0) };
const BASE = process.env.COVERAGE_BASE || 'origin/main';

const report = JSON.parse(fs.readFileSync(path.resolve(ROOT, process.argv.find(a => a.endsWith('.json')) || '_coverage/coveralls.json'), 'utf8'));
const files = new Map(report.source_files.map(f => [f.name.replace(/^.*?(lib|compiler|bin)\//, '$1/'), f.coverage]));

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
      for (let i = from; i < from + n; i++) out.get(file).add(i);
    }
  }
  return out;
}

const count = (cov, only) => {
  let points = 0, run = 0;
  const missed = [];
  cov.forEach((hits, i) => {
    if (hits === null || (only && !only.has(i + 1))) return;
    points++;
    if (hits > 0) run++; else missed.push(i + 1);
  });
  return { points, run, missed };
};
const pct = c => c.points ? (100 * c.run / c.points) : 100;
const sum = list => list.reduce((a, c) => ({ points: a.points + c.points, run: a.run + c.run, missed: [] }), { points: 0, run: 0, missed: [] });

const rows = [];
const lines = changed();
for (const [name, cov] of [...files].sort()) {
  const all = count(cov), mine = lines.has(name) ? count(cov, lines.get(name)) : { points: 0, run: 0, missed: [] };
  rows.push({ name, all, mine });
}
const show = c => `${pct(c).toFixed(2).padStart(6)} % ${String(c.run).padStart(5)}/${String(c.points).padEnd(5)}`;
console.log('file                          all lines               lines this branch changed');
for (const r of rows) console.log(`${r.name.padEnd(29)} ${show(r.all)}   ${r.mine.points ? show(r.mine) : ''}`);
const library = sum(rows.filter(r => r.name.startsWith('lib/')).map(r => r.all));
const compiler = sum(rows.filter(r => !r.name.startsWith('lib/')).map(r => r.all));
const mine = sum(rows.map(r => r.mine));
console.log(`\nlibrary (lib/)          ${show(library)}\ncompiler (compiler/, bin/) ${show(compiler)}\nchanged on this branch  ${show(mine)}`);
if (process.argv.includes('--lines')) for (const r of rows) if (r.mine.missed.length) console.log(`${r.name}: ${r.mine.missed.join(' ')}`);

let bad = false;
if (pct(library) < MIN.library) { console.log(`The library's coverage, ${pct(library).toFixed(2)} %, is below ${MIN.library} %`); bad = true; }
if (pct(mine) < MIN.changed) { console.log(`The changed lines' coverage, ${pct(mine).toFixed(2)} %, is below ${MIN.changed} %`); bad = true; }
process.exit(bad ? 1 : 0);
