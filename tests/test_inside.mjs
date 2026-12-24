// tests/inside: Studio's and the Admin Console's own functions, called from OCaml (lyno test) one input at a time
import fs from 'node:fs';
import path from 'node:path';
import { TMP, check, done, run, same } from './lib.mjs';

// a temporary folder of their own: what a test makes there, it removes
const temp = path.join(TMP, 'inside-tmp');
fs.rmSync(temp, { recursive: true, force: true });
fs.mkdirSync(temp);
const r = await run(['test', 'tests/inside'], { env: { TMPDIR: temp } });
console.log(r.out.trim().split('\n').filter(l => !l.startsWith('ok')).join('\n'));
const cases = r.out.split('\n').filter(l => l.startsWith('ok ') || l.startsWith('FAIL'));
check(r.code === 0 && cases.length > 0 && cases.every(l => l.startsWith('ok ')), `lyno test tests/inside: ${cases.length} cases`, r.out);
same(fs.readdirSync(temp), [], 'and nothing of them is left in the temporary folder');
fs.rmSync(temp, { recursive: true, force: true });
done('inside');
