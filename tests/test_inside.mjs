// tests/inside: Studio's and the Admin Console's own functions, called from OCaml (lyno test) one input at a time
import { check, done, run } from './lib.mjs';

const r = await run(['test', 'tests/inside']);
console.log(r.out.trim().split('\n').filter(l => !l.startsWith('ok')).join('\n'));
const cases = r.out.split('\n').filter(l => l.startsWith('ok ') || l.startsWith('FAIL'));
check(r.code === 0 && cases.length > 0 && cases.every(l => l.startsWith('ok ')), `lyno test tests/inside: ${cases.length} cases`, r.out);
done('inside');
