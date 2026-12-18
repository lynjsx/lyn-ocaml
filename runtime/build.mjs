// Minifies the browser runtime and writes lib/runtime_assets.ml, so that an app's program has it inside and needs no
// Node.js. Run it after a change in runtime/: npm install, then node runtime/build.mjs
import { createHash } from 'node:crypto';
import { mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { createRequire } from 'node:module';

// terser is in package.json's devDependencies (NODE_PATH works too)
const { minify } = createRequire(import.meta.url)('terser');
const here = dirname(fileURLToPath(import.meta.url));
const FILES = ['lyn', 'nav', 'hmr', 'ocaml', 'blocks', 'components', 'context', 'live', 'call', 'server'];
const OPTIONS = { ecma: 2020, compress: { passes: 2 }, mangle: true, format: { comments: false } };

mkdirSync(join(here, 'dist'), { recursive: true });
const sources = {};
const out = [];
for (const name of FILES) {
  const source = readFileSync(join(here, name + '.js'), 'utf8');
  sources[name + '.js'] = createHash('sha256').update(source).digest('hex');
  const { code } = await minify(source, OPTIONS);
  const text = (name === 'lyn' ? '/*! Lyn runtime | MIT | https://github.com/lynjsx/lyn-ocaml */\n' : '') + code + '\n';
  if (text.includes('|lynasset}')) throw new Error(name + ': the text ends the OCaml string it goes in');
  writeFileSync(join(here, 'dist', name + '.js'), text);
  out.push(`  ("${name}.js", {lynasset|${text}|lynasset});`);
  console.log(`${name}.js ${source.length} -> ${text.length} bytes`);
}
writeFileSync(join(here, 'dist', 'manifest.json'), JSON.stringify({ sources }, null, 2) + '\n');
writeFileSync(join(dirname(here), 'lib', 'runtime_assets.ml'), `(* Made by runtime/build.mjs from runtime/*.js: change those, not this *)\n\nlet files = [\n${out.join('\n')}\n]\n`);
