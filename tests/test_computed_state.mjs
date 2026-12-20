// State that the component's body computes works like an ordinary variable: each case is written both ways, and the
// page, what is sent with it and what a click makes of it are the same. node tests/test_computed_state.mjs
import { app, ask, check, chrome, done, run, same, serve } from './lib.mjs';

const plus = '<button id="b" onClick={fun _ -> incr n}>+</button>';
const out = x => `<div><p id="o">{${x}}</p>${plus}</div>`;
const S = 'secret ()';
// name: [with state, with ordinary variables, what is on the page after 0, 1, 2, ... clicks]
const cases = {
  if_else: [`let level = state "low" in level := if !n > 1 then "high" else "low"; ${out('!level')}`, `let level = if !n > 1 then "high" else "low" in ${out('level')}`, ['low', 'low', 'high']],
  only_if: [`let level = state "low" in if !n > 1 then level := "high"; ${out('level')}`, `let level = "low" in let level = if !n > 1 then "high" else level in ${out('level')}`, ['low', 'low', 'high']],
  branches: [`let level = state "" in (if !n > 1 then level := "high" else if !n = 1 then level := "mid" else level := "low"); ${out('!level')}`,
    `let level = if !n > 1 then "high" else if !n = 1 then "mid" else "low" in ${out('level')}`, ['low', 'mid', 'high']],
  matching: [`let level = state "low" in (match !n with 0 -> () | 1 -> level := "one" | k -> level := "k" ^ string_of_int k); ${out('!level')}`,
    `let level = "low" in let level = match !n with 0 -> level | 1 -> "one" | k -> "k" ^ string_of_int k in ${out('level')}`, ['low', 'one', 'k2']],
  no_dependency: [`let level = state "low" in level := String.uppercase_ascii "fixed"; ${out('!level')}`, `let level = String.uppercase_ascii "fixed" in ${out('level')}`, ['FIXED', 'FIXED']],
  chain: [`let twice = state 0 in let label = state "" in twice := !n * 2; label := Printf.sprintf "%d!" !twice; ${out('!label')}`,
    `let twice = !n * 2 in let label = Printf.sprintf "%d!" twice in ${out('label')}`, ['0!', '2!', '4!']],
  steps: [`let total = state 1 in total := !total + !n; incr total; if !n = 2 then decr total; ${out('!total')}`,
    `let total = 1 in let total = total + !n in let total = total + 1 in let total = if !n = 2 then total - 1 else total in ${out('total')}`, ['2', '3', '3']],
  several: [`let a = state "x" in let b = state 1 in if !n > 0 then (a := "y;"; (* ; *) b := String.length !a + !n) else incr b; ${out('!a ^ string_of_int !b')}`, null, ['x2', 'y;3', 'y;4']],
  unit_let: [`let level = state "low" in let () = if !n > 1 then level := "high" in ${out('!level')}`, `let level = "low" in let level = if !n > 1 then "high" else level in ${out('level')}`, ['low', 'low', 'high']],
  same_name: [`let level = state "low" in let level = if !n > 1 then "high" else !level in ${out('level')}`, `let level = "low" in let level = if !n > 1 then "high" else level in ${out('level')}`, ['low', 'low', 'high']],
  in_a_branch: [`let level = state "low" in if !n = 1 then <div><p id="o">one</p>${plus}</div> else (level := string_of_int !n; ${out('!level')})`, null, ['0', 'one', '2']],
  in_a_function: [`let level = state "low" in level := (if !n > 1 then "high" else "low"); let show k = k ^ !level in ${out('show "is "')}`, `let level = if !n > 1 then "high" else "low" in let show k = k ^ level in ${out('show "is "')}`, ['is low', 'is low', 'is high']],
  lists: [`let shown = state [] in shown := List.filter (fun x -> x > !n) [ 1; 2; 3 ]; ${out('String.concat "," (List.map string_of_int !shown)')}`, `let shown = List.filter (fun x -> x > !n) [ 1; 2; 3 ] in ${out('String.concat "," (List.map string_of_int shown)')}`, ['1,2,3', '2,3', '3']],
};
// What only a branch reads that the server rules out stays there: asked for as a guest and as an admin
const keep = {
  by_the_server: [`let level = state "no" in if admin then level := ${S}; ${out('!level')}`, `let level = if admin then ${S} else "no" in ${out('level')}`],
  with_state: [`let level = state "no" in if admin && !n > 0 then level := ${S}; ${out('!level')}`, `let level = "no" in let level = if admin && !n > 0 then ${S} else level in ${out('level')}`],
  inside: [`let level = state "no" in (if !n > 0 then if admin then level := ${S}); ${out('!level')}`, `let level = "no" in let level = if !n > 0 then (if admin then ${S} else level) else level in ${out('level')}`],
  first_value: [`let level = state (${S}) in level := (if admin then !level else "no"); ${out('!level')}`, `let level = ${S} in let level = if admin then level else "no" in ${out('level')}`],
  renamed: [`let level = state (${S}) in let level = if admin then !level else "no" in ${out('level')}`, `let level = ${S} in let level = if admin then level else "no" in ${out('level')}`],
  beside_another: [`let a = state "no" in let b = state 0 in if admin then (a := ${S}; b := 1) else b := 2; ${out('!a ^ string_of_int !b')}`, null],
};

const page = (url, body) => `[@route "GET", "/${url}"]
let Page ?(admin = false) () =
  let n = state 0 in
  let secret () = Vault.secret "x" in
  ${body}
`;
const files = { 'vault.ml': 'let secret name = "SEC" ^ "RET-" ^ name\n' };
for (const [n, [computed, plain]] of Object.entries({ ...cases, ...keep })) {
  files[`ui/a/${n}.lyno`] = page(`a/${n}`, computed);
  if (plain) files[`ui/b/${n}.lyno`] = page(`b/${n}`, plain);
}
const dir = app('computed', files);
const compiled = await run(['check', dir]);
if (!check(compiled.code === 0, 'the cases compile', compiled.out)) { done('computed state'); process.exit(); }
const s = await serve(dir, 8786);
const get = async url => (await ask(s, url, { headers: { Accept: 'text/html' } })).text;
// the page without what is of one file or one request: its name, the numbers in the code's names, the nonce
const bare = html => html.slice(html.indexOf('<body>')).replace(/ nonce="[^"]*"/g, '').replace(/(data-pe-(?:id|state)=")\w+/g, '$1').replace(/Ui\.[AB]\./g, '').replace(/\/[ab]\//g, '/').replace(/([a-z]\w*?)_\d+/g, '$1').replace(/\bx\d+/g, 'x').replace(/\bz\d+/g, 'z')
  .replace(/\n\/\/# source.*$/gm, '').replace(/"c\d+"/g, '"c"');
for (const [n, [, plain, want]] of Object.entries(cases)) {
  const html = await get(`/a/${n}`);
  check(html.includes(`<p id="o">${want[0]}</p>`) || new RegExp(`<p id="o">(<!--.*?-->)?${want[0].replace(/[!.]/g, '\\$&')}`).test(html), `${n}: the server makes the first page`, html.match(/<p id="o">.*?<\/p>/)?.[0]);
  if (plain) same(bare(html), bare(await get(`/b/${n}`)), `${n}: the same page and the same code as with an ordinary variable`);
}
const fixed = await get('/a/no_dependency');
check(!/uppercase|low/i.test(fixed.slice(fixed.indexOf('<body>')).replace(/<!--.*?-->/g, '')), 'what depends on no state is worked out on the server, one time');
for (const [n, [, plain]] of Object.entries(keep)) {
  const guest = await get(`/a/${n}`), admin = await get(`/a/${n}?admin=1`);
  check(guest.includes('id="o"') && !guest.includes('SECRET-'), `${n}: a guest's page doesn't have it`, guest.match(/<script type="application\/json"[^]*?<\/script>/)?.[0]);
  check(admin.includes('SECRET-x'), `${n}: an admin's page does`);
  if (plain) for (const q of ['', '?admin=1']) same(bare(await get(`/a/${n}${q}`)), bare(await get(`/b/${n}${q}`)), `${n}${q}: as with an ordinary variable`);
}
const c = await chrome(8787);
if (c) {
  const p = await c.page();
  for (const [n, [, plain, want]] of Object.entries(cases)) for (const side of plain ? ['a', 'b'] : ['a']) {
    await p.go(`${s.base}/${side}/${n}`);
    const got = [await p.js(`document.querySelector('#o').textContent`)];
    for (let i = 1; i < want.length; i++) { await p.js(`document.querySelector('#b').click()`); got.push(await p.js(`document.querySelector('#o').textContent`)); }
    same(got, want, `${side}/${n}: after each click`);
  }
  same(p.errors, [], 'no errors in the browser');
  await c.close();
}
await s.stop();

// ---- what is refused, at its line ----
const two = name => new RegExp(`^ui/page\\.lyno:6: state variable "${name}" is computed in the component body and also changed in an event handler\\. Change it in one place: compute it in the body, or let handlers change it and compute a second variable from it$`, 'm');
const here = /^ui\/page\.lyno:6: `level` can't be computed here/m;
const button = x => `<button onClick={fun _ -> incr n; ${x}}>{level}</button>`;
const wrong = [
  ['computed, and changed in a handler', 'let level = state "low" in', `level := if !n > 1 then "high" else "low"; ${button('level := "x"')}`, two('level')],
  ['and changed in a function', 'let level = state "low" in let put v = level := v in', `if !n > 1 then level := "high"; ${button('put "x"')}`, two('level')],
  ['the name given to another value, and changed in a handler', 'let level = state "low" in', `let level = if !n > 1 then "high" else !level in ${button('level := "x"')}`, two('level')],
  ['a context', 'let level = context "level" "low" in', `level := "high"; ${button('()')}`, /^ui\/page\.lyno:6: .*do it in a handler/m],
  ['a context, in let ()', 'let level = context "level" "low" in', `let () = level := "high" in ${button('()')}`, /^ui\/page\.lyno:6: .*do it in a handler/m],
  ['a live value', 'let level = live "x" (Server.now ()) in', `level := "high"; ${button('()')}`, /^ui\/page\.lyno:6: .*do it in a handler/m],
  ['in a loop', 'let level = state 0 in', `List.iter (fun x -> level := !level + x) [ 1; 2 ]; ${button('()')}`, here],
  ['in the markup', 'let level = state "low" in', `<main>{(level := "x"; <b>{level}</b>)}</main>`, here],
  ['beside something else', 'let level = state "low" in', `if !n > 1 then (Page.title "x"; level := "x"); ${button('()')}`, /^ui\/page\.lyno:6: .*this does something else/m],
  ['a function that changes it, called in the body', 'let level = state "low" in let set () = level := "x" in', `let () = set () in ${button('()')}`, /^ui\/page\.lyno:6: `set` changes state while the markup is made/m],
  ['read by a function further up', 'let level = state "low" in\n  let show () = !level in', `level := "x"; <main>{show ()}</main>`, /^ui\/page\.lyno:6: This reads `level`, which the body computes further down/m],
];
for (const [what, first, body, want] of wrong) {
  const r = await run(['check', app('computed-wrong', { 'server.ml': '', 'ui/server.lyno': '', 'ui/page.lyno': `[@server] [@public] let now () = "x"\n[@route "GET", "/"]\nlet Page () =\n  let n = state 0 in\n  ${first.replace('Server.now', 'now')}\n  ${body}\n` })]);
  check(r.code === 1 && want.test(r.out), what, r.out);
}
// A state with a second variable computed from it, of the same name or of another, stays as it was
const both = await run(['check', app('computed-right', { 'ui/page.lyno': `[@route "GET", "/"]\nlet Page () =\n  let n = state 0 in\n  let level = state 1 in\n  let set v = level := v in\n  let level = if !n > 1 then 9 else !level in\n  <button onClick={fun _ -> incr n; set 4}>{level}</button>\n` })]);
check(both.code === 0, 'handlers change the state, and the body computes a second variable from it', both.out);
done('computed state');
