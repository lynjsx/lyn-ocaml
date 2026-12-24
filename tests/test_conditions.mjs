// if and match in a component's body: they follow state in the browser, what reads no state is decided by the
// server, and what only a branch reads that the server rules out isn't in the page.
import { app, serve, run, ask, chrome, check, same, done, freePort } from './lib.mjs';

// ---- what follows state: the body, and [clicks on #b, what is on the page then] ----
const plus = '<button id="b" onClick={fun _ -> incr n}>+</button>';
const follows = {
  value: [`let label = if !n > 1 then "many" else if !n = 1 then "one" else "none" in <p id="o">{label}</p>`, ['none', 'one', 'many']],
  markup: [`let label = if !n = 1 then <b>one</b> else <i>other</i> in <p id="o">{label}</p>`, ['other', 'one', 'other']],
  nested: [`let a = if !n > 0 then "x" else "y" in let b = if a = "x" then a ^ string_of_int !n else a in <p id="o">{b}</p>`, ['y', 'x1', 'x2']],
  matching: [`let label = match !n with 0 -> "zero" | 1 -> "one" | k -> "k" ^ string_of_int k in <p id="o">{label}</p>`, ['zero', 'one', 'k2']],
  matching_guard: [`let label = match !n with k when k > 1 -> "big" | _ -> "small" in <p id="o">{label}</p>`, ['small', 'small', 'big']],
  matching_option: [`let found = List.find_opt (fun x -> x = !n) [ 1; 2 ] in <p id="o">{match found with Some x -> Printf.sprintf "found %d" x | None -> "none"}</p>`, ['none', 'found 1', 'found 2']],
  tuple: [`let a, b = if !n = 1 then ("p", 10) else ("q", 20) in <p id="o">{a}{b + !n}</p>`, ['q20', 'p11', 'q22']],
  operators: [`let big = !n > 1 && not (!n > 5) in <p id="o">{if big || !n = 0 then "yes" else "no"}</p>`, ['yes', 'no', 'yes']],
  no_else: [`<p id="o">{if !n = 1 then <b>one</b>}</p>`, ['', 'one', '']],
  attribute: [`<p id="o" class={if !n > 0 then "on" else "off"} hidden={!n = 2}>{if !n = 2 then "h" else "s"}</p>`, ['s', 's', 'h']],
  lists: [`<p id="o">{List.init !n (fun i -> if i = 0 then <b>first</b> else <i>{i}</i>)}</p>`, ['', 'first', 'first1']],
};
const roots = {
  // each return has its own markup and its own handlers
  returns: [`if !n = 1 then <section id="r"><p id="o">middle</p><button id="b" onClick={fun _ -> n := 2}>a</button></section>
    else <div id="r"><p id="o">{if !n = 0 then "start" else "end"}</p>${plus}</div>`, ['start', 'middle', 'end', 'end']],
  early: [`if !n = 2 then <p id="o">stopped <button id="b" onClick={fun _ -> n := 0}>again</button></p> else
    let twice = !n * 2 in
    <div><p id="o">{twice}</p>${plus}</div>`, ['0', '2', 'stopped again', '0']],
  match_root: [`match !n with 0 -> <div><p id="o">zero</p>${plus}</div> | 1 -> <div><p id="o">one</p>${plus}</div> | _ -> <div><p id="o">more</p><button id="b" onClick={fun _ -> n := 0}>0</button></div>`, ['zero', 'one', 'more', 'zero']],
  nothing: [`<main>{if !n = 1 then Lyn.Ui.nothing else <p id="o">here</p>}${plus}</main>`, ['here', null, 'here']],
  // only the address decides which: both come alive
  server_return: [`if admin then <div><p id="o">a{n}</p>${plus}</div> else <section><p id="o">g{n}</p><button id="b" onClick={fun _ -> n := !n + 10}>+</button></section>`, ['g0', 'g10', 'g20'], ['a0', 'a1', 'a2']],
};
const titles = `if !n > 1 then Page.title "Many" else (Page.title (Printf.sprintf "n=%d" !n); Page.description "few");
  if !n = 3 then Page.redirect "/moved";
  <div><p id="o">{n}</p>${plus}</div>`;

// ---- what must stay on the server: every one is asked for as a guest and as an admin ----
const S = 'secret ()';
const keep = {
  early: `if not admin then <p id="o">denied {n} ${plus}</p> else if !n > 0 then <p id="o">{${S}}</p> else <p id="o">closed ${plus}</p>`,
  assigned: `let label = if admin then (if !n > 0 then ${S} else "closed") else "guest" in <div><p id="o">{label}</p>${plus}</div>`,
  and_: `<div><p id="o">{if admin && !n > 0 then ${S} else "no"}</p>${plus}</div>`,
  and_turned: `<div><p id="o">{if !n > 0 && admin then ${S} else "no"}</p>${plus}</div>`,
  or_else: `<div><p id="o">{if not admin || !n = 0 then "no" else ${S}}</p>${plus}</div>`,
  compare: `<div><p id="o">{if !n > 0 && admin && !code <> ${S} then "differs" ^ (if admin then ${S} else "") else "no"}</p>${plus}</div>`,
  local: `let show = admin && !n > 0 in <div><p id="o">{if show then ${S} else "no"}</p>${plus}</div>`,
  local_not: `let hide = not admin || !n = 0 in <div><p id="o">{if not hide then ${S} else "no"}</p>${plus}</div>`,
  not_inline: `<div><p id="o">{if not (not admin || !n = 0) then ${S} else "no"}</p>${plus}</div>`,
  local_twice: `let a = admin && !n > 0 in let show = a && !n < 9 in <div><p id="o">{if show then ${S} else "no"}</p>${plus}</div>`,
  steps: `let show = !n > 0 in let show = show && admin in <div><p id="o">{if show then ${S} else "no"}</p>${plus}</div>`,
  flag_else: `let show = if admin then !n > 0 else false in <div><p id="o">{if show then ${S} else "no"}</p>${plus}</div>`,
  flag_hide: `let hide = if not admin then true else if !n = 0 then true else false in <div><p id="o">{if hide then "no" else ${S}}</p>${plus}</div>`,
  flag_match: `let show = match admin, !n with true, k when k > 0 -> true | _ -> false in <div><p id="o">{if show then ${S} else "no"}</p>${plus}</div>`,
  match_static: `<div><p id="o">{match admin with true -> (if !n > 0 then ${S} else "no") | false -> "no"}</p>${plus}</div>`,
  equal_true: `let show = admin && !n > 0 in <div><p id="o">{if show = true then ${S} else "no"}</p>${plus}</div>`,
  equal_false: `let show = admin && !n > 0 in <div><p id="o">{if false = show then "no" else ${S}}</p>${plus}</div>`,
  differs: `let show = admin && !n > 0 in <div><p id="o">{if show <> false then ${S} else "no"}</p>${plus}</div>`,
  let_between: `let v = ${S} in let label = if admin && !n > 0 then v else "no" in <div><p id="o">{label}</p>${plus}</div>`,
  let_function: `let v () = ${S} in let label k = if k then v () else "no" in <div><p id="o">{label (admin && !n > 0)}</p>${plus}</div>`,
  let_function_call: `let can () = admin && !n > 0 in <div><p id="o">{if can () then ${S} else "no"}</p>${plus}</div>`,
  function_two: `let both a b = a && b in <div><p id="o">{if both admin (!n > 0) then ${S} else "no"}</p>${plus}</div>`,
  function_in_function: `let can k = k && !n > 0 in let label k = if can k then ${S} else "no" in <div><p id="o">{label admin}</p>${plus}</div>`,
  function_called_twice: `let pick k = if k then ${S} else "no" in <div><p id="o">{pick (admin && !n > 0)}{if !n > 99 then pick false else ""}</p>${plus}</div>`,
  handler_let: `let v = ${S} in <div><p id="o">{code}</p><button id="b" onClick={fun _ -> incr n; let ok = admin && !n > 0 in if ok then code := v}>go</button></div>`,
  handler_steps: `let v = ${S} in <div><p id="o">{code}</p><button id="b" onClick={fun _ -> if !n = 0 then (n := 5; if !n = 0 then code := "wrong" else if admin then code := v)}>go</button></div>`,
  handler_flag: `let v = ${S} in let show = admin && !n > 0 in <div><p id="o">{code}</p><button id="b" onClick={fun _ -> if not show then (incr n; if show then code := v)}>go</button></div>`,
  handler_function: `let v = ${S} in let put k = if k then code := v in <div><p id="o">{code}</p><button id="b" onClick={fun _ -> put (admin && !n = 0)}>go</button></div>`,
  match_flag_values: `let role = if admin then "boss" else "none" in <div><p id="o">{match role, !n with "boss", k when k > 0 -> ${S} | _ -> "no"}</p>${plus}</div>`,
  asked_twice: `let v = if !n > 0 then (if admin then ${S} else "g") else "no" in <div><p id="o">{if !n > 0 then v else "no"}</p>${plus}</div>`,
  a_field: `let d = { name = "n"; token = ${S} } in <div><p id="o">{if admin && !n > 0 then d.token else d.name}</p>${plus}</div>`,
  a_list: `let l = [ "x"; ${S} ] in <div><p id="o">{if admin && !n > 0 then String.concat "" l else "no"}</p>${plus}</div>`,
  an_element: `<div><p id="o">{List.map (fun d -> <span>{if admin && !n > 0 then d.token else d.name}</span>) [ { name = "n"; token = ${S} } ]}</p>${plus}</div>`,
  an_attribute: `<div><p id="o" title={if admin && !n > 0 then ${S} else "no"}>{if admin && !n > 0 then "in the title " ^ ${S} else "no"}</p>${plus}</div>`,
  a_handler: `<div><p id="o">{code}</p>{if admin then <button id="b" onClick={fun _ -> code := ${S}}>show</button> else <button id="b" onClick={fun _ -> incr n}>+</button>}</div>`.replaceAll('secret ()', 'v').replace('<div>', `let v = ${S} in <div>`),
  a_title: `if admin && !n > 0 then Page.title (${S}); <div><p id="o">{if admin && !n > 0 then ${S} else "no"}</p>${plus}</div>`,
  title_later: `if not admin then <p id="o">denied {n} ${plus}</p> else (Page.title (if !n > 0 then ${S} else "closed"); <div><p id="o">{if !n > 0 then ${S} else "no"}</p>${plus}</div>)`,
  a_component: `<div><p id="o">{if admin && !n > 0 then <Show text={${S}} /> else <i>no</i>}</p>${plus}</div>`,
  a_permission: `<div><p id="o">no{if admin && !n > 0 then <b permission="never">{${S}}</b>}</p>${plus}</div>`,
};
const notShown = new Set(['a_permission']);

const files = {
  'vault.ml': 'let secret name = "SEC" ^ "RET-" ^ String.uppercase_ascii name\n',
  'ui/show.lyno': 'let Show ~(text : string) () = let open_ = state true in <b onClick={fun _ -> open_ := not !open_}>{if !open_ then text else ""}</b>\n',
  'ui/moved.lyno': '[@route "GET", "/moved"]\nlet Moved () = <p id="moved">moved</p>\n',
};
const page = (n, body) => `[@route "GET", "/${n}"]
let Page ?(admin = false) () =
  let n = state 0 in
  let code = state "" in
  let secret () = Vault.secret "${n}" in
  ${body}
`;
for (const [n, [body]] of Object.entries({ ...follows })) files[`ui/f_${n}.lyno`] = page(n, body.replace(/(<p id="o"[\s\S]*<\/p>)$/, `<div>$1${plus}</div>`));
for (const [n, [body]] of Object.entries(roots)) files[`ui/r_${n}.lyno`] = page(n, body);
files['ui/titles.lyno'] = page('titles', titles);
for (const [n, body] of Object.entries(keep)) files[`ui/k_${n}.lyno`] = page(`k_${n}`, body).replace('[@route', 'type d = { name : string; token : string }\n\n[@route');
files['ui/plain.lyno'] = `[@route "GET", "/plain"]\nlet Plain ?(admin = false) () = if admin then <p>a</p> else <p>g</p>\n`;

const dir = app('conditions', files, { roles: { boss: ['never'] } });
const s = await serve(dir, await freePort());
const first = await ask(s, '/value');
if (!check(first.status === 200, 'the app compiles', first.text.replace(/[\s\S]*<pre>|<\/pre>[\s\S]*/g, ''))) { await s.stop(); done('conditions'); process.exit(); }

check(!/data-pe-comp|data-lyn-components/.test((await ask(s, '/plain?admin=1')).text), 'an if without state sends no code');
for (const n of Object.keys(keep)) {
  const word = `SECRET-K_${n.toUpperCase()}`;
  const guest = (await ask(s, `/k_${n}`)).text, admin = (await ask(s, `/k_${n}?admin=1`)).text;
  check(guest.includes('id="o"') && !guest.includes(word), `${n}: a guest's page doesn't have it`, guest.match(/<script type="application\/json"[^]*?<\/script>/g)?.join('\n') || guest.slice(0, 500));
  if (!notShown.has(n)) check(admin.includes(word), `${n}: an admin's page does`, admin.match(/<script type="application\/json"[^]*?<\/script>/g)?.join('\n') || admin.slice(0, 500));
  else check(!admin.includes(word), `${n}: nor does the page of an admin without the permission`);
}

const c = await chrome(await freePort());
if (c) {
  const p = await c.page();
  const now = () => p.js(`document.querySelector('#o')?.textContent ?? null`);
  const click = () => p.js(`document.querySelector('#b').click()`);
  const walk = async (what, url, want) => {
    await p.go(s.base + url);
    const got = [await now()];
    for (let i = 1; i < want.length; i++) { await click(); got.push(await now()); }
    same(got, want, what);
  };
  for (const [n, [, want]] of Object.entries(follows)) await walk(`${n} follows state`, `/${n}`, want);
  for (const [n, [, want, admin]] of Object.entries(roots)) { await walk(`${n} follows state`, `/${n}`, want); if (admin) await walk(`${n}, the other one`, `/${n}?admin=1`, admin); }
  // the title and where to go
  await p.go(`${s.base}/titles`);
  const t = [await p.js('document.title')];
  await click(); t.push(await p.js('document.title'), await p.js(`document.querySelector('meta[name=description]')?.content`)); await click(); t.push(await p.js('document.title'));
  same(t, ['n=0', 'n=1', 'few', 'Many'], 'the title follows an if');
  await click(); await p.until(`!!document.querySelector('#moved')`, 'a redirect follows an if');
  for (const n of Object.keys(keep)) {
    if (notShown.has(n)) continue;
    const word = `SECRET-K_${n.toUpperCase()}`;
    await p.go(`${s.base}/k_${n}`);
    await p.js(`document.querySelector('#b').click()`);
    check(!(await p.js('document.documentElement.outerHTML')).includes(word), `${n}: nor after a click`);
    await p.go(`${s.base}/k_${n}?admin=1`);
    const before = await now();
    await click();
    const after = await now();
    check(!before.includes(word) && (after.includes(word) || n === 'compare'), `${n}: an admin sees it after a click`, `${before} -> ${after}`);
    if (n.includes('title')) check(n === 'an_attribute' || (await p.js('document.title')).includes(word), `${n}: and in the title`);
  }
  same(p.errors, [], 'no errors in the browser');
  await c.close();
}
await s.stop();

// ---- what can't be followed is said ----
const wrong = [
  ['state read for an effect', `(if !n > 0 then print_endline "x"); <div><p id="o">{n}</p>${plus}</div>`, /ui\/page\.lyno:6: .*do it in a handler/],
  ['a ref changed under a condition', `let label = ref "a" in (if !n > 0 then label := "b"); <div><p id="o">{!label}</p>${plus}</div>`, /ui\/page\.lyno:6: /],
  ['a loop that reads state', `let total = ref 0 in for i = 1 to !n do total := !total + i done; <div><p id="o">{!total}</p>${plus}</div>`, /ui\/page\.lyno:6: /],
  ['status that follows state', `(if !n > 0 then Page.status 404); <div><p id="o">{n}</p>${plus}</div>`, /ui\/page\.lyno:6: .*Page\.status can't follow state/],
];
for (const [what, body, want] of wrong) {
  const r = await run(['check', app('condition', { 'ui/page.lyno': page('x', body), 'vault.ml': files['vault.ml'] })]);
  check(r.code === 1 && want.test(r.out), what, r.out);
}
done('conditions');
