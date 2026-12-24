// What `lyno check` says about mistakes: each at its file and line. Every case is a file of one app.
import { app, run, check, same, done } from './lib.mjs';

// name, text, the line, what is said
const page = (body, before = '') => `${before}${before && '\n'}[@route "GET", "/%"]\nlet Page () =\n${body}\n`;
const cases = [
  ['undefined value', page('  <p>{nothing_here}</p>'), 3, /Unbound value nothing_here/],
  ['undefined function', page('  <p>{shout "a"}</p>'), 3, /Unbound value shout/],
  ['undefined in a module', page('  <p>{Helper.shuot "a"}</p>'), 3, /Unbound value Helper.shuot.*shout/],
  ['undefined module', page('  <p>{Helpr.shout "a"}</p>'), 3, /Unbound module Helpr/],
  ['undefined in a handler', page('  let n = state 0 in\n  <button onClick={fun _ -> n := other}>{n}</button>'), 4, /Unbound value other/],
  ['wrong type', page('  let n = state 0 in\n  <button onClick={fun _ -> n := "a"}>{n}</button>'), 4, /string.*int/],
  ['two states of one let', page('  let a = state 0 and b = state 1 in\n  <p title={string_of_int !b}>{!a}</p>'), 3, /Give `state` a `let` of its own/],
  ['wrong type in a server function', '[@server] [@public]\nlet f x =\n  x + String.length 3\n', 3, /int.*string/],
  ['unknown component', page('  <div>\n    <Crad title="x" />\n  </div>'), 4, /no component <Crad>.*Card/],
  ['unknown attribute of a component', page('  <Card titel="x"/>'), 3, /<Card>.*titel.*title/],
  ['missing attribute of a component', page('  <Card />'), 3, /title/],
  ['misspelled guard', '[@server] [@premission "notes.edit"]\nlet f () = ()\n', 1, /premission.*permission/],
  ['misspelled annotation', '[@servr] [@public]\nlet f () = ()\n', 1, /servr.*server/],
  ['unknown role', '[@server] [@role "bos"]\nlet f () = ()\n', 1, /no role "bos".*boss/],
  ['a permission no role has', '[@server] [@permission "notes.edti"]\nlet f () = ()\n', 1, /"notes.edti".*notes.edit/],
  ['a permission in code', page('  <p>{if allowed "notes.delte" then "x" else "y"}</p>'), 3, /notes.delte/],
  ['a permission on a tag', page('  <b permission="notes.no">x</b>'), 3, /notes.no/],
  ['a misspelled permission on a tag', page('  <div permision="notes.edit">secret</div>'), 3, /`permision` isn't an attribute\. Did you mean permission\?/],
  ['a permission in capitals', page('  <div Permission="notes.edit">secret</div>'), 3, /Did you mean permission/],
  ['a misspelled permission on a component', page('  <Card title="x" permisson="notes.edit"/>'), 3, /<Card>.*permisson/],
  ['a misspelled key', page('  <ul>{List.map (fun x -> <li kye={x}>{x}</li>) ["a"]}</ul>'), 3, /Did you mean key/],
  ['a misspelled event', page('  <b onClik={fun _ -> ()}>x</b>'), 3, /`onClik` isn't an attribute\. Did you mean onClick\?/],
  ['html and children', page('  <p html={"x"}>y</p>'), 3, /An element has html=\{\.\.\.\} or children, not both/],
  ['another misspelled event', page('  <b onKeyDwon={fun _ -> ()}>x</b>'), 3, /Did you mean onKeyDown/],
  ['a guard on nothing', '[@auth]\nlet f () = 1\n', 1, /guard is for/],
  ['a guard inside a function', '[@endpoint "GET", "/api/x"]\nlet f () = [@auth] Response.text "x"\n', 2, /\[@auth\] does nothing here: it belongs above the function/],
  ['a guard inside a function, further on', '[@endpoint "GET", "/api/x"]\nlet f () =\n  let a = "x" in\n  Response.text a [@@@lyn.permission "notes.edit"]\n  |> fun r -> r\n', 4, /\[@permission\] does nothing here/],
  ['public and another guard', '[@server] [@public] [@auth]\nlet f () = 1\n', 1, /public/],
  ['no guard', page('  <button onClick={fun _ -> drop ()}>x</button>', '[@server]\nlet drop () = ()\n'), 1, /nothing says who may/],
  ['only a rate limit', page('  <button onClick={fun _ -> drop ()}>x</button>', '[@server] [@rate_limit 5, 60]\nlet drop () = ()\n'), 1, /nothing says who may/],
  ['an admin panel without a guard', '[@admin title="X"]\nlet f () = Admin.text "x"\n', 1, /who may open the admin panel/],
  ['twice the same function', '[@server] [@public]\nlet f () = 1\n[@server] [@public]\nlet f () = 2\n', 3, /defined twice/],
  ['twice the same component', 'let A () = <p>1</p>\nlet A () = <p>2</p>\n', 2, /defined twice/],
  ['an address twice', '[@route "GET", "/same/:a"]\nlet A ~a () = <p>{a}</p>\n\n[@route "GET", "/same/:b"]\nlet B ~b () = <p>{b}</p>\n', 4, /answered already, in/],
  ['a part of the address nobody takes', '[@route "GET", "/part/:id"]\nlet A () = <p>1</p>\n', 1, /gives `id`/],
  ['a tag that isn\'t closed', page('  <div>\n    <p>a\n  </div>'), 5, /<p>|<\/div>/],
  ['a match that forgets a case', page('  <p>{match Some 1 with None -> "x"}</p>'), 3, /Some/],
  ['a file in a handler', page('  <button onClick={fun _ -> print_endline (In_channel.with_open_bin "x" In_channel.input_all)}>x</button>'), 3, /isn't there in the browser/],
  ['Sql in a handler', page('  <button onClick={fun _ -> ignore (Sql.run "DELETE FROM x" [])}>x</button>'), 3, /Sql.run.*\[@server\]/],
  ['a helper that can\'t run in the browser', page('  <button onClick={fun _ -> n := Helper.size "x"}>{n}</button>').replace('let Page () =\n', 'let Page () =\n  let n = state 0 in\n'), 4, /Helper.size|`size` can't run in the browser.*helper\.ml:3/],
  ['changing what is the server\'s', page('  let n = ref 0 in\n  <button onClick={fun _ -> n := 1}>{!n}</button>'), 4, /only state/],
  ['a handler that isn\'t a function', page('  <button onClick={3}>x</button>'), 3, /./],
  ['a type that can\'t travel', page('  let f = state (fun x -> x + 1) in\n  <button onClick={fun _ -> f := (fun x -> x)}>x</button>'), 3, /function/],
  ['a state whose type isn\'t known', page('  let l = state [] in\n  <button onClick={fun _ -> l := []}>x</button>'), 3, /say it/],
  ['a schedule that isn\'t one', '[@schedule "0 25 * * *"]\nlet f () = ()\n', 1, /hour/],
  ['a comment that doesn\'t end', 'let x = 1\n(* never\n', 2, /comment/],
];
const files = { 'helper.ml': 'let shout = String.uppercase_ascii\nlet x = 1\nlet size f = (Unix.stat f).st_size\n', 'ui/card.lyno': 'let Card ~title () = <h1>{title}</h1>\n' };
const name = i => `ui/c${i}.lyno`;
cases.forEach(([, text], i) => files[name(i)] = text.replace('"/%"', `"/p${i}"`));
const dir = app('mistakes', files, { roles: { boss: ['notes.edit', 'notes.see'] } });
const r = await run(['check', dir]);
same(r.code, 1, 'check ends with 1');
const lines = r.out.split('\n');
cases.forEach(([what, , line, re], i) => {
  const mine = lines.filter(l => l.startsWith(name(i) + ':'));
  check(mine.some(l => l.startsWith(`${name(i)}:${line}: `) && re.test(l)), what, mine.join('\n       ') || 'nothing is said');
  check(mine.length <= 1, `${what}: said one time`, mine.join('\n       '));
});
check(lines.filter(l => /^(helper|ui\/card)/.test(l)).length === 0, 'nothing about the files that are right', r.out);

// each of these needs an app of its own
const one = async (what, files, config, want) => {
  const r = await run(['check', app('mistake', files, config)]);
  check(want.test(r.out) && r.code === 1, what, r.out);
};
const ok = { 'ui/a.lyno': '[@route "GET", "/"]\nlet A () = <p>1</p>\n' };
await one('files that need each other', { 'a.ml': 'let x = B.y\n', 'b.ml': 'let y = A.x\n' }, {}, /a\.ml:1: .*need each other|b\.ml:1: .*need each other/);
await one('a name of OCaml\'s library', { 'list.ml': 'let x = 1\n' }, {}, /list\.ml:1: .*taken by OCaml/);
await one('a name of Lyn\'s', { 'sql.ml': 'let x = 1\n' }, {}, /sql\.ml:1: .*taken by Lyn/);
await one('a component in a file of plain OCaml', { ...ok, 'b.ml': 'let B () = 1\n' }, {}, /b\.ml:1: A component belongs in a \.lyno or \.lml file: B/);
await one('two files of one name', { 'a.ml': 'let x = 1\n', 'a.lyno': 'let y = 1\n' }, {}, /a\.(ml|lyno):1: .*module A too/);
await one('a setting that isn\'t one', ok, { roels: {} }, /lyn\.json:1: `roels` isn't a setting/);
await one('roles that aren\'t lists', ok, { roles: { boss: '*' } }, /lyn\.json:1: The role `boss`/);
const none = await run(['check', app('fine', ok)]);
same([none.code, none.out.trim()], [0, 'No mistakes'], 'an app without mistakes');
// a component's own props, and the events of an element of its own, may be near a name that Lyn knows; OCaml's own
// annotations stand inside a function
const near = await run(['check', app('near', { 'ui/a.lyno': '[@route "GET", "/"]\nlet A () = <p data-a-name-that-has-more-than-twenty-four-letters="1"><Pick keys="1" onChanged={fun _ -> ()}/><my-pick onChanged={fun _ -> ()}></my-pick></p>\n', 'ui/pick.lyno': 'let twice x = (max [@inlined]) x (x * 2) [@ocaml.warning "-5"]\nlet Pick ~keys ~onChanged () = <button title={string_of_int (twice 1)} onClick={fun _ -> onChanged 1}>{keys}</button>\n' })]);
same([near.code, near.out.trim()], [0, 'No mistakes'], 'names that are near one of Lyn\'s');
// events of the app's own, for which the page's code listens too
const own = await run(['check', app('own', { 'ui/a.lyno': `[@route "GET", "/"]\nlet A () = <p ${['Closed', 'Shown', 'Selected', 'Checked', 'Toggled', 'Mounted', 'Repeat'].map(e => `on${e}={fun _ -> ()}`).join(' ')}>1</p>\n` })]);
same([own.code, own.out.trim()], [0, 'No mistakes'], 'events of the app\'s own that sound like one of the browser\'s');
done('check');
