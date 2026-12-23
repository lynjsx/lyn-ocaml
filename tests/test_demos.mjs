// lyno demo, which draws the Online Explorer's live demos: what a component from a repository may use, in its source
// and as a process. (tests/test_parity.mjs asks Studio for them; tests/inside has the limits one by one.)
import { spawnSync } from 'node:child_process';
import fs from 'node:fs';
import path from 'node:path';
import { LYNO, app, check, done, run, same } from './lib.mjs';

const page = '\n[@route "GET", "/"]\nlet DemoPage__ () =\n  Page.title "Demo";\n  <Demo />\n';
let n = 0;
const make = (source, more = {}) => app('demo-source', { 'ui/pages/demo.lyno': source + page, ...more });
const build = async (source, more) => { n++; const dir = make(source, more); return { dir, ...await run(['demo', dir]) }; };
/** The program as Studio starts it: its page and what it says, through pipes */
const draw = (dir, env = {}) => {
  const p = spawnSync(path.join(dir, 'dist/app'), [], { cwd: dir, env: { PATH: process.env.PATH, HOME: dir, LYN_DEMO: '1', LYN_RENDER: '/', LYN_ROOT: dir, DATABASE: ':memory:', ...(process.env.BISECT_FILE ? { BISECT_FILE: process.env.BISECT_FILE, BISECT_SILENT: 'YES' } : {}), ...env }, timeout: 60000 });
  return { code: p.status, out: String(p.stdout), err: String(p.stderr) };
};

// ---- the source ----
// what it names, and the line it is refused at
const refused = [
  ['another module of OCaml\'s', 'let Demo () = <p>{Sys.getcwd ()}</p>', [1], 'Sys isn\'t one of the modules'],
  ['by its whole name', 'let Demo () =\n  <p>{Stdlib.Sys.getcwd ()}</p>', [2], 'Stdlib isn\'t one of the modules'],
  ['Unix', 'let f () = Unix.getlogin ()\nlet Demo () = <p>{f ()}</p>', [1], 'Unix isn\'t'],
  ['the network by its library', 'let f () = ignore (Dynlink.loadfile "x")\nlet Demo () = <p>x</p>', [1], 'Dynlink isn\'t'],
  ['values without their types', 'let Demo () = <p>{(Obj.magic 1 : string)}</p>', [1], 'Obj isn\'t'],
  ['values from bytes', 'let f s : int = Marshal.from_string s 0\nlet Demo () = <p>x</p>', [1], 'Marshal isn\'t'],
  ['Lyn\'s database', 'let Demo () = <p>{string_of_int (List.length (Sql.all "SELECT 1" [] (fun _ -> 1)))}</p>', [1], 'Sql isn\'t'],
  ['Lyn by its whole name', 'let Demo () = <p>{Lyn.Sql.path ()}</p>', [1], 'Lyn isn\'t'],
  ['what Lyn\'s modules are called inside', 'let Demo () = <p>{Lyn__Sql.path ()}</p>', [1], 'Lyn__Sql isn\'t'],
  ['a function of C', 'external getpid : unit -> int = "unix_getpid"\nlet Demo () = <p>x</p>', [1], '`external` is more than'],
  ['a module of its own', 'module M = Sys\nlet Demo () = <p>x</p>', [1], '`module` is more than'],
  ['a module taken in', 'include Sys\nlet Demo () = <p>x</p>', [1], '`include` is more than'],
  ['a class', 'class c = object method x = Sys.argv end\nlet Demo () = <p>x</p>', [1], 'more than|can\'t be used|Expected'],
  ['a module opened', 'open Unix\nlet Demo () = <p>{getlogin ()}</p>', [1], 'Unix isn\'t'],
  ['a module opened inside', 'let Demo () = <p>{let open Sys in getcwd ()}</p>', [1], 'Sys isn\'t'],
  ['... and in brackets', 'let Demo () = <p>{Sys.(getcwd ())}</p>', [1], 'Sys isn\'t'],
  ['a module in an expression', 'let Demo () = <p>{let module M = Sys in M.getcwd ()}</p>', [1], 'let module'],
  ['a file', 'let f () = open_in "/etc/passwd"\nlet Demo () = <p>x</p>', [1], 'open_in isn\'t one of the functions'],
  ['a file, as a value', 'let f = [ open_out ]\nlet Demo () = <p>x</p>', [1], 'open_out isn\'t'],
  ['the end of the program', 'let Demo () = <p>{exit 0}</p>', [1], 'exit isn\'t'],
  ['the program\'s input', 'let Demo () = <p>{read_line ()}</p>', [1], 'read_line isn\'t'],
  ['a name it has too', 'let exit = 1\nlet Demo () = <p>{exit 0}</p>', [2], 'exit isn\'t'],
  ['a name of nobody\'s', 'let Demo () = <p>{caml_thing 1}</p>', [1], 'caml_thing isn\'t'],
  ['memory without a look at where', 'let Demo () = <p>{String.make 1 (String.unsafe_get "a" 9)}</p>', [1], 'String.unsafe_get doesn\'t look'],
  ['... opened', 'open Bytes\nlet Demo () = <p>{String.make 1 (unsafe_get (create 1) 9)}</p>', [1, 2], 'unsafe_get isn\'t'],
  ['a type', 'type t = { fd : Unix.file_descr }\nlet Demo () = <p>x</p>', [1], 'Unix isn\'t'],
  ['a type two modules down', 'let f (x : Stdlib.Sys.signal_behavior) = ignore x\nlet Demo () = <p>x</p>', [1], 'Stdlib isn\'t'],
  ['the type of a value', 'let f (x : Unix.tm) = ()\nlet Demo () = <p>x</p>', [1], 'Unix isn\'t'],
  ['the type of a labelled value', 'let f ~(x : Unix.tm) () = ignore x\nlet Demo () = <p>x</p>', [1], 'Unix isn\'t'],
  ['the type of an optional value', 'let f ?(x : Unix.tm option) () = ignore x\nlet Demo () = <p>x</p>', [1], 'Unix isn\'t'],
  ['the type of a component\'s value', 'let Box ~(x : Unix.tm) () = <p>x</p>\nlet Demo () = <p>x</p>', [1], 'Unix isn\'t'],
  ['the type of a pattern', 'let Demo () = <p>{match [] with [ (_ : Unix.tm) ] -> "a" | _ -> "b"}</p>', [1], 'Unix isn\'t'],
  ['the type of a result', 'let f () : Unix.tm option = None\nlet Demo () = <p>x</p>', [1], 'Unix isn\'t'],
  ['the type of an expression', 'let Demo () = <p>{match (None : Unix.tm option) with None -> "a" | _ -> "b"}</p>', [1], 'Unix isn\'t'],
  ['a type in a list of patterns', 'let f = function `A (_ : Unix.tm) | `B -> 1\nlet Demo () = <p>x</p>', [1], 'Unix isn\'t'],
  ['a field of a pattern', 'let f { Unix.tm_hour; _ } = tm_hour\nlet Demo () = <p>x</p>', [1], 'Unix isn\'t'],
  ['a field that is set', 'let f x = x.Unix.tm_hour <- 1\nlet Demo () = <p>x</p>', [1], 'Unix isn\'t'],
  ['a function that can\'t be read', 'let f = object end\nlet Demo () = <p>x</p>', [1], '.'],
  ['an exception', 'exception E = Unix.Unix_error\nlet Demo () = <p>x</p>', [1], 'Unix isn\'t'],
  ['a pattern', 'let Demo () = <p>{match () with exception Unix.Unix_error _ -> "a" | () -> "b"}</p>', [1], 'Unix isn\'t'],
  ['a field', 'let f x = x.Unix.tm_hour\nlet Demo () = <p>x</p>', [1], 'Unix isn\'t'],
  ['a component\'s name', 'let Demo () = <Sys.Thing />', [1], 'Sys isn\'t'],
  ['an attribute of the markup', 'let Demo () = <p title={Sys.getcwd ()}>x</p>', [1], 'Sys isn\'t'],
  ['a handler', 'let Demo () = <button onClick={fun _ -> ignore (Sys.getcwd ())}>x</button>', [1], 'Sys isn\'t'],
  ['a parameter\'s value', 'let f ?(x = Sys.getcwd ()) () = x\nlet Demo () = <p>{f ()}</p>', [1], 'Sys isn\'t'],
  ['a program for the compiler', 'let Demo () = <p>{[%blob "/etc/passwd"]}</p>', [1], 'Extensions'],
  ['OCaml\'s own console', '#use "x.ml"\nlet Demo () = <p>x</p>', [1], 'Expected'],
];
for (const [what, source, lines, why] of refused) {
  const r = await build(source);
  const said = r.out.trim().split('\n');
  same([r.code, said[0], said.slice(1).every(l => l.startsWith('ui/pages/demo.lyno:')), fs.existsSync(path.join(r.dir, 'dist')), fs.existsSync(path.join(r.dir, '.lyn-cache'))],
    [1, 'This demo isn\'t built, because of what it uses:', true, false, false], `refused before it is compiled: ${what}`);
  check(new RegExp(why).test(r.out) && lines.some(l => r.out.includes(`demo.lyno:${l}: `)), `and says what and where: ${what}`, r.out);
}
const component = await build('let Demo () = <Card />', { 'ui/components/card.lyno': 'let Card () =\n  <p>{Sys.getcwd ()}</p>\n' });
check(component.code === 1 && component.out.includes('ui/components/card.lyno:2: Sys isn\'t'), 'the component is looked through too', component.out);
const other = await build('let Demo () = <Card />', { 'ui/components/card.lml': 'let Card () =\n  <p>{Sys.getcwd ()}</p>\n' });
check(other.code === 1 && other.out.includes('ui/components/card.lml:2: Sys isn\'t'), 'also a .lml file', other.out);
const lml = await build('let Demo () = <Card />', { 'ui/components/card.lml': 'let Card () = <p>card of lml</p>\n' });
check(lml.code === 0 && draw(lml.dir).out.includes('card of lml'), 'which is built as any other', lml.out);
const plain = await build('let Demo () = <p>x</p>', { 'helper.ml': 'let here = Sys.getcwd ()\n' });
check(plain.code === 1 && plain.out.includes('helper.ml:1: a demo\'s code is in .lyno or .lml files'), 'a file of plain OCaml isn\'t looked through, so it isn\'t built', plain.out);
const twice = await build('let Demo () = <p>{Sys.getcwd () ^ Sys.getcwd ()}{Unix.getlogin ()}</p>');
check(/Sys isn't/.test(twice.out) && /Unix isn't/.test(twice.out), 'everything at once', twice.out);

// ---- what a demo needs ----
const fine = await build(`open List
type item = { name : string; price : float; tags : string list }
exception Sold_out of string

(* names in texts and comments are only text: Sys.getcwd (), exit, Unix *)
let items = [ { name = "Tea"; price = 2.5; tags = [ "Sys.argv"; "hot" ] }; { name = "Milk"; price = 1.; tags = [] } ]
let total l = fold_left (fun sum i -> sum +. i.price) 0. l
let buy ?(n = 1) i = if n > 3 then raise (Sold_out i.name) else String.uppercase_ascii i.name
type box = { mutable count : int; label : string }
let kind = function \`Hot | \`Cold -> "tea" | \`Other (n : int) -> string_of_int n
let shape c = match c with 'a' .. 'z' as l -> String.make 1 l | _ -> "?"
let sum = function (a, b) :: ((c, _) :: _ as rest) -> a + b + c + List.length rest | [ (a, _) ] | (a, 0) :: _ -> a | _ -> 0
let count label = let b = { count = 0; label } in for i = 1 to 3 do b.count <- b.count + i done; let { count; label = l } = b in l ^ string_of_int count
let safe f = try f () with Failure m | Invalid_argument m -> m | Not_found -> "none"
let first [| a; _ |] = a [@@warning "-8"]
let Box ~(title : string) ~children () = <section><h2>{title}</h2>{children}</section>
let Demo () =
  let n = state 0 in
  let text = state "a" in
  let seen = Hashtbl.create 3 in
  let b = Buffer.create 10 in
  List.iter (fun i -> Hashtbl.replace seen i.name i.price; Buffer.add_string b (buy i)) items;
  <Box title="Shop">
    <p>{Printf.sprintf "%.2f %s %d" (total items) (Buffer.contents b) (Hashtbl.length seen)}</p>
    <p>{String.concat " " [ kind \`Hot; kind (\`Other 3); shape 'q'; string_of_int (sum [ (1, 2); (3, 4) ]); count "six"; safe (fun () -> failwith "caught"); first [| "one"; "two" |] ]}</p>
    <p>{match buy ~n:4 (List.hd items) with s -> s | exception Sold_out w -> "no " ^ w}</p>
    <ul>{List.map (fun i -> <li key={i.name}>{i.name}{List.map (fun t -> <i key={t}>{t}</i>) i.tags}</li>) items}</ul>
    <input value={!text} onInput={fun e -> text := Event.value e} />
    <button onClick={fun _ -> n := !n + 1}>{string_of_int !n}</button>
    <button onClick={fun _ -> Browser.copy !text}>Copy</button>
  </Box>`);
if (/^It isn't built: /.test(fine.out)) {
  // no sandbox here (a Linux without Landlock): then there is no demo
  same(fine.code, 3, 'no demo where the system can\'t confine it, and why');
} else {
  same([fine.code, fine.code ? fine.out : ''], [0, ''], 'an ordinary demo is built');
  const drawn = draw(fine.dir);
  same([drawn.code, /3\.50 TEAMILK 2/.test(drawn.out), /tea 3 q 7 six6 caught one/.test(drawn.out), /no Tea/.test(drawn.out), /Sys\.argv/.test(drawn.out), /<body/.test(drawn.out)], [0, true, true, true, true, true], 'and drawn');
  same(fs.readdirSync(fine.dir).filter(f => !['lyn.json', 'ui', 'dist', '.lyn-cache'].includes(f)), [], 'and leaves nothing beside its program');

  const mistake = await build('let Demo () = <p>{1 + "a"}</p>');
  check(mistake.code === 1 && /demo\.lyno:1: /.test(mistake.out) && !/because of what it uses/.test(mistake.out), 'a mistake is the compiler\'s, at its line', mistake.out);

  // a demo that throws: its text, and no page
  const throws = await build('let Demo () = failwith "out of tea"; <p>x</p>');
  same([throws.code, throws.code ? throws.out : ''], [0, ''], 'a demo that throws is built');
  const thrown = draw(throws.dir);
  check(thrown.code === 1 && thrown.out === '' && thrown.err.includes('out of tea'), 'one that throws: what it says, and no page', thrown);
  const other = await build('let Demo () = <p>{List.assoc "x" []}</p>');
  const why = draw(other.dir);
  check(why.code === 1 && why.out === '' && why.err.includes('Not_found'), 'whatever it throws', why);
  const early = await build('let x : int = failwith "before anything"\nlet Demo () = <p>x</p>');
  const before = draw(early.dir);
  check(before.code !== 0 && before.out === '' && before.err.includes('before anything'), 'also before it is asked for', before);

  // the build is confined: what an ordinary build takes from elsewhere can't be read
  const elsewhere = app('demo-elsewhere', { 'page.html': 'secret' });
  const outside = make('let Demo () = <p>x</p>', { 'lyn.json': JSON.stringify({ name: 'x', public: '../demo-elsewhere' }) });
  same([(await run(['build', outside])).code, fs.existsSync(path.join(outside, 'demo-elsewhere/page.html'))], [0, true], 'lyno build copies the folder of files');
  for (const d of ['dist', 'demo-elsewhere']) fs.rmSync(path.join(outside, d), { recursive: true });
  const kept = await run(['demo', outside]);
  check(kept.code !== 0 && /not permitted|ermission denied/.test(kept.out) && !fs.existsSync(path.join(outside, 'demo-elsewhere/page.html')), 'lyno demo can\'t read it', kept.out);

  // and so is the program, before the first line of the app's code: this one tries things (lyno demo wouldn't build it)
  const tries = app('demo-tries', {
    'tries.ml': `let secret = ${JSON.stringify(path.join(elsewhere, 'page.html'))}
let said = List.map (fun (what, f) -> what ^ ": " ^ (match f () with () -> "yes" | exception (Sys_error _ | Unix.Unix_error _) -> "no"))
  [ ("reads", (fun () -> close_in (open_in secret))); ("writes", (fun () -> close_out (open_out "new.txt"))); ("runs", (fun () -> if Sys.command "exit 0" <> 0 then raise (Sys_error "no shell"))); ("its folder", (fun () -> close_in (open_in "lyn.json"))) ]\n`,
    'ui/index.lyno': '[@route "GET", "/"]\nlet P () = <p>{String.concat ", " Tries.said}</p>\n',
  });
  same((await run(['build', tries])).code, 0, 'an app that tries things');
  const tried = env => /<p>(.*?)<\/p>/.exec(draw(tries, env).out)?.[1];
  same([tried({ LYN_DEMO: '' }), tried()], ['reads: yes, writes: yes, runs: yes, its folder: yes', 'reads: no, writes: no, runs: no, its folder: yes'], 'as itself it may, as a demo it may not');

  // the folder it is given by a name that isn't its whole one
  const dir = make('let Demo () = <p>here</p>');
  same((await run(['demo', path.basename(dir)], { cwd: path.dirname(dir) })).code, 0, 'a folder by a short name');
  check((await run(['demo', path.join(dir, 'ui')])).code === 2, 'a folder without lyn.json');
}
check(n > 30, 'they were all tried');
done('demos');
