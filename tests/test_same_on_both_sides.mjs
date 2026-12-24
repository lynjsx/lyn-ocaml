// The same OCaml has the same result on the server and in the browser: each line is shown by both.
import { app, serve, ask, chrome, check, same, done, freePort } from './lib.mjs';

// n = 7, x = 2.5, s = "Héllo, wörld", t = "ocaml", l = [3; 1; 2], o = Some 4, b = true, are state
const lines = String.raw`
n + 3 * 2 - 1
string_of_bool (contains s "wör")
string_of_bool (contains t "x")
string_of_bool (contains t "")
url_encode (s ^ "a b&c=d/e?f+(g)*!'~")
n / 2
(-n) / 2
(-n) mod 3
n mod 4
n land 3 + (n lor 8) + (n lxor 1)
n lsl 2 + (n lsr 1) + ((-n) asr 1)
(-1) lsr 1 / 4096
x *. 2.0
x +. 0.1
x /. 3.0
0.1 +. 0.2 +. x -. x
1e21 +. x
1e-7 *. x
123456789.125 +. x
-.x
x ** 3.0
float_of_int n /. 7.0
int_of_float (x *. 3.0)
truncate (-.x)
floor x +. ceil x
sqrt (x *. 10.0)
Float.round x
Float.round (-.x)
abs (-n) + int_of_float (abs_float (-.x))
string_of_float x
string_of_float (float_of_int n)
string_of_float (x /. 3.0)
string_of_float 1e15
(let f = x /. 3.0 in let s = Printf.sprintf "%.15g" f in if float_of_string s = f then s else Printf.sprintf "%.17g" f)
(let f = 12345678901.55 +. x in let s = Printf.sprintf "%.15g" f in if float_of_string s = f then s else Printf.sprintf "%.17g" f)
string_of_int (n * 1000000)
Printf.sprintf "%d|%5d|%-5d|%05d|%+d" n n n n n
Printf.sprintf "%.2f|%8.3f|%f|%-8.1f|%08.2f" x x x x (-.x)
Printf.sprintf "%g|%g|%g|%.3g|%e" x 1e10 0.0001 (x /. 3.0) x
Printf.sprintf "%s|%10s|%-10s|%c|%b|%%" t t t 'z' b
Printf.sprintf "%x|%X|%o|%#x" 255 n 8 255
Printf.sprintf "%S" s
string_of_bool b
string_of_bool (not b)
string_of_bool (n = 7 && x > 2.0)
string_of_bool (n <> 7 || t = "x")
string_of_bool (s = "a")
string_of_bool (t < "p")
string_of_bool ("a" < t && "Z" < t)
string_of_bool (compare l [3; 1; 3] < 0)
string_of_bool (o = Some 4)
string_of_bool (l = [3; 1; 2])
string_of_bool ((n, t) = (7, "ocaml"))
compare t "ocamk"
min n 3 + max n 10
String.length s
String.length t
String.sub t 1 3
String.sub s 0 3
String.uppercase_ascii s
String.lowercase_ascii "ABC" ^ t
String.capitalize_ascii t
String.concat "-" (String.split_on_char 'a' t)
String.trim "  a b \n" ^ "|"
string_of_bool (String.contains t 'm')
match String.index_opt s 'w' with Some i -> i | None -> -1
string_of_bool (String.starts_with ~prefix:"oc" t && String.ends_with ~suffix:"l" t)
String.make 3 'x' ^ t
String.escaped s
String.map (fun c -> if c = 'a' then 'b' else c) t
string_of_int (Char.code t.[0])
String.make 1 (Char.chr (Char.code 'a' + n))
List.length l
List.nth l 1
String.concat "," (List.map string_of_int l)
String.concat "," (List.map string_of_int (List.sort compare l))
String.concat "," (List.map string_of_int (List.rev l))
String.concat "," (List.map string_of_int (l @ [9] @ (0 :: l)))
List.fold_left (+) 0 l
List.fold_left (fun a b -> a * 10 + b) 0 l
List.fold_right (fun a b -> b * 10 + a) l 0
String.concat "," (List.mapi (fun i v -> string_of_int (i * v)) l)
String.concat "," (List.filter_map (fun v -> if v > 1 then Some (string_of_int v) else None) l)
String.concat "," (List.concat_map (fun v -> [string_of_int v; "x"]) l)
List.length (List.filter (fun v -> v > 1) l)
string_of_bool (List.mem 3 l && List.exists (fun v -> v = 1) l && List.for_all (fun v -> v > 0) l)
match List.find_opt (fun v -> v > 5) l with Some v -> v | None -> 0
List.find (fun v -> v < 3) l
List.assoc "b" [ ("a", 1); ("b", n) ]
let a, c = List.partition (fun v -> v > 1) l in List.length a * 10 + List.length c
let a, c = List.split (List.map (fun v -> (v, v * 2)) l) in List.hd a + List.hd c
String.concat "," (List.map (fun (a, c) -> string_of_int (a + c)) (List.combine l l))
String.concat "," (List.map string_of_int (List.sort_uniq compare (l @ l)))
String.concat "," (List.init n (fun i -> string_of_int i))
match l with [] -> "none" | [ _ ] -> "one" | a :: _ :: rest -> string_of_int (a + List.length rest)
match l with [ a; b; c ] when a > b -> a + b + c | _ -> 0
match (n, t) with 7, "x" -> "no" | 7, ("ocaml" | "ml") -> "yes" | _ -> "other"
match t.[0] with 'a' .. 'm' -> "first" | 'n' .. 'z' -> "second" | _ -> "?"
Option.value ~default:0 o
match Option.map (fun v -> v * 2) o with Some v -> v | None -> 0
Option.fold ~none:"-" ~some:string_of_int o
match int_of_string_opt "12x" with None -> "no" | Some _ -> "yes"
match int_of_string_opt "-0x1f" with Some i -> i | None -> 0
match float_of_string_opt "1.5e3" with Some f -> f | None -> 0.0
try int_of_string t with Failure m -> String.length m
try List.hd (List.filter (fun v -> v > 9) l) with Failure m -> String.length m
try n / (n - 7) with Division_by_zero -> -1
try List.find (fun v -> v > 9) l with Not_found -> 42
let rec fact k = if k <= 1 then 1 else k * fact (k - 1) in fact n
let add a b = a + b in let inc = add 1 in inc n
let f ?(by = 2) v = v * by in f n + f ~by:3 n
let twice f v = f (f v) in twice (fun v -> v * 2) n
let r = { w = n; h = 2 } in let r = { r with h = 5 } in area r
match Circle n with Circle r -> r | Rect { w; h } -> w * h
match shape_of n with Circle r -> "circle " ^ string_of_int r | Rect { w; h = 2 } -> "flat " ^ string_of_int w | Rect _ -> "rect"
match tag n with ${'`'}Low -> "low" | ${'`'}High k -> string_of_int k
let a = [| 5; 6; 7 |] in a.(1) + Array.length a
begin match o with Some v when v > 10 -> "big" | Some v -> string_of_int v | None -> "" end
classes [ ("a", b); ("c", not b); ("d", n > 1) ]
n |> fun v -> v + 1 |> string_of_int
(string_of_int @@ n + 1) ^ {|raw "text"|}
(function 0 -> "zero" | v -> string_of_int v) n
let x = 5 in let x = x + n in x
(fun (a, _) -> a) (n, t)
area { w = n; h = 3 } + Helper.double n
Helper.label ~n t
`.trim().split('\n');

const dir = app('same', {
  'helper.ml': `let double x = x * 2\nlet label ?(mark = "!") ~n t = t ^ string_of_int n ^ mark\n`,
  'ui/pages/index.lyno': `type box = { w : int; h : int }
type shape = Circle of int | Rect of box
let area b = b.w * b.h
let shape_of n = if n > 100 then Circle n else Rect { w = n; h = 2 }
let tag n = if n < 3 then \`Low else \`High n

[@route "GET", "/"]
let Index () =
  let n = state 7 in
  let x = state 2.5 in
  let s = state "Héllo, wörld" in
  let t = state "ocaml" in
  let l = state [ 3; 1; 2 ] in
  let o = state (Some 4) in
  let b = state true in
  <main>
    <button onClick={fun () -> n := 1; x := 0.0; s := ""; t := ""; l := []; o := None; b := false}>empty</button>
    <button onClick={fun () -> n := 7; x := 2.5; s := "Héllo, wörld"; t := "ocaml"; l := [ 3; 1; 2 ]; o := Some 4; b := true}>full</button>
${lines.map((e, i) => `    <p id="l${i}">{let n = !n and x = !x and s = !s and t = !t and l = !l and o = !o and b = !b in
      let _ = (n, x, s, t, l, o, b) in (${e})}</p>`).join('\n')}
  </main>
`,
});
const s = await serve(dir, await freePort());
const html = (await ask(s, '/')).text;
check(html.includes('id="l0"'), 'the page is there', html.slice(0, 3000));
const c = html.includes('id="l0"') && await chrome(await freePort());
if (c) {
  const p = await c.page();
  // what the server wrote, before any script
  await p.go(`${s.base}/`);
  const read = `Array.from(document.querySelectorAll('p')).map(p => p.textContent)`;
  const server = await p.js(`(async () => { const d = new DOMParser().parseFromString(await (await fetch('/')).text(), 'text/html'); return Array.from(d.querySelectorAll('p')).map(p => p.textContent); })()`);
  const first = await p.js(read);
  await p.js(`document.querySelectorAll('button')[0].click()`);
  await p.until(`document.querySelector('#l0').textContent === '6'`);
  await p.js(`document.querySelectorAll('button')[1].click()`);
  await p.until(`document.querySelector('#l0').textContent !== '6'`);
  const again = await p.js(read);
  lines.forEach((e, i) => { same(first[i], server[i], `kept: ${e}`); same(again[i], server[i], `again: ${e}`); });
  same(p.errors.filter(e => !/Failure|Not_found|Invalid_argument|Division/.test(e)), [], 'no errors in the browser');
  await c.close();
}
await s.stop();
done('same on both sides');
