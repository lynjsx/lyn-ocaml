(** Makes of a component: OCaml that renders it and gathers what the browser needs of it, and the JavaScript that
    keeps it going there. What can't be said in both is a mistake with its place, never a guess. *)

open Ast
open Know

type hole_use = Enc | Node | Node_in_block | Attr | Cmp | Arg

type unit_out = {
  ufile : file;
  mutable holes : (int * hole_use * int * string) list; (* its number, what for, where, what it is *)
  mutable nholes : int;
  mutable calls : (string, global) Hashtbl.t;           (* server functions the browser calls *)
}

(** One component (or function) being made *)
type out = {
  u : unit_out;
  title : string;
  mutable decls : string list;
  mutable events : string list;
  mutable texts : string list;
  mutable bound : string list;
  mutable blocks : string list;
  mutable page : string list;
  mutable contexts : string list;
  mutable jcalls : string list;
  mutable uses : string list;
  mutable modules : string list;
  mutable n : int;
  states : (int, string) Hashtbl.t;      (* a state variable's uid -> its name in the browser *)
  inits : (string * string) list ref;    (* in a browser component: name, first value *)
  needed : (int, unit) Hashtbl.t;        (* lets and functions of the component that browser code uses *)
  given : (int, unit) Hashtbl.t;         (* parameters of functions, whose values a call may know something of *)
  asked : (int, unit) Hashtbl.t;         (* lets used as a condition *)
  once : (int, int) Hashtbl.t;           (* expressions worked out one time, by id *)
  names : (string, int) Hashtbl.t;       (* what the server works out for the browser, by its key *)
  mutable chunks : (global -> unit);     (* asks for a function's browser code *)
}

type ctx = {
  env : env;
  o : out;
  handler : bool;                        (* runs later, when something happens *)
  waiting : bool;                        (* `await` is possible here *)
  st : string;
  pr : string;
  obj : string;                          (* where this code finds the server's values *)
  each : bool;                           (* inside a list the server goes through *)
  items : string list ref;               (* the OCaml that gathers them, last first *)
  lazies : (int, string) Hashtbl.t;      (* lets with a memo in reach *)
  hoisted : Scope.var list ref option;   (* the component's lets a render function starts with *)
  top : bool;                            (* a function outside any component *)
}

let sprintf = Printf.sprintf

(* ---- small things ---- *)

let js_string s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    (match s.[!i] with
    | '"' -> Buffer.add_string b "\\\""
    | '\\' -> Buffer.add_string b "\\\\"
    | '\n' -> Buffer.add_string b "\\n"
    | '\r' -> Buffer.add_string b "\\r"
    | '\t' -> Buffer.add_string b "\\t"
    | '<' -> Buffer.add_string b "\\u003c"
    | c when Char.code c < 32 -> Printf.bprintf b "\\u%04x" (Char.code c)
    | '\xe2' when !i + 2 < n && s.[!i + 1] = '\x80' && (s.[!i + 2] = '\xa8' || s.[!i + 2] = '\xa9') ->
        Buffer.add_string b (if s.[!i + 2] = '\xa8' then "\\u2028" else "\\u2029");
        i := !i + 2
    | c -> Buffer.add_char b c);
    incr i
  done;
  Buffer.add_char b '"';
  Buffer.contents b

let ml_string = sprintf "%S"

let is_js_name s = s <> "" && (not (Lexer.is_digit s.[0])) && String.for_all (fun c -> Lexer.is_id c && c <> '\'') s
let prop n = if is_js_name n then "." ^ n else "[" ^ js_string n ^ "]"
let key n = if is_js_name n && n <> "__proto__" then n else "[" ^ js_string n ^ "]"
let local (v : Scope.var) = sprintf "%s_%d" (String.map (fun c -> if c = '\'' then '$' else c) v.name) v.uid

(** The line that what follows is on. A parenthesis comes after it, not before: OCaml counts it as a part of what is in it. *)
let sync file pos = sprintf "\n# %d %S\n" (file.line pos) file.path

let new_hole o use pos what =
  let u = o.u in
  u.nholes <- u.nholes + 1;
  u.holes <- (u.nholes, use, pos, what) :: u.holes;
  sprintf "__h%d" u.nholes

let use_module o m = if not (List.mem m o.modules) then o.modules <- m :: o.modules
let use_code o n = if not (List.mem n o.uses) then o.uses <- n :: o.uses
let number o = let n = o.n in o.n <- n + 1; n

let src_of file (e : expr) = String.sub file.src e.s (e.e - e.s)
let short file e =
  let s = String.concat " " (List.filter (( <> ) "") (String.split_on_char ' ' (String.map (fun c -> if c = '\n' then ' ' else c) (src_of file e)))) in
  if String.length s > 60 then String.sub s 0 57 ^ "..." else s

let push ctx item = ctx.items := item :: !(ctx.items)

(** What f gathers goes inside wrap *)
let nest ctx wrap f =
  let items = ref [] in
  let r = f { ctx with items } in
  if !items <> [] then push ctx (wrap (String.concat "; " (List.rev !items)));
  r

let gathered items = if items = [] then "()" else String.concat "; " (List.rev items)

(** The text of an expression where every name is the one it refers to: the same question has the same text *)
let rec key_of env e =
  let b = Buffer.create 32 in
  let squeeze s =
    let p = ref 0 in
    let s = Lexer.(let out = Buffer.create 16 in
      while !p < String.length s do
        if is_space s.[!p] then incr p
        else if at s !p "(*" && not (at s !p "(*)") then p := (try comment s !p with Mistake _ -> String.length s)
        else (Buffer.add_char out s.[!p]; incr p)
      done; Buffer.contents out) in
    Buffer.add_string b s
  in
  (match e.d with
  | Paren a | Typed (a, _) -> Buffer.add_string b (key_of env a)
  | Prefix ("!", a) when (match find env (bare a) with Some { kind = State; _ } -> true | _ -> false) -> Buffer.add_string b (key_of env a)
  | Const (Str s) -> Buffer.add_string b (ml_string s)
  | Ident _ when find env e <> None -> Buffer.add_string b (local (Option.get (find env e)))
  | _ ->
      let at = ref e.s in
      List.iter
        (fun c ->
          squeeze (String.sub env.file.src !at (max 0 (c.s - !at)));
          Buffer.add_char b ' ';
          Buffer.add_string b (key_of env c);
          Buffer.add_char b ' ';
          at := max !at c.e)
        (children e);
      squeeze (String.sub env.file.src !at (e.e - !at)));
  Buffer.contents b

(* ---- patterns ---- *)

let rec expand p : pat list =
  if not (has_vars_under_or p) then [ p ]
  else
    let one a f = List.map (fun a -> { p with p = f a }) (expand a) in
    let many l f =
      List.fold_right (fun a rest -> List.concat_map (fun a -> List.map (fun r -> a :: r) rest) (expand a)) l [ [] ] |> List.map (fun l -> { p with p = f l })
    in
    match p.p with
    | P_or (a, b) -> expand a @ expand b
    | P_construct (c, Some a) -> one a (fun a -> P_construct (c, Some a))
    | P_poly (c, Some a) -> one a (fun a -> P_poly (c, Some a))
    | P_alias (a, x) -> one a (fun a -> P_alias (a, x))
    | P_typed (a, x) -> one a (fun a -> P_typed (a, x))
    | P_exception a -> one a (fun a -> P_exception a)
    | P_tuple l -> many l (fun l -> P_tuple l)
    | P_list l -> many l (fun l -> P_list l)
    | P_array l -> many l (fun l -> P_array l)
    | P_cons (a, b) -> many [ a; b ] (function [ a; b ] -> P_cons (a, b) | _ -> assert false)
    | P_record fs ->
        let ps = List.filter_map (fun (_, _, p) -> p) fs in
        many ps (fun l ->
            let rest = ref l in
            P_record (List.map (fun (n, at, p) -> match p with None -> (n, at, None) | Some _ -> let x = List.hd !rest in rest := List.tl !rest; (n, at, Some x)) fs))
    | _ -> [ p ]

let js_int pos s =
  match s.[String.length s - 1] with
  | 'L' | 'l' | 'n' -> mistake pos "The browser has no int64, int32 or nativeint: use int"
  | _ ->
      let t = String.concat "" (String.split_on_char '_' s) in
      (match int_of_string_opt t with
       | Some i when abs i <= 9007199254740991 -> ()
       | _ -> mistake pos "%s is too large for the browser: its whole numbers go up to 9007199254740991" s);
      if t.[0] = '-' then "(" ^ t ^ ")" else t

let js_float s =
  let t = String.concat "" (String.split_on_char '_' s) in
  let t = if t.[String.length t - 1] = '.' then t ^ "0" else t in
  if t.[0] = '-' then "(" ^ t ^ ")" else t

let js_const pos = function
  | Int s -> js_int pos s
  | Float s -> js_float s
  | Str s -> js_string s
  | Char c -> js_string (String.make 1 c)
  | Unit -> "null"

(** What p asks of x, and the names it gives: (variable, value) *)
let rec pat_js env (top : pat) p x : string list * (Scope.var * string) list =
  let go = pat_js env top in
  let many l = List.fold_left (fun (c, b) (c', b') -> (c @ c', b @ b')) ([], []) l in
  let var n = Scope.binder env.t top n in
  match p.p with
  | P_any | P_const Unit -> ([], [])
  | P_var n -> ([], [ (var n, x) ])
  | P_const c -> ([ sprintf "%s===%s" x (js_const p.pats c) ], [])
  | P_range (a, b) -> ([ sprintf "L.within(%s,%s,%s)" x (js_string (String.make 1 a)) (js_string (String.make 1 b)) ], [])
  | P_construct ([ "true" ], None) -> ([ x ^ "===true" ], [])
  | P_construct ([ "false" ], None) -> ([ x ^ "===false" ], [])
  | P_construct (c, a) -> con env p ("" ^ last c) a x top
  | P_poly (c, a) -> con env p ("`" ^ c) a x top
  | P_tuple l -> many (List.mapi (fun i p -> go p (sprintf "%s[%d]" x i)) l)
  | P_list l | P_array l ->
      let c, b = many (List.mapi (fun i p -> go p (sprintf "%s[%d]" x i)) l) in
      (sprintf "%s.length===%d" x (List.length l) :: c, b)
  | P_cons _ ->
      let rec heads p acc = match p.p with P_cons (a, b) -> heads b (a :: acc) | _ -> (List.rev acc, p) in
      let hs, tl = heads p [] in
      let n = List.length hs in
      let c, b = many (List.mapi (fun i p -> go p (sprintf "%s[%d]" x i)) hs) in
      let c', b' = go tl (sprintf "%s.slice(%d)" x n) in
      ((sprintf "%s.length>=%d" x n :: c) @ c', b @ b')
  | P_record fs ->
      many
        (List.map
           (fun (n, _, p) -> let x = x ^ prop (last n) in match p with Some p -> go p x | None -> ([], [ (var (last n), x) ]))
           fs)
  | P_or (a, b) ->
      let all p = match go p x with [], _ -> "true" | c, _ -> String.concat "&&" c in
      ([ sprintf "(%s||%s)" (all a) (all b) ], [])
  | P_alias (a, n) -> let c, b = go a x in (c, (var n, x) :: b)
  | P_typed (a, _) -> go a x
  | P_exception _ -> mistake p.pats "`exception` in a match can't be used in the browser: use try ... with"

and con env p name a x top =
  let is = sprintf "%s.$===%s" x (js_string name) in
  match a with
  | None | Some { p = P_any; _ } -> ([ is ], [])
  | Some a ->
      let n = match env.file.arity name with Some n -> n | None -> ( match a.p with P_tuple l -> List.length l | _ -> 1) in
      let parts = match a.p with P_tuple l when n = List.length l && n > 1 -> l | _ -> [ a ] in
      ignore p;
      let l = List.mapi (fun i p -> pat_js env top p (sprintf "%s.a[%d]" x i)) parts in
      (is :: List.concat_map fst l, List.concat_map snd l)

let bind_js env binds =
  String.concat ""
    (List.map (fun ((v : Scope.var), x) -> Hashtbl.replace env.locals v.uid (local v); sprintf "const %s=%s;" (local v) x) binds)

let set_static env p = List.iter (fun n -> (Scope.binder env.t p n).static <- true) (pat_vars p); Hashtbl.reset env.memo

(* ---- OCaml ---- *)

(** e as OCaml. blk: it is in markup the browser makes too, where components are written for it to take over *)
let rec ml ?(blk = false) ctx e : string =
  let env = ctx.env in
  let file = env.file in
  let go = ml ~blk ctx in
  let is_state e = match find env (bare e) with Some { kind = State; _ } -> true | _ -> false in
  let text =
    match e.d with
    | Jsx j -> jsx ~blk ctx e j ^ sync file e.e
    | Ident _ when is_state e -> "(!" ^ (Option.get (find env e)).name ^ ")"
    | Prefix ("!", a) when is_state a -> "(!" ^ (Option.get (find env (bare a))).name ^ ")"
    | Infix (":=", _, a, b) when is_state a -> sprintf "%s := %s" (Option.get (find env (bare a))).name (gap file a.e b.s ":=" ^ go b)
    | Apply ({ d = Ident [ ("incr" | "decr") as f ]; _ }, [ (Plain, _, a) ]) when is_state a -> sprintf "%s %s" f (Option.get (find env (bare a))).name
    | Infix ((("<" | ">" | "<=" | ">=") as o), _, a, b) when not (is_number a || is_number b) ->
        sprintf "((Lyn.Ui.comparable %s (%s)) %s%s (%s))" (new_hole ctx.o Cmp a.s (short file a)) (go a) o (gap file a.e b.s o) (go b)
    | Ident [ (("compare" | "min" | "max") as f) ] when find env e = None -> sprintf "(Lyn.Ui.%s_ok %s)" f (new_hole ctx.o Cmp e.s f)
    | Apply (f, args) ->
        let b = Buffer.create 64 in
        Buffer.add_string b (go f);
        let at = ref f.e in
        List.iter
          (fun (l, i, a) ->
            Buffer.add_string b (String.sub file.src !at (i - !at));
            (match l with
            | (Lab x | Opt x) when a.s = i + 1 -> Printf.bprintf b "%c%s:%s" file.src.[i] x (go a)
            | _ -> Buffer.add_string b (String.sub file.src i (a.s - i)); Buffer.add_string b (go a));
            at := a.e)
          args;
        Buffer.add_string b (String.sub file.src !at (e.e - !at));
        Buffer.contents b
    | Record (base, fs) ->
        let path = String.concat "." in
        sprintf "{ %s%s }%s"
          (match base with Some b -> go b ^ " with " | None -> "")
          (String.concat "; "
             (List.map
                (fun (n, at, v) ->
                  match v with
                  | Some v -> sprintf "%s%s = %s(%s)" (sync file at) (path n) (sync file v.s) (go v)
                  | None -> ( match Hashtbl.find_opt env.t.puns at with Some { kind = State; name; _ } -> sprintf "%s = !%s" (path n) name | _ -> sync file at ^ path n))
                fs))
          (sync file e.e)
    | If (c, a, None) when markup env a -> sprintf "(if %s%s then %s%s else Lyn.Ui.nothing)" (sync file c.s) (go c) (sync file a.s) (go a)
    | Let (_, bs, _) when List.exists (fun b -> Scope.special b.bexpr <> None && (match (bare b.bexpr).d with Apply (f, _) -> find env f = None | _ -> false)) bs ->
        let b = List.find (fun b -> Scope.special b.bexpr <> None) bs in
        mistake b.bexpr.s "State belongs at the start of a component, not inside a condition, a list or a function"
    | _ -> copy file e go
  in
  match Hashtbl.find_opt ctx.o.once e.id with
  | Some n -> sprintf "(Lyn.Ui.once __i %d (fun () -> %s))" n text
  | None -> text

and is_number e = match (bare e).d with Const (Int _ | Float _) -> true | Infix (("+" | "-" | "*" | "/" | "mod" | "+." | "-." | "*." | "/."), _, _, _) -> true | _ -> false

(** The text between two expressions, for its comments and line breaks, without what stands there *)
and gap file a b _what = String.concat "" (List.init (max 0 (file.line b - file.line a)) (fun _ -> "\n"))

(** e as it is written, with its parts made by go *)
and copy file e go =
  let b = Buffer.create 64 in
  let at = ref e.s in
  List.iter
    (fun c ->
      Buffer.add_string b (String.sub file.src !at (c.s - !at));
      Buffer.add_string b (go c);
      at := c.e)
    (children e);
  Buffer.add_string b (String.sub file.src !at (e.e - !at));
  Buffer.contents b

(** e with what it results in made by f: through if, match and let *)
and tails ctx e ~(other : expr -> string) (f : expr -> string) =
  let file = ctx.env.file in
  match e.d with
  | Paren a -> "(" ^ tails ctx a ~other f ^ ")"
  | If (c, a, Some b) -> sprintf "(if %s%s then %s else %s)" (sync file c.s) (other c) (f a) (f b)
  | If (c, a, None) -> sprintf "(if %s%s then %s else Lyn.Ui.nothing)" (sync file c.s) (other c) (f a)
  | Match (_, cs) | Try (_, cs) ->
      let bodies = List.map (fun c -> c.body) cs in
      sync file e.s ^ "(" ^ copy file e (fun x -> if List.memq x bodies then "(" ^ f x ^ ")" else other x) ^ ")"
  | Let (_, bs, b) when not (List.exists (fun b -> Scope.special b.bexpr <> None) bs) -> sync file e.s ^ "(" ^ copy file e (fun x -> if x == b then f x else other x) ^ ")"
  | Seq (_, b) | Open (_, b) -> sync file e.s ^ "(" ^ copy file e (fun x -> if x == b then f x else other x) ^ ")"
  | _ -> f e

(** What stands between tags, as markup *)
and kid ?(blk = false) ctx e =
  match e.d with
  | Jsx _ -> ml ~blk ctx e
  | Paren _ | If _ | Match _ | Try _ | Let _ | Seq _ | Open _ -> tails ctx e ~other:(ml ~blk ctx) (kid ~blk ctx)
  | Const (Str s) -> sprintf "(Lyn.Ui.text %s)" (ml_string s)
  | _ ->
      let env = ctx.env in
      let h = new_hole ctx.o (if blk && (not env.browser) && not (dyn env e) then Node_in_block else Node) e.s (short env.file e) in
      sprintf "(Lyn.Ui.child %s%s (%s))" h (sync env.file e.s) (ml ~blk ctx e)

and kids ?(blk = false) ctx l one =
  ignore blk;
  "[" ^ String.concat "; " (List.map (function K_text s -> sprintf "Lyn.Ui.text %s" (ml_string s) | K_expr e -> one e) l) ^ "]"

(** An attribute's value as OCaml: (name, value) *)
and attribute ?(blk = false) ctx tag (a : attr) =
  let file = ctx.env.file in
  match a.value with
  | A_str s -> sprintf "Lyn.Ui.str %s %s" (ml_string a.name) (ml_string s)
  | A_true -> sprintf "Lyn.Ui.on %s" (ml_string a.name)
  | A_expr e when is_event a.name -> handler_type ~blk ctx e
  | A_expr e ->
      ignore tag;
      let h = new_hole ctx.o Attr e.s (sprintf "%s={%s}" a.name (short file e)) in
      sprintf "Lyn.Ui.attr %s %s%s (%s)" (ml_string a.name) h (sync file e.s) (ml ~blk ctx e)

(** A handler in OCaml is there for ocamlc to check it *)
and handler_type ?(blk = false) ctx e =
  let h = new_hole ctx.o Arg e.s (short ctx.env.file e) in
  sprintf "Lyn.Ui.check_handler %s (fun () -> %s(%s))" h (sync ctx.env.file e.s) (ml ~blk ctx e)

(** A name that is one or two letters away from one that means something: on a tag it would be an attribute like any
    other, and what permission="x" should hide would be shown to everybody *)
and check_spelling tag (a : attr) =
  let low = String.lowercase_ascii a.name in
  let to_ most name = low <> "" && distance low (String.lowercase_ascii name) <= most in
  let no name = mistake a.at "`%s` isn't an attribute. Did you mean %s?" a.name name in
  if a.name <> "permission" && to_ 2 "permission" then no "permission"
  else if a.name <> "key" && to_ 1 "key" then no "key"
  else if is_event a.name && not (String.contains tag '-') then (* (an element of its own has events of its own) *)
    let event = String.sub low 2 (String.length low - 2) in
    let near = List.sort compare (List.map (fun e -> (distance event (String.lowercase_ascii e), e)) Entities.events) in
    (* (closed and shown are events of the app's own, that say what has happened: not slips in close and show) *)
    let happened e = let e = String.lowercase_ascii e in List.exists (fun ending -> event = e ^ ending) [ "d"; "n"; "ed" ] in
    match near with (d, e) :: _ when d > 0 && d <= (if String.length event < 9 then 1 else 2) && not (happened e) -> no ("on" ^ e) | _ -> ()

and check_attrs j =
  let tag = match j.tag with [ t ] -> t | _ -> "" in
  List.iter
    (fun (a : attr) ->
      let low = String.lowercase_ascii a.name in
      if List.mem a.name [ "className"; "htmlFor" ] then mistake a.at "Write `%s`, as HTML does" (if a.name = "className" then "class" else "for");
      if String.length low > 2 && String.sub low 0 2 = "on" && not (is_event a.name) then
        mistake a.at "`%s` isn't allowed: a handler is on%c%s={fun e -> ...}" a.name (Char.uppercase_ascii low.[2]) (String.sub low 3 (String.length low - 3));
      if is_event a.name && (match a.value with A_expr _ -> false | _ -> true) then mistake a.at "`%s` takes a function: %s={fun e -> ...}" a.name a.name;
      if low = "srcdoc" then mistake a.at "`srcdoc` isn't allowed: it would run as a page of its own";
      if a.name = "html" && j.kids <> [] then mistake a.at "An element has html={...} or children, not both";
      check_spelling tag a)
    j.attrs;
  if List.mem tag [ "script"; "base" ] then mistake (j.tags - 1) "<%s> can't be used in markup: put scripts in public/ and name them in lyn.json" tag;
  if List.mem tag Entities.void && j.kids <> [] then mistake (j.tags - 1) "<%s> has no children" tag

(** permission="x" on any tag: only for who has it *)
and split_permission j =
  let p, attrs = List.partition (fun (a : attr) -> a.name = "permission") j.attrs in
  ((match p with { value = A_str s; _ } :: _ -> Some s | { at; _ } :: _ -> mistake at "permission takes a name in quotes: permission=\"items.edit\"" | [] -> None), { j with attrs })

and jsx ?(blk = false) ctx e j =
  let perm, j = split_permission j in
  let body =
    if j.tag = [] then sprintf "(Lyn.Ui.frag %s)" (kids ~blk ctx j.kids (kid ~blk ctx))
    else if is_component j then component_ml ~blk ctx e j (fun l -> kids ~blk ctx l (kid ~blk ctx))
    else (
      check_attrs j;
      sprintf "(Lyn.Ui.el %s [%s] %s)" (ml_string (List.hd j.tag))
        (String.concat "; " (List.filter_map (fun (a : attr) -> if a.name = "key" then None else Some (attribute ~blk ctx j.tag a)) j.attrs))
        (kids ~blk ctx j.kids (kid ~blk ctx)))
  in
  match perm with Some p -> sprintf "(if Lyn.Prelude.allowed %s then %s else Lyn.Ui.nothing)" (ml_string p) body | None -> body

(** <Card title="x">...</Card> as a call of its function *)
and component_ml ?(blk = false) ctx e j inner =
  let env = ctx.env in
  let c = env.file.comp j.tags j.tag in
  if c.page then mistake j.tags "<%s> is a page: it has an address, not a tag" (String.concat "." j.tag);
  let args =
    List.filter_map
      (fun (a : attr) ->
        if a.name = "key" then None
        else
          match List.find_opt (fun p -> p.plabel <> Plain && param_name p = a.name) c.cparams with
          | None ->
              let names = List.filter_map (fun p -> if p.plabel = Plain then None else Some (param_name p)) c.cparams in
              mistake a.at "<%s> has no attribute `%s`%s" (String.concat "." j.tag) a.name
                (if names = [] then ": it takes none" else sprintf ". It has %s" (String.concat ", " names))
          | Some _ ->
              Some
                (match a.value with
                | A_str s -> sprintf "~%s:%s%s" a.name (sync env.file a.at) (ml_string s)
                | A_true -> sprintf "~%s:true" a.name
                | A_expr x -> sprintf "~%s:%s(%s)" a.name (sync env.file x.s) (ml ~blk ctx x)))
      j.attrs
  in
  List.iter
    (fun p ->
      match p.plabel with
      | Lab "children" -> if j.kids = [] then mistake j.tags "<%s> needs children between its tags" (String.concat "." j.tag)
      | Lab n when not (List.exists (fun (a : attr) -> a.name = n) j.attrs) -> mistake j.tags "<%s> needs the attribute `%s`" (String.concat "." j.tag) n
      | _ -> ())
    c.cparams;
  let takes_kids = List.exists (fun p -> param_name p = "children" && p.plabel <> Plain) c.cparams in
  if j.kids <> [] && not takes_kids then mistake j.tags "<%s> takes no children: let %s ~children ... shows them with {children}" (String.concat "." j.tag) (last j.tag);
  ignore e;
  let args = if j.kids = [] then args else args @ [ sprintf "~children:(Lyn.Ui.frag %s)" (inner j.kids) ] in
  let own f = if c.cfile.path = env.file.path then last (String.split_on_char '.' f) else f in
  let call f = let f = own f in sprintf "%s(%s %s ())" (sync env.file j.tags) f (String.concat " " args) in
  if not blk then call c.island else if as_html ctx e c then sprintf "(Lyn.Ui.in_block %s)" (call c.island) else call c.plain

(** A component the browser can't render, with nothing in it that changes: its HTML goes along as it is *)
and as_html ctx e c = (not ctx.env.browser) && (not ctx.top) && c.ok () <> Ok () && not (live ctx.env e || interactive c || has_island ctx.env e)

(* ---- conditions ---- *)


(** A function as a value: it is made in the browser too, and never sent *)
let rec is_function env e =
  match (bare e).d with
  | Fun _ | Function _ | Op _ -> true
  | Ident path -> (
      match find env (bare e) with
      | Some { kind = Fn _; _ } -> true
      | Some { kind = Let b; from; _ } when from < e.s -> is_function env b.bexpr
      | Some _ -> false
      | None -> (
          match env.file.value path with
          | Some { def = Fun_ _ | Server _; _ } -> true
          | Some _ -> false
          | None -> ( match Jslib.find path with Some (_, n) -> n > 0 | None -> false)))
  | Apply _ -> (
      match applied (bare e) with
      | Some (f, args) -> (
          let given = List.length args in
          match (bare f).d with
          | Ident path -> (
              match find env (bare f) with
              | Some { kind = Fn (ps, _); _ } -> given < List.length ps
              | Some _ -> false
              | None -> (
                  match env.file.value path with
                  | Some { def = Fun_ (ps, _) | Server ps; _ } -> given < List.length (List.filter (fun p -> match p.plabel with Opt _ -> false | _ -> true) ps)
                  | Some _ -> false
                  | None -> ( match Jslib.find path with Some (_, n) -> given < n | None -> false)))
          | _ -> false)
      | None -> false)
  | If (_, a, Some b) -> is_function env a || is_function env b
  | _ -> false

(** Whether e is true or false, as far as its text says *)
let rec boolean env e =
  match (bare e).d with
  | Construct ([ ("true" | "false") ], None) | Infix (("&&" | "||" | "&" | "or" | "=" | "<>" | "==" | "!=" | "<" | ">" | "<=" | ">="), _, _, _) | Apply ({ d = Ident [ "not" ]; _ }, [ _ ]) -> true
  | If (_, a, Some b) -> boolean env a || boolean env b
  | Let (_, _, b) | Seq (_, b) -> boolean env b
  | Match (_, cs) -> List.exists (fun (c : case) -> boolean env c.body) cs
  | Ident _ -> (match find env (bare e) with Some { kind = Let b; from; _ } when from < e.s -> boolean env b.bexpr | _ -> false)
  | _ -> false

(** Whether a function asks its parameter v as a condition *)
let rec asks ?(depth = 0) env (v : Scope.var) b =
  let is x = match find env (bare x) with Some w -> w == v | None -> false in
  Seq.exists
    (fun x ->
      match x.d with
      | If (c, _, _) -> is c
      | Infix (("&&" | "||" | "&" | "or"), _, a, b) -> is a || is b
      | Infix (("=" | "<>" | "==" | "!="), _, a, b) -> (is a && boolean env b) || (is b && boolean env a)
      | Apply ({ d = Ident [ "not" ]; _ }, [ (_, _, a) ]) -> is a
      | Apply (f, args) when depth < 8 && List.exists (fun (_, _, a) -> is a) args -> (
          (* handed on to another function of the component, under its name for it *)
          match find env (bare f) with
          | Some { kind = Fn (ps, b'); _ } ->
              let rec plain ps args = match (ps, args) with
                | { plabel = Plain; ppat; _ } :: ps, (Plain, _, a) :: args -> (is a && to_ ppat b') || plain ps args
                | { plabel = Plain; _ } :: _, [] | [], _ -> false
                | _ :: ps, args -> plain ps args
              and to_ (p : pat) b' = match p.p with P_var n | P_typed ({ p = P_var n; _ }, _) -> asks ~depth:(depth + 1) env (Scope.binder env.t p n) b' | _ -> false in
              plain ps (List.filter (fun (l, _, _) -> l = Plain) args)
              || List.exists (fun (l, _, a) -> is a && List.exists (fun p -> l <> Plain && p.plabel = l && to_ p.ppat b') ps) args
          | _ -> false)
      | Match (a, _) -> is a || (match (bare a).d with Tuple l -> List.exists is l | _ -> false)
      | _ -> false)
    (Scope.all b)

let conj = function [] -> "Lyn.Bdd.Yes" | l -> List.fold_right (fun a b -> if b = "" then a else sprintf "(Lyn.Ui.b_and %s (fun () -> %s))" a b) l ""

(** The values a match looks at, one by one when it takes a tuple apart *)
let match_parts x (cs : case list) =
  match (bare x).d with
  | Tuple l when List.for_all (fun (c : case) -> List.for_all (fun p -> match p.p with P_tuple _ | P_any -> true | _ -> false) (expand c.cpat)) cs -> l
  | _ -> [ x ]

let rec bare_pat p = match p.p with P_typed (a, _) -> bare_pat a | _ -> p
let pat_src env (p : pat) = String.sub env.file.src p.pats (p.pate - p.pats)

let static ctx e = (not ctx.env.browser) && (not ctx.top) && (not (dyn ctx.env e)) && not (ctx.handler && does ctx.env e)

(** The OCaml that says what is known of condition e: a Lyn.Bdd.t. Questions about state stay open in it. *)
let rec bdd ctx e =
  let env = ctx.env in
  let ask () = sprintf "(Lyn.Ui.ask __c %s)" (ml_string (key_of env e)) in
  if static ctx e then sprintf "(Lyn.Ui.holds (fun () -> %s%s))" (sync env.file e.s) (ml ctx e)
  else
    let iff a b = sprintf "(let __a = %s and __b = %s in Lyn.Bdd.ite __a __b (Lyn.Bdd.negate __b))" (bdd ctx a) (bdd ctx b) in
    match e.d with
    | Paren a | Typed (a, _) -> bdd ctx a
    | Infix (("&&" | "&"), _, a, b) -> sprintf "(Lyn.Ui.b_and %s (fun () -> %s))" (bdd ctx a) (bdd ctx b)
    | Infix (("||" | "or"), _, a, b) -> sprintf "(Lyn.Ui.b_or %s (fun () -> %s))" (bdd ctx a) (bdd ctx b)
    | Apply ({ d = Ident [ "not" ]; _ }, [ (_, _, a) ]) -> sprintf "(Lyn.Bdd.negate %s)" (bdd ctx a)
    | Construct ([ "true" ], None) -> "Lyn.Bdd.Yes"
    | Construct ([ "false" ], None) -> "Lyn.Bdd.No"
    | If (c, a, Some b) -> sprintf "(Lyn.Ui.b_if %s (fun () -> %s) (fun () -> %s))" (bdd ctx c) (bdd ctx a) (bdd ctx b)
    | Infix (("=" | "=="), _, a, b) when boolean env a || boolean env b -> iff a b
    | Infix (("<>" | "!="), _, a, b) when boolean env a || boolean env b -> sprintf "(Lyn.Bdd.negate %s)" (iff a b)
    | Infix ("<>", _, a, b) -> sprintf "(Lyn.Bdd.negate (Lyn.Ui.ask __c %s))" (ml_string (equal_key env a b))
    | Infix ("=", _, a, b) -> sprintf "(Lyn.Ui.ask __c %s)" (ml_string (equal_key env a b))
    | Seq (_, b) -> bdd ctx b
    | Let (_, bs, body) when List.for_all (fun b -> match b.bpat.p with P_var _ -> true | _ -> false) bs && not (List.exists (fun b -> is_function env b.bexpr) bs) ->
        let made = List.map (fun b -> let v = Scope.binder env.t b.bpat (List.hd (pat_vars b.bpat)) in
            if dyn env b.bexpr then sprintf "__b_%d __c = %s" v.uid (bdd ctx b.bexpr) else (v.static <- true; Hashtbl.reset env.memo; sprintf "%s = %s%s" v.name (sync env.file b.bexpr.s) (ml ctx b.bexpr))) bs in
        sprintf "(let %s in %s)" (String.concat " and " made) (bdd ctx body)
    | Match (x, cs) ->
        let parts = match_parts x cs in
        let asked = List.map (fun p -> if static ctx p && not (markup env p) then (Some p, p) else (None, p)) parts in
        let arms =
          List.concat_map
            (fun (c : case) ->
              List.map
                (fun p ->
                  let known, wraps = fits ctx e.s asked c p (fun _ _ -> ()) in
                  let guard = match c.guard with Some g -> [ bdd ctx g ] | None -> [] in
                  let wrap t = List.fold_left (fun t (x, pt) -> sprintf "(match %s with %s -> (%s) | _ -> Lyn.Bdd.No)" (ml ctx x) pt t) t wraps in
                  let body = bdd ctx c.body in
                  (wrap (conj (known @ guard)), wrap body))
                (expand c.cpat))
            cs
        in
        List.fold_right (fun (c, b) rest -> sprintf "(Lyn.Ui.b_if %s (fun () -> %s) (fun () -> %s))" c b rest) arms "Lyn.Bdd.No"
    | Ident _ -> (
        match find env e with
        | Some ({ kind = Let b; _ } as v) when Hashtbl.mem env.locals v.uid ->
            (* a name in a handler: what it was when it got its value *)
            if not (boolean env b.bexpr && match b.bpat.p with P_var _ -> true | _ -> false) then ask ()
            else
              let here = Option.value ~default:[] (Hashtbl.find_opt env.t.seen e.id) in
              if List.for_all (fun (x : Scope.var) -> match List.assoc_opt x.name here with Some y -> x == y | None -> false) (Scope.free env.t b.bexpr) then
                sprintf "(let __c = Lyn.Ui.at __c %d in %s)" v.uid (bdd ctx b.bexpr)
              else mistake e.s "`%s` uses a name that means something else here: give one of them another name" v.name
        | Some { kind = Let _; uid; _ } ->
            Hashtbl.replace ctx.o.asked uid ();
            sprintf "(__b_%d __c)" uid
        | Some v when Hashtbl.mem ctx.o.given v.uid -> sprintf "(Lyn.Ui.ask_given __c %d)" v.uid
        | _ -> ask ())
    | Apply _ -> (
        match applied e with
        | Some (f, args) -> (
            match find env (bare f) with
            | Some { kind = Fn (ps, b); uid; _ } when (not (recursive env uid b)) && List.length args >= List.length (List.filter (fun p -> match p.plabel with Opt _ -> false | _ -> true) ps) ->
                Hashtbl.replace ctx.o.asked uid ();
                sprintf "(Lyn.Ui.answer __c [%s] (__b_%d __c))" (given ctx ps args b) uid
            | _ -> ask ())
        | None -> ask ())
    | _ -> ask ()

(** Whether a function comes back to itself *)
and recursive env uid b =
  let rec go seen b =
    List.exists (fun (v : Scope.var) -> v.uid = uid || (match v.kind with Fn (_, b) when not (List.mem v.uid seen) -> go (v.uid :: seen) b | _ -> false)) (Scope.free env.t b)
  in
  go [] b

(** What is known of the values a function of the component is given, where it asks them *)
and given ctx ps args b =
  let env = ctx.env in
  let left = ref args in
  let take f = match List.partition f !left with x :: more, rest -> left := more @ rest; Some x | [], _ -> None in
  String.concat "; "
    (List.filter_map
       (fun p ->
         let got = match p.plabel with
           | Plain -> take (fun (l, _, _) -> l = Plain)
           | Lab n -> take (fun (l, _, _) -> l = Lab n)
           | Opt n -> ignore (take (fun (l, _, _) -> l = Lab n || l = Opt n)); None in
         match (got, p.ppat.p) with
         | Some (_, _, x), (P_var n | P_typed ({ p = P_var n; _ }, _)) ->
             let v = Scope.binder env.t p.ppat n in
             if asks env v b then Some (sprintf "(%d, %s)" v.uid (bdd ctx x)) else None
         | _ -> None)
       ps)

(** What is known of one case: whether each of the values fits its pattern, and the server's values whose patterns
    give names. test is told of each question the server answers. *)
and fits ctx pos asked (c : case) p test =
  let env = ctx.env in
  let n = List.length asked in
  let subs = match p.p with P_tuple l when n > 1 -> l | P_any when n > 1 -> List.map (fun _ -> p) asked | _ -> [ p ] in
  let known = ref [] and wraps = ref [] in
  List.iteri
    (fun i (sub : pat) ->
      match List.nth asked i with
      | Some x, _ ->
          let pt = pat_src env sub in
          if pat_vars sub <> [] then (
            List.iter (fun v -> (Scope.binder env.t c.cpat v).static <- true) (pat_vars sub);
            Hashtbl.reset env.memo;
            wraps := (x, pt) :: !wraps);
          if not (sure sub) then (
            let t = sprintf "(fun () -> match %s%s with %s%s -> true | _ -> false)" (sync env.file x.s) (ml ctx x) (sync env.file sub.pats) pt in
            test i t;
            known := sprintf "(Lyn.Ui.holds %s)" t :: !known)
      | None, x when not (sure sub) ->
          known :=
            (match (bare_pat sub).p with
            | _ when x.d = Const Unit -> sprintf "(Lyn.Ui.ask __c %S)" (sprintf "%d/%d" pos sub.pats)
            | P_construct ([ "true" ], None) -> bdd ctx x
            | P_construct ([ "false" ], None) -> sprintf "(Lyn.Bdd.negate %s)" (bdd ctx x)
            | P_const k ->
                let a = key_of env x and b = match k with Str s -> ml_string s | _ -> pat_src env sub in
                sprintf "(Lyn.Ui.ask __c %S)" (if a < b then a ^ "==" ^ b else b ^ "==" ^ a)
            | _ -> sprintf "(Lyn.Ui.ask __c %S)" (key_of env x ^ "~" ^ pat_src env sub))
            :: !known
      | _ -> ())
    subs;
  Hashtbl.reset env.memo;
  (List.rev !known, !wraps)

and equal_key env a b = let a = key_of env a and b = key_of env b in if a < b then a ^ "==" ^ b else b ^ "==" ^ a

(* ---- JavaScript ---- *)

(** What the server works out for the browser: a static expression outside a function's own variables *)

let rec is_path e = match e.d with Ident _ | Const _ -> true | Field (a, _) | Paren a | Typed (a, _) -> is_path a | Prefix ("!", a) -> is_path a | _ -> false

let rec literal e =
  match e.d with
  | Const _ -> true
  | Construct (_, None) | Poly (_, None) -> true
  | Construct (_, Some a) | Poly (_, Some a) | Paren a | Typed (a, _) -> literal a
  | List l | Tuple l | Array l -> List.for_all literal l
  | Record (None, fs) -> List.for_all (fun (_, _, v) -> match v with Some v -> literal v | None -> false) fs
  | _ -> false

let rec has_call env e = applied e <> None || List.exists (has_call env) (children e)

(** Reads a value the server worked out *)
let capture ctx e =
  let env = ctx.env in
  let k = key_of env e in
  let n = match Hashtbl.find_opt ctx.o.names k with Some n -> n | None -> let n = number ctx.o in Hashtbl.replace ctx.o.names k n; n in
  let name = sprintf "c%d" n in
  if has_call env e && not ctx.each then (
    let o = ctx.o in
    if not (Hashtbl.mem o.once e.id) then Hashtbl.replace o.once e.id n);
  let h = new_hole ctx.o Enc e.s (short env.file e) in
  push ctx (sprintf "Lyn.Ui.cap __c %S %s (fun () -> %s%s)" name h (sync env.file e.s) (ml ctx e));
  sprintf "$(%s,%S)" ctx.obj name

let wrap_async ctx e body = if ctx.waiting && waits ctx.env e then sprintf "(await (async()=>{%s})())" body else sprintf "(()=>{%s})()" body

let rec js ctx e : string =
  let env = ctx.env in
  let go = js ctx in
  match e.d with
  | Paren a | Typed (a, _) -> js ctx a
  | Const c -> js_const e.s c
  | Jsx j -> jsx_js ctx e j
  | Construct ([ "true" ], None) -> "true"
  | Construct ([ "false" ], None) -> "false"
  | Construct ([ "None" ], None) -> "L.none"
  | List [] -> "[]"
  | Construct (c, None) -> sprintf "{$:%s}" (js_string (last c))
  | Poly (c, None) -> sprintf "{$:%s}" (js_string ("`" ^ c))
  | _ when static ctx e && (not (markup env e)) && (not (is_function env e)) && (if ctx.handler then is_path e || servers_question env e else true) -> capture ctx e
  | Ident path -> ident ctx e path
  | Construct (c, Some a) -> construct ctx (last c) a
  | Poly (c, Some a) -> sprintf "{$:%s,a:[%s]}" (js_string ("`" ^ c)) (go a)
  | Tuple l | List l | Array l -> "[" ^ String.concat "," (List.map go l) ^ "]"
  | Record (None, fs) -> "({" ^ String.concat "," (List.map (record_field ctx) fs) ^ "})"
  | Record (Some b, fs) -> sprintf "L.with(%s,{%s})" (go b) (String.concat "," (List.map (record_field ctx) fs))
  | Field (r, f) -> (
      match find env (bare r) with
      | Some ({ kind = Call_; _ } as v) -> (
          let n = last f in
          let name = Hashtbl.find ctx.o.states v.uid in
          match n with
          | "data" -> sprintf "L.got(%s[%S])" ctx.st (name ^ ".data")
          | "error" -> sprintf "L.opt(%s[%S])" ctx.st (name ^ ".error")
          | "loading" | "progress" | "code" -> sprintf "%s[%S]" ctx.st (name ^ "." ^ n)
          | "run" -> sprintf "(()=>{%s.__call(%s);})" ctx.st (String.sub name 4 (String.length name - 4))
          | _ -> mistake e.s "call gives data, error, loading, progress, code and run, not %s" n)
      | _ -> go r ^ prop (last f))
  | Set_field _ -> mistake e.s "The browser doesn't change records in place: x := { !x with field = value }"
  | Index (a, i) -> sprintf "L.Array_get(%s,%s)" (go a) (go i)
  | Str_index (a, i) -> sprintf "L.String_get(%s,%s)" (go a) (go i)
  | Prefix ("!", a) -> (
      match find env (bare a) with
      | Some { kind = State; _ } -> go a
      | _ -> go a ^ ".contents")
  | Prefix (("~-" | "~-."), a) -> sprintf "(-%s)" (go a)
  | Prefix (("~+" | "~+."), a) -> go a
  | Prefix (o, _) -> mistake e.s "The operator %s can't be used in the browser" o
  | Infix (("|>" | "@@"), _, _, _) | Apply _ -> (
      match applied e with Some (f, args) -> call ctx e f args | None -> assert false)
  | Infix (o, at, a, b) -> infix ctx o at a b
  | If (c, a, b) ->
      let cj = go c in
      let aj, bj = either ctx c (fun ctx -> js ctx a) (fun ctx -> match b with Some b -> js ctx b | None -> "null") in
      sprintf "(%s?%s:%s)" cj aj bj
  | Match _ | Let _ | Seq _ | Try _ | While _ | For _ | Open _ | Assert _ -> wrap_async ctx e (stmts ctx e ~ret:true)
  | Function _ | Fun _ -> lambda ctx e
  | Op o -> operator_fn e.s o
  | Lazy _ -> mistake e.s "lazy can't be used in the browser"

(** `allowed "x"` and the like: the server answers while it renders, also for a handler *)
and servers_question env e =
  match applied e with
  | Some ({ d = Ident ([ "allowed" ] | "Auth" :: _) as d; _ } as f, _) -> find env f = None && d = d
  | _ -> ( match e.d with Infix (("&&" | "||" | "=" | "<>"), _, a, b) -> servers_question env a || servers_question env b | Paren a -> servers_question env a | _ -> false)

and record_field ctx (n, at, v) =
  key (last n) ^ ":"
  ^
  match v with
  | Some v -> js ctx v
  | None -> (
      match Hashtbl.find_opt ctx.env.t.puns at with
      | Some v -> var_js ctx at (src_ident ctx at (last n)) v
      | None -> ident ctx (src_ident ctx at (last n)) [ last n ])

(** The expression a pun stands for *)
and src_ident ctx at n =
  let e = { id = fresh_id (); s = at; e = at + String.length n; d = Ident [ n ] } in
  Option.iter (Hashtbl.replace ctx.env.t.refs e.id) (Hashtbl.find_opt ctx.env.t.puns at);
  e

and fresh_id () = Parser.fresh ()

(** Two branches of a condition: what each reads is sent only if it can be shown *)
and either : 'a 'b. ctx -> expr -> (ctx -> 'a) -> (ctx -> 'b) -> 'a * 'b = fun ctx c fa fb ->
  let ia = ref [] and ib = ref [] in
  let a = fa { ctx with items = ia } in
  let b = fb { ctx with items = ib } in
  if (!ia <> [] || !ib <> []) then
    push_cases ctx (sprintf "Lyn.Ui.cases __c [(fun __c -> %s), (fun __c -> %s); (fun _ -> Lyn.Bdd.Yes), (fun __c -> %s)]" (bdd ctx c) (gathered !ia) (gathered !ib));
  (a, b)

(** In a handler state changes between one condition and the next: each is a question of its own *)
and push_cases ctx text = push ctx (if ctx.handler then sprintf "(let __c = Lyn.Ui.anew __c in %s)" text else text)

and infix ctx o at a b =
  let env = ctx.env in
  let go = js ctx in
  let two f = sprintf "L.%s(%s,%s)" f (go a) (go b) in
  let op o = sprintf "(%s%s%s)" (go a) o (go b) in
  let simple e = match (bare e).d with Const (Int _ | Str _ | Char _) | Construct (([ "true" ] | [ "false" ]), None) -> true | _ -> false in
  match o with
  | "&&" | "&" | "||" | "or" ->
      let l = go a in
      let r = if o = "&&" || o = "&" then fst (either ctx a (fun ctx -> js ctx b) (fun _ -> ())) else snd (either ctx a (fun _ -> ()) (fun ctx -> js ctx b)) in
      sprintf "(%s%s%s)" l (if o = "&&" || o = "&" then "&&" else "||") r
  | "=" -> if simple a || simple b then op "===" else two "eq"
  | "<>" -> if simple a || simple b then op "!==" else "!" ^ two "eq"
  | "==" | "!=" -> mistake at "The browser compares values, not their place in memory: use %s" (if o = "==" then "=" else "<>")
  | "<" | ">" | "<=" | ">=" -> if is_number a || is_number b then op o else sprintf "(L.compare(%s,%s)%s0)" (go a) (go b) o
  | "+" | "-" | "*" -> op o
  | "+." | "-." | "*." | "/." -> op (String.make 1 o.[0])
  | "/" -> two "div"
  | "mod" -> two "mod"
  | "**" -> two "pow"
  | "land" | "lor" | "lxor" | "lsl" | "lsr" | "asr" -> two o
  | "^" -> op "+"
  | "@" -> two "List_append"
  | "::" -> sprintf "[%s,...%s]" (go a) (go b)
  | ":=" -> assign ctx at a b
  | _ -> (
      match env.file.value [ o ] with
      | _ -> mistake at "The operator %s can't be used in the browser" o)

and assign ctx at a b =
  if not ctx.handler then mistake at "State changes when something happens, not while the markup is made: do this in a handler";
  let env = ctx.env in
  match find env (bare a) with
  | Some ({ kind = State; _ } as v) ->
      sprintf "(%s%s=%s,null)" ctx.st (prop (state_name ctx v)) (js ctx b)
  | Some v when Hashtbl.mem env.locals v.uid -> sprintf "(%s.contents=%s,null)" (js ctx a) (js ctx b)
  | Some v -> mistake at "`%s` is the server's: only state (let %s = state ...) can change in the browser" v.name v.name
  | None -> mistake at "This is the server's: only state (let x = state ...) can change in the browser"

and state_name ctx (v : Scope.var) =
  let n = Hashtbl.find ctx.o.states v.uid in
  push ctx (sprintf "Lyn.Ui.use __c %S" n);
  n

and var_js ctx pos e (v : Scope.var) =
  let env = ctx.env in
  match Hashtbl.find_opt env.locals v.uid with
  | Some n -> n
  | None -> (
      match v.kind with
      | State -> ctx.st ^ prop (state_name ctx v)
      | Call_ -> mistake pos "Read a part of `%s`: %s.data, %s.loading, %s.error" v.name v.name v.name v.name
      | Param _ | Children when env.browser -> ctx.pr ^ prop v.name
      | Let b when is_function env b.bexpr ->
          (* made where it is used, if its names mean the same things there *)
          let here = Option.value ~default:[] (Hashtbl.find_opt env.t.seen e.id) in
          if List.for_all (fun (x : Scope.var) -> match List.assoc_opt x.name here with Some y -> x == y | None -> false) (Scope.free env.t b.bexpr) then js ctx b.bexpr
          else mistake pos "`%s` uses a name that means something else here: write it as a function, let %s x = ..." v.name v.name
      | Let b when static ctx e && markup env b.bexpr && ctx.handler -> mistake pos "Markup can't be used in a handler"
      | Let _ when dyn env e ->
          Hashtbl.replace ctx.o.needed v.uid ();
          push ctx (sprintf "__k_%d __c" v.uid);
          if ctx.handler then sprintf "d_%s(%s,%s)" (local v) ctx.st ctx.pr
          else (
            if not (Hashtbl.mem ctx.lazies v.uid) then (
              Hashtbl.replace ctx.lazies v.uid (local v);
              match ctx.hoisted with Some l when not (List.exists (fun (x : Scope.var) -> x.uid = v.uid) !l) -> l := v :: !l | _ -> ());
            sprintf "m_%s()" (local v))
      | Fn (ps, _) ->
          let names = List.mapi (fun i _ -> sprintf "a%d" i) ps in
          let a = if (not ctx.handler) && waits_fn env e then mistake pos "`%s` asks the server: call it from a handler" v.name else String.concat "," names in
          ignore (fn_js ctx v);
          sprintf "((%s)=>f_%s(%s,%s,%s))" a (local v) ctx.st ctx.pr a
      | _ -> if static ctx e then capture ctx e else mistake pos "`%s` can't be read in the browser here" v.name)

(** Asks for the browser code of a function of the component *)
and fn_js ?args ctx (v : Scope.var) =
  Hashtbl.replace ctx.o.needed v.uid ();
  (if not (Hashtbl.mem ctx.env.locals (-v.uid)) then
     let known = match (args, v.kind) with Some args, Fn (ps, b) when not (recursive ctx.env v.uid b) -> given ctx ps args b | _ -> "" in
     push ctx (if known = "" then sprintf "__k_%d __c" v.uid else sprintf "__k_%d (Lyn.Ui.given __c [%s])" v.uid known));
  "f_" ^ local v

and ident ctx e path =
  let env = ctx.env in
  match find env e with
  | Some v -> var_js ctx e.s e v
  | None -> (
      match env.file.value path with
      | Some g -> (
          match g.def with
          | Value v when static ctx e && not (is_function { env with file = g.gfile; t = Lazy.force g.gscope } v) -> capture ctx e
          | Value v when literal v -> const_js ctx g v
          | Value _ -> mistake e.s "`%s` is worked out on the server: pass it along as an attribute or an argument" g.gname
          | Server ps -> server_allowed ctx e g; fn_value ctx e (List.length ps)
          | Fun_ (ps, _) -> fn_value ctx e (List.length ps)
          | Unread (_, why) -> mistake e.s "`%s` can't run in the browser (%s). Put it in a [@server] function" g.gname why)
      | None -> (
          match Jslib.find path with
          | Some (n, _) when ctx.handler || not (Jslib.acts n) -> Jslib.js_name n
          | Some (n, _) -> mistake e.s "%s does something: that is for a handler" n
          | None -> (
              let n = String.concat "." (Jslib.strip path) in
              match List.assoc_opt n Jslib.constants with
              | Some c -> c
              | None when ctx.handler || dyn env e || ctx.top || env.browser ->
                  mistake e.s "`%s` isn't there in the browser. What needs it belongs in a [@server] function%s" (String.concat "." path)
                    (if ctx.handler then ", or above the markup: let x = ... in" else "")
              | None -> capture ctx e)))

and fn_value ctx e n =
  let names = List.init n (sprintf "a%d") in
  let vars = List.map (fun a -> let x = { id = fresh_id (); s = e.s; e = e.e; d = Ident [ a ] } in x, a) names in
  let l = List.map (fun (x, a) ->
      let v = Scope.var a Bound (e.s, e.e) in
      Hashtbl.replace ctx.env.t.refs x.id v; Hashtbl.replace ctx.env.locals v.uid a; (Plain, e.s, x)) vars in
  let params = match ctx.env.file.value (match e.d with Ident p -> p | _ -> []) with
    | Some { def = Fun_ (ps, _) | Server ps; _ } -> ps | _ -> [] in
  let l = if List.length params = n then List.map2 (fun p (_, a, b) -> (p.plabel, a, b)) params l else l in
  let asy = ctx.handler && waits_fn ctx.env e in
  sprintf "(%s(%s)=>%s)" (if asy then "async" else "") (String.concat "," names) (call { ctx with waiting = asy } e e l)

and server_allowed ctx e g =
  if not ctx.handler then mistake e.s "The markup asks the server here each time it changes. Use let r = call (fun () -> %s ...) in, or ask in a handler" (last (String.split_on_char '.' g.gname))

and const_js ctx g v =
  ctx.o.chunks g;
  use_code ctx.o g.gname;
  ignore v;
  sprintf "K[%S]" g.gname

and construct ctx c a =
  let env = ctx.env in
  let x = match a.d with Paren x -> x | _ -> a in
  let args =
    match (env.file.arity c, x.d) with
    | Some n, Tuple l when n > 1 && List.length l = n -> l
    | None, Tuple l -> l
    | _ -> [ a ]
  in
  sprintf "{$:%s,a:[%s]}" (js_string c) (String.concat "," (List.map (js ctx) args))

and operator_fn pos = function
  | "+" | "+." | "^" -> "L.add"
  | "-" | "-." -> "L.sub"
  | "*" | "*." -> "L.mul"
  | "/." -> "L.fdiv"
  | "/" -> "L.div"
  | "mod" -> "L.mod"
  | "=" -> "L.eq"
  | "<>" -> "L.neq"
  | "&&" -> "L.and"
  | "||" -> "L.or"
  | "@" -> "L.List_append"
  | "::" -> "L.List_cons"
  | o -> mistake pos "( %s ) can't be used as a function in the browser" o

(** A function: (a, b) => {...} *)
and lambda ?(first = []) ?(asy = false) ctx e =
  let ctx = if ctx.handler then ctx else { ctx with waiting = false } in
  let rec merge e = match e.d with Fun (ps, b) -> ( match b.d with Fun _ -> let more, b = merge b in (ps @ more, b) | _ -> (ps, b)) | _ -> ([], e) in
  match e.d with
  | Function cs ->
      let ctx = { ctx with waiting = asy } in
      sprintf "(%s(%s)=>{%s})" (if asy then "async" else "") (String.concat "," (first @ [ "x" ])) (cases_js ctx e.s [ ("x", None) ] cs ~ret:true)
  | _ ->
      let ps, b = merge e in
      let ctx = { ctx with waiting = asy } in
      if (not asy) && ctx.handler && waits ctx.env b then
        mistake b.s "The server can't be asked from inside this function, which has to answer at once. Ask it once with the whole list, or use List.iter";
      let names, pre = params_js ctx ps in
      sprintf "(%s(%s)=>{%s%s})" (if asy then "async" else "") (String.concat "," (first @ names)) pre (stmts ctx b ~ret:true)

(** JavaScript parameters for OCaml ones, and what takes them apart *)
and params_js ctx ps =
  let env = ctx.env in
  let one i p =
    let n = sprintf "q%d_%d" i p.ps in
    let binds, x =
      match (p.plabel, p.default) with
      | Opt _, Some d ->
          ("", sprintf "(%s===undefined||%s.$===\"None\"?%s:%s.a[0])" n n (js ctx d) n)
      | Opt _, None -> ("", sprintf "(%s===undefined?L.none:%s)" n n)
      | _ -> ("", n)
    in
    match p.ppat.p with
    | P_any | P_const Unit -> (n, "")
    | P_var _ | P_typed ({ p = P_var _; _ }, _) when x = n ->
        let v = Scope.binder env.t p.ppat (param_name { p with plabel = Plain }) in
        Hashtbl.replace env.locals v.uid (local v);
        Hashtbl.reset env.memo;
        (local v, "")
    | _ ->
        let t = sprintf "t%d" p.ps in
        let _, b = pat_js env p.ppat p.ppat (if x = n then n else t) in
        Hashtbl.reset env.memo;
        (n, binds ^ (if x = n then "" else sprintf "const %s=%s;" t x) ^ bind_js env b)
  in
  let l = List.mapi one ps in
  (List.map fst l, String.concat "" (List.map snd l))

(** Puts arguments in the order of a function's parameters. A label it doesn't know is ocamlc's to report. *)
and arrange ctx pos (ps : param list) args =
  let plain = ref (List.filter_map (fun (l, _, a) -> if l = Plain then Some a else None) args) in
  let missing = ref [] in
  let labelled n = List.find_opt (fun (l, _, _) -> match l with Lab x | Opt x -> x = n | Plain -> false) args in
  let out =
    List.mapi
      (fun i p ->
        match p.plabel with
        | Plain -> (
            match !plain with
            | a :: rest -> plain := rest; js ctx a
            | [] -> missing := sprintf "b%d" i :: !missing; sprintf "b%d" i)
        | Lab n -> (
            match labelled n with
            | Some (_, _, a) -> js ctx a
            | None -> mistake pos "The argument ~%s is missing" n)
        | Opt n -> (
            match labelled n with
            | Some (Lab _, _, a) -> sprintf "{$:\"Some\",a:[%s]}" (js ctx a)
            | Some (_, _, a) -> js ctx a
            | None -> "undefined"))
      ps
  in
  (out, List.rev !missing, !plain)

and finish ctx out missing rest (f : string list -> string) =
  let c = f out in
  let c = if missing = [] then c else sprintf "((%s)=>%s)" (String.concat "," missing) c in
  if rest = [] then c else sprintf "L.ap(%s,[%s])" c (String.concat "," (List.map (js ctx) rest))

and call ctx e f args =
  let env = ctx.env in
  let pos = e.s in
  let f = bare f in
  let aw b s = if b then if ctx.waiting then sprintf "(await %s)" s
    else mistake pos "The server can't be asked here, in a function that has to answer at once. Ask it in the handler itself, or once with the whole list" else s in
  let apply_value () = sprintf "L.ap(%s,[%s])" (js ctx f) (String.concat "," (List.map (fun (l, i, a) -> if l <> Plain then mistake i "Labels are only for functions called by their own name"; js ctx a) args)) in
  match f.d with
  | Ident path -> (
      match find env f with
      | Some ({ kind = Fn (ps, b); _ } as v) when not (Hashtbl.mem env.locals v.uid) ->
          let w = waits env b in
          if w && not ctx.handler then mistake pos "`%s` asks the server: call it from a handler" v.name;
          let n = fn_js ~args ctx v in
          let out, missing, rest = arrange ctx pos ps args in
          finish ctx out missing rest (fun l -> aw w (sprintf "%s(%s)" n (String.concat "," (ctx.st :: ctx.pr :: l))))
      | Some ({ kind = Param _; _ } as v) when env.browser && is_event v.name ->
          if not ctx.handler then mistake pos "`%s` is called when something happens: in a handler" v.name;
          (match args with
          | [ (Plain, _, a) ] -> let a = js ctx a in if ctx.waiting then sprintf "(await %s.%s(s,p,%s))" ctx.pr v.name a else sprintf "%s.%s(s,p,%s)" ctx.pr v.name a
          | _ -> mistake pos "An on... attribute's function takes one value")
      | Some _ -> apply_value ()
      | None -> (
          match env.file.value path with
          | Some ({ def = Server ps; _ } as g) ->
              server_allowed ctx e g;
              Hashtbl.replace ctx.o.u.calls g.gname g;
              use_module ctx.o "server";
              let out, missing, rest = arrange ctx pos ps args in
              finish ctx out missing rest (fun l -> aw true (sprintf "L.ask(%S,[%s])" g.gname (String.concat "," l)))
          | Some ({ def = Fun_ (ps, b); _ } as g) ->
              let w = waits { env with file = g.gfile; t = Lazy.force g.gscope } b in
              if w && not ctx.handler then mistake pos "`%s` asks the server: call it from a handler" g.gname;
              (try ctx.o.chunks g
               with Mistake (at, m) ->
                 let where = if g.gfile.path = env.file.path then sprintf "line %d" (g.gfile.line at) else sprintf "%s:%d" g.gfile.path (g.gfile.line at) in
                 mistake pos "`%s` can't run in the browser (%s: %s)" (last path) where m);
              use_code ctx.o g.gname;
              let out, missing, rest = arrange ctx pos ps args in
              finish ctx out missing rest (fun l -> aw w (sprintf "F[%S](%s)" g.gname (String.concat "," l)))
          | Some _ -> apply_value ()
          | None -> lib ctx e f path args))
  | Construct _ -> mistake pos "A constructor takes its values in parentheses"
  | Field (r, [ "run" ]) when (match find env (bare r) with Some { kind = Call_; _ } -> true | _ -> false) ->
      if not ctx.handler then mistake pos "run is for a handler: call asks by itself when the page opens";
      let v = Option.get (find env (bare r)) in
      let n = Hashtbl.find ctx.o.states v.uid in
      sprintf "(%s.__call(%s),null)" ctx.st (String.sub n 4 (String.length n - 4))
  | _ -> apply_value ()

and lib ctx e f path args =
  let env = ctx.env in
  let pos = f.s in
  let n = String.concat "." (Jslib.strip path) in
  let plain = List.map (fun (_, _, a) -> a) args in
  match (n, args) with
  | ("incr" | "decr"), [ (_, at, a) ] ->
      let one = if n = "incr" then "+" else "-" in
      let target = js ctx a in
      let target = match find env (bare a) with Some { kind = State; _ } -> target | _ -> target ^ ".contents" in
      ignore (assign { ctx with items = ref [] } at a { e with d = Const Unit });
      sprintf "(%s=%s%s1,null)" target target one
  | ("Printf.sprintf" | "sprintf"), (_, _, fmt) :: rest -> (
      match (bare fmt).d with
      | Const (Str s) ->
          let parts = format fmt.s s in
          let n = List.length (List.filter (function `Arg _ -> true | _ -> false) parts) in
          if n <> List.length rest then mistake fmt.s "This format takes %d value%s, and there %s %d" n (if n = 1 then "" else "s") (if List.length rest = 1 then "is" else "are") (List.length rest);
          let left = ref rest in
          let one = function
            | `Text t -> js_string t
            | `Arg spec -> let _, _, a = List.hd !left in left := List.tl !left; sprintf "L.fmt(%s,%s)" (js_string spec) (js ctx a)
          in
          "(" ^ String.concat "+" ("\"\"" :: List.map one parts) ^ ")"
      | _ -> mistake fmt.s "The format has to be written out: Printf.sprintf \"%%d items\" n")
  | "Page.redirect", [ (_, _, a) ] when ctx.handler -> sprintf "L.Browser_navigate(%s)" (js ctx a)
  | "List.iter", [ (_, _, fn); (_, _, l) ] when ctx.waiting && (waits env fn || waits_fn env fn) -> (
      let l = js ctx l in
      match fn.d with
      | Fun ([ p ], b) | Paren { d = Fun ([ p ], b); _ } ->
          let names, pre = params_js ctx [ p ] in
          sprintf "(await (async()=>{for(const %s of %s){%s%s}return null;})())" (List.hd names) l pre (stmts ctx b ~ret:false)
      | _ -> sprintf "(await (async()=>{for(const x of %s)await %s(x);return null;})())" l (js ctx fn))
  | ("List.map" | "List.mapi" | "List.concat_map" | "List.filter_map"), [ (_, _, fn); (_, _, l) ]
    when static ctx l && (not ctx.handler) && (match (bare fn).d with Fun _ -> true | _ -> false) -> each ctx n (bare fn) l
  | _ -> (
      match Jslib.find path with
      | None ->
          mistake pos "`%s` isn't there in the browser. What needs it belongs in a [@server] function%s" (String.concat "." path)
            (if ctx.handler && List.for_all (fun a -> static ctx a) plain then ", or above the markup: let x = ... in" else "")
      | Some (name, _) when Jslib.acts name && not ctx.handler -> mistake pos "%s does something: that is for a handler" name
      | Some (name, arity) ->
          let labels = Option.value ~default:[] (List.assoc_opt name Jslib.labels) in
          let slots = Array.make arity None in
          let extra = ref [] in
          List.iter (fun (l, i, a) ->
              match l with
              | Lab x | Opt x -> ( match List.assoc_opt x labels with Some k -> slots.(k) <- Some a | None -> mistake i "%s has no ~%s in the browser" name x)
              | Plain -> ()) args;
          List.iter (fun (l, _, a) ->
              if l = Plain then
                let rec put k = if k >= arity then extra := a :: !extra else if slots.(k) = None && not (List.exists (fun (_, j) -> j = k) labels) then slots.(k) <- Some a else put (k + 1) in
                put 0) args;
          let missing = ref [] in
          let out = Array.to_list (Array.mapi (fun k a -> match a with Some a -> arg_js ctx name a | None -> let b = sprintf "b%d" k in missing := b :: !missing; b) slots) in
          let wait = List.mem name Jslib.waits in
          finish ctx out (List.rev !missing) (List.rev !extra) (fun l ->
              let c = sprintf "%s(%s)" (Jslib.js_name name) (String.concat "," l) in
              if wait then if ctx.waiting then sprintf "(await %s)" c else mistake pos "%s takes time: use it in the handler itself" name else c))

(** A function given to a library function that calls it later may wait *)
and arg_js ctx name a =
  match ((bare a).d, name) with
  | (Fun _ | Function _), "Browser.after" when waits ctx.env a -> lambda ~asy:true ctx (bare a)
  | _ -> js ctx a

(** List.map over a list of the server's: the browser gets of each element what the function reads *)
and each ctx n fn l =
  let env = ctx.env in
  match fn.d with
  | Fun (ps, b) when List.length ps = (if n = "List.mapi" then 2 else 1) ->
      let k = number ctx.o in
      let name = sprintf "e%d" k and q = sprintf "q%d" k in
      List.iter (fun p -> set_static env p.ppat) ps;
      let items = ref [] in
      let body = js { ctx with obj = q; each = true; items } b in
      let pats = List.map (fun p -> String.sub env.file.src p.ps (p.pe - p.ps)) ps in
      push ctx
        (sprintf "Lyn.Ui.each __c %S %s(%s) (fun __c %s -> %s)" name (sync env.file l.s) (ml ctx l)
           (if n = "List.mapi" then String.concat " " pats else "_ " ^ List.hd pats) (gathered !items));
      let m = match n with "List.concat_map" -> "L.List_concat_map" | "List.filter_map" -> "L.List_filter_map" | _ -> "L.List_map" in
      sprintf "%s((%s)=>%s,$(%s,%S))" m q body ctx.obj name
  | _ -> mistake fn.s "This function takes one value%s" (if n = "List.mapi" then " and its place before it" else "")

(** The parts of a format *)
and format pos s =
  let n = String.length s in
  let b = Buffer.create 16 in
  let out = ref [] in
  let flush () = if Buffer.length b > 0 then (out := `Text (Buffer.contents b) :: !out; Buffer.clear b) in
  let rec go i =
    if i < n then
      if s.[i] <> '%' then (Buffer.add_char b s.[i]; go (i + 1))
      else if i + 1 < n && (s.[i + 1] = '%' || s.[i + 1] = '!') then (if s.[i + 1] = '%' then Buffer.add_char b '%'; go (i + 2))
      else
        let rec spec j = if j < n && String.contains "-0+ #.123456789" s.[j] then spec (j + 1) else j in
        let j = spec (i + 1) in
        if j >= n || not (String.contains "dsfcxXobBieguS" s.[j]) then mistake pos "%%%s can't be used in a format in the browser" (String.sub s (i + 1) (min (n - i - 1) (j - i)));
        flush ();
        out := `Arg (String.sub s (i + 1) (j - i)) :: !out;
        go (j + 1)
  in
  go 0;
  flush ();
  List.rev !out

(* ---- statements ---- *)

(** e as statements; ret: they return its value *)
and stmts ctx e ~ret : string =
  let env = ctx.env in
  let give x = if ret then sprintf "return %s;" x else x ^ ";" in
  match e.d with
  | (Paren a | Typed (a, _)) -> stmts ctx a ~ret
  | Seq (a, b) -> let a = stmts ctx a ~ret:false in a ^ stmts ctx b ~ret
  | Const Unit -> if ret then "return null;" else ""
  | Assert a -> sprintf "if(!%s)L.raise({$:\"Assert_failure\",a:[[%S,%d,0]]});%s" (js ctx a) env.file.path (env.file.line e.s) (if ret then "return null;" else "")
  | While (c, b) ->
      if not ctx.handler then mistake e.s "`while` is for handlers; in markup use List.map";
      let cj = js ctx c in
      sprintf "while(%s){%s}%s" cj (stmts ctx b ~ret:false) (if ret then "return null;" else "")
  | For (x, a, b, up, body) ->
      if not ctx.handler then mistake e.s "`for` is for handlers; in markup use List.map";
      let v = Scope.(Hashtbl.find env.t.binders (e.s, x)) in
      let a = js ctx a and b = js ctx b in
      Hashtbl.replace env.locals v.uid (local v);
      Hashtbl.reset env.memo;
      let i = local v in
      sprintf "for(let %s=%s,z=%s;%s%sz;%s%s){%s}%s" i a b i (if up then "<=" else ">=") i (if up then "++" else "--") (stmts ctx body ~ret:false) (if ret then "return null;" else "")
  | Open (m, b) ->
      let file = { env.file with value = (fun p -> match env.file.value (m @ p) with Some g -> Some g | None -> env.file.value p) } in
      (* names of a library module opened here *)
      ignore file;
      if env.file.value (m @ [ "" ]) = None && Jslib.find (m @ [ "length" ]) <> None then mistake e.s "Write %s before each name instead of opening it here" (String.concat "." m);
      stmts { ctx with env = { env with file } } b ~ret
  | If (c, a, b) when not (static ctx e && (not (markup env e)) && not ctx.handler) ->
      let cj = js ctx c in
      let aj, bj = either ctx c (fun ctx -> stmts ctx a ~ret) (fun ctx -> match b with Some b -> stmts ctx b ~ret | None -> if ret then "return null;" else "") in
      if bj = "" then sprintf "if(%s){%s}" cj aj else sprintf "if(%s){%s}else{%s}" cj aj bj
  | Match (x, cs) when not (static ctx e && (not (markup env e)) && not ctx.handler) -> match_js ctx e x cs ~ret
  | Try (b, cs) ->
      let body = stmts ctx b ~ret in
      let h = cases_js ctx e.s [ ("x", None) ] cs ~ret ~otherwise:"throw y;" in
      sprintf "try{%s}catch(y){const x=L.exn(y);%s}" body (if ret then h else sprintf "z:{%s}" h)
  | Let (r, bs, b) -> let_js ctx e r bs b ~ret
  | _ -> give (js ctx e)

and match_js ctx e x cs ~ret =
  let env = ctx.env in
  let parts = match_parts x cs in
  let k = Parser.fresh () in
  let pre = Buffer.create 32 in
  let comps =
    List.mapi
      (fun i c ->
        if static ctx c && not (markup env c) then ("", Some c)
        else
          let n = sprintf "x%d_%d" k i in
          Printf.bprintf pre "const %s=%s;" n (js ctx c);
          (n, None))
      parts
  in
  let dynamic = List.map2 (fun (n, st) c -> (n, st, c)) comps parts in
  let body = cases_js ctx e.s (List.map (fun (n, st) -> (n, st)) comps) cs ~ret ~asked:(List.map (fun (_, _, c) -> c) dynamic) in
  if ret then Buffer.contents pre ^ body else sprintf "z%d:{%s%s}" k (Buffer.contents pre) (fix_breaks k body)

(** `break z` of this match's own statements *)
and fix_breaks k s =
  let b = Buffer.create (String.length s) in
  let rec go i =
    match Lexer.find s i "break z;" with
    | Some j -> Buffer.add_string b (String.sub s i (j - i)); Printf.bprintf b "break z%d;" k; go (j + 8)
    | None -> Buffer.add_string b (String.sub s i (String.length s - i))
  in
  go 0;
  Buffer.contents b

(** The cases over some values: each one the browser's (its name) or the server's (the expression), whose pattern the
    server tries *)
and cases_js ?(asked = []) ?otherwise ctx pos comps cs ~ret =
  let env = ctx.env in
  let n = List.length comps in
  let out = Buffer.create 64 in
  let arms = ref [] in
  let total = ref false in
  List.iter
    (fun c ->
      List.iter
        (fun p ->
          let subs = match p.p with P_tuple l when n > 1 -> l | P_any when n > 1 -> List.map (fun _ -> p) comps | _ -> [ p ] in
          let tests = Hashtbl.create 4 in
          let nothing = { id = 0; s = pos; e = pos; d = Const Unit } in
          let known, wraps =
            fits ctx pos (List.mapi (fun i (_, st) -> (st, match List.nth_opt asked i with Some x -> x | None -> nothing)) comps) c p (fun i t ->
                let m = sprintf "m%d" (number ctx.o) in
                push ctx (sprintf "Lyn.Ui.flag __c %S %s" m t);
                Hashtbl.replace tests i m)
          in
          let conds = ref [] and binds = ref [] in
          List.iteri
            (fun i (sub : pat) ->
              match List.nth comps i with
              | _, Some _ -> Option.iter (fun m -> conds := sprintf "$(%s,%S)" ctx.obj m :: !conds) (Hashtbl.find_opt tests i)
              | name, None ->
                  let q, b = pat_js env c.cpat sub name in
                  conds := List.rev_append q !conds;
                  binds := !binds @ b)
            subs;
          let pre = bind_js env !binds in
          Hashtbl.reset env.memo;
          let items = ref [] in
          let inner = { ctx with items } in
          let guard = Option.map (fun g -> (js inner g, bdd ctx g)) c.guard in
          let body = stmts inner c.body ~ret in
          let body = if ret then body else body ^ "break z;" in
          let body = match guard with Some (g, _) -> sprintf "if(%s){%s}" g body | None -> body in
          let conds = List.rev !conds in
          if conds = [] && guard = None then total := true;
          Buffer.add_string out (if conds = [] then sprintf "{%s%s}" pre body else sprintf "if(%s){%s%s}" (String.concat "&&" conds) pre body);
          let known = known @ (match guard with Some (_, b) -> [ b ] | None -> []) in
          let wrap text = List.fold_left (fun t (x, pt) -> sprintf "(match %s with %s -> (%s) | _ -> ())" (ml ctx x) pt t) text wraps in
          (* a guard reads names the pattern gives, so a server's pattern stands around its condition too *)
          let cond = conj known in
          let cond = List.fold_left (fun t (x, pt) -> if guard = None then t else sprintf "(match %s with %s -> (%s) | _ -> Lyn.Bdd.No)" (ml ctx x) pt t) cond wraps in
          arms := (cond, if !items = [] then "()" else wrap (gathered !items)) :: !arms)
        (expand c.cpat))
    cs;
  if List.exists (fun (_, i) -> i <> "()") !arms then
    push_cases ctx (sprintf "Lyn.Ui.cases __c [%s]" (String.concat "; " (List.rev_map (fun (c, i) -> sprintf "(fun __c -> %s), (fun __c -> %s)" c i) !arms)));
  if not !total then Buffer.add_string out (match otherwise with Some o -> o | None -> sprintf "L.unmatched(%S,%d);" env.file.path (env.file.line pos));
  Buffer.contents out

(** A let in browser code *)
and let_js ctx e r bs body ~ret = bind_lets ctx e r bs (fun ctx -> stmts ctx body ~ret)

(** Bindings of one `let ... and ...` come one after the other here: whether a name of one would then be taken for
    another thing's in the value of the next *)
and tangled env bs =
  List.length bs > 1
  && List.exists
       (fun b ->
         let names = pat_vars b.bpat in
         List.exists (fun b' -> b' != b && List.exists (fun (v : Scope.var) -> List.mem v.name names && not (dyn_var env v)) (Scope.free env.t b'.bexpr)) bs)
       bs

and bind_lets ctx e r bs (k : ctx -> string) =
  let env = ctx.env in
  let fn b = match b.bpat.p with P_var x -> (match (Scope.binder env.t b.bpat x).kind with Fn (ps, f) -> Some (Scope.binder env.t b.bpat x, ps, f) | _ -> None) | _ -> None in
  match bs with
  | [ b ] when Scope.special b.bexpr <> None && (match (bare b.bexpr).d with Apply (f, _) -> find env f = None | _ -> false) ->
      mistake b.bexpr.s "State belongs at the start of a component, not inside a condition, a list or a function"
  | _ ->
      let fns = List.filter_map fn bs in
      if fns <> [] && List.length fns = List.length bs then (
        (* functions *)
        let items = ref [] in
        let rest = k { ctx with items } in
        let text, gathers = fns_js ctx r fns in
        if !items <> [] then push ctx (sprintf "(%s%s)" gathers (gathered !items));
        text ^ rest)
      else if r then mistake e.s "`let rec` is for functions in the browser"
      else if List.for_all (fun b -> is_function env b.bexpr && match b.bpat.p with P_var _ -> true | _ -> false) bs then k ctx
      else if List.for_all (fun b -> static ctx b.bexpr && (not (markup env b.bexpr)) && ((not ctx.handler) || is_path b.bexpr)) bs then (
        (* the server's: its value goes where it is read *)
        let items = ref [] in
        List.iter (fun b -> set_static env b.bpat) bs;
        let rest = k { ctx with items } in
        if !items <> [] then
          push ctx
            (sprintf "(let %s in %s)"
               (String.concat " and " (List.map (fun b -> sprintf "%s%s = %s" (sync env.file b.bs) (String.sub env.file.src b.bpat.pats (b.bpat.pate - b.bpat.pats)) (ml ctx b.bexpr)) bs))
               (gathered !items));
        rest)
      else if List.length bs > 1 then
        if tangled env bs then mistake e.s "Two names here are used in each other's values: write one `let` after the other, with other names"
        else List.fold_right (fun b k ctx -> bind_lets ctx e false [ b ] k) bs k ctx
      else
        let b = List.hd bs in
        if ctx.handler || ctx.top then (
          let x = js ctx b.bexpr in
          match b.bpat.p with
          | P_any | P_const Unit -> x ^ ";" ^ k ctx
          | P_var n | P_typed ({ p = P_var n; _ }, _) ->
              let v = Scope.binder env.t b.bpat n in
              Hashtbl.replace env.locals v.uid (local v);
              Hashtbl.reset env.memo;
              let rest = k ctx in
              sprintf "const %s=%s;%s" (local v) x rest
          | _ ->
              let t = sprintf "t%d" b.bs in
              let conds, binds = pat_js env b.bpat b.bpat t in
              let pre = bind_js env binds in
              Hashtbl.reset env.memo;
              let check = if conds = [] then "" else sprintf "if(!(%s))L.unmatched(%S,%d);" (String.concat "&&" conds) env.file.path (env.file.line b.bs) in
              let rest = k ctx in
              sprintf "const %s=%s;%s%s%s" t x check pre rest)
        else
          let items = ref [] in
          let lazies = Hashtbl.copy ctx.lazies in
          let vars = List.map (fun n -> Scope.binder env.t b.bpat n) (pat_vars b.bpat) in
          List.iter (fun (v : Scope.var) -> Hashtbl.replace lazies v.uid (local v)) vars;
          let rest = k { ctx with items; lazies } in
          let text, gathers = value_js ctx b vars ~memo:true in
          if !items <> [] then push ctx (sprintf "(%s%s)" gathers (gathered !items));
          text ^ rest

(** The browser code of a let that reads state, with a memo for the render it is in; and the OCaml that gathers what
    it reads, under the names __k_N (its values) and __b_N (as a condition) *)
and value_js ctx ?(home = "__c") (b : binding) vars ~memo =
  let env = ctx.env in
  let needed = List.filter (fun (v : Scope.var) -> Hashtbl.mem ctx.o.needed v.uid) vars in
  if needed = [] && not (List.exists (fun (v : Scope.var) -> Hashtbl.mem ctx.o.asked v.uid) vars) then ("", "")
  else
    let items = ref [] in
    let hoisted = ref [] in
    let inner = { ctx with items; handler = false; lazies = (if memo then Hashtbl.copy ctx.lazies else Hashtbl.create 8); hoisted = (if memo then ctx.hoisted else Some hoisted) } in
    let x = js inner b.bexpr in
    let pre = hoists !hoisted in
    let text = Buffer.create 64 in
    let body x = if pre = "" then x else sprintf "{%sreturn %s;}" pre x in
    let obj x = if x <> "" && x.[0] = '{' && pre = "" then "(" ^ x ^ ")" else x in
    (match (b.bpat.p, vars) with
    | (P_var _ | P_typed ({ p = P_var _; _ }, _)), [ v ] -> Printf.bprintf text "const d_%s=(s,p)=>%s;" (local v) (body (obj x))
    | _ ->
        let t = sprintf "t%d" b.bs in
        Printf.bprintf text "const %s=(s,p)=>%s;" t (body (obj x));
        let conds, binds = pat_js env b.bpat b.bpat "x" in
        if conds <> [] then mistake b.bs "This pattern doesn't fit every value: use match";
        List.iter (fun ((v : Scope.var), x) -> Printf.bprintf text "const d_%s=(s,p)=>{const x=%s(s,p);return %s;};" (local v) t x) binds);
    if memo then List.iter (fun v -> Printf.bprintf text "const m_%s=L.lazy(()=>d_%s(%s,%s));" (local v) (local v) ctx.st ctx.pr) vars;
    let g = Buffer.create 64 in
    List.iter
      (fun (v : Scope.var) ->
        Printf.bprintf g "let __k_%d __c = Lyn.Ui.visit %s __c %d (fun __c -> %s) in " v.uid home v.uid (gathered !items);
        if Hashtbl.mem ctx.o.asked v.uid then Printf.bprintf g "let __b_%d __c = %s in " v.uid (match b.bpat.p with P_var _ -> bdd ctx b.bexpr | _ -> sprintf "Lyn.Ui.ask __c %S" (local v)))
      vars;
    (Buffer.contents text, Buffer.contents g)

and hoists l = String.concat "" (List.rev_map (fun v -> sprintf "const m_%s=L.lazy(()=>d_%s(s,p));" (local v) (local v)) l)

(** Functions of the component *)
and fns_js ctx ?(home = "__c") _r fns =
  let env = ctx.env in
  let text = Buffer.create 64 and gathers = Buffer.create 64 in
  let done_ = Hashtbl.create 4 in
  let rec go () =
    let next = List.filter (fun ((v : Scope.var), _, _) -> Hashtbl.mem ctx.o.needed v.uid && not (Hashtbl.mem done_ v.uid)) fns in
    if next <> [] then (
      List.iter
        (fun ((v : Scope.var), ps, b) ->
          Hashtbl.replace done_ v.uid ();
          let items = ref [] in
          let w = waits env b in
          let mk = markup env b in
          (* a function that makes markup is called while it is made; any other one may be called by a handler *)
          let hoisted = ref [] in
          let inner = { ctx with items; handler = (not mk) && not (called_in_markup ctx v); waiting = w; st = "s"; pr = "p"; lazies = Hashtbl.create 8; hoisted = Some hoisted } in
          let names, pre = params_js inner ps in
          List.iter (fun p -> match p.ppat.p with P_var n | P_typed ({ p = P_var n; _ }, _) -> Hashtbl.replace ctx.o.given (Scope.binder env.t p.ppat n).uid () | _ -> ()) ps;
          let body = stmts inner b ~ret:true in
          Printf.bprintf text "const f_%s=%s(%s)=>{%s%s%s};" (local v) (if w then "async" else "") (String.concat "," ("s" :: "p" :: names)) (hoists !hoisted) pre body;
          Printf.bprintf gathers "%s __k_%d __c = Lyn.Ui.visit %s __c %d (fun __c -> %s) " (if Buffer.length gathers = 0 then "let rec" else "and") v.uid home v.uid
            (if inner.handler then sprintf "Lyn.Ui.later __c (fun __c -> %s)" (gathered !items) else gathered !items))
        next;
      go ())
  in
  go ();
  let said = Hashtbl.create 4 in
  let rec conditions () =
    List.iter
      (fun ((v : Scope.var), _, b) ->
        if Hashtbl.mem ctx.o.asked v.uid && not (Hashtbl.mem said v.uid) then (
          Hashtbl.replace said v.uid ();
          let t = bdd { ctx with handler = false; st = "s"; pr = "p" } b in
          Printf.bprintf gathers "%s __b_%d __c = %s " (if Buffer.length gathers = 0 then "let rec" else "and") v.uid t;
          conditions ()))
      fns
  in
  conditions ();
  if Buffer.length gathers > 0 then Buffer.add_string gathers "in ";
  (Buffer.contents text, Buffer.contents gathers)

(** A function of the component that changes nothing can be used in markup; then it must not need a handler's rights *)
and called_in_markup ctx (v : Scope.var) = match v.kind with
  | Fn (_, b) ->
      let env = ctx.env in
      not (Seq.exists
        (fun x -> match x.d with
          | Infix (":=", _, _, _) | While _ | For _ -> true
          | Ident path when find env x = None -> (
              match env.file.value path with
              | Some { def = Server _; _ } -> true
              | Some _ -> false
              | None -> (match Jslib.find path with Some (n, _) -> Jslib.acts n | None -> List.mem path [ [ "incr" ]; [ "decr" ] ]))
          | Ident _ -> (match find env x with
              | Some ({ kind = Fn _; _ } as w) when w.uid <> v.uid -> not (called_in_markup ctx w)
              | Some { kind = Param _; name; _ } -> is_event name
              | _ -> false)
          | Field (_, [ "run" ]) -> true
          | _ -> false)
        (Scope.all b))
  | _ -> false

(* ---- markup in JavaScript ---- *)

and handler_js ctx (e : expr) =
  let env = ctx.env in
  let x = bare e in
  nest ctx (fun t -> sprintf "Lyn.Ui.later __c (fun __c -> %s)" t) (fun ctx ->
      let ctx = { ctx with handler = true; st = "s"; pr = "p"; lazies = Hashtbl.create 1; hoisted = None } in
      match x.d with
      | Fun (ps, _) ->
          if List.length ps > 1 then mistake x.s "A handler takes one value: fun e -> ... or fun () -> ...";
          let asy = waits env x in
          let f = lambda ~first:[ "s"; "p" ] ~asy ctx x in
          String.sub f 1 (String.length f - 2)
      | Function _ -> let asy = waits env x in let f = lambda ~first:[ "s"; "p" ] ~asy ctx x in String.sub f 1 (String.length f - 2)
      | Ident [ n ] when env.browser && is_event n && (match find env x with Some { kind = Param _; _ } -> true | _ -> false) -> "p." ^ n
      | Ident _ when applied x = None && (match find env x with Some { kind = Fn _; _ } -> true | Some _ -> false | None -> true) ->
          let v = Scope.var "e" Bound (-1, max_int) in
          let a = { x with id = fresh_id (); d = Ident [ "e" ] } in
          Hashtbl.replace env.t.refs a.id v;
          Hashtbl.replace env.locals v.uid "e";
          let asy = waits_fn env x in
          sprintf "%s(s,p,e)=>%s" (if asy then "async" else "") (call { ctx with waiting = asy } x x [ (Plain, x.s, a) ])
      | _ ->
          let asy = waits env x || (match applied x with Some (f, _) -> waits_fn env f | None -> false) in
          sprintf "%s(s,p,e)=>%sL.ap(%s,[e])" (if asy then "async" else "") (if asy then "await " else "") (js { ctx with waiting = asy } x))

and attr_js ctx (a : attr) =
  match a.value with
  | A_str s -> js_string s
  | A_true -> "true"
  | A_expr e when is_event a.name -> handler_js ctx e
  | A_expr { d = Const c; s; _ } -> js_const s c
  | A_expr e -> sprintf "L.attr(%s)" (js ctx e)

and kid_js ctx e =
  match (bare e).d with
  | Jsx _ -> js ctx e
  | Const (Str s) -> js_string s
  | _ -> sprintf "L.show(%s)" (js ctx e)

and kids_js ctx l = List.map (function K_text s -> js_string s | K_expr e -> kid_js ctx e) l

and jsx_js ctx e j =
  if ctx.handler then mistake e.s "Markup can't be made in a handler: change state, and let the markup read it";
  let env = ctx.env in
  let perm, j = split_permission j in
  let make ctx =
    if j.tag = [] then sprintf "__pe.frag(%s)" (String.concat "," (kids_js ctx j.kids))
    else if is_component j then component_js ctx e j
    else (
      check_attrs j;
      let attrs = List.map (fun (a : attr) -> key a.name ^ ":" ^ attr_js ctx a) j.attrs in
      sprintf "__pe.h(%s)" (String.concat "," (js_string (List.hd j.tag) :: (if attrs = [] then "null" else "{" ^ String.concat "," attrs ^ "}") :: kids_js ctx j.kids)))
  in
  match perm with
  | None -> make ctx
  | Some p ->
      if env.browser || ctx.top then mistake e.s "Who may see this is decided on the server: put permission=\"%s\" where this component is used" p;
      let m = sprintf "m%d" (number ctx.o) in
      push ctx (sprintf "Lyn.Ui.flag __c %S (fun () -> Lyn.Prelude.allowed %S)" m p);
      let t = nest ctx (fun t -> sprintf "Lyn.Ui.cases __c [(fun _ -> Lyn.Ui.holds (fun () -> Lyn.Prelude.allowed %S)), (fun __c -> %s)]" p t) make in
      sprintf "($(%s,%S)?%s:null)" ctx.obj m t

and component_js ctx e j =
  let env = ctx.env in
  let c = env.file.comp j.tags j.tag in
  ignore (component_ml { ctx with o = { ctx.o with u = { ctx.o.u with holes = [] } } } e { j with kids = List.map (fun _ -> K_text "") j.kids; attrs = List.map (fun (a : attr) -> { a with value = A_true }) j.attrs } (fun _ -> ""));
  if as_html ctx e c then sprintf "L.show(%s)" (capture ctx e)
  else
  let () = match c.ok () with Ok () -> () | Error m -> mistake j.tags "<%s> is in markup that changes, so the browser has to make it, and it can't: %s" (String.concat "." j.tag) m in
  use_module ctx.o "components";
  use_code ctx.o c.cname;
  let attrs =
    List.filter_map
      (fun (a : attr) ->
        if a.name = "key" then None
        else
          let p = List.find_opt (fun p -> p.plabel <> Plain && param_name p = a.name) c.cparams in
          let wraps = match p with Some { plabel = Opt _; default = None; _ } -> true | _ -> false in
          let v =
            match a.value with
            | A_str s -> js_string s
            | A_true -> "true"
            | A_expr x when is_event a.name -> handler_js ctx x
            | A_expr x when is_fun x && not (match p with Some p -> is_fun_param p | None -> false) ->
                mistake a.at "A function is given as on...: name the parameter `on%s`" (String.capitalize_ascii a.name)
            | A_expr x -> js ctx x
          in
          Some (key a.name ^ ":" ^ if wraps then sprintf "{$:\"Some\",a:[%s]}" v else v))
      j.attrs
  in
  let k = match List.find_opt (fun (a : attr) -> a.name = "key") j.attrs with Some { value = A_expr x; _ } -> js ctx x | Some { value = A_str s; _ } -> js_string s | _ -> "" in
  let kids = if j.kids = [] then "undefined" else "[" ^ String.concat "," (kids_js ctx j.kids) ^ "]" in
  sprintf "__pe.c(C[%S],{%s},%s%s)" c.cname (String.concat "," attrs) kids (if k = "" then "" else "," ^ k)
