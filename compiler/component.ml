(** A component as a whole. What can't change is made by the server alone; texts, attributes and handlers that can are
    marked for the browser one by one; markup whose shape can change is a block that the browser makes too. *)

open Ast
open Know
open Lower

let new_out u title chunks =
  { u; title; decls = []; events = []; texts = []; bound = []; blocks = []; page = []; contexts = []; jcalls = []; uses = []; modules = [];
    n = 0; states = Hashtbl.create 8; inits = ref []; needed = Hashtbl.create 8; asked = Hashtbl.create 8; given = Hashtbl.create 8; once = Hashtbl.create 8;
    names = Hashtbl.create 16; chunks }

let new_ctx ?(top = false) env o =
  { env; o; handler = false; waiting = false; st = (if top then "null" else "s"); pr = (if top then "null" else "p"); obj = "p"; each = false;
    items = ref []; lazies = Hashtbl.create 8; hoisted = None; top }

(** (s,p)=>... for what gen makes, and the OCaml that gathers what it reads *)
let render_fn ctx gen =
  let items = ref [] and hoisted = ref [] in
  let x = gen { ctx with items; lazies = Hashtbl.create 8; hoisted = Some hoisted } in
  let pre = hoists !hoisted in
  ((if pre = "" then sprintf "(s,p)=>(%s)" x else sprintf "(s,p)=>{%sreturn %s;}" pre x), sprintf "(fun __c -> %s)" (gathered !items))

let event_name n =
  let l = String.lowercase_ascii (String.sub n 2 (String.length n - 2)) in
  if l = "doubleclick" then "dblclick" else l

let gap_lines file a b = String.concat "" (List.init (max 0 (file.line b - file.line a)) (fun _ -> "\n"))

(* ---- Page.title and the like, when they follow state ---- *)

let page_kind env e =
  match applied e with
  | Some ({ d = Ident [ "Page"; f ]; _ }, args) when env.file.value [ "Page"; f ] = None -> Some (f, List.map (fun (_, _, a) -> a) args)
  | _ -> None

let page_kinds env e = Scope.all e |> Seq.filter_map (page_kind env) |> Seq.map fst |> List.of_seq |> List.sort_uniq compare

(** The statement e for one kind of Page call: its value ends up in r *)
let rec page_js ctx kind e =
  let env = ctx.env in
  match e.d with
  | Paren a | Typed (a, _) -> page_js ctx kind a
  | Const Unit -> ""
  | Seq (a, b) -> let a = page_js ctx kind a in a ^ page_js ctx kind b
  | If (c, a, b) ->
      let cj = js ctx c in
      let aj, bj = either ctx c (fun ctx -> page_js ctx kind a) (fun ctx -> match b with Some b -> page_js ctx kind b | None -> "") in
      sprintf "if(%s){%s}else{%s}" cj aj bj
  | _ -> (
      match page_kind env e with
      | Some (k, args) when k = kind -> (
          match (k, args) with
          | ("title" | "redirect"), [ a ] -> sprintf "r=%s;" (js ctx a)
          | "meta", [ n; a ] -> sprintf "r=L.meta(%s,%s);" (js ctx n) (js ctx a)
          | "description", [ a ] -> sprintf "r=L.meta(\"description\",%s);" (js ctx a)
          | ("title" | "redirect" | "description" | "meta"), _ -> mistake e.s "Page.%s is given %d values here: put parentheses around what belongs together" k (List.length args)
          | _ -> mistake e.s "Page.%s can't follow state: only title, description, meta and redirect can" k)
      | Some _ -> ""
      | None -> mistake e.s "This reads state while the markup is made, and its result isn't used: do it in a handler")

let statement ctx e =
  let env = ctx.env in
  if not (dyn env e) then ml ctx e
  else (
    let kinds = page_kinds env e in
    if kinds = [] then mistake e.s "This reads state while the markup is made, and its result isn't used: do it in a handler";
    let gathers =
      List.map
        (fun k ->
          let items = ref [] and hoisted = ref [] in
          let body = page_js { ctx with items; lazies = Hashtbl.create 8; hoisted = Some hoisted } k e in
          (* the server may have gone another way, and then this isn't for the visitor *)
          let here = sprintf "m%d" (number ctx.o) in
          items := sprintf "Lyn.Ui.flag __c %S (fun () -> true)" here :: !items;
          let kind = match k with "title" -> "title" | "redirect" -> "redirect" | _ -> "head" in
          ctx.o.page <- sprintf "{kind:%S,fn:(s,p)=>{let r=null;if(p.%s!==true)return r;%s%sreturn r;}}" kind here (hoists !hoisted) body :: ctx.o.page;
          gathered !items)
        kinds
    in
    sprintf "(Lyn.Ui.gather __i (fun __c -> %s)); %s(%s)" (String.concat "; " gathers) (sync env.file e.s) (ml ctx e))

(* ---- markup of which only parts can change ---- *)

let rec sk ctx e : string =
  let env = ctx.env in
  let file = env.file in
  let island_let e = match (bare e).d with Ident _ -> ( match find env (bare e) with Some { kind = Let b; _ } -> markup env b.bexpr && has_island env b.bexpr | _ -> false) | _ -> false in
  if not (live env e || island_let e) then kid ctx e
  else
    match e.d with
    | Paren a -> "(" ^ sk ctx a ^ ")"
    | Jsx j -> (
        let perm, j = split_permission j in
        let body =
          if j.tag = [] then sprintf "(Lyn.Ui.frag %s)" (kids ctx j.kids (sk ctx))
          else if is_component j then if browser_form env e j then block ctx e else component_ml ctx e j (fun l -> kids ctx l (sk ctx))
          else element ctx j
        in
        (match perm with Some p -> sprintf "(if Lyn.Prelude.allowed %S then %s else Lyn.Ui.nothing)" p body | None -> body) ^ sync file e.e)
    | If (c, _, _) when not (dyn env c) -> tails ctx e ~other:(ml ctx) (sk ctx)
    | Match (x, cs) when not (dyn env x) && (List.iter (fun (c : case) -> set_static env c.cpat) cs; List.for_all (fun c -> match c.guard with Some g -> not (dyn env g) | None -> true) cs) ->
        tails ctx e ~other:(ml ctx) (sk ctx)
    | Let _ -> lets ctx e (sk ctx)
    | Seq (a, b) -> sprintf "(%s%s; %s%s)" (sync file a.s) (statement ctx a) (sync file b.s) (sk ctx b)
    | _ when markup env e -> block ctx e
    | _ ->
        let n = number ctx.o in
        let fn, gather = render_fn ctx (fun ctx -> sprintf "L.text(%s)" (js ctx e)) in
        ctx.o.texts <- sprintf "\"%d\":%s" n fn :: ctx.o.texts;
        let h = new_hole ctx.o Node e.s (short file e) in
        sprintf "(Lyn.Ui.slot __i %d %s %s(%s) %s)%s" n h (sync file e.s) (ml ctx e) gather (sync file e.e)

and block ctx e =
  let n = number ctx.o in
  let fn, gather = render_fn ctx (fun ctx -> kid_js ctx e) in
  use_module ctx.o "blocks";
  ctx.o.blocks <- sprintf "\"%d\":%s" n fn :: ctx.o.blocks;
  sprintf "(Lyn.Ui.block __i %d %s %s)%s" n (kid ~blk:true ctx e) gather (sync ctx.env.file e.e)

and element ctx j =
  let env = ctx.env in
  check_attrs j;
  let n = lazy (number ctx.o) in
  let attrs =
    List.filter_map
      (fun (a : attr) ->
        match a.value with
        | _ when a.name = "key" -> None
        | A_expr x when is_event a.name ->
            let items = ref [] in
            let f = handler_js { ctx with items } x in
            let ev = event_name a.name in
            ctx.o.events <- sprintf "{el:%d,event:%S,fn:%s}" (Lazy.force n) ev f :: ctx.o.events;
            Some (sprintf "Lyn.Ui.bound __i (%s) (fun __c -> %s)" (handler_type ctx x) (gathered !items))
        | A_expr x when live env x ->
            let fn, gather = render_fn ctx (fun ctx -> attr_js ctx a) in
            ctx.o.bound <- sprintf "{el:%d,attr:%s,fn:%s}" (Lazy.force n) (js_string a.name) fn :: ctx.o.bound;
            Some (sprintf "Lyn.Ui.bound __i (%s) %s" (attribute ctx j.tag a) gather)
        | _ -> Some (attribute ctx j.tag a))
      j.attrs
  in
  let inner = kids ctx j.kids (sk ctx) in
  let attrs = if Lazy.is_val n then attrs @ [ sprintf "Lyn.Ui.mark %d" (Lazy.force n) ] else attrs in
  sprintf "(Lyn.Ui.el %s [%s] %s)" (ml_string (List.hd j.tag)) (String.concat "; " attrs) inner

(** let x = ... in body, where x may be state, follow it, or be a function. final makes what comes after the lets. *)
and lets ctx e final : string =
  let env = ctx.env in
  let file = env.file in
  let o = ctx.o in
  match e.d with
  | Let (r, bs, body) -> (
      let rest () = lets ctx body final in
      let b = List.hd bs in
      let special_of b = match Scope.special b.bexpr with Some x when (match (bare b.bexpr).d with Apply (f, _) -> find env f = None | _ -> false) -> Some x | _ -> None in
      let special = if List.length bs = 1 then special_of b else None in
      if List.length bs > 1 then
        List.iter (fun b -> match special_of b with Some (what, _) -> mistake b.bs "Give `%s` a `let` of its own: let x = %s ... in let y = ..., without `and`" what what | None -> ()) bs;
      match special with
      | Some (what, args) ->
          if not ctx.handler then ();
          let x = match b.bpat.p with P_var x | P_typed ({ p = P_var x; _ }, _) -> x | _ -> mistake b.bs "Give it a name: let x = %s ..." what in
          let v = Scope.binder env.t b.bpat x in
          let taken n = Hashtbl.fold (fun _ m t -> t || m = n) o.states false in
          let rec name n i = let c = if i = 0 then n else sprintf "%s$%d" n i in if taken c then name n (i + 1) else c in
          let first = state_let ctx v what args b (name x 0) in
          first ^ rest ()
      | None ->
          let fns =
            List.filter_map
              (fun b -> match b.bpat.p with P_var x -> ( let v = Scope.binder env.t b.bpat x in match v.kind with Fn (ps, f) -> Some (v, ps, f) | _ -> None) | _ -> None)
              bs
          in
          let head () =
            sprintf "let %s%s in "
              (if r then "rec " else "")
              (String.concat " and "
                 (List.map
                    (fun b ->
                      let blk = markup env b.bexpr || (fns <> [] && markup env b.bexpr) in
                      let upto = String.sub file.src b.bs (b.bexpr.s - b.bs) in
                      sync file b.bs ^ upto ^ ml ~blk ctx b.bexpr ^ sync file b.be)
                    bs))
          in
          if fns <> [] && List.length fns = List.length bs then (
            let rest = rest () in
            let text, gathers = fns_js ctx ~home:"(Lyn.Ui.top __i)" r fns in
            o.decls <- text :: o.decls;
            (* before the let: what it gathers is worked out with the names its value sees *)
            (if env.browser then "" else gathers) ^ head () ^ rest)
          else if List.for_all (fun b -> is_function env b.bexpr || ((not (dyn env b.bexpr)) && not (markup env b.bexpr))) bs then (let rest = rest () in head () ^ rest)
          else if r then mistake e.s "`let rec` is for functions here"
          else
            let vars b = List.map (fun n -> Scope.binder env.t b.bpat n) (pat_vars b.bpat) in
            let rest = rest () in
            let made =
              List.map
                (fun b ->
                  match b.bpat.p with
                  | P_var x when (match (Scope.binder env.t b.bpat x).kind with Fn _ -> true | _ -> false) -> (
                      let v = Scope.binder env.t b.bpat x in
                      match v.kind with Fn (ps, f) -> fns_js ctx ~home:"(Lyn.Ui.top __i)" false [ (v, ps, f) ] | _ -> assert false)
                  | _ -> value_js ctx ~home:"(Lyn.Ui.top __i)" b (vars b) ~memo:false)
                bs
            in
            o.decls <- String.concat "" (List.map fst made) :: o.decls;
            (if env.browser then "" else String.concat "" (List.map snd made)) ^ head () ^ rest)
  | Seq (a, b) when dyn env a || (match b.d with Let _ | Seq _ -> true | _ -> false) ->
      if env.browser then mistake a.s "A component in markup that changes only makes markup";
      let first = statement ctx a in
      let rest = lets ctx b final in
      sprintf "%s%s; %s%s" (sync file a.s) first (sync file b.s) rest
  | Paren a -> "(" ^ lets ctx a final ^ ")"
  | _ -> final e

and state_let ctx v what args b name =
  let env = ctx.env in
  let file = env.file in
  let o = ctx.o in
  let at = b.bexpr.s in
  Hashtbl.replace o.states v.uid name;
  let hole (e : expr) = new_hole o Enc e.s (sprintf "the state `%s`" v.name) in
  let first (e : expr) =
    if env.browser then (
      let hoisted = ref [] in
      let x = js { ctx with lazies = Hashtbl.create 8; hoisted = Some hoisted } e in
      o.inits := (name, if !hoisted = [] then x else sprintf "(()=>{%sreturn %s;})()" (hoists !hoisted) x) :: !(o.inits));
    sprintf "let %s = Lyn.Ui.state __i %S %s %s(%s) in " v.name name (hole e) (sync file e.s) (ml ctx e)
  in
  match (what, args) with
  | "state", [ (Plain, _, e) ] -> first e
  | "context", [ (Plain, _, { d = Const (Str k); _ }); (Plain, _, e) ] ->
      use_module o "context";
      o.contexts <- sprintf "%s:%s" (key name) (js_string k) :: o.contexts;
      first e
  | "context", _ -> mistake at "context takes a name in quotes and a first value: context \"cart\" []"
  | "live", [ (Plain, _, channel); (Plain, _, value) ] -> (
      if env.browser then mistake at "live belongs in a component of the page, not in one the browser makes";
      match applied (bare value) with
      | Some (f, fargs) -> (
          match (bare f).d with
          | Ident path -> (
              match if find env (bare f) = None then file.value path else None with
              | Some ({ def = Server _; _ } as g) ->
                  Hashtbl.replace o.u.calls g.gname g;
                  use_module o "live";
                  use_module o "server";
                  List.iter (fun (l, i, a) -> if l <> Plain then mistake i "live takes a server function without labels"; if dyn env a then mistake a.s "What live asks for is settled when the page is made: it can't follow state") fargs;
                  let enc = List.map (fun (_, _, a) -> sprintf "Lyn.Ui.enc %s (%s)" (new_hole o Enc a.s (short file a)) (ml ctx a)) fargs in
                  sprintf "let __now = Lyn.Live.now () in let %s = Lyn.Ui.state __i %S %s %s(%s) in Lyn.Ui.set_live __i %S __now %s(%s) %S [%s]; " v.name name (hole value)
                    (sync file value.s) (ml ctx value) name (sync file channel.s) (ml ctx channel) g.gname (String.concat "; " enc)
              | _ -> mistake value.s "live needs a [@server] function it can ask again: live \"tasks\" (list_tasks ())")
          | _ -> mistake value.s "live needs a [@server] function it can ask again: live \"tasks\" (list_tasks ())")
      | None -> mistake value.s "live needs a [@server] function it can ask again: live \"tasks\" (list_tasks ())")
  | "live", _ -> mistake at "live takes a channel and what to ask for: live \"tasks\" (list_tasks ())"
  | "call", l -> (
      if env.browser then mistake at "call belongs in a component of the page, not in one the browser makes";
      let later = List.exists (fun (l, _, e) -> l = Lab "later" && (bare e).d = Construct ([ "true" ], None)) l in
      match List.filter (fun (l, _, _) -> l = Plain) l with
      | [ (_, _, ({ d = Paren { d = Fun (_, _); _ }; _ } as f)) ] | [ (_, _, ({ d = Fun _; _ } as f)) ] ->
          let i = List.length o.jcalls in
          let name = sprintf "call%d" i in
          Hashtbl.replace o.states v.uid name;
          use_module o "call";
          let items = ref [] in
          let fn = handler_js { ctx with items } f in
          let part n = sprintf "%s:%S" n (name ^ "." ^ n) in
          o.jcalls <- o.jcalls @ [ sprintf "{vars:{%s},lazy:%b,fn:L.boxed(%s)}" (String.concat "," (List.map part [ "data"; "status"; "error"; "loading"; "progress"; "errorData"; "code" ])) later fn ];
          sprintf "let %s = Lyn.Ui.start_call __i %S ~later:%b %s(%s) in Lyn.Ui.gather __i (fun __c -> %s); " v.name name later (sync file f.s) (ml ctx f) (gathered !items)
      | _ -> mistake at "call takes a function: call (fun () -> find_items !query)")
  | _ -> mistake at "state takes one value: state 0"

(* ---- the whole ---- *)

type made = { ocaml : string; code : (string * string list * string list) option (* its JavaScript, what it uses, the modules *) }

let params_text (c : comp) = String.concat " " (List.map (fun p ->
    match p with
    | { plabel = Lab "children"; ptype = None; ppat = { p = P_var _; _ }; _ } -> "~(children : Lyn.Ui.node)"
    | _ -> String.sub c.cfile.src p.ps (p.pe - p.ps)) c.cparams)

let check_params (c : comp) =
  (match List.rev c.cparams with
  | { plabel = Plain; ppat = { p = P_const Unit; _ }; _ } :: rest ->
      List.iter
        (fun p -> if p.plabel = Plain then mistake p.ps "A component's parameters have names: ~%s" (match p.ppat.p with P_var x -> x | _ -> "x"))
        rest
  | p :: _ -> mistake p.ps "A component's last parameter is (): let %s ... () = ..." (last (String.split_on_char '.' c.cname))
  | [] -> ());
  List.iter (fun p -> match p.plabel with Lab ("key" | "permission") | Opt ("key" | "permission") -> mistake p.ps "`%s` is taken: every tag has it" (param_name p) | _ -> ()) c.cparams

let bare_name (c : comp) = last (String.split_on_char '.' c.cname)

(** For a page: made on the server, with what it needs to go on in the browser *)
let island u chunks (c : comp) : made =
  check_params c;
  let env = env c.cfile (Lazy.force c.scope) in
  let o = new_out u c.cname chunks in
  let ctx = new_ctx env o in
  let body = lets ctx c.cbody (sk ctx) in
  let is = interactive c in
  let ocaml =
    sprintf "c_%s %s = %s%s%s" (bare_name c) (params_text c)
      (sprintf "let __i = Lyn.Ui.component %S in ignore __i; " c.cname)
      (sync c.cfile c.cbody.s)
      (if is then sprintf "Lyn.Ui.island __i (%s)" body else body)
  in
  let list name l = if l = [] then "" else sprintf "%s:[%s]," name (String.concat "," (List.rev l)) in
  let map name l = if l = [] then "" else sprintf "%s:{%s}," name (String.concat "," (List.rev l)) in
  let code =
    if not is then None
    else
      Some
        ( sprintf "%s__lyn.register(%s,{%s});" (String.concat "" (List.rev o.decls)) (js_string c.cname)
            (list "events" o.events ^ map "texts" o.texts ^ list "attrs" o.bound ^ map "blocks" o.blocks ^ list "page" o.page ^ map "context" o.contexts
            ^ list "calls" (List.rev o.jcalls)),
          o.uses, o.modules )
  in
  { ocaml; code }

(** For markup the browser makes *)
let browser u chunks (c : comp) : made =
  check_params c;
  let scope = Lazy.force c.scope in
  let env = env ~browser:true c.cfile scope in
  let o = new_out u c.cname chunks in
  let ctx = new_ctx env o in
  let render = ref "" in
  let body =
    lets ctx c.cbody (fun e ->
        let fn, _ = render_fn ctx (fun ctx -> kid_js ctx e) in
        render := fn;
        kid ~blk:true ctx e)
  in
  let stateful = !(o.inits) <> [] in
  let defaults =
    List.filter_map
      (fun p -> match (p.plabel, p.default) with
        | Opt n, Some d -> Some (key n ^ ":" ^ js (new_ctx env o) d)
        | Opt n, None -> Some (key n ^ ":L.none")
        | _ -> None)
      c.cparams
  in
  let init = if not stateful then "" else sprintf "init:(p)=>{const s={};%sreturn s;}," (String.concat "" (List.rev_map (fun (n, x) -> sprintf "s%s=%s;" (prop n) x) !(o.inits))) in
  let js =
    sprintf "%sC[%s]={name:%s,%s%s%srender:%s};" (String.concat "" (List.rev o.decls)) (js_string c.cname) (js_string c.cname) init
      (if defaults = [] then "" else sprintf "d:()=>({%s})," (String.concat "," defaults))
      (if o.contexts = [] then "" else sprintf "context:{%s}," (String.concat "," o.contexts))
      !render
  in
  let ocaml =
    sprintf "p_%s %s = let __i = Lyn.Ui.component %S in ignore __i; %s%s" (bare_name c) (params_text c) c.cname (sync c.cfile c.cbody.s)
      (if stateful then sprintf "Lyn.Ui.plain __i (%s)" body else body)
  in
  use_module o "blocks";
  use_module o "components";
  { ocaml; code = Some (js, o.uses, o.modules) }

(** The browser code of a function outside components, or of a value that is written out *)
let chunk u chunks (g : global) : string * string list * string list =
  let o = new_out u g.gname chunks in
  let env = env g.gfile (Lazy.force g.gscope) in
  match g.def with
  | Fun_ (ps, b) ->
      let w = waits env b and mk = markup env b in
      let ctx = { (new_ctx ~top:true env o) with handler = not mk; waiting = w } in
      let names, pre = params_js ctx ps in
      let body = stmts ctx b ~ret:true in
      (sprintf "F[%S]=%s(%s)=>{%s%s};" g.gname (if w then "async" else "") (String.concat "," names) pre body, o.uses, o.modules)
  | Value v -> (sprintf "K[%S]=%s;" g.gname (js (new_ctx ~top:true env o) v), o.uses, o.modules)
  | _ -> assert false
