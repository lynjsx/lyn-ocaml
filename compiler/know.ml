(** What the app consists of, and questions about the code of a component: does it read state, does it make markup,
    does it have handlers. *)

open Ast

type def =
  | Fun_ of param list * expr
  | Value of expr
  | Server of param list        (* [@server]: the browser asks the server for it *)
  | Unread of int * string      (* OCaml this compiler doesn't read: where, why *)

type file = {
  path : string;                                (* as errors name it *)
  modname : string;                             (* Ui.Pages.Index *)
  src : string;
  line : int -> int;
  value : string list -> global option;         (* what a name means in this file, when it is of the app *)
  comp : int -> string list -> comp;            (* the component of a tag *)
  arity : string -> int option;                 (* how many values a constructor takes *)
}

and global = { gname : string; (* Ui.Pages.Index.save *) gml : string; (* as this file writes it *) def : def; gfile : file; gscope : Scope.t Lazy.t; public : bool }

and comp = { cname : string; island : string; plain : string; cparams : param list; cbody : expr; cfile : file; scope : Scope.t Lazy.t; page : bool;
  ok : unit -> (unit, string) result           (* whether the browser can render it, or why not *) }

type env = {
  file : file;
  t : Scope.t;
  browser : bool;                         (* the component's parameters aren't known on the server *)
  locals : (int, string) Hashtbl.t;       (* variables that are the browser code's own, and their names there *)
  memo : (int, bool) Hashtbl.t;
}

let env ?(browser = false) file t = { file; t; browser; locals = Hashtbl.create 16; memo = Hashtbl.create 16 }

let find env e = Hashtbl.find_opt env.t.refs e.id
let global env path id = if Hashtbl.mem env.t.refs id then None else env.file.value path

(** f a b, b |> f a, and f a @@ b: the function and what it is given *)
let rec applied e =
  match e.d with
  | Apply (f, args) -> (
      match applied (bare f) with Some (g, first) when (match (bare f).d with Apply _ -> true | _ -> false) -> Some (g, first @ args) | _ -> Some (f, args))
  | Infix ("|>", i, x, f) -> ( match applied (bare f) with Some (g, args) -> Some (g, args @ [ (Plain, i, x) ]) | None -> Some (f, [ (Plain, i, x) ]))
  | Infix ("@@", i, f, x) -> ( match applied (bare f) with Some (g, args) -> Some (g, args @ [ (Plain, i, x) ]) | None -> Some (f, [ (Plain, i, x) ]))
  | _ -> None

let distance a b =
  (* how many letters are other, missing, too many or swapped, for "did you mean" *)
  let la = String.length a and lb = String.length b in
  if la = 0 then lb
  else if lb = 0 then la
  else if la > 24 || lb > 24 then 99
  else (
    let d = Array.make_matrix (la + 1) (lb + 1) 0 in
    for i = 0 to la do d.(i).(0) <- i done;
    for j = 0 to lb do d.(0).(j) <- j done;
    for i = 1 to la do
      for j = 1 to lb do
        d.(i).(j) <- min (min (d.(i).(j - 1) + 1) (d.(i - 1).(j) + 1)) (d.(i - 1).(j - 1) + if a.[i - 1] = b.[j - 1] then 0 else 1);
        if i > 1 && j > 1 && a.[i - 1] = b.[j - 2] && a.[i - 2] = b.[j - 1] then d.(i).(j) <- min d.(i).(j) (d.(i - 2).(j - 2) + 1)
      done
    done;
    d.(la).(lb))

let is_event n = String.length n > 2 && n.[0] = 'o' && n.[1] = 'n' && Lexer.is_cap n.[2]
let is_fun e = match (bare e).d with Fun _ | Function _ -> true | _ -> false

let param_name p = match p.plabel with Lab x | Opt x -> x | Plain -> ( match p.ppat.p with P_var x | P_typed ({ p = P_var x; _ }, _) -> x | _ -> "")

(** A component's parameter that is a function *)
let is_fun_param p =
  is_event (param_name p) || (match p.ptype with Some t -> Lexer.find t 0 "->" <> None | None -> false)

let memo_bool tbl key f =
  match Hashtbl.find_opt tbl key with
  | Some b -> b
  | None ->
      Hashtbl.replace tbl key false; (* what a recursive function asks about itself *)
      let b = f () in
      Hashtbl.replace tbl key b;
      b

(* ---- reads state ---- *)

let rec dyn env e = List.exists (dyn_var env) (Scope.free env.t e)

and dyn_var env (v : Scope.var) =
  Hashtbl.mem env.locals v.uid
  ||
  match v.kind with
  | State | Call_ -> true
  | Param _ | Children -> env.browser
  | Bound -> not v.static
  | Let b -> memo_bool env.memo v.uid (fun () -> dyn env b.bexpr || markup env b.bexpr)
  | Fn (ps, b) ->
      let own (x : Scope.var) = List.exists (fun p -> List.exists (fun n -> Scope.binder env.t p.ppat n == x) (pat_vars p.ppat)) ps in
      memo_bool env.memo v.uid (fun () -> List.exists (fun (x : Scope.var) -> x.uid <> v.uid && (not (own x)) && dyn_var env x) (Scope.free env.t b))

(* ---- makes markup ---- *)

and markup ?(busy = []) env e =
  let go = markup ~busy env in
  match e.d with
  | Jsx _ -> true
  | If (_, a, b) -> go a || (match b with Some b -> go b | None -> false)
  | Match (_, cs) | Try (_, cs) | Function cs -> List.exists (fun (c : case) -> go c.body) cs
  | Let (_, _, b) | Seq (_, b) | Open (_, b) | Paren b | Typed (b, _) -> go b
  | List l | Array l -> List.exists go l
  | Construct (_, Some a) -> go a
  | Infix ("@", _, a, b) -> go a || go b
  | Ident _ | Apply _ | Infix (("|>" | "@@"), _, _, _) -> (
      match applied e with
      | None -> (
          match (find env e, e.d) with
          | Some { kind = Children; _ }, _ -> true
          | Some { kind = Let b; uid; _ }, _ -> (not (List.mem uid busy)) && markup ~busy:(uid :: busy) env b.bexpr
          | _ -> false)
      | Some (f, args) -> gives_markup ~busy env f || List.exists (fun (_, _, a) -> gives_markup ~busy env a) args)
  | _ -> false

(** A function whose result is markup *)
and gives_markup ~busy env f =
  match (bare f).d with
  | Fun (_, b) -> markup ~busy env b
  | Function _ -> markup ~busy env (bare f)
  | Ident path -> (
      match find env (bare f) with
      | Some { kind = Fn (_, b); uid; _ } -> (not (List.mem uid busy)) && markup ~busy:(uid :: busy) env b
      | Some _ -> false
      | None -> (
          match env.file.value path with
          | Some ({ def = Fun_ (_, b); _ } as g) ->
              let key = Hashtbl.hash g.gname lor 0x40000000 in
              (not (List.mem key busy)) && markup ~busy:(key :: busy) { env with file = g.gfile; t = Lazy.force g.gscope } b
          | _ -> false))
  | _ -> false

(* ---- has handlers ---- *)

let interactive_memo : (string, bool) Hashtbl.t = Hashtbl.create 32
let acts_memo : (string, bool) Hashtbl.t = Hashtbl.create 32
let waits_memo : (string, bool) Hashtbl.t = Hashtbl.create 32
let does_memo : (string, bool) Hashtbl.t = Hashtbl.create 32
let kids_memo : (string, bool) Hashtbl.t = Hashtbl.create 32
let forget () = List.iter Hashtbl.reset [ interactive_memo; acts_memo; kids_memo; waits_memo; does_memo ]

let kid_exprs j = List.filter_map (function K_expr e -> Some e | K_text _ -> None) j.kids

(** Markup the browser must keep: something in it has a handler *)
let rec acts env e =
  (match e.d with
  | Jsx j when is_component j -> browser_form env e j
  | Jsx j -> List.exists (fun (a : attr) -> is_event a.name) j.attrs
  | Ident path -> (
      match find env e with
      | Some { kind = Let b; from; _ } when not (from >= e.s) -> memo_bool env.memo (-b.bexpr.id) (fun () -> acts env b.bexpr)
      | Some { kind = Fn (_, b); _ } -> memo_bool env.memo (-b.id) (fun () -> acts env b)
      | Some _ -> false
      | None -> (
          match env.file.value path with
          | Some ({ def = Fun_ (_, b); _ } as g) -> memo_bool acts_memo g.gname (fun () -> acts { env with file = g.gfile; t = Lazy.force g.gscope } b)
          | _ -> false))
  | _ -> false)
  || List.exists (acts env) (children e)

and live env e = dyn env e || acts env e

and comp_env c = env c.cfile (Lazy.force c.scope)

(** A component with state or handlers of its own *)
and interactive c =
  memo_bool interactive_memo c.cname (fun () ->
      let en = comp_env c in
      Hashtbl.fold (fun _ (v : Scope.var) b -> b || match v.kind with State | Call_ -> true | _ -> false) en.t.binders false || acts en c.cbody)

(** Whether what stands between c's tags ends up in markup the browser makes, or inside another island *)
and holds_kids c =
  memo_bool kids_memo c.cname (fun () ->
      let en = comp_env c in
      let uses_kids e = Seq.exists (fun x -> match find en x with Some { kind = Children; _ } -> true | _ -> false) (Scope.all e) in
      uses_kids c.cbody
      && (interactive c
         || Seq.exists
              (fun x ->
                match x.d with
                | Jsx j when is_component j -> List.exists uses_kids (kid_exprs j) && (let d = c.cfile.comp j.tags j.tag in interactive d || holds_kids d)
                | _ -> false)
              (Scope.all c.cbody)))

(** Whether a component's tag is for the browser to render: it is given state or a function, or holds live markup *)
and browser_form env _e j =
  let c = env.file.comp j.tags j.tag in
  List.exists is_fun_param c.cparams
  || List.exists (fun (a : attr) -> match a.value with A_expr x -> is_event a.name || is_fun x || dyn env x || acts env x | _ -> false) j.attrs
  || (holds_kids c && List.exists (fun k -> live env k || has_island env k) (kid_exprs j))

and has_island env e =
  Seq.exists (fun x -> match x.d with Jsx j when is_component j -> interactive (env.file.comp j.tags j.tag) | _ -> false) (Scope.all e)

(* ---- waits for the server ---- *)

let rec waits env e =
  (match applied e with
  | Some (f, _) -> waits_fn env f
  | None -> ( match e.d with Field (r, [ "run" ]) -> (match find env (bare r) with Some { kind = Call_; _ } -> false | _ -> false) | _ -> false))
  || List.exists (waits env) (match e.d with Jsx _ -> [] | _ -> children e)

and waits_fn env f =
  match (bare f).d with
  | Ident path -> (
      match find env (bare f) with
      | Some { kind = Fn (_, b); uid; _ } -> memo_bool env.memo (uid lor 0x20000000) (fun () -> waits env b)
      | Some ({ kind = Param p; _ } as v) -> is_event v.name && is_fun_param p
      | Some _ -> false
      | None -> (
          match env.file.value path with
          | Some { def = Server _; _ } -> true
          | Some ({ def = Fun_ (_, b); _ } as g) -> memo_bool waits_memo g.gname (fun () -> waits { env with file = g.gfile; t = Lazy.force g.gscope } b)
          | Some _ -> false
          | None -> List.mem (String.concat "." (Jslib.strip path)) Jslib.waits))
  | _ -> false

(* ---- does something ---- *)

(** Whether e does something when it is worked out: asks a server function, or the browser. In a handler that is never
    done while the page is made. *)
let rec does env e =
  (match applied e with
  | Some (f, _) -> (
      match (bare f).d with
      | Ident path -> (
          match find env (bare f) with
          | Some { kind = Fn (_, b); uid; _ } -> memo_bool env.memo (uid lor 0x10000000) (fun () -> does env b)
          | Some { kind = Param _; _ } -> true
          | Some _ -> false
          | None -> (
              match env.file.value path with
              | Some { def = Server _; _ } -> true
              | Some ({ def = Fun_ (_, b); _ } as g) -> memo_bool does_memo g.gname (fun () -> does { env with file = g.gfile; t = Lazy.force g.gscope } b)
              | Some _ -> false
              | None -> Jslib.acts (String.concat "." (Jslib.strip path))))
      | _ -> false)
  | None -> (match e.d with Field (_, [ "run" ]) -> true | _ -> false))
  || List.exists (does env) (match e.d with Jsx _ | Fun _ | Function _ -> [] | _ -> children e)

(* ---- patterns ---- *)

let rec has_vars_under_or p =
  match p.p with
  | P_or (a, b) -> pat_vars a <> [] || has_vars_under_or a || has_vars_under_or b
  | P_construct (_, Some a) | P_poly (_, Some a) | P_alias (a, _) | P_typed (a, _) | P_exception a -> has_vars_under_or a
  | P_tuple l | P_list l | P_array l -> List.exists has_vars_under_or l
  | P_cons (a, b) -> has_vars_under_or a || has_vars_under_or b
  | P_record fs -> List.exists (fun (_, _, p) -> match p with Some p -> has_vars_under_or p | None -> false) fs
  | _ -> false

(** Always fits *)
let rec sure p =
  match p.p with
  | P_any | P_var _ | P_const Unit -> true
  | P_alias (a, _) | P_typed (a, _) -> sure a
  | P_tuple l -> List.for_all sure l
  | P_record fs -> List.for_all (fun (_, _, p) -> match p with Some p -> sure p | None -> true) fs
  | P_or (a, b) -> sure a || sure b
  | _ -> false
