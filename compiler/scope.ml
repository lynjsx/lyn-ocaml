(** Which binding every name in a component refers to. Later passes ask this table and never look names up again,
    so a name that shadows another one can't be taken for it. *)

open Ast

type kind =
  | Param of param              (* of the component *)
  | Children                    (* what stands between its tags *)
  | State                       (* state, context, live *)
  | Call_                       (* what call gives *)
  | Let of binding              (* a value *)
  | Fn of param list * expr     (* a function defined inside the component *)
  | Bound                       (* by a pattern, a fun or a for *)

type var = {
  uid : int;
  name : string;
  kind : kind;
  from : int;                   (* the expression the binding belongs to: where it starts *)
  upto : int;                   (* and ends *)
  mutable static : bool;        (* a Bound the server knows the value of, where code is made for it now *)
}

type t = {
  refs : (int, var) Hashtbl.t;             (* an Ident's id -> what it is; without an entry it is of the file or a library *)
  binders : (int * string, var) Hashtbl.t; (* where a pattern stands, and a name in it -> its variable *)
  seen : (int, (string * var) list) Hashtbl.t; (* an Ident's id -> every name that can be used there *)
  puns : (int, var) Hashtbl.t;             (* { name } without a value: where the field stands *)
}

let uids = ref 0

let make () = { refs = Hashtbl.create 64; binders = Hashtbl.create 64; puns = Hashtbl.create 8; seen = Hashtbl.create 64 }

let var name kind (from, upto) = incr uids; { uid = !uids; name; kind; from; upto; static = false }

let binder t (p : pat) name = Hashtbl.find t.binders (p.pats, name)

(** state e, context "key" e, live "channel" (f x), call (fun () -> f x) *)
let special e =
  match (bare e).d with
  | Apply ({ d = Ident [ ("state" | "context" | "live" | "call") as f ]; _ }, args) -> Some (f, args)
  | _ -> None

let rec walk t (env : (string * var) list) (e : expr) : unit =
  let go = walk t env in
  let bind ?(kind = Bound) env (p : pat) span =
    List.fold_left
      (fun env name ->
        let v = var name kind span in
        Hashtbl.replace t.binders (p.pats, name) v;
        (name, v) :: env)
      env (pat_vars p)
  in
  let params env ps span =
    List.fold_left (fun env p -> Option.iter (walk t env) p.default; bind env p.ppat span) env ps
  in
  let cases cs =
    List.iter
      (fun c ->
        let env = bind env c.cpat (c.cpat.pats, c.body.e) in
        Option.iter (walk t env) c.guard;
        walk t env c.body)
      cs
  in
  match e.d with
  | Ident [ x ] -> Hashtbl.replace t.seen e.id env; Option.iter (Hashtbl.replace t.refs e.id) (List.assoc_opt x env)
  | Record (b, fs) ->
      Option.iter go b;
      List.iter
        (fun (n, at, v) ->
          match (v, n) with
          | Some v, _ -> go v
          | None, [ x ] -> Option.iter (Hashtbl.replace t.puns at) (List.assoc_opt x env)
          | None, _ -> ())
        fs
  | Let (r, bs, body) ->
      let span = (e.s, e.e) in
      let bound env b =
        match (b.bpat.p, b.bparams, (bare b.bexpr).d) with
        | P_var _, (_ :: _ as ps), _ -> bind ~kind:(Fn (ps, b.bexpr)) env b.bpat span
        | P_var _, [], Fun (ps, x) -> bind ~kind:(Fn (ps, x)) env b.bpat span
        | P_var _, [], _ when (match special b.bexpr with Some (("state" | "context" | "live"), _) -> not (List.mem_assoc "state" env) | _ -> false) ->
            bind ~kind:State env b.bpat span
        | P_var _, [], _ when (match special b.bexpr with Some ("call", _) -> not (List.mem_assoc "call" env) | _ -> false) ->
            bind ~kind:Call_ env b.bpat span
        | _ -> bind ~kind:(Let b) env b.bpat span
      in
      let after = List.fold_left bound env bs in
      let inside = if r then after else env in
      List.iter (fun b -> walk t (params inside b.bparams (b.bs, b.be)) b.bexpr) bs;
      walk t after body
  | Fun (ps, b) -> walk t (params env ps (e.s, e.e)) b
  | Function cs -> cases cs
  | Match (x, cs) | Try (x, cs) -> go x; cases cs
  | For (x, a, b, _, c) ->
      go a;
      go b;
      let v = var x Bound (e.s, e.e) in
      Hashtbl.replace t.binders (e.s, x) v;
      walk t ((x, v) :: env) c
  | _ -> List.iter go (children e)

(** The names of a component: its parameters, then what its body binds *)
let component params body =
  let s = make () in
  let env =
    List.fold_left
      (fun env p ->
        Option.iter (walk s env) p.default;
        List.fold_left
          (fun env n ->
            let v = var n (if n = "children" then Children else Param p) (-1, max_int) in
            Hashtbl.replace s.binders (p.ppat.pats, n) v;
            (n, v) :: env)
          env (pat_vars p.ppat))
      [] params
  in
  walk s env body;
  s

(** All expressions in e, itself first *)
let rec all e : expr Seq.t = fun () -> Seq.Cons (e, Seq.concat_map all (List.to_seq (children e)))

(** The names used in e that are bound outside it *)
let free t e : var list =
  let out = ref [] in
  let add v = if not (v.from >= e.s && v.upto <= e.e) && not (List.memq v !out) then out := v :: !out in
  let rec go e =
    (match e.d with
    | Ident _ -> Option.iter add (Hashtbl.find_opt t.refs e.id)
    | Record (_, fs) -> List.iter (fun (_, at, v) -> if v = None then Option.iter add (Hashtbl.find_opt t.puns at)) fs
    | _ -> ());
    List.iter go (children e)
  in
  go e;
  List.rev !out
