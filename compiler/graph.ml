(** The component graph that Studio draws: every component with its props, the components it renders and the props
    it gives them, the pages and the layouts around them, and the contexts each component reads or writes. It is
    made from the compiler's own reading of the files: their items, the names in them, and how a tag finds its
    component. *)

open Ast
open Project

module J = Lyn.Json

let str s = J.Str s
let int n = J.Int (Int64.of_int n)
let opt = function Some s -> J.Str s | None -> J.Null
let strs l = J.Arr (List.map str l)

(** The text an expression was written as *)
let text (u : unit_) (e : expr) = String.trim (String.sub u.src e.s (max 0 (e.e - e.s)))

(** Where `let Name` stands: the line of the name, not of the annotations before it *)
let name_line (u : unit_) (i : Items.item) name =
  let rec go from =
    match Lexer.find u.src from name with
    | Some k when k < i.stop ->
        let before = String.trim (String.sub u.src i.start (k - i.start)) in
        let ends w = String.length before >= String.length w && String.sub before (String.length before - String.length w) (String.length w) = w in
        let whole = k + String.length name >= String.length u.src || not (Lexer.is_id u.src.[k + String.length name]) in
        if whole && (ends "let" || ends "and" || ends "rec") then k else go (k + 1)
    | _ -> i.start
  in
  line_of u.starts (go i.start)

(** A component's props: its labelled parameters, in the order they are written *)
let props (c : Items.component) u =
  List.filter_map
    (fun (p : param) ->
      match p.plabel with
      | Plain -> None
      | Lab x | Opt x ->
          let ty = match (p.ptype, p.ppat.p) with Some t, _ -> t | None, P_typed (_, t) -> t | None, _ -> "" in
          Some
            (J.Obj
               [ ("name", str x); ("type", str (String.trim ty)); ("required", J.Bool (match p.plabel with Lab _ -> true | _ -> false));
                 ("default", match p.default with Some d -> str (text u d) | None -> J.Null) ]))
    c.cparams

(** Every component tag in e, nested ones too: in {...}, in a List.map, in an attribute's value *)
let renders t u e =
  let out = ref [] in
  let rec go e =
    (match e.d with
    | Jsx j when is_component j ->
        let target = match Project.component t u j.tags j.tag with c -> J.Str c.cname | exception Mistake _ -> J.Null in
        let given = List.fold_left (fun l (a : attr) -> if a.name = "key" || List.mem a.name l then l else l @ [ a.name ]) [] j.attrs in
        let given = if j.kids <> [] && not (List.mem "children" given) then given @ [ "children" ] else given in
        out := J.Obj [ ("component", target); ("tag", str (String.concat "." j.tag)); ("props", strs given); ("line", int (line_of u.starts j.tags)) ] :: !out
    | _ -> ());
    List.iter go (children e)
  in
  go e;
  List.rev !out

(** `let x = context "key" first in`: the key, the variable, the first value, and whether the component changes it
    (x := ..., incr x, decr x), in a handler or anywhere else in it *)
let contexts u (scope : Scope.t) body =
  let found = ref [] in
  let rec find e =
    (match e.d with
    | Let (_, bs, _) ->
        List.iter
          (fun b ->
            match (b.bpat.p, Scope.special b.bexpr) with
            | P_var x, Some ("context", [ (Plain, _, { d = Const (Str k); _ }); (Plain, _, first) ]) -> (
                match Hashtbl.find_opt scope.binders (b.bpat.pats, x) with
                | Some (v : Scope.var) when v.kind = Scope.State -> found := (k, x, text u first, v) :: !found
                | _ -> ())
            | _ -> ())
          bs
    | _ -> ());
    List.iter find (children e)
  in
  find body;
  let is v (e : expr) = match (bare e).d with Ident [ _ ] -> (match Hashtbl.find_opt scope.refs (bare e).id with Some w -> w == v | None -> false) | _ -> false in
  let rec writes v e =
    (match e.d with
    | Infix (":=", _, a, _) -> is v a
    | Apply ({ d = Ident [ ("incr" | "decr") ]; _ }, [ (Plain, _, a) ]) -> is v a
    | _ -> false)
    || List.exists (writes v) (children e)
  in
  List.rev_map (fun (k, x, first, v) -> (k, x, first, writes v body)) !found

(** The graph of a project that has been read (Project.load, then Project.define) *)
let of_project (t : Project.t) =
  let ctx : (string, string option ref * string list ref * string list ref) Hashtbl.t = Hashtbl.create 8 in
  let use key who write first =
    let d, r, w = match Hashtbl.find_opt ctx key with Some x -> x | None -> let x = (ref None, ref [], ref []) in Hashtbl.replace ctx key x; x in
    if !d = None then d := Some first;
    if not (List.mem who !r) then r := !r @ [ who ];
    if write && not (List.mem who !w) then w := !w @ [ who ]
  in
  let components =
    List.concat_map
      (fun u ->
        if not u.lyno then []
        else
          List.filter_map
            (fun (i : Items.item) ->
              match i.kind with
              | Component c -> (
                  match List.assoc_opt c.cname u.comps with
                  | None -> None
                  | Some (k : Know.comp) ->
                      let id = k.cname in
                      let route = match annotations t i with { role = Page_ (_, p); _ } -> Some p | _ -> None | exception Mistake _ -> None in
                      let not_found = c.cname = "NotFound" && List.mem (last u.segs) [ "NotFound"; "Not_found" ] in
                      let kind = if route <> None || not_found then "page" else if c.cname = "Layout" && last u.segs = "Layout" then "layout" else "component" in
                      let layouts = if kind = "page" then List.map (fun v -> String.concat "." v.segs ^ ".Layout") (layouts t u) else [] in
                      let scope = try Some (Lazy.force k.scope) with Mistake _ -> None in
                      let uses = match scope with Some s -> contexts u s c.cbody | None -> [] in
                      List.iter (fun (key, _, first, w) -> use key id w first) uses;
                      Some
                        ( (u.path, name_line u i c.cname),
                          J.Obj
                            [ ("id", str id); ("name", str c.cname); ("file", str u.path); ("line", int (name_line u i c.cname)); ("kind", str kind); ("route", opt route);
                              ("layouts", strs layouts); ("props", J.Arr (props c u)); ("renders", J.Arr (renders t u c.cbody));
                              ( "contexts",
                                J.Arr
                                  (List.map
                                     (fun (key, x, _, w) -> J.Obj [ ("id", str ("client:" ^ key)); ("key", str key); ("kind", str "client"); ("access", str (if w then "write" else "read")); ("variable", str x) ])
                                     uses) ) ] ))
              | _ -> None)
            u.items)
      t.units
  in
  let components = List.map snd (List.stable_sort (fun (a, _) (b, _) -> compare a b) components) in
  let contexts =
    Hashtbl.fold (fun key (d, r, w) l -> (key, J.Obj [ ("id", str ("client:" ^ key)); ("key", str key); ("kind", str "client"); ("default", opt !d); ("readers", strs !r); ("writers", strs !w) ]) :: l) ctx []
    |> List.sort compare |> List.map snd
  in
  let problems = List.map (fun (p : problem) -> J.Obj [ ("file", str p.file); ("line", int p.line); ("message", str p.what) ]) (List.sort compare t.problems) in
  J.Obj [ ("components", J.Arr components); ("contexts", J.Arr contexts); ("problems", J.Arr problems) ]

(** The graph of the app in root. A file that can't be read is in problems; the others are drawn all the same. *)
let make root =
  let t = load root in
  define t;
  of_project t

(** Where `lyno serve` keeps it for Studio *)
let file root = Filename.concat (Project.cache_dir root) "graph.json"

let write root =
  let j = try make root with e -> J.Obj [ ("error", str ("The component graph couldn't be made: " ^ Printexc.to_string e)) ] in
  let p = file root in
  Lyn.Sql.mkdir (Filename.dirname p);
  let tmp = p ^ ".new" in
  let oc = open_out_bin tmp in
  output_string oc (J.to_string j);
  close_out oc;
  Sys.rename tmp p
