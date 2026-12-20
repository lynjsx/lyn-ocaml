(** State that the component's body computes: `let level = state "low" in ... level := if !count > 2 then "high" else
    "low"; <markup>`. The body runs for every change, on both sides, so such a variable is an ordinary one, and the text
    of the component is made so before anything else looks at it:

      level := e;                        let level = (e) in
      if c then level := e;              let level = (if c then (e) else level) in
      let level = state e in             let level =       e in
      !level                              level

    Everything keeps its line. A state whose name the body gives to another value (let level = if ... else !level in) is
    an ordinary variable too, when nothing changes it. *)

open Ast

let sprintf = Printf.sprintf

let twice = format_of_string
  "state variable \"%s\" is computed in the component body and also changed in an event handler. Change it in one place: compute it in the body, or let handlers change it and compute a second variable from it"

let not_here = format_of_string
  "`%s` can't be computed here. In the component's body write %s := ... on its own, in an if or in a match"

(** x := e, incr x and decr x: the name, and the new value *)
let assignment e =
  match e.d with
  | Infix (":=", _, a, b) -> (match (bare a).d with Ident [ _ ] -> Some (bare a, `To b) | _ -> None)
  | Apply ({ d = Ident [ (("incr" | "decr") as f) ]; _ }, [ (Plain, _, a) ]) -> (match (bare a).d with Ident [ _ ] -> Some (bare a, `By (if f = "incr" then "+" else "-")) | _ -> None)
  | _ -> None

let function_ b = b.bparams <> [] || (match (bare b.bexpr).d with Fun _ | Function _ -> true | _ -> false)

type change = { at : expr; var : Scope.var; later : bool (* when something happens *) }

(** Every change of a name in e *)
let changes (t : Scope.t) e =
  let out = ref [] in
  let rec go later e =
    (match assignment e with
    | Some (x, _) -> (match Hashtbl.find_opt t.refs x.id with Some var -> out := { at = e; var; later } :: !out | None -> ())
    | None -> ());
    match e.d with
    | Let (_, bs, body) -> List.iter (fun b -> List.iter (fun p -> Option.iter (go later) p.default) b.bparams; go (later || function_ b) b.bexpr) bs; go later body
    | Jsx j ->
        List.iter (fun (a : attr) -> match a.value with A_expr x -> go (later || Know.is_event a.name) x | _ -> ()) j.attrs;
        List.iter (function K_expr x -> go later x | K_text _ -> ()) j.kids
    | _ -> List.iter (go later) (children e)
  in
  go false e;
  List.rev !out

(** What a component's body consists of, from its first line to its markup *)
type part =
  | Binds of binding list
  | Does of expr * int * [ `Semicolon | `Until of int ] (* a statement; where it starts, and how it ends *)
  | Looks of expr                                       (* a condition, or the markup *)

let rec parts e : part Seq.t =
  match e.d with
  | Paren a | Typed (a, _) | Open (_, a) -> parts a
  | Let (false, [ { bpat = { p = P_const Unit; _ }; bparams = []; bexpr; _ } ], body) -> Seq.cons (Does (bexpr, e.s, `Until body.s)) (parts body)
  | Let (_, bs, body) -> Seq.cons (Binds bs) (parts body)
  | Seq (a, b) -> Seq.cons (Does (a, a.s, `Semicolon)) (parts b)
  | If (c, a, Some b) -> Seq.cons (Looks c) (Seq.append (parts a) (parts b))
  | Match (x, cs) -> Seq.cons (Looks x) (Seq.concat_map (fun (c : case) -> Seq.append (match c.guard with Some g -> Seq.return (Looks g) | None -> Seq.empty) (parts c.body)) (List.to_seq cs))
  | _ -> Seq.return (Looks e)

(** The states whose name the body gives to another value, with that binding *)
let rec renamed (t : Scope.t) (known : Scope.var list) e : (Scope.var * binding) list =
  let go = renamed t known in
  match e.d with
  | Paren a | Typed (a, _) | Open (_, a) | Seq (_, a) -> go a
  | If (_, a, Some b) -> go a @ go b
  | Match (_, cs) -> List.concat_map (fun (c : case) -> renamed t (List.filter (fun (v : Scope.var) -> not (List.mem v.name (pat_vars c.cpat))) known) c.body) cs
  | Let (_, bs, body) ->
      let names = List.concat_map (fun b -> pat_vars b.bpat) bs in
      let here =
        List.concat_map
          (fun b -> if function_ b || Scope.special b.bexpr <> None then [] else List.filter_map (fun (v : Scope.var) -> if List.mem v.name (pat_vars b.bpat) then Some (v, b) else None) known)
          bs
      in
      let fresh = List.filter_map (fun b -> match (b.bpat.p, Scope.special b.bexpr) with
          | P_var x, Some ("state", _) -> (match Scope.binder t b.bpat x with { kind = State; _ } as v -> Some v | _ -> None)
          | _ -> None) bs in
      here @ renamed t (fresh @ List.filter (fun (v : Scope.var) -> not (List.mem v.name names)) known) body
  | _ -> []

(** The text of a file with the states that the body of c computes made ordinary variables; None when there are none *)
let component src (t : Scope.t) body : string option =
  let all = changes t body in
  let is_state (v : Scope.var) = v.kind = State in
  let firsts : (int, expr * string) Hashtbl.t = Hashtbl.create 8 in (* a state: the word state, context or live before its first value *)
  Seq.iter
    (fun e -> match e.d with
      | Let (_, bs, _) ->
          List.iter (fun b -> match (b.bpat.p, (bare b.bexpr).d, Scope.special b.bexpr) with
              | P_var x, Apply (f, _), Some (what, _) -> Hashtbl.replace firsts (Scope.binder t b.bpat x).uid (f, what)
              | _ -> ()) bs
      | _ -> ())
    (Scope.all body);
  let mine (v : Scope.var) = match Hashtbl.find_opt firsts v.uid with Some (_, "state") -> true | _ -> false in
  let in_body = List.filter (fun c -> is_state c.var && not c.later) all in
  List.iter
    (fun c ->
      if not (mine c.var) then mistake c.at.s "This reads state while the markup is made, and its result isn't used: do it in a handler";
      if List.exists (fun d -> d.later && d.var == c.var) all then mistake c.at.s twice c.var.name)
    in_body;
  let renamed = renamed t [] body in
  List.iter
    (fun ((v : Scope.var), b) ->
      if List.exists (fun c -> c.later && (match c.var.kind with Let b' -> b' == b && c.var.name = v.name | _ -> false)) all then mistake b.bs twice v.name)
    renamed;
  let computed = List.map (fun c -> c.var) in_body @ List.filter_map (fun ((v : Scope.var), _) -> if List.exists (fun c -> c.var == v) all then None else Some v) renamed in
  let computes (v : Scope.var) = List.memq v computed in
  (* a function of the component that changes state would do it only while the server makes the first page *)
  let functions = Hashtbl.create 8 in
  let rec changing (v : Scope.var) = match v.kind with
    | Fn (_, b) when not (Hashtbl.mem functions v.uid) -> Hashtbl.replace functions v.uid (); List.exists (fun c -> is_state c.var) (changes t b) || List.exists changing (Scope.free t b)
    | _ -> false in
  Seq.iter
    (function
      | Does (e, _, `Until _) -> Hashtbl.reset functions; List.iter (fun (v : Scope.var) -> if changing v then mistake e.s "`%s` changes state while the markup is made: write what it computes here, or call it from a handler" v.name) (Scope.free t e)
      | _ -> ())
    (parts body);
  if computed = [] then None
  else (
    let text = Bytes.of_string src in
    let blank from upto = for i = from to upto - 1 do if Bytes.get text i <> '\n' then Bytes.set text i ' ' done in
    List.iter (fun (v : Scope.var) -> let f, _ = Hashtbl.find firsts v.uid in blank f.s f.e) computed;
    Seq.iter
      (fun e -> match e.d with
        | Prefix ("!", a) -> (match Hashtbl.find_opt t.refs (bare a).id with Some v when computes v -> blank e.s (e.s + 1) | _ -> ())
        | _ -> ())
      (Scope.all body);
    let text = Bytes.to_string text in
    let written e = String.sub text e.s (e.e - e.s) in
    let lines a b = String.concat "" (List.filter_map (fun c -> if c = '\n' then Some "\n" else None) (List.init (b - a) (fun i -> src.[a + i]))) in
    let done_ = Hashtbl.create 8 in
    let computed_in e = List.sort_uniq (fun (a : Scope.var) (b : Scope.var) -> compare a.uid b.uid) (List.filter_map (fun c -> if computes c.var then Some c.var else None) (changes t e)) in
    let free_of (vars : Scope.var list) pos names = List.iter (fun (v : Scope.var) -> if List.mem v.name names then mistake pos "`%s` is the name of a state variable that is computed here: give this one another name" v.name) vars in
    (* what v is after the statement e, on as many lines as e has *)
    let rec after (v : Scope.var) e =
      let vars = computed_in e in
      if not (List.memq v vars) && not (match e.d with Seq _ -> true | _ -> false) then (check e; v.name ^ lines e.s e.e)
      else
        match (assignment e, e.d) with
        | Some (_, `To x), _ -> Hashtbl.replace done_ e.id (); sprintf "%s(%s)%s" (lines e.s x.s) (written x) (lines x.e e.e)
        | Some (_, `By o), _ -> Hashtbl.replace done_ e.id (); sprintf "(%s %s 1)%s" v.name o (lines e.s e.e)
        | None, (Paren a | Typed (a, _)) -> lines e.s a.s ^ after v a ^ lines a.e e.e
        | None, Seq (a, b) -> sprintf "(%s%s%s%s)" (binds a) (lines a.e b.s) (after v b) (lines b.e e.e)
        | None, If (c, a, b) ->
            sprintf "(if %s%s%s then %s%s%s)" (lines e.s c.s) (written c) (lines c.e a.s) (after v a)
              (match b with Some b -> sprintf "%s else %s" (lines a.e b.s) (after v b) | None -> " else " ^ v.name)
              (lines (match b with Some b -> b.e | None -> a.e) e.e)
        | None, Match (x, cs) ->
            let b = Buffer.create 64 in
            Printf.bprintf b "(match %s%s" (lines e.s x.s) (written x);
            let at = ref x.e in
            List.iteri
              (fun i (c : case) ->
                free_of vars c.cpat.pats (pat_vars c.cpat);
                Printf.bprintf b "%s%s%s" (lines !at c.cpat.pats) (if i = 0 then " with " else " | ") (String.sub text c.cpat.pats (c.cpat.pate - c.cpat.pats));
                at := c.cpat.pate;
                Option.iter (fun g -> Printf.bprintf b "%s when %s" (lines !at g.s) (written g); at := g.e) c.guard;
                Printf.bprintf b "%s -> %s" (lines !at c.body.s) (after v c.body);
                at := c.body.e)
              cs;
            Printf.bprintf b "%s)" (lines !at e.e);
            Buffer.contents b
        | None, Let (_, bs, body) when List.for_all (fun b -> changes t b.bexpr = []) bs ->
            free_of vars e.s (List.concat_map (fun b -> pat_vars b.bpat) bs);
            sprintf "(%s%s%s)" (String.sub text e.s (body.s - e.s)) (after v body) (lines body.e e.e)
        | _ -> mistake e.s not_here v.name v.name
    (* a statement beside the changes that isn't one: nothing may be lost *)
    and check e = match e.d with
      | Const Unit -> ()
      | Paren a | Typed (a, _) -> check a
      | _ when computed_in e <> [] -> ()
      | _ -> mistake e.s "Only state variables that the body computes can be changed here: this does something else"
    (* let ... in, for every variable that the statement e changes *)
    and binds e =
      check e;
      match computed_in e with
      | [] -> ""
      | vars ->
          (* each is worked out on its own, with what the others were before; one that isn't the first stands on one line *)
          let one i (v : Scope.var) = sprintf "%s = %s" v.name (let s = after v e in if i = 0 then s else on_one_line e.s s) in
          sprintf "let %s in " (String.concat " and " (List.mapi one vars))
    and on_one_line pos s =
      let b = Buffer.create (String.length s) in
      let rec go i =
        if i < String.length s then
          if Lexer.at s i "(*" && not (Lexer.at s i "(*)") then go (Lexer.comment s i)
          else if s.[i] = '"' then (
            let what, stop = Lexer.string s i in
            let whole = String.sub s i (stop - i) in
            Buffer.add_string b (if String.contains whole '\n' then sprintf "%S" what else whole);
            go stop)
          else if Lexer.quoted_start s i <> None then (
            match Lexer.token s i with
            | Text what, stop -> Printf.bprintf b "%S" what; go stop
            | _ | (exception Mistake _) -> mistake pos "Write this text in double quotes")
          else (Buffer.add_char b (if s.[i] = '\n' then ' ' else s.[i]); go (i + 1))
      in
      go 0;
      Buffer.contents b
    in
    let edits = ref [] in
    Seq.iter
      (function
        | Does (e, from, stop) when computed_in e <> [] ->
            let stop = match stop with
              | `Until i -> i
              | `Semicolon -> let i = Lexer.skip src e.e in if Lexer.at src i ";" then i + 1 else mistake e.s not_here (List.hd (computed_in e)).name (List.hd (computed_in e)).name
            in
            edits := (from, stop, lines from e.s ^ binds e ^ lines e.e stop) :: !edits
        | _ -> ())
      (parts body);
    List.iter (fun c -> if not (Hashtbl.mem done_ c.at.id) then mistake c.at.s not_here c.var.name c.var.name) in_body;
    (* a function further up would go on with the value from before *)
    List.iter
      (fun c ->
        let reads b = List.memq c.var (Scope.free t b) in
        let say at = mistake at "This reads `%s`, which the body computes further down: move it below that" c.var.name in
        Seq.iter
          (fun e -> if e.s < c.at.s then match e.d with
            | Let (_, bs, _) -> List.iter (fun b -> if function_ b && b.be <= c.at.s && reads b.bexpr then say b.bs) bs
            | Jsx j when e.e <= c.at.s -> List.iter (fun (a : attr) -> match a.value with A_expr x when Know.is_event a.name && reads x -> say a.at | _ -> ()) j.attrs
            | _ -> ())
          (Scope.all body))
      in_body;
    let b = Buffer.create (String.length text) in
    let at = ref 0 in
    List.iter (fun (from, stop, s) -> Buffer.add_string b (String.sub text !at (from - !at)); Buffer.add_string b s; at := stop) (List.rev !edits);
    Buffer.add_string b (String.sub text !at (String.length text - !at));
    Some (Buffer.contents b))

(** A file, where this is done in every component. parse reads the items of a text. *)
let rec file parse src (items : Items.item list) =
  let uids = !Scope.uids in
  let one (i : Items.item) = match i.kind with
    | Component c -> component src (Scope.component c.cparams c.cbody) c.cbody
    | _ -> None
  in
  let found = List.find_map one items in
  (* the numbers in the names of the code that is made don't follow from what was looked at here *)
  Scope.uids := uids;
  match found with Some src -> file parse src (parse src) | None -> (src, items)
