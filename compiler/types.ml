(** The types ocamlc found, read from what `ocamlc -i` prints, and the code that takes values of them to the browser
    and back. *)

open Lexer

type ty =
  | Var of string
  | Con of string list * ty list
  | Arrow of Ast.label * ty * ty
  | Tuple of ty list
  | Tags of (string * ty option) list * bool (* [ `A | `B of t ]; whether there may be others *)
  | Unknown of string

type kind =
  | Alias of ty
  | Record of (string * ty) list
  | Variant of (string * ty list * (string * ty) list) list (* name, values, or the fields of { } *)
  | Abstract

type decl = { params : string list; kind : kind }

type signature = {
  mutable types : (string list * decl) list;  (* the path inside the unit *)
  mutable vals : (string * ty) list;          (* of the unit itself *)
}

let rec ty p : ty =
  let s = Parser.start p in
  match fst (token p.Parser.src s) with
  | Label _ | Qlabel _ | Lid _ when (let i = s in let _, e = token p.Parser.src i in (match fst (token p.Parser.src i) with Qlabel (_, true) -> true | Lid _ -> (let j = skip p.Parser.src e in at p.Parser.src j ":" && not (at p.Parser.src j "::")) | _ -> false)) ->
      (* name:t -> ... and ?name:t -> ... *)
      let l = match Parser.next p with Qlabel (x, _) -> Ast.Opt x | Lid x -> ignore (Parser.next p); Ast.Lab x | _ -> Ast.Plain in
      let a = tuple p in
      ignore (Parser.accept p (Sym "->"));
      let b = ty p in
      Arrow (l, a, b)
  | _ ->
      let a = tuple p in
      if Parser.accept p (Sym "->") then (let b = ty p in Arrow (Plain, a, b)) else if Parser.accept p (Kw "as") then (ignore (Parser.next p); a) else a

and tuple p =
  let a = post p in
  if Parser.peek p = Sym "*" then (
    let rec go acc = if Parser.accept p (Sym "*") then go (post p :: acc) else List.rev acc in
    Tuple (go [ a ]))
  else a

and path p first =
  let rec go acc =
    if Parser.accept p (Sym ".") then match Parser.next p with Uid m -> go (m :: acc) | Lid x -> List.rev (x :: acc) | _ -> List.rev acc else List.rev acc
  in
  go [ first ]

and post p =
  let base =
    match Parser.next p with
    | Tyvar v -> [ Var v ]
    | Lid x -> [ Con ([ x ], []) ]
    | Uid m -> [ Con ((match path p m with [ ("String" | "Int" | "Float" | "Bool" | "Bytes" | "Char") as m; "t" ] | [ "Stdlib"; ("String" | "Int" | "Float" | "Bool" | "Bytes" | "Char") as m; "t" ] -> [ String.lowercase_ascii m ] | l -> l), []) ]
    | Sym "(" ->
        let rec go acc =
          let t = ty p in
          if Parser.accept p (Sym ",") then go (t :: acc) else (ignore (Parser.accept p (Sym ")")); List.rev (t :: acc))
        in
        go []
    | Sym "[" ->
        let opened = Parser.accept p (Sym ">") in
        if not opened then ignore (Parser.accept p (Sym "<"));
        let rec go acc =
          ignore (Parser.accept p (Sym "|"));
          match Parser.next p with
          | Tag t ->
              let a = if Parser.accept p (Kw "of") then Some (tuple p) else None in
              go ((t, a) :: acc)
          | Sym "]" -> List.rev acc
          | Sym ">" -> go acc
          | Eof -> List.rev acc
          | _ -> go acc
        in
        [ Tags (go [], opened) ]
    | t -> [ Unknown (Parser.name_of t) ]
  in
  let rec more args =
    match Parser.peek p with
    | Lid x -> ignore (Parser.next p); more [ Con ([ x ], args) ]
    | Uid m -> ignore (Parser.next p); let c = path p m in more [ Con (c, args) ]
    | _ -> ( match args with [ a ] -> a | l -> Tuple l)
  in
  more base

let fields p =
  (* after { *)
  let rec go acc =
    ignore (Parser.accept p (Kw "mutable"));
    match Parser.next p with
    | Lid x ->
        ignore (Parser.accept p (Sym ":"));
        let t = ty p in
        ignore (Parser.accept p (Sym ";"));
        go ((x, t) :: acc)
    | _ -> List.rev acc
  in
  go []

let read src : signature =
  let out = { types = []; vals = [] } in
  let p = Parser.make src 0 in
  let rec items prefix =
    match Parser.next p with
    | Eof | Kw "end" -> ()
    | Kw (("type" | "and")) -> decl prefix; items prefix
    | Kw "val" ->
        (match Parser.next p with
        | Lid x -> ignore (Parser.accept p (Sym ":")); let t = ty p in if prefix = [] then out.vals <- (x, t) :: out.vals
        | _ -> ());
        items prefix
    | Kw "module" ->
        ignore (Parser.accept p (Kw "rec"));
        (match Parser.next p with
        | Uid m when Parser.accept p (Sym ":") ->
            if Parser.accept p (Kw "sig") then items (prefix @ [ m ])
        | _ -> ());
        items prefix
    | Kw "sig" -> items (prefix @ [ "?" ]); items prefix
    | _ -> items prefix
  and decl prefix =
    ignore (Parser.accept p (Kw "nonrec"));
    let var () =
      ignore (Parser.accept p (Sym "+")); ignore (Parser.accept p (Sym "-")); ignore (Parser.accept p (Sym "!"));
      match Parser.next p with Tyvar v -> v | _ -> "_"
    in
    let params =
      match Parser.peek p with
      | Sym "(" -> ignore (Parser.next p);
          let rec go acc = let v = var () in if Parser.accept p (Sym ",") then go (v :: acc) else (ignore (Parser.accept p (Sym ")")); List.rev (v :: acc)) in
          go []
      | Tyvar _ | Sym ("+" | "-" | "!") -> [ var () ]
      | _ -> []
    in
    match Parser.next p with
    | Lid name ->
        let rec body () =
          if not (Parser.accept p (Sym "=")) then Abstract
          else (
            ignore (Parser.accept p (Kw "private"));
            match Parser.peek p with
            | Sym "{" -> ignore (Parser.next p); Record (fields p)
            | Sym ".." -> ignore (Parser.next p); Abstract
            | Sym "|" -> variant ()
            | Uid _ when (let q = Parser.make src p.Parser.pos in ignore (Parser.next q); Parser.peek q <> Sym ".") -> variant ()
            | _ -> (
                let t = ty p in
                (* type t = M.t = A | B *)
                match Parser.peek p with Sym "=" -> ( match body () with Abstract -> Alias t | k -> k) | _ -> Alias t))
        and variant () =
          let rec go acc =
            ignore (Parser.accept p (Sym "|"));
            match Parser.next p with
            | Uid c ->
                let args, fs =
                  if Parser.accept p (Kw "of") then
                    if Parser.accept p (Sym "{") then ([], fields p)
                    else
                      let a = post p in
                      let rec go acc = if Parser.accept p (Sym "*") then go (post p :: acc) else List.rev acc in
                      (go [ a ], [])
                  else if Parser.peek p = Sym ":" then (ignore (Parser.next p); ignore (ty p); ([], [ ("", Unknown "gadt") ]))
                  else ([], [])
                in
                let acc = (c, args, fs) :: acc in
                if Parser.peek p = Sym "|" then go acc else List.rev acc
            | _ -> List.rev acc
          in
          Variant (go [])
        in
        let kind = body () in
        out.types <- (prefix @ [ name ], { params; kind }) :: out.types
    | _ -> ()
  in
  items [];
  out

(* ---- codecs ---- *)

let rec show = function
  | Var v -> "'" ^ v
  | Con (c, []) -> String.concat "." c
  | Con (c, [ a ]) -> atom a ^ " " ^ String.concat "." c
  | Con (c, l) -> "(" ^ String.concat ", " (List.map show l) ^ ") " ^ String.concat "." c
  | Arrow (_, a, b) -> atom a ^ " -> " ^ show b
  | Tuple l -> String.concat " * " (List.map atom l)
  | Tags (l, _) -> "[ " ^ String.concat " | " (List.map (fun (t, _) -> "`" ^ t) l) ^ " ]"
  | Unknown s -> s

and atom t = match t with Arrow _ | Tuple _ -> "(" ^ show t ^ ")" | _ -> show t

let rec subst env = function
  | Var v as t -> ( match List.assoc_opt v env with Some x -> x | None -> t)
  | Con (c, l) -> Con (c, List.map (subst env) l)
  | Arrow (l, a, b) -> Arrow (l, subst env a, subst env b)
  | Tuple l -> Tuple (List.map (subst env) l)
  | Tags (l, o) -> Tags (List.map (fun (t, a) -> (t, Option.map (subst env) a)) l, o)
  | Unknown _ as t -> t

exception Cannot of string

let cannot fmt = Printf.ksprintf (fun m -> raise (Cannot m)) fmt

(** Where a type was declared: the unit it is of, as OCaml names it there ("" for this one), and its declaration *)
type found = { from : string; (* Ui__Db. or "" *) inside : string list; (* its modules in the unit *) unit_ : string; decl : decl }

(** The encoders and decoders one unit needs: one pair of functions for each declared type *)
type codecs = {
  find : string -> string list -> found option; (* from which unit, the path as printed there *)
  made : (string, int) Hashtbl.t;
  defs : Buffer.t;
  mutable n : int;
}

let codecs find = { find; made = Hashtbl.create 16; defs = Buffer.create 256; n = 0 }

let base c = match c with "Stdlib" :: (_ :: _ as r) -> r | "Lyn" :: r -> r | c -> c

let nodes = [ [ "Ui"; "node" ]; [ "Prelude"; "node" ]; [ "Lyn__Ui"; "node" ]; [ "node" ] ]
let is_node c = List.mem (base c) nodes
let is_json c = List.mem (base c) [ [ "Json"; "t" ]; [ "Lyn__Json"; "t" ]; [ "Prelude"; "Json"; "t" ] ]

(** (encode, decode) for a type seen from a unit. dec: whether the browser sends it, too *)
let rec codec t ~dec unit_ ty : string * string =
  let go = codec t ~dec unit_ in
  let one name a = let e, d = go a in (Printf.sprintf "(Lyn.Codec.e_%s %s)" name e, Printf.sprintf "(Lyn.Codec.d_%s %s)" name d) in
  match ty with
  | Con ([ (("int" | "float" | "string" | "bool" | "char" | "unit") as b) ], []) -> ("Lyn.Codec.e_" ^ b, "Lyn.Codec.d_" ^ b)
  | Con ([ "string"; _ ], _) -> cannot "?"
  | Con ([ (("list" | "option" | "array" | "ref") as b) ], [ a ]) -> one b a
  | Con (([ "result" ] | [ "Stdlib"; "result" ] | [ "Result"; "t" ]), [ a; b ]) ->
      let ea, da = go a and eb, db = go b in
      (Printf.sprintf "(Lyn.Codec.e_result %s %s)" ea eb, Printf.sprintf "(Lyn.Codec.d_result %s %s)" da db)
  | Con (c, []) when is_json c -> ("Lyn.Codec.e_json", "Lyn.Codec.d_json")
  | Con (c, []) when is_node c -> if dec then cannot "markup can't be sent to the server" else ("Lyn.Ui.e_node", "(fun _ -> Lyn.Ui.nothing)")
  | Tuple l ->
      let cs = List.map go l in
      let n = List.length l in
      let xs = List.init n (Printf.sprintf "x%d") in
      ( Printf.sprintf "(fun (%s) -> Lyn.Json.Arr [%s])" (String.concat ", " xs) (String.concat "; " (List.map2 (fun x (e, _) -> e ^ " " ^ x) xs cs)),
        Printf.sprintf "(fun j -> match Lyn.Codec.size %d j with [%s] -> (%s) | _ -> assert false)" n (String.concat "; " xs) (String.concat ", " (List.map2 (fun x (_, d) -> d ^ " " ^ x) xs cs)) )
  | Tags (l, opened) ->
      if opened then cannot "the type %s isn't settled: say it, as in (x : [ `A | `B ])" (show ty);
      let enc (c, a) = match a with None -> Printf.sprintf "`%s -> Lyn.Codec.con \"`%s\" []" c c | Some a -> Printf.sprintf "`%s x -> Lyn.Codec.con \"`%s\" [%s x]" c c (fst (go a)) in
      let dc (c, a) = match a with None -> Printf.sprintf "\"`%s\", [] -> `%s" c c | Some a -> Printf.sprintf "\"`%s\", [x] -> `%s (%s x)" c c (snd (go a)) in
      ( Printf.sprintf "(function %s)" (String.concat " | " (List.map enc l)),
        Printf.sprintf "(fun j -> match Lyn.Codec.d_con \"one of the tags\" j with %s | n, _ -> Lyn.Codec.unknown_con \"one of the tags\" n)" (String.concat " | " (List.map dc l)) )
  | Arrow _ -> cannot "a function can't travel between the server and the browser"
  | Var _ -> cannot "its type isn't settled: say it, as in (x : int)"
  | Unknown s -> cannot "the type %s can't travel" s
  | Con (c, args) -> (
      match t.find unit_ c with
      | None -> (
          match base c with
          | [ ("int64" | "int32" | "nativeint") ] -> cannot "the browser has no %s: use int" (show ty)
          | [ "bytes" ] -> cannot "bytes can't travel: use string"
          | [ "exn" ] -> cannot "an exception can't travel"
          | _ -> cannot "the type %s can't travel between the server and the browser" (show ty))
      | Some f -> (
          (* the arguments are of this unit, the declaration of its own *)
          let key = f.unit_ ^ ":" ^ String.concat "." f.inside ^ ":" ^ String.concat "," (List.map show args) ^ (if args = [] then "" else "@" ^ unit_) in
          let use n = (Printf.sprintf "__e%d" n, Printf.sprintf "__d%d" n) in
          match Hashtbl.find_opt t.made key with
          | Some n -> use n
          | None ->
              let n = t.n in
              t.n <- n + 1;
              Hashtbl.replace t.made key n;
              let args' = List.map (fun a -> absolute t unit_ a) args in
              let s x = subst (try List.combine f.decl.params args' with Invalid_argument _ -> []) x in
              let sub x = codec t ~dec f.unit_ (s x) in
              let mods = f.from ^ (match List.rev f.inside with _ :: m when m <> [] -> String.concat "." (List.rev m) ^ "." | _ -> "") in
              let name = Ast.last f.inside in
              let e, d =
                match f.decl.kind with
                | Abstract -> cannot "the type %s hides what it is made of, so it can't travel" (show ty)
                | Alias a -> let e, d = sub a in (Printf.sprintf "%s x" e, Printf.sprintf "%s j" d)
                | Record fs ->
                    ( Printf.sprintf "Lyn.Json.Obj [%s]" (String.concat "; " (List.map (fun (n, a) -> Printf.sprintf "(%S, %s x.%s%s)" n (fst (sub a)) mods n) fs)),
                      Printf.sprintf "{ %s }" (String.concat "; " (List.map (fun (n, a) -> Printf.sprintf "%s%s = Lyn.Codec.field %s j %S" mods n (snd (sub a)) n) fs)) )
                | Variant cs ->
                    let vars l = List.mapi (fun i _ -> Printf.sprintf "x%d" i) l in
                    let enc (c, l, fs) =
                      if fs <> [] && fst (List.hd fs) = "" then cannot "the type %s is a GADT, which can't travel" name;
                      if fs <> [] then
                        Printf.sprintf "%s%s { %s } -> Lyn.Codec.con %S [Lyn.Json.Obj [%s]]" mods c (String.concat "; " (List.map fst fs)) c
                          (String.concat "; " (List.map (fun (n, a) -> Printf.sprintf "(%S, %s %s)" n (fst (sub a)) n) fs))
                      else if l = [] then Printf.sprintf "%s%s -> Lyn.Codec.con %S []" mods c c
                      else Printf.sprintf "%s%s (%s) -> Lyn.Codec.con %S [%s]" mods c (String.concat ", " (vars l)) c (String.concat "; " (List.map2 (fun x a -> fst (sub a) ^ " " ^ x) (vars l) l))
                    in
                    let dc (c, l, fs) =
                      if fs <> [] then Printf.sprintf "%S, [j] -> %s%s { %s }" c mods c (String.concat "; " (List.map (fun (n, a) -> Printf.sprintf "%s = Lyn.Codec.field %s j %S" n (snd (sub a)) n) fs))
                      else if l = [] then Printf.sprintf "%S, [] -> %s%s" c mods c
                      else Printf.sprintf "%S, [%s] -> %s%s (%s)" c (String.concat "; " (vars l)) mods c (String.concat ", " (List.map2 (fun x a -> snd (sub a) ^ " " ^ x) (vars l) l))
                    in
                    ( Printf.sprintf "(match x with %s)" (String.concat " | " (List.map enc cs)),
                      Printf.sprintf "(match Lyn.Codec.d_con %S j with %s | n, _ -> Lyn.Codec.unknown_con %S n)" ("a " ^ name) (String.concat " | " (List.map dc cs)) ("a " ^ name) )
              in
              let ty = (match List.length f.decl.params with 0 -> "" | 1 -> "_ " | k -> "(" ^ String.concat ", " (List.init k (fun _ -> "_")) ^ ") ") ^ mods ^ name in
              Printf.bprintf t.defs "%s __e%d (x : %s) : Lyn.Json.t = %s\nand __d%d j : %s = %s\n" (if Buffer.length t.defs = 0 then "let rec" else "and") n ty e n ty d;
              use n))

(** A type of one unit named so that every unit finds it *)
and absolute t unit_ ty =
  match ty with
  | Con (c, l) -> (
      let l = List.map (absolute t unit_) l in
      match t.find unit_ c with Some f when f.unit_ <> "" -> Con (("=" ^ f.unit_) :: f.inside, l) | _ -> Con (c, l))
  | Tuple l -> Tuple (List.map (absolute t unit_) l)
  | Arrow (l, a, b) -> Arrow (l, absolute t unit_ a, absolute t unit_ b)
  | Tags (l, o) -> Tags (List.map (fun (c, a) -> (c, Option.map (absolute t unit_) a)) l, o)
  | t -> t

(** Types without <, > and = between their values in the browser *)
let rec comparable t unit_ ty =
  match ty with
  | Con ([ ("int" | "float" | "string" | "bool" | "char" | "unit") ], []) -> ()
  | Con ([ ("list" | "option") ], [ a ]) -> comparable t unit_ a
  | Tuple l -> List.iter (comparable t unit_) l
  | Var _ -> cannot "the type of what is compared isn't settled: say it, as in (x : int)"
  | Con (c, _) -> (
      match t.find unit_ c with
      | Some { decl = { kind = Alias a; params = [] }; unit_; _ } -> comparable t unit_ a
      | _ -> cannot "values of the type %s have no order in the browser: compare a field of theirs" (show ty))
  | _ -> cannot "values of the type %s have no order in the browser: compare a field of theirs" (show ty)

(** How a value is shown between tags. html: the browser gets markup as HTML *)
let rec node t ~html unit_ ty =
  match ty with
  | Con ([ (("int" | "float" | "string" | "char" | "unit") as b) ], []) -> "Lyn.Ui.n_" ^ b
  | Con (c, []) when is_node c -> if html then "Lyn.Ui.in_block" else "Lyn.Ui.n_node"
  | Con ([ (("list" | "option") as b) ], [ a ]) -> Printf.sprintf "(Lyn.Ui.n_%s %s)" b (node t ~html unit_ a)
  | Con ([ "bool" ], []) -> cannot "a bool isn't shown: use if, or string_of_bool"
  | Var _ -> cannot "its type isn't settled: say it, as in (x : int)"
  | Con (c, []) when (match t.find unit_ c with Some { decl = { kind = Alias _; params = [] }; _ } -> true | _ -> false) -> (
      match t.find unit_ c with Some { decl = { kind = Alias a; _ }; unit_; _ } -> node t ~html unit_ a | _ -> assert false)
  | _ -> cannot "a value of the type %s can't be shown: make text or markup of it" (show ty)

let rec attr t unit_ ty =
  match ty with
  | Con ([ (("int" | "float" | "string" | "bool") as b) ], []) -> "Lyn.Ui.a_" ^ b
  | Con ([ "option" ], [ a ]) -> Printf.sprintf "(Lyn.Ui.a_option %s)" (attr t unit_ a)
  | Var _ -> cannot "its type isn't settled: say it, as in (x : int)"
  | Con (c, []) when (match t.find unit_ c with Some { decl = { kind = Alias _; params = [] }; _ } -> true | _ -> false) -> (
      match t.find unit_ c with Some { decl = { kind = Alias a; _ }; unit_; _ } -> attr t unit_ a | _ -> assert false)
  | _ -> cannot "an attribute takes a string, a number, a bool or an option of one, not %s" (show ty)

(** An address's text as a value *)
let rec of_text t unit_ ty =
  match ty with
  | Con ([ (("int" | "float" | "string" | "bool") as b) ], []) -> "Lyn.Page.p_" ^ b
  | Var _ -> "Lyn.Page.p_string"
  | Con (c, []) when (match t.find unit_ c with Some { decl = { kind = Alias _; params = [] }; _ } -> true | _ -> false) -> (
      match t.find unit_ c with Some { decl = { kind = Alias a; _ }; unit_; _ } -> of_text t unit_ a | _ -> assert false)
  | _ -> cannot "a part of an address is an int, a float, a bool or a string, not %s" (show ty)
