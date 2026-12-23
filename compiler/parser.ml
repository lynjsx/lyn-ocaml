(** Reads the OCaml of components, with markup wherever a value can stand. It has no tokens of its own for markup:
    a `<` where a value is expected starts an element, which is read character by character. *)

open Ast
open Lexer

type t = { src : string; mutable pos : int; mutable ended : int (* where the last token taken ends *) }

let counter = ref 0
let fresh () = incr counter; !counter

let make src pos = { src; pos; ended = pos }
let node s e d = { id = fresh (); s; e; d }
let start p = skip p.src p.pos
let peek p = fst (token p.src (start p))
let next p =
  let i = start p in
  if i > p.pos then refuse_annotation p.src p.pos i;
  let t, e = token p.src i in
  p.pos <- e;
  p.ended <- e;
  t

let name_of = function
  | Lid s | Uid s | Kw s | Sym s -> "`" ^ s ^ "`"
  | Num (Int s | Float s) -> s
  | Num _ -> "a number"
  | Text _ -> "a string"
  | Chr _ -> "a character"
  | Label (s, _) -> "`~" ^ s ^ "`"
  | Qlabel (s, _) -> "`?" ^ s ^ "`"
  | Tag s -> "``" ^ s ^ "`"
  | Tyvar s -> "`'" ^ s ^ "`"
  | Eof -> "the end of the file"

let expect p t what =
  let i = start p in
  if peek p = t then ignore (next p) else mistake i "Expected %s, found %s" what (name_of (peek p))

let accept p t = if peek p = t then (ignore (next p); true) else false

(* ---- types: only their text is needed ---- *)

(** Skips a type; it ends before one of the given tokens outside any bracket *)
let type_text p stops =
  let s = start p in
  let rec go depth =
    let i = start p in
    let t = peek p in
    if t = Eof then mistake i "This type has no end"
    else if depth = 0 && List.mem t stops then ()
    else (
      ignore (next p);
      match t with
      | Sym ("(" | "[" | "{" | "[|") -> go (depth + 1)
      | Sym (")" | "]" | "}" | "|]") -> if depth = 0 then mistake i "Expected a type" else go (depth - 1)
      | _ -> go depth)
  in
  go 0;
  if p.ended <= s then mistake s "Expected a type";
  String.sub p.src s (p.ended - s)

(* ---- names ---- *)

(** M.N after M has been read: the rest of a path, up to but without a last lower-case name *)
let rec more_path p acc =
  if at p.src p.pos "." && p.pos + 1 < String.length p.src && is_cap p.src.[p.pos + 1] then (
    ignore (next p);
    match next p with Uid u -> more_path p (u :: acc) | _ -> assert false)
  else List.rev acc

let long_field p =
  let i = start p in
  match next p with
  | Lid x -> [ x ]
  | Uid m -> (
      let path = more_path p [ m ] in
      expect p (Sym ".") "`.` and the field's name";
      match next p with Lid x -> path @ [ x ] | t -> mistake i "Expected a field's name, found %s" (name_of t))
  | t -> mistake i "Expected a field's name, found %s" (name_of t)

(* ---- patterns ---- *)

let pnode s p d = { p = d; pats = s; pate = p.ended }

let rec pattern p =
  let s = start p in
  let a = pat_tuple p in
  let rec alts a =
    if peek p = Sym "|" then (ignore (next p); let b = pat_tuple p in alts (pnode s p (P_or (a, b)))) else a
  in
  let rec alias a =
    if accept p (Kw "as") then match next p with Lid x -> alias (pnode s p (P_alias (a, x))) | _ -> mistake s "Expected a name after `as`"
    else a
  in
  alias (alts a)

and pat_tuple p =
  let s = start p in
  let a = pat_cons p in
  if peek p = Sym "," then (
    let rec go acc = if accept p (Sym ",") then go (pat_cons p :: acc) else List.rev acc in
    let l = go [ a ] in
    pnode s p (P_tuple l))
  else a

and pat_cons p =
  let s = start p in
  let a = pat_apply p in
  if accept p (Sym "::") then (let b = pat_cons p in pnode s p (P_cons (a, b))) else a

and starts_pattern = function
  | Lid _ | Uid _ | Num _ | Text _ | Chr _ | Tag _ | Sym ("(" | "[" | "[|" | "{") | Kw ("true" | "false") -> true
  | _ -> false

and pat_apply p =
  let s = start p in
  let arg () = if starts_pattern (peek p) then Some (pat_atom p) else None in
  match peek p with
  | Uid m ->
      ignore (next p);
      let path = more_path p [ m ] in
      let a = arg () in
      pnode s p (P_construct (path, a))
  | Tag t -> ignore (next p); let a = arg () in pnode s p (P_poly (t, a))
  | Kw "exception" -> ignore (next p); let a = pat_apply p in pnode s p (P_exception a)
  | Kw "lazy" -> mistake s "`lazy` patterns can't be used here"
  | _ -> pat_atom p

and pat_atom p =
  let s = start p in
  match next p with
  | Lid "_" -> pnode s p P_any
  | Lid x -> pnode s p (P_var x)
  | Uid m -> (let path = more_path p [ m ] in pnode s p (P_construct (path, None)))
  | Tag t -> pnode s p (P_poly (t, None))
  | Kw ("true" as b) | Kw ("false" as b) -> pnode s p (P_construct ([ b ], None))
  | Num c -> pnode s p (P_const c)
  | Sym "-" -> (
      match next p with
      | Num (Int i) -> pnode s p (P_const (Int ("-" ^ i)))
      | Num (Float i) -> pnode s p (P_const (Float ("-" ^ i)))
      | _ -> mistake s "Expected a number")
  | Text t -> pnode s p (P_const (Str t))
  | Chr c ->
      if accept p (Sym "..") then match next p with Chr d -> pnode s p (P_range (c, d)) | _ -> mistake s "Expected a character after `..`"
      else pnode s p (P_const (Char c))
  | Sym "(" ->
      if accept p (Sym ")") then pnode s p (P_const Unit)
      else
        let a = pattern p in
        if accept p (Sym ":") then (
          let ty = type_text p [ Sym ")" ] in
          expect p (Sym ")") "`)`";
          pnode s p (P_typed (a, ty)))
        else (expect p (Sym ")") "`)`"; { a with pats = s; pate = p.ended })
  | Sym "[" -> let l = pat_list p (Sym "]") in pnode s p (P_list l)
  | Sym "[|" -> let l = pat_list p (Sym "|]") in pnode s p (P_array l)
  | Sym "{" ->
      let rec fields acc =
        if accept p (Sym "}") then List.rev acc
        else if peek p = Lid "_" then (ignore (next p); ignore (accept p (Sym ";")); expect p (Sym "}") "`}`"; List.rev acc)
        else
          let at = start p in
          let n = long_field p in
          let v = if accept p (Sym "=") then Some (pattern p) else None in
          if not (accept p (Sym ";")) then (expect p (Sym "}") "`;` or `}`"; List.rev ((n, at, v) :: acc)) else fields ((n, at, v) :: acc)
      in
      let l = fields [] in
      pnode s p (P_record l)
  | t -> mistake s "Expected a pattern, found %s" (name_of t)

and pat_list p close =
  let rec go acc =
    if accept p close then List.rev acc
    else
      let a = pattern p in
      if accept p (Sym ";") then go (a :: acc) else (expect p close "`;` or the end of the list"; List.rev (a :: acc))
  in
  go []

(* ---- expressions ---- *)

(** How tightly an operator binds, and whether it groups to the right *)
let binary = function
  | Kw ("lsl" | "lsr" | "asr") -> Some (9, true)
  | Kw ("mod" | "land" | "lor" | "lxor") -> Some (8, false)
  | Sym ":=" -> Some (1, true)
  | Sym "::" -> Some (6, true)
  | Sym ("&&" | "&") -> Some (3, true)
  | Sym "||" -> Some (2, true)
  | Sym ("->" | "|" | "." | ".." | "!" | ":" | ":>" | "<-" | "?" | "~" | "(" | ")" | "[" | "]" | "{" | "}" | ";" | ";;" | "," | "`" | "[|" | "|]") -> None
  | Sym s when s.[0] = '!' && s <> "!=" -> None
  | Sym s -> (
      match s.[0] with
      | '*' when String.length s > 1 && s.[1] = '*' -> Some (9, true)
      | '*' | '/' | '%' -> Some (8, false)
      | '+' | '-' -> Some (7, false)
      | '@' | '^' -> Some (5, true)
      | '=' | '<' | '>' | '|' | '&' | '$' | '!' -> Some (4, false)
      | _ -> None)
  | _ -> None

let starts_atom p =
  match peek p with
  | Lid _ | Uid _ | Num _ | Text _ | Chr _ | Tag _ | Label _ | Qlabel _ -> true
  | Kw ("true" | "false" | "begin") -> true
  | Sym ("(" | "[" | "[|" | "{" | "!") -> true
  | Sym s -> s.[0] = '!' && s <> "!="
  | _ -> false

let rec seq p =
  let s = start p in
  let a = expr p in
  if peek p = Sym ";" then (
    ignore (next p);
    match peek p with
    | Sym (")" | "}" | "]" | "|]" | ";;" | "|") | Kw ("end" | "done" | "in" | "and" | "with" | "then" | "else") | Eof -> a
    | _ -> let b = seq p in node s p.ended (Seq (a, b)))
  else a

and expr p =
  let s = start p in
  let a = operators p 1 in
  let a =
    if peek p = Sym "," then (
      let rec go acc = if accept p (Sym ",") then go (operators p 1 :: acc) else List.rev acc in
      let l = go [ a ] in
      node s p.ended (Tuple l))
    else a
  in
  a

and operators p level =
  let s = start p in
  let rec loop a =
    let i = start p in
    let t = peek p in
    match t with
    | Sym "<-" when level <= 1 -> (
        ignore (next p);
        let b = operators p 1 in
        match (bare a).d with
        | Field (r, f) -> node s p.ended (Set_field (r, f, b))
        | _ -> mistake i "`<-` changes a field of a record. Elements of an array can't be changed here")
    | _ -> (
        match binary t with
        | Some (n, right) when n >= level ->
            ignore (next p);
            let b = operators p (if right then n else n + 1) in
            let name = match t with Kw k | Sym k -> k | _ -> "" in
            loop (node s p.ended (Infix (name, i, a, b)))
        | _ -> a)
  in
  loop (operand p)

and operand p =
  let s = start p in
  match peek p with
  | Kw "let" -> let_expr p
  | Kw "if" ->
      ignore (next p);
      let c = seq p in
      expect p (Kw "then") "`then`";
      let a = expr p in
      let b = if accept p (Kw "else") then Some (expr p) else None in
      node s p.ended (If (c, a, b))
  | Kw "match" ->
      ignore (next p);
      let e = seq p in
      expect p (Kw "with") "`with`";
      let cs = cases p in
      node s p.ended (Match (e, cs))
  | Kw "try" ->
      ignore (next p);
      let e = seq p in
      expect p (Kw "with") "`with`";
      let cs = cases p in
      node s p.ended (Try (e, cs))
  | Kw "function" -> ignore (next p); let cs = cases p in node s p.ended (Function cs)
  | Kw "fun" ->
      ignore (next p);
      let ps = params p (Sym "->") in
      if ps = [] then mistake s "`fun` needs a parameter";
      if accept p (Sym ":") then ignore (type_text p [ Sym "->" ]);
      expect p (Sym "->") "`->`";
      let b = seq p in
      node s p.ended (Fun (ps, b))
  | Kw "while" ->
      ignore (next p);
      let c = seq p in
      expect p (Kw "do") "`do`";
      let b = seq p in
      expect p (Kw "done") "`done`";
      node s p.ended (While (c, b))
  | Kw "for" -> (
      ignore (next p);
      match next p with
      | Lid x ->
          expect p (Sym "=") "`=`";
          let a = seq p in
          let up = match next p with Kw "to" -> true | Kw "downto" -> false | _ -> mistake s "Expected `to` or `downto`" in
          let b = seq p in
          expect p (Kw "do") "`do`";
          let c = seq p in
          expect p (Kw "done") "`done`";
          node s p.ended (For (x, a, b, up, c))
      | _ -> mistake s "Expected a name after `for`")
  | Kw "assert" -> ignore (next p); let a = atom p in node s p.ended (Assert a)
  | Kw "lazy" -> ignore (next p); let a = atom p in node s p.ended (Lazy a)
  | Sym (("-" | "-." | "+" | "+.") as o) -> (
      ignore (next p);
      let a = operators p 10 in
      match (o, a.d) with
      | "-", Const (Int i) -> node s p.ended (Const (Int ("-" ^ i)))
      | ("-" | "-."), Const (Float i) -> node s p.ended (Const (Float ("-" ^ i)))
      | _ -> node s p.ended (Prefix ("~" ^ o, a)))
  | _ -> application p

and let_expr p =
  let s = start p in
  ignore (next p);
  match peek p with
  | Kw "open" -> (
      ignore (next p);
      ignore (accept p (Sym "!"));
      match next p with
      | Uid m ->
          let path = more_path p [ m ] in
          expect p (Kw "in") "`in`";
          let b = seq p in
          node s p.ended (Open (path, b))
      | _ -> mistake s "Expected a module's name after `let open`")
  | Kw (("module" | "exception") as k) -> mistake s "`let %s` can't be used in a component: define it above" k
  | Sym o when o <> "(" && o <> "{" && o <> "[" && o <> "[|" -> mistake s "`let%s` can't be used in a component: call the function by its name" o
  | _ ->
      let r = accept p (Kw "rec") in
      let bs = bindings p in
      expect p (Kw "in") "`in` after this `let`";
      let b = seq p in
      node s p.ended (Let (r, bs, b))

and bindings p =
  let b = binding p in
  if accept p (Kw "and") then b :: bindings p else [ b ]

and binding p =
  let s = start p in
  let is_fn =
    match peek p with
    | Lid _ -> (
        let i = start p in
        let _, e = token p.src i in
        match fst (token p.src (skip p.src e)) with Sym ("=" | ":" | "," | "::") | Kw "as" -> false | _ -> true)
    | _ -> false
  in
  let pat = if is_fn then pat_atom p else pattern p in
  let ps = if is_fn then params p (Sym "=") else [] in
  let ty = if accept p (Sym ":") then Some (type_text p [ Sym "=" ]) else None in
  expect p (Sym "=") "`=`";
  let e = seq p in
  { bpat = pat; bparams = ps; btype = ty; bexpr = e; bs = s; be = p.ended }

and params p stop =
  if peek p = stop || peek p = Sym ":" then [] else let a = param p in a :: params p stop

and param p =
  let s = start p in
  let make plabel ppat default ptype = { plabel; ppat; default; ptype; ps = s; pe = p.ended } in
  let var x = pnode s p (P_var x) in
  let typed stop close =
    if accept p (Sym ":") then Some (type_text p (if close then [ Sym ")" ] else stop)) else None
  in
  match peek p with
  | Label (x, false) -> ignore (next p); make (Lab x) (var x) None None
  | Label (x, true) -> ignore (next p); let q = pat_atom p in make (Lab x) q None None
  | Qlabel (x, false) -> ignore (next p); make (Opt x) (var x) None None
  | Qlabel (x, true) ->
      ignore (next p);
      if accept p (Sym "(") then (
        let q = pattern p in
        let ty = typed [ Sym "=" ] false in
        let d = if accept p (Sym "=") then Some (seq p) else None in
        expect p (Sym ")") "`)`";
        make (Opt x) q d ty)
      else let q = pat_atom p in make (Opt x) q None None
  | Sym (("~" | "?") as o) -> (
      ignore (next p);
      expect p (Sym "(") "`(`";
      match next p with
      | Lid x ->
          let v = { p = P_var x; pats = p.ended - String.length x; pate = p.ended } in
          let ty = typed [ Sym "="; Sym ")" ] false in
          let d = if o = "?" && accept p (Sym "=") then Some (seq p) else None in
          expect p (Sym ")") "`)`";
          make (if o = "~" then Lab x else Opt x) v d ty
      | _ -> mistake s "Expected a name")
  | _ ->
      let q = pat_atom p in
      let ty = match q.p with P_typed (_, t) -> Some t | _ -> None in
      make Plain q None ty

and cases p =
  ignore (accept p (Sym "|"));
  let rec go acc =
    let pat = pattern p in
    let guard = if accept p (Kw "when") then Some (seq p) else None in
    expect p (Sym "->") "`->`";
    let body = seq p in
    let acc = { cpat = pat; guard; body } :: acc in
    if accept p (Sym "|") then go acc else List.rev acc
  in
  go []

and application p =
  let s = start p in
  let f = atom p in
  match f.d with
  | (Construct (c, None) : desc) when starts_atom p ->
      let a = atom p in
      node s p.ended (Construct (c, Some a))
  | Poly (c, None) when starts_atom p -> let a = atom p in node s p.ended (Poly (c, Some a))
  | _ ->
      let rec args acc =
        if not (starts_atom p) then List.rev acc
        else
          let i = start p in
          match peek p with
          | Label (x, colon) | Qlabel (x, colon) ->
              let l = match next p with Label _ -> Lab x | _ -> Opt x in
              let a = if colon then atom p else node (i + 1) p.ended (Ident [ x ]) in
              args ((l, i, a) :: acc)
          | _ -> let a = atom p in args ((Plain, i, a) :: acc)
      in
      let l = args [] in
      if l = [] then f else node s p.ended (Apply (f, l))

and atom p =
  let s = start p in
  let a = simple p in
  let rec post a =
    if at p.src (start p) "." && not (at p.src (start p) "..") then (
      ignore (next p);
      match peek p with
      | Sym "(" ->
          ignore (next p);
          let i = seq p in
          expect p (Sym ")") "`)`";
          post (node s p.ended (Index (a, i)))
      | Sym "[" ->
          ignore (next p);
          let i = seq p in
          expect p (Sym "]") "`]`";
          post (node s p.ended (Str_index (a, i)))
      | _ -> let f = long_field p in post (node s p.ended (Field (a, f))))
    else a
  in
  post a

and simple p =
  let s = start p in
  (* markup *)
  if at p.src s "<" && s + 1 < String.length p.src && (let c = p.src.[s + 1] in is_lower c || is_cap c || c = '>') then (
    let j, e = element p.src s in
    p.pos <- e;
    p.ended <- e;
    j)
  else
    match next p with
    | Lid x -> node s p.ended (Ident [ x ])
    | Num c -> node s p.ended (Const c)
    | Text t -> node s p.ended (Const (Str t))
    | Chr c -> node s p.ended (Const (Char c))
    | Tag t -> node s p.ended (Poly (t, None))
    | Kw (("true" | "false") as b) -> node s p.ended (Construct ([ b ], None))
    | Kw "begin" ->
        if accept p (Kw "end") then node s p.ended (Const Unit)
        else
          let a = seq p in
          expect p (Kw "end") "`end`";
          node s p.ended (Paren a)
    | Uid m -> (
        let path = more_path p [ m ] in
        if at p.src p.pos "." then (
          let i = p.pos in
          ignore (next p);
          match peek p with
          | Lid x -> ignore (next p); node s p.ended (Ident (path @ [ x ]))
          | Sym ("(" | "[" | "{" | "[|") -> let a = simple p in node s p.ended (Open (path, a))
          | t -> mistake i "Expected a name after `%s.`, found %s" (String.concat "." path) (name_of t))
        else node s p.ended (Construct (path, None)))
    | Sym "!" -> let a = atom_tight p in node s p.ended (Prefix ("!", a))
    | Sym o when o.[0] = '!' && o <> "!=" -> let a = atom_tight p in node s p.ended (Prefix (o, a))
    | Sym "(" -> (
        if accept p (Sym ")") then node s p.ended (Const Unit)
        else
          let i = start p in
          match (peek p, binary (peek p)) with
          | t, Some _ when (let _, e = token p.src i in fst (token p.src (skip p.src e)) = Sym ")") ->
              ignore (next p);
              ignore (next p);
              node s p.ended (Op (match t with Sym o | Kw o -> o | _ -> ""))
          | _ -> (
              let a = seq p in
              match peek p with
              | Sym ":" ->
                  ignore (next p);
                  let ty = type_text p [ Sym ")"; Sym ":>" ] in
                  expect p (Sym ")") "`)`";
                  node s p.ended (Typed (a, ty))
              | Sym ")" -> ignore (next p); node s p.ended (Paren a)
              | t -> mistake (start p) "Expected `)`, found %s" (name_of t)))
    | Sym "[" -> let l = items p (Sym "]") in node s p.ended (List l)
    | Sym "[|" -> let l = items p (Sym "|]") in node s p.ended (Array l)
    | Sym "{" ->
        let field () =
          let i = start p in
          let f = long_field p in
          (* the value of a field ends at `;`, but `fun` and `match` in it take all they can, as OCaml has it *)
          let v = if accept p (Sym "=") then Some (expr p) else None in
          (f, i, v)
        in
        let rec fields acc =
          if accept p (Sym "}") then List.rev acc
          else
            let f = field () in
            if accept p (Sym ";") then fields (f :: acc) else (expect p (Sym "}") "`;` or `}` in this record"; List.rev (f :: acc))
        in
        let save = p.pos in
        let is_with =
          match next p with
          | Lid _ -> ( match peek p with Sym ("=" | ";" | "}") -> false | _ -> true)
          | Uid _ -> ( match (p.pos <- save; long_field p) with _ -> ( match peek p with Sym ("=" | ";" | "}") -> false | _ -> true) | exception Mistake _ -> true)
          | _ -> true
        in
        p.pos <- save;
        if is_with then (
          let b = application p in
          expect p (Kw "with") "`with`, or `name = value`: a record is { name = \"Ann\"; age = 7 }";
          let fs = fields [] in
          node s p.ended (Record (Some b, fs)))
        else let fs = fields [] in node s p.ended (Record (None, fs))
    | Kw (("new" | "object" | "module" | "class") as k) -> mistake s "`%s` can't be used in a component" k
    | t -> mistake s "Expected a value, found %s" (name_of t)

(** What `!` takes: a name or something in brackets, without the fields after it: !a.b is (!a).b *)
and atom_tight p = simple p

and items p close =
  let rec go acc =
    if accept p close then List.rev acc
    else
      let a = expr p in
      if accept p (Sym ";") then go (a :: acc) else (expect p close "`;` or the end of the list"; List.rev (a :: acc))
  in
  go []

(* ---- markup ---- *)

and element src s : expr * int =
  let n = String.length src in
  let is_tag c = is_id c && c <> '\'' || c = '-' || c = ':' || c = '.' in
  let rec name i = if i < n && is_tag src.[i] then name (i + 1) else i in
  let blank i = skip ~attrs:false src i in
  if at src s "<>" then
    let kids, e = children src (s + 2) s None in
    (node s e (Jsx { tag = []; tags = s + 1; attrs = []; kids }), e)
  else
    let ne = name (s + 1) in
    let tag = String.sub src (s + 1) (ne - s - 1) in
    let path = if is_cap tag.[0] then String.split_on_char '.' tag else [ tag ] in
    if List.mem "" path then mistake s "<%s> isn't a name" tag;
    let rec attributes i acc =
      let i = blank i in
      if i >= n then mistake s "<%s> has no end: `>` is missing" tag
      else if src.[i] = '>' || at src i "/>" then (List.rev acc, i)
      else
        let e = name i in
        if e = i then mistake i "%C has no place in <%s>. Attributes are name=\"text\" or name={value}" src.[i] tag
        else
          let a = String.sub src i (e - i) in
          if List.exists (fun (x : attr) -> x.name = a) acc then mistake i "<%s> has `%s` twice" tag a;
          let v = blank e in
          if v < n && src.[v] = '=' then (
            let v = blank (v + 1) in
            if v < n && (src.[v] = '"' || src.[v] = '\'') then
              match String.index_from_opt src (v + 1) src.[v] with
              | Some q -> attributes (q + 1) ({ name = a; at = i; value = A_str (Entities.decode (String.sub src (v + 1) (q - v - 1))) } :: acc)
              | None -> mistake v "This text has no end"
            else if v < n && src.[v] = '{' then
              let x, e = braces src v in
              match x with
              | Some x -> attributes e ({ name = a; at = i; value = A_expr x } :: acc)
              | None -> mistake v "`%s={}` needs a value" a
            else mistake i "`%s=` needs \"text\" or {a value}" a)
          else attributes e ({ name = a; at = i; value = A_true } :: acc)
    in
    let attrs, i = attributes ne [] in
    let element kids e = (node s e (Jsx { tag = path; tags = s + 1; attrs; kids }), e) in
    if src.[i] = '/' then element [] (i + 2)
    else if List.mem tag Entities.void then element [] (i + 1)
    else
      let kids, e = children src (i + 1) s (Some tag) in
      element kids e

(** {value}, or {} and {( * a comment * )} for nothing *)
and braces src i =
  let p = make src (i + 1) in
  if at src (start p) "}" then (None, start p + 1)
  else
    let e = seq p in
    let c = start p in
    if at src c "}" then (Some e, c + 1) else mistake c "Expected `}`, found %s" (name_of (peek p))

(** The children up to the closing tag. tag is None in a fragment *)
and children src from opened tag =
  let n = String.length src in
  let shown = match tag with Some t -> t | None -> "" in
  let text a b acc =
    let t = Entities.clean (String.sub src a (b - a)) in
    if t = "" then acc else K_text (Entities.decode t) :: acc
  in
  let rec go i from acc =
    if i >= n then mistake opened "<%s> is never closed" shown
    else if at src i "</" then (
      let acc = text from i acc in
      let is_tag c = (is_id c && c <> '\'') || c = '-' || c = ':' || c = '.' in
      let rec name j = if j < n && is_tag src.[j] then name (j + 1) else j in
      let e = name (i + 2) in
      let closing = String.sub src (i + 2) (e - i - 2) in
      let e = skip ~attrs:false src e in
      if closing <> shown then mistake i "</%s> closes <%s>" closing shown;
      if not (at src e ">") then mistake i "`>` is missing";
      (List.rev acc, e + 1))
    else if at src i "<!--" then
      let acc = text from i acc in
      match find src i "-->" with Some q -> go (q + 3) (q + 3) acc | None -> mistake i "This comment has no end"
    else if src.[i] = '<' && i + 1 < n && (is_lower src.[i + 1] || is_cap src.[i + 1] || src.[i + 1] = '>') then
      let acc = text from i acc in
      let x, e = element src i in
      go e e (K_expr x :: acc)
    else if src.[i] = '{' then
      let acc = text from i acc in
      let x, e = braces src i in
      go e e (match x with Some x -> K_expr x :: acc | None -> acc)
    else if src.[i] = '}' then mistake i "A `}` without its `{`. As text it is {\"}\"}"
    else go (i + 1) from acc
  in
  go from from []
