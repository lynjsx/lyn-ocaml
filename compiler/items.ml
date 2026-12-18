(** A .lyno or .ml file as a row of top-level items. A `let` is read in full; types, modules and whatever this
    reader doesn't know stay as they were written, for ocamlc to judge. *)

open Ast
open Lexer

type annot = { name : string; at : int; stop : int; args : expr list }

type component = { cname : string; cparams : param list; cbody : expr }

type kind =
  | Open_ of string list
  | Lets of bool * binding list
  | Component of component
  | Other of string * string list * (int * string) option
      (* its keyword, the names of values it defines, and why a let couldn't be read *)

type item = { start : int; stop : int; annots : annot list; kind : kind }

(** OCaml's own attributes *)
let ocaml_attributes =
  [ "inline"; "inlined"; "specialise"; "specialised"; "unrolled"; "tailcall"; "tail_mod_cons"; "warning"; "warnerror";
    "deprecated"; "alert"; "unboxed"; "boxed"; "noalloc"; "local"; "immediate"; "immediate64"; "poll"; "ppwarning"; "doc"; "nontail" ]

let is_ocaml_attribute n =
  List.mem n ocaml_attributes || (String.length n > 6 && String.sub n 0 6 = "ocaml.")

(** Markup in text: a closing tag or a tag that closes itself *)
let has_markup src a b =
  let rec go i =
    if i >= b then false
    else if at src i "(*" && not (at src i "(*)") then go (comment src i)
    else if src.[i] = '"' then go (try snd (string src i) with Mistake _ -> i + 1)
    else if at src i "/>" || at src i "</" then true
    else go (i + 1)
  in
  go a

(** [@name args] at i *)
let annotation src i =
  let stop = attribute src i in
  let j = if at src i "[@@@" then i + 4 else if at src i "[@@" then i + 3 else i + 2 in
  let j = skip ~attrs:false src j in
  let rec name k = if k < stop && (is_id src.[k] || src.[k] = '.') then name (k + 1) else k in
  let e = name j in
  let n = String.sub src j (e - j) in
  let n = if String.length n > 4 && String.sub n 0 4 = "lyn." then String.sub n 4 (String.length n - 4) else n in
  let args =
    if is_ocaml_attribute n then []
    else
      let p = Parser.make (String.sub src 0 (stop - 1)) e in
      if Parser.peek p = Eof then []
      else
        let x = Parser.seq p in
        if Parser.peek p <> Eof then mistake (Parser.start p) "[@%s] can't be read from here on" n;
        match x.d with Tuple l -> l | _ -> [ x ]
  in
  { name = n; at = i; stop; args }

let item_keywords = [ "let"; "and"; "type"; "module"; "open"; "exception"; "external"; "include"; "class" ]

(** Whether an item starts at i, a first column *)
let starts_item src i =
  let c = if i < String.length src then src.[i] else ' ' in
  if is_lower c then List.mem (String.sub src i (ident_end src i - i)) item_keywords else at src i "[@"

(** The next place after i, at the start of a line, where an item starts *)
let next_item src i =
  let n = String.length src in
  let rec go i =
    if i >= n then n
    else if at src i "(*" && not (at src i "(*)") then go (comment src i)
    else if src.[i] = '"' then go (try snd (string src i) with Mistake _ -> i + 1)
    else if src.[i] = '\n' && starts_item src (i + 1) then i + 1
    else if at src i ";;" then i + 2
    else go (i + 1)
  in
  go i

(** The end of an item, without the blanks and comments after it *)
let trim_back src start stop =
  let rec go i = if i > start && is_space src.[i - 1] then go (i - 1) else i in
  go stop

let parse ?(markup = true) src : item list =
  let n = String.length src in
  let rec annots i acc =
    let i = skip ~attrs:false src i in
    if at src i "[@" then let a = annotation src i in annots a.stop (a :: acc) else (List.rev acc, i)
  in
  let rec go i acc =
    let start = skip ~attrs:false src i in
    if start >= n then List.rev acc
    else if at src start ";;" then go (start + 2) acc
    else
      let before, k = annots start [] in
      if k >= n then (
        match List.filter (fun a -> not (is_ocaml_attribute a.name)) before with
        | a :: _ -> mistake a.at "[@%s] has no function under it" a.name
        | [] -> List.rev acc)
      else
        match fst (token src k) with
        | Kw "let" ->
            let inner, j = annots (k + 3) [] in
            let item = lets start k (before @ inner) j in
            go item.stop (item :: acc)
        | Kw (("type" | "module" | "open" | "exception" | "external" | "include" | "class") as w) ->
            let stop = trim_back src k (next_item src (k + 1)) in
            let stop = and_parts k stop in
            let text = String.sub src k (stop - k) in
            let kind =
              if w = "open" then
                let p = Parser.make src (k + 4) in
                match (ignore (Parser.accept p (Sym "!")); Parser.next p) with
                | Uid m ->
                    let path = Parser.more_path p [ m ] in
                    if skip p.Parser.src p.Parser.ended >= stop then Open_ path else Other (w, [], None)
                | _ -> Other (w, [], None)
              else if w = "external" then
                Other (w, (match fst (token text (skip text 8)) with Lid x -> [ x ] | _ -> []), None)
              else Other (w, [], None)
            in
            (match before with
             | a :: _ when not (is_ocaml_attribute a.name) -> mistake a.at "[@%s] belongs above a function, not above `%s`" a.name w
             | _ -> ());
            go stop ({ start; stop; annots = []; kind } :: acc)
        | t -> mistake k "Expected `let`, `type`, `module` or `open`, found %s" (Parser.name_of t)
  (* type a = ... and b = ... on lines of their own *)
  and and_parts k stop =
    let j = skip src stop in
    if j < n && j > 0 && src.[j - 1] = '\n' && fst (token src j) = Kw "and" then
      and_parts k (trim_back src k (next_item src (j + 1)))
    else stop
  and lets start k annots j =
    let p = Parser.make src j in
    let finish kind =
      let stop = p.Parser.ended in
      (* [@@...] after the item, as OCaml writes them *)
      let rec after i acc =
        let j = skip ~attrs:false src i in
        if at src j "[@@" && not (at src j "[@@@") && not (j > 0 && src.[j - 1] = '\n') then
          let a = annotation src j in
          after a.stop (a :: acc)
        else (List.rev acc, i)
      in
      let more, stop = after stop [] in
      let j = skip src stop in
      if j < n && not (at src j ";;") && not (starts_item src j) then
        mistake j "Expected the next `let`, found %s" (Parser.name_of (fst (token src j)));
      { start; stop; annots = annots @ more; kind }
    in
    match Parser.peek p with
    | Uid c when (let q = Parser.make src j in ignore (Parser.next q); match Parser.peek q with Sym ("=" | "." | "," | "::") -> false | _ -> true) ->
        ignore (Parser.next p);
        let cparams = Parser.params p (Sym "=") in
        if Parser.accept p (Sym ":") then ignore (Parser.type_text p [ Sym "=" ]);
        Parser.expect p (Sym "=") "`=`";
        let cbody = Parser.seq p in
        finish (Component { cname = c; cparams; cbody })
    | Uid c when (let q = Parser.make src j in ignore (Parser.next q); Parser.peek q = Sym "=") ->
        mistake j "A component takes parameters, at least (): let %s () = ..." c
    | _ -> (
        match
          let r = Parser.accept p (Kw "rec") in
          let bs = Parser.bindings p in
          finish (Lets (r, bs))
        with
        | item -> item
        | exception Mistake (at_, m) ->
            let stop = trim_back src k (next_item src (k + 1)) in
            let stop = if stop <= k then n else and_parts k stop in
            if annots <> [] && List.exists (fun a -> not (is_ocaml_attribute a.name)) annots then raise (Mistake (at_, m));
            if markup && has_markup src k stop then raise (Mistake (at_, m));
            let name =
              let q = Parser.make src j in
              ignore (Parser.accept q (Kw "rec"));
              match Parser.next q with Lid x -> [ x ] | _ -> []
            in
            { start; stop; annots; kind = Other ("let", name, Some (at_, m)) })
  in
  go 0 []
