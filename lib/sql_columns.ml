(** Which columns the placeholders of a statement belong to: those a value is stored in or compared with. The profiler
    hides the values of sensitive ones. It reads the statement's words, not its grammar: a value belongs to every column
    of its expression, on both sides of the = (COALESCE(token, '') = ?), and to all those of a comparison of several
    ((token, id) = (?, ?)). Where it can't tell it says so ([unknown]), and the value is treated as one that could be a
    secret. The same reading as lyn-php's src/Dev/SqlPlaceholders.php, with SQLite's texts, names and numbers. *)

(** Stands for a column whose name the statement doesn't tell, as in INSERT INTO users VALUES (?, ?) *)
let unknown = "?"

(** Longer statements aren't read: a request must not wait for its profile *)
let longest = 200_000

(** Nor are those with more brackets in one another *)
let deepest = 500

(** Nor those whose names stand for so many others, by way of others again, that putting them together takes more steps
    (the longest ordinary ones take fewer than 20,000) *)
let most_work = 250_000

(** An expression with more columns than this has [unknown] for the rest, and one that is a secret's if there is any: a
    number is hidden only by the name of its column *)
let most = 50

(** A longer name isn't one *)
let longest_name = 512

(** A longer text isn't looked at for the name of a secret *)
let longest_text = 200

exception Too_much

type token = Text of bool (* whether it names a secret, as '$.token' does *) * string | Quoted of string | Word of string | Mark of int (* the number of its value *) | Sign of string

(* ---- the words ---- *)

(** The statement's tokens and the highest number of a value; None when it doesn't end where it should. SQLite counts: ?
    is one more than the highest number before it, ?2 is the second, and a name has the number of its first place. *)
let tokens s =
  let n = String.length s in
  let out = ref [] and highest = ref 0 and names = Hashtbl.create 8 in
  let digit c = c >= '0' && c <= '9' in
  let letter c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_' || c >= '\128' in
  let inner c = letter c || digit c || c = '$' in
  let rec skip f i = if i < n && f s.[i] then skip f (i + 1) else i in
  let add t = out := t :: !out in
  let name t = if String.length t > longest_name then unknown else t in
  (* where a name in brackets ends at the latest: at the next of these signs. It is looked for once for all the [ before
     it, so that a statement full of them is still read in one go *)
  let stop = ref 0 in
  let rec next_stop e = if e < n && not (String.contains "]?:'," s.[e]) then next_stop (e + 1) else e in
  (* what is between the quote at i and the next one that isn't doubled, and what comes after that *)
  let quoted q i =
    let b = Buffer.create 16 in
    let rec go i =
      match String.index_from_opt s i q with
      | None -> None
      | Some e when e + 1 < n && s.[e + 1] = q -> Buffer.add_string b (String.sub s i (e + 1 - i)); go (e + 2)
      | Some e -> Buffer.add_string b (String.sub s i (e - i)); Some (Buffer.contents b, e + 1)
    in
    go (i + 1)
  in
  let rec go i =
    if i >= n then Some (Array.of_list (List.rev !out), !highest)
    else
      let next = if i + 1 < n then s.[i + 1] else ' ' in
      match s.[i] with
      | ' ' | '\t' .. '\r' -> go (i + 1)
      | '-' when next = '-' -> (match String.index_from_opt s i '\n' with Some e -> go e | None -> go n)
      | '/' when next = '*' -> (match Http.find s "*/" (i + 2) with Some e -> go (e + 2) | None -> go n)
      | '\'' -> (match quoted '\'' i with Some (t, e) -> add (if String.length t <= longest_text && Mask.sensitive t then Text (true, t) else Text (false, "")); go e | None -> None)
      | ('"' | '`') as q -> (match quoted q i with Some (t, e) -> add (Quoted (name t)); go e | None -> None)
      | '[' -> (
          (* a name in brackets, or a list as other databases have it *)
          if !stop <= i then stop := next_stop (i + 1);
          let e = !stop in
          let length = e - i - 1 in
          if e < n && s.[e] = ']' && length > 0 && length <= longest_name then (add (Quoted (String.sub s (i + 1) length)); go (e + 1)) else (add (Sign "["); go (i + 1)))
      | '?' ->
          let e = skip digit (i + 1) in
          let number = if e = i + 1 then !highest + 1 else match int_of_string_opt (String.sub s (i + 1) (e - i - 1)) with Some k when k > 0 && k <= longest -> k | _ -> raise Too_much in
          highest := max !highest number;
          add (Mark number);
          go e
      | ':' when next = ':' -> add (Sign "::"); go (i + 2)
      | (':' | '@' | '$') when inner next ->
          let e = skip inner (i + 1) in
          let key = String.sub s i (e - i) in
          let number = match Hashtbl.find_opt names key with Some k -> k | None -> incr highest; Hashtbl.replace names key !highest; !highest in
          add (Mark number);
          go e
      | c when letter c -> let e = skip inner i in add (Word (name (String.sub s i (e - i)))); go e
      | c when digit c -> let e = skip (fun c -> inner c || c = '.') i in add (Sign "0"); go e
      | c -> add (Sign (String.make 1 c)); go (i + 1)
  in
  go 0

(** What a word does. Those with a value begin another expression: [Any] anywhere; [In_query] only as a part of a query,
    not in EXTRACT(YEAR FROM token); [Tables] as that, and what follows is where the rows come from. [Plain] ones are no
    columns either. *)
type does = Any | In_query | Tables | Plain

let words : (string, does) Hashtbl.t =
  let h = Hashtbl.create 128 in
  let all d l = List.iter (fun w -> Hashtbl.replace h w d) (String.split_on_char ' ' l) in
  all Any "AND OR WHERE ON HAVING SELECT LIMIT OFFSET FETCH ORDER GROUP PARTITION RETURNING UNION INTERSECT EXCEPT MINUS UPDATE DELETE VALUES WHEN THEN ELSE";
  all In_query "SET WINDOW";
  all Tables "FROM JOIN USING WITH";
  all Plain "LIKE ILIKE IN BETWEEN IS REGEXP RLIKE GLOB MATCH SIMILAR NOT NULL ALL ANY SOME DISTINCT AS TO BINARY TRUE FALSE DEFAULT ESCAPE COLLATE BY FOR ASC DESC ARRAY ROW RECURSIVE END ISNULL NOTNULL";
  h

(** The words between INSERT and the table *)
let before_table = [ "OR"; "REPLACE"; "IGNORE"; "ROLLBACK"; "ABORT"; "FAIL"; "LOW_PRIORITY"; "HIGH_PRIORITY"; "DELAYED"; "INTO" ]

(* ---- the brackets and expressions ---- *)

(** Names, each with the bracket it is from (0: none, it is the expression's own; -1: several) *)
type names = (string * int) list

(** The columns of a row's values; those of VALUES that are told after the rows have a place in [later] *)
type columns = Nothing | Columns of string array | Later of int

type expression = { its : names; inside : int; bracket : int; all : bool (* it takes over all from around it, or only what other brackets gave *) }

(** An open bracket, the statement itself first, and the expression that is read in it now *)
type frame = {
  is : string; number : int;
  mutable inside_of : int; (* the expression it is a part of, -1 for none *)
  mutable source : string; (* when it is one of a query's tables: the word before them *)
  mutable query : bool; mutable given : names; (* the columns whose values it stands for *)
  mutable into : string array option; (* the columns that the SELECT in it is stored in *)
  mutable list : columns; mutable item : int;
  mutable kept : (names * int list * int) option option; (* CASE a WHEN: None for CASE WHEN; what the WHENs are compared with, once it is read *)
  mutable names : names; mutable places : int list; mutable at : int; mutable between : bool;
  mutable gives : bool; mutable tables : string; mutable fresh : bool (* a SELECT can follow *);
}

let add sensitive (l : names) name bracket : names =
  let name = if List.mem_assoc name l || List.length l < most || (List.length l <= most + 1 && sensitive name) then name else unknown in
  match List.assoc_opt name l with
  | None -> l @ [ (name, bracket) ]
  | Some b when b = bracket -> l
  | Some _ -> List.map (fun (n, b) -> if n = name then (n, -1) else (n, b)) l

module Names = Set.Make (String)

(** Names without doubles, and whether one is a secret's. Expressions share them: thousands can stand between the same
    names. *)
type group = { named : string list; count : int; known : Names.t; secret : bool }

let nobody = { named = []; count = 0; known = Names.empty; secret = false }

let put sensitive g name =
  if Names.mem name g.known then g
  else
    let secret = (not g.secret) && sensitive name in
    let name = if g.count < most || secret then name else unknown in
    if Names.mem name g.known then g else { named = name :: g.named; count = g.count + 1; known = Names.add name g.known; secret = g.secret || secret }

(** Whether names of others change nothing in it any more *)
let full g others = g.count >= most && Names.mem unknown g.known && (g.secret || not others.secret)

(** Those of both: the fewer are put to the others *)
let join put a b =
  let a, b = if a.count < b.count then (b, a) else (a, b) in
  if full a b then a else List.fold_left put a b.named

(** The columns of each value of the statement, by its number; None when that can't be told *)
let read sql =
  match if String.length sql > longest then None else tokens sql with
  | None -> None
  | Some (toks, highest) ->
      let sensitive = Mask.sensitives () and work = ref 0 in
      let add = add sensitive and put g name = incr work; if !work > most_work then raise Too_much; put sensitive g name in
      let join = join put in
      let count = Array.length toks in
      let expressions = ref (Array.make 64 { its = []; inside = -1; bracket = 0; all = true }) and used = ref 0 in
      let reserve () = (* a place for an expression that is told later *)
        if !used = Array.length !expressions then expressions := Array.append !expressions !expressions;
        incr used;
        !used - 1
      in
      let alike : (string, int) Hashtbl.t = Hashtbl.create 64 in
      let places = Array.make count (-1) in (* the expression each placeholder is in *)
      (* something is where it can't be: a bracket or CASE that ends without a beginning or the other way round, or a
         query's word in a CASE. The statement is wrong, or was misread. *)
      let broken = ref false in
      let aliases : (string, group) Hashtbl.t = Hashtbl.create 4 in (* the columns another name stands for: SELECT token AS t *)
      let open_ : frame list ref = ref [] and depth = ref 0 and brackets = ref 0 in
      let later : (int, string array) Hashtbl.t = Hashtbl.create 4 in
      (* the names of an expression as a group: the same one as long as they are the same (a AS b AS c AS d …) *)
      let last = ref ([], nobody) in
      let group (l : names) = if fst !last != l then last := (l, List.fold_left (fun g (n, _) -> put g n) nobody l); snd !last in
      let top () = List.hd !open_ in
      let is i text = i >= 0 && i < count && match toks.(i) with Word w -> String.uppercase_ascii w = text | Sign s -> s = text | Text _ | Quoted _ | Mark _ -> false in
      let push is_ (list : columns) =
        if !depth > deepest then raise Too_much;
        let inside_of, source, into =
          match !open_ with
          | [] -> (-1, "", None)
          | t :: _ ->
              if t.at < 0 then t.at <- reserve ();
              (t.at, (if t.tables <> "" then t.tables else if t.query && list = Nothing then "" else t.source), if is_ = "(" && t.fresh then t.into else None)
        in
        incr brackets; incr depth;
        open_ :=
          { is = is_; number = !brackets; inside_of; source; query = is_ = "" || list <> Nothing; given = []; into; list; item = 0; kept = None; names = []; places = []; at = -1; between = false;
            gives = is_ = "(" || is_ = "["; tables = ""; fresh = is_ = "(" } :: !open_
      in
      let end_of_expression () =
        let t = top () in
        if t.gives then List.iter (fun (n, _) -> t.given <- add t.given n 0) t.names;
        if t.places <> [] || t.at >= 0 then (
          (* A value of a query that is one of the tables of another: where that puts it isn't followed. MERGE's USING
             calls its values what the table does *)
          let value = t.source <> "" && t.query && (t.list <> Nothing || t.gives) in
          let first name = if List.mem_assoc name t.names then t.names else (name, 0) :: t.names in
          let its = if value && (t.source <> "USING" || (t.names = [] && t.list = Nothing)) then first unknown else t.names in
          (* FROM unnest(?, ?) AS new (id, t) *)
          let its = if t.tables <> "" && t.at >= 0 then List.remove_assoc unknown its @ [ (unknown, 0) ] else its in
          let its =
            match t.list with
            | Nothing -> its
            | Later k -> (Printf.sprintf "\000%d %d" k t.item, 0) :: its
            | Columns c -> let name = if t.item < Array.length c then c.(t.item) else unknown in if List.mem_assoc name its then its else (name, 0) :: its
          in
          let inside = if t.source <> "" && t.query && not value then -1 else t.inside_of in
          let e = { its; inside; bracket = (if t.given = [] && t.is <> "CASE" then 0 else t.number); all = not value } in
          if t.at >= 0 then !expressions.(t.at) <- e
          else (
            let key = Printf.sprintf "%d %d %b\000%s" inside e.bracket e.all (String.concat "\000" (List.map fst its)) in
            t.at <- (match Hashtbl.find_opt alike key with Some at -> at | None -> let at = reserve () in !expressions.(at) <- e; Hashtbl.replace alike key at; at));
          List.iter (fun p -> places.(p) <- t.at) t.places);
        t.names <- []; t.places <- []; t.at <- -1; t.between <- false; t.fresh <- false
      in
      let pop () =
        if !depth > 1 then (
          end_of_expression ();
          let closed = top () in
          (match closed.kept with
           | Some (Some (names, places, at)) -> closed.names <- names; closed.places <- places; closed.at <- at; closed.gives <- false; end_of_expression ()
           | _ -> ());
          open_ := List.tl !open_;
          decr depth;
          let t = top () in
          List.iter (fun (n, _) -> t.names <- add t.names n closed.number) closed.given; (* LOWER(token) = ? *)
          t.fresh <- false)
      in
      (* what begins with one of a query's words *)
      let clause word =
        end_of_expression ();
        let t = top () in
        if t.is = "CASE" then broken := true;
        t.query <- t.query || List.mem word [ "SELECT"; "WITH"; "UPDATE"; "DELETE"; "VALUES" ];
        t.gives <- word = "SELECT" || word = "VALUES" || not t.query;
        t.list <- (match t.into with Some c when word = "SELECT" -> Columns c | _ -> Nothing);
        t.item <- 0;
        t.tables <- (if Hashtbl.find_opt words word = Some Tables then word else "");
        t.fresh <- List.mem word [ "UNION"; "INTERSECT"; "EXCEPT"; "MINUS" ]
      in
      (* CASE [a] WHEN … THEN … ELSE …: its value is one after THEN or ELSE, the others are only looked at *)
      let case word =
        let t = top () in
        (match t.kept with
         | None -> end_of_expression ()
         | Some (Some (names, places, at)) when word = "WHEN" -> end_of_expression (); t.names <- names; t.places <- places; t.at <- at; t.kept <- Some None
         | Some _ when word <> "WHEN" && not t.gives -> t.kept <- Some (Some (t.names, t.places, t.at)); t.names <- []; t.places <- []; t.at <- -1
         | Some _ when word <> "WHEN" -> end_of_expression ()
         | Some _ -> ());
        t.gives <- word <> "WHEN"
      in
      (* the names in the bracket at i, and what comes after it; None when it isn't a list of names *)
      let names_at i =
        if not (is i "(") then None
        else
          let rec go i item (acc : string list) =
            (* acc: the names so far, one for each item; "" while an item has none *)
            if i >= count || is i ")" then Some (Array.of_list (List.rev_map (fun n -> if n = "" then unknown else n) acc), i + 1)
            else
              match toks.(i) with
              | Word w | Quoted w -> (match acc with "" :: rest -> go (i + 1) item (w :: rest) | _ -> go (i + 1) item acc)
              | Sign "," -> go (i + 1) (item + 1) ("" :: acc)
              | _ -> None
          in
          go (i + 1) 0 [ "" ]
      in
      (* reads token i, and gives the last one that was read with it *)
      let rec token i =
        let t = top () in
        match toks.(i) with
        | Mark _ -> t.places <- i :: t.places; i
        | Quoted w -> column t i w; i
        | Word w -> word i w
        (* the key of a secret in JSON: data->>'token' = ?, json_set(data, '$.token', ?) *)
        | Text (secret, w) -> if secret then t.names <- add t.names w 0; i
        | Sign (("(" | "[") as s) -> push s Nothing; i
        | Sign ")" -> if !depth = 1 then broken := true; pop (); i
        | Sign "]" when t.is = "[" -> pop (); i
        | Sign "," when t.query -> end_of_expression (); t.item <- t.item + 1; i
        | Sign ";" -> if !depth > 1 then broken := true; clause ""; t.into <- None; i
        | Sign "*" when is (i - 1) "." || is (i - 1) "," || is (i - 1) "SELECT" || is (i - 1) "DISTINCT" || is (i - 1) "ALL" ->
            t.names <- add t.names unknown 0; (* (SELECT * FROM t) = ? *)
            if t.list <> Nothing then t.list <- Columns [||]; (* SELECT u.*, ?: how many columns come before it isn't known *)
            i
        | Sign _ -> i
      (* a name before a bracket is a function's, one before a dot a table's, one after :: a type's *)
      and column t i name =
        if not (is (i + 1) "(" || is (i + 1) "." || is (i - 1) "::") then (
          if t.query && t.tables = "" && t.names <> [] && is (i - 1) "AS" then (
            let key = String.uppercase_ascii name in
            Hashtbl.replace aliases key (join (group t.names) (Option.value ~default:nobody (Hashtbl.find_opt aliases key))));
          t.names <- add t.names name 0;
          t.fresh <- false)
        else if is (i + 1) "(" && sensitive name then t.names <- add t.names name 0 (* set_password(?, ?) *)
      and word i w =
        let t = top () in
        let up = String.uppercase_ascii w in
        let does = Hashtbl.find_opt words up in
        if up = "INSERT" || up = "REPLACE" then insert i
        else if up = "VALUES" && (is (i + 1) "(" || is (i + 1) "ROW") then values i
        else (
          (match does with
           | _ when up = "CASE" ->
               push "CASE" Nothing;
               (* CASE a WHEN …: what a is compared with is one expression with it *)
               (top ()).kept <- (if is (i + 1) "WHEN" then None else Some None)
           | _ when up = "END" && t.is = "CASE" -> pop ()
           | None ->
               if up = "TABLE" && is (i - 1) "(" then t.names <- add t.names unknown 0; (* (TABLE t) = ? *)
               column t i w
           | Some Plain -> if up = "BETWEEN" then t.between <- true
           | Some _ when up = "AND" && t.between -> t.between <- false (* BETWEEN ? AND ? *)
           | Some _ when t.is = "CASE" && (up = "WHEN" || up = "THEN" || up = "ELSE") -> case up
           | Some _ when up = "AND" || up = "OR" -> end_of_expression ()
           | Some d ->
               let begins = (d = Any || t.query) && (not ((up = "FROM" || up = "ON") && is (i - 1) "DISTINCT")) && (up <> "WITH" || (t.names = [] && t.places = [])) in
               if begins || (up = "WITH" && t.fresh) then clause up);
          i)
      (* INSERT [OR …] INTO table [AS alias] [(columns)], then VALUES (…), (…), or SELECT …, or SET column = … *)
      and insert at =
        let i = at + 1 in
        let list i = match names_at i with Some (c, next) -> (c, next) | None -> ([||], i) in
        if is i "(" then (
          (* either MERGE's INSERT (columns) VALUES (…), or the function INSERT(…) or REPLACE(…) *)
          let c, i = list i in
          if is i "VALUES" then rows (i + 1) (Columns c) else at)
        else (
          let rec skip i = if i < count && (match toks.(i) with Word w -> List.mem (String.uppercase_ascii w) before_table | _ -> false) then skip (i + 1) else i in
          let rec dots i = if is i "." then dots (i + 2) else i in
          let i = dots (skip i + 1) in
          let c, i = list (if is i "AS" then i + 2 else i) in
          let t = top () in
          t.query <- true;
          t.source <- ""; t.inside_of <- -1; (* (WITH x AS (INSERT …): the values are stored, whatever x is used for) *)
          let rec on i = if i < count && not (is i "VALUES" || is (i + 1) "(" || is i "SELECT" || is i "SET" || is i "WITH" || is i "(") then on (i + 1) else i in
          let i = on i in
          if is i "VALUES" || is i "VALUE" then rows (i + 1) (Columns c)
          else (
            clause "";
            t.fresh <- true;
            t.into <- Some c;
            i - 1))
      (* rows of values from token i on: the last token *)
      and rows i columns =
        clause "VALUES";
        let base = !depth in
        let rec row i =
          let i = if is i "ROW" then i + 1 else i in
          if not (is i "(") then i - 1
          else (
            push "VALUES" columns;
            let rec inside i = if i < count && not (is i ")" && !depth = base + 1) then inside (token i + 1) else i in
            let i = inside (i + 1) in
            if i >= count then broken := true;
            pop ();
            if is (i + 1) "," then row (i + 2) else i)
        in
        row i
      (* VALUES that aren't an INSERT's: (VALUES (?, ?)) AS source (id, token), and VALUES(column) *)
      and values i =
        if is (i + 3) ")" && (match toks.(i + 2) with Mark _ -> false | _ -> true) then i
        else
          match (top ()).into with
          | Some c -> rows (i + 1) (Columns c)
          | None -> (
              let number = Hashtbl.length later in
              Hashtbl.replace later number [||];
              let last = rows (i + 1) (Later number) in
              let at = last + 1 in
              match if is at ")" then names_at (at + if is (at + 1) "AS" then 3 else 2) else None with
              | Some (c, after) -> Hashtbl.replace later number c; pop (); after - 1
              | None -> last)
      in
      push "" Nothing;
      let rec all i = if i < count then all (token i + 1) in
      all 0;
      if !broken || !depth > 1 then None
      else (
      end_of_expression ();
      (* ---- what each expression has from those around it ---- *)
      let n = !used in
      let around = Array.make (max n 1) nobody and told = Array.make (max n 1) nobody in
      let memo : (int * int * bool, group) Hashtbl.t = Hashtbl.create 64 in
      let told_name s =
        if s <> "" && s.[0] = '\000' then
          match String.split_on_char ' ' (String.sub s 1 (String.length s - 1)) with
          | [ k; item ] -> let c = Hashtbl.find later (int_of_string k) and item = int_of_string item in if item < Array.length c then c.(item) else unknown
          | _ -> unknown
        else s
      in
      let columns_of name = if Hashtbl.length aliases = 0 then None else Hashtbl.find_opt aliases (String.uppercase_ascii name) in
      let meanings : (string, group) Hashtbl.t = Hashtbl.create 16 in
      (* a name and all that it stands for, by way of others too: SELECT token AS t, t AS u *)
      let meaning name =
        match Hashtbl.find_opt meanings name with
        | Some g -> g
        | None ->
            let next = Stdlib.Queue.create () in
            let add g name =
              match if Names.mem name g.known then Some g else Option.map (join g) (Hashtbl.find_opt meanings name) with
              | Some g -> g
              | None -> let more = put g name in if more != g then Stdlib.Queue.add name next; more
            in
            let rec go g = match Stdlib.Queue.take_opt next with None -> g | Some name -> go (match columns_of name with Some l when not (full g l) -> List.fold_left add g l.named | _ -> g) in
            let g = go (add nobody name) in
            Hashtbl.replace meanings name g;
            g
      in
      (* (one that is there already came with all that it stands for) *)
      let with_name g name = let name = told_name name in if Names.mem name g.known then g else if columns_of name = None then put g name else join g (meaning name) in
      for at = 0 to n - 1 do
        let e = !expressions.(at) in
        (* (what a bracket is in has a lower number, so it is known by now) *)
        (if e.inside >= 0 then
           let outer = !expressions.(e.inside).its in
           (* without what they have from its own bracket: in (a = ? OR token = ?) the first value isn't the token *)
           let bracket = if List.exists (fun (_, b) -> b = e.bracket) outer then e.bracket else 0 in
           let key = (e.inside, bracket, e.all) in
           around.(at) <-
             (match Hashtbl.find_opt memo key with
              | Some g -> g
              | None ->
                  let g = List.fold_left (fun g (name, from) -> if (bracket = 0 || from <> bracket) && (e.all || from <> 0) then with_name g name else g) around.(e.inside) outer in
                  Hashtbl.replace memo key g;
                  g));
        told.(at) <- List.fold_left (fun g (name, _) -> with_name g name) around.(at) e.its
      done;
      (* a value has the names of each expression it is in: its number may stand in thousands of places. One that isn't
         in the statement, or in no expression of it (INSERT INTO t (a) ? VALUES (1)), can be anything. *)
      let its = Array.make highest [] in
      Array.iteri (fun i t -> match t with Mark k -> its.(k - 1) <- places.(i) :: its.(k - 1) | _ -> ()) toks;
      let names at = if at < 0 then put nobody unknown else told.(at) in
      Some (Array.map (fun l -> match List.sort_uniq compare l with [] -> [ unknown ] | first :: others -> (List.fold_left (fun g at -> join g (names at)) (names first) others).named) its))

(** The columns of each of these values. A statement that has another number of them was misread, or is wrong, and then
    nothing is said about any of them. *)
let of_values sql values =
  match try read sql with Too_much -> None with
  | Some l when Array.length l = values -> l
  | _ -> Array.make values [ unknown ]
