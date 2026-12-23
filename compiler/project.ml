(** The files of an app, what each one is called, and which needs which. *)

open Ast
open Know

type config = {
  root : string;
  json : Lyn.Json.t;
  roles : (string * string list) list;
  version : string;
}

type problem = { file : string; line : int; what : string }

type unit_ = {
  path : string;                        (* ui/pages/index.lyno *)
  segs : string list;                   (* Ui; Pages; Index *)
  mangled : string;                     (* Ui__Pages__Index *)
  src : string;
  lyno : bool;
  starts : int array;                   (* where each line starts *)
  mutable items : Items.item list;
  mutable opens : string list list;
  mutable names : (string, global) Hashtbl.t;
  mutable comps : (string * comp) list;
  mutable kfile : file option;
  mutable needs : unit_ list;
  mutable broken : bool;
  mutable signature : Types.signature option;
}

type t = { config : config; mutable units : unit_ list; by_path : (string list, unit_) Hashtbl.t; dirs : (string list, unit) Hashtbl.t; mutable problems : problem list }

let line_of starts pos =
  let rec go a b = if b - a <= 1 then a + 1 else let m = (a + b) / 2 in if starts.(m) <= pos then go m b else go a m in
  go 0 (Array.length starts)

let line_starts src =
  let l = ref [ 0 ] in
  String.iteri (fun i c -> if c = '\n' then l := (i + 1) :: !l) src;
  Array.of_list (List.rev !l)

let read_file p = let ic = open_in_bin p in Fun.protect ~finally:(fun () -> close_in ic) (fun () -> really_input_string ic (in_channel_length ic))

(** lyn.json's "cache" for the app in root (.lyn-cache when it names none), as a path from where lyno runs *)
let cache_dir root =
  let named = match read_file (Filename.concat root "lyn.json") with
    | s -> (match Lyn.Json.parse s with Ok j -> (match Lyn.Json.get j "cache" with Some (Str c) when String.trim c <> "" -> Some (String.trim c) | _ -> None) | Error _ -> None)
    | exception Sys_error _ -> None in
  let c = Option.value ~default:".lyn-cache" named in
  if Filename.is_relative c then Filename.concat root c else c

let problem t file line what =
  let p = { file; line; what } in
  if not (List.mem p t.problems) then t.problems <- p :: t.problems

let mistake_in t (u : unit_) pos what = problem t u.path (line_of u.starts pos) what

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

(** Runs f; a mistake is noted, and makes the unit one nothing else is built on *)
let guarded t u f =
  match f () with
  | x -> Some x
  | exception Mistake (pos, m) -> u.broken <- true; if m <> "" then mistake_in t u pos m; None

(* ---- names ---- *)

let stdlib =
  [ "Arg"; "Array"; "ArrayLabels"; "Atomic"; "Bigarray"; "Bool"; "Buffer"; "Bytes"; "BytesLabels"; "Callback"; "Char"; "Complex"; "Condition"; "Digest"; "Domain"; "Dynarray";
    "Dynlink"; "Effect"; "Either"; "Ephemeron"; "Event"; "Filename"; "Float"; "Format"; "Fun"; "Gc"; "Hashtbl"; "In_channel"; "Int"; "Int32"; "Int64"; "Iarray";
    "Lazy"; "Lexing"; "List"; "ListLabels"; "Map"; "Marshal"; "MoreLabels"; "Mutex"; "Nativeint"; "Obj"; "Oo"; "Option"; "Out_channel"; "Pair"; "Parsing"; "Pqueue"; "Printexc";
    "Printf"; "Queue"; "Random"; "Repr"; "Result"; "Scanf"; "Semaphore"; "Seq"; "Set"; "Stack"; "StdLabels"; "Stdlib"; "String"; "StringLabels"; "Str"; "Sys"; "Thread"; "Type"; "Uchar"; "Unit"; "Unix"; "UnixLabels"; "Weak" ]

let ours = [ "Lyn"; "Event"; "Browser"; "Page"; "Auth"; "Sql"; "Queue"; "Mail"; "Storage"; "Cache"; "Json"; "Request"; "Response"; "Validate"; "Live"; "Admin"; "Crypto"; "Config"; "Log"; "Main__"; "Call"; "Middleware"; "Mesh" ]

let module_name base = String.capitalize_ascii (String.map (fun c -> if c = '-' then '_' else c) base)

let skipped = [ "public"; "dist"; "data"; "database"; "storage"; "tests"; "test"; "node_modules"; "_build" ]

(** `buffers` are files as an editor has them, not saved yet *)
let load ?(buffers = []) root : t =
  let file = Filename.concat root "lyn.json" in
  let problems = ref [] in
  let bad line what = problems := { file = "lyn.json"; line; what } :: !problems in
  let settings =
    match read_file file with
    | s -> ( match Lyn.Json.parse s with Ok (Obj l) -> l | Ok _ -> bad 1 "It has to be an object: { ... }"; [] | Error e -> bad 1 ("This isn't JSON: " ^ e); [])
    | exception Sys_error _ -> bad 1 "There is no lyn.json here: run this in an app's folder, or make one with `lyno new my-app`"; []
  in
  let json = Lyn.Json.Obj settings in
  let known = [ "name"; "sources"; "pages"; "components"; "extension"; "public"; "cache"; "navigation"; "bootstrap"; "database"; "migrations"; "port";
      "version"; "lang"; "title"; "styles"; "scripts"; "icon"; "roles"; "login"; "head"; "host" ] in
  List.iter (fun (k, _) -> if not (List.mem k known) then bad 1 (Printf.sprintf "`%s` isn't a setting. There are %s" k (String.concat ", " known))) settings;
  (* each setting of the type it has *)
  List.iter
    (fun (k, (v : Lyn.Json.t)) ->
      match (k, v) with
      | ("name" | "pages" | "components" | "public" | "cache" | "bootstrap" | "database" | "migrations" | "version" | "lang" | "title" | "icon" | "login" | "head" | "host"), Str _ -> ()
      | ("name" | "pages" | "components" | "public" | "cache" | "bootstrap" | "database" | "migrations" | "version" | "lang" | "title" | "icon" | "login" | "head" | "host"), _ ->
          bad 1 (Printf.sprintf "`%s` is a text in quotes" k)
      | "port", Int p when p >= 0L && p < 65536L -> ()
      | "port", _ -> bad 1 "`port` is a number from 0 to 65535: \"port\": 8080"
      | "extension", Str e when List.mem e Lyn.Source_file.extensions -> ()
      | "extension", _ -> bad 1 "`extension` is \"lyno\" or \"lml\", without a dot"
      | "navigation", Str ("spa" | "mpa" | "ssr" | "full") -> ()
      | "navigation", _ -> bad 1 "`navigation` is \"spa\" or \"mpa\""
      | ("styles" | "scripts"), Arr l when List.for_all (function Lyn.Json.Str _ -> true | _ -> false) l -> ()
      | ("styles" | "scripts"), _ -> bad 1 (Printf.sprintf "`%s` is a list of addresses: [\"/app.css\"]" k)
      | "sources", (Arr _ | Obj _) -> ()
      | "sources", _ -> bad 1 "`sources` is a list of folders, or an object"
      | _ -> ())
    settings;
  let roles =
    match Lyn.Json.get json "roles" with
    | Some (Obj l) ->
        List.filter_map
          (fun (r, v) -> match v with
            | Lyn.Json.Arr ps when List.for_all (function Lyn.Json.Str _ -> true | _ -> false) ps -> Some (r, List.filter_map Lyn.Json.as_string ps)
            | _ -> bad 1 (Printf.sprintf "The role `%s` takes a list of permissions: [\"tasks.edit\"], or [\"*\"] for all" r); None)
          l
    | None -> []
    | Some _ -> bad 1 "`roles` is an object: { \"admin\": [\"*\"] }"; []
  in
  let t = { config = { root; json; roles; version = Lyn.Json.get_string ~default:"0" json "version" }; units = []; by_path = Hashtbl.create 32; dirs = Hashtbl.create 16; problems = !problems } in
  let rec walk dir segs =
    let names = try Sys.readdir (Filename.concat root dir) with Sys_error _ -> [||] in
    Array.sort compare names;
    Array.iter
      (fun n ->
        let rel = if dir = "" then n else dir ^ "/" ^ n in
        let full = Filename.concat root rel in
        if n.[0] = '.' || n.[0] = '_' then ()
        else if (try Sys.is_directory full with Sys_error _ -> false) then (
          if not (dir = "" && List.mem n skipped) then walk rel (segs @ [ module_name n ]))
        else
          let ext = Filename.extension n in
          if ext = ".ml" || Lyn.Source_file.is n then (
            let base = Filename.chop_extension n in
            let m = module_name base in
            let segs = segs @ [ m ] in
            let src = match List.assoc_opt rel buffers with Some s -> s | None -> read_file full in
            if base = "" || not (String.for_all (fun c -> Lexer.is_id c && c <> '\'') m) || Lexer.is_digit m.[0] then problem t rel 1 "A file's name becomes a module's: letters, digits and _, and a letter first"
            else if Lexer.find m 0 "__" <> None then problem t rel 1 "A file's name can't have two underscores in a row"
            else if List.length segs = 1 && (List.mem m stdlib || List.mem m ours) then
              problem t rel 1 (Printf.sprintf "The name %s is taken by %s: give the file another one" m (if List.mem m ours then "Lyn" else "OCaml's library"))
            else if Hashtbl.mem t.by_path segs then
              problem t rel 1 (Printf.sprintf "%s is the module %s too: give one of them another name" (Hashtbl.find t.by_path segs).path (String.concat "." segs))
            else (
              let u =
                { path = rel; segs; mangled = String.concat "__" segs; src; lyno = Lyn.Source_file.is n; starts = line_starts src; items = []; opens = []; names = Hashtbl.create 16; comps = [];
                  kfile = None; needs = []; broken = false; signature = None }
              in
              Hashtbl.replace t.by_path segs u;
              t.units <- u :: t.units))
          else if ext = ".mli" then problem t rel 1 "An interface file isn't supported: leave it out")
      names
  in
  walk "" [];
  t.units <- List.rev t.units;
  let rec parents = function [] -> [] | l -> let p = List.rev (List.tl (List.rev l)) in if p = [] then [] else p :: parents p in
  List.iter (fun u -> List.iter (fun d -> Hashtbl.replace t.dirs d ()) (parents u.segs)) t.units;
  List.iter (fun u -> if Hashtbl.mem t.dirs u.segs then problem t u.path 1 (Printf.sprintf "There is a folder of the same name, and both would be the module %s" (String.concat "." u.segs))) t.units;
  t

let folder segs = List.rev (List.tl (List.rev segs))

(** The unit a module path means in u, and what of the path is left. Nearer folders come first. *)
let module_ t u path : (unit_ * string list) option =
  let path = List.concat_map (fun s -> if Lexer.find s 0 "__" = None then [ s ] else List.filter (( <> ) "") (Str_split.on "__" s)) path in
  let from base =
    let rec go at = function
      | [] -> None
      | m :: rest -> (
          let at = at @ [ m ] in
          match Hashtbl.find_opt t.by_path at with
          | Some x when x != u -> Some (x, rest)
          | _ -> if Hashtbl.mem t.dirs at then go at rest else None)
    in
    go base path
  in
  let rec up dir = match from dir with Some r -> Some r | None -> if dir = [] then None else up (folder dir) in
  match List.find_map (fun o -> match Hashtbl.mem t.dirs o with true -> from o | false -> None) u.opens with Some r -> Some r | None -> up (folder u.segs)

(** The app's value a name means in u *)
let value t u path : global option =
  match List.rev path with
  | [] -> None
  | [ x ] -> (
      match Hashtbl.find_opt u.names x with
      | Some g -> Some g
      | None -> List.find_map (fun o -> match module_ t u o with Some (m, []) -> Hashtbl.find_opt m.names x | _ -> None) (List.rev u.opens))
  | x :: m -> ( match module_ t u (List.rev m) with Some (g, []) -> Hashtbl.find_opt g.names x | _ -> None)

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

let near x l =
  match List.sort compare (List.map (fun y -> (distance (String.lowercase_ascii x) (String.lowercase_ascii y), y)) l) with
  | (d, y) :: _ when d <= max 1 (String.length x / 3) -> Printf.sprintf ". Did you mean %s?" y
  | _ -> ""

let component t u pos tag : comp =
  let name = last tag in
  let all = List.concat_map (fun v -> v.comps) t.units in
  match tag with
  | [ _ ] -> (
      match List.assoc_opt name u.comps with
      | Some c -> c
      | None -> (
          match List.concat_map (fun v -> List.filter_map (fun (n, c) -> if n = name && not c.page then Some c else None) v.comps) t.units with
          | [ c ] -> c
          | [] -> mistake pos "There is no component <%s>%s" name (near name (List.map fst all))
          | l -> mistake pos "There is more than one <%s>: write %s" name (String.concat " or " (List.map (fun (c : comp) -> "<" ^ c.cname ^ ">") l))))
  | _ -> (
      let m = folder tag in
      match module_ t u m with
      | Some (v, []) when List.mem_assoc name v.comps -> List.assoc name v.comps
      | _ -> mistake pos "There is no component <%s>%s" (String.concat "." tag) (near name (List.map fst all)))

(* ---- what a file needs ---- *)

(** The module paths written in OCaml text: M.x, M.N.x, open M, include M, module X = M *)
let module_paths src : string list list =
  let n = String.length src in
  let out = ref [] in
  let add p = if not (List.mem p !out) then out := p :: !out in
  let rec path i acc =
    let e = Lexer.ident_end src i in
    let acc = String.sub src i (e - i) :: acc in
    if e + 1 < n && src.[e] = '.' then
      if Lexer.is_cap src.[e + 1] then path (e + 1) acc else (e, List.rev acc, true)
    else (e, List.rev acc, false)
  in
  let rec go i prev =
    if i < n then
      let c = src.[i] in
      if Lexer.at src i "(*" && not (Lexer.at src i "(*)") then go (try Lexer.comment src i with Mistake _ -> i + 2) prev
      else if c = '"' then go (try snd (Lexer.string src i) with Mistake _ -> i + 1) ""
      else if Lexer.is_cap c then (
        let e, p, dotted = path i [] in
        if dotted || List.mem prev [ "open"; "include"; "="; "!" ] then add p else if List.length p > 1 then add (folder p);
        go e "")
      else if Lexer.is_lower c then (let e = Lexer.ident_end src i in go e (String.sub src i (e - i)))
      else if Lexer.is_digit c then go (Lexer.ident_end src i) ""
      else if Lexer.is_space c then go (i + 1) prev
      else go (i + 1) (String.make 1 c)
  in
  go 0 "";
  !out

let rec tags_of e =
  let here = match e.d with Jsx j when is_component j -> [ (j.tags, j.tag) ] | _ -> [] in
  here @ List.concat_map tags_of (children e)

let bodies (i : Items.item) = match i.kind with Component c -> [ c.cbody ] | Lets (_, bs) -> List.map (fun b -> b.bexpr) bs | _ -> []

(* ---- annotations ---- *)

type guard = Auth | Permission of string | Role of string | Rate of int * int | Public

type role_ =
  | Plain_
  | Server_
  | Page_ of string * string
  | Endpoint of string * string * bool (* from other sites too *)
  | Job of { queue : string; tries : int }
  | Schedule of string
  | Admin of { group : string; kind : string; title : string; order : int; view : string; description : string; icon : string; confirm : string; columns : string list }

type annotated = { guards : guard list; role : role_; at : int }

let names = [ "server"; "route"; "endpoint"; "job"; "schedule"; "admin"; "auth"; "permission"; "role"; "rate_limit"; "public" ]

let admin_kinds = [ "panel"; "action" ]
let methods = [ "GET"; "POST"; "PUT"; "PATCH"; "DELETE" ]

let check_path at p =
  if p = "" || p.[0] <> '/' then mistake at "An address starts with /: %S" p;
  if String.length p > 1 && p.[String.length p - 1] = '/' then mistake at "Leave out the / at the end of %S" p;
  if String.length p >= 5 && String.sub p 0 5 = "/_lyn" then mistake at "/_lyn is Lyn's own"

let annotations t (i : Items.item) : annotated =
  let str (e : expr) = match (bare e).d with Const (Str s) -> Some s | _ -> None in
  let int (e : expr) = match (bare e).d with Const (Int s) -> int_of_string_opt s | _ -> None in
  let named l = List.filter_map (fun e -> match e.d with Infix ("=", _, { d = Ident [ n ]; _ }, v) -> Some (n, v) | _ -> None) l in
  let guards = ref [] and role = ref Plain_ and at = ref i.start in
  let set (a : Items.annot) r = if !role <> Plain_ then mistake a.at "A function is one thing: [@%s] doesn't go with what stands before it" a.name; role := r; at := a.at in
  List.iter
    (fun (a : Items.annot) ->
      let only l = List.iter (fun (n, (v : expr)) -> if not (List.mem n l) then mistake v.s "[@%s] has no `%s`: it has %s" a.name n (String.concat ", " l)) (named a.args) in
      let none () = if a.args <> [] then mistake a.at "[@%s] takes nothing" a.name in
      match a.name with
      | n when Items.is_ocaml_attribute n -> ()
      | "server" -> none (); set a Server_
      | "public" -> none (); guards := Public :: !guards
      | "auth" -> none (); guards := Auth :: !guards
      | "permission" -> (
          match List.map str a.args with
          | [ Some p ] -> guards := Permission p :: !guards
          | _ -> mistake a.at "[@permission \"tasks.edit\"] takes one name in quotes")
      | "role" -> ( match List.map str a.args with [ Some p ] -> guards := Role p :: !guards | _ -> mistake a.at "[@role \"admin\"] takes one name in quotes")
      | "rate_limit" -> (
          match List.map int a.args with
          | [ Some n; Some s ] when n > 0 && s > 0 -> guards := Rate (n, s) :: !guards
          | _ -> mistake a.at "[@rate_limit 5, 60] takes how many times, and in how many seconds")
      | ("route" | "endpoint") as w -> (
          only [ "cross_site" ];
          let cross = match List.assoc_opt "cross_site" (named a.args) with Some { d = Construct ([ "true" ], None); _ } -> true | None -> false | Some v -> mistake v.s "cross_site is true or left out" in
          match List.filter_map str a.args with
          | [ m; p ] when List.mem m methods ->
              check_path a.at p;
              let page = match i.kind with Component _ -> true | _ -> false in
              if page && m <> "GET" then mistake a.at "A page is asked for with GET";
              if w = "endpoint" && page then mistake a.at "A component is a page: [@route \"GET\", %S]" p;
              set a (if page then Page_ (m, p) else Endpoint (m, p, cross))
          | [ m; _ ] -> mistake a.at "%S isn't a method: GET, POST, PUT, PATCH or DELETE" m
          | _ -> mistake a.at "[@%s \"GET\", \"/items\"] takes a method and an address" w)
      | "job" ->
          only [ "queue"; "tries" ];
          let n = named a.args in
          let queue = match List.assoc_opt "queue" n with Some v -> ( match str v with Some q -> q | None -> mistake v.s "A queue's name is in quotes") | None -> "default" in
          let tries = match List.assoc_opt "tries" n with Some v -> ( match int v with Some q when q > 0 -> q | _ -> mistake v.s "tries is a number above 0") | None -> 3 in
          set a (Job { queue; tries })
      | "schedule" -> (
          match List.map str a.args with
          | [ Some c ] -> (match Lyn.Schedule.parse c with Ok _ -> () | Error m -> mistake a.at "%S isn't a schedule: %s" c m); set a (Schedule c)
          | _ -> mistake a.at "[@schedule \"0 3 * * *\"] takes one time in quotes")
      | "admin" ->
          only [ "group"; "kind"; "title"; "order"; "view"; "description"; "icon"; "confirm"; "columns" ];
          let n = named a.args in
          let get k d = match List.assoc_opt k n with Some v -> ( match str v with Some q -> q | None -> mistake v.s "%s is in quotes" k) | None -> d in
          let kind = get "kind" "panel" in
          if not (List.mem kind admin_kinds) then mistake a.at "%S isn't a kind of admin panel: %s%s" kind (String.concat ", " admin_kinds) (near kind admin_kinds);
          let order = match List.assoc_opt "order" n with Some v -> ( match int v with Some i -> i | None -> mistake v.s "order is a number") | None -> 100 in
          let title = get "title" "" in
          if title = "" then mistake a.at "An admin panel needs a title: [@admin group=\"Shop\", title=\"Orders\"]";
          let view = get "view" "" in
          if view <> "" && not (List.mem view Lyn.Admin.views) then raise (Mistake (a.at, Printf.sprintf "%S isn't a view of the Admin Console: %s%s" view (String.concat ", " Lyn.Admin.views) (near view Lyn.Admin.views)));
          let columns = List.filter (( <> ) "") (List.map String.trim (String.split_on_char ',' (get "columns" ""))) in
          set a (Admin { group = get "group" "General"; kind; title; order; view; description = get "description" ""; icon = get "icon" ""; confirm = get "confirm" ""; columns })
      | n -> mistake a.at "[@%s] isn't an annotation%s" n (near n names))
    i.annots;
  let guards = List.rev !guards in
  let who = List.filter (function Rate _ -> false | _ -> true) guards in
  if List.mem Public who && List.length who > 1 then mistake i.start "[@public] is for everyone: it doesn't go with another guard";
  if who <> [] || guards <> [] then (match !role with
    | Plain_ | Job _ | Schedule _ -> mistake i.start "A guard is for what comes in from outside: a [@server] function, a [@route], an [@endpoint] or an [@admin] panel"
    | _ -> ());
  ignore t;
  { guards; role = !role; at = !at }

let role_name r = match r with Server_ -> "server" | Page_ _ -> "route" | Endpoint _ -> "endpoint" | Job _ -> "job" | Schedule _ -> "schedule" | Admin _ -> "admin" | Plain_ -> ""

(** Permissions are names in lyn.json's roles *)
let check_permission t u pos p =
  let all = List.concat_map snd t.config.roles in
  let fits q = q = "*" || q = p || (String.length q > 2 && String.sub q (String.length q - 2) 2 = ".*" && (let b = String.sub q 0 (String.length q - 1) in String.length p > String.length b && String.sub p 0 (String.length b) = b)) in
  let named = List.filter (( <> ) "*") all in
  if not (List.exists fits all) then
    mistake_in t u pos (Printf.sprintf "No role has the permission %S, so nobody gets past this%s" p (near p named))
  else if not (List.exists fits named) && near p named <> "" then
    mistake_in t u pos (Printf.sprintf "Only roles with every permission have %S%s" p (near p named))

let check_role t u pos r =
  if not (List.mem_assoc r t.config.roles) then mistake_in t u pos (Printf.sprintf "There is no role %S in lyn.json%s" r (near r (List.map fst t.config.roles)))

(** Every permission the code names *)
let check_permissions t u =
  let rec go e =
    (match e.d with
    | Jsx j -> List.iter (fun (a : attr) -> match a with { name = "permission"; value = A_str p; at; _ } -> check_permission t u at p | _ -> ()) j.attrs
    | _ -> ());
    (match applied e with
    | Some ({ d = Ident ([ "allowed" ] | [ "Auth"; "allowed" ] | [ "Auth"; "need" ]); _ }, (_, _, { d = Const (Str p); s; _ }) :: _) -> check_permission t u s p
    | Some ({ d = Ident ([ "has_role" ] | [ "Auth"; "has_role" ]); _ }, (_, _, { d = Const (Str p); s; _ }) :: _) -> check_role t u s p
    | _ -> ());
    List.iter go (children e)
  in
  List.iter (fun i -> List.iter go (bodies i)) u.items

(* ---- reading all files ---- *)

(** How many values each constructor takes *)
let constructors t =
  let tbl = Hashtbl.create 32 in
  List.iter (fun (c, n) -> Hashtbl.replace tbl c [ n ]) [ ("Some", 1); ("Ok", 1); ("Error", 1); ("Failure", 1); ("Invalid_argument", 1); ("Refused", 1); ("Left", 1); ("Right", 1) ];
  List.iter
    (fun u ->
      let add (s : Types.signature) =
        List.iter
          (fun (_, (d : Types.decl)) ->
            match d.kind with
            | Variant l -> List.iter (fun (c, args, fs) -> let n = if fs <> [] then 1 else List.length args in Hashtbl.replace tbl c (List.sort_uniq compare (n :: Option.value ~default:[] (Hashtbl.find_opt tbl c)))) l
            | _ -> ())
          s.types
      in
      List.iter (fun (i : Items.item) -> match i.kind with Other (("type" | "module" | "exception"), _, _) -> (
          let text = String.sub u.src i.start (i.stop - i.start) in
          let text = if Lexer.at text 0 "exception" then "type x = " ^ String.sub text 9 (String.length text - 9) else text in
          (* module M = struct ... end reads like a signature where types are concerned *)
          try add (Types.read (if Lexer.at text 0 "module" then String.concat " " (List.filter_map (fun l -> let l' = String.trim l in if Lexer.at l' 0 "type " || Lexer.at l' 0 "|" || Lexer.at l' 0 "and " then Some l' else Some "") (String.split_on_char '\n' text)) else text)) with Mistake _ -> ())
        | _ -> ()) u.items)
    t.units;
  tbl

let define t =
  let arity = lazy (constructors t) in
  List.iter
    (fun u ->
      ignore
        (guarded t u (fun () ->
             u.items <- Items.parse ~markup:u.lyno u.src;
             if not u.lyno then
               List.iter
                 (fun (i : Items.item) ->
                   (match i.kind with Component c -> mistake i.start "A component belongs in a .lyno or .lml file: %s" c.cname | _ -> ());
                   List.iter (fun (a : Items.annot) -> if not (Items.is_ocaml_attribute a.name) then mistake a.at "[@%s] belongs in a .lyno or .lml file" a.name) i.annots)
                 u.items)))
    t.units;
  List.iter
    (fun u ->
      u.opens <- List.filter_map (fun (i : Items.item) -> match i.kind with Open_ p -> Some p | _ -> None) u.items;
      u.opens <- List.map (fun o -> if Hashtbl.mem t.dirs o then o else let rec up d = if Hashtbl.mem t.dirs (d @ o) then d @ o else if d = [] then o else up (folder d) in up (folder u.segs)) u.opens;
      let modname = String.concat "." u.segs in
      let file =
        { path = u.path; modname; src = u.src; line = line_of u.starts; value = value t u;
          comp = (fun pos tag -> component t u pos tag);
          arity = (fun c -> match Hashtbl.find_opt (Lazy.force arity) c with Some [ n ] -> Some n | _ -> None) }
      in
      u.kfile <- Some file;
      ignore
        (guarded t u (fun () ->
             List.iter
               (fun (i : Items.item) ->
                 let server () = List.exists (fun (a : Items.annot) -> a.name = "server") i.annots in
                 let add name def scope =
                   if Hashtbl.mem u.names name && (server () || match (Hashtbl.find u.names name).def with Server _ -> true | _ -> false) then mistake i.start "`%s` is defined twice in this file" name;
                   Hashtbl.replace u.names name { gname = modname ^ "." ^ name; gml = u.mangled ^ "." ^ name; def; gfile = file; gscope = scope; public = true }
                 in
                 match i.kind with
                 | Component c ->
                     if List.mem_assoc c.cname u.comps then mistake i.start "<%s> is defined twice in this file" c.cname;
                     if List.mem c.cname [ "Some"; "None"; "Ok"; "Error" ] then mistake i.start "A component can't be called %s" c.cname;
                     let scope =
                       lazy
                         (let s = Scope.make () in
                          let whole = (-1, max_int) in
                          let env =
                            List.fold_left
                              (fun env p ->
                                Option.iter (Scope.walk s env) p.default;
                                List.fold_left
                                  (fun env n ->
                                    let v = Scope.var n (if n = "children" then Scope.Children else Scope.Param p) whole in
                                    Hashtbl.replace s.binders (p.ppat.pats, n) v;
                                    (n, v) :: env)
                                  env (pat_vars p.ppat))
                              [] c.cparams
                          in
                          Scope.walk s env c.cbody;
                          s)
                     in
                     let page = List.exists (fun (a : Items.annot) -> a.name = "route") i.annots in
                     u.comps <-
                       u.comps
                       @ [ ( c.cname,
                             { cname = modname ^ "." ^ c.cname; island = u.mangled ^ ".c_" ^ c.cname; plain = u.mangled ^ ".p_" ^ c.cname; cparams = c.cparams; cbody = c.cbody;
                               cfile = file; scope; page; ok = (fun () -> Ok ()) } ) ]
                 | Lets (_, bs) ->
                     List.iter
                       (fun b ->
                         match b.bpat.p with
                         | P_var x | P_typed ({ p = P_var x; _ }, _) ->
                             let ps, body =
                               match (b.bparams, bare b.bexpr) with
                               | ps, ({ d = Function cs; _ } as f) ->
                                   (* `let f = function ...` is a function of one value more *)
                                   let it = "value'" in
                                   (ps @ [ { plabel = Plain; ppat = { p = P_var it; pats = f.s; pate = f.s }; default = None; ptype = None; ps = f.s; pe = f.s } ], Some (Parser.node f.s f.e (Match (Parser.node f.s f.s (Ident [ it ]), cs))))
                               | [], { d = Fun (ps, e); _ } -> (ps, Some e)
                               | [], _ -> ([], None)
                               | ps, _ -> (ps, Some b.bexpr)
                             in
                             let scope =
                               lazy
                                 (let s = Scope.make () in
                                  let env =
                                    List.fold_left
                                      (fun env p ->
                                        Option.iter (Scope.walk s env) p.default;
                                        List.fold_left (fun env n -> let v = Scope.var n Scope.Bound (-1, max_int) in Hashtbl.replace s.binders (p.ppat.pats, n) v; (n, v) :: env) env (pat_vars p.ppat))
                                      [] ps
                                  in
                                  Scope.walk s env (Option.value ~default:b.bexpr body);
                                  s)
                             in
                             add x (if server () then Server ps else match body with Some e -> Fun_ (ps, e) | None -> Value b.bexpr) scope;
                             if server () && body = None then mistake i.start "A [@server] function takes a value, at least (): let %s () = ..." x
                         | _ -> List.iter (fun x -> add x (Value b.bexpr) (lazy (Scope.make ()))) (pat_vars b.bpat))
                       bs
                 | Other (_, ns, why) -> List.iter (fun x -> add x (Unread ((match why with Some (p, _) -> p | None -> i.start), match why with Some (_, m) -> m | None -> "it is C")) (lazy (Scope.make ()))) ns
                 | Open_ _ -> ())
               u.items)))
    t.units;
  (* what needs what *)
  List.iter
    (fun u ->
      let add v = if v != u && not (List.memq v u.needs) then u.needs <- v :: u.needs in
      let text =
        (* between tags stand words, not OCaml *)
        if u.lyno then u.src else u.src
      in
      List.iter (fun p -> match module_ t u p with Some (v, _) -> add v | None -> ()) (module_paths text);
      List.iter
        (fun (i : Items.item) ->
          List.iter (fun e -> List.iter (fun (pos, tag) -> match component t u pos tag with c -> List.iter (fun v -> if v.path = c.cfile.path then add v) t.units | exception Mistake _ -> ()) (tags_of e)) (bodies i);
          if List.exists (fun (a : Items.annot) -> a.name = "route") i.annots || (match i.kind with Component _ -> List.mem (last u.segs) [ "NotFound"; "Not_found" ] | _ -> false) then
            List.iter (fun v -> if List.mem_assoc "Layout" v.comps && last v.segs = "Layout" && (let d = folder v.segs in List.length d <= List.length (folder u.segs) && List.for_all2 ( = ) d (List.filteri (fun i _ -> i < List.length d) (folder u.segs))) then add v) t.units)
        u.items)
    t.units

(** The layouts around a page, the outermost first *)
let layouts t u =
  let dir = folder u.segs in
  List.filter
    (fun v -> v != u && last v.segs = "Layout" && List.mem_assoc "Layout" v.comps && (let d = folder v.segs in List.length d <= List.length dir && List.for_all2 ( = ) d (List.filteri (fun i _ -> i < List.length d) dir)))
    t.units
  |> List.sort (fun a b -> compare (List.length a.segs) (List.length b.segs))

(** Each unit after those it needs *)
let order t =
  let state = Hashtbl.create 32 in
  let out = ref [] in
  let rec visit trail u =
    match Hashtbl.find_opt state u.path with
    | Some `Done -> ()
    | Some `Busy ->
        let rec cycle = function [] -> [] | v :: rest -> if v == u then [ v ] else v :: cycle rest in
        let l = List.rev_map (fun v -> v.path) (cycle trail) in
        problem t u.path 1 (Printf.sprintf "These files need each other, and OCaml wants one to come first: %s" (String.concat " -> " (l @ [ List.hd l ])));
        u.broken <- true
    | None ->
        Hashtbl.replace state u.path `Busy;
        List.iter (visit (u :: trail)) u.needs;
        Hashtbl.replace state u.path `Done;
        out := u :: !out
  in
  List.iter (visit []) t.units;
  List.rev !out

(** Two things at one address, or two names for one part of it, would hide each other *)
let check_addresses t =
  let seen = Hashtbl.create 32 in
  List.iter
    (fun u ->
      List.iter
        (fun (i : Items.item) ->
          match annotations t i with
          | exception Mistake _ -> ()
          | { role = Page_ (m, p) | Endpoint (m, p, _); at; _ } -> (
              let shape = m ^ " " ^ String.concat "/" (List.map (fun s -> if s <> "" && s.[0] = ':' then ":" else s) (String.split_on_char '/' p)) in
              match Hashtbl.find_opt seen shape with
              | Some where -> mistake_in t u at (Printf.sprintf "%s %s is answered already, in %s" m p where)
              | None -> Hashtbl.replace seen shape (Printf.sprintf "%s:%d" u.path (line_of u.starts at)))
          | _ -> ())
        u.items)
    t.units
