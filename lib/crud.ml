(** The CRUD generator: writes a page (ui/pages/<table>.lyno) that lists the rows of a table with search, sorting
    and pages, and creates, edits and deletes them through server functions. Only OCaml's standard library. *)

let types = [ "string"; "text"; "int"; "float"; "bool"; "date"; "email" ]

let is_name s =
  s <> ""
  && (match s.[0] with 'a' .. 'z' | '_' -> true | _ -> false)
  && String.for_all (fun c -> match c with 'a' .. 'z' | '0' .. '9' | '_' -> true | _ -> false) s

(** "title:string, done:bool, price" is [ ("title", "string"); ("done", "bool"); ("price", "string") ]. A field "id" is
    left out: every table has it. *)
let parse_fields spec =
  let parts = List.filter (fun p -> p <> "") (List.map String.trim (String.split_on_char ',' spec)) in
  let field part =
    let name, kind =
      match String.index_opt part ':' with
      | Some i -> (String.trim (String.sub part 0 i), String.lowercase_ascii (String.trim (String.sub part (i + 1) (String.length part - i - 1))))
      | None -> (part, "string")
    in
    if not (is_name name) then
      failwith (Printf.sprintf "%S isn't a field name: use small letters, digits and _, starting with a letter or _" name);
    if name = "_" then failwith "\"_\" isn't a field name";
    if not (List.mem kind types) then
      failwith (Printf.sprintf "%s: %S isn't a type. The types are %s" name kind (String.concat ", " types));
    (name, kind)
  in
  let fields = List.filter (fun (n, _) -> n <> "id") (List.map field parts) in
  List.iteri
    (fun i (n, _) -> if List.exists (fun (m, _) -> m = n) (List.filteri (fun j _ -> j < i) fields) then failwith (n ^ " is there twice"))
    fields;
  fields

(* ---- names *)

let ends_with ~suffix s =
  let n = String.length s and k = String.length suffix in
  n >= k && String.sub s (n - k) k = suffix

let is_vowel c = String.contains "aeiou" c

(** "BlogPost" is "blog_post", "blog-post" "blog_post" *)
let snake name =
  let name = String.trim name in
  let b = Buffer.create (String.length name + 4) in
  String.iteri
    (fun i c ->
      match c with
      | 'A' .. 'Z' ->
          let prev = if i > 0 then name.[i - 1] else '_' in
          if i > 0 && prev <> '_' && prev <> '-' && prev <> ' ' then Buffer.add_char b '_';
          Buffer.add_char b (Char.lowercase_ascii c)
      | '-' | ' ' -> Buffer.add_char b '_'
      | c -> Buffer.add_char b c)
    name;
  Buffer.contents b

let plural word =
  let n = String.length word in
  if n >= 2 && word.[n - 1] = 'y' && not (is_vowel word.[n - 2]) then String.sub word 0 (n - 1) ^ "ies"
  else if ends_with ~suffix:"s" word then word
  else word ^ "s"

let singular word =
  let n = String.length word in
  let drop k = String.sub word 0 (n - k) in
  if ends_with ~suffix:"ies" word && n > 3 then drop 3 ^ "y"
  else if List.exists (fun s -> ends_with ~suffix:s word) [ "sses"; "xes"; "ches"; "shes"; "zzes" ] then drop 2
  else if List.exists (fun s -> ends_with ~suffix:s word) [ "ss"; "us"; "is" ] then word
  else if ends_with ~suffix:"s" word && n > 1 then drop 1
  else word

(** "BlogPost", "blog_post" and "blog_posts" are "blog_posts" *)
let table_name model =
  let s = snake model in
  if not (is_name s) || s = "_" then
    failwith (Printf.sprintf "%S isn't a name for a table: use letters, digits and _, starting with a letter" model);
  match List.rev (String.split_on_char '_' s) with
  | last :: rest when last <> "" -> String.concat "_" (List.rev (plural last :: rest))
  | _ -> s

let camel s = String.concat "" (List.map String.capitalize_ascii (List.filter (fun w -> w <> "") (String.split_on_char '_' s)))

let component_of table = camel table ^ "Page"

(** "BlogPost" and "blog_posts" are "BlogPostsPage" *)
let component_name model = component_of (table_name model)

(** The table a model means: of those that are there the one with this very name, then the one of its plural, then of its
    singular; else the new one it gets. SQL takes small and capital letters of a table's name as the same. *)
let existing_table tables model =
  let small = List.filter is_name (List.map String.lowercase_ascii tables) in
  let given = String.lowercase_ascii (String.trim model) and s = snake model in
  let last f = match List.rev (String.split_on_char '_' s) with l :: rest when l <> "" -> String.concat "_" (List.rev (f l :: rest)) | _ -> s in
  List.find_opt (fun t -> List.mem t small) [ given; s; last plural; last singular ]

(* ---- what the page is made of *)

let keywords =
  [ "and"; "as"; "assert"; "asr"; "begin"; "class"; "constraint"; "do"; "done"; "downto"; "effect"; "else"; "end"; "exception";
    "external"; "false"; "for"; "fun"; "function"; "functor"; "if"; "in"; "include"; "inherit"; "initializer"; "land"; "lazy";
    "let"; "lor"; "lsl"; "lsr"; "lxor"; "match"; "method"; "mod"; "module"; "mutable"; "new"; "nonrec"; "object"; "of"; "open";
    "or"; "private"; "rec"; "sig"; "struct"; "then"; "to"; "true"; "try"; "type"; "val"; "virtual"; "when"; "while"; "with";
    (* Lyn's own words *)
    "state"; "context"; "live"; "call"; "refuse"; "allowed"; "has_role"; "classes"; "contains"; "url_encode"; "key"; "children" ]

(** The field of the OCaml record for a column *)
let ml name = if List.mem name keywords then name ^ "_" else name

let label name =
  String.concat " " (List.map String.capitalize_ascii (List.filter (fun w -> w <> "") (String.split_on_char '_' name)))

(* A column's name can be any text: in a comment it must not end it, nor begin another or a string *)
let in_comment n = String.map (fun c -> match c with '*' | '"' | '\'' | '{' | '\n' | '\r' -> '_' | c -> c) n

let quoted name = "\\\"" ^ name ^ "\\\""

let sql_type = function
  | "int" | "bool" -> "INTEGER NOT NULL DEFAULT 0"
  | "float" -> "REAL NOT NULL DEFAULT 0"
  | _ -> "TEXT NOT NULL DEFAULT ''"

(** A field of the page: its name and kind; whether NULL is a value of it, and whether it has to be filled in. The kind is
    one of types, or "long": a whole number past 2^53 in a table that is there. A browser would round it, and OCaml has
    none past 2^62, so the page has it as a text. Which limit a text has isn't known of a table that is there: its longest
    texts must be saved again as they are. *)
type field = { name : string; kind : string; null : bool; needed : bool; short : bool }

let new_field (name, kind) = { name; kind; null = false; needed = true; short = true }

let ml_type = function "int" -> "int" | "float" -> "float" | "bool" -> "bool" | _ -> "string"

let read = function "int" -> "Sql.int" | "float" -> "Sql.float" | "bool" -> "Sql.bool" | _ -> "Sql.text"

(* How a row shows the value, in OCaml that runs in the browser too *)
let shown_as ~yes ~no kind v =
  match kind with "int" -> "string_of_int " ^ v | "float" -> "decimal " ^ v | "bool" -> Printf.sprintf "(if %s then %S else %S)" v yes no | _ -> v

let text_of ~yes ~no f v = if f.null then Printf.sprintf "(match %s with Some v -> %s | None -> \"\")" v (shown_as ~yes ~no f.kind "v") else shown_as ~yes ~no f.kind v

let shown = text_of ~yes:"Yes" ~no:"No"

(* A text of a table that is there is saved as it stands in the form, with the spaces around it: nobody may have touched it *)
let as_given f = (not f.short) && (f.kind = "string" || f.kind = "text")

(* The value for SQL, from the text of the form *)
let sql_value f =
  let value t = match f.kind with "int" -> "`Int (whole " ^ t ^ ")" | "float" -> "`Float (number " ^ t ^ ")" | "bool" -> "`Bool (" ^ t ^ " = \"1\")" | _ -> "`Text " ^ t in
  let from = if as_given f then "given" else "field" in
  if f.null then Printf.sprintf "(match %s %S with \"\" -> `Null | v -> %s)" from f.name (value "v") else value (Printf.sprintf "(%s %S)" from f.name)

let rules f =
  let l = label f.name in
  (* what may be left empty has no rule then *)
  let rule r = if f.null || not f.needed then Printf.sprintf "(%S, match field %S with \"\" -> None | v -> %s v)" l f.name r else Printf.sprintf "(%S, %s (field %S))" l r f.name in
  let most = Printf.sprintf "(%S, Validate.at_most %d (field %S))" l (if f.short then 255 else 20000) f.name in
  match f.kind with
  | "string" -> if f.needed && not f.null then [ rule "Validate.required" ^ "; " ^ most ] else [ most ]
  | "text" -> [ Printf.sprintf "(%S, Validate.at_most 20000 (field %S))" l f.name ]
  | "email" -> [ rule "Validate.email" ^ "; " ^ most ]
  | "date" -> [ rule "Validate.date" ]
  | "int" -> [ rule "is_whole" ]
  | "long" -> [ rule "is_long" ]
  | "float" -> [ rule "is_number" ]
  | _ -> []

let input_style = "padding:6px 8px;border:1px solid #cbd5e1;border-radius:6px;font:13px inherit;background:#fff"

(* The field of the form: it shows the draft and changes it *)
let input { name; kind; null; _ } =
  let common = Printf.sprintf "name=%S aria-label=%S" name (label name) in
  let text_input typ extra =
    Printf.sprintf "<input type=%S %s%s value={value %S} onInput={fun e -> set %S (Event.value e)} style=%S />" typ common extra name name
      input_style
  in
  let field =
    match kind with
    | "text" ->
        Printf.sprintf "<textarea %s rows=\"3\" value={value %S} onInput={fun e -> set %S (Event.value e)} style=%S></textarea>" common name
          name input_style
    | "bool" when null ->
        Printf.sprintf "<select %s value={value %S} onChange={fun e -> set %S (Event.value e)} style=%S><option value=\"\"></option><option value=\"1\">Yes</option><option value=\"0\">No</option></select>"
          common name name input_style
    | "bool" ->
        Printf.sprintf "<input type=\"checkbox\" %s checked={value %S = \"1\"} onChange={fun e -> set %S (if Event.checked e then \"1\" else \"\")} />"
          common name name
    | "int" | "long" -> text_input "number" " step=\"1\""
    | "float" -> text_input "number" " step=\"any\""
    | "email" -> text_input "email" ""
    | "date" -> text_input "date" ""
    | _ -> text_input "text" ""
  in
  Printf.sprintf
    "          <label style=\"display:flex;flex-direction:column;gap:4px;font-size:12px;color:#334155%s\">\n            <span>%s</span>\n            %s\n          </label>"
    (if kind = "text" then ";grid-column:1/-1" else "")
    (label name) field

(* Names of OCaml's own types: a row of the table "lists" is a list_row *)
let taken = [ "int"; "float"; "bool"; "string"; "list"; "option"; "unit"; "char"; "array"; "bytes"; "exn"; "result"; "ref" ]

(** Who may open the page and call its functions *)
type access = Everybody | Signed_in | Admins

(** made: the OCaml that makes the table, in a page of an earlier version that is written anew (new tables have a migration); left: its columns that the page doesn't have, and why *)
let page ~file ~table ~component ~fields ~virtual_ ~access ~made ~left =
  if not (is_name table) then failwith (Printf.sprintf "%S isn't a name for a table" table);
  let fields = List.filter (fun f -> f.name <> "id") fields in
  List.iter
    (fun { name = n; kind = k; _ } ->
      if not (is_name n) || n = "_" then failwith (Printf.sprintf "%S isn't a field name" n);
      if not (k = "long" || List.mem k types) then failwith (Printf.sprintf "%s: %S isn't a type" n k))
    fields;
  let one = singular table in
  (* in quotes: a table may be called order or group *)
  let sql_table = quoted table in
  let row_type = if List.mem one keywords || List.mem one taken then one ^ "_row" else one in
  let found_type = table ^ "_found" in
  let list_fn = "list_" ^ table and save_fn = "save_" ^ one and delete_fn = "delete_" ^ one in
  let title = label table and one_label = String.capitalize_ascii (String.concat " " (String.split_on_char '_' one)) in
  let guard = match access with Everybody -> "[@public]" | Signed_in -> "[@auth]" | Admins -> "[@role \"admin\"]" in
  let write_guard limit = if access <> Everybody then guard else Printf.sprintf "[@public] [@rate_limit %d, 60]" limit in
  let per_page = if virtual_ then 1000 else 15 in
  let b = Buffer.create 16384 in
  let p fmt = Printf.bprintf b fmt in
  let each f = List.iter f fields in
  let sep = String.concat in
  (* the head *)
  p "(* %s: made by Lyn's CRUD generator. The rows of the table %s at /%s: %s, a form to create and edit\n" file table table
    (if virtual_ then "a list that puts only the rows in view into the page, with search and sorting" else "search, sorting and pages");
  p "   them, and delete. Search, sorting and %s are done by SQL. It is yours to change. *)\n\n" (if virtual_ then "the first 1000 rows" else "pages");
  if access = Signed_in then p "(* [@auth]: whoever is signed in may see and change every row. Put the owner into the WHERE if rows are someone's. *)\n\n";
  if left <> [] then p "(* Columns of the table that this page leaves out:\n%s *)\n\n" (sep "\n" (List.map (fun (n, why) -> Printf.sprintf "   %s: %s" (in_comment n) why) left));
  if made <> "" then p "%s\n\n" made;
  p "type %s = { id : int%s }\n\n" row_type (sep "" (List.map (fun f -> Printf.sprintf "; %s : %s%s" (ml f.name) (ml_type f.kind) (if f.null then " option" else "")) fields));
  p "type %s = { %s_rows : %s list; %s_total : int; %s_page : int; %s_last : int }\n\n" found_type table row_type table table table;
  p "let %s_of r = { id = Sql.int r \"id\"%s }\n\n" row_type
    (sep "" (List.map (fun f -> Printf.sprintf "; %s = %s%s r %S" (ml f.name) (if f.null then "Sql.opt " else "") (read f.kind) f.name) fields));
  if List.exists (fun f -> f.kind = "float") fields then
    p "(* A number with the digits that make it, so that saving a form changes none that wasn't touched *)\nlet decimal f = let s = Printf.sprintf \"%%.15g\" f in if float_of_string s = f then s else Printf.sprintf \"%%.17g\" f\n\n";
  p "(* The columns: (key, heading) *)\nlet columns = [ %s ]\n\n" (sep "; " (List.map (fun { name = n; _ } -> Printf.sprintf "(%S, %S)" n (label n)) fields));
  p "(* The form of a row: (key, text) *)\nlet draft_of (row : %s) = [ %s ]\n\n" row_type
    (sep "; "
       (List.map
          (fun f -> Printf.sprintf "(%S, %s)" f.name (text_of ~yes:"1" ~no:(if f.null then "0" else "") f ("row." ^ ml f.name)))
          fields));
  p "let sort_column key =\n  match key with\n";
  each (fun { name = n; _ } -> p "  | %S -> \"%s\"\n" n (quoted n));
  p "  | _ -> \"id\"\n\n";
  p "(* The text of a search, for LIKE ... ESCAPE '!' *)\nlet like_text s =\n  let b = Buffer.create (String.length s + 2) in\n  Buffer.add_char b '%%';\n";
  p "  String.iter (fun c -> if c = '%%' || c = '_' || c = '!' then Buffer.add_char b '!'; Buffer.add_char b c) s;\n  Buffer.add_char b '%%';\n  Buffer.contents b\n\n";
  p "let made_of chars s = s <> \"\" && String.for_all (fun c -> String.contains chars c) s\n";
  p "let is_whole s = if made_of \"-0123456789\" (String.trim s) && int_of_string_opt (String.trim s) <> None then None else Some \"A whole number\"\n";
  p "let is_number s =\n  let s = String.trim s in\n  match float_of_string_opt s with Some f when made_of \"+-.0123456789eE\" s && Float.is_finite f -> None | _ -> Some \"A number\"\n";
  if List.exists (fun f -> f.kind = "long") fields then
    p "(* One past what a browser counts in: the page has it as a text *)\nlet is_long s = if made_of \"-0123456789\" (String.trim s) && Int64.of_string_opt (String.trim s) <> None then None else Some \"A whole number\"\n";
  p "let whole s = Option.value ~default:0 (int_of_string_opt (String.trim s))\n";
  p "let number s = Option.value ~default:0. (float_of_string_opt (String.trim s))\n\n";
  (* list *)
  p "[@server] %s\n" guard;
  p "let %s (search : string) (sort_by : string) (sort_dir : string) (page : int) (per_page : int) : %s =\n" list_fn found_type;
  p "  let per_page = max 1 (min %d per_page) in\n" (if virtual_ then 1000 else 100);
  p "  let dir = if sort_dir = \"ASC\" then \"ASC\" else \"DESC\" in\n";
  p "  let search = String.trim search in\n";
  p "  let where, values =\n    if search = \"\" then (\"\", [])\n    else\n";
  p "      let searched = [ %s ] in\n" (sep "; " (List.map (fun { name = n; _ } -> Printf.sprintf "\"%s\"" (quoted n)) fields @ [ "\"id\"" ]));
  p "      ( \" WHERE \" ^ String.concat \" OR \" (List.map (fun c -> \"CAST(\" ^ c ^ \" AS TEXT) LIKE ? ESCAPE '!'\") searched),\n";
  p "        List.map (fun _ -> `Text (like_text search)) searched )\n  in\n";
  p "  let total = Sql.count (\"SELECT count(*) FROM %s\" ^ where) values in\n" sql_table;
  p "  let last = max 1 ((total + per_page - 1) / per_page) in\n";
  p "  let page = max 1 (min last page) in\n";
  p "  let rows =\n    Sql.all\n      (Printf.sprintf \"SELECT %s FROM %s%%s ORDER BY %s.%%s %%s, id %%s LIMIT ? OFFSET ?\" where (sort_column sort_by) dir dir)\n"
    (* (a text as a text, also in a column whose type SQLite takes for one of numbers: DATE, STRING. In order as the column
       is, not as that text.) *)
    (sep ", " ("id" :: List.map (fun f -> if ml_type f.kind = "string" then Printf.sprintf "CAST(%s AS TEXT) AS %s" (quoted f.name) (quoted f.name) else quoted f.name) fields)) sql_table sql_table;
  p "      (values @ [ `Int per_page; `Int ((page - 1) * per_page) ])\n      %s_of\n  in\n" row_type;
  p "  { %s_rows = rows; %s_total = total; %s_page = page; %s_last = last }\n\n" table table table table;
  (* save *)
  p "(* Creates the row when id is 0; gives its id *)\n[@server] %s\n" (write_guard 30);
  p "let %s (id : int) (form : (string * string) list) =\n" save_fn;
  if List.exists as_given fields then
    p "  let given k = Option.value ~default:\"\" (List.assoc_opt k form) in\n  let field k = String.trim (given k) in\n"
  else p "  let field k = String.trim (Option.value ~default:\"\" (List.assoc_opt k form)) in\n";
  let all_rules = List.concat_map rules fields in
  if all_rules <> [] then p "  Validate.need\n    [ %s ];\n" (sep ";\n      " all_rules);
  p "  let values = [ %s ] in\n" (sep "; " (List.map sql_value fields));
  (* a trigger can leave a row out without an error, and the last id is another row's then *)
  let insert what values =
    p "  else\n    Sql.transaction (fun () ->\n        if Sql.run \"INSERT INTO %s %s\" %s = 0 then refuse \"The database didn't take this row\";\n" sql_table what values;
    p "        Sql.count \"SELECT last_insert_rowid()\" [])\n\n"
  in
  if fields = [] then begin
    p "  ignore values;\n";
    p "  if id > 0 then (if Sql.count \"SELECT count(*) FROM %s WHERE id = ?\" [ `Int id ] = 0 then refuse \"This row isn't there any more\"; id)\n" sql_table;
    insert "DEFAULT VALUES" "[]"
  end
  else begin
    p "  if id > 0 then begin\n";
    p "    if Sql.run \"UPDATE %s SET %s WHERE id = ?\" (values @ [ `Int id ]) = 0 then refuse \"This row isn't there any more\";\n" sql_table
      (sep ", " (List.map (fun { name = n; _ } -> quoted n ^ " = ?") fields));
    p "    id\n  end\n";
    insert (Printf.sprintf "(%s) VALUES (%s)" (sep ", " (List.map (fun { name = n; _ } -> quoted n) fields)) (sep ", " (List.map (fun _ -> "?") fields))) "values"
  end;
  (* delete *)
  p "[@server] %s\n" (write_guard 30);
  p "let %s (id : int) = if Sql.run \"DELETE FROM %s WHERE id = ?\" [ `Int id ] = 0 then refuse \"This row isn't there any more\"\n\n" delete_fn sql_table;
  (* the page *)
  p "let button = \"padding:4px 9px;border:1px solid #cbd5e1;border-radius:5px;background:#fff;cursor:pointer\"\n";
  p "let danger = \"padding:4px 9px;border:1px solid #fecdd3;border-radius:5px;background:#fff1f2;color:#be123c;cursor:pointer\"\n";
  p "let head = \"padding:10px 14px;text-align:left;cursor:pointer;user-select:none;color:#475569\"\n\n";
  p "[@route \"GET\", \"/%s\"]%s\n" table (if access = Everybody then "" else " " ^ guard);
  p "let %s () =\n" component;
  p "  let found = state (%s \"\" \"id\" \"DESC\" 1 %d) in\n" list_fn per_page;
  p "  let per_page = state %d in\n" per_page;
  p "  let search = state \"\" in\n  let sort_by = state \"id\" in\n  let sort_dir = state \"DESC\" in\n";
  p "  let show_form = state false in\n  let editing = state 0 in\n  let draft = state ([] : (string * string) list) in\n";
  p "  let error = state \"\" in\n  let busy = state false in\n";
  if virtual_ then p "  let top = state 0 in\n";
  p "  let f : %s = !found in\n" found_type;
  p "  let load page = found := %s !search !sort_by !sort_dir page !per_page in\n" list_fn;
  p "  let sort_on key =\n    if !sort_by = key then sort_dir := (if !sort_dir = \"ASC\" then \"DESC\" else \"ASC\")\n";
  p "    else (sort_by := key; sort_dir := \"ASC\");\n%s    load 1\n  in\n" (if virtual_ then "    top := 0;\n" else "");
  p "  let arrow key = if !sort_by = key then (if !sort_dir = \"ASC\" then \" ▲\" else \" ▼\") else \"\" in\n";
  p "  let value key = Option.value ~default:\"\" (List.assoc_opt key !draft) in\n";
  p "  let set key v = draft := (key, v) :: List.remove_assoc key !draft in\n";
  p "  let start_new () = editing := 0; draft := []; error := \"\"; show_form := true in\n";
  p "  let start_edit (row : %s) = editing := row.id; draft := draft_of row; error := \"\"; show_form := true in\n" row_type;
  p "  let save () =\n    busy := true;\n    error := \"\";\n";
  p "    (try\n       ignore (%s !editing !draft);\n       show_form := false;\n       load %s\n     with Refused why -> error := why);\n    busy := false\n  in\n"
    save_fn (if virtual_ then "1" else "f." ^ table ^ "_page");
  p "  let remove (row : %s) =\n    if Browser.confirm (Printf.sprintf \"Delete #%%d?\" row.id) then\n" row_type;
  p "      try %s row.id; (if !editing = row.id then show_form := false); load %s with Refused why -> error := why\n  in\n" delete_fn
    (if virtual_ then "1" else "f." ^ table ^ "_page");
  if virtual_ then begin
    p "  let row_h = 42 in\n  let height = 420 in\n  let overscan = 5 in\n";
    p "  let rows = f.%s_rows in\n  let count = List.length rows in\n" table;
    p "  let seen = height / row_h in\n  let max_top = max 0 (count - seen) in\n  let at = max 0 (min max_top !top) in\n";
    p "  let first = max 0 (at - overscan) in\n  let last = min (count - 1) (at + seen + overscan) in\n";
    p "  let window = List.filteri (fun i _ -> i >= first && i <= last) rows in\n";
    p "  let go n = top := max 0 (min max_top n) in\n";
    p "  let keys e =\n    match Event.key e with\n";
    p "    | \"ArrowDown\" -> Event.prevent e; go (at + 1)\n    | \"ArrowUp\" -> Event.prevent e; go (at - 1)\n";
    p "    | \"PageDown\" -> Event.prevent e; go (at + seen)\n    | \"PageUp\" -> Event.prevent e; go (at - seen)\n";
    p "    | \"Home\" -> Event.prevent e; go 0\n    | \"End\" -> Event.prevent e; go max_top\n    | _ -> ()\n  in\n"
  end;
  p "  Page.title %S;\n" title;
  p "  <main style=\"max-width:1040px;margin:32px auto;padding:0 16px;font:14px/1.5 ui-sans-serif,system-ui,sans-serif\">\n";
  p "    <section style=\"border:1px solid #e2e8f0;border-radius:10px;overflow:hidden;background:#fff;color:#0f172a\">\n";
  p "      <div style=\"display:flex;align-items:center;justify-content:space-between;gap:12px;flex-wrap:wrap;padding:14px 16px;border-bottom:1px solid #e2e8f0;background:#f8fafc\">\n";
  p "        <h1 style=\"margin:0;font-size:18px\">%s</h1>\n" title;
  p "        <div style=\"display:flex;gap:8px;align-items:center;flex-wrap:wrap\">\n";
  p "          <input type=\"search\" value={search} placeholder=\"Search %s...\" aria-label=\"Search\"\n" (String.lowercase_ascii title);
  p "            onInput={fun e -> search := Event.value e;%s load 1}\n" (if virtual_ then " top := 0;" else "");
  p "            style=\"padding:6px 10px;border:1px solid #cbd5e1;border-radius:6px;font:13px inherit;min-width:200px\" />\n";
  if not virtual_ then begin
    p "          <select value={string_of_int !per_page} aria-label=\"Rows per page\" onChange={fun e -> per_page := whole (Event.value e); load 1}\n";
    p "            style=\"padding:6px 8px;border:1px solid #cbd5e1;border-radius:6px;font:13px inherit;background:#fff\">\n";
    p "            <option value=\"10\">10 / page</option><option value=\"15\">15 / page</option><option value=\"25\">25 / page</option><option value=\"50\">50 / page</option>\n";
    p "          </select>\n"
  end;
  p "          <button type=\"button\" onClick={fun _ -> start_new ()}\n";
  p "            style=\"padding:7px 13px;border:none;border-radius:6px;background:#10b981;color:#fff;font-weight:600;cursor:pointer\">+ New %s</button>\n" one_label;
  p "        </div>\n      </div>\n";
  (* the form *)
  p "      {if !show_form then\n";
  p "        <form onSubmit={fun e -> Event.prevent e; save ()} style=\"padding:14px 16px;border-bottom:1px solid #e2e8f0;background:#f0fdf4\">\n";
  p "          <div style=\"display:flex;justify-content:space-between;align-items:center;margin-bottom:10px\">\n";
  p "            <strong>{if !editing > 0 then Printf.sprintf \"Edit %s #%%d\" !editing else \"New %s\"}</strong>\n" one_label one_label;
  p "            <button type=\"button\" aria-label=\"Close\" onClick={fun _ -> show_form := false} style=\"background:none;border:none;cursor:pointer;color:#64748b\">✕</button>\n";
  p "          </div>\n";
  p "          {if !error <> \"\" then <p role=\"alert\" style=\"color:#dc2626;margin:0 0 8px;font-size:13px\">{error}</p>}\n";
  p "          <div style=\"display:grid;grid-template-columns:repeat(auto-fit,minmax(180px,1fr));gap:10px;margin-bottom:12px\">\n";
  each (fun fd -> p "%s\n" (input fd));
  p "          </div>\n";
  p "          <div style=\"display:flex;gap:8px\">\n";
  p "            <button type=\"submit\" disabled={!busy} style=\"padding:7px 14px;border:none;border-radius:6px;background:#10b981;color:#fff;font-weight:600;cursor:pointer\">{if !busy then \"Saving...\" else \"Save\"}</button>\n";
  p "            <button type=\"button\" onClick={fun _ -> show_form := false} style=\"padding:7px 12px;border:1px solid #cbd5e1;border-radius:6px;background:#fff;cursor:pointer\">Cancel</button>\n";
  p "          </div>\n        </form>}\n";
  p "      {if !error <> \"\" && not !show_form then <p role=\"alert\" style=\"color:#dc2626;margin:0;padding:8px 16px;font-size:13px\">{error}</p>}\n";
  let cells row_var td_style =
    sep "" (List.map (fun f -> Printf.sprintf "<%s>{%s}</%s>" td_style (shown f (row_var ^ "." ^ ml f.name)) (List.hd (String.split_on_char ' ' td_style))) fields)
  in
  if not virtual_ then begin
    p "      <div style=\"overflow-x:auto\">\n        <table style=\"width:100%%;border-collapse:collapse;font-size:13px\">\n          <thead>\n";
    p "            <tr style=\"background:#f8fafc;border-bottom:1px solid #e2e8f0\">\n";
    p "              <th onClick={fun _ -> sort_on \"id\"} style={head}>ID{arrow \"id\"}</th>\n";
    each (fun { name = n; _ } -> p "              <th onClick={fun _ -> sort_on %S} style={head}>%s{arrow %S}</th>\n" n (label n) n);
    p "              <th style=\"padding:10px 14px;text-align:right;color:#475569\">Actions</th>\n";
    p "            </tr>\n          </thead>\n          <tbody>\n";
    p "            {if f.%s_rows = [] then\n" table;
    p "              <tr><td colspan=\"%d\" style=\"padding:24px;text-align:center;color:#64748b\">No %s found.</td></tr>\n" (List.length fields + 2)
      (String.lowercase_ascii title);
    p "            else\n              <>{List.map (fun (row : %s) ->\n" row_type;
    p "                <tr key={string_of_int row.id} style=\"border-bottom:1px solid #f1f5f9\">\n";
    p "                  <td style=\"padding:10px 14px;color:#64748b\">#{row.id}</td>\n";
    p "                  %s\n" (cells "row" "td style=\"padding:10px 14px\"");
    p "                  <td style=\"padding:10px 14px;text-align:right;white-space:nowrap\">\n";
    p "                    <button type=\"button\" onClick={fun _ -> start_edit row} style={button ^ \";margin-right:6px\"}>Edit</button>\n";
    p "                    <button type=\"button\" onClick={fun _ -> remove row} style={danger}>Delete</button>\n";
    p "                  </td>\n                </tr>) f.%s_rows}</>}\n" table;
    p "          </tbody>\n        </table>\n      </div>\n";
    p "      <div style=\"display:flex;align-items:center;justify-content:space-between;padding:10px 16px;border-top:1px solid #e2e8f0;background:#f8fafc;font-size:13px\">\n";
    p "        <span style=\"color:#64748b\">{f.%s_total} total</span>\n" table;
    p "        <div style=\"display:flex;gap:8px;align-items:center\">\n";
    p "          <button type=\"button\" disabled={f.%s_page <= 1} onClick={fun _ -> load (f.%s_page - 1)} style={button}>Prev</button>\n" table table;
    p "          <span>Page <strong>{f.%s_page}</strong> / {f.%s_last}</span>\n" table table;
    p "          <button type=\"button\" disabled={f.%s_page >= f.%s_last} onClick={fun _ -> load (f.%s_page + 1)} style={button}>Next</button>\n" table table table;
    p "        </div>\n      </div>\n"
  end
  else begin
    p "      <div style=\"display:flex;padding:8px 14px;border-bottom:1px solid #e2e8f0;background:#f8fafc;font-weight:600;color:#475569;font-size:13px\">\n";
    p "        <div onClick={fun _ -> sort_on \"id\"} style=\"width:64px;cursor:pointer;user-select:none\">ID{arrow \"id\"}</div>\n";
    each (fun { name = n; _ } -> p "        <div onClick={fun _ -> sort_on %S} style=\"flex:1;min-width:0;cursor:pointer;user-select:none\">%s{arrow %S}</div>\n" n (label n) n);
    p "        <div style=\"width:160px;text-align:right\">Actions</div>\n      </div>\n";
    p "      <div style=\"display:flex\">\n";
    p "        <div tabindex=\"0\" role=\"list\" aria-label=\"Rows\" onKeyDown={keys} style={Printf.sprintf \"flex:1;height:%%dpx;overflow:hidden;position:relative\" height}>\n";
    p "          {if rows = [] then <p style=\"padding:24px;text-align:center;color:#64748b;margin:0\">No %s found.</p>}\n" (String.lowercase_ascii title);
    p "          <div style={Printf.sprintf \"transform:translateY(%%dpx)\" (- (at - first) * row_h)}>\n";
    p "            {List.map (fun (row : %s) ->\n" row_type;
    p "              <div key={string_of_int row.id} role=\"listitem\" style={Printf.sprintf \"height:%%dpx;box-sizing:border-box;display:flex;align-items:center;padding:0 14px;border-bottom:1px solid #f1f5f9;font-size:13px\" row_h}>\n";
    p "                <div style=\"width:64px;color:#64748b\">#{row.id}</div>\n";
    p "                %s\n" (cells "row" "div style=\"flex:1;min-width:0;overflow:hidden;text-overflow:ellipsis;white-space:nowrap\"");
    p "                <div style=\"width:160px;text-align:right\">\n";
    p "                  <button type=\"button\" onClick={fun _ -> start_edit row} style={button ^ \";margin-right:4px\"}>Edit</button>\n";
    p "                  <button type=\"button\" onClick={fun _ -> remove row} style={danger}>Delete</button>\n";
    p "                </div>\n              </div>) window}\n          </div>\n        </div>\n";
    p "        <div style={Printf.sprintf \"width:30px;height:%%dpx;display:flex;flex-direction:column;align-items:center;gap:4px;padding:4px 0;border-left:1px solid #f1f5f9;box-sizing:border-box\" height}>\n";
    p "          <button type=\"button\" aria-label=\"Up\" disabled={at <= 0} onClick={fun _ -> go (at - seen)} style=\"width:22px;height:22px;padding:0;font-size:10px\">▲</button>\n";
    p "          <input type=\"range\" aria-label=\"Scroll\" min=\"0\" max={string_of_int max_top} step=\"1\" value={string_of_int at} disabled={max_top = 0}\n";
    p "            onInput={fun e -> go (whole (Event.value e))} style=\"flex:1;width:18px;margin:0;writing-mode:vertical-lr;cursor:pointer\" />\n";
    p "          <button type=\"button\" aria-label=\"Down\" disabled={at >= max_top} onClick={fun _ -> go (at + seen)} style=\"width:22px;height:22px;padding:0;font-size:10px\">▼</button>\n";
    p "        </div>\n      </div>\n";
    p "      <div style=\"padding:10px 16px;border-top:1px solid #e2e8f0;background:#f8fafc;font-size:13px;color:#64748b\">\n";
    p "        {if f.%s_total > count then Printf.sprintf \"The first %%d of %%d: search to find the others\" count f.%s_total\n" table table;
    p "         else if count = 0 then \"0 rows\" else Printf.sprintf \"Rows %%d–%%d of %%d\" (at + 1) (min count (at + seen)) count}\n";
    p "      </div>\n"
  end;
  p "    </section>\n  </main>\n";
  Buffer.contents b

(** The migration that makes a new table *)
let making table fields =
  Printf.sprintf "CREATE TABLE \"%s\" (\n    id INTEGER PRIMARY KEY%s\n);\n\n-- down\nDROP TABLE \"%s\";\n" table
    (String.concat "" (List.map (fun f -> Printf.sprintf ",\n    \"%s\" %s" f.name (sql_type f.kind)) fields)) table

let kind_of name ty =
  let has w = Http.find ty w 0 <> None in
  if has "BOOL" then "bool" else if has "INT" then "int" else if has "REAL" || has "FLOA" || has "DOUB" || has "NUM" || has "DEC" then "float"
  else if ty = "DATE" then "date" else if name = "email" then "email" else "string"

(** Columns that decide who may do what: a form that everybody may send must not set them *)
let decides = [ "role"; "roles"; "is_admin"; "is_staff"; "is_superuser"; "admin"; "permissions" ]

(** The fields of a table that is there: its columns (Studio's db/tables shape), but id; and those that are left out, with
    the reason: one whose name OCaml can't take, bytes, a secret's (Studio masks them too), and one that decides who may do what. named: the fields the
    developer gave, which are taken as they are. A column with "big" has whole numbers past 2^53. Fails when the table has
    no id to find a row by. *)
let of_table ?named table (cols : Json.t list) =
  let str c k = Json.get_string c k and is c k = Json.get c k = Some (Bool true) in
  let keys = List.filter (fun c -> is c "pk") cols in
  (match keys with
   | [ c ] when String.lowercase_ascii (str c "name") = "id" && String.uppercase_ascii (str c "type") = "INTEGER" -> ()
   | _ -> failwith (Printf.sprintf "The table %s has no column id INTEGER PRIMARY KEY, and the page finds its rows by it" table));
  if List.exists (fun c -> is c "big") keys then
    failwith (Printf.sprintf "The table %s has ids past 9007199254740991, which a browser rounds: the page would change or delete another row" table);
  let cols = List.filter (fun c -> String.lowercase_ascii (str c "name") <> "id") cols in
  let default c = match Json.get c "default" with None | Some Null -> false | Some _ -> true in
  let field c kind = { name = str c "name"; kind = (if kind = "int" && is c "big" then "long" else kind); null = is c "nullable"; needed = not (default c); short = false } in
  let left c why =
    (str c "name", why ^ if is c "nullable" || default c then "" else ". It is NOT NULL and has no default: a new row can't be saved before save_... gives it a value") in
  match named with
  | Some l ->
      let fields = List.map (fun (n, kind) ->
          match List.find_opt (fun c -> str c "name" = n) cols with
          | Some c -> field c kind
          | None -> failwith (Printf.sprintf "The table %s is there already and has no column %s: add it with a migration first" table n)) l in
      (fields, List.filter_map (fun c -> if List.mem_assoc (str c "name") l || is c "nullable" || default c then None else Some (left c "not named")) cols)
  | None ->
      let sort c =
        let n = str c "name" and ty = String.uppercase_ascii (str c "type") in
        if not (is_name n) || n = "_" then Either.Right (left c "its name isn't one for a field (small letters, digits and _)")
        else if Mask.sensitive n then Right (left c "its name is a secret's. To have it in the page, name it in the fields")
        else if List.mem n decides then Right (left c "it decides who may do what. To have it in the page, name it in the fields")
        else if Http.find ty "BLOB" 0 <> None then Right (left c "it holds bytes")
        else Left (field c (kind_of n ty)) in
      List.partition_map sort cols

type made = { path : string; component : string; table : string; route : string; left : (string * string) list; migration : string (* "" for a table that is there *) }

(* A page of the generator's that is written anew keeps what made its table: on another computer nothing else does *)
let kept_making path =
  match In_channel.with_open_bin path In_channel.input_all with
  | exception Sys_error _ -> ""
  | text -> (
      match Http.find text "let () =\n  Sql.migrate\n" 0 with
      | None -> ""
      | Some i -> ( match Http.find text "\n\n" i with Some e -> String.sub text i (e - i) | None -> ""))

(** Writes ui/pages/<table>.lyno or .lml (pages: lyn.json's "pages"). columns: those of the table, when it is there. *)
let generate ~pages ~table ?columns ?fields ~virtual_ ~access ?(overwrite = "tick \"overwrite\" to replace it") ~force () =
  let component = component_of table in
  let path = Source_file.target ~ext:App.it.extension pages table in
  (match Unix.lstat path with
   | { st_kind = S_LNK; _ } -> failwith (path ^ " is a symbolic link; not writing through it")
   | _ -> if not force then failwith (Printf.sprintf "%s is there already (%s)" path overwrite)
   | exception Unix.Unix_error (ENOENT, _, _) -> ());
  let named = match fields with Some (_ :: _ as f) -> Some f | _ -> None in
  let fields, left, made =
    match columns with
    | Some c -> let f, l = of_table ?named table c in (f, l, kept_making path)
    | None -> (List.map new_field (Option.value ~default:[ ("name", "string") ] named), [], "")
  in
  let text = page ~file:("ui/pages/" ^ Filename.basename path) ~table ~component ~fields ~virtual_ ~access ~made ~left in
  Sql.mkdir pages;
  let migration = if columns <> None then "" else Migration_file.write App.it.migrations ("create_" ^ table) (making table fields) in
  Out_channel.with_open_bin path (fun oc -> output_string oc text);
  { path; component = Ui_kit.module_path pages ^ "." ^ String.capitalize_ascii table ^ "." ^ component; table; route = "/" ^ table; left; migration }
