(** `lyno make:page`, `make:component`, `make:migration` and `make:crud` *)

let is_letter c = match c with 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false
let is_word c = is_letter c || match c with '0' .. '9' | '_' -> true | _ -> false

(** "price-list" and "price_list" are "PriceList" *)
let camel s = String.concat "" (List.map String.capitalize_ascii (List.filter (( <> ) "") (String.split_on_char '_' (String.map (fun c -> if is_word c then c else '_') s))))

(** A part of a page's address: price-list, or [id] for a value *)
let part s =
  let n = String.length s in
  if n > 2 && s.[0] = '[' && s.[n - 1] = ']' then
    let v = String.sub s 1 (n - 2) in
    if is_letter v.[0] && String.for_all is_word v && Lexer.find v 0 "__" = None then Some (`Value (String.uncapitalize_ascii v)) else None
  else if n > 0 && is_letter s.[0] && String.for_all (fun c -> is_word c || c = '-') s && Lexer.find (String.map (fun c -> if c = '-' then '_' else c) s) 0 "__" = None then Some (`Name s)
  else None

let page name =
  let parts = List.map part (String.split_on_char '/' name) in
  if String.length name > 200 || List.mem None parts then failwith (Printf.sprintf "%S isn't a page's name: letters, digits, - and _, as in about, shop/price-list or teas/[id]" name);
  let parts = List.map Option.get parts in
  (* the file is a module, so its name has _ for - *)
  let file = String.concat "/" (List.map (function `Name s -> String.map (fun c -> if c = '-' then '_' else c) s | `Value v -> "by_" ^ v) parts) in
  let address = String.concat "/" (List.map (function `Name s -> s | `Value v -> ":" ^ v) parts) in
  let values = List.filter_map (function `Value v -> Some v | _ -> None) parts in
  let last = match List.nth parts (List.length parts - 1) with `Name s -> s | `Value v -> v in
  let title = String.capitalize_ascii (String.map (fun c -> if c = '-' || c = '_' then ' ' else c) last) in
  (file, Printf.sprintf "[@route \"GET\", \"/%s\"]\nlet %s %s() =\n  Page.title %S;\n  <section>\n    <h1>%s%s</h1>\n  </section>\n" address
           (camel (String.concat "_" (List.map (function `Name s | `Value s -> s) parts)))
           (String.concat "" (List.map (fun v -> Printf.sprintf "~%s " v) values)) title title (String.concat "" (List.map (fun v -> Printf.sprintf " {%s}" v) values)))

let component name =
  (match part name with
   | Some (`Name _) when String.length name < 100 -> ()
   | _ -> failwith (Printf.sprintf "%S isn't a component's name: letters, digits, - and _, as in PriceTag" name));
  (Lyn.Ui_kit.file_name (camel name), Printf.sprintf "let %s ~children () =\n  <div>{children}</div>\n" (camel name))

let write dir (file, text) =
  let p = Lyn.Source_file.target ~ext:Lyn.App.it.extension dir file in
  if Sys.file_exists p then failwith (p ^ " is already there");
  Lyn.Sql.mkdir (Filename.dirname p);
  Out_channel.with_open_bin p (fun oc -> output_string oc text);
  Printf.printf "Made %s\n" p

let file what name =
  match what with
  | "make:page" -> write Lyn.App.it.pages (page name)
  | "make:component" -> write Lyn.App.it.components (component name)
  | _ -> Printf.printf "Made %s\nWrite what it does. It runs by itself when the app opens its database, or now: %s migrate\n" (Lyn.Migration_file.make Lyn.App.it.migrations name) (Where.tool ())

let crud model ~fields ~virtual_ ~public ~force =
  let app = Lyn.App.it in
  let body : Lyn.Json.t = Obj [ ("fields", Str fields); ("virtual", Bool virtual_); ("public", Bool public); ("auth", Bool (not public)); ("force", Bool force) ] in
  if fields = "" && not (Lyn.Studio.connected () || Lyn.Migrator.files () <> []) then failwith "There is no such table: give its fields, as in name:string price:float";
  let access, made = Lyn.Studio.make_crud ~overwrite:"--force replaces it" ~need_fields:true body model in
  Printf.printf "Made %s%s\n\nNext:\n\n" made.path (if made.migration = "" then "" else " and " ^ made.migration);
  let tool = Where.tool () in
  if made.migration <> "" then Printf.printf "  %s migrate\n" tool;
  Printf.printf "  %s serve\n\nand open http://127.0.0.1:%d%s\n" tool app.port made.route;
  if access = Everybody then print_endline "Everybody may open it, add rows, change and delete them (--public)."
  else (
    Printf.printf "%s may open it, add rows, change and delete them. --public opens it to everybody.\n" (if access = Admins then "It shows the accounts, so only one with the role admin" else "Who is signed in");
    (if app.login = "" then print_endline "lyn.json names no \"login\" page, so nobody can sign in yet. docs/auth.md shows how to add it, or make this page again with --public --force."
     else if List.exists (fun e -> Sys.file_exists (Filename.concat app.pages ("register." ^ e))) Lyn.Source_file.extensions then Printf.printf "Sign up at http://127.0.0.1:%d/register\n" app.port
     else Printf.printf "Sign in at http://127.0.0.1:%d%s\n" app.port app.login);
    if access = Admins then Printf.printf "Then give yourself the role, in Studio's Database tab (http://127.0.0.1:%d/_lyn/studio) with \"Allow write queries\":\n  UPDATE %s SET role = 'admin' WHERE email = 'you@example.com'\n" app.port made.table)
