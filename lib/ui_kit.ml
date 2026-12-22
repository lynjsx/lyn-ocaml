(** The UI kit: components Studio puts into an app's ui/components (lib/kit/*.lyno), and shareable bundles
    (lyn-ui/v1 JSON) of one component, to give to another app. *)

type kit = { name : string; version : string; category : string; description : string; tags : string list; source : string }

let catalog =
  [ { name = "DataTable"; version = "1.0.0"; category = "Data"; description = "A table with live search, sorting by any column, row selection, a per-page choice and pages.";
      tags = [ "table"; "list"; "sort"; "search"; "pagination" ]; source = Kit_files.data_table };
    { name = "Pagination"; version = "1.0.0"; category = "Navigation"; description = "A page bar with Prev/Next, the first and last page, gaps, and a \"Showing 21–40 of 95\" summary; plain links.";
      tags = [ "pagination"; "pages"; "navigation" ]; source = Kit_files.pagination };
    { name = "VirtualList"; version = "1.0.0"; category = "Data"; description = "A list of 10,000 rows and more that puts only the rows in view (and a few more) into the page.";
      tags = [ "virtual"; "list"; "performance"; "scroll" ]; source = Kit_files.virtual_list };
    { name = "CrudPanel"; version = "1.0.0"; category = "CRUD"; description = "Create, read, update and delete rows: a table with search and pages, and a form; onSave and onDelete keep them.";
      tags = [ "crud"; "form"; "table"; "admin" ]; source = Kit_files.crud_panel } ]

(** "DataTable" is data_table: the file's name, which is the module's *)
let file_name name =
  let b = Buffer.create (String.length name + 4) in
  String.iteri
    (fun i c ->
      match c with
      | 'A' .. 'Z' -> if i > 0 && (match name.[i - 1] with 'a' .. 'z' | '0' .. '9' -> true | _ -> false) then Buffer.add_char b '_'; Buffer.add_char b (Char.lowercase_ascii c)
      | c -> Buffer.add_char b c)
    name;
  Buffer.contents b

(** A component's name: letters, digits and _, a capital first *)
let clean_name raw =
  let raw = String.trim raw in
  if Http.find raw "/" 0 <> None || Http.find raw "\\" 0 <> None || Http.find raw ".." 0 <> None then failwith (Printf.sprintf "Invalid component name: '%s'" raw);
  let s = String.concat "" (List.map (String.make 1) (List.filter (fun c -> match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false) (List.init (String.length raw) (String.get raw)))) in
  if s = "" || not (match s.[0] with 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false) then failwith (Printf.sprintf "Invalid component name: '%s'" raw);
  String.capitalize_ascii s

let target dir name = Filename.concat dir (file_name (clean_name name) ^ ".lyno")

(** "ui/components" is the module Ui.Components *)
let module_path dir =
  String.concat "." (List.map (fun s -> String.capitalize_ascii (String.map (fun c -> if c = '-' then '_' else c) s)) (List.filter (fun s -> s <> "" && s <> ".") (String.split_on_char '/' dir)))

(** Writes a component, never through a symbolic link *)
(* two writes at once (the button pressed twice) one after the other: the second sees the first's file *)
let writing = Mutex.create ()

let write ~force path text =
  Ctx.locked writing @@ fun () ->
  (match Unix.lstat path with
   | { st_kind = S_LNK; _ } -> failwith (path ^ " is a symbolic link; not writing through it")
   | _ -> if not force then failwith (Printf.sprintf "Component already exists: %s (tick \"overwrite\" to replace it)" path)
   | exception Unix.Unix_error (ENOENT, _, _) -> ());
  Sql.mkdir (Filename.dirname path);
  let tmp = path ^ ".new" in
  Out_channel.with_open_bin tmp (fun oc -> output_string oc text);
  Sys.rename tmp path

let add ~force dir name =
  match List.find_opt (fun k -> String.lowercase_ascii k.name = String.lowercase_ascii (String.trim name)) catalog with
  | None -> failwith (Printf.sprintf "There is no component %s in the kit: %s" name (String.concat ", " (List.map (fun k -> k.name) catalog)))
  | Some k ->
      let path = target dir k.name in
      write ~force path k.source;
      path

(** The components a file defines: `let Name` at the start of a line *)
let components_in source =
  List.filter_map
    (fun l ->
      if String.starts_with ~prefix:"let " l && String.length l > 4 && (match l.[4] with 'A' .. 'Z' -> true | _ -> false) then
        let rest = String.sub l 4 (String.length l - 4) in
        let n = ref 0 in
        while !n < String.length rest && (match rest.[!n] with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> true | _ -> false) do incr n done;
        Some (String.sub rest 0 !n)
      else None)
    (String.split_on_char '\n' source)

let schema = "lyn-ui/v1"

let export ~file ?name ?(version = "1.0.0") ?(author = "") ?description () : Json.t =
  let source = In_channel.with_open_bin file In_channel.input_all in
  let comps = components_in source in
  if comps = [] then failwith ("No Lyn components found in " ^ file);
  let name = clean_name (match name with Some n -> n | None -> List.hd comps) in
  Obj
    [ ("schema", Str schema); ("name", Str name); ("version", Str version); ("description", Str (match description with Some d -> d | None -> Printf.sprintf "Shareable Lyn UI component (%s)" name));
      ("author", Str author); ("license", Str "MIT"); ("tags", Arr [ Str "lyn-ui"; Str "ocaml" ]); ("language", Str "ocaml"); ("components", Arr (List.map (fun c -> Json.Str c) comps));
      ("source", Str source) ]

(** Installs a bundle (its JSON text) into dir: the path it wrote. `lyno serve` compiles it as soon as it is there. *)
let install ~force dir text =
  match Json.parse ~max_d:32 text with
  | Error e -> failwith ("Invalid .lyn-ui.json bundle: " ^ e)
  | Ok b ->
      if Json.get b "schema" <> Some (Str schema) then failwith ("Unsupported UI bundle schema (expected " ^ schema ^ ")");
      (match Json.get b "language" with Some (Str l) when l <> "ocaml" -> failwith (Printf.sprintf "This bundle is for Lyn's %s port, not OCaml" l) | _ -> ());
      let name = clean_name (Json.get_string b "name") in
      let source = Json.get_string b "source" in
      if String.trim source = "" then failwith "UI bundle is missing component source";
      if components_in source = [] then failwith "The bundle's source defines no component (let Name ... () = <markup>)";
      let path = target dir name in
      write ~force path source;
      path
