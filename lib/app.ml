(** What lyn.json says, for the running app *)

type t = {
  mutable name : string; mutable version : string; mutable lang : string; mutable title : string; mutable styles : string list; mutable scripts : string list;
  mutable icon : string; mutable login : string; mutable spa : bool; mutable public : string; mutable head : string; mutable host : string; mutable port : int;
}

let it = { name = "app"; version = "0"; lang = "en"; title = ""; styles = []; scripts = []; icon = ""; login = ""; spa = true; public = "public"; head = ""; host = "127.0.0.1"; port = 8000 }

let set (j : Json.t) =
  let s ?default k = Json.get_string ?default j k in
  let list k = List.filter_map Json.as_string (Json.get_array j k) in
  it.name <- s ~default:"app" "name"; it.version <- s ~default:"0" "version"; it.lang <- s ~default:"en" "lang";
  it.title <- s ~default:it.name "title"; it.styles <- list "styles"; it.scripts <- list "scripts"; it.icon <- s "icon"; it.login <- s "login";
  it.spa <- s ~default:"spa" "navigation" <> "full"; it.public <- s ~default:"public" "public"; it.head <- s "head";
  it.host <- s ~default:"127.0.0.1" "host"; it.port <- Json.get_int ~default:8000 j "port";
  Auth.roles := List.map (fun (r, v) -> (r, match v with Json.Arr l -> List.filter_map Json.as_string l | _ -> [])) (match Json.get j "roles" with Some (Obj l) -> l | _ -> [])

(** Before the app's own code runs: its settings *)
let start text =
  (match Sys.getenv_opt "LYN_ROOT" with Some d -> Sys.chdir d | None -> ());
  if Sys.getenv_opt "LYN_SOCKET" <> Some "1" then Config.fallback := "production";
  if Sys.file_exists ".env" then Config.load ".env";
  match Json.parse text with Ok j -> set j | Error e -> failwith ("lyn.json: " ^ e)
