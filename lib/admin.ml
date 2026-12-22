(** Admin panels: functions the Admin Console at /_lyn/admin shows and runs.

      [@admin group="Shop", title="Orders", view="table"] [@permission "orders.see"]
      let orders ?search () = Admin.table [ "Number"; "Total" ] (...)

    Their labelled parameters are the form's fields; what they give is shown by its kind: a table, numbers, a chart,
    a text or a message. *)

type view =
  | Stats of (string * string) list
  | Table of string list * string list list
  | Chart of (string * float) list
  | Text of string
  | Done of string
  | Detail of (string * string) list
  | Json of Json.t

let stats l = Stats l
let table columns rows = Table (columns, rows)
let chart l = Chart l
let text s = Text s
let done_ s = Done s
let detail l = Detail l
let json j = Json j

(** What the console shows of a view: the result of `api/invoke` *)
let to_json : view -> Json.t = function
  | Stats l -> Obj (List.map (fun (k, v) -> (k, Json.Str v)) l)
  | Table (cols, rows) ->
      Arr
        (List.map
           (fun row ->
             let rec pair cs vs = match (cs, vs) with c :: cs, v :: vs -> (c, Json.Str v) :: pair cs vs | c :: cs, [] -> (c, Json.Str "") :: pair cs [] | [], _ -> [] in
             Json.Obj (pair cols row))
           rows)
  | Chart l -> Arr (List.map (fun (k, v) -> Json.Obj [ ("label", Str k); ("value", Float v) ]) l)
  | Text s -> Str s
  | Done s -> Obj [ ("message", Str s) ]
  | Detail l -> Obj (List.map (fun (k, v) -> (k, Json.Str v)) l)
  | Json j -> j

(** The kinds of panel the console knows *)
let views = [ "table"; "stats"; "chart"; "log"; "detail"; "form"; "import"; "action"; "custom" ]

type param = { pname : string; ptype : string; required : bool }

type panel = {
  id : string;
  fn : string;
  group : string;
  view : string;
  title : string;
  description : string;
  icon : string;
  confirm : string;
  columns : string list;
  order : int;
  guards : Guard.t list;
  params : param list;
  source : string;
  discovery : string;
  run : Http.Request.t -> view;
}

let panels : panel list ref = ref []

let sort () = panels := List.sort (fun a b -> compare (a.order, String.lowercase_ascii a.title, a.id) (b.order, String.lowercase_ascii b.title, b.id)) !panels

(** A panel the compiler found: [@admin ...] *)
let add name ~group ~kind ~title ~order ~guards ~params ?(view = "") ?(description = "") ?(icon = "") ?(confirm = "") ?(columns = []) ?(source = "") run =
  let view = if List.mem view views then view else if kind = "action" then "action" else "custom" in
  let params = List.map (fun (pname, ptype, required) -> { pname; ptype; required }) params in
  panels :=
    { id = "admin_rpc:" ^ name; fn = name; group; view; title; description; icon; confirm; columns; order; guards; params; source; discovery = "attribute"; run }
    :: List.filter (fun p -> p.id <> "admin_rpc:" ^ name) !panels;
  sort ()

(** A panel made in code, without [@admin]:

      let () = Admin.register "orders.export" ~group:"Shop" ~title:"Export" ~permission:"orders.see" (fun args -> ...)

    args are the form's fields, by name. *)
let register id ~group ~title ?(view = "custom") ?(description = "") ?(icon = "") ?(confirm = "") ?(columns = []) ?(order = 100) ?permission ?role
    ?(params = []) (run : (string * string) list -> view) =
  let guards = (match permission with Some p -> [ Guard.Permission p ] | None -> []) @ match role with Some r -> [ Guard.Role r ] | None -> [] in
  if guards = [] then raise (Invalid_argument (Printf.sprintf "Admin.register %S: say who may use it, ~permission:\"...\" or ~role:\"...\"" id));
  let params = List.map (fun (pname, ptype, required) -> { pname; ptype; required }) params in
  panels :=
    { id = "registered:" ^ id; fn = id; group; view = (if List.mem view views then view else "custom"); title; description; icon; confirm; columns; order; guards; params;
      source = ""; discovery = "registered"; run = (fun r -> run r.Http.Request.query) }
    :: List.filter (fun p -> p.id <> "registered:" ^ id) !panels;
  sort ()

type group_info = { gname : string; gicon : string; gorder : int option; gdescription : string }

let groups_info : (string * group_info) list ref = ref []

(** How a group looks in the console's menu: let () = Admin.group "Shop" ~icon:"cart" ~order:1 ~description:"..." () *)
let group name ?(icon = "") ?order ?(description = "") () =
  groups_info := (String.lowercase_ascii name, { gname = name; gicon = icon; gorder = order; gdescription = description }) :: List.remove_assoc (String.lowercase_ascii name) !groups_info

(** Whether who is signed in passes a panel's own guards *)
let passes p =
  List.for_all (function Guard.Auth -> Auth.current () <> None | Permission x -> Auth.allowed x | Role _ | Rate _ | Public -> true) p.guards
  && match List.filter_map (function Guard.Role r -> Some r | _ -> None) p.guards with [] -> true | l -> List.exists Auth.has_role l

(* ---- CSV, for import panels ---- *)

(** The rows of a CSV text, the first one being the names of the columns: [("name", "Ada"); ("email", "...")] each.
    Quotes ("a, b"), doubled quotes and line ends inside quotes are understood. *)
let csv (text : string) : (string * string) list list =
  let n = String.length text in
  let rows = ref [] and row = ref [] and cell = Buffer.create 64 in
  let end_cell () = row := Buffer.contents cell :: !row; Buffer.clear cell in
  let end_row () = end_cell (); (match List.rev !row with [ "" ] -> () | r -> rows := r :: !rows); row := [] in
  let rec go i quoted =
    if i >= n then (if Buffer.length cell > 0 || !row <> [] then end_row ())
    else
      let c = text.[i] in
      if quoted then
        if c = '"' then if i + 1 < n && text.[i + 1] = '"' then (Buffer.add_char cell '"'; go (i + 2) true) else go (i + 1) false
        else (Buffer.add_char cell c; go (i + 1) true)
      else
        match c with
        | '"' when Buffer.length cell = 0 -> go (i + 1) true
        | ',' -> end_cell (); go (i + 1) false
        | '\r' -> go (i + 1) false
        | '\n' -> end_row (); go (i + 1) false
        | c -> Buffer.add_char cell c; go (i + 1) false
  in
  (* a byte order mark isn't part of the first name *)
  go (if n >= 3 && String.sub text 0 3 = "\xEF\xBB\xBF" then 3 else 0) false;
  match List.rev !rows with
  | [] -> []
  | head :: rest ->
      let head = List.map String.trim head in
      List.map
        (fun r ->
          let rec pair h v = match (h, v) with h :: hs, v :: vs -> (h, v) :: pair hs vs | h :: hs, [] -> (h, "") :: pair hs [] | [], _ -> [] in
          pair head r)
        rest

(* ---- who may open the console ---- *)

(** A guard of your own: only a request it gives true for is let in, and nothing else is asked.
      let () = Admin.protect (fun r -> Request.header r "x-office" = Some "1") *)
let guard : (Http.Request.t -> bool) option ref = ref None
let protect f = guard := Some f

(** How the console's own sign-in page checks an account, when the app's users aren't in a `users` table:
      let () = Admin.authenticate (fun ~email ~password -> ... Some user or None) *)
let authenticator : (email:string -> password:string -> Auth.user option) option ref = ref None
let authenticate f = authenticator := Some f

(** Host names the console answers to besides localhost, as LYN_ADMIN_HOSTS does *)
let hosts : string list ref = ref []
let allow_hosts l = hosts := l
