(** Admin panels: [@admin group="Shop", title="Orders"] [@permission "orders.see"] let orders ?search () = Admin.table ...
    They are at /_lyn/admin, for who passes the panel's own guard, in development too. *)

type view =
  | Stats of (string * string) list
  | Table of string list * string list list
  | Chart of (string * float) list
  | Text of string
  | Done of string

let stats l = Stats l
let table columns rows = Table (columns, rows)
let chart l = Chart l
let text s = Text s
let done_ s = Done s

type panel = { name : string; group : string; action : bool; title : string; order : int; guards : Guard.t list; params : (string * string * bool) list; run : Http.Request.t -> view }

let panels : panel list ref = ref []
let add name ~group ~kind ~title ~order ~guards ~params run =
  panels := List.sort (fun a b -> compare (a.group, a.order, a.title) (b.group, b.order, b.title)) ({ name; group; action = kind = "action"; title; order; guards; params; run } :: !panels)

let passes p =
  List.for_all (function Guard.Auth -> Auth.current () <> None | Permission x -> Auth.allowed x | Role _ | Rate _ | Public -> true) p.guards
  && match List.filter_map (function Guard.Role r -> Some r | _ -> None) p.guards with [] -> true | l -> List.exists Auth.has_role l

let show = function
  | Stats l -> "<dl>" ^ String.concat "" (List.map (fun (k, v) -> Printf.sprintf "<div><dt>%s</dt><dd>%s</dd></div>" (Html.escape k) (Html.escape v)) l) ^ "</dl>"
  | Table (c, r) -> Look.table c r
  | Chart l ->
      let most = List.fold_left (fun m (_, v) -> Float.max m v) 1e-9 l in
      "<table><tbody>" ^ String.concat "" (List.map (fun (k, v) -> Printf.sprintf "<tr><th>%s</th><td style=\"width:70%%\"><div class=\"bar\" style=\"width:%.1f%%\"></div></td><td>%s</td></tr>" (Html.escape k) (Float.max 0. (v /. most *. 100.)) (Html.escape (Ui.float_text v))) l) ^ "</tbody></table>"
  | Text s -> "<pre>" ^ Html.escape s ^ "</pre>"
  | Done s -> "<p class=\"note\">" ^ Html.escape s ^ "</p>"

let form p (r : Http.Request.t) given =
  if p.params = [] && not p.action then ""
  else
    Printf.sprintf "<form method=\"%s\" action=\"%s\">" (if p.action then "post" else "get") (Html.escape r.path)
    ^ String.concat ""
        (List.map
           (fun (n, kind, needed) ->
             Printf.sprintf "<label>%s<input name=\"%s\" value=\"%s\"%s%s></label>" (Html.escape n) (Html.escape n)
               (Html.escape (Option.value ~default:"" (List.assoc_opt n given)))
               (match kind with "int" -> " type=\"number\"" | "float" -> " type=\"number\" step=\"any\"" | _ -> "")
               (if needed then " required" else ""))
           p.params)
    ^ Printf.sprintf "<button>%s</button></form>" (if p.action then Html.escape p.title else "Show")

let answer (r : Http.Request.t) =
  let mine = List.filter passes !panels in
  let url p = "/_lyn/admin/" ^ p.name in
  let groups = List.sort_uniq compare (List.map (fun p -> p.group) mine) in
  let menu = List.map (fun g -> (g, List.filter_map (fun p -> if p.group = g then Some (p.title, url p) else None) mine)) groups in
  let page = Look.page ~name:(App.it.title ^ " admin") ~menu ~here:r.path in
  if mine = [] then match Auth.current () with None -> raise (Fail.Denied (401, Auth.sign_in)) | Some _ -> raise Fail.Not_found_page
  else if r.path = "/_lyn/admin" then page "Admin" "<p>Choose a panel.</p>"
  else
    match List.find_opt (fun p -> url p = r.path) mine with
    | None -> raise Fail.Not_found_page
    | Some p -> (
        Guard.check p.name p.guards;
        let sent = r.meth = "POST" in
        if sent && (Request.cross_site r || not p.action) then raise (Fail.Denied (403, "This has to come from the site itself"));
        let given = if sent then fst (Http.Request.form r) else r.query in
        let given = List.filter (fun (n, _) -> List.exists (fun (m, _, _) -> m = n) p.params) given in
        let head = form p r given in
        if p.action && not sent then page p.title head
        else
          (* an empty field is one that wasn't filled in *)
          match p.run { r with params = []; query = List.filter (fun (_, v) -> v <> "") given } with
          | v -> page p.title (head ^ show v)
          | exception Fail.Refused m -> page ~status:422 p.title (head ^ "<p class=\"note bad\">" ^ Html.escape m ^ "</p>")
          | exception Fail.Not_found_page -> page ~status:422 p.title (head ^ "<p class=\"note bad\">A field is missing, or isn't the number it should be</p>"))
