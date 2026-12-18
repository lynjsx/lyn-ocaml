(* What is on the board, as records that go to the browser too *)
open Accounts

type project = { id : int; code : string; name : string; color : string; left : int }
type column = { id : int; name : string; color : string; most : int; finished : bool; before : int; after : int }
type task = {
  id : int; col : int; sprint : int; code : string; title : string; priority : string; kind : string; points : int;
  assignee : int; who : string; who_color : string; due : string; labels : string list;
  checks : int; checked : int; comments : int; files : int;
}
type sprint = { id : int; name : string; goal : string; status : string; first : string; last : string }
type board = { project : project; columns : column list; sprints : sprint list; people : person list; tasks : task list }

type check = { id : int; text : string; ticked : bool }
type comment = { id : int; author : string; text : string; time : string }
type file = { id : int; name : string; size : int }
type detail = { task : task; description : string; checklist : check list; discussion : comment list; attached : file list }

let priorities = [ "urgent"; "high"; "medium"; "low" ]
let kinds = [ "feature"; "bug"; "chore"; "spike"; "security" ]

let project r : project = { id = Sql.int r "id"; code = Sql.text r "code"; name = Sql.text r "name"; color = Sql.text r "color"; left = Sql.int r "left_" }
let projects_sql = "SELECT p.*, (SELECT count(*) FROM tasks t JOIN columns c ON c.id = t.col WHERE t.project = p.id AND NOT c.done) AS left_ FROM projects p"
let projects () = Sql.all (projects_sql ^ " ORDER BY p.id") [] project
let project_of code = match Sql.one (projects_sql ^ " WHERE p.code = ?") [ `Text code ] project with Some p -> p | None -> Page.not_found ()

let labels text = List.filter (( <> ) "") (List.map String.trim (String.split_on_char ',' text))

let task r : task =
  { id = Sql.int r "id"; col = Sql.int r "col"; sprint = Sql.int r "sprint"; code = Sql.text r "code"; title = Sql.text r "title"; priority = Sql.text r "priority"; kind = Sql.text r "kind";
    points = Sql.int r "points"; assignee = Sql.int r "assignee"; who = Sql.text r "who"; who_color = Sql.text r "who_color"; due = Sql.text r "due"; labels = labels (Sql.text r "labels");
    checks = Sql.int r "checks"; checked = Sql.int r "checked"; comments = Sql.int r "comments"; files = Sql.int r "files" }

let tasks_sql =
  "SELECT t.*, coalesce(u.name, 'Unassigned') AS who, coalesce(u.color, '#64748b') AS who_color,
     (SELECT count(*) FROM checks WHERE task = t.id) AS checks, (SELECT count(*) FROM checks WHERE task = t.id AND finished) AS checked,
     (SELECT count(*) FROM comments WHERE task = t.id) AS comments, (SELECT count(*) FROM files WHERE task = t.id) AS files
   FROM tasks t LEFT JOIN users u ON u.id = t.assignee "

let find id = match Sql.one (tasks_sql ^ "WHERE t.id = ?") [ `Int id ] task with Some t -> t | None -> refuse "This task isn't there any more"

let columns_of id =
  let l = Sql.all "SELECT * FROM columns WHERE project = ? ORDER BY place, id" [ `Int id ] (fun r : column ->
      { id = Sql.int r "id"; name = Sql.text r "name"; color = Sql.text r "color"; most = Sql.int r "most"; finished = Sql.bool r "done"; before = 0; after = 0 }) in
  let id_at i = match List.nth_opt l i with Some (c : column) when i >= 0 -> c.id | _ -> 0 in
  List.mapi (fun i (c : column) -> { c with before = (if i = 0 then 0 else id_at (i - 1)); after = id_at (i + 1) }) l

let load code =
  let p = project_of code in
  { project = p; columns = columns_of p.id; people = Accounts.all ();
    sprints = Sql.all "SELECT * FROM sprints WHERE project = ? ORDER BY id DESC" [ `Int p.id ] (fun r : sprint ->
        { id = Sql.int r "id"; name = Sql.text r "name"; goal = Sql.text r "goal"; status = Sql.text r "status"; first = Sql.text r "first"; last = Sql.text r "last" });
    tasks = Sql.all (tasks_sql ^ "WHERE t.project = ? ORDER BY t.place, t.id") [ `Int p.id ] task }

let detail id =
  let t = find id in
  { task = t;
    description = Option.get (Sql.one "SELECT description FROM tasks WHERE id = ?" [ `Int id ] (fun r -> Sql.text r "description"));
    checklist = Sql.all "SELECT * FROM checks WHERE task = ? ORDER BY id" [ `Int id ] (fun r : check -> { id = Sql.int r "id"; text = Sql.text r "text"; ticked = Sql.bool r "finished" });
    discussion = Sql.all "SELECT c.*, u.name FROM comments c JOIN users u ON u.id = c.user WHERE task = ? ORDER BY c.id" [ `Int id ] (fun r : comment ->
        { id = Sql.int r "id"; author = Sql.text r "name"; text = Sql.text r "text"; time = Dates.moment (Sql.int r "at") });
    attached = Sql.all "SELECT * FROM files WHERE task = ? ORDER BY id DESC" [ `Int id ] (fun r : file -> { id = Sql.int r "id"; name = Sql.text r "name"; size = Sql.int r "size" }) }

(* ---- worked out from a board, on the server and in the browser ---- *)

let in_column (tasks : task list) col = List.filter (fun (t : task) -> t.col = col) tasks
let points (tasks : task list) = List.fold_left (fun n (t : task) -> n + t.points) 0 tasks
let full (c : column) count = c.most > 0 && count > c.most
let active b = match List.find_opt (fun (s : sprint) -> s.status = "active") b.sprints with Some s -> s.id | None -> 0
let finished b = List.filter (fun (t : task) -> List.exists (fun (c : column) -> c.finished && c.id = t.col) b.columns) b.tasks
let too_full b = List.length (List.filter (fun (c : column) -> full c (List.length (in_column b.tasks c.id))) b.columns)
let percent part whole = if whole = 0 then 0 else int_of_float (Float.round (float_of_int (100 * part) /. float_of_int whole))
