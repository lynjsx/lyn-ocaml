let person id = Option.get (Auth.find id)
let admin () = person "1" and lead () = person "2" and developer () = person "3" and viewer () = person "6"

let () = Test.case "a task moves before another one" (fun () ->
  Test.as_user (developer ()) (fun () -> Test.inside (fun () ->
    let b = Board.load "SFL" in
    let todo = List.nth b.columns 1 and first = List.hd b.tasks in
    let before = (List.hd (Board.in_column b.tasks todo.id)).id in
    ignore (Ui.Actions.Tasks.move_task first.id todo.id before);
    Test.same (List.map (fun (t : Board.task) -> t.id) (List.filteri (fun i _ -> i < 2) (Board.in_column (Board.load "SFL").tasks todo.id))) [ first.id; before ];
    let other = List.hd (Board.load "API").columns in
    Test.same_text (Test.refused (fun () -> Ui.Actions.Tasks.move_task first.id other.id 0)) "This column isn't on the board")))

let () = Test.case "a project has one active sprint" (fun () ->
  Test.as_user (lead ()) (fun () -> Test.inside (fun () ->
    Test.same_text (Test.refused (fun () -> Ui.Actions.Sprints.set_status 3 "active")) "Complete the active sprint first";
    Ui.Actions.Sprints.set_status 2 "completed";
    Ui.Actions.Sprints.set_status 3 "active";
    Test.same (Board.active (Board.load "SFL")) 3)))
