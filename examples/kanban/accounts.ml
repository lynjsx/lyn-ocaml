(* Who can sign in *)
type person = { id : int; name : string; role : string; title : string; color : string; capacity : int }

let person r = { id = Sql.int r "id"; name = Sql.text r "name"; role = Sql.text r "role"; title = Sql.text r "title"; color = Sql.text r "color"; capacity = Sql.int r "capacity" }
let all () = Sql.all "SELECT * FROM users ORDER BY id" [] person
let find id = Sql.one "SELECT * FROM users WHERE id = ?" [ `Int id ] person

let user r = Auth.user ~id:(string_of_int (Sql.int r "id")) ~name:(Sql.text r "name") ~email:(Sql.text r "email") ~role:(Sql.text r "role") ()
let () = Auth.users (fun id -> Sql.one "SELECT * FROM users WHERE id = ?" [ `Text id ] user)

(* Who is asking, as the app knows them *)
let me () = Option.bind (Auth.current ()) (fun u -> find (int_of_string u.id))
let my_id () = int_of_string (Auth.need_user ()).id
let my_name () = (Auth.need_user ()).name

let initials name = String.concat "" (List.filteri (fun i _ -> i < 2) (List.map (fun w -> String.sub w 0 1) (List.filter (( <> ) "") (String.split_on_char ' ' name))))
