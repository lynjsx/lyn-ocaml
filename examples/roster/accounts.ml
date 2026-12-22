(* Who can sign in: employees who are active *)
let user r = Auth.user ~id:(string_of_int (Sql.int r "id")) ~name:(Sql.text r "name") ~email:(Sql.text r "email") ~role:(Sql.text r "role") ()
let () = Auth.users (fun id -> Sql.one "SELECT * FROM employees WHERE id = ? AND active" [ `Text id ] user)

(* Who Studio and the Admin Console show, and how the console's own sign-in page checks a password *)
let () = Auth.accounts (fun () -> Sql.all "SELECT * FROM employees WHERE active ORDER BY id LIMIT 200" [] user)
let () =
  Admin.authenticate (fun ~email ~password ->
      let found = Sql.one "SELECT * FROM employees WHERE email = ? AND active" [ `Text (String.lowercase_ascii (String.trim email)) ] (fun r -> (user r, Sql.text r "hash")) in
      if Auth.check password (Option.map snd found) then Option.map fst found else None)

type person = { name : string; role : string; title : string; address : string }

let demo () =
  Sql.all "SELECT * FROM employees WHERE active ORDER BY id LIMIT 6" [] (fun r -> { name = Sql.text r "name"; role = Sql.text r "role"; title = Sql.text r "title"; address = Sql.text r "email" })

let my_id () = int_of_string (Auth.need_user ()).id
let my_name () = (Auth.need_user ()).name
let title () = Option.value ~default:"" (Sql.one "SELECT title FROM employees WHERE id = ?" [ `Int (my_id ()) ] (fun r -> Sql.text r "title"))
let initials name = String.concat "" (List.filteri (fun i _ -> i < 2) (List.map (fun w -> String.sub w 0 1) (List.filter (( <> ) "") (String.split_on_char ' ' name))))
