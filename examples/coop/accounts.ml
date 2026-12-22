(* Who can sign in: everybody on the list of members, applicants too *)
let user r = Auth.user ~id:(string_of_int (Sql.int r "id")) ~name:(Sql.text r "name") ~email:(Sql.text r "email") ~role:(Sql.text r "role") ()
let () = Auth.users (fun id -> Sql.one "SELECT * FROM members WHERE id = ? AND NOT gone" [ `Text id ] user)

(* Who Studio and the Admin Console show, and how the console's own sign-in page checks a password *)
let () = Auth.accounts (fun () -> Sql.all "SELECT * FROM members WHERE NOT gone ORDER BY id LIMIT 200" [] user)
let () =
  Admin.authenticate (fun ~email ~password ->
      let found = Sql.one "SELECT * FROM members WHERE email = ? AND NOT gone" [ `Text (String.lowercase_ascii (String.trim email)) ] (fun r -> (user r, Sql.text r "hash")) in
      if Auth.check password (Option.map snd found) then Option.map fst found else None)

type person = { name : string; title : string; address : string }

let demo () = Sql.all "SELECT * FROM members WHERE id <= 6 AND NOT gone ORDER BY id" [] (fun r -> { name = Sql.text r "name"; title = Sql.text r "title"; address = Sql.text r "email" })

let my_id () = int_of_string (Auth.need_user ()).id
let my_name () = (Auth.need_user ()).name

(* What somebody sees of themselves *)
type me = { id : int; code : string; name : string; title : string; capital : int; savings : int; deposit : int; points : int; pledge : int }

let me () =
  Option.get (Sql.one "SELECT * FROM members WHERE id = ?" [ `Int (my_id ()) ] (fun r ->
      { id = Sql.int r "id"; code = Sql.text r "code"; name = Sql.text r "name"; title = Sql.text r "title"; capital = Sql.int r "capital"; savings = Sql.int r "savings"; deposit = Sql.int r "deposit"; points = Sql.int r "points"; pledge = Sql.int r "pledge" }))

(* Members who take part: not the applicants, not who left *)
let active id = Sql.count "SELECT count(*) FROM members WHERE id = ? AND role <> 'pending' AND NOT gone" [ `Int id ] = 1
let name_of id = match Sql.one "SELECT name FROM members WHERE id = ?" [ `Int id ] (fun r -> Sql.text r "name") with Some n -> n | None -> refuse "There is no such member"
let others () = Sql.all "SELECT id, name, code FROM members WHERE role <> 'pending' AND NOT gone AND id <> ? ORDER BY name" [ `Int (my_id ()) ] (fun r -> (Sql.int r "id", Sql.text r "name" ^ " (" ^ Sql.text r "code" ^ ")"))
