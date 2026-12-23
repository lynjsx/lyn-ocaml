(** Roles, user groups and permissions made in the Admin Console's Access Control tab, kept in the app's database.
    They add to lyn.json's "roles": a user has the permissions of the role named by their `role` (in lyn.json and in
    the database), and those of the roles of every group they are a member of. *)

let tables_sql =
  "CREATE TABLE IF NOT EXISTS lyn_rbac_permissions (key TEXT PRIMARY KEY, label TEXT NOT NULL, category TEXT NOT NULL, description TEXT NOT NULL DEFAULT '');
   CREATE TABLE IF NOT EXISTS lyn_rbac_roles (id INTEGER PRIMARY KEY AUTOINCREMENT, slug TEXT NOT NULL UNIQUE, name TEXT NOT NULL, description TEXT NOT NULL DEFAULT '');
   CREATE TABLE IF NOT EXISTS lyn_rbac_role_permissions (role_id INTEGER NOT NULL, permission TEXT NOT NULL, PRIMARY KEY (role_id, permission));
   CREATE TABLE IF NOT EXISTS lyn_rbac_groups (id INTEGER PRIMARY KEY AUTOINCREMENT, slug TEXT NOT NULL UNIQUE, name TEXT NOT NULL, description TEXT NOT NULL DEFAULT '');
   CREATE TABLE IF NOT EXISTS lyn_rbac_group_roles (group_id INTEGER NOT NULL, role_id INTEGER NOT NULL, PRIMARY KEY (group_id, role_id));
   CREATE TABLE IF NOT EXISTS lyn_rbac_group_members (group_id INTEGER NOT NULL, user_id TEXT NOT NULL, PRIMARY KEY (group_id, user_id))"

let present = ref false

(** Whether the tables are there. Once they are, that isn't asked again; before, another process may make them. *)
let exists () = !present || (Sql.has_table "lyn_rbac_group_members" && (present := true; true))

(** Makes them: only a change does, never reading *)
let ensure () = if not (exists ()) then (Sql.batch tables_sql; present := true)

let covers grant p =
  grant = "*" || grant = p
  || (String.length grant > 2 && String.ends_with ~suffix:".*" grant && String.length p > String.length grant - 1 && String.starts_with ~prefix:(String.sub grant 0 (String.length grant - 1)) p)

(* ---- names ---- *)

let slugify s =
  let b = Buffer.create (String.length s) in
  String.iter (fun c -> match Char.lowercase_ascii c with ('a' .. 'z' | '0' .. '9') as c -> Buffer.add_char b c | '-' | '_' | '.' as c -> Buffer.add_char b c | _ -> if Buffer.length b > 0 && Buffer.nth b (Buffer.length b - 1) <> '-' then Buffer.add_char b '-') (String.trim s);
  let s = Buffer.contents b in
  let s = if String.ends_with ~suffix:"-" s then String.sub s 0 (String.length s - 1) else s in
  s

let humanize key =
  let parts = String.split_on_char '.' key in
  String.concat " " (List.map (fun p -> String.capitalize_ascii (String.map (fun c -> if c = '_' || c = '-' then ' ' else c) p)) parts)

let category_of key = match String.index_opt key '.' with Some i -> String.capitalize_ascii (String.sub key 0 i) | None -> "General"

let valid_key k = k <> "" && String.length k <= 120 && String.for_all (fun c -> match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '_' | '-' | '*' | ':' -> true | _ -> false) k

let refuse m = raise (Invalid_argument m)

(* ---- what a user has ---- *)

let role_permissions id = Sql.all "SELECT permission FROM lyn_rbac_role_permissions WHERE role_id = ? ORDER BY permission" [ `Int id ] (fun r -> Sql.text r "permission")

(** The database's roles a user has: (role id, how) for the role their `role` names and the roles of their groups *)
let roles_of ~id ~role =
  if not (exists ()) then []
  else
    (* (a role that is gone gives nobody anything: neither its rows nor a new role that gets its number) *)
    let own = Sql.all "SELECT id FROM lyn_rbac_roles WHERE slug = ?" [ `Text (String.lowercase_ascii role) ] (fun r -> (Sql.int r "id", "user role")) in
    let grouped =
      Sql.all "SELECT gr.role_id, g.name FROM lyn_rbac_group_members m JOIN lyn_rbac_group_roles gr ON gr.group_id = m.group_id JOIN lyn_rbac_groups g ON g.id = m.group_id JOIN lyn_rbac_roles r ON r.id = gr.role_id WHERE m.user_id = ?"
        [ `Text id ] (fun r -> (Sql.int r "role_id", "group: " ^ Sql.text r "name"))
    in
    own @ grouped

module Memo = Ctx.Slot (struct type t = (string * string list) list ref let name = "rbac" end)

(** The permissions the database gives a user, worked out once a request *)
let permissions ~id ~role =
  if not (exists ()) then []
  else
    let memo = match Memo.get () with Some m -> m | None -> let m = ref [] in Memo.set m; m in
    let key = id ^ "\000" ^ role in
    match List.assoc_opt key !memo with
    | Some l -> l
    | None ->
        let l = List.sort_uniq compare (List.concat_map (fun (rid, _) -> role_permissions rid) (roles_of ~id ~role)) in
        memo := (key, l) :: !memo;
        l

(* ---- the Access Control tab ---- *)

let custom_permissions () =
  if not (exists ()) then []
  else Sql.all "SELECT * FROM lyn_rbac_permissions ORDER BY key" [] (fun r -> (Sql.text r "key", Sql.text r "label", Sql.text r "category", Sql.text r "description"))

let group_ids_of_role rid = Sql.all "SELECT gr.group_id FROM lyn_rbac_group_roles gr JOIN lyn_rbac_groups g ON g.id = gr.group_id WHERE gr.role_id = ? ORDER BY gr.group_id" [ `Int rid ] (fun r -> Sql.int r "group_id")

let role_json r : Json.t =
  let id = Sql.int r "id" in
  let perms = role_permissions id in
  let gids = group_ids_of_role id in
  Obj
    [ ("id", Json.int id); ("slug", Str (Sql.text r "slug")); ("name", Str (Sql.text r "name")); ("description", Str (Sql.text r "description")); ("isSystem", Bool false);
      ("permissions", Arr (List.map (fun p -> Json.Str p) perms)); ("permissionCount", Json.int (List.length perms)); ("groupIds", Arr (List.map Json.int gids));
      ("groupCount", Json.int (List.length gids)) ]

let roles () : Json.t list = if not (exists ()) then [] else Sql.all "SELECT * FROM lyn_rbac_roles ORDER BY name" [] role_json
let role id = if not (exists ()) then None else Sql.one "SELECT * FROM lyn_rbac_roles WHERE id = ?" [ `Int id ] role_json

let group_json r : Json.t =
  let id = Sql.int r "id" in
  let rids = Sql.all "SELECT gr.role_id FROM lyn_rbac_group_roles gr JOIN lyn_rbac_roles r ON r.id = gr.role_id WHERE gr.group_id = ? ORDER BY gr.role_id" [ `Int id ] (fun r -> Sql.int r "role_id") in
  let mids = Sql.all "SELECT user_id FROM lyn_rbac_group_members WHERE group_id = ? ORDER BY user_id" [ `Int id ] (fun r -> Sql.text r "user_id") in
  let role_objs = List.filter_map (fun rid -> Sql.one "SELECT * FROM lyn_rbac_roles WHERE id = ?" [ `Int rid ] (fun r -> Json.Obj [ ("id", Json.int rid); ("slug", Str (Sql.text r "slug")); ("name", Str (Sql.text r "name")); ("permissionCount", Json.int (List.length (role_permissions rid))) ])) rids in
  let eff = List.sort_uniq compare (List.concat_map role_permissions rids) in
  Obj
    [ ("id", Json.int id); ("slug", Str (Sql.text r "slug")); ("name", Str (Sql.text r "name")); ("description", Str (Sql.text r "description")); ("roleIds", Arr (List.map Json.int rids));
      ("roles", Arr role_objs); ("memberIds", Arr (List.map (fun m -> Json.Str m) mids)); ("memberCount", Json.int (List.length mids));
      ("effectivePermissions", Arr (List.map (fun p -> Json.Str p) eff)) ]

let groups () : Json.t list = if not (exists ()) then [] else Sql.all "SELECT * FROM lyn_rbac_groups ORDER BY name" [] group_json
let group id = if not (exists ()) then None else Sql.one "SELECT * FROM lyn_rbac_groups WHERE id = ?" [ `Int id ] group_json

let save_permission ~key ~label ~category ~description =
  let key = String.trim key in
  if not (valid_key key) then raise (Invalid_argument "A permission's key has letters, digits and . _ - * :, as in invoices.export");
  ensure ();
  let label = if String.trim label = "" then humanize key else String.trim label in
  let category = if String.trim category = "" then category_of key else String.trim category in
  ignore (Sql.run "INSERT INTO lyn_rbac_permissions (key, label, category, description) VALUES (?, ?, ?, ?) ON CONFLICT(key) DO UPDATE SET label = excluded.label, category = excluded.category, description = excluded.description"
    [ `Text key; `Text label; `Text category; `Text (String.trim description) ]);
  Json.Obj [ ("key", Str key); ("label", Str label); ("category", Str category); ("description", Str (String.trim description)); ("isCustom", Bool true) ]

let delete_permission key =
  ensure ();
  Sql.transaction (fun () ->
      ignore (Sql.run "DELETE FROM lyn_rbac_role_permissions WHERE permission = ?" [ `Text key ]);
      Sql.run "DELETE FROM lyn_rbac_permissions WHERE key = ?" [ `Text key ] > 0)

let free_slug table wanted ~except =
  let base = if wanted = "" then "item" else wanted in
  let taken s = Sql.count (Printf.sprintf "SELECT count(*) FROM %s WHERE slug = ? AND id <> ?" table) [ `Text s; `Int except ] > 0 in
  let rec go n = let s = if n = 1 then base else Printf.sprintf "%s-%d" base n in if taken s then go (n + 1) else s in
  go 1

let has_role id = exists () && Sql.count "SELECT count(*) FROM lyn_rbac_roles WHERE id = ?" [ `Int id ] > 0
let no_group id = refuse (Printf.sprintf "User group #%d not found." id)
let no_role id = refuse (Printf.sprintf "Role #%d not found." id)

let save_role ?id ~name ?slug ~description permissions =
  let name = String.trim name in
  if name = "" then raise (Invalid_argument "A role needs a name");
  List.iter (fun p -> if not (valid_key p) then refuse (Printf.sprintf "%S isn't a permission key" p)) permissions;
  if not (exists ()) then Option.iter no_role id (* and no tables for a change that is refused *);
  ensure ();
  Sql.transaction (fun () ->
      let wanted = slugify (match slug with Some s when String.trim s <> "" -> s | _ -> name) in
      let id =
        match id with
        | Some id ->
            if not (has_role id) then no_role id;
            let slug = free_slug "lyn_rbac_roles" wanted ~except:id in
            ignore (Sql.run "UPDATE lyn_rbac_roles SET name = ?, slug = ?, description = ? WHERE id = ?" [ `Text name; `Text slug; `Text (String.trim description); `Int id ]);
            id
        | None -> Sql.insert "INSERT INTO lyn_rbac_roles (slug, name, description) VALUES (?, ?, ?)" [ `Text (free_slug "lyn_rbac_roles" wanted ~except:0); `Text name; `Text (String.trim description) ]
      in
      ignore (Sql.run "DELETE FROM lyn_rbac_role_permissions WHERE role_id = ?" [ `Int id ]);
      List.iter (fun p -> ignore (Sql.run "INSERT OR IGNORE INTO lyn_rbac_role_permissions VALUES (?, ?)" [ `Int id; `Text p ])) (List.sort_uniq compare permissions);
      Option.get (role id))

let delete_role id =
  ensure ();
  Sql.transaction (fun () ->
      ignore (Sql.run "DELETE FROM lyn_rbac_role_permissions WHERE role_id = ?" [ `Int id ]);
      ignore (Sql.run "DELETE FROM lyn_rbac_group_roles WHERE role_id = ?" [ `Int id ]);
      Sql.run "DELETE FROM lyn_rbac_roles WHERE id = ?" [ `Int id ] > 0)

let save_group ?id ~name ?slug ~description role_ids member_ids =
  let name = String.trim name in
  if name = "" then raise (Invalid_argument "A user group needs a name");
  if not (exists ()) then (Option.iter no_group id; List.iter no_role role_ids);
  ensure ();
  Sql.transaction (fun () ->
      let wanted = slugify (match slug with Some s when String.trim s <> "" -> s | _ -> name) in
      let id =
        match id with
        | Some id ->
            if Sql.count "SELECT count(*) FROM lyn_rbac_groups WHERE id = ?" [ `Int id ] = 0 then no_group id;
            ignore (Sql.run "UPDATE lyn_rbac_groups SET name = ?, slug = ?, description = ? WHERE id = ?" [ `Text name; `Text (free_slug "lyn_rbac_groups" wanted ~except:id); `Text (String.trim description); `Int id ]);
            id
        | None -> Sql.insert "INSERT INTO lyn_rbac_groups (slug, name, description) VALUES (?, ?, ?)" [ `Text (free_slug "lyn_rbac_groups" wanted ~except:0); `Text name; `Text (String.trim description) ]
      in
      ignore (Sql.run "DELETE FROM lyn_rbac_group_roles WHERE group_id = ?" [ `Int id ]);
      ignore (Sql.run "DELETE FROM lyn_rbac_group_members WHERE group_id = ?" [ `Int id ]);
      (* one that isn't there is refused, and with it everything above: the role that gets this number later would go to
         the group unseen *)
      List.iter (fun r -> if not (has_role r) then no_role r; ignore (Sql.run "INSERT OR IGNORE INTO lyn_rbac_group_roles VALUES (?, ?)" [ `Int id; `Int r ])) role_ids;
      List.iter (fun m -> if m <> "" then ignore (Sql.run "INSERT OR IGNORE INTO lyn_rbac_group_members VALUES (?, ?)" [ `Int id; `Text m ])) member_ids;
      Option.get (group id))

let delete_group id =
  ensure ();
  Sql.transaction (fun () ->
      ignore (Sql.run "DELETE FROM lyn_rbac_group_roles WHERE group_id = ?" [ `Int id ]);
      ignore (Sql.run "DELETE FROM lyn_rbac_group_members WHERE group_id = ?" [ `Int id ]);
      Sql.run "DELETE FROM lyn_rbac_groups WHERE id = ?" [ `Int id ] > 0)

let groups_of user_id =
  if not (exists ()) then []
  else Sql.all "SELECT g.* FROM lyn_rbac_groups g JOIN lyn_rbac_group_members m ON m.group_id = g.id WHERE m.user_id = ? ORDER BY g.name" [ `Text user_id ] (fun r -> Json.Obj [ ("id", Json.int (Sql.int r "id")); ("slug", Str (Sql.text r "slug")); ("name", Str (Sql.text r "name")) ])
