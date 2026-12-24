(* The Access Control tab's roles, groups and permissions, from inside: names, keys, slugs that are taken, what a user
   ends up with, and what deleting takes away *)

module R = Lyn.Rbac

let refused f = match f () with _ -> "" | exception Invalid_argument m -> m
let ids l = List.map (fun j -> Json.get_int j "id") l
let slug j = Json.get_string j "slug"

let () = Test.case "permission keys, wildcards and names" (fun () ->
  Test.same
    (List.map (fun (g, p) -> R.covers g p) [ ("*", "a.b"); ("a.b", "a.b"); ("a.*", "a.b"); ("a.*", "a."); ("a.*", "a"); ("a.*", "ab.c"); (".*", "x"); ("a.b", "a.c"); ("a.*", "a.b.c") ])
    [ true; true; true; false; false; false; false; false; true ];
  Test.same (List.map R.valid_key [ "invoices.export"; "a:b-c_d*"; ""; String.make 121 'a'; String.make 120 'a'; "a b"; "é"; "a/b" ]) [ true; true; false; false; true; false; false; false ];
  Test.same (List.map R.humanize [ "invoices.export"; "user_admin.read-only"; "x" ]) [ "Invoices Export"; "User admin Read only"; "X" ];
  Test.same (List.map R.category_of [ "invoices.export"; "plain" ]) [ "Invoices"; "General" ];
  Test.same (List.map R.slugify [ "Sales Team"; "a--b"; "Ünï Côde!"; "x."; "  " ]) [ "sales-team"; "a--b"; "n-c-de"; "x."; "" ])

let () = Test.case "roles: names, slugs that are taken, permissions" (fun () ->
  Test.check "a name" (Test.contains (refused (fun () -> R.save_role ~name:"  " ~description:"" [])) "needs a name");
  Test.check "keys" (Test.contains (refused (fun () -> R.save_role ~name:"X" ~description:"" [ "ok"; "not ok" ])) "isn't a permission key");
  let a = R.save_role ~name:" Sales Team " ~description:" d " [ "b.read"; "a.write"; "b.read" ] in
  Test.same (slug a, Json.get_string a "name", Json.get_string a "description", Json.get_array a "permissions") ("sales-team", "Sales Team", "d", [ Json.Str "a.write"; Str "b.read" ]);
  let b = R.save_role ~name:"Sales team" ~description:"" [] in
  let c = R.save_role ~name:"Other" ~slug:"sales-team" ~description:"" [] in
  let d = R.save_role ~name:"!!!" ~description:"" [] in
  let e = R.save_role ~name:"!!!" ~slug:"  " ~description:"" [] in
  Test.same (List.map slug [ b; c; d; e ]) [ "sales-team-2"; "sales-team-3"; "item"; "item-2" ];
  (* renaming keeps its own slug, and can't take another's *)
  let id = Json.get_int a "id" in
  Test.same (slug (R.save_role ~id ~name:"Sales Team" ~description:"" [ "c.x" ])) "sales-team";
  Test.same (slug (R.save_role ~id ~name:"Sales Team" ~slug:"item" ~description:"" [ "c.x" ])) "item-3";
  Test.check "a role that isn't there" (Test.contains (refused (fun () -> R.save_role ~id:99999 ~name:"N" ~description:"" [])) "Role #99999 not found.");
  Test.same (R.role 99999) None;
  Test.same (List.length (R.roles ())) 5;
  List.iter (fun j -> ignore (R.delete_role (Json.get_int j "id"))) [ b; c; d; e ];
  Test.same (R.delete_role 99999) false;
  Test.same (ids (R.roles ())) [ id ])

let () = Test.case "groups, members, and what a user has" (fun () ->
  let role = List.hd (R.roles ()) in
  let rid = Json.get_int role "id" in
  let viewer = R.save_role ~name:"viewer" ~description:"" [ "reports.*" ] in
  Test.check "a name" (Test.contains (refused (fun () -> R.save_group ~name:"" ~description:"" [] [])) "needs a name");
  (* a role that isn't there: nothing is kept of the whole change *)
  Test.same_text (refused (fun () -> R.save_group ~name:"Night shift" ~description:"" [ rid; 99999 ] [ "u1" ])) "Role #99999 not found.";
  Test.same (R.groups ()) [];
  let g = R.save_group ~name:"Night shift" ~description:"" [ rid ] [ "u1"; ""; "u2"; "u1" ] in
  Test.same (Json.get_array g "roleIds", Json.get_array g "memberIds", Json.get_int g "memberCount") ([ Json.Int (Int64.of_int rid) ], [ Json.Str "u1"; Str "u2" ], 2);
  Test.same (List.map (fun j -> Json.get_string j "slug") (Json.get_array g "roles")) [ slug role ];
  let g2 = R.save_group ~name:"Night Shift" ~description:"" [] [] in
  Test.same (slug g2) "night-shift-2";
  let gid = Json.get_int g "id" in
  Test.check "a group that isn't there" (Test.contains (refused (fun () -> R.save_group ~id:99999 ~name:"N" ~description:"" [] [])) "User group #99999 not found.");
  (* what u1 has: the role their `role` names, and their groups' roles; once a request *)
  Test.inside (fun () ->
      Test.same (R.permissions ~id:"u1" ~role:"VIEWER") [ "c.x"; "reports.*" ];
      Test.same (R.permissions ~id:"u1" ~role:"VIEWER") [ "c.x"; "reports.*" ];
      Test.same (R.permissions ~id:"u3" ~role:"") []);
  Test.same (List.map snd (R.roles_of ~id:"u2" ~role:"viewer")) [ "user role"; "group: Night shift" ];
  Test.same (List.map slug (R.groups_of "u1")) [ "night-shift" ];
  Test.same_text (refused (fun () -> R.save_group ~id:gid ~name:"Other" ~description:"x" [ 99999 ] [ "u9" ])) "Role #99999 not found.";
  Test.same (R.group gid) (Some g);
  (* rows of a role and a group that are gone (by hand, or of an earlier version): not listed, and they give nothing *)
  Sql.batch (Printf.sprintf "INSERT INTO lyn_rbac_group_roles VALUES (%d, 777), (778, %d); INSERT INTO lyn_rbac_role_permissions VALUES (777, 'ghost.see'); INSERT INTO lyn_rbac_group_members VALUES (778, 'u9')" gid rid);
  Test.same (Option.get (R.group gid)) g;
  Test.same (Json.get_array (Option.get (R.role rid)) "groupIds", Json.get_int (Option.get (R.role rid)) "groupCount") ([ Json.int gid ], 1);
  Test.same (R.roles_of ~id:"u9" ~role:"", R.permissions ~id:"u1" ~role:"", R.groups_of "u9") ([], [ "c.x" ], []);
  Sql.batch "DELETE FROM lyn_rbac_group_roles WHERE role_id = 777 OR group_id = 778; DELETE FROM lyn_rbac_role_permissions WHERE role_id = 777; DELETE FROM lyn_rbac_group_members WHERE group_id = 778";
  (* the group renamed, its members and roles replaced *)
  let g = R.save_group ~id:gid ~name:"Day shift" ~description:"" [ Json.get_int viewer "id" ] [ "u3" ] in
  Test.same (slug g, Json.get_array g "memberIds", Json.get_array g "effectivePermissions") ("day-shift", [ Json.Str "u3" ], [ Json.Str "reports.*" ]);
  Test.same (R.groups_of "u1") [];
  (* deleting a role takes it out of every group *)
  Test.same (R.delete_role (Json.get_int viewer "id")) true;
  Test.same (Json.get_array (Option.get (R.group gid)) "roleIds") [];
  let first = R.delete_group gid in
  let again = R.delete_group gid in
  Test.same [ first; again; R.delete_group (Json.get_int g2 "id") ] [ true; false; true ];
  Test.same (R.groups ()) [])

let () = Test.case "custom permissions" (fun () ->
  Test.check "a key" (Test.contains (refused (fun () -> R.save_permission ~key:"no good" ~label:"" ~category:"" ~description:"")) "A permission's key");
  let p = R.save_permission ~key:" invoices.export " ~label:"" ~category:"" ~description:" d " in
  Test.same (Json.get_string p "key", Json.get_string p "label", Json.get_string p "category", Json.get_string p "description") ("invoices.export", "Invoices Export", "Invoices", "d");
  let p = R.save_permission ~key:"invoices.export" ~label:" Export " ~category:" Money " ~description:"" in
  Test.same (Json.get_string p "label", Json.get_string p "category") ("Export", "Money");
  Test.same (List.map (fun (k, l, c, _) -> (k, l, c)) (R.custom_permissions ())) [ ("invoices.export", "Export", "Money") ];
  let role = R.save_role ~name:"exporter" ~description:"" [ "invoices.export"; "other" ] in
  let first = R.delete_permission "invoices.export" in
  Test.same [ first; R.delete_permission "invoices.export" ] [ true; false ];
  Test.same (Json.get_array (Option.get (R.role (Json.get_int role "id"))) "permissions") [ Json.Str "other" ];
  Test.same (R.custom_permissions ()) [])

let () = Test.case "slugs and keys with digits, capitals and underscores; a group's own slug" (fun () ->
  Test.same (List.map R.slugify [ "Team_2"; "Q4.2026" ]) [ "team_2"; "q4.2026" ];
  Test.same (List.map R.valid_key [ "Reports.Q4"; "a_b" ]) [ true; true ];
  let a = R.save_group ~name:"Night shift" ~slug:"Nights_2" ~description:"" [] [] in
  let b = R.save_group ~name:"Day shift" ~slug:"  " ~description:"" [] [] in
  Test.same (slug a, slug b) ("nights_2", "day-shift");
  List.iter (fun j -> ignore (R.delete_group (Json.get_int j "id"))) [ a; b ])

let () = Test.case "no tables yet: nothing is there, and a change that is refused makes none" (fun () ->
  Lyn.Sql.batch (String.concat ";" (List.map (fun t -> "DROP TABLE IF EXISTS lyn_rbac_" ^ t) [ "group_members"; "group_roles"; "role_permissions"; "groups"; "roles"; "permissions" ]));
  R.present := false;
  Test.same (R.role 1, R.group 1, R.roles (), R.groups (), R.custom_permissions (), R.has_role 1) (None, None, [], [], [], false);
  Test.check "a role" (Test.contains (refused (fun () -> R.save_role ~id:9 ~name:"x" ~description:"" [])) "Role #9 not found");
  Test.check "a group" (Test.contains (refused (fun () -> R.save_group ~id:9 ~name:"x" ~description:"" [] [])) "User group #9 not found");
  Test.check "a group's role" (Test.contains (refused (fun () -> R.save_group ~name:"x" ~description:"" [ 8 ] [])) "Role #8 not found");
  Test.same (Lyn.Sql.has_table "lyn_rbac_roles") false;
  let r = R.save_role ~name:"x" ~description:"" [ "a.b" ] in
  (* and with them, a role that isn't there takes back the whole change *)
  Test.check "a role that isn't there" (Test.contains (refused (fun () -> R.save_group ~name:"y" ~description:"" [ Json.get_int r "id"; 99 ] [])) "Role #99 not found");
  Test.same (R.groups ()) [];
  Test.check "a role by its id" (Test.contains (refused (fun () -> R.save_role ~id:99 ~name:"x" ~description:"" [])) "Role #99 not found");
  Test.check "a group by its id" (Test.contains (refused (fun () -> R.save_group ~id:99 ~name:"y" ~description:"" [] [])) "User group #99 not found");
  Test.same (List.length (R.roles ()), R.groups ()) (1, []);
  ignore (R.delete_role (Json.get_int r "id")))
