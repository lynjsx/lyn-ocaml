(** What Studio shows that only the compiler knows: the files, the components, where each page, endpoint, server
    function and admin panel is written, the parameters and types of server functions, the permissions named in the
    code, the last build's time and its mistakes. `lyno serve` writes it into .lyn-cache/studio.json after each
    build, as it writes the component graph; the app reads it from there. *)

open Ast
open Project

module J = Lyn.Json

let str s = J.Str s
let int n = J.Int (Int64.of_int n)
let strs l = J.Arr (List.map str l)

let file root = Filename.concat (Project.cache_dir root) "studio.json"

let attributes guards =
  List.map
    (function
      | Auth -> "[@auth]" | Permission p -> Printf.sprintf "[@permission %S]" p | Role r -> Printf.sprintf "[@role %S]" r | Rate (n, s) -> Printf.sprintf "[@rate_limit %d, %d]" n s | Public -> "[@public]")
    guards

(** Whether a component runs in the browser: it has state, or a handler *)
let interactive (u : unit_) (k : Know.comp) (c : Items.component) =
  (match Lazy.force k.scope with s -> Hashtbl.fold (fun _ (v : Scope.var) acc -> acc || v.kind = Scope.State) s.binders false | exception _ -> false)
  ||
  let body = String.sub u.src c.cbody.s (max 0 (c.cbody.e - c.cbody.s)) in
  let n = String.length body in
  let rec go i = i + 3 < n && ((body.[i] = 'o' && body.[i + 1] = 'n' && Lexer.is_cap body.[i + 2] && (i = 0 || not (Lexer.is_id body.[i - 1]))) || go (i + 1)) in
  go 0

(** Where each permission is named: [@permission "k"], <tag permission="k">, allowed "k", Auth.need "k" *)
let permission_sources (t : Project.t) =
  let found = ref [] in
  let add key src = if key <> "" then found := (key, src) :: !found in
  List.iter
    (fun (u : unit_) ->
      let s = u.src and n = String.length u.src in
      let line i = int (line_of u.starts i) in
      let quoted i =
        (* a "..." at i, after blanks *)
        let rec skip i = if i < n && (s.[i] = ' ' || s.[i] = '\t') then skip (i + 1) else i in
        let i = skip i in
        if i < n && s.[i] = '"' then match String.index_from_opt s (i + 1) '"' with Some j when j - i < 120 -> Some (String.sub s (i + 1) (j - i - 1)) | _ -> None else None
      in
      let rec scan i =
        if i < n then (
          let at w = Lexer.at s i w && (i = 0 || not (Lexer.is_id s.[i - 1])) in
          if at "[@permission" then Option.iter (fun k -> add k [ ("kind", str "component_attr"); ("file", str u.path); ("line", line i) ]) (quoted (i + 12))
          else if at "permission=" then (
            (* the tag it is on *)
            let rec back j = if j > 0 && s.[j] <> '<' && s.[j] <> '>' then back (j - 1) else j in
            let b = back i in
            let tag = if b < i && s.[b] = '<' then (let e = Lexer.ident_end s (b + 1) in String.sub s (b + 1) (max 0 (e - b - 1))) else "" in
            Option.iter
              (fun k -> add k [ ("kind", str (if tag <> "" && Lexer.is_cap tag.[0] then "jsx_component" else "jsx_tag")); ("tag", str tag); ("file", str u.path); ("line", line i) ])
              (quoted (i + 11)))
          else if at "allowed" || at "need" then (
            let w = if at "allowed" then 7 else 4 in
            Option.iter (fun k -> add k [ ("kind", str "component_body"); ("file", str u.path); ("line", line i) ]) (quoted (i + w)));
          scan (i + 1))
      in
      scan 0)
    t.units;
  List.iter (fun (role, ps) -> List.iter (fun p -> if p <> "*" then add p [ ("kind", str "lyn.json"); ("tag", str ("role " ^ role)); ("file", str "lyn.json") ]) ps) t.config.roles;
  let keys = List.sort_uniq compare (List.map fst !found) in
  J.Arr (List.map (fun k -> J.Obj [ ("key", str k); ("sources", J.Arr (List.rev_map (fun (_, s) -> J.Obj s) (List.filter (fun (x, _) -> x = k) !found) |> List.sort_uniq compare)) ]) keys)

let of_project ?(compile = J.Null) (t : Project.t) =
  let pages = ref [] and endpoints = ref [] and fns = ref [] and admins = ref [] and comps = ref [] in
  List.iter
    (fun (u : unit_) ->
      let modname = String.concat "." u.segs in
      List.iter
        (fun (i : Items.item) ->
          let name = match Emit.defined i with f :: _ -> f | [] -> "" in
          let line = if name = "" then line_of u.starts i.start else Graph.name_line u i name in
          (match i.kind with
          | Component c -> (
              match List.assoc_opt c.cname u.comps with
              | Some k -> comps := J.Obj [ ("name", str (modname ^ "." ^ c.cname)); ("file", str u.path); ("line", int (Graph.name_line u i c.cname)); ("interactive", J.Bool (interactive u k c)) ] :: !comps
              | None -> ())
          | _ -> ());
          match annotations t i with
          | exception Mistake _ -> ()
          | a -> (
              let full = modname ^ "." ^ name in
              let attrs = strs (attributes a.guards) in
              let typed () =
                match Option.bind u.signature (fun sg -> List.assoc_opt name sg.vals) with
                | None -> ([], "")
                | Some ty ->
                    let args, _ = Emit.arrows ty in
                    ( List.mapi
                        (fun k (l, ty) ->
                          let n, opt = match l with Plain -> (Printf.sprintf "arg%d" (k + 1), false) | Lab n -> (n, false) | Opt n -> (n, true) in
                          J.Obj [ ("name", str n); ("type", str (Types.show ty)); ("optional", J.Bool opt) ])
                        (List.filter (fun (_, ty) -> Types.show ty <> "unit") args),
                      Types.show ty )
              in
              match a.role with
              | Page_ (_, path) ->
                  let layouts = List.map (fun v -> String.concat "." v.segs ^ ".Layout") (layouts t u) in
                  pages := J.Obj [ ("path", str path); ("component", str full); ("file", str u.path); ("line", int line); ("layouts", strs layouts); ("attributes", attrs) ] :: !pages
              | Endpoint (m, path, _) ->
                  let params, _ = typed () in
                  endpoints := J.Obj [ ("method", str m); ("path", str path); ("function", str full); ("file", str u.path); ("line", int line); ("params", J.Arr params); ("attributes", attrs) ] :: !endpoints
              | Server_ ->
                  let params, sg = typed () in
                  fns :=
                    J.Obj
                      [ ("function", str full); ("path", str u.path); ("line", int line); ("callers", J.Arr []); ("params", J.Arr params);
                        ("signature", str (if sg = "" then full else Printf.sprintf "%s : %s" full sg)); ("attributes", attrs) ]
                    :: !fns
              | Admin _ -> admins := J.Obj [ ("fn", str full); ("source", str (Printf.sprintf "%s:%d" u.path line)) ] :: !admins
              | _ -> ()))
        u.items)
    t.units;
  (* the .lyno files that call a server function: those that name it (its own file, besides where it is defined) *)
  let uses src name =
    let n = String.length name in
    let rec go i acc = match Lexer.find src i name with
      | Some k -> let whole = (k = 0 || not (Lexer.is_id src.[k - 1])) && (k + n >= String.length src || not (Lexer.is_id src.[k + n])) in go (k + n) (if whole then acc + 1 else acc)
      | None -> acc in
    go 0 0
  in
  let callers =
    List.map
      (function
        | J.Obj l as f -> (
            match (List.assoc_opt "function" l, List.assoc_opt "path" l) with
            | Some (J.Str full), Some (J.Str home) ->
                let short = match List.rev (String.split_on_char '.' full) with x :: _ -> x | [] -> full in
                let who = List.filter_map (fun (u : unit_) -> if u.lyno && uses u.src short > (if u.path = home then 1 else 0) then Some u.path else None) t.units in
                J.Obj (List.map (fun (k, v) -> if k = "callers" then (k, strs who) else (k, v)) l)
            | _ -> f)
        | f -> f)
      !fns
  in
  J.Obj
    [ ("files", strs (List.map (fun (u : unit_) -> u.path) t.units)); ("components", J.Arr (List.rev !comps)); ("pages", J.Arr (List.rev !pages)); ("endpoints", J.Arr (List.rev !endpoints));
      ("serverFunctions", J.Arr (List.rev callers)); ("admin", J.Arr (List.rev !admins)); ("permissions", permission_sources t);
      ("problems", J.Arr (List.map (fun (p : problem) -> J.Obj [ ("message", str p.what); ("file", str p.file); ("line", int p.line); ("column", int 0) ]) (List.sort compare t.problems)));
      ("lastCompile", compile) ]

let write ?compile root (t : Project.t) =
  let j = try of_project ?compile t with e -> J.Obj [ ("error", str ("Studio's data couldn't be made: " ^ Printexc.to_string e)) ] in
  let p = file root in
  Lyn.Sql.mkdir (Filename.dirname p);
  let tmp = p ^ ".new" in
  let oc = open_out_bin tmp in
  output_string oc (J.to_string j);
  close_out oc;
  Sys.rename tmp p
