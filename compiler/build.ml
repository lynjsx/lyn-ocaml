(** Makes the app's program: .lyno to OCaml, what ocamlc says of its types, the rest of the OCaml that needs them, and
    ocamlopt. Everything is kept in .lyn-cache/build and made again only when something it depends on changed. *)

open Project

let sprintf = Printf.sprintf

(* ---- programs ---- *)

(** Runs a program, with what it says and whether it went well. What it says is in files that have no name any more, so
    nothing is left of them, also when lyno is stopped meanwhile *)
let run ?(dir = "") prog args =
  let argv = Array.of_list (prog :: args) in
  let file () = let p = Filename.temp_file "lyno" "" in let fd = Unix.openfile p [ O_RDWR; O_CLOEXEC ] 0o600 in Sys.remove p; fd in
  let fo = file () in
  let fe = file () in
  let read fd = ignore (Unix.lseek fd 0 SEEK_SET); let ic = Unix.in_channel_of_descr fd in Fun.protect ~finally:(fun () -> close_in ic) (fun () -> In_channel.input_all ic) in
  let null = Unix.openfile "/dev/null" [ O_RDONLY; O_CLOEXEC ] 0 in
  let before = Sys.getcwd () in
  if dir <> "" then Sys.chdir dir;
  let pid = try Ok (Unix.create_process prog argv null fo fe) with Unix.Unix_error (e, _, _) -> Error (Unix.error_message e) in
  if dir <> "" then Sys.chdir before;
  Unix.close null;
  let rec wait pid = try snd (Unix.waitpid [] pid) with Unix.Unix_error (EINTR, _, _) -> wait pid in
  match pid with
  | Error m -> ignore (read fo, read fe); (false, "", sprintf "%s can't be started: %s" prog m)
  | Ok pid -> let st = wait pid in let o = read fo in let e = read fe in (st = WEXITED 0, o, e)

(* ---- where things are ---- *)

type tools = { where : string; version : string; includes : string list; stamp : string }

exception No_tools of string

let is_file p = Sys.file_exists p && not (Sys.is_directory p)

let real p = try Unix.realpath p with Unix.Unix_error _ -> p

(** The library lyn: beside an installed lyno, or where dune made it *)
let library () =
  let exe = Filename.dirname (real Sys.executable_name) in
  let up = Filename.dirname exe in
  let places = (match Sys.getenv_opt "LYN_HOME" with Some h -> [ h; h ^ "/lib/lyn_ocaml"; h ^ "/_build/default/lib" ] | None -> []) @ [ up ^ "/lib/lyn_ocaml"; up ^ "/lib" ] in
  match List.find_opt (fun d -> is_file (d ^ "/lyn.cmxa")) places with
  | Some d -> let objs = d ^ "/.lyn.objs" in if Sys.file_exists objs then [ objs ^ "/byte"; objs ^ "/native"; d ] else [ d ]
  | None -> raise (No_tools (sprintf "The library lyn isn't beside lyno (looked in %s). Install both with `make install`, or set LYN_HOME" (String.concat ", " places)))

let tools =
  lazy
    (let ok, out, err = run "ocamlopt" [ "-config-var"; "version" ] in
     if not ok then raise (No_tools ("OCaml isn't installed, or isn't in PATH: " ^ String.trim err));
     let version = String.trim out in
     let _, where, _ = run "ocamlopt" [ "-where" ] in
     let where = String.trim where in
     let l = library () in
     let own = List.nth l (List.length l - 1) in
     let std = List.filter_map (fun d -> if Sys.file_exists (where ^ "/" ^ d) then Some (where ^ "/" ^ d) else None) [ "unix"; "threads" ] in
     let st = Unix.stat (own ^ "/lyn.cmxa") in
     { where; version; includes = std @ l; stamp = sprintf "%s %s %d %f %s" version own st.st_size st.st_mtime (Digest.to_hex (Digest.file Sys.executable_name)) })

let includes () = List.concat_map (fun d -> [ "-I"; d ]) (Lazy.force tools).includes

(* LYN_LINK: more for ocamlopt to link into the program, as "-I <dir> <archive>.cmxa". Only for working on Lyn itself:
   the coverage job (make coverage) links bisect_ppx's runtime this way into the apps the tests build. *)
let extra_link () = List.filter (fun a -> a <> "") (String.split_on_char ' ' (Option.value ~default:"" (Sys.getenv_opt "LYN_LINK")))

(* ---- files ---- *)

let write p s =
  let same = try read_file p = s with Sys_error _ -> false in
  if not same then (let oc = open_out_bin p in output_string oc s; close_out oc)

let hash s = Digest.to_hex (Digest.string s)

(* ---- what ocamlc says, in the words of the .lyno file ---- *)

let replace_all s a b =
  if a = "" then s
  else
    let out = Buffer.create (String.length s) in
    let rec go i = match Lexer.find s i a with Some j -> Buffer.add_string out (String.sub s i (j - i)); Buffer.add_string out b; go (j + String.length a) | None -> Buffer.add_string out (String.sub s i (String.length s - i)) in
    go 0;
    Buffer.contents out

let plain t s =
  let s = List.fold_left (fun s u -> if List.length u.segs > 1 then replace_all s u.mangled (String.concat "." u.segs) else s) s t.units in
  let s = List.fold_left (fun s (a, b) -> replace_all s a b) s
    [ ("Lyn__Ui.node", "node"); ("Lyn.Ui.node", "node"); ("Lyn.Prelude.", ""); ("Lyn__Prelude.", ""); ("Lyn__Fail.", ""); ("Lyn__", ""); ("Lyn.", ""); (" [partial-match]", ""); (" (warning 8)", "");
      ("this pattern-matching is not exhaustive.", "this match doesn't cover every case."); ("Here is an example of a case that is not matched:", "Not covered:") ] in
  (* a component is a function with another name in OCaml: c_Card *)
  let b = Buffer.create (String.length s) in
  String.iteri (fun i c -> if (c = 'c' || c = 'p') && i + 2 < String.length s && s.[i + 1] = '_' && Lexer.is_cap s.[i + 2] && (i = 0 || not (Lexer.is_id s.[i - 1])) then () else if c = '_' && i > 0 && i + 1 < String.length s && (s.[i - 1] = 'c' || s.[i - 1] = 'p') && Lexer.is_cap s.[i + 1] && (i = 1 || not (Lexer.is_id s.[i - 2])) then () else Buffer.add_char b c) s;
  Buffer.contents b

(** File "ui/x.lyno", line 3, characters 4-9: ... *)
let report t u text =
  let lines = String.split_on_char '\n' text in
  let place l =
    if String.starts_with ~prefix:"File \"" l then
      match String.index_from_opt l 6 '"' with
      | Some j -> (
          let f = String.sub l 6 (j - 6) in
          let digits_at i = let rec go k = if k < String.length l && Lexer.is_digit l.[k] then go (k + 1) else k in int_of_string_opt (String.sub l i (go i - i)) in
          let line = match Lexer.find l j "line " with Some k when k < j + 8 -> digits_at (k + 5) | _ -> (match Lexer.find l j "lines " with Some k -> digits_at (k + 6) | None -> None) in
          (* in the short style the message may follow on the same line *)
          let rest = match Lexer.find l j ": " with Some k -> Some (String.sub l (k + 2) (String.length l - k - 2)) | None -> None in
          match line with Some n -> Some (f, n, rest) | None -> Some (f, 1, rest))
      | None -> None
    else None
  in
  let finish = function
    | Some (f, n, l) ->
        let l = List.filter (fun s -> String.trim s <> "") (List.rev l) in
        let l = List.map (fun s -> String.trim s) l in
        let m = String.concat " " l in
        let m = if String.starts_with ~prefix:"Error: " m then String.sub m 7 (String.length m - 7) else m in
        let m = match Lexer.find m 0 ": this match" with Some i when String.starts_with ~prefix:"Error" m -> "T" ^ String.sub m (i + 3) (String.length m - i - 3) | _ -> m in
        let same = List.nth u.segs (List.length u.segs - 1) in
        let unbound = match Lexer.find m 0 "Unbound module " with Some i -> List.hd (String.split_on_char '.' (List.hd (String.split_on_char ' ' (String.sub m (i + 15) (String.length m - i - 15))))) | None -> "" in
        (* a module with a mistake has no interface: what needs it would say so again *)
        let follows = match Lexer.find m 0 "Unbound module " with
          | Some i ->
              let name = List.hd (String.split_on_char ' ' (String.sub m (i + 15) (String.length m - i - 15))) in
              List.exists (fun v -> v.broken && (plain t name = String.concat "." v.segs || name = v.mangled)) t.units
          | None -> false
        in
        if follows then ()
        else if Lexer.find m 0 "which is the current compilation unit" <> None then problem t u.path n (Printf.sprintf "This file is the module %s, so %s means the file itself here: give the file another name" (String.concat "." u.segs) same)
        else if f = u.path || List.exists (fun v -> v.path = f) t.units then problem t f n (plain t m ^ if unbound = "" then "" else not_read t unbound)
        else problem t u.path 1 ("Lyn made OCaml here that doesn't compile, which is its mistake, not yours: " ^ plain t m)
    | None -> ()
  in
  let quoted l = (* the source ocamlc repeats: `3 |   let x = ...`, `      ^^^` *)
    let t = String.trim l in
    (match String.index_opt t '|' with Some i -> i > 0 && String.for_all (fun c -> Lexer.is_digit c || c = ' ') (String.sub t 0 i) | None -> false) || (t <> "" && String.for_all (fun c -> c = '^' || c = ' ' || c = '.') t)
  in
  let last =
    List.fold_left
      (fun cur l ->
        match (place l, cur) with
        | Some (f, n, rest), None -> Some (f, n, Option.to_list rest)
        | Some _, Some _ when String.length l > 0 && l.[0] = ' ' -> cur
        | Some (f, n, rest), Some _ -> finish cur; Some (f, n, Option.to_list rest)
        | None, Some (f, n, ls) -> if quoted l then cur else Some (f, n, l :: ls)
        | None, None -> None)
      None lines
  in
  if last = None then problem t u.path 1 (plain t (String.trim text)) else finish last;
  u.broken <- true

(* ---- the whole ---- *)

type made = { project : t; program : string option }

let flags u = [ "-w"; "-a+8"; "-warn-error"; "+8"; "-error-style"; "short"; "-no-alias-deps"; "-open"; "Lyn.Prelude" ]
  @ List.concat_map (fun d -> [ "-open"; String.concat "__" d ]) (let rec pre acc l = match l with [] | [ _ ] -> List.rev acc | x :: r -> let p = (match acc with [] -> [ x ] | h :: _ -> h @ [ x ]) in pre (p :: acc) r in pre [] u.segs)

(** Problems are in the project; program is there when there are none and link is true *)
(* One build of a folder at a time: lyno serve, check, build and test put their files in the same .lyn-cache/build,
   and one of them reading a file another is writing again is a mistake that isn't in the .lyno files *)
let building = Mutex.create ()

let locked dir f =
  Mutex.lock building;
  let fd = try Some (Unix.openfile (Filename.concat dir ".lock") [ O_RDWR; O_CREAT; O_CLOEXEC ] 0o644) with Unix.Unix_error _ -> None in
  Option.iter (fun fd -> try Unix.lockf fd F_LOCK 0 with Unix.Unix_error _ -> ()) fd;
  Fun.protect ~finally:(fun () -> Option.iter Unix.close fd; Mutex.unlock building) f

(* What was compiled of a file that is gone would still be found by the others. Only what lyno compiled: with "cache": "."
   the folder is the app's own build/, where Server.key can be a real key. Lyno's begin with a hash, and a .key has no more *)
let made_here f =
  match read_file f with
  | s -> (String.length s = 32 || (String.length s > 32 && Filename.extension f = ".types")) && String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) (String.sub s 0 32)
  | exception Sys_error _ -> false

let forget_gone dir names =
  let ours n = List.mem n names || List.mem n [ "Start__"; "Main__"; "Tests__" ] || String.starts_with ~prefix:"Test__" n in
  Array.iter
    (fun f ->
      let n = Filename.remove_extension f in
      if List.mem (Filename.extension f) [ ".key"; ".types" ] && n <> "" && Lexer.is_cap n.[0] && (not (ours n)) && made_here (Filename.concat dir f) then
        List.iter (fun e -> try Sys.remove (Filename.concat dir (n ^ e)) with Sys_error _ -> ()) [ ".cmi"; ".cmx"; ".o"; ".cmo"; ".ml"; ".types"; ".key" ])
    (try Sys.readdir dir with Sys_error _ -> [||])

let make ?(link = true) ?cache ?(buffers = []) ?(extra = fun (_ : t) -> ([] : (string * string) list)) root : made =
  let tl = Lazy.force tools in
  let dir = match cache with Some c -> c | None -> Filename.concat (Project.cache_dir root) "build" in
  Lyn.Sql.mkdir dir;
  locked dir @@ fun () ->
  Know.forget ();
  let t = load ~buffers root in
  if t.units = [] && t.problems = [] then problem t "lyn.json" 1 "There are no .lyno or .lml files here yet: a page is in ui/pages, for example";
  forget_gone dir (List.map (fun u -> u.mangled) t.units @ Hashtbl.fold (fun d () l -> String.concat "__" d :: l) t.dirs []);
  define t;
  List.iter (check_permissions t) t.units;
  check_addresses t;
  let order = order t in
  let cache : Emit.browser_cache = Hashtbl.create 32 in
  List.iter (fun u -> u.comps <- List.map (fun (n, (c : Know.comp)) -> (n, { c with ok = (fun () -> Emit.browser_ok cache c) })) u.comps) t.units;
  let path f = Filename.concat dir f in
  let opt = includes () in
  (* compiles what is in <name>.ml unless it was with the same things around it *)
  let compile ?(flags = []) name key report =
    let k = hash key in
    let done_ = List.for_all (fun e -> Sys.file_exists (path (name ^ e))) [ ".cmi"; ".cmx"; ".o"; ".key" ] && read_file (path (name ^ ".key")) = k in
    if not done_ then (
      (try Sys.remove (path (name ^ ".key")) with Sys_error _ -> ());
      (* -g: without it an exception that the app raises itself doesn't say from where *)
      let ok, _, err = run ~dir "ocamlopt" (opt @ [ "-g"; "-I"; "." ] @ flags @ [ "-c"; name ^ ".ml" ]) in
      if ok then write (path (name ^ ".key")) k else report err)
  in
  (* the modules that stand for folders *)
  let dirs = List.sort compare (Hashtbl.fold (fun d () l -> d :: l) t.dirs []) in
  let names = List.map (fun d ->
      let subs = List.filter (fun x -> List.length x = List.length d + 1 && folder x = d) (dirs @ List.map (fun u -> u.segs) t.units) |> List.sort_uniq compare in
      let name = String.concat "__" d in
      let text = String.concat "" (List.map (fun s -> sprintf "module %s = %s\n" (Ast.last s) (String.concat "__" s)) subs) in
      write (path (name ^ ".ml")) text;
      compile ~flags:[ "-w"; "-a"; "-no-alias-deps" ] name (tl.stamp ^ text) (fun e -> problem t "lyn.json" 1 e);
      (name, text)) dirs in
  let folders = hash (String.concat "" (List.map (fun (a, b) -> a ^ b) names)) in
  let keys = Hashtbl.create 32 in
  List.iter
    (fun u ->
      if List.for_all (fun v -> not v.broken) u.needs && not u.broken then
        match Emit.first t cache u with
        | None -> ()
        | Some m ->
            let name = u.mangled in
            let around = tl.stamp ^ folders ^ String.concat "" (List.map (fun v -> v.mangled ^ Option.value ~default:"" (Hashtbl.find_opt keys v.mangled)) (List.sort compare (List.map (fun v -> v) u.needs |> List.sort_uniq (fun a b -> compare a.path b.path)) )) in
            let k = hash (around ^ m.text) in
            let sig_file = path (name ^ ".types") in
            let text =
              match read_file sig_file with
              | s when String.length s > 32 && String.sub s 0 32 = k -> Some (String.sub s 32 (String.length s - 32))
              | _ | (exception Sys_error _) ->
                  write (path (name ^ ".ml")) m.text;
                  let ok, out, err = run ~dir "ocamlc" (opt @ [ "-I"; "." ] @ flags u @ [ "-i"; name ^ ".ml" ]) in
                  if ok then (write sig_file (k ^ out); Some out) else (report t u err; None)
            in
            (match text with
            | None -> ()
            | Some text -> (
                u.signature <- Some (Types.read text);
                match Emit.second t m with
                | None -> ()
                | Some more ->
                    let whole = m.text ^ "\n# 1 \"made by lyno\"\n" ^ more in
                    write (path (name ^ ".ml")) whole;
                    let key = around ^ whole in
                    compile ~flags:(flags u) name key (report t u);
                    Hashtbl.replace keys name (hash key))))
    order;
  t.problems <- List.sort_uniq compare t.problems;
  if t.problems <> [] || not link then { project = t; program = None }
  else (
    let json = Lyn.Json.to_string t.config.json in
    let start = sprintf "let () = try Lyn.App.start %S with Failure m -> prerr_endline (\"lyno: \" ^ m); exit 1\n" json in
    write (path "Start__.ml") start;
    let bad e = problem t "lyn.json" 1 e in
    compile "Start__" (tl.stamp ^ start) bad;
    let more = extra t in
    List.iter (fun (n, text) -> write (path (n ^ ".ml")) text) more;
    let main = if more = [] then [ ("Main__", "let () = Lyn.Server.main ()\n") ] else more in
    let all = String.concat "" (List.map (fun u -> Option.value ~default:"" (Hashtbl.find_opt keys u.mangled)) order) in
    List.iter (fun (n, text) -> write (path (n ^ ".ml")) text; compile ~flags:[ "-w"; "-a+8"; "-error-style"; "short"; "-open"; "Lyn.Prelude" ] n (tl.stamp ^ folders ^ all ^ String.concat "" (List.map snd main) ^ text) (fun e -> problem t (n ^ ".ml") 1 (plain t (String.trim e)))) main;
    if t.problems <> [] then { project = t; program = None }
    else
      let units = List.map fst names @ [ "Start__" ] @ List.map (fun u -> u.mangled) order @ List.map fst main in
      let exe = path (if more = [] then "app" else "tests") in
      let key = hash (tl.stamp ^ String.concat " " (extra_link ()) ^ json ^ all ^ String.concat " " units ^ String.concat "" (List.map snd main)) in
      let mark = exe ^ ".key" in
      if not (Sys.file_exists exe && (try read_file mark = key with Sys_error _ -> false)) then (
        (try Sys.remove mark with Sys_error _ -> ());
        (* -S: no debugger's information, which names folders of this computer (OCaml's own table of lines stays) *)
        let ok, _, err = run ~dir "ocamlopt" (opt @ [ "-ccopt"; "-Wl,-S"; "-I"; "."; "unix.cmxa"; "threads.cmxa" ] @ extra_link () @ [ "lyn.cmxa" ] @ List.map (fun u -> u ^ ".cmx") units @ [ "-o"; Filename.basename exe ^ ".new" ]) in
        if ok then (Sys.rename (exe ^ ".new") exe; write mark key) else problem t "lyn.json" 1 ("The program can't be put together: " ^ String.trim err));
      { project = t; program = (if t.problems = [] then Some exe else None) })

let say (p : problem) = sprintf "%s:%d: %s" p.file p.line p.what

let read_key exe = try read_file (exe ^ ".key") with Sys_error _ -> hash exe
