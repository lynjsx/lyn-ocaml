(** `lyno demo folder`, which Studio's Online Explorer runs: builds a component from a repository with its demo. It is
    somebody's code, so its source may name only what a demo needs: a list, as everything that isn't on it is refused.
    The compiler runs with nothing but its files (Lyn.Confine), and is given no option by the demo. *)

open Ast

(** The modules a demo may use, of OCaml and of Lyn: none of them reaches a file, another program, the network, the
    database, or memory that isn't a value's *)
let modules =
  [ "List"; "ListLabels"; "String"; "StringLabels"; "Option"; "Array"; "ArrayLabels"; "Printf"; "Char"; "Uchar"; "Int"; "Int32"; "Int64"; "Nativeint"; "Float"; "Bool"; "Unit"; "Bytes"; "BytesLabels"; "Buffer"; "Hashtbl";
    "Map"; "Set"; "Seq"; "Stack"; "Result"; "Either"; "Fun"; "Lazy"; "Random"; "Complex"; "Event"; "Browser"; "Page"; "Ui"; "Json"; "Validate" ]

(** The names it may use without a module *)
let values =
  List.concat_map (String.split_on_char ' ')
    [ "raise raise_notrace invalid_arg failwith not compare min max abs fst snd ignore ref incr decr succ pred max_int min_int lnot";
      "string_of_int int_of_string int_of_string_opt string_of_float float_of_string float_of_string_opt string_of_bool bool_of_string bool_of_string_opt char_of_int int_of_char string_of_format format_of_string";
      "float_of_int int_of_float float truncate floor ceil sqrt exp log log10 log1p expm1 cos sin tan acos asin atan atan2 cosh sinh tanh acosh asinh atanh hypot copysign mod_float frexp ldexp modf abs_float classify_float infinity neg_infinity nan max_float min_float epsilon_float";
      "print_string print_endline print_int print_float print_char print_newline prerr_string prerr_endline prerr_int prerr_newline";
      "state context live call refuse allowed has_role classes contains url_encode" ]

(** OCaml's other names without a module: they stay refused where the demo has a name like one of them, too *)
let others =
  List.concat_map (String.split_on_char ' ')
    [ "exit at_exit do_at_exit stdin stdout stderr open_in open_in_bin open_in_gen open_out open_out_bin open_out_gen close_in close_in_noerr close_out close_out_noerr flush flush_all input input_line input_char input_byte input_binary_int input_value";
      "really_input really_input_string output output_string output_char output_bytes output_byte output_binary_int output_value output_substring read_line read_int read_int_opt read_float read_float_opt seek_in seek_out pos_in pos_out in_channel_length out_channel_length set_binary_mode_in set_binary_mode_out print_bytes prerr_bytes prerr_char prerr_float unsafe_really_input valid_float_lexem" ]

(** What a demo's source names that it may not: at a byte of it, and in words *)
let refused src =
  let found = ref [] in
  let no at fmt = Printf.ksprintf (fun m -> found := (at, m) :: !found) fmt in
  let items = Items.parse src in
  let bound = Hashtbl.create 32 and opens = ref false and names = ref [] in
  let bind x = Hashtbl.replace bound x () in
  let module_ at m = if not (List.mem m modules) then no at "%s isn't one of the modules a demo may use" m in
  (* M.x, of a value, a constructor, a type or a field *)
  let path at p =
    match p with
    | [] | [ _ ] -> ()
    | m :: _ ->
        module_ at m;
        let x = last p in
        if String.starts_with ~prefix:"unsafe_" x then no at "%s doesn't look where it reads or writes" (String.concat "." p)
  in
  (* a type as it is written, and whatever else ocamlc gets as it stands *)
  let text at s =
    let rec go i =
      let i = Lexer.skip s i in
      match Lexer.token s i with
      | Lexer.Eof, _ -> ()
      | Lexer.Uid m, j when Lexer.at s (Lexer.skip s j) "." -> module_ at m; after (Lexer.skip s j + 1)
      | _, j -> go j
    and after i = (* the rest of a path: only its first name is a module that counts *)
      match Lexer.token s (Lexer.skip s i) with
      | Lexer.Uid _, j when Lexer.at s (Lexer.skip s j) "." -> after (Lexer.skip s j + 1)
      | Lexer.Uid _, j | Lexer.Lid _, j -> go j
      | _ -> go i
    in
    go 0
  in
  let rec pat (p : Ast.pat) =
    match p.p with
    | P_any | P_const _ | P_range _ -> ()
    | P_var x -> bind x
    | P_construct (c, a) -> path p.pats c; Option.iter pat a
    | P_poly (_, a) -> Option.iter pat a
    | P_tuple l | P_list l | P_array l -> List.iter pat l
    | P_cons (a, b) | P_or (a, b) -> pat a; pat b
    | P_record fs -> List.iter (fun (n, at, v) -> path at n; match v with Some v -> pat v | None -> bind (last n)) fs
    | P_alias (a, x) -> bind x; pat a
    | P_typed (a, t) -> text p.pats t; pat a
    | P_exception a -> pat a
  in
  let param (p : param) = pat p.ppat; Option.iter (text p.ps) p.ptype in
  let binding b = pat b.bpat; List.iter param b.bparams; Option.iter (text b.bs) b.btype in
  let rec expr e =
    (match e.d with
     | Ident [ x ] -> names := (e.s, x) :: !names
     | Ident p | Construct (p, _) | Field (_, p) | Set_field (_, p, _) -> path e.s p
     | Open (p, _) -> opens := true; module_ e.s (List.hd p)
     | Record (_, fs) -> List.iter (fun (n, at, v) -> path at n; if v = None then names := (at, last n) :: !names) fs
     | Typed (_, t) -> text e.s t
     | Fun (ps, _) -> List.iter param ps
     | Let (_, bs, _) -> List.iter binding bs
     | Match (_, cs) | Try (_, cs) | Function cs -> List.iter (fun c -> pat c.cpat) cs
     | For (x, _, _, _, _) -> bind x
     | Jsx { tag = _ :: _ :: _ as p; tags; _ } -> path tags p
     | _ -> ());
    List.iter expr (children e)
  in
  List.iter
    (fun (it : Items.item) ->
      match it.kind with
      | Open_ p -> opens := true; module_ it.start (List.hd p)
      | Lets (_, bs) -> List.iter (fun b -> binding b; List.iter (fun (p : param) -> Option.iter expr p.default) b.bparams; expr b.bexpr) bs
      | Component c -> List.iter (fun (p : param) -> param p; Option.iter expr p.default) c.cparams; expr c.cbody
      | Other (("type" | "exception"), _, _) -> text it.start (String.sub src it.start (it.stop - it.start))
      | Other (_, _, Some (at, m)) -> no at "%s" m
      | Other (w, _, None) -> no it.start "`%s` is more than a demo may use" w)
    items;
  List.iter
    (fun (at, x) ->
      if List.mem x others || String.starts_with ~prefix:"unsafe_" x then no at "%s isn't one of the functions a demo may use" x
      else if not (List.mem x values || Hashtbl.mem bound x || !opens) then no at "%s isn't one of the functions a demo may use, nor of its own" x)
    !names;
  List.sort_uniq compare !found

(** Every .lyno file of the folder, in its own words: file:line: what. There is no other code in it. *)
let look dir =
  let rec files rel =
    Array.to_list (Sys.readdir (Filename.concat dir rel)) |> List.sort compare
    |> List.concat_map (fun n ->
           let rel = if rel = "" then n else rel ^ "/" ^ n in
           if n.[0] = '.' then [] else if Sys.is_directory (Filename.concat dir rel) then files rel else if Lyn.Source_file.is n || List.exists (Filename.check_suffix n) [ ".ml"; ".mli" ] then [ rel ] else [])
  in
  List.concat_map
    (fun rel ->
      if not (Lyn.Source_file.is rel) then [ rel ^ ":1: a demo's code is in .lyno or .lml files" ] else
      let src = Project.read_file (Filename.concat dir rel) in
      let line at = 1 + String.fold_left (fun n c -> if c = '\n' then n + 1 else n) 0 (String.sub src 0 (min at (String.length src))) in
      match refused src with
      | l -> List.map (fun (at, m) -> Printf.sprintf "%s:%d: %s" rel (line at) m) l
      | exception Mistake (at, m) -> [ Printf.sprintf "%s:%d: %s" rel (line at) m ])
    (files "")

(** The folders the compiler is in: read before anything is refused *)
let compilers () =
  let t = Lazy.force Build.tools in
  let up p = Filename.dirname p in
  let linked = let rec go = function "-I" :: d :: l -> d :: go l | _ :: l -> go l | [] -> [] in go (Build.extra_link ()) in
  (* (OCaml in a folder of the user's, as opam has it: bin, lib and what is beside them) *)
  let places = [ up (up t.where); up t.where; t.where ] @ t.includes @ linked @ Option.to_list (Sys.getenv_opt "OPAM_SWITCH_PREFIX") in
  let home = match Unix.getpwuid (Unix.getuid ()) with u -> Build.real u.pw_dir | exception Not_found -> "" in
  List.filter (fun p -> let p = Build.real p in p <> "/" && p <> home && not (String.starts_with ~prefix:(p ^ "/") home)) places

(** macOS's own clang, ld and others only ask xcrun which ones to start, and it keeps the answers where a confined
    process may not write: it would look for them again each time, for seconds. So they are asked for before. *)
let without_xcrun () =
  let ask args = match Build.run "/usr/bin/xcrun" args with true, out, _ -> Some (String.trim out) | _ -> None in
  match (ask [ "-f"; "clang" ], ask [ "--show-sdk-path" ]) with
  | Some clang, Some sdk ->
      Unix.putenv "PATH" (Filename.dirname clang ^ ":" ^ Option.value ~default:"/usr/bin:/bin" (Sys.getenv_opt "PATH"));
      if Sys.getenv_opt "SDKROOT" = None then Unix.putenv "SDKROOT" sdk
  | _ -> ()

(** Looks at it, then builds it, in the folder it is in: a compiler asks where it is, too, and what
    it writes on its way is there as well. [build] is what `lyno build` does. *)
let main dir build =
  let dir = Build.real dir in
  Sys.chdir dir;
  Filename.set_temp_dir_name dir;
  Unix.putenv "TMPDIR" dir;
  (match look dir with
   | [] -> ()
   | l -> print_endline "This demo isn't built, because of what it uses:"; List.iter print_endline l; exit 1);
  let more = List.map (fun p -> (p, Lyn.Confine.Run)) (compilers ()) in
  let more = match Sys.getenv_opt "BISECT_FILE" with Some f when f <> "" -> (Filename.dirname f, Lyn.Confine.All) :: more | _ -> more in (* (make coverage) *)
  if Lyn.Confine.system () = "macos" then without_xcrun ();
  match Lyn.Confine.start ~build:true dir more with
  | exception Lyn.Confine.Can't why -> print_endline ("It isn't built: " ^ why); exit 3
  | () -> build dir
