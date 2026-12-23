(** The OCaml of one file: its own code, with components as functions, then what connects it to the server: addresses,
    functions the browser may call, jobs, and how values of its types travel. *)

open Ast
open Know
open Project

let sprintf = Printf.sprintf

type made = {
  u : unit_;
  out : Lower.unit_out;
  text : string;                                                  (* the file's own code *)
  codes : (string * (string * string list * string list)) list;   (* browser code: name -> code, uses, modules *)
  jobs : (string * string) list;
}

(** Whether a component can be made by the browser, and its code if so *)
type browser_cache = (string, [ `Busy | `Made of (Component.made * Lower.unit_out) | `No of string ]) Hashtbl.t

let own_file u = Option.get u.kfile

let new_unit u : Lower.unit_out = { ufile = own_file u; holes = []; nholes = 0; calls = Hashtbl.create 8 }

(** Browser code of functions outside components, each made one time for a unit *)
let chunker (codes : (string * (string * string list * string list)) list ref) unit_out =
  let busy = Hashtbl.create 8 in
  let rec chunks (g : global) =
    if not (List.mem_assoc g.gname !codes || Hashtbl.mem busy g.gname) then (
      Hashtbl.replace busy g.gname ();
      (* a hole in it would be of another file: there are none, since nothing in it is the server's *)
      let c = Component.chunk unit_out chunks g in
      codes := (g.gname, c) :: !codes)
  in
  chunks

let browser_ok (cache : browser_cache) (c : comp) =
  match Hashtbl.find_opt cache c.cname with
  | Some (`Busy | `Made _) -> Ok ()
  | Some (`No m) -> Error m
  | None -> (
      Hashtbl.replace cache c.cname `Busy;
      let u : Lower.unit_out = { ufile = c.cfile; holes = []; nholes = 0; calls = Hashtbl.create 1 } in
      match Component.browser u (chunker (ref []) u) c with
      | m -> Hashtbl.replace cache c.cname (`Made (m, u)); Ok ()
      | exception Mistake (pos, m) ->
          let m = sprintf "%s (%s:%d)" m c.cfile.path (c.cfile.line pos) in
          Hashtbl.replace cache c.cname (`No m);
          Error m)

let guard_text = function
  | Auth -> "Lyn.Guard.Auth"
  | Permission p -> sprintf "Lyn.Guard.Permission %S" p
  | Role r -> sprintf "Lyn.Guard.Role %S" r
  | Rate (n, s) -> sprintf "Lyn.Guard.Rate (%d, %d)" n s
  | Public -> "Lyn.Guard.Public"

let guards_text l = "[" ^ String.concat "; " (List.map guard_text l) ^ "]"

let defined (i : Items.item) =
  match i.kind with Component c -> [ c.cname ] | Lets (_, bs) -> List.concat_map (fun b -> pat_vars b.bpat) bs | _ -> []

(** The file as OCaml, without the part that needs types *)
let first t (cache : browser_cache) u : made option =
  if not u.lyno then Some { u; out = new_unit u; text = sprintf "# 1 %S\n%s\n;;\n" u.path u.src; codes = []; jobs = [] }
  else
  guarded t u (fun () ->
      let file = own_file u in
      let out = new_unit u in
      let codes = ref [] in
      let chunks = chunker codes out in
      let b = Buffer.create (String.length u.src * 2) in
      let jobs = ref [] in
      let holes_from = ref 0 in
      let put (i : Items.item) text =
        (* the places whose types matter, before what uses them *)
        if out.nholes > !holes_from then (
          for k = !holes_from + 1 to out.nholes do Printf.bprintf b "let __h%d = Lyn.Ui.hole ();;\n" k done;
          holes_from := out.nholes);
        Printf.bprintf b "# %d %S\n" (file.line i.start) file.path;
        Buffer.add_string b text;
        Buffer.add_string b "\n;;\n"
      in
      List.iter
        (fun (i : Items.item) ->
          (* each item's own mistakes, so that one run shows them all *)
          ignore
            (guarded t u (fun () ->
                 let src a e = String.sub u.src a (e - a) in
                 match i.kind with
                 | Open_ _ | Other _ -> put i (src i.start i.stop)
                 | Component c ->
                     let comp = List.assoc c.cname u.comps in
                     let holes = out.holes in
                     let m = Component.island out chunks comp in
                     let rec_ = Seq.exists (fun e -> match e.d with Jsx j when is_component j -> (component t u j.tags j.tag).cname = comp.cname | _ -> false) (Scope.all c.cbody) in
                     (* a function given to it can only come from the browser: the server's form isn't used *)
                     let fn = List.exists is_fun_param comp.cparams && browser_ok cache comp = Ok () in
                     if fn then out.holes <- holes
                     else (match m.code with Some c' -> codes := ("i:" ^ comp.cname, c') :: !codes | None -> ());
                     let plain =
                       if comp.page || (c.cname = "Layout" && last u.segs = "Layout") then None
                       else
                         match browser_ok cache comp with
                         | Error _ -> None
                         | Ok () -> ( match Component.browser out chunks comp with m -> Some m | exception Mistake _ -> None)
                     in
                     (match plain with Some { code = Some c'; _ } -> codes := (comp.cname, c') :: !codes | _ -> ());
                     let text =
                       match (plain, fn) with
                       | Some p, true -> sprintf "let %s%s" (if rec_ then "rec " else "") p.ocaml
                       | Some p, false -> if rec_ then sprintf "let rec %s\nand %s" p.ocaml m.ocaml else sprintf "let %s;;\nlet %s" p.ocaml m.ocaml
                       | None, _ -> if rec_ then sprintf "let rec %s" m.ocaml else sprintf "let %s" m.ocaml
                     in
                     put i text
                 | Lets (r, bs) ->
                     let o = Component.new_out out "" chunks in
                     let parts =
                       List.map
                         (fun b ->
                           let scope =
                             match pat_vars b.bpat with
                             | x :: _ when Hashtbl.mem u.names x -> Lazy.force (Hashtbl.find u.names x).gscope
                             | _ -> let s = Scope.make () in Scope.walk s [] b.bexpr; s
                           in
                           let ctx = Component.new_ctx ~top:true (env file scope) o in
                           (* markup in a function may end up in what the browser makes *)
                           src b.bs b.bexpr.s ^ Lower.ml ~blk:(markup ctx.env b.bexpr) ctx b.bexpr)
                         bs
                     in
                     let rec join at = function
                       | [] -> ""
                       | ((b : binding), p) :: rest -> (if at = 0 then "" else "\n" ^ sprintf "# %d %S\n" (file.line b.bs) file.path ^ "and ") ^ p ^ join 1 rest
                     in
                     let attrs = List.filter (fun (a : Items.annot) -> Items.is_ocaml_attribute a.name) i.annots in
                     let head = "let" ^ String.concat "" (List.filter_map (fun (a : Items.annot) -> if Lexer.at u.src a.at "[@@" then None else Some (src a.at a.stop)) attrs) ^ (if r then " rec " else " ") in
                     let tail = String.concat "" (List.filter_map (fun (a : Items.annot) -> if Lexer.at u.src a.at "[@@" then Some (" " ^ src a.at a.stop) else None) attrs) in
                     let first = match bs with b :: _ -> b.bs | [] -> i.start in
                     let job =
                       match ((annotations t i).role, bs) with
                       | Job _, [ ({ bpat = { p = P_var f; _ }; _ } as b) ] ->
                           let ps = match (Hashtbl.find u.names f).def with Fun_ (ps, _) -> ps | _ -> mistake i.start "A [@job] is a function: let %s () = ..." f in
                           List.iter (fun p -> if p.plabel <> Plain then mistake p.ps "A job's parameters have no labels") ps;
                           let xs = List.mapi (fun k _ -> sprintf "x%d" k) ps in
                           let enc = List.map2 (fun x p -> sprintf "Lyn.Ui.enc %s %s" (Lower.new_hole o Enc p.ps (sprintf "a value for the job %s" f)) x) xs ps in
                           jobs := (f, f) :: !jobs;
                           sprintf "\n;;\n# %d %S\nlet %s_job %s = (if false then ignore (%s %s)); Lyn.Queue.{ name = %S; args = [%s] }" (file.line b.bs) file.path f (String.concat " " xs) f
                             (String.concat " " xs)
                             (file.modname ^ "." ^ f)
                             (String.concat "; " enc)
                       | Job _, _ -> mistake i.start "A [@job] is one function with a name"
                       | _ -> ""
                     in
                     put i (String.concat "" (List.init (max 0 (file.line first - file.line i.start)) (fun _ -> "\n")) ^ head ^ join 0 (List.combine bs parts) ^ tail ^ job))))
        u.items;
      if u.broken then mistake (-1) "";
      { u; out; text = Buffer.contents b; codes = !codes; jobs = !jobs })

(* ---- with types ---- *)

let find_type t (own : unit_) unit_name path : Types.found option =
  let unit_name, path =
    match path with
    | u :: rest when String.length u > 1 && u.[0] = '=' -> (String.sub u 1 (String.length u - 1), "=" :: rest)
    | _ -> (unit_name, path)
  in
  let u = List.find (fun u -> u.mangled = unit_name) t.units in
  let from v inside =
    match v.signature with
    | None -> None
    | Some s -> Option.map (fun decl -> { Types.from = (if v == own then "" else v.mangled ^ "."); inside; unit_ = v.mangled; decl }) (List.assoc_opt inside s.types)
  in
  match path with
  | "=" :: rest -> from u rest
  | _ -> (
      match from u path with
      | Some f -> Some f
      | None -> (
          match List.rev path with
          | x :: m when m <> [] -> ( match module_ t u (List.rev m) with Some (v, rest) -> from v (rest @ [ x ]) | None -> None)
          | [ x ] -> List.find_map (fun o -> match module_ t u o with Some (v, rest) -> from v (rest @ [ x ]) | None -> None) u.opens
          | _ -> None))

let rec arrows = function Types.Arrow (l, a, b) -> let args, r = arrows b in ((l, a) :: args, r) | t -> ([], t)

(** What connects the file to the server, now that ocamlc has told the types *)
let second t (m : made) : string option =
  let u = m.u in
  let file = own_file u in
  let sg = Option.get u.signature in
  let codecs = Types.codecs (find_type t u) in
  let own = u.mangled in
  let b = Buffer.create 1024 in
  let bad pos what = mistake_in t u pos what; u.broken <- true in
  (* A call of a function of the app, on that function's line: what fails in its last call leaves no other place of the app *)
  let calls (v : unit_) (i : Items.item) name text = sprintf "\n# %d %S\n(Sys.opaque_identity (%s))\n# 1 \"made by lyno\"\n" (name_line v i name) v.path text in
  let names_at pos f = try f () with Types.Cannot m -> bad pos m; "(assert false)" in
  (* places *)
  let type_of n = match List.assoc_opt (sprintf "__h%d" n) sg.vals with Some (Types.Con (_, [ ty ])) -> ty | _ -> Types.Var "a" in
  (* what is shown, and nothing says of which type, is text *)
  let texts = List.filter_map (fun (n, use, _, _) -> match (use, type_of n) with (Lower.Node | Node_in_block | Attr), (Types.Var v) -> Some v | _ -> None) m.out.holes in
  for n = 1 to m.out.nholes do
    if not (List.exists (fun (k, _, _, _) -> k = n) m.out.holes) then
      match type_of n with Types.Var _ -> Printf.bprintf b "let () = ignore (__h%d : unit Lyn.Ui.hole);;\n" n | _ -> ()
  done;
  List.iter
    (fun (n, use, pos, what) ->
      let name = sprintf "__h%d" n in
      let ty = match type_of n with Types.Var v when List.mem v texts -> Types.Con ([ "string" ], []) | ty -> ty in
      let set field v = Printf.bprintf b "let () = %s.Lyn.Ui.%s <- %s;;\n" name field v in
      let say f = try f () with Types.Cannot m -> bad pos (sprintf "%s: %s" what m) in
      let weak = match ty with Types.Var _ -> true | _ -> false in
      if weak && use <> Lower.Arg then say (fun () -> Types.cannot "its type isn't settled: say it, as in (x : int)")
      else
        match use with
        | Lower.Enc -> say (fun () -> set "enc" (fst (Types.codec codecs ~dec:false own ty)))
        | Node -> say (fun () -> set "node" (Types.node codecs ~html:false own ty))
        | Node_in_block -> say (fun () -> set "node" (Types.node codecs ~html:true own ty))
        | Attr -> say (fun () -> set "attr" (Types.attr codecs own ty))
        | Cmp -> say (fun () -> Types.comparable codecs own ty)
        | Arg -> (
            match ty with
            | Var _ -> Printf.bprintf b "let () = ignore (%s : unit Lyn.Ui.hole);;\n" name
            | Con ([ "unit" ], []) -> ()
            | Con (c, []) when List.mem (Types.base c) [ [ "Event"; "t" ]; [ "Prelude"; "Event"; "t" ]; [ "Lyn__Event"; "t" ]; [ "Lyn__Prelude"; "Event"; "t" ] ] -> ()
            | _ -> bad pos (sprintf "%s: a handler is given the event, not a value of the type %s. Write fun _ -> ..." what (Types.show ty))))
    (List.rev m.out.holes);
  (* server functions its browser code calls *)
  Hashtbl.iter
    (fun _ (g : global) ->
      let v = List.find (fun v -> v.path = g.gfile.path) t.units in
      let f = last (String.split_on_char '.' g.gname) in
      let item = List.find (fun (i : Items.item) -> List.mem f (defined i) && (annotations t i).role = Server_) v.items in
      let a = annotations t item in
      let say m = mistake_in t v item.start m; u.broken <- true in
      if List.for_all (function Rate _ -> true | _ -> false) a.guards then
        say (sprintf "`%s` is called by the browser, and nothing says who may: add [@auth], [@permission \"...\"], [@role \"...\"], or [@public] for everybody" f);
      match List.assoc_opt f (Option.get v.signature).vals with
      | None -> ()
      | Some ty -> (
          let args, r = arrows ty in
          let xs = List.mapi (fun k _ -> sprintf "x%d" k) args in
          match
            let ds =
              List.map2
                (fun x (l, a) ->
                  let d = snd (Types.codec codecs ~dec:true v.mangled a) in
                  match l with
                  | Plain -> sprintf "(%s %s)" d x
                  | Lab n -> sprintf "~%s:(%s %s)" n d x
                  | Opt n -> sprintf "?%s:(match %s with Lyn.Json.Null -> None | x -> Lyn.Codec.d_option %s x)" n x d)
                xs args
            in
            sprintf "let () = Lyn.Rpc.register %S ~guards:%s ~params:%d ~names:[%s] (function [%s] -> (fun () -> %s %s) | _ -> raise (Lyn.Codec.Wrong \"another number of values\"));;\n" g.gname
              (guards_text a.guards) (List.length args) (String.concat "; " (List.mapi (fun k (l, _) -> match l with Plain -> sprintf "%S" (sprintf "arg%d" (k + 1)) | Lab n | Opt n -> sprintf "%S" n) args)) (String.concat "; " xs)
              (fst (Types.codec codecs ~dec:false v.mangled r))
              (calls v item f ((if v == u then f else g.gml) ^ " " ^ String.concat " " ds))
          with
          | text -> Buffer.add_string b text
          | exception Types.Cannot m -> say (sprintf "`%s` is called by the browser: %s" f m)))
    m.out.calls;
  (* what the file offers by itself *)
  let query pos f ps =
    let args, _ = match List.assoc_opt f sg.vals with Some ty -> arrows ty | None -> ([], Types.Var "a") in
    ignore ps;
    String.concat " "
      (List.map
         (fun (l, a) ->
           match l with
           | Plain -> ( match a with Types.Con ([ "unit" ], []) -> "()" | _ -> bad pos "What comes from the address has names: let show ~id () = ..."; "()")
           | Lab n -> sprintf "~%s:(Lyn.Page.arg __q %S %s)" n n (names_at pos (fun () -> Types.of_text codecs own a))
           | Opt n -> sprintf "?%s:(Lyn.Page.opt __q %S %s)" n n (names_at pos (fun () -> Types.of_text codecs own a)))
         args)
  in
  let check_params pos path f =
    let args, _ = match List.assoc_opt f sg.vals with Some ty -> arrows ty | None -> ([], Types.Var "a") in
    let names = List.filter_map (fun (l, _) -> match l with Lab n | Opt n -> Some n | Plain -> None) args in
    List.iter
      (fun seg -> if seg <> "" && seg.[0] = ':' then let n = String.sub seg 1 (String.length seg - 1) in if not (List.mem n names) then bad pos (sprintf "The address %s gives `%s`: take it, as in ~%s" path n n))
      (String.split_on_char '/' path)
  in
  List.iter
    (fun (i : Items.item) ->
      match annotations t i with
      | exception Mistake (p, m) -> bad p m
      | a -> (
          let f = match defined i with f :: _ -> f | [] -> "" in
          let full = file.modname ^ "." ^ f in
          let guards = guards_text a.guards in
          List.iter (function Permission p -> check_permission t u a.at p | Role r -> check_role t u a.at r | _ -> ()) a.guards;
          let unit_function what =
            match List.assoc_opt f sg.vals with
            | Some (Types.Arrow (Plain, Con ([ "unit" ], []), _)) -> ()
            | _ -> bad i.start (sprintf "A [@%s] takes (): let %s () = ..." what f)
          in
          match a.role with
          | Page_ (_, path) ->
              check_params i.start path ("c_" ^ f);
              let around = List.map (fun v -> sprintf "(%S, fun __k -> %s.c_Layout ~children:__k ())" (String.concat "." v.segs ^ ".Layout") v.mangled) (layouts t u) in
              Printf.bprintf b "let () = Lyn.Page.add %S ~name:%S ~guards:%s ~layouts:[%s] (fun __q -> %s);;\n" path full guards (String.concat "; " around) (calls u i f (sprintf "c_%s %s" f (query i.start ("c_" ^ f) ())))
          | Endpoint (meth, path, cross) ->
              check_params i.start path f;
              (match List.assoc_opt f sg.vals with
              | Some ty -> (match snd (arrows ty) with
                  | Con (c, []) when List.mem (Types.base c) [ [ "Response"; "t" ]; [ "Lyn__Response"; "t" ]; [ "Prelude"; "Response"; "t" ]; [ "Http"; "response" ]; [ "Lyn__Http"; "response" ] ] -> ()
                  | r -> bad i.start (sprintf "An endpoint gives a Response.t, not %s: Response.text \"...\", Response.json ..." (Types.show r)))
              | None -> ());
              Printf.bprintf b "let () = Lyn.Page.endpoint %S %S ~name:%S ~guards:%s ~cross_site:%b (fun __q -> %s);;\n" meth path full guards cross (calls u i f (f ^ " " ^ query i.start f ()))
          | Job { queue; tries } ->
              let args, _ = match List.assoc_opt f sg.vals with Some ty -> arrows ty | None -> ([], Types.Var "a") in
              let xs = List.mapi (fun k _ -> sprintf "x%d" k) args in
              let ds = List.map2 (fun x (_, ty) -> sprintf "(%s %s)" (names_at i.start (fun () -> snd (Types.codec codecs ~dec:true own ty))) x) xs args in
              Printf.bprintf b "let () = Lyn.Queue.register %S ~queue:%S ~tries:%d (function [%s] -> ignore %s | _ -> failwith \"another number of values\");;\n" full queue tries (String.concat "; " xs) (calls u i f (f ^ " " ^ String.concat " " ds))
          | Schedule cron -> unit_function "schedule"; Printf.bprintf b "let () = Lyn.Schedule.add %S %S (fun () -> ignore %s);;\n" full cron (calls u i f (f ^ " ()"))
          | Admin { group; kind; title; order; view; description; icon; confirm; columns } ->
              if not (List.exists (function Permission _ | Role _ -> true | _ -> false) a.guards) then
                bad i.start (sprintf "Nothing says who may open the admin panel `%s`: add [@permission \"...\"] or [@role \"...\"]" f);
              let args, r = match List.assoc_opt f sg.vals with Some ty -> arrows ty | None -> ([], Types.Var "a") in
              let params = List.filter_map (fun (l, ty) -> match l with
                  | Lab n -> Some (sprintf "(%S, %S, true)" n (Types.show ty)) | Opt n -> Some (sprintf "(%S, %S, false)" n (Types.show ty)) | Plain -> None) args in
              (match r with
               | Con (c, []) when List.mem (Types.base c) [ [ "Admin"; "view" ]; [ "Lyn__Admin"; "view" ]; [ "Prelude"; "Admin"; "view" ] ] -> ()
               | r -> bad i.start (sprintf "An admin panel gives an Admin.view, not %s" (Types.show r)));
              (* the view a panel gives, when [@admin] doesn't say: what its body makes *)
              let view =
                if view <> "" then view
                else if kind = "action" then "action"
                else
                  let body = String.sub u.src i.start (i.stop - i.start) in
                  let has w = Lyn.Http.find body w 0 <> None in
                  if has "Admin.table" then "table" else if has "Admin.stats" then "stats" else if has "Admin.chart" then "chart" else if has "Admin.detail" then "detail"
                  else if has "Admin.text" then "log" else "custom"
              in
              let line = line_of u.starts i.start in
              Printf.bprintf b "let () = Lyn.Admin.add %S ~group:%S ~kind:%S ~title:%S ~order:%d ~guards:%s ~params:[%s] ~view:%S ~description:%S ~icon:%S ~confirm:%S ~columns:[%s] ~source:%S (fun __q -> %s);;\n"
                full group kind title order guards (String.concat "; " params) view description icon confirm (String.concat "; " (List.map (Printf.sprintf "%S") columns)) (Printf.sprintf "%s:%d" u.path line) (calls u i f (f ^ " " ^ query i.start f ()))
          | Server_ | Plain_ -> ()))
    u.items;
  if last u.segs = "NotFound" || last u.segs = "Not_found" then
    if List.mem_assoc "NotFound" u.comps then
      Printf.bprintf b "let () = Lyn.Page.not_found_page (fun () -> c_NotFound ()) ~layouts:[%s];;\n"
        (String.concat "; " (List.map (fun v -> sprintf "(%S, fun __k -> %s.c_Layout ~children:__k ())" (String.concat "." v.segs ^ ".Layout") v.mangled) (layouts t u)));
  (* browser code *)
  List.iter
    (fun (n, (js, uses, modules)) ->
      let l x = "[" ^ String.concat "; " (List.map (sprintf "%S") x) ^ "]" in
      Printf.bprintf b "let () = Lyn.Ui.register_js %S ~uses:%s ~modules:%s %S;;\n" n (l uses) (l modules) js)
    m.codes;
  if u.broken then None else Some (Buffer.contents codecs.defs ^ ";;\n" ^ Buffer.contents b)
