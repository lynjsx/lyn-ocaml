(** Pages and endpoints: their addresses, and the HTML around what a page's component makes. *)

(* ---- what a component says about its page ---- *)

let title s = let c = Ctx.current () in if not (c.outer && c.title <> "") then c.title <- s

let meta name content =
  let c = Ctx.current () in
  let tag = Printf.sprintf "<meta %s=\"%s\" content=\"%s\">" (if String.contains name ':' then "property" else "name") (Html.escape name) (Html.escape content) in
  if not (c.outer && List.mem_assoc name c.head) then c.head <- List.remove_assoc name c.head @ [ (name, tag) ]

let description s = meta "description" s
let status n = (Ctx.current ()).status <- n

(** To another page of this site, instead of this one *)
let redirect url =
  if not (Html.is_local url) then failwith (Printf.sprintf "Page.redirect goes to a page of this site, not to %S" url);
  let c = Ctx.current () in
  if c.redirect = None then c.redirect <- Some url

let not_found () = raise Fail.Not_found_page

(* ---- addresses ---- *)

type answer = Page of (string * (Ui.node -> Ui.node)) list * (Http.Request.t -> Ui.node) | Endpoint of bool * (Http.Request.t -> Http.Response.t)
type route = { meth : string; path : string; segs : string list; name : string; guards : Guard.t list; answer : answer }

let routes : route list ref = ref []
let segs p = List.filter (( <> ) "") (String.split_on_char '/' p)
let is_param s = s.[0] = ':'

(** /items/new comes before /items/:id *)
let order a b = compare (List.map is_param a.segs, a.path) (List.map is_param b.segs, b.path)
let put r = routes := List.sort order (r :: !routes)

let add path ~name ~guards ~layouts make = put { meth = "GET"; path; segs = segs path; name; guards; answer = Page (layouts, make) }
let endpoint meth path ~name ~guards ~cross_site run = put { meth; path; segs = segs path; name; guards; answer = Endpoint (cross_site, run) }

let missing : ((unit -> Ui.node) * (string * (Ui.node -> Ui.node)) list) option ref = ref None
let not_found_page make ~layouts = missing := Some (make, layouts)

let matches r path : (string * string) list option =
  let rec go a b acc =
    match (a, b) with
    | [], [] -> Some acc
    | p :: a, s :: b -> if is_param p then go a b ((String.sub p 1 (String.length p - 1), Http.url_decode ~plus:false s) :: acc) else if p = Http.url_decode ~plus:false s then go a b acc else None
    | _ -> None
  in
  go r.segs path []

let value (r : Http.Request.t) name = match List.assoc_opt name r.params with Some v -> Some v | None -> List.assoc_opt name r.query

let p_int s = match int_of_string_opt s with Some i when String.length s <= 16 && String.for_all (fun c -> (c >= '0' && c <= '9') || c = '-') s -> i | _ -> not_found ()
let p_float s = match float_of_string_opt s with Some f when Float.is_finite f && String.for_all (fun c -> (c >= '0' && c <= '9') || String.contains "-+.eE" c) s -> f | _ -> not_found ()
let p_bool = function "true" | "1" | "on" -> true | "false" | "0" | "" -> false | _ -> not_found ()
let p_string (s : string) = s

(** A part of the address that has to be there *)
let arg r name parse = match value r name with Some s -> parse s | None -> not_found ()
let opt r name parse = match value r name with Some "" when not (List.mem_assoc name r.Http.Request.params) -> None | Some s -> Some (parse s) | None -> None

(* ---- the document ---- *)

let version = lazy (String.sub (Crypto.sha256_hex (String.concat "" (List.map snd Runtime_assets.files))) 0 12)
let asset n = Printf.sprintf "/_lyn/%s.js?v=%s" n (Lazy.force version)
let order_of = [ "blocks"; "context"; "components"; "server"; "live"; "call" ]
let development () = Config.env () = "development"

(** Whether the one who asks is the developer: this is development, and the request comes from this computer. Nobody else
    is told what went wrong, and nobody else's page asks for hot reloading. Another service of the app's isn't the
    developer: it would pass on to its visitor what it is told. *)
let for_developer r = development () && Local_visitor.is_local r && Http.Request.header r "x-lyn-service" = None
let developer () = match Request.Slot.get () with Some r -> for_developer r | None -> false

let origin url = match Http.find url "://" 0 with
  | Some i -> (match String.index_from_opt url (i + 3) '/' with Some j -> Some (String.sub url 0 j) | None -> Some url)
  | None -> None

let csp nonce =
  Printf.sprintf "script-src 'self' 'nonce-%s'%s; object-src 'none'; base-uri 'self'; form-action 'self'; frame-ancestors 'self'" nonce
    (String.concat "" (List.map (fun o -> " " ^ o) (List.sort_uniq compare (List.filter_map origin App.it.scripts))))

let document (c : Ctx.t) layouts body =
  let e = Html.escape in
  let nonce = Crypto.random_hex 16 in
  let b = Buffer.create (String.length body + 2048) in
  let p fmt = Printf.bprintf b fmt in
  let code, modules = Ui.needed () in
  let hot = developer () in
  let script n = p "<script src=\"%s\" nonce=\"%s\"%s></script>\n" (asset n) nonce (if n = "lyn" then " data-lyn-runtime" else "") in
  p "<!doctype html>\n<html lang=\"%s\">\n<head>\n<meta charset=\"utf-8\">\n<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n" (e App.it.lang);
  p "<title>%s</title>\n" (e (if c.title = "" then App.it.title else c.title));
  List.iter (fun (_, tag) -> p "%s\n" tag) c.head;
  if App.it.icon <> "" then p "<link rel=\"icon\" href=\"%s\">\n" (e (Html.safe_url "href" App.it.icon));
  List.iter (fun s -> p "<link rel=\"stylesheet\" href=\"%s\">\n" (e (Html.safe_url "href" s))) App.it.styles;
  if App.it.head <> "" then p "%s\n" App.it.head;
  p "<meta name=\"lyn-navigation\" content=\"%s\">\n<meta name=\"lyn-layouts\" content=\"%s\">\n<meta name=\"lyn-version\" content=\"%s\">\n" (if App.it.spa then "spa" else "full") (e (String.concat "," layouts)) (Lazy.force version);
  if hot then p "<meta name=\"lyn-hmr\" content=\"/_lyn/hmr\">\n";
  p "</head>\n<body>\n%s\n" body;
  if App.it.spa || code <> [] || hot then (
    script "lyn";
    script "nav";
    if hot then script "hmr");
  if code <> [] then (
    script "ocaml";
    List.iter (fun m -> if List.mem m modules then script m) order_of;
    p "<script data-lyn-components nonce=\"%s\">\n" nonce;
    List.iter (fun (n, js) -> p "__lyn.guard(%s,()=>{const {L,F,K,C,$}=__pe.ml;%s});\n" (Json.to_script_json (Str n)) js) code;
    p "</script>\n");
  List.iter (fun s -> p "<script src=\"%s\" nonce=\"%s\" defer></script>\n" (e (Html.safe_url "src" s)) nonce) App.it.scripts;
  p "</body>\n</html>\n";
  Http.Response.html ~status:c.status (Buffer.contents b) |> Http.Response.with_header "Content-Security-Policy" (csp nonce) |> Http.Response.with_header "Cache-Control" "private, no-store"

let slot name kid = Ui.el "lyn-slot" [ ("data-pe-slot", Ui.Str name) ] [ kid ]

(** The page inside its layouts, or where it sends the visitor *)
let render layouts make =
  let c = Ctx.current () in
  let node : Ui.node = make () in
  let away () = Option.map (fun u -> Http.Response.redirect u) c.redirect in
  match away () with
  | Some r -> r
  | None -> (
      c.outer <- true;
      let names = List.map fst layouts in
      let whole = List.fold_right (fun (name, f) inner -> f (slot name inner)) layouts node in
      let whole = if App.it.spa then slot "" whole else whole in
      match away () with Some r -> r | None -> let body = Ui.to_html whole in document c names body)

(** A page for when something is wrong. details are for the developer only. *)
let plain ?(details = "") status heading text =
  let part tag s = if s = "" then "" else Printf.sprintf "<%s>%s</%s>" tag (Html.escape s) tag in
  Http.Response.html ~status
    (Printf.sprintf "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width, initial-scale=1\"><title>%s</title><style>body{font:16px/1.5 system-ui,sans-serif;max-width:60rem;margin:12vh auto;padding:0 1.5rem;color:#1c1917;background:#fff}h1{font-size:1.4rem}pre{white-space:pre-wrap;background:#f5f5f4;padding:1rem;border-radius:8px}a{color:#b45309}</style></head><body>%s%s%s<p><a href=\"/\">To the start</a></p></body></html>"
       (if details = "" then Html.escape heading else "Lyn error") (part "h1" heading) (part "p" text) (part "pre" details))

(** What everybody else reads on a development server *)
let elsewhere = "The details are in the terminal, and in a browser on the developer's computer."

let none () =
  match !missing with
  | None -> plain 404 "There is no such page" ""
  | Some (make, layouts) -> (
      let c = Ctx.current () in
      c.status <- 404; c.redirect <- None; c.title <- ""; c.head <- []; c.outer <- false; c.components <- [];
      try render layouts make with e -> Fail.say "the not_found page" e; plain 404 "There is no such page" "")

let wants_html r = match Http.Request.header r "accept" with Some a -> Http.find a "text/html" 0 <> None | None -> false

let sign_in_first (r : Http.Request.t) msg =
  if App.it.login <> "" && r.meth = "GET" && wants_html r && r.path <> App.it.login then Http.Response.redirect (App.it.login ^ "?next=" ^ Http.url_encode r.target)
  else if wants_html r then plain 401 msg "" else Http.Response.text ~status:401 msg

(** What a program is told of an error, or the code of a page: for the developer what it was, without passwords and keys,
    and where in the app, in a line *)
let told ~developer e trace =
  if not developer then Fail.sorry else Mask.error e ^ match Fail.place trace with Some p -> Printf.sprintf " (%s)" p | None -> ""

(** Runs f and makes an answer of what goes wrong *)
let guarded (r : Http.Request.t) what f =
  try f () with
  | Fail.Denied (401, m) -> sign_in_first r m
  | Fail.Denied (s, m) -> if wants_html r then plain s m "" else Http.Response.text ~status:s m
  | Fail.Refused m -> if wants_html r then plain 422 m "" else Http.Response.text ~status:422 m
  | Fail.Not_found_page -> if wants_html r then none () else Http.Response.text ~status:404 "Not found"
  | e ->
      let trace = Printexc.get_raw_backtrace () in
      let developer = for_developer r in
      Confine.failed := Some e;
      Fail.say ~trace what e;
      if not (wants_html r) then Http.Response.text ~status:500 (told ~developer e trace)
      else if developer then plain ~details:(Mask.page (Printexc.to_string e ^ "\n" ^ Printexc.raw_backtrace_to_string trace)) 500 Fail.sorry ""
      else plain 500 Fail.sorry (if development () then elsewhere else "")

let answer (r : Http.Request.t) =
  let path = segs r.path in
  let here = if String.length r.path > 1 && (r.path.[String.length r.path - 1] = '/' || Http.find r.path "//" 0 <> None) then [] else List.filter_map (fun x -> Option.map (fun ps -> (x, ps)) (matches x path)) !routes in
  let meth = if r.meth = "HEAD" then "GET" else r.meth in
  match List.find_opt (fun (x, _) -> x.meth = meth) here with
  | None when here <> [] ->
      Http.Response.text ~status:405 "This address doesn't take that method"
      |> Http.Response.with_header "Allow" (String.concat ", " (List.sort_uniq compare (List.map (fun (x, _) -> x.meth) here)))
  | None -> if wants_html r then none () else Http.Response.text ~status:404 "Not found"
  | Some (x, params) ->
      let r = { r with params } in
      Request.Slot.set r;
      guarded r x.name (fun () ->
          match x.answer with
          | Page (layouts, make) -> Guard.check x.name x.guards; render layouts (fun () -> make r)
          | Endpoint (cross, run) ->
              (* a form on another site would send the visitor's cookie along *)
              if meth <> "GET" && (not cross) && Request.cross_site r then raise (Fail.Denied (403, "This has to come from the site itself"));
              Guard.check x.name x.guards;
              let a = run r in
              match (Ctx.current ()).redirect with Some u -> Http.Response.redirect u | None -> a)
