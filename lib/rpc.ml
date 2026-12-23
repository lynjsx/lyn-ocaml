(** The server functions that browser code calls. The compiler registers those and no others. *)

type fn = { guards : Guard.t list; params : int; names : string list; run : Json.t list -> unit -> Json.t }

let all : (string, fn) Hashtbl.t = Hashtbl.create 32
let register name ~guards ~params ?(names = []) run = Hashtbl.replace all name { guards; params; names; run }

let max_batch = 100

let no status msg : int * Json.t = (status, Obj [ ("ok", Bool false); ("error", Str msg) ])
let missing = no 404 "There is no such function"

(** One call: its status and answer. Only what refuse says is told to the visitor; the developer is told the rest too. *)
let call (j : Json.t) : int * Json.t =
  match (Json.get j "fn", Json.get j "args") with
  | Some (Str name), (Some (Arr _) | None as args) -> (
      match Hashtbl.find_opt all name with
      | None -> (
          (* a function of another service *)
          match Mesh.route name with
          | Some svc -> Mesh.call svc ~user:(match Auth.current () with Some u -> u.id | None -> "") (Obj [ ("fn", Str name); ("args", Option.value ~default:(Json.Arr []) args) ])
          | None -> missing)
      | Some f -> (
          let args = match args with Some (Arr l) -> l | _ -> [] in
          try
            Guard.check name f.guards;
            let run = f.run args in
            let r = run () in
            if (Ctx.current ()).redirect <> None then failwith "Page.redirect is for pages: here the handler goes on, so use Browser.navigate there";
            (200, Obj [ ("ok", Bool true); ("result", r) ])
          with
          | Codec.Wrong m ->
              let m = Printf.sprintf "Wrong values for %s: %s" name m in
              if Page.development () then Log.warn "%s" m;
              no 400 (if Page.developer () then m else "The server didn't understand this")
          | Fail.Refused m -> no 422 m
          | Fail.Denied (s, m) -> no s m
          | Fail.Not_found_page -> no 404 "It isn't there any more"
          | e -> let trace = Printexc.get_raw_backtrace () in Fail.say ~trace name e; no 500 (Page.told ~developer:(Page.developer ()) e trace)))
  | _ -> no 400 "The server didn't understand this"

let answer (r : Http.Request.t) : Http.Response.t =
  let reply (status, j) = Http.Response.json ~status j in
  let kind = Option.value ~default:"" (Http.Request.header r "content-type") in
  if r.meth <> "POST" then Http.Response.with_header "Allow" "POST" (Http.Response.text ~status:405 "POST")
  else
  let signed = if Http.Request.header r "x-lyn-service" <> None then Mesh.verify r else None in
  if Http.Request.header r "x-lyn-service" <> None && signed = None then reply (no 403 "The signature of this service call isn't right")
  else if signed = None && (Http.Request.header r "x-lyn-rpc" <> Some "1" || Request.cross_site r) then reply (no 403 "This has to come from the site itself")
  else if not (String.starts_with ~prefix:"application/json" (String.lowercase_ascii kind)) then reply (no 415 "JSON, please")
  else
    match Json.parse r.body with
    | Error _ -> reply (no 400 "The server didn't understand this")
    | Ok j -> (
        (* a signed call from another service runs as the user it names *)
        (match signed with Some (_, id) -> Auth.Slot.set (if id = "" then None else Auth.find id) | None -> ());
        match Json.get j "batch" with
        | Some (Arr l) when List.length l <= max_batch ->
            reply (200, Obj [ ("ok", Bool true); ("results", Arr (List.map (fun c -> match call c with s, Json.Obj o -> Json.Obj (o @ [ ("status", Json.int s) ]) | _, j -> j) l)) ])
        | Some _ -> reply (no 400 "Too many calls at once")
        | None -> reply (call j))
