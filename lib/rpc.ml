(** The server functions that browser code calls. The compiler registers those and no others. *)

type fn = { guards : Guard.t list; params : int; run : Json.t list -> unit -> Json.t }

let all : (string, fn) Hashtbl.t = Hashtbl.create 32
let register name ~guards ~params run = Hashtbl.replace all name { guards; params; run }

let max_batch = 100

let no status msg : int * Json.t = (status, Obj [ ("ok", Bool false); ("error", Str msg) ])
let missing = no 404 "There is no such function"

(** One call: its status and answer. Only what refuse says is told to the visitor. *)
let call (j : Json.t) : int * Json.t =
  match (Json.get j "fn", Json.get j "args") with
  | Some (Str name), (Some (Arr _) | None as args) -> (
      match Hashtbl.find_opt all name with
      | None -> missing
      | Some f -> (
          let args = match args with Some (Arr l) -> l | _ -> [] in
          try
            Guard.check name f.guards;
            let run = f.run args in
            let r = run () in
            if (Ctx.current ()).redirect <> None then failwith "Page.redirect is for pages: here the handler goes on, so use Browser.navigate there";
            (200, Obj [ ("ok", Bool true); ("result", r) ])
          with
          | Codec.Wrong m -> no 400 (if Config.production () then "The server didn't understand this" else "Wrong values for " ^ name ^ ": " ^ m)
          | Fail.Refused m -> no 422 m
          | Fail.Denied (s, m) -> no s m
          | Fail.Not_found_page -> no 404 "It isn't there any more"
          | e -> Fail.say name e; no 500 Fail.sorry))
  | _ -> no 400 "The server didn't understand this"

let answer (r : Http.Request.t) : Http.Response.t =
  let reply (status, j) = Http.Response.json ~status j in
  let kind = Option.value ~default:"" (Http.Request.header r "content-type") in
  if r.meth <> "POST" then Http.Response.with_header "Allow" "POST" (Http.Response.text ~status:405 "POST")
  else if Http.Request.header r "x-lyn-rpc" <> Some "1" || Request.cross_site r then reply (no 403 "This has to come from the site itself")
  else if not (String.starts_with ~prefix:"application/json" (String.lowercase_ascii kind)) then reply (no 415 "JSON, please")
  else
    match Json.parse r.body with
    | Error _ -> reply (no 400 "The server didn't understand this")
    | Ok j -> (
        match Json.get j "batch" with
        | Some (Arr l) when List.length l <= max_batch ->
            reply (200, Obj [ ("ok", Bool true); ("results", Arr (List.map (fun c -> match call c with s, Json.Obj o -> Json.Obj (o @ [ ("status", Json.int s) ]) | _, j -> j) l)) ])
        | Some _ -> reply (no 400 "Too many calls at once")
        | None -> reply (call j))
