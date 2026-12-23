(** live "channel" (f ()) in a component asks f again whenever someone says Live.send "channel". Pages ask every few
    seconds what happened. Nothing but "this channel changed" goes out, and channels have names made for one
    visitor, so a page can only follow what the server put on it. *)

let lock = Mutex.create ()
let keep = 1000
let cursor = ref (int_of_float (Unix.gettimeofday () *. 1000.))
let start = !cursor

type event = { id : int; channel : string; at : float }

(** The last ones, the oldest first *)
let events : event Stdlib.Queue.t = Stdlib.Queue.create ()

let now () = Ctx.locked lock (fun () -> !cursor)

let add channel =
  Ctx.locked lock (fun () ->
      incr cursor;
      Stdlib.Queue.add { id = !cursor; channel; at = Unix.gettimeofday () } events;
      if Stdlib.Queue.length events > keep then ignore (Stdlib.Queue.take events))

(** Pages that follow the channel ask again; inside a transaction, once it is saved *)
let send channel =
  (* a task that Studio runs is a process of its own, and no page asks there: the server says it for it *)
  let go () = if !Task_process.task = None then add channel else Task_process.tell (Obj [ ("live", Str channel) ]) in
  if !Sql.opened = None then go () else Sql.after_commit go

(** What is kept, the newest first *)
let kept () = Ctx.locked lock (fun () -> Stdlib.Queue.fold (fun l e -> e :: l) [] events)

let name channel =
  let who = match Auth.current () with Some u -> "u" ^ u.id | None -> "" in
  String.sub (Crypto.hmac_sha256_hex ~key:(Config.key ()) (Printf.sprintf "live\000%s\000%s" who channel)) 0 32

let answer (r : Http.Request.t) =
  let asked = List.filteri (fun i _ -> i < 100) (String.split_on_char ',' (Option.value ~default:"" (List.assoc_opt "channels" r.query))) in
  let since = Option.value ~default:0 (Option.bind (List.assoc_opt "since" r.query) int_of_string_opt) in
  let last, all = Ctx.locked lock (fun () -> (!cursor, List.of_seq (Stdlib.Queue.to_seq events))) in
  let tag = Printf.sprintf "\"%d\"" last in
  let done_ r = Http.Response.with_header "ETag" tag r |> Http.Response.with_header "Cache-Control" "no-store" in
  if Http.Request.header r "if-none-match" = Some tag && since >= last then done_ (Http.Response.empty 304)
  else
    let first = match all with { id = i; _ } :: _ when List.length all = keep -> i - 1 | _ -> start in
    let hits =
      if since >= last then []
      else if since < first then asked (* what happened in between isn't known any more *)
      else
        let changed = List.sort_uniq compare (List.filter_map (fun e -> if e.id > since then Some e.channel else None) all) in
        let names = List.map name changed in
        List.filter (fun a -> List.mem a names) asked
    in
    done_ (Http.Response.json (Obj [ ("cursor", Json.int last); ("events", Arr (List.map (fun c -> Json.Obj [ ("id", Json.int last); ("channel", Str c); ("payload", Null) ]) hits)) ]))
