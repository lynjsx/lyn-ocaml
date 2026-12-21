(** Answers that are worth keeping for a while, in this process's memory:
    let prices = Cache.make ~seconds:60 ()     Cache.get prices id (fun () -> ask_for_price id)
    Studio lists the keys of every cache (never the values), and can forget one or all. *)

type ('k, 'v) t = { seconds : float; most : int; lock : Mutex.t; table : ('k, float * 'v) Hashtbl.t }

(** What Studio sees of a cache: its keys as text, when each runs out, how big each value is; and how to forget *)
type listing = { name : string; keys : unit -> (string * float * int) list; forget_key : string -> bool; flush : unit -> unit }

let caches : listing list ref = ref []
let registry_lock = Mutex.create ()

(** A key as text: a string or a number as it is, anything else by its shape *)
let show_key (k : Obj.t) =
  if Obj.is_int k then string_of_int (Obj.obj k : int)
  else if Obj.tag k = Obj.string_tag then (Obj.obj k : string)
  else if Obj.tag k = Obj.double_tag then Printf.sprintf "%g" (Obj.obj k : float)
  else try "#" ^ String.sub (Digest.to_hex (Digest.string (Marshal.to_string k [ Marshal.No_sharing; Marshal.Closures ]))) 0 12 with _ -> "#?"

let size (v : Obj.t) = try Obj.reachable_words v * (Sys.word_size / 8) with _ -> 0

let make ~seconds ?(most = 1000) ?name () =
  let c = { seconds = float_of_int seconds; most; lock = Mutex.create (); table = Hashtbl.create 16 } in
  let name = match name with Some n -> n | None -> Printf.sprintf "cache %d" (List.length !caches + 1) in
  let keys () =
    Ctx.locked c.lock (fun () -> Hashtbl.fold (fun k (until, v) l -> (show_key (Obj.repr k), until, size (Obj.repr v)) :: l) c.table [])
  in
  let forget_key text =
    Ctx.locked c.lock (fun () ->
        let found = Hashtbl.fold (fun k _ l -> if show_key (Obj.repr k) = text then k :: l else l) c.table [] in
        List.iter (Hashtbl.remove c.table) found;
        found <> [])
  in
  Ctx.locked registry_lock (fun () -> caches := !caches @ [ { name; keys; forget_key; flush = (fun () -> Ctx.locked c.lock (fun () -> Hashtbl.reset c.table)) } ]);
  c

let find c k = Ctx.locked c.lock (fun () -> match Hashtbl.find_opt c.table k with Some (until, v) when until > Unix.gettimeofday () -> Some v | _ -> None)

let put c k v =
  Ctx.locked c.lock (fun () ->
      let t = Unix.gettimeofday () in
      if Hashtbl.length c.table >= c.most then Hashtbl.filter_map_inplace (fun _ (u, v) -> if u > t then Some (u, v) else None) c.table;
      if Hashtbl.length c.table >= c.most then Hashtbl.reset c.table;
      Hashtbl.replace c.table k (t +. c.seconds, v))

let get c k f = match find c k with Some v -> v | None -> let v = f () in put c k v; v
let forget c k = Ctx.locked c.lock (fun () -> Hashtbl.remove c.table k)
let clear c = Ctx.locked c.lock (fun () -> Hashtbl.reset c.table)

(* ---- for Studio ---- *)

let all_caches () = Ctx.locked registry_lock (fun () -> !caches)

(** Every key of every cache that hasn't run out: "<cache>: <key>", when it runs out, its size *)
let entries ?(most = 200) () =
  let now = Unix.gettimeofday () in
  List.concat_map (fun l -> List.filter_map (fun (k, until, n) -> if until > now then Some (l.name ^ ": " ^ k, until, n) else None) (l.keys ())) (all_caches ())
  |> List.sort compare
  |> List.filteri (fun i _ -> i < most)

(** Forgets "<cache>: <key>" *)
let forget_entry key =
  List.exists (fun l -> let p = l.name ^ ": " in String.starts_with ~prefix:p key && l.forget_key (String.sub key (String.length p) (String.length key - String.length p))) (all_caches ())

let flush_all () = List.iter (fun l -> l.flush ()) (all_caches ())
