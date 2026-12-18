(** Answers that are worth keeping for a while, in this process's memory:
    let prices = Cache.make ~seconds:60 ()     Cache.get prices id (fun () -> ask_for_price id) *)

type ('k, 'v) t = { seconds : float; most : int; lock : Mutex.t; table : ('k, float * 'v) Hashtbl.t }

let make ~seconds ?(most = 1000) () = { seconds = float_of_int seconds; most; lock = Mutex.create (); table = Hashtbl.create 16 }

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
