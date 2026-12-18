(** Who may ask for something: [@auth], [@permission], [@role], [@rate_limit], [@public] *)

type t = Auth | Permission of string | Role of string | Rate of int * int | Public

let lock = Mutex.create ()
let counts : (string, float * int) Hashtbl.t = Hashtbl.create 64

(** At most n times in s seconds for one key. The table is emptied of what is over before it grows large. *)
let rate key n s =
  Ctx.locked lock (fun () ->
      let t = Unix.gettimeofday () in
      if Hashtbl.length counts > 10_000 then Hashtbl.filter_map_inplace (fun _ (until, c) -> if until > t then Some (until, c) else None) counts;
      match Hashtbl.find_opt counts key with
      | Some (until, c) when until > t -> if c >= n then false else (Hashtbl.replace counts key (until, c + 1); true)
      | _ -> if Hashtbl.length counts > 100_000 then false else (Hashtbl.replace counts key (t +. float_of_int s, 1); true))

let check name guards =
  List.iter (function
      | Rate (n, s) ->
          (* the address, also for who is signed in: an account more isn't a way round it *)
          if not (rate (Printf.sprintf "%s|%s" name (Request.ip ())) n s) then raise (Fail.Denied (429, "Too often: try again in a moment"))
      | _ -> ()) guards;
  List.iter (function
      | Auth -> ignore (Auth.need_user ())
      | Permission p -> Auth.need p
      | Role _ | Rate _ | Public -> ()) guards;
  match List.filter_map (function Role r -> Some r | _ -> None) guards with
  | [] -> ()
  | l -> if not (List.mem (Auth.need_user ()).role l) then raise (Fail.Denied (403, Auth.not_yours))
