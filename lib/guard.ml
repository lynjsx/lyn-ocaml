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

(** Whose address it is, for counting: of an IPv6 address the first half, since whoever has one has all those that begin so;
    an IPv4 address whole, also when it is written ::ffff:192.0.2.1. Without a port that a proxy added. *)
let network a =
  let a = Local_visitor.bare (String.trim a) in
  match Unix.string_of_inet_addr (Unix.inet_addr_of_string a) with
  | exception Failure _ -> a
  | s when not (String.contains s ':') -> s
  | s when String.starts_with ~prefix:"::ffff:" s && String.contains s '.' -> String.sub s 7 (String.length s - 7)
  | s ->
      let groups s = List.filter (( <> ) "") (String.split_on_char ':' s) in
      let all = match Http.find s "::" 0 with
        | None -> groups s
        | Some i ->
            let before = groups (String.sub s 0 i) and after = groups (String.sub s i (String.length s - i)) in
            before @ List.init (max 0 (8 - List.length before - List.length after)) (fun _ -> "0") @ after
      in
      String.concat ":" (List.filteri (fun i _ -> i < 4) all) ^ "::/64"

let check name guards =
  List.iter (function
      | Rate (n, s) ->
          (* the address, also for who is signed in: an account more isn't a way round it *)
          if not (rate (Printf.sprintf "%s|%s" name (network (Request.ip ()))) n s) then raise (Fail.Denied (429, "Too often: try again in a moment"))
      | _ -> ()) guards;
  List.iter (function
      | Auth -> ignore (Auth.need_user ())
      | Permission p -> Auth.need p
      | Role _ | Rate _ | Public -> ()) guards;
  match List.filter_map (function Role r -> Some r | _ -> None) guards with
  | [] -> ()
  | l -> if not (List.mem (Auth.need_user ()).role l) then raise (Fail.Denied (403, Auth.not_yours))
