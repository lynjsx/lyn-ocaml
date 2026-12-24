(** Ways for a function to say no. Everything else that goes wrong is logged, and the visitor only hears that
    something did. *)

exception Refused of string        (* refuse "...": the visitor reads this *)
exception Denied of int * string   (* 401, 403, 429 *)
exception Not_found_page

let refuse fmt = Printf.ksprintf (fun m -> raise (Refused m)) fmt
let sorry = "Something went wrong"

(** What went wrong in this request, for Studio's profiler *)
module Last = Ctx.Slot (struct type t = exn let name = "went wrong" end)

(** Where in the app it was, as ui/index.lyno:7: the innermost place that isn't in Lyn or in OCaml's own modules *)
let place b =
  let own n = List.exists (fun prefix -> String.starts_with ~prefix n) [ "Stdlib."; "Stdlib__"; "Camlinternal"; "Unix."; "Thread."; "Lyn."; "Lyn__"; "Start__."; "Main__." ] in
  let app s = match (Printexc.Slot.name s, Printexc.Slot.location s) with Some n, Some l when not (own n || l.filename = "made by lyno") -> Some (Printf.sprintf "%s:%d" l.filename l.line_number) | _ -> None in
  Option.bind (Printexc.backtrace_slots b) (fun slots -> List.find_map app (Array.to_list slots))

(** trace: where it was, when something else ran since *)
let say ?(trace = Printexc.get_raw_backtrace ()) what e =
  Last.set e;
  Log.error "%s: %s%s" what (Printexc.to_string e) (if Config.production () then "" else "\n" ^ Printexc.raw_backtrace_to_string trace)
