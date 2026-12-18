(** Ways for a function to say no. Everything else that goes wrong is logged, and the visitor only hears that
    something did. *)

exception Refused of string        (* refuse "...": the visitor reads this *)
exception Denied of int * string   (* 401, 403, 429 *)
exception Not_found_page

let refuse fmt = Printf.ksprintf (fun m -> raise (Refused m)) fmt
let sorry = "Something went wrong"

let say what e =
  let b = Printexc.get_raw_backtrace () in
  Log.error "%s: %s%s" what (Printexc.to_string e) (if Config.production () then "" else "\n" ^ Printexc.raw_backtrace_to_string b)
