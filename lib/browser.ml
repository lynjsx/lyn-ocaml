(** What handlers can ask of the browser. These are types for OCaml: the code that runs is the browser's. *)

type file = { name : string; size : int; kind : string }

let only _ = failwith "This is for a handler: it runs in the browser"
(** Shows another page of the app: layouts stay as they are *)
let navigate (_ : string) : unit = only ()

(** Loads a page anew, layouts too: after signing in or out *)
let load (_ : string) : unit = only ()
let reload () : unit = only ()
let refresh () : unit = only ()
let confirm (_ : string) : bool = only ()
let alert (_ : string) : unit = only ()
let focus (_ : string) : unit = only ()
let copy (_ : string) : unit = only ()
let after (_ : int) (_ : unit -> unit) : unit = only ()
let log (_ : string) : unit = only ()
let print () : unit = only ()
let upload (_ : string) (_ : file) : string = only ()
let open_dialog (_ : string) : unit = only ()
let close_dialog (_ : string) : unit = only ()
let storage_get (_ : string) : string option = only ()
let storage_set (_ : string) (_ : string) : unit = only ()

(** Today's date, as 2026-12-31: the browser's there, the server's here *)
let today () = let t = Unix.localtime (Unix.time ()) in Printf.sprintf "%04d-%02d-%02d" (t.tm_year + 1900) (t.tm_mon + 1) t.tm_mday
