(** What belongs to the request a thread is answering. One thread answers one request at a time, and nothing here is
    kept after it. *)

type t = {
  mutable title : string;
  mutable outer : bool; (* a layout is being made: what the page itself said stays *)
  mutable head : (string * string) list; (* key, tag *)
  mutable status : int;
  mutable redirect : string option;
  mutable headers : (string * string) list;
  seed : string; (* makes the ids of this page's islands its own *)
  mutable islands : int;
  mutable components : string list; (* those the browser runs on this page *)
  data : (string, Obj.t) Hashtbl.t;
}

let make () =
  { title = ""; outer = false; head = []; status = 200; redirect = None; headers = []; seed = Crypto.random_hex 4; islands = 0; components = []; data = Hashtbl.create 8 }

let lock = Mutex.create ()
let all : (int, t) Hashtbl.t = Hashtbl.create 64

let locked m f =
  Mutex.lock m;
  match f () with
  | x -> Mutex.unlock m; x
  | exception e -> Mutex.unlock m; raise e

let find () = locked lock (fun () -> Hashtbl.find_opt all (Thread.id (Thread.self ())))

(** The running request's. Outside one (a job, a test) it is a new one each time *)
let current () = match find () with Some c -> c | None -> make ()

let run f =
  let id = Thread.id (Thread.self ()) in
  let outer = find () in
  let c = make () in
  locked lock (fun () -> Hashtbl.replace all id c);
  let back () = locked lock (fun () -> match outer with Some o -> Hashtbl.replace all id o | None -> Hashtbl.remove all id) in
  match f c with
  | x -> back (); x
  | exception e -> back (); raise e

(** A value of one type kept for the request *)
module Slot (T : sig type t val name : string end) = struct
  let get () : T.t option = Option.map Obj.obj (Hashtbl.find_opt (current ()).data T.name)
  let set (x : T.t) = Hashtbl.replace (current ()).data T.name (Obj.repr x)
end
