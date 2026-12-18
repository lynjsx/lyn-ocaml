(** What `let r = call (fun () -> ...) in` gives: the answer, when it is there, and how it is going *)
type 'a t = { data : 'a option; error : string option; loading : bool; progress : int; code : int; run : unit -> unit }
