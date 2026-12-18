(** What a handler is given: onInput={fun e -> name := Event.value e}. Types for OCaml: the browser runs it. *)

type t = Event

let only _ = failwith "This is for a handler: it runs in the browser"
let value (_ : t) : string = only ()
let checked (_ : t) : bool = only ()
let key (_ : t) : string = only ()
let shift (_ : t) : bool = only ()
let ctrl (_ : t) : bool = only ()
let prevent (_ : t) : unit = only ()
let stop (_ : t) : unit = only ()
let field (_ : t) (_ : string) : string = only ()
let fields (_ : t) : (string * string) list = only ()
let reset (_ : t) : unit = only ()
let files (_ : t) : Browser.file list = only ()
let set_data (_ : t) (_ : string) : unit = only ()
let data (_ : t) : string = only ()
