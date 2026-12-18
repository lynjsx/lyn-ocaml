(** The request that is being answered *)

include Http.Request
module Slot = Ctx.Slot (struct type t = Http.Request.t let name = "request" end)

let current () = match Slot.get () with Some r -> r | None -> Http.Request.make "GET" "/"
let path () = Http.url_decode ~plus:false (current ()).path
let meth () = (current ()).meth
let query name = List.assoc_opt name (current ()).query
let header name = Http.Request.header (current ()) (String.lowercase_ascii name)
let body () = (current ()).body
let ip () = Http.Request.ip (current ())

module Form = Ctx.Slot (struct type t = (string * string) list * (string * Http.upload) list let name = "form" end)

let parts () = match Form.get () with Some f -> f | None -> let f = Http.Request.form (current ()) in Form.set f; f

(** A field of the form that was sent *)
let form name = List.assoc_opt name (fst (parts ()))
let forms name = List.filter_map (fun (n, v) -> if n = name then Some v else None) (fst (parts ()))

(** A file of the form that was sent: its name is made safe, and its kind is read from what is in it *)
let file name = List.assoc_opt name (snd (parts ()))

let json () = match Json.parse (body ()) with Ok j -> j | Error _ -> Fail.refuse "This isn't JSON"

(** Whether another site made the visitor's browser send this *)
let cross_site (r : Http.Request.t) =
  match Http.Request.header r "sec-fetch-site" with
  | Some ("same-origin" | "none") -> false
  | Some _ -> true
  | None -> (
      match Http.Request.header r "origin" with
      | None -> false
      | Some o -> (
          match (Http.find o "://" 0, Http.Request.header r "host") with
          | Some i, Some h -> String.lowercase_ascii (String.sub o (i + 3) (String.length o - i - 3)) <> String.lowercase_ascii h
          | _ -> true))
