(** What every .lyno file can use without naming where it is from *)

type node = Ui.node

module Event = Event
module Browser = Browser
module Page = Page
module Auth = Auth
module Sql = Sql
module Queue = Queue
module Mail = Mail
module Storage = Storage
module Cache = Cache
module Json = Json
module Request = Request
module Response = Response
module Validate = Validate
module Live = Live
module Admin = Admin
module Crypto = Crypto
module Config = Config
module Log = Log
module Call = Call
module Middleware = Middleware
module Mesh = Mesh

exception Refused = Fail.Refused

(** Says no, in words the visitor reads *)
let refuse s = raise (Fail.Refused s)

(** Whether who is signed in has the permission *)
let allowed = Auth.allowed
let has_role = Auth.has_role

(** class={classes [ ("card", true); ("late", days > 3) ]} *)
let classes l = String.concat " " (List.filter_map (fun (c, on) -> if on && c <> "" then Some c else None) l)

(** Whether part stands somewhere in text: contains (String.lowercase_ascii title) "tea" *)
let contains text part = Http.find text part 0 <> None

(** A value as a part of an address: "/products?q=" ^ url_encode q *)
let url_encode = Http.url_encode
