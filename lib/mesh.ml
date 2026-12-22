(** Other Lyn apps whose server functions this one calls as if they were its own:

      let () = Mesh.register "billing" "http://billing:8080" ~prefixes:[ "Billing." ]

    A call to a server function that isn't here and whose name starts with a prefix goes to that service's
    /_lyn/rpc, signed with LYN_SERVICE_SECRET (the same in every service), with the user's id. The service checks the
    signature and runs the function as that user. Plain HTTP only: services talk inside a private network. *)

type service = { name : string; urls : string list; prefixes : string list; timeout : int; retries : int }

let services : service list ref = ref []
let lock = Mutex.create ()
let next = ref 0

let self_name () = Config.string ~default:"app" "LYN_SERVICE_NAME"
let secret () = match Config.get "LYN_SERVICE_SECRET" with Some s when String.length s >= 16 -> Some s | _ -> None

let register name url ?(prefixes = []) ?(timeout = 10) ?(retries = 1) () =
  let urls = List.filter (( <> ) "") (List.map String.trim (String.split_on_char ',' url)) in
  List.iter (fun u -> if not (String.starts_with ~prefix:"http://" u) then failwith (Printf.sprintf "Mesh.register %S: %S isn't an http:// address" name u)) urls;
  if urls = [] then failwith (Printf.sprintf "Mesh.register %S: no address" name);
  services := List.filter (fun s -> s.name <> name) !services @ [ { name; urls; prefixes; timeout = max 1 timeout; retries = max 0 retries } ]

(** The service a server function is in, when it isn't here *)
let route fn = List.find_opt (fun s -> List.exists (fun p -> p <> "" && String.starts_with ~prefix:p fn) s.prefixes) !services

let json () : Json.t =
  Arr
    (List.map
       (fun s ->
         Json.Obj
           [ ("name", Str s.name); ("url", Str (List.hd s.urls)); ("urls", Arr (List.map (fun u -> Json.Str u) s.urls)); ("replicas", Json.int (List.length s.urls));
             ("prefixes", Arr (List.map (fun p -> Json.Str p) s.prefixes)); ("timeoutSeconds", Json.int s.timeout); ("retries", Json.int s.retries); ("signed", Bool (secret () <> None)) ])
       !services)

(* ---- signing ---- *)

let signature ~secret ~time ~from ~user body = Crypto.hmac_sha256_hex ~key:secret (String.concat "\n" [ time; from; user; body ])

(** For a call that came signed: the calling service and the user's id; None when it isn't signed rightly *)
let verify (r : Http.Request.t) =
  match (secret (), Http.Request.header r "x-lyn-service", Http.Request.header r "x-lyn-service-time", Http.Request.header r "x-lyn-service-signature") with
  | Some secret, Some from, Some time, Some sg -> (
      let user = Option.value ~default:"" (Http.Request.header r "x-lyn-service-user") in
      match float_of_string_opt time with
      | Some t when Float.abs (Unix.time () -. t) <= 60. && Crypto.constant_time_eq sg (signature ~secret ~time ~from ~user r.body) -> Some (from, user)
      | _ -> None)
  | _ -> None

(* ---- a small HTTP client ---- *)

let split_url u =
  let rest = String.sub u 7 (String.length u - 7) in
  let hostport, path = match String.index_opt rest '/' with Some i -> (String.sub rest 0 i, String.sub rest i (String.length rest - i)) | None -> (rest, "") in
  let host, port = match String.rindex_opt hostport ':' with Some i -> (String.sub hostport 0 i, int_of_string_opt (String.sub hostport (i + 1) (String.length hostport - i - 1)) |> Option.value ~default:80) | None -> (hostport, 80) in
  (host, port, path)

let post ~timeout url headers body =
  let host, port, base = split_url url in
  let addr = match Unix.getaddrinfo host (string_of_int port) [ AI_SOCKTYPE SOCK_STREAM ] with a :: _ -> a.ai_addr | [] -> failwith ("no address for " ^ host) in
  let s = Unix.socket ~cloexec:true (Unix.domain_of_sockaddr addr) SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> try Unix.close s with _ -> ())
    (fun () ->
      Unix.setsockopt_float s SO_RCVTIMEO (float_of_int timeout);
      Unix.setsockopt_float s SO_SNDTIMEO (float_of_int timeout);
      Unix.connect s addr;
      let head =
        Printf.sprintf "POST %s/_lyn/rpc HTTP/1.1\r\nHost: %s\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n%s\r\n" base host (String.length body)
          (String.concat "" (List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n") headers))
      in
      Http.write_all s (head ^ body);
      let buf = Buffer.create 4096 and chunk = Bytes.create 65536 in
      let rec read () = match Unix.read s chunk 0 65536 with 0 -> () | n -> Buffer.add_subbytes buf chunk 0 n; if Buffer.length buf < 50_000_000 then read () in
      read ();
      let text = Buffer.contents buf in
      match Http.find text "\r\n\r\n" 0 with
      | None -> failwith "no answer"
      | Some i ->
          let status = match String.split_on_char ' ' (String.sub text 0 (min i 64)) with _ :: c :: _ -> int_of_string_opt c |> Option.value ~default:502 | _ -> 502 in
          (status, String.sub text (i + 4) (String.length text - i - 4)))

(** Calls fn in service s: the status and answer of its /_lyn/rpc *)
let call s ~user (j : Json.t) : int * Json.t =
  let body = Json.to_string j in
  let time = Printf.sprintf "%.0f" (Unix.time ()) in
  let from = self_name () in
  let headers = match secret () with
    | Some secret -> [ ("X-Lyn-Service", from); ("X-Lyn-Service-Time", time); ("X-Lyn-Service-User", user); ("X-Lyn-Service-Signature", signature ~secret ~time ~from ~user body) ]
    | None -> [ ("X-Lyn-Rpc", "1") ] in
  let rec attempt n =
    let url = Ctx.locked lock (fun () -> incr next; List.nth s.urls (!next mod List.length s.urls)) in
    match post ~timeout:s.timeout url headers body with
    | status, text -> ( match Json.parse text with Ok j -> (status, j) | Error _ -> (502, Json.Obj [ ("ok", Bool false); ("error", Str (s.name ^ " didn't answer in JSON")) ]))
    | exception e -> if n < s.retries then attempt (n + 1) else (Log.error "mesh %s: %s" s.name (Printexc.to_string e); (503, Json.Obj [ ("ok", Bool false); ("error", Str (s.name ^ " can't be reached")) ]))
  in
  attempt 0
