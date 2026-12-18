(** For the files in tests/: `lyno test` runs them with an empty database in memory.

    let () = Test.case "a task can be added" (fun () -> Test.same (add "Milk") 1) *)

let cases : (string * (unit -> unit)) list ref = ref []
let case name f = cases := !cases @ [ (name, f) ]

exception Wrong of string

let check what ok = if not ok then raise (Wrong what)
let same a b = if a <> b then raise (Wrong "The two values aren't the same")
let same_text a b = if a <> b then raise (Wrong (Printf.sprintf "%S isn't %S" a b))

let who : Auth.user option ref = ref None

(** Does f as this user *)
let as_user u f = let before = !who in who := Some u; Fun.protect ~finally:(fun () -> who := before) f

let send ?(headers = []) ?(body = "") meth path =
  let r = Http.Request.make ~headers:(("host", "localhost") :: headers) ~body meth path in
  Ctx.run (fun _ -> Request.Slot.set r; (match !who with Some u -> Auth.Slot.set (Some u) | None -> ()); Page.guarded r path (fun () -> Server.dispatch r))

let get path = send ~headers:[ ("accept", "text/html") ] "GET" path
let post path fields = send ~headers:[ ("content-type", "application/x-www-form-urlencoded") ] ~body:(String.concat "&" (List.map (fun (k, v) -> Http.url_encode k ^ "=" ^ Http.url_encode v) fields)) "POST" path

(** Runs f the way a request would: with the user, and what f says about the answer *)
let inside f = Ctx.run (fun _ -> Request.Slot.set (Http.Request.make ~headers:[ ("host", "localhost") ] "GET" "/"); (match !who with Some u -> Auth.Slot.set (Some u) | None -> ()); f ())

let refused f = match f () with _ -> raise (Wrong "It wasn't refused") | exception Fail.Refused m -> m | exception Fail.Denied (_, m) -> m
let contains text part = Http.find text part 0 <> None

let main () =
  Log.quiet := true;
  let bad = ref 0 in
  List.iter
    (fun (name, f) ->
      match inside f with
      | () -> Printf.printf "ok    %s\n%!" name
      | exception e -> incr bad; Printf.printf "FAIL  %s: %s\n%!" name (match e with Wrong m -> m | Fail.Refused m -> "refused: " ^ m | e -> Printexc.to_string e))
    !cases;
  Printf.printf "%d passed, %d failed\n" (List.length !cases - !bad) !bad;
  exit (if !bad = 0 then 0 else 1)
