(** [@schedule "0 3 * * *"]: minute, hour, day of the month, month, day of the week (0 and 7 are Sunday), in the
    server's time zone *)

type t = { minute : int -> bool; hour : int -> bool; day : int -> bool; month : int -> bool; weekday : int -> bool; any_day : bool; any_weekday : bool }

let field what lo hi s : (int -> bool, string) result =
  let number n = match int_of_string_opt n with Some i when i >= lo && i <= hi && String.for_all (fun c -> c >= '0' && c <= '9') n -> i | _ -> failwith (Printf.sprintf "%s goes from %d to %d, not %S" what lo hi n) in
  let part p =
    let range, step =
      match String.split_on_char '/' p with
      | [ r ] -> (r, 1)
      | [ r; s ] -> (r, match int_of_string_opt s with Some i when i > 0 -> i | _ -> failwith (Printf.sprintf "%S isn't a step" s))
      | _ -> failwith (Printf.sprintf "%S isn't understood" p)
    in
    let a, b =
      if range = "*" then (lo, hi)
      else match String.split_on_char '-' range with
        | [ a ] -> let a = number a in (a, if step > 1 then hi else a)
        | [ a; b ] -> let a = number a and b = number b in if b < a then failwith (Printf.sprintf "%S goes backwards" range) else (a, b)
        | _ -> failwith (Printf.sprintf "%S isn't understood" range)
    in
    fun x -> x >= a && x <= b && (x - a) mod step = 0
  in
  match List.map part (String.split_on_char ',' s) with
  | l -> Ok (fun x -> List.exists (fun f -> f x) l)
  | exception Failure m -> Error m

let parse s : (t, string) result =
  match List.filter (( <> ) "") (String.split_on_char ' ' s) with
  | [ m; h; d; mo; w ] -> (
      match (field "The minute" 0 59 m, field "The hour" 0 23 h, field "The day" 1 31 d, field "The month" 1 12 mo, field "The weekday" 0 7 w) with
      | Ok minute, Ok hour, Ok day, Ok month, Ok wd -> Ok { minute; hour; day; month; weekday = (fun x -> wd x || (x = 0 && wd 7)); any_day = d = "*"; any_weekday = w = "*" }
      | Error e, _, _, _, _ | _, Error e, _, _, _ | _, _, Error e, _, _ | _, _, _, Error e, _ | _, _, _, _, Error e -> Error e)
  | _ -> Error "it has five parts: minute, hour, day, month, weekday"

(** As cron does it: with both a day and a weekday, either one is enough *)
let due t (tm : Unix.tm) =
  t.minute tm.tm_min && t.hour tm.tm_hour && t.month (tm.tm_mon + 1)
  && (let d = t.day tm.tm_mday and w = t.weekday tm.tm_wday in if t.any_day || t.any_weekday then d && w else d || w)

type task = { name : string; cron : string; at : t; run : unit -> unit; mutable busy : bool }

let tasks : task list ref = ref []
let add name cron run = match parse cron with Ok at -> tasks := !tasks @ [ { name; cron; at; run; busy = false } ] | Error e -> failwith (cron ^ ": " ^ e)

let run t =
  if t.busy then Log.warn "%s is still running: this time is left out" t.name
  else (
    t.busy <- true;
    (try Ctx.run (fun _ -> t.run ()) with e -> Fail.say ("schedule " ^ t.name) e);
    t.busy <- false)

let start () =
  if !tasks <> [] then (
    Sql.batch "CREATE TABLE IF NOT EXISTS lyn_schedule (name TEXT PRIMARY KEY, minute INTEGER NOT NULL)";
    ignore
      (Thread.create
         (fun () ->
           while true do
             let t = Unix.gettimeofday () in
             let minute = int_of_float t / 60 in
             (try
                List.iter
                  (fun task ->
                    if due task.at (Unix.localtime t) then
                      (* once a minute, also when the server starts again in the same one *)
                      if Sql.run "INSERT INTO lyn_schedule VALUES (?, ?) ON CONFLICT (name) DO UPDATE SET minute = excluded.minute WHERE minute < excluded.minute" [ `Text task.name; `Int minute ] > 0 then
                        ignore (Thread.create run task))
                  !tasks
              with e -> Log.error "schedule: %s" (Printexc.to_string e));
             Thread.delay (Float.max 0.5 ((float_of_int (minute + 1) *. 60.) -. Unix.gettimeofday ()))
           done)
         ()))
