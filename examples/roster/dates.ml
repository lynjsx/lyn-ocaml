(* Days as 2026-12-31 and times as 07:00, which sort as text. A day's number counts from 1970-01-01, a Thursday. *)
let of_number n = let t = Unix.gmtime (float_of_int n *. 86400.) in Printf.sprintf "%04d-%02d-%02d" (t.tm_year + 1900) (t.tm_mon + 1) t.tm_mday

let number text =
  (* days from civil, by Howard Hinnant *)
  match List.map int_of_string_opt (String.split_on_char '-' text) with
  | [ Some y; Some m; Some d ] when m >= 1 && m <= 12 && d >= 1 && d <= 31 && y >= 1970 ->
      let y = if m <= 2 then y - 1 else y in
      let era = y / 400 in
      let yoe = y - (era * 400) in
      let doy = (((153 * (m + if m > 2 then -3 else 9)) + 2) / 5) + d - 1 in
      (era * 146097) + (yoe * 365) + (yoe / 4) - (yoe / 100) + doy - 719468
  | _ -> refuse "This isn't a day"

let now () = int_of_float (Unix.time ())
let today () = of_number (now () / 86400)
let add days text = of_number (number text + days)
let weekday text = (number text + 3) mod 7 (* 0 is Monday *)
let monday text = add (-weekday text) text

(* The Monday of the week an address asks for, or of this one *)
let week text = monday (if text <> "" && Validate.date text = None then text else today ())

let dows = [ "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat"; "Sun" ]
let months = [ "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" ]
let short text = List.nth months (int_of_string (String.sub text 5 2) - 1) ^ " " ^ string_of_int (int_of_string (String.sub text 8 2))
let moment t = let d = of_number (t / 86400) in Printf.sprintf "%s, %02d:%02d" (short d) (t mod 86400 / 3600) (t mod 3600 / 60)

(* Minutes since midnight *)
let minutes text =
  match List.map int_of_string_opt (String.split_on_char ':' text) with
  | [ Some h; Some m ] when h >= 0 && h < 24 && m >= 0 && m < 60 && String.length text = 5 -> (h * 60) + m
  | _ -> refuse "This isn't a time"
