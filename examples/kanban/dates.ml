(* Days as 2026-12-31, which sort as text *)
let of_time t = let t = Unix.gmtime t in Printf.sprintf "%04d-%02d-%02d" (t.tm_year + 1900) (t.tm_mon + 1) t.tm_mday
let today () = of_time (Unix.time ())
let in_days n = of_time (Unix.time () +. (86400. *. float_of_int n))
let months = [ "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" ]
let moment t = let t = Unix.gmtime (float_of_int t) in Printf.sprintf "%s %d, %02d:%02d" (List.nth months t.tm_mon) t.tm_mday t.tm_hour t.tm_min
let now () = int_of_float (Unix.time ())
