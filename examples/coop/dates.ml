(* Times are seconds since 1970, days are texts as 2026-12-31 *)
let now () = int_of_float (Unix.time ())
let day t = let d = Unix.gmtime (float_of_int t) in Printf.sprintf "%04d-%02d-%02d" (d.tm_year + 1900) (d.tm_mon + 1) d.tm_mday
let year () = (Unix.gmtime (Unix.time ())).tm_year + 1900
let in_days n = day (now () + (n * 86400))
