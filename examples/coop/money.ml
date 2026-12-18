(* Money is whole centavos: 12345 is ₱123.45 *)
let thousands n =
  let s = string_of_int n in
  String.concat "" (List.init (String.length s) (fun i -> (if i > 0 && (String.length s - i) mod 3 = 0 then "," else "") ^ String.sub s i 1))

let show c = (if c < 0 then "-₱" else "₱") ^ thousands (abs c / 100) ^ Printf.sprintf ".%02d" (abs c mod 100)
let round x = int_of_float (Float.round x)

(* What somebody typed, in pesos *)
let read text =
  match float_of_string_opt (String.trim text) with
  | Some x when x >= 0. && x <= 100_000_000. -> round (x *. 100.)
  | _ -> refuse "This isn't an amount"

let whole text = match int_of_string_opt (String.trim text) with Some n -> n | None -> refuse "This isn't a whole number"
let number text = match float_of_string_opt (String.trim text) with Some x -> x | None -> refuse "This isn't a number"
let id text = Option.value ~default:0 (int_of_string_opt text)
