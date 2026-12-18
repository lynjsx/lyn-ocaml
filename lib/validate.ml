(** Rules for what people type: each gives what is wrong, or None. *)

let required s = if String.trim s = "" then Some "Fill this in" else None

(** Letters, not bytes: "é" is one *)
let letters s = let n = ref 0 in String.iter (fun c -> if Char.code c land 0xC0 <> 0x80 then incr n) s; !n
let at_least n s = if letters s < n then Some (Printf.sprintf "At least %d characters" n) else None
let at_most n s = if letters s > n then Some (Printf.sprintf "At most %d characters" n) else None
let between lo hi x = if x < lo || x > hi then Some (Printf.sprintf "From %d to %d" lo hi) else None
let email s = if Mail.is_address s then None else Some "This isn't an e-mail address"
let one_of l s = if List.mem s l then None else Some "Choose one of the list"
let date s =
  let ok = String.length s = 10 && s.[4] = '-' && s.[7] = '-' && (match (int_of_string_opt (String.sub s 0 4), int_of_string_opt ("0u" ^ String.sub s 5 2), int_of_string_opt ("0u" ^ String.sub s 8 2)) with
    | Some y, Some m, Some d when String.for_all (fun c -> (c >= '0' && c <= '9') || c = '-') s && m >= 1 && m <= 12 && d >= 1 ->
        let days = [| 31; (if (y mod 4 = 0 && y mod 100 <> 0) || y mod 400 = 0 then 29 else 28); 31; 30; 31; 30; 31; 31; 30; 31; 30; 31 |] in d <= days.(m - 1)
    | _ -> false) in
  if ok then None else Some "This isn't a date: 2026-12-31"

(** The first rule that isn't met *)
let all rules x = List.find_map (fun r -> r x) rules

(** [ ("name", required name); ("age", between 0 120 age) ]: the fields with something wrong, and what *)
let errors l = List.filter_map (fun (field, e) -> Option.map (fun m -> (field, m)) e) l

(** Refuses with the first thing that is wrong *)
let need l = match errors l with (field, m) :: _ -> raise (Fail.Refused (field ^ ": " ^ m)) | [] -> ()
