(* What a loan costs. The same functions run on the server and in the browser. *)
type terms = {
  id : int; code : string; name : string; text : string; rate : float; flat : bool; least : int; most : int; first : int; last : int (* months *);
  fee : float; makers : int; ratio : float (* share capital to have *); board : int (* above this the board votes *); appliance : bool }

type part = { no : int; principal : int; interest : int; total : int }
type quote = { monthly : int; interest : int; fee : int; net : int; total : int; parts : part list }

(* Flat: interest on the whole sum all the time. Otherwise: on what is left. *)
let parts ~flat ~rate principal months =
  let r = rate /. 1200. in
  let amount = float_of_int principal in
  let monthly =
    if flat || r <= 0. then 0
    else (let factor = (1. +. r) ** float_of_int months in Money.round (amount *. r *. factor /. (factor -. 1.)))
  in
  let rec go no left =
    if no > months then []
    else (
      let interest = Money.round (if flat then amount *. r else float_of_int left *. r) in
      let part = if no = months then left else if flat || r <= 0. then Money.round (amount /. float_of_int months) else monthly - interest in
      { no; principal = part; interest; total = part + interest } :: go (no + 1) (left - part))
  in
  go 1 principal

let sum f l = List.fold_left (fun n x -> n + f x) 0 l

let quote t principal months =
  let parts = parts ~flat:t.flat ~rate:t.rate principal months in
  let fee = Money.round (float_of_int principal *. t.fee /. 100.) in
  { monthly = (List.hd parts).total; interest = sum (fun (p : part) -> p.interest) parts; fee; net = principal - fee; total = sum (fun (p : part) -> p.total) parts; parts }

(* Why this can't be a loan, before anybody looks at it *)
let check t principal months =
  if principal < t.least || principal > t.most then refuse (Printf.sprintf "%s: from %s to %s" t.name (Money.show t.least) (Money.show t.most));
  if months < t.first || months > t.last then refuse (Printf.sprintf "%s: from %d to %d months" t.name t.first t.last)

let terms r =
  { id = Sql.int r "id"; code = Sql.text r "code"; name = Sql.text r "name"; text = Sql.text r "text"; rate = Sql.float r "rate"; flat = Sql.bool r "flat"; least = Sql.int r "least"; most = Sql.int r "most"; first = Sql.int r "first_month"; last = Sql.int r "last_month";
    fee = Sql.float r "fee"; makers = Sql.int r "makers"; ratio = Sql.float r "ratio"; board = Sql.int r "board"; appliance = Sql.bool r "appliance" }

let all () = Sql.all "SELECT * FROM terms ORDER BY id" [] terms
let find id = match Sql.one "SELECT * FROM terms WHERE id = ?" [ `Int id ] terms with Some t -> t | None -> refuse "There is no such loan product"
let for_appliances () = match List.find_opt (fun t -> t.appliance) (all ()) with Some t -> t | None -> refuse "There is no loan for appliances"

let words = function
  | "makers" -> "Waits for co-makers" | "review" -> "Credit review" | "board" -> "Board vote" | "approved" -> "Approved" | "active" -> "Active" | "paid" -> "Paid" | "rejected" -> "Rejected"
  | s -> String.capitalize_ascii s
