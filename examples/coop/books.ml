(* The books. Every change of a balance is an entry, and both happen in one transaction. *)
type entry = { id : int; day : string; reference : string; account : string; kind : string; note : string; amount : int; balance : int }

let entries ?(limit = 200) who =
  Sql.all "SELECT * FROM entries WHERE member = ? ORDER BY id DESC LIMIT ?" [ `Int who; `Int limit ] (fun r ->
      { id = Sql.int r "id"; day = Dates.day (Sql.int r "at"); reference = Sql.text r "reference"; account = Sql.text r "account"; kind = Sql.text r "kind"; note = Sql.text r "note"; amount = Sql.int r "amount"; balance = Sql.int r "balance" })

let accounts = [ ("savings", "Regular Savings"); ("capital", "Share Capital (CBU)"); ("deposit", "Time Deposit") ]
let label account = Option.value ~default:account (List.assoc_opt account accounts)

(* A column can't be a `?`: only these three get into the SQL *)
let column account = if List.mem_assoc account accounts then account else refuse "There is no such account"
let balance who account = Sql.count ("SELECT " ^ column account ^ " FROM members WHERE id = ?") [ `Int who ]

(* ₱1,000 of share capital stay as long as somebody is a member *)
let keep account = if account = "capital" then 100000 else 0

let move who account kind amount reference note =
  let after = balance who account + amount in
  if amount < 0 && after < keep account then refuse (Printf.sprintf "%s: %s is there, %s is needed" (label account) (Money.show (balance who account)) (Money.show (keep account - amount)));
  ignore (Sql.run ("UPDATE members SET " ^ column account ^ " = ? WHERE id = ?") [ `Int after; `Int who ]);
  ignore (Sql.insert "INSERT INTO entries (member, account, kind, amount, balance, reference, note, at) VALUES (?, ?, ?, ?, ?, ?, ?, ?)" [ `Int who; `Text account; `Text kind; `Int amount; `Int after; `Text reference; `Text note; `Int (Dates.now ()) ])

let points who n = ignore (Sql.run "UPDATE members SET points = points + ? WHERE id = ?" [ `Int n; `Int who ])

(* The number of the next entry, for a reference *)
let next code = Printf.sprintf "%s-%04d" code (Sql.count "SELECT coalesce(max(id), 0) + 1 FROM entries" [])

type fund = { cash : int; petty : int; ceiling : int; low : int; interest : int; fees : int; sales : int; spent : int; dividends : int }

let fund () =
  Option.get (Sql.one "SELECT * FROM treasury" [] (fun r ->
      { cash = Sql.int r "cash"; petty = Sql.int r "petty"; ceiling = Sql.int r "ceiling"; low = Sql.int r "low"; interest = Sql.int r "interest"; fees = Sql.int r "fees"; sales = Sql.int r "sales"; spent = Sql.int r "spent"; dividends = Sql.int r "dividends" }))

let cash n =
  if n < 0 && (fund ()).cash + n < 0 then refuse "There isn't enough cash in the treasury";
  ignore (Sql.run "UPDATE treasury SET cash = cash + ?" [ `Int n ])

type sheet = { members : int; loans : int; cash : int; petty : int; receivable : int; stock : int; assets : int; owed : int; surplus : int }

let sheet () =
  let f = fund () in
  let receivable = Sql.count "SELECT coalesce(sum(left_to_pay), 0) FROM loans WHERE status = 'active'" [] and stock = Sql.count "SELECT coalesce(sum(price * stock), 0) FROM products" [] in
  { members = Sql.count "SELECT count(*) FROM members WHERE role <> 'pending' AND NOT gone" []; loans = Sql.count "SELECT count(*) FROM loans WHERE status = 'active'" []; cash = f.cash; petty = f.petty; receivable; stock;
    assets = f.cash + f.petty + receivable + stock; owed = Sql.count "SELECT coalesce(sum(capital + savings + deposit), 0) FROM members" []; surplus = f.interest + f.fees + f.sales - f.spent - f.dividends }

(* What every change ends with: a line in the log, and the open pages follow *)
let changed action text = Db.log (Accounts.my_name ()) action text; Live.send "coop"
