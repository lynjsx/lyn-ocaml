(* The tables, and what is in them the first time *)
let () =
  Sql.migrate
    [ ( "001_coop",
        "CREATE TABLE members (id INTEGER PRIMARY KEY, code TEXT NOT NULL UNIQUE, name TEXT NOT NULL, email TEXT NOT NULL UNIQUE, hash TEXT NOT NULL, phone TEXT NOT NULL DEFAULT '', address TEXT NOT NULL DEFAULT '', department TEXT NOT NULL, role TEXT NOT NULL, title TEXT NOT NULL, salary INTEGER NOT NULL DEFAULT 0,
           capital INTEGER NOT NULL DEFAULT 0, savings INTEGER NOT NULL DEFAULT 0, deposit INTEGER NOT NULL DEFAULT 0, points INTEGER NOT NULL DEFAULT 0, pledge INTEGER NOT NULL DEFAULT 0, gone INTEGER NOT NULL DEFAULT 0);
         CREATE TABLE entries (id INTEGER PRIMARY KEY, member INTEGER NOT NULL REFERENCES members (id), account TEXT NOT NULL, kind TEXT NOT NULL, amount INTEGER NOT NULL, balance INTEGER NOT NULL, reference TEXT NOT NULL, note TEXT NOT NULL, at INTEGER NOT NULL);
         CREATE INDEX entries_member ON entries (member, id);
         CREATE TABLE treasury (id INTEGER PRIMARY KEY CHECK (id = 1), cash INTEGER NOT NULL, petty INTEGER NOT NULL, ceiling INTEGER NOT NULL, low INTEGER NOT NULL, interest INTEGER NOT NULL, fees INTEGER NOT NULL, sales INTEGER NOT NULL, spent INTEGER NOT NULL, dividends INTEGER NOT NULL);
         CREATE TABLE dividends (year INTEGER PRIMARY KEY, total INTEGER NOT NULL);
         CREATE TABLE terms (id INTEGER PRIMARY KEY, code TEXT NOT NULL UNIQUE, name TEXT NOT NULL, text TEXT NOT NULL, rate REAL NOT NULL, flat INTEGER NOT NULL, least INTEGER NOT NULL, most INTEGER NOT NULL, first_month INTEGER NOT NULL, last_month INTEGER NOT NULL, fee REAL NOT NULL, makers INTEGER NOT NULL, ratio REAL NOT NULL, board INTEGER NOT NULL, appliance INTEGER NOT NULL DEFAULT 0);
         CREATE TABLE products (id INTEGER PRIMARY KEY, sku TEXT NOT NULL UNIQUE, name TEXT NOT NULL, category TEXT NOT NULL, retail INTEGER NOT NULL, price INTEGER NOT NULL, stock INTEGER NOT NULL CHECK (stock >= 0), appliance INTEGER NOT NULL, warranty INTEGER NOT NULL);
         CREATE TABLE orders (id INTEGER PRIMARY KEY, member INTEGER NOT NULL REFERENCES members (id), total INTEGER NOT NULL, payment TEXT NOT NULL, address TEXT NOT NULL, status TEXT NOT NULL, at INTEGER NOT NULL);
         CREATE TABLE items (id INTEGER PRIMARY KEY, order_id INTEGER NOT NULL REFERENCES orders (id), product INTEGER NOT NULL REFERENCES products (id), qty INTEGER NOT NULL CHECK (qty > 0), price INTEGER NOT NULL);
         CREATE TABLE loans (id INTEGER PRIMARY KEY, member INTEGER NOT NULL REFERENCES members (id), terms INTEGER NOT NULL REFERENCES terms (id), principal INTEGER NOT NULL, months INTEGER NOT NULL, rate REAL NOT NULL, flat INTEGER NOT NULL, fee INTEGER NOT NULL, monthly INTEGER NOT NULL, total INTEGER NOT NULL, left_to_pay INTEGER NOT NULL, paid INTEGER NOT NULL DEFAULT 0,
           purpose TEXT NOT NULL, order_id INTEGER NOT NULL DEFAULT 0, down INTEGER NOT NULL DEFAULT 0, status TEXT NOT NULL, reviewer TEXT NOT NULL DEFAULT '', reason TEXT NOT NULL DEFAULT '', at INTEGER NOT NULL);
         CREATE TABLE makers (id INTEGER PRIMARY KEY, loan INTEGER NOT NULL REFERENCES loans (id), member INTEGER NOT NULL REFERENCES members (id), amount INTEGER NOT NULL, status TEXT NOT NULL DEFAULT 'pending', UNIQUE (loan, member));
         CREATE TABLE resolutions (id INTEGER PRIMARY KEY, title TEXT NOT NULL, category TEXT NOT NULL, summary TEXT NOT NULL, proposer TEXT NOT NULL, status TEXT NOT NULL DEFAULT 'open');
         CREATE TABLE votes (id INTEGER PRIMARY KEY, subject TEXT NOT NULL CHECK (subject IN ('loan', 'resolution')), subject_id INTEGER NOT NULL, member INTEGER NOT NULL REFERENCES members (id), yes INTEGER NOT NULL, UNIQUE (subject, subject_id, member));
         CREATE TABLE vouchers (id INTEGER PRIMARY KEY, member INTEGER NOT NULL REFERENCES members (id), payee TEXT NOT NULL, category TEXT NOT NULL, purpose TEXT NOT NULL, amount INTEGER NOT NULL, spent INTEGER NOT NULL DEFAULT 0, receipt TEXT NOT NULL, status TEXT NOT NULL DEFAULT 'requested', approver TEXT NOT NULL DEFAULT '');
         CREATE TABLE refills (id INTEGER PRIMARY KEY, amount INTEGER NOT NULL, actor TEXT NOT NULL, note TEXT NOT NULL, at INTEGER NOT NULL);
         CREATE TABLE raffles (id INTEGER PRIMARY KEY, title TEXT NOT NULL, text TEXT NOT NULL, day TEXT NOT NULL);
         CREATE TABLE tickets (id INTEGER PRIMARY KEY, raffle INTEGER NOT NULL REFERENCES raffles (id), number TEXT NOT NULL UNIQUE, member INTEGER NOT NULL REFERENCES members (id), reason TEXT NOT NULL);
         CREATE TABLE prizes (id INTEGER PRIMARY KEY, raffle INTEGER NOT NULL REFERENCES raffles (id), tier TEXT NOT NULL, name TEXT NOT NULL, ticket INTEGER UNIQUE REFERENCES tickets (id));
         CREATE TABLE log (id INTEGER PRIMARY KEY, actor TEXT NOT NULL, action TEXT NOT NULL, text TEXT NOT NULL, at INTEGER NOT NULL)" ) ]

let log actor action text = ignore (Sql.insert "INSERT INTO log (actor, action, text, at) VALUES (?, ?, ?, ?)" [ `Text actor; `Text action; `Text text; `Int (Dates.now ()) ])

(* The password of everybody in the demo. A real app asks for one, and gives nobody this one. *)
let demo_password = "coop1234"

let () =
  Sql.seed "demo" (fun () ->
      let add sql args = ignore (Sql.insert sql args) in
      let hash = Auth.hash demo_password in
      let ago n = Dates.now () - (n * 86400) in
      List.iteri
        (fun i (name, department, role, title, salary, capital, savings, deposit, points, pledge) ->
          let email = String.lowercase_ascii (List.hd (String.split_on_char ' ' name)) ^ "@coop.example" in
          add "INSERT INTO members (code, name, email, hash, department, role, title, salary, capital, savings, deposit, points, pledge) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
            [ `Text (Printf.sprintf "COOP-%03d" (i + 1)); `Text name; `Text email; `Text hash; `Text department; `Text role; `Text title; `Int (salary * 100); `Int (capital * 100); `Int (savings * 100); `Int (deposit * 100); `Int points; `Int (pledge * 100) ])
        [ ("Elena Santos", "Operations", "director", "Board Chairperson", 0, 85000, 42000, 50000, 420, 10000); ("Marco Reyes", "Credit & Loans", "staff", "Loan Officer", 32000, 45000, 26500, 15000, 210, 10000); ("Carla Mendoza", "Engineering", "member", "Member", 0, 32000, 19800, 10000, 185, 5000);
          ("David Lim", "Finance & Treasury", "director", "Board Treasurer & Accountant", 38000, 72000, 54000, 40000, 340, 10000); ("Sofia Cruz", "Coop Mart", "staff", "Store Clerk & Petty Cash", 24000, 28000, 14200, 0, 160, 5000); ("Ramon Torres", "Logistics", "director", "Board Director", 0, 60000, 31000, 25000, 260, 10000); ("Lia Navarro", "Design", "pending", "Applicant", 0, 0, 0, 0, 0, 5000) ];
      List.iter
        (fun (code, name, text, rate, flat, least, most, first, last, fee, makers, ratio, board, appliance) ->
          add "INSERT INTO terms (code, name, text, rate, flat, least, most, first_month, last_month, fee, makers, ratio, board, appliance) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
            [ `Text code; `Text name; `Text text; `Float rate; `Bool flat; `Int (least * 100); `Int (most * 100); `Int first; `Int last; `Float fee; `Int makers; `Float ratio; `Int (board * 100); `Bool appliance ])
        [ ("REG", "Regular Multi-Purpose Loan", "For tuition, repairs and larger plans", 12., false, 5000, 150000, 3, 24, 2., 2, 0.25, 50000, false); ("EMG", "Emergency Loan", "Quick help with medical and family needs", 6., true, 2000, 30000, 3, 12, 1., 1, 0.1, 25000, false);
          ("APP", "Appliance & Gadget Loan", "For appliances of Coop Mart", 10., true, 5000, 100000, 6, 24, 1.5, 1, 0.15, 40000, true); ("CAL", "Calamity & Livelihood Loan", "Recovery and small enterprises", 4., false, 5000, 80000, 6, 36, 0.5, 1, 0.1, 50000, false) ];
      List.iter
        (fun (sku, name, category, retail, price, stock, appliance, warranty) ->
          add "INSERT INTO products (sku, name, category, retail, price, stock, appliance, warranty) VALUES (?, ?, ?, ?, ?, ?, ?, ?)" [ `Text sku; `Text name; `Text category; `Int (retail * 100); `Int (price * 100); `Int stock; `Bool appliance; `Int warranty ])
        [ ("APP-REF-230", "FrostFree Inverter Refrigerator 8.2 cu.ft", "Appliances", 24990, 22490, 8, true, 24); ("APP-AC-150", "EcoCool Split-Type Inverter Aircon 1.5HP", "Appliances", 32500, 29500, 6, true, 36); ("APP-WM-080", "TurboWash Automatic Washing Machine 8.5kg", "Appliances", 18500, 16800, 10, true, 24);
          ("APP-TV-055", "VisionPlus 55\" 4K UHD Smart TV", "Appliances", 27900, 24900, 5, true, 24); ("TECH-LT-014", "WorkPro 14\" Laptop (16GB / 512GB)", "Tech & Work", 36900, 33500, 7, true, 12); ("GRO-RICE-25", "Dinorado Premium Rice (25kg Sack)", "Groceries", 1650, 1480, 65, false, 0);
          ("GRO-OIL-05", "Coop Harvest Cooking Oil (5L)", "Groceries", 540, 485, 42, false, 0); ("HOM-FAN-016", "BreezeMax DC Inverter Stand Fan 16\"", "Home & Living", 2890, 2490, 18, false, 12) ];
      let order member total payment address status days items =
        let id = Sql.insert "INSERT INTO orders (member, total, payment, address, status, at) VALUES (?, ?, ?, ?, ?, ?)" [ `Int member; `Int (total * 100); `Text payment; `Text address; `Text status; `Int (ago days) ] in
        List.iter (fun (product, qty, price) -> add "INSERT INTO items (order_id, product, qty, price) VALUES (?, ?, ?, ?)" [ `Int id; `Int product; `Int qty; `Int (price * 100) ]) items
      in
      order 3 3445 "savings" "" "completed" 34 [ (6, 2, 1480); (7, 1, 485) ];
      order 5 22490 "loan" "41 Shaw Blvd, Mandaluyong" "loan" 21 [ (1, 1, 22490) ];
      let loan member terms principal months rate flat fee ~paid ~purpose ~order ~down ~status ~reviewer days =
        let parts = Lending.parts ~flat ~rate (principal * 100) months in
        let total = Lending.sum (fun (p : Lending.part) -> p.total) parts in
        let done_ = Lending.sum (fun (p : Lending.part) -> if p.no <= paid then p.total else 0) parts in
        add "INSERT INTO loans (member, terms, principal, months, rate, flat, fee, monthly, total, left_to_pay, paid, purpose, order_id, down, status, reviewer, at) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
          [ `Int member; `Int terms; `Int (principal * 100); `Int months; `Float rate; `Bool flat; `Int (fee * 100); `Int (List.hd parts).total; `Int total; `Int (total - done_); `Int paid; `Text purpose; `Int order; `Int (down * 100); `Text status; `Text reviewer; `Int (ago days) ]
      in
      loan 3 1 30000 6 12. false 600 ~paid:2 ~purpose:"Tuition & semester books" ~order:0 ~down:0 ~status:"active" ~reviewer:"Marco Reyes" 116;
      loan 5 3 20000 12 10. true 300 ~paid:0 ~purpose:"FrostFree Inverter Refrigerator 8.2 cu.ft" ~order:2 ~down:2490 ~status:"makers" ~reviewer:"" 21;
      loan 3 1 65000 12 12. false 1300 ~paid:0 ~purpose:"Home solar backup installation" ~order:0 ~down:0 ~status:"board" ~reviewer:"Marco Reyes" 22;
      List.iter (fun (loan, member, amount, status) -> add "INSERT INTO makers (loan, member, amount, status) VALUES (?, ?, ?, ?)" [ `Int loan; `Int member; `Int (amount * 100); `Text status ])
        [ (1, 2, 15000, "accepted"); (1, 6, 15000, "accepted"); (2, 3, 20000, "pending"); (3, 2, 32500, "accepted"); (3, 4, 32500, "accepted") ];
      List.iter (fun (title, category, summary, proposer, status) -> add "INSERT INTO resolutions (title, category, summary, proposer, status) VALUES (?, ?, ?, ?, ?)" [ `Text title; `Text category; `Text summary; `Text proposer; `Text status ])
        [ ("Adopt 4.5% Annual Share Capital Dividend Target", "Dividends & Savings", "A 4.5% dividend on share capital and 2.5% interest on regular savings at the end of the year.", "David Lim", "passed");
          ("Increase Petty Cash Fund Ceiling from ₱25,000 to ₱35,000", "Treasury & Petty Cash", "A larger revolving fund, for the higher delivery volume of Coop Mart.", "Elena Santos", "open");
          ("Approve General Assembly Raffle Budget (₱60,000)", "Member Engagement", "₱60,000 from the Member Welfare Reserve for prizes of the Annual General Assembly raffle.", "Ramon Torres", "open") ];
      List.iter (fun (subject, id, member) -> add "INSERT INTO votes (subject, subject_id, member, yes) VALUES (?, ?, ?, 1)" [ `Text subject; `Int id; `Int member ])
        [ ("resolution", 1, 1); ("resolution", 1, 4); ("resolution", 1, 6); ("resolution", 2, 1); ("resolution", 3, 6); ("loan", 3, 1) ];
      add "INSERT INTO treasury (id, cash, petty, ceiling, low, interest, fees, sales, spent, dividends) VALUES (1, 42000000, 1845000, 2500000, 500000, 1845000, 325000, 4892000, 655000, 1240000)" [];
      List.iter (fun (member, payee, category, purpose, amount, spent, receipt, status, approver) ->
          add "INSERT INTO vouchers (member, payee, category, purpose, amount, spent, receipt, status, approver) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)" [ `Int member; `Text payee; `Text category; `Text purpose; `Int (amount * 100); `Int (spent * 100); `Text receipt; `Text status; `Text approver ])
        [ (2, "Metro Office Depot", "Office Supplies", "Loan voucher forms, thermal paper rolls, and toner", 3200, 3150, "OR-88412", "liquidated", "David Lim"); (5, "QuickFix Logistics", "Delivery Fuel", "Appliance van fuel & toll for member deliveries", 3400, 0, "TMP-9920", "disbursed", "David Lim"); (5, "Bayanihan Catering", "Board Meeting", "Refreshments for the Board & Credit Committee review", 2400, 0, "EST-104", "requested", "") ];
      add "INSERT INTO refills (amount, actor, note, at) VALUES (1200000, 'David Lim', 'Mid-month replenishment', ?)" [ `Int (ago 44) ];
      let raffle title text day prizes tickets code =
        let id = Sql.insert "INSERT INTO raffles (title, text, day) VALUES (?, ?, ?)" [ `Text title; `Text text; `Text day ] in
        let tickets = List.mapi (fun i (member, reason) -> Sql.insert "INSERT INTO tickets (raffle, number, member, reason) VALUES (?, ?, ?, ?)" [ `Int id; `Text (Printf.sprintf "%s-%04d" code (i + 1)); `Int member; `Text reason ]) tickets in
        List.iter (fun (tier, name, won) -> add "INSERT INTO prizes (raffle, tier, name, ticket) VALUES (?, ?, ?, ?)" [ `Int id; `Text tier; `Text name; (if won = 0 then `Null else `Int (List.nth tickets (won - 1))) ]) prizes
      in
      raffle "Annual General Assembly Grand Raffle" "Every ₱5,000 in share capital or savings earns a raffle stub." (Dates.in_days 1)
        [ ("Grand Prize", "55\" 4K UHD Smart TV", 0); ("2nd Prize", "₱15,000 Savings Credit", 0); ("3rd Prize", "Coop Mart ₱5,000 Grocery Basket", 0) ]
        [ (1, "Share Capital Loyalty"); (1, "Share Capital Loyalty"); (2, "Early Bird Member"); (3, "Store Patronage"); (3, "On-Time Loan Payor"); (4, "Share Capital Loyalty"); (5, "Staff Welfare Bonus"); (6, "Share Capital Loyalty") ] "GA";
      raffle "Mid-Year Savers Loyalty Draw" "For active savers without late payments." (Dates.in_days (-157))
        [ ("1st Prize", "₱10,000 Time Deposit Boost", 3); ("2nd Prize", "BreezeMax DC Inverter Stand Fan", 2) ] [ (1, "Mid-Year Saver"); (2, "Mid-Year Saver"); (3, "Mid-Year Saver"); (6, "Mid-Year Saver") ] "MY";
      (* An account's history ends at its balance *)
      let entry member account kind amount balance reference note days = add "INSERT INTO entries (member, account, kind, amount, balance, reference, note, at) VALUES (?, ?, ?, ?, ?, ?, ?, ?)" [ `Int member; `Text account; `Text kind; `Int amount; `Int balance; `Text reference; `Text note; `Int (ago days) ] in
      List.iter (fun (member, account, balance) -> entry member account "deposit" balance balance "OPENING" "Balance brought forward" 60)
        [ (1, "capital", 8500000); (1, "savings", 4200000); (1, "deposit", 5000000); (2, "capital", 4500000); (2, "savings", 2650000); (2, "deposit", 1500000); (4, "capital", 7200000); (4, "savings", 5400000); (4, "deposit", 4000000); (5, "capital", 2800000); (5, "savings", 1420000); (6, "capital", 6000000); (6, "savings", 3100000); (6, "deposit", 2500000) ];
      entry 3 "capital" "deposit" 3200000 3200000 "CBU-INIT" "Initial & monthly share capital" 140;
      entry 3 "deposit" "deposit" 1000000 1000000 "TD-INIT" "Time deposit" 139;
      let part = (List.hd (Lending.parts ~flat:false ~rate:12. 3000000 6)).total in
      entry 3 "savings" "deposit" (2324500 + part + part - 2940000) (2324500 + part + part - 2940000) "SAV-INIT" "Payroll savings" 120;
      entry 3 "savings" "loan" 2940000 (2324500 + part + part) "LN-0001" "Net proceeds (fee ₱600.00)" 109;
      entry 3 "savings" "repayment" (-part) (2324500 + part) "LN-0001" "Installment 1" 79;
      entry 3 "savings" "repayment" (-part) 2324500 "LN-0001" "Installment 2" 48;
      entry 3 "savings" "store" (-344500) 1980000 "ORD-0001" "Coop Mart" 34;
      log "Elena Santos" "Board" "Passed the 4.5% dividend target";
      log "Marco Reyes" "Loans" "Sent LN-0003 to the board";
      log "Lia Navarro" "Members" "Applied for membership")
