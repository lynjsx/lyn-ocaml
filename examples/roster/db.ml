(* The tables, and what is in them the first time *)
let () =
  Sql.migrate
    [ ( "001_roster",
        "CREATE TABLE departments (id INTEGER PRIMARY KEY, code TEXT NOT NULL UNIQUE, name TEXT NOT NULL, color TEXT NOT NULL, least INTEGER NOT NULL, budget INTEGER NOT NULL);
         CREATE TABLE employees (id INTEGER PRIMARY KEY, department INTEGER NOT NULL REFERENCES departments (id), name TEXT NOT NULL, email TEXT NOT NULL UNIQUE, hash TEXT NOT NULL, role TEXT NOT NULL, title TEXT NOT NULL, rate REAL NOT NULL, cap INTEGER NOT NULL, skills TEXT NOT NULL, active INTEGER NOT NULL DEFAULT 1);
         CREATE TABLE shifts (id INTEGER PRIMARY KEY, employee INTEGER NOT NULL DEFAULT 0, department INTEGER NOT NULL REFERENCES departments (id), day TEXT NOT NULL, first TEXT NOT NULL, last TEXT NOT NULL, pause INTEGER NOT NULL, kind TEXT NOT NULL, status TEXT NOT NULL, notes TEXT NOT NULL);
         CREATE TABLE swaps (id INTEGER PRIMARY KEY, shift INTEGER NOT NULL REFERENCES shifts (id) ON DELETE CASCADE, employee INTEGER NOT NULL, target INTEGER NOT NULL DEFAULT 0, reason TEXT NOT NULL, status TEXT NOT NULL DEFAULT 'pending', reviewer TEXT NOT NULL DEFAULT '');
         CREATE TABLE days_off (id INTEGER PRIMARY KEY, employee INTEGER NOT NULL, first TEXT NOT NULL, last TEXT NOT NULL, kind TEXT NOT NULL, reason TEXT NOT NULL, status TEXT NOT NULL DEFAULT 'pending', reviewer TEXT NOT NULL DEFAULT '');
         CREATE TABLE log (id INTEGER PRIMARY KEY, actor TEXT NOT NULL, text TEXT NOT NULL, at INTEGER NOT NULL);
         CREATE TABLE jobs (id INTEGER PRIMARY KEY, employee INTEGER NOT NULL, label TEXT NOT NULL, key TEXT NOT NULL DEFAULT '');
         CREATE INDEX shifts_day ON shifts (day)" ) ]

let log actor text = ignore (Sql.insert "INSERT INTO log (actor, text, at) VALUES (?, ?, ?)" [ `Text actor; `Text text; `Int (Dates.now ()) ])

(* The password of everybody in the demo. A real app asks for one, and gives nobody this one. *)
let demo_password = "demo1234"

let () =
  Sql.seed "demo" (fun () ->
      let hash = Auth.hash demo_password in
      let day n = Dates.add n (Dates.week "") in
      List.iter
        (fun (code, name, color, least, budget) -> ignore (Sql.insert "INSERT INTO departments (code, name, color, least, budget) VALUES (?, ?, ?, ?, ?)" [ `Text code; `Text name; `Text color; `Int least; `Int budget ]))
        [ ("ER", "Emergency Care", "#ef4444", 3, 6200); ("ICU", "Intensive Care", "#6366f1", 2, 5400); ("DESK", "Front Desk & Intake", "#0ea5e9", 2, 3200); ("PHARM", "Pharmacy", "#10b981", 2, 4400); ("OPS", "Logistics & Dispatch", "#f59e0b", 1, 2800) ];
      List.iter
        (fun (department, name, role, title, rate, cap, skills) ->
          let email = String.lowercase_ascii (List.hd (String.split_on_char ' ' name)) ^ "@shiftgrid.example" in
          ignore (Sql.insert "INSERT INTO employees (department, name, email, hash, role, title, rate, cap, skills) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)" [ `Int department; `Text name; `Text email; `Text hash; `Text role; `Text title; `Float rate; `Int cap; `Text skills ]))
        [ (1, "Elena Vance", "manager", "Operations Manager", 48., 40, "ACLS,Triage,Scheduling"); (1, "Marcus Reyes", "lead", "Charge Nurse", 42., 40, "ACLS,Trauma,PALS"); (1, "Priya Nair", "staff", "ER RN", 36., 36, "ACLS,Triage");
          (1, "Devon Brooks", "staff", "ER Paramedic", 31., 40, "BLS,Trauma"); (2, "Hannah Lind", "lead", "ICU Lead RN", 44., 40, "CCRN,Ventilator,ACLS"); (2, "Kenji Sato", "staff", "Critical Care RN", 39., 36, "CCRN,ACLS");
          (2, "Sofia Morales", "staff", "Respiratory Therapist", 35., 40, "Ventilator,BLS"); (3, "Liam O'Connor", "staff", "Intake Coordinator", 24., 40, "Bilingual,EHR"); (3, "Amara Okafor", "staff", "Patient Access Lead", 27., 40, "EHR,Insurance");
          (4, "Claire Chen", "lead", "Clinical Pharmacist", 56., 40, "PharmD,Compounding"); (4, "Mateo Silva", "staff", "Pharmacy Tech", 26., 40, "CPhT,Inventory"); (5, "Noah Keller", "staff", "Supply Dispatcher", 25., 40, "ColdChain,Forklift") ];
      let shift employee department n first last kind status notes =
        ignore (Sql.insert "INSERT INTO shifts (employee, department, day, first, last, pause, kind, status, notes) VALUES (?, ?, ?, ?, ?, 30, ?, ?, ?)" [ `Int employee; `Int department; `Text (day n); `Text first; `Text last; `Text kind; `Text status; `Text notes ])
      in
      let some employee department first last kind l = List.iter (fun (n, notes) -> shift employee department n first last kind (if n >= 3 then "draft" else "published") notes) l in
      some 1 1 "07:00" "15:30" "morning" [ (0, "Ops review"); (1, ""); (2, ""); (3, "") ];
      some 2 1 "07:00" "19:30" "morning" [ (0, "12h Trauma"); (1, "12h Trauma"); (2, "") ];
      some 2 1 "07:00" "15:30" "morning" [ (4, "Overtime alert") ];
      some 3 1 "15:00" "23:30" "afternoon" [ (0, ""); (1, "") ];
      shift 3 1 3 "15:00" "23:30" "afternoon" "published" "";
      some 3 1 "07:00" "15:30" "morning" [ (5, "") ];
      some 4 1 "23:00" "07:30" "night" [ (0, "Night ER"); (2, "Night ER"); (4, "Night ER") ];
      some 5 2 "07:00" "19:30" "morning" [ (0, "ICU Lead"); (2, ""); (4, "") ];
      some 6 2 "19:00" "07:30" "night" [ (1, "ICU Night"); (3, "ICU Night"); (5, "") ];
      some 7 2 "08:00" "16:30" "morning" [ (0, "Vent rounds"); (2, ""); (3, "") ];
      some 8 3 "07:00" "15:30" "morning" [ (0, ""); (1, ""); (2, "") ];
      some 9 3 "13:00" "21:30" "afternoon" [ (1, "") ];
      some 9 3 "07:00" "15:30" "morning" [ (3, ""); (4, "") ];
      some 10 4 "08:00" "16:30" "morning" [ (0, ""); (1, ""); (2, ""); (3, "") ];
      some 11 4 "10:00" "18:30" "afternoon" [ (0, ""); (2, ""); (4, "") ];
      some 12 5 "06:00" "14:30" "morning" [ (0, "Cold-chain delivery"); (1, ""); (3, ""); (4, "") ];
      List.iter (fun (department, n, first, last, kind, notes) -> shift 0 department n first last kind "open" notes)
        [ (1, 2, "15:00", "23:30", "afternoon", "Urgent triage coverage"); (1, 5, "15:00", "23:30", "afternoon", "Weekend ER"); (2, 6, "07:00", "19:30", "morning", "Sunday ICU"); (3, 5, "08:00", "16:30", "morning", "Saturday intake"); (4, 5, "09:00", "17:30", "morning", "Weekend pharmacy") ];
      List.iter (fun (employee, a, b, kind, reason, status, reviewer) ->
          ignore (Sql.insert "INSERT INTO days_off (employee, first, last, kind, reason, status, reviewer) VALUES (?, ?, ?, ?, ?, ?, ?)" [ `Int employee; `Text (day a); `Text (day b); `Text kind; `Text reason; `Text status; `Text reviewer ]))
        [ (8, 4, 5, "pto", "Family wedding out of town", "approved", "Elena Vance"); (7, 5, 6, "pto", "Personal weekend travel", "pending", ""); (11, 8, 9, "sick", "Dental surgery follow-up", "pending", "") ];
      let shift_of employee n = Sql.count "SELECT id FROM shifts WHERE employee = ? AND day = ?" [ `Int employee; `Text (day n) ] in
      List.iter (fun (employee, n, target, reason) -> ignore (Sql.insert "INSERT INTO swaps (shift, employee, target, reason) VALUES (?, ?, ?, ?)" [ `Int (shift_of employee n); `Int employee; `Int target; `Text reason ]))
        [ (3, 3, 4, "Childcare conflict Thursday evening"); (9, 1, 8, "Evening certification class") ];
      log "Elena Vance" "Planned the first week")
