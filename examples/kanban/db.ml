(* The tables, and what is in them the first time *)
let () =
  Sql.migrate
    [ ( "001_board",
        "CREATE TABLE users (id INTEGER PRIMARY KEY, name TEXT NOT NULL, email TEXT NOT NULL UNIQUE, hash TEXT NOT NULL, role TEXT NOT NULL, title TEXT NOT NULL, color TEXT NOT NULL, capacity INTEGER NOT NULL);
         CREATE TABLE projects (id INTEGER PRIMARY KEY, code TEXT NOT NULL UNIQUE, name TEXT NOT NULL, color TEXT NOT NULL);
         CREATE TABLE columns (id INTEGER PRIMARY KEY, project INTEGER NOT NULL REFERENCES projects (id), name TEXT NOT NULL, done INTEGER NOT NULL, color TEXT NOT NULL, place INTEGER NOT NULL, most INTEGER NOT NULL);
         CREATE TABLE sprints (id INTEGER PRIMARY KEY, project INTEGER NOT NULL REFERENCES projects (id), name TEXT NOT NULL, goal TEXT NOT NULL, status TEXT NOT NULL, first TEXT NOT NULL, last TEXT NOT NULL);
         CREATE TABLE tasks (id INTEGER PRIMARY KEY, project INTEGER NOT NULL REFERENCES projects (id), col INTEGER NOT NULL REFERENCES columns (id), sprint INTEGER NOT NULL, code TEXT NOT NULL UNIQUE, title TEXT NOT NULL, description TEXT NOT NULL DEFAULT '', priority TEXT NOT NULL DEFAULT 'medium', kind TEXT NOT NULL DEFAULT 'feature', points INTEGER NOT NULL DEFAULT 3, assignee INTEGER NOT NULL DEFAULT 0, place INTEGER NOT NULL, due TEXT NOT NULL DEFAULT '', labels TEXT NOT NULL DEFAULT '');
         CREATE TABLE checks (id INTEGER PRIMARY KEY, task INTEGER NOT NULL REFERENCES tasks (id) ON DELETE CASCADE, text TEXT NOT NULL, finished INTEGER NOT NULL DEFAULT 0);
         CREATE TABLE comments (id INTEGER PRIMARY KEY, task INTEGER NOT NULL REFERENCES tasks (id) ON DELETE CASCADE, user INTEGER NOT NULL, text TEXT NOT NULL, at INTEGER NOT NULL);
         CREATE TABLE files (id INTEGER PRIMARY KEY, task INTEGER NOT NULL REFERENCES tasks (id) ON DELETE CASCADE, name TEXT NOT NULL, size INTEGER NOT NULL, key TEXT NOT NULL);
         CREATE TABLE activity (id INTEGER PRIMARY KEY, actor TEXT NOT NULL, text TEXT NOT NULL, at INTEGER NOT NULL);
         CREATE TABLE jobs (id INTEGER PRIMARY KEY, user INTEGER NOT NULL, label TEXT NOT NULL, key TEXT NOT NULL DEFAULT '');
         CREATE INDEX tasks_project ON tasks (project, col, place)" ) ]

let log actor text = ignore (Sql.insert "INSERT INTO activity (actor, text, at) VALUES (?, ?, ?)" [ `Text actor; `Text text; `Int (Dates.now ()) ])

(* The password of everybody in the demo. A real app asks for one, and gives nobody this one. *)
let demo_password = "demo1234"

let () =
  Sql.seed "demo" (fun () ->
      let hash = Auth.hash demo_password in
      List.iter
        (fun (name, role, title, color, capacity) ->
          let email = String.lowercase_ascii (List.hd (String.split_on_char ' ' name)) ^ "@sprintflow.example" in
          ignore (Sql.insert "INSERT INTO users (name, email, hash, role, title, color, capacity) VALUES (?, ?, ?, ?, ?, ?, ?)" [ `Text name; `Text email; `Text hash; `Text role; `Text title; `Text color; `Int capacity ]))
        [ ("Maya Lin", "admin", "VP of Engineering", "#6366f1", 20); ("Devon Brooks", "lead", "Staff Tech Lead", "#0ea5e9", 18);
          ("Aria Patel", "developer", "Senior Compiler Engineer", "#10b981", 16); ("Kai Tanaka", "developer", "Runtime Engineer", "#f59e0b", 16);
          ("Nora Vance", "developer", "QA and Security Lead", "#ec4899", 14); ("Leo Grant", "viewer", "Product Stakeholder", "#64748b", 0) ];
      List.iter
        (fun (code, name, color) -> ignore (Sql.insert "INSERT INTO projects (code, name, color) VALUES (?, ?, ?)" [ `Text code; `Text name; `Text color ]))
        [ ("SFL", "SprintFlow Core", "#6366f1"); ("API", "Gateway & Auth", "#0ea5e9"); ("MOB", "Mobile Companion", "#10b981") ];
      let column = Hashtbl.create 16 in
      for project = 1 to 3 do
        List.iteri
          (fun i (name, color, most) ->
            Hashtbl.replace column (project, name)
              (Sql.insert "INSERT INTO columns (project, name, done, color, place, most) VALUES (?, ?, ?, ?, ?, ?)" [ `Int project; `Text name; `Bool (name = "Done"); `Text color; `Int i; `Int most ]))
          [ ("Backlog", "#64748b", 0); ("Todo", "#0ea5e9", 6); ("In Progress", "#6366f1", 4); ("Review", "#f59e0b", 3); ("Done", "#10b981", 0) ]
      done;
      List.iter
        (fun (project, name, goal, status, a, b) ->
          ignore (Sql.insert "INSERT INTO sprints (project, name, goal, status, first, last) VALUES (?, ?, ?, ?, ?, ?)" [ `Int project; `Text name; `Text goal; `Text status; `Text (Dates.in_days a); `Text (Dates.in_days b) ]))
        [ (1, "Sprint 14 - Hardening", "A release without warnings, and the security audit", "completed", -21, -8); (1, "Sprint 15 - Reactivity", "Islands, reordering by drag and drop, file uploads", "active", -7, 7);
          (1, "Sprint 16 - Scale", "Failover and a shared cache", "planned", 8, 21); (2, "API Sprint 8 - Sign-in", "Verified e-mail addresses", "active", -5, 9); (3, "Mobile Sprint 4 - Offline", "A local queue that syncs", "active", -4, 10) ];
      let numbers = Hashtbl.create 4 in
      List.iteri
        (fun i (project, col, sprint, title, description, priority, kind, points, assignee, due, labels) ->
          let n = 1 + Option.value ~default:0 (Hashtbl.find_opt numbers project) in
          Hashtbl.replace numbers project n;
          let code = List.nth [ "SFL"; "API"; "MOB" ] (project - 1) ^ "-" ^ string_of_int n in
          let id =
            Sql.insert "INSERT INTO tasks (project, col, sprint, code, title, description, priority, kind, points, assignee, place, due, labels) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
              [ `Int project; `Int (Hashtbl.find column (project, col)); `Int sprint; `Text code; `Text title; `Text description; `Text priority; `Text kind; `Int points; `Int assignee; `Int (i * 10); `Text (if due = 0 then "" else Dates.in_days due); `Text labels ]
          in
          if priority = "urgent" || col = "Done" then List.iter (fun (t, f) -> ignore (Sql.insert "INSERT INTO checks (task, text, finished) VALUES (?, ?, ?)" [ `Int id; `Text t; `Bool f ])) [ ("Write unit tests", true); ("Security review", col = "Done") ])
        [ (1, "In Progress", 2, "Update keyed lists without making them again", "A list that changes keeps the elements it has.", "urgent", "feature", 8, 3, 2, "compiler,runtime");
          (1, "In Progress", 2, "Warn when a column is over its limit", "Show overloaded columns in amber.", "high", "feature", 5, 4, 3, "ui,ux");
          (1, "In Progress", 2, "Refuse calls from other sites", "Check the Origin header of every call.", "urgent", "security", 5, 5, 1, "security,http");
          (1, "Review", 2, "Show how far an upload is", "A bar that follows the file on its way.", "high", "feature", 5, 4, 4, "uploads,runtime");
          (1, "Review", 2, "Fix handlers inside nested lists", "A handler in a list inside a list waits for the server too.", "urgent", "bug", 3, 3, 1, "compiler");
          (1, "Todo", 2, "Export a project as CSV", "In the background, with a link when it is ready.", "medium", "feature", 5, 2, 5, "queue,storage");
          (1, "Todo", 2, "Spread work over the team", "Tasks nobody has go to who has room.", "medium", "feature", 5, 0, 6, "queue,planning");
          (1, "Todo", 2, "Close the task drawer with Escape", "And give the focus back.", "low", "chore", 2, 4, 7, "a11y,ui");
          (1, "Backlog", 0, "Clear cached values by tag", "Across all servers.", "medium", "feature", 8, 0, 0, "cache,scale");
          (1, "Backlog", 0, "Show mistakes while typing", "In VS Code and Neovim.", "low", "feature", 5, 3, 0, "editors");
          (1, "Backlog", 3, "Ask a second server when one is down", "With a check of its health.", "high", "feature", 8, 2, 0, "mesh");
          (1, "Done", 2, "Don't follow links out of the public folder", "Ask where a file really is before it is served.", "high", "security", 3, 5, -1, "security");
          (1, "Done", 1, "Hash passwords slowly", "PBKDF2 with 600,000 rounds.", "high", "security", 5, 3, -9, "crypto");
          (1, "Done", 1, "An admin page", "Who has no permission doesn't see a panel.", "medium", "feature", 5, 1, -10, "admin");
          (2, "In Progress", 4, "Verify e-mail addresses", "Before an account is linked to one.", "urgent", "security", 5, 2, 2, "security");
          (2, "Todo", 4, "Limit the memory of rate limits", "Forget what is over.", "high", "chore", 3, 5, 4, "http,limits");
          (2, "Review", 4, "Refuse large requests early", "Before their body is read.", "high", "security", 3, 3, 1, "http");
          (2, "Done", 4, "Believe only known proxies", "About where a visitor comes from.", "medium", "security", 3, 2, -2, "http");
          (2, "Backlog", 0, "Describe the API as OpenAPI", "From the list of endpoints.", "low", "feature", 5, 0, 0, "docs");
          (2, "Todo", 4, "A new session at every sign-in", "The one before it ends.", "high", "security", 3, 5, 3, "auth");
          (3, "In Progress", 5, "Sync in the background", "Changes made offline are sent later.", "high", "feature", 8, 4, 3, "mobile,sync");
          (3, "Todo", 5, "Unlock with a fingerprint", "For a session that is still good.", "medium", "feature", 5, 3, 6, "mobile,auth");
          (3, "Review", 5, "Open a task from a notification", "Only addresses of the app itself.", "medium", "feature", 3, 4, 2, "mobile");
          (3, "Done", 5, "The same dark theme as the web", "One set of colours.", "low", "chore", 2, 4, -3, "design");
          (3, "Backlog", 0, "Keep small pictures of attachments", "At most 50 MB.", "low", "feature", 5, 0, 0, "mobile");
          (3, "Todo", 5, "Leave secrets out of crash reports", "Keys and tokens are masked.", "high", "security", 3, 5, 5, "security") ];
      let ago n = Dates.now () - n in
      List.iter (fun (task, user, text, at) -> ignore (Sql.insert "INSERT INTO comments (task, user, text, at) VALUES (?, ?, ?, ?)" [ `Int task; `Int user; `Text text; `Int (ago at) ]))
        [ (1, 2, "Looks solid. Let's measure it with 500 cards before merging.", 7200); (1, 3, "About a millisecond for each change here.", 3600); (3, 5, "All checks pass, also the one for other origins.", 1800); (5, 1, "Great catch!", 900) ];
      List.iter (fun (actor, text, at) -> ignore (Sql.insert "INSERT INTO activity (actor, text, at) VALUES (?, ?, ?)" [ `Text actor; `Text text; `Int (ago at) ]))
        [ ("Maya Lin", "Started Sprint 15", 86400); ("Aria Patel", "Moved SFL-5 to Review", 14400); ("Nora Vance", "Finished the security audit", 7200); ("Devon Brooks", "Commented on SFL-1", 3600) ])
