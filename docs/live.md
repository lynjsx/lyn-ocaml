# Live values

Every open page sees the change:

```ocaml
(* ui/pages/votes.lyno *)
let () = Sql.migrate [ ("votes_001", "CREATE TABLE votes (tea TEXT PRIMARY KEY, n INTEGER NOT NULL)") ]

[@server] [@public]
let votes () = Sql.all "SELECT tea, n FROM votes ORDER BY tea" [] (fun r -> (Sql.text r "tea", Sql.int r "n"))

[@server] [@public] [@rate_limit 30, 60]
let vote tea =
  Validate.need [ ("Tea", Validate.one_of [ "Assam"; "Sencha" ] tea) ];
  ignore (Sql.run "INSERT INTO votes VALUES (?, 1) ON CONFLICT (tea) DO UPDATE SET n = n + 1" [ `Text tea ]);
  Live.send "votes"

[@route "GET", "/votes"]
let VotesPage () =
  let all = live "votes" (votes ()) in
  <section>
    <button onClick={fun _ -> vote "Assam"}>Assam</button>
    <button onClick={fun _ -> vote "Sencha"}>Sencha</button>
    <ul>{List.map (fun (tea, n) -> <li key={tea}>{tea}: {n}</li>) !all}</ul>
  </section>
```

1. `live "votes" (votes ())` has the answer when the page opens.
2. `Live.send "votes"` says that something changed. It can stand in any code of the server, also in a job.
3. Each open page asks `votes ()` again, within a few seconds. The guard of `votes` is checked each time.

No data goes through the channel, so one channel can serve people with different rights.

- The name may be made from values: `live (Printf.sprintf "order-%d" id) (order id)`.
- In a transaction, `Live.send` waits until it is saved.
- What changes while a page is being made reaches that page too.
- The server keeps the last 1,000 changes in memory. A page that missed some of them, or that stayed open while the program
  started again, asks once for all it follows.
- `all := ...` in a handler shows something at once; the next answer of the server replaces it.
- Pages ask every few seconds, so this isn't for games or cursors.
- While you develop, [Studio's Live Hub](studio.md#activity-what-the-app-does-when-nobody-looks) shows what was sent, and sends to a
  channel for you.
