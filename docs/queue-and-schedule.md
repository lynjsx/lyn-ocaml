# Jobs and schedules

## Later

`[@job]` above a function makes a job of it. `f` gets a second function `f_job`, whose value goes into the queue:

```ocaml
(* ui/pages/report.lyno *)
[@job]
let write_report title rows =
  for i = 1 to rows do
    Queue.progress (i * 100 / rows) (Printf.sprintf "Row %d" i)
  done;
  Storage.put "reports/last.txt" (Printf.sprintf "%s: %d rows" title rows);
  Live.send "report"

[@server] [@permission "orders.see"]
let start_report () = Queue.push (write_report_job "Orders" 5)

[@server] [@permission "orders.see"]
let report_state id = match Queue.find id with Some j -> Printf.sprintf "%s %d%%" j.status j.progress | None -> "none yet"

[@route "GET", "/report"] [@permission "orders.see"]
let ReportPage () =
  let id = state 0 in
  let said = state "" in
  <p>
    <button onClick={fun _ -> id := start_report ()}>Start</button>
    <button onClick={fun _ -> said := report_state !id}>How far?</button>
    <output>{said}</output>
  </p>
```

- The job gets its values as they were, also after a restart: the queue is in the database.
- `Queue.push ~after:60. (...)`: not before a minute from now.
- Pushed in a transaction, it is there only when that is saved.

## When it fails

```ocaml
(* shop/partner.lyno *)
[@job queue="partner", tries=5]
let tell_partner order =
  if order < 0 then failwith "no such order";
  Log.info "job %d tells the partner about order %d" (Queue.current ()) order
```

An exception lets it try again after 10, 20, 40 seconds and so on, 3 times in all if `tries` isn't given. After that it is
`failed`; Studio and `Queue.retry id` start it again.

`(Queue.find id).error` is for your pages: what the job said with `refuse "..."`, and "The job failed" for everything else.
The reason itself is in the log and in [Studio's Queue](studio.md).

A job can run twice when the program is stopped in the middle. Write it so that this does no harm. A new version of the
program that starts before the old one has ended leaves the old one's jobs alone (a small file beside the database,
`app.sqlite-jobs`, says who is running), and takes them up within about ten seconds when the old one was killed. A job that
is done while the database can't be written is marked so as soon as it can again, however long that takes; only when the program
ends before then does the job run a second time.

`QUEUE_WORKERS=4` runs four at the same time. Jobs run in the same program as the pages.

## By the clock

```ocaml
(* shop/nightly.lyno *)
[@schedule "0 3 * * *"]
let sweep () =
  let n = Sql.run "DELETE FROM orders WHERE packs = 0" [] in
  if n > 0 then Log.info "%d empty orders are gone" n
```

Minute, hour, day, month, weekday, in the time of the computer: `*/15 * * * *` every quarter of an hour, `0 9 * * 1-5` at nine on
working days. With both a day and a weekday, either is enough: `0 3 1 * 1` is the 1st and each Monday. One of them that begins
with `*`, such as `*/2`, has to match as well.

On the day the clocks change, a task at a fixed hour and minute still runs once: `30 2 * * *` at the first 2:30, or at 3:00 in the
night that has no 2:30. One whose hour or minute begins with `*` follows the clock.

If it still runs from the last time, it is left out this time. While the app is stopped, nothing runs. One that fails is logged,
and the others run. [Studio's Schedules](studio.md#activity-what-the-app-does-when-nobody-looks) shows when each runs next and how it
went, and **Run now** runs one while you write it.
