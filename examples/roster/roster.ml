(* A week of shifts, and the rules about them *)
type day = { date : string; dow : string; name : string; today : bool; weekend : bool; feasts : (string * string) list (* country, name *) }
type department = { id : int; code : string; title : string; color : string; least : int; budget : int }
type shift = { id : int; employee : int; department : int; code : string; color : string; day : string; first : string; last : string; pause : int; kind : string; status : string; notes : string; hours : float }
type worker = { id : int; name : string; job : string; department : int; code : string; color : string; skills : string; cap : int; hours : float; over : float; off : (string * string) list (* day, kind *) }
type week = { monday : string; label : string; before : string; after : string; days : day list; departments : department list; workers : worker list; shifts : shift list }

let round1 x = Float.round (x *. 10.) /. 10.

(* From when to when, in minutes since 1970: a shift that ends before it starts ends the next day *)
let span day first last =
  let a = (Dates.number day * 1440) + Dates.minutes first and b = (Dates.number day * 1440) + Dates.minutes last in
  (a, if b <= a then b + 1440 else b)

let hours day first last pause = let a, b = span day first last in round1 (float_of_int (max 0 (b - a - pause)) /. 60.)

let feasts =
  [ ("US", "01-01", "New Year's Day"); ("US", "06-19", "Juneteenth"); ("US", "07-04", "Independence Day"); ("US", "11-11", "Veterans Day"); ("US", "12-25", "Christmas Day"); ("PH", "01-01", "New Year's Day");
    ("PH", "04-09", "Day of Valor"); ("PH", "05-01", "Labor Day"); ("PH", "06-12", "Independence Day"); ("PH", "11-30", "Bonifacio Day"); ("PH", "12-25", "Christmas Day"); ("PH", "12-30", "Rizal Day");
    ("GB", "01-01", "New Year's Day"); ("GB", "12-25", "Christmas Day"); ("GB", "12-26", "Boxing Day") ]

let departments () =
  Sql.all "SELECT * FROM departments ORDER BY id" [] (fun r ->
      { id = Sql.int r "id"; code = Sql.text r "code"; title = Sql.text r "name"; color = Sql.text r "color"; least = Sql.int r "least"; budget = Sql.int r "budget" })

let shift r : shift =
  let day = Sql.text r "day" and first = Sql.text r "first" and last = Sql.text r "last" and pause = Sql.int r "pause" in
  { id = Sql.int r "id"; employee = Sql.int r "employee"; department = Sql.int r "department"; code = Sql.text r "code"; color = Sql.text r "color"; day; first; last; pause;
    kind = Sql.text r "kind"; status = Sql.text r "status"; notes = Sql.text r "notes"; hours = hours day first last pause }

let shifts_sql = "SELECT s.*, d.code, d.color FROM shifts s JOIN departments d ON d.id = s.department "
let shifts ~drafts monday =
  Sql.all (shifts_sql ^ "WHERE s.day >= ? AND s.day <= ? AND (? OR s.status <> 'draft') ORDER BY s.day, s.first, s.id") [ `Text monday; `Text (Dates.add 6 monday); `Bool drafts ] shift

let find id = match Sql.one (shifts_sql ^ "WHERE s.id = ?") [ `Int id ] shift with Some s -> s | None -> refuse "This shift isn't there any more"

let load ~drafts text =
  let monday = Dates.week text in
  let sunday = Dates.add 6 monday in
  let shifts = shifts ~drafts monday in
  let off = Sql.all "SELECT * FROM days_off WHERE status = 'approved' AND first <= ? AND last >= ?" [ `Text sunday; `Text monday ] (fun r -> (Sql.int r "employee", Sql.text r "first", Sql.text r "last", String.uppercase_ascii (Sql.text r "kind"))) in
  let dates = List.init 7 (fun i -> Dates.add i monday) in
  { monday; label = Dates.short monday ^ " - " ^ Dates.short sunday ^ ", " ^ String.sub sunday 0 4; before = Dates.add (-7) monday; after = Dates.add 7 monday; shifts; departments = departments ();
    days = List.mapi (fun i date ->
        { date; dow = List.nth Dates.dows i; name = Dates.short date; today = date = Dates.today (); weekend = i > 4;
          feasts = List.filter_map (fun (country, d, name) -> if d = String.sub date 5 5 then Some (country, name) else None) feasts }) dates;
    workers = Sql.all "SELECT e.*, d.code, d.color FROM employees e JOIN departments d ON d.id = e.department WHERE e.active ORDER BY e.department, e.id" [] (fun r ->
        let id = Sql.int r "id" and cap = Sql.int r "cap" in
        let hours = round1 (List.fold_left (fun n (s : shift) -> if s.employee = id then n +. s.hours else n) 0. shifts) in
        { id; name = Sql.text r "name"; job = Sql.text r "title"; department = Sql.int r "department"; code = Sql.text r "code"; color = Sql.text r "color"; skills = Sql.text r "skills"; cap; hours;
          over = round1 (Float.max 0. (hours -. float_of_int cap));
          off = List.concat_map (fun (who, a, b, kind) -> if who = id then List.filter_map (fun d -> if d >= a && d <= b then Some (d, kind) else None) dates else []) off }) }

(* ---- the rules ---- *)

type verdict = { paid : float; no : string list; careful : string list }

(* What speaks against this shift for this employee: `no` can't be, `careful` can *)
let judge ~employee ~day ~first ~last ~pause ~except =
  let a, b = span day first last in
  let paid = hours day first last pause in
  if employee = 0 then { paid; no = []; careful = [] }
  else (
    let off = Sql.all "SELECT kind FROM days_off WHERE employee = ? AND status = 'approved' AND first <= ? AND last >= ?" [ `Int employee; `Text day; `Text day ] (fun r -> "Has approved " ^ String.uppercase_ascii (Sql.text r "kind") ^ " on " ^ day) in
    let near = List.filter (fun (s : shift) -> s.id <> except) (Sql.all (shifts_sql ^ "WHERE s.employee = ? AND s.day >= ? AND s.day <= ?") [ `Int employee; `Text (Dates.add (-1) day); `Text (Dates.add 1 day) ] shift) in
    let overlaps = List.filter_map (fun (s : shift) -> let c, d = span s.day s.first s.last in if a < d && c < b then Some (Printf.sprintf "Overlaps the shift of %s, %s-%s" s.day s.first s.last) else None) near in
    let rest = List.filter_map (fun (s : shift) ->
        let c, d = span s.day s.first s.last in
        let gap = if d <= a then a - d else if b <= c then c - b else 9999 in
        if gap < 660 then Some (Printf.sprintf "Only %.1f h of rest next to another shift: 11 h are recommended" (float_of_int gap /. 60.)) else None) near in
    let cap = Sql.count "SELECT cap FROM employees WHERE id = ?" [ `Int employee ] in
    let week = List.filter (fun (s : shift) -> s.employee = employee && s.id <> except) (shifts ~drafts:true (Dates.monday day)) in
    let total = List.fold_left (fun n (s : shift) -> n +. s.hours) paid week in
    let over = if total > float_of_int cap then [ Printf.sprintf "%.1f h over the %d h of a week, paid one and a half times" (total -. float_of_int cap) cap ] else [] in
    { paid; no = off @ overlaps; careful = over @ rest })

(* ---- worked out from a week, on the server and in the browser ---- *)

let show h = if Float.is_integer h then Printf.sprintf "%.0f" h else Printf.sprintf "%.1f" h
let on (l : shift list) day = List.filter (fun (s : shift) -> s.day = day) l
let of_ (l : shift list) employee = List.filter (fun (s : shift) -> s.employee = employee) l
let count (l : shift list) status = List.length (List.filter (fun (s : shift) -> s.status = status) l)
let target w = List.fold_left (fun n (d : department) -> n + d.least) 0 w.departments
let assigned w day = List.length (List.filter (fun (s : shift) -> s.employee > 0) (on w.shifts day))
let short_days w = List.length (List.filter (fun (d : day) -> assigned w d.date < target w) w.days)
let total f (l : worker list) = List.fold_left (fun n w -> n +. f w) 0. l
let percent part whole = if whole <= 0. then 0 else int_of_float (Float.round (100. *. part /. whole))

(* 12345.6 as 12,346 *)
let thousands x =
  let s = Printf.sprintf "%.0f" x in
  let n = String.length s in
  if n > 3 then String.sub s 0 (n - 3) ^ "," ^ String.sub s (n - 3) 3 else s
