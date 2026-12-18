let person id = Option.get (Auth.find id)
let judge = Roster.judge ~pause:30 ~except:0

let () = Test.case "the rules about a shift" (fun () ->
  let day n = Dates.add n (Dates.week "") in
  (* Elena works 07:00 to 15:30 on Monday *)
  Test.same (judge ~employee:1 ~day:(day 0) ~first:"12:00" ~last:"20:00").no [ "Overlaps the shift of " ^ day 0 ^ ", 07:00-15:30" ];
  (* Devon's night from Monday ends on Tuesday at 07:30 *)
  Test.check "a night overlaps the next morning" ((judge ~employee:4 ~day:(day 1) ~first:"07:00" ~last:"15:00").no <> []);
  Test.check "too little rest" (List.exists (fun m -> Test.contains m "rest") (judge ~employee:4 ~day:(day 1) ~first:"12:00" ~last:"20:00").careful);
  Test.check "approved days off" ((judge ~employee:8 ~day:(day 4) ~first:"07:00" ~last:"15:00").no <> []);
  Test.check "over the cap" (List.exists (fun m -> Test.contains m "over the 40 h") (judge ~employee:2 ~day:(day 5) ~first:"07:00" ~last:"15:30").careful))

let () = Test.case "a night has eight hours" (fun () ->
  Test.same (Roster.hours "2026-12-31" "23:00" "07:30" 30) 8.;
  Test.same (Dates.add 1 "2026-12-31") "2027-01-01";
  Test.same (Dates.monday "2026-12-19") "2026-12-14")

let () = Test.case "an open shift is taken once" (fun () ->
  let id = Sql.count "SELECT id FROM shifts WHERE status = 'open' AND department = 3" [] in
  Test.as_user (person "9") (fun () -> Test.inside (fun () -> Ui.Actions.Shifts.claim_shift id));
  Test.as_user (person "7") (fun () -> Test.inside (fun () -> Test.same_text (Test.refused (fun () -> Ui.Actions.Shifts.claim_shift id)) "Somebody else has this shift now")))
