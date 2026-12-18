open Ui.Actions

let as_ id f = Test.as_user (Option.get (Auth.find id)) (fun () -> Test.inside f)
let elena = "1" and marco = "2" and carla = "3" and david = "4" and sofia = "5" and ramon = "6"
let refused text f = Test.same_text (Test.refused f) text

let () = Test.case "what a loan costs" (fun () ->
  let terms flat = { (Lending.find 1) with flat; rate = 12. } in
  let q = Lending.quote (terms false) 3000000 6 in
  Test.same_text (Money.show q.monthly) "₱5,176.45";
  Test.same (Lending.sum (fun (p : Lending.part) -> p.principal) q.parts) 3000000;
  Test.same (Lending.sum (fun (p : Lending.part) -> p.total) q.parts) (3000000 + q.interest);
  Test.same (Lending.quote (terms true) 1200000 12).monthly 112000;
  Test.same_text (Money.show (-123456789)) "-₱1,234,567.89";
  Test.same (List.map Money.read [ "1"; " 12.34 "; "0.1" ]) [ 100; 1234; 10 ];
  List.iter (fun t -> refused "This isn't an amount" (fun () -> Money.read t)) [ ""; "-1"; "nan"; "1e99"; "a" ])

(* The balance of every account is the sum of its entries *)
let balanced () =
  List.iter (fun (account, _) ->
      List.iter (fun (id, balance, sum) -> Test.check (Printf.sprintf "%s of %d: %d, entries %d" account id balance sum) (balance = sum))
        (Sql.all (Printf.sprintf "SELECT m.id, m.%s AS balance, (SELECT coalesce(sum(amount), 0) FROM entries e WHERE e.member = m.id AND e.account = '%s') AS total FROM members m" account account) [] (fun r -> (Sql.int r "id", Sql.int r "balance", Sql.int r "total"))))
    Books.accounts

let () = Test.case "the demo's books are right" balanced

let () = Test.case "a loan from application to the last installment" (fun () ->
  let code = as_ carla (fun () -> Credit.apply 2 500000 3 "A clinic" [ 2 ]) in
  let id = Sql.count "SELECT max(id) FROM loans" [] in
  Test.same_text code (Credit.code id);
  let request = Sql.count "SELECT id FROM makers WHERE loan = ?" [ `Int id ] in
  as_ elena (fun () -> refused "This request isn't yours, or is answered" (fun () -> Credit.answer_co_maker request true));
  as_ marco (fun () -> refused "This loan doesn't wait for a review" (fun () -> Credit.review id true); Credit.answer_co_maker request true; Credit.review id true);
  let before = as_ carla (fun () -> (Accounts.me ()).savings) in
  as_ marco (fun () -> Credit.pay_out id; refused "Only an approved loan is paid out" (fun () -> Credit.pay_out id));
  as_ carla (fun () -> Test.same (Accounts.me ()).savings (before + 495000));
  as_ elena (fun () -> refused "There is no such loan" (fun () -> Credit.repay id true));
  as_ carla (fun () ->
      for _ = 1 to 3 do ignore (Credit.repay id true) done;
      let l = Credit.find id in
      Test.same_text l.status "paid";
      Test.same l.left 0;
      refused "Nothing is to pay on this loan" (fun () -> Credit.repay id true));
  balanced ())

let () = Test.case "nobody decides for themselves" (fun () ->
  ignore (as_ marco (fun () -> Credit.apply 2 500000 3 "A roof" [ 3 ]));
  let id = Sql.count "SELECT max(id) FROM loans" [] in
  as_ carla (fun () -> Credit.answer_co_maker (Sql.count "SELECT id FROM makers WHERE loan = ?" [ `Int id ]) true);
  as_ marco (fun () -> refused "Somebody else decides about your own loan" (fun () -> Credit.review id true));
  as_ sofia (fun () -> refused "Somebody else decides about your own voucher" (fun () -> Fund.decide 3 true));
  as_ elena (fun () -> refused "You can't change your own role" (fun () -> Desk.set_role 1 ~role:"director" ~title:"Queen" ~salary:1);
                       refused "You voted on this already" (fun () -> Credit.vote_loan 3 true)))

let () = Test.case "the board decides with a quorum" (fun () ->
  as_ david (fun () -> Credit.vote_loan 3 true; Test.same_text (Credit.find 3).status "approved");
  as_ ramon (fun () -> refused "This loan doesn't wait for the board" (fun () -> Credit.vote_loan 3 false); Council.vote 2 false);
  as_ david (fun () -> Council.vote 2 false);
  Test.same_text (Option.get (Sql.one "SELECT status FROM resolutions WHERE id = 2" [] (fun r -> Sql.text r "status"))) "rejected")

let () = Test.case "money can't be made or overdrawn" (fun () ->
  as_ carla (fun () ->
      refused "There is no such account" (fun () -> Deposits.withdraw "points = 1, savings" 10000 "");
      refused "The least is ₱100" (fun () -> Deposits.withdraw "savings" (-10000) "");
      Test.check "too much" (Test.contains (Test.refused (fun () -> Deposits.withdraw "savings" 99999900 "")) "is needed");
      Test.check "share capital stays" (Test.contains (Test.refused (fun () -> Deposits.withdraw "capital" 3150000 "")) "is needed");
      refused "From 1 to 100 of each" (fun () -> Mart.place_order [ (6, -5) ] ~payment:"savings" ~address:"" ~months:12 ~down:0 ~maker:0);
      Test.check "stock" (Test.contains (Test.refused (fun () -> Mart.place_order [ (6, 99) ] ~payment:"savings" ~address:"" ~months:12 ~down:0 ~maker:0)) "in stock"));
  balanced ();
  as_ marco (fun () -> ignore (Deposits.post_dividends 2.5 4.5); Test.check "once a year" (Test.contains (Test.refused (fun () -> Deposits.post_dividends 2.5 4.5)) "are posted already"));
  balanced ())

let () = Test.case "an appliance on a loan" (fun () ->
  let stock () = Sql.count "SELECT stock FROM products WHERE id = 3" [] in
  let before = stock () in
  let code = as_ carla (fun () -> Mart.place_order [ (3, 1) ] ~payment:"loan" ~address:"" ~months:12 ~down:180000 ~maker:2) in
  let id = Sql.count "SELECT max(id) FROM loans" [] in
  Test.same (stock ()) before;
  as_ marco (fun () ->
      Credit.answer_co_maker (Sql.count "SELECT id FROM makers WHERE loan = ?" [ `Int id ]) true;
      Credit.review id true;
      refused "This order can't be handed over" (fun () -> Mart.hand_over (Credit.find id).order);
      Credit.pay_out id;
      Test.same (stock ()) (before - 1);
      Mart.hand_over (Credit.find id).order);
  as_ carla (fun () -> Test.check "done" (List.exists (fun (o : Mart.order) -> o.code = code && o.status = "completed") (Mart.load_store ()).orders)))

let () = Test.case "a raffle has one winner for each ticket" (fun () ->
  as_ marco (fun () ->
      let r = List.find (fun (r : Draws.raffle) -> r.id = 1) (Draws.load_raffles ()).raffles in
      List.iter (fun (p : Draws.prize) -> ignore (Draws.draw p.id)) r.prizes;
      refused "This prize has a winner" (fun () -> Draws.draw (List.hd r.prizes).id);
      refused "There is no such raffle, or it is over" (fun () -> Draws.give_to_all 1));
  Test.same (Sql.count "SELECT count(DISTINCT ticket) FROM prizes WHERE raffle = 1" []) 3)
