(* Money: only for who may see it *)
type cost = { employee : int; rate : float; pay : float }

let of_week (w : Roster.week) =
  let rates = Sql.all "SELECT id, rate FROM employees" [] (fun r -> (Sql.int r "id", Sql.float r "rate")) in
  List.map (fun (p : Roster.worker) ->
      let rate = List.assoc p.id rates in
      { employee = p.id; rate; pay = Float.round (100. *. (((p.hours -. p.over) *. rate) +. (p.over *. rate *. 1.5))) /. 100. }) w.workers

let sum l = List.fold_left (fun n c -> n +. c.pay) 0. l
