(** Conditions about state, for what may be sent to the browser. The server knows what depends on the visitor and
    not what the browser's state will be: a condition is kept as a decision over those open questions, so that the
    same question has one answer wherever it is asked, and data behind a condition that can never hold stays here. *)

type t = No | Yes | Ask of int * t * t (* the question, then what holds when it is answered yes and no *)

let ask q yes no = if yes = no then yes else Ask (q, yes, no)

let rec ite c a b =
  match c with
  | Yes -> a
  | No -> b
  | Ask (qc, _, _) ->
      if a = b then a
      else if a = Yes && b = No then c
      else
        let q = List.fold_left (fun q -> function Ask (p, _, _) -> min p q | _ -> q) qc [ a; b ] in
        let at v = function Ask (p, yes, no) when p = q -> if v then yes else no | x -> x in
        ask q (ite (at true c) (at true a) (at true b)) (ite (at false c) (at false a) (at false b))

let both a b = ite a b No
let either a b = ite a Yes b
let negate a = ite a No Yes
let of_bool b = if b then Yes else No

let rec asks q = function Ask (p, a, b) -> p = q || asks q a || asks q b | _ -> false

(** b, where question q has the answer v *)
let rec put q v b =
  match b with
  | Ask (p, yes, no) -> if p = q then ite v yes no else ite (Ask (p, Yes, No)) (put q v yes) (put q v no)
  | x -> x
