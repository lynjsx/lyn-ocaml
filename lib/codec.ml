(** How values of the app's types travel between the server and the browser. The compiler writes one encoder and one
    decoder for each type that travels, from the types ocamlc found; these are the parts they are made of.
    A decoder takes nothing for granted: what doesn't have the type is refused. *)

exception Wrong of string

type 'a enc = 'a -> Json.t
type 'a dec = Json.t -> 'a

let wrong what (j : Json.t) =
  let got =
    match j with
    | Null -> "nothing" | Bool _ -> "a bool" | Int _ -> "an int" | Float _ -> "a float" | Str _ -> "a string" | Arr _ -> "a list" | Obj _ -> "a record"
  in
  raise (Wrong (Printf.sprintf "expected %s, got %s" what got))

let e_int i : Json.t = Int (Int64.of_int i)
let d_int : int dec = function
  | Int i when i >= -9007199254740992L && i <= 9007199254740992L -> Int64.to_int i
  | Float f when Float.is_integer f && Float.abs f <= 9007199254740992. -> int_of_float f
  | j -> wrong "an int" j
let e_float f : Json.t = if Float.is_finite f then Float f else Str (if Float.is_nan f then "NaN" else if f > 0. then "Infinity" else "-Infinity")
let d_float : float dec = function
  | Int i -> Int64.to_float i
  | Float f -> f
  | Str "NaN" -> nan | Str "Infinity" -> infinity | Str "-Infinity" -> neg_infinity
  | j -> wrong "a float" j
let e_string s : Json.t = Str s
let d_string : string dec = function Str s -> s | j -> wrong "a string" j
let e_bool b : Json.t = Bool b
let d_bool : bool dec = function Bool b -> b | j -> wrong "a bool" j
let e_char c : Json.t = Str (String.make 1 c)
let d_char : char dec = function Str s when String.length s = 1 -> s.[0] | j -> wrong "a character" j
let e_unit () : Json.t = Null
let d_unit : unit dec = function _ -> ()
let e_json (j : Json.t) = j
let d_json (j : Json.t) = j

(* rev_map: a visitor's list of a million must not need a million frames of the stack *)
let e_list e l : Json.t = Arr (List.rev (List.rev_map e l))
let d_list d : _ list dec = function Arr l -> List.rev (List.rev_map d l) | j -> wrong "a list" j
let e_array e l : Json.t = Arr (Array.to_list (Array.map e l))
let d_array d j = Array.of_list (d_list d j)

(** A constructor: {"$": its name, "a": [its values]}, without "a" when it has none *)
let con name args : Json.t = Obj (("$", Str name) :: (if args = [] then [] else [ ("a", Arr args) ]))
let d_con what (j : Json.t) =
  match j with
  | Obj [ ("$", Str n) ] -> (n, [])
  | Obj [ ("$", Str n); ("a", Arr l) ] | Obj [ ("a", Arr l); ("$", Str n) ] -> (n, l)
  | _ -> wrong what j
let unknown_con what n = raise (Wrong (Printf.sprintf "%S isn't %s" n what))

let e_option e = function None -> con "None" [] | Some x -> con "Some" [ e x ]
let d_option d j = match d_con "an option" j with "None", [] -> None | "Some", [ x ] -> Some (d x) | n, _ -> unknown_con "an option" n
let e_result ea eb = function Ok a -> con "Ok" [ ea a ] | Error b -> con "Error" [ eb b ]
let d_result da db j = match d_con "a result" j with "Ok", [ x ] -> Ok (da x) | "Error", [ x ] -> Error (db x) | n, _ -> unknown_con "a result" n
let e_ref e r : Json.t = Obj [ ("contents", e !r) ]
let d_ref d j = match Json.get j "contents" with Some x -> ref (d x) | None -> wrong "a ref" j

let field d (j : Json.t) name =
  match j with
  | Obj l -> (
      match List.assoc_opt name l with
      | Some x -> ( try d x with Wrong m -> raise (Wrong (name ^ ": " ^ m)))
      | None -> raise (Wrong ("the field " ^ name ^ " is missing")))
  | _ -> wrong "a record" j

let size n (j : Json.t) = match j with Arr l when List.length l = n -> l | _ -> wrong (Printf.sprintf "%d values" n) j
