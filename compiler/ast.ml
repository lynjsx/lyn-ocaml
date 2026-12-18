(** The syntax tree of the OCaml (with markup) that components are written in. Every node knows the bytes it came
    from, so the generated OCaml can copy the source and errors can name a line. *)

type const = Int of string | Float of string | Str of string | Char of char | Unit

type label = Plain | Lab of string | Opt of string

type expr = { id : int; s : int; e : int; d : desc }

and desc =
  | Const of const
  | Ident of string list                        (* x, M.x *)
  | Construct of string list * expr option
  | Poly of string * expr option                (* `A *)
  | Tuple of expr list
  | List of expr list
  | Array of expr list
  | Record of expr option * (string list * int * expr option) list
  | Field of expr * string list
  | Set_field of expr * string list * expr
  | Index of expr * expr                        (* a.(i) *)
  | Str_index of expr * expr                    (* s.[i] *)
  | Apply of expr * (label * int * expr) list   (* the int: where the label starts *)
  | Prefix of string * expr
  | Infix of string * int * expr * expr         (* the int: where the operator stands *)
  | If of expr * expr * expr option
  | Match of expr * case list
  | Function of case list
  | Try of expr * case list
  | Fun of param list * expr
  | Let of bool * binding list * expr
  | Open of string list * expr                  (* let open M in e, M.(e) *)
  | Seq of expr * expr
  | Typed of expr * string
  | Paren of expr
  | While of expr * expr
  | For of string * expr * expr * bool * expr
  | Assert of expr
  | Lazy of expr
  | Op of string                                (* ( + ) *)
  | Jsx of jsx

and case = { cpat : pat; guard : expr option; body : expr }

and param = { plabel : label; ppat : pat; default : expr option; ptype : string option; ps : int; pe : int }

and binding = { bpat : pat; bparams : param list; btype : string option; bexpr : expr; bs : int; be : int }

and pat = { p : pdesc; pats : int; pate : int }

and pdesc =
  | P_any
  | P_var of string
  | P_const of const
  | P_range of char * char
  | P_construct of string list * pat option
  | P_poly of string * pat option
  | P_tuple of pat list
  | P_list of pat list
  | P_array of pat list
  | P_cons of pat * pat
  | P_record of (string list * int * pat option) list
  | P_or of pat * pat
  | P_alias of pat * string
  | P_typed of pat * string
  | P_exception of pat

and jsx = { tag : string list; (* [] for a fragment *) tags : int; attrs : attr list; kids : kid list }

and attr = { name : string; at : int; value : value }

and value = A_str of string | A_true | A_expr of expr

and kid = K_text of string | K_expr of expr   (* an element is the expression Jsx *)

(** A mistake in a .lyno file: where it is, as a byte offset *)
exception Mistake of int * string

let mistake pos fmt = Printf.ksprintf (fun m -> raise (Mistake (pos, m))) fmt

let is_upper s = s <> "" && s.[0] >= 'A' && s.[0] <= 'Z'
let last l = List.nth l (List.length l - 1)
let is_component j = match j.tag with [] -> false | t -> is_upper (last t)

(** The expression inside parentheses and type annotations *)
let rec bare e = match e.d with Paren x | Typed (x, _) -> bare x | _ -> e

let rec pat_vars p =
  match p.p with
  | P_any | P_const _ | P_range _ -> []
  | P_var x -> [ x ]
  | P_construct (_, a) | P_poly (_, a) -> (match a with Some p -> pat_vars p | None -> [])
  | P_tuple l | P_list l | P_array l -> List.concat_map pat_vars l
  | P_cons (a, b) -> pat_vars a @ pat_vars b
  | P_or (a, _) -> pat_vars a
  | P_record fs -> List.concat_map (fun (n, _, p) -> match p with Some p -> pat_vars p | None -> [ last n ]) fs
  | P_alias (p, x) -> pat_vars p @ [ x ]
  | P_typed (p, _) | P_exception p -> pat_vars p

(** The expressions directly inside e, in the order they are written *)
let children e =
  let cases cs = List.concat_map (fun c -> Option.to_list c.guard @ [ c.body ]) cs in
  let defaults ps = List.filter_map (fun p -> p.default) ps in
  match e.d with
  | Const _ | Ident _ | Op _ -> []
  | Construct (_, a) | Poly (_, a) -> Option.to_list a
  | Tuple l | List l | Array l -> l
  | Record (b, fs) -> Option.to_list b @ List.filter_map (fun (_, _, v) -> v) fs
  | Field (a, _) | Prefix (_, a) | Typed (a, _) | Paren a | Assert a | Lazy a | Open (_, a) -> [ a ]
  | Set_field (a, _, b) | Index (a, b) | Str_index (a, b) | Infix (_, _, a, b) | Seq (a, b) | While (a, b) -> [ a; b ]
  | Apply (f, args) ->
      let args = List.map (fun (_, _, a) -> a) args in
      f :: args
  | If (a, b, c) -> a :: b :: Option.to_list c
  | Match (a, cs) | Try (a, cs) -> a :: cases cs
  | Function cs -> cases cs
  | Fun (ps, b) -> defaults ps @ [ b ]
  | Let (_, bs, b) -> List.concat_map (fun b -> defaults b.bparams @ [ b.bexpr ]) bs @ [ b ]
  | For (_, a, b, _, c) -> [ a; b; c ]
  | Jsx j ->
      List.filter_map (fun a -> match a.value with A_expr e -> Some e | _ -> None) j.attrs
      @ List.filter_map (function K_expr e -> Some e | K_text _ -> None) j.kids
