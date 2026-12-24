(** The markup components make, and what an interactive one sends along for the browser: its state and the values
    its browser code reads. The compiler writes the calls here. *)

type value = Nothing | Str of string | Bool of bool

type node =
  | Txt of string
  | Raw of string
  | El of string * (string * value) list * node list
  | Frag of node list
  | Marked of string * node           (* between <!--pe:b:N--> and <!--/pe:b:N--> *)
  | Text_slot of int * string
  | Island of inst * node             (* an interactive component *)
  | Plain of inst * node              (* one in markup that the browser renders *)

and inst = {
  comp : string;
  mutable states : (string * (unit -> Json.t)) list; (* last first *)
  mutable used : (string * Json.t) list; (* the state to send *)
  mutable props : (string * Json.t) list;
  mutable live : (string * Json.t) list;
  questions : (string, int) Hashtbl.t;
  seen : (int, Bdd.t) Hashtbl.t;         (* the lets and functions already gathered, and under which condition *)
  mutable epochs : int;
  once : (int, Obj.t) Hashtbl.t;
}

(** A place where the type of a value matters. ocamlc finds the type; the code after the component fills this in. *)
type 'a hole = {
  mutable enc : 'a -> Json.t;
  mutable dec : Json.t -> 'a;
  mutable node : 'a -> node;
  mutable attr : 'a -> value;
}

let hole () : 'a hole =
  let no _ = failwith "a value whose type the compiler didn't settle" in
  { enc = no; dec = no; node = no; attr = no }

(* ---- text ---- *)

(** A number as JavaScript's String(x) writes it: the shortest digits that give the same number *)
let float_text f =
  if Float.is_nan f then "NaN"
  else if f = infinity then "Infinity"
  else if f = neg_infinity then "-Infinity"
  else if f = 0. then "0"
  else
    let a = Float.abs f in
    let rec go d = let s = Printf.sprintf "%.*e" d a in if d >= 16 || float_of_string s = a then s else go (d + 1) in
    let s = go 0 in
    let i = String.index s 'e' in
    let digits = String.concat "" (String.split_on_char '.' (String.sub s 0 i)) in
    let x = int_of_string (let x = String.sub s (i + 1) (String.length s - i - 1) in if x.[0] = '+' then String.sub x 1 (String.length x - 1) else x) in
    let n = String.length digits in
    let body =
      if x >= 21 || x < -6 then
        Printf.sprintf "%c%s%se%s%d" digits.[0] (if n > 1 then "." else "") (String.sub digits 1 (n - 1)) (if x < 0 then "-" else "+") (abs x)
      else if x < 0 then "0." ^ String.make (-x - 1) '0' ^ digits
      else if n <= x + 1 then digits ^ String.make (x + 1 - n) '0'
      else String.sub digits 0 (x + 1) ^ "." ^ String.sub digits (x + 1) (n - x - 1)
    in
    if f < 0. then "-" ^ body else body

let n_string s = Txt s
let n_int i = Txt (string_of_int i)
let n_float f = Txt (float_text f)
let n_char c = Txt (String.make 1 c)
let n_unit () = Frag []
let n_node (n : node) = n
let n_list f l = Frag (List.map f l)
let n_option f = function None -> Frag [] | Some x -> f x

let a_string s = Str s
let a_int i = Str (string_of_int i)
let a_float f = Str (float_text f)
let a_bool b = Bool b
let a_option f = function None -> Nothing | Some x -> f x

(* ---- building ---- *)

let text s = Txt s
let nothing = Frag []
let frag l = Frag l
let el tag attrs kids = El (tag, attrs, kids)
let child (h : 'a hole) (x : 'a) = h.node x
let attr name (h : 'a hole) (x : 'a) = (name, h.attr x)
let str name s = (name, Str s)
let on name = (name, Bool true)

(** A handler is there for its type: the browser runs it *)
let check_handler (_ : 'a hole) (_ : unit -> 'a -> unit) = ("", Nothing)

let enc (h : 'a hole) (x : 'a) = h.enc x

(** Values that have the same order in the browser *)
let comparable (_ : 'a hole) (x : 'a) = x
let compare_ok (_ : 'a hole) (a : 'a) (b : 'a) = compare a b
let min_ok (_ : 'a hole) (a : 'a) (b : 'a) = min a b
let max_ok (_ : 'a hole) (a : 'a) (b : 'a) = max a b

(* ---- an interactive component ---- *)

let component comp =
  { comp; states = []; used = []; props = []; live = []; questions = Hashtbl.create 8; seen = Hashtbl.create 8; epochs = 0; once = Hashtbl.create 8 }

let state inst name (h : 'a hole) (x : 'a) =
  let r = ref x in
  inst.states <- (name, fun () -> h.enc !r) :: inst.states;
  r

(** A value of the render's that both the markup and the browser's data are made of: worked out one time *)
let once inst n (f : unit -> 'a) : 'a =
  match Hashtbl.find_opt inst.once n with
  | Some x -> Obj.obj x
  | None ->
      let x = f () in
      Hashtbl.replace inst.once n (Obj.repr x);
      x

(** Where values for the browser are gathered: under which condition, and into which object *)
type col = {
  inst : inst;
  path : Bdd.t;
  add : string -> Json.t -> unit;
  has : string -> bool;
  met : (int, Bdd.t) Hashtbl.t;
  epoch : int; (* state can have changed between two of them, so a condition asked again may have another answer *)
}

let top inst =
  { inst; path = Yes; add = (fun n j -> inst.props <- (n, j) :: inst.props); has = (fun n -> List.mem_assoc n inst.props); met = inst.seen; epoch = 0 }

let question inst key =
  match Hashtbl.find_opt inst.questions key with
  | Some q -> q
  | None ->
      let q = Hashtbl.length inst.questions in
      Hashtbl.replace inst.questions key q;
      q

let ask (c : col) key = Bdd.Ask (question c.inst (string_of_int c.epoch ^ ":" ^ key), Yes, No)

(** Something that runs when something happens: state is whatever it is by then *)
let later c f =
  if c.path <> Bdd.No then (
    c.inst.epochs <- c.inst.epochs + 1;
    f { c with epoch = c.inst.epochs })

(** The same condition asked again in a handler: state may be another by then *)
let anew c = c.inst.epochs <- c.inst.epochs + 1; { c with epoch = c.inst.epochs }

(** When a handler's name got its value *)
let at c uid = { c with epoch = -uid }

(** A function's parameter as a condition: in one call it stays what it is *)
let given_key uid = "given " ^ string_of_int uid
let ask_given c uid = Bdd.Ask (question c.inst (given_key uid), Yes, No)

(** A function's answer, where its parameters have these values *)
let answer c (l : (int * Bdd.t) list) b = List.fold_left (fun b (uid, v) -> Bdd.put (question c.inst (given_key uid)) v b) b l

(** The call of a function whose parameters have these values *)
let given c l =
  List.fold_left
    (fun c (uid, v) ->
      let q = question c.inst (given_key uid) in
      let was = Bdd.either (Bdd.put q Yes c.path) (Bdd.put q No c.path) in
      { c with path = (if Bdd.asks q v || Bdd.asks q c.path then was else Bdd.both was (Bdd.ite v (Ask (q, Yes, No)) (Ask (q, No, Yes)))) })
    c l

(** A condition that reads no state. One that fails has no answer: the page would have failed with it. *)
let holds f = match f () with b -> Bdd.of_bool b | exception _ -> Bdd.No
let b_and a b = if a = Bdd.No then Bdd.No else Bdd.both a (b ())
let b_or a b = if a = Bdd.Yes then Bdd.Yes else Bdd.either a (b ())
let b_if c a b = if c = Bdd.Yes then a () else if c = Bdd.No then b () else Bdd.ite c (a ()) (b ())

(** Cases of which the first that fits is taken: each one's values, where it can be the one *)
let cases c l =
  ignore
    (List.fold_left
       (fun left (cond, f) ->
         if left = Bdd.No then left
         else
           let fits = cond { c with path = left } in
           let here = Bdd.both left fits in
           if here <> Bdd.No then f { c with path = here };
           Bdd.both left (Bdd.negate fits))
       c.path l)

(** What a let or a function reads goes where it is defined (home), once for every condition it is read under *)
let visit home c uid f =
  let before = Option.value ~default:Bdd.No (Hashtbl.find_opt home.met uid) in
  if Bdd.both c.path (Bdd.negate before) <> Bdd.No then (
    Hashtbl.replace home.met uid (Bdd.either before c.path);
    f { home with path = c.path; epoch = c.epoch })

(** name: the value f gives, if the browser can come to read it. One that can't be worked out isn't sent, and reading
    it there fails with its name. *)
let cap c name (h : 'a hole) (f : unit -> 'a) =
  if c.path <> Bdd.No && not (c.has name) then match f () with x -> c.add name (h.enc x) | exception _ -> ()

let flag c name f = if c.path <> Bdd.No && not (c.has name) then match f () with b -> c.add name (Json.Bool b) | exception _ -> ()

let use c name =
  if c.path <> Bdd.No && not (List.mem_assoc name c.inst.used) then
    match List.assoc_opt name c.inst.states with Some f -> c.inst.used <- (name, f ()) :: c.inst.used | None -> ()

(** The values each element of a list needs, for a list the server goes through *)
let each c name l f =
  if c.path <> Bdd.No && not (c.has name) then
    c.add name
      (Arr
         (List.mapi
            (fun i x ->
              let got = ref [] in
              f { c with add = (fun n j -> got := (n, j) :: !got); has = (fun n -> List.mem_assoc n !got); met = Hashtbl.create 4 } i x;
              Json.Obj (List.rev !got))
            l))

let slot inst n (h : 'a hole) (x : 'a) (f : col -> unit) =
  f (top inst);
  match h.node x with Txt s -> Text_slot (n, s) | _ -> Text_slot (n, "")

let block inst n node (f : col -> unit) = f (top inst); Marked (string_of_int n, node)

(** An attribute, or a handler, that the browser keeps *)
let bound inst (a : string * value) (f : col -> unit) = f (top inst); a
let mark n = ("data-pe-e", Str (string_of_int n))
let gather inst (f : col -> unit) = f (top inst)

(** The state of a call: always sent, since the browser starts it *)
let start_call inst name ~later (_ : unit -> 'a) : 'a Call.t =
  let set n j = inst.used <- (name ^ "." ^ n, j) :: inst.used in
  set "data" Null; set "status" (Str (if later then "idle" else "loading")); set "error" Null; set "loading" (Bool (not later));
  set "progress" (Int 0L); set "errorData" Null; set "code" (Int 0L);
  { data = None; error = None; loading = not later; progress = 0; code = 0; run = (fun () -> ()) }

let set_live inst name now channel fn args =
  let channel = Live.name channel in
  inst.live <- (name, Json.Obj [ ("channel", Str channel); ("rpc", Str fn); ("args", Arr args); ("cursor", Int (Int64.of_int now)) ]) :: inst.live

let island inst node = Island (inst, node)
let plain inst node = Plain (inst, node)

(* ---- the browser code of components ---- *)

type code = { js : string; uses : string list; modules : string list }

let codes : (string, code) Hashtbl.t = Hashtbl.create 64
let register_js name ~uses ~modules js = Hashtbl.replace codes name { js; uses; modules }

(* ---- to HTML ---- *)

let bool_attrs = [ "disabled"; "checked"; "selected"; "readonly"; "required"; "multiple"; "hidden"; "open"; "autofocus"; "novalidate" ]
let string_booleans = [ "draggable"; "spellcheck"; "contenteditable" ]

let attribute b (name, v) =
  let lower = String.lowercase_ascii name in
  let put s = Buffer.add_char b ' '; Buffer.add_string b name; Buffer.add_string b "=\""; Buffer.add_string b (Html.escape s); Buffer.add_char b '"' in
  if name = "" || name = "\000" || lower = "key" || lower = "html" || lower = "srcdoc" || (String.length lower > 1 && String.sub lower 0 2 = "on") then ()
  else if List.mem lower bool_attrs then (
    match v with Bool true | Str _ -> (match v with Str ("" | "0") -> () | _ -> put "") | _ -> ())
  else
    match v with
    | Bool x when List.mem lower string_booleans || (String.length lower > 5 && String.sub lower 0 5 = "aria-") -> put (string_of_bool x)
    | Nothing | Bool false -> ()
    | Bool true -> put ""
    | Str "" when lower = "class" -> ()
    | Str s -> put (if Html.is_url_attr lower then Html.safe_url lower s else s)

let rec flat = function Frag l -> List.concat_map flat l | n -> [ n ]

let seen comp =
  let c = Ctx.current () in
  if not (List.mem comp c.components) then c.components <- comp :: c.components

let next_id () =
  let c = Ctx.current () in
  c.islands <- c.islands + 1;
  Printf.sprintf "%s%d" c.seed c.islands

let wrapper = ("style", Str "display:contents")

let rec write b (n : node) =
  match n with
  | Txt s -> Buffer.add_string b (Html.escape s)
  | Raw s -> Buffer.add_string b s
  | Frag l -> List.iter (write b) l
  | El (tag, attrs, kids) -> element b tag attrs kids ignore
  | Marked (id, n) ->
      Printf.bprintf b "<!--pe:b:%s-->" id;
      write b n;
      Printf.bprintf b "<!--/pe:b:%s-->" id
  | Text_slot (id, s) -> Printf.bprintf b "<!--pe:t:%d-->%s<!--/pe:t:%d-->" id (Html.escape s) id
  | Island (i, n) -> (
      let id = next_id () in
      seen ("i:" ^ i.comp);
      let own = [ ("data-pe-id", Str id); ("data-pe-comp", Str i.comp) ] in
      let script () =
        let j =
          Json.Obj
            ([ ("state", Json.Obj (List.rev i.used)); ("props", Json.Obj (List.rev i.props)) ]
            @ if i.live = [] then [] else [ ("live", Json.Obj i.live) ])
        in
        Printf.bprintf b "<script type=\"application/json\" data-pe-state=\"%s\">%s</script>" id (Json.to_script_json j)
      in
      match flat n with
      | [ El (tag, attrs, kids) ] -> element b tag (attrs @ own) kids ignore; script ()
      | l -> element b "div" (own @ [ wrapper ]) l ignore; script ())
  | Plain (i, n) -> (
      let own = ("data-pe-s", Str (Json.to_string (Json.Obj (List.rev_map (fun (n, f) -> (n, f ())) i.states)))) in
      match flat n with
      | [ El (tag, attrs, kids) ] -> element b tag (attrs @ [ own ]) kids ignore
      | l -> element b "div" [ own; wrapper ] l ignore)

and element b tag attrs kids after =
  Buffer.add_char b '<';
  Buffer.add_string b tag;
  let shown = match tag with "select" | "textarea" -> List.filter (fun (n, _) -> n <> "value") attrs | _ -> attrs in
  List.iter (attribute b) shown;
  let html = List.assoc_opt "html" attrs in
  if html <> None then Buffer.add_string b " data-pe-html=\"\"";
  Buffer.add_char b '>';
  if not (Html.is_void_tag tag) then (
    (match html with
    | Some (Str s) -> Buffer.add_string b s
    | Some _ -> ()
    | None when tag = "textarea" || tag = "pre" ->
        (* the parser drops a line break right after these tags *)
        Buffer.add_char b '\n';
        (match List.assoc_opt "value" attrs with Some v when tag = "textarea" -> Buffer.add_string b (Html.escape (value_text v)) | _ -> List.iter (write b) kids)
    | None when tag = "select" -> (
        match List.assoc_opt "value" attrs with
        | Some v -> let wanted = ref (Some (value_text v)) in List.iter (fun n -> write b (choose wanted n)) kids
        | None -> List.iter (write b) kids)
    | None -> List.iter (write b) kids);
    after b;
    Buffer.add_string b "</"; Buffer.add_string b tag; Buffer.add_char b '>')

(** What value={x} of a <textarea> or <select> is as a text, as the browser writes it *)
and value_text = function Str s -> s | Bool true -> "1" | Bool false | Nothing -> ""

(** <select value={x}>: the first option that says x is the one shown, and no other, whatever is written on it *)
and choose wanted n =
  match n with
  | El ("option", attrs, kids) ->
      let mine = match List.assoc_opt "value" attrs with Some (Str s) -> s | Some (Bool _) -> "" | _ -> String.trim (String.concat "" (List.map plain_text kids)) in
      let attrs = List.filter (fun (n, _) -> String.lowercase_ascii n <> "selected") attrs in
      if !wanted = Some mine then (wanted := None; El ("option", attrs @ [ ("selected", Bool true) ], kids)) else El ("option", attrs, kids)
  | El ("optgroup", attrs, kids) -> El ("optgroup", attrs, List.map (choose wanted) kids)
  | Frag l -> Frag (List.map (choose wanted) l)
  | Marked (i, n) -> Marked (i, choose wanted n)
  | Island (i, n) -> Island (i, choose wanted n)
  | Plain (i, n) -> Plain (i, choose wanted n)
  | n -> n

and plain_text = function
  | Txt s | Text_slot (_, s) -> s
  | Frag l -> String.concat "" (List.map plain_text l)
  | Marked (_, n) -> plain_text n
  | El (_, _, l) -> String.concat "" (List.map plain_text l)
  | _ -> ""

let to_html n = let b = Buffer.create 1024 in write b n; Buffer.contents b

let rec has_own = function
  | Island _ | Plain _ | Marked _ | Text_slot _ -> true
  | El (t, _, l) -> t = "lyn-slot" || List.exists has_own l
  | Frag l -> List.exists has_own l
  | Txt _ | Raw _ -> false

(** Markup that the browser gets as HTML *)
let html_of n =
  if has_own n then failwith "This markup has state or handlers of its own, so it can't be sent to the browser as HTML: make it in the component that shows it";
  to_html n

let e_node n : Json.t = Obj [ ("$html", Str (html_of n)) ]

(** The same, where the server writes what the browser will make of it *)
let rec in_block n =
  match n with
  | Txt _ | Frag [] -> n
  | Frag l when List.for_all (function Txt _ -> true | _ -> false) l -> Frag (List.map in_block l)
  | _ -> El ("div", [ wrapper; ("html", Str (html_of n)) ], [])

(** The components a page needs the code of: those on it, and those they can put there *)
let needed () =
  let seen = Hashtbl.create 16 in
  let out = ref [] and modules = ref [] in
  let rec go n =
    if not (Hashtbl.mem seen n) then (
      Hashtbl.replace seen n ();
      match Hashtbl.find_opt codes n with
      | Some c ->
          List.iter go c.uses;
          out := (n, c.js) :: !out;
          List.iter (fun m -> if not (List.mem m !modules) then modules := m :: !modules) c.modules
      | None -> ())
  in
  List.iter go (List.rev (Ctx.current ()).components);
  (List.rev !out, !modules)
