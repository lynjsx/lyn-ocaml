(** RFC 8259 JSON parser & serializer with max nesting depth (H-06),
    invalid UTF-8 sanitization, and `<script>`-safe escaping (H-25). *)

type t =
  | Null
  | Bool of bool
  | Int of int64
  | Float of float
  | Str of string
  | Arr of t list
  | Obj of (string * t) list

let max_depth = 64

(** The shortest text that reads back as the same number *)
let float_text f =
  let rec go d = let s = Printf.sprintf "%.*g" d f in if d >= 17 || float_of_string s = f then s else go (d + 1) in
  go 12

let int i = Int (Int64.of_int i)
let int64 i = Int i
let float f = Float f
let str s = Str s
let bool b = Bool b
let arr l = Arr l
let obj pairs = Obj pairs

let get j key =
  match j with
  | Obj pairs -> List.assoc_opt key pairs
  | _ -> None

let set j key value =
  match j with
  | Obj pairs ->
      let rec upd acc found = function
        | [] -> if found then List.rev acc else List.rev ((key, value) :: acc)
        | (k, v) :: tl ->
            if k = key then upd ((k, value) :: acc) true tl
            else upd ((k, v) :: acc) found tl
      in
      Obj (upd [] false pairs)
  | _ -> Obj [ (key, value) ]

let as_string = function Str s -> Some s | _ -> None
let as_bool = function Bool b -> Some b | _ -> None
let as_int64 = function
  | Int i -> Some i
  | Float f -> Some (Int64.of_float f)
  | Str s -> Int64.of_string_opt (String.trim s)
  | _ -> None

let as_int j = Option.map Int64.to_int (as_int64 j)

let as_float = function
  | Float f -> Some f
  | Int i -> Some (Int64.to_float i)
  | Str s -> Float.of_string_opt (String.trim s)
  | _ -> None

let as_array = function Arr l -> Some l | _ -> None
let as_object = function Obj l -> Some l | _ -> None

let get_string ?(default = "") j k =
  match get j k with Some (Str s) -> s | _ -> default

let get_int ?(default = 0) j k =
  match get j k with Some v -> Option.value ~default (as_int v) | None -> default

let get_int64 ?(default = 0L) j k =
  match get j k with Some v -> Option.value ~default (as_int64 v) | None -> default

let get_float ?(default = 0.0) j k =
  match get j k with Some v -> Option.value ~default (as_float v) | None -> default

let get_bool ?(default = false) j k =
  match get j k with
  | Some (Bool b) -> b
  | Some (Int i) -> i <> 0L
  | _ -> default

let get_array ?(default = []) j k =
  match get j k with Some (Arr l) -> l | _ -> default

let sanitize_utf8 (s : string) : string =
  let len = String.length s in
  let buf = Buffer.create len in
  let i = ref 0 in
  while !i < len do
    let dec = String.get_utf_8_uchar s !i in
    let u = Uchar.utf_decode_uchar dec in
    let step = Uchar.utf_decode_length dec in
    if Uchar.utf_decode_is_valid dec then (
      Buffer.add_utf_8_uchar buf u;
      i := !i + step)
    else (
      Buffer.add_utf_8_uchar buf Uchar.rep;
      i := !i + max 1 step)
  done;
  Buffer.contents buf

let escape_string ~script_safe buf s =
  let clean = sanitize_utf8 s in
  Buffer.add_char buf '"';
  let len = String.length clean in
  let i = ref 0 in
  while !i < len do
    let c = clean.[!i] in
    match c with
    | '"' -> Buffer.add_string buf "\\\""; incr i
    | '\\' -> Buffer.add_string buf "\\\\"; incr i
    | '\b' -> Buffer.add_string buf "\\b"; incr i
    | '\x0c' -> Buffer.add_string buf "\\f"; incr i
    | '\n' -> Buffer.add_string buf "\\n"; incr i
    | '\r' -> Buffer.add_string buf "\\r"; incr i
    | '\t' -> Buffer.add_string buf "\\t"; incr i
    | '<' when script_safe -> Buffer.add_string buf "\\u003c"; incr i
    | '>' when script_safe -> Buffer.add_string buf "\\u003e"; incr i
    | '&' when script_safe -> Buffer.add_string buf "\\u0026"; incr i
    | c when Char.code c < 0x20 ->
        Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c));
        incr i
    | '\xe2' when script_safe && !i + 2 < len && clean.[!i + 1] = '\x80'
        && (clean.[!i + 2] = '\xa8' || clean.[!i + 2] = '\xa9') ->
        if clean.[!i + 2] = '\xa8' then Buffer.add_string buf "\\u2028"
        else Buffer.add_string buf "\\u2029";
        i := !i + 3
    | _ ->
        Buffer.add_char buf c;
        incr i
  done;
  Buffer.add_char buf '"'

let rec write_buf ~script_safe buf = function
  | Null -> Buffer.add_string buf "null"
  | Bool true -> Buffer.add_string buf "true"
  | Bool false -> Buffer.add_string buf "false"
  | Int i -> Buffer.add_string buf (Int64.to_string i)
  | Float f ->
      if not (Float.is_finite f) then Buffer.add_string buf "null"
      else if Float.equal f (Float.trunc f) && Float.abs f < 1e15 then
        Buffer.add_string buf (Printf.sprintf "%.0f" f)
      else
        Buffer.add_string buf (float_text f)
  | Str s -> escape_string ~script_safe buf s
  | Arr items ->
      Buffer.add_char buf '[';
      List.iteri (fun idx item ->
        if idx > 0 then Buffer.add_char buf ',';
        write_buf ~script_safe buf item
      ) items;
      Buffer.add_char buf ']'
  | Obj pairs ->
      Buffer.add_char buf '{';
      List.iteri (fun idx (k, v) ->
        if idx > 0 then Buffer.add_char buf ',';
        escape_string ~script_safe buf k;
        Buffer.add_char buf ':';
        write_buf ~script_safe buf v
      ) pairs;
      Buffer.add_char buf '}'

let to_string j =
  let buf = Buffer.create 128 in
  write_buf ~script_safe:false buf j;
  Buffer.contents buf

let to_script_json j =
  let buf = Buffer.create 128 in
  write_buf ~script_safe:true buf j;
  Buffer.contents buf

(* Parser *)
type parser_state = { src : string; len : int; mutable pos : int }

let skip_ws p =
  while p.pos < p.len && (match p.src.[p.pos] with ' ' | '\t' | '\r' | '\n' -> true | _ -> false) do
    p.pos <- p.pos + 1
  done

let parse_hex4 p =
  if p.pos + 4 > p.len then Error "Truncated unicode escape"
  else
    let sub = String.sub p.src p.pos 4 in
    match if String.contains sub '_' then None else int_of_string_opt ("0x" ^ sub) with (* (OCaml's numbers may have a _) *)
    | Some n -> p.pos <- p.pos + 4; Ok n
    | None -> Error ("Invalid unicode escape: " ^ sub)

let parse_string p =
  if p.pos >= p.len || p.src.[p.pos] <> '"' then Error "Expected '\"'"
  else (
    p.pos <- p.pos + 1;
    let buf = Buffer.create 32 in
    let rec loop () =
      if p.pos >= p.len then Error "Unterminated string"
      else
        let c = p.src.[p.pos] in
        p.pos <- p.pos + 1;
        match c with
        | '"' -> Ok (Buffer.contents buf)
        | '\\' ->
            if p.pos >= p.len then Error "Unterminated escape"
            else
              let e = p.src.[p.pos] in
              p.pos <- p.pos + 1;
              (match e with
              | '"' -> Buffer.add_char buf '"'; loop ()
              | '\\' -> Buffer.add_char buf '\\'; loop ()
              | '/' -> Buffer.add_char buf '/'; loop ()
              | 'b' -> Buffer.add_char buf '\b'; loop ()
              | 'f' -> Buffer.add_char buf '\x0c'; loop ()
              | 'n' -> Buffer.add_char buf '\n'; loop ()
              | 'r' -> Buffer.add_char buf '\r'; loop ()
              | 't' -> Buffer.add_char buf '\t'; loop ()
              | 'u' ->
                  (match parse_hex4 p with
                  | Error msg -> Error msg
                  | Ok code ->
                      if code >= 0xD800 && code <= 0xDBFF && p.pos + 2 <= p.len
                         && p.src.[p.pos] = '\\' && p.src.[p.pos + 1] = 'u' then (
                        p.pos <- p.pos + 2;
                        match parse_hex4 p with
                        | Error msg -> Error msg
                        | Ok lo when lo < 0xDC00 || lo > 0xDFFF ->
                            (* half a pair, and then a character of its own *)
                            Buffer.add_utf_8_uchar buf Uchar.rep;
                            p.pos <- p.pos - 6;
                            loop ()
                        | Ok lo ->
                            let full = 0x10000 + (((code - 0xD800) lsl 10) lor (lo - 0xDC00)) in
                            Buffer.add_utf_8_uchar buf (Uchar.of_int full);
                            loop ())
                      else (
                        if Uchar.is_valid code then Buffer.add_utf_8_uchar buf (Uchar.of_int code)
                        else Buffer.add_utf_8_uchar buf Uchar.rep;
                        loop ()))
              | _ -> Error "Invalid escape character")
        | c when Char.code c < 0x20 -> Error "Unescaped control character in string"
        | c -> Buffer.add_char buf c; loop ()
    in
    loop ())

let parse_number p =
  let start = p.pos in
  if p.pos < p.len && p.src.[p.pos] = '-' then p.pos <- p.pos + 1;
  let is_float = ref false in
  while p.pos < p.len && p.src.[p.pos] >= '0' && p.src.[p.pos] <= '9' do p.pos <- p.pos + 1 done;
  if p.pos < p.len && p.src.[p.pos] = '.' then (
    is_float := true;
    p.pos <- p.pos + 1;
    while p.pos < p.len && p.src.[p.pos] >= '0' && p.src.[p.pos] <= '9' do p.pos <- p.pos + 1 done);
  if p.pos < p.len && (p.src.[p.pos] = 'e' || p.src.[p.pos] = 'E') then (
    is_float := true;
    p.pos <- p.pos + 1;
    if p.pos < p.len && (p.src.[p.pos] = '+' || p.src.[p.pos] = '-') then p.pos <- p.pos + 1;
    while p.pos < p.len && p.src.[p.pos] >= '0' && p.src.[p.pos] <= '9' do p.pos <- p.pos + 1 done);
  let sub = String.sub p.src start (p.pos - start) in
  if not !is_float then
    match Int64.of_string_opt sub with
    | Some i -> Ok (Int i)
    | None -> (match Float.of_string_opt sub with Some f -> Ok (Float f) | None -> Error ("Invalid number: " ^ sub))
  else
    match Float.of_string_opt sub with
    | Some f -> Ok (Float f)
    | None -> Error ("Invalid float: " ^ sub)

let rec parse_value p depth =
  if depth > max_depth then Error "JSON maximum nesting depth (64) exceeded"
  else (
    skip_ws p;
    if p.pos >= p.len then Error "Unexpected end of JSON"
    else
      match p.src.[p.pos] with
      | 'n' when p.pos + 4 <= p.len && String.sub p.src p.pos 4 = "null" ->
          p.pos <- p.pos + 4; Ok Null
      | 't' when p.pos + 4 <= p.len && String.sub p.src p.pos 4 = "true" ->
          p.pos <- p.pos + 4; Ok (Bool true)
      | 'f' when p.pos + 5 <= p.len && String.sub p.src p.pos 5 = "false" ->
          p.pos <- p.pos + 5; Ok (Bool false)
      | '"' -> Result.map (fun s -> Str s) (parse_string p)
      | '[' -> parse_array p (depth + 1)
      | '{' -> parse_object p (depth + 1)
      | '-' | '0' .. '9' -> parse_number p
      | c -> Error (Printf.sprintf "Unexpected char '%c' at pos %d" c p.pos))

and parse_array p depth =
  p.pos <- p.pos + 1;
  skip_ws p;
  if p.pos < p.len && p.src.[p.pos] = ']' then (p.pos <- p.pos + 1; Ok (Arr []))
  else
    let rec loop acc =
      match parse_value p depth with
      | Error e -> Error e
      | Ok v ->
          skip_ws p;
          if p.pos < p.len && p.src.[p.pos] = ',' then (p.pos <- p.pos + 1; loop (v :: acc))
          else if p.pos < p.len && p.src.[p.pos] = ']' then (p.pos <- p.pos + 1; Ok (Arr (List.rev (v :: acc))))
          else Error "Expected ',' or ']' in array"
    in
    loop []

and parse_object p depth =
  p.pos <- p.pos + 1;
  skip_ws p;
  if p.pos < p.len && p.src.[p.pos] = '}' then (p.pos <- p.pos + 1; Ok (Obj []))
  else
    let rec loop acc =
      skip_ws p;
      match parse_string p with
      | Error e -> Error e
      | Ok key ->
          skip_ws p;
          if p.pos >= p.len || p.src.[p.pos] <> ':' then Error "Expected ':' after object key"
          else (
            p.pos <- p.pos + 1;
            match parse_value p depth with
            | Error e -> Error e
            | Ok v ->
                skip_ws p;
                if p.pos < p.len && p.src.[p.pos] = ',' then (p.pos <- p.pos + 1; loop ((key, v) :: acc))
                else if p.pos < p.len && p.src.[p.pos] = '}' then (p.pos <- p.pos + 1; Ok (Obj (List.rev ((key, v) :: acc))))
                else Error "Expected ',' or '}' in object")
    in
    loop []

let parse ?(max_d = max_depth) s =
  let _ = max_d in
  let p = { src = s; len = String.length s; pos = 0 } in
  match parse_value p 0 with
  | Error e -> Error e
  | Ok v ->
      skip_ws p;
      if p.pos <> p.len then Error "Trailing garbage after JSON value" else Ok v
