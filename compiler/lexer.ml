(** Tokens of OCaml, asked for one at a time from any position: markup in between is read by the parser itself. *)

open Ast

type tok =
  | Lid of string
  | Uid of string
  | Num of const
  | Text of string
  | Chr of char
  | Kw of string
  | Sym of string            (* punctuation and operators *)
  | Label of string * bool   (* ~x or ~x: *)
  | Qlabel of string * bool  (* ?x or ?x: *)
  | Tag of string            (* `A *)
  | Tyvar of string
  | Eof

let keywords =
  [ "and"; "as"; "assert"; "begin"; "class"; "constraint"; "do"; "done"; "downto"; "else"; "end"; "exception"; "external";
    "false"; "for"; "fun"; "function"; "functor"; "if"; "in"; "include"; "inherit"; "initializer"; "lazy"; "let"; "match";
    "method"; "module"; "mutable"; "new"; "nonrec"; "object"; "of"; "open"; "private"; "rec"; "sig"; "struct"; "then";
    "to"; "true"; "try"; "type"; "val"; "virtual"; "when"; "while"; "with"; "mod"; "land"; "lor"; "lxor"; "lsl"; "lsr"; "asr" ]

let is_lower c = (c >= 'a' && c <= 'z') || c = '_'
let is_cap c = c >= 'A' && c <= 'Z'
let is_digit c = c >= '0' && c <= '9'
let is_id c = is_lower c || is_cap c || is_digit c || c = '\''
let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r'
let is_op c = String.contains "!$%&*+-./:<=>?@^|~#" c

let at src i s = i + String.length s <= String.length src && String.sub src i (String.length s) = s

let ident_end src i =
  let n = String.length src in
  let rec go i = if i < n && is_id src.[i] then go (i + 1) else i in
  go i

(** {id|...|id}: the end of its opening and the closing to look for *)
let quoted_start src i =
  if i < String.length src && src.[i] = '{' then
    let n = String.length src in
    let rec go j = if j < n && is_lower src.[j] then go (j + 1) else j in
    let j = go (i + 1) in
    if j < n && src.[j] = '|' then Some (j + 1, "|" ^ String.sub src (i + 1) (j - i - 1) ^ "}") else None
  else None

let find src from what =
  let n = String.length src and m = String.length what in
  let rec go i = if i + m > n then None else if at src i what then Some i else go (i + 1) in
  go from

(** A string from its opening quote: what it says and where it ends *)
let string src i =
  let n = String.length src in
  let b = Buffer.create 32 in
  let hex c = int_of_string ("0x" ^ String.make 1 c) in
  let rec go j =
    if j >= n then mistake i "This string has no end"
    else
      match src.[j] with
      | '"' -> j + 1
      | '\\' when j + 1 < n -> (
          match src.[j + 1] with
          | 'n' -> Buffer.add_char b '\n'; go (j + 2)
          | 't' -> Buffer.add_char b '\t'; go (j + 2)
          | 'r' -> Buffer.add_char b '\r'; go (j + 2)
          | 'b' -> Buffer.add_char b '\b'; go (j + 2)
          | ('\\' | '"' | '\'' | ' ') as c -> Buffer.add_char b c; go (j + 2)
          | 'x' when j + 3 < n -> (
              match Char.chr ((hex src.[j + 2] * 16) + hex src.[j + 3]) with
              | c -> Buffer.add_char b c; go (j + 4)
              | exception _ -> mistake j "Not a character: \\x takes two hexadecimal digits")
          | 'u' when at src (j + 2) "{" -> (
              match find src j "}" with
              | Some close -> (
                  match int_of_string_opt ("0x" ^ String.sub src (j + 3) (close - j - 3)) with
                  | Some u when Uchar.is_valid u -> Buffer.add_utf_8_uchar b (Uchar.of_int u); go (close + 1)
                  | _ -> mistake j "Not a Unicode character")
              | None -> mistake j "Not a Unicode character")
          | '0' .. '9' when j + 3 < n -> (
              match int_of_string_opt ("0u" ^ String.sub src (j + 1) 3) with
              | Some c when c < 256 -> Buffer.add_char b (Char.chr c); go (j + 4)
              | _ -> mistake j "Not a character: a backslash takes three digits")
          | '\n' ->
              let rec blanks k = if k < n && (src.[k] = ' ' || src.[k] = '\t') then blanks (k + 1) else k in
              go (blanks (j + 2))
          | c -> mistake j "\\%c isn't an escape OCaml knows" c)
      | c -> Buffer.add_char b c; go (j + 1)
  in
  let e = go (i + 1) in
  (Buffer.contents b, e)

(** The end of the comment that starts at i. Strings in it count, as OCaml has it. *)
let comment src i =
  let n = String.length src in
  let rec go j depth =
    if j >= n then mistake i "This comment has no end"
    else if at src j "(*" then go (j + 2) (depth + 1)
    else if at src j "*)" then if depth = 1 then j + 2 else go (j + 2) (depth - 1)
    else if src.[j] = '"' then go (snd (string src j)) depth
    else if at src j "'\"'" then go (j + 3) depth
    else go (j + 1) depth
  in
  go (i + 2) 1

(** The end of an attribute, [@inline] or [@@deprecated "..."], that starts at i *)
let attribute src i =
  let n = String.length src in
  let rec go j depth =
    if j >= n then mistake i "This annotation has no end"
    else
      match src.[j] with
      | '"' -> go (snd (string src j)) depth
      | '[' -> go (j + 1) (depth + 1)
      | ']' -> if depth = 1 then j + 1 else go (j + 1) (depth - 1)
      | _ -> go (j + 1) depth
  in
  go i 0

(** The annotations that are Lyn's *)
let lyn_names = [ "server"; "route"; "endpoint"; "job"; "schedule"; "admin"; "auth"; "permission"; "role"; "rate_limit"; "public" ]

(** Past white space, comments and (unless attrs is false) annotations *)
let rec skip ?(attrs = true) src i =
  if i >= String.length src then i
  else if is_space src.[i] then skip ~attrs src (i + 1)
  else if at src i "(*" && not (at src i "(*)") then skip ~attrs src (comment src i)
  else if attrs && at src i "[@" then skip ~attrs src (attribute src i)
  else i

(** One of Lyn's annotations between a and b, inside an expression: OCaml takes it there and does nothing with it, so a
    guard would look as if it were one *)
let refuse_annotation src a b =
  let rec go i =
    let i = skip ~attrs:false src i in
    if i < b && at src i "[@" then (
      let stop = attribute src i in
      let rec first k = if k < stop && (src.[k] = '@' || src.[k] = '[' || is_space src.[k]) then first (k + 1) else k in
      let from = first i in
      let rec last k = if k < stop && (is_id src.[k] || src.[k] = '.') then last (k + 1) else k in
      let n = String.sub src from (last from - from) in
      let n = if String.length n > 4 && String.sub n 0 4 = "lyn." then String.sub n 4 (String.length n - 4) else n in
      if List.mem n lyn_names then mistake i "[@%s] does nothing here: it belongs above the function, or right after its `let`" n;
      go stop)
  in
  go a

let number src i =
  let n = String.length src in
  let rec digits ok j = if j < n && (ok src.[j] || src.[j] = '_') then digits ok (j + 1) else j in
  let hexa c = is_digit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F') in
  if at src i "0x" || at src i "0X" then (let j = digits hexa (i + 2) in (Int (String.sub src i (j - i)), j))
  else if at src i "0b" || at src i "0B" || at src i "0o" || at src i "0O" then
    let j = digits is_digit (i + 2) in
    (Int (String.sub src i (j - i)), j)
  else
    let j = digits is_digit i in
    let fl, j = if j < n && src.[j] = '.' && not (at src j "..") then (true, digits is_digit (j + 1)) else (false, j) in
    let fl, j =
      if j < n && (src.[j] = 'e' || src.[j] = 'E') then
        let k = if j + 1 < n && (src.[j + 1] = '-' || src.[j + 1] = '+') then j + 2 else j + 1 in
        (true, digits is_digit k)
      else (fl, j)
    in
    (* 1L, 1l and 1n keep their letter: the browser has none of them, which lower.ml says *)
    let j = if j < n && (src.[j] = 'L' || src.[j] = 'l' || src.[j] = 'n') && not fl then j + 1 else j in
    ((if fl then Float (String.sub src i (j - i)) else Int (String.sub src i (j - i))), j)

(** The token at i (after skip) and where it ends *)
let token src i : tok * int =
  let n = String.length src in
  if i >= n then (Eof, i)
  else
    let c = src.[i] in
    if is_lower c then
      let j = ident_end src i in
      let w = String.sub src i (j - i) in
      ((if List.mem w keywords then Kw w else Lid w), j)
    else if is_cap c then (let j = ident_end src i in (Uid (String.sub src i (j - i)), j))
    else if is_digit c then (let k, j = number src i in (Num k, j))
    else if c = '"' then (let s, j = string src i in (Text s, j))
    else if c = '\'' then
      if i + 2 < n && src.[i + 1] <> '\\' && src.[i + 2] = '\'' then (Chr src.[i + 1], i + 3)
      else if i + 1 < n && src.[i + 1] = '\\' then
        match find src (i + 2) "'" with
        | Some q ->
            let q = if q = i + 2 then q + 1 else q in
            let s, _ = string ("\"" ^ String.sub src (i + 1) (q - i - 1) ^ "\"") 0 in
            if String.length s = 1 then (Chr s.[0], q + 1) else mistake i "Not a character"
        | None -> mistake i "Not a character"
      else (let j = ident_end src (i + 1) in (Tyvar (String.sub src (i + 1) (j - i - 1)), j))
    else if (c = '~' || c = '?') && i + 1 < n && is_lower src.[i + 1] then
      let j = ident_end src (i + 1) in
      let w = String.sub src (i + 1) (j - i - 1) in
      let colon = j < n && src.[j] = ':' && not (at src j ":=" || at src j "::") in
      let e = if colon then j + 1 else j in
      ((if c = '~' then Label (w, colon) else Qlabel (w, colon)), e)
    else if c = '`' then (let j = ident_end src (i + 1) in (Tag (String.sub src (i + 1) (j - i - 1)), j))
    else
      match quoted_start src i with
      | Some (from, closing) -> (
          match find src from closing with
          | Some q -> (Text (String.sub src from (q - from)), q + String.length closing)
          | None -> mistake i "This string has no end")
      | None ->
          let sym s = (Sym s, i + String.length s) in
          if at src i "[|" then sym "[|"
          else if at src i "|]" then sym "|]"
          else if at src i ";;" then sym ";;"
          else if at src i "[%" then mistake i "Extensions ([%%...]) can't be used here"
          else if String.contains "()[]{};,`" c then sym (String.make 1 c)
          else if c = ':' then sym (if at src i ":=" then ":=" else if at src i "::" then "::" else if at src i ":>" then ":>" else ":")
          else if is_op c then (
            let rec go j = if j < n && is_op src.[j] && not (at src j "|]") then go (j + 1) else j in
            let j = go i in
            let s = String.sub src i (j - i) in
            (* a tag right after an operator, as in `||<b>`, is no part of it *)
            let s =
              match String.length s with
              | l when l > 1 && s.[l - 1] = '<' && j < n && (is_lower src.[j] || is_cap src.[j]) && List.mem (String.sub s 0 (l - 1)) [ "||"; "&&"; "@"; "="; "|"; "->"; ":=" ] ->
                  String.sub s 0 (l - 1)
              | _ -> s
            in
            let j = i + String.length s in
            if String.length s > 1 && s.[0] = '.' && s <> ".." then sym "." else (Sym s, j))
          else mistake i "%C has no place here" c
