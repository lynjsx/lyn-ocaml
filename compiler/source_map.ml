(** Where browser code came from, so that DevTools and VS Code show the .lyno file and stop on its lines.

    The compiler marks each statement of a handler with its place (mark), and where the handler's code ends (stop).
    strip takes the marks out: that is the code of every program. debug makes of the same code the script that
    `lyno serve` sends: each mark starts a line, so no line holds both a handler's statement and code that runs while
    the page loads, and a source map says where the lines came from.

    A mark is the character 1, the line and the file (nothing where a handler ends), and the character 2. Texts in
    browser code have neither: Lower.js_string writes them as \u0001. *)

let sprintf = Printf.sprintf

let mark line path = sprintf "\001%d %s\002" line path
let stop = "\001\002"

(** The code before the first mark, and what follows each mark *)
let pieces js : string * ((int * string) option * string) list =
  match String.split_on_char '\001' js with
  | [] -> ("", [])
  | first :: rest ->
      ( first,
        List.map
          (fun s ->
            let i = String.index s '\002' in
            let code = String.sub s (i + 1) (String.length s - i - 1) in
            match String.index_opt (String.sub s 0 i) ' ' with
            | Some k -> (Some (int_of_string (String.sub s 0 k), String.sub s (k + 1) (i - k - 1)), code)
            | None -> (None, code))
          rest )

let strip js = let first, rest = pieces js in String.concat "" (first :: List.map snd rest)

let digits = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let vlq n =
  let b = Buffer.create 4 in
  let rec go v = if v > 31 then (Buffer.add_char b digits.[(v land 31) lor 32]; go (v lsr 5)) else Buffer.add_char b digits.[v] in
  go (if n < 0 then (-n * 2) + 1 else n * 2);
  Buffer.contents b

let base64 s =
  let n = String.length s in
  let byte i = if i < n then Char.code s.[i] else 0 in
  String.init ((n + 2) / 3 * 4) (fun k ->
      let i = k / 4 * 3 in
      let v = (byte i lsl 16) lor (byte (i + 1) lsl 8) lor byte (i + 2) in
      if i + (k mod 4) > n then '=' else digits.[(v lsr (18 - (6 * (k mod 4)))) land 63])

let file_url path = "file://" ^ String.concat "/" (List.map Lyn.Http.url_encode (String.split_on_char '/' path))

(** text with only the lines of the handlers: what only the server does stays off the page, also where a development
    server is open to others by mistake *)
let only_handlers text places =
  let keep = Hashtbl.create 16 in
  let close = function Some (a, b) -> for n = a to b do Hashtbl.replace keep n () done | None -> () in
  close
    (List.fold_left
       (fun range place ->
         match (place, range) with
         | None, _ -> close range; None
         | Some n, Some (a, b) -> Some (min a n, max b n)
         | Some n, None -> Some (n, n))
       None places);
  String.concat "\n" (List.mapi (fun i l -> if Hashtbl.mem keep (i + 1) then l else "") (String.split_on_char '\n' text))

(** The script of one component or function while developing, or None when it has nothing to stop at. wrap puts around
    the code what the page has there; file gives the address and the text of a file. *)
let debug ~name ~wrap ~(file : string -> string * string) js : string option =
  match pieces (wrap js) with
  | _, [] -> None
  | first, rest ->
      let path = match List.find_map fst rest with Some (_, p) -> p | None -> "" in
      let address, text = file path in
      let lines = Buffer.create 256 in
      let newlines s = String.iter (fun c -> if c = '\n' then Buffer.add_char lines ';') s in
      newlines first;
      let last = ref 1 in
      List.iter
        (fun (place, code) ->
          Buffer.add_char lines ';';
          (match place with Some (n, _) -> Buffer.add_string lines ("AA" ^ vlq (n - !last) ^ "A"); last := n | None -> Buffer.add_char lines 'A');
          newlines code)
        rest;
      (* i:X is the component X in a page; X is its form inside markup that changes, or a function *)
      let url = match name with
        | _ when String.starts_with ~prefix:"i:" name -> sprintf "lyn:///%s.page.js" (String.sub name 2 (String.length name - 2))
        | _ -> sprintf "lyn:///%s.js" name in
      let map =
        Lyn.Json.(Obj [ ("version", int 3); ("file", Str url); ("sources", Arr [ Str address ]);
          ("sourcesContent", Arr [ Str (only_handlers text (List.map (fun (p, _) -> Option.map fst p) rest)) ]); ("names", Arr []); ("mappings", Str (Buffer.contents lines)) ])
      in
      Some
        (sprintf "%s\n//# sourceURL=%s\n//# sourceMappingURL=data:application/json;charset=utf-8;base64,%s\n" (String.concat "\n" (first :: List.map snd rest)) url
           (base64 (Lyn.Json.to_string map)))
