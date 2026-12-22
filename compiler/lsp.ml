(** `lyno lsp`: tells an editor the mistakes of `lyno check`, for the files as they are in the editor. It speaks the
    Language Server Protocol on its standard input and output. *)

open Lyn

let send (j : Json.t) =
  let s = Json.to_string (match j with Obj l -> Obj (("jsonrpc", Json.Str "2.0") :: l) | j -> j) in
  Printf.printf "Content-Length: %d\r\n\r\n%s%!" (String.length s) s

(** The next message, or None at the end. A line of the head ends in \r\n. *)
let receive ic =
  let rec head n = match String.trim (input_line ic) with
    | "" -> n
    | l -> (
        match String.index_opt l ':' with
        | Some i when String.lowercase_ascii (String.sub l 0 i) = "content-length" -> head (int_of_string_opt (String.trim (String.sub l (i + 1) (String.length l - i - 1))))
        | _ -> head n)
  in
  match head None with
  | Some n when n >= 0 && n <= 50_000_000 -> Result.to_option (Json.parse (really_input_string ic n))
  | _ -> None
  | exception End_of_file -> None

let path_of uri = if String.starts_with ~prefix:"file://" uri then Some (Http.url_decode ~plus:false (String.sub uri 7 (String.length uri - 7))) else None
let uri_of path = "file://" ^ String.concat "/" (List.map Http.url_encode (String.split_on_char '/' path))

let rec app dir = if Sys.file_exists (Filename.concat dir "lyn.json") then Some dir else let up = Filename.dirname dir in if up = dir then None else app up

let at path j = List.fold_left (fun j k -> Option.bind j (fun j -> Json.get j k)) (Some j) path
let text path j = Option.value ~default:"" (Option.bind (at path j) Json.as_string)

let main () =
  let buffers : (string, string * string) Hashtbl.t = Hashtbl.create 8 in (* path: address, text *)
  let told : (string, string list) Hashtbl.t = Hashtbl.create 8 in (* an app: the addresses that have mistakes *)
  let waiting = ref [] in
  let check root =
    let inside p = String.starts_with ~prefix:(root ^ "/") p in
    let rel p = String.sub p (String.length root + 1) (String.length p - String.length root - 1) in
    let open_ = Hashtbl.fold (fun p (uri, s) l -> if inside p then (rel p, uri, s) :: l else l) buffers [] in
    let problems =
      match Build.make ~link:false ~cache:(Filename.concat (Project.cache_dir root) "editor") ~buffers:(List.map (fun (p, _, s) -> (p, s)) open_) root with
      | m -> m.project.problems
      | exception (Build.No_tools m | Failure m) -> [ { Project.file = "lyn.json"; line = 1; what = m } ]
      | exception Sys_error _ -> []
    in
    let address file = match List.find_opt (fun (p, _, _) -> p = file) open_ with Some (_, uri, _) -> uri | None -> uri_of (Filename.concat root file) in
    let now = List.sort_uniq compare (List.map (fun (p : Project.problem) -> address p.file) problems) in
    let before = Option.value ~default:[] (Hashtbl.find_opt told root) in
    Hashtbl.replace told root now;
    List.iter
      (fun uri ->
        let one (p : Project.problem) =
          if address p.file <> uri then None
          else
            let place n c = Json.Obj [ ("line", Json.int n); ("character", Json.int c) ] in
            Some (Json.Obj [ ("range", Obj [ ("start", place (p.line - 1) 0); ("end", place (p.line - 1) 1000) ]); ("severity", Json.int 1); ("source", Str "lyno"); ("message", Str p.what) ])
        in
        send (Obj [ ("method", Str "textDocument/publishDiagnostics"); ("params", Obj [ ("uri", Str uri); ("diagnostics", Arr (List.filter_map one problems)) ]) ]))
      (List.sort_uniq compare (now @ before))
  in
  let changed path = match app (Filename.dirname path) with Some root when not (List.mem root !waiting) -> waiting := root :: !waiting | _ -> () in
  let keep uri s = match path_of uri with Some p -> Hashtbl.replace buffers p (uri, s); changed p | None -> () in
  let handle m =
    let answer r = match Json.get m "id" with Some id -> send (Obj [ ("id", id); ("result", r) ]) | None -> () in
    let uri = text [ "params"; "textDocument"; "uri" ] m in
    match text [ "method" ] m with
    | "initialize" -> answer (Obj [ ("capabilities", Obj [ ("textDocumentSync", Obj [ ("openClose", Bool true); ("change", Json.int 1); ("save", Bool true) ]) ]); ("serverInfo", Obj [ ("name", Str "lyno") ]) ])
    | "shutdown" -> answer Null
    | "exit" -> exit 0
    | "textDocument/didOpen" -> keep uri (text [ "params"; "textDocument"; "text" ] m)
    | "textDocument/didChange" -> (match at [ "params"; "contentChanges" ] m with Some (Arr (_ :: _ as l)) -> keep uri (text [ "text" ] (List.nth l (List.length l - 1))) | _ -> ())
    | "textDocument/didSave" -> Option.iter changed (path_of uri)
    | "textDocument/didClose" -> Option.iter (fun p -> Hashtbl.remove buffers p; changed p) (path_of uri)
    | _ -> if Json.get m "id" <> None && Json.get m "method" <> None then send (Obj [ ("id", Option.get (Json.get m "id")); ("error", Obj [ ("code", Json.int (-32601)); ("message", Str "lyno lsp doesn't do this") ]) ])
  in
  (* Reads in a thread of its own: while somebody types, only the last text is checked *)
  let lock = Mutex.create () and inbox = Stdlib.Queue.create () and ended = ref false in
  let locked f = Mutex.lock lock; Fun.protect ~finally:(fun () -> Mutex.unlock lock) f in
  let ic = Stdlib.stdin in
  set_binary_mode_in ic true;
  ignore (Thread.create (fun () ->
      let rec go () = match receive ic with Some m -> locked (fun () -> Stdlib.Queue.add m inbox); go () | None -> locked (fun () -> ended := true) in
      (try go () with _ -> locked (fun () -> ended := true))) ());
  let rec loop quiet =
    match locked (fun () -> Stdlib.Queue.take_opt inbox) with
    | Some m -> handle m; loop 0
    | None ->
        if !waiting <> [] && quiet >= 8 then (let l = !waiting in waiting := []; List.iter check l; loop 0)
        else if !ended && !waiting = [] then ()
        else (Thread.delay 0.025; loop (quiet + 1))
  in
  loop 0
