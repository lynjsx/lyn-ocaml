(* What the server writes for value={...} of a <textarea> and a <select> (lib/ui.ml): the page looks right before any
   script runs, and the browser's code finds what it would have made *)

open Lyn
open Ui

let html n = to_html n
let area v = html (el "textarea" [ ("value", v) ] [ text "child" ])

let () = Test.case "the text of a textarea" (fun () ->
  (* the parser leaves out the first line break after <textarea>, so there is always one *)
  List.iter
    (fun (v, want) -> Test.check (want ^ " is " ^ area v) (area v = "<textarea>\n" ^ want ^ "</textarea>"))
    [ (Nothing, ""); (Bool false, ""); (Bool true, "1"); (Str "", ""); (a_int 0, "0"); (a_float 1.5, "1.5"); (Str "a\n", "a\n"); (Str "\na", "\na"); (Str "\r\n<", "\r\n&lt;"); (Str "\ra", "\ra"); (a_option a_string (Some "\nb"), "\nb") ];
  Test.same (html (el "textarea" [ ("name", Str "x") ] [ text "\nchild" ])) "<textarea name=\"x\">\n\nchild</textarea>";
  Test.same (html (el "pre" [] [ text "\nx" ])) "<pre>\n\nx</pre>")

let option ?(more = []) v s = el "option" ((match v with Some v -> [ ("value", Str v) ] | None -> []) @ more) [ text s ]
let select v l = html (el "select" [ ("value", v) ] l)
let chosen v l = (* the texts of the options that are marked *)
  let page = select v l in
  let find part i = match Http.find page part i with Some i -> i | None -> String.length page in
  let rec go i =
    match Http.find page "<option" i with
    | None -> []
    | Some i ->
        let e = find ">" i in
        let tag = String.sub page i (e - i) and shown = String.sub page (e + 1) (find "<" (e + 1) - e - 1) in
        if Http.find tag " selected" 0 <> None then shown :: go e else go e
  in
  go 0

let () = Test.case "the option of a select" (fun () ->
  let l = [ option (Some "a") "A"; option (Some "b") "B"; option None " c "; option (Some "b") "again" ] in
  Test.same (select (Str "b") [ option (Some "a") "A"; option (Some "b") "B" ]) "<select><option value=\"a\">A</option><option value=\"b\" selected=\"\">B</option></select>";
  Test.same (chosen (Str "b") l) [ "B" ];
  Test.same (chosen (Str "c") l) [ " c " ];
  Test.same (chosen (Str "nope") l) [];
  Test.same (chosen Nothing (l @ [ option (Some "") "none" ])) [ "none" ];
  Test.same (chosen (Bool true) (l @ [ option (Some "1") "one" ])) [ "one" ];
  (* one that is marked in the source isn't another choice *)
  Test.same (chosen (Str "a") (option ~more:[ ("selected", Bool true) ] (Some "z") "Z" :: l)) [ "A" ];
  Test.same (chosen (Str "g") [ el "optgroup" [ ("label", Str "G") ] [ frag [ Marked ("0", option (Some "g") "in a group") ] ] ]) [ "in a group" ];
  Test.same (chosen (Str "q") [ Plain (component "O", option (Some "q") "of a component"); Island (component "P", option (Some "q") "of another") ]) [ "of a component" ];
  Test.same (chosen (Str "xy") [ el "option" [] [ frag [ text "x"; Marked ("1", text "y") ] ] ]) [ "x" ];
  Test.same (chosen (Str "xz") [ text "\n"; el "option" [] [ el "b" [] [ text "x" ]; text "z" ]; option (Some "xz") "again" ]) [ "" ];
  Test.same (chosen (Str "") [ option (Some "a") "A"; el "option" [ ("value", Bool true) ] [ text "any" ] ]) [ "any" ];
  (* without value={...} nothing is changed *)
  Test.same (html (el "select" [] [ option ~more:[ ("selected", Bool true) ] (Some "z") "Z" ])) "<select><option value=\"z\" selected=\"\">Z</option></select>")
