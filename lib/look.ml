(** The pages of Admin and Studio: HTML from the server, every text escaped, and no script, but for the files that
    a page names in scripts (Studio's component graph), which come from this server *)

let e = Html.escape
let css = "*{box-sizing:border-box}body{margin:0;font:15px/1.5 system-ui,sans-serif;color:#1c1917;background:#fafaf9}header{display:flex;gap:1rem;align-items:center;padding:.8rem 1.2rem;background:#1c1917;color:#fff}header a{color:#fde68a}header b{margin-right:auto}main{display:grid;grid-template-columns:14rem 1fr;min-height:90vh}nav{padding:1rem;border-right:1px solid #e7e5e4;background:#fff}nav h2{font-size:.75rem;text-transform:uppercase;color:#78716c;margin:1rem 0 .3rem}nav a{display:block;padding:.25rem .5rem;border-radius:6px;color:inherit;text-decoration:none}nav a[aria-current]{background:#fef3c7}section{padding:1.2rem 1.6rem;min-width:0;overflow:auto}h1{font-size:1.3rem;margin:.2rem 0 1rem}table{border-collapse:collapse;width:100%;background:#fff}th,td{text-align:left;padding:.4rem .7rem;border-bottom:1px solid #e7e5e4;vertical-align:top}th{font-size:.8rem;color:#78716c}dl{display:flex;flex-wrap:wrap;gap:1rem;margin:0}dl div{background:#fff;border:1px solid #e7e5e4;border-radius:10px;padding:.8rem 1.2rem}dt{color:#78716c;font-size:.85rem}dd{margin:0;font-size:1.5rem;font-weight:600}pre{background:#fff;border:1px solid #e7e5e4;border-radius:8px;padding:1rem;white-space:pre-wrap}form{display:flex;flex-wrap:wrap;gap:.6rem;align-items:end;margin:0 0 1rem}label{display:grid;gap:.2rem;font-size:.85rem}input{font:inherit;padding:.35rem .5rem;border:1px solid #d6d3d1;border-radius:6px}button{font:inherit;padding:.4rem .9rem;border:0;border-radius:6px;background:#b45309;color:#fff;cursor:pointer}.note{padding:.6rem 1rem;border-radius:8px;background:#dcfce7}.bad{background:#fee2e2}.bar{background:#f59e0b;height:.8rem;border-radius:4px;min-width:2px}@media(max-width:700px){main{grid-template-columns:1fr}}"

let page ~name ~menu ~here ?(status = 200) ?(scripts = []) title body =
  let b = Buffer.create 4096 in
  Printf.bprintf b "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width, initial-scale=1\"><title>%s</title><style>%s</style></head><body><header><b>%s</b><a href=\"/\">The site</a></header><main><nav>" (e (title ^ " - " ^ name)) css (e name);
  List.iter
    (fun (group, l) ->
      Printf.bprintf b "<h2>%s</h2>" (e group);
      List.iter (fun (text, url) -> Printf.bprintf b "<a href=\"%s\"%s>%s</a>" (e url) (if url = here then " aria-current=\"page\"" else "") (e text)) l)
    menu;
  Printf.bprintf b "</nav><section><h1>%s</h1>%s</section></main>%s</body></html>" (e title) body (String.concat "" (List.map (fun s -> Printf.sprintf "<script src=\"%s\"></script>" (e s)) scripts));
  let code = if scripts = [] then "" else "script-src 'self'; connect-src 'self'; " in
  Http.Response.html ~status (Buffer.contents b)
  |> Http.Response.with_header "Content-Security-Policy" ("default-src 'none'; " ^ code ^ "style-src 'unsafe-inline'; img-src 'self'; form-action 'self'; frame-ancestors 'none'; base-uri 'none'")
  |> Http.Response.with_header "X-Frame-Options" "DENY"
  |> Http.Response.with_header "Cache-Control" "no-store"

let table columns rows =
  if rows = [] then "<p>Nothing here yet.</p>"
  else
    "<table><thead><tr>" ^ String.concat "" (List.map (fun c -> "<th>" ^ e c ^ "</th>") columns) ^ "</tr></thead><tbody>"
    ^ String.concat "" (List.map (fun r -> "<tr>" ^ String.concat "" (List.map (fun c -> "<td>" ^ e c ^ "</td>") r) ^ "</tr>") rows)
    ^ "</tbody></table>"
