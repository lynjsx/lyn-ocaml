# Storing files

Files that visitors send or your app makes are kept in `data/files`, not in `public/`.

```ocaml
(* ui/pages/photos.lyno *)
let () = Sql.migrate [ ("photos_001", "CREATE TABLE photos (id INTEGER PRIMARY KEY, key TEXT NOT NULL, name TEXT NOT NULL)") ]

[@endpoint "POST", "/photos/upload"] [@auth] [@rate_limit 20, 60]
let upload () =
  match Request.file "file" with
  | None -> refuse "Choose a file"
  | Some f ->
      if not (List.mem f.kind [ "image/png"; "image/jpeg" ]) then refuse "Only PNG and JPEG";
      if String.length f.bytes > 2_000_000 then refuse "At most 2 MB";
      ignore (Sql.insert "INSERT INTO photos (key, name) VALUES (?, ?)" [ `Text (Storage.save ~folder:"photos" f); `Text f.name ]);
      Live.send "photos";
      Response.text f.name

[@server] [@auth]
let photos () = Sql.all "SELECT key, name FROM photos ORDER BY id" [] (fun r -> (Sql.text r "name", Storage.url ~minutes:5 (Sql.text r "key")))

[@route "GET", "/photos"] [@auth]
let PhotosPage () =
  let all = live "photos" (photos ()) in
  let said = state "" in
  let send e =
    try List.iter (fun f -> said := "Sent " ^ Browser.upload "/photos/upload" f) (Event.files e) with Refused why -> said := why
  in
  <section>
    <input type="file" accept="image/*" onChange={send} />
    <p>{said}</p>
    <ul>{List.map (fun (name, url) -> <li key={name}><a href={url} data-reload>{name}</a></li>) !all}</ul>
  </section>
```

- `f.kind` was read from the first bytes of the file, not from what the browser said.
- `Browser.upload address file` sends one file as the field `file` and gives the answer's text. An endpoint that refuses
  raises `Refused`.
- `MAX_BODY` is the most that a request may have: 10 MB if you don't set it.

## Keys

```ocaml
(* shop/papers.ml *)
let save_terms text = Storage.put "papers/terms.txt" text
let terms () = Option.value ~default:"No terms yet" (Storage.get "papers/terms.txt")
let drop_terms () = Storage.delete "papers/terms.txt"
```

A key has letters, digits and `- _ . /`. `Storage.save` makes one that nobody can guess.

`Storage.url ~minutes:5 key` is an address that works for five minutes, for whoever has it. Pictures are shown; everything
else is downloaded. To check who asks, write an [endpoint](endpoints.md) with a guard and `Response.download`.

There is no S3: `STORAGE` is a folder. Put it into your backup together with the database.
