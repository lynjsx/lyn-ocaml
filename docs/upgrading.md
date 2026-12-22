# New versions

```bash
cd lyn-ocaml
git pull
make install PREFIX=$HOME/.local
```

Then, in your app:

```bash
lyno version
lyno check && lyno test
```

`lyno` compiles your app anew when Lyn or OCaml changed. Build and deploy it again: the program in `dist/` has its own copy of Lyn.

Before 1.0 a version may change how something is written. This page will say what and how.

## Next

Nothing has to change. Studio and the Admin Console are the pages every Lyn port shares, with all their tabs; Studio's
Schedules and Mail pages are gone (the tables `lyn_schedule` and `lyn_mail` are in its Database tab). The Admin Console
asks who is there when the app has accounts, and answers 403, not 404, to somebody who may use none of its panels.

lyn.json and the folders are the same in every port now (see [Project structure](project-structure.md)). An app
made before keeps working and says once what is new:

```text
lyno: lyn.json: "title" is now "name"
lyno: data/app.db: the database is now database/app.sqlite (or name it in lyn.json's "database")
```

To take the new layout: rename `"title"` to `"name"` in lyn.json, move `data/app.db` to `database/app.sqlite` and
`data/files` to `storage/`.

## 0.2.0

Nothing to change. Studio has a Components page: the component graph of your app, made by `lyno serve`
(a program not started by `lyno serve` has no graph). `lyno graph` writes the same as JSON.

## 0.1.1

Nothing to change. `live()` loses no event when a page is open in several tabs.

## 0.1.0

The first one.
