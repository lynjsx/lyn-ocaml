# Project structure and lyn.json

Every Lyn port (PHP, Go, Python, Ruby, OCaml and the rest) uses the same project layout and the same `lyn.json`
keys, so a Lyn app looks the same whatever language runs it. This page is the same in every port; only the
code-entry file and the module names change. Lyn OCaml needs no code-entry file: every `.ml`, `.lyno` and `.lml` file of the
app is a module named after its path (`ui/pages/index.lyno` is `Ui.Pages.Index`), and a module's `let () = ...` runs
when the app starts. So an OCaml app has no `app/` folder.

## The layout

`lyno new my-app` creates:

```
my-app/
├── lyn.json              the project's settings (below)
├── .env                  APP_KEY (random), DATABASE; never committed
├── .gitignore            .env, the cache, dist/, build/, databases, storage/
├── ui/
│   ├── pages/            pages: ui/pages/index.lyno is /, ui/pages/layout.lyno wraps them
│   └── components/       components the pages use
├── public/               static files (images, CSS, favicon), served as they are
├── database/
│   ├── app.sqlite        the default SQLite database (created on first use, gitignored)
│   └── migrations/       migrations, run in file-name order
└── tests/                optional: tests/*.ml, run by lyno test
```

Other folders under `ui/` are yours: `ui/api/` for JSON endpoints, `ui/billing/` for a team's feature. `.ml` files
beside `lyn.json` (`accounts.ml`, `db.ml`) are modules too. `public`, `database`, `storage`, `dist`, `tests` and
folders whose name starts with `.` or `_` aren't part of the program.

## File extensions

A source file ends in `.lyno` or in `.lml`: `card.lyno` and `card.lml` are the same kind of file. Use the one you
like, or both in one project; components, pages, layouts and hot reloading work across them. To switch, rename the
files: nothing in them changes, and addresses stay the same. (`.ml` is something else: a module without markup.)

`"extension"` in lyn.json says which one the generators write (Studio's UI kit, its CRUD generator, and components
installed from a file or a repository). `lyno new my-app --ext=lml` starts an app with it. A file is a module named
after its path, so having both `card.lyno` and `card.lml` in a folder is an error that names both files; the
generators replace or refuse the file that is there, whichever extension it has.

Every Lyn port has two extensions: its own `.lyn…` one, and `l` with the language's (`.lpy`, `.lrs`, `.lgo`).

## lyn.json

```json
{
  "name": "My app",
  "version": "0.1.0",
  "styles": ["/app.css"],
  "pages": "ui/pages",
  "components": "ui/components",
  "extension": "lyno",
  "public": "public",
  "cache": ".lyn-cache",
  "navigation": "spa",
  "database": "database/app.sqlite",
  "migrations": "database/migrations",
  "login": "/login",
  "roles": { "admin": ["*"], "member": [] },
  "port": 8080
}
```

Every key may be left out; the default is used then. `lyno new` writes them all so they are easy to find and
change. Paths are relative to the folder lyn.json is in (absolute paths work too).

| Key | Meaning | Default |
| --- | --- | --- |
| `name` | The app's name: the title of pages that set none, and the Admin Console's title (`<name> Admin`) | `app` (`Lyn Admin`) |
| `sources` | Accepted, for the other ports: Lyn OCaml reads every folder of the app | |
| `pages` | The pages folder: where Studio's generator puts pages | `ui/pages` |
| `components` | The components folder: where Studio's UI kit and the generator put components | `ui/components` |
| `extension` | What the generators name source files: `"lyno"` or `"lml"`, which [mean the same](#file-extensions) | `"lyno"` |
| `public` | Static files, served as they are (never dotfiles) | `public` |
| `cache` | Compiled files, Studio's data and the profiler's. Give it a folder of its own; a build deletes only what an earlier one made there | `.lyn-cache` |
| `navigation` | `"spa"`: links load the next page in the background and keep shared layouts alive; `"mpa"`: every link loads a whole page | `"spa"` |
| `bootstrap` | Accepted, for the other ports: in OCaml any module's `let () = ...` runs at the start | |
| `database` | The default SQLite database; `DATABASE` in `.env` wins. Opened on the first query | `database/app.sqlite` |
| `migrations` | The migrations folder: `lyno migrate`, Studio's Migrations tab, and the first query | `database/migrations` |
| `port` | The port `lyno serve` and the built program listen on unless `--port` or `PORT` is given | `8080` |

Lyn OCaml has more keys of its own (`styles`, `scripts`, `icon`, `login`, `roles`, `head`, `host`, `lang`):
see [Settings](configuration.md). `"ssr"` and `"full"` are accepted as other names for `"mpa"`.

## Folder names and case

The standard folders are lowercase: `ui/pages`, `ui/components`. A port may keep another case only where its
language has a hard rule that requires it. **Lyn OCaml has no such rule**: a file's module is its name with a capital
first letter (`ui/components/note_count.lyno` is `Ui.Components.Note_count`), and component names stay as they are
written (`let NoteCount ...`).

## Compatibility

Projects made before this layout keep working, and say at the start what is new:

- `"title"` is read as the app's name: `lyn.json: "title" is now "name"`.
- `"navigation": "full"` works: `lyn.json: "navigation": "full" is now "mpa"`.
- `data/app.db` is still the database when there is no `database/app.sqlite`:
  `data/app.db: the database is now database/app.sqlite (or name it in lyn.json's "database")`.
- `data/files`, where it is there when the app starts, is still where files are stored:
  `data/files: stored files are now in storage/. This app's stay in data/files until you move them there (or set STORAGE)`.
- Without a `"port"` in lyn.json the app listens on 8080. It was 8000:
  `lyn.json names no "port", so it is 8080 (it was 8000 before): write "port": 8000 to keep that`.
- Migrations in code (`Sql.migrate [ ... ]`) keep running; files in `database/migrations` run besides them.

`lyno new` only writes the standard layout.

## What `lyno new` writes

`lyn.json` with every key above, `.env` with a random `APP_KEY`, `.gitignore`, `public/app.css`, migrations for the accounts and the
notes, `ui/account.lyno` (signing up, in and out), the pages `index`, `login`, `register`, `dashboard`, `layout` and `not_found`, the
components `notes` and `note_count`, and tests of all of it. `--saas`, `--minimal` and `--api` make [other kinds of app](cli.md#lyno-new). The app's name comes from its folder: `lyno new my-shop`
names it "My Shop" in `lyn.json`.

## Upgrading an existing project

Set the port if a proxy or a bookmark has 8000 (`"port": 8000`), and see [Upgrading](upgrading.md) for the few names and
folders that changed. To use the standard layout:

1. In lyn.json, rename `"title"` to `"name"` (and drop the old `"name"`), and add the keys you want: `pages`,
   `components`, `cache`, `database`, `migrations`, `port`.
2. Move `data/app.db` to `database/app.sqlite` and `data/files` to `storage/` (or keep them and name them in lyn.json's
   `"database"` and `STORAGE`).
3. `"navigation": "full"` may become `"mpa"`; both work.
