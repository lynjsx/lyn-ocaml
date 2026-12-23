# Settings

## lyn.json

```json
{
  "name": "Tea shop",
  "version": "1.2.0",
  "lang": "en",
  "styles": ["/app.css"],
  "scripts": [],
  "icon": "/icon.svg",
  "login": "/login",
  "pages": "ui/pages",
  "components": "ui/components",
  "extension": "lyno",
  "public": "public",
  "cache": ".lyn-cache",
  "navigation": "spa",
  "database": "database/app.sqlite",
  "migrations": "database/migrations",
  "head": "<meta name=\"theme-color\" content=\"#b45309\">",
  "host": "127.0.0.1",
  "port": 8080,
  "roles": { "admin": ["*"], "staff": ["orders.*", "teas.edit"] }
}
```

Every key may be left out. A name that isn't in this list is an error. The keys every Lyn port shares (`name`,
`sources`, `pages`, `components`, `extension`, `public`, `cache`, `navigation`, `bootstrap`, `database`, `migrations`, `port`) are
explained in [Project structure](project-structure.md); `"sources"` and `"bootstrap"` are accepted for them and need
nothing in OCaml.

| | |
|---|---|
| `name` | the title of pages that don't set one, and the Admin Console's (`"title"` of earlier versions is read as it) |
| `styles`, `scripts` | addresses, for every page. Files stand in `public/` |
| `login` | where a guest goes who opens a page for who is signed in |
| `navigation` | `spa`: a link changes only the page. `mpa`: the browser loads it anew |
| `head` | HTML for the `<head>` of every page, as it is |
| `roles` | [Signing in and permissions](auth.md) |

## The environment

Set them where the program starts, or in a file `.env` beside `lyn.json`. The environment wins.

```bash
APP_KEY=...        # lyno key
DATABASE=database/app.sqlite
SHOP_NAME="Tea # Co"
```

- A `#` behind white space begins a comment. In quotes, single or double, everything is the value as it stands.
- The file is a text in UTF-8, with or without a byte order mark, with the line ends of any system.
- A file that is there and can't be read, that is UTF-16, or that has a quote without its end stops the start and names the line:
  `LYN_ENV=production` may be in it.

| | without it | |
|---|---|---|
| `LYN_ENV` | `development` under `lyno serve`, `production` for the built program | `production` (`prod`), `development` (`dev`, `local`) or `test` (`testing`). Any other name counts as production, and the log says so |
| `APP_KEY` | needed in production | signs addresses of files and names of live channels |
| `DATABASE` | lyn.json's `database` | a file, or `:memory:`. `sqlite:database/app.sqlite` and `file:database/app.sqlite` are the same file; an address of another database is refused |
| `HOST`, `PORT` | `lyn.json` | where it listens |
| `HOSTS` | any name in production | the names of your site: `shop.example,www.shop.example` |
| `TRUSTED_PROXIES` | none | addresses of the proxies in front: `127.0.0.1` |
| `STORAGE` | `storage` | the folder of [stored files](storage.md) |
| `MAIL_COMMAND` | mail is kept for Studio | the program that sends: `sendmail -t -i` |
| `MAIL_FROM` | `app@localhost.localdomain` | the sender |
| `QUEUE_WORKERS` | 1 | how many jobs run at the same time |
| `MAX_BODY` | 10485760 | bytes of one request |
| `MAX_CONNECTIONS` | 256 | connections at once |
| `REQUEST_SECONDS` | 20 | a request that takes longer to arrive is ended |
| `LYN_ADMIN_PASSWORD`, `LYN_ADMIN_PASSWORD_HASH`, `LYN_ADMIN_USER`, `LYN_ADMIN_EMAIL` | none | an account of the [Admin Console](admin.md#who-gets-in) itself |
| `LYN_ADMIN_HOSTS`, `LYN_STUDIO_HOSTS` | localhost and addresses | other host names the console or Studio answer to |
| `LYN_SERVICE_NAME`, `LYN_SERVICE_SECRET` | `app`; none | this app's name among [services](studio.md#services), and what their calls are signed with |
| `LYN_GITHUB_BASE` | GitHub | for tests, in development only: an `http://127.0.0.1:...` server that stands in for GitHub in Studio's UI tab (`/api/...` for api.github.com, `/raw/...` for raw.githubusercontent.com) |

`lyno` itself reads `LYN_LINK`: more arguments for `ocamlopt` when it puts a program together, before `lyn.cmxa`. `make coverage` links bisect_ppx's runtime into the apps the tests build this way.

Your own settings are read in the same way:

```ocaml
(* settings.ml *)
let shop_email = Config.string ~default:"shop@example.com" "SHOP_EMAIL"
let most_packs = Config.int ~default:20 "MOST_PACKS"
let api_token () = Config.get "PARTNER_TOKEN"
```
