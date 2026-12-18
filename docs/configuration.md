# Settings

## lyn.json

```json
{
  "name": "shop",
  "version": "1.2.0",
  "title": "Tea shop",
  "lang": "en",
  "styles": ["/app.css"],
  "scripts": [],
  "icon": "/icon.svg",
  "login": "/login",
  "navigation": "spa",
  "public": "public",
  "head": "<meta name=\"theme-color\" content=\"#b45309\">",
  "host": "127.0.0.1",
  "port": 8000,
  "roles": { "admin": ["*"], "staff": ["orders.*", "teas.edit"] }
}
```

All but `name` may be left out. A name that isn't in this list is an error.

| | |
|---|---|
| `title` | the title of pages that don't set one |
| `styles`, `scripts` | addresses, for every page. Files stand in `public/` |
| `login` | where a guest goes who opens a page for who is signed in |
| `navigation` | `spa`: a link changes only the page. `full`: the browser loads it anew |
| `head` | HTML for the `<head>` of every page, as it is |
| `roles` | [Signing in and permissions](auth.md) |

## The environment

Set them where the program starts, or in a file `.env` beside `lyn.json`. The environment wins.

```bash
APP_KEY=...        # lyno key
DATABASE=data/app.db
```

| | without it | |
|---|---|---|
| `LYN_ENV` | `development` under `lyno serve`, `production` for the built program | or `test` |
| `APP_KEY` | needed in production | signs addresses of files and names of live channels |
| `DATABASE` | `data/app.db` | a file, or `:memory:` |
| `HOST`, `PORT` | `lyn.json` | where it listens |
| `HOSTS` | any name in production | the names of your site: `shop.example,www.shop.example` |
| `TRUSTED_PROXIES` | none | addresses of the proxies in front: `127.0.0.1` |
| `STORAGE` | `data/files` | the folder of [stored files](storage.md) |
| `MAIL_COMMAND` | mail is kept for Studio | the program that sends: `sendmail -t -i` |
| `MAIL_FROM` | `app@localhost.localdomain` | the sender |
| `QUEUE_WORKERS` | 1 | how many jobs run at the same time |
| `MAX_BODY` | 10485760 | bytes of one request |
| `MAX_CONNECTIONS` | 256 | connections at once |
| `REQUEST_SECONDS` | 20 | a request that takes longer to arrive is ended |

Your own settings are read in the same way:

```ocaml
(* settings.ml *)
let shop_email = Config.string ~default:"shop@example.com" "SHOP_EMAIL"
let most_packs = Config.int ~default:20 "MOST_PACKS"
let api_token () = Config.get "PARTNER_TOKEN"
```
