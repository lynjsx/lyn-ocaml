# Commands

```bash
lyno new my-app              # makes an app
lyno serve                   # runs it, and again after each change (also: lyno dev)
lyno check                   # says what is wrong, with file and line
lyno test                    # runs tests/*.ml
lyno build                   # makes dist/app and dist/public
lyno clear                   # deletes .lyn-cache, where what was compiled is
lyno graph                   # the components, their props and contexts, as JSON

lyno migrate                 # runs database/migrations/*.sql not run yet
lyno migrate:rollback        # undoes the last ones it ran together (also: migrate --rollback)
lyno migrate:status          # which have run

lyno make:page shop/price-list
lyno make:component PriceTag
lyno make:migration create_teas
lyno make:crud Product name:string price:float
lyno ui:list                 # the components of the UI kit
lyno ui:add Pagination       # copies one into ui/components; --all copies each that isn't there

lyno schedule:list           # the functions with [@schedule]
lyno schedule:run            # runs those that are due in this minute
lyno queue:work              # does the jobs of the queue; --once: those that are due, then it ends
lyno queue:failed            # the jobs that failed for good

lyno key                     # makes an APP_KEY
lyno lsp                     # for an editor
lyno version
lyno help
```

They work on the app of the folder you are in, or of the nearest one above it that has a `lyn.json`; the folder of another app may
follow: `lyno serve examples/site`. In a folder without an app they say so, and make nothing. An unknown command or option is an error.
A source file ends in `.lyno` or `.lml`, which [mean the same](project-structure.md#file-extensions).

## lyno new

| | |
|---|---|
| `lyno new my-app` | signing up, in and out, a dashboard, notes on the first page |
| `--saas` | signing up, in and out, projects that belong to one account, settings with name and password |
| `--minimal` | one page |
| `--api` | endpoints only, no pages |
| `--ext=lml` | names the source files `.lml` |

`--preset=saas` is the same as `--saas`. The folder may be there when it is empty, or has only `.git`, `README.md` and `LICENSE`. No account
is made in advance: the first one is made at `/register`. `.env` gets a random `APP_KEY`, and only you may read it.

## lyno serve

```bash
lyno serve --port 3000 --host 127.0.0.1
```

`--host 0.0.0.0` lets other computers in your network in. A name other than `localhost` has to be in `HOSTS` then:

```bash
HOSTS=192.168.1.20 lyno serve --host 0.0.0.0
```

[Studio](studio.md#tunnels-and-proxies), hot reloading and what is wrong in the app are only for a browser on your own
computer. There, a page that fails or doesn't compile says why, with the file and line, and hides passwords and keys. On
another one you load the page again after a change, and read only that something went wrong. The terminal has it all.

## lyno check

```text
ui/pages/index.lyno:12: Unbound value nme. Hint: Did you mean name?
ui/pages/index.lyno:20: There is no component <Crad>. Did you mean Card?
```

It ends with 1 when something is wrong, so it stops a script. The types are checked by the OCaml compiler itself.
[Messages of the compiler](mistakes.md) explains some of them.

## lyno graph

What Studio's [component graph](studio.md#components-the-component-graph) draws, as JSON: every component with its
props, what it renders, the layouts around the pages, and who reads or writes each context.

## lyno migrate

Runs the [migration files](database.md#migration-files) of `database/migrations` that haven't run on the database yet
(lyn.json's `database`, or `DATABASE` of `.env`). `lyno migrate:rollback` undoes the last ones it ran together. The
app runs them too, when the database opens. `lyno migrate:status` only looks.

`lyno make:migration create_teas` makes an empty one, `2026_12_24_093000_create_teas.sql`: the time is in UTC, and always later than the
newest file, so the order of the names is the order in which they were made.

## lyno make:page

`lyno make:page teas/[id]` makes `ui/pages/teas/by_id.lyno` with the address `/teas/:id`. A file is a module of OCaml, so `price-list` is
`price_list.lyno`; its address keeps the `-`.

## lyno make:crud

```bash
lyno make:crud Product name:string price:float     # or --fields=name:string,price:float
```

makes a migration for the table `products` and `ui/pages/products.lyno`: a table with search, sorting and pages, a form, and delete. Types:
`string`, `text`, `int`, `float`, `bool`, `date`, `email`. For a table that is there it takes the columns, so it needs no fields.

- **Who may open it:** who is signed in. `--public` opens the page and its functions to everybody. The page of the accounts (`users`) is
  for the role `admin`. The command prints it, and how you get in.
- `--virtual`: a list that puts only the rows in view into the page. `--force` replaces the page that is there; its table stays as it is.

## lyno schedule:run, lyno queue:work

The app does its [schedules and jobs](queue-and-schedule.md) itself. These are for trying one, or for a computer of their own: `lyno` builds the
app and has its program do the work, in development unless `LYN_ENV` says otherwise.

## lyno build

`dist/app` is one program with the server, the app and the browser's code in it; `dist/public` and
`dist/database/migrations` go beside it.
See [Running it for visitors](deploying.md).

## Where things are kept

`.lyn-cache/` in the app (lyn.json's `cache`) has what was compiled. It may be deleted at any time. `database/` has the
database and its migrations, `storage/` the stored files. See [Project structure](project-structure.md).
