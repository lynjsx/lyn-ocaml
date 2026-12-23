# Commands

```bash
lyno new my-app          # makes an app; --ext=lml names its source files .lml instead of .lyno
lyno serve               # runs it, and again after each change
lyno check               # says what is wrong, with file and line
lyno graph               # the components, their props and contexts, as JSON
lyno test                # runs tests/*.ml
lyno migrate             # runs database/migrations/*.sql not run yet; --rollback undoes the last ones
lyno build               # makes dist/app and dist/public
lyno key                 # makes an APP_KEY
lyno lsp                 # for an editor
lyno version
lyno help
```

`serve`, `check`, `graph`, `test` and `build` take the folder of an app: `lyno serve examples/site`. Without one it is the folder
you are in. A source file ends in `.lyno` or `.lml`, which [mean the same](project-structure.md#file-extensions).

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
(lyn.json's `database`, or `DATABASE` of `.env`). `lyno migrate --rollback` undoes the last ones it ran together. The
app runs them too, when the database opens.

## lyno build

`dist/app` is one program with the server, the app and the browser's code in it; `dist/public` and
`dist/database/migrations` go beside it.
See [Running it for visitors](deploying.md).

## Where things are kept

`.lyn-cache/` in the app (lyn.json's `cache`) has what was compiled. It may be deleted at any time. `database/` has the
database and its migrations, `storage/` the stored files. See [Project structure](project-structure.md).
