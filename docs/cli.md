# Commands

```bash
lyno new my-app          # makes an app
lyno serve               # runs it, and again after each change
lyno check               # says what is wrong, with file and line
lyno test                # runs tests/*.ml
lyno build               # makes dist/app and dist/public
lyno key                 # makes an APP_KEY
lyno lsp                 # for an editor
lyno version
lyno help
```

`serve`, `check`, `test` and `build` take the folder of an app: `lyno serve examples/site`. Without one it is the folder
you are in.

## lyno serve

```bash
lyno serve --port 3000 --host 127.0.0.1
```

`--host 0.0.0.0` lets other computers in your network in. A name other than `localhost` has to be in `HOSTS` then:

```bash
HOSTS=192.168.1.20 lyno serve --host 0.0.0.0
```

When another program has the port, `serve` stops with a message. With `--reuse` it ends with 0 when the server of this app
runs there already, and with an error when it is another one. [Debug in VS Code](editors.md#debug-in-vs-code) uses it.

```bash
lyno serve --reuse
```

## lyno check

```text
ui/pages/index.lyno:12: Unbound value nme. Hint: Did you mean name?
ui/pages/index.lyno:20: There is no component <Crad>. Did you mean Card?
```

It ends with 1 when something is wrong, so it stops a script. The types are checked by the OCaml compiler itself.
[Messages of the compiler](mistakes.md) explains some of them.

## lyno build

`dist/app` is one program with the server, the app and the browser's code in it; `dist/public` goes beside it.
See [Running it for visitors](deploying.md).

## Where things are kept

`.lyn-cache/` in the app has what was compiled. It may be deleted at any time. `data/` has the database and stored files.
