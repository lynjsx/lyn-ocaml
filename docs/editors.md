# Editors

`lyno lsp` speaks the Language Server Protocol and shows mistakes while you type, in `.lyno` and `.ml` files. It has no
suggestions, no hover and no jump to a definition.

## VS Code

The Lyn extension colours `.lyno`, suggests names, jumps to definitions and shows this language server's errors. It covers
every Lyn language and works in VS Code, Cursor, Windsurf and VSCodium. Download the `.vsix` of its latest `vscode-v…` release
from [lynjsx/lyn-editors](https://github.com/lynjsx/lyn-editors/releases?q=vscode-v&expanded=true) and run "Extensions:
Install from VSIX". Plugins for the other editors are in the same repository.

## Debug in VS Code

`lyno new` writes a `.vscode` folder. Open the app's folder in VS Code, set a breakpoint in a handler of a `.lyno` file, and
press F5:

| option | what it does |
|---|---|
| **Lyn: browser only** | starts `lyno serve --reuse`, opens Chrome at `http://127.0.0.1:8000`, and stops at breakpoints in handlers |

- `lyno serve` sends the browser a map from the code of each handler to its lines in your file. It has the lines of the handlers, and
  nothing else of the file. A program made by `lyno build` has no map.
- `lyno` has to be on the `PATH` that VS Code has. Start VS Code with `code .` from a terminal where `lyno version` works.
- When `lyno serve` runs already for this app, that one is used. When another program has port 8000, the task stops with a
  message: change the port in both files.
- With DevTools open in that Chrome window, both DevTools and VS Code stop at a breakpoint. Use one of them.
- Breakpoints in code that runs on the server don't work: OCaml's debugger doesn't take programs with threads, and Lyn's server
  has them. `Log.info "%s" name` shows a value in the terminal.

For an app without these files, make `.vscode/launch.json`:

```json
{
  "version": "0.2.0",
  "configurations": [
    {
      "name": "Lyn: browser only",
      "type": "chrome",
      "request": "launch",
      "url": "http://127.0.0.1:8000",
      "webRoot": "${workspaceFolder}",
      "preLaunchTask": "lyno serve",
      "skipFiles": ["**/_lyn/**"]
    }
  ]
}
```

and `.vscode/tasks.json`:

```json
{
  "version": "2.0.0",
  "tasks": [
    {
      "label": "lyno serve",
      "type": "shell",
      "command": "lyno serve --reuse",
      "options": { "cwd": "${workspaceFolder}" },
      "isBackground": true,
      "problemMatcher": {
        "owner": "lyn",
        "pattern": { "regexp": "^(__lyn_none__)(\\d+)(.*)$", "file": 1, "line": 2, "message": 3 },
        "background": {
          "activeOnStart": true,
          "beginsPattern": "^__lyn_none__$",
          "endsPattern": "^(Listening|Already running) on "
        }
      }
    }
  ]
}
```

and put `"debug.allowBreakpointsEverywhere": true` in `.vscode/settings.json`, so that VS Code lets you set breakpoints in
`.lyno` files.

## Neovim (0.11 or later)

```lua
vim.filetype.add({ extension = { lyno = "lyno" } })
vim.lsp.config("lyno", { cmd = { "lyno", "lsp" }, filetypes = { "lyno" }, root_markers = { "lyn.json" } })
vim.lsp.enable("lyno")
```

## Helix

In `~/.config/helix/languages.toml`:

```toml
[language-server.lyno]
command = "lyno"
args = ["lsp"]

[[language]]
name = "lyno"
scope = "source.lyno"
file-types = ["lyno"]
roots = ["lyn.json"]
comment-token = "(*"
language-servers = ["lyno"]
```

## Another editor

Start `lyno lsp` for files that end in `.lyno`, with the folder of `lyn.json` as the root. Or run `lyno check`: its lines
are `file:line: message`, as most editors read them.
