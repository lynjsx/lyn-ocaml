# Editors

`lyno lsp` speaks the Language Server Protocol and shows mistakes while you type, in `.lyno`, `.lml` and `.ml` files. It has no
suggestions, no hover and no jump to a definition.

## VS Code

The Lyn extension colours `.lyno`, suggests names, jumps to definitions and shows this language server's errors. It covers
every Lyn language and works in VS Code, Cursor, Windsurf and VSCodium. Download the `.vsix` of its latest `vscode-v…` release
from [lynjsx/lyn-editors](https://github.com/lynjsx/lyn-editors/releases?q=vscode-v&expanded=true) and run "Extensions:
Install from VSIX". Plugins for the other editors are in the same repository.

## Neovim (0.11 or later)

```lua
vim.filetype.add({ extension = { lyno = "lyno", lml = "lyno" } })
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
file-types = ["lyno", "lml"]
roots = ["lyn.json"]
comment-token = "(*"
language-servers = ["lyno"]
```

## Another editor

Start `lyno lsp` for files that end in `.lyno` or `.lml`, with the folder of `lyn.json` as the root. Or run `lyno check`: its lines
are `file:line: message`, as most editors read them.
