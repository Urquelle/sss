---
title: Editor support
description: Language server and syntax highlighting.
sidebar:
  order: 4
---

`sss --lsp` is a language server speaking JSON-RPC over stdio.

It provides:

- diagnostics (also for files that are open but not saved: the editor buffer wins over the disk)
- hover on any name: variables, parameters, fields, variant cases, methods, types and type
  parameters, modules and jump labels
- go to definition on the same names (the target is the declared name), including `#import` and
  `#lade` targets
- document symbols
- find all references, across every `.sss` file of the workspace
- completion for template and module members, `#` directives and keywords

Like `--check`, it never executes foreign code, and `#!` runs in a sandbox with a step limit and no
console output. Rename and semantic highlighting are not implemented yet. Names inside
`#wenn` branches that are not selected are not analysed, so hover and go to definition do not know
them.

## Find references

The server reads the workspace folders the editor reports, skipping hidden folders and
`node_modules`. A file that another one includes with `#lade` is analysed as part of the including
file, so it may use names declared there. A method of a contract, its implementations and the calls
form one set of references. Built-in names such as `G32` have no declaration and no references.

## VS Code

The extension in [`editors/vscode-sss/`](https://github.com/Urquelle/sss/tree/master/editors/vscode-sss)
provides TextMate highlighting and starts the language server. It is not published in the
marketplace: you build it from the repository.

### Requirements

- VS Code 1.85 or newer
- Node.js with npm
- a built `sss` executable ([building](../building/))

### Build the package

```bash
cd editors/vscode-sss
npm ci
npx @vscode/vsce package --allow-missing-repository --skip-license
```

`npm ci` installs the language client the extension needs. The last command creates
`sss-lsp-<version>.vsix` in the same folder; `npx` asks once before it downloads the packaging tool.
The two options keep it from stopping to ask about a missing repository field and licence file.

### Install

```bash
code --install-extension sss-lsp-0.2.0.vsix --force
```

Use the file name the build printed. `--force` also replaces an installed copy with the same version
number, so the same command updates the extension. Then run **Developer: Reload Window**. Without a
terminal, choose **Extensions: Install from VSIX…** in the command palette. To remove the extension:

```bash
code --uninstall-extension urquelle.sss-lsp
```

### Work on the extension

To try changes without packaging, run `npm ci` once and start VS Code with the folder as a
development extension. Use absolute paths:

```bash
code --extensionDevelopmentPath=<repository>/editors/vscode-sss <repository>
```

After editing `extension.js` or the grammar, run **Developer: Reload Window** in that window.

### Settings

The extension starts the first server it finds:

1. the path in `sss.lsp.path` (`${workspaceFolder}` is replaced)
2. `e/sss.exe` or `e/sss` in the first workspace folder
3. `sss` on the `PATH`

| Setting | Meaning |
|---|---|
| `sss.lsp.path` | path to the `sss` executable |
| `sss.lsp.threads` | number of worker threads (`--threads`); `0` keeps the default |
| `sss.lsp.trace.server` | log the messages between editor and server: `off`, `messages`, `verbose` |

After you have rebuilt `sss`, run **SSS: Language-Server neu starten** so that the editor uses the
new executable.

## Neovim and Vim

Generate the syntax file that matches your compiler (the target folder must exist):

```bash
sss --syntax vim -o <nvim-config>/syntax/sss.vim
```

Add file type detection in `ftdetect/sss.vim`:

```vim
autocmd BufRead,BufNewFile *.sss setfiletype sss
```

For Neovim 0.11 and later, create `lsp/sss.lua` and enable it with `vim.lsp.enable('sss')`:

```lua
return {
    cmd = { 'sss', '--lsp' },
    filetypes = { 'sss' },
    root_markers = { '.jj', '.git' },
}
```

## JSON syntax data

For custom editors, playgrounds, or tooling, export the compiler's own syntax metadata as UTF-8 JSON:

```bash
sss --syntax json -o syntax.json
```

The JSON object contains `sprache`, `schlüsselwörter` (grouped by category), `datentypen`, `direktiven`,
`operatoren`, `kommentare`, `texte`, `zahlen`, and `präfixe`, generated directly from the compiler's
keyword and built-in type tables.
