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
- rename a declared name, with a check that the program still means the same
- semantic highlighting
- quick fixes for some errors
- two refactorings: extract to a variable and inline a variable
- completion for template and module members, `#` directives and keywords

Like `--check`, it never executes foreign code, and `#!` runs in a sandbox with a step limit and no
console output. Names inside `#wenn` branches that are not selected are not analysed, so hover,
go to definition and highlighting do not know them.

## Documentation

Hover and completion show the [documentation comments](../../language/basics/#documentation-comments)
(`##*`, `##(* … ##)`) of a name below its type.

## Find references

The server reads the workspace folders the editor reports, skipping hidden folders and
`node_modules`. A file that another one includes with `#lade` is analysed as part of the including
file, so it may use names declared there. A method of a contract, its implementations and the calls
form one set of references. Built-in names such as `G32` have no declaration and no references.

## Rename

Every name declared in your sources can be renamed: variables, parameters, fields, variant cases,
methods, types and type parameters, modules, constants and jump labels. In VS Code press `F2`.
Renaming a method of a contract renames the contract, every implementation and every call.

Some places cannot be assigned to a declaration, for example in a `#wenn` branch that is not
selected. Places there with the same name appear in the rename preview and are changed only if you
confirm them. An editor that cannot ask for confirmation leaves them unchanged and lists them.

Before answering, the server applies the change to a copy and analyses it again. It refuses to
rename when

- a name would then mean something else, or the program would get a new error, for example because
  the new name is already taken or shadows another one
- the new name is not a valid identifier or is a keyword
- a file involved has syntax errors
- the name is built in, or belongs to the bundled library and the file you are in does not
- the name is also the C name: a `fremd` routine without `= »…«`, or `#export` without a name

## Semantic highlighting

The grammar of the editor colours keywords, numbers and texts. The server adds what only the compiler
knows, the meaning of each name: type, template, variant, contract, type parameter, routine, method,
parameter, variable, field, variant case, module and jump label. It marks declarations, read-only
constants and names from the bundled library. Names that are unknown to the server keep the colour of
the grammar; this includes names that a file takes from another one which includes it with `#lade`.

In VS Code the colour theme decides whether it uses semantic highlighting. To switch it on for every
theme:

```json
"[sss]": { "editor.semanticHighlighting.enabled": true }
```

## Quick fixes

In VS Code place the cursor on the underlined code and press `Ctrl+.`.

| Error | Quick fix |
|---|---|
| a `weiche` is not exhaustive | add all missing arms, with `unerreichbar.` as their body |
| a pattern does not name all fields | add `..` |
| an unknown name, type or member | replace it with a similar name that exists |
| an unknown name or type that is declared elsewhere | add the `#import` line for the library module, or the `#lade` line for the file of the workspace that declares it |

Files that declare `Ausführen` are programs and are not offered for `#lade`.

## Refactorings

A refactoring is offered only when it cannot change what the program does, so in doubt it is missing.
The file must be free of errors (warnings are fine). The server applies the change to a copy and
analyses it again before offering it.

**Extract to a variable:** select exactly one expression. It moves into `neu |= …` in front of the
statement; rename it with `F2` afterwards. The type is written out when the variable would otherwise
get another one, for example `neu | D64 = 0,1.`. Other occurrences in the same statement that certainly have the same value are replaced too,
but an expression that calls a routine is replaced only where you selected it. It is not offered when
moving the expression would change the order of effects, for the right side of `∧` and `∨`, for loop
heads and `sonst wenn` conditions, or for something that is written to or whose address is taken.

**Inline a variable:** put the cursor on a local variable or its declaration. All uses are replaced by
the initial value and the declaration is removed. The variable must never be assigned again or have
its address taken, the initial value must not call a routine, and what it reads must not change
before the last use.

Extracting a routine is not implemented.

## VS Code

The extension in [`editors/vscode-sss/`](https://github.com/Urquelle/sss/tree/master/editors/vscode-sss)
provides TextMate highlighting, starts the language server and connects the
[inspector](../inspector/) for breakpoints and stepping. It is not published in the marketplace: you
build it from the repository.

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
code --install-extension sss-lsp-0.4.0.vsix --force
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

1. the program in `sss.lsp.path`: an absolute path (`${workspaceFolder}` is replaced) or a name on the `PATH`
2. on Windows `C:/Entwicklung/c/sss/e/sss.exe`
3. `sss` on the `PATH`

It never looks in the project you open, because a cloned project could bring its own program. To work on SSS
itself, set `sss.lsp.path` to the `sss` you build. `sss.lsp.path` and `sss.erweiterungen` only work in the user
settings, not in the settings of a project.

| Setting | Meaning |
|---|---|
| `sss.lsp.path` | absolute path to the `sss` executable |
| `sss.erweiterungen` | more folders for [extensions of the compiler](../../reference/extensions/), as absolute paths |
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
