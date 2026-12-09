---
title: Editor support
description: Language server and syntax highlighting.
sidebar:
  order: 4
---

`sss --lsp` is a language server speaking JSON-RPC over stdio.

It provides:

- diagnostics (also for files that are open but not saved: the editor buffer wins over the disk)
- hover and document symbols (templates, variants, routines, fields)
- go to definition, including `#import` and `#lade` targets
- completion for template and module members, `#` directives and keywords

Like `--check`, it never executes foreign code, and `#!` runs in a sandbox with a step limit and no
console output. References, rename and semantic highlighting are not implemented yet.

## VS Code

The extension in [`editors/vscode-sss/`](https://github.com/Urquelle/sss/tree/master/editors/vscode-sss)
provides TextMate highlighting and starts the language server. Configure it with `sss.lsp.path`
and `sss.lsp.threads`.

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
