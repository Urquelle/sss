---
title: Editor support
description: Language server and syntax highlighting.
sidebar:
  order: 4
---

`sss --lsp` is a language server speaking JSON-RPC over stdio.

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
