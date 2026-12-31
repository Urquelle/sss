# Concept: Generating Code (`#einfügen`, `#code`)

**Status:** All stages implemented (`#einfügen` of `Text` in lists, 2026-12-28, in expressions, 2026-12-29, `#code` with gaps, 2026-12-29, gaps for lists and types, `sss-527n`, 2026-12-29, `code/Knoten()` and `k/Code()`, 2026-12-29, also with own syntax of extensions, `sss-4qj.6`, 2026-12-29, reading bodies, `sss-e88`, 2026-12-29)  
**Related Issues:** `sss-4qj` (this concept), `sss-e88` (reading routine bodies), `sss-2e7` (introspection), `sss-ew0.3` (node handles)

---

## 1. Overview

A program builds code at creation time and inserts it with `#einfügen`:

```sss
#einfügen BaueSchreiber(Selbst/Info(Punkt)).
```

`BaueSchreiber` is an ordinary routine. It returns a `Text` or a `Code`. The Ersteller runs it, parses the result and puts it in place of the `#einfügen`.

---

## 2. `#einfügen`

### 2.1 Places

- **Lists**, the same as for `#wenn` (`k/conditional-compilation.md` section 2): file level, routine bodies, `schablone`, `variante`, `impl` and `fremd` blocks. The result is any number of elements, also none.
- **Expressions**: `x |= 2 * #einfügen »a + b«.` The result must be exactly one expression. It counts as if it stood in parentheses, so this is `2 * (a + b)`. In an expression `#einfügen` binds like `#!`.
- Where a statement can start, `#einfügen` is the list form.
- Not in type positions and not in a `vertrag`.

### 2.2 Names

Inserted code means what it would mean if it had been typed there by hand.

- It sees everything visible at that place, including local variables.
- Its declarations stay visible afterwards. Like the braces of `#wenn`, it opens no scope.
- A name clash is the ordinary error.

### 2.3 The operand

- An expression of type `Text` or `Code`, known at creation time, under the rules for conditions: constants, literals, `#!`, calls. It needs no `#!` of its own.
- It **never reaches foreign code**. `--check` and the language server have to produce the same code as a build.
- It cannot use run-time values. It can ask for the type of a local name with `Selbst/Info(name)`, as in `#wenn`.
- `Selbst/EigenesModul()` is an error, as in `#wenn`: the module is incomplete there.

### 2.4 Order of resolution

- `#einfügen` takes part in the rounds of `#wenn` (`k/conditional-compilation.md` section 5).
- What it will declare is unknown until it has run. A condition, constant or other `#einfügen` waits for it only if it needs a name that nothing else declares.
- If everything left waits for something else, the Ersteller reports the cycle.
- It is an error if inserted code changes a decision already taken.
- Inserted code may contain `#wenn`, `#lade`, `#import`, constants and `#einfügen`. Nested insertions are limited in depth; exceeding the limit is an error that names the chain.
- The result never depends on file order or threads.

### 2.5 Generics

An `#einfügen` whose operand names a type or value parameter is *dependent*, like such a `#wenn`: it runs for every instance, and the generic routine is checked per instance instead of at its definition. `#lade` and `#import` are errors there.

---

## 3. `Code`

### 3.1 `#code`

```sss
Schutz || #code
{
    wenn n == 0 { ergo 0. }
}
```

- `#code { … }` is a value of the built-in type `Code`. `Code` exists only at creation time; a value that reaches the finished program is an error.
- The content is a list of statements, declarations or members, also fields with `mit` or `#marke` and entries `Name | { … }`. If it is a single expression without a final period, it is an expression and may be inserted as one.
- When it is written, **only the syntax is checked**. Names and types are resolved where the code is inserted (section 2.2), not where it was written.

### 3.2 Gaps: `#(…)`

```sss
Setze || (feld | Text; anfang | Code) -> Code
{
    ergo #code { x/#(feld) = #(anfang). }.
}
```

- `#(expression)` is computed where the `#code` stands, with the variables of the routine that builds the code. Its value, a `Text` or a `Code`, takes the place of the gap.
- A gap may stand for an expression, for a single name, also behind `/` and in a declaration (`#(name) || …`), for a type, or alone for a list of statements or members.
- A `Text` or `Code` in the place of an expression counts as if in parentheses.
- In the place of a name the value is a single word. In the place of a type it is any type, also `[]G32`; `#code { []G32 }` is a type as a value.
- Alone, as a statement or as a member of a `schablone`, `variante`, `impl`, `vertrag` or `fremd` block, a gap takes any number of elements, also none. A period behind it is part of the gap: it is added if the value needs one and has none. Without it the gap stands alone only if the next token is a name, `#`, `}` or the end; `#(erg) *z = 1.` is a multiplication.
- If the code is nothing but one gap with `Code`, it is that code: an expression stays one, a list stays a list.
- Outside `#code` a gap is an error.

There is no `$1`: the character is not used in SSS. The templates of C extensions (`k/extensions.md` 2.2) keep it.

### 3.3 Nodes

There is one tree form, the `Knotenkennung` of `std/ersteller.sss` (`k/workbench.md` 4.3).

- `code/Knoten() -> Knotenkennung` gives the root of the code, `k/Code() -> Code` goes back. Both are declared in `std/ersteller.sss`; programs that only insert do not need the module.
- Such nodes are read-only and have no `Typ()` and `Bezug()`, because the code has not been checked anywhere yet.
- The root of a list is a `/Datei` with the elements as children; a single expression or type is the root itself.
- `k/Code()` of a statement, declaration or member is a list with one element, including its period, `#lokal` and `#marke`. Expressions and types stay single. A parameter becomes a field `name | Typ.` (`mit` and `?` belong to the routine and are dropped), `sonst { … }` its block, and a routine of a `fremd` block keeps the block around it.
- `k/Code()` also works for nodes of a workbench.
- Code is read with the extensions of the file that contains the constant, condition, `#!` or `#einfügen` being computed. This is the rule for inserted text: what can be read there can also be inserted there. Neither the file with the `#code` nor the one that calls `Knoten()` counts.

---

## 4. Generated Files

- Every build, also `--check`, writes each inserted text to a file in the folder `.sss/<main file>/` next to the main file. The subfolder keeps programs in the same folder from removing each other's files. Diagnostics and the Inspektor point into that file; a diagnostic also names the `#einfügen` it came from.
- The file name is made of source file, line and column, plus the instance for dependent insertions. It does not change between builds.
- A file is written only if its content changes. Files of insertions that no longer exist are removed; the Ersteller removes only files it has written itself.
- Projects should ignore the folder in version control.

**Without a file** the text stays in memory and diagnostics show it from there:

- in WebAssembly and in the REPL,
- in the language server, whose texts may be unsaved,
- if the folder cannot be written. This is a hint, not an error.

---

## 5. Reading Bodies (`sss-e88`)

`Ersteller/Rumpf(Selbst/Info(f)) -> Option[Knotenkennung]` works in constants, conditions, `#!`, the operand of `#einfügen`, `#!` of the REPL and for symbols from a workbench. With `k/Code()` a body, or part of it, can be inserted elsewhere.

**Own program**

- The tree comes from the source, not from the analysed routine: the VM reads the declaration again at its place in the file. The result does not depend on how far the analysis has come, and equals what is written: all branches of a `#wenn`, one body for all instances of a generic routine.
- Nodes are read-only, without `Typ()` and `Bezug()`, like those of `code/Knoten()`. `Spanne()` has the real file and line. `Eltern()` ends at the declaration.
- The extensions of the file of the routine count, at the place of the routine. This differs from `code/Knoten()`: a body has a file, a `Code` value has none.
- The routine is found by the address of its symbol. A copy of a symbol is therefore a run-time error with a message, not `/Nichts`.
- In the finished program a call is an error of the Ersteller (E0050) at the place of the call, also with `--check`. The tree never enters the program. The check is skipped if the program can reach a workbench; then the VM decides at run time.

**Workbench**

- The nodes are those of the workbench, with parents up to the file, and with `Typ()` and `Bezug()` after the analysis.
- The block that the analysis wraps around the body of the start routine is not visible.

`/Nichts` stands for a missing body: types, modules, `fremd`, `#eingebaut`, contract methods without a default and inherited ones.

---

## 6. Stages

1. `#einfügen` of a `Text` in lists, including rounds, generics, generated files and diagnostics.
2. `#einfügen` in expressions.
3. `Code`, `#code` and gaps.
4. `code/Knoten()` and `k/Code()`: node handles in the program's own creation time, without a workbench.
5. `Ersteller/Rumpf(symbol)`: the body of a routine (`sss-e88`, section 5).

---

## 7. Rejected

- **Names in `#code` bound where it is written**: protects from accidental clashes, but such code could not use local variables of the place of insertion, and `Text` and `Code` would follow different rules.
- **`Code` as another name for `Knotenkennung`**: every program with `#code` would need `std/ersteller.sss`.
- **Generated files in the cache of the Ersteller**: keeps projects clean, but the files are hard to find.

---

## 8. Findings

- `#!` runs after the semantic analysis and is too late for inserting. Conditions and constants run before it in small programs (`q/spf/bedingt.c`), dependent ones during it (`q/spf/semantik_bedingt.c`). `#einfügen` uses these two paths.
- Checked on 2026-12-28 with v0.65.3: a constant `QUELLE || #! BaueSchreiber(Selbst/Info(Punkt)).` already builds the text of a routine from the fields of `Punkt`, with `PufferSchreiber` and `BytesAlsText`.
- `#(` was a syntax error in expressions up to now, so gaps take no notation away.
- Steps, measured in stage 1: a line with two gaps, written with `PufferSchreiber/Schreibe`, costs more than 2500 steps: under the former limit of 100000 (`SPF_COMPTIME_STANDARD_FUEL`) 10 such lines worked and 40 did not. Constants, conditions and `#einfügen` now have 50 million (`BED_MAX_SCHRITTE`), enough for the 3000 routines of the test program (0.4 s); an endless loop in the operand was reported after less than 0.1 s; purely interpreted, two seconds are expected (calculated, not measured). In the language server an `#einfügen` gets at least 1 million.
- `#einfügen` is tried, not predicted: while another one is open, a failed evaluation is put aside and repeated in the next round. Only when a round decides nothing are the messages shown.
- Inserted text follows the extensions of the file in which the `#einfügen` stands, whoever built it: own syntax, and interventions in ordinary nodes. This also holds for nested insertions, for instances of a generic routine (its file counts, not that of the caller) and in the REPL for what was switched on before that input. The lexer takes the active extensions over (`spf_erweiterungen_übernehmen`). `#erweiterung` in inserted text is an error.
- `code/Knoten()` does not know which file the code comes from: a `Code` value is only text, and gaps mix text from several files. The run knows its own place, though (`code_stelle` in `q/spf/backend.h`, set by `comptime.c`), and that decides (`sss-4qj.6`). The parser of the VM is thrown away with the run, so it works on copies of the entries of the file, including what an extension remembers for it (`spf_erweiterungen_ausleihen`).
- Interventions of extensions in ordinary nodes do not show in the tree, because they belong to the check. Nodes from a template or a `Stattdessen` have the source text of the place they stand for.
- In an expression `#einfügen` is a node for parentheses whose content is missing until the text is known. Type, constants and lowering follow from that. A constant, condition or module argument that contains one waits for it in the rounds; everything else gets it in the semantic analysis.
- A `Code` value has the layout of a `Text` and holds source text: a list ends with a line break, a single expression never does. So the VM needs no new value kind, and whether code fits into the place of an expression is visible in the value.
- The content of `#code` is read once with a throwaway parser in which every gap is a name. Its tree tells which gaps stand for an expression and which for a name; it is then dropped.
- Names in `#code` must not reach the rounds of `#wenn`: they would make it wait for names that belong to the place of insertion. Its tokens therefore have a neutral stand-in there (`im_code` in `q/spf/glied.h`); those inside a gap do not.
- Gaps are filled by the VM instruction for the workbench, answered in the VM itself (`q/spf/vm_code.c`). Programs with it get 8 MiB for texts instead of 1 MiB.
- `erg = #code { #(erg) … }` in a loop copied everything in each round; 1500 short statements already exceeded the 8 MiB. If the value of the first gap lies at the end of the text area, the new code is now written behind it, and the old value stays as it was. 20000 rounds take about 0.5 s in total.
- "Only at creation time" is checked on the finished IR: every routine that handles a value containing `Code` is noted, and those reachable from the start of the program are errors. Helper routines that only run at creation time need no marking.
- Default values cannot name type parameters (`x | T = T(5)` is an error), so neither can the text of an `#einfügen` there.
- Nodes of code are answered by the VM itself (`q/spf/vm_code.c`), so conditions, constants and `#einfügen` can use them without a workbench. The first `Knoten()` of a text parses it with a parser of its own and numbers all nodes; the same text gives the same handles within a run and in later runs that read it with the same extensions. Bit 62 tells such a handle from one of a workbench.
- Most statements know their tokens, so `k/Code()` cuts them out of the source text with the period and everything in front. The span of a node is not enough: it often ends before the period, and `#lokal`, `#marke` and the branches of `#wenn` lie outside it.
- The span of a routine without a body ended at `)`, so `-> T` was missing from `Text()` in a workbench as well. It now covers the whole signature.
- `#code` stands for the type `Code` when the rounds collect names (`im_code`). Otherwise an `impl Code` was missing in a condition that never spells the type. An `#import` of `std/ersteller.sss` with a name is included when such a condition calls `Knoten()`.
- Three forms of members are no statements: fields with `mit` or `#marke`, entries with `#marke`, and entries `Name | { … }`. `#code` reads them as members at the top of its list and in the branches of a `#wenn` there (`spf_syn_code_mitglied`, `sss-insv`), not in bodies. `mit name | Typ` is a field if it ends with a period and the statement if a block follows. An entry with fields is a `schablone` with the name of the entry in the tree, because `variante` keeps its entries outside the nodes; marks of an entry without fields appear only in the text.
- `k/Zeichen()` names the operator of an expression or assignment as text (`+`, `¬`, `+=`), like `Zeichen` in the interface of extensions; both use `syn_knoten_zeichen`. It is not a `variante`: the text can be put back into code, and `Art()` already tells `-a` from `a - b`.
