# Concept: Introspection (Selbstwahrnehmung)

**Status:** Designed (grilled on 2026-12-11); all four stages implemented; contracts on metadata (section 12) decided and implemented on 2026-12-22; calling routines (section 13) decided and implemented on 2026-12-27  
**Related Issues:** `sss-2e7` (this concept), `sss-eeo` (contracts on metadata), `sss-x3d` (`#marke` has no effect), `sss-uaw.6` (variadic flag, `k/ffi.md` 5.3)

---

## 1. Overview

A program can ask for the metadata of a symbol: the fields of a `schablone`, the parameters of a routine, the members of a module. It serves two purposes: generic code (serializing, comparing, formatting, binding) and checks at creation time, on which `sss-eeo` builds.

Metadata is ordinary data, readable at creation time and at run time with the same code.

```sss
Selbst || #import "std/selbst.sss".

Zeige || (s | *Selbst/Symbol)
{
    weiche s/art
    {
        /Schablone(felder) => { für f | felder { #ausgabe f/name } }
        /Routine(r)        => { #ausgabe r/parameter/länge }
        sonst              => {}
    }
}

Zeige(Selbst/Info(Punkt)).
```

---

## 2. Access: `Selbst/Info`

- `Info` is an `#eingebaut` routine in `std/selbst.sss`. There is no new syntax and no reserved name.
- It accepts a type, a routine, a method (`Type/Name`), a `schablone`, a `variante`, a `vertrag`, a module, or a value. A value yields the symbol of its **static** type.
- `Selbst/EigenesModul()` describes the module the call stands in, with everything it includes by `#lade`. The name of an instance with `#parameter` contains its arguments (`liste{KAPAZITÄT=64}`).
- Accepting every symbol is a special rule of this built-in routine; routines written in SSS cannot do it.
- The result is always `*Selbst/Symbol`, so it can be stored and passed to any routine.
- The same symbol gives the same pointer, across modules. A file that two modules `#lade` declares two types, one per module, so their pointers differ (`sss-by8.12`). Comparing pointers compares types. There is no separate value type for types.

---

## 3. `Symbol`

```sss
Symbol || schablone
{
    name        | Text.
    größe       | N64.     ## 0 if the symbol is not a type
    ausrichtung | N64.     ## 0 if the symbol is not a type
    marken      | []Text.
    kennzahl_größe      | N64.   ## for `AktiverEintrag`
    kennzahl_vorzeichen | Bool.
    methoden    | []Methode.
    verträge    | []*Symbol.
    art         | Art.
}
```

`Art` is one flat `variante`. It has entries for the basic types, `/Schablone`, `/Variante`, `/Feld`, `/Sicht`, `/Zeiger`, `/Routinentyp`, `/Routine`, `/Dyn`, `/Vertrag`, `/Platzhalter`, `/Modul` and `/Generisch`. Field types, parameter types and element types are again `*Symbol`. The exact payloads are declared in `d/std/selbst.sss`.

### 3.1 What is described

| Symbol | Content |
|---|---|
| `schablone` | fields (name, type, offset, embedded by `mit`), methods, implemented contracts |
| `variante` | entries (name, discriminant, payload), methods, implemented contracts |
| array, slice, pointer | element or target type; length; many-pointer. `Option[…]` is an ordinary `variante` |
| routine | parameters (name, type), results, variadic, foreign |
| `vertrag` | methods, associated types and constants, super contracts |
| module | its symbols |

Not included: routine bodies. At creation time `Ersteller/Rumpf` reads them (`k/code-generation.md` section 5). Routines can be called through their symbol (section 13).

- `methoden` and `verträge` are fields of `Symbol`, not part of `/Schablone`: any type with an `impl` has them. A method names itself, its signature (a `/Routine` symbol, the same pointer as `Info(Type/Name)`), the contract it comes from and its marks.
- A contract signature is not made of real types: `Ego` and associated types appear as `/Platzhalter` symbols with their name, and `*Ego` is a pointer to one.
- A module lists its `schablone`, `variante`, `vertrag` and routine declarations in source order. Variables, constants, aliases, `#import`s and built-in routines are left out, so that one module does not pull in half the library.

### 3.2 Generics

- `Info(Liste[G32])` describes the instance.
- `Info(Liste)` without type arguments is an error.
- In the symbol list of a module, uninstantiated generics appear with their name, their marks and `art = /Generisch`.
- A generic `impl` contributes methods to the instances for which the program uses it.

---

## 4. Creation time and run time

- `Info` works in `#!`, in the VM and natively.
- Only tables that are reachable (from `Info`, `Beliebig` or `*dyn`) become part of the program. `Info` of a module pulls in all its symbols.
- **Dependent `#wenn` conditions** may call anything other conditions may call: `Info`, the helpers `HatFeld`, `HatEintrag`, `HatMethode`, `HatMarke`, `FeldTyp`, `AnzahlEinträge`, and the program's own routines. With `#!` the same helpers give constants, also for array sizes: `N || #! Selbst/AnzahlEinträge(Art).` This lifts the restriction of `k/conditional-compilation.md` 9.3.

### 4.1 Switch `--ohne-sw`

- Creation-time use keeps working.
- Any use that needs metadata at run time is a compile error, never an empty table.
- The built-in constant `SELBSTWAHRNEHMUNG` (`Bool`) is false with the switch, so code can handle it with `#wenn`.

---

## 5. Values: `Beliebig`

`Selbst/Beliebig` combines a pointer to a value with its `*Symbol`.

```sss
Beliebig || schablone #eingebaut
{
    daten        | [*]N8.
    typ          | *Symbol.
}
```

- A `*T` converts to `Beliebig` on its own where `Beliebig` is expected, as for `*dyn`: `Zeige(&punkt)`, also with `..Beliebig`. The `&` stays mandatory.
- A `Beliebig` cannot be forged. Its fields are read only, there is no literal for it, and it cannot be embedded with `mit`. Whole values can be copied.

### 5.1 Writing

`Als` returns `*T`; reading and writing go through the same pointer. Without a `const` qualifier (`sss-fi4`) there is nothing a `Beliebig` would have to remember about writability. The fields `daten` and `typ` cannot be changed and their address cannot be taken, otherwise the type could be forged.

### 5.2 Routines

| Routine | Result |
|---|---|
| `Als(T; w)` | `*T`; aborts if `w/typ` is not `T` |
| `Länge(w)` | number of fields or elements |
| `Feld(w; i)` | field of a `schablone`, or of the payload of the active entry of a `variante` |
| `Element(w; i)` | element of an array or slice |
| `Ziel(w)` | what a pointer points to |
| `AktiverEintrag(w)` | index of the active entry in `/Variante` |
| `SetzeEintrag(w; i)` | switches a `variante` to the entry at index `i` (section 5.4) |
| `AlsGanzzahl(w)`, `AlsDezimalzahl(w)` | the number as `G128` or `D64` |
| `Dahinter(d)` | a `Beliebig` for the object behind a `*dyn` |

A wrong kind, a wrong type or an index out of range aborts, like a bounds check; there is no `Option` result, since `Option` is not built in. A program that is unsure compares `w/typ` or looks at `w/typ/art` first.

### 5.3 Type behind `*dyn Vertrag`

`Selbst/Info(d)` keeps describing the static type `*dyn Vertrag`. `Selbst/Dahinter(d)` gives the object: its `typ` is the type behind, and the routines above give access. A `*dyn` does not convert to `Beliebig` on its own.

Code that only needs to know whether a known type `T` is behind `d` needs no metadata (`sss-i1c`):

| Routine | Result |
|---|---|
| `IstDahinter(T; d)` | `Bool`: is `T` behind `d`? |
| `DahinterAls(T; d)` | `*T`; aborts if another type is behind `d` |

- Both compare the method table of `d` with the table of `impl V für T`. They keep working with `--ohne-sw`.
- `T` must fulfil the contract of `d`, otherwise the call is an error. A generic `T` is checked at each instance.

### 5.4 Changing the active entry (`sss-2e7.5`)

A generic deserializer cannot build a value of an unknown type first, so `SetzeEintrag(w; i)` switches in place and the payload is filled afterwards through `Feld(w; i)`. The entry is chosen by index, as in `AktiverEintrag`.

- The payload then looks like a variable without a value: zeroed, with the field defaults. This also happens if the entry was active before.
- It aborts if `w` is not writable, the index is out of range or the entry is not `setzbar`.
- `Eintrag/setzbar` is false if zero is no valid value for the payload: `*T`, `[*]T`, `*dyn`, routine values, or `Beliebig`, at any depth. A field default makes such a field valid. A nested `variante` starts as its entry with discriminant 0, or as its first entry if there is none (`k/memory-safety-and-context.md` 2.1); its payload must be valid too. A niche `variante` (`Option[*T]`) can only be switched to the empty entry.
- Pointers into the payload taken before the switch must not be used afterwards. A plain assignment `v = /Anders` has the same gap; closing it is memory safety work.

---

## 6. `#marke`

`#marke` attaches names that `Info` reports in `marken` (`Symbol`, `Feldangabe`, `Eintrag`, `Parameter`). Before stage 2 it was accepted before statements and had no effect (`sss-x3d`).

- Allowed before declarations (`schablone`, `variante`, `vertrag`, routine), fields, variant entries and parameters.
- Before an ordinary statement it is an error with a hint to the jump label `<name>.`.
- A mark is a name only: `#marke nicht_speichern, geheim`. Values come later.

```sss
Konto || schablone
{
    stand | G32.
    #marke nicht_speichern
    zwischenwert | G32.
}
```

---

## 7. Stages

1. `Symbol` and `Info` for types and routines, at creation time and run time, with `--ohne-sw`.
2. `#marke`.
3. `Beliebig` and the type behind `*dyn`.
4. Contracts, modules, methods and dependent `#wenn`.

---

## 8. Later Work

Each is a separate concept or ticket:

- Generating code with `#einfügen` and `#code` (`sss-4qj`): `k/code-generation.md`. It uses the representation of section 3 without change.
- Access to routine bodies (`sss-e88`, implemented): `k/code-generation.md` section 5.
- Values on marks (for example `#marke name »id«`).

---

## 9. Implementation Notes (stage 1)

- `Info` is declared as `Info || (?T | typ) -> *Symbol #eingebaut.`; the semantic analysis replaces the call (`q/spf/semantik_selbst.c`).
- The Ersteller fills the tables with ordinary IR: one global per symbol and a routine per table, called by `__selbst_init` from `__init` (`q/spf/senker_selbst.c`). Backends need nothing new.
- Field offsets and entry tags are taken from the declarations in `std/selbst.sss`, not hard-coded.
- `--ohne-sw` is checked on the IR before optimization: every `Info` in a routine reachable from the start routine, `__init` or an export is an error.
- `--check` runs the same check. The language server does not know the switch.

---

## 10. Implementation Notes (stage 3)

- Almost all routines of `Beliebig` are SSS code in `std/selbst.sss`. The compiler adds only the conversion from `*T`, `Dahinter`, and `Umdeuten`, an unchecked cast that only this module may call.
- `Dahinter` needs no change to method tables or backends: at the call site the table pointer is compared with the table of every `impl` of the contract. Without a `Dahinter` in the program no tables are created for those types.
- `IstDahinter` and `DahinterAls` compare with one table only, that of `impl V für T` (`senker_selbst_dahinter_als`). They touch no symbol table, so `--ohne-sw` does not count them. If the table does not exist, no `*dyn V` can point to a `T`, and the result is `unwahr`.
- `Symbol` carries `kennzahl_größe` and `kennzahl_vorzeichen` for `AktiverEintrag`; `Feldangabe` and `/Feld` carry `konstant`.
- `SetzeEintrag` is SSS code too: it copies `Eintrag/anfang`, an image of the whole value that the Ersteller builds next to the table (`senker_selbst_anfang`). Backends need nothing new.

---

## 11. Implementation Notes (stage 4)

- Contract signatures have no types of their own, so they are resolved once more with placeholders for `Ego` and the associated types (`q/spf/semantik_selbst.c`). This happens only if `std/selbst` is loaded.
- A dependent condition is still split by the evaluator of `q/spf/semantik_bedingt.c` at `∧`, `∨`, `¬` and parentheses. A part that contains a call runs as a small program on the VM, like other conditions (`q/spf/bedingt.c`), with the type and value parameters of the instance bound to the real types. `∧` and `∨` stop at the left side if it decides, so that `HatFeld(T; »x«) ∧ FeldTyp(T; »x«) == …` works.
- `EigenesModul` is an error in `#wenn` and constants, because the module is incomplete there.
- A table is found by the place of the declaration, not by its node, so that the small program and the main program agree on types. The module (path and parameter values) and the keys of the type arguments belong to it (`sem_typ_text` in `q/spf/semantik_generik.c`, also used by the workbench).

---

## 12. Contracts on Metadata (`sss-eeo`)

A check on metadata is written with `#annahme` (`k/conditional-compilation.md` 2.2). There is no second kind of contract:

```sss
Speicherbar || vertrag
{
    #annahme Selbst/HatFeld(Ego; »id«) »needs a field id«.
    Tabellenname || (*ego) -> Text.
}

#annahme Parameterzahl(Selbst/Info(Verknüpfe)) == 2 »takes two values«.
```

### 12.1 Rules

- In a `vertrag` the condition talks about `Ego`, `Ego/Element`, `Ego/NAME` and the type arguments of the contract. It is checked for every `impl` of the contract, also for the instances of a generic `impl` and for closures. The error (E0040) stands at the `impl` and names type, contract and message.
- The check runs after all `impl` are known, so `HatMethode(Ego; …)` and `Ego | Other` do not depend on source order. A super contract is checked at its own `impl`.
- Contracts stay nominal. An `#annahme` never makes a type fulfil a contract, and `T | Vertrag` does not evaluate it: a violation is an error, not a `false`.
- A generic body bounded by the contract still sees only its methods. The assumption `HatFeld(Ego; »id«)` does not allow `x/id` there. An `#annahme` in the routine itself does, because such a routine is checked per instance (`k/conditional-compilation.md` 9.3).
- At file level and in routines the condition may ask for the type of a variable or parameter with `Info(name)`, also `Info(name/field)`, `Info(*pointer)` and `Info(ego)`. This reads the type only, so the value need not be known. The same holds for `#wenn`.

### 12.2 Rejected

- **Required fields in a contract** (`ego/id | G32.`), which would let a generic body read `x/id`: more syntax and semantics; can be added later without changing `#annahme`.
- **A routine `(?T | typ) -> Bool` as a bound**: structural, against `k/polymorphism.md` 2.4, and `#anpassen` (`k/polymorphism.md` 2.9) covers it: `#anpassen { ergo Prüfe(T). }`.

### 12.3 Implementation Notes

- The parser builds the node of a `#wenn` with an empty branch and a `#fehler` in the other one (`ist_annahme`). In a contract the nodes are kept in the list `annahmen` and never enter the resolution rounds.
- `sem_vertrag_annahmen_prüfen` (`q/spf/semantik_generik.c`) evaluates them in the zone of the contract's module with `Ego` and the type arguments bound.
- A condition that asks for the type of a local name is *dependent*: it is decided when the semantic analysis reaches it (`bed_fragt_lokalen_typ` in `q/spf/bedingt.c`).
- In the small program of another condition, `#annahme` is skipped. The main program checks it, and otherwise a method that asks about its own type would call itself.

---

## 13. Calling Routines (`sss-dzr`)

There are two ways, because a program either knows the signature or it does not.

| Routine | Result |
|---|---|
| `Rufe(symbol; ergebnisse; ..argumente)` | calls the routine; arguments and results are `Beliebig` |
| `KannRufen(symbol; ergebnisse; ..argumente)` | `Bool`: would `Rufe` accept this? |
| `AlsRoutine(T; symbol)` | the routine as a value of the routine type `T` |
| `IstRoutine(T; symbol)` | `Bool`: does the routine have the type `T`? |

```sss
summe | G32.
ziel | [1]Selbst/Beliebig = { &summe }.
Selbst/Rufe(Selbst/Info(Addiere); ziel; &a; &b).

Rechenart || typ = (G32; G32) -> G32.
f |= Selbst/AlsRoutine(Rechenart; Selbst/Info(Addiere)).
```

### 13.1 Rules

- Number and types must match exactly, there is no conversion. `Rufe` and `AlsRoutine` abort otherwise, like `Als` and `Feld`. Like there, the check is an `annahme` and is gone with `--modus schnell` and `klein`; `KannRufen` and `IstRoutine` always work.
- A method takes its `ego` as the first argument. For `*ego` that is a pointer to a pointer. A `..T` parameter is one argument of type `[]T`. Default values do not apply.
- Results are written after all of them have been read, so a target may also be an argument.
- Not callable: contract methods, uninstantiated generics, built-in and C-variadic routines, routines with a format text, and symbols from a Werkbank. `KannRufen` and `IstRoutine` are `unwahr` for them.
- In the condition of a dependent `#wenn`, methods of a type passed in are not callable either: the small program that decides the condition has the type, but not the bodies of its methods.
- **Cost:** as soon as a program uses one of the four routines, every routine described by its metadata stays in the program. Without such a use nothing changes.
- `--ohne-sw` treats them like every other run-time use of metadata.

### 13.2 Rejected

- **Marking callable routines one by one** (for example with a `#marke`): cheaper, but a missing mark would only show at run time.

### 13.3 Implementation Notes

- `Signatur/aufruf` holds the address of the routine and of a *shell*, both 0 if the routine is not callable. There is one shell per signature. It loads the arguments, makes an ordinary indirect call and stores the results (`q/spf/senker_selbst_aufruf.c`). Backends need nothing new.
- The Ersteller recognizes a use by a call to `Rufe`, `KannRufen` or `AufrufstelleVon` from outside of `std/selbst.sss`. In the REPL the addresses are always there, because a later input may call through a symbol taken earlier.
- Whoever calls through metadata depends on every routine in the tables. `senker_reihenfolge.c` therefore links `AufrufstelleVon` to `__selbst_init`, so global variables used by those routines get their values first.
