# Concept: Introspection (Selbstwahrnehmung)

**Status:** Designed (grilled on 2026-12-11); stages 1 and 2 implemented  
**Related Issues:** `sss-2e7` (this concept), `sss-eeo` (contracts on metadata), `sss-x3d` (`#marke` has no effect), `sss-uaw.6` (variadic flag, `k/ffi.md` 5.3)

---

## 1. Overview

A program can ask for the metadata of a symbol: the fields of a `schablone`, the parameters of a routine, the members of a module. It serves two purposes: generic code (serializing, comparing, formatting, binding) and checks at creation time, on which `sss-eeo` builds.

The model follows Jai: metadata is ordinary data, readable at creation time and at run time with the same code.

```sss
Selbst || #import "std/selbst.sss".

Zeige || (s | *konst Selbst/Symbol)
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
- It accepts a type, a routine, a `schablone`, a `variante`, a `vertrag`, a module, or a value. A value yields the symbol of its **static** type.
- Accepting every symbol is a special rule of this built-in routine; routines written in SSS cannot do it.
- The result is always `*konst Selbst/Symbol`, so it can be stored and passed to any routine.
- The same symbol gives the same pointer, across modules. Comparing pointers compares types. There is no separate value type for types.

---

## 3. `Symbol`

```sss
Symbol || schablone
{
    name        | Text.
    größe       | N64.     ## 0 if the symbol is not a type
    ausrichtung | N64.     ## 0 if the symbol is not a type
    marken      | []Text.
    art         | Art.
}
```

`Art` is one flat `variante`. It has entries for the basic types, `/Schablone`, `/Variante`, `/Feld`, `/Sicht`, `/Zeiger`, `/Routinentyp`, `/Routine`, `/Dyn`, `/Vertrag` and (from stage 4) `/Modul`. Field types, parameter types and element types are again `*konst Symbol`. The exact payloads are declared in `d/std/selbst.sss`.

### 3.1 What is described

| Symbol | Content |
|---|---|
| `schablone` | fields (name, type, offset, embedded by `mit`), methods, implemented contracts |
| `variante` | entries (name, discriminant, payload), methods, implemented contracts |
| array, slice, pointer | element or target type; length; `konst`, many-pointer. `Option[…]` is an ordinary `variante` |
| routine | parameters (name, type), results, variadic, foreign |
| `vertrag` | methods, associated types and constants, super contracts |
| module | its symbols |

Not included: routine bodies. Nothing can be **called** through metadata.

### 3.2 Generics

- `Info(Liste[G32])` describes the instance.
- `Info(Liste)` without type arguments is an error.
- In the symbol list of a module, uninstantiated generics appear with their name and the flag `generisch` only.

---

## 4. Creation time and run time

- `Info` works in `#!`, in the VM and natively.
- Only tables that are reachable (from `Info`, `Beliebig` or `*dyn`) become part of the program. `Info` of a module pulls in all its symbols.
- `Info` and helpers such as `Selbst/HatFeld(T; »id«)` are allowed in **dependent `#wenn` conditions**. This is an exception to `k/conditional-compilation.md` 9.3, which forbids calls there.

### 4.1 Switch `--ohne-sw`

- Creation-time use keeps working.
- Any use that needs metadata at run time is a compile error, never an empty table.
- The built-in constant `SELBSTWAHRNEHMUNG` (`Bool`) is false with the switch, so code can handle it with `#wenn`.

---

## 5. Values: `Beliebig`

- `Beliebig` (like Jai's `Any`) combines a pointer to a value with its `*konst Symbol`. Through it, fields and elements can be read and written.
- A `*T` converts to `Beliebig` on its own where `Beliebig` is expected, as for `*dyn`: `Zeige(&punkt)`, also with `..Beliebig`. The `&` stays mandatory.
- Writing is only possible if the `Beliebig` was made from a mutable access.

### 5.1 Type behind `*dyn Vertrag`

The type behind a `*dyn Vertrag` can be queried at run time. The method table gets a pointer to the `Symbol`.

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

- Generating code, as in Jai, starting with `#einfügen` of a `Text` built at creation time. The representation of section 3 must be usable by it without change.
- Calling a routine through its metadata.
- Access to routine bodies.
- Values on marks (for example `#marke name »id«`).

---

## 9. Implementation Notes (stage 1)

- `Info` is declared as `Info || (?T | typ) -> *konst Symbol #eingebaut.`; the semantic analysis replaces the call (`q/spf/semantik_selbst.c`).
- The Ersteller fills the tables with ordinary IR: one global per symbol and a routine per table, called by `__selbst_init` from `__init` (`q/spf/senker_selbst.c`). Backends need nothing new.
- Field offsets and entry tags are taken from the declarations in `std/selbst.sss`, not hard-coded.
- `--ohne-sw` is checked on the IR before optimization: every `Info` in a routine reachable from the start routine, `__init` or an export is an error.
- `--check` runs the same check. The language server does not know the switch.

---

## 10. Open Details

To be settled when the stage is implemented:

- The routines of `Beliebig`.
- The order of symbols in a module list (source order is the obvious choice).
