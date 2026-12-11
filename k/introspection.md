# Concept: Introspection (Selbstwahrnehmung)

**Status:** Designed (grilled on 2026-12-11); stages 1 to 3 implemented  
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

`Selbst/Beliebig` (like Jai's `Any`) combines a pointer to a value with its `*konst Symbol`.

```sss
Beliebig || schablone #eingebaut
{
    daten        | konst [*]konst N8.
    typ          | konst *konst Symbol.
    veränderlich | konst Bool.
}
```

- A `*T` converts to `Beliebig` on its own where `Beliebig` is expected, as for `*dyn`: `Zeige(&punkt)`, also with `..Beliebig`. The `&` stays mandatory.
- A `Beliebig` cannot be forged. Its fields are read only, there is no literal for it, and it cannot be embedded with `mit`. Whole values can be copied.

### 5.1 Writing

There is **one** type, not a writable and a read-only one. `veränderlich` is false if the pointer it came from was `*konst`. Reading is always possible; writing needs `AlsVeränderlich`, which aborts on a `konst` value. Two types would find the mistake at creation time but double every access routine. `konst` on a `Beliebig` itself could not carry this, as it does not reach through pointer fields (`sss-90s`).

What is reached from a `Beliebig` (field, element, pointer target) is writable only if the outer one is and the field, slice or pointer on the way is not `konst`.

### 5.2 Routines

| Routine | Result |
|---|---|
| `Als(T; w)` | `*konst T`; aborts if `w/typ` is not `T` |
| `AlsVeränderlich(T; w)` | `*T`; also aborts if the value was `konst` |
| `Länge(w)` | number of fields or elements |
| `Feld(w; i)` | field of a `schablone`, or of the payload of the active entry of a `variante` |
| `Element(w; i)` | element of an array or slice |
| `Ziel(w)` | what a pointer points to |
| `AktiverEintrag(w)` | index of the active entry in `/Variante` |
| `AlsGanzzahl(w)`, `AlsDezimalzahl(w)` | the number as `G128` or `D64` |
| `Dahinter(d)` | a `Beliebig` for the object behind a `*dyn` |

A wrong kind, a wrong type or an index out of range aborts, like a bounds check; there is no `Option` result, since `Option` is not built in. A program that is unsure compares `w/typ` or looks at `w/typ/art` first. Changing the active entry of a `variante` is not possible yet (`sss-2e7.5`).

### 5.3 Type behind `*dyn Vertrag`

`Selbst/Info(d)` keeps describing the static type `*dyn Vertrag`. `Selbst/Dahinter(d)` gives the object: its `typ` is the type behind, and the routines above give access. A `*dyn` does not convert to `Beliebig` on its own.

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

## 10. Implementation Notes (stage 3)

- Almost all routines of `Beliebig` are SSS code in `std/selbst.sss`. The compiler adds only the conversion from `*T`, `Dahinter`, and `Umdeuten`, an unchecked cast that only this module may call.
- `Dahinter` needs no change to method tables or backends: at the call site the table pointer is compared with the table of every `impl` of the contract. Without a `Dahinter` in the program no tables are created for those types.
- `Symbol` carries `kennzahl_größe` and `kennzahl_vorzeichen` for `AktiverEintrag`; `Feldangabe` and `/Feld` carry `konstant`.

---

## 11. Open Details

To be settled when the stage is implemented:

- The order of symbols in a module list (source order is the obvious choice).
