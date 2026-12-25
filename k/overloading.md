# Concept: Function and operator overloading

**Status:** Designed (2026-12-15) and implemented
**Related Issues:** `sss-59j`, `sss-71y` (built-in type on the left)
**Extends:** `k/contracts-impl-generics.md` section 2.2 (operator overloading through contracts)

---

## 1. Overview

Routines and methods with the same name may share a scope when their parameter lists differ
(**function overloading**). The operators `+ - * : %`, unary `-`, `== != < <= > >=` and the compound
assignments work on a `schablone` through contracts, now also with another type on the right
(**operator overloading**). There is no `operator` syntax: operators stay contracts.

## 2. Function overloading

### 2.1 What is an overload

- Free routines in one scope (a file, a module) and methods in **one inherent `impl`** (also a generic
  `impl[T]`) with the same name form a chain: `SEM_symbol_t.überladung_nächste`. Only the first
  member is in the name index of the zone; the others are reachable only through the chain.
- Parameter **types** tell them apart. The result, parameter names and defaults do not. The same
  parameter types twice is E0015 (»Bezeichner bereits vorhanden«).
- Not overloaded: `fremd` routines, `#export` routines, built-ins, generic (`?T`) routines and
  `impl Vertrag für Typ` methods (the contract fixes the signature). Those keep E0015.
- An `#import "…"` without a name copies the head symbol into the importer's zone; the chain is
  copied with it, so the importer may add overloads without changing the module. Two different
  modules defining the same name still clash.

### 2.2 Resolution (`q/spf/semantik_überladung.c`)

At a call the arguments are typed once without an expectation (their diagnostics are dropped; the
real check reports them again). Arguments whose type only the parameter gives (`{ … }`, `/Name(…)`,
`undefiniert`, `..folge`) fit every candidate. Then each candidate is viable when

1. the number of arguments is at most the number of parameters and the missing ones have defaults
   (a variadic last parameter takes any number from the fixed ones on), and
2. every argument is compatible with its parameter (`sem_typ_kompatibel_mit_dyn`, so widening and
   literal adaption apply as everywhere).

Among the viable ones the winner has the fewest *inexact* arguments, then the fewest filled-in
parameters (defaults count, a variadic parameter counts one). An argument is exact when its type
is the parameter type, or when it is a number without a type and the parameter is its natural type
(`1` → `G32`, `1,5` → `D64`). A tie is E0041 »mehrdeutig«; no viable candidate is E0041 »Keine
Überladung … passt«. Nothing is converted to make a call work.

The call is then analysed as for a single routine: `basis->symbol` and `basis->datentyp` are set to
the chosen member, so code generation needs no change.

### 2.3 Routines as values

An overloaded name that is not a call target needs the expected routine type
(`f | (D64) -> Text = Beschreibe.`); the member with exactly that signature is taken. Without
an expectation, or with none matching, it is E0041. Overloaded methods (`Punkt/Schiebe`) work the
same way.

### 2.4 Names in the IR

Members of a chain get their parameter types in the IR name, `Zeige(G32)`, `Zeige(D64;G32)` and for
methods `Punkt::Schiebe(*Punkt;D64)`, so the VM, the native backend and exports keep unique symbols.
Routines that are not overloaded keep their names.

## 3. Operator overloading

### 3.1 Same type on both sides

Unchanged: `Addierbar`, `Subtrahierbar`, `Multiplizierbar`, `Dividierbar`, `Gleich`, `Ordnung`, plus
the new `Modulierbar` (`%`, method `Modulo`) and `Negierbar` (unary `-`, method `Negiere(*ego) -> Ego`).

### 3.2 Another type on the right: contracts with a type parameter

```
MultiplizierbarMit[R] || vertrag
{
    Ausgabe | typ.
    MultipliziereMit || (*ego; andere | R) -> Ego/Ausgabe.
}
impl MultiplizierbarMit[D64] für Vek { … }       ## vek * 2,0
impl MultiplizierbarMit[Vek] für Vek { … }       ## vek * vek, result D64
```

`AddierbarMit`, `SubtrahierbarMit`, `MultiplizierbarMit`, `DividierbarMit`, `ModulierbarMit`
(methods `AddiereMit`, …), `GleichMit[R]` (`IstGleichMit -> Bool`) and `OrdnungMit[R]`
(`VergleicheMit -> G32`, compared with 0). The right operand is passed **by value**. The lookup is
the one `MitIndex[S]` uses: the contract name plus the type argument, a number without a type of
its own adapts to `R`. The homogeneous contracts keep their names; a generic contract cannot share
a name with a plain one.

Order for `a op b` with a `schablone` left: the `…Mit[R]` contract when the types differ, the
plain contract, then `…Mit[R]` with `R` equal to the left type. If nothing fits, the error names
the missing contracts.

A compound literal on the right (`p == { /x = 1 }`, `d + { /tage = 3 }`) has no type of its own. Its type is fixed
before it is analysed (`sem_operator_kompositum_typ`, `sss-aml`): the left type if the plain contract is implemented,
else the `R` of the only `…Mit[R]` whose `R` is a `schablone` or `vereinigung`. So omitted fields get their defaults and
short forms (`/Name`) work inside. The plain contracts take `*Ego`; any other type on the right is E0016.

### 3.3 Compound assignment

`a op= b` on a `schablone` or `variante` is rewritten in the semantic phase to `a = a op b`
(`sem_zusammengesetzte_zuweisung_umschreiben`). The target is evaluated twice and must therefore
be a name, field, index or `*pointer` made of such parts; anything else is an error.

### 3.4 A built-in type on the left (`sss-71y`)

```
impl MultiplizierbarMit[Vek] für D64 { … }       ## 2,0 * vek
impl[T] MultiplizierbarMit[Paar[T]] für T { … }  ## 2,0 * paar, 2 * paar
```

**Orphan rule.** `impl Vertrag[A] für Typ` is allowed when the contract, the target **or a type argument
of the contract** is declared in the module. Only the argument itself counts, not a type built from it
(`[]Vek`, `Option[Vek]`). Two modules cannot write the same `impl`: it names `Vek`, which the modules of
the contract and of the target type do not know.

**Lookup** (`sem_operator_eingebaut_links_versuchen`). It runs when the left type is not a `schablone`,
`vereinigung`, `variante`, pointer or generic parameter and the right one is a `schablone`, `vereinigung`
or `variante`. Among the `impl …Mit[R] für L` with `R` equal to the right type the best `L` wins: the left
type itself, then one it converts to without loss (`G32` → `D32`), in the order of declaration. An `L` that
fits only with loss is reported (E0016) instead of »no impl«. A number without a type of its own adapts to
`L`. If nothing fits, E0041 names the missing `impl`.

**Generic `impl`.** They are normally instantiated by their target type. Here the target is `D64` or `T`, so
the first type argument of the contract gives the parameters (`sem_impl_instanziieren` with `argument_von`).

**Code generation.** The method takes `*ego`, a scalar such as `2,0` has no address: the value goes into a
slot of its own, converted to `L` (`senker_operand_senken`; in shaders `hlsl_argument_ort`).

`std/mathe.sss` implements `vek * d32`, `d32 * vek` and `vek : d32` for `Vek2`, `Vek3`, `Vek4`, `Mat4` and `Quat`.

### 3.5 Limits

- A literal `{ … }` takes its type only from the left operand, so `2,0 * { /x = 1 }` is an error.
- `zahl *= vek` stays built-in arithmetic and is an error.
- Generic parameters (`T | Addierbar`) can use the contracts for the same type only.
- `∧`, `∨`, `¬`, the bit operators and `[]` (`MitIndex`) are unchanged.
