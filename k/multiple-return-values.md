# Concept: Multiple Return Values (Register-Passing ABI)

**Status:** Designed (grilled)  
**Related Issues:** `sss-h9n` (#21 Multiple Return Values in Registers)

---

## 1. Overview & Goals

SSS supports **first-class multiple return values** on routines — serving both ergonomics (returning coordinates, `(quotient; rest)`, or Go/Odin-style `(wert; fehler)` pairs) and performance (passing return values directly in registers whenever target ABI capacity permits, avoiding heap or unnecessary stack-struct traffic).

---

## 2. Syntax

### 2.1 Routine Signatures

Multiple return types are enclosed in parentheses and separated by `;`, matching SSS's parameter list syntax. Return slots may be **unnamed** or **optionally named**:

```sss
## Unnamed multiple return values
Teile || (a | G64; b | G64) -> (G64; G64)
{
    ergo a : b; a % b.
}

## Named multiple return values; a result may have a default (as in Jai)
LeseDatei || (pfad | Text) -> (daten | []N8 = {}; fehler | Option[IoFehler] = /Nichts)
{
    wenn pfad/Länge() == 0
    {
        ## Named return: sets `fehler`, `daten` keeps its default
        ergo fehler = /Etwas(/NichtGefunden).
    }

    ## ...
    ergo daten = puffer.
}
```

A name is documentation and the key for `ergo name = …`. It is **not a variable** inside the routine; the body declares its own variables. A default (`name | Typ = wert`) follows the type and must be known at creation time, like a field default (`k/memory-safety-and-context.md` 2.1).

### 2.2 Returning Values (`ergo`)

Three forms of `ergo` are valid in a multi-return routine:
1. **Positional:** `ergo a; b.` — supplies the return slots in order. Trailing slots may be left out if they have a default.
2. **Named assignment return** (requires named return slots): `ergo fehler = /Etwas(/Ungültig).` or `ergo daten = buf; fehler = /Nichts.` — sets the named slots; every other slot takes its default.
3. **Bare `ergo.`**: returns the defaults of all slots (every slot needs one).

A slot that `ergo` leaves out and that has no default is an error, also for `G32`. A routine whose slots all have a default may end without `ergo`. Named and positional entries cannot be mixed in one `ergo`.

A single call that returns several values, as the only entry of `ergo` in a multi-return routine, **passes all of them on**: `ergo F().`, also in parentheses or with `oder_ergo` (which removes the error slot). The call's values fill the slots from the front with compatible types; slots behind them need a default, and more values than slots is an error. In a routine with a single result, `ergo F().` takes the first value.

### 2.3 Call-Site Destructuring & Discarding

```sss
## Bind all return values
q; r |= Teile(17; 5).
daten; fehler |= LeseDatei(»config.txt«).

## Explicit types
q | G64; r | G64 = Teile(17; 5).

## Discard unwanted slots with `*` wildcard
daten; * |= LeseDatei(»config.txt«).
```

**Assign and declare in one binding (`sss-6mhq`).** The operator at the end holds for every target that has no mark of its own. A mark belongs to one target:

```sss
x =; y |= F().          ## assign x, declare y (type inferred)
y |; x = F().           ## declare y, assign x
x; y | N32 = F().       ## assign x, declare y with a type
x; y ||= F().           ## assign what exists, declare the rest
```

- A type marks only its own target as new. Before `sss-6mhq` one typed target made all targets declarations.
- `||=` assigns every visible local variable of the routine, also one of an outer block, and declares the other names. Go's `:=` looks only at the same block and silently shadows an outer variable; `||=` never does.
- `||=` is error E0058 if no target is new, if a name is a parameter, `für` element, pattern name or constant of the routine, or if it is a variable outside the routine. A mark (`x =` or `x |`) states the intent.
- `x; y |= F().` still declares both, so in an inner block it shadows an outer `x`.
- At file level (`sss-hndk`) every new name is a global variable, initialized together with the single declarations: in source order, but a variable that another initial value needs comes first (`sss-0npp`). Targets that are only assigned (`x =; y |= F().`) get their value with the other file-level assignments, before the body of `Ausführen` (in a module: when it starts, `sss-aaxh`): a hidden variable holds it until then. `x; y ||= F().` is error E0058 if `x` is already a global variable. A binding without a new name stays an ordinary statement.
- Assignments are resolved before declarations: in `{ x =; x |= F(). }` the first `x` is the outer one.

**Fields and elements as targets (`sss-kb6g`).** Besides names and `*`, a target can be any place that a single assignment accepts:

```sss
p/x; y |= F().          ## assign the field, declare y
f[0]; f[1] = F().       ## assign two elements
*z; k/werte[i] ||= F(). ## error E0058: nothing is new; write '='
```

- A place already exists, so it is always assigned, also under `|=` and `||=`. A declaring mark on it (`p/x |`, `p/x | T`) is error E0058, and so is `|=` or `||=` if no target is new.
- A name that `mit p.` makes visible stands for its field and can be a target too.
- All places, including their indices, are evaluated from left to right **before** the call; the values are written after it, from left to right. In `i; f[i] = F().` the index is the old `i`. With `oder_ergo` nothing is written if the call fails.
- Returned structs arrive by address, which may point into a target (`a; b = Tausche(&a; &b).`). The lowering copies every struct that is written after an already existing target, so the targets never influence each other.

### 2.4 Error Propagation Shorthand (`oder_ergo`)

For Odin-style `(wert; fehler)` error handling, an optional propagation postfix `oder_ergo` may short-circuit when the trailing `Option[E]` slot is `/Etwas(f)`. The remaining slots of the routine it leaves take their default, otherwise null. If null is no valid value for such a slot (`*T`, `[*]T`, `*dyn`, routine values), it needs a default or `oder_ergo` is an error:

```sss
daten |= LeseDatei(pfad) oder_ergo.
```

*(Desugars to checking the trailing error slot and returning it via `ergo` if non-`/Nichts`.)*

---

## 3. Type System & SSA-IR Representation

- **Not a hidden struct hack in the AST:** A routine's return type carries an explicit list of `N >= 0` return types (with optional names). Single-value returns are the `N = 1` case; `EINHEIT` is `N = 0`.
- **SSA-IR (`q/spf/ir.h`):**
  - `IR_OP_AUFRUF` produces `N` SSA result values (or a multi-result tuple unpacked via `IR_OP_ERGEBNIS(call_id, index)`).
  - `IR_OP_ERGO` accepts `0..N` operands matching the routine's return signature.
  - The IR verifier (`spf_ir_modul_prüfen`) verifies exact count and type compatibility at every `ergo` and call site.

---

## 4. Register-Passing ABI (VM & Native Backends)

- **Bytecode VM (`q/spf/vm.c`):** Return values are placed directly into consecutive return register slots in the caller's frame (e.g., up to 8 scalar/pointer registers without heap or stack-frame allocation).
- **Native Backends (`sss-3yu.5`):**
  - Small/scalar return values are passed in hardware return registers following an internal fast calling convention (e.g., `RAX, RDX, RCX, R8` on x86-64; `X0..X7` on ARM64; `XMM0..XMM3` for floats).
  - Only values exceeding the register budget (or oversized aggregates) spill to a hidden caller-allocated `sret` buffer.
  - External C FFI routines (`extern`/`fremd`, `sss-uaw`) strictly adhere to the platform C ABI (single return value).

---

## 5. Routine types with several results (`sss-h1a`)

```sss
Wende || (f | (G32; G32) -> (q | G32; r | G32)) -> (G32; G32) { ergo f(17; 5). }
```

- All results belong to the type: count and representation of every slot have to match. Names in the type only describe; two types that differ in names are the same. A default (`r | G32 = 0`) is an error in a type, it belongs to the routine.
- `-> (G32) -> G32` still returns a routine: a list is only read when no `->` follows the closing parenthesis.
- Binding, `oder_ergo` and `ergo f(…)` read the results from the routine type, so a call through a value behaves like a direct one. The IR uses `AUFRUF_INDIREKT` plus `ERGEBNIS`, as for a direct call.
- `fremd (…) -> (A; B)` and C callbacks with several results are E0046.

---

## 6. Compiler Impact Summary

- **Parser & AST (`q/spf/syntax.c`, `q/spf/asb.h`):** Parenthesized multi-return list `-> (T1; T2)` with optional `name | Typ`; multi-operand & named `ergo`; multi-target binding `a; b |= ...` with `*` discard and a kind per target (`SYN_bindung_art_e`); optional `oder_ergo`.
- **Semantics (`q/spf/semantik.c`, `q/spf/datentyp.h`):** Multi-return routine type signature with the default of each slot (`routine.rückgabe_standards`); named slots are no variables; `ergo` checks that omitted slots have a default; call-site arity & type checks; `||=` and places (`SYN_bindung_ziel_t.ort`) are resolved per target in `q/spf/semantik_bindung.c`.
- **IR & VM (`q/spf/ir.h`, `q/spf/senker.c`, `q/spf/vm.c`):** Multi-value `IR_OP_ERGO` & call result extraction; register-slot return passing in the VM.
