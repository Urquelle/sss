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
Teile || (a | g64; b | g64) -> (g64; g64)
{
    ergo a : b; a % b.
}

## Named multiple return values (auto zero-initialized on entry)
LeseDatei || (pfad | text) -> (daten | []n8; fehler | Option[IoFehler])
{
    wenn pfad/Länge() == 0
    {
        ## Named return: sets `fehler`, leaves `daten` at its zero-initialized value
        ergo fehler = /Etwas(/NichtGefunden).
    }

    ## ...
    ergo daten = puffer.
}
```

### 2.2 Returning Values (`ergo`)

Three forms of `ergo` are valid in a multi-return routine:
1. **Positional:** `ergo a; b.` — supplies every return slot in order.
2. **Named assignment return** (requires named return slots): `ergo fehler = /Etwas(/Ungültig).` or `ergo daten = buf; fehler = /Nichts.` — sets the named slot(s); any omitted named slot retains its current value (default zero-initialized on function entry).
3. **Bare `ergo.`** (when all return slots are named): returns the current values of all named return variables.

### 2.3 Call-Site Destructuring & Discarding

```sss
## Bind all return values
q; r |= Teile(17; 5).
daten; fehler |= LeseDatei(»config.txt«).

## Explicit types
q | g64; r | g64 = Teile(17; 5).

## Discard unwanted slots with `*` wildcard
daten; * |= LeseDatei(»config.txt«).
```

### 2.4 Error Propagation Shorthand (`oder_ergo`)

For Odin-style `(wert; fehler)` error handling, an optional propagation postfix `oder_ergo` may short-circuit when the trailing `Option[E]` slot is `/Etwas(f)`:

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

## 5. Compiler Impact Summary

- **Parser & AST (`q/spf/syntax.c`, `q/spf/asb.h`):** Parenthesized multi-return list `-> (T1; T2)` with optional `name | Typ`; multi-operand & named `ergo`; multi-target binding `a; b |= ...` with `*` discard; optional `oder_ergo`.
- **Semantics (`q/spf/semantik.c`, `q/spf/datentyp.h`):** Multi-return routine type signature; named return local variables auto-zero-initialized in routine scope; call-site arity & type checks.
- **IR & VM (`q/spf/ir.h`, `q/spf/senker.c`, `q/spf/vm.c`):** Multi-value `IR_OP_ERGO` & call result extraction; register-slot return passing in the VM.
