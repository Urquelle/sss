# Konzept: Vereinigungen (`vereinigung`)

**Status:** Entworfen & abgestimmt (2026-12-15)  
**Verknüpftes Issue:** `sss-8zx`  
**Baut auf auf:** [variante-and-weiche.md](variante-and-weiche.md), [ffi.md](ffi.md), [memory-safety-and-context.md](memory-safety-and-context.md), [introspection.md](introspection.md)

---

## 1. Motivation & Abgrenzung zu `variante`

- **`variante`** bleibt der typsichere Summentyp mit Kennzahl (Tag) und erschöpfendem `weiche`.
- **`vereinigung`** definiert eine **rohe Speicherüberlagerung ohne Kennzahl** (wie `union` in C): alle Felder beginnen an Versatz `0` und teilen sich denselben Speicher.
- **Hauptanwendungsfälle:**
  1. **C-FFI:** Exakte Darstellung von C-Unions (z. B. `XEvent`, D3D12-Deskriptoren, Win32/Vulkan) und echte `union`-Ausgabe in `--dekl`.
  2. **Bit-Uminterpretation & kompakte Layouts:** z. B. `D32` ↔ `N32`, `Farbe` (`{ r; g; b; a }` ↔ `N32`) oder Summentypen mit extern verwaltetem Tag.

---

## 2. Syntax & Deklaration

Schlüsselwort **`vereinigung`** (Kategorie `SPF_WORT_TYPDEKLARATION`):

```sss
ZahlBits || vereinigung
{
    ganz  | N32.
    komma | D32.
    bytes | [4]N8.
}

Speicher[T; U] || vereinigung
{
    a | T.
    b | U.
}
```

- Unterstützt Generics (`[T; N | N64]`), `#marke` an der Vereinigung und an Feldern, Mehrfach-Deklarationen (`a, b | T.`) sowie `#wenn` im Rumpf.
- **Keine Feldstandards** (`x | G32 = 5.` ist in `vereinigung` ein Fehler, wie bei `variante`).
- **`mit`-Einbettung:**
  - `vereinigung` in `schablone` (`mit daten | EreignisDaten.`) bildet C-Structs mit anonymer Union ab (`ereignis/taste`).
  - `schablone` oder `vereinigung` in `vereinigung` (`mit xy | Vek2Felder.`) bildet C-Unions mit anonymer Struct ab (`v/x`, `v/y` überlagert mit `v/e[0]`, `v/e[1]`).

---

## 3. Speicherlayout

Exakt C17-kompatibel (Win64 & SysV x86-64):
- Alle Felder haben **Versatz `0`**.
- **Ausrichtung:** `max(ausrichtung(feld_i))` (mindestens `1` bei leerer Vereinigung).
- **Größe:** `ausrichten(max(größe(feld_i)), ausrichtung)`.
- Direkte/indirekte Wert-Zyklen sind ein Fehler (`E0025`); Zyklen über `*T`, `[*]T`, `Option[*T]` sind erlaubt.

---

## 4. Konstruktion, Initialisierung & Feldzugriff

- **Kompositum-Literal:** nur benamt mit **höchstens einem Feld** oder leer (`{}`):
  - `{ /komma = 1,0 }` → gesamte Vereinigung wird zuerst genullt (`NULLEN`), dann wird das Feld an Versatz `0` geschrieben (deterministische Restbytes).
  - `{ /ganz = 1; /komma = 2,0 }` → Fehler.
  - `{ 1 }` (positional) → Fehler.
- **Standard-Initialisierung:**
  - `u | U.` und `{}` sind erlaubt, wenn **alle** Felder nullbar sind (`sem_datentyp_nullbar`). Andernfalls verlangt der Ersteller `{ /feld = wert }`, Zuweisung vor dem Lesen (lokale Variablen) oder `= undefiniert`.
- **Feldzugriff:** identisch zu `schablone` (`u/ganz`, `&u/bytes`, Auto-Deref über `*U`). Schreiben auf ein Feld überschreibt nur dessen Bytes ab Versatz `0`. Unveränderlichkeit wirkt wie bei `schablone`.

---

## 5. Speichersicherheit (Pragmatisches Modell)

- **Alle vollständigen Werttypen** sind als Felder erlaubt (außer `fremd typ` als Wert und `Umgebung`). `vereinigung` ist wie `fremd` selbst die sichtbare Low-Level-Grenze (kein `unsicher`-Block).
- Bestehende Null-Prüfungen beim Dereferenzieren von `*T` in `Debug`/`ReleaseSicher` bleiben wirksam.

---

## 6. Integration in das Sprachsystem

- **`impl`, Verträge & `*dyn`:** voll unterstützt.
- **`==` / `!=`:** kein eingebauter Vergleich; eigene Vergleiche über `impl Gleich`.
- **`weiche`:** kein destrukturierendes Feldmuster (kein Tag); Bindung, `*` und `sonst` funktionieren normal.
- **`mit`:** `mit u.`, `mit u/{a; b}.` und Parameter-`mit` funktionieren wie bei `schablone`.
- **`#ausgabe`:** dereferenziert niemals Felder; gibt Typname + rohe Hex-Bytes aus (`ZahlBits [00 00 80 3f]`, ab 32 Bytes mit `…` gekürzt).
- **`#!` (Erstellungszeit):** erlaubt als Rückgabewert, solange kein Feld Zeiger, Sicht, `*dyn` oder Routine enthält.
- **FFI (`fremd`) & C-Header (`--dekl`):** C-kompatibel wenn nicht leer und alle Felder C-kompatibel sind; Übergabe per Zeiger und als Wert nach Win64- und SysV-x86-64-ABI; `--dekl` erzeugt `typedef union Name { ... } Name;`.
- **Selbstwahrnehmung (`std/selbst.sss`):** `Art/Vereinigung | []Feldangabe.` (alle Felder mit `versatz == 0`); `HatFeld`, `FeldTyp`, `Länge` und `Feld` unterstützen `/Vereinigung`.
- **Shader (`hlsl.c`):** klare Diagnose (HLSL kennt keine `union`).
- **LSP:** Schlüsselwort- & Typ-Hervorhebung, Hover, Vervollständigung, Gehe-zu-Definition, Referenzen, Umbenennen.
