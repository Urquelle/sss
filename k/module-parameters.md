# Concept: Module parameters (`#parameter`, `#programmparameter`) and local names (`#lokal`)

**Status:** Designed (grilled on 2026-12-20); all stages (`sss-by8.1` to `sss-by8.5`) implemented  
**Related Issues:** `sss-by8` (epic), `sss-by8.1` to `sss-by8.5`

---

## 1. Overview

A module declares parameters; whoever `#import`s it may set them. A second list, `#programmparameter`, holds for the whole program.

```sss
## liste.sss
#parameter (KAPAZITÄT | N64 = 128; Element | typ | Kern/Gleich = G32).
#programmparameter (PROTOKOLL | Bool = unwahr).
Kern || #import "std/kern.sss".

## main program
Punkt || schablone { x | G32; y | G32. }
L || #import "liste.sss" { /KAPAZITÄT = 64; /Element = Punkt; /PROTOKOLL = wahr }.
```

(`Punkt` needs an `impl` of `Gleich` to satisfy the bound.)

Generics already cover types and numbers per `schablone` or routine. Module parameters cover the file level, which generics cannot reach: `#wenn` around `#lade`, `#import` and `#bibliothek`, `#umgebung` fields, and fixed limits such as `JSON_TIEFE`.

---

## 2. Parameters per import (`#parameter`)

### 2.1 Declaration

- `#parameter (Name | Typ = default; …).` holds constants: `Bool`, numbers, `Text`, variants without payload (the same values as `Name || expression.`).
- `Name | typ = default` is a type parameter, `Name | typ | Vertrag = default` one with a bound (`∧` as in other bounds). An "implementation" is passed as a type that satisfies the contract. Routines and modules are not parameters.
- **Every parameter has a default.** Each file therefore stays loadable, checkable and fully usable in the language server on its own.
- A default may use constants and types of the module, `#!` and other parameters (`KNOTEN | N64 = TIEFE * 2`). A cycle is an error.
- At most one list per file and directive, at file level, not inside `#wenn`.

Inside the module a parameter behaves like a constant (`TIEFE || 128.`) or a type alias, so it works in `#wenn`, array lengths and `#!`.

### 2.2 Passing arguments

- `#import "file" { /Name = value; … }`, named only, with or without a module name in front. An unknown name is an error that lists the existing parameters.
- The left name belongs to the target, the right side is evaluated in the importer. Forwarding is `B || #import "b.sss" { /TIEFE = TIEFE }`.
- Types declared in the importing file itself are allowed. If such a type depends on the imported module, this is an error that shows the cycle. Bodies of its methods do not count, they may use the module.
- **`#lade` takes no arguments**; the diagnostic points to `#import`. A file with `#parameter` can still be `#lade`d: its parameters are then ordinary constants and types with their default values. They do not become parameters of the loading module. If `std/wieland.sss` should offer `DOCK_MAX_FELDER`, it has to declare that parameter itself.
- **`#lade` next to `#import` of the same file:** if an unnamed `#import` without arguments already brings the file in, directly or through other modules, the module's declarations are used and the `#lade` adds nothing. An `#import` with arguments is a separate instance, so its names clash with those of the `#lade` (E0015).

### 2.3 Instances

- Two imports of a file give the same module if all parameter values are equal after filling in the defaults. Stating a default explicitly makes no difference.
- Different values give separate modules with their own types, global variables and code.
- `#umgebung` fields stay shared by the whole program: the same name with different types in two instances is an error, as today.
- An import cycle is detected by path alone, so it stays an error even if the arguments differ.

### 2.4 Checking

- The bound is checked first, at the import.
- The body is checked **per instance with the concrete types**. This differs from generic routines, which are checked at their definition with an opaque `T` (`k/polymorphism.md`, section 2.6). A file on its own is checked with its defaults.
- Consequence: a module with `Element | typ = G32` may use `+` by accident; this only shows when someone passes `Text`. Diagnostics in a body therefore name the instance and the place of the import.
- `#lade`, `#import`, `#bibliothek`, `#einbetten` and `#umgebung` are allowed in `#wenn` branches that depend on a module parameter, because the parameters are known before conditions are resolved. The ban for dependent branches in generics (`k/conditional-compilation.md`, section 7) is unchanged.

### 2.5 Contract identity

The contract of a bound must be the same declaration for both sides, so it must come from a file that both `#import`. If each side `#lade`s the file, these are two different contracts (E0041 today). The diagnostic recognizes this case and names both inclusions, for type parameters and for the bounds of generics.

`Speicherwirt` used to be declared in `std/speicher.sss`, which is usually `#lade`d. It is now in `std/kern.sss`, so that `Wirt | typ | Speicherwirt` is usable (`sss-by8.5`); programs import `std/kern.sss` for the name. The fields `umgebung/speicherwirt` and `umgebung/temp_speicherwirt` still appear only with `std/speicher.sss`, which gives them their default. Making equal declarations identical across all modules was rejected: with parameters the same file is supposed to yield different types.

---

## 3. Program parameters (`#programmparameter`)

```sss
#programmparameter (PROTOKOLL | Bool = unwahr).
```

- Constants only. A type from the main program would make every module wait for it.
- Declared like `#parameter`. A name that occurs in both lists of a file is an error. The importer passes both kinds in the same block.
- Only the **main program** may set them, that is the root file with everything it `#lade`s. Setting one in an imported module is an error.
- The value belongs to the declaring file and holds wherever that file occurs: in all instances, and in every module that `#lade`s it. The order of imports does not matter.
- Setting the same value twice is fine; two different values in the main program are an error that names both places.
- They are not part of the instance key of section 2.3.

### 3.1 Setting from outside

```sss
bank/SetzeProgrammparameter(»std/json.sss«; »PROTOKOLL«; »wahr«).
```

- The value is source text, so one routine covers every kind of constant (`»/Warnung«`). The file is stated because two modules may use the same name.
- Allowed only before `Erstellen`; later it is a run-time error, like other settings.
- The command line has the same switch: `--programmparameter std/json.sss:PROTOKOLL=wahr`.
- An unknown parameter, or a file that is not part of the program, is an error of the build.
- The file is looked up like in an `#import` of the main program: next to it, then from the working directory, then in the library. The value may use nothing from the program: literals, operators and `/Eintrag`.
- Precedence: workbench or command line, then main program, then default. An outer value replaces that of the main program without a message.

---

## 4. Local names (`#lokal`)

Everything a module declares is visible to importers. `#lokal` takes single names out. What a module imports is never visible to them, with or without a name (`sss-by8.10`).

```sss
#lokal PUFFER || 4096.

#lokal
{
    FELD_ART   || 0.
    FELD_PHASE || 1.
}

#parameter (#lokal TIEFE | N64 = 128; Element | typ = G32).
```

- Stands in front of the declaration, or in front of a block that opens no scope (as with `#wenn`).
- File level only: constants, types, contracts, routines, global variables, `fremd` areas, parameters. Fields and methods cannot be local.
- Routines in a local `fremd` area are not local themselves: whoever sees the area sees its routines.
- **The boundary is the module, not the file.** All files joined by `#lade` see the name; only `#import` holds it back. The standard library is therefore imported; `#lade`ing one of its files from outside is a warning (E0060).
- An `#import` without a name does not copy local names.
- An `#import` belongs to the module it stands in. There is deliberately no way to pass names on: an importer that needs `Option` imports `std/kern.sss` itself. `#lokal` in front of an `#import` is an error. A type alias (`Fehler || typ = Kern/Fehler.`) is a declaration of the module and therefore visible.
- Access from outside reports that the name is local in that module, with its declaration, not "unknown".
- `#lokal` and `#export` may be combined: visible to C, not to importers.
- Parameters are names like any other: readable from outside (`L/KAPAZITÄT`) and copied by an import without a name, unless they are `#lokal`. A local parameter can still be set; `#lokal` only blocks reading.

### 4.1 Local types in visible signatures

A type declared `#lokal` must not appear where an importer could get hold of it. This is an error at the declaration in the module, also when the file is checked alone:

- parameters and returns of visible routines, methods and contracts, including bounds;
- fields of a visible `schablone`, `vereinigung` or `variante`, also behind pointers;
- targets of visible type aliases, and types of visible global variables.

Only the type's own declaration counts. `-> Kern/Option[G32]` is fine although importers do not see the import name `Kern`. The price is that helper types in fields of a visible `schablone` cannot be hidden. Loosening this later breaks no code; tightening it would.

---

## 5. Compiler Impact

- **Lexer & Parser:** directives `parameter`, `programmparameter` and `lokal`; an optional initializer block after the file name of `#import`, whose values may be type notations; `#lokal` as prefix, block and inside parameter lists.
- **Modules (`q/spf/modul.c`):** the cache key becomes path plus normalized parameter values; the cycle check keeps using the path.
- **Order:** imports are registered before the declarations of the importer (`sem_importe_registrieren` in `q/spf/semantik.c`). Arguments that use declarations of the importer need deferred imports, similar to the resolution rounds of `#wenn` (`q/spf/bedingt.c`). Program parameters must be collected before the first module is analysed.
- **Names:** IR and object symbols, diagnostics, `ModulGeladen` and the inspector must tell instances of one file apart.
- **Language server:** a module file is shown with its defaults; names in the `#import` block resolve to the parameters (hover, definition, references, rename, completion).

### 5.1 Notes on stage 1

- Each parameter is a constant declaration (`AST_KNOTEN_DEKLARATION_KONSTANTE` with `ist_parameter`) with its own place in the source, so the resolution rounds of `#wenn` evaluate it like `Name || …` and check it against the declared type.
- The importer evaluates its arguments in those rounds (`bed_import_auswerten`). `q/spf/modul_parameter.c` turns every value back into a literal at the same place and puts it where the default stood; type and range are then checked by the module, with diagnostics at the argument. An argument with a fixed type (`G32(5)`) must fit like in a variable declaration. `/Eintrag` is passed on unevaluated, because only the module knows the type.
- The key of an instance is `path{NAME=value;…}` from the arguments; IR and object symbols contain it. After resolution all values, defaults included, are compared with the existing instances of the file; an equal one replaces the new one. The second file is still parsed once for that.
- A built-in type name in the list and in conversions (`N64(x)`) no longer counts as a dependency of a constant. Otherwise `TIEFE | N64 = 4` would depend on every `impl … für N64` of the module.
- Equally named types of two instances have separate vtables; before, two modules with the same type and contract name shared one.
- In metadata (`sss-by8.6`, `sss-by8.11`) an instance is called like its file plus the arguments of its shortest import: `liste{KAPAZITÄT=64}`, and `liste` if one import passes none. The zone of the module holds its path and all values as a text without addresses (`SEM_zone_t.modulkennung`); it is part of the key of every type declared there, so each instance has its own tables. The same holds for two modules that `#lade` one file (`sss-by8.12`). `#wenn` and `#anpassen` use it to recognize a type of the main program in their small program (`sem_gleiche_deklaration`).

### 5.2 Notes on stage 2

- A type parameter is a type alias declaration with `ist_parameter`, its bounds and the place of its argument. The passed `SEM_datentyp_t` is the importer's own; it is never copied or looked up again (`q/spf/semantik_import.c`).
- Whether an argument is a type is decided by the parameter list of the target file, which is lexed for this before the import. The syntax alone is ambiguous: `Punkt` could be a constant.
- Imports with type arguments are deferred until the declarations of the importer are registered. What a type needs is collected from the names in its tokens, without method bodies: its declarations, its `impl`, and other deferred imports, which run first. These parts are prepared early; the normal passes skip them.
- The module receives the `impl` of the passed type and of all types reachable from it, as far as they stand in the same unit as the type. Other `impl` stand with the contract, and the module only knows them if it imports that contract. The bodies stay with the importer.
- Constants and `#wenn` of the module may call methods of the passed type (`sss-by8.7`, `q/spf/bedingt_geber.c`). They run in a separate program in which those bodies are still unchecked:
  - The first run is the ordinary one. If it stops at a method without a body, or if a type and a bound or two types do not match, it runs a second time. In that run the importer is read again as a small module, with the passed types, their `impl` and everything their bodies name; it is fully checked, and the type parameters get their types from there. If the second run does not help, the messages of the first one stay.
  - Only bodies whose method name is called somewhere are checked. A call without a name (`für`, `==`) or from another module shows up only when it runs; that body is then added and the run starts over.
  - A body that needs the very module being built, or that has an error, gets no body. It stops with its own message when it is called: `»X/W« benutzt »M«, und dieses Modul entsteht gerade erst`. Otherwise it does no harm, so methods may use the module as long as no constant calls them.
  - A nested importer (a module that passes its type on, or two modules whose types need each other) is read from the complete importer, not from the partial one. Values and failures are kept per instance in `SPF_modul_speicher_t.geber_werte`; without that the work multiplied with every module. A failure only counts while the same imports are running, because a cycle is one only from the inside.
  - Both runs share the modules they import without arguments (`sss-ehmn`, `k/conditional-compilation.md` section 9.4).
  - In a dependent `#wenn` of a generic routine in the module, the type parameters of the module come from its importer and those of the routine from its caller; both are built if needed (`sss-by8.14`).
  - The usual rules for compile-time code hold: no foreign code.
- The key of an instance contains the name of the type. Different types of the same name get `~2`, `~3`, because the key is part of the IR names and must not contain addresses. Whether two imports agree is decided by the identity of the types.
- If a bound is violated, only this error is reported, not those in the body.
- `umgebung` exists before the deferred imports, for defaults like `= umgebung/speicherwirt`. Fields whose type comes from such a module are added afterwards.
- Generic `impl` instances are now unique per template and type across modules. Before, module and importer each made one, and a method of a contract became ambiguous.

### 5.3 Notes on stage 3

- The values live in a table of the `SPF_schöpfer_t`, one entry per declaring file (canonical path) and name. They are read at a single place, where the constant is evaluated (`bed_konstante_auswerten`), so every instance and every `#lade` gets them.
- Before the first module exists, a preliminary pass (`bed_programmparameter_vorziehen` in `q/spf/bedingt.c`) evaluates the arguments of the main program with a module store, semantics and diagnostics of its own; only the values remain. An argument may be computed with a module that reads the parameter itself, so the pass repeats until no value changes, at most four times. After that it is reported as a cycle.
- An `#import` inside `#wenn` counts as well. Conditions that need nothing from the program are decided first, so that the import is known before the first module. If a condition depends on a module that has already read the parameter, setting another value is a cycle.
- An import whose only arguments are program parameters is treated like one without arguments, also next to a `#lade` of the same file (section 2.2).
- "Main program" means the root file with all files it `#lade`s, in a workbench all its sources.

### 5.4 Notes on stage 4

- `ist_lokal` is a flag on declaration and symbol. Local names stay in the zone of their module, because bodies of generic declarations are checked by the importer and must still find them. Lookups for `Modul/Name` go through `sem_modul_symbol` (`q/spf/semantik_lokal.c`), which hides them.
- The places that report an unknown name first ask whether it is local in the module, or in one of the modules imported without a name (`sem_lokalen_namen_melden`, E0059).
- All overloads of a name are local or none. A mix is an error.
- Two files of a module may import the same file under the same name.
- `impl` and fields of `#umgebung` cannot be local, neither can `#lade`. In front of a whole parameter list `#lokal` is an error; it stands before the single name.
- Section 4.1 is checked on the type notations in the source, so the message points at the name and generic declarations need no instance. Where no notation exists (`x |= …`, `Name || …`), the determined type counts. A local alias is only another name: its target counts. Methods of a local type are not visible, whatever they use, and a visible type may implement a local contract.
- A file that is `#lade`d and also imported without a name in the same unit counts as imported (section 2.2). Its local names are then not visible there. What a module imports itself does not count: a `#lade` next to it takes effect.
- `#import` copies the names marked as local (`ist_lokal_eingebunden`). If a module overloads an imported name, the imported routines stand first in the chain and `spf_sem_symbol_eigenes` skips them, so importers see only the module's own. Routines of the same name from several modules join one chain (`k/overloading.md` 2.1). The message for a missing name states the `#import` line for library files.
- Default methods of a contract are analysed in the scope of the contract's module, because they may use names the implementing module does not see.
- A constant or condition is evaluated in a small program of its own. An `#import` without a name joins it only if a name is neither built in nor declared in the file, or if a method is called whose `impl` may come from a module (`bed_braucht_importe`, `q/spf/bedingt.c`). Otherwise every such constant would compile all imported modules again.

---

## 6. Stages

1. `sss-by8.1`: `#parameter` with constants, arguments at `#import`, instances, diagnostics, language server; `JSON_TIEFE` in `std/json.sss` as first real use.
2. `sss-by8.2`: type parameters with bounds, with types from other modules and the importer's own, `T == U` and `T | Vertrag` in `#wenn`. Depends on 1.
3. `sss-by8.3`: `#programmparameter`, workbench and command line. Done.
4. `sss-by8.4`: `#lokal`, also inside a parameter list. Done.
5. `sss-by8.5`: move `Speicherwirt` to `std/kern.sss`. Done.

---

## 7. Acceptance Criteria

- Every form in sections 2 to 4 works in the VM and natively.
- Own diagnostics for: unknown parameter, missing default, value of the wrong type, arguments at `#lade`, violated bound, contract from two inclusions, cycle through an argument, program parameter set by a module, two different values for a program parameter, access to a local name, local type in a visible signature.
- Existing code that passes no arguments behaves as before.
- Each stage brings tests, an example in `d/` and updated documentation.
