#ifndef __SPF_SCHLÜSSELWÖRTER_H__
#define __SPF_SCHLÜSSELWÖRTER_H__

// INFO: Kategorie eines Schlüsselwortes, u. a. für die Syntaxhervorhebung (sss --syntax)
typedef enum SPF_wort_kategorie_e
{
    SPF_WORT_BEDINGUNG,
    SPF_WORT_SCHLEIFE,
    SPF_WORT_SPRUNG,
    SPF_WORT_ANWEISUNG,
    SPF_WORT_TYPDEKLARATION,    // INFO: folgt auf 'Name ||'
    SPF_WORT_DEKLARATION,
    SPF_WORT_ZUSATZ,
    SPF_WORT_SELBST,
    SPF_WORT_DATENTYP,
    SPF_WORT_WAHRHEIT,
    SPF_WORT_KONSTANTE,
    SPF_WORT_NUR_DIREKTIVE,     // INFO: nur nach '#' ein Schlüsselwort
} SPF_wort_kategorie_e;

// INFO: einzige Quelle aller Schlüsselwörter: X(Name, Wort, Kategorie, auch nach '#' als Direktive)
#define SPF_SCHLÜSSELWÖRTER(X) \
    X(FINAL,            "final",            SPF_WORT_ANWEISUNG,      0) /* defer */ \
    X(FREMD,            "fremd",            SPF_WORT_DEKLARATION,    0) /* foreign block / opaque type */ \
    X(BIBLIOTHEK,       "bibliothek",       SPF_WORT_NUR_DIREKTIVE,  1) /* foreign library */ \
    X(ERWEITERUNG,      "erweiterung",      SPF_WORT_NUR_DIREKTIVE,  1) /* switch on a language extension */ \
    X(EXPORT,           "export",           SPF_WORT_NUR_DIREKTIVE,  1) /* export a routine as a C function */ \
    X(FÜR,              "für",              SPF_WORT_SCHLEIFE,       0) /* for */ \
    X(IMPORT,           "import",           SPF_WORT_NUR_DIREKTIVE,  1) /* import */ \
    X(LADE,             "lade",             SPF_WORT_NUR_DIREKTIVE,  1) /* include */ \
    X(PARAMETER,        "parameter",        SPF_WORT_NUR_DIREKTIVE,  1) /* module parameters */ \
    X(PROGRAMMPARAMETER, "programmparameter", SPF_WORT_NUR_DIREKTIVE, 1) /* parameters for the whole program */ \
    X(LOKAL,            "lokal",            SPF_WORT_NUR_DIREKTIVE,  1) /* keep a name inside its module */ \
    X(EINBETTEN,        "einbetten",        SPF_WORT_NUR_DIREKTIVE,  1) /* embed raw file bytes */ \
    X(PRÄGEN,           "prägen",           SPF_WORT_NUR_DIREKTIVE,  1) /* bake arguments into a routine */ \
    X(ANPASSEN,         "anpassen",         SPF_WORT_NUR_DIREKTIVE,  1) /* check or change the bound ? parameters */ \
    X(AUSGABE,          "ausgabe",          SPF_WORT_NUR_DIREKTIVE,  1) /* print */ \
    X(MIT,              "mit",              SPF_WORT_ANWEISUNG,      0) /* using */ \
    X(MARKE,            "marke",            SPF_WORT_NUR_DIREKTIVE,  1) /* anotation */ \
    X(VERTRAG,          "vertrag",          SPF_WORT_TYPDEKLARATION, 0) /* contract / interface */ \
    X(IMPL,             "impl",             SPF_WORT_DEKLARATION,    0) /* implementation block */ \
    X(DYN,              "dyn",              SPF_WORT_ZUSATZ,         0) /* dynamic dispatch trait object */ \
    X(EGO_TYP,          "Ego",              SPF_WORT_DATENTYP,       0) /* Self type */ \
    X(EGO,              "ego",              SPF_WORT_SELBST,         0) /* self receiver */ \
    X(WOBEI,            "wobei",            SPF_WORT_ZUSATZ,         0) /* where bounds */ \
    X(TYP,              "typ",              SPF_WORT_TYPDEKLARATION, 0) /* type alias / associated type */ \
    X(VARIANTE,         "variante",         SPF_WORT_TYPDEKLARATION, 0) /* enum / tagged union */ \
    X(VEREINIGUNG,      "vereinigung",      SPF_WORT_TYPDEKLARATION, 0) /* untagged union */ \
    X(WERT,             "wert",             SPF_WORT_SPRUNG,         0) /* block expression value */ \
    X(ALS,              "als",              SPF_WORT_ZUSATZ,         0) /* pattern whole-value binding */ \
    X(RAUS,             "raus",             SPF_WORT_SPRUNG,         0) /* break */ \
    X(ERGO,             "ergo",             SPF_WORT_SPRUNG,         0) /* return */ \
    X(ODER_ERGO,        "oder_ergo",        SPF_WORT_SPRUNG,         0) /* error propagation return */ \
    X(SCHABLONE,        "schablone",        SPF_WORT_TYPDEKLARATION, 0) /* struct */ \
    X(SOLANGE,          "solange",          SPF_WORT_SCHLEIFE,       0) /* while */ \
    X(SONST,            "sonst",            SPF_WORT_BEDINGUNG,      0) /* else */ \
    X(SPRUNG,           "sprung",           SPF_WORT_SPRUNG,         0) /* goto */ \
    X(WEICHE,           "weiche",           SPF_WORT_BEDINGUNG,      0) /* match */ \
    X(WEITER,           "weiter",           SPF_WORT_SPRUNG,         0) /* continue */ \
    X(WENN,             "wenn",             SPF_WORT_BEDINGUNG,      1) /* if, #wenn */ \
    X(EINFÜGEN,         "einfügen",         SPF_WORT_NUR_DIREKTIVE,  1) /* insert generated code */ \
    X(CODE,             "code",             SPF_WORT_NUR_DIREKTIVE,  1) /* code as a value */ \
    X(FEHLER,           "fehler",           SPF_WORT_NUR_DIREKTIVE,  1) /* compile error */ \
    X(EINGEBAUT,        "eingebaut",        SPF_WORT_NUR_DIREKTIVE,  1) /* builtin routine */ \
    X(PROZESSOR,        "prozessor",        SPF_WORT_NUR_DIREKTIVE,  1) /* instruction set a routine requires */ \
    X(WAHR,             "wahr",             SPF_WORT_WAHRHEIT,       0) /* true */ \
    X(UNWAHR,           "unwahr",           SPF_WORT_WAHRHEIT,       0) /* false */ \
    X(NICHTS,           "nichts",           SPF_WORT_KONSTANTE,      0) /* unit value */ \
    X(KONST,            "konst",            SPF_WORT_ZUSATZ,         0) /* read-only qualifier */ \
    X(UNDEFINIERT,      "undefiniert",      SPF_WORT_KONSTANTE,      0) /* explicit uninitialized opt-out */ \
    X(UMGEBUNG,         "umgebung",         SPF_WORT_SELBST,         1) /* implicit execution context */ \
    X(ANNAHME,          "annahme",          SPF_WORT_ANWEISUNG,      1) /* runtime safety assertion, #annahme at creation time */ \
    X(UNERREICHBAR,     "unerreichbar",     SPF_WORT_ANWEISUNG,      0) /* unreachable panic */

// INFO: erzeugt die Konstanten SCHLÜSSELWORT_<Name>
#define SPF_SCHLÜSSELWORT_KONSTANTE(NAME, WORT, KATEGORIE, DIREKTIVE) \
    static char* const SCHLÜSSELWORT_##NAME = WORT;
SPF_SCHLÜSSELWÖRTER(SPF_SCHLÜSSELWORT_KONSTANTE)
#undef SPF_SCHLÜSSELWORT_KONSTANTE

#endif
