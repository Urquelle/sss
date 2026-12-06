#ifndef __SPF_SCHLÜSSELWÖRTER_H__
#define __SPF_SCHLÜSSELWÖRTER_H__

static char* const SCHLÜSSELWORT_FINAL     = "final";      // INFO: defer
static char* const SCHLÜSSELWORT_FÜR       = "für";        // INFO: for
static char* const SCHLÜSSELWORT_IMPORT    = "import";     // INFO: import
static char* const SCHLÜSSELWORT_LADE      = "lade";       // INFO: include
static char* const SCHLÜSSELWORT_AUSGABE   = "ausgabe";    // INFO: print
static char* const SCHLÜSSELWORT_MARKE     = "marke";      // INFO: anotation
static char* const SCHLÜSSELWORT_VERTRAG   = "vertrag";    // INFO: contract / interface
static char* const SCHLÜSSELWORT_IMPL      = "impl";       // INFO: implementation block
static char* const SCHLÜSSELWORT_DYN       = "dyn";        // INFO: dynamic dispatch trait object
static char* const SCHLÜSSELWORT_EGO_TYP   = "Ego";        // INFO: Self type
static char* const SCHLÜSSELWORT_EGO       = "ego";        // INFO: self receiver
static char* const SCHLÜSSELWORT_WOBEI     = "wobei";      // INFO: where bounds
static char* const SCHLÜSSELWORT_TYP       = "typ";        // INFO: type alias / associated type
static char* const SCHLÜSSELWORT_VARIANTE  = "variante";   // INFO: enum / tagged union
static char* const SCHLÜSSELWORT_WERT      = "wert";       // INFO: block expression value
static char* const SCHLÜSSELWORT_ALS       = "als";        // INFO: pattern whole-value binding
static char* const SCHLÜSSELWORT_RAUS      = "raus";       // INFO: break
static char* const SCHLÜSSELWORT_ERGO      = "ergo";       // INFO: return
static char* const SCHLÜSSELWORT_ODER_ERGO = "oder_ergo";  // INFO: error propagation return
static char* const SCHLÜSSELWORT_SCHABLONE = "schablone";  // INFO: struct
static char* const SCHLÜSSELWORT_SOLANGE   = "solange";    // INFO: while
static char* const SCHLÜSSELWORT_SONST     = "sonst";      // INFO: else
static char* const SCHLÜSSELWORT_SPRUNG    = "sprung";     // INFO: goto
static char* const SCHLÜSSELWORT_WEICHE    = "weiche";     // INFO: match
static char* const SCHLÜSSELWORT_WEITER    = "weiter";     // INFO: continue
static char* const SCHLÜSSELWORT_WENN      = "wenn";       // INFO: if
static char* const SCHLÜSSELWORT_WAHR      = "wahr";       // INFO: true
static char* const SCHLÜSSELWORT_UNWAHR    = "unwahr";     // INFO: false
static char* const SCHLÜSSELWORT_NICHTS    = "nichts";     // INFO: unit value
static char* const SCHLÜSSELWORT_KONST     = "konst";      // INFO: read-only qualifier
static char* const SCHLÜSSELWORT_UNDEFINIERT = "undefiniert"; // INFO: explicit uninitialized opt-out
static char* const SCHLÜSSELWORT_UMGEBUNG  = "umgebung";   // INFO: implicit execution context
static char* const SCHLÜSSELWORT_SCHIEBE_UMGEBUNG = "schiebe_umgebung"; // INFO: lexical context push
static char* const SCHLÜSSELWORT_ANNAHME   = "annahme";    // INFO: runtime safety assertion
static char* const SCHLÜSSELWORT_UNERREICHBAR = "unerreichbar"; // INFO: unreachable panic

#endif
