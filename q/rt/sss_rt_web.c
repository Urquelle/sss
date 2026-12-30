// Laufzeit für Programme, die nach WebAssembly übersetzt sind (s/web_bauen.mjs): die gewöhnliche samt den Bibliotheken »c«
// und »erkunder«. Beide sind dieselben wie in der VM des Playgrounds (q/spf/vm_fremd_web.c).
#include "sss_rt.c"

#include <wasi/api.h>

#include "bis/feld.h"
#include "bis/speicher.c"
#include "bis/feld.c"
#include "bis/segment_feld.c"
#include "bis/text.c"
#include "bis/bs.c"
#include "spf/vm_fremd_web.c"

// Die Argumente vom Wirt, jedes mit Nullbyte. Kopiert, was in `platz` passt, und liefert ihre ganze Länge
int64_t
sss_rt_web_argumente(char* ziel, int64_t platz)
{
    __wasi_size_t anzahl = 0, bytes = 0;
    if (__wasi_args_sizes_get(&anzahl, &bytes) != 0 || bytes == 0)
    {
        return 0;
    }
    uint8_t** stellen = malloc(anzahl * sizeof(uint8_t*));
    uint8_t* alle = malloc(bytes);
    if (stellen == NULL || alle == NULL || __wasi_args_get(stellen, alle) != 0)
    {
        bytes = 0;
    }
    else if (platz > 0)
    {
        memcpy(ziel, alle, (size_t)(platz < (int64_t)bytes ? platz : (int64_t)bytes));
    }
    free(stellen);
    free(alle);
    return (int64_t)bytes;
}

_Noreturn static void
web_ruf_fehlt(const char* bibliothek, const char* name)
{
    fflush(stdout);
    fprintf(stderr, "Laufzeitfehler: Die fremde Routine »%s« aus »%s« gibt es im Erkunder nicht\n", name, bibliothek);
    exit(1);
}

// Jedes Argument steht in 64 Bit, Kommazahlen als ihre Bits. Muss das Programm warten, hält der Wirt es selbst an
// (JSPI, s/web_lauf.mjs); hier kommt der Ruf dann erst mit dem Ergebnis zurück
uint64_t
sss_rt_web_rufen(const char* bibliothek, const char* name, const uint64_t* argumente, int64_t anzahl)
{
    uint64_t erg = 0;
    BIS_text_t text = bis_text((char*)name);
    if (strcmp(bibliothek, "erkunder") == 0)
    {
        if (web_wirt_rufe(name, (g32)text.größe, argumente, (g32)anzahl, &erg) != 0)
        {
            web_ruf_fehlt(bibliothek, name);
        }
        return erg;
    }
    web_symbol_t* symbol = strcmp(bibliothek, "c") == 0 ? web_c_suchen(text) : NULL;
    if (symbol == NULL)
    {
        web_ruf_fehlt(bibliothek, name);
    }
    // Die Tabelle liest höchstens sechs Argumente; ein Programm darf eine Routine mit weniger deklarieren
    n64 werte[6] = {0};
    memcpy(werte, argumente, (size_t)(anzahl < 6 ? anzahl : 6) * sizeof(n64));
    if (symbol->fn(werte, &erg))
    {
        web_ruf_fehlt(bibliothek, name);
    }
    return erg;
}
