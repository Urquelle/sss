#include "spf/glied.h"

g64 global_glied_id = 0;

SPF_glied_t
spf_glied(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne)
{
    SPF_glied_t erg = {
        .id = ++global_glied_id,
        .art = art,
        .spanne = spanne,
        .text = spf_spanne_text_kopieren(speicher, spanne)
    };

    return erg;
}

SPF_glied_t
spf_glied_bezeichner(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    SPF_glied_t erg = spf_glied(speicher, SPF_GLIED_BEZEICHNER, spanne);

    return erg;
}

SPF_glied_t
spf_glied_ganzzahl(BIS_speicher_t* speicher, SPF_spanne_t spanne, g32 wert, g32 basis)
{
    SPF_glied_t erg = spf_glied(speicher, SPF_GLIED_GANZZAHL, spanne);

    erg.gz.basis = basis;
    erg.gz.wert  = wert;

    return erg;
}

SPF_glied_t
spf_glied_dezimalzahl(BIS_speicher_t* speicher, SPF_spanne_t spanne, d32 wert)
{
    SPF_glied_t erg = spf_glied(speicher, SPF_GLIED_DEZIMALZAHL, spanne);

    erg.dz.wert = wert;

    return erg;
}

void
spf_glied_ausgeben(SPF_glied_t glied, FILE* ausgabe)
{
    switch (glied.art)
    {
    #define X(N, W, B) case N: fprintf(ausgabe, "\033[1;34m" B "\033[0m"); break;
        Glied_Art
    #undef X
    }

    fprintf(ausgabe, ": %s", glied.text.daten);
}

