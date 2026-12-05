#include "spf/glied.h"

SPF_glied_t
spf_glied_mit_text(g64 id, g32 art, SPF_spanne_t spanne, BIS_text_t text)
{
    SPF_glied_t erg = {
        .id = id,
        .art = art,
        .spanne = spanne,
        .text = text
    };

    return erg;
}

SPF_glied_t
spf_glied(BIS_speicher_t* speicher, g32 art, SPF_spanne_t spanne)
{
    SPF_glied_t erg = {
        .id = 0,
        .art = art,
        .spanne = spanne,
        .text = spf_spanne_text_kopieren(speicher, spanne)
    };

    return erg;
}

SPF_glied_t
spf_glied_bezeichner(BIS_speicher_t* speicher, SPF_spanne_t spanne)
{
    return spf_glied(speicher, SPF_GLIED_BEZEICHNER, spanne);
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

const char*
spf_glied_art_name(g32 art)
{
    switch (art)
    {
    #define X(N, W, B) case N: return B;
        Glied_Art
    #undef X
        default: return "Unbekannt";
    }
}

void
spf_glied_ausgeben(SPF_glied_t glied, FILE* ausgabe)
{
    fprintf(ausgabe, "\033[1;34m%s\033[0m: %s",
        spf_glied_art_name(glied.art),
        glied.text.daten != NULL ? glied.text.daten : "");
}

