#include "spf/spanne.h"
#include "bis/text.h"

SPF_spanne_t
spf_spanne()
{
    SPF_spanne_t erg = {};

    return erg;
}

SPF_spanne_t
spf_spanne_kopie(const SPF_spanne_t original)
{
    SPF_spanne_t erg = spf_spanne();

    erg.von = original.von;
    erg.bis = original.bis;

    spf_spanne_länge_berechnen(&erg);

    return erg;
}

SPF_spanne_t
spf_spanne_bereich(SPF_spanne_t von, SPF_spanne_t bis)
{
    SPF_spanne_t erg = spf_spanne();

    erg.von = von.von;
    erg.bis = bis.bis;

    spf_spanne_länge_berechnen(&erg);

    return erg;
}

SPF_spanne_t
spf_spanne_zeichen(SPF_zeichen_t von, SPF_zeichen_t bis)
{
    SPF_spanne_t erg = spf_spanne();

    erg.von = von;
    erg.bis = bis;

    spf_spanne_länge_berechnen(&erg);

    return erg;
}

BIS_text_t
spf_spanne_text_kopieren(BIS_speicher_t *speicher, SPF_spanne_t spanne)
{
    BIS_text_t utf8_text = spanne.von.utf8;
    g32 text_länge = spanne.länge;

    char* text = speicher->Anfordern(speicher, text_länge + 1);
    bis_speicher_kopieren(text, utf8_text.daten, text_länge);
    text[text_länge] = 0;

    BIS_text_t erg = {
        .daten = text
    };

    erg.größe = bis_text_größe(erg);
    erg.länge = bis_text_länge(erg);

    return erg;
}

void
spf_spanne_länge_berechnen(SPF_spanne_t *spanne)
{
    g32 länge = 0;
    BIS_text_t anfang = spanne->von.utf8;

    if (anfang.daten > spanne->bis.utf8.daten)
    {
        fprintf(stderr, "Ungültige Spanne: von > bis\n");
        spanne->länge = 0;
        return;
    }

    while (anfang.daten < spanne->bis.utf8.daten)
    {
        länge += 1;
        anfang.daten += 1;
    }

    spanne->länge = länge;
}

int
spf_spanne_ist_leer(SPF_spanne_t spanne)
{
    int erg = spanne.länge == 0;

    return erg;
}

void
spf_spanne_ausgeben(SPF_spanne_t spanne, FILE *ausgabe)
{
    if (spf_spanne_ist_leer(spanne))
    {
        return;
    }

    if (spanne.länge > 0)
    {
        BIS_text_t utf8 = spanne.von.utf8;

        if (utf8.daten != NULL)
        {
            fprintf(ausgabe, "%d", spanne.länge);
        }
        else
        {
            /*ausgabe.setstate(std::ios_base::failbit);*/
        }
    }
}
