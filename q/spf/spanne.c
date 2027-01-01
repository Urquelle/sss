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
    SPF_spanne_t erg = original;

    spf_spanne_länge_berechnen(&erg);

    return erg;
}

SPF_spanne_t
spf_spanne_bereich(SPF_spanne_t von, SPF_spanne_t bis)
{
    SPF_spanne_t erg = spf_spanne();

    erg.von = von.von;
    erg.bis = bis.bis;

    // Ein Ende in einer anderen Datei gäbe mit dem Anfang keinen Bereich
    if (spf_stelle_text(&von.von).daten != spf_stelle_text(&bis.von).daten && spf_stelle_text(&von.von).daten != NULL)
    {
        erg.bis.versatz = von.von.versatz;
    }
    // Erzeugte Glieder haben alle dieselbe Spanne, und ein Kind darin eine kleinere
    if (von.von.erzeugt || bis.von.erzeugt)
    {
        erg.von.erzeugt = true;
        w32 gleich = spf_stelle_text(&von.von).daten == spf_stelle_text(&bis.von).daten;
        erg.von.versatz = gleich && bis.von.versatz < von.von.versatz ? bis.von.versatz : von.von.versatz;
        erg.bis.versatz = !gleich || von.bis.versatz > bis.bis.versatz ? von.bis.versatz : bis.bis.versatz;
    }

    spf_spanne_länge_berechnen(&erg);

    return erg;
}

SPF_spanne_t
spf_spanne_zeichen(SPF_zeichen_t von, SPF_zeichen_t bis)
{
    SPF_spanne_t erg = spf_spanne();

    erg.von.quelle = von.quelle;
    erg.von.versatz = von.versatz;
    erg.bis.versatz = bis.versatz;

    spf_spanne_länge_berechnen(&erg);

    return erg;
}

const SPF_stelle_t*
spf_stelle_ursprung(const SPF_stelle_t* stelle)
{
    while (stelle != NULL && spf_stelle_eingefügt(stelle) != NULL)
    {
        stelle = &spf_stelle_eingefügt(stelle)->von;
    }
    return stelle;
}

const char*
spf_spanne_daten(SPF_spanne_t spanne)
{
    return spf_stelle_text(&spanne.von).daten != NULL ? spf_stelle_text(&spanne.von).daten + spanne.von.versatz : NULL;
}

BIS_text_t
spf_spanne_text_kopieren(BIS_speicher_t *speicher, SPF_spanne_t spanne)
{
    g32 text_länge = spanne.länge;

    char* text = speicher->Anfordern(speicher, text_länge + 1);
    bis_speicher_kopieren(text, (void*)spf_spanne_daten(spanne), text_länge);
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
    if (spanne == NULL)
    {
        return;
    }

    if (spf_stelle_text(&spanne->von).daten == NULL)
    {
        spanne->länge = 0;
        return;
    }

    g32 von = spanne->von.versatz;
    g32 bis = spanne->bis.versatz;

    if (von < 0)
    {
        von = 0;
    }
    if (bis > (g32)spf_stelle_text(&spanne->von).größe)
    {
        bis = (g32)spf_stelle_text(&spanne->von).größe;
    }

    spanne->länge = bis > von ? (bis - von) : 0;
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

    if (spanne.länge > 0 && spf_stelle_text(&spanne.von).daten != NULL)
    {
        fprintf(ausgabe, "%.*s", spanne.länge, spf_spanne_daten(spanne));
    }
}
