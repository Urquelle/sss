#include "spf/dokumentation.h"

#include <string.h>

static w32
spf_dok_beginnt_mit(BIS_text_t inhalt, g64 i, const char* anfang)
{
    for (; *anfang != '\0'; ++anfang, ++i)
    {
        if (i >= inhalt.größe || inhalt.daten[i] != *anfang)
        {
            return false;
        }
    }
    return true;
}

static w32
spf_dok_ist_leerraum(char c)
{
    return c == ' ' || c == '\t' || c == '\r' || c == '\n';
}

// Hinter dem Blockkommentar, der bei `i` beginnt; Blöcke sind verschachtelbar
static g64
spf_dok_block_ende(BIS_text_t inhalt, g64 i)
{
    g32 tiefe = 0;
    while (i < inhalt.größe)
    {
        if (spf_dok_beginnt_mit(inhalt, i, "##)"))
        {
            i += 3;
            if (--tiefe == 0)
            {
                break;
            }
        }
        else if (spf_dok_beginnt_mit(inhalt, i, "##("))
        {
            i += 3;
            ++tiefe;
        }
        else
        {
            ++i;
        }
    }
    return i;
}

void
spf_dokumentation_lesen(BIS_speicher_t* speicher, SPF_dok_datei_t* datei, BIS_text_t inhalt)
{
    datei->inhalt = inhalt;
    bis_sf_init(&datei->kommentare);

    w32 hat_code = false; // in der laufenden Zeile
    g64 i = 0;
    while (i < inhalt.größe)
    {
        char c = inhalt.daten[i];
        if (c == '\n')
        {
            hat_code = false;
            ++i;
        }
        else if (c == '#' && spf_dok_beginnt_mit(inhalt, i, "##"))
        {
            w32 ist_block = spf_dok_beginnt_mit(inhalt, i, "##(");
            w32 ist_doku = spf_dok_beginnt_mit(inhalt, i, ist_block ? "##(*" : "##*");
            g64 ende = i;
            if (ist_block)
            {
                ende = spf_dok_block_ende(inhalt, i);
            }
            else
            {
                while (ende < inhalt.größe && inhalt.daten[ende] != '\n' && inhalt.daten[ende] != '\r')
                {
                    ++ende;
                }
            }
            if (ist_doku)
            {
                SPF_dok_kommentar_t kommentar = {
                    .von = (g32)i,
                    .bis = (g32)ende,
                    .eigene_zeile = !hat_code,
                    .ist_block = ist_block,
                };
                bis_sf_hinzufügen(speicher, &datei->kommentare, kommentar);
            }
            i = ende;
        }
        else if (c == '"' || spf_dok_beginnt_mit(inhalt, i, "»"))
        {
            // Texte überspringen, damit »##*« darin kein Kommentar ist
            w32 ist_anführung = c == '"';
            i += ist_anführung ? 1 : (g64)strlen("»");
            while (i < inhalt.größe)
            {
                if (inhalt.daten[i] == '\\')
                {
                    i += 2;
                }
                else if (ist_anführung ? inhalt.daten[i] == '"' : spf_dok_beginnt_mit(inhalt, i, "«"))
                {
                    i += ist_anführung ? 1 : (g64)strlen("«");
                    break;
                }
                else
                {
                    ++i;
                }
            }
            hat_code = true;
        }
        else
        {
            hat_code = hat_code || !spf_dok_ist_leerraum(c);
            ++i;
        }
    }
}

static w32
spf_dok_ist_namenszeichen(char c)
{
    return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') ||
           c == '_' || c == '@' || (unsigned char)c >= 0x80;
}

// Steht der Name am Zeilenanfang, höchstens hinter »#lokal«, »mit« oder weiteren Namen derselben
// Deklaration (»x, y | G32.«)? Parameter in der Zeile ihrer Routine zählen so nicht.
static w32
spf_dok_führt_zeile(BIS_text_t inhalt, g64 von, g64 name_von)
{
    g64 i = von;
    while (i < name_von && spf_dok_ist_leerraum(inhalt.daten[i]))
    {
        ++i;
    }
    if (spf_dok_beginnt_mit(inhalt, i, "#lokal"))
    {
        i += (g64)strlen("#lokal");
    }
    for (;;)
    {
        while (i < name_von && spf_dok_ist_leerraum(inhalt.daten[i]))
        {
            ++i;
        }
        if (i >= name_von)
        {
            return true;
        }

        g64 wort = i;
        while (i < name_von && spf_dok_ist_namenszeichen(inhalt.daten[i]))
        {
            ++i;
        }
        if (i == wort)
        {
            return false;
        }
        w32 ist_mit = i - wort == 3 && spf_dok_beginnt_mit(inhalt, wort, "mit");
        while (i < name_von && spf_dok_ist_leerraum(inhalt.daten[i]))
        {
            ++i;
        }
        if (i < name_von && inhalt.daten[i] == ',')
        {
            ++i;
        }
        else if (!ist_mit)
        {
            return false;
        }
    }
}

// Zwischen Kommentar und Folgendem steht nur Leerraum und höchstens ein Zeilenende
static w32
spf_dok_schließt_an(BIS_text_t inhalt, g64 von, g64 bis)
{
    g32 zeilen = 0;
    for (g64 i = von; i < bis; ++i)
    {
        if (!spf_dok_ist_leerraum(inhalt.daten[i]))
        {
            return false;
        }
        zeilen += inhalt.daten[i] == '\n';
    }
    return zeilen <= 1;
}

typedef struct SPF_dok_zeile_t
{
    const char* daten;
    g64 größe;
} SPF_dok_zeile_t;

// Nächste Zeile ab `*i`, ohne Leerraum am Ende
static SPF_dok_zeile_t
spf_dok_zeile(const char* daten, g64 größe, g64* i)
{
    g64 von = *i;
    g64 ende = von;
    while (ende < größe && daten[ende] != '\n')
    {
        ++ende;
    }
    *i = ende + 1;
    while (ende > von && spf_dok_ist_leerraum(daten[ende - 1]))
    {
        --ende;
    }
    return (SPF_dok_zeile_t){ .daten = daten + von, .größe = ende - von };
}

static g64
spf_dok_einrückung(SPF_dok_zeile_t zeile)
{
    g64 i = 0;
    while (i < zeile.größe && (zeile.daten[i] == ' ' || zeile.daten[i] == '\t'))
    {
        ++i;
    }
    return i;
}

static void
spf_dok_anhängen(char* ziel, g64* länge, const char* daten, g64 größe)
{
    memcpy(ziel + *länge, daten, (size_t)größe);
    *länge += größe;
    ziel[(*länge)++] = '\n';
}

// Schreibt den Inhalt eines Kommentars ohne Marken nach `ziel`, jede Zeile mit '\n'
static void
spf_dok_kommentar_schreiben(BIS_text_t inhalt, const SPF_dok_kommentar_t* k, char* ziel, g64* länge)
{
    g64 von = k->von + (k->ist_block ? 4 : 3);
    g64 bis = k->bis;
    if (k->ist_block && bis >= von + 3 && spf_dok_beginnt_mit(inhalt, bis - 3, "##)"))
    {
        bis -= 3;
    }
    const char* daten = inhalt.daten + von;
    g64 größe = bis - von;

    // Die erste Zeile steht hinter der Marke: ein Leerzeichen gehört zu ihr
    g64 i = 0;
    SPF_dok_zeile_t erste = spf_dok_zeile(daten, größe, &i);
    if (erste.größe > 0 && erste.daten[0] == ' ')
    {
        ++erste.daten;
        --erste.größe;
    }
    if (erste.größe > 0 || !k->ist_block)
    {
        spf_dok_anhängen(ziel, länge, erste.daten, erste.größe);
    }

    g64 gemeinsam = -1;
    for (g64 j = i; j < größe;)
    {
        SPF_dok_zeile_t zeile = spf_dok_zeile(daten, größe, &j);
        g64 einrückung = spf_dok_einrückung(zeile);
        if (einrückung < zeile.größe && (gemeinsam < 0 || einrückung < gemeinsam))
        {
            gemeinsam = einrückung;
        }
    }

    while (i < größe)
    {
        SPF_dok_zeile_t zeile = spf_dok_zeile(daten, größe, &i);
        g64 weg = zeile.größe > gemeinsam ? (gemeinsam > 0 ? gemeinsam : 0) : zeile.größe;
        spf_dok_anhängen(ziel, länge, zeile.daten + weg, zeile.größe - weg);
    }
}

BIS_text_t
spf_dokumentation_zu(BIS_speicher_t* speicher, const SPF_dok_datei_t* datei, g32 name_von)
{
    BIS_text_t leer = {0};
    BIS_text_t inhalt = datei->inhalt;
    n64 anzahl = bis_sf_anzahl(&datei->kommentare);
    if (anzahl == 0 || name_von < 0 || name_von >= inhalt.größe)
    {
        return leer;
    }

    g64 zeile = name_von;
    while (zeile > 0 && inhalt.daten[zeile - 1] != '\n')
    {
        --zeile;
    }
    g64 zeilenende = name_von;
    while (zeilenende < inhalt.größe && inhalt.daten[zeilenende] != '\n')
    {
        ++zeilenende;
    }

    // Erster Kommentar ab dem Namen
    n64 hinter = 0;
    n64 rechts = anzahl;
    while (hinter < rechts)
    {
        n64 mitte = hinter + (rechts - hinter) / 2;
        const SPF_dok_kommentar_t* k = bis_sf_element(&datei->kommentare, mitte);
        if (k->von < name_von)
        {
            hinter = mitte + 1;
        }
        else
        {
            rechts = mitte;
        }
    }

    // Davor: »##(* … ##)« in derselben Zeile zählt wie eines in der Zeile darüber
    n64 erster = hinter;
    g64 anschluss = name_von;
    if (erster > 0)
    {
        const SPF_dok_kommentar_t* k = bis_sf_element(&datei->kommentare, erster - 1);
        if (k->eigene_zeile && k->von >= zeile && k->bis <= name_von &&
            spf_dok_führt_zeile(inhalt, k->bis, name_von))
        {
            anschluss = k->von;
            --erster;
        }
    }
    if (anschluss == name_von && !spf_dok_führt_zeile(inhalt, zeile, name_von))
    {
        return leer;
    }
    if (anschluss == name_von)
    {
        anschluss = zeile;
    }
    while (erster > 0)
    {
        const SPF_dok_kommentar_t* k = bis_sf_element(&datei->kommentare, erster - 1);
        if (!k->eigene_zeile || !spf_dok_schließt_an(inhalt, k->bis, anschluss))
        {
            break;
        }
        anschluss = k->von;
        --erster;
    }

    // Dahinter: in der Zeile des Namens, nach dessen Code
    const SPF_dok_kommentar_t* dahinter = NULL;
    if (hinter < anzahl)
    {
        const SPF_dok_kommentar_t* k = bis_sf_element(&datei->kommentare, hinter);
        if (!k->eigene_zeile && k->von < zeilenende)
        {
            dahinter = k;
        }
    }

    g64 grenze = 0;
    for (n64 i = erster; i < hinter; ++i)
    {
        const SPF_dok_kommentar_t* k = bis_sf_element(&datei->kommentare, i);
        grenze += k->bis - k->von + 1;
    }
    if (dahinter != NULL)
    {
        grenze += dahinter->bis - dahinter->von + 1;
    }
    if (grenze == 0)
    {
        return leer;
    }

    char* ziel = speicher->Anfordern(speicher, grenze + 1);
    if (ziel == NULL)
    {
        return leer;
    }
    g64 länge = 0;
    for (n64 i = erster; i < hinter; ++i)
    {
        spf_dok_kommentar_schreiben(inhalt, bis_sf_element(&datei->kommentare, i), ziel, &länge);
    }
    if (dahinter != NULL)
    {
        spf_dok_kommentar_schreiben(inhalt, dahinter, ziel, &länge);
    }

    // Leere Zeilen am Anfang und Ende gehören nicht zum Text
    g64 von = 0;
    while (von < länge && ziel[von] == '\n')
    {
        ++von;
    }
    while (länge > von && ziel[länge - 1] == '\n')
    {
        --länge;
    }
    ziel[länge] = '\0';

    BIS_text_t erg = { .daten = ziel + von, .größe = länge - von };
    erg.länge = bis_text_länge(erg);
    return erg;
}
