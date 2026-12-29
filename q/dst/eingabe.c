#include "dst/eingabe.h"

#include <stdio.h>
#include <string.h>

#define EINGABE_EINRÜCKUNG 4
#define EINGABE_SCHRITTE_MAX 500 // Rückgängig

enum
{
    EINGABE_ÄNDERUNG_KEINE = 0,
    EINGABE_ÄNDERUNG_TIPPEN,
    EINGABE_ÄNDERUNG_LÖSCHEN,
    EINGABE_ÄNDERUNG_EINZELN, // immer ein eigener Schritt
};

// --- Puffer ---

static void
puffer_platz(BIS_speicher_t* speicher, DST_puffer_t* p, g64 größe)
{
    if (größe + 1 <= p->kapazität)
    {
        return;
    }
    g64 neu = p->kapazität > 0 ? p->kapazität : 64;
    while (neu < größe + 1)
    {
        neu *= 2;
    }
    char* daten = (char*)speicher->Anfordern(speicher, neu);
    if (p->größe > 0)
    {
        memcpy(daten, p->daten, (size_t)p->größe);
    }
    daten[p->größe] = '\0';
    p->daten = daten;
    p->kapazität = neu;
}

void
dst_puffer_anhängen(BIS_speicher_t* speicher, DST_puffer_t* p, const char* daten, g64 größe)
{
    puffer_platz(speicher, p, p->größe + größe);
    if (größe > 0)
    {
        memcpy(p->daten + p->größe, daten, (size_t)größe);
    }
    p->größe += größe;
    p->daten[p->größe] = '\0';
}

static void
puffer_text(BIS_speicher_t* speicher, DST_puffer_t* p, const char* text)
{
    dst_puffer_anhängen(speicher, p, text, (g64)strlen(text));
}

static void
puffer_ersetzen(BIS_speicher_t* speicher, DST_puffer_t* p, g64 von, g64 bis, const char* daten, g64 größe)
{
    puffer_platz(speicher, p, p->größe - (bis - von) + größe);
    memmove(p->daten + von + größe, p->daten + bis, (size_t)(p->größe - bis));
    if (größe > 0)
    {
        memcpy(p->daten + von, daten, (size_t)größe);
    }
    p->größe += größe - (bis - von);
    p->daten[p->größe] = '\0';
}

static void
puffer_kürzen(DST_puffer_t* p, g64 größe)
{
    p->größe = größe;
    if (p->daten != NULL)
    {
        p->daten[größe] = '\0';
    }
}

static BIS_text_t
puffer_als_text(const DST_puffer_t* p)
{
    BIS_text_t erg = { .daten = p->daten != NULL ? p->daten : "", .größe = p->größe };
    erg.länge = bis_text_länge(erg);
    return erg;
}

static BIS_text_t
eingabe_kopieren(BIS_speicher_t* speicher, const char* daten, g64 größe)
{
    DST_puffer_t p = {0};
    dst_puffer_anhängen(speicher, &p, daten, größe);
    return puffer_als_text(&p);
}

// --- Zeichen ---

// Länge des Zeichens laut seinem ersten Byte; Ungültiges gilt als einzelnes Byte
static g64
zeichen_größe(unsigned char erstes)
{
    return erstes >= 0xF0 && erstes < 0xF8 ? 4 : erstes >= 0xE0 && erstes < 0xF0 ? 3 : erstes >= 0xC2 && erstes < 0xE0 ? 2 : 1;
}

static n32
zeichen_lesen(const char* text, g64 größe, g64 bei, g64* danach)
{
    const unsigned char* z = (const unsigned char*)text + bei;
    g64 länge = zeichen_größe(z[0]);
    for (g64 i = 1; i < länge; ++i)
    {
        if (bei + i >= größe || (z[i] & 0xC0) != 0x80)
        {
            länge = 1;
        }
    }
    *danach = bei + länge;
    switch (länge)
    {
        case 2: return (n32)((z[0] & 0x1F) << 6 | (z[1] & 0x3F));
        case 3: return (n32)((z[0] & 0x0F) << 12 | (z[1] & 0x3F) << 6 | (z[2] & 0x3F));
        case 4: return (n32)((z[0] & 0x07) << 18 | (z[1] & 0x3F) << 12 | (z[2] & 0x3F) << 6 | (z[3] & 0x3F));
        default: return z[0] < 0x80 ? z[0] : 0xFFFD;
    }
}

// Gehört zum Zeichen davor
static w32
zeichen_ist_anhang(n32 c)
{
    return (c >= 0x0300 && c <= 0x036F) || (c >= 0x200B && c <= 0x200D) || (c >= 0x20D0 && c <= 0x20FF) ||
        c == 0x3099 || c == 0x309A || (c >= 0xFE00 && c <= 0xFE0F) || (c >= 0x1F3FB && c <= 0x1F3FF);
}

// Spalten im Terminal
static g32
zeichen_breite(n32 c)
{
    static const n32 breit[][2] = {
        { 0x1100, 0x115F }, { 0x231A, 0x231B }, { 0x23E9, 0x23EC }, { 0x23F0, 0x23F0 }, { 0x23F3, 0x23F3 },
        { 0x25FD, 0x25FE }, { 0x2614, 0x2615 }, { 0x2648, 0x2653 }, { 0x267F, 0x267F }, { 0x2693, 0x2693 },
        { 0x26A1, 0x26A1 }, { 0x26AA, 0x26AB }, { 0x26BD, 0x26BE }, { 0x26C4, 0x26C5 }, { 0x26CE, 0x26CE },
        { 0x26D4, 0x26D4 }, { 0x26EA, 0x26EA }, { 0x26F2, 0x26F3 }, { 0x26F5, 0x26F5 }, { 0x26FA, 0x26FA },
        { 0x26FD, 0x26FD }, { 0x2705, 0x2705 }, { 0x270A, 0x270B }, { 0x2728, 0x2728 }, { 0x274C, 0x274C },
        { 0x274E, 0x274E }, { 0x2753, 0x2755 }, { 0x2757, 0x2757 }, { 0x2795, 0x2797 }, { 0x27B0, 0x27B0 },
        { 0x27BF, 0x27BF }, { 0x2B1B, 0x2B1C }, { 0x2B50, 0x2B50 }, { 0x2B55, 0x2B55 }, { 0x2E80, 0x303E },
        { 0x3041, 0x33FF }, { 0x3400, 0x4DBF }, { 0x4E00, 0x9FFF }, { 0xA000, 0xA4CF }, { 0xA960, 0xA97F },
        { 0xAC00, 0xD7A3 }, { 0xF900, 0xFAFF }, { 0xFE30, 0xFE6F }, { 0xFF00, 0xFF60 }, { 0xFFE0, 0xFFE6 },
        { 0x1F004, 0x1F004 }, { 0x1F0CF, 0x1F0CF }, { 0x1F18E, 0x1F18E }, { 0x1F191, 0x1F19A }, { 0x1F1E6, 0x1F202 },
        { 0x1F210, 0x1F23B }, { 0x1F240, 0x1F248 }, { 0x1F250, 0x1F251 }, { 0x1F260, 0x1F265 }, { 0x1F300, 0x1F320 },
        { 0x1F32D, 0x1F335 }, { 0x1F337, 0x1F37C }, { 0x1F37E, 0x1F393 }, { 0x1F3A0, 0x1F3CA }, { 0x1F3CF, 0x1F3D3 },
        { 0x1F3E0, 0x1F3F0 }, { 0x1F3F4, 0x1F3F4 }, { 0x1F3F8, 0x1F43E }, { 0x1F440, 0x1F440 }, { 0x1F442, 0x1F4FC },
        { 0x1F4FF, 0x1F53D }, { 0x1F54B, 0x1F54E }, { 0x1F550, 0x1F567 }, { 0x1F57A, 0x1F57A }, { 0x1F595, 0x1F596 },
        { 0x1F5A4, 0x1F5A4 }, { 0x1F5FB, 0x1F64F }, { 0x1F680, 0x1F6C5 }, { 0x1F6CC, 0x1F6CC }, { 0x1F6D0, 0x1F6D2 },
        { 0x1F6D5, 0x1F6D7 }, { 0x1F6DC, 0x1F6DF }, { 0x1F6EB, 0x1F6EC }, { 0x1F6F4, 0x1F6FC }, { 0x1F7E0, 0x1F7EB },
        { 0x1F7F0, 0x1F7F0 }, { 0x1F90C, 0x1F93A }, { 0x1F93C, 0x1F945 }, { 0x1F947, 0x1F9FF }, { 0x1FA70, 0x1FAFF },
        { 0x20000, 0x3FFFD },
    };
    if (c < 0x1100)
    {
        return zeichen_ist_anhang(c) ? 0 : 1;
    }
    size_t links = 0;
    size_t rechts = sizeof(breit) / sizeof(breit[0]);
    while (links < rechts)
    {
        size_t mitte = (links + rechts) / 2;
        if (c < breit[mitte][0])
        {
            rechts = mitte;
        }
        else if (c > breit[mitte][1])
        {
            links = mitte + 1;
        }
        else
        {
            return 2;
        }
    }
    return zeichen_ist_anhang(c) ? 0 : 1;
}

// Ende des sichtbaren Zeichens ab `bei`, samt Akzenten, Hautfarben und mit U+200D verbundenen Teilen
static g64
eingabe_weiter(const char* text, g64 größe, g64 bei, g32* breite)
{
    if (bei >= größe)
    {
        *breite = 0;
        return größe;
    }
    g64 ende = 0;
    n32 c = zeichen_lesen(text, größe, bei, &ende);
    *breite = zeichen_breite(c);
    if (c == '\n' || c == '\t')
    {
        return ende;
    }
    w32 flagge = c >= 0x1F1E6 && c <= 0x1F1FF;
    while (ende < größe)
    {
        g64 danach = 0;
        n32 nächstes = zeichen_lesen(text, größe, ende, &danach);
        w32 verbunden = c == 0x200D && nächstes >= 0x2190;
        w32 zweite_hälfte = flagge && nächstes >= 0x1F1E6 && nächstes <= 0x1F1FF;
        if (!zeichen_ist_anhang(nächstes) && !verbunden && !zweite_hälfte)
        {
            break;
        }
        if (nächstes == 0xFE0F)
        {
            *breite = 2; // als Bild statt als Schriftzeichen
        }
        flagge = false;
        c = nächstes;
        ende = danach;
    }
    return ende;
}

static g64
eingabe_zeilen_anfang(const DST_eingabe_t* e, g64 bei)
{
    while (bei > 0 && e->text.daten[bei - 1] != '\n')
    {
        bei -= 1;
    }
    return bei;
}

static g64
eingabe_zeilen_ende(const DST_eingabe_t* e, g64 bei)
{
    while (bei < e->text.größe && e->text.daten[bei] != '\n')
    {
        bei += 1;
    }
    return bei;
}

static g64
eingabe_nächstes(const DST_eingabe_t* e, g64 bei)
{
    g32 breite = 0;
    return eingabe_weiter(e->text.daten, e->text.größe, bei, &breite);
}

static g64
eingabe_voriges(const DST_eingabe_t* e, g64 bei)
{
    if (bei <= 0)
    {
        return 0;
    }
    g64 anfang = eingabe_zeilen_anfang(e, bei);
    if (anfang == bei)
    {
        return bei - 1; // der Umbruch
    }
    g64 erg = anfang;
    for (g64 n = eingabe_nächstes(e, erg); n < bei; n = eingabe_nächstes(e, erg))
    {
        erg = n;
    }
    return erg;
}

static w32
eingabe_in_wort(const DST_eingabe_t* e, g64 bei)
{
    g64 danach = 0;
    n32 c = zeichen_lesen(e->text.daten, e->text.größe, bei, &danach);
    if (c < 0x80)
    {
        return (c >= '0' && c <= '9') || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_';
    }
    return !(c <= 0xBF || (c >= 0x2000 && c <= 0x206F && c != 0x200D));
}

static g64
eingabe_wort_rechts(const DST_eingabe_t* e, g64 bei)
{
    while (bei < e->text.größe && !eingabe_in_wort(e, bei))
    {
        bei = eingabe_nächstes(e, bei);
    }
    while (bei < e->text.größe && eingabe_in_wort(e, bei))
    {
        bei = eingabe_nächstes(e, bei);
    }
    return bei;
}

static g64
eingabe_wort_links(const DST_eingabe_t* e, g64 bei)
{
    while (bei > 0 && !eingabe_in_wort(e, eingabe_voriges(e, bei)))
    {
        bei = eingabe_voriges(e, bei);
    }
    while (bei > 0 && eingabe_in_wort(e, eingabe_voriges(e, bei)))
    {
        bei = eingabe_voriges(e, bei);
    }
    return bei;
}

static g32
tabulator_breite(g32 spalte)
{
    return EINGABE_EINRÜCKUNG - spalte % EINGABE_EINRÜCKUNG;
}

// Spalte von `bei` in seiner Zeile, ohne Bereitschaftszeichen
static g32
eingabe_spalte(const DST_eingabe_t* e, g64 bei)
{
    g32 erg = 0;
    for (g64 i = eingabe_zeilen_anfang(e, bei); i < bei;)
    {
        g32 breite = 0;
        g64 n = eingabe_weiter(e->text.daten, e->text.größe, i, &breite);
        erg += e->text.daten[i] == '\t' ? tabulator_breite(erg) : breite;
        i = n;
    }
    return erg;
}

static g64
eingabe_bei_spalte(const DST_eingabe_t* e, g64 anfang, g32 spalte)
{
    g32 jetzt = 0;
    g64 i = anfang;
    while (i < e->text.größe && e->text.daten[i] != '\n')
    {
        g32 breite = 0;
        g64 n = eingabe_weiter(e->text.daten, e->text.größe, i, &breite);
        breite = e->text.daten[i] == '\t' ? tabulator_breite(jetzt) : breite;
        if (jetzt + breite > spalte)
        {
            break;
        }
        jetzt += breite;
        i = n;
    }
    return i;
}

// --- Ändern ---

static DST_eingabe_stand_t
eingabe_stand(DST_eingabe_t* e)
{
    return (DST_eingabe_stand_t){
        .text = eingabe_kopieren(&e->kurz, e->text.daten, e->text.größe),
        .cursor = e->cursor,
    };
}

static void
eingabe_stand_setzen(DST_eingabe_t* e, DST_eingabe_stand_t stand)
{
    puffer_ersetzen(&e->kurz, &e->text, 0, e->text.größe, stand.text.daten, stand.text.größe);
    e->cursor = stand.cursor;
    e->letzte_änderung = EINGABE_ÄNDERUNG_KEINE;
}

static void
eingabe_ändern(DST_eingabe_t* e, g64 von, g64 bis, const char* daten, g64 größe, g32 art)
{
    if (von == bis && größe == 0)
    {
        return;
    }
    if (art == EINGABE_ÄNDERUNG_EINZELN || art != e->letzte_änderung)
    {
        if (bis_sf_anzahl(&e->rückgängig) < EINGABE_SCHRITTE_MAX)
        {
            bis_sf_hinzufügen(&e->kurz, &e->rückgängig, eingabe_stand(e));
        }
    }
    bis_sf_leeren(&e->wiederholen);
    e->letzte_änderung = art;
    puffer_ersetzen(&e->kurz, &e->text, von, bis, daten, größe);
    if (e->cursor >= bis)
    {
        e->cursor += größe - (bis - von);
    }
    else if (e->cursor > von)
    {
        e->cursor = von + größe;
    }
}

static void
eingabe_einfügen(DST_eingabe_t* e, const char* daten, g64 größe, g32 art)
{
    eingabe_ändern(e, e->cursor, e->cursor, daten, größe, art);
}

static void
eingabe_ausschneiden(DST_eingabe_t* e, g64 von, g64 bis)
{
    if (von < bis)
    {
        puffer_kürzen(&e->ablage, 0);
        dst_puffer_anhängen(&e->dauer, &e->ablage, e->text.daten + von, bis - von);
        eingabe_ändern(e, von, bis, "", 0, EINGABE_ÄNDERUNG_EINZELN);
    }
}

static g64
eingabe_einrückung(const DST_eingabe_t* e, g64 zeile)
{
    g64 bis = zeile;
    while (bis < e->text.größe && e->text.daten[bis] == ' ')
    {
        bis += 1;
    }
    return bis - zeile;
}

static char
klammer_auf(char zu)
{
    return zu == '}' ? '{' : zu == ')' ? '(' : zu == ']' ? '[' : '\0';
}

static void
eingabe_neue_zeile(DST_eingabe_t* e)
{
    g64 anfang = eingabe_zeilen_anfang(e, e->cursor);
    g64 tiefe = eingabe_einrückung(e, anfang);
    tiefe = tiefe < e->cursor - anfang ? tiefe : e->cursor - anfang;

    g64 vor = e->cursor;
    while (vor > anfang && e->text.daten[vor - 1] == ' ')
    {
        vor -= 1;
    }
    char letztes = vor > anfang ? e->text.daten[vor - 1] : '\0';
    w32 öffnet = letztes == '{' || letztes == '(' || letztes == '[';
    w32 schließt = öffnet && e->cursor < e->text.größe && klammer_auf(e->text.daten[e->cursor]) == letztes;

    DST_puffer_t neu = {0};
    puffer_text(&e->kurz, &neu, "\n");
    for (g64 i = 0; i < tiefe + (öffnet ? EINGABE_EINRÜCKUNG : 0); ++i)
    {
        puffer_text(&e->kurz, &neu, " ");
    }
    g64 cursor = e->cursor + neu.größe;
    if (schließt) // `{|}`: die schließende Klammer bekommt ihre eigene Zeile
    {
        puffer_text(&e->kurz, &neu, "\n");
        for (g64 i = 0; i < tiefe; ++i)
        {
            puffer_text(&e->kurz, &neu, " ");
        }
    }
    eingabe_einfügen(e, neu.daten, neu.größe, EINGABE_ÄNDERUNG_EINZELN);
    e->cursor = cursor;
}

// Eine schließende Klammer am Zeilenanfang rückt so weit ein wie die Zeile, in der ihre öffnende steht
static void
eingabe_klammer_ausrücken(DST_eingabe_t* e, char zu)
{
    g64 anfang = eingabe_zeilen_anfang(e, e->cursor);
    if (anfang == 0 || eingabe_einrückung(e, anfang) != e->cursor - anfang)
    {
        return;
    }
    g32 tiefe = 0;
    for (g64 i = anfang - 1; i >= 0; --i)
    {
        char z = e->text.daten[i];
        if (z == zu)
        {
            tiefe += 1;
        }
        else if (z == klammer_auf(zu) && tiefe-- == 0)
        {
            g64 soll = eingabe_einrückung(e, eingabe_zeilen_anfang(e, i));
            if (soll < e->cursor - anfang)
            {
                eingabe_ändern(e, anfang + soll, e->cursor, "", 0, EINGABE_ÄNDERUNG_EINZELN);
            }
            return;
        }
    }
}

static void
eingabe_schritt_zurück(DST_eingabe_t* e, w32 vorwärts)
{
    n64 anzahl = vorwärts ? bis_sf_anzahl(&e->wiederholen) : bis_sf_anzahl(&e->rückgängig);
    if (anzahl == 0)
    {
        return;
    }
    DST_eingabe_stand_t jetzt = eingabe_stand(e);
    if (vorwärts)
    {
        eingabe_stand_setzen(e, *bis_sf_letztes(&e->wiederholen));
        bis_sf_entfernen_ende(&e->wiederholen);
        bis_sf_hinzufügen(&e->kurz, &e->rückgängig, jetzt);
    }
    else
    {
        eingabe_stand_setzen(e, *bis_sf_letztes(&e->rückgängig));
        bis_sf_entfernen_ende(&e->rückgängig);
        bis_sf_hinzufügen(&e->kurz, &e->wiederholen, jetzt);
    }
}

// Was aus der Zwischenablage kommt: Umbrüche als '\n', ohne andere Steuerzeichen
static void
eingabe_eingefügtes_übernehmen(DST_eingabe_t* e)
{
    DST_puffer_t rein = {0};
    for (g64 i = 0; i < e->eingefügt.größe; ++i)
    {
        char z = e->eingefügt.daten[i];
        if (z == '\r')
        {
            if (i + 1 < e->eingefügt.größe && e->eingefügt.daten[i + 1] == '\n')
            {
                continue;
            }
            z = '\n';
        }
        if ((unsigned char)z >= 0x20 || z == '\n' || z == '\t')
        {
            dst_puffer_anhängen(&e->kurz, &rein, &z, 1);
        }
    }
    puffer_kürzen(&e->eingefügt, 0);
    if (e->sucht)
    {
        dst_puffer_anhängen(&e->kurz, &e->suchtext, rein.daten, rein.größe);
        return;
    }
    eingabe_einfügen(e, rein.daten, rein.größe, EINGABE_ÄNDERUNG_EINZELN);
}

// --- Verlauf ---

static void
eingabe_text_setzen(DST_eingabe_t* e, BIS_text_t text)
{
    eingabe_ändern(e, 0, e->text.größe, text.daten, text.größe, EINGABE_ÄNDERUNG_EINZELN);
    e->cursor = e->text.größe;
}

static w32
eingabe_verlauf_gehen(DST_eingabe_t* e, n64 stelle)
{
    n64 anzahl = bis_sf_anzahl(&e->verlauf);
    if (stelle > anzahl || stelle == e->verlauf_stelle)
    {
        return false;
    }
    if (e->verlauf_stelle == anzahl)
    {
        e->entwurf = eingabe_kopieren(&e->kurz, e->text.daten, e->text.größe);
    }
    e->verlauf_stelle = stelle;
    eingabe_text_setzen(e, stelle == anzahl ? e->entwurf : bis_sf_wert(&e->verlauf, stelle));
    return true;
}

static void
eingabe_verlauf_schritt(DST_eingabe_t* e, w32 zurück)
{
    if (zurück && e->verlauf_stelle > 0)
    {
        eingabe_verlauf_gehen(e, e->verlauf_stelle - 1);
    }
    else if (!zurück)
    {
        eingabe_verlauf_gehen(e, e->verlauf_stelle + 1);
    }
    e->blättert = true;
}

static void
eingabe_senkrecht(DST_eingabe_t* e, w32 hoch, w32 blätterte)
{
    g64 anfang = eingabe_zeilen_anfang(e, e->cursor);
    g64 ende = eingabe_zeilen_ende(e, e->cursor);
    // Wer blättert, soll nicht erst durch alle Zeilen eines Eintrags laufen
    if (blätterte || (hoch ? anfang == 0 : ende == e->text.größe))
    {
        eingabe_verlauf_schritt(e, hoch);
        return;
    }
    if (e->wunsch_spalte < 0)
    {
        e->wunsch_spalte = eingabe_spalte(e, e->cursor);
    }
    e->cursor = eingabe_bei_spalte(e, hoch ? eingabe_zeilen_anfang(e, anfang - 1) : ende + 1, e->wunsch_spalte);
}

static w32
eingabe_enthält(BIS_text_t text, const DST_puffer_t* teil)
{
    for (g64 i = 0; i + teil->größe <= text.größe; ++i)
    {
        if (memcmp(text.daten + i, teil->daten, (size_t)teil->größe) == 0)
        {
            return true;
        }
    }
    return false;
}

// Sucht ab `ab` rückwärts den nächsten Eintrag, der anders ist als der gezeigte
static void
eingabe_suchen(DST_eingabe_t* e, n64 ab, w32 anderer)
{
    if (e->suchtext.größe == 0)
    {
        e->such_fehlt = false;
        return;
    }
    BIS_text_t jetzt = dst_eingabe_text(e);
    for (n64 i = ab; i-- > 0;)
    {
        BIS_text_t eintrag = bis_sf_wert(&e->verlauf, i);
        if (eingabe_enthält(eintrag, &e->suchtext) && !(anderer && bis_text_ist_gleich(eintrag, jetzt)))
        {
            eingabe_verlauf_gehen(e, i);
            e->such_fehlt = false;
            return;
        }
    }
    e->such_fehlt = true;
}

w32
dst_eingabe_verlauf_merken(DST_eingabe_t* e, BIS_text_t text)
{
    BIS_text_t* letzter = bis_sf_letztes(&e->verlauf);
    if (text.größe == 0 || text.daten[0] == ' ' || (letzter != NULL && bis_text_ist_gleich(*letzter, text)))
    {
        return false;
    }
    bis_sf_hinzufügen(&e->dauer, &e->verlauf, eingabe_kopieren(&e->dauer, text.daten, text.größe));
    return true;
}

static void
verlauf_verschlüsseln(BIS_speicher_t* speicher, DST_puffer_t* ziel, BIS_text_t text)
{
    for (g64 i = 0; i < text.größe; ++i)
    {
        char z = text.daten[i];
        if (z == '\\' || z == '\n')
        {
            puffer_text(speicher, ziel, z == '\n' ? "\\n" : "\\\\");
        }
        else
        {
            dst_puffer_anhängen(speicher, ziel, &z, 1);
        }
    }
    puffer_text(speicher, ziel, "\n");
}

w32
dst_eingabe_verlauf_anhängen(DST_eingabe_t* e, const char* pfad, BIS_text_t text)
{
    DST_puffer_t zeile = {0};
    verlauf_verschlüsseln(&e->kurz, &zeile, text);
    return bis_bs_datei_anhängen(pfad, puffer_als_text(&zeile));
}

void
dst_eingabe_verlauf_laden(DST_eingabe_t* e, BIS_betriebssystem_t* bs, const char* pfad)
{
    BIS_datei_t datei = {0};
    if (!bis_bs_datei_existiert(bs, bis_text((char*)pfad)) ||
        !bis_speicher_datei_einlesen(&e->dauer, bs, bis_text((char*)pfad), &datei))
    {
        return;
    }
    const char* daten = datei.inhalt.daten;
    g64 größe = datei.inhalt.größe;

    n64 zeilen = 0;
    for (g64 i = 0; i < größe; ++i)
    {
        zeilen += daten[i] == '\n';
    }
    n64 auslassen = zeilen > DST_EINGABE_VERLAUF_MAX ? zeilen - DST_EINGABE_VERLAUF_MAX : 0;
    g64 ab = 0;
    for (n64 übersprungen = 0; übersprungen < auslassen; ++ab)
    {
        übersprungen += daten[ab] == '\n';
    }

    // Nicht bei jedem Start neu schreiben, erst wenn sich das Doppelte angesammelt hat
    if (auslassen > DST_EINGABE_VERLAUF_MAX)
    {
        DST_puffer_t neu = {0};
        puffer_text(&e->dauer, &neu, pfad);
        puffer_text(&e->dauer, &neu, ".neu");
        bis_bs_datei_löschen(bs, puffer_als_text(&neu));
        BIS_text_t rest = { .daten = (char*)daten + ab, .größe = größe - ab };
        if (bis_bs_datei_anhängen(neu.daten, rest))
        {
            bis_bs_datei_umbenennen(neu.daten, pfad);
        }
    }

    DST_puffer_t eintrag = {0};
    for (g64 i = ab; i < größe; ++i)
    {
        char z = daten[i];
        if (z == '\n')
        {
            dst_eingabe_verlauf_merken(e, puffer_als_text(&eintrag));
            puffer_kürzen(&eintrag, 0);
            continue;
        }
        if (z == '\\' && i + 1 < größe && daten[i + 1] != '\n')
        {
            i += 1;
            z = daten[i] == 'n' ? '\n' : daten[i];
        }
        if (z != '\r')
        {
            dst_puffer_anhängen(&e->dauer, &eintrag, &z, 1);
        }
    }
}

// --- Tasten ---

typedef enum TASTE_e
{
    TASTE_KEINE = 0, // unbekannt: übergehen
    TASTE_ZEICHEN,   // `text`
    TASTE_EINGABE,
    TASTE_NEUE_ZEILE,
    TASTE_TABULATOR,
    TASTE_AUSRÜCKEN,
    TASTE_LINKS,
    TASTE_RECHTS,
    TASTE_HOCH,
    TASTE_RUNTER,
    TASTE_WORT_LINKS,
    TASTE_WORT_RECHTS,
    TASTE_ZEILE_ANFANG,
    TASTE_ZEILE_ENDE,
    TASTE_ANFANG,
    TASTE_ENDE,
    TASTE_VERLAUF_ZURÜCK,
    TASTE_VERLAUF_VOR,
    TASTE_RÜCK,
    TASTE_ENTFERNEN,
    TASTE_WORT_LÖSCHEN_LINKS,
    TASTE_WORT_LÖSCHEN_RECHTS,
    TASTE_LÖSCHEN_BIS_ANFANG,
    TASTE_LÖSCHEN_BIS_ENDE,
    TASTE_ABLAGE,
    TASTE_RÜCKGÄNGIG,
    TASTE_WIEDERHOLEN,
    TASTE_SUCHEN,
    TASTE_ESC,
    TASTE_ABBRECHEN, // Strg+G
    TASTE_VERWERFEN, // Strg+C
    TASTE_DATEIENDE, // Strg+D
    TASTE_LEEREN,
    TASTE_EINFÜGEN_BEGINNT,
} TASTE_e;

static TASTE_e
taste_steuerzeichen(char z)
{
    switch (z)
    {
        case 0x01: return TASTE_ZEILE_ANFANG;
        case 0x02: return TASTE_LINKS;
        case 0x03: return TASTE_VERWERFEN;
        case 0x04: return TASTE_DATEIENDE;
        case 0x05: return TASTE_ZEILE_ENDE;
        case 0x06: return TASTE_RECHTS;
        case 0x07: return TASTE_ABBRECHEN;
#if defined(_WIN32) || defined(WIN32)
        case 0x08: return TASTE_WORT_LÖSCHEN_LINKS; // Strg+Rücktaste; die Rücktaste allein ist 0x7F
#else
        case 0x08: return TASTE_RÜCK;
#endif
        case 0x09: return TASTE_TABULATOR;
        case 0x0A: return TASTE_NEUE_ZEILE; // Strg+J, in vielen Terminals auch Strg+Eingabe
        case 0x0B: return TASTE_LÖSCHEN_BIS_ENDE;
        case 0x0C: return TASTE_LEEREN;
        case 0x0D: return TASTE_EINGABE;
        case 0x0E: return TASTE_RUNTER;
        case 0x10: return TASTE_HOCH;
        case 0x12: return TASTE_SUCHEN;
        case 0x15: return TASTE_LÖSCHEN_BIS_ANFANG;
        case 0x17: return TASTE_WORT_LÖSCHEN_LINKS;
        case 0x19: return TASTE_ABLAGE;
        case 0x1A: return TASTE_RÜCKGÄNGIG;
        case 0x1F: return TASTE_RÜCKGÄNGIG; // Strg+_
        case 0x7F: return TASTE_RÜCK;
        default:   return TASTE_KEINE;
    }
}

static TASTE_e
taste_mit_alt(char z)
{
    switch (z)
    {
        case '\r':
        case '\n': return TASTE_NEUE_ZEILE;
        case 'b':  return TASTE_WORT_LINKS;
        case 'f':  return TASTE_WORT_RECHTS;
        case 'd':  return TASTE_WORT_LÖSCHEN_RECHTS;
        case 'z':  return TASTE_WIEDERHOLEN;
        case 0x08:
        case 0x7F: return TASTE_WORT_LÖSCHEN_LINKS;
        default:   return TASTE_KEINE;
    }
}

// ESC [ zahl ; umschalter abschluss (auch ESC O abschluss)
static TASTE_e
taste_folge(char abschluss, g32 zahl, g32 umschalter)
{
    g32 bits = umschalter > 0 ? umschalter - 1 : 0;
    w32 alt = (bits & 2) != 0;
    w32 strg = (bits & 4) != 0;
    switch (abschluss)
    {
        case 'A': return alt || strg ? TASTE_VERLAUF_ZURÜCK : TASTE_HOCH;
        case 'B': return alt || strg ? TASTE_VERLAUF_VOR : TASTE_RUNTER;
        case 'C': return alt || strg ? TASTE_WORT_RECHTS : TASTE_RECHTS;
        case 'D': return alt || strg ? TASTE_WORT_LINKS : TASTE_LINKS;
        case 'H': return strg ? TASTE_ANFANG : TASTE_ZEILE_ANFANG;
        case 'F': return strg ? TASTE_ENDE : TASTE_ZEILE_ENDE;
        case 'Z': return TASTE_AUSRÜCKEN;
        case 'u': return zahl == 13 ? (bits != 0 ? TASTE_NEUE_ZEILE : TASTE_EINGABE) : TASTE_KEINE;
        case '~':
            switch (zahl)
            {
                case 1:
                case 7:   return strg ? TASTE_ANFANG : TASTE_ZEILE_ANFANG;
                case 4:
                case 8:   return strg ? TASTE_ENDE : TASTE_ZEILE_ENDE;
                case 3:   return alt || strg ? TASTE_WORT_LÖSCHEN_RECHTS : TASTE_ENTFERNEN;
                case 5:   return TASTE_VERLAUF_ZURÜCK;
                case 6:   return TASTE_VERLAUF_VOR;
                case 200: return TASTE_EINFÜGEN_BEGINNT;
                default:  return TASTE_KEINE;
            }
        default: return TASTE_KEINE;
    }
}

// Liest eine Taste vom Anfang von `tasten`. Unwahr, wenn noch Bytes fehlen
static w32
taste_lesen(const DST_puffer_t* p, w32 abgelaufen, TASTE_e* taste, g64* verbraucht)
{
    if (p->größe == 0)
    {
        return false;
    }
    const char* d = p->daten;
    if (d[0] != 0x1B)
    {
        g64 größe = zeichen_größe((unsigned char)d[0]);
        if (größe > p->größe && !abgelaufen)
        {
            return false;
        }
        *verbraucht = größe > p->größe ? p->größe : größe;
        *taste = (unsigned char)d[0] < 0x20 || d[0] == 0x7F ? taste_steuerzeichen(d[0]) : TASTE_ZEICHEN;
        return true;
    }

    // Manche Terminals senden Alt als ESC vor der ganzen Folge
    g64 i = 1;
    w32 alt = p->größe > 2 && d[1] == 0x1B && (d[2] == '[' || d[2] == 'O');
    i += alt;
    if (i >= p->größe)
    {
        *taste = TASTE_ESC;
        *verbraucht = p->größe;
        return abgelaufen;
    }
    if (d[i] != '[' && d[i] != 'O')
    {
        g64 größe = zeichen_größe((unsigned char)d[i]);
        *taste = d[i] == 0x1B ? TASTE_ESC : taste_mit_alt(d[i]);
        *verbraucht = d[i] == 0x1B ? 1 : i + größe;
        if (*verbraucht > p->größe)
        {
            *verbraucht = p->größe;
            return abgelaufen;
        }
        return true;
    }

    g32 zahlen[2] = {0};
    g32 stelle = 0;
    for (i += 1; i < p->größe; ++i)
    {
        char z = d[i];
        if (z >= '0' && z <= '9')
        {
            if (stelle < 2 && zahlen[stelle] < 10000)
            {
                zahlen[stelle] = zahlen[stelle] * 10 + (z - '0');
            }
        }
        else if (z == ';')
        {
            stelle += 1;
        }
        else if (z >= 0x40 && z <= 0x7E)
        {
            *taste = taste_folge(z, zahlen[0], alt ? 3 : zahlen[1]);
            *verbraucht = i + 1;
            return true;
        }
        else if ((unsigned char)z < 0x20)
        {
            break; // abgebrochene Folge: das Steuerzeichen zählt wieder für sich
        }
    }
    *taste = TASTE_KEINE;
    *verbraucht = i;
    return i < p->größe || abgelaufen;
}

// Sammelt bis zum Ende des eingefügten Textes
static w32
eingabe_einfügen_sammeln(DST_eingabe_t* e)
{
    static const char ende[] = "\x1b[201~";
    const g64 n = (g64)sizeof(ende) - 1;
    for (g64 i = 0; i + n <= e->tasten.größe; ++i)
    {
        if (memcmp(e->tasten.daten + i, ende, (size_t)n) == 0)
        {
            dst_puffer_anhängen(&e->kurz, &e->eingefügt, e->tasten.daten, i);
            puffer_ersetzen(&e->dauer, &e->tasten, 0, i + n, "", 0);
            e->fügt_ein = false;
            return true;
        }
    }
    // Der Anfang der Endfolge kann schon da sein
    g64 sicher = e->tasten.größe - (n - 1);
    if (sicher > 0)
    {
        dst_puffer_anhängen(&e->kurz, &e->eingefügt, e->tasten.daten, sicher);
        puffer_ersetzen(&e->dauer, &e->tasten, 0, sicher, "", 0);
    }
    return false;
}

static void
eingabe_suche_beenden(DST_eingabe_t* e, w32 übernehmen)
{
    e->sucht = false;
    e->such_fehlt = false;
    puffer_kürzen(&e->suchtext, 0);
    if (!übernehmen)
    {
        eingabe_verlauf_gehen(e, bis_sf_anzahl(&e->verlauf));
    }
}

// Wahr, wenn die Taste zur Suche gehörte; sonst endet die Suche und die Taste wirkt wie immer
static w32
eingabe_suche_taste(DST_eingabe_t* e, TASTE_e taste, const char* daten, g64 größe)
{
    switch (taste)
    {
        case TASTE_ZEICHEN:
            dst_puffer_anhängen(&e->kurz, &e->suchtext, daten, größe);
            // Der gezeigte Eintrag kann weiter passen
            eingabe_suchen(e, e->verlauf_stelle + (e->verlauf_stelle < bis_sf_anzahl(&e->verlauf)), false);
            return true;
        case TASTE_RÜCK:
            while (e->suchtext.größe > 0)
            {
                puffer_kürzen(&e->suchtext, e->suchtext.größe - 1);
                if ((e->suchtext.daten[e->suchtext.größe] & 0xC0) != 0x80)
                {
                    break;
                }
            }
            eingabe_suchen(e, bis_sf_anzahl(&e->verlauf), false);
            return true;
        case TASTE_SUCHEN:
            eingabe_suchen(e, e->verlauf_stelle, true);
            return true;
        case TASTE_ABBRECHEN:
        case TASTE_VERWERFEN:
            eingabe_suche_beenden(e, false);
            return true;
        case TASTE_ESC:
            eingabe_suche_beenden(e, true);
            return true;
        case TASTE_KEINE:
            return true;
        default:
            eingabe_suche_beenden(e, true);
            return false;
    }
}

static DST_eingabe_ereignis_e
eingabe_taste(DST_eingabe_t* e, TASTE_e taste, const char* daten, g64 größe)
{
    if (e->sucht && eingabe_suche_taste(e, taste, daten, größe))
    {
        return DST_EINGABE_GEÄNDERT;
    }

    w32 blätterte = e->blättert;
    e->blättert = false;
    g32 änderung = e->letzte_änderung;
    if (taste != TASTE_HOCH && taste != TASTE_RUNTER)
    {
        e->wunsch_spalte = -1;
    }
    if (taste != TASTE_ZEICHEN && taste != TASTE_RÜCK && taste != TASTE_ENTFERNEN)
    {
        e->letzte_änderung = EINGABE_ÄNDERUNG_KEINE;
    }

    switch (taste)
    {
        case TASTE_ZEICHEN:
            if (größe == 1 && klammer_auf(daten[0]) != '\0')
            {
                eingabe_klammer_ausrücken(e, daten[0]);
            }
            // Je Wort ein Schritt beim Rückgängigmachen
            if (daten[0] == ' ' && änderung == EINGABE_ÄNDERUNG_TIPPEN && e->cursor > 0 && e->text.daten[e->cursor - 1] != ' ')
            {
                e->letzte_änderung = EINGABE_ÄNDERUNG_KEINE;
            }
            eingabe_einfügen(e, daten, größe, EINGABE_ÄNDERUNG_TIPPEN);
            break;
        case TASTE_EINGABE:
        {
            g64 rest = e->cursor;
            while (rest < e->text.größe && (e->text.daten[rest] == ' ' || e->text.daten[rest] == '\n'))
            {
                rest += 1;
            }
            if (rest == e->text.größe && e->vollständig(e->kontext, dst_eingabe_text(e)))
            {
                return DST_EINGABE_ABGESCHICKT;
            }
            eingabe_neue_zeile(e);
            break;
        }
        case TASTE_NEUE_ZEILE:
            eingabe_neue_zeile(e);
            break;
        case TASTE_TABULATOR:
            eingabe_einfügen(e, "    ", tabulator_breite(eingabe_spalte(e, e->cursor)), EINGABE_ÄNDERUNG_EINZELN);
            break;
        case TASTE_AUSRÜCKEN:
        {
            g64 anfang = eingabe_zeilen_anfang(e, e->cursor);
            g64 weg = eingabe_einrückung(e, anfang);
            weg = weg > EINGABE_EINRÜCKUNG ? EINGABE_EINRÜCKUNG : weg;
            eingabe_ändern(e, anfang, anfang + weg, "", 0, EINGABE_ÄNDERUNG_EINZELN);
            break;
        }
        case TASTE_LINKS:        e->cursor = eingabe_voriges(e, e->cursor); break;
        case TASTE_RECHTS:       e->cursor = eingabe_nächstes(e, e->cursor); break;
        case TASTE_WORT_LINKS:   e->cursor = eingabe_wort_links(e, e->cursor); break;
        case TASTE_WORT_RECHTS:  e->cursor = eingabe_wort_rechts(e, e->cursor); break;
        case TASTE_ZEILE_ANFANG: e->cursor = eingabe_zeilen_anfang(e, e->cursor); break;
        case TASTE_ZEILE_ENDE:   e->cursor = eingabe_zeilen_ende(e, e->cursor); break;
        case TASTE_ANFANG:       e->cursor = 0; break;
        case TASTE_ENDE:         e->cursor = e->text.größe; break;
        case TASTE_HOCH:         eingabe_senkrecht(e, true, blätterte); break;
        case TASTE_RUNTER:       eingabe_senkrecht(e, false, blätterte); break;
        case TASTE_VERLAUF_ZURÜCK: eingabe_verlauf_schritt(e, true); break;
        case TASTE_VERLAUF_VOR:    eingabe_verlauf_schritt(e, false); break;
        case TASTE_RÜCK:
        {
            // In der Einrückung eine ganze Stufe
            g64 anfang = eingabe_zeilen_anfang(e, e->cursor);
            g64 von = eingabe_voriges(e, e->cursor);
            if (e->cursor > anfang && eingabe_einrückung(e, anfang) >= e->cursor - anfang)
            {
                von = anfang + (e->cursor - anfang - 1) / EINGABE_EINRÜCKUNG * EINGABE_EINRÜCKUNG;
            }
            eingabe_ändern(e, von, e->cursor, "", 0, EINGABE_ÄNDERUNG_LÖSCHEN);
            break;
        }
        case TASTE_DATEIENDE:
            if (e->text.größe == 0)
            {
                return DST_EINGABE_ENDE;
            }
            eingabe_ändern(e, e->cursor, eingabe_nächstes(e, e->cursor), "", 0, EINGABE_ÄNDERUNG_LÖSCHEN);
            break;
        case TASTE_ENTFERNEN:
            eingabe_ändern(e, e->cursor, eingabe_nächstes(e, e->cursor), "", 0, EINGABE_ÄNDERUNG_LÖSCHEN);
            break;
        case TASTE_WORT_LÖSCHEN_LINKS:  eingabe_ausschneiden(e, eingabe_wort_links(e, e->cursor), e->cursor); break;
        case TASTE_WORT_LÖSCHEN_RECHTS: eingabe_ausschneiden(e, e->cursor, eingabe_wort_rechts(e, e->cursor)); break;
        case TASTE_LÖSCHEN_BIS_ANFANG:  eingabe_ausschneiden(e, eingabe_zeilen_anfang(e, e->cursor), e->cursor); break;
        case TASTE_LÖSCHEN_BIS_ENDE:
        {
            g64 ende = eingabe_zeilen_ende(e, e->cursor);
            eingabe_ausschneiden(e, e->cursor, ende == e->cursor && ende < e->text.größe ? ende + 1 : ende);
            break;
        }
        case TASTE_ABLAGE:
            eingabe_einfügen(e, e->ablage.daten, e->ablage.größe, EINGABE_ÄNDERUNG_EINZELN);
            break;
        case TASTE_RÜCKGÄNGIG:  eingabe_schritt_zurück(e, false); break;
        case TASTE_WIEDERHOLEN: eingabe_schritt_zurück(e, true); break;
        case TASTE_SUCHEN:      e->sucht = true; break;
        case TASTE_VERWERFEN:   return DST_EINGABE_VERWORFEN;
        case TASTE_LEEREN:      return DST_EINGABE_LEEREN;
        case TASTE_EINFÜGEN_BEGINNT:
        case TASTE_ESC:
        case TASTE_ABBRECHEN:
        case TASTE_KEINE: break;
    }
    return DST_EINGABE_GEÄNDERT;
}

DST_eingabe_ereignis_e
dst_eingabe_schritt(DST_eingabe_t* e, w32 abgelaufen)
{
    if (e->fügt_ein)
    {
        if (!eingabe_einfügen_sammeln(e))
        {
            return DST_EINGABE_NICHTS;
        }
        eingabe_eingefügtes_übernehmen(e);
        if (e->sucht)
        {
            eingabe_suchen(e, bis_sf_anzahl(&e->verlauf), false);
        }
        return DST_EINGABE_GEÄNDERT;
    }

    TASTE_e taste = TASTE_KEINE;
    g64 verbraucht = 0;
    if (!taste_lesen(&e->tasten, abgelaufen, &taste, &verbraucht))
    {
        return DST_EINGABE_NICHTS;
    }
    char zeichen[4] = {0};
    g64 größe = verbraucht < 4 ? verbraucht : 4;
    memcpy(zeichen, e->tasten.daten, (size_t)größe);
    puffer_ersetzen(&e->dauer, &e->tasten, 0, verbraucht, "", 0);
    if (taste == TASTE_EINFÜGEN_BEGINNT)
    {
        e->fügt_ein = true;
        e->wunsch_spalte = -1;
        e->blättert = false;
        return dst_eingabe_schritt(e, abgelaufen);
    }
    return eingabe_taste(e, taste, zeichen, größe);
}

void
dst_eingabe_tasten(DST_eingabe_t* e, const char* daten, g64 größe)
{
    dst_puffer_anhängen(&e->dauer, &e->tasten, daten, größe);
}

BIS_text_t
dst_eingabe_text(const DST_eingabe_t* e)
{
    return puffer_als_text(&e->text);
}

void
dst_eingabe_init(DST_eingabe_t* e, DST_eingabe_vollständig_fn vollständig, void* kontext)
{
    memset(e, 0, sizeof(*e));
    e->dauer = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    e->kurz = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    e->vollständig = vollständig;
    e->kontext = kontext;
    bis_sf_init(&e->verlauf);
    dst_eingabe_beginnen(e);
}

void
dst_eingabe_zerstören(DST_eingabe_t* e)
{
    bis_speicher_arena_zerstören(&e->kurz);
    bis_speicher_arena_zerstören(&e->dauer);
}

void
dst_eingabe_beginnen(DST_eingabe_t* e)
{
    // Ein offenes Einfügen gibt es hier nie: Abgeschickt wird nur mit einer Taste danach
    e->kurz.Zurücksetzen(&e->kurz);
    e->fügt_ein = false;
    e->eingefügt = (DST_puffer_t){0};
    e->text = (DST_puffer_t){0};
    e->suchtext = (DST_puffer_t){0};
    puffer_platz(&e->kurz, &e->text, 0);
    puffer_platz(&e->kurz, &e->suchtext, 0);
    e->cursor = 0;
    e->wunsch_spalte = -1;
    bis_sf_init(&e->rückgängig);
    bis_sf_init(&e->wiederholen);
    e->letzte_änderung = EINGABE_ÄNDERUNG_KEINE;
    e->verlauf_stelle = bis_sf_anzahl(&e->verlauf);
    e->entwurf = bis_text("");
    e->blättert = false;
    e->sucht = false;
    e->such_fehlt = false;
    dst_eingabe_bild_vergessen(e);
}

// --- Zeichnen ---

typedef struct eingabe_zeile_t
{
    g64 von, bis;
    g32 breite;  // samt Bereitschaftszeichen
    w32 beginnt; // erste Bildschirmzeile einer Zeile des Textes
} eingabe_zeile_t;

typedef BIS_SegmentFeld(eingabe_zeile_t) eingabe_zeilen_t;

void
dst_eingabe_bild_vergessen(DST_eingabe_t* e)
{
    e->bild_cursor_zeile = 0;
    e->bild_oben = 0;
    e->bild_zeilen = 0;
}

static void
bild_folge(BIS_speicher_t* speicher, DST_puffer_t* ziel, g32 zahl, char abschluss)
{
    if (zahl > 0)
    {
        char folge[32];
        snprintf(folge, sizeof(folge), "\x1b[%d%c", (int)zahl, abschluss);
        puffer_text(speicher, ziel, folge);
    }
}

// Zeilen über dem Cursor im alten Bild, wenn das Fenster jetzt `spalten` breit ist
static g32
bild_zeilen_darüber(const DST_eingabe_t* e, g32 spalten)
{
    if (e->bild_zeilen == 0 || spalten >= e->bild_spalten)
    {
        return e->bild_cursor_zeile;
    }
    g32 erg = 0;
    for (g32 i = 0; i < e->bild_cursor_zeile; ++i)
    {
        erg += e->bild_breiten[i] > spalten ? (e->bild_breiten[i] + spalten - 1) / spalten : 1;
    }
    return erg;
}

void
dst_eingabe_zeichnen(
    DST_eingabe_t* e,
    const DST_eingabe_farbe_t* farben,
    g32 anzahl,
    g32 spalten,
    g32 zeilen,
    w32 abschluss,
    BIS_speicher_t* speicher,
    DST_puffer_t* ziel)
{
    const g32 max_zeilen = (g32)(sizeof(e->bild_breiten) / sizeof(e->bild_breiten[0]));
    spalten = spalten < 8 ? 8 : spalten;
    zeilen = zeilen < 1 ? 1 : zeilen > max_zeilen ? max_zeilen : zeilen;

    DST_puffer_t bereit = {0};
    puffer_text(speicher, &bereit, ">> ");
    if (e->sucht && !abschluss)
    {
        puffer_kürzen(&bereit, 0);
        puffer_text(speicher, &bereit, e->such_fehlt ? "nicht gefunden »" : "suche »");
        dst_puffer_anhängen(speicher, &bereit, e->suchtext.daten, e->suchtext.größe);
        puffer_text(speicher, &bereit, "«: ");
    }
    g32 bereit_breite = 0;
    for (g64 i = 0; i < bereit.größe;)
    {
        g32 breite = 0;
        i = eingabe_weiter(bereit.daten, bereit.größe, i, &breite);
        bereit_breite += breite;
    }
    if (bereit_breite > spalten - 4)
    {
        puffer_kürzen(&bereit, 0);
        bereit_breite = 0;
    }

    // Umbrechen. Die letzte Spalte bleibt frei, dort verhalten sich Terminals verschieden
    eingabe_zeilen_t bild;
    bis_sf_init(&bild);
    eingabe_zeile_t zeile = { .breite = bereit_breite, .beginnt = true };
    g32 cursor_zeile = 0;
    g32 cursor_spalte = 0;
    g32 text_spalte = 0;
    const char* text = e->text.daten;
    for (g64 i = 0;;)
    {
        g32 breite = 0;
        g64 danach = eingabe_weiter(text, e->text.größe, i, &breite);
        w32 umbruch = i < e->text.größe && text[i] == '\n';
        if (i < e->text.größe && text[i] == '\t')
        {
            breite = tabulator_breite(text_spalte);
        }
        if (umbruch)
        {
            breite = 0;
        }
        if (zeile.breite + breite > spalten - 1 && zeile.bis > zeile.von)
        {
            bis_sf_hinzufügen(speicher, &bild, zeile);
            zeile = (eingabe_zeile_t){ .von = i, .bis = i };
            text_spalte = 0; // gezeichnet wird Zeile für Zeile, Tabulatoren zählen also ab hier
            breite = i < e->text.größe && text[i] == '\t' ? tabulator_breite(0) : breite;
        }
        if (i == e->cursor)
        {
            cursor_zeile = (g32)bis_sf_anzahl(&bild);
            cursor_spalte = zeile.breite;
        }
        if (i >= e->text.größe)
        {
            break;
        }
        if (umbruch)
        {
            bis_sf_hinzufügen(speicher, &bild, zeile);
            zeile = (eingabe_zeile_t){ .von = danach, .bis = danach, .breite = 3, .beginnt = true };
            text_spalte = 0;
        }
        else
        {
            zeile.bis = danach;
            zeile.breite += breite;
            text_spalte += breite;
        }
        i = danach;
    }
    bis_sf_hinzufügen(speicher, &bild, zeile);

    // Zum Anfang des alten Bildes; »2026« lässt Terminals, die es kennen, erst am Ende neu zeichnen
    puffer_text(speicher, ziel, "\x1b[?2026h\x1b[?25l");
    bild_folge(speicher, ziel, bild_zeilen_darüber(e, spalten), 'A');
    puffer_text(speicher, ziel, "\r\x1b[J");

    g32 gesamt = (g32)bis_sf_anzahl(&bild);
    g32 oben = 0;
    g32 unten = gesamt;
    if (!abschluss && gesamt > zeilen)
    {
        oben = e->bild_oben;
        oben = cursor_zeile < oben ? cursor_zeile : cursor_zeile >= oben + zeilen ? cursor_zeile - zeilen + 1 : oben;
        oben = oben > gesamt - zeilen ? gesamt - zeilen : oben;
        unten = oben + zeilen;
    }

    g32 farbe = 0;
    for (g32 z = oben; z < unten; ++z)
    {
        const eingabe_zeile_t* b = bis_sf_element(&bild, z);
        if (z > oben)
        {
            puffer_text(speicher, ziel, "\r\n");
        }
        if (b->beginnt)
        {
            puffer_text(speicher, ziel, z == 0 ? bereit.daten : ".. ");
        }

        const char* stil = NULL;
        g32 spalte = 0;
        for (g64 i = b->von; i < b->bis;)
        {
            while (farbe < anzahl && farben[farbe].bis <= i)
            {
                farbe += 1;
            }
            const char* neu = farbe < anzahl && farben[farbe].von <= i ? farben[farbe].stil : NULL;
            if (neu != stil)
            {
                puffer_text(speicher, ziel, "\x1b[0");
                if (neu != NULL)
                {
                    puffer_text(speicher, ziel, ";");
                    puffer_text(speicher, ziel, neu);
                }
                puffer_text(speicher, ziel, "m");
                stil = neu;
            }
            g32 breite = 0;
            g64 danach = eingabe_weiter(text, e->text.größe, i, &breite);
            if (text[i] == '\t')
            {
                breite = tabulator_breite(spalte);
                dst_puffer_anhängen(speicher, ziel, "    ", breite);
            }
            else
            {
                dst_puffer_anhängen(speicher, ziel, text + i, danach - i);
            }
            spalte += breite;
            i = danach;
        }
        if (stil != NULL)
        {
            puffer_text(speicher, ziel, "\x1b[0m");
        }
        if (z - oben < max_zeilen)
        {
            e->bild_breiten[z - oben] = b->breite;
        }
    }

    if (abschluss)
    {
        puffer_text(speicher, ziel, "\r\n");
        dst_eingabe_bild_vergessen(e);
    }
    else
    {
        bild_folge(speicher, ziel, unten - 1 - cursor_zeile, 'A');
        puffer_text(speicher, ziel, "\r");
        bild_folge(speicher, ziel, cursor_spalte, 'C');
        e->bild_oben = oben;
        e->bild_zeilen = unten - oben;
        e->bild_spalten = spalten;
        e->bild_cursor_zeile = cursor_zeile - oben;
    }
    puffer_text(speicher, ziel, "\x1b[?25h\x1b[?2026l");
}
