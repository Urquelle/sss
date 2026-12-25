#include "spf/x64_inspektion.h"

#include "bis/bs.h"
#include "bis/tabelle.h"
#include "spf/datentyp.h"
#include "spf/version.h"

#include <stdio.h>
#include <string.h>

// =========================================================================
// Typen, unabhängig vom Format
// =========================================================================

typedef enum INSP_art_e
{
    INSP_LEER = 0, // kein Inhalt bekannt
    INSP_GANZ,
    INSP_DEZIMAL,
    INSP_BOOL,
    INSP_ZEICHEN,
    INSP_ZEIGER,
    INSP_FELD,
    INSP_STRUKTUR,
    INSP_UNION,
    INSP_AUFZÄHLUNG,
    INSP_ROUTINE,
} INSP_art_e;

typedef struct INSP_mitglied_t
{
    BIS_text_t name;
    g32 typ;     // Aufzählung: unbenutzt
    g64 versatz; // Aufzählung: der Wert
} INSP_mitglied_t;

typedef struct INSP_typ_t
{
    INSP_art_e art;
    w32 ist_variante; // mit Nutzlast: Mitglieder `art` und `inhalt`, als Union `art` und der Zeiger
    BIS_text_t name;
    g64 größe;
    w32 vorzeichenlos;
    g32 ziel;   // Zeiger und Feld
    g64 anzahl; // Feld
    BIS_SegmentFeld(INSP_mitglied_t) mitglieder;
    BIS_SegmentFeld(INSP_mitglied_t) innere; // Typen namens `Dieser::Name`
} INSP_typ_t;

typedef struct INSP_ableitung_t
{
    g32 art;
    g32 ziel;
} INSP_ableitung_t;

typedef struct INSP_bau_t
{
    BIS_speicher_t* speicher;
    SPF_ir_modul_t* modul;
    const SPF_x64_inspektion_t* insp;
    const n32* global_versätze;
    n32 text_größe;
    BIS_SegmentFeld(INSP_typ_t) typen;
    BIS_tabelle_t* typ_index; // Bytes des SEM_datentyp_t* -> Nummer + 1
    BIS_tabelle_t* kurznamen; // ohne den inneren Zusatz `~2` vergeben
    BIS_tabelle_t* abgeleitet; // Zeiger und Sichten: Bytes von INSP_ableitung_t -> Nummer + 1
    g32 zeichen;
    g32 n64;
    g32 leer;
    BIS_text_t* pfade; // je Quelle, vollständig
} INSP_bau_t;

// Bytes und Relokationen eines Abschnitts
typedef struct INSP_abschnitt_t
{
    SPF_x64_binaer_t b;
    BIS_SegmentFeld(SPF_x64_relok_t) reloks;
} INSP_abschnitt_t;

static g32 insp_typ(INSP_bau_t* i, SEM_datentyp_t* dt);

static BIS_text_t
insp_text_kopieren(INSP_bau_t* i, BIS_text_t text)
{
    char* daten = (char*)i->speicher->Anfordern(i->speicher, text.größe + 1);
    memcpy(daten, text.daten != NULL ? text.daten : "", (size_t)text.größe);
    daten[text.größe] = '\0';
    return (BIS_text_t){ .daten = daten, .größe = text.größe, .länge = text.größe };
}

static w32
insp_beginnt_mit(BIS_text_t text, g64 stelle, const char* anfang)
{
    g64 größe = (g64)strlen(anfang);
    return stelle + größe <= text.größe && memcmp(text.daten + stelle, anfang, (size_t)größe) == 0;
}

// Schreibt den Typ ab `stelle` in C++-Schreibweise und liefert die Stelle dahinter
static g64
insp_typ_umschreiben(BIS_json_schreiber_t* z, BIS_text_t text, g64 stelle, g32 tiefe)
{
    w32 stern = insp_beginnt_mit(text, stelle, "*");
    if (tiefe > 32)
    {
        bis_json_schreiber_roh(z, text.daten + stelle, text.größe - stelle);
        return text.größe;
    }
    // In den Namen generischer Ausprägungen steht `*dyn_X`
    if (insp_beginnt_mit(text, stelle + (stern ? 1 : 0), "dyn ") || (stern && insp_beginnt_mit(text, stelle, "*dyn_")))
    {
        bis_json_schreiber_cstr(z, "dyn<");
        stelle = insp_typ_umschreiben(z, text, stelle + (stern ? 5 : 4), tiefe + 1);
        bis_json_schreiber_zeichen(z, '>');
        return stelle;
    }
    if (stern || insp_beginnt_mit(text, stelle, "[*]"))
    {
        stelle = insp_typ_umschreiben(z, text, stelle + (stern ? 1 : 3), tiefe + 1);
        bis_json_schreiber_zeichen(z, '*');
        return stelle;
    }
    if (insp_beginnt_mit(text, stelle, "[]"))
    {
        bis_json_schreiber_cstr(z, "Sicht<");
        stelle = insp_typ_umschreiben(z, text, stelle + 2, tiefe + 1);
        bis_json_schreiber_zeichen(z, '>');
        return stelle;
    }
    if (insp_beginnt_mit(text, stelle, "["))
    {
        g64 anzahl = stelle;
        while (stelle < text.größe && text.daten[stelle] != ']')
        {
            stelle += 1;
        }
        stelle += stelle < text.größe ? 1 : 0;
        g64 breite = stelle - anzahl;
        stelle = insp_typ_umschreiben(z, text, stelle, tiefe + 1);
        bis_json_schreiber_roh(z, text.daten + anzahl, breite);
        return stelle;
    }

    // Name oder Routine; darin zählen Klammern, `;` trennt nur außerhalb
    g32 klammern = 0;
    while (stelle < text.größe)
    {
        char c = text.daten[stelle];
        if (klammern == 0 && (c == ';' || c == ',' || c == ']'))
        {
            break;
        }
        stelle += 1;
        if (klammern == 0 && c == '[')
        {
            bis_json_schreiber_zeichen(z, '<');
            while (stelle < text.größe && text.daten[stelle] != ']')
            {
                g64 vorher = stelle;
                stelle = insp_typ_umschreiben(z, text, stelle, tiefe + 1);
                if (stelle < text.größe && text.daten[stelle] != ']')
                {
                    bis_json_schreiber_zeichen(z, ',');
                    stelle += 1;
                    stelle += stelle < text.größe && text.daten[stelle] == ' ' ? 1 : 0;
                }
                if (stelle == vorher)
                {
                    break;
                }
            }
            bis_json_schreiber_zeichen(z, '>');
            stelle += stelle < text.größe ? 1 : 0;
            continue;
        }
        klammern += c == '(' ? 1 : c == ')' ? -1 : 0;
        bis_json_schreiber_zeichen(z, c);
    }
    return stelle;
}

// `Liste[*Ast]` heißt hier `Liste<Ast*>` und `[]N8` `Sicht<N8>`: Die Werkzeuge zerlegen Namen wie in C++, sonst findet
// etwa Visual Studio die Darstellung dazu nicht
static BIS_text_t
insp_typ_name(INSP_bau_t* i, SEM_datentyp_t* dt)
{
    BIS_json_schreiber_t roh;
    BIS_json_schreiber_t z;
    bis_json_schreiber_init(&roh, bis_bs());
    bis_json_schreiber_init(&z, bis_bs());
    lsp_datentyp_formatieren(&roh, dt, 0);
    BIS_text_t text = bis_json_schreiber_text(&roh);
    g64 stelle = insp_typ_umschreiben(&z, text, 0, 0);
    bis_json_schreiber_roh(&z, text.daten + stelle, text.größe - stelle);
    BIS_text_t erg = insp_text_kopieren(i, bis_json_schreiber_text(&z));
    bis_json_schreiber_zerstören(&z);
    bis_json_schreiber_zerstören(&roh);
    return erg;
}

// `Option<G32>~2` ist eine weitere Ausprägung gleichen Namens; der Zusatz bleibt nur, wenn es nötig ist
static BIS_text_t
insp_kurzname(INSP_bau_t* i, BIS_text_t name)
{
    BIS_text_t kurz = name;
    while (kurz.größe > 0 && kurz.daten[kurz.größe - 1] >= '0' && kurz.daten[kurz.größe - 1] <= '9')
    {
        kurz.größe -= 1;
    }
    kurz.größe -= 1;
    if (kurz.größe <= 0 || kurz.größe == name.größe - 1 || kurz.daten[kurz.größe] != '~')
    {
        kurz = name;
    }
    kurz = insp_text_kopieren(i, kurz);
    if (bis_tabelle_suchen(i->kurznamen, kurz) != NULL)
    {
        return name;
    }
    bis_tabelle_setzen(i->speicher, i->kurznamen, kurz, (void*)(uintptr_t)1);
    return kurz;
}

static g32
insp_typ_anlegen(INSP_bau_t* i, INSP_art_e art, BIS_text_t name, g64 größe)
{
    INSP_typ_t neu = { .art = art, .name = name, .größe = größe, .ziel = -1 };
    bis_sf_init(&neu.mitglieder);
    bis_sf_init(&neu.innere);
    bis_sf_hinzufügen(i->speicher, &i->typen, neu);
    return (g32)bis_sf_anzahl(&i->typen) - 1;
}

static INSP_typ_t*
insp_t(INSP_bau_t* i, g32 typ)
{
    return bis_sf_element(&i->typen, (n64)typ);
}

static void
insp_mitglied(INSP_bau_t* i, g32 typ, BIS_text_t name, g32 mitglied_typ, g64 versatz)
{
    INSP_mitglied_t m = { .name = name, .typ = mitglied_typ, .versatz = versatz };
    bis_sf_hinzufügen(i->speicher, &insp_t(i, typ)->mitglieder, m);
}

static g32
insp_zeiger_auf(INSP_bau_t* i, g32 ziel)
{
    g32 typ = insp_typ_anlegen(i, INSP_ZEIGER, (BIS_text_t){0}, 8);
    insp_t(i, typ)->ziel = ziel;
    return typ;
}

static BIS_text_t insp_name_mit(INSP_bau_t* i, const char* davor, BIS_text_t name, const char* danach);

// Legt den Typ `Äußerer::Name` an
static g32
insp_inneren_typ_anlegen(INSP_bau_t* i, g32 äußerer, INSP_art_e art, BIS_text_t name, g64 größe)
{
    BIS_text_t voll = insp_name_mit(i, insp_name_mit(i, "", insp_t(i, äußerer)->name, "::").daten, name, "");
    INSP_mitglied_t m = { .name = name, .typ = insp_typ_anlegen(i, art, voll, größe) };
    bis_sf_hinzufügen(i->speicher, &insp_t(i, äußerer)->innere, m);
    return m.typ;
}

static BIS_text_t
insp_name_mit(INSP_bau_t* i, const char* davor, BIS_text_t name, const char* danach)
{
    g64 größe = name.größe + (g64)(strlen(davor) + strlen(danach));
    char* daten = (char*)i->speicher->Anfordern(i->speicher, größe + 1);
    snprintf(daten, (size_t)größe + 1, "%s%.*s%s", davor, (int)name.größe, name.daten != NULL ? name.daten : "", danach);
    return (BIS_text_t){ .daten = daten, .größe = größe, .länge = größe };
}

// Kennzahl als Aufzählung; mit Nutzlast zusätzlich eine Union, in der jeder Eintrag unter seinem Namen liegt
static void
insp_variante_füllen(INSP_bau_t* i, g32 typ, SEM_datentyp_t* dt)
{
    g32 einträge = bis_feld_anzahl(dt->variante.einträge);
    if (dt->variante.ist_nische)
    {
        // Eine Union: `art` liest den Zeiger als Kennzahl, 0 heißt so wie der leere Eintrag
        insp_t(i, typ)->ist_variante = true;
        g32 leer = insp_inneren_typ_anlegen(i, typ, INSP_AUFZÄHLUNG, bis_text("Art"), 8);
        insp_mitglied(i, typ, bis_text("art"), leer, 0);
        for (g32 n = 0; n < einträge; ++n)
        {
            SEM_datentyp_variante_eintrag_t* e = bis_feld_zgr_element(dt->variante.einträge, n);
            if (e->tag == dt->variante.nische_voll_tag)
            {
                insp_mitglied(i, typ, e->name, insp_typ(i, dt->variante.nische_typ), 0);
            }
            else
            {
                insp_mitglied(i, leer, e->name, -1, 0);
            }
        }
        return;
    }

    g32 kennung = typ;
    g64 tag_größe = dt->variante.tag_typ != NULL ? dt->variante.tag_typ->größe : 4;
    if (dt->variante.hat_payload)
    {
        kennung = insp_inneren_typ_anlegen(i, typ, INSP_AUFZÄHLUNG, bis_text("Art"), tag_größe);
    }
    for (g32 n = 0; n < einträge; ++n)
    {
        SEM_datentyp_variante_eintrag_t* e = bis_feld_zgr_element(dt->variante.einträge, n);
        insp_mitglied(i, kennung, e->name, -1, e->tag);
    }
    if (!dt->variante.hat_payload)
    {
        return;
    }

    insp_t(i, typ)->ist_variante = true;
    g64 versatz = dt->variante.payload_versatz;
    g32 inhalt = insp_inneren_typ_anlegen(i, typ, INSP_UNION, bis_text("Inhalt"), dt->größe - versatz);
    for (g32 n = 0; n < einträge; ++n)
    {
        SEM_datentyp_variante_eintrag_t* e = bis_feld_zgr_element(dt->variante.einträge, n);
        g32 inneres = -1;
        if (e->einzel_typ != NULL)
        {
            inneres = insp_typ(i, e->einzel_typ);
        }
        else if (e->felder_schablone != NULL)
        {
            // Die Felder gehören zum Fall: Auch ihr Typ heißt `Befund::Hoch`
            inneres = insp_typ(i, e->felder_schablone);
            insp_t(i, inneres)->name = insp_name_mit(i, insp_name_mit(i, "", insp_t(i, typ)->name, "::").daten, e->name, "");
            INSP_mitglied_t m = { .name = e->name, .typ = inneres };
            bis_sf_hinzufügen(i->speicher, &insp_t(i, typ)->innere, m);
        }
        else if (bis_feld_anzahl(e->tupel_typen) > 0)
        {
            inneres = insp_inneren_typ_anlegen(i, typ, INSP_STRUKTUR, e->name, e->payload_größe);
            for (g32 m = 0; m < bis_feld_anzahl(e->tupel_typen); ++m)
            {
                char stelle[16];
                snprintf(stelle, sizeof(stelle), "_%d", m);
                g32 element = insp_typ(i, *(SEM_datentyp_t**)bis_feld_zgr_element(e->tupel_typen, m));
                insp_mitglied(i, inneres, insp_text_kopieren(i, bis_text(stelle)), element,
                    *(g64*)bis_feld_zgr_element(e->tupel_versätze, m));
            }
        }
        if (inneres >= 0 && insp_t(i, inneres)->art != INSP_LEER)
        {
            insp_mitglied(i, inhalt, e->name, inneres, 0);
        }
    }
    insp_mitglied(i, typ, bis_text("art"), kennung, 0);
    insp_mitglied(i, typ, bis_text("inhalt"), inhalt, versatz);
}

static g32
insp_typ(INSP_bau_t* i, SEM_datentyp_t* dt)
{
    dt = dt != NULL ? sem_datentyp_voll(dt) : NULL;
    if (dt == NULL)
    {
        return i->leer;
    }
    char* bytes = (char*)i->speicher->Anfordern(i->speicher, (g64)sizeof(dt));
    memcpy(bytes, &dt, sizeof(dt));
    BIS_text_t schlüssel = { .daten = bytes, .größe = (g64)sizeof(dt), .länge = (g64)sizeof(dt) };
    void* bekannt = bis_tabelle_suchen(i->typ_index, schlüssel);
    if (bekannt != NULL)
    {
        return (g32)((uintptr_t)bekannt - 1);
    }

    INSP_art_e art = INSP_LEER;
    w32 dyn = dt->art == SPF_DATENTYP_ART_DYN;
    if (dt->art == SPF_DATENTYP_ART_ZEIGER && dt->zeiger.basis != NULL)
    {
        g32 basis_art = sem_datentyp_voll(dt->zeiger.basis)->art;
        dyn = basis_art == SPF_DATENTYP_ART_DYN || basis_art == SPF_DATENTYP_ART_VERTRAG;
    }
    switch (dt->art)
    {
        case SPF_DATENTYP_ART_GANZE_ZAHL:   art = INSP_GANZ; break;
        case SPF_DATENTYP_ART_DEZIMAL_ZAHL: art = INSP_DEZIMAL; break;
        case SPF_DATENTYP_ART_BOOL:         art = INSP_BOOL; break;
        case SPF_DATENTYP_ART_ZEIGER:       art = dyn ? INSP_STRUKTUR : INSP_ZEIGER; break;
        case SPF_DATENTYP_ART_ROUTINE:      art = INSP_ZEIGER; break;
        case SPF_DATENTYP_ART_FELD:         art = dt->feld.anzahl >= 0 ? INSP_FELD : INSP_STRUKTUR; break;
        case SPF_DATENTYP_ART_BÜNDEL:       art = INSP_FELD; break;
        case SPF_DATENTYP_ART_TEXT:
        case SPF_DATENTYP_ART_DYN:
        case SPF_DATENTYP_ART_SCHABLONE:    art = INSP_STRUKTUR; break;
        case SPF_DATENTYP_ART_VEREINIGUNG:  art = INSP_UNION; break;
        case SPF_DATENTYP_ART_VARIANTE:
            art = dt->variante.ist_nische ? INSP_UNION : dt->variante.hat_payload ? INSP_STRUKTUR : INSP_AUFZÄHLUNG;
            break;
        default: break;
    }
    if (dt->ist_undurchsichtig || dt->größe <= 0)
    {
        art = art == INSP_ZEIGER ? art : INSP_LEER;
    }

    // `*Ast` und `[]G32` gibt es je Modul neu; gleiche Namen trennt CodeView mit einem Zusatz, den lldb anzeigt
    INSP_ableitung_t ableitung = { .art = (g32)art, .ziel = -1 };
    BIS_text_t abgeleitet = {0};
    if ((dt->art == SPF_DATENTYP_ART_FELD && art == INSP_STRUKTUR) || (dt->art == SPF_DATENTYP_ART_ZEIGER && !dyn))
    {
        ableitung.ziel = insp_typ(i, dt->art == SPF_DATENTYP_ART_FELD ? dt->feld.basis : dt->zeiger.basis);
        abgeleitet = insp_text_kopieren(i, (BIS_text_t){ .daten = (char*)&ableitung, .größe = (g64)sizeof(ableitung) });
        void* gleicher = bis_tabelle_suchen(i->abgeleitet, abgeleitet);
        if (gleicher != NULL)
        {
            bis_tabelle_setzen(i->speicher, i->typ_index, schlüssel, gleicher);
            return (g32)((uintptr_t)gleicher - 1);
        }
    }

    // Erst eintragen, dann füllen: Schablonen verweisen über Zeiger auf sich selbst
    g32 typ = insp_typ_anlegen(i, art, insp_kurzname(i, insp_typ_name(i, dt)), dt->größe);
    bis_tabelle_setzen(i->speicher, i->typ_index, schlüssel, (void*)(uintptr_t)(typ + 1));
    if (abgeleitet.größe > 0)
    {
        bis_tabelle_setzen(i->speicher, i->abgeleitet, abgeleitet, (void*)(uintptr_t)(typ + 1));
    }
    insp_t(i, typ)->vorzeichenlos = art == INSP_GANZ && sem_datentyp_ist_vorzeichenlos(dt);
    if (art == INSP_LEER)
    {
        return typ;
    }

    if (dyn)
    {
        SEM_datentyp_t* innen = dt->art == SPF_DATENTYP_ART_ZEIGER ? sem_datentyp_voll(dt->zeiger.basis) : dt;
        BIS_text_t name = insp_typ_name(i, innen);
        insp_t(i, typ)->name = insp_beginnt_mit(name, 0, "dyn<") ? name : insp_name_mit(i, "dyn<", name, ">");
        insp_mitglied(i, typ, bis_text("daten"), insp_zeiger_auf(i, i->leer), 0);
        insp_mitglied(i, typ, bis_text("methoden"), insp_zeiger_auf(i, i->leer), 8);
        return typ;
    }
    switch (dt->art)
    {
        case SPF_DATENTYP_ART_TEXT:
            insp_mitglied(i, typ, bis_text("daten"), insp_zeiger_auf(i, i->zeichen), 0);
            insp_mitglied(i, typ, bis_text("länge"), i->n64, 8);
            break;
        case SPF_DATENTYP_ART_ZEIGER:
        {
            g32 ziel = insp_typ(i, dt->zeiger.basis);
            insp_t(i, typ)->ziel = ziel;
        } break;
        case SPF_DATENTYP_ART_ROUTINE:
        {
            g32 ziel = insp_typ_anlegen(i, INSP_ROUTINE, insp_t(i, typ)->name, 0);
            insp_t(i, typ)->ziel = ziel;
            insp_t(i, typ)->größe = 8;
        } break;
        case SPF_DATENTYP_ART_FELD:
        {
            g32 element = insp_typ(i, dt->feld.basis);
            if (dt->feld.anzahl >= 0)
            {
                insp_t(i, typ)->ziel = element;
                insp_t(i, typ)->anzahl = dt->feld.anzahl;
                break;
            }
            insp_mitglied(i, typ, bis_text("daten"), insp_zeiger_auf(i, element), 0);
            insp_mitglied(i, typ, bis_text("länge"), i->n64, 8);
        } break;
        case SPF_DATENTYP_ART_BÜNDEL:
        {
            g32 element = insp_typ(i, dt->bündel.basis);
            insp_t(i, typ)->ziel = element;
            insp_t(i, typ)->anzahl = dt->bündel.anzahl;
        } break;
        case SPF_DATENTYP_ART_SCHABLONE:
        case SPF_DATENTYP_ART_VEREINIGUNG:
            for (g32 n = 0; n < bis_feld_anzahl(dt->schablone.eigenschaften); ++n)
            {
                SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, n);
                insp_mitglied(i, typ, e->name, insp_typ(i, e->datentyp), e->versatz);
            }
            break;
        case SPF_DATENTYP_ART_VARIANTE:
            insp_variante_füllen(i, typ, dt);
            break;
        default:
            break;
    }
    return typ;
}

// =========================================================================
// Gemeinsame Helfer
// =========================================================================

static void
insp_abschnitt_init(INSP_bau_t* i, INSP_abschnitt_t* a)
{
    bin_init(i->speicher, &a->b);
    bis_sf_init(&a->reloks);
}

// Platz für eine Adresse; der Addend steht auch im Abschnitt selbst, dort liest ihn COFF
static void
insp_relok(INSP_abschnitt_t* a, SPF_x64_relok_art_e art, BIS_text_t symbol, g64 addend)
{
    SPF_x64_relok_t r = { .versatz = bin_pos(&a->b), .art = art, .symbol = symbol, .addend = addend };
    bis_sf_hinzufügen(a->b.speicher, &a->reloks, r);
    switch (art)
    {
        case SPF_X64_RELOK_ADDR64:      bin_u64(&a->b, (n64)addend); break;
        case SPF_X64_RELOK_ABSCHNITT16: bin_u16(&a->b, 0); break;
        default:                        bin_u32(&a->b, (n32)addend); break;
    }
}

static void
insp_name(SPF_x64_binaer_t* b, BIS_text_t name)
{
    g64 größe = name.größe < 3000 ? name.größe : 3000; // CodeView: ein Datensatz fasst höchstens 64 KiB
    bin_bytes(b, name.daten, (n32)größe);
    bin_u8(b, 0);
}

static void
insp_zusatz(INSP_bau_t* i, SPF_x64_objekt_eingabe_t* eingabe, const char* name, w32 geladen, n32 ausrichtung,
    const INSP_abschnitt_t* a)
{
    SPF_x64_objekt_puffer_t flach = {0};
    if (bin_pos(&a->b) == 0 || !bin_flach_kopieren(i->speicher, &a->b, &flach))
    {
        return;
    }
    n32 anzahl = (n32)bis_sf_anzahl(&a->reloks);
    SPF_x64_relok_t* reloks = (SPF_x64_relok_t*)i->speicher->Anfordern(
        i->speicher, (g64)(anzahl + 1) * (g64)sizeof(SPF_x64_relok_t));
    for (n32 n = 0; n < anzahl; ++n)
    {
        reloks[n] = bis_sf_wert(&a->reloks, (n64)n);
    }
    eingabe->zusätze[eingabe->zusatz_anzahl++] = (SPF_x64_zusatz_t){
        .name = name, .wird_geladen = geladen, .ausrichtung = ausrichtung,
        .bytes = flach.daten, .größe = (n32)flach.größe, .reloks = reloks, .relok_anzahl = anzahl,
    };
}

// `Posten::Bewertbar::Betrag` heißt hier `Posten.Bewertbar.Betrag`: lldb läse sonst einen Namensraum in einer Struktur
// und stürzte daran ab
static BIS_text_t
insp_routine_name(INSP_bau_t* i, const SPF_x64_insp_routine_t* r)
{
    if (r->ir == NULL)
    {
        return r->symbol;
    }
    // "pfad/datei.sss::Name" -> "Name"
    BIS_text_t name = insp_text_kopieren(i, r->ir->name);
    char* datei_ende = strstr(name.daten, ".sss::");
    if (datei_ende != NULL)
    {
        name.größe -= datei_ende + 6 - name.daten;
        name.daten = datei_ende + 6;
    }
    g64 größe = 0;
    for (g64 n = 0; n < name.größe; ++n)
    {
        w32 trenner = name.daten[n] == ':' && name.daten[n + 1] == ':';
        name.daten[größe++] = trenner ? '.' : name.daten[n];
        n += trenner ? 1 : 0;
    }
    name.daten[größe] = '\0';
    name.größe = größe;
    return name;
}

static BIS_text_t
insp_global_name(INSP_bau_t* i, const SPF_ir_global_t* g)
{
    SPF_ir_routine_t r = { .name = g->name };
    SPF_x64_insp_routine_t mantel = { .ir = &r };
    return insp_routine_name(i, &mantel);
}

static g32
insp_zeile_von(INSP_bau_t* i, SPF_ir_ort_t ort, g32* spalte)
{
    g32 zeile = 0;
    *spalte = 0;
    spf_ir_ort_auflösen(i->modul, ort, &zeile, spalte);
    return zeile;
}

// =========================================================================
// Windows: Abwicklungsdaten (.pdata, .xdata)
// =========================================================================

// UWOP_*: PUSH_NONVOL 0, ALLOC_SMALL 2, SET_FPREG 3, SAVE_NONVOL 4. Der Rahmen gilt so, als stünde RSP beim Setzen von
// RBP schon `lage` tiefer: Dann hängen alle Angaben nur an RBP, und RSP darf sich im Rumpf bewegen
static void
insp_win_abwicklung(INSP_bau_t* i, INSP_abschnitt_t* pdata, INSP_abschnitt_t* xdata)
{
    static const n8 nummer[16] = { 0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15 };
    for (n64 n = 0; n < bis_sf_anzahl(&i->insp->routinen); ++n)
    {
        const SPF_x64_insp_routine_t* r = bis_sf_element(&i->insp->routinen, n);
        g32 lage = 0;
        g32 gesichert = 0;
        for (n64 s = 0; s < bis_sf_anzahl(&r->sicherungen); ++s)
        {
            const SPF_x64_insp_sicherung_t* si = bis_sf_element(&r->sicherungen, s);
            if (si->unter_rbp <= 128)
            {
                lage = si->unter_rbp > lage ? si->unter_rbp : lage;
                gesichert += 1;
            }
        }
        lage = (lage + 15) & ~15;
        lage = lage > 0 ? lage : 16; // ALLOC_SMALL kann keine 0

        bin_ausrichten(&xdata->b, 4);
        n32 info = bin_pos(&xdata->b);
        g32 plätze = gesichert * 2 + 3;
        n32 rahmen = r->rahmen_ab - r->von;
        n32 prolog = rahmen;
        for (n64 s = 0; s < bis_sf_anzahl(&r->sicherungen); ++s)
        {
            n32 ab = bis_sf_element(&r->sicherungen, s)->ab - r->von;
            prolog = ab > prolog && ab < 256 ? ab : prolog;
        }
        bin_u8(&xdata->b, 1); // Version 1, keine Ausnahmebehandlung
        bin_u8(&xdata->b, (n8)prolog);
        bin_u8(&xdata->b, (n8)plätze);
        bin_u8(&xdata->b, (n8)(5 | ((lage / 16) << 4))); // RBP
        for (n64 s = bis_sf_anzahl(&r->sicherungen); s > 0; --s)
        {
            const SPF_x64_insp_sicherung_t* si = bis_sf_element(&r->sicherungen, s - 1);
            if (si->unter_rbp <= 128)
            {
                n32 ab = si->ab - r->von;
                bin_u8(&xdata->b, (n8)(ab < 256 ? ab : prolog));
                bin_u8(&xdata->b, (n8)(4 | (nummer[(g32)si->reg & 15] << 4)));
                bin_u16(&xdata->b, (n16)((lage - si->unter_rbp) / 8));
            }
        }
        bin_u8(&xdata->b, (n8)rahmen);
        bin_u8(&xdata->b, 3);
        bin_u8(&xdata->b, (n8)rahmen);
        bin_u8(&xdata->b, (n8)(2 | ((lage / 8 - 1) << 4)));
        bin_u8(&xdata->b, 1); // push rbp ist ein Byte lang
        bin_u8(&xdata->b, (n8)(5 << 4));
        bin_ausrichten(&xdata->b, 4);

        insp_relok(pdata, SPF_X64_RELOK_BILD32, bis_text(".text"), r->von);
        insp_relok(pdata, SPF_X64_RELOK_BILD32, bis_text(".text"), r->bis);
        insp_relok(pdata, SPF_X64_RELOK_BILD32, bis_text(".xdata"), info);
    }
}

// =========================================================================
// Windows: CodeView (.debug$S, .debug$T), der Verknüpfer macht daraus die PDB
// =========================================================================

#define CV_LEER    0x0003U
#define CV_VON     0x1000U // erste eigene Typnummer
#define CV_RBP     334U

typedef struct INSP_cv_t
{
    INSP_bau_t* i;
    INSP_abschnitt_t typen;
    n32 nächster;
    n32* fertig;   // je INSP_typ_t die Typnummer, 0: noch keine
    n32* vorab;    // Struktur und Union: Vorwärtsverweis
    n32* referenz; // Referenz darauf, für Variablen
    n32* doppelt;  // gleich benannte Typen aus verschiedenen Modulen trennt ein eindeutiger Name; lldb zeigt ihn an
} INSP_cv_t;

static n32
cv_satz_beginnen(SPF_x64_binaer_t* b, n16 art)
{
    n32 stelle = bin_pos(b);
    bin_u16(b, 0);
    bin_u16(b, art);
    return stelle;
}

static void
cv_länge_eintragen(SPF_x64_binaer_t* b, n32 stelle)
{
    n32 länge = bin_pos(b) - stelle - 2;
    *bis_sf_element(&b->daten, (n64)stelle) = (n8)länge;
    *bis_sf_element(&b->daten, (n64)stelle + 1) = (n8)(länge >> 8);
}

static void
cv_füllen(SPF_x64_binaer_t* b)
{
    while ((bin_pos(b) % 4) != 0)
    {
        bin_u8(b, (n8)(0xF0U + (4 - bin_pos(b) % 4)));
    }
}

static n32
cv_typ_beenden(INSP_cv_t* c, n32 stelle)
{
    cv_füllen(&c->typen.b);
    cv_länge_eintragen(&c->typen.b, stelle);
    return c->nächster++;
}

static void
cv_zahl(SPF_x64_binaer_t* b, g64 wert)
{
    if (wert >= 0 && wert < 0x8000)
    {
        bin_u16(b, (n16)wert);
        return;
    }
    bin_u16(b, 0x8009); // LF_QUADWORD
    bin_u64(b, (n64)wert);
}

static void
cv_name_und_kennung(INSP_cv_t* c, g32 typ)
{
    insp_name(&c->typen.b, insp_t(c->i, typ)->name);
    if (c->doppelt[typ])
    {
        char kennung[32];
        snprintf(kennung, sizeof(kennung), ".?AUsss_%d@@", typ);
        insp_name(&c->typen.b, bis_text(kennung));
    }
}

static n32
cv_zeiger(INSP_cv_t* c, n32 ziel, w32 referenz)
{
    n32 s = cv_satz_beginnen(&c->typen.b, 0x1002);
    bin_u32(&c->typen.b, ziel);
    bin_u32(&c->typen.b, 0x0CU | (referenz ? 1U << 5 : 0U) | (8U << 13)); // 64 Bit, 8 Byte
    return cv_typ_beenden(c, s);
}

static n32
cv_grundtyp(const INSP_typ_t* t)
{
    switch (t->art)
    {
        case INSP_BOOL:    return 0x30;
        case INSP_ZEICHEN: return 0x7C; // char8_t: Bytes in UTF-8
        case INSP_DEZIMAL: return t->größe == 4 ? 0x40 : 0x41;
        case INSP_GANZ:
            switch (t->größe)
            {
                case 1:  return t->vorzeichenlos ? 0x69 : 0x68;
                case 2:  return t->vorzeichenlos ? 0x73 : 0x72;
                case 4:  return t->vorzeichenlos ? 0x75 : 0x74;
                case 8:  return t->vorzeichenlos ? 0x77 : 0x76;
                default: return t->vorzeichenlos ? 0x24 : 0x14;
            }
        default: return 0;
    }
}

static n32 cv_typ(INSP_cv_t* c, g32 typ, w32 hinter_zeiger);

// Schreibt Struktur, Union oder Aufzählung samt Mitgliedern
static n32
cv_zusammengesetzt(INSP_cv_t* c, g32 typ, w32 vorab)
{
    SPF_x64_binaer_t* b = &c->typen.b;
    INSP_typ_t* t = insp_t(c->i, typ);
    n32 anzahl = 0;
    n32 liste = 0;
    if (!vorab)
    {
        n64 alle = bis_sf_anzahl(&t->mitglieder);
        n32* typen = (n32*)c->i->speicher->Anfordern(c->i->speicher, (g64)(alle + 1) * (g64)sizeof(n32));
        for (n64 m = 0; m < alle && t->art != INSP_AUFZÄHLUNG; ++m)
        {
            typen[m] = cv_typ(c, bis_sf_element(&t->mitglieder, m)->typ, false);
        }
        n64 innen = bis_sf_anzahl(&t->innere);
        n32* innere = (n32*)c->i->speicher->Anfordern(c->i->speicher, (g64)(innen + 1) * (g64)sizeof(n32));
        for (n64 m = 0; m < innen; ++m)
        {
            innere[m] = cv_typ(c, bis_sf_element(&t->innere, m)->typ, true);
        }
        n32 s = cv_satz_beginnen(b, 0x1203);
        for (n64 m = 0; m < alle && bin_pos(b) - s < 60000; ++m) // mehr fasst ein Satz nicht
        {
            const INSP_mitglied_t* mitglied = bis_sf_element(&t->mitglieder, m);
            bin_u16(b, t->art == INSP_AUFZÄHLUNG ? 0x1502 : 0x150D);
            bin_u16(b, 3); // öffentlich
            if (t->art != INSP_AUFZÄHLUNG)
            {
                bin_u32(b, typen[m]);
            }
            cv_zahl(b, mitglied->versatz);
            insp_name(b, mitglied->name);
            cv_füllen(b);
            anzahl += 1;
        }
        for (n64 m = 0; m < innen && bin_pos(b) - s < 60000; ++m)
        {
            bin_u16(b, 0x1510); // LF_NESTTYPE; ohne ihn stürzt lldb beim Suchen des äußeren Typs ab
            bin_u16(b, 0);
            bin_u32(b, innere[m]);
            insp_name(b, bis_sf_element(&t->innere, m)->name);
            cv_füllen(b);
            anzahl += 1;
        }
        liste = cv_typ_beenden(c, s);
    }

    n16 art = t->art == INSP_STRUKTUR ? 0x1505 : t->art == INSP_UNION ? 0x1506 : 0x1507;
    n32 s = cv_satz_beginnen(b, art);
    bin_u16(b, (n16)anzahl);
    bin_u16(b, (n16)((c->doppelt[typ] ? 0x200U : 0U) | (vorab ? 0x80U : 0U))); // eindeutiger Name, Vorwärtsverweis
    if (t->art == INSP_AUFZÄHLUNG)
    {
        INSP_typ_t zahl = { .art = INSP_GANZ, .größe = t->größe };
        bin_u32(b, cv_grundtyp(&zahl));
        bin_u32(b, liste);
    }
    else
    {
        bin_u32(b, liste);
        if (t->art == INSP_STRUKTUR)
        {
            bin_u32(b, 0);
            bin_u32(b, 0);
        }
        cv_zahl(b, vorab ? 0 : t->größe);
    }
    cv_name_und_kennung(c, typ);
    return cv_typ_beenden(c, s);
}

static n32
cv_typ(INSP_cv_t* c, g32 typ, w32 hinter_zeiger)
{
    if (typ < 0)
    {
        return CV_LEER;
    }
    INSP_typ_t* t = insp_t(c->i, typ);
    if (c->fertig[typ] != 0)
    {
        return c->fertig[typ];
    }
    n32 erg = CV_LEER;
    switch (t->art)
    {
        case INSP_LEER:
            return CV_LEER;
        case INSP_STRUKTUR:
        case INSP_UNION:
            if (hinter_zeiger)
            {
                if (c->vorab[typ] == 0)
                {
                    c->vorab[typ] = cv_zusammengesetzt(c, typ, true);
                }
                return c->vorab[typ];
            }
            erg = cv_zusammengesetzt(c, typ, false);
            break;
        case INSP_AUFZÄHLUNG:
            erg = cv_zusammengesetzt(c, typ, false);
            break;
        case INSP_ZEIGER:
            erg = cv_zeiger(c, cv_typ(c, t->ziel, true), false);
            break;
        case INSP_FELD:
        {
            n32 element = cv_typ(c, t->ziel, hinter_zeiger);
            n32 s = cv_satz_beginnen(&c->typen.b, 0x1503);
            bin_u32(&c->typen.b, element);
            bin_u32(&c->typen.b, 0x23);
            cv_zahl(&c->typen.b, t->größe);
            insp_name(&c->typen.b, bis_text(""));
            erg = cv_typ_beenden(c, s);
            if (hinter_zeiger)
            {
                return erg; // mit Vorwärtsverweis; wer den Wert selbst braucht, bekommt einen eigenen Satz
            }
        } break;
        case INSP_ROUTINE:
        {
            n32 s = cv_satz_beginnen(&c->typen.b, 0x1201);
            bin_u32(&c->typen.b, 0);
            n32 argumente = cv_typ_beenden(c, s);
            s = cv_satz_beginnen(&c->typen.b, 0x1008);
            bin_u32(&c->typen.b, CV_LEER);
            bin_u32(&c->typen.b, 0);
            bin_u32(&c->typen.b, argumente);
            erg = cv_typ_beenden(c, s);
        } break;
        default:
            erg = cv_grundtyp(t);
            break;
    }
    c->fertig[typ] = erg;
    return erg;
}

static n32
cv_routine_typ(INSP_cv_t* c, const SPF_x64_insp_routine_t* r)
{
    n32 anzahl = 0;
    n32 typen[64];
    for (n64 v = 0; v < bis_sf_anzahl(&r->variablen) && anzahl < 64; ++v)
    {
        const SPF_ir_variable_t* ir = bis_sf_element(&r->variablen, v)->ir;
        if (ir->ist_parameter)
        {
            typen[anzahl++] = cv_typ(c, insp_typ(c->i, ir->datentyp), true);
        }
    }
    n32 s = cv_satz_beginnen(&c->typen.b, 0x1201);
    bin_u32(&c->typen.b, anzahl);
    for (n32 n = 0; n < anzahl; ++n)
    {
        bin_u32(&c->typen.b, typen[n]);
    }
    n32 argumente = cv_typ_beenden(c, s);
    s = cv_satz_beginnen(&c->typen.b, 0x1008);
    bin_u32(&c->typen.b, CV_LEER);
    bin_u16(&c->typen.b, 0);
    bin_u16(&c->typen.b, (n16)anzahl);
    bin_u32(&c->typen.b, argumente);
    return cv_typ_beenden(c, s);
}

static void
cv_symbol_beenden(SPF_x64_binaer_t* b, n32 stelle)
{
    bin_ausrichten(b, 4);
    cv_länge_eintragen(b, stelle);
}

static n32
cv_teil_beginnen(SPF_x64_binaer_t* b, n32 art)
{
    bin_ausrichten(b, 4);
    bin_u32(b, art);
    bin_u32(b, 0);
    return bin_pos(b);
}

static void
cv_teil_beenden(SPF_x64_binaer_t* b, n32 anfang)
{
    bin_patchen_u32(b, anfang - 4, bin_pos(b) - anfang);
    bin_ausrichten(b, 4);
}

static void
cv_code_adresse(INSP_abschnitt_t* a, const SPF_x64_insp_routine_t* r, n32 versatz)
{
    insp_relok(a, SPF_X64_RELOK_ABSCHNITT32, r->symbol, versatz - r->von);
    insp_relok(a, SPF_X64_RELOK_ABSCHNITT16, r->symbol, 0);
}

static void
cv_variable(INSP_cv_t* c, SPF_x64_binaer_t* b, const SPF_x64_insp_variable_t* v)
{
    // Im Rahmen steht die Adresse des Platzes: für die Werkzeuge eine Referenz
    g32 typ = insp_typ(c->i, v->ir->datentyp);
    if (c->referenz[typ] == 0)
    {
        c->referenz[typ] = cv_zeiger(c, cv_typ(c, typ, true), true);
    }
    n32 s = cv_satz_beginnen(b, 0x1111); // S_REGREL32
    bin_u32(b, (n32)-v->unter_rbp);
    bin_u32(b, c->referenz[typ]);
    bin_u16(b, CV_RBP);
    insp_name(b, v->ir->name);
    cv_symbol_beenden(b, s);
}

static w32
insp_umschließt(const SPF_x64_insp_variable_t* außen, const SPF_x64_insp_variable_t* innen)
{
    return außen->von <= innen->von && außen->bis >= innen->bis;
}

static void
cv_routine(INSP_cv_t* c, INSP_abschnitt_t* a, const SPF_x64_insp_routine_t* r)
{
    SPF_x64_binaer_t* b = &a->b;
    n32 teil = cv_teil_beginnen(b, 0xF1);
    n32 s = cv_satz_beginnen(b, 0x110F); // S_LPROC32
    bin_nullen(b, 12); // Eltern, Ende, Nächster: füllt der Verknüpfer
    bin_u32(b, r->bis - r->von);
    bin_u32(b, r->prolog_ende - r->von);
    bin_u32(b, r->rahmen_bis - r->von);
    bin_u32(b, cv_routine_typ(c, r));
    cv_code_adresse(a, r, r->von);
    bin_u8(b, 0);
    insp_name(b, insp_routine_name(c->i, r));
    cv_symbol_beenden(b, s);

    s = cv_satz_beginnen(b, 0x1012); // S_FRAMEPROC
    bin_u32(b, r->prolog_ende > r->rahmen_ab ? 8 : 0);
    bin_nullen(b, 4 * 5 + 2);
    bin_u32(b, (2U << 14) | (2U << 16)); // Variablen und Parameter hängen an RBP
    cv_symbol_beenden(b, s);

    // Bereiche ineinander: Jede Variable öffnet ihren Block, solange die vorigen sie umschließen
    n64 anzahl = bis_sf_anzahl(&r->variablen);
    const SPF_x64_insp_variable_t* offen[256];
    g32 tiefe = 0;
    for (n64 v = 0; v < anzahl; ++v)
    {
        const SPF_x64_insp_variable_t* var = bis_sf_element(&r->variablen, v);
        while (tiefe > 0 && !insp_umschließt(offen[tiefe - 1], var))
        {
            cv_symbol_beenden(b, cv_satz_beginnen(b, 0x0006)); // S_END
            tiefe -= 1;
        }
        w32 gleicher_block = tiefe > 0 && offen[tiefe - 1]->von == var->von && offen[tiefe - 1]->bis == var->bis;
        if (!var->ir->ist_parameter && !gleicher_block && tiefe < 256)
        {
            s = cv_satz_beginnen(b, 0x1103); // S_BLOCK32
            bin_nullen(b, 8);
            bin_u32(b, var->bis - var->von);
            cv_code_adresse(a, r, var->von);
            insp_name(b, bis_text(""));
            cv_symbol_beenden(b, s);
            offen[tiefe++] = var;
        }
        cv_variable(c, b, var);
    }
    for (; tiefe >= 0; --tiefe) // auch die Routine selbst
    {
        cv_symbol_beenden(b, cv_satz_beginnen(b, 0x0006));
    }
    cv_teil_beenden(b, teil);

    n64 zeilen = bis_sf_anzahl(&r->zeilen);
    if (zeilen == 0)
    {
        return;
    }
    teil = cv_teil_beginnen(b, 0xF2);
    cv_code_adresse(a, r, r->von);
    bin_u16(b, 0); // ohne Spalten
    bin_u32(b, r->bis - r->von);
    for (n64 z = 0; z < zeilen;)
    {
        g32 quelle = bis_sf_element(&r->zeilen, z)->ort.quelle;
        n32 kopf = bin_pos(b);
        bin_u32(b, (n32)(quelle - 1) * 8); // Eintrag in den Prüfsummen, je 8 Bytes
        bin_nullen(b, 8);
        n32 einträge = 0;
        g32 vorige = -1;
        for (; z < zeilen && bis_sf_element(&r->zeilen, z)->ort.quelle == quelle; ++z)
        {
            const SPF_x64_insp_zeile_t* e = bis_sf_element(&r->zeilen, z);
            g32 spalte = 0;
            g32 zeile = insp_zeile_von(c->i, e->ort, &spalte);
            if (zeile <= 0 || zeile == vorige)
            {
                continue;
            }
            vorige = zeile;
            bin_u32(b, e->versatz - r->von);
            bin_u32(b, ((n32)zeile & 0xFFFFFFU) | 0x80000000U); // Anweisung
            einträge += 1;
        }
        bin_patchen_u32(b, kopf + 4, einträge);
        bin_patchen_u32(b, kopf + 8, 12 + einträge * 8);
    }
    cv_teil_beenden(b, teil);
}

static void
insp_codeview(INSP_bau_t* i, INSP_abschnitt_t* symbole, INSP_abschnitt_t* typen)
{
    // Alle Typen vorab einsammeln, damit die Tabellen je Typ ihre Größe kennen
    for (n64 n = 0; n < bis_sf_anzahl(&i->insp->routinen); ++n)
    {
        const SPF_x64_insp_routine_t* r = bis_sf_element(&i->insp->routinen, n);
        for (n64 v = 0; v < bis_sf_anzahl(&r->variablen); ++v)
        {
            (void)insp_typ(i, bis_sf_element(&r->variablen, v)->ir->datentyp);
        }
    }
    for (n64 n = 0; n < bis_sf_anzahl(&i->modul->globale); ++n)
    {
        (void)insp_typ(i, bis_sf_element(&i->modul->globale, n)->datentyp);
    }
    INSP_cv_t c = { .i = i, .nächster = CV_VON };
    insp_abschnitt_init(i, &c.typen);
    bin_u32(&c.typen.b, 4);
    g64 größe = (g64)(bis_sf_anzahl(&i->typen) + 1) * (g64)sizeof(n32);
    n32** felder[] = { &c.fertig, &c.vorab, &c.referenz, &c.doppelt };
    for (n64 n = 0; n < 4; ++n)
    {
        *felder[n] = (n32*)i->speicher->Anfordern(i->speicher, größe);
        memset(*felder[n], 0, (size_t)größe);
    }
    BIS_tabelle_t* namen = bis_tabelle_erstellen(i->speicher);
    bis_tabelle_init(i->speicher, namen, 256);
    for (n64 n = 0; n < bis_sf_anzahl(&i->typen); ++n)
    {
        INSP_typ_t* t = insp_t(i, (g32)n);
        if (t->art != INSP_STRUKTUR && t->art != INSP_UNION && t->art != INSP_AUFZÄHLUNG)
        {
            continue;
        }
        void* erster = bis_tabelle_suchen(namen, t->name);
        if (erster != NULL)
        {
            c.doppelt[(uintptr_t)erster - 1] = 1;
            c.doppelt[n] = 1;
        }
        else
        {
            bis_tabelle_setzen(i->speicher, namen, t->name, (void*)(uintptr_t)(n + 1));
        }
    }

    SPF_x64_binaer_t* b = &symbole->b;
    bin_u32(b, 4);
    n32 teil = cv_teil_beginnen(b, 0xF1);
    n32 s = cv_satz_beginnen(b, 0x1101); // S_OBJNAME
    bin_u32(b, 0);
    insp_name(b, bis_text("sss.obj"));
    cv_symbol_beenden(b, s);
    s = cv_satz_beginnen(b, 0x113C); // S_COMPILE3
    bin_u32(b, 1);      // wie C++: Referenzen und Wahrheitswerte
    bin_u16(b, 0x00D0); // x64
    for (g32 n = 0; n < 8; ++n)
    {
        bin_u16(b, n % 4 == 0 ? 1 : 0);
    }
    insp_name(b, bis_text("SSS " SPF_VERSION));
    cv_symbol_beenden(b, s);
    cv_teil_beenden(b, teil);

    for (n64 n = 0; n < bis_sf_anzahl(&i->insp->routinen); ++n)
    {
        cv_routine(&c, symbole, bis_sf_element(&i->insp->routinen, n));
    }

    teil = cv_teil_beginnen(b, 0xF1);
    for (n64 n = 0; n < bis_sf_anzahl(&i->modul->globale); ++n)
    {
        const SPF_ir_global_t* g = bis_sf_element(&i->modul->globale, n);
        if (g->datentyp != NULL)
        {
            n32 typ = cv_typ(&c, insp_typ(i, g->datentyp), false);
            s = cv_satz_beginnen(b, 0x110C); // S_LDATA32
            bin_u32(b, typ);
            insp_relok(symbole, SPF_X64_RELOK_ABSCHNITT32, bis_text(".bss"), i->global_versätze[n]);
            insp_relok(symbole, SPF_X64_RELOK_ABSCHNITT16, bis_text(".bss"), 0);
            insp_name(b, insp_global_name(i, g));
            cv_symbol_beenden(b, s);
        }
    }
    // Vorwärtsverweise auflösen: Jeder benutzte Typ braucht auch seinen vollen Satz
    for (n64 n = 0; n < bis_sf_anzahl(&i->typen); ++n)
    {
        INSP_art_e art = insp_t(i, (g32)n)->art;
        if (art == INSP_STRUKTUR || art == INSP_UNION || art == INSP_AUFZÄHLUNG)
        {
            n32 typ = cv_typ(&c, (g32)n, false);
            s = cv_satz_beginnen(b, 0x1108); // S_UDT
            bin_u32(b, typ);
            insp_name(b, insp_t(i, (g32)n)->name);
            cv_symbol_beenden(b, s);
        }
    }
    cv_teil_beenden(b, teil);

    // Dateien: erst die Prüfsummen (ohne Summe), dann die Namen
    n64 quellen = bis_sf_anzahl(&i->modul->quellen);
    n32 name_versatz = 1;
    teil = cv_teil_beginnen(b, 0xF4);
    for (n64 n = 0; n < quellen; ++n)
    {
        bin_u32(b, name_versatz);
        bin_u32(b, 0);
        name_versatz += (n32)i->pfade[n].größe + 1;
    }
    cv_teil_beenden(b, teil);
    teil = cv_teil_beginnen(b, 0xF3);
    bin_u8(b, 0);
    for (n64 n = 0; n < quellen; ++n)
    {
        bin_bytes(b, i->pfade[n].daten, (n32)i->pfade[n].größe);
        bin_u8(b, 0);
    }
    cv_teil_beenden(b, teil);
    *typen = c.typen;
}

// Für die Attribute und Texte der natvis
static void
insp_xml(BIS_json_schreiber_t* z, BIS_text_t text)
{
    for (g64 n = 0; n < text.größe; ++n)
    {
        switch (text.daten[n])
        {
            case '<': bis_json_schreiber_cstr(z, "&lt;"); break;
            case '>': bis_json_schreiber_cstr(z, "&gt;"); break;
            case '&': bis_json_schreiber_cstr(z, "&amp;"); break;
            case '"': bis_json_schreiber_cstr(z, "&quot;"); break;
            default:  bis_json_schreiber_zeichen(z, text.daten[n]); break;
        }
    }
}

// Ein Fall: `/Hoch {…}` mit den Feldern darunter; ein einzelner Wert bekommt den Namen des Falls
static void
insp_natvis_fall(
    INSP_bau_t* i, BIS_json_schreiber_t* kopf, BIS_json_schreiber_t* rumpf, const char* bedingung, BIS_text_t fall,
    const char* davor, g32 inhalt)
{
    char anfang[96];
    snprintf(anfang, sizeof(anfang), "<DisplayString Condition=\"%s\">/", bedingung);
    bis_json_schreiber_cstr(kopf, anfang);
    bis_json_schreiber_roh(kopf, fall.daten, fall.größe);
    if (inhalt >= 0)
    {
        // Felder und Tupel heißen `Typ::Fall` und stehen offen da
        BIS_text_t name = insp_t(i, inhalt)->name;
        w32 offen = insp_t(i, inhalt)->art == INSP_STRUKTUR && name.größe > fall.größe + 2 &&
            memcmp(name.daten + name.größe - fall.größe, fall.daten, (size_t)fall.größe) == 0 &&
            memcmp(name.daten + name.größe - fall.größe - 2, "::", 2) == 0;
        bis_json_schreiber_cstr(kopf, offen ? " {" : "({");
        bis_json_schreiber_cstr(kopf, davor);
        bis_json_schreiber_roh(kopf, fall.daten, fall.größe);
        bis_json_schreiber_cstr(kopf, offen ? "}" : "})");

        snprintf(anfang, sizeof(anfang), offen ? "<ExpandedItem Condition=\"%s\">" : "<Item Condition=\"%s\" Name=\"",
            bedingung);
        bis_json_schreiber_cstr(rumpf, anfang);
        if (!offen)
        {
            bis_json_schreiber_roh(rumpf, fall.daten, fall.größe);
            bis_json_schreiber_cstr(rumpf, "\">");
        }
        bis_json_schreiber_cstr(rumpf, davor);
        bis_json_schreiber_roh(rumpf, fall.daten, fall.größe);
        bis_json_schreiber_cstr(rumpf, offen ? "</ExpandedItem>" : "</Item>");
    }
    bis_json_schreiber_cstr(kopf, "</DisplayString>");
}

// Grundtypen und je Variante ein Eintrag, der nur den geltenden Fall zeigt
static BIS_text_t
insp_natvis(INSP_bau_t* i)
{
    BIS_json_schreiber_t z;
    BIS_json_schreiber_t rumpf;
    bis_json_schreiber_init(&z, bis_bs());
    bis_json_schreiber_init(&rumpf, bis_bs());
    bis_json_schreiber_cstr(&z, SPF_X64_INSPEKTION_NATVIS);
    for (n64 n = 0; n < bis_sf_anzahl(&i->typen); ++n)
    {
        INSP_typ_t* t = insp_t(i, (g32)n);
        // `Option<(G32)->G32>` ist in C++ kein Typname; Visual Studio zeigt dort den Aufbau
        w32 routine = memchr(t->name.daten, '(', (size_t)t->name.größe) != NULL;
        if (!t->ist_variante || bis_sf_anzahl(&t->mitglieder) < 2 || routine)
        {
            continue;
        }
        bis_json_schreiber_leeren(&rumpf);
        bis_json_schreiber_cstr(&z, "<Type Name=\"");
        insp_xml(&z, t->name);
        bis_json_schreiber_cstr(&z, "\">");
        const INSP_mitglied_t* zweites = bis_sf_element(&t->mitglieder, 1);
        INSP_typ_t* fälle = insp_t(i, bis_sf_element(&t->mitglieder, 0)->typ);
        for (n64 f = 0; f < bis_sf_anzahl(&fälle->mitglieder); ++f)
        {
            const INSP_mitglied_t* fall = bis_sf_element(&fälle->mitglieder, f);
            g32 inhalt = -1;
            INSP_typ_t* inhalte = insp_t(i, zweites->typ);
            for (n64 m = 0; t->art == INSP_STRUKTUR && m < bis_sf_anzahl(&inhalte->mitglieder); ++m)
            {
                const INSP_mitglied_t* mitglied = bis_sf_element(&inhalte->mitglieder, m);
                inhalt = bis_text_ist_gleich(mitglied->name, fall->name) ? mitglied->typ : inhalt;
            }
            char bedingung[48];
            snprintf(bedingung, sizeof(bedingung), "(long long)art == %lld", (long long)fall->versatz);
            insp_natvis_fall(i, &z, &rumpf, bedingung, fall->name, "inhalt.", inhalt);
        }
        if (t->art == INSP_UNION)
        {
            insp_natvis_fall(i, &z, &rumpf, "(long long)art != 0", zweites->name, "", zweites->typ);
        }
        bis_json_schreiber_cstr(&z, "<Expand>");
        BIS_text_t zeilen = bis_json_schreiber_text(&rumpf);
        bis_json_schreiber_roh(&z, zeilen.daten, zeilen.größe);
        bis_json_schreiber_cstr(&z, "</Expand></Type>\n");
    }
    bis_json_schreiber_cstr(&z, "</AutoVisualizer>\n");
    BIS_text_t erg = insp_text_kopieren(i, bis_json_schreiber_text(&z));
    bis_json_schreiber_zerstören(&rumpf);
    bis_json_schreiber_zerstören(&z);
    return erg;
}

// =========================================================================
// Linux: Abwicklungsdaten (.eh_frame)
// =========================================================================

static void
dw_uleb(SPF_x64_binaer_t* b, n64 wert)
{
    do
    {
        n8 teil = (n8)(wert & 0x7F);
        wert >>= 7;
        bin_u8(b, (n8)(teil | (wert != 0 ? 0x80 : 0)));
    } while (wert != 0);
}

static void
dw_sleb(SPF_x64_binaer_t* b, g64 wert)
{
    for (;;)
    {
        n8 teil = (n8)(wert & 0x7F);
        wert >>= 7;
        w32 fertig = (wert == 0 && (teil & 0x40) == 0) || (wert == -1 && (teil & 0x40) != 0);
        bin_u8(b, (n8)(teil | (fertig ? 0 : 0x80)));
        if (fertig)
        {
            return;
        }
    }
}

static void
dw_bis_stelle(SPF_x64_binaer_t* b, n32* stelle, n32 ziel)
{
    if (ziel > *stelle)
    {
        bin_u8(b, 0x04); // DW_CFA_advance_loc4
        bin_u32(b, ziel - *stelle);
        *stelle = ziel;
    }
}

static void
dw_satz_beenden(SPF_x64_binaer_t* b, n32 anfang)
{
    while (((bin_pos(b) - anfang) % 8) != 0)
    {
        bin_u8(b, 0); // DW_CFA_nop
    }
    bin_patchen_u32(b, anfang, bin_pos(b) - anfang - 4);
}

static void
insp_eh_frame(INSP_bau_t* i, INSP_abschnitt_t* a)
{
    // Registernummern in DWARF: RAX, RCX, RDX, RBX, RSP, RBP, RSI, RDI, R8..R15
    static const n8 nummer[16] = { 0, 2, 1, 3, 7, 6, 4, 5, 8, 9, 10, 11, 12, 13, 14, 15 };
    SPF_x64_binaer_t* b = &a->b;
    bin_u32(b, 0);
    bin_u32(b, 0); // CIE
    bin_u8(b, 1);
    bin_bytes(b, "zR", 3);
    dw_uleb(b, 1);
    dw_sleb(b, -8);
    bin_u8(b, 16); // Rücksprungadresse
    dw_uleb(b, 1);
    bin_u8(b, 0x1B); // Zeiger: Abstand, 4 Bytes mit Vorzeichen
    bin_u8(b, 0x0C); dw_uleb(b, 7); dw_uleb(b, 8); // CFA = RSP + 8
    bin_u8(b, 0x80 | 16); dw_uleb(b, 1);
    dw_satz_beenden(b, 0);

    for (n64 n = 0; n < bis_sf_anzahl(&i->insp->routinen); ++n)
    {
        const SPF_x64_insp_routine_t* r = bis_sf_element(&i->insp->routinen, n);
        n32 anfang = bin_pos(b);
        bin_u32(b, 0);
        bin_u32(b, anfang + 4); // Abstand zur CIE am Anfang
        insp_relok(a, SPF_X64_RELOK_PC32, bis_text(".text"), r->von);
        bin_u32(b, r->bis - r->von);
        dw_uleb(b, 0);

        n32 stelle = r->von;
        dw_bis_stelle(b, &stelle, r->von + 1); // push rbp
        bin_u8(b, 0x0E); dw_uleb(b, 16);
        bin_u8(b, 0x80 | 6); dw_uleb(b, 2);
        dw_bis_stelle(b, &stelle, r->rahmen_ab);
        bin_u8(b, 0x0D); dw_uleb(b, 6); // ab hier zählt RBP
        for (n64 s = 0; s < bis_sf_anzahl(&r->sicherungen); ++s)
        {
            const SPF_x64_insp_sicherung_t* si = bis_sf_element(&r->sicherungen, s);
            dw_bis_stelle(b, &stelle, si->ab);
            bin_u8(b, (n8)(0x80 | nummer[(g32)si->reg & 15]));
            dw_uleb(b, (n64)(si->unter_rbp + 16) / 8);
        }
        bin_u8(b, 0x0A); // merken
        dw_bis_stelle(b, &stelle, r->rahmen_bis);
        bin_u8(b, 0x0C); dw_uleb(b, 7); dw_uleb(b, 8);
        if (r->ret_ende < r->bis)
        {
            dw_bis_stelle(b, &stelle, r->ret_ende);
            bin_u8(b, 0x0B); // hinter dem `ret` liegen die Rechenfallen, wieder mit Rahmen
        }
        dw_satz_beenden(b, anfang);
    }
}

// =========================================================================
// Linux: DWARF 4 (.debug_info, .debug_abbrev, .debug_line)
// =========================================================================

enum
{
    DW_EINHEIT = 1, DW_GRUND, DW_ZEIGER, DW_ZEIGER_LEER, DW_STRUKTUR, DW_MITGLIED, DW_FELD, DW_BEREICH, DW_UNION,
    DW_AUFZÄHLUNG, DW_WERT, DW_ROUTINE_TYP, DW_ROUTINE, DW_ROUTINE_OHNE_ORT, DW_PARAMETER, DW_VARIABLE, DW_BLOCK,
    DW_UNBEKANNT,
};

static void
insp_dwarf_abbrev(SPF_x64_binaer_t* b)
{
    // Kürzel, DW_TAG, Kinder, Paare aus DW_AT und DW_FORM, 0
    static const n8 tabelle[] = {
        DW_EINHEIT, 0x11, 1, 0x25, 0x08, 0x13, 0x0B, 0x03, 0x08, 0x10, 0x17, 0x11, 0x01, 0x12, 0x07, 0, 0,
        DW_GRUND, 0x24, 0, 0x03, 0x08, 0x0B, 0x0B, 0x3E, 0x0B, 0, 0,
        DW_ZEIGER, 0x0F, 0, 0x0B, 0x0B, 0x49, 0x13, 0, 0,
        DW_ZEIGER_LEER, 0x0F, 0, 0x0B, 0x0B, 0, 0,
        DW_STRUKTUR, 0x13, 1, 0x03, 0x08, 0x0B, 0x0F, 0, 0,
        DW_MITGLIED, 0x0D, 0, 0x03, 0x08, 0x49, 0x13, 0x38, 0x0F, 0, 0,
        DW_FELD, 0x01, 1, 0x49, 0x13, 0, 0,
        DW_BEREICH, 0x21, 0, 0x37, 0x0F, 0, 0,
        DW_UNION, 0x17, 1, 0x03, 0x08, 0x0B, 0x0F, 0, 0,
        DW_AUFZÄHLUNG, 0x04, 1, 0x03, 0x08, 0x0B, 0x0F, 0, 0,
        DW_WERT, 0x28, 0, 0x03, 0x08, 0x1C, 0x0D, 0, 0,
        DW_ROUTINE_TYP, 0x15, 0, 0, 0,
        DW_ROUTINE, 0x2E, 1, 0x03, 0x08, 0x11, 0x01, 0x12, 0x06, 0x40, 0x18, 0x3A, 0x0F, 0x3B, 0x0F, 0, 0,
        DW_ROUTINE_OHNE_ORT, 0x2E, 1, 0x03, 0x08, 0x11, 0x01, 0x12, 0x06, 0x40, 0x18, 0, 0,
        DW_PARAMETER, 0x05, 0, 0x03, 0x08, 0x49, 0x13, 0x02, 0x18, 0, 0,
        DW_VARIABLE, 0x34, 0, 0x03, 0x08, 0x49, 0x13, 0x02, 0x18, 0, 0,
        DW_BLOCK, 0x0B, 1, 0x11, 0x01, 0x12, 0x06, 0, 0,
        DW_UNBEKANNT, 0x13, 0, 0x03, 0x08, 0x3C, 0x19, 0, 0,
        0,
    };
    bin_bytes(b, tabelle, (n32)sizeof(tabelle));
}

typedef struct INSP_dw_t
{
    INSP_bau_t* i;
    INSP_abschnitt_t* info;
    n32* stellen; // je Typ sein Versatz in .debug_info
    BIS_SegmentFeld(n64) offen; // Stelle des Verweises << 32 | Typ
} INSP_dw_t;

static void
dw_typ_verweis(INSP_dw_t* d, g32 typ)
{
    n64 eintrag = ((n64)bin_pos(&d->info->b) << 32) | (n64)(n32)(typ < 0 ? d->i->leer : typ);
    bis_sf_hinzufügen(d->i->speicher, &d->offen, eintrag);
    bin_u32(&d->info->b, 0);
}

static void
dw_typ(INSP_dw_t* d, g32 typ)
{
    SPF_x64_binaer_t* b = &d->info->b;
    INSP_typ_t* t = insp_t(d->i, typ);
    d->stellen[typ] = bin_pos(b);
    switch (t->art)
    {
        case INSP_GANZ:
        case INSP_DEZIMAL:
        case INSP_BOOL:
        case INSP_ZEICHEN:
            dw_uleb(b, DW_GRUND);
            insp_name(b, t->name);
            bin_u8(b, (n8)t->größe);
            bin_u8(b, t->art == INSP_BOOL ? 0x02 : t->art == INSP_DEZIMAL ? 0x04
                : t->art == INSP_ZEICHEN ? 0x08 : t->vorzeichenlos ? 0x07 : 0x05);
            break;
        case INSP_ZEIGER:
        {
            w32 leer = t->ziel < 0 || t->ziel == d->i->leer;
            dw_uleb(b, leer ? DW_ZEIGER_LEER : DW_ZEIGER);
            bin_u8(b, 8);
            if (!leer)
            {
                dw_typ_verweis(d, t->ziel);
            }
        } break;
        case INSP_FELD:
            dw_uleb(b, DW_FELD);
            dw_typ_verweis(d, t->ziel);
            dw_uleb(b, DW_BEREICH);
            dw_uleb(b, (n64)t->anzahl);
            bin_u8(b, 0);
            break;
        case INSP_STRUKTUR:
        case INSP_UNION:
        case INSP_AUFZÄHLUNG:
            dw_uleb(b, t->art == INSP_STRUKTUR ? DW_STRUKTUR : t->art == INSP_UNION ? DW_UNION : DW_AUFZÄHLUNG);
            insp_name(b, t->name);
            dw_uleb(b, (n64)t->größe);
            for (n64 m = 0; m < bis_sf_anzahl(&t->mitglieder); ++m)
            {
                const INSP_mitglied_t* mitglied = bis_sf_element(&t->mitglieder, m);
                dw_uleb(b, t->art == INSP_AUFZÄHLUNG ? DW_WERT : DW_MITGLIED);
                insp_name(b, mitglied->name);
                if (t->art == INSP_AUFZÄHLUNG)
                {
                    dw_sleb(b, mitglied->versatz);
                    continue;
                }
                dw_typ_verweis(d, mitglied->typ);
                dw_uleb(b, (n64)mitglied->versatz);
            }
            bin_u8(b, 0);
            break;
        case INSP_ROUTINE:
            dw_uleb(b, DW_ROUTINE_TYP);
            break;
        case INSP_LEER:
            dw_uleb(b, DW_UNBEKANNT);
            insp_name(b, t->name);
            break;
    }
}

static void
dw_variable(INSP_dw_t* d, const SPF_x64_insp_variable_t* v)
{
    SPF_x64_binaer_t* b = &d->info->b;
    dw_uleb(b, v->ir->ist_parameter ? DW_PARAMETER : DW_VARIABLE);
    insp_name(b, v->ir->name);
    dw_typ_verweis(d, insp_typ(d->i, v->ir->datentyp));
    SPF_x64_binaer_t ort;
    bin_init(d->i->speicher, &ort);
    bin_u8(&ort, 0x91); // DW_OP_fbreg
    dw_sleb(&ort, -v->unter_rbp);
    bin_u8(&ort, 0x06); // DW_OP_deref
    dw_uleb(b, bin_pos(&ort));
    for (n32 n = 0; n < bin_pos(&ort); ++n)
    {
        bin_u8(b, bis_sf_wert(&ort.daten, (n64)n));
    }
}

static void
dw_routine(INSP_dw_t* d, const SPF_x64_insp_routine_t* r)
{
    SPF_x64_binaer_t* b = &d->info->b;
    g32 spalte = 0;
    g32 zeile = r->ir != NULL ? insp_zeile_von(d->i, r->ir->ort, &spalte) : 0;
    dw_uleb(b, zeile > 0 ? DW_ROUTINE : DW_ROUTINE_OHNE_ORT);
    insp_name(b, insp_routine_name(d->i, r));
    insp_relok(d->info, SPF_X64_RELOK_ADDR64, bis_text(".text"), r->von);
    bin_u32(b, r->bis - r->von);
    dw_uleb(b, 1);
    bin_u8(b, 0x56); // DW_OP_reg6: RBP
    if (zeile > 0)
    {
        dw_uleb(b, (n64)r->ir->ort.quelle);
        dw_uleb(b, (n64)zeile);
    }

    const SPF_x64_insp_variable_t* offen[256];
    g32 tiefe = 0;
    for (n64 v = 0; v < bis_sf_anzahl(&r->variablen); ++v)
    {
        const SPF_x64_insp_variable_t* var = bis_sf_element(&r->variablen, v);
        while (tiefe > 0 && !insp_umschließt(offen[tiefe - 1], var))
        {
            bin_u8(b, 0);
            tiefe -= 1;
        }
        w32 gleicher_block = tiefe > 0 && offen[tiefe - 1]->von == var->von && offen[tiefe - 1]->bis == var->bis;
        if (!var->ir->ist_parameter && !gleicher_block && tiefe < 256)
        {
            dw_uleb(b, DW_BLOCK);
            insp_relok(d->info, SPF_X64_RELOK_ADDR64, bis_text(".text"), var->von);
            bin_u32(b, var->bis - var->von);
            offen[tiefe++] = var;
        }
        dw_variable(d, var);
    }
    for (; tiefe >= 0; --tiefe) // auch die Routine selbst
    {
        bin_u8(b, 0);
    }
}

static void
insp_dwarf_zeilen(INSP_bau_t* i, INSP_abschnitt_t* a)
{
    static const n8 längen[12] = { 0, 1, 1, 1, 1, 0, 0, 0, 1, 0, 0, 1 };
    SPF_x64_binaer_t* b = &a->b;
    bin_u32(b, 0);
    bin_u16(b, 4);
    bin_u32(b, 0);
    n32 kopf = bin_pos(b);
    bin_u8(b, 1);  // kleinste Befehlslänge
    bin_u8(b, 1);
    bin_u8(b, 1);  // jede Zeile ist eine Anweisung
    bin_u8(b, (n8)-5);
    bin_u8(b, 14);
    bin_u8(b, 13);
    bin_bytes(b, längen, 12);
    bin_u8(b, 0);  // keine Verzeichnisse, die Namen sind vollständig
    for (n64 n = 0; n < bis_sf_anzahl(&i->modul->quellen); ++n)
    {
        bin_bytes(b, i->pfade[n].daten, (n32)i->pfade[n].größe);
        bin_nullen(b, 4);
    }
    bin_u8(b, 0);
    bin_patchen_u32(b, 6, bin_pos(b) - kopf);

    for (n64 n = 0; n < bis_sf_anzahl(&i->insp->routinen); ++n)
    {
        const SPF_x64_insp_routine_t* r = bis_sf_element(&i->insp->routinen, n);
        n64 anzahl = bis_sf_anzahl(&r->zeilen);
        if (anzahl == 0)
        {
            continue;
        }
        bin_u8(b, 0); dw_uleb(b, 9); bin_u8(b, 2); // DW_LNE_set_address
        insp_relok(a, SPF_X64_RELOK_ADDR64, bis_text(".text"), r->von);
        n32 stelle = r->von;
        g32 zeile = 1;
        g32 quelle = 1;
        for (n64 z = 0; z < anzahl; ++z)
        {
            const SPF_x64_insp_zeile_t* e = bis_sf_element(&r->zeilen, z);
            g32 spalte = 0;
            g32 neue_zeile = insp_zeile_von(i, e->ort, &spalte);
            if (neue_zeile <= 0)
            {
                continue;
            }
            if (e->ort.quelle != quelle)
            {
                quelle = e->ort.quelle;
                bin_u8(b, 4); dw_uleb(b, (n64)quelle);
            }
            bin_u8(b, 2); dw_uleb(b, e->versatz - stelle);
            bin_u8(b, 3); dw_sleb(b, neue_zeile - zeile);
            bin_u8(b, 5); dw_uleb(b, (n64)spalte);
            if (z == 1)
            {
                bin_u8(b, 10); // DW_LNS_set_prologue_end
            }
            bin_u8(b, 1); // DW_LNS_copy
            stelle = e->versatz;
            zeile = neue_zeile;
        }
        bin_u8(b, 2); dw_uleb(b, r->bis - stelle);
        bin_u8(b, 0); dw_uleb(b, 1); bin_u8(b, 1); // DW_LNE_end_sequence
    }
    bin_patchen_u32(b, 0, bin_pos(b) - 4);
}

static void
insp_dwarf_info(INSP_bau_t* i, INSP_abschnitt_t* a)
{
    INSP_dw_t d = { .i = i, .info = a };
    bis_sf_init(&d.offen);
    SPF_x64_binaer_t* b = &a->b;
    bin_u32(b, 0);
    bin_u16(b, 4);
    insp_relok(a, SPF_X64_RELOK_ADDR32, bis_text(".debug_abbrev"), 0);
    bin_u8(b, 8);
    dw_uleb(b, DW_EINHEIT);
    insp_name(b, bis_text("SSS " SPF_VERSION));
    bin_u8(b, 0x04); // wie C++: Wahrheitswerte und Typnamen ohne `struct`
    insp_name(b, bis_sf_anzahl(&i->modul->quellen) > 0 ? i->pfade[0] : bis_text("sss"));
    insp_relok(a, SPF_X64_RELOK_ADDR32, bis_text(".debug_line"), 0);
    insp_relok(a, SPF_X64_RELOK_ADDR64, bis_text(".text"), 0);
    bin_u64(b, i->text_größe);

    for (n64 n = 0; n < bis_sf_anzahl(&i->insp->routinen); ++n)
    {
        dw_routine(&d, bis_sf_element(&i->insp->routinen, n));
    }
    for (n64 n = 0; n < bis_sf_anzahl(&i->modul->globale); ++n)
    {
        const SPF_ir_global_t* g = bis_sf_element(&i->modul->globale, n);
        if (g->datentyp != NULL)
        {
            dw_uleb(b, DW_VARIABLE);
            insp_name(b, insp_global_name(i, g));
            dw_typ_verweis(&d, insp_typ(i, g->datentyp));
            dw_uleb(b, 9);
            bin_u8(b, 0x03); // DW_OP_addr
            insp_relok(a, SPF_X64_RELOK_ADDR64, bis_text(".bss"), i->global_versätze[n]);
        }
    }
    // Jetzt stehen alle Typen fest
    n64 typen = bis_sf_anzahl(&i->typen);
    d.stellen = (n32*)i->speicher->Anfordern(i->speicher, (g64)(typen + 1) * (g64)sizeof(n32));
    for (n64 n = 0; n < typen; ++n)
    {
        dw_typ(&d, (g32)n);
    }
    for (n64 n = 0; n < bis_sf_anzahl(&d.offen); ++n)
    {
        n64 eintrag = bis_sf_wert(&d.offen, n);
        bin_patchen_u32(b, (n32)(eintrag >> 32), d.stellen[eintrag & 0xFFFFFFFFULL]);
    }
    bin_u8(b, 0);
    bin_patchen_u32(b, 0, bin_pos(b) - 4);
}

// =========================================================================

void
spf_x64_inspektion_abschnitte(
    BIS_speicher_t* speicher,
    SPF_ir_modul_t* modul,
    SPF_x64_ziel_e ziel,
    SPF_x64_inspektion_t* insp,
    const n32* global_versätze,
    n32 text_größe,
    SPF_x64_objekt_eingabe_t* eingabe)
{
    if (bis_sf_anzahl(&insp->routinen) == 0)
    {
        return;
    }
    INSP_bau_t i = { .speicher = speicher, .modul = modul, .insp = insp, .global_versätze = global_versätze,
        .text_größe = text_größe };
    w32 windows = ziel == SPF_X64_ZIEL_WIN64;
    INSP_abschnitt_t a;
    INSP_abschnitt_t zweiter;
    insp_abschnitt_init(&i, &a);
    insp_abschnitt_init(&i, &zweiter);
    if (windows)
    {
        insp_win_abwicklung(&i, &a, &zweiter);
        insp_zusatz(&i, eingabe, ".pdata", true, 4, &a);
        insp_zusatz(&i, eingabe, ".xdata", true, 4, &zweiter);
    }
    else
    {
        insp_eh_frame(&i, &a);
        insp_zusatz(&i, eingabe, ".eh_frame", true, 8, &a);
    }
    if (!insp->voll)
    {
        return;
    }

    bis_sf_init(&i.typen);
    i.typ_index = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, i.typ_index, 256);
    i.kurznamen = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, i.kurznamen, 256);
    i.abgeleitet = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, i.abgeleitet, 256);
    i.leer = insp_typ_anlegen(&i, INSP_LEER, bis_text("Unbekannt"), 0);
    i.zeichen = insp_typ_anlegen(&i, INSP_ZEICHEN, bis_text("char"), 1);
    i.n64 = insp_typ_anlegen(&i, INSP_GANZ, bis_text("N64"), 8);
    insp_t(&i, i.n64)->vorzeichenlos = true;
    n64 quellen = bis_sf_anzahl(&modul->quellen);
    i.pfade = (BIS_text_t*)speicher->Anfordern(speicher, (g64)(quellen + 1) * (g64)sizeof(BIS_text_t));
    for (n64 n = 0; n < quellen; ++n)
    {
        char voll[4096];
        BIS_text_t name = insp_text_kopieren(&i, bis_sf_element(&modul->quellen, n)->name);
        i.pfade[n] = bis_bs_vollständiger_pfad(name.daten, voll, (g64)sizeof(voll))
            ? insp_text_kopieren(&i, bis_text(voll)) : name;
    }

    insp_abschnitt_init(&i, &a);
    insp_abschnitt_init(&i, &zweiter);
    if (windows)
    {
        insp_codeview(&i, &a, &zweiter);
        insp_zusatz(&i, eingabe, ".debug$S", false, 1, &a);
        insp_zusatz(&i, eingabe, ".debug$T", false, 1, &zweiter);
        insp->natvis = insp_natvis(&i);
        return;
    }
    INSP_abschnitt_t kürzel;
    insp_abschnitt_init(&i, &kürzel);
    insp_dwarf_abbrev(&kürzel.b);
    insp_dwarf_zeilen(&i, &zweiter);
    insp_dwarf_info(&i, &a);
    insp_zusatz(&i, eingabe, ".debug_abbrev", false, 1, &kürzel);
    insp_zusatz(&i, eingabe, ".debug_info", false, 1, &a);
    insp_zusatz(&i, eingabe, ".debug_line", false, 1, &zweiter);
    if (modul->inspektion_skript.größe > 0)
    {
        INSP_abschnitt_t skript;
        insp_abschnitt_init(&i, &skript);
        bin_u8(&skript.b, 4); // SECTION_SCRIPT_ID_PYTHON_TEXT
        static const char skript_name[] = "sss-darstellung\n";
        bin_bytes(&skript.b, skript_name, (n32)sizeof(skript_name) - 1);
        bin_bytes(&skript.b, modul->inspektion_skript.daten, (n32)modul->inspektion_skript.größe);
        bin_u8(&skript.b, 0);
        insp_zusatz(&i, eingabe, ".debug_gdb_scripts", false, 1, &skript);
    }
}
