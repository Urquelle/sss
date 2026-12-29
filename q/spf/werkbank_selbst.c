// Materialisiert `*Selbst/Symbol` einer Werkbank im eigenen VM-Speicherbereich (k/workbench.md, 2b).
// Eingebunden von q/spf/werkbank.c.

#include "spf/datentyp.h"
#include "spf/selbst_schema.h"
#include "spf/semantik.h"

typedef struct wb_symbol_eintrag_t
{
    n8* host;
    n64 vm_adr;
    g32 runde;
    const SYN_knoten_t* dekl; // die Routine, die es beschreibt, sonst NULL (für `Rumpf`)
} wb_symbol_eintrag_t;

typedef struct wb_selbst_bauer_t
{
    SPF_werkbank_t* bank;
    SPF_vm_sicht_t* sicht;
    const SPF_selbst_schema_t* sc;
    SEM_t* semantik;
    SPF_modul_speicher_t* module;
} wb_selbst_bauer_t;

static BIS_text_t
wb_selbst_arena_text(BIS_speicher_t* speicher, const char* daten, g64 größe)
{
    char* kopie = speicher->Anfordern(speicher, größe + 1);
    if (größe > 0)
    {
        memcpy(kopie, daten, (size_t)größe);
    }
    kopie[größe] = '\0';
    return bis_text(kopie);
}

static BIS_text_t
wb_selbst_verbinden(
    BIS_speicher_t* speicher, const char* anfang, BIS_text_t mitte, const char* ende, BIS_text_t rest)
{
    g64 größe = (g64)strlen(anfang) + mitte.größe + (g64)strlen(ende) + rest.größe;
    char* puffer = speicher->Anfordern(speicher, größe + 1);
    snprintf(puffer, (size_t)größe + 1, "%s%.*s%s%.*s", anfang, (int)mitte.größe,
        mitte.größe > 0 ? mitte.daten : "", ende, (int)rest.größe, rest.größe > 0 ? rest.daten : "");
    return bis_text(puffer);
}

static n8*
wb_selbst_speicher(wb_selbst_bauer_t* b, n64 größe, n64 ausrichtung, n64* vm_adr)
{
    n8* host = NULL;
    n64 adr = 0;
    if (b->sicht == NULL || b->sicht->BereichAnfordern == NULL ||
        !b->sicht->BereichAnfordern(b->sicht, b->bank->kennung, größe, ausrichtung, &host, &adr))
    {
        return NULL;
    }
    if (vm_adr != NULL)
    {
        *vm_adr = adr;
    }
    return host;
}

static void
wb_selbst_n64(n8* basis, g64 versatz, n64 wert)
{
    memcpy(basis + versatz, &wert, sizeof(wert));
}

static void
wb_selbst_g64(n8* basis, g64 versatz, g64 wert)
{
    memcpy(basis + versatz, &wert, sizeof(wert));
}

static void
wb_selbst_bool(n8* basis, g64 versatz, w32 wert)
{
    basis[versatz] = wert ? 1 : 0;
}

static void
wb_selbst_tag(n8* basis, g64 versatz, SPF_ir_typ_e typ, g64 tag)
{
    g64 breite = spf_ir_typ_byte_größe(typ);
    if (breite == 1)
    {
        n8 v = (n8)tag;
        memcpy(basis + versatz, &v, 1);
    }
    else if (breite == 2)
    {
        n16 v = (n16)tag;
        memcpy(basis + versatz, &v, 2);
    }
    else if (breite == 4)
    {
        n32 v = (n32)tag;
        memcpy(basis + versatz, &v, 4);
    }
    else
    {
        memcpy(basis + versatz, &tag, 8);
    }
}

static void
wb_selbst_text_schreiben(wb_selbst_bauer_t* b, n8* ziel, BIS_text_t text)
{
    if (text.größe <= 0 || text.daten == NULL)
    {
        n64 leer[2] = { 0, 0 };
        memcpy(ziel, leer, sizeof(leer));
        return;
    }
    if (b->bank->symbol_texte == NULL)
    {
        b->bank->symbol_texte = bis_tabelle_erstellen(b->bank->bau_speicher);
        bis_tabelle_init(b->bank->bau_speicher, b->bank->symbol_texte, 256);
    }
    void* gefunden = bis_tabelle_suchen(b->bank->symbol_texte, text);
    n64 bytes_adr = 0;
    if (gefunden != NULL)
    {
        bytes_adr = (n64)(uintptr_t)gefunden;
    }
    else
    {
        n8* bytes = wb_selbst_speicher(b, (n64)text.größe + 1, 1, &bytes_adr);
        if (bytes == NULL)
        {
            return;
        }
        memcpy(bytes, text.daten, (size_t)text.größe);
        bytes[text.größe] = '\0';
        BIS_text_t schlüssel = { .daten = (char*)bytes, .größe = text.größe, .länge = text.größe };
        bis_tabelle_setzen(b->bank->bau_speicher, b->bank->symbol_texte, schlüssel, (void*)(uintptr_t)bytes_adr);
    }
    n64 verbund[2] = { bytes_adr, (n64)text.größe };
    memcpy(ziel, verbund, sizeof(verbund));
}

static n8*
wb_selbst_sicht_anlegen(
    wb_selbst_bauer_t* b, n8* ziel, g64 elem_größe, g64 elem_ausrichtung, g64 anzahl)
{
    if (anzahl <= 0)
    {
        n64 leer[2] = { 0, 0 };
        memcpy(ziel, leer, sizeof(leer));
        return NULL;
    }
    n64 daten_adr = 0;
    n8* daten = wb_selbst_speicher(b, (n64)anzahl * (n64)elem_größe,
        elem_ausrichtung > 0 ? (n64)elem_ausrichtung : 8, &daten_adr);
    if (daten == NULL)
    {
        return NULL;
    }
    n64 verbund[2] = { daten_adr, (n64)anzahl };
    memcpy(ziel, verbund, sizeof(verbund));
    return daten;
}

static void
wb_selbst_marken_schreiben(wb_selbst_bauer_t* b, n8* ziel, BIS_feld_t marken)
{
    g32 anzahl = bis_feld_anzahl(marken);
    if (anzahl == 0)
    {
        return;
    }
    n8* daten = wb_selbst_sicht_anlegen(b, ziel, 16, 8, anzahl);
    if (daten == NULL)
    {
        return;
    }
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_marke_t* m = bis_feld_zgr_element(marken, i);
        wb_selbst_text_schreiben(b, daten + (n64)i * 16, m->wert);
    }
}

static BIS_feld_t
wb_selbst_dekl_marken(SYN_knoten_t* dekl)
{
    return dekl != NULL && dekl->kategorie == AST_KNOTEN_KATEGORIE_DEKLARATION
        ? dekl->deklaration->marken
        : (BIS_feld_t){0};
}

// Wie senker_selbst_typ_text: eindeutiger Schlüssel über Ort der Deklaration (stabil über ASB-Klone)
static BIS_text_t
wb_selbst_typ_text(BIS_speicher_t* sp, SEM_datentyp_t* dt, w32 schlüssel, g32 tiefe)
{
    char puffer[64];
    BIS_text_t leer = bis_text("");
    if (dt == NULL || tiefe > 32)
    {
        return bis_text("?");
    }
    switch (dt->art)
    {
        case SPF_DATENTYP_ART_GANZE_ZAHL:
        case SPF_DATENTYP_ART_DEZIMAL_ZAHL:
        {
            const char* art = dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL ? "D"
                : sem_datentyp_ist_vorzeichenlos(dt) ? "N" : "G";
            int n = snprintf(puffer, sizeof(puffer), "%s%lld", art, (long long)(dt->größe * 8));
            return wb_selbst_arena_text(sp, puffer, n);
        }
        case SPF_DATENTYP_ART_BOOL: return bis_text("Bool");
        case SPF_DATENTYP_ART_TEXT: return bis_text("Text");
        case SPF_DATENTYP_ART_CODE: return bis_text("Code");
        case SPF_DATENTYP_ART_EINHEIT: return bis_text("Einheit");
        case SPF_DATENTYP_ART_ZEIGER:
        case SPF_DATENTYP_ART_FELD:
        {
            w32 ist_zeiger = dt->art == SPF_DATENTYP_ART_ZEIGER;
            SEM_datentyp_t* basis = ist_zeiger ? dt->zeiger.basis : dt->feld.basis;
            if (ist_zeiger)
            {
                snprintf(puffer, sizeof(puffer), "%s", dt->zeiger.ist_mehrfach ? "[*]" : "*");
            }
            else if (dt->feld.anzahl >= 0)
            {
                snprintf(puffer, sizeof(puffer), "[%lld]", (long long)dt->feld.anzahl);
            }
            else
            {
                snprintf(puffer, sizeof(puffer), "[]");
            }
            BIS_text_t element = wb_selbst_typ_text(sp, basis, schlüssel, tiefe + 1);
            return wb_selbst_verbinden(sp, puffer, element, "", leer);
        }
        case SPF_DATENTYP_ART_ROUTINE:
        {
            BIS_text_t parameter = leer;
            for (g32 i = 0; i < bis_feld_anzahl(dt->routine.parameter); ++i)
            {
                SEM_datentyp_t* p = *(SEM_datentyp_t**)bis_feld_zgr_element(dt->routine.parameter, i);
                parameter = wb_selbst_verbinden(sp, "", parameter, i > 0 ? "; " : "",
                    wb_selbst_typ_text(sp, p, schlüssel, tiefe + 1));
            }
            BIS_text_t rückgabe = leer;
            g32 rückgaben = sem_routine_rückgaben_anzahl(dt);
            for (g32 i = 0; rückgaben > 1 && i < rückgaben; ++i)
            {
                rückgabe = wb_selbst_verbinden(sp, i == 0 ? " -> (" : "", rückgabe, i > 0 ? "; " : "",
                    wb_selbst_typ_text(sp, sem_routine_rückgabe(dt, i), schlüssel, tiefe + 1));
            }
            if (rückgaben > 1)
            {
                rückgabe = wb_selbst_verbinden(sp, "", rückgabe, ")", leer);
            }
            else if (dt->routine.rückgabe != NULL && dt->routine.rückgabe->art != SPF_DATENTYP_ART_EINHEIT)
            {
                rückgabe = wb_selbst_verbinden(sp, " -> ",
                    wb_selbst_typ_text(sp, dt->routine.rückgabe, schlüssel, tiefe + 1), "", leer);
            }
            return wb_selbst_verbinden(sp, dt->routine.ist_c ? "fremd (" : "(", parameter, ")", rückgabe);
        }
        case SPF_DATENTYP_ART_DYN:
            return wb_selbst_verbinden(
                sp, "dyn ", wb_selbst_typ_text(sp, dt->dyn.vertrag, schlüssel, tiefe + 1), "", leer);
        case SPF_DATENTYP_ART_GENERIK_PARAM:
            return schlüssel
                ? wb_selbst_verbinden(sp, "Platzhalter:", dt->generik_param.name, "", leer)
                : dt->generik_param.name;
        default:
            break;
    }

    if (dt->ist_umgebung)
    {
        return bis_text("Umgebung");
    }
    BIS_text_t name = dt->monomorph_name.größe > 0 ? dt->monomorph_name
        : dt->symbol != NULL ? dt->symbol->name : bis_text("?");
    if (!schlüssel)
    {
        return name;
    }
    SEM_datentyp_t* vorlage = dt->generik_vorlage != NULL ? dt->generik_vorlage : dt;
    if (vorlage->deklaration == NULL)
    {
        int n = snprintf(puffer, sizeof(puffer), "%p:", (void*)vorlage);
        return wb_selbst_verbinden(sp, "", wb_selbst_arena_text(sp, puffer, n), "", name);
    }
    int n = snprintf(puffer, sizeof(puffer), "@%lld:", (long long)vorlage->deklaration->spanne.von.versatz);
    BIS_text_t ort = wb_selbst_verbinden(
        sp, "", vorlage->deklaration->spanne.von.quelldatei, "", wb_selbst_arena_text(sp, puffer, n));
    return wb_selbst_verbinden(sp, "", ort, "", name);
}

static BIS_text_t
wb_selbst_ort_schlüssel(
    BIS_speicher_t* sp, const char* präfix, SYN_knoten_t* dekl, BIS_text_t name, const void* ersatz)
{
    char puffer[64];
    if (dekl != NULL)
    {
        int n = snprintf(puffer, sizeof(puffer), "@%lld:", (long long)dekl->spanne.von.versatz);
        BIS_text_t ort = wb_selbst_verbinden(
            sp, präfix, dekl->spanne.von.quelldatei, "", wb_selbst_arena_text(sp, puffer, n));
        return wb_selbst_verbinden(sp, "", ort, "", name);
    }
    int n = snprintf(puffer, sizeof(puffer), "%s%p:", präfix, ersatz);
    return wb_selbst_verbinden(sp, "", wb_selbst_arena_text(sp, puffer, n), "", name);
}

static BIS_text_t
wb_selbst_kurzname(BIS_speicher_t* sp, BIS_text_t name)
{
    for (g64 i = name.größe; i >= 2; --i)
    {
        if (name.daten[i - 1] == ':' && name.daten[i - 2] == ':')
        {
            return wb_selbst_arena_text(sp, name.daten + i, name.größe - i);
        }
    }
    return name;
}

static BIS_text_t
wb_selbst_modul_name(BIS_speicher_t* sp, BIS_text_t datei)
{
    g64 anfang = datei.größe;
    while (anfang > 0 && datei.daten[anfang - 1] != '/' && datei.daten[anfang - 1] != '\\')
    {
        anfang -= 1;
    }
    g64 größe = datei.größe - anfang;
    if (größe > 4 && memcmp(datei.daten + datei.größe - 4, ".sss", 4) == 0)
    {
        größe -= 4;
    }
    return wb_selbst_arena_text(sp, datei.daten + anfang, größe);
}

static BIS_text_t
wb_selbst_adresse_schlüssel(char puffer[32], n64 adresse)
{
    int n = snprintf(puffer, 32, "%llx", (unsigned long long)adresse);
    return (BIS_text_t){ .daten = puffer, .größe = n, .länge = n };
}

static wb_symbol_eintrag_t*
wb_selbst_suchen_oder_anlegen(wb_selbst_bauer_t* b, BIS_text_t schlüssel, w32* neu)
{
    if (b->bank->symbole == NULL)
    {
        b->bank->symbole = bis_tabelle_erstellen(b->bank->bau_speicher);
        bis_tabelle_init(b->bank->bau_speicher, b->bank->symbole, 256);
        b->bank->symbole_nach_adresse = bis_tabelle_erstellen(b->bank->bau_speicher);
        bis_tabelle_init(b->bank->bau_speicher, b->bank->symbole_nach_adresse, 256);
    }
    wb_symbol_eintrag_t* e = bis_tabelle_suchen(b->bank->symbole, schlüssel);
    if (e != NULL)
    {
        *neu = false;
        return e;
    }
    n64 adr = 0;
    n8* host = wb_selbst_speicher(b, (n64)b->sc->symbol_größe, (n64)b->sc->symbol_ausrichtung, &adr);
    if (host == NULL)
    {
        *neu = false;
        return NULL;
    }
    e = b->bank->bau_speicher->Anfordern(b->bank->bau_speicher, sizeof(wb_symbol_eintrag_t));
    *e = (wb_symbol_eintrag_t){ .host = host, .vm_adr = adr, .runde = b->bank->semantik_runde };
    bis_tabelle_setzen(b->bank->bau_speicher, b->bank->symbole, schlüssel, e);
    char puffer[32];
    BIS_text_t adresse = wb_selbst_adresse_schlüssel(puffer, adr);
    bis_tabelle_setzen(b->bank->bau_speicher, b->bank->symbole_nach_adresse,
        wb_selbst_arena_text(b->bank->bau_speicher, adresse.daten, adresse.größe), e);
    *neu = true;
    return e;
}

static n64 wb_selbst_typ(wb_selbst_bauer_t* b, SEM_datentyp_t* dt);
static n64 wb_selbst_routine(
    wb_selbst_bauer_t* b, BIS_text_t schlüssel, BIS_text_t name, SEM_datentyp_t* signatur, SYN_knoten_t* dekl);
static n64 wb_selbst_generisch(wb_selbst_bauer_t* b, BIS_text_t schlüssel, BIS_text_t name, SYN_knoten_t* dekl);

static void
wb_selbst_verweisliste(wb_selbst_bauer_t* b, n8* ziel, const n64* adressen, g64 anzahl)
{
    n8* daten = wb_selbst_sicht_anlegen(b, ziel, 8, 8, anzahl);
    if (daten == NULL)
    {
        return;
    }
    for (g64 i = 0; i < anzahl; ++i)
    {
        wb_selbst_n64(daten, i * 8, adressen[i]);
    }
}

static void
wb_selbst_feldangabe(
    wb_selbst_bauer_t* b, n8* ziel, BIS_text_t name, SEM_datentyp_t* typ, g64 versatz, w32 eingebettet,
    BIS_feld_t marken)
{
    const SPF_selbst_schema_t* sc = b->sc;
    wb_selbst_text_schreiben(b, ziel + sc->feld_name, name);
    wb_selbst_n64(ziel, sc->feld_typ, wb_selbst_typ(b, typ));
    wb_selbst_n64(ziel, sc->feld_versatz, (n64)versatz);
    wb_selbst_bool(ziel, sc->feld_eingebettet, eingebettet);
    wb_selbst_marken_schreiben(b, ziel + sc->feld_marken, marken);
}

static void
wb_selbst_felder(wb_selbst_bauer_t* b, n8* ziel, SEM_datentyp_t* quelle, g64 ab)
{
    const SPF_selbst_schema_t* sc = b->sc;
    g32 anzahl = bis_feld_anzahl(quelle->schablone.eigenschaften);
    n8* daten = wb_selbst_sicht_anlegen(b, ziel, sc->feld_größe, sc->feld_ausrichtung, anzahl);
    if (daten == NULL)
    {
        return;
    }
    for (g32 i = 0; i < anzahl; ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(quelle->schablone.eigenschaften, i);
        wb_selbst_feldangabe(b, daten + (n64)i * (n64)sc->feld_größe,
            e->name, e->datentyp, ab + e->versatz, e->ist_eingebettet, e->marken);
    }
}

static w32
wb_selbst_eintrag_setzbar(SEM_datentyp_t* variante, SEM_datentyp_variante_eintrag_t* e)
{
    if (variante->variante.ist_nische)
    {
        return e->tag == variante->variante.nische_leer_tag;
    }
    if (e->art == SYN_VARIANTE_EINTRAG_EINZEL)
    {
        return sem_datentyp_nullbar(e->einzel_typ, true);
    }
    if (e->art == SYN_VARIANTE_EINTRAG_TUPEL)
    {
        for (g32 k = 0; k < bis_feld_anzahl(e->tupel_typen); ++k)
        {
            if (!sem_datentyp_nullbar(*(SEM_datentyp_t**)bis_feld_zgr_element(e->tupel_typen, k), true))
            {
                return false;
            }
        }
        return true;
    }
    return e->art != SYN_VARIANTE_EINTRAG_FELDER || e->felder_schablone == NULL ||
        sem_datentyp_nullbar(e->felder_schablone, true);
}

static SPF_ir_typ_e
wb_selbst_variante_tag_typ(SEM_datentyp_t* variante)
{
    return variante->variante.tag_typ != NULL
        ? spf_ir_typ_von_datentyp(variante->variante.tag_typ)
        : SPF_IR_TYP_G32;
}

static void
wb_selbst_einträge(wb_selbst_bauer_t* b, n8* ziel, SEM_datentyp_t* variante)
{
    const SPF_selbst_schema_t* sc = b->sc;
    g32 anzahl = bis_feld_anzahl(variante->variante.einträge);
    n8* daten = wb_selbst_sicht_anlegen(b, ziel, sc->eintrag_größe, sc->eintrag_ausrichtung, anzahl);
    if (daten == NULL)
    {
        return;
    }
    g64 ab = variante->variante.payload_versatz;
    g64 v_größe = variante->größe > 0 ? variante->größe
        : spf_ir_typ_byte_größe(spf_ir_typ_von_datentyp(variante));
    for (g32 i = 0; i < anzahl; ++i)
    {
        SEM_datentyp_variante_eintrag_t* e = bis_feld_zgr_element(variante->variante.einträge, i);
        n8* slot = daten + (n64)i * (n64)sc->eintrag_größe;
        wb_selbst_text_schreiben(b, slot + sc->eintrag_name, e->name);
        wb_selbst_g64(slot, sc->eintrag_kennzahl, e->tag);
        wb_selbst_marken_schreiben(b, slot + sc->eintrag_marken, e->marken);

        if (wb_selbst_eintrag_setzbar(variante, e))
        {
            wb_selbst_bool(slot, sc->eintrag_setzbar, true);
            n8* bild = wb_selbst_sicht_anlegen(b, slot + sc->eintrag_anfang, 1, 1, v_größe);
            if (bild != NULL && !variante->variante.ist_nische)
            {
                wb_selbst_tag(bild, 0, wb_selbst_variante_tag_typ(variante), e->tag);
            }
        }

        n8* felder_ziel = slot + sc->eintrag_felder;
        if (e->art == SYN_VARIANTE_EINTRAG_EINZEL)
        {
            n8* eins = wb_selbst_sicht_anlegen(b, felder_ziel, sc->feld_größe, sc->feld_ausrichtung, 1);
            if (eins != NULL)
            {
                wb_selbst_feldangabe(b, eins, bis_text(""), e->einzel_typ, ab, false, (BIS_feld_t){0});
            }
        }
        else if (e->art == SYN_VARIANTE_EINTRAG_TUPEL)
        {
            g32 t_anz = bis_feld_anzahl(e->tupel_typen);
            n8* werte = wb_selbst_sicht_anlegen(b, felder_ziel, sc->feld_größe, sc->feld_ausrichtung, t_anz);
            if (werte != NULL)
            {
                for (g32 k = 0; k < t_anz; ++k)
                {
                    wb_selbst_feldangabe(b, werte + (n64)k * (n64)sc->feld_größe, bis_text(""),
                        *(SEM_datentyp_t**)bis_feld_zgr_element(e->tupel_typen, k),
                        ab + *(g64*)bis_feld_zgr_element(e->tupel_versätze, k), false, (BIS_feld_t){0});
                }
            }
        }
        else if (e->art == SYN_VARIANTE_EINTRAG_FELDER && e->felder_schablone != NULL)
        {
            wb_selbst_felder(b, felder_ziel, sem_datentyp_voll(e->felder_schablone), ab);
        }
    }
}

static void
wb_selbst_signatur(wb_selbst_bauer_t* b, n8* ziel, SEM_datentyp_t* r_dt, SYN_knoten_t* dekl)
{
    const SPF_selbst_schema_t* sc = b->sc;
    SYN_knoten_t* routine = dekl != NULL && dekl->deklaration != NULL ? dekl->deklaration->routine.ausdruck : NULL;
    if (routine != NULL && routine->ausdruck == NULL)
    {
        routine = NULL;
    }

    g32 p_anz = bis_feld_anzahl(r_dt->routine.parameter);
    n8* p_daten = wb_selbst_sicht_anlegen(b, ziel + sc->signatur_parameter,
        sc->parameter_größe, sc->parameter_ausrichtung, p_anz);
    w32 variadisch = r_dt->ist_c_variadisch;
    for (g32 i = 0; p_daten != NULL && i < p_anz; ++i)
    {
        n8* slot = p_daten + (n64)i * (n64)sc->parameter_größe;
        SYN_knoten_t* p = routine != NULL && i < bis_feld_anzahl(routine->ausdruck->routine.parameter)
            ? bis_feld_zgr_element(routine->ausdruck->routine.parameter, i)
            : NULL;
        if (p != NULL && p->deklaration != NULL && bis_feld_anzahl(p->deklaration->namen) > 0)
        {
            SYN_knoten_t* nk = bis_feld_zgr_element(p->deklaration->namen, 0);
            wb_selbst_text_schreiben(b, slot + sc->parameter_name, SynAusdr_Text(nk).wert);
            wb_selbst_marken_schreiben(b, slot + sc->parameter_marken, p->deklaration->marken);
            variadisch = variadisch || syn_parameter_ist_variadisch(p);
        }
        wb_selbst_n64(slot, sc->parameter_typ,
            wb_selbst_typ(b, *(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.parameter, i)));
    }

    g32 mehrere = bis_feld_anzahl(r_dt->routine.rückgaben);
    SEM_datentyp_t* einzige = r_dt->routine.rückgabe;
    g32 ergebnisse = mehrere > 0 ? mehrere
        : einzige != NULL && einzige->art != SPF_DATENTYP_ART_EINHEIT ? 1 : 0;
    n8* e_daten = wb_selbst_sicht_anlegen(b, ziel + sc->signatur_ergebnisse,
        sc->ergebnis_größe, sc->ergebnis_ausrichtung, ergebnisse);
    for (g32 i = 0; e_daten != NULL && i < ergebnisse; ++i)
    {
        n8* slot = e_daten + (n64)i * (n64)sc->ergebnis_größe;
        if (i < bis_feld_anzahl(r_dt->routine.rückgabe_namen))
        {
            wb_selbst_text_schreiben(b, slot + sc->ergebnis_name,
                *(BIS_text_t*)bis_feld_zgr_element(r_dt->routine.rückgabe_namen, i));
        }
        wb_selbst_n64(slot, sc->ergebnis_typ, wb_selbst_typ(b,
            mehrere > 0 ? *(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.rückgaben, i) : einzige));
    }

    wb_selbst_bool(ziel, sc->signatur_variadisch, variadisch);
    wb_selbst_bool(ziel, sc->signatur_fremd,
        r_dt->routine.ist_c || (dekl != NULL && dekl->deklaration != NULL && dekl->deklaration->ist_fremd));
}

static void
wb_selbst_methode_schreiben(
    wb_selbst_bauer_t* b, n8* slot, BIS_text_t name, n64 signatur_adr, BIS_text_t vertrag, SYN_knoten_t* dekl)
{
    const SPF_selbst_schema_t* sc = b->sc;
    wb_selbst_text_schreiben(b, slot + sc->methode_name, name);
    wb_selbst_n64(slot, sc->methode_signatur, signatur_adr);
    wb_selbst_text_schreiben(b, slot + sc->methode_vertrag, vertrag);
    wb_selbst_marken_schreiben(b, slot + sc->methode_marken, wb_selbst_dekl_marken(dekl));
}

typedef struct wb_selbst_methode_t
{
    BIS_text_t name;
    BIS_text_t vertrag;
    n64 signatur;
    SYN_knoten_t* dekl;
} wb_selbst_methode_t;

// Typschlüssel des Ziels von `impl` Nummer `i`, einmal je Semantikrunde berechnet: Jeder Typ fragt alle ab
static BIS_text_t
wb_selbst_impl_schlüssel(SPF_werkbank_t* bank, const SEM_impl_eintrag_t* imp, n64 i)
{
    BIS_speicher_t* sp = bank->bau_speicher;
    while (bis_sf_anzahl(&bank->impl_schlüssel) <= i)
    {
        wb_impl_schlüssel_t leer = {0};
        bis_sf_hinzufügen(sp, &bank->impl_schlüssel, leer);
    }
    wb_impl_schlüssel_t* e = bis_sf_element(&bank->impl_schlüssel, i);
    SEM_datentyp_t* ziel = sem_datentyp_voll(imp->ziel_typ);
    if (e->ziel != ziel)
    {
        *e = (wb_impl_schlüssel_t){ .ziel = ziel, .text = wb_selbst_typ_text(sp, ziel, true, 0) };
    }
    return e->text;
}

static void
wb_selbst_methoden_schreiben(wb_selbst_bauer_t* b, n8* host, BIS_text_t schlüssel)
{
    if (b->semantik == NULL)
    {
        return;
    }
    const SPF_selbst_schema_t* sc = b->sc;
    BIS_speicher_t* sp = b->bank->bau_speicher;
    BIS_Feld(wb_selbst_methode_t) methoden = bis_feld_zgr(sp, sizeof(wb_selbst_methode_t));
    BIS_Feld(n64) verträge = bis_feld_zgr(sp, sizeof(n64));

    SEM_t* quelle = b->semantik->haupt != NULL ? b->semantik->haupt : b->semantik;
    for (n64 i = 0; i < bis_sf_anzahl(&quelle->impls); ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&quelle->impls, i);
        if (imp->ist_generisch_vorlage || imp->verworfen || imp->ziel_typ == NULL || imp->geerbt_feld.größe > 0 ||
            !bis_text_ist_gleich(schlüssel, wb_selbst_impl_schlüssel(b->bank, imp, i)))
        {
            continue;
        }
        BIS_text_t vertrag = bis_text("");
        if (imp->vertrag_typ != NULL && imp->vertrag_typ->art == SPF_DATENTYP_ART_VERTRAG)
        {
            vertrag = wb_selbst_typ_text(sp, imp->vertrag_typ, false, 0);
            n64 v_adr = wb_selbst_typ(b, imp->vertrag_typ);
            w32 neu = true;
            for (g32 v = 0; v < bis_feld_anzahl(verträge); ++v)
            {
                neu = neu && *(n64*)bis_feld_zgr_element(verträge, v) != v_adr;
            }
            if (neu)
            {
                bis_feld_zgr_hinzufügen(sp, &verträge, &v_adr);
            }
        }
        for (n64 m = 0; m < bis_sf_anzahl(&imp->methoden); ++m)
        {
            SEM_impl_methode_t* me = bis_sf_element(&imp->methoden, m);
            SEM_datentyp_t* dt = me->symbol != NULL ? me->symbol->datentyp : NULL;
            BIS_text_t voller = me->symbol != NULL ? me->symbol->name : me->name;
            n64 sig_adr = dt == NULL || dt->ist_generisch_vorlage
                ? wb_selbst_generisch(b, wb_selbst_ort_schlüssel(sp, "G:", me->deklaration, voller, me),
                    me->name, me->deklaration)
                : wb_selbst_routine(b, wb_selbst_ort_schlüssel(sp, "R:", me->deklaration, voller, me->symbol),
                    me->name, dt, me->deklaration);
            wb_selbst_methode_t eintrag = {
                .name = me->name,
                .vertrag = vertrag,
                .signatur = sig_adr,
                .dekl = me->deklaration,
            };
            bis_feld_zgr_hinzufügen(sp, &methoden, &eintrag);
        }
    }

    g32 m_anz = bis_feld_anzahl(methoden);
    n8* m_daten = wb_selbst_sicht_anlegen(b, host + sc->symbol_methoden,
        sc->methode_größe, sc->methode_ausrichtung, m_anz);
    for (g32 i = 0; m_daten != NULL && i < m_anz; ++i)
    {
        wb_selbst_methode_t* m = bis_feld_zgr_element(methoden, i);
        wb_selbst_methode_schreiben(b, m_daten + (n64)i * (n64)sc->methode_größe,
            m->name, m->signatur, m->vertrag, m->dekl);
    }

    g32 v_anz = bis_feld_anzahl(verträge);
    if (v_anz > 0)
    {
        n64* v_liste = sp->Anfordern(sp, (g64)v_anz * (g64)sizeof(n64));
        for (g32 i = 0; i < v_anz; ++i)
        {
            v_liste[i] = *(n64*)bis_feld_zgr_element(verträge, i);
        }
        wb_selbst_verweisliste(b, host + sc->symbol_verträge, v_liste, v_anz);
    }
    else
    {
        n64 leer[2] = { 0, 0 };
        memcpy(host + sc->symbol_verträge, leer, sizeof(leer));
    }
}

static void
wb_selbst_vertrag_schreiben(wb_selbst_bauer_t* b, n8* ziel, SEM_datentyp_t* vertrag)
{
    const SPF_selbst_schema_t* sc = b->sc;
    BIS_speicher_t* sp = b->bank->bau_speicher;
    BIS_text_t vertrag_name = wb_selbst_typ_text(sp, vertrag, false, 0);

    g32 m_anz = bis_feld_anzahl(vertrag->vertrag.methoden);
    n8* m_daten = wb_selbst_sicht_anlegen(b, ziel + sc->vertrag_methoden,
        sc->methode_größe, sc->methode_ausrichtung, m_anz);
    for (g32 i = 0; m_daten != NULL && i < m_anz; ++i)
    {
        SEM_datentyp_vertrag_methode_t* vm = bis_feld_zgr_element(vertrag->vertrag.methoden, i);
        BIS_text_t m_key = wb_selbst_ort_schlüssel(sp, "VM:", vm->deklaration,
            wb_selbst_verbinden(sp, "", vertrag_name, "::", vm->name), vm);
        n64 sig_adr = vm->signatur != NULL
            ? wb_selbst_routine(b, m_key, vm->name, vm->signatur, vm->deklaration)
            : wb_selbst_generisch(b, m_key, vm->name, vm->deklaration);
        wb_selbst_methode_schreiben(b, m_daten + (n64)i * (n64)sc->methode_größe,
            vm->name, sig_adr, vertrag_name, vm->deklaration);
    }

    g32 t_anz = bis_feld_anzahl(vertrag->vertrag.assoziierte_typen);
    n8* t_daten = wb_selbst_sicht_anlegen(b, ziel + sc->vertrag_typen, 16, 8, t_anz);
    for (g32 i = 0; t_daten != NULL && i < t_anz; ++i)
    {
        SEM_datentyp_vertrag_typ_t* t = bis_feld_zgr_element(vertrag->vertrag.assoziierte_typen, i);
        wb_selbst_text_schreiben(b, t_daten + (n64)i * 16, t->name);
    }

    g32 k_anz = bis_feld_anzahl(vertrag->vertrag.konstanten_typen);
    n8* k_daten = wb_selbst_sicht_anlegen(b, ziel + sc->vertrag_konstanten,
        sc->ergebnis_größe, sc->ergebnis_ausrichtung, k_anz);
    for (g32 i = 0; k_daten != NULL && i < k_anz; ++i)
    {
        n8* slot = k_daten + (n64)i * (n64)sc->ergebnis_größe;
        SYN_knoten_t* konstante = bis_feld_zgr_element(vertrag->vertrag.assoziierte_konstanten, i);
        SYN_knoten_t* nk = bis_feld_zgr_element(konstante->deklaration->namen, 0);
        wb_selbst_text_schreiben(b, slot + sc->ergebnis_name, SynAusdr_Text(nk).wert);
        wb_selbst_n64(slot, sc->ergebnis_typ,
            wb_selbst_typ(b, *(SEM_datentyp_t**)bis_feld_zgr_element(vertrag->vertrag.konstanten_typen, i)));
    }

    g32 o_anz = bis_feld_anzahl(vertrag->vertrag.super_verträge);
    if (o_anz > 0)
    {
        n64* ober = sp->Anfordern(sp, (g64)o_anz * (g64)sizeof(n64));
        for (g32 i = 0; i < o_anz; ++i)
        {
            ober[i] = wb_selbst_typ(b, *(SEM_datentyp_t**)bis_feld_zgr_element(vertrag->vertrag.super_verträge, i));
        }
        wb_selbst_verweisliste(b, ziel + sc->vertrag_oberverträge, ober, o_anz);
    }
}

static n64
wb_selbst_routine(
    wb_selbst_bauer_t* b, BIS_text_t schlüssel, BIS_text_t name, SEM_datentyp_t* signatur, SYN_knoten_t* dekl)
{
    w32 neu = false;
    wb_symbol_eintrag_t* e = wb_selbst_suchen_oder_anlegen(b, schlüssel, &neu);
    if (e == NULL || !neu)
    {
        return e != NULL ? e->vm_adr : 0;
    }
    const SPF_selbst_schema_t* sc = b->sc;
    e->dekl = dekl;
    wb_selbst_text_schreiben(b, e->host + sc->symbol_name, name);
    wb_selbst_marken_schreiben(b, e->host + sc->symbol_marken, wb_selbst_dekl_marken(dekl));
    n8* art = e->host + sc->symbol_art;
    wb_selbst_tag(art, 0, (SPF_ir_typ_e)sc->art_tag_typ, sc->tag_routine);
    wb_selbst_signatur(b, art + sc->art_payload, signatur, dekl);
    return e->vm_adr;
}

static n64
wb_selbst_generisch(wb_selbst_bauer_t* b, BIS_text_t schlüssel, BIS_text_t name, SYN_knoten_t* dekl)
{
    w32 neu = false;
    wb_symbol_eintrag_t* e = wb_selbst_suchen_oder_anlegen(b, schlüssel, &neu);
    if (e == NULL || !neu)
    {
        return e != NULL ? e->vm_adr : 0;
    }
    const SPF_selbst_schema_t* sc = b->sc;
    e->dekl = dekl;
    wb_selbst_text_schreiben(b, e->host + sc->symbol_name, name);
    wb_selbst_marken_schreiben(b, e->host + sc->symbol_marken, wb_selbst_dekl_marken(dekl));
    wb_selbst_tag(e->host + sc->symbol_art, 0, (SPF_ir_typ_e)sc->art_tag_typ, sc->tag_generisch);
    return e->vm_adr;
}

static n64
wb_selbst_typ(wb_selbst_bauer_t* b, SEM_datentyp_t* dt)
{
    dt = sem_datentyp_voll(dt);
    if (dt == NULL)
    {
        return 0;
    }
    BIS_speicher_t* sp = b->bank->bau_speicher;
    BIS_text_t schlüssel = wb_selbst_typ_text(sp, dt, true, 0);
    w32 neu = false;
    wb_symbol_eintrag_t* e = wb_selbst_suchen_oder_anlegen(b, schlüssel, &neu);
    if (e == NULL)
    {
        return 0;
    }
    if (!neu)
    {
        // In einer neuen Semantikrunde können neue `impl`-Blöcke für den Typ hinzugekommen sein
        if (e->runde < b->bank->semantik_runde &&
            dt->art != SPF_DATENTYP_ART_GENERIK_PARAM && dt->art != SPF_DATENTYP_ART_VERTRAG)
        {
            e->runde = b->bank->semantik_runde;
            wb_selbst_methoden_schreiben(b, e->host, schlüssel);
        }
        return e->vm_adr;
    }

    const SPF_selbst_schema_t* sc = b->sc;
    n8* host = e->host;
    n8* art = host + sc->symbol_art;
    n8* payload = art + sc->art_payload;

    wb_selbst_text_schreiben(b, host + sc->symbol_name, wb_selbst_typ_text(sp, dt, false, 0));
    if (dt->art == SPF_DATENTYP_ART_GENERIK_PARAM)
    {
        wb_selbst_tag(art, 0, (SPF_ir_typ_e)sc->art_tag_typ, sc->tag_platzhalter);
        return e->vm_adr;
    }
    if (dt->art == SPF_DATENTYP_ART_VERTRAG)
    {
        wb_selbst_marken_schreiben(b, host + sc->symbol_marken, wb_selbst_dekl_marken(dt->deklaration));
        wb_selbst_tag(art, 0, (SPF_ir_typ_e)sc->art_tag_typ, sc->tag_vertrag);
        wb_selbst_vertrag_schreiben(b, payload, dt);
        return e->vm_adr;
    }

    wb_selbst_methoden_schreiben(b, host, schlüssel);
    if (dt->art == SPF_DATENTYP_ART_SCHABLONE || dt->art == SPF_DATENTYP_ART_VEREINIGUNG ||
        dt->art == SPF_DATENTYP_ART_VARIANTE)
    {
        SEM_datentyp_t* vorlage = dt->generik_vorlage != NULL ? dt->generik_vorlage : dt;
        wb_selbst_marken_schreiben(b, host + sc->symbol_marken, wb_selbst_dekl_marken(vorlage->deklaration));
    }

    g64 größe = dt->größe;
    if (größe <= 0 && dt->art != SPF_DATENTYP_ART_EINHEIT && dt->art != SPF_DATENTYP_ART_SCHABLONE &&
        dt->art != SPF_DATENTYP_ART_VEREINIGUNG && dt->art != SPF_DATENTYP_ART_FELD)
    {
        größe = spf_ir_typ_byte_größe(spf_ir_typ_von_datentyp(dt));
    }
    g64 ausrichtung = dt->ausrichtung > 0 ? dt->ausrichtung : (größe > 0 && größe <= 8 ? größe : 1);
    wb_selbst_n64(host, sc->symbol_größe_feld, (n64)größe);
    wb_selbst_n64(host, sc->symbol_ausrichtung_feld, (n64)ausrichtung);

    switch (dt->art)
    {
        case SPF_DATENTYP_ART_GANZE_ZAHL:
            wb_selbst_tag(art, 0, (SPF_ir_typ_e)sc->art_tag_typ, sc->tag_ganzzahl);
            wb_selbst_bool(payload, sc->art_ganzzahl_vorzeichen, !sem_datentyp_ist_vorzeichenlos(dt));
            break;
        case SPF_DATENTYP_ART_DEZIMAL_ZAHL:
            wb_selbst_tag(art, 0, (SPF_ir_typ_e)sc->art_tag_typ, sc->tag_dezimalzahl);
            break;
        case SPF_DATENTYP_ART_BOOL:
            wb_selbst_tag(art, 0, (SPF_ir_typ_e)sc->art_tag_typ, sc->tag_wahrheitswert);
            break;
        case SPF_DATENTYP_ART_TEXT:
            wb_selbst_tag(art, 0, (SPF_ir_typ_e)sc->art_tag_typ, sc->tag_text);
            break;
        case SPF_DATENTYP_ART_CODE:
            wb_selbst_tag(art, 0, (SPF_ir_typ_e)sc->art_tag_typ, sc->tag_code);
            break;
        case SPF_DATENTYP_ART_EINHEIT:
            wb_selbst_tag(art, 0, (SPF_ir_typ_e)sc->art_tag_typ, sc->tag_einheit);
            break;
        case SPF_DATENTYP_ART_ZEIGER:
            wb_selbst_tag(art, 0, (SPF_ir_typ_e)sc->art_tag_typ, sc->tag_zeiger);
            wb_selbst_n64(payload, sc->art_zeiger_ziel, wb_selbst_typ(b, dt->zeiger.basis));
            wb_selbst_bool(payload, sc->art_zeiger_mehrfach, dt->zeiger.ist_mehrfach);
            break;
        case SPF_DATENTYP_ART_FELD:
            if (dt->feld.anzahl < 0)
            {
                wb_selbst_tag(art, 0, (SPF_ir_typ_e)sc->art_tag_typ, sc->tag_sicht);
                wb_selbst_n64(payload, sc->art_sicht_element, wb_selbst_typ(b, dt->feld.basis));
            }
            else
            {
                wb_selbst_tag(art, 0, (SPF_ir_typ_e)sc->art_tag_typ, sc->tag_feld);
                wb_selbst_n64(payload, sc->art_feld_element, wb_selbst_typ(b, dt->feld.basis));
                wb_selbst_n64(payload, sc->art_feld_länge, (n64)dt->feld.anzahl);
            }
            break;
        case SPF_DATENTYP_ART_BÜNDEL:
            wb_selbst_tag(art, 0, (SPF_ir_typ_e)sc->art_tag_typ, sc->tag_bündel);
            wb_selbst_n64(payload, sc->art_bündel_element, wb_selbst_typ(b, dt->bündel.basis));
            wb_selbst_n64(payload, sc->art_bündel_länge, (n64)dt->bündel.anzahl);
            wb_selbst_bool(payload, sc->art_bündel_maske, dt->bündel.ist_maske);
            break;
        case SPF_DATENTYP_ART_SCHABLONE:
            wb_selbst_tag(art, 0, (SPF_ir_typ_e)sc->art_tag_typ, sc->tag_schablone);
            wb_selbst_felder(b, payload, dt, 0);
            break;
        case SPF_DATENTYP_ART_VEREINIGUNG:
            wb_selbst_tag(art, 0, (SPF_ir_typ_e)sc->art_tag_typ, sc->tag_vereinigung);
            wb_selbst_felder(b, payload, dt, 0);
            break;
        case SPF_DATENTYP_ART_VARIANTE:
            if (!dt->variante.ist_nische)
            {
                SEM_datentyp_t* kennzahl = dt->variante.tag_typ;
                wb_selbst_n64(host, sc->symbol_kennzahl_größe,
                    (n64)spf_ir_typ_byte_größe(wb_selbst_variante_tag_typ(dt)));
                wb_selbst_bool(host, sc->symbol_kennzahl_vorzeichen,
                    kennzahl == NULL || !sem_datentyp_ist_vorzeichenlos(kennzahl));
            }
            wb_selbst_tag(art, 0, (SPF_ir_typ_e)sc->art_tag_typ, sc->tag_variante);
            wb_selbst_einträge(b, payload, dt);
            break;
        case SPF_DATENTYP_ART_ROUTINE:
            wb_selbst_tag(art, 0, (SPF_ir_typ_e)sc->art_tag_typ, sc->tag_routinentyp);
            wb_selbst_signatur(b, payload, dt, NULL);
            break;
        case SPF_DATENTYP_ART_DYN:
            wb_selbst_tag(art, 0, (SPF_ir_typ_e)sc->art_tag_typ, sc->tag_dyn);
            wb_selbst_n64(payload, sc->art_dyn_vertrag, wb_selbst_typ(b, dt->dyn.vertrag));
            break;
        default:
            break;
    }
    return e->vm_adr;
}

static n64
wb_selbst_modul_symbol(wb_selbst_bauer_t* b, BIS_text_t schlüssel, SYN_asb_t* asb, SEM_zone_t* zone)
{
    if (asb == NULL || zone == NULL)
    {
        return 0;
    }
    w32 neu = false;
    wb_symbol_eintrag_t* e = wb_selbst_suchen_oder_anlegen(b, schlüssel, &neu);
    if (e == NULL)
    {
        return 0;
    }
    if (!neu && e->runde >= b->bank->semantik_runde)
    {
        return e->vm_adr;
    }
    e->runde = b->bank->semantik_runde;

    const SPF_selbst_schema_t* sc = b->sc;
    BIS_speicher_t* sp = b->bank->bau_speicher;
    wb_selbst_text_schreiben(b, e->host + sc->symbol_name, wb_selbst_modul_name(sp, asb->dateiname));
    n8* art = e->host + sc->symbol_art;
    wb_selbst_tag(art, 0, (SPF_ir_typ_e)sc->art_tag_typ, sc->tag_modul);

    BIS_Feld(n64) symbole = bis_feld_zgr(sp, sizeof(n64));
    for (g32 i = 0; i < bis_feld_anzahl(asb->anweisungen); ++i)
    {
        SYN_knoten_t* anw = bis_feld_zgr_element(asb->anweisungen, i);
        if (anw == NULL || anw->art != AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }
        SYN_knoten_t* k = anw->anweisung->deklaration.deklaration;
        if (k == NULL || (k->art != AST_KNOTEN_DEKLARATION_SCHABLONE &&
            k->art != AST_KNOTEN_DEKLARATION_VEREINIGUNG &&
            k->art != AST_KNOTEN_DEKLARATION_VARIANTE &&
            k->art != AST_KNOTEN_DEKLARATION_VERTRAG &&
            k->art != AST_KNOTEN_DEKLARATION_ROUTINE))
        {
            continue;
        }
        SYN_knoten_t* r = k->art == AST_KNOTEN_DEKLARATION_ROUTINE ? k->deklaration->routine.ausdruck : NULL;
        if (r != NULL && r->ausdruck != NULL && r->ausdruck->routine.eingebaut != SYN_EINGEBAUT_KEINE)
        {
            continue;
        }
        SEM_symbol_t* sym = k->deklaration->symbol;
        BIS_text_t name = bis_text("");
        if (bis_feld_anzahl(k->deklaration->namen) > 0)
        {
            SYN_knoten_t* nk = bis_feld_zgr_element(k->deklaration->namen, 0);
            if (nk != NULL && nk->ausdruck != NULL)
            {
                name = SynAusdr_Text(nk).wert;
            }
        }
        if (sym == NULL && name.größe > 0)
        {
            sym = spf_sem_zone_symbol_suchen(zone, name, false);
        }
        if (sym == NULL || sym->datentyp == NULL)
        {
            continue;
        }
        n64 adr = 0;
        if (sym->datentyp->ist_generisch_vorlage || bis_feld_anzahl(k->deklaration->generik_parameter) > 0)
        {
            adr = wb_selbst_generisch(b, wb_selbst_ort_schlüssel(sp, "G:", k, sym->name, k), sym->name, k);
        }
        else if (sym->art == SYM_ROUTINE)
        {
            adr = wb_selbst_routine(b, wb_selbst_ort_schlüssel(sp, "R:", k, sym->name, sym),
                wb_selbst_kurzname(sp, sym->name), sym->datentyp, k);
        }
        else
        {
            adr = wb_selbst_typ(b, sym->datentyp);
        }
        if (adr != 0)
        {
            bis_feld_zgr_hinzufügen(sp, &symbole, &adr);
        }
    }

    g32 s_anz = bis_feld_anzahl(symbole);
    if (s_anz > 0)
    {
        n64* liste = sp->Anfordern(sp, (g64)s_anz * (g64)sizeof(n64));
        for (g32 i = 0; i < s_anz; ++i)
        {
            liste[i] = *(n64*)bis_feld_zgr_element(symbole, i);
        }
        wb_selbst_verweisliste(b, art + sc->art_payload, liste, s_anz);
    }
    return e->vm_adr;
}

// Materialisiert eine gemeldete Deklaration; liefert 0 ohne Schema, setzt `*bereits_gemeldet` bei Wiederholung
static n64
wb_selbst_deklaration_bauen(
    SPF_werkbank_t* bank, const SPF_ereignis_t* ereignis, w32* bereits_gemeldet)
{
    *bereits_gemeldet = false;
    if (bank->sicht == NULL || bank->sicht->selbst_schema == NULL || !bank->sicht->selbst_schema->gültig)
    {
        return 0;
    }
    wb_selbst_bauer_t b = {
        .bank = bank,
        .sicht = bank->sicht,
        .sc = bank->sicht->selbst_schema,
        .semantik = ereignis->deklaration.semantik,
        .module = bank->module_speicher,
    };
    BIS_speicher_t* sp = bank->bau_speicher;
    SYN_knoten_t* k = ereignis->deklaration.knoten;
    SEM_symbol_t* sym = ereignis->deklaration.symbol;
    SEM_datentyp_t* dt = ereignis->deklaration.datentyp;
    BIS_text_t name = ereignis->deklaration.name;
    BIS_text_t voller = sym != NULL ? sym->name : name;

    BIS_text_t dekl_schlüssel = bis_text("");
    n64 adr = 0;
    if (ereignis->deklaration.generisch)
    {
        dekl_schlüssel = wb_selbst_ort_schlüssel(sp, "G:", k, voller, k != NULL ? (void*)k : (void*)sym);
        adr = wb_selbst_generisch(&b, dekl_schlüssel, wb_selbst_kurzname(sp, name), k);
    }
    else if (ereignis->deklaration.ist_methode || (sym != NULL && sym->art == SYM_ROUTINE))
    {
        dekl_schlüssel = wb_selbst_ort_schlüssel(sp, "R:", k, voller, sym != NULL ? (void*)sym : (void*)k);
        adr = wb_selbst_routine(&b, dekl_schlüssel, wb_selbst_kurzname(sp, name), dt, k);
    }
    else
    {
        dekl_schlüssel = wb_selbst_typ_text(sp, sem_datentyp_voll(dt), true, 0);
        adr = wb_selbst_typ(&b, dt);
    }

    if (adr == 0)
    {
        return 0;
    }
    if (bank->gemeldete_deklarationen == NULL)
    {
        bank->gemeldete_deklarationen = bis_tabelle_erstellen(sp);
        bis_tabelle_init(sp, bank->gemeldete_deklarationen, 256);
    }
    if (bis_tabelle_suchen(bank->gemeldete_deklarationen, dekl_schlüssel) != NULL)
    {
        *bereits_gemeldet = true;
        return adr;
    }
    bis_tabelle_setzen(sp, bank->gemeldete_deklarationen, dekl_schlüssel, (void*)(uintptr_t)adr);
    bis_sf_hinzufügen(sp, &bank->deklarationen, adr);
    return adr;
}

// Baut eine Sicht `[]*Selbst/Symbol` im VM-Speicherbereich der Werkbank und liefert die Adresse des Verbunds
static w32
wb_selbst_sicht_ergebnis(
    SPF_werkbank_t* bank, SPF_vm_sicht_t* sicht, const n64* adressen, g64 anzahl, n64* ergebnis)
{
    wb_selbst_bauer_t b = { .bank = bank, .sicht = sicht };
    n64 kopf_adr = 0;
    n8* kopf = wb_selbst_speicher(&b, 16, 8, &kopf_adr);
    if (kopf == NULL)
    {
        return false;
    }
    wb_selbst_verweisliste(&b, kopf, adressen, anzahl);
    *ergebnis = kopf_adr;
    return true;
}

static w32
wb_selbst_deklarationen_abfragen(SPF_werkbank_t* bank, SPF_vm_sicht_t* sicht, n64* ergebnis)
{
    n64 anzahl = bis_sf_anzahl(&bank->deklarationen);
    n64* liste = NULL;
    if (anzahl > 0 && bank->bau_speicher != NULL)
    {
        liste = bank->bau_speicher->Anfordern(bank->bau_speicher, (g64)anzahl * (g64)sizeof(n64));
        for (n64 i = 0; i < anzahl; ++i)
        {
            liste[i] = bis_sf_wert(&bank->deklarationen, i);
        }
    }
    return wb_selbst_sicht_ergebnis(bank, sicht, liste, (g64)anzahl, ergebnis);
}

static w32
wb_selbst_module_abfragen(SPF_werkbank_t* bank, SPF_vm_sicht_t* sicht, n64* ergebnis)
{
    if (bank->bau_speicher == NULL || sicht->selbst_schema == NULL || !sicht->selbst_schema->gültig)
    {
        return wb_selbst_sicht_ergebnis(bank, sicht, NULL, 0, ergebnis);
    }
    wb_selbst_bauer_t b = {
        .bank = bank,
        .sicht = sicht,
        .sc = sicht->selbst_schema,
        .semantik = bank->haupt_semantik,
        .module = bank->module_speicher,
    };
    BIS_speicher_t* sp = bank->bau_speicher;
    BIS_Feld(n64) liste = bis_feld_zgr(sp, sizeof(n64));

    if (bank->haupt_semantik != NULL && bank->haupt_semantik->asb != NULL && bank->haupt_semantik->global != NULL)
    {
        n64 haupt = wb_selbst_modul_symbol(&b, bis_text("M:<haupt>"),
            bank->haupt_semantik->asb, bank->haupt_semantik->global);
        if (haupt != 0)
        {
            bis_feld_zgr_hinzufügen(sp, &liste, &haupt);
        }
    }
    if (bank->module_speicher != NULL)
    {
        for (n64 i = 0; i < bis_sf_anzahl(&bank->module_speicher->module); ++i)
        {
            SPF_modul_t* m = bis_sf_element(&bank->module_speicher->module, i);
            if (m->status != SPF_MODUL_STATUS_GELADEN || m->asb == NULL || m->zone == NULL)
            {
                continue;
            }
            wb_selbst_bauer_t mb = b;
            mb.semantik = m->semantik != NULL ? m->semantik : bank->haupt_semantik;
            BIS_text_t schlüssel = wb_selbst_verbinden(sp, "M:", m->schlüssel, "", bis_text(""));
            n64 adr = wb_selbst_modul_symbol(&mb, schlüssel, m->asb, m->zone);
            if (adr != 0)
            {
                bis_feld_zgr_hinzufügen(sp, &liste, &adr);
            }
        }
    }

    g32 anzahl = bis_feld_anzahl(liste);
    n64* werte = NULL;
    if (anzahl > 0)
    {
        werte = sp->Anfordern(sp, (g64)anzahl * (g64)sizeof(n64));
        for (g32 i = 0; i < anzahl; ++i)
        {
            werte[i] = *(n64*)bis_feld_zgr_element(liste, i);
        }
    }
    return wb_selbst_sicht_ergebnis(bank, sicht, werte, anzahl, ergebnis);
}
