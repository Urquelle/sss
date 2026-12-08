// Fremdschnittstelle (k/ffi.md): Prüft jede Routine eines `fremd`-Blocks gegen die C-ABI.
// Alles, was C nicht genau so versteht, ist hier ein Fehler; spätere Stufen dürfen sich darauf verlassen.

typedef struct SEM_fremd_prüfung_t
{
    BIS_speicher_t* speicher;
    BIS_SegmentFeld(SEM_datentyp_t*) besucht; // bereits geprüfte Schablonen (verkettete Strukturen)
    BIS_SegmentFeld(w32) besucht_schreibbar;
} SEM_fremd_prüfung_t;

static const char* sem_fremd_ziel_prüfen(SEM_fremd_prüfung_t* p, SEM_datentyp_t* dt, w32 schreibbar);

// Variante ohne Nutzdaten mit ausdrücklich genanntem Tag-Typ bis 64 Bit
static w32
sem_fremd_ist_c_variante(SEM_datentyp_t* dt)
{
    if (dt->art != SPF_DATENTYP_ART_VARIANTE || dt->variante.hat_payload || dt->größe > 8)
    {
        return false;
    }
    SYN_knoten_t* dekl = dt->deklaration;
    if (dekl == NULL || dekl->deklaration == NULL)
    {
        return false;
    }
    SYN_knoten_t* ausdruck = dekl->deklaration->variante.ausdruck;
    return ausdruck != NULL && ausdruck->ausdruck != NULL &&
           Spezifizierung_Gültig(ausdruck->ausdruck->variante.tag_typ);
}

// Zeigerziel eines Zeigers prüfen; `schreibbar` gilt, solange C über die Kette schreiben darf
static const char*
sem_fremd_zeiger_prüfen(SEM_fremd_prüfung_t* p, SEM_datentyp_t* zeiger, w32 schreibbar)
{
    if (zeiger->art != SPF_DATENTYP_ART_ZEIGER)
    {
        return "Routinen können noch nicht an C übergeben werden (Callbacks).";
    }
    SEM_datentyp_t* ziel = zeiger->zeiger.basis;
    if (ziel == NULL)
    {
        return "Zeiger ohne Zieltyp.";
    }
    if (ziel->art == SPF_DATENTYP_ART_DYN)
    {
        return "'*dyn' ist kein C-Typ.";
    }
    return sem_fremd_ziel_prüfen(p, ziel, schreibbar && !sem_datentyp_ist_konst(ziel));
}

// Typ, der im Speicher liegt, den C liest (und bei `schreibbar` beschreibt)
static const char*
sem_fremd_ziel_prüfen(SEM_fremd_prüfung_t* p, SEM_datentyp_t* dt, w32 schreibbar)
{
    if (!Datentyp_Gültig(dt))
    {
        return NULL; // bereits gemeldet
    }

    switch (dt->art)
    {
        case SPF_DATENTYP_ART_GANZE_ZAHL:
            return dt->größe <= 8 ? NULL : "128-Bit-Ganzzahlen sind keine C-Typen.";

        case SPF_DATENTYP_ART_DEZIMAL_ZAHL:
            return NULL;

        case SPF_DATENTYP_ART_ZEIGER:
            return sem_fremd_zeiger_prüfen(p, dt, schreibbar);

        case SPF_DATENTYP_ART_FELD:
            if (dt->feld.anzahl < 0)
            {
                return "Eine Folge '[]T' ist kein C-Typ; übergib einen Zeiger '[*]T' und die Länge.";
            }
            return sem_fremd_ziel_prüfen(p, dt->feld.basis, schreibbar && !sem_datentyp_ist_konst(dt->feld.basis));

        case SPF_DATENTYP_ART_VARIANTE:
            if (dt->variante.ist_nische)
            {
                SEM_datentyp_t* zeiger = dt->variante.nische_typ;
                return sem_fremd_zeiger_prüfen(p, zeiger, schreibbar);
            }
            if (!sem_fremd_ist_c_variante(dt))
            {
                return "Nur Varianten ohne Nutzdaten mit festem Tag-Typ (z. B. 'variante(G32)') sind C-Typen.";
            }
            return schreibbar
                ? "C könnte hier unbekannte Variantenwerte schreiben; verwende 'konst' oder eine Ganzzahl."
                : NULL;

        case SPF_DATENTYP_ART_SCHABLONE:
        {
            if (dt->ist_undurchsichtig)
            {
                return NULL;
            }
            n64 anz = bis_sf_anzahl(&p->besucht);
            for (n64 i = 0; i < anz; ++i)
            {
                if (bis_sf_wert(&p->besucht, i) == dt && bis_sf_wert(&p->besucht_schreibbar, i) >= schreibbar)
                {
                    return NULL;
                }
            }
            bis_sf_hinzufügen(p->speicher, &p->besucht, dt);
            bis_sf_hinzufügen(p->speicher, &p->besucht_schreibbar, schreibbar);

            g32 felder = bis_feld_anzahl(dt->schablone.eigenschaften);
            for (g32 i = 0; i < felder; ++i)
            {
                SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
                const char* grund = sem_fremd_ziel_prüfen(
                    p, e->datentyp, schreibbar && !sem_datentyp_ist_konst(e->datentyp));
                if (grund != NULL)
                {
                    return grund;
                }
            }
            return NULL;
        }

        case SPF_DATENTYP_ART_BOOL:
            return "'Bool' ist in SSS 4 Byte groß, C '_Bool' 1 Byte; verwende 'N8' oder 'G32'.";

        case SPF_DATENTYP_ART_TEXT:
            return "'Text' wird nicht umgewandelt; übergib 'text/daten' ('[*]konst N8').";

        default:
            return "Dieser Typ hat keine Entsprechung in C.";
    }
}

// Parameter- oder Rückgabetyp einer fremden Routine (Wertübergabe)
static const char*
sem_fremd_wert_prüfen(SEM_fremd_prüfung_t* p, SEM_datentyp_t* dt, w32 ist_rückgabe)
{
    if (!Datentyp_Gültig(dt))
    {
        return NULL;
    }
    switch (dt->art)
    {
        case SPF_DATENTYP_ART_GANZE_ZAHL:
        case SPF_DATENTYP_ART_DEZIMAL_ZAHL:
        case SPF_DATENTYP_ART_BOOL:
        case SPF_DATENTYP_ART_TEXT:
            return sem_fremd_ziel_prüfen(p, dt, false);

        case SPF_DATENTYP_ART_ZEIGER:
            // Ob C schreiben darf, entscheidet allein 'konst' am Zeigerziel
            return sem_fremd_zeiger_prüfen(p, dt, true);

        case SPF_DATENTYP_ART_VARIANTE:
            if (dt->variante.ist_nische)
            {
                return sem_fremd_zeiger_prüfen(p, dt->variante.nische_typ, true);
            }
            if (ist_rückgabe && sem_fremd_ist_c_variante(dt))
            {
                return "C kann unbekannte Werte liefern; deklariere die Rückgabe als Ganzzahl.";
            }
            return sem_fremd_ziel_prüfen(p, dt, false);

        case SPF_DATENTYP_ART_EINHEIT:
            return ist_rückgabe ? NULL : "'Einheit' ist nur als Rückgabetyp ('void') erlaubt.";

        case SPF_DATENTYP_ART_SCHABLONE:
            return dt->ist_undurchsichtig
                ? NULL // bereits gemeldet
                : "Schablonen werden an C nur per Zeiger übergeben.";

        case SPF_DATENTYP_ART_FELD:
            return "Felder und Folgen werden an C nur per Zeiger übergeben.";

        default:
            return "Dieser Typ hat keine Entsprechung in C.";
    }
}

static void
sem_fremd_melden(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SPF_spanne_t spanne,
    BIS_text_t routine,
    BIS_text_t stelle,
    const char* grund)
{
    char puffer[512];
    int n = snprintf(puffer, sizeof(puffer), "Fremde Routine '%.*s'%s%.*s: %s",
        (int)routine.größe, routine.daten,
        stelle.größe > 0 ? ", " : "",
        (int)stelle.größe, stelle.größe > 0 ? stelle.daten : "",
        grund);
    n64 länge = n < 0 ? 0 : (n >= (int)sizeof(puffer) ? sizeof(puffer) - 1 : (n64)n);
    char* kopie = speicher->Anfordern(speicher, (g64)länge + 1);
    memcpy(kopie, puffer, länge);
    kopie[länge] = '\0';
    spf_diagnostik_melden_fehler_fremd(speicher, semantik->diagnostik, spanne, bis_text(kopie));
}

// Symbolnamen landen unverändert in der Objektdatei
static w32
sem_fremd_symbol_gültig(BIS_text_t symbol)
{
    if (symbol.größe <= 0 || (symbol.größe >= 4 && memcmp(symbol.daten, "sss_", 4) == 0))
    {
        return false;
    }
    for (g32 i = 0; i < symbol.größe; ++i)
    {
        unsigned char c = (unsigned char)symbol.daten[i];
        w32 buchstabe = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_';
        if (!buchstabe && !(i > 0 && c >= '0' && c <= '9'))
        {
            return false;
        }
    }
    return true;
}

static void
sem_fremd_routine_prüfen(BIS_speicher_t* speicher, SEM_t* semantik, Syn_Deklaration* knoten)
{
    SYN_deklaration_t* dekl = knoten->deklaration;
    SYN_knoten_t* name_knoten = bis_feld_zgr_element(dekl->namen, 0);
    BIS_text_t name = SynAusdr_Text(name_knoten).wert;
    BIS_text_t ohne_stelle = bis_text("");

    // Im benannten Bereich hat der Parser die Bibliothek schon zugeordnet
    if (!dekl->ist_fremd_bereich)
    {
        SEM_symbol_t* bibliothek = spf_sem_zone_symbol_suchen(semantik->zone, dekl->fremd_bibliothek, true);
        if (bibliothek == NULL || bibliothek->art != SYM_BIBLIOTHEK)
        {
            sem_fremd_melden(speicher, semantik, knoten->spanne, name, ohne_stelle,
                "Der Name nach 'fremd' muss mit 'Name || #bibliothek »…«.' deklariert sein.");
        }
        else
        {
            dekl->fremd_bibliothek_knoten = bibliothek->knoten;
        }
    }

    if (!sem_fremd_symbol_gültig(dekl->fremd_symbol))
    {
        sem_fremd_melden(speicher, semantik, knoten->spanne, name, ohne_stelle,
            "Der C-Name muss ein ASCII-Bezeichner sein und darf nicht mit 'sss_' beginnen.");
    }
    if (bis_text_ist_gleich(name, bis_text(SSS_HAUPTMETHODE)))
    {
        sem_fremd_melden(speicher, semantik, knoten->spanne, name, ohne_stelle,
            "Die Startroutine braucht einen Rumpf.");
    }

    SEM_symbol_t* symbol = dekl->symbol;
    SYN_knoten_t* routine = dekl->routine.ausdruck;
    if (symbol == NULL || symbol->datentyp == NULL || routine == NULL || routine->ausdruck == NULL)
    {
        return;
    }

    SEM_fremd_prüfung_t p = {.speicher = speicher};
    bis_sf_init(&p.besucht);
    bis_sf_init(&p.besucht_schreibbar);

    BIS_feld_t parameter = routine->ausdruck->routine.parameter;
    g32 anzahl = bis_feld_anzahl(parameter);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_knoten_t* pk = bis_feld_zgr_element(parameter, i);
        SYN_knoten_t* pn = bis_feld_zgr_element(pk->deklaration->namen, 0);
        const char* grund = syn_parameter_ist_variadisch(pk)
            ? "Variadische C-Funktionen werden noch nicht unterstützt."
            : sem_fremd_wert_prüfen(&p, pk->datentyp, false);
        if (grund != NULL)
        {
            sem_fremd_melden(speicher, semantik, pk->spanne, name, SynAusdr_Text(pn).wert, grund);
        }
    }

    SEM_datentyp_t* datentyp = symbol->datentyp;
    if (bis_feld_anzahl(datentyp->routine.rückgaben) > 1)
    {
        sem_fremd_melden(speicher, semantik, knoten->spanne, name, ohne_stelle,
            "C kennt nur einen Rückgabewert.");
    }
    else if (datentyp->routine.rückgabe != NULL)
    {
        const char* grund = sem_fremd_wert_prüfen(&p, datentyp->routine.rückgabe, true);
        if (grund != NULL)
        {
            sem_fremd_melden(speicher, semantik, knoten->spanne, name, bis_text("Rückgabe"), grund);
        }
    }
}

// Der Name landet auf der Linker-Befehlszeile (unter Windows in einer Batchdatei)
static w32
sem_fremd_bibliotheksname_gültig(BIS_text_t name)
{
    if (name.größe <= 0 || name.daten[0] == '-')
    {
        return false;
    }
    for (g32 i = 0; i < name.größe; ++i)
    {
        unsigned char c = (unsigned char)name.daten[i];
        if (c < 32 || strchr("\"%&|<>^!*?'`$;", c) != NULL)
        {
            return false;
        }
    }
    return true;
}

static void
sem_fremd_prüfen(BIS_speicher_t* speicher, SEM_t* semantik)
{
    g32 anzahl = bis_feld_anzahl(semantik->asb->anweisungen);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        if (anweisung->art != AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }
        Syn_Deklaration* knoten = anweisung->anweisung->deklaration.deklaration;
        if (knoten != NULL && knoten->art == AST_KNOTEN_DEKLARATION_BIBLIOTHEK &&
            !sem_fremd_bibliotheksname_gültig(knoten->deklaration->fremd_bibliothek))
        {
            spf_diagnostik_melden_fehler_fremd(speicher, semantik->diagnostik, knoten->spanne,
                bis_text("Ein Bibliotheksname darf nicht mit '-' beginnen und keine Shell-Sonderzeichen enthalten."));
        }
        if (knoten != NULL && knoten->art == AST_KNOTEN_DEKLARATION_ROUTINE && knoten->deklaration->ist_fremd)
        {
            sem_fremd_routine_prüfen(speicher, semantik, knoten);
        }
    }
}
