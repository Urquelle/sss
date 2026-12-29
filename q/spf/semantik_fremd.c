// Fremdschnittstelle (k/ffi.md): Prüft jede Routine eines `fremd`-Blocks gegen die C-ABI.
// Alles, was C nicht genau so versteht, ist hier ein Fehler; spätere Stufen dürfen sich darauf verlassen.

// Höchstzahl der Argumente (feste und variable) eines fremden Aufrufs: so viele Stack-Slots hat das Trampolin
#define SEM_FREMD_ARGUMENTE_MAX 256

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

static w32
sem_datentyp_ist_c_zeiger(const SEM_datentyp_t* dt)
{
    return dt != NULL && dt->art == SPF_DATENTYP_ART_ROUTINE && dt->routine.ist_c;
}

// SSS-Routinentyp (auch als `Option[…]`): an C geht dafür ein Callback
static w32
sem_datentyp_ist_rückruf(const SEM_datentyp_t* dt)
{
    if (dt != NULL && dt->art == SPF_DATENTYP_ART_VARIANTE && dt->variante.ist_nische)
    {
        dt = dt->variante.nische_typ;
    }
    return Datentyp_Gültig(dt) && dt->art == SPF_DATENTYP_ART_ROUTINE && !dt->routine.ist_c;
}

// Zeigerziel eines Zeigers prüfen; `schreibbar` gilt, solange C über die Kette schreiben darf
static const char*
sem_fremd_zeiger_prüfen(SEM_fremd_prüfung_t* p, SEM_datentyp_t* zeiger, w32 schreibbar)
{
    if (sem_datentyp_ist_c_zeiger(zeiger))
    {
        return NULL;
    }
    if (zeiger->art != SPF_DATENTYP_ART_ZEIGER)
    {
        return "Eine Routine geht nur direkt als Parameter an C (Callback), nicht hinter einem Zeiger oder in einer Schablone.";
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
    return sem_fremd_ziel_prüfen(p, ziel, schreibbar);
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
            return sem_fremd_ziel_prüfen(p, dt->feld.basis, schreibbar);

        case SPF_DATENTYP_ART_BÜNDEL:
            // Bahnen einer Maske, die weder ganz 0 noch ganz 1 sind, gibt es in SSS nicht
            return dt->bündel.ist_maske
                ? "Eine 'Maske' ist kein C-Typ; übergib ihre 'Bits()' oder ein Bündel."
                : NULL;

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
                ? "C könnte hier unbekannte Variantenwerte schreiben; verwende eine Ganzzahl."
                : NULL;

        case SPF_DATENTYP_ART_SCHABLONE:
        case SPF_DATENTYP_ART_VEREINIGUNG:
        {
            if (dt->ist_undurchsichtig)
            {
                return NULL;
            }
            dt->ist_c_sichtbar = true;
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
                const char* grund = sem_fremd_ziel_prüfen(p, e->datentyp, schreibbar);
                if (grund != NULL)
                {
                    return grund;
                }
            }
            return NULL;
        }

        case SPF_DATENTYP_ART_ROUTINE:
            return dt->routine.ist_c
                ? NULL
                : "Eine Routine geht nur direkt als Parameter an C (Callback), nicht hinter einem Zeiger oder in einer "
                  "Schablone; dort steht 'fremd (…)'.";

        case SPF_DATENTYP_ART_BOOL:
            return "'Bool' ist in SSS 4 Byte groß, C '_Bool' 1 Byte; verwende 'N8' oder 'G32'.";

        case SPF_DATENTYP_ART_TEXT:
            return "'Text' wird nicht umgewandelt; übergib 'text/daten' ('[*]N8').";

        case SPF_DATENTYP_ART_CODE:
            return "'Code' gibt es nur beim Erstellen.";

        default:
            return "Dieser Typ hat keine Entsprechung in C.";
    }
}

static const char* sem_fremd_callback_signatur_prüfen(SEM_fremd_prüfung_t* p, SEM_datentyp_t* dt);

// Eine zurückgegebene Schablone darf keine Variante mit festem Tag-Typ als Wertfeld enthalten (k/ffi.md 4.3, 5.4)
static const char*
sem_fremd_rückgabe_varianten_prüfen(SEM_datentyp_t* dt)
{
    if (!Datentyp_Gültig(dt))
    {
        return NULL;
    }
    switch (dt->art)
    {
        case SPF_DATENTYP_ART_VARIANTE:
            return dt->variante.ist_nische
                ? NULL
                : "C kann unbekannte Werte liefern; die zurückgegebene Schablone darf keine Variante als Feld haben, "
                  "verwende eine Ganzzahl.";

        case SPF_DATENTYP_ART_FELD:
            return sem_fremd_rückgabe_varianten_prüfen(dt->feld.basis);

        case SPF_DATENTYP_ART_SCHABLONE:
        case SPF_DATENTYP_ART_VEREINIGUNG:
        {
            if (dt->ist_undurchsichtig)
            {
                return NULL;
            }
            g32 felder = bis_feld_anzahl(dt->schablone.eigenschaften);
            for (g32 i = 0; i < felder; ++i)
            {
                SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
                const char* grund = sem_fremd_rückgabe_varianten_prüfen(e->datentyp);
                if (grund != NULL)
                {
                    return grund;
                }
            }
            return NULL;
        }

        default:
            return NULL; // Zeiger: C schreibt hier nichts, was SSS als Wert liest
    }
}

// Obergrenze der Stapelplätze (je 8 Byte), die ein Wert in einem fremden Aufruf belegt: eine Schablone
// zählt mit ihrer Größe, alles andere als ein Platz. Das gilt für beide ABIs (Win64 braucht höchstens einen).
static g64
sem_fremd_plätze(SEM_datentyp_t* dt)
{
    if (Datentyp_Gültig(dt) &&
        (dt->art == SPF_DATENTYP_ART_SCHABLONE || dt->art == SPF_DATENTYP_ART_VEREINIGUNG) &&
        !dt->ist_undurchsichtig && dt->größe > 8)
    {
        return (dt->größe + 7) / 8;
    }
    return 1;
}

// Liegt in diesem Wert ein Bündel? Dann bräuchte die Wertübergabe eine eigene Einordnung (k/bündel.md 5)
static w32
sem_fremd_hat_bündel(SEM_datentyp_t* dt)
{
    dt = sem_datentyp_voll(dt);
    while (dt != NULL && dt->art == SPF_DATENTYP_ART_FELD && dt->feld.anzahl >= 0)
    {
        dt = sem_datentyp_voll(dt->feld.basis);
    }
    if (dt == NULL || (dt->art != SPF_DATENTYP_ART_SCHABLONE && dt->art != SPF_DATENTYP_ART_VEREINIGUNG))
    {
        return dt != NULL && dt->art == SPF_DATENTYP_ART_BÜNDEL;
    }
    for (g32 i = 0; i < bis_feld_anzahl(dt->schablone.eigenschaften); ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
        if (sem_fremd_hat_bündel(e->datentyp))
        {
            return true;
        }
    }
    return false;
}

#define SEM_FREMD_BÜNDEL "Bündel werden an C nur per Zeiger übergeben."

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
        case SPF_DATENTYP_ART_CODE:
            return sem_fremd_ziel_prüfen(p, dt, false);

        case SPF_DATENTYP_ART_ZEIGER:
            // C darf durch jeden Zeiger schreiben
            return sem_fremd_zeiger_prüfen(p, dt, true);

        case SPF_DATENTYP_ART_VARIANTE:
            if (dt->variante.ist_nische)
            {
                SEM_datentyp_t* nische = dt->variante.nische_typ;
                if (sem_datentyp_ist_rückruf(nische))
                {
                    return ist_rückgabe
                        ? "C kann keine Routine liefern; ein Funktionszeiger aus C hat den Typ 'fremd (…)'."
                        : sem_fremd_callback_signatur_prüfen(p, nische);
                }
                return sem_fremd_zeiger_prüfen(p, nische, true);
            }
            if (ist_rückgabe && sem_fremd_ist_c_variante(dt))
            {
                return "C kann unbekannte Werte liefern; deklariere die Rückgabe als Ganzzahl.";
            }
            return sem_fremd_ziel_prüfen(p, dt, false);

        case SPF_DATENTYP_ART_EINHEIT:
            return ist_rückgabe ? NULL : "'Einheit' ist nur als Rückgabetyp ('void') erlaubt.";

        case SPF_DATENTYP_ART_SCHABLONE:
        case SPF_DATENTYP_ART_VEREINIGUNG:
        {
            // Als Wert (k/ffi.md 5.4): gleiche Feldregeln wie hinter '*', leer ist kein C-Typ,
            // und in einer Rückgabe darf C keine Varianten als Feld schreiben
            if (dt->ist_undurchsichtig)
            {
                return NULL; // bereits gemeldet
            }
            if (bis_feld_anzahl(dt->schablone.eigenschaften) == 0)
            {
                return dt->art == SPF_DATENTYP_ART_VEREINIGUNG
                    ? "Eine leere Vereinigung ist kein C-Typ."
                    : "Eine leere Schablone ist kein C-Typ.";
            }
            if (sem_fremd_hat_bündel(dt))
            {
                return SEM_FREMD_BÜNDEL;
            }
            const char* grund = sem_fremd_ziel_prüfen(p, dt, false);
            if (grund == NULL && ist_rückgabe)
            {
                grund = sem_fremd_rückgabe_varianten_prüfen(dt);
            }
            return grund;
        }

        case SPF_DATENTYP_ART_FELD:
            return "Felder und Folgen werden an C nur per Zeiger übergeben.";

        case SPF_DATENTYP_ART_BÜNDEL:
            return SEM_FREMD_BÜNDEL;

        case SPF_DATENTYP_ART_ROUTINE:
            if (dt->routine.ist_c)
            {
                return NULL;
            }
            return ist_rückgabe
                ? "C kann keine Routine liefern; ein Funktionszeiger aus C hat den Typ 'fremd (…)'."
                : sem_fremd_callback_signatur_prüfen(p, dt);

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

// --- Callbacks: C ruft SSS (k/ffi.md 5.5) ---

static const char* sem_fremd_wert_prüfen(SEM_fremd_prüfung_t* p, SEM_datentyp_t* dt, w32 ist_rückgabe);

static w32
sem_fremd_ist_wert_schablone_cb(SEM_datentyp_t* dt)
{
    return dt != NULL &&
           (dt->art == SPF_DATENTYP_ART_SCHABLONE || dt->art == SPF_DATENTYP_ART_VEREINIGUNG) &&
           !dt->ist_undurchsichtig;
}

// Routinentyp als Parameter einer fremden Routine: ein C-Funktionszeiger. Die Argumente des Callbacks
// kommen von C (Regeln wie für Ergebnisse von C), sein Ergebnis geht an C (Regeln wie für Argumente).
static const char*
sem_fremd_callback_signatur_prüfen(SEM_fremd_prüfung_t* p, SEM_datentyp_t* dt)
{
    if (bis_feld_anzahl(dt->routine.rückgaben) > 1)
    {
        return "Ein Callback hat höchstens einen Rückgabewert.";
    }
    for (g32 i = 0; i < bis_feld_anzahl(dt->routine.parameter); ++i)
    {
        SEM_datentyp_t* pt = *(SEM_datentyp_t**)bis_feld_zgr_element(dt->routine.parameter, i);
        if (!Datentyp_Gültig(pt))
        {
            continue;
        }
        if (pt->art == SPF_DATENTYP_ART_EINHEIT)
        {
            return "Ein Callback-Parameter darf nicht 'Einheit' sein.";
        }
        if (pt->art == SPF_DATENTYP_ART_ROUTINE && !pt->routine.ist_c)
        {
            return "Ein Callback darf keine Routine als Parameter haben.";
        }
        if (sem_fremd_ist_wert_schablone_cb(pt))
        {
            return "Eine Schablone als Wert in einem Callback oder Export wird noch nicht unterstützt; übergib einen Zeiger.";
        }
        const char* grund = sem_fremd_wert_prüfen(p, pt, true);
        if (grund != NULL)
        {
            return grund;
        }
    }
    SEM_datentyp_t* rt = dt->routine.rückgabe;
    if (Datentyp_Gültig(rt) && rt->art != SPF_DATENTYP_ART_EINHEIT)
    {
        if (rt->art == SPF_DATENTYP_ART_ROUTINE && !rt->routine.ist_c)
        {
            return "Ein Callback darf keine Routine zurückgeben.";
        }
        if (sem_fremd_ist_wert_schablone_cb(rt))
        {
            return "Eine Schablone als Wert in einem Callback oder Export wird noch nicht unterstützt; übergib einen Zeiger.";
        }
        return sem_fremd_wert_prüfen(p, rt, false);
    }
    return NULL;
}

// Argument für einen Routinentyp-Parameter: eine benannte Routine der obersten Ebene oder ein Lambda, bei `Option[…]` auch
// `/Nichts` oder `/Etwas(Routine)`. `parameter` ist der Parametertyp der fremden Routine.
static void
sem_fremd_callback_argument_prüfen(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* argument, SEM_datentyp_t* parameter, BIS_text_t routine)
{
    w32 ist_option = parameter->art == SPF_DATENTYP_ART_VARIANTE;
    if (ist_option && (argument->symbol == semantik->typen.symbol_nichts ||
                       (argument->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ &&
                        bis_text_ist_gleich(argument->ausdruck->variante_kurz.name, bis_text("Nichts")))))
    {
        return;
    }
    SYN_knoten_t* benannt = argument;
    if (ist_option && argument->art == AST_KNOTEN_AUSDRUCK_AUFRUF && argument->ausdruck->aufruf.basis != NULL &&
        argument->ausdruck->aufruf.basis->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ &&
        bis_feld_anzahl(argument->ausdruck->aufruf.argumente) == 1)
    {
        benannt = bis_feld_zgr_element(argument->ausdruck->aufruf.argumente, 0);
    }

    const char* grund = NULL;
    SEM_symbol_t* symbol = benannt->symbol;
    if (sem_lambda_symbol(benannt) != NULL)
    {
        return;
    }
    if ((benannt->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER && benannt->art != AST_KNOTEN_AUSDRUCK_EIGENSCHAFT) ||
        !Symbol_Gültig(symbol) || symbol->art != SYM_ROUTINE)
    {
        grund = "Als Callback geht nur eine benannte Routine oder ein Lambda, keine Variable und kein Routinenwert.";
    }
    else if (symbol->knoten != NULL && symbol->knoten->deklaration != NULL)
    {
        SYN_deklaration_t* dekl = symbol->knoten->deklaration;
        SYN_knoten_t* r = dekl->routine.ausdruck;
        if (dekl->ist_fremd)
        {
            grund = "Eine fremde Routine kann noch nicht als Callback an C gehen.";
        }
        else if (r != NULL && r->ausdruck != NULL && r->ausdruck->routine.ist_methode)
        {
            grund = "Eine Methode kann nicht als Callback an C gehen.";
        }
        else if ((symbol->datentyp != NULL && symbol->datentyp->ist_generisch_vorlage) ||
                 bis_feld_anzahl(dekl->generik_parameter) > 0)
        {
            grund = "Eine generische Routine kann nicht als Callback an C gehen.";
        }
    }
    if (grund != NULL)
    {
        sem_fremd_melden(speicher, semantik, argument->spanne, routine, bis_text("Callback"), grund);
    }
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
            sem_verweis(semantik, dekl->fremd_bibliothek_spanne, bibliothek);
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
        if (syn_parameter_ist_c_variadisch(pk))
        {
            continue; // 'name | ...' (k/ffi.md 5.3); die Argumente prüft der Aufruf
        }
        const char* grund = syn_parameter_ist_variadisch(pk)
            ? "'..T' ist kein C-Typ; variadische C-Funktionen deklarierst du mit 'name | ...'."
            : sem_fremd_wert_prüfen(&p, pk->datentyp, false);
        if (grund != NULL)
        {
            sem_fremd_melden(speicher, semantik, pk->spanne, name, SynAusdr_Text(pn).wert, grund);
        }
    }

    SEM_datentyp_t* datentyp = symbol->datentyp;
    g64 plätze = 0;
    for (g32 i = 0; i < bis_feld_anzahl(datentyp->routine.parameter); ++i)
    {
        plätze += sem_fremd_plätze(*(SEM_datentyp_t**)bis_feld_zgr_element(datentyp->routine.parameter, i));
    }
    if (plätze > SEM_FREMD_ARGUMENTE_MAX)
    {
        sem_fremd_melden(speicher, semantik, knoten->spanne, name, ohne_stelle,
            "Zu viele Argumente (höchstens 256 Stack-Plätze).");
    }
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

// Typ einer noch generischen Vorlage: ihn prüft erst die Ausprägung
static w32
sem_fremd_ist_offen(const SEM_datentyp_t* dt)
{
    while (dt != NULL)
    {
        if (dt->art == SPF_DATENTYP_ART_ZEIGER)
        {
            dt = dt->zeiger.basis;
        }
        else if (dt->art == SPF_DATENTYP_ART_FELD)
        {
            dt = dt->feld.basis;
        }
        else
        {
            return dt->art == SPF_DATENTYP_ART_GENERIK_PARAM;
        }
    }
    return false;
}

// Signaturen `fremd (…) -> R` (k/ffi.md 5.7): dieselben Typregeln wie bei `fremd`-Routinen, ohne SSS-Routinen
static void
sem_fremd_c_signaturen_prüfen(BIS_speicher_t* speicher, SEM_t* semantik)
{
    for (g32 i = 0; i < bis_feld_anzahl(semantik->c_signaturen); ++i)
    {
        SEM_c_signatur_t* s = bis_feld_zgr_element(semantik->c_signaturen, i);
        SEM_datentyp_t* dt = s->datentyp;
        SEM_fremd_prüfung_t p = {.speicher = speicher};
        bis_sf_init(&p.besucht);
        bis_sf_init(&p.besucht_schreibbar);

        const char* grund = sem_routine_rückgaben_anzahl(dt) > 1
            ? "Eine C-Funktion hat höchstens einen Rückgabewert." : NULL;
        g64 plätze = 0;
        g32 anzahl = bis_feld_anzahl(dt->routine.parameter);
        for (g32 k = 0; k < anzahl && grund == NULL; ++k)
        {
            SEM_datentyp_t* pt = *(SEM_datentyp_t**)bis_feld_zgr_element(dt->routine.parameter, k);
            if (!Datentyp_Gültig(pt) || sem_fremd_ist_offen(pt))
            {
                continue;
            }
            plätze += sem_fremd_plätze(pt);
            grund = sem_datentyp_ist_rückruf(pt)
                ? "Eine SSS-Routine kann nicht an einen C-Funktionszeiger gehen."
                : sem_fremd_wert_prüfen(&p, pt, false);
        }
        SEM_datentyp_t* rt = dt->routine.rückgabe;
        if (grund == NULL && Datentyp_Gültig(rt) && !sem_fremd_ist_offen(rt))
        {
            grund = sem_fremd_wert_prüfen(&p, rt, true);
        }
        if (grund == NULL && plätze > SEM_FREMD_ARGUMENTE_MAX)
        {
            grund = "Zu viele Argumente (höchstens 256 Stack-Plätze).";
        }
        if (grund != NULL)
        {
            char puffer[512];
            snprintf(puffer, sizeof(puffer), "'fremd (…)': %s", grund);
            g64 länge = (g64)strlen(puffer);
            char* kopie = speicher->Anfordern(speicher, länge + 1);
            memcpy(kopie, puffer, (size_t)länge + 1);
            spf_diagnostik_melden_fehler_fremd(speicher, semantik->diagnostik, s->spanne, bis_text(kopie));
        }
    }
}

static void
sem_fremd_prüfen(BIS_speicher_t* speicher, SEM_t* semantik)
{
    sem_fremd_c_signaturen_prüfen(speicher, semantik);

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

// --- Variadische C-Funktionen (k/ffi.md 5.3) ---

// C-Standardpromotion eines variablen Arguments: G8/G16 → G32, N8/N16 → N32, D32 → D64
SEM_datentyp_t*
sem_fremd_c_promotion(SEM_t* semantik, SEM_datentyp_t* dt)
{
    if (!Datentyp_Gültig(dt))
    {
        return dt;
    }
    if (dt->art == SPF_DATENTYP_ART_GANZE_ZAHL && dt->größe < 4)
    {
        return sem_datentyp_ist_vorzeichenlos(dt) ? semantik->typen.n32 : semantik->typen.g32;
    }
    if (dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL && dt->größe == 4)
    {
        return semantik->typen.dez64;
    }
    return dt;
}

// Typ eines variablen Arguments prüfen; meldet bei Fehlern und liefert false
static w32
sem_fremd_variadisch_typ_prüfen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SPF_spanne_t spanne,
    BIS_text_t routine,
    SEM_datentyp_t* dt)
{
    if (!Datentyp_Gültig(dt))
    {
        return false;
    }
    SEM_fremd_prüfung_t p = {.speicher = speicher};
    bis_sf_init(&p.besucht);
    bis_sf_init(&p.besucht_schreibbar);
    const char* grund = (dt->art == SPF_DATENTYP_ART_SCHABLONE || dt->art == SPF_DATENTYP_ART_VEREINIGUNG) && !dt->ist_undurchsichtig
        ? "Eine Schablone oder Vereinigung als Wert kann noch nicht als variables Argument übergeben werden; übergib einen Zeiger."
        : sem_fremd_wert_prüfen(&p, dt, false);
    if (grund != NULL)
    {
        sem_fremd_melden(speicher, semantik, spanne, routine, bis_text("variables Argument"), grund);
        return false;
    }
    return true;
}

// Variable Argumente (ab `fest`) eines Aufrufs einer C-variadischen Routine analysieren und prüfen.
// Jedes Argument behält seinen Typ (Literale: G32/G64/D64); die Promotion machen die Backends
// mit `sem_fremd_c_promotion`. Eine Spreizung `..feld` (nur `[N]T`, nur als letztes) bleibt ein
// `AST_KNOTEN_AUSDRUCK_VARIADISCH`-Knoten mit `ist_spreizung` und dem Feldtyp als Datentyp.
static void
sem_fremd_variadisch_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    BIS_Feld(SYN_knoten_t)* argumente,
    g32 fest,
    BIS_text_t routine,
    SEM_datentyp_t* r_dt)
{
    g32 anzahl = bis_feld_anzahl(*argumente);
    g64 slots = 0;
    for (g32 i = 0; i < fest; ++i)
    {
        slots += sem_fremd_plätze(*(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.parameter, i));
    }
    for (g32 i = fest; i < anzahl; ++i)
    {
        SYN_knoten_t* arg = bis_feld_zgr_element(*argumente, i);

        if (arg->art == AST_KNOTEN_AUSDRUCK_VARIADISCH && arg->ausdruck->variadisch.ist_spreizung)
        {
            SYN_knoten_t* folge = bis_feld_zgr_element(arg->ausdruck->variadisch.elemente, 0);
            sem_ausdruck_analysieren(speicher, semantik, folge, NULL);
            arg->ausdruck->variadisch.ist_gepackt = true;
            arg->datentyp = folge->datentyp;
            if (i != anzahl - 1)
            {
                sem_fremd_melden(speicher, semantik, arg->spanne, routine, bis_text("variables Argument"),
                    "Die Spreizung '..feld' muss das letzte Argument sein.");
                continue;
            }
            if (!Datentyp_Gültig(folge->datentyp))
            {
                continue;
            }
            if (folge->datentyp->art != SPF_DATENTYP_ART_FELD || folge->datentyp->feld.anzahl < 0)
            {
                sem_fremd_melden(speicher, semantik, arg->spanne, routine, bis_text("variables Argument"),
                    "Gespreizt werden nur Felder fester Länge '[N]T'; eine Folge oder ein '..T'-Parameter hat eine Länge zur Laufzeit.");
                continue;
            }
            slots += folge->datentyp->feld.anzahl;
            sem_fremd_variadisch_typ_prüfen(speicher, semantik, arg->spanne, routine, folge->datentyp->feld.basis);
            continue;
        }

        sem_ausdruck_analysieren(speicher, semantik, arg, NULL);
        SEM_datentyp_t* dt = arg->datentyp;
        if (Datentyp_Gültig(dt) && (dt->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0)
        {
            // Literal ohne eigenen Typ: Ganzzahl G32 (zu groß: G64), Kommazahl D64
            SEM_datentyp_t* konkret = dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL
                ? semantik->typen.dez64
                : sem_typ_konkretisieren(semantik, dt);
            if (konkret != dt)
            {
                sem_ausdruck_analysieren(speicher, semantik, arg, konkret);
            }
            dt = arg->datentyp;
        }
        sem_fremd_variadisch_typ_prüfen(speicher, semantik, arg->spanne, routine, dt);
        slots += 1;
    }

    if (slots > SEM_FREMD_ARGUMENTE_MAX && anzahl > fest)
    {
        SYN_knoten_t* erstes = bis_feld_zgr_element(*argumente, fest);
        sem_fremd_melden(speicher, semantik, erstes->spanne, routine, bis_text("variable Argumente"),
            "Zu viele Argumente (höchstens 256 Stack-Plätze).");
    }
}

// --- Export als C-Bibliothek (k/ffi.md 5.6): `#export` hinter der Signatur einer Routine mit Rumpf ---

static void
sem_export_melden(
    BIS_speicher_t* speicher, SEM_t* semantik, SPF_spanne_t spanne, BIS_text_t routine, const char* grund)
{
    char puffer[512];
    int n = snprintf(puffer, sizeof(puffer), "Export '%.*s': %s", (int)routine.größe, routine.daten, grund);
    n64 länge = n < 0 ? 0 : (n >= (int)sizeof(puffer) ? sizeof(puffer) - 1 : (n64)n);
    char* kopie = speicher->Anfordern(speicher, (g64)länge + 1);
    memcpy(kopie, puffer, länge);
    kopie[länge] = '\0';
    spf_diagnostik_melden_fehler_fremd(speicher, semantik->diagnostik, spanne, bis_text(kopie));
}

typedef struct SEM_export_eintrag_t
{
    BIS_text_t c_name;
    BIS_text_t name;
    SPF_spanne_t spanne;
    SEM_datentyp_t* signatur; // NULL: schon als Fehler gemeldet
} SEM_export_eintrag_t;

// Kommt `dt` bei C so an wie `soll` aus spf_erweiterung_rückrufe? Eigene Namen für die Typen der Schnittstelle gehen,
// ihre Namen untereinander zu vertauschen nicht
static w32
sem_export_typ_passt(const SEM_datentyp_t* dt, const char* soll)
{
    if (!Datentyp_Gültig(dt))
    {
        return true; // gemeldet
    }
    if (soll == NULL)
    {
        return dt->art == SPF_DATENTYP_ART_EINHEIT;
    }
    if (strcmp(soll, "N32") == 0 || strcmp(soll, "G64") == 0)
    {
        return dt->art == SPF_DATENTYP_ART_GANZE_ZAHL && dt->größe == (soll[0] == 'N' ? 4 : 8);
    }
    if (dt->art == SPF_DATENTYP_ART_VARIANTE && dt->variante.ist_nische)
    {
        dt = dt->variante.nische_typ;
    }
    if (dt == NULL || dt->art != SPF_DATENTYP_ART_ZEIGER)
    {
        return false;
    }
    const SEM_symbol_t* ziel = dt->zeiger.basis != NULL ? dt->zeiger.basis->symbol : NULL;
    static const char* const namen[] = { "Erstellertabelle", "Lauf", "CText", "Knoten" };
    for (size_t i = 0; ziel != NULL && i < sizeof(namen) / sizeof(namen[0]); ++i)
    {
        if (bis_text_ist_gleich(ziel->name, bis_text((char*)namen[i])))
        {
            const char* stern = strchr(soll, '*') + 1;
            size_t länge = strlen(namen[i]);
            return strncmp(stern, namen[i], länge) == 0 && (stern[länge] == '\0' || stern[länge] == ']');
        }
    }
    return true;
}

// Ein Export einer Erweiterung des Erstellers (k/extensions.md): Der Ersteller sucht ihn nach dem Namen und ruft ihn mit
// der Signatur aus erw/sss_erweiterung.h. Beides prüft beim Laden niemand mehr
static void
sem_export_erweiterung_prüfen(BIS_speicher_t* speicher, SEM_t* semantik, const SEM_export_eintrag_t* e)
{
    static const char vorsatz[] = "erweiterung_";
    if (e->c_name.größe < (g64)sizeof(vorsatz) - 1 || memcmp(e->c_name.daten, vorsatz, sizeof(vorsatz) - 1) != 0)
    {
        return;
    }
    const SPF_erweiterung_rückruf_t* soll = spf_erweiterung_rückruf(e->c_name);
    char puffer[768];
    size_t n = 0;
#define ANHÄNGEN(...)                                                           \
    do                                                                          \
    {                                                                           \
        int neu = snprintf(puffer + n, sizeof(puffer) - n, __VA_ARGS__);        \
        n = neu < 0 || n + (size_t)neu >= sizeof(puffer) ? sizeof(puffer) - 1 : n + (size_t)neu; \
    } while (0)
    if (soll == NULL)
    {
        ANHÄNGEN("Export '%.*s': Der Ersteller kennt »%.*s« nicht und ruft es nie. Bekannt sind",
            (int)(e->name.größe < 120 ? e->name.größe : 120), e->name.daten,
            (int)(e->c_name.größe < 120 ? e->c_name.größe : 120), e->c_name.daten);
        for (const SPF_erweiterung_rückruf_t* r = spf_erweiterung_rückrufe; r->name != NULL; ++r)
        {
            ANHÄNGEN("%s %s", r == spf_erweiterung_rückrufe ? "" : ",", r->name);
        }
        ANHÄNGEN(".");
        spf_diagnostik_melden_warnung(speicher, semantik->diagnostik, e->spanne,
            sem_texte_verbinden(speicher, bis_text(puffer), bis_text("")), SPF_FEHLER_KENNUNG_ERWEITERUNG);
        return;
    }
    if (e->signatur == NULL)
    {
        return;
    }
    g32 anzahl = 0;
    w32 passt = sem_export_typ_passt(e->signatur->routine.rückgabe, soll->rückgabe);
    for (; soll->parameter[anzahl] != NULL; ++anzahl)
    {
        passt = passt && anzahl < bis_feld_anzahl(e->signatur->routine.parameter) &&
            sem_export_typ_passt(
                *(SEM_datentyp_t**)bis_feld_zgr_element(e->signatur->routine.parameter, anzahl), soll->parameter[anzahl]);
    }
    if (passt && anzahl == bis_feld_anzahl(e->signatur->routine.parameter))
    {
        return;
    }
    ANHÄNGEN("Der Ersteller ruft »%s« als (", soll->name);
    for (g32 i = 0; i < anzahl; ++i)
    {
        ANHÄNGEN("%s%s", i > 0 ? "; " : "", soll->parameter[i]);
    }
    ANHÄNGEN(")%s%s; diese Signatur passt nicht dazu.", soll->rückgabe != NULL ? " -> " : "",
        soll->rückgabe != NULL ? soll->rückgabe : "");
#undef ANHÄNGEN
    sem_export_melden(speicher, semantik, e->spanne, e->name, puffer);
}

// Prüft jede Routine der obersten Ebene mit `#export`: Rumpf, keine Methode, keine Generik, Signatur wie bei
// Callbacks (die Argumente kommen von C), C-Name, keine zwei gleichen C-Namen
static void
sem_export_prüfen(BIS_speicher_t* speicher, SEM_t* semantik)
{
    BIS_SegmentFeld(SEM_export_eintrag_t) bekannt;
    bis_sf_init(&bekannt);
    w32 ist_erweiterung = false;

    g32 anzahl = bis_feld_anzahl(semantik->asb->anweisungen);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        if (anweisung->art != AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }
        Syn_Deklaration* knoten = anweisung->anweisung->deklaration.deklaration;
        if (knoten == NULL || knoten->art != AST_KNOTEN_DEKLARATION_ROUTINE || knoten->deklaration == NULL)
        {
            continue;
        }
        SYN_deklaration_t* dekl = knoten->deklaration;
        SYN_knoten_t* routine = dekl->routine.ausdruck;
        if (routine == NULL || routine->ausdruck == NULL || !routine->ausdruck->routine.ist_export)
        {
            continue;
        }

        SYN_knoten_t* name_knoten = bis_feld_zgr_element(dekl->namen, 0);
        BIS_text_t name = SynAusdr_Text(name_knoten).wert;
        SPF_spanne_t spanne = routine->ausdruck->routine.export_spanne;
        BIS_text_t c_name = routine->ausdruck->routine.export_name.größe > 0 ? routine->ausdruck->routine.export_name : name;

        const char* grund = NULL;
        SYN_ausdruck_t* r = routine->ausdruck;
        if (dekl->ist_fremd)
        {
            grund = "Eine fremde Routine hat keinen Rumpf und kann nicht exportiert werden.";
        }
        else if (r->routine.rumpf == NULL || r->routine.rumpf->art == AST_KNOTEN_ANWEISUNG_UNGÜLTIG)
        {
            grund = "'#export' braucht eine Routine mit Rumpf.";
        }
        else if (r->routine.ist_methode)
        {
            grund = "Eine Methode kann nicht exportiert werden.";
        }
        else if (bis_feld_anzahl(dekl->generik_parameter) > 0 || bis_feld_anzahl(r->routine.generik_parameter) > 0)
        {
            grund = "Eine generische Routine kann nicht exportiert werden.";
        }
        else if (!sem_fremd_symbol_gültig(c_name))
        {
            grund = "Der C-Name muss ein ASCII-Bezeichner sein und darf nicht mit 'sss_' beginnen.";
        }
        if (grund != NULL)
        {
            sem_export_melden(speicher, semantik, spanne, name, grund);
            continue;
        }

        // Signatur: Argumente kommen von C, das Ergebnis geht an C
        SEM_symbol_t* symbol = dekl->symbol;
        SEM_datentyp_t* signatur = NULL;
        if (symbol != NULL && symbol->datentyp != NULL && symbol->datentyp->art == SPF_DATENTYP_ART_ROUTINE)
        {
            SEM_fremd_prüfung_t p = {.speicher = speicher};
            bis_sf_init(&p.besucht);
            bis_sf_init(&p.besucht_schreibbar);
            BIS_feld_t parameter = r->routine.parameter;
            for (g32 k = 0; k < bis_feld_anzahl(parameter); ++k)
            {
                if (syn_parameter_ist_variadisch(bis_feld_zgr_element(parameter, k)))
                {
                    sem_export_melden(speicher, semantik, spanne, name,
                        "Ein variadischer Parameter '..T' kann nicht exportiert werden; übergib einen Zeiger und die Länge.");
                    grund = "";
                }
            }
            if (grund == NULL)
            {
                grund = sem_fremd_callback_signatur_prüfen(&p, symbol->datentyp);
                if (grund != NULL)
                {
                    sem_export_melden(speicher, semantik, spanne, name, grund);
                }
            }
            signatur = grund == NULL ? symbol->datentyp : NULL;
        }

        // Zwei Exports mit demselben C-Namen
        for (n64 k = 0; k < bis_sf_anzahl(&bekannt); ++k)
        {
            SEM_export_eintrag_t e = bis_sf_wert(&bekannt, k);
            if (bis_text_ist_gleich(e.c_name, c_name))
            {
                sem_export_melden(speicher, semantik, spanne, name, "Der C-Name ist schon für einen anderen Export vergeben.");
                break;
            }
        }
        SEM_export_eintrag_t neu = {.c_name = c_name, .name = name, .spanne = spanne, .signatur = signatur};
        bis_sf_hinzufügen(speicher, &bekannt, neu);
        ist_erweiterung = ist_erweiterung || spf_erweiterung_rückruf(c_name) != NULL;
    }

    // Ohne einen einzigen bekannten Namen ist es nur eine Bibliothek, deren Namen zufällig so beginnen
    for (n64 k = 0; ist_erweiterung && k < bis_sf_anzahl(&bekannt); ++k)
    {
        sem_export_erweiterung_prüfen(speicher, semantik, bis_sf_element(&bekannt, k));
    }
}
