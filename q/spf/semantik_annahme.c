// Warnung bei Aufrufen mit Wirkung in `annahme(…)` (sss-ydg, sss-v16): In »schnell« und »klein« entfällt der
// ganze Ausdruck. Maßstab ist, was die gerufene Routine tut, samt allem, was sie selbst ruft: Schreibt sie durch
// einen ihrer Parameter, in eine globale Variable oder auf die Ausgabe? Wer nur liest, darf in `annahme` stehen.
//
// Die Analyse läuft am Ende der Semantik über den beschrifteten AST, nur für Routinen, die von einem `annahme`
// aus erreichbar sind. Über die Reihenfolge der Anweisungen weiß sie nichts. Speicher zerfällt für sie in
// Bereiche: je Parameter der, auf den er zeigt, und der dahinter, dazu einer für alles Globale. Was nur in
// eigenen lokalen Variablen landet, hat keinen Bereich und damit keine Wirkung.
//
// Nicht zu sehen ist, was hinter `fremd` und Routinenwerten steckt. Dort gilt die Signatur: Ein Zeiger oder
// eine Sicht erlaubt zu schreiben. Bei `*dyn` zählen die bekannten `impl` des Vertrags.
// Wird von semantik.c eingebunden.

#define SEM_WK_GLOBAL       (1ULL << 63)
#define SEM_WK_PARAMETER    31 // mit eigenen Bereichen; alle weiteren zählen als global
#define SEM_WK_TYP_TIEFE    8

// Was ein Wert an Zeigern enthält: wohin sie zeigen, und was von dort aus erreichbar ist
typedef struct SEM_wk_wert_t
{
    n64 ziel;
    n64 inhalt;
} SEM_wk_wert_t;

typedef struct SEM_wirkung_t
{
    SYN_knoten_t* deklaration;
    n64 schreibt;           // Bereiche
    SEM_wk_wert_t rückgabe;
    w32 ungewiss;           // ruft etwas mit Zeigern, dessen Rumpf nicht zu sehen ist (offener Typparameter)
    w32 legt_ab;            // schreibt dabei auch Zeiger, nicht nur Zahlen
} SEM_wirkung_t;

typedef struct SEM_wk_variable_t
{
    SEM_symbol_t* symbol;
    SEM_wk_wert_t wert;
    w32 hat_adresse; // jemand nahm ihre Adresse: `abgelegt` kann auch in ihr stehen
} SEM_wk_variable_t;

typedef struct SEM_wk_t
{
    BIS_speicher_t* speicher;
    SEM_t* semantik;
    BIS_tabelle_t* nach_deklaration;
    BIS_Feld(SEM_wirkung_t) wirkungen;
    w32 geändert; // eine Wirkung oder die Liste wuchs

    // Die gelesene Routine; NULL im Ausdruck eines `annahme`. Dort gilt jede Variable als global, weil auch
    // Schreiben in eine lokale Variable der umgebenden Routine eine Wirkung ist
    SEM_wirkung_t* aktuell;
    BIS_Feld(SEM_wk_variable_t) variablen;
    SEM_wk_wert_t abgelegt; // Zeiger, die über einen Zeiger abgelegt wurden: jeder Speicher kann sie enthalten
    SEM_wk_wert_t weichen;  // Werte aller Arme mit Block
    w32 variablen_geändert;

    w32 melden;
    w32 ist_definition;
} SEM_wk_t;

static SEM_wk_wert_t wk_wert(SEM_wk_t* wk, SYN_knoten_t* k);
static SEM_wk_wert_t wk_wert_roh(SEM_wk_t* wk, SYN_knoten_t* k);
static SEM_wk_wert_t wk_ort(SEM_wk_t* wk, SYN_knoten_t* k);
static void wk_ausdruck(SEM_wk_t* wk, SYN_knoten_t* k);
static void wk_anweisung(SEM_wk_t* wk, SYN_knoten_t* k);

// --- Typen --------------------------------------------------------------------------------------

// Maßstab, wo kein Rumpf zu sehen ist
static w32
sem_typ_erlaubt_schreiben(SEM_datentyp_t* typ, g32 tiefe)
{
    if (typ == NULL || tiefe > 2)
    {
        return false;
    }
    switch (typ->art)
    {
        case SPF_DATENTYP_ART_ZEIGER:
            return true;
        case SPF_DATENTYP_ART_FELD:
            // nur Sichten `[]T`; ein Feld fester Größe wird als Kopie übergeben
            return typ->feld.anzahl < 0;
        case SPF_DATENTYP_ART_VARIANTE:
        {
            // `Option[*T]` und ähnliche
            g32 anzahl = bis_feld_anzahl(typ->generik_typ_args);
            for (g32 i = 0; i < anzahl; ++i)
            {
                SEM_datentyp_t* argument = *(SEM_datentyp_t**)bis_feld_zgr_element(typ->generik_typ_args, i);
                if (sem_typ_erlaubt_schreiben(argument, tiefe + 1))
                {
                    return true;
                }
            }
            return false;
        }
        default:
            return false;
    }
}

// Kann ein Wert dieses Typs einen Zeiger enthalten? Im Zweifel ja.
static w32
wk_trägt_zeiger(SEM_datentyp_t* typ, g32 tiefe)
{
    typ = sem_datentyp_voll(typ);
    if (!Datentyp_Gültig(typ) || tiefe > SEM_WK_TYP_TIEFE)
    {
        return true;
    }
    switch (typ->art)
    {
        case SPF_DATENTYP_ART_GANZE_ZAHL:
        case SPF_DATENTYP_ART_DEZIMAL_ZAHL:
        case SPF_DATENTYP_ART_BOOL:
        case SPF_DATENTYP_ART_AUFZÄHLUNG:
        case SPF_DATENTYP_ART_EINHEIT:
        case SPF_DATENTYP_ART_ROUTINE:
            return false;
        case SPF_DATENTYP_ART_FELD:
            return typ->feld.anzahl < 0 || wk_trägt_zeiger(typ->feld.basis, tiefe + 1);
        case SPF_DATENTYP_ART_SCHABLONE:
        case SPF_DATENTYP_ART_VEREINIGUNG:
            for (g32 i = 0; i < bis_feld_anzahl(typ->schablone.eigenschaften); ++i)
            {
                SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(typ->schablone.eigenschaften, i);
                if (wk_trägt_zeiger(e->datentyp, tiefe + 1))
                {
                    return true;
                }
            }
            return false;
        case SPF_DATENTYP_ART_VARIANTE:
            for (g32 i = 0; i < bis_feld_anzahl(typ->variante.einträge); ++i)
            {
                SEM_datentyp_variante_eintrag_t* e = bis_feld_zgr_element(typ->variante.einträge, i);
                if ((e->einzel_typ != NULL && wk_trägt_zeiger(e->einzel_typ, tiefe + 1)) ||
                    (e->felder_schablone != NULL && wk_trägt_zeiger(e->felder_schablone, tiefe + 1)))
                {
                    return true;
                }
                for (g32 t = 0; t < bis_feld_anzahl(e->tupel_typen); ++t)
                {
                    if (wk_trägt_zeiger(*(SEM_datentyp_t**)bis_feld_zgr_element(e->tupel_typen, t), tiefe + 1))
                    {
                        return true;
                    }
                }
            }
            return false;
        default:
            return true;
    }
}

static w32
wk_ist_zeiger(const SYN_knoten_t* k)
{
    return k != NULL && k->datentyp != NULL && k->datentyp->art == SPF_DATENTYP_ART_ZEIGER;
}

// `[]T` und `Text`: ein Zeiger samt Länge
static w32
wk_ist_sicht(const SYN_knoten_t* k)
{
    return k != NULL && k->datentyp != NULL && (k->datentyp->art == SPF_DATENTYP_ART_TEXT ||
        (k->datentyp->art == SPF_DATENTYP_ART_FELD && k->datentyp->feld.anzahl < 0));
}

// --- Werte und Bereiche -------------------------------------------------------------------------

static SEM_wk_wert_t
wk_parameter(g32 nr)
{
    if (nr >= SEM_WK_PARAMETER)
    {
        return (SEM_wk_wert_t){ SEM_WK_GLOBAL, SEM_WK_GLOBAL };
    }
    return (SEM_wk_wert_t){ 1ULL << (2 * nr), 1ULL << (2 * nr + 1) };
}

static SEM_wk_wert_t
wk_vereint(SEM_wk_wert_t a, SEM_wk_wert_t b)
{
    return (SEM_wk_wert_t){ a.ziel | b.ziel, a.inhalt | b.inhalt };
}

// Nimmt `neu` in `*alt` auf; wahr, wenn etwas dazukam
static w32
wk_aufnehmen(SEM_wk_wert_t* alt, SEM_wk_wert_t neu)
{
    SEM_wk_wert_t erg = wk_vereint(*alt, neu);
    w32 anders = erg.ziel != alt->ziel || erg.inhalt != alt->inhalt;
    *alt = erg;
    return anders;
}

// Was an der Stelle steht, auf die `zeiger` zeigt
static SEM_wk_wert_t
wk_laden(const SEM_wk_t* wk, SEM_wk_wert_t zeiger)
{
    return wk_vereint((SEM_wk_wert_t){ zeiger.inhalt, zeiger.inhalt }, wk->abgelegt);
}

// Adresse einer eigenen Variablen mit diesem Wert
static SEM_wk_wert_t
wk_adresse(SEM_wk_wert_t wert)
{
    return (SEM_wk_wert_t){ 0, wert.ziel | wert.inhalt };
}

// Global wirken genügt: mehr kann über die Routine nicht herauskommen
static w32
wk_ist_satt(const SEM_wk_t* wk)
{
    return wk->aktuell != NULL && (wk->aktuell->schreibt & SEM_WK_GLOBAL) != 0;
}

static SEM_wk_variable_t*
wk_variable_suchen(SEM_wk_t* wk, const SEM_symbol_t* symbol)
{
    for (g32 i = bis_feld_anzahl(wk->variablen) - 1; symbol != NULL && i >= 0; --i)
    {
        SEM_wk_variable_t* v = bis_feld_zgr_element(wk->variablen, i);
        if (v->symbol == symbol)
        {
            return v;
        }
    }
    return NULL;
}

static void
wk_variable_setzen(SEM_wk_t* wk, SEM_symbol_t* symbol, SEM_wk_wert_t wert)
{
    if (symbol == NULL)
    {
        return;
    }
    if (!wk_trägt_zeiger(symbol->datentyp, 0))
    {
        wert = (SEM_wk_wert_t){0};
    }
    SEM_wk_variable_t* v = wk_variable_suchen(wk, symbol);
    if (v == NULL)
    {
        SEM_wk_variable_t neu = { .symbol = symbol };
        v = bis_feld_zgr_hinzufügen(wk->speicher, &wk->variablen, &neu);
        wk->variablen_geändert = true;
    }
    wk->variablen_geändert = wk_aufnehmen(&v->wert, wert) || wk->variablen_geändert;
}

static w32
wk_ist_konstante(const SEM_symbol_t* symbol)
{
    return symbol != NULL && symbol->art != SYM_VARIABLE &&
        !(symbol->art == SYM_KONSTANTE && (symbol->ist_laufelement || symbol->ist_parameter)) && !symbol->ist_umgebung;
}

// --- Wirkungen ----------------------------------------------------------------------------------

static SEM_wirkung_t*
wk_wirkung(SEM_wk_t* wk, SYN_knoten_t* deklaration)
{
    if (deklaration == NULL || deklaration->art != AST_KNOTEN_DEKLARATION_ROUTINE)
    {
        return NULL;
    }
    BIS_text_t suche = { .daten = (void*)&deklaration, .größe = (g64)sizeof(deklaration) };
    SEM_wirkung_t* erg = bis_tabelle_suchen(wk->nach_deklaration, suche);
    if (erg == NULL)
    {
        SEM_wirkung_t neu = { .deklaration = deklaration };
        erg = bis_feld_zgr_hinzufügen(wk->speicher, &wk->wirkungen, &neu);
        BIS_text_t schlüssel = { .daten = (void*)&erg->deklaration, .größe = (g64)sizeof(erg->deklaration) };
        bis_tabelle_setzen(wk->speicher, wk->nach_deklaration, schlüssel, erg);
        wk->geändert = true;
    }
    return erg;
}

static void
sem_annahme_melden(SEM_wk_t* wk, const SYN_knoten_t* knoten, BIS_text_t name)
{
    BIS_speicher_t* speicher = wk->speicher;
    SPF_diagnostik_t* diagnostik = wk->semantik->diagnostik;
    // Definitionsprüfung und Ausprägungen sehen dieselbe Stelle mehrfach
    g32 meldungen = bis_feld_anzahl(diagnostik->meldungen);
    for (g32 i = 0; i < meldungen; ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(diagnostik->meldungen, i);
        if (m != NULL && m->fehler != NULL && m->fehler->kennung == SPF_FEHLER_KENNUNG_ANNAHME_WIRKUNG &&
            m->spanne.von.versatz == knoten->spanne.von.versatz &&
            m->spanne.bis.versatz == knoten->spanne.bis.versatz &&
            bis_text_ist_gleich(m->spanne.von.quelldatei, knoten->spanne.von.quelldatei))
        {
            return;
        }
    }

    // Nur der letzte Teil: »Tabelle[Text;G32]::MitIndex[Text]::Index« heißt »Index«
    for (g64 i = name.größe - 1; i > 0; --i)
    {
        if (name.daten[i] == ':' && name.daten[i - 1] == ':')
        {
            name = (BIS_text_t){ .daten = name.daten + i + 1, .größe = name.größe - i - 1 };
            break;
        }
    }
    if (name.größe == 0 || name.daten[0] == '$')
    {
        name = bis_text("diese Routine");
    }
    for (g64 i = 0; i < name.größe; ++i)
    {
        if (name.daten[i] == '@') // »Lambda@datei:zeile«: die Stelle steht schon in der Meldung
        {
            name.größe = i;
        }
    }
    char puffer[512];
    snprintf(puffer, sizeof(puffer),
        "»%.*s« kann schreiben, aber in »--modus schnell« und »klein« entfällt annahme(…) samt Aufruf. "
        "Das Ergebnis vorher binden: erg |= …. annahme(erg …).",
        (int)(name.größe < 160 ? name.größe : 160), name.daten);
    g64 länge = (g64)strlen(puffer);
    char* meldung = speicher->Anfordern(speicher, länge + 1);
    memcpy(meldung, puffer, (size_t)länge + 1);
    spf_diagnostik_melden_warnung(
        speicher, diagnostik, knoten->spanne, bis_text(meldung), SPF_FEHLER_KENNUNG_ANNAHME_WIRKUNG);
}

// Die gelesene Routine schreibt in `bereiche`
static void
wk_schreiben(SEM_wk_t* wk, n64 bereiche, w32 ungewiss, const SYN_knoten_t* knoten, BIS_text_t name)
{
    if (wk->aktuell == NULL)
    {
        if (wk->melden && (bereiche != 0 || (ungewiss && !wk->ist_definition)))
        {
            sem_annahme_melden(wk, knoten, name);
        }
        return;
    }
    if ((bereiche & ~wk->aktuell->schreibt) != 0 || (ungewiss && !wk->aktuell->ungewiss))
    {
        wk->aktuell->schreibt |= bereiche;
        wk->aktuell->ungewiss |= ungewiss;
        wk->geändert = true;
    }
}

// Ein Zeiger landet in Speicher, der nicht über den Namen einer eigenen Variablen erreicht wird
static void
wk_ablegen(SEM_wk_t* wk, SEM_wk_wert_t wert)
{
    if (wert.ziel == 0 && wert.inhalt == 0)
    {
        return;
    }
    wk->variablen_geändert = wk_aufnehmen(&wk->abgelegt, wert) || wk->variablen_geändert;
    if (wk->aktuell != NULL && !wk->aktuell->legt_ab)
    {
        wk->aktuell->legt_ab = true;
        wk->geändert = true;
    }
}

typedef struct SEM_wk_ruf_t
{
    const SYN_knoten_t* knoten;
    BIS_text_t name;
    SEM_wk_wert_t argumente[SEM_WK_PARAMETER];
    g32 anzahl;
    SEM_wk_wert_t alle; // auch die über SEM_WK_PARAMETER hinaus
    w32 wirken;         // unwahr: nur nach der Rückgabe gefragt
} SEM_wk_ruf_t;

static void
wk_argument(SEM_wk_ruf_t* ruf, SEM_wk_wert_t wert)
{
    if (ruf->anzahl < SEM_WK_PARAMETER)
    {
        ruf->argumente[ruf->anzahl] = wert;
    }
    ruf->anzahl += 1;
    ruf->alle = wk_vereint(ruf->alle, wert);
}

// Bereiche der gerufenen Routine in denen der rufenden
static n64
wk_einsetzen(const SEM_wk_ruf_t* ruf, n64 bereiche)
{
    n64 erg = bereiche & SEM_WK_GLOBAL;
    for (g32 i = 0; i < ruf->anzahl && i < SEM_WK_PARAMETER; ++i)
    {
        SEM_wk_wert_t p = wk_parameter(i);
        erg |= (bereiche & p.ziel) != 0 ? ruf->argumente[i].ziel : 0;
        erg |= (bereiche & p.inhalt) != 0 ? ruf->argumente[i].inhalt : 0;
    }
    return erg;
}

static SEM_wk_wert_t
wk_rufen(SEM_wk_t* wk, const SEM_wk_ruf_t* ruf, const SEM_wirkung_t* wirkung)
{
    if (ruf->wirken)
    {
        wk_schreiben(wk, wk_einsetzen(ruf, wirkung->schreibt), wirkung->ungewiss, ruf->knoten, ruf->name);
        if (wirkung->legt_ab)
        {
            wk_ablegen(wk, ruf->alle);
        }
    }
    return (SEM_wk_wert_t){
        wk_einsetzen(ruf, wirkung->rückgabe.ziel),
        wk_einsetzen(ruf, wirkung->rückgabe.inhalt),
    };
}

// Bereiche, in die eine Routine nach ihrer Signatur schreiben darf
static n64
wk_nach_signatur(const SEM_datentyp_t* routine)
{
    n64 erg = 0;
    if (routine == NULL || routine->art != SPF_DATENTYP_ART_ROUTINE)
    {
        return 0;
    }
    for (g32 i = 0; i < bis_feld_anzahl(routine->routine.parameter); ++i)
    {
        if (sem_typ_erlaubt_schreiben(*(SEM_datentyp_t**)bis_feld_zgr_element(routine->routine.parameter, i), 0))
        {
            SEM_wk_wert_t p = wk_parameter(i);
            erg |= p.ziel | p.inhalt;
        }
    }
    return erg;
}

// Ruf ohne sichtbaren Rumpf. `offen`: Eine Ausprägung wird ihn zeigen, bis dahin ist nichts bewiesen
static SEM_wk_wert_t
wk_rufen_nach_signatur(SEM_wk_t* wk, const SEM_wk_ruf_t* ruf, const SEM_datentyp_t* typ, w32 offen)
{
    n64 schreibt = wk_nach_signatur(typ);
    SEM_wirkung_t wirkung = {
        .schreibt = offen ? 0 : schreibt,
        .ungewiss = offen && schreibt != 0,
        .legt_ab = schreibt != 0,
    };
    (void)wk_rufen(wk, ruf, &wirkung);
    return wk_vereint(ruf->alle, (SEM_wk_wert_t){ SEM_WK_GLOBAL, SEM_WK_GLOBAL });
}

static SEM_wk_wert_t
wk_symbol_rufen(SEM_wk_t* wk, SEM_wk_ruf_t* ruf, const SEM_symbol_t* symbol)
{
    if (ruf->name.größe == 0 && symbol != NULL)
    {
        ruf->name = symbol->name;
    }
    const SEM_wirkung_t* wirkung = symbol != NULL ? wk_wirkung(wk, symbol->knoten) : NULL;
    return wirkung != NULL
        ? wk_rufen(wk, ruf, wirkung)
        : wk_rufen_nach_signatur(wk, ruf, symbol != NULL ? symbol->datentyp : NULL, true);
}

// `d/Methode(…)` auf einem `*dyn V`: jedes bekannte `impl V` kann dahinterstehen
static SEM_wk_wert_t
wk_dyn_rufen(SEM_wk_t* wk, SEM_wk_ruf_t* ruf, const SEM_datentyp_t* vertrag, const SEM_datentyp_t* signatur)
{
    SEM_wk_wert_t erg = {0};
    w32 gefunden = false;
    for (n64 i = 0; vertrag != NULL && i < bis_sf_anzahl(&wk->semantik->impls); ++i)
    {
        SEM_impl_eintrag_t* impl = bis_sf_element(&wk->semantik->impls, i);
        if (impl->ist_generisch_vorlage || impl->verworfen || impl->vertrag_typ != vertrag)
        {
            continue;
        }
        for (n64 m = 0; m < bis_sf_anzahl(&impl->methoden); ++m)
        {
            SEM_impl_methode_t* methode = bis_sf_element(&impl->methoden, m);
            if (methode->symbol != NULL && bis_text_ist_gleich(methode->name, ruf->name))
            {
                erg = wk_vereint(erg, wk_symbol_rufen(wk, ruf, methode->symbol));
                gefunden = true;
                break;
            }
        }
    }
    return gefunden ? erg : wk_rufen_nach_signatur(wk, ruf, signatur, false);
}

// --- Ausdrücke ----------------------------------------------------------------------------------

static SEM_wk_wert_t
wk_kompositum_wert(SEM_wk_t* wk, const SYN_knoten_t* k)
{
    SEM_wk_wert_t erg = {0};
    if (k == NULL || k->art != AST_KNOTEN_AUSDRUCK_KOMPOSITUM)
    {
        return erg;
    }
    for (g32 i = 0; i < bis_feld_anzahl(k->ausdruck->kompositum.eigenschaften); ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(k->ausdruck->kompositum.eigenschaften, i);
        erg = wk_vereint(erg, wk_wert(wk, e->ausdruck));
    }
    return erg;
}

static BIS_text_t
wk_aufruf_name(const SYN_knoten_t* basis)
{
    if (basis != NULL && basis->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT)
    {
        basis = basis->ausdruck->eigenschaft.eigenschaft;
    }
    return basis != NULL && basis->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER ? basis->ausdruck->bezeichner.wert
                                                                         : bis_text("");
}

// Aufruf über eine Variable, einen Parameter, ein Feld oder eine Rückgabe (wie senker_ist_aufruf_über_wert)
static w32
wk_ist_ruf_über_wert(const SYN_knoten_t* k)
{
    const SYN_knoten_t* basis = k->ausdruck->aufruf.basis;
    return basis != NULL && basis->datentyp != NULL && basis->datentyp->art == SPF_DATENTYP_ART_ROUTINE &&
        !k->ausdruck->aufruf.ist_methoden_aufruf && !k->ausdruck->aufruf.ist_dyn_aufruf &&
        k->ausdruck->aufruf.aufgelöste_routine == NULL && k->ausdruck->aufruf.monomorph_name.größe == 0 &&
        (basis->symbol == NULL || (basis->symbol->art != SYM_ROUTINE && basis->symbol->art != SYM_DATENTYP));
}

// Der Ruf selbst, ohne die Rufe in den Argumenten. Liefert, was er zurückgibt.
static SEM_wk_wert_t
wk_aufruf(SEM_wk_t* wk, SYN_knoten_t* k, w32 wirken)
{
    SYN_ausdruck_t* a = k->ausdruck;
    SYN_knoten_t* basis = a->aufruf.basis;
    SEM_wk_ruf_t ruf = { .knoten = k, .name = wk_aufruf_name(basis), .wirken = wirken };

    if (a->aufruf.ist_dyn_aufruf)
    {
        wk_argument(&ruf, wk_wert(wk, a->aufruf.empfänger));
    }
    else if (a->aufruf.ist_methoden_aufruf)
    {
        SEM_wk_wert_t ego = a->aufruf.auto_ref ? wk_ort(wk, a->aufruf.empfänger) : wk_wert(wk, a->aufruf.empfänger);
        wk_argument(&ruf, a->aufruf.auto_deref ? wk_laden(wk, ego) : ego);
    }
    for (g32 i = 0; i < bis_feld_anzahl(a->aufruf.argumente); ++i)
    {
        wk_argument(&ruf, wk_wert(wk, bis_feld_zgr_element(a->aufruf.argumente, i)));
    }

    if (a->aufruf.ist_abonniere)
    {
        SEM_wirkung_t wirkung = { .schreibt = SEM_WK_GLOBAL, .legt_ab = true };
        return wk_rufen(wk, &ruf, &wirkung);
    }
    if (a->aufruf.ist_info || a->aufruf.typ_abfrage != 0)
    {
        return (SEM_wk_wert_t){0};
    }
    if (a->aufruf.ist_dahinter || a->aufruf.dahinter_als != 0 || a->aufruf.ist_umdeuten)
    {
        return ruf.alle;
    }
    if (a->aufruf.ist_dyn_aufruf)
    {
        return wk_dyn_rufen(wk, &ruf, a->aufruf.dyn_vertrag_typ, basis != NULL ? basis->datentyp : NULL);
    }
    if (wk_ist_ruf_über_wert(k))
    {
        return wk_rufen_nach_signatur(wk, &ruf, basis->datentyp, false);
    }
    SEM_symbol_t* symbol = a->aufruf.aufgelöste_routine;
    if (symbol == NULL && basis != NULL && basis->symbol != NULL && basis->symbol->art == SYM_ROUTINE)
    {
        symbol = basis->symbol;
    }
    // Sonst eine Umwandlung wie `N64(x)` oder der Eintrag einer Variante
    return symbol != NULL ? wk_symbol_rufen(wk, &ruf, symbol) : ruf.alle;
}

// `a + b`, `-a` auf einer Schablone
static SEM_wk_wert_t
wk_operator(SEM_wk_t* wk, SYN_knoten_t* k, SEM_symbol_t* methode, SYN_knoten_t* links, SYN_knoten_t* rechts, w32 wirken)
{
    SEM_wk_ruf_t ruf = { .knoten = k, .wirken = wirken };
    SYN_knoten_t* operanden[] = { links, rechts };
    for (g32 i = 0; i < 2 && operanden[i] != NULL; ++i)
    {
        SEM_datentyp_t* p = methode->datentyp != NULL && i < bis_feld_anzahl(methode->datentyp->routine.parameter)
            ? *(SEM_datentyp_t**)bis_feld_zgr_element(methode->datentyp->routine.parameter, i)
            : NULL;
        w32 als_zeiger = p != NULL && p->art == SPF_DATENTYP_ART_ZEIGER && !wk_ist_zeiger(operanden[i]);
        wk_argument(&ruf, als_zeiger ? wk_ort(wk, operanden[i]) : wk_wert(wk, operanden[i]));
    }
    return wk_symbol_rufen(wk, &ruf, methode);
}

// `t[k]` über `MitIndex/Index`: liefert den Zeiger auf das Element
static SEM_wk_wert_t
wk_index_methode(SEM_wk_t* wk, SYN_knoten_t* k, w32 wirken)
{
    SYN_knoten_t* basis = k->ausdruck->index.basis;
    SEM_wk_ruf_t ruf = { .knoten = k, .wirken = wirken };
    wk_argument(&ruf, wk_ist_zeiger(basis) ? wk_wert(wk, basis) : wk_ort(wk, basis));
    wk_argument(&ruf, wk_wert(wk, k->ausdruck->index.index));
    return wk_symbol_rufen(wk, &ruf, k->ausdruck->index.index_methode);
}

// Ort und Wert eines Namens (auch `Modul/name`)
static SEM_wk_wert_t
wk_name(SEM_wk_t* wk, const SEM_symbol_t* symbol, w32 als_ort)
{
    SEM_wk_variable_t* v = wk_variable_suchen(wk, symbol);
    if (v != NULL)
    {
        if (als_ort && !v->hat_adresse)
        {
            v->hat_adresse = true;
            wk->variablen_geändert = true;
        }
        SEM_wk_wert_t wert = v->hat_adresse && wk_trägt_zeiger(symbol->datentyp, 0) ? wk_vereint(v->wert, wk->abgelegt)
                                                                                    : v->wert;
        return als_ort ? wk_adresse(wert) : wert;
    }
    if (symbol == NULL || wk_ist_konstante(symbol))
    {
        return (SEM_wk_wert_t){0};
    }
    return (SEM_wk_wert_t){ SEM_WK_GLOBAL, SEM_WK_GLOBAL };
}

// Die Adresse von `k`; bei einem Zwischenwert die seines eigenen Platzes
static SEM_wk_wert_t
wk_ort(SEM_wk_t* wk, SYN_knoten_t* k)
{
    if (k == NULL || k->ausdruck == NULL)
    {
        return (SEM_wk_wert_t){0};
    }
    SYN_ausdruck_t* a = k->ausdruck;
    switch (k->art)
    {
        case AST_KNOTEN_AUSDRUCK_KLAMMER:
            return wk_ort(wk, a->klammer.ausdruck);
        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
            return wk_name(wk, k->symbol, true);
        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            SYN_knoten_t* basis = a->eigenschaft.basis;
            if (basis != NULL && basis->symbol != NULL &&
                (basis->symbol->art == SYM_MODUL || basis->symbol->art == SYM_DATENTYP))
            {
                return wk_name(wk, k->symbol, true);
            }
            return wk_ist_zeiger(basis) ? wk_wert(wk, basis) : wk_ort(wk, basis);
        }
        case AST_KNOTEN_AUSDRUCK_INDEX:
            if (syn_ist_teilsicht(k))
            {
                break;
            }
            if (a->index.index_methode != NULL)
            {
                return wk_index_methode(wk, k, false);
            }
            return wk_ist_zeiger(a->index.basis) || wk_ist_sicht(a->index.basis) ? wk_wert(wk, a->index.basis)
                                                                                 : wk_ort(wk, a->index.basis);
        case AST_KNOTEN_AUSDRUCK_UNÄR:
            if (a->unär.op == AST_AUSDRUCK_UNÄR_DEREF)
            {
                return wk_wert(wk, a->unär.ausdruck);
            }
            break;
        default:
            break;
    }
    return wk_adresse(wk_wert(wk, k));
}

static SEM_wk_wert_t
wk_wert_roh(SEM_wk_t* wk, SYN_knoten_t* k)
{
    SEM_wk_wert_t erg = {0};
    SYN_ausdruck_t* a = k->ausdruck;
    switch (k->art)
    {
        case AST_KNOTEN_AUSDRUCK_KLAMMER:
            return wk_wert_roh(wk, a->klammer.ausdruck);
        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
            return wk_name(wk, k->symbol, false);
        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            SYN_knoten_t* basis = a->eigenschaft.basis;
            if (basis != NULL && basis->symbol != NULL &&
                (basis->symbol->art == SYM_MODUL || basis->symbol->art == SYM_DATENTYP))
            {
                return wk_name(wk, k->symbol, false);
            }
            SEM_wk_wert_t wert = wk_wert(wk, basis);
            return wk_ist_zeiger(basis) ? wk_laden(wk, wert) : wert;
        }
        case AST_KNOTEN_AUSDRUCK_INDEX:
        {
            if (a->index.index_methode != NULL)
            {
                return wk_laden(wk, wk_index_methode(wk, k, false));
            }
            w32 über_zeiger = wk_ist_zeiger(a->index.basis) || wk_ist_sicht(a->index.basis);
            if (syn_ist_teilsicht(k))
            {
                return über_zeiger ? wk_wert(wk, a->index.basis) : wk_ort(wk, a->index.basis);
            }
            SEM_wk_wert_t wert = wk_wert(wk, a->index.basis);
            return über_zeiger ? wk_laden(wk, wert) : wert;
        }
        case AST_KNOTEN_AUSDRUCK_UNÄR:
            if (a->unär.operator_methode != NULL)
            {
                return wk_operator(wk, k, a->unär.operator_methode, a->unär.ausdruck, NULL, false);
            }
            if (a->unär.op == AST_AUSDRUCK_UNÄR_ADRESSE)
            {
                return wk_ort(wk, a->unär.ausdruck);
            }
            erg = wk_wert(wk, a->unär.ausdruck);
            return a->unär.op == AST_AUSDRUCK_UNÄR_DEREF ? wk_laden(wk, erg) : erg;
        case AST_KNOTEN_AUSDRUCK_BINÄR:
            return a->binär.operator_methode != NULL
                ? wk_operator(wk, k, a->binär.operator_methode, a->binär.links, a->binär.rechts, false)
                : wk_vereint(wk_wert(wk, a->binär.links), wk_wert(wk, a->binär.rechts));
        case AST_KNOTEN_AUSDRUCK_AUFRUF:
            return wk_aufruf(wk, k, false);
        case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
            return wk_kompositum_wert(wk, k);
        case AST_KNOTEN_AUSDRUCK_VARIANTE_KONSTRUKT:
            return wk_kompositum_wert(wk, a->variante_konstrukt.kompositum);
        case AST_KNOTEN_AUSDRUCK_ROUTINE:
            erg = wk_kompositum_wert(wk, a->routine.einfang);
            return a->routine.closure_als_zeiger ? wk_adresse(erg) : erg;
        case AST_KNOTEN_AUSDRUCK_VARIADISCH:
            for (g32 i = 0; i < bis_feld_anzahl(a->variadisch.elemente); ++i)
            {
                erg = wk_vereint(erg, wk_wert(wk, bis_feld_zgr_element(a->variadisch.elemente, i)));
            }
            return a->variadisch.ist_spreizung ? erg : wk_adresse(erg);
        case AST_KNOTEN_AUSDRUCK_ODER_ERGO:
            return wk_wert_roh(wk, a->oder_ergo.ausdruck);
        case AST_KNOTEN_AUSDRUCK_WEICHE:
            erg = wk->weichen;
            for (g32 i = 0; i < bis_feld_anzahl(a->weiche.muster); ++i)
            {
                SYN_muster_t* m = bis_feld_zgr_element(a->weiche.muster, i);
                if (m->anweisung != NULL && m->anweisung->art == AST_KNOTEN_ANWEISUNG_AUSDRUCK)
                {
                    erg = wk_vereint(erg, wk_wert(wk, m->anweisung->anweisung->ausdruck.ausdruck));
                }
            }
            return erg;
        default:
            return erg; // Literale, Typen, `#!` (Erstellungszeit)
    }
}

static SEM_wk_wert_t
wk_wert(SEM_wk_t* wk, SYN_knoten_t* k)
{
    if (k == NULL || k->ausdruck == NULL || (Datentyp_Gültig(k->datentyp) && !wk_trägt_zeiger(k->datentyp, 0)))
    {
        return (SEM_wk_wert_t){0};
    }
    return wk_wert_roh(wk, k);
}

static void
wk_muster(SEM_wk_t* wk, SYN_muster_knoten_t* m, SEM_wk_wert_t wert)
{
    if (m == NULL)
    {
        return;
    }
    wk_variable_setzen(wk, m->symbol, wert);
    switch (m->art)
    {
        case SYN_MUSTER_VARIANTE:
            for (g32 i = 0; i < bis_feld_anzahl(m->variante.positionale); ++i)
            {
                wk_muster(wk, bis_feld_zgr_element(m->variante.positionale, i), wert);
            }
            for (g32 i = 0; i < bis_feld_anzahl(m->variante.felder); ++i)
            {
                wk_muster(wk, ((SYN_muster_feld_t*)bis_feld_zgr_element(m->variante.felder, i))->muster, wert);
            }
            break;
        case SYN_MUSTER_SCHABLONE:
            for (g32 i = 0; i < bis_feld_anzahl(m->schablone.felder); ++i)
            {
                wk_muster(wk, ((SYN_muster_feld_t*)bis_feld_zgr_element(m->schablone.felder, i))->muster, wert);
            }
            break;
        case SYN_MUSTER_TUPEL:
        case SYN_MUSTER_FELD:
            for (g32 i = 0; i < bis_feld_anzahl(m->sammlung.elemente); ++i)
            {
                wk_muster(wk, bis_feld_zgr_element(m->sammlung.elemente, i), wert);
            }
            break;
        case SYN_MUSTER_ODER:
            for (g32 i = 0; i < bis_feld_anzahl(m->oder.alternativen); ++i)
            {
                wk_muster(wk, bis_feld_zgr_element(m->oder.alternativen, i), wert);
            }
            break;
        case SYN_MUSTER_ALS:
            wk_muster(wk, m->als.innen, wert);
            break;
        default:
            break;
    }
}

// Was ein Muster aus `k` binden kann
static SEM_wk_wert_t
wk_muster_wert(SEM_wk_t* wk, SYN_knoten_t* k)
{
    SEM_wk_wert_t erg = wk_wert(wk, k);
    return wk_ist_zeiger(k) ? wk_vereint(erg, wk_laden(wk, erg)) : erg;
}

static void
wk_weiche(SEM_wk_t* wk, SYN_knoten_t* ausdruck, BIS_feld_t arme)
{
    wk_ausdruck(wk, ausdruck);
    SEM_wk_wert_t wert = wk_muster_wert(wk, ausdruck);
    for (g32 i = 0; i < bis_feld_anzahl(arme); ++i)
    {
        SYN_muster_t* m = bis_feld_zgr_element(arme, i);
        wk_muster(wk, m->muster, wert);
        wk_ausdruck(wk, m->wächter);
        wk_anweisung(wk, m->anweisung);
    }
}

// Eine Routine als Wert (Name oder Lambda): Wer sie bekommt, kann sie rufen. Schreibt sie durch ihre
// Parameter, gilt das am Ruf über den Wert schon nach der Signatur.
static void
wk_routine_als_wert(SEM_wk_t* wk, SYN_knoten_t* k)
{
    SEM_symbol_t* symbol = sem_lambda_symbol(k);
    if (symbol == NULL && !k->ist_aufruf_ziel && k->symbol != NULL && k->symbol->art == SYM_ROUTINE)
    {
        symbol = k->symbol;
    }
    const SEM_wirkung_t* wirkung = symbol != NULL ? wk_wirkung(wk, symbol->knoten) : NULL;
    if (wirkung != NULL)
    {
        wk_schreiben(wk, wirkung->schreibt & SEM_WK_GLOBAL, false, k, symbol->name);
    }
}

// Besucht alle Rufe in `k`
static void
wk_ausdruck(SEM_wk_t* wk, SYN_knoten_t* k)
{
    if (k == NULL || k->ausdruck == NULL || wk_ist_satt(wk))
    {
        return;
    }
    SYN_ausdruck_t* a = k->ausdruck;
    switch (k->art)
    {
        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
            wk_routine_als_wert(wk, k);
            break;
        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
            wk_routine_als_wert(wk, k);
            wk_ausdruck(wk, a->eigenschaft.basis);
            break;
        case AST_KNOTEN_AUSDRUCK_KLAMMER:
            wk_ausdruck(wk, a->klammer.ausdruck);
            break;
        case AST_KNOTEN_AUSDRUCK_BINÄR:
            wk_ausdruck(wk, a->binär.links);
            wk_ausdruck(wk, a->binär.rechts);
            if (a->binär.operator_methode != NULL)
            {
                (void)wk_operator(wk, k, a->binär.operator_methode, a->binär.links, a->binär.rechts, true);
            }
            break;
        case AST_KNOTEN_AUSDRUCK_UNÄR:
            wk_ausdruck(wk, a->unär.ausdruck);
            if (a->unär.operator_methode != NULL)
            {
                (void)wk_operator(wk, k, a->unär.operator_methode, a->unär.ausdruck, NULL, true);
            }
            break;
        case AST_KNOTEN_AUSDRUCK_INDEX:
            wk_ausdruck(wk, a->index.basis);
            wk_ausdruck(wk, a->index.index);
            if (a->index.index_methode != NULL)
            {
                (void)wk_index_methode(wk, k, true);
            }
            break;
        case AST_KNOTEN_AUSDRUCK_REIHE:
            wk_ausdruck(wk, a->reihe.min);
            wk_ausdruck(wk, a->reihe.max);
            break;
        case AST_KNOTEN_AUSDRUCK_AUFRUF:
            if (a->aufruf.ist_methoden_aufruf || a->aufruf.ist_dyn_aufruf)
            {
                wk_ausdruck(wk, a->aufruf.empfänger);
            }
            else if (wk_ist_ruf_über_wert(k))
            {
                wk_ausdruck(wk, a->aufruf.basis);
            }
            for (g32 i = 0; i < bis_feld_anzahl(a->aufruf.argumente); ++i)
            {
                wk_ausdruck(wk, bis_feld_zgr_element(a->aufruf.argumente, i));
            }
            (void)wk_aufruf(wk, k, true);
            break;
        case AST_KNOTEN_AUSDRUCK_VARIADISCH:
            for (g32 i = 0; i < bis_feld_anzahl(a->variadisch.elemente); ++i)
            {
                wk_ausdruck(wk, bis_feld_zgr_element(a->variadisch.elemente, i));
            }
            break;
        case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
            for (g32 i = 0; i < bis_feld_anzahl(a->kompositum.eigenschaften); ++i)
            {
                SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(a->kompositum.eigenschaften, i);
                wk_ausdruck(wk, e->ausdruck);
            }
            break;
        case AST_KNOTEN_AUSDRUCK_VARIANTE_KONSTRUKT:
            wk_ausdruck(wk, a->variante_konstrukt.kompositum);
            break;
        case AST_KNOTEN_AUSDRUCK_ROUTINE:
            wk_routine_als_wert(wk, k);
            wk_ausdruck(wk, a->routine.einfang);
            break;
        case AST_KNOTEN_AUSDRUCK_ODER_ERGO:
            wk_ausdruck(wk, a->oder_ergo.ausdruck);
            if (a->oder_ergo.wandle_sym != NULL)
            {
                SEM_wk_ruf_t ruf = { .knoten = k, .wirken = true };
                wk_argument(&ruf, wk_wert_roh(wk, a->oder_ergo.ausdruck));
                (void)wk_symbol_rufen(wk, &ruf, a->oder_ergo.wandle_sym);
            }
            if (wk->aktuell != NULL)
            {
                SEM_wk_wert_t wert = wk_wert_roh(wk, a->oder_ergo.ausdruck);
                wk->geändert = wk_aufnehmen(&wk->aktuell->rückgabe, wert) || wk->geändert;
            }
            break;
        case AST_KNOTEN_AUSDRUCK_WEICHE:
            wk_weiche(wk, a->weiche.ausdruck, a->weiche.muster);
            break;
        default:
            break; // Literale, Typen, `#!` (Erstellungszeit)
    }
}

// --- Anweisungen --------------------------------------------------------------------------------

// Die eigene Variable, zu deren Platz `k` gehört (`x`, `x/a`, `x[i]` bei einem festen Feld), sonst NULL
static SEM_symbol_t*
wk_eigene_variable(SEM_wk_t* wk, const SYN_knoten_t* k)
{
    while (k != NULL && k->ausdruck != NULL)
    {
        const SYN_knoten_t* basis = NULL;
        switch (k->art)
        {
            case AST_KNOTEN_AUSDRUCK_KLAMMER: basis = k->ausdruck->klammer.ausdruck; break;
            case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT: basis = k->ausdruck->eigenschaft.basis; break;
            case AST_KNOTEN_AUSDRUCK_INDEX:
                basis = k->ausdruck->index.index_methode == NULL ? k->ausdruck->index.basis : NULL;
                break;
            case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
                return wk_variable_suchen(wk, k->symbol) != NULL ? k->symbol : NULL;
            default: break;
        }
        // Die Felder `daten` und `länge` einer Sicht gehören zu ihr, ihre Elemente nicht
        if (wk_ist_zeiger(basis) || (k->art == AST_KNOTEN_AUSDRUCK_INDEX && wk_ist_sicht(basis)))
        {
            return NULL;
        }
        k = basis;
    }
    return NULL;
}

static void
wk_zuweisen(SEM_wk_t* wk, SYN_knoten_t* ziel, SEM_wk_wert_t wert)
{
    if (ziel == NULL)
    {
        return;
    }
    SEM_symbol_t* eigene = wk_eigene_variable(wk, ziel);
    if (eigene != NULL)
    {
        wk_variable_setzen(wk, eigene, wert);
        return;
    }
    wk_schreiben(wk, wk_ort(wk, ziel).ziel, false, ziel, bis_text(""));
    wk_ablegen(wk, wert);
}

static void
wk_deklaration(SEM_wk_t* wk, SYN_knoten_t* dekl)
{
    if (dekl == NULL || dekl->art != AST_KNOTEN_DEKLARATION_VARIABLE)
    {
        return;
    }
    SYN_deklaration_t* d = dekl->deklaration;
    wk_ausdruck(wk, d->initialisierung);
    SEM_wk_wert_t wert = wk_wert(wk, d->initialisierung);
    wk_variable_setzen(wk, dekl->symbol, wert);
    for (g32 i = 0; i < bis_feld_anzahl(d->namen); ++i)
    {
        wk_variable_setzen(wk, ((SYN_knoten_t*)bis_feld_zgr_element(d->namen, i))->symbol, wert);
    }
}

static void
wk_für(SEM_wk_t* wk, SYN_anweisung_t* a)
{
    SYN_knoten_t* quelle = a->für.bedingung;
    wk_ausdruck(wk, quelle);
    SEM_wk_wert_t element = wk_wert(wk, quelle);
    if (a->für.iter_nächstes_sym != NULL)
    {
        SEM_wk_wert_t iterator = wk_ist_zeiger(quelle) ? element : wk_ort(wk, quelle);
        if (a->für.iter_start_sym != NULL)
        {
            SEM_wk_ruf_t start = { .knoten = quelle, .wirken = true };
            wk_argument(&start, iterator);
            iterator = wk_adresse(wk_symbol_rufen(wk, &start, a->für.iter_start_sym));
        }
        SEM_wk_ruf_t nächstes = { .knoten = quelle, .wirken = true };
        wk_argument(&nächstes, iterator);
        element = wk_symbol_rufen(wk, &nächstes, a->für.iter_nächstes_sym);
    }
    else if (wk_ist_sicht(quelle) || wk_ist_zeiger(quelle))
    {
        element = wk_laden(wk, element);
    }
    wk_variable_setzen(wk, a->für.laufsymbol, element);
    wk_anweisung(wk, a->für.rumpf);
}

static void
wk_mehrfach_bindung(SEM_wk_t* wk, SYN_anweisung_t* a)
{
    SYN_knoten_t* ausdruck = a->mehrfach_bindung.ausdruck;
    wk_ausdruck(wk, ausdruck);
    // Der Typ des Aufrufs ist nur der seiner ersten Rückgabe
    SEM_wk_wert_t wert = ausdruck != NULL && ausdruck->ausdruck != NULL ? wk_wert_roh(wk, ausdruck) : (SEM_wk_wert_t){0};
    for (g32 i = 0; i < bis_feld_anzahl(a->mehrfach_bindung.ziele); ++i)
    {
        SYN_bindung_ziel_t* ziel = bis_feld_zgr_element(a->mehrfach_bindung.ziele, i);
        if (ziel->ist_platzhalter)
        {
            continue;
        }
        if (ziel->ort != NULL)
        {
            wk_ausdruck(wk, ziel->ort);
            wk_zuweisen(wk, ziel->ort, wert);
        }
        else if (ziel->ist_deklaration || wk_variable_suchen(wk, ziel->symbol) != NULL)
        {
            wk_variable_setzen(wk, ziel->symbol, wert);
        }
        else
        {
            wk_schreiben(wk, SEM_WK_GLOBAL, false, ausdruck, ziel->name);
        }
    }
}

static void
wk_mit_rahmen(SEM_wk_t* wk, SYN_anweisung_t* a)
{
    SYN_knoten_t* ausdruck = a->mit_rahmen.ausdruck;
    wk_ausdruck(wk, ausdruck);
    SEM_wk_wert_t rahmen = wk_wert(wk, ausdruck);
    wk_variable_setzen(wk, a->mit_rahmen.rahmen_symbol, rahmen);
    wk_anweisung(wk, a->mit_rahmen.rumpf);

    SEM_wk_ruf_t ruf = { .knoten = ausdruck, .name = bis_text("Beende"), .wirken = true };
    wk_argument(&ruf, a->mit_rahmen.ist_zeiger || a->mit_rahmen.ist_dyn ? rahmen : wk_adresse(rahmen));
    if (a->mit_rahmen.ist_dyn)
    {
        SEM_datentyp_t* typ = a->mit_rahmen.rahmen_typ;
        w32 ist_dyn = sem_datentyp_ist_dyn_zeiger(typ);
        SEM_wirkung_t wirkung = { .schreibt = wk_parameter(0).ziel | wk_parameter(0).inhalt, .legt_ab = true };
        (void)(ist_dyn && bis_feld_anzahl(typ->zeiger.basis->dyn.vertrag->vertrag.methoden) > 0
            ? wk_dyn_rufen(wk, &ruf, typ->zeiger.basis->dyn.vertrag, NULL)
            : wk_rufen(wk, &ruf, &wirkung));
        return;
    }
    (void)wk_symbol_rufen(wk, &ruf, a->mit_rahmen.beende_sym);
}

static void
wk_anweisung(SEM_wk_t* wk, SYN_knoten_t* k)
{
    if (k == NULL || wk_ist_satt(wk))
    {
        return;
    }
    if (k->kategorie == AST_KNOTEN_KATEGORIE_AUSDRUCK)
    {
        wk_ausdruck(wk, k);
        return;
    }
    SYN_anweisung_t* a = k->anweisung;
    if (a == NULL)
    {
        return;
    }
    switch (k->art)
    {
        case AST_KNOTEN_ANWEISUNG_BLOCK:
            for (g32 i = 0; i < bis_feld_anzahl(a->block.anweisungen); ++i)
            {
                wk_anweisung(wk, bis_feld_zgr_element(a->block.anweisungen, i));
            }
            break;
        case AST_KNOTEN_ANWEISUNG_BEDINGT:
        {
            BIS_feld_t zweig = !a->bedingt.entschieden || a->bedingt.wahr ? a->bedingt.dann : a->bedingt.sonst;
            for (g32 i = 0; !a->bedingt.varianten && i < bis_feld_anzahl(zweig); ++i)
            {
                wk_anweisung(wk, bis_feld_zgr_element(zweig, i));
            }
        } break;
        case AST_KNOTEN_ANWEISUNG_DEKLARATION: wk_deklaration(wk, a->deklaration.deklaration); break;
        case AST_KNOTEN_ANWEISUNG_AUSDRUCK: wk_ausdruck(wk, a->ausdruck.ausdruck); break;
        case AST_KNOTEN_ANWEISUNG_ZUWEISUNG:
            wk_ausdruck(wk, a->zuweisung.rechts);
            wk_ausdruck(wk, a->zuweisung.links);
            wk_zuweisen(wk, a->zuweisung.links, wk_wert(wk, a->zuweisung.rechts));
            break;
        case AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG: wk_mehrfach_bindung(wk, a); break;
        case AST_KNOTEN_ANWEISUNG_WENN:
            wk_ausdruck(wk, a->wenn.bedingung);
            wk_muster(wk, a->wenn.muster, wk_muster_wert(wk, a->wenn.bedingung));
            wk_anweisung(wk, a->wenn.rumpf);
            wk_anweisung(wk, a->wenn.alternative);
            break;
        case AST_KNOTEN_ANWEISUNG_SOLANGE:
            wk_ausdruck(wk, a->solange.bedingung);
            wk_muster(wk, a->solange.muster, wk_muster_wert(wk, a->solange.bedingung));
            wk_anweisung(wk, a->solange.rumpf);
            break;
        case AST_KNOTEN_ANWEISUNG_FÜR: wk_für(wk, a); break;
        case AST_KNOTEN_ANWEISUNG_WEICHE: wk_weiche(wk, a->weiche.ausdruck, a->weiche.muster); break;
        case AST_KNOTEN_ANWEISUNG_RES:
            for (g32 i = -1; i < bis_feld_anzahl(a->res.einträge); ++i)
            {
                SYN_ergo_eintrag_t* e = i >= 0 ? bis_feld_zgr_element(a->res.einträge, i) : NULL;
                SYN_knoten_t* wert = i < 0 ? a->res.ausdruck : (e != NULL && e->ausdruck != a->res.ausdruck ? e->ausdruck : NULL);
                if (wert != NULL && wert->ausdruck != NULL)
                {
                    wk_ausdruck(wk, wert);
                    SEM_wk_wert_t neu = a->res.weiterreichen > 0 ? wk_wert_roh(wk, wert) : wk_wert(wk, wert);
                    if (wk->aktuell != NULL)
                    {
                        wk->geändert = wk_aufnehmen(&wk->aktuell->rückgabe, neu) || wk->geändert;
                    }
                }
            }
            break;
        case AST_KNOTEN_ANWEISUNG_WERT:
            wk_ausdruck(wk, a->wert.ausdruck);
            wk->variablen_geändert =
                wk_aufnehmen(&wk->weichen, wk_wert(wk, a->wert.ausdruck)) || wk->variablen_geändert;
            break;
        case AST_KNOTEN_ANWEISUNG_FINAL: wk_anweisung(wk, a->final.anweisung); break;
        case AST_KNOTEN_ANWEISUNG_AUSGABE:
            wk_ausdruck(wk, a->ausgabe.ausdruck);
            wk_schreiben(wk, SEM_WK_GLOBAL, false, k, bis_text("#ausgabe"));
            break;
        case AST_KNOTEN_ANWEISUNG_MIT:
            wk_ausdruck(wk, a->mit.ziel);
            wk_anweisung(wk, a->mit.versteckte_deklaration);
            break;
        case AST_KNOTEN_ANWEISUNG_SCHIEBE_UMGEBUNG: // gilt nur im Rumpf und ist danach wieder wie vorher
            wk_ausdruck(wk, a->schiebe_umgebung.ausdruck);
            wk_anweisung(wk, a->schiebe_umgebung.rumpf);
            break;
        case AST_KNOTEN_ANWEISUNG_MIT_RAHMEN: wk_mit_rahmen(wk, a); break;
        default:
            break; // auch `annahme`: was darin wirkt, wird dort gemeldet
    }
}

// --- Routinen -----------------------------------------------------------------------------------

// Bekannte C-Funktionen, die durch ihre Zeiger nur lesen; aus der Signatur geht das nicht hervor
static w32
wk_fremd_liest_nur(BIS_text_t name)
{
    static const char* const namen[] = {
        "strlen", "strnlen", "strcmp", "strncmp", "strcoll", "strcasecmp", "strncasecmp", "_stricmp", "_strnicmp",
        "strchr", "strrchr", "strstr", "strspn", "strcspn", "strpbrk", "memcmp", "memchr",
        "wcslen", "wcsnlen", "wcscmp", "wcsncmp", "wcschr", "wcsrchr", "wcsstr", "wmemcmp", "wmemchr",
        "atoi", "atol", "atoll", "atof", "getenv", "lstrlenA", "lstrlenW",
    };
    for (size_t i = 0; i < sizeof(namen) / sizeof(namen[0]); ++i)
    {
        if (bis_text_ist_gleich(name, bis_text((char*)namen[i])))
        {
            return true;
        }
    }
    return false;
}

static n64
wk_eingebaut(g32 eingebaut)
{
    switch (eingebaut)
    {
        case SYN_EINGEBAUT_SPEICHERN:
        case SYN_EINGEBAUT_ADDIEREN:
        case SYN_EINGEBAUT_TAUSCHEN:
        case SYN_EINGEBAUT_TAUSCHEN_WENN:
        case SYN_EINGEBAUT_SPEICHER_KOPIEREN:
        case SYN_EINGEBAUT_SPEICHER_VERSCHIEBEN:
        case SYN_EINGEBAUT_SPEICHER_SETZEN:
        case SYN_EINGEBAUT_PROGRAMM_ARGUMENTE:
            return wk_parameter(0).ziel;
        case SYN_EINGEBAUT_LADEN:
        case SYN_EINGEBAUT_SPEICHER_VERGLEICHEN:
        case SYN_EINGEBAUT_PANIK: // beendet das Programm: wie ein Index außerhalb der Grenzen keine Wirkung
        case SYN_EINGEBAUT_PANIK_ENDE:
        case SYN_EINGEBAUT_WERKBANK_EREIGNIS_ZAHL:
        case SYN_EINGEBAUT_WERKBANK_EREIGNIS_TEXT:
        case SYN_EINGEBAUT_WERKBANK_EREIGNIS_SYMBOL:
        case SYN_EINGEBAUT_WERKBANK_DEKLARATIONEN:
        case SYN_EINGEBAUT_WERKBANK_MODULE:
        case SYN_EINGEBAUT_WERKBANK_WURZELKNOTEN:
        case SYN_EINGEBAUT_WERKBANK_KNOTEN_TEXT:
        case SYN_EINGEBAUT_WERKBANK_KNOTEN_ZAHL:
        case SYN_EINGEBAUT_WERKBANK_KNOTEN_KINDER:
        case SYN_EINGEBAUT_WERKBANK_KNOTEN_SYMBOL:
            return 0;
        default:
            break;
    }
    // Rechnen und Umdeuten
    return (eingebaut >= SYN_EINGEBAUT_BIT_XODER && eingebaut <= SYN_EINGEBAUT_POTENZ) ||
            (eingebaut >= SYN_EINGEBAUT_INFO && eingebaut <= SYN_EINGEBAUT_DAHINTER_ALS)
        ? 0
        : SEM_WK_GLOBAL;
}

static void
wk_routine_lesen(SEM_wk_t* wk, SEM_wirkung_t* w)
{
    SYN_deklaration_t* d = w->deklaration->deklaration;
    SYN_knoten_t* r = d != NULL ? d->routine.ausdruck : NULL;
    SEM_datentyp_t* typ = w->deklaration->datentyp;
    if ((typ == NULL || typ->art != SPF_DATENTYP_ART_ROUTINE) && w->deklaration->symbol != NULL)
    {
        typ = w->deklaration->symbol->datentyp;
    }
    wk->aktuell = w;
    if (wk_ist_satt(wk) || d == NULL)
    {
        return;
    }

    // Ohne Rumpf: Rückgaben können auf alles zeigen, was hineinging
    SEM_wk_wert_t alle = {0};
    g32 anzahl = r != NULL && r->ausdruck != NULL ? bis_feld_anzahl(r->ausdruck->routine.parameter) : 0;
    for (g32 i = 0; i < anzahl; ++i)
    {
        alle = wk_vereint(alle, wk_parameter(i));
    }
    if (d->ist_fremd)
    {
        BIS_text_t name = d->fremd_symbol.größe > 0 ? d->fremd_symbol : wk_aufruf_name(bis_feld_zgr_element(d->namen, 0));
        n64 schreibt = wk_fremd_liest_nur(name) ? 0 : wk_nach_signatur(typ);
        if (typ != NULL && typ->ist_c_variadisch && schreibt != 0)
        {
            schreibt |= SEM_WK_GLOBAL; // `sscanf(…; &x)`
        }
        w->legt_ab = w->legt_ab || schreibt != 0;
        wk_schreiben(wk, schreibt, false, NULL, bis_text(""));
        wk->geändert = wk_aufnehmen(&w->rückgabe, wk_vereint(alle, (SEM_wk_wert_t){ SEM_WK_GLOBAL, SEM_WK_GLOBAL })) ||
            wk->geändert;
        return;
    }
    if (r == NULL || r->ausdruck == NULL)
    {
        return;
    }
    if (r->ausdruck->routine.eingebaut != SYN_EINGEBAUT_KEINE)
    {
        n64 schreibt = wk_eingebaut(r->ausdruck->routine.eingebaut);
        w->legt_ab = w->legt_ab || schreibt != 0;
        wk_schreiben(wk, schreibt, false, NULL, bis_text(""));
        wk->geändert = wk_aufnehmen(&w->rückgabe, alle) || wk->geändert;
        return;
    }
    if (!Anweisung_Gültig(r->ausdruck->routine.rumpf) || (typ != NULL && typ->ist_generisch_vorlage))
    {
        // Methode eines Vertrags oder Vorlage: erst eine Ausprägung zeigt den Rumpf
        w->legt_ab = w->legt_ab || wk_nach_signatur(typ) != 0;
        wk_schreiben(wk, 0, wk_nach_signatur(typ) != 0, NULL, bis_text(""));
        wk->geändert = wk_aufnehmen(&w->rückgabe, alle) || wk->geändert;
        return;
    }

    bis_feld_leeren(&wk->variablen);
    wk->abgelegt = (SEM_wk_wert_t){0};
    wk->weichen = (SEM_wk_wert_t){0};
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_knoten_t* p = bis_feld_zgr_element(r->ausdruck->routine.parameter, i);
        SEM_symbol_t* symbol = p->symbol;
        if (symbol == NULL && p->deklaration != NULL && bis_feld_anzahl(p->deklaration->namen) > 0)
        {
            symbol = ((SYN_knoten_t*)bis_feld_zgr_element(p->deklaration->namen, 0))->symbol;
        }
        wk_variable_setzen(wk, symbol, wk_parameter(i));
    }
    for (g32 i = 0; i < bis_feld_anzahl(r->ausdruck->routine.eingeprägt); ++i)
    {
        wk_deklaration(wk, bis_feld_zgr_element(r->ausdruck->routine.eingeprägt, i));
    }
    do
    {
        wk->variablen_geändert = false;
        wk_anweisung(wk, r->ausdruck->routine.rumpf);
    } while (wk->variablen_geändert && !wk_ist_satt(wk));
}

// Prüft alle `annahme(…)`, die die Semantik gesehen hat. Erst danach stehen alle Rümpfe fest.
static void
sem_annahmen_prüfen(BIS_speicher_t* speicher, SEM_t* semantik)
{
    g32 anzahl = bis_feld_anzahl(semantik->annahmen);
    if (anzahl == 0)
    {
        return;
    }
    SEM_wk_t wk = { .speicher = speicher, .semantik = semantik };
    wk.nach_deklaration = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, wk.nach_deklaration, 32);
    wk.wirkungen = bis_feld_zgr(speicher, sizeof(SEM_wirkung_t));
    wk.variablen = bis_feld_zgr(speicher, sizeof(SEM_wk_variable_t));

    // Zuerst nur sammeln, wen die Annahmen rufen; dann wachsen die Wirkungen, bis sich nichts mehr ändert.
    // Rückwärts, weil gerufene Routinen meist hinter ihrem Rufer in der Liste stehen
    for (g32 durchgang = 0; durchgang < 2; ++durchgang)
    {
        wk.aktuell = NULL;
        wk.melden = durchgang == 1;
        bis_feld_leeren(&wk.variablen);
        wk.abgelegt = (SEM_wk_wert_t){0};
        wk.weichen = (SEM_wk_wert_t){0};
        for (g32 i = 0; i < anzahl; ++i)
        {
            const SEM_annahme_t* annahme = bis_feld_zgr_element(semantik->annahmen, i);
            wk.ist_definition = annahme->ist_definition;
            wk_ausdruck(&wk, annahme->bedingung);
        }
        while (wk.geändert)
        {
            wk.geändert = false;
            for (g32 i = bis_feld_anzahl(wk.wirkungen) - 1; i >= 0; --i)
            {
                wk_routine_lesen(&wk, bis_feld_zgr_element(wk.wirkungen, i));
            }
        }
    }
}
