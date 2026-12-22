// Mehrfachbindung mit `||=`: `x; y ||= F().` weist sichtbaren lokalen Variablen zu und deklariert die übrigen Ziele.
//
// Anders als `:=` in Go zählen auch Variablen aus umgebenden Blöcken derselben Routine; so verdeckt ein innerer
// Block nie still eine äußere. Was sichtbar, aber nicht gemeint sein könnte (Modulvariable, Parameter,
// `für`-Element), verlangt eine Markierung am Ziel: `x =` oder `x |`.

static void
sem_bindung_melden(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_bindung_ziel_t* ziel, const char* grund)
{
    char text[384];
    snprintf(text, sizeof(text), "»%.*s« %s",
        (int)(ziel->name.größe < 80 ? ziel->name.größe : 80), ziel->name.daten, grund);
    spf_diagnostik_melden_fehler_mehrfachbindung(
        speicher, semantik->diagnostik, ziel->spanne, sem_text_kopieren(speicher, text, (g64)strlen(text)));
    // Keine Folgefehler: das Ziel zählt ab hier als verworfen
    ziel->ist_platzhalter = true;
    ziel->ist_deklaration = false;
}

// Was `name` in der laufenden Routine (samt umgebender, wenn sie ein Lambda ist) meint, sonst NULL
static SEM_symbol_t*
sem_bindung_lokal_suchen(SEM_t* semantik, BIS_text_t name)
{
    for (SEM_zone_t* z = semantik->zone; z != NULL && z != semantik->global; z = z->über)
    {
        SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(z, name, false);
        if (symbol != NULL)
        {
            return symbol;
        }
        if (z->ist_routine && !z->ist_lambda)
        {
            break; // darüber liegen nur noch Typparameter und die Datei
        }
    }
    return NULL;
}

static void
sem_bindung_automatisch_auflösen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    BIS_Feld(SYN_bindung_ziel_t*) ziele = knoten->anweisung->mehrfach_bindung.ziele;
    w32 automatisch = false;
    w32 hat_neues = false;
    w32 gemeldet = false;
    for (g32 i = 0; i < bis_feld_anzahl(ziele); ++i)
    {
        SYN_bindung_ziel_t* ziel = bis_feld_zgr_element(ziele, i);
        if (ziel->art == SYN_BINDUNG_AUTOMATISCH && !ziel->ist_platzhalter)
        {
            automatisch = true;
            SEM_symbol_t* lokal = sem_bindung_lokal_suchen(semantik, ziel->name);
            SEM_symbol_t* sichtbar = lokal != NULL ? lokal
                : spf_sem_zone_symbol_suchen(semantik->zone, ziel->name, true);
            ziel->ist_deklaration = lokal == NULL;
            if (lokal != NULL && lokal->art != SYM_VARIABLE && lokal->mit_basis == NULL)
            {
                gemeldet = true;
                sem_bindung_melden(speicher, semantik, ziel,
                    "ist hier schon vergeben und lässt sich nicht zuweisen (Parameter, »für«-Element, Muster oder "
                    "Konstante); nimm einen anderen Namen, oder verdecke ihn in einem inneren Block mit '|' hinter "
                    "dem Namen.");
            }
            else if (lokal == NULL && sichtbar != NULL && sichtbar->art == SYM_VARIABLE)
            {
                gemeldet = true;
                sem_bindung_melden(speicher, semantik, ziel,
                    "ist eine Variable außerhalb der Routine; '||=' weist nur lokalen Variablen zu. Schreibe hinter "
                    "den Namen '=' zum Zuweisen oder '|' für eine neue Variable.");
            }
        }
        hat_neues = hat_neues || ziel->ist_deklaration;
    }
    if (automatisch && !hat_neues && !gemeldet)
    {
        spf_diagnostik_melden_fehler_mehrfachbindung(speicher, semantik->diagnostik, knoten->spanne,
            bis_text("'||=' führt hier keine neue Variable ein: Alle Ziele gibt es schon. Zum Zuweisen schreibe '='."));
    }
}

// Ein Feld, Element oder `*zeiger` als Ziel: `p/x; y |= F().` `quelle` ist der Typ der Rückgabe.
static void
sem_bindung_ort_analysieren(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_bindung_ziel_t* ziel, SEM_datentyp_t* quelle)
{
    sem_ausdruck_analysieren(speicher, semantik, ziel->ort, NULL);
    SEM_datentyp_t* dt = ziel->ort->datentyp;
    ziel->datentyp = dt;
    if (!Datentyp_Gültig(dt))
    {
        if (dt == NULL)
        {
            spf_diagnostik_melden_fehler_ausdruck_konnte_nicht_aufgelöst_werden(
                speicher, semantik->diagnostik, ziel->ort->spanne, ziel->ort);
        }
        return;
    }
    sem_datentyp_abschließen(speicher, semantik, dt->symbol, dt, false);
    sem_zuweisungsziel_prüfen(speicher, semantik, ziel->ort);
    if (Datentyp_Gültig(quelle) && !sem_datentypen_kompatibel(dt, quelle, false))
    {
        spf_diagnostik_melden_fehler_datentypen_inkompatibel(
            speicher, semantik->diagnostik, ziel->spanne, dt, quelle);
    }
}

// --- Mehrfachbindung auf Dateiebene --------------------------------------------------------------
//
// `a; b |= F().` führt dort globale Variablen ein wie `a |= F().`: Jede Routine sieht sie, und sie bekommen ihren
// Wert vor dem Programm. Jedes Ziel trägt dafür eine eigene Deklaration, die nicht im Syntaxbaum steht.

static void
sem_globale_bindung_symbol(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* bindung, SYN_bindung_ziel_t* ziel)
{
    BIS_Feld(Syn_Ausdruck) namen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    SYN_knoten_t* name = syn_ausdruck_bezeichner(speicher, ziel->spanne, ziel->name);
    bis_feld_zgr_hinzufügen(speicher, &namen, name);
    SYN_knoten_t* dekl = syn_deklaration_variable(speicher, ziel->spanne, namen, ziel->spezifizierung, NULL);
    dekl->deklaration->bindung = bindung;

    SEM_symbol_t symbol = sem_symbol_datentyp(speicher, ziel->spanne, SYM_VARIABLE, SYM_UNBEHANDELT, ziel->name, NULL);
    symbol.knoten = dekl;
    ziel->symbol = sem_registrieren_symbol(speicher, semantik, semantik->zone, ziel->name, &symbol);
    if (ziel->symbol == NULL)
    {
        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
            speicher, semantik->diagnostik, ziel->spanne, ziel->name);
        ziel->ist_platzhalter = true;
        ziel->ist_deklaration = false;
        return;
    }
    name->symbol = ziel->symbol;
    dekl->symbol = ziel->symbol;
    dekl->deklaration->symbol = ziel->symbol;
}

static void
sem_globale_bindung_registrieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    BIS_Feld(SYN_bindung_ziel_t*) ziele = knoten->anweisung->mehrfach_bindung.ziele;
    w32 hat_neues = false;
    for (g32 i = 0; i < bis_feld_anzahl(ziele); ++i)
    {
        SYN_bindung_ziel_t* ziel = bis_feld_zgr_element(ziele, i);
        if (ziel->art == SYN_BINDUNG_AUTOMATISCH && !ziel->ist_platzhalter)
        {
            SEM_symbol_t* vorhanden = spf_sem_zone_symbol_suchen(semantik->zone, ziel->name, false);
            if (vorhanden != NULL && vorhanden->art == SYM_VARIABLE)
            {
                sem_bindung_melden(speicher, semantik, ziel,
                    "gibt es auf Dateiebene schon; '||=' weist nur lokalen Variablen zu. Schreibe hinter den Namen "
                    "'=' zum Zuweisen.");
                continue;
            }
            ziel->art = SYN_BINDUNG_NEU;
        }
        hat_neues = hat_neues || ziel->ist_deklaration;
    }
    if (!hat_neues)
    {
        return; // nur Zuweisungen: eine gewöhnliche Anweisung
    }
    knoten->anweisung->mehrfach_bindung.ist_global = true;

    // Zuweisungen laufen erst mit den übrigen Anweisungen; bis dahin hält eine versteckte Variable den Wert.
    // Orte vor Namen, damit in `i =; f[i] =; y |= F().` der Index das alte `i` meint.
    BIS_Feld(SYN_knoten_t*) zuweisungen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    for (g32 n = 0; n < 2 * bis_feld_anzahl(ziele); ++n)
    {
        SYN_bindung_ziel_t* ziel = bis_feld_zgr_element(ziele, n % bis_feld_anzahl(ziele));
        if (ziel->ist_platzhalter || ziel->ist_deklaration ||
            (ziel->ort != NULL) != (n < bis_feld_anzahl(ziele)))
        {
            continue;
        }
        SYN_knoten_t* links = ziel->ort != NULL
            ? ziel->ort : syn_ausdruck_bezeichner(speicher, ziel->spanne, ziel->name);
        ziel->ort = NULL;
        ziel->name = sem_markierung_neu(speicher, semantik, bis_text("$bindung"));
        ziel->art = SYN_BINDUNG_NEU;
        ziel->ist_deklaration = true;
        ziel->spezifizierung = syn_spezifizierung_ungültig(speicher, ziel->spanne);

        SPF_glied_t* gleich = speicher->Anfordern(speicher, sizeof(SPF_glied_t));
        *gleich = spf_glied(speicher, SPF_GLIED_ZUWEISUNG, ziel->spanne);
        SYN_knoten_t* zuweisung = syn_anweisung_zuweisung(speicher, ziel->spanne, gleich, links,
            syn_ausdruck_bezeichner(speicher, ziel->spanne, ziel->name));
        bis_feld_zgr_hinzufügen(speicher, &zuweisungen, zuweisung);
    }
    knoten->anweisung->mehrfach_bindung.zuweisungen = zuweisungen;

    for (g32 i = 0; i < bis_feld_anzahl(ziele); ++i)
    {
        SYN_bindung_ziel_t* ziel = bis_feld_zgr_element(ziele, i);
        if (!ziel->ist_platzhalter)
        {
            sem_globale_bindung_symbol(speicher, semantik, knoten, ziel);
        }
    }
}

// Der Typ eines Ziels ergibt sich aus dem Aufruf, deshalb werden alle Ziele zusammen bestimmt
static void
sem_globale_bindung_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    BIS_Feld(SYN_bindung_ziel_t*) ziele = knoten->anweisung->mehrfach_bindung.ziele;
    for (g32 i = 0; i < bis_feld_anzahl(ziele); ++i)
    {
        SYN_bindung_ziel_t* ziel = bis_feld_zgr_element(ziele, i);
        if (ziel->symbol != NULL)
        {
            ziel->symbol->status = SYM_IN_BEHANDLUNG;
        }
    }

    sem_anweisung_analysieren(speicher, semantik, knoten, NULL);

    for (g32 i = 0; i < bis_feld_anzahl(ziele); ++i)
    {
        SYN_bindung_ziel_t* ziel = bis_feld_zgr_element(ziele, i);
        if (ziel->symbol == NULL)
        {
            continue;
        }
        if (!Datentyp_Gültig(ziel->symbol->datentyp))
        {
            ziel->symbol->datentyp = semantik->typen.ungültig; // der Aufruf ist schon gemeldet
        }
        ziel->symbol->status = SYM_BEHANDELT;
        ziel->symbol->knoten->datentyp = ziel->symbol->datentyp;
    }
}
