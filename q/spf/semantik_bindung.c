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
