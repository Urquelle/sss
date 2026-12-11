// `Selbst/Info(…)` (k/introspection.md): Das Argument ist ein Typ, eine Routine oder ein Name, dessen
// statischer Typ gilt. Es wird nicht ausgewertet; der Senker legt die Tabelle zum Symbol an.

// Hängt die Marken der Felddeklaration an das zuletzt hinzugefügte Feld
static void
sem_marken_übernehmen(SEM_datentyp_t* schablone, SYN_knoten_t* eigenschaft)
{
    g32 letztes = bis_feld_anzahl(schablone->schablone.eigenschaften) - 1;
    SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(schablone->schablone.eigenschaften, letztes);
    e->marken = eigenschaft->deklaration->marken;
}

// `Info`, `Dahinter` und `Umdeuten` setzt die Semantik am Aufruf um; sonst SYN_EINGEBAUT_KEINE
static g32
sem_selbst_eingebaut(const SEM_symbol_t* symbol)
{
    if (symbol == NULL || symbol->art != SYM_ROUTINE || symbol->knoten == NULL ||
        symbol->knoten->deklaration == NULL)
    {
        return SYN_EINGEBAUT_KEINE;
    }
    SYN_knoten_t* routine = symbol->knoten->deklaration->routine.ausdruck;
    if (routine == NULL || routine->ausdruck == NULL)
    {
        return SYN_EINGEBAUT_KEINE;
    }
    g32 eingebaut = routine->ausdruck->routine.eingebaut;
    return eingebaut >= SYN_EINGEBAUT_INFO ? eingebaut : SYN_EINGEBAUT_KEINE;
}

// Steht `ort` in derselben Datei wie die Deklaration `dekl`? Nur dort darf `Selbst` an sich selbst bauen.
static w32
sem_selbst_ist_modul_datei(SPF_spanne_t ort, const SYN_knoten_t* dekl)
{
    return dekl != NULL && bis_text_ist_gleich(ort.von.quelldatei, dekl->spanne.von.quelldatei);
}

// Der Name am Anfang von `a/b`, `a[i]` und `*a`; er entscheidet, ob der Ausdruck ein Typ oder ein Wert ist
static SYN_knoten_t*
sem_selbst_wurzel(SYN_knoten_t* knoten)
{
    while (knoten != NULL && knoten->ausdruck != NULL)
    {
        if (knoten->art == AST_KNOTEN_AUSDRUCK_KLAMMER)
        {
            knoten = knoten->ausdruck->klammer.ausdruck;
        }
        else if (knoten->art == AST_KNOTEN_AUSDRUCK_INDEX)
        {
            knoten = knoten->ausdruck->index.basis;
        }
        else if (knoten->art == AST_KNOTEN_AUSDRUCK_UNÄR && knoten->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_DEREF)
        {
            knoten = knoten->ausdruck->unär.ausdruck;
        }
        else
        {
            break;
        }
    }
    return knoten;
}

static void
sem_selbst_melden(BIS_speicher_t* speicher, SEM_t* semantik, SPF_spanne_t spanne, const char* text)
{
    spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, spanne, bis_text((char*)text));
}

// Trägt Typ oder Routine am Aufruf ein; bei einem Fehler bleibt beides leer
static void
sem_selbst_argument_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SYN_knoten_t* arg)
{
    SYN_ausdruck_t* aufruf = knoten->ausdruck;
    while (arg->art == AST_KNOTEN_AUSDRUCK_KLAMMER && arg->ausdruck != NULL)
    {
        arg = arg->ausdruck->klammer.ausdruck;
    }

    SYN_knoten_t* wurzel = sem_selbst_wurzel(arg);
    w32 ist_name = arg->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER || arg->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT;
    w32 ist_wert = ist_name;
    if (!ist_name && wurzel != NULL && wurzel != arg &&
        (wurzel->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER || wurzel->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT))
    {
        // `werte[0]` und `*zeiger` sind Werte, `Liste[G32]` und `*Punkt` sind Typen
        // Nur nachsehen: ohne Meldungen und ohne Einträge im Namensverzeichnis des LSP
        SYN_knoten_t* probe = syn_knoten_klonen(speicher, wurzel);
        probe->ist_aufruf_ziel = true;
        SPF_diagnostik_t* diagnostik = semantik->diagnostik;
        SPF_verzeichnis_t* verzeichnis = semantik->verzeichnis;
        semantik->diagnostik = spf_diagnostik(speicher);
        semantik->verzeichnis = NULL;
        sem_ausdruck_analysieren(speicher, semantik, probe, NULL);
        semantik->diagnostik = diagnostik;
        semantik->verzeichnis = verzeichnis;
        ist_wert = probe->symbol != NULL && probe->symbol->art != SYM_DATENTYP && probe->symbol->art != SYM_MODUL;
    }

    if (ist_wert)
    {
        arg->ist_aufruf_ziel = true; // auch generische Routinen und Methoden sind hier erlaubt
        sem_ausdruck_analysieren(speicher, semantik, arg, NULL);
        SEM_symbol_t* symbol = arg->symbol;
        if (symbol != NULL && symbol->art == SYM_MODUL)
        {
            sem_selbst_melden(speicher, semantik, arg->spanne, "»Info« beschreibt noch keine Module.");
            return;
        }
        if (symbol != NULL && symbol->art == SYM_ROUTINE)
        {
            if (arg->datentyp != NULL && arg->datentyp->ist_generisch_vorlage)
            {
                sem_selbst_melden(speicher, semantik, arg->spanne,
                    "Eine generische Routine hat erst als Ausprägung eine Signatur, die »Info« beschreiben kann.");
                return;
            }
            aufruf->aufruf.info_routine = symbol;
            return;
        }
        if (!Datentyp_Gültig(arg->datentyp))
        {
            return;
        }
        aufruf->aufruf.info_datentyp = sem_typ_konkretisieren(semantik, arg->datentyp);
    }
    else
    {
        if (sem_ausdruck_als_typ(speicher, arg) == NULL)
        {
            sem_selbst_melden(speicher, semantik, arg->spanne,
                "»Info« nimmt einen Typ, eine Routine oder einen Namen; das Argument wird nicht ausgewertet.");
            return;
        }
        SEM_datentyp_t* typ = sem_generik_typ_argument(speicher, semantik, arg);
        if (!Datentyp_Gültig(typ))
        {
            return;
        }
        aufruf->aufruf.info_datentyp = typ;
    }

    SEM_datentyp_t* typ = aufruf->aufruf.info_datentyp;
    if (typ != NULL && typ->art == SPF_DATENTYP_ART_VERTRAG)
    {
        sem_selbst_melden(speicher, semantik, arg->spanne, "»Info« beschreibt noch keine Verträge.");
        aufruf->aufruf.info_datentyp = NULL;
    }
    else if (typ != NULL && typ->ist_generisch_vorlage)
    {
        sem_selbst_melden(speicher, semantik, arg->spanne,
            "Ein generischer Typ braucht Typargumente, damit »Info« ihn beschreiben kann.");
        aufruf->aufruf.info_datentyp = NULL;
    }
}

// Der Ergebnistyp steht in der Signatur und wird in den Namen des Moduls aufgelöst
static SEM_datentyp_t*
sem_selbst_ergebnis_typ(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* routine)
{
    SYN_knoten_t* signatur = routine->knoten->deklaration->routine.ausdruck;
    SYN_knoten_t* spez = syn_knoten_klonen(speicher, signatur->ausdruck->routine.rückgabe);
    SEM_zone_t* vorher_zone = semantik->zone;
    SEM_zone_t* vorher_global = semantik->global;
    if (routine->zone != NULL && routine->zone->über != NULL)
    {
        semantik->zone = routine->zone->über;
        semantik->global = routine->zone->über;
    }
    SEM_datentyp_t* ergebnis = sem_spezifizierung_analysieren(speicher, semantik, spez);
    semantik->zone = vorher_zone;
    semantik->global = vorher_global;
    return ergebnis;
}

static void
sem_selbst_info_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    SYN_ausdruck_t* aufruf = knoten->ausdruck;
    knoten->datentyp = sem_selbst_ergebnis_typ(speicher, semantik, aufruf->aufruf.basis->symbol);

    // Mehrfaches Analysieren desselben Aufrufs ist wirkungslos
    if (aufruf->aufruf.ist_info)
    {
        return;
    }
    if (bis_feld_anzahl(aufruf->aufruf.argumente) != 1)
    {
        sem_selbst_melden(speicher, semantik, knoten->spanne,
            "»Info« erwartet genau ein Argument: einen Typ, eine Routine oder einen Namen.");
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }

    SYN_knoten_t* arg = bis_feld_zgr_element(aufruf->aufruf.argumente, 0);
    sem_selbst_argument_analysieren(speicher, semantik, knoten, arg);
    if (aufruf->aufruf.info_datentyp == NULL && aufruf->aufruf.info_routine == NULL)
    {
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    // Das Argument wird nicht ausgewertet und darf keiner späteren Phase begegnen
    aufruf->aufruf.erstellungszeit_argumente = aufruf->aufruf.argumente;
    aufruf->aufruf.argumente = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    aufruf->aufruf.ist_info = true;
}

static void
sem_selbst_dahinter_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    SYN_ausdruck_t* aufruf = knoten->ausdruck;
    knoten->datentyp = sem_selbst_ergebnis_typ(speicher, semantik, aufruf->aufruf.basis->symbol);
    if (bis_feld_anzahl(aufruf->aufruf.argumente) != 1)
    {
        sem_selbst_melden(speicher, semantik, knoten->spanne,
            "»Dahinter« erwartet genau ein Argument: einen '*dyn'-Wert.");
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    SYN_knoten_t* arg = bis_feld_zgr_element(aufruf->aufruf.argumente, 0);
    sem_ausdruck_analysieren(speicher, semantik, arg, NULL);
    if (!Datentyp_Gültig(arg->datentyp))
    {
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    if (!sem_datentyp_ist_dyn_zeiger(arg->datentyp))
    {
        sem_selbst_melden(speicher, semantik, arg->spanne, "»Dahinter« erwartet einen Wert vom Typ '*dyn Vertrag'.");
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    aufruf->aufruf.ist_dahinter = true;
}

// `Umdeuten(T; adresse)`: das Typargument verlässt die Argumente, das Ergebnis ist `*T`
static void
sem_selbst_umdeuten_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    SYN_ausdruck_t* aufruf = knoten->ausdruck;
    SEM_symbol_t* routine = aufruf->aufruf.basis->symbol;
    if (!sem_selbst_ist_modul_datei(knoten->spanne, routine->knoten))
    {
        sem_selbst_melden(speicher, semantik, knoten->spanne,
            "»Umdeuten« ist dem Modul std/selbst vorbehalten; für Werte gibt es »Als«.");
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    BIS_Feld(SYN_knoten_t*) argumente = aufruf->aufruf.ist_umdeuten
        ? aufruf->aufruf.erstellungszeit_argumente
        : aufruf->aufruf.argumente;
    if (bis_feld_anzahl(argumente) != 2)
    {
        sem_selbst_melden(speicher, semantik, knoten->spanne, "»Umdeuten« erwartet einen Typ und eine Adresse.");
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    SEM_datentyp_t* typ = sem_generik_typ_argument(speicher, semantik, bis_feld_zgr_element(argumente, 0));
    if (!Datentyp_Gültig(typ))
    {
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    knoten->datentyp = sem_datentyp_zeiger(speicher, typ);
    if (aufruf->aufruf.ist_umdeuten)
    {
        return;
    }
    SYN_knoten_t* adresse = bis_feld_zgr_element(argumente, 1);
    sem_ausdruck_analysieren(speicher, semantik, adresse, NULL);
    aufruf->aufruf.erstellungszeit_argumente = argumente;
    aufruf->aufruf.argumente = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    bis_feld_zgr_hinzufügen(speicher, &aufruf->aufruf.argumente, adresse);
    aufruf->aufruf.ist_umdeuten = true;
}

// Aufruf einer eingebauten Routine aus std/selbst; `unwahr`, wenn `basis` keine ist
static w32
sem_selbst_aufruf_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_symbol_t* basis)
{
    switch (sem_selbst_eingebaut(basis))
    {
        case SYN_EINGEBAUT_INFO: sem_selbst_info_analysieren(speicher, semantik, knoten); return true;
        case SYN_EINGEBAUT_DAHINTER: sem_selbst_dahinter_analysieren(speicher, semantik, knoten); return true;
        case SYN_EINGEBAUT_UMDEUTEN: sem_selbst_umdeuten_analysieren(speicher, semantik, knoten); return true;
        default: return false;
    }
}

// Wo `Beliebig` erwartet ist, wird nur ein Zeiger umgewandelt: sonst mit Hinweis ablehnen
static void
sem_selbst_beliebig_prüfen(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* erwartet)
{
    if (!sem_datentyp_ist_beliebig(erwartet) || knoten == NULL || !Datentyp_Gültig(knoten->datentyp) ||
        sem_datentyp_ist_beliebig(knoten->datentyp))
    {
        return;
    }
    if (sem_datentyp_ist_dyn_zeiger(knoten->datentyp))
    {
        sem_selbst_melden(speicher, semantik, knoten->spanne,
            "Ein '*dyn'-Wert wird nicht von selbst zu »Beliebig«; »Selbst/Dahinter(…)« liefert das Objekt dahinter.");
    }
    else if (knoten->datentyp->art != SPF_DATENTYP_ART_ZEIGER)
    {
        sem_selbst_melden(speicher, semantik, knoten->spanne, "»Beliebig« entsteht aus einem Zeiger: »&name«.");
    }
    else
    {
        return;
    }
    knoten->datentyp = semantik->typen.ungültig;
}
