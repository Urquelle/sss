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
    return dekl != NULL && bis_text_ist_gleich(spf_stelle_datei(&ort.von), spf_stelle_datei(&dekl->spanne.von));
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

// Die Deklaration einer Anweisung der obersten Ebene, sonst NULL
static SYN_knoten_t*
sem_selbst_deklaration(SYN_knoten_t* k)
{
    return k->art == AST_KNOTEN_ANWEISUNG_DEKLARATION ? k->anweisung->deklaration.deklaration : NULL;
}

static w32
sem_selbst_enthält_datei(const SYN_asb_t* asb, BIS_text_t quelldatei)
{
    // Eingefügter Code gehört zu dem Modul, in dem das `#einfügen` steht
    for (g32 i = 0; asb != NULL && i < bis_feld_anzahl(asb->anweisungen); ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(asb->anweisungen, i);
        if (bis_text_ist_gleich(spf_stelle_datei(spf_stelle_ursprung(&k->spanne.von)), quelldatei))
        {
            return true;
        }
    }
    return false;
}

static w32
sem_selbst_liegt_in(const SEM_zone_t* innen, const SEM_zone_t* außen)
{
    while (innen != NULL && innen != außen)
    {
        innen = innen->über;
    }
    return innen != NULL;
}

// Modul (Syntaxbaum und globale Zone), in dessen Datei `stelle` liegt; `#lade`
// gehört zum ladenden Modul. Kommt die Datei mehrfach vor (Ausprägungen mit verschiedenen Parametern,
// `#lade` in mehreren Modulen), zählt das Modul, in dem `innen` liegt.
static void
sem_selbst_modul_zu_datei(
    SEM_t* semantik, const SPF_stelle_t* stelle, const SEM_zone_t* innen, SYN_asb_t** asb, SEM_zone_t** zone)
{
    BIS_text_t quelldatei = spf_stelle_datei(spf_stelle_ursprung(stelle));
    SPF_modul_speicher_t* ms = semantik->schöpfer != NULL ? semantik->schöpfer->module : NULL;
    SPF_modul_t* erstes = NULL;
    // Das Modul, das gerade analysiert wird, steht noch ohne Syntaxbaum im Modulspeicher
    w32 eigenes = semantik->modul != NULL && sem_selbst_liegt_in(innen, semantik->global)
        && sem_selbst_enthält_datei(semantik->asb, quelldatei);
    for (n64 m = 0; !eigenes && ms != NULL && m < bis_sf_anzahl(&ms->module); ++m)
    {
        SPF_modul_t* modul = bis_sf_element(&ms->module, m);
        if (modul->asb == NULL || !sem_selbst_enthält_datei(modul->asb, quelldatei))
        {
            continue;
        }
        if (erstes == NULL || sem_selbst_liegt_in(innen, modul->zone))
        {
            erstes = modul;
        }
        if (sem_selbst_liegt_in(innen, modul->zone))
        {
            break;
        }
    }
    *asb = erstes != NULL ? erstes->asb : semantik->asb;
    *zone = erstes != NULL ? erstes->zone : semantik->global;
}

static void
sem_selbst_melden(BIS_speicher_t* speicher, SEM_t* semantik, SPF_spanne_t spanne, const char* text)
{
    spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, spanne, bis_text((char*)text));
}

// Löst die Signaturen eines Vertrags für die Beschreibung auf: `Ego` und die assoziierten Typen sind
// Platzhalter. Meldungen bleiben aus; was nicht auflösbar ist, fehlt in der Beschreibung.
static void
sem_selbst_vertrag_beschreiben(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* vertrag)
{
    if (vertrag == NULL || vertrag->art != SPF_DATENTYP_ART_VERTRAG || vertrag->vertrag.beschrieben ||
        vertrag->deklaration == NULL)
    {
        return;
    }
    vertrag->vertrag.beschrieben = true;
    vertrag->vertrag.konstanten_typen = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));

    SYN_asb_t* asb = NULL;
    SEM_zone_t* global = NULL;
    sem_selbst_modul_zu_datei(
        semantik, &vertrag->deklaration->spanne.von, vertrag->modul_zone, &asb, &global);

    SEM_zone_t* vorher_zone = semantik->zone;
    SEM_zone_t* vorher_global = semantik->global;
    SPF_diagnostik_t* diagnostik = semantik->diagnostik;
    SPF_verzeichnis_t* verzeichnis = semantik->verzeichnis;
    semantik->diagnostik = spf_diagnostik(speicher);
    semantik->verzeichnis = NULL;

    SEM_zone_t* zone = spf_sem_zone(speicher, bis_text("vertrag_beschreibung"), global);
    semantik->zone = zone;
    semantik->global = zone;

    g32 typen = bis_feld_anzahl(vertrag->vertrag.assoziierte_typen);
    for (g32 i = -1; i < typen; ++i)
    {
        BIS_text_t name = i < 0
            ? bis_text(SCHLÜSSELWORT_EGO_TYP)
            : ((SEM_datentyp_vertrag_typ_t*)bis_feld_zgr_element(vertrag->vertrag.assoziierte_typen, i))->name;
        SEM_symbol_t platzhalter = sem_symbol_datentyp(speicher, vertrag->deklaration->spanne, SYM_DATENTYP,
            SYM_BEHANDELT, name, sem_datentyp_generik_param(speicher, name, 0));
        sem_registrieren_symbol(speicher, semantik, zone, name, &platzhalter);
    }

    for (g32 i = 0; i < bis_feld_anzahl(vertrag->vertrag.methoden); ++i)
    {
        SEM_datentyp_vertrag_methode_t* vm = bis_feld_zgr_element(vertrag->vertrag.methoden, i);
        if (bis_feld_anzahl(vm->deklaration->deklaration->generik_parameter) > 0)
        {
            continue; // eigene Typparameter: nur der Name steht fest
        }
        SYN_knoten_t* sk = syn_knoten_klonen(speicher, vm->deklaration);
        BIS_Feld(SEM_datentyp_t*) parameter = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
        SEM_datentyp_t* signatur = sem_datentyp_routine(speicher, parameter, NULL, sk);
        signatur->status = SPF_DATENTYP_STATUS_UNBEHANDELT;
        SEM_symbol_t symbol = sem_symbol_datentyp(
            speicher, sk->spanne, SYM_ROUTINE, SYM_UNBEHANDELT, vm->name, signatur);
        symbol.zone = spf_sem_zone(speicher, vm->name, zone);
        sem_routine_signatur_vorbereiten(speicher, semantik, &symbol, sk);
        vm->signatur = signatur;
    }

    for (g32 i = 0; i < bis_feld_anzahl(vertrag->vertrag.assoziierte_konstanten); ++i)
    {
        SYN_knoten_t* konstante = bis_feld_zgr_element(vertrag->vertrag.assoziierte_konstanten, i);
        SYN_knoten_t* spez = syn_knoten_klonen(speicher, konstante->deklaration->spezifizierung);
        SEM_datentyp_t* typ = sem_spezifizierung_analysieren(speicher, semantik, spez);
        bis_feld_zgr_hinzufügen(speicher, &vertrag->vertrag.konstanten_typen, &typ);
    }

    semantik->diagnostik = diagnostik;
    semantik->verzeichnis = verzeichnis;
    semantik->zone = vorher_zone;
    semantik->global = vorher_global;

    for (g32 i = 0; i < bis_feld_anzahl(vertrag->vertrag.super_verträge); ++i)
    {
        sem_selbst_vertrag_beschreiben(
            speicher, semantik, *(SEM_datentyp_t**)bis_feld_zgr_element(vertrag->vertrag.super_verträge, i));
    }
}

static void
sem_selbst_verträge_im_baum(BIS_speicher_t* speicher, SEM_t* semantik, SYN_asb_t* asb, SEM_zone_t* zone)
{
    for (g32 i = 0; asb != NULL && zone != NULL && i < bis_feld_anzahl(asb->anweisungen); ++i)
    {
        SYN_knoten_t* k = sem_selbst_deklaration(bis_feld_zgr_element(asb->anweisungen, i));
        if (k == NULL || k->art != AST_KNOTEN_DEKLARATION_VERTRAG)
        {
            continue;
        }
        SYN_knoten_t* name = bis_feld_zgr_element(k->deklaration->namen, 0);
        SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(zone, SynAusdr_Text(name).wert, false);
        if (symbol != NULL && symbol->art == SYM_DATENTYP)
        {
            sem_selbst_vertrag_beschreiben(speicher, semantik, symbol->datentyp);
        }
    }
}

// Am Ende der Analyse: Ist `std/selbst` geladen, kann jeder Vertrag in einer Tabelle landen (über
// `impl`, `*dyn` oder ein Modul), also müssen alle Signaturen aufgelöst sein
static void
sem_selbst_abschluss(BIS_speicher_t* speicher, SEM_t* semantik)
{
    SPF_modul_speicher_t* ms = semantik->schöpfer != NULL ? semantik->schöpfer->module : NULL;
    if (semantik->ist_modul || ms == NULL)
    {
        return;
    }
    w32 selbst = spf_schöpfer_hat_empfänger(semantik->schöpfer);
    for (n64 m = 0; m < bis_sf_anzahl(&ms->module) && !selbst; ++m)
    {
        SPF_modul_t* modul = bis_sf_element(&ms->module, m);
        BIS_text_t ende = bis_text("selbst.sss");
        BIS_text_t datei = modul->dateiname;
        selbst = datei.größe >= ende.größe &&
            memcmp(datei.daten + datei.größe - ende.größe, ende.daten, (size_t)ende.größe) == 0;
    }
    if (!selbst)
    {
        return;
    }
    sem_selbst_verträge_im_baum(speicher, semantik, semantik->asb, semantik->global);
    for (n64 m = 0; m < bis_sf_anzahl(&ms->module); ++m)
    {
        SPF_modul_t* modul = bis_sf_element(&ms->module, m);
        sem_selbst_verträge_im_baum(speicher, semantik, modul->asb, modul->zone);
    }
}

// `Typ/Methode`: die Routine der Methode; `unwahr`, wenn `arg` nicht so aussieht
static w32
sem_selbst_methode_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SYN_knoten_t* arg)
{
    if (arg->art != AST_KNOTEN_AUSDRUCK_EIGENSCHAFT)
    {
        return false;
    }
    SYN_knoten_t* basis = arg->ausdruck->eigenschaft.basis;
    SYN_knoten_t* name = arg->ausdruck->eigenschaft.eigenschaft;
    if (name->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        return false;
    }
    // Nur nachsehen, ob die Basis ein Typ ist
    SYN_knoten_t* probe = syn_knoten_klonen(speicher, basis);
    probe->ist_aufruf_ziel = true;
    SPF_diagnostik_t* diagnostik = semantik->diagnostik;
    SPF_verzeichnis_t* verzeichnis = semantik->verzeichnis;
    semantik->diagnostik = spf_diagnostik(speicher);
    semantik->verzeichnis = NULL;
    sem_ausdruck_analysieren(speicher, semantik, probe, NULL);
    semantik->diagnostik = diagnostik;
    semantik->verzeichnis = verzeichnis;
    if (probe->symbol == NULL || probe->symbol->art != SYM_DATENTYP || !Datentyp_Gültig(probe->datentyp) ||
        probe->datentyp->art == SPF_DATENTYP_ART_VERTRAG || probe->datentyp->ist_generisch_vorlage)
    {
        return false;
    }
    w32 mehrdeutig = false;
    SEM_impl_methode_t* methode = sem_methode_für_typ_suchen(
        speicher, semantik, probe->datentyp, name->ausdruck->bezeichner.wert, NULL, NULL, &mehrdeutig);
    if (mehrdeutig)
    {
        sem_selbst_melden(speicher, semantik, arg->spanne,
            "Mehrere Verträge haben eine Methode dieses Namens; die Methoden stehen in »Info(Typ)/methoden«.");
        return true;
    }
    if (methode == NULL || methode->symbol == NULL)
    {
        return false;
    }
    if (methode->symbol->datentyp != NULL && methode->symbol->datentyp->ist_generisch_vorlage)
    {
        sem_selbst_melden(speicher, semantik, arg->spanne,
            "Eine generische Routine hat erst als Ausprägung eine Signatur, die »Info« beschreiben kann.");
        return true;
    }
    // Für Verweise im Language-Server wie jeder andere Typname analysieren
    basis->ist_aufruf_ziel = true;
    sem_ausdruck_analysieren(speicher, semantik, basis, NULL);
    sem_verweis(semantik, name->spanne, methode->symbol);
    knoten->ausdruck->aufruf.info_symbol = methode->symbol;
    return true;
}

// Trägt Typ, Routine oder Modul am Aufruf ein; bei einem Fehler bleibt alles leer
static void
sem_selbst_argument_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SYN_knoten_t* arg)
{
    SYN_ausdruck_t* aufruf = knoten->ausdruck;
    while (arg->art == AST_KNOTEN_AUSDRUCK_KLAMMER && arg->ausdruck != NULL)
    {
        arg = arg->ausdruck->klammer.ausdruck;
    }

    if (sem_selbst_methode_analysieren(speicher, semantik, knoten, arg))
    {
        return;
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
            aufruf->aufruf.info_symbol = symbol;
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
            aufruf->aufruf.info_symbol = symbol;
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
        sem_selbst_vertrag_beschreiben(speicher, semantik, typ);
    }
    else if (typ != NULL && typ->ist_generisch_vorlage)
    {
        sem_selbst_melden(speicher, semantik, arg->spanne,
            "Ein generischer Typ braucht Typargumente, damit »Info« ihn beschreiben kann.");
        aufruf->aufruf.info_datentyp = NULL;
    }
    else if (typ != NULL && typ->generik_vorlage != NULL)
    {
        sem_impl_für_typ_instanziieren(speicher, semantik, typ); // damit `methoden` vollständig ist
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
    if (aufruf->aufruf.info_datentyp == NULL && aufruf->aufruf.info_symbol == NULL)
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

// `IstDahinter(T; d)` (art 1, Ergebnis `Bool`) und `DahinterAls(T; d)` (art 2, Ergebnis `*T`): Das
// Typargument verlässt die Argumente wie bei `Umdeuten`. Der Senker vergleicht nur die Methodentabelle von
// `d` mit der von `impl V für T`; das braucht keine Metadaten und geht deshalb auch mit `--ohne-sw`.
static void
sem_selbst_dahinter_als_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, g32 art)
{
    SYN_ausdruck_t* aufruf = knoten->ausdruck;
    BIS_Feld(SYN_knoten_t*) argumente = aufruf->aufruf.dahinter_als != 0
        ? aufruf->aufruf.erstellungszeit_argumente
        : aufruf->aufruf.argumente;
    if (bis_feld_anzahl(argumente) != 2)
    {
        sem_selbst_melden(speicher, semantik, knoten->spanne,
            art == 1 ? "»IstDahinter« erwartet einen Typ und einen '*dyn'-Wert."
                     : "»DahinterAls« erwartet einen Typ und einen '*dyn'-Wert.");
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    SEM_datentyp_t* typ = sem_generik_typ_argument(speicher, semantik, bis_feld_zgr_element(argumente, 0));
    if (!Datentyp_Gültig(typ))
    {
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    knoten->datentyp = art == 1 ? semantik->typen.bool_typ : sem_datentyp_zeiger(speicher, typ);
    if (aufruf->aufruf.dahinter_als != 0)
    {
        aufruf->aufruf.info_datentyp = typ;
        return;
    }

    SYN_knoten_t* d = bis_feld_zgr_element(argumente, 1);
    sem_ausdruck_analysieren(speicher, semantik, d, NULL);
    if (!Datentyp_Gültig(d->datentyp))
    {
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    if (!sem_datentyp_ist_dyn_zeiger(d->datentyp))
    {
        sem_selbst_melden(speicher, semantik, d->spanne,
            art == 1 ? "»IstDahinter« erwartet als zweites Argument einen Wert vom Typ '*dyn Vertrag'."
                     : "»DahinterAls« erwartet als zweites Argument einen Wert vom Typ '*dyn Vertrag'.");
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    // In der Vorlage einer generischen Routine steht `T` noch nicht fest; geprüft wird an der Ausprägung
    SEM_datentyp_t* vertrag = d->datentyp->zeiger.basis->dyn.vertrag;
    if (typ->art != SPF_DATENTYP_ART_GENERIK_PARAM && !typ->ist_generisch_vorlage)
    {
        if (typ->generik_vorlage != NULL)
        {
            sem_impl_für_typ_instanziieren(speicher, semantik, typ); // damit es die Methodentabelle gibt
        }
        if (!sem_schranke_erfüllt(speicher, semantik, typ, vertrag))
        {
            SYN_knoten_t* typ_arg = bis_feld_zgr_element(argumente, 0);
            sem_selbst_melden(speicher, semantik, typ_arg->spanne,
                "Der Typ erfüllt den Vertrag des '*dyn' nicht und kann deshalb nie dahinter stehen.");
            knoten->datentyp = semantik->typen.ungültig;
            return;
        }
    }
    aufruf->aufruf.info_datentyp = typ;
    aufruf->aufruf.erstellungszeit_argumente = argumente;
    aufruf->aufruf.argumente = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    bis_feld_zgr_hinzufügen(speicher, &aufruf->aufruf.argumente, d);
    aufruf->aufruf.dahinter_als = art;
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

// `EigenesModul()`: wie `Info(Modul)` für das Modul, in dessen Datei der Aufruf steht
static void
sem_selbst_eigenes_modul_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    SYN_ausdruck_t* aufruf = knoten->ausdruck;
    knoten->datentyp = sem_selbst_ergebnis_typ(speicher, semantik, aufruf->aufruf.basis->symbol);
    if (aufruf->aufruf.ist_info)
    {
        return;
    }
    if (bis_feld_anzahl(aufruf->aufruf.argumente) != 0)
    {
        sem_selbst_melden(speicher, semantik, knoten->spanne, "»EigenesModul« erwartet kein Argument.");
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    if (semantik->ist_teilprogramm)
    {
        sem_selbst_melden(speicher, semantik, knoten->spanne,
            "»EigenesModul« steht in »#wenn« und Konstanten nicht zur Verfügung: Das Modul ist dort noch "
            "unvollständig.");
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    SYN_asb_t* asb = NULL;
    SEM_zone_t* zone = NULL;
    sem_selbst_modul_zu_datei(semantik, &knoten->spanne.von, semantik->zone, &asb, &zone);
    aufruf->aufruf.info_symbol =
        sem_symbol_zone(speicher, knoten->spanne, SYM_MODUL, SYM_BEHANDELT, zone->name, zone);
    aufruf->aufruf.ist_info = true;
}

static void
sem_speicher_bytes_als_analysieren(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, w32 mehrfach)
{
    SYN_ausdruck_t* aufruf = knoten->ausdruck;
    SEM_symbol_t* routine = aufruf->aufruf.basis->symbol;
    if (!sem_selbst_ist_modul_datei(knoten->spanne, routine->knoten))
    {
        sem_selbst_melden(speicher, semantik, knoten->spanne,
            "Diese Zeiger-Umdeutung ist dem Modul std/speicher vorbehalten.");
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    BIS_Feld(SYN_knoten_t*) argumente = aufruf->aufruf.ist_umdeuten
        ? aufruf->aufruf.erstellungszeit_argumente
        : aufruf->aufruf.argumente;
    if (bis_feld_anzahl(argumente) != 2)
    {
        sem_selbst_melden(speicher, semantik, knoten->spanne,
            "Erwartet einen Typ und eine Byte-Adresse.");
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    SEM_datentyp_t* typ = sem_generik_typ_argument(speicher, semantik, bis_feld_zgr_element(argumente, 0));
    if (!Datentyp_Gültig(typ))
    {
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    knoten->datentyp = mehrfach ? sem_datentyp_mehrfach_zeiger(speicher, typ) : sem_datentyp_zeiger(speicher, typ);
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

static void
sem_speicher_zeiger_als_bytes_analysieren(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    SYN_ausdruck_t* aufruf = knoten->ausdruck;
    SEM_symbol_t* routine = aufruf->aufruf.basis->symbol;
    if (!sem_selbst_ist_modul_datei(knoten->spanne, routine->knoten))
    {
        sem_selbst_melden(speicher, semantik, knoten->spanne,
            "»ZeigerAlsBytes« ist dem Modul std/speicher vorbehalten.");
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    if (bis_feld_anzahl(aufruf->aufruf.argumente) != 1)
    {
        sem_selbst_melden(speicher, semantik, knoten->spanne, "»ZeigerAlsBytes« erwartet genau einen Zeiger.");
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    SYN_knoten_t* arg = bis_feld_zgr_element(aufruf->aufruf.argumente, 0);
    sem_ausdruck_analysieren(speicher, semantik, arg, NULL);
    if (Datentyp_Gültig(arg->datentyp) && arg->datentyp->art != SPF_DATENTYP_ART_ZEIGER &&
        arg->datentyp->art != SPF_DATENTYP_ART_GENERIK_PARAM)
    {
        sem_selbst_melden(speicher, semantik, arg->spanne, "»ZeigerAlsBytes« erwartet einen Zeiger (*T oder [*]T).");
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    knoten->datentyp = sem_datentyp_mehrfach_zeiger(speicher, semantik->typen.n8);
    aufruf->aufruf.ist_umdeuten = true;
}

static void
sem_speicher_typ_abfrage_analysieren(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, g32 art)
{
    SYN_ausdruck_t* aufruf = knoten->ausdruck;
    BIS_Feld(SYN_knoten_t*) argumente = aufruf->aufruf.typ_abfrage != 0
        ? aufruf->aufruf.erstellungszeit_argumente
        : aufruf->aufruf.argumente;
    if (bis_feld_anzahl(argumente) != 1)
    {
        sem_selbst_melden(speicher, semantik, knoten->spanne, "Erwartet genau einen Typ als Argument.");
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    SEM_datentyp_t* typ = sem_generik_typ_argument(speicher, semantik, bis_feld_zgr_element(argumente, 0));
    if (!Datentyp_Gültig(typ))
    {
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    if (typ->symbol != NULL && typ->art != SPF_DATENTYP_ART_GENERIK_PARAM)
    {
        sem_datentyp_abschließen(speicher, semantik, typ->symbol, typ, false);
    }
    aufruf->aufruf.info_datentyp = typ;
    aufruf->aufruf.typ_abfrage = art;
    if (bis_feld_anzahl(aufruf->aufruf.erstellungszeit_argumente) == 0)
    {
        aufruf->aufruf.erstellungszeit_argumente = argumente;
        aufruf->aufruf.argumente = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    }
    knoten->datentyp = semantik->typen.n64;
}

// Aufruf einer eingebauten Routine aus std/selbst oder std/speicher; `unwahr`, wenn `basis` keine ist
static w32
sem_selbst_aufruf_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_symbol_t* basis)
{
    switch (sem_selbst_eingebaut(basis))
    {
        case SYN_EINGEBAUT_INFO: sem_selbst_info_analysieren(speicher, semantik, knoten); return true;
        case SYN_EINGEBAUT_DAHINTER: sem_selbst_dahinter_analysieren(speicher, semantik, knoten); return true;
        case SYN_EINGEBAUT_UMDEUTEN: sem_selbst_umdeuten_analysieren(speicher, semantik, knoten); return true;
        case SYN_EINGEBAUT_EIGENES_MODUL:
            sem_selbst_eigenes_modul_analysieren(speicher, semantik, knoten);
            return true;
        case SYN_EINGEBAUT_BYTES_ALS_ZEIGER:
            sem_speicher_bytes_als_analysieren(speicher, semantik, knoten, false);
            return true;
        case SYN_EINGEBAUT_BYTES_ALS_MEHRFACH:
            sem_speicher_bytes_als_analysieren(speicher, semantik, knoten, true);
            return true;
        case SYN_EINGEBAUT_ZEIGER_ALS_BYTES:
            sem_speicher_zeiger_als_bytes_analysieren(speicher, semantik, knoten);
            return true;
        case SYN_EINGEBAUT_TYP_GRÖSSE:
            sem_speicher_typ_abfrage_analysieren(speicher, semantik, knoten, 1);
            return true;
        case SYN_EINGEBAUT_TYP_AUSRICHTUNG:
            sem_speicher_typ_abfrage_analysieren(speicher, semantik, knoten, 2);
            return true;
        case SYN_EINGEBAUT_IST_DAHINTER: sem_selbst_dahinter_als_analysieren(speicher, semantik, knoten, 1); return true;
        case SYN_EINGEBAUT_DAHINTER_ALS: sem_selbst_dahinter_als_analysieren(speicher, semantik, knoten, 2); return true;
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
