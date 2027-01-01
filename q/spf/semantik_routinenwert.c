// Routinen als Werte (sss-5j4, sss-h1a): Ein Routinenname ohne Aufruf ist die Adresse der Routine, ein Wort groß.
//
// Vom Typ des Werts bleibt nur die Signatur: `..T` ist eine Folge `[]T`, das `ego` einer Methode ihr erster
// Parameter. Was erst der Aufruf festlegt, muss vorher feststehen: Eine generische Routine wird mit dem erwarteten
// Routinentyp ausgeprägt, eine Methode nennt ihren Typ (`Vek/Länge`).
//
// Dazu die Meldungen, wenn ein Aufruf keine Routine nennt (sss-hu6x).
//
// Wird nach `semantik_schranke.c` eingebunden. Überladungen wählt `sem_überladung_als_wert_wählen`.

static void
sem_routinenwert_melden(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, const char* text)
{
    spf_diagnostik_melden_fehler_routinenwert(
        speicher, semantik->diagnostik, knoten->spanne, sem_text_kopieren(speicher, text, (g64)strlen(text)));
    knoten->datentyp = semantik->typen.ungültig;
}

// Macht aus `knoten`, der die Routine `symbol` mit fertiger Signatur nennt, einen Wert, oder meldet, warum nicht
static void
sem_routinenwert_bilden(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, const SEM_symbol_t* symbol)
{
    const char* grund = sem_routine_kein_wert_grund(symbol->knoten);
    if (grund != NULL)
    {
        sem_routinenwert_melden(speicher, semantik, knoten, grund);
        return;
    }
    knoten->datentyp = sem_routinenwert_typ(speicher, symbol->datentyp);
}

// Ein Routinenname, der nicht direkt aufgerufen wird, ist ein Wert. Welche Überladung oder Ausprägung gemeint ist,
// sagt erst der erwartete Typ (`sem_ausdruck_analysieren`)
static void
sem_routine_wert_prüfen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    SEM_symbol_t* symbol = knoten->symbol;
    if (knoten->ist_aufruf_ziel || symbol == NULL || symbol->art != SYM_ROUTINE || symbol->ist_überladen ||
        !Datentyp_Gültig(knoten->datentyp) || knoten->datentyp->art != SPF_DATENTYP_ART_ROUTINE ||
        knoten->datentyp->ist_generisch_vorlage)
    {
        return;
    }
    // Bei Vorwärtsbezügen fehlt die Signatur noch
    if (symbol->knoten != NULL && symbol->knoten->art == AST_KNOTEN_DEKLARATION_ROUTINE)
    {
        sem_routine_signatur_vorbereiten(speicher, semantik, symbol, symbol->knoten);
    }
    sem_routinenwert_bilden(speicher, semantik, knoten, symbol);
}

static w32
sem_ist_generische_als_wert(const SYN_knoten_t* knoten)
{
    return (knoten->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER || knoten->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT) &&
        !knoten->ist_aufruf_ziel && knoten->symbol != NULL && knoten->symbol->art == SYM_ROUTINE &&
        knoten->symbol->knoten != NULL && Datentyp_Gültig(knoten->datentyp) &&
        knoten->datentyp->art == SPF_DATENTYP_ART_ROUTINE && knoten->datentyp->ist_generisch_vorlage;
}

// Eine generische Routine als Wert (`f | (G32) -> G32 = Name`): Die Parameter des erwarteten Routinentyps bestimmen
// an den `?`-Stellen die Typen, wie es sonst die Argumente tun
static void
sem_generische_als_wert_wählen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* ziel, SEM_datentyp_t* erwartet)
{
    SEM_symbol_t* vorlage = ziel->symbol;
    SYN_knoten_t* dekl = vorlage->knoten;
    SYN_knoten_t* namensknoten = bis_feld_zgr_element(dekl->deklaration->namen, 0);
    BIS_text_t name = SynAusdr_Text(namensknoten).wert;
    int name_größe = (int)(name.größe < 80 ? name.größe : 80);
    w32 ist_methode = dekl->deklaration->routine.ausdruck->ausdruck->routine.ist_methode; // hat kein `#prägen`
    char text[448];

    ziel->datentyp = semantik->typen.ungültig;
    const char* grund = sem_routine_kein_wert_grund(dekl);
    if (grund != NULL)
    {
        sem_routinenwert_melden(speicher, semantik, ziel, grund);
        return;
    }
    if (erwartet != NULL && !Datentyp_Gültig(erwartet))
    {
        return; // schon gemeldet
    }
    if (erwartet == NULL || erwartet->art != SPF_DATENTYP_ART_ROUTINE)
    {
        snprintf(text, sizeof(text),
            "»%.*s« ist eine generische Routine: Als Wert braucht sie einen erwarteten Routinentyp, der ihre Typen "
            "bestimmt (f | (G32) -> G32 = …)%s.", name_größe, name.daten,
            ist_methode ? "" : ", oder »#prägen« legt sie fest");
        sem_routinenwert_melden(speicher, semantik, ziel, text);
        return;
    }

    BIS_feld_t gparams = dekl->deklaration->generik_parameter;
    BIS_feld_t parameter = dekl->deklaration->routine.ausdruck->ausdruck->routine.parameter;
    g32 anzahl = bis_feld_anzahl(gparams);
    sem_generik_arten_klären(semantik, vorlage, gparams);
    if (bis_feld_anzahl(parameter) != bis_feld_anzahl(erwartet->routine.parameter))
    {
        snprintf(text, sizeof(text), "Die generische Routine »%.*s« und der erwartete Routinentyp haben verschieden "
            "viele Parameter (%d und %d).", name_größe, name.daten, (int)bis_feld_anzahl(parameter),
            (int)bis_feld_anzahl(erwartet->routine.parameter));
        sem_routinenwert_melden(speicher, semantik, ziel, text);
        return;
    }

    SEM_datentyp_t** typen = speicher->Anfordern(speicher, (g64)anzahl * (g64)sizeof(SEM_datentyp_t*));
    g64* konst = speicher->Anfordern(speicher, (g64)anzahl * (g64)sizeof(g64));
    w32* gebunden = speicher->Anfordern(speicher, (g64)anzahl * (g64)sizeof(w32));
    w32* ist_konst = speicher->Anfordern(speicher, (g64)anzahl * (g64)sizeof(w32));
    memset(typen, 0, (size_t)anzahl * sizeof(SEM_datentyp_t*));
    memset(konst, 0, (size_t)anzahl * sizeof(g64));
    memset(gebunden, 0, (size_t)anzahl * sizeof(w32));
    for (g32 i = 0; i < bis_feld_anzahl(parameter); ++i)
    {
        SYN_knoten_t* p = bis_feld_zgr_element(parameter, i);
        sem_generik_unifizieren(p->deklaration->spezifizierung,
            *(SEM_datentyp_t**)bis_feld_zgr_element(erwartet->routine.parameter, i), gparams, typen, konst, gebunden);
    }
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_generik_param_t* gp = bis_feld_zgr_element(gparams, i);
        ist_konst[i] = gp->ist_konst;
        if (gp->argument_position >= 0 || !gebunden[i])
        {
            snprintf(text, sizeof(text),
                "»%.*s« ist eine generische Routine, und der erwartete Routinentyp bestimmt »%.*s« nicht. %s",
                name_größe, name.daten, (int)(gp->name.größe < 80 ? gp->name.größe : 80), gp->name.daten,
                ist_methode ? "Ein Lambda legt es am Aufruf fest."
                    : "»#prägen« legt es fest, oder ein Lambda am Aufruf.");
            sem_routinenwert_melden(speicher, semantik, ziel, text);
            return;
        }
        if (gp->ist_konst)
        {
            typen[i] = semantik->typen.n64;
        }
    }

    SEM_monomorph_routine_t* mono = sem_generik_routine_instanziieren(
        speicher, semantik, vorlage, typen, konst, ist_konst, anzahl, ziel->spanne);
    if (mono == NULL)
    {
        return; // gemeldet
    }
    ziel->symbol = mono->symbol;
    ziel->datentyp = sem_routinenwert_typ(speicher, mono->datentyp);
}

// `Typ/Methode` ohne Aufruf ist die Methode als Wert, mit `ego` als erstem Parameter; auch `(Typ als Vertrag)/Methode`
// und assoziierte Funktionen. Unwahr, wenn der Zugriff etwas anderes meint
static w32
sem_methode_als_wert_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SYN_knoten_t* basis)
{
    w32 typ_als = basis->art == AST_KNOTEN_AUSDRUCK_TYP_ALS;
    SEM_datentyp_t* typ = basis->datentyp;
    if (knoten->ist_aufruf_ziel || !Datentyp_Gültig(typ) ||
        (!typ_als && (basis->symbol == NULL || basis->symbol->art != SYM_DATENTYP)))
    {
        return false;
    }
    SYN_knoten_t* eigenschaft = knoten->ausdruck->eigenschaft.eigenschaft;
    BIS_text_t name = eigenschaft->ausdruck->bezeichner.wert;
    if (typ->art == SPF_DATENTYP_ART_VARIANTE && !typ_als)
    {
        sem_datentyp_abschließen(speicher, semantik, typ->symbol, typ, false);
        if (sem_datentyp_variante_suchen(typ, name) >= 0)
        {
            return false;
        }
    }

    SEM_datentyp_t* von = NULL;
    if (typ->art == SPF_DATENTYP_ART_VERTRAG && !typ_als)
    {
        if (sem_vertrag_methode_mit_ober_suchen(typ, name, &von) == NULL)
        {
            return false;
        }
        sem_routinenwert_melden(speicher, semantik, knoten,
            "Welche Methode gemeint ist, entscheidet der Typ: Als Wert geht »(Typ als Vertrag)/Methode«.");
        return true;
    }

    SEM_datentyp_t* vertrag = NULL;
    if (typ_als)
    {
        vertrag = sem_spezifizierung_analysieren(speicher, semantik, basis->ausdruck->typ_als.vertrag_spez);
        if (!Datentyp_Gültig(vertrag) || vertrag->art != SPF_DATENTYP_ART_VERTRAG)
        {
            knoten->datentyp = semantik->typen.ungültig; // gemeldet
            return true;
        }
    }

    // Von einem offenen Typparameter ist nur bekannt, was seine Schranken versprechen
    if (typ->art == SPF_DATENTYP_ART_GENERIK_PARAM)
    {
        w32 mehrdeutig = false;
        w32 erfüllt = !typ_als || sem_typ_implementiert_vertrag(semantik, typ, vertrag);
        SEM_datentyp_vertrag_methode_t* vm = !erfüllt ? NULL
            : typ_als ? sem_vertrag_methode_mit_ober_suchen(vertrag, name, &von)
            : sem_schranken_methode_suchen(typ->generik_param.schranken, name, &von, &mehrdeutig);
        if (vm == NULL)
        {
            sem_routinenwert_melden(speicher, semantik, knoten, mehrdeutig
                ? "Mehrere Schranken haben eine Methode dieses Namens: »(T als Vertrag)/Methode« nennt den Vertrag."
                : "Methode ist durch keine Vertragsschranke des Typparameters garantiert.");
            return true;
        }
        if (sem_ist_generische_routine(vm->deklaration))
        {
            sem_routinenwert_melden(speicher, semantik, knoten,
                "Eine generische Methode eines Typparameters kann kein Wert sein; ein Lambda ruft sie auf.");
            return true;
        }
        SEM_zone_t* zone = spf_sem_zone(speicher, bis_text("gp_wert"), sem_vertrag_heimat(semantik, von));
        SEM_symbol_t ego = sem_symbol_datentyp(
            speicher, knoten->spanne, SYM_DATENTYP, SYM_BEHANDELT, bis_text(SCHLÜSSELWORT_EGO_TYP), typ);
        sem_registrieren_symbol(speicher, semantik, zone, ego.name, &ego);
        SEM_datentyp_t* signatur = sem_vertrag_methode_signatur(speicher, semantik, vm, zone);
        sem_verweis_auf(semantik, name, eigenschaft->spanne, vm->deklaration->spanne, SPF_NAME_METHODE, signatur);
        knoten->symbol = NULL;
        knoten->datentyp = sem_routinenwert_typ(speicher, signatur);
        eigenschaft->datentyp = knoten->datentyp;
        return true;
    }

    // Im ausgeprägten Rumpf meint `T/M` weiter die Methode aus der Schranke von `T`
    w32 schranke_mehrdeutig = false;
    if (vertrag == NULL && basis->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        vertrag = sem_schranke_in_zone_suchen(
            semantik->zone, &basis->ausdruck->bezeichner.wert, typ, name, &schranke_mehrdeutig);
    }
    w32 mehrdeutig = false;
    SEM_impl_methode_t* methode = schranke_mehrdeutig ? NULL : sem_methode_für_typ_suchen(
        speicher, semantik, typ, name, vertrag, NULL, &mehrdeutig);
    mehrdeutig = mehrdeutig || schranke_mehrdeutig;
    if (methode == NULL || methode->symbol == NULL)
    {
        if (!mehrdeutig && !typ_als)
        {
            return false;
        }
        sem_routinenwert_melden(speicher, semantik, knoten, mehrdeutig
            ? "Mehrere Verträge haben eine Methode dieses Namens: »(Typ als Vertrag)/Methode« nennt den Vertrag."
            : "Der Typ erfüllt diesen Vertrag nicht, oder der Vertrag hat keine Methode dieses Namens.");
        return true;
    }
    sem_verweis_auf(semantik, name, eigenschaft->spanne, methode->deklaration->spanne, SPF_NAME_METHODE,
        methode->symbol->datentyp);
    eigenschaft->symbol = methode->symbol;
    eigenschaft->datentyp = methode->symbol->datentyp;
    knoten->symbol = methode->symbol;
    knoten->datentyp = methode->symbol->datentyp;
    if (vertrag == NULL)
    {
        sem_methode_überladung_kennzeichnen(speicher, semantik, typ, methode);
    }
    sem_routine_wert_prüfen(speicher, semantik, knoten);
    return true;
}

// `v/Methode` ohne Aufruf müsste sich `v` merken, ein Routinenwert ist aber nur eine Adresse. Unwahr, wenn `typ`
// keine solche Methode hat
static w32
sem_gebundene_methode_melden(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* typ)
{
    SYN_knoten_t* basis = knoten->ausdruck->eigenschaft.basis;
    BIS_text_t name = knoten->ausdruck->eigenschaft.eigenschaft->ausdruck->bezeichner.wert;
    if (knoten->ist_aufruf_ziel || (basis->symbol != NULL && basis->symbol->art == SYM_DATENTYP))
    {
        return false;
    }
    w32 mehrdeutig = false;
    SEM_impl_methode_t* methode = sem_methode_für_typ_suchen(speicher, semantik, typ, name, NULL, NULL, &mehrdeutig);
    if (!mehrdeutig && (methode == NULL || !methode->ist_methode))
    {
        return false;
    }
    BIS_text_t typ_name = sem_typ_kurzname(speicher, typ);
    char text[512];
    snprintf(text, sizeof(text),
        "»%.*s« ist eine Methode, und ein Routinenwert merkt sich kein »ego«. Als Wert geht »%.*s/%.*s« mit »ego« als "
        "erstem Parameter; an einen Wert gebunden geht nur eine Closure: (…) mit (…) { … }.",
        (int)(name.größe < 60 ? name.größe : 60), name.daten,
        (int)(typ_name.größe < 100 ? typ_name.größe : 100), typ_name.daten,
        (int)(name.größe < 60 ? name.größe : 60), name.daten);
    sem_routinenwert_melden(speicher, semantik, knoten, text);
    return true;
}

// `x/N(…)`, aber `N` hat kein `ego`
static void
sem_ohne_ego_melden(
    BIS_speicher_t* speicher, SEM_t* semantik, SPF_spanne_t spanne, BIS_text_t name, SEM_datentyp_t* typ)
{
    BIS_text_t typ_name = sem_typ_kurzname(speicher, typ);
    char text[320];
    snprintf(text, sizeof(text), "»%.*s« hat kein »ego« und wird über den Typ aufgerufen: %.*s/%.*s(…).",
        (int)(name.größe < 60 ? name.größe : 60), name.daten,
        (int)(typ_name.größe < 100 ? typ_name.größe : 100), typ_name.daten,
        (int)(name.größe < 60 ? name.größe : 60), name.daten);
    spf_diagnostik_melden_fehler_nicht_aufrufbar(
        speicher, semantik->diagnostik, spanne, sem_text_kopieren(speicher, text, (g64)strlen(text)));
}

// Wie oben für den Aufruf an einem Wert vom Typ `typ`. Unwahr, wenn der keine solche Funktion hat
static w32
sem_aufruf_ohne_ego_melden(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* typ)
{
    SYN_knoten_t* basis = knoten->ausdruck->eigenschaft.basis;
    SYN_knoten_t* eigenschaft = knoten->ausdruck->eigenschaft.eigenschaft;
    if (!knoten->ist_aufruf_ziel || (basis->symbol != NULL && basis->symbol->art == SYM_DATENTYP))
    {
        return false;
    }
    BIS_text_t name = eigenschaft->ausdruck->bezeichner.wert;
    w32 mehrdeutig = false;
    SEM_impl_methode_t* methode = sem_methode_für_typ_suchen(speicher, semantik, typ, name, NULL, NULL, &mehrdeutig);
    if (methode == NULL || methode->ist_methode)
    {
        return false;
    }
    sem_ohne_ego_melden(speicher, semantik, eigenschaft->spanne, name, typ);
    return true;
}

// Der Aufruf `knoten` ruft etwas auf, das keine Routine ist: sagt, was es ist und was stattdessen geht
static void
sem_nicht_aufrufbar_melden(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    SYN_knoten_t* basis = knoten->ausdruck->aufruf.basis;
    SYN_knoten_t* kern = sem_ohne_klammern(basis);
    SEM_symbol_t* symbol = kern != NULL ? kern->symbol : NULL;
    SEM_datentyp_t* typ = sem_datentyp_voll(basis != NULL ? basis->datentyp : NULL);
    BIS_text_t name = sem_aufruf_name(basis);
    BIS_text_t typ_name = typ != NULL ? sem_typ_kurzname(speicher, typ) : bis_text("");
    // Auch ein Literal trägt das Symbol seines Typs
    w32 ist_typ = typ != NULL && symbol != NULL && symbol->art == SYM_DATENTYP &&
        (name.größe > 0 || kern->art == AST_KNOTEN_AUSDRUCK_GENERIK_INSTANZ || kern->art == AST_KNOTEN_AUSDRUCK_INDEX);
    if (name.größe == 0 && ist_typ)
    {
        name = typ_name; // `Liste[G32](…)`
    }
    name.größe = name.größe < 80 ? name.größe : 80;
    typ_name.größe = typ_name.größe < 160 ? typ_name.größe : 160;
    int n = (int)name.größe;
    int tn = (int)typ_name.größe;

    char wer[128] = "Dieser Ausdruck";
    if (n > 0)
    {
        snprintf(wer, sizeof(wer), "»%.*s«", n, name.daten);
    }
    char text[640];
    if (symbol != NULL && symbol->art == SYM_MODUL)
    {
        snprintf(text, sizeof(text), "%s ist ein Modul und keine Routine. Seine Routinen heißen %.*s/Name(…).",
            wer, n, name.daten);
    }
    else if (typ == NULL)
    {
        snprintf(text, sizeof(text), "%s ist keine Routine und lässt sich nicht aufrufen.", wer);
    }
    else if (ist_typ && (sem_datentyp_ist_arithmetisch(typ) || typ->art == SPF_DATENTYP_ART_BOOL))
    {
        int anzahl = (int)bis_feld_anzahl(knoten->ausdruck->aufruf.argumente);
        snprintf(text, sizeof(text), "Die Umwandlung »%.*s(…)« nimmt genau 1 Argument, hier %s.", n, name.daten,
            anzahl == 0 ? "steht keines" : "stehen mehrere");
        spf_diagnostik_melden_fehler_argumentzahl(speicher, semantik->diagnostik, knoten->spanne,
            sem_text_kopieren(speicher, text, (g64)strlen(text)));
        return;
    }
    else if (ist_typ && (typ->art == SPF_DATENTYP_ART_SCHABLONE || typ->art == SPF_DATENTYP_ART_VEREINIGUNG))
    {
        snprintf(text, sizeof(text), "%s ist eine %s und keine Routine. Einen Wert schreibt man so: "
            "x | %.*s = { /feld = … }.", wer, typ->art == SPF_DATENTYP_ART_SCHABLONE ? "Schablone" : "Vereinigung",
            n, name.daten);
    }
    else if (ist_typ && typ->art == SPF_DATENTYP_ART_VARIANTE)
    {
        snprintf(text, sizeof(text), "%s ist eine Variante und keine Routine. Einen Wert baut einer ihrer Fälle: "
            "%.*s/Fall(…).", wer, n, name.daten);
    }
    else if (ist_typ)
    {
        snprintf(text, sizeof(text), "%s ist ein %s und keine Routine.", wer,
            typ->art == SPF_DATENTYP_ART_VERTRAG ? "Vertrag" : "Typ");
    }
    else
    {
        // Eine Routine steckt dahinter: im Zeiger oder in `Option[(…) -> …]`
        w32 ist_option = false;
        for (g32 i = 0; typ->art == SPF_DATENTYP_ART_VARIANTE && typ->variante.ist_nische &&
            i < bis_feld_anzahl(typ->variante.einträge); ++i)
        {
            SEM_datentyp_variante_eintrag_t* fall = bis_feld_zgr_element(typ->variante.einträge, i);
            ist_option = ist_option ||
                (fall->einzel_typ != NULL && fall->einzel_typ->art == SPF_DATENTYP_ART_ROUTINE);
        }
        const char* hilfe = "";
        if (typ->art == SPF_DATENTYP_ART_ZEIGER && typ->zeiger.basis != NULL &&
            typ->zeiger.basis->art == SPF_DATENTYP_ART_ROUTINE)
        {
            hilfe = " Durch den Zeiger ruft man so auf: (*f)(…).";
        }
        else if (ist_option)
        {
            hilfe = " Sie kann fehlen, darum erst auspacken: wenn /Etwas(g) = f { g(…). }.";
        }
        snprintf(text, sizeof(text), "%s ist vom Typ »%.*s« und keine Routine.%s", wer, tn, typ_name.daten, hilfe);
    }
    spf_diagnostik_melden_fehler_nicht_aufrufbar(speicher, semantik->diagnostik,
        basis != NULL ? basis->spanne : knoten->spanne, sem_text_kopieren(speicher, text, (g64)strlen(text)));
}

// Das Symbol, wenn `k` ein Modul oder einen Typ nennt (`M`, `T`, `M/T`, `Liste[G32]`), sonst NULL
static SEM_symbol_t*
sem_name_ohne_wert(const SYN_knoten_t* k)
{
    const SYN_knoten_t* basis = NULL;
    switch (k->art)
    {
        case AST_KNOTEN_AUSDRUCK_BEZEICHNER: break;
        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            basis = k->ausdruck->eigenschaft.basis;
            if (basis->symbol == NULL || basis->symbol->art != SYM_MODUL)
            {
                return NULL;
            }
        } break;
        case AST_KNOTEN_AUSDRUCK_INDEX:
        case AST_KNOTEN_AUSDRUCK_GENERIK_INSTANZ:
        {
            basis = k->art == AST_KNOTEN_AUSDRUCK_INDEX
                ? k->ausdruck->index.basis : k->ausdruck->generik_instanz.basis;
            if (!Datentyp_Gültig(k->datentyp) || basis->symbol == NULL || basis->symbol->art != SYM_DATENTYP ||
                basis->datentyp == NULL || !basis->datentyp->ist_generisch_vorlage)
            {
                return NULL;
            }
            return basis->symbol;
        }
        default: return NULL;
    }
    return k->symbol != NULL && (k->symbol->art == SYM_MODUL || k->symbol->art == SYM_DATENTYP) ? k->symbol : NULL;
}

// Meldet ein Modul oder einen Typ an einer Stelle, an der ein Wert stehen muss. Bei der Auswahl einer Überladung
// bleibt der Name stehen, denn das Argument kann zu `?T | typ` gehören
static w32
sem_name_als_wert_melden(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* wurzel, SYN_knoten_t* ziel)
{
    if (wurzel->darf_name_sein || wurzel->ist_aufruf_ziel || ziel->darf_name_sein || ziel->ist_aufruf_ziel ||
        semantik->argumente_vorab > 0)
    {
        return false;
    }
    const SEM_symbol_t* symbol = sem_name_ohne_wert(ziel);
    if (symbol == NULL)
    {
        return false;
    }

    SEM_datentyp_t* typ = sem_datentyp_voll(ziel->datentyp);
    w32 ist_modul = symbol->art == SYM_MODUL;
    BIS_text_t name = ziel->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER || ist_modul || !Datentyp_Gültig(typ)
        ? symbol->name : sem_typ_kurzname(speicher, typ);
    wurzel->datentyp = semantik->typen.ungültig;
    ziel->datentyp = semantik->typen.ungültig;

    // Manche Ausdrücke werden mehrmals analysiert, Rümpfe generischer Routinen je Ausprägung
    for (g32 i = 0; i < bis_feld_anzahl(semantik->diagnostik->meldungen); ++i)
    {
        const SPF_meldung_t* m = bis_feld_zgr_element(semantik->diagnostik->meldungen, i);
        if (m->fehler != NULL && m->fehler->kennung == SPF_FEHLER_KENNUNG_KEIN_WERT &&
            m->spanne.von.versatz == ziel->spanne.von.versatz &&
            bis_text_ist_gleich(spf_stelle_datei(&m->spanne.von), spf_stelle_datei(&ziel->spanne.von)))
        {
            return true;
        }
    }

    int n = (int)(name.größe < 120 ? name.größe : 120);
    char hilfe[256] = "";
    const char* art = "Typ";
    const char* artikel = "ein";
    if (ist_modul)
    {
        art = symbol->knoten != NULL && symbol->knoten->art == AST_KNOTEN_DEKLARATION_BIBLIOTHEK
            ? "Namensbereich" : "Modul";
        snprintf(hilfe, sizeof(hilfe), " Was darin steht, heißt %.*s/Name.", n, name.daten);
    }
    else if (Datentyp_Gültig(typ))
    {
        if (typ->art == SPF_DATENTYP_ART_SCHABLONE || typ->art == SPF_DATENTYP_ART_VEREINIGUNG)
        {
            art = typ->art == SPF_DATENTYP_ART_SCHABLONE ? "Schablone" : "Vereinigung";
            artikel = "eine";
            snprintf(hilfe, sizeof(hilfe), " Einen Wert schreibt man so: x | %.*s%s = { /feld = … }.", n, name.daten,
                typ->ist_generisch_vorlage ? "[…]" : "");
        }
        else if (typ->art == SPF_DATENTYP_ART_VARIANTE)
        {
            art = "Variante";
            artikel = "eine";
            snprintf(hilfe, sizeof(hilfe), " Einen Wert baut einer ihrer Fälle: %.*s/Fall.", n, name.daten);
        }
        else if (typ->art == SPF_DATENTYP_ART_VERTRAG)
        {
            art = "Vertrag";
        }
        else if (sem_datentyp_ist_arithmetisch(typ) || typ->art == SPF_DATENTYP_ART_BOOL)
        {
            snprintf(hilfe, sizeof(hilfe), " Umwandeln schreibt man so: %.*s(…).", n, name.daten);
        }
    }
    spf_diagnostik_melden_fehler_kein_wert(speicher, semantik->diagnostik, ziel->spanne,
        spf_diagnostik_formatieren(speicher, "»%.*s« ist %s %s und kein Wert.%s", n, name.daten, artikel, art, hilfe));
    return true;
}
