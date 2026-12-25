// Closures (sss-mxrs): Lambdas, die einen Vertrag erfüllen, `(x | G32) -> G32 mit (n; &summe) { … }`.
//
// Steht ein Lambda dort, wo ein Vertrag erwartet wird (`*dyn V`, `?F | V`, `*?F | V`), wird es eine namenlose
// Schablone mit den eingefangenen Werten als Feldern samt `impl V`, deren Methode der Rumpf ist. Absenkung und
// Backends kennen dadurch keine Closures. Der Ausdruck selbst ist das Kompositum dieser Schablone: ihr Wert, oder
// die Adresse des Platzes im Rahmen der umgebenden Routine, wenn ein Zeiger erwartet wird.
//
// Im Rumpf ist ein eingefangener Name ein »mit«-Alias: `n` wird zu `$closure/n` umgeschrieben. Alles andere von
// außen bleibt gesperrt wie im Lambda (`sem_lambda_fängt_ein`).

static SYN_knoten_t*
sem_ohne_klammern(const SYN_knoten_t* k)
{
    while (k != NULL && k->art == AST_KNOTEN_AUSDRUCK_KLAMMER && k->ausdruck != NULL)
    {
        k = k->ausdruck->klammer.ausdruck;
    }
    return (SYN_knoten_t*)k;
}

// Das Lambda, das `k` ist (auch in Klammern), sonst NULL
static SYN_ausdruck_t*
sem_ist_lambda(const SYN_knoten_t* k)
{
    k = sem_ohne_klammern(k);
    return k != NULL && k->art == AST_KNOTEN_AUSDRUCK_ROUTINE && k->ausdruck->routine.prägung_ziel == NULL
        ? k->ausdruck
        : NULL;
}

// Ein Lambda, das etwas einfängt
static w32
sem_ist_closure(const SYN_knoten_t* k)
{
    SYN_ausdruck_t* a = sem_ist_lambda(k);
    return a != NULL && a->routine.einfang != NULL;
}

// Merkt an einem Lambda, dass sein Platz nur so lange gebraucht wird, wie es dasteht (keine Schleifenwarnung)
static void
sem_closure_binden(const SYN_knoten_t* k)
{
    SYN_ausdruck_t* a = sem_ist_lambda(k);
    if (a != NULL)
    {
        a->routine.closure_gebunden = true;
    }
}

static g32
sem_closure_textlänge(BIS_text_t text)
{
    return (g32)(text.größe < 160 ? text.größe : 160);
}

static void
sem_closure_melden(BIS_speicher_t* speicher, SEM_t* semantik, SPF_spanne_t spanne, const char* text)
{
    spf_diagnostik_melden_fehler_routinenwert(
        speicher, semantik->diagnostik, spanne, sem_text_kopieren(speicher, text, (g64)strlen(text)));
}

// --- Vertrag ------------------------------------------------------------------------------------

typedef struct SEM_closure_vertrag_t
{
    BIS_Feld(SEM_datentyp_t*) verträge; // der Vertrag und alle Oberverträge, jeder einmal
    SEM_datentyp_t* besitzer;           // dessen Methode die Closure liefert
    SEM_datentyp_vertrag_methode_t* methode;
    g32 offen;         // Methoden ohne Vorgabe
    const char* grund; // warum keine Closure ihn erfüllen kann
} SEM_closure_vertrag_t;

static void
sem_closure_vertrag_sammeln(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* vertrag, SEM_closure_vertrag_t* erg)
{
    for (g32 i = 0; i < bis_feld_anzahl(erg->verträge); ++i)
    {
        if (*(SEM_datentyp_t**)bis_feld_zgr_element(erg->verträge, i) == vertrag)
        {
            return;
        }
    }
    if (vertrag->symbol != NULL && vertrag->deklaration != NULL)
    {
        sem_vertrag_analysieren(speicher, semantik, vertrag->symbol, vertrag->deklaration);
    }
    bis_feld_zgr_hinzufügen(speicher, &erg->verträge, &vertrag);

    if (bis_feld_anzahl(vertrag->vertrag.assoziierte_typen) > 0)
    {
        erg->grund = "er verlangt einen assoziierten Typ";
    }
    if (bis_feld_anzahl(vertrag->vertrag.assoziierte_konstanten) > 0)
    {
        erg->grund = "er verlangt eine assoziierte Konstante";
    }
    for (g32 i = 0; i < bis_feld_anzahl(vertrag->vertrag.methoden); ++i)
    {
        SEM_datentyp_vertrag_methode_t* vm = bis_feld_zgr_element(vertrag->vertrag.methoden, i);
        if (vm->hat_standard_rumpf)
        {
            continue;
        }
        erg->offen += 1;
        erg->besitzer = vertrag;
        erg->methode = vm;
        if (!vm->ist_methode)
        {
            erg->grund = "seine Routine nimmt kein »ego«";
        }
        else if (bis_feld_anzahl(vm->deklaration->deklaration->generik_parameter) > 0)
        {
            erg->grund = "seine Methode ist generisch";
        }
    }
    for (g32 i = 0; i < bis_feld_anzahl(vertrag->vertrag.super_verträge); ++i)
    {
        sem_closure_vertrag_sammeln(speicher, semantik,
            *(SEM_datentyp_t**)bis_feld_zgr_element(vertrag->vertrag.super_verträge, i), erg);
    }
}

// Kann eine Closure `vertrag` erfüllen? Genau eine Methode darf offen sein, Oberverträge mitgezählt
static w32
sem_closure_vertrag_passt(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* vertrag, SEM_closure_vertrag_t* erg)
{
    memset(erg, 0, sizeof(*erg));
    erg->verträge = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
    sem_closure_vertrag_sammeln(speicher, semantik, vertrag, erg);
    if (erg->grund == NULL && erg->offen != 1)
    {
        erg->grund = erg->offen == 0 ? "er hat keine Methode ohne Vorgabe" : "er hat mehrere Methoden ohne Vorgabe";
    }
    return erg->grund == NULL;
}

// Zur Auswahl einer Überladung: Kann das Lambda `arg` den Vertrag erfüllen?
static w32
sem_closure_passt_zu_vertrag(
    BIS_speicher_t* speicher, SEM_t* semantik, const SYN_knoten_t* arg, SEM_datentyp_t* vertrag)
{
    SYN_ausdruck_t* a = sem_ist_lambda(arg);
    SEM_closure_vertrag_t v;
    if (a == NULL || !sem_closure_vertrag_passt(speicher, semantik, vertrag, &v))
    {
        return false;
    }
    SYN_knoten_t* r = v.methode->deklaration->deklaration->routine.ausdruck;
    return bis_feld_anzahl(r->ausdruck->routine.parameter) == bis_feld_anzahl(a->routine.parameter) + 1;
}

// Kann das Lambda `arg` für einen Parameter vom Typ `ziel` stehen?
static w32
sem_closure_passt_zu(BIS_speicher_t* speicher, SEM_t* semantik, const SYN_knoten_t* arg, SEM_datentyp_t* ziel)
{
    return sem_ist_lambda(arg) != NULL && sem_datentyp_ist_dyn_zeiger(ziel) && ziel->zeiger.basis->dyn.vertrag != NULL &&
        sem_closure_passt_zu_vertrag(speicher, semantik, arg, ziel->zeiger.basis->dyn.vertrag);
}

// --- Aufbau -------------------------------------------------------------------------------------

typedef enum SEM_closure_form_e
{
    SEM_CLOSURE_WERT,   // `?F | V`: die Schablone selbst
    SEM_CLOSURE_ZEIGER, // `*?F | V`: gilt nur für diesen Aufruf
    SEM_CLOSURE_DYN,    // `*dyn V`: der Empfänger kann den Zeiger aufheben
} SEM_closure_form_e;

// Wo der eingefangene Name deklariert ist: bei `n` und `&n` die Variable außen, sonst der Eintrag selbst
static SPF_spanne_t
sem_closure_namens_spanne(SEM_t* semantik, const SYN_ausdruck_kompositum_eigenschaft_t* e)
{
    const SYN_knoten_t* k = e->ausdruck;
    if (k->art == AST_KNOTEN_AUSDRUCK_UNÄR && k->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_ADRESSE)
    {
        k = k->ausdruck->unär.ausdruck;
    }
    // Vor `name = …` steht der Name ein zweites Mal, dann gilt er als neue Deklaration
    w32 ist_benannt = e->spanne.von.versatz != e->ausdruck->spanne.von.versatz;
    if (!ist_benannt && k->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(semantik->zone, e->name, true);
        if (Symbol_Gültig(symbol))
        {
            return symbol->spanne;
        }
    }
    sem_verweis_auf(semantik, e->name, e->spanne, e->spanne, SPF_NAME_VARIABLE, NULL);
    return e->spanne;
}

// Analysiert einen eingefangenen Ausdruck. Liefert seinen Typ oder NULL, wenn er ungültig ist (gemeldet)
static SEM_datentyp_t*
sem_closure_feld_typ(BIS_speicher_t* speicher, SEM_t* semantik, SYN_ausdruck_kompositum_eigenschaft_t* e)
{
    g32 gemeldet = bis_feld_anzahl(semantik->diagnostik->meldungen);
    sem_ausdruck_analysieren(speicher, semantik, e->ausdruck, NULL);
    SEM_datentyp_t* typ = sem_typ_konkretisieren(semantik, e->ausdruck->datentyp);
    if (Datentyp_Gültig(typ) && typ != e->ausdruck->datentyp)
    {
        sem_ausdruck_analysieren(speicher, semantik, e->ausdruck, typ);
    }
    if (Datentyp_Gültig(typ) && typ->symbol != NULL)
    {
        sem_datentyp_abschließen(speicher, semantik, typ->symbol, typ, false);
    }
    if (Datentyp_Gültig(typ) && typ->art != SPF_DATENTYP_ART_EINHEIT)
    {
        return typ;
    }
    if (bis_feld_anzahl(semantik->diagnostik->meldungen) == gemeldet)
    {
        char text[320];
        snprintf(text, sizeof(text), "»%.*s« hat hier keinen Typ, den die Closure einfangen kann.",
            (int)sem_closure_textlänge(e->name), e->name.daten);
        sem_closure_melden(speicher, semantik, e->spanne, text);
    }
    return NULL;
}

// Die namenlose Schablone mit den eingefangenen Werten; NULL, wenn einer davon ungültig ist (gemeldet)
static SEM_datentyp_t*
sem_closure_schablone(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, BIS_text_t name)
{
    BIS_Feld(SYN_knoten_t) namen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    bis_feld_zgr_hinzufügen(speicher, &namen, syn_ausdruck_bezeichner(speicher, knoten->spanne, name));
    SYN_knoten_t* dekl = syn_deklaration_schablone(
        speicher, knoten->spanne, namen, bis_feld_zgr(speicher, sizeof(SYN_knoten_t)));

    SEM_datentyp_t* typ = sem_datentyp_schablone(speicher, dekl);
    SEM_symbol_t* symbol = speicher->Anfordern(speicher, sizeof(SEM_symbol_t));
    *symbol = sem_symbol_datentyp(speicher, knoten->spanne, SYM_DATENTYP, SYM_BEHANDELT, name, typ);
    symbol->zone = spf_sem_zone(speicher, name, semantik->zone);
    symbol->knoten = dekl;
    typ->symbol = symbol;
    typ->modul_zone = semantik->zone;
    typ->ist_vorläufig = semantik->in_definitionsprüfung > 0;
    dekl->symbol = symbol;
    dekl->datentyp = typ;
    dekl->deklaration->symbol = symbol;

    g64 versatz = 0;
    SYN_knoten_t* einfang = knoten->ausdruck->routine.einfang;
    g32 anzahl = einfang != NULL ? bis_feld_anzahl(einfang->ausdruck->kompositum.eigenschaften) : 0;
    w32 gültig = true;
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e =
            bis_feld_zgr_element(einfang->ausdruck->kompositum.eigenschaften, i);
        SPF_spanne_t spanne = sem_closure_namens_spanne(semantik, e);
        SEM_datentyp_t* feld = sem_closure_feld_typ(speicher, semantik, e);
        if (feld == NULL)
        {
            gültig = false;
            continue;
        }

        g64 ausrichtung = feld->ausrichtung > 0 ? feld->ausrichtung : 1;
        typ->ausrichtung = ausrichtung > typ->ausrichtung ? ausrichtung : typ->ausrichtung;
        versatz = sem_datentyp_ausrichten(versatz, ausrichtung);
        sem_datentyp_schablone_eigenschaft_hinzufügen(speicher, typ, feld, versatz, e->name);
        versatz += feld->größe;

        SEM_symbol_t feld_symbol = sem_symbol_datentyp(speicher, spanne, SYM_VARIABLE, SYM_BEHANDELT, e->name, feld);
        sem_registrieren_symbol(speicher, semantik, symbol->zone, e->name, &feld_symbol);
    }
    if (!gültig)
    {
        return NULL;
    }
    if (anzahl == 0)
    {
        // Auch ohne Daten braucht `ego` eine Adresse
        sem_datentyp_schablone_eigenschaft_hinzufügen(speicher, typ, semantik->typen.n8, 0, bis_text("$leer"));
        versatz = 1;
    }
    typ->größe = sem_datentyp_ausrichten(versatz, typ->ausrichtung);
    typ->status = SPF_DATENTYP_STATUS_BEHANDELT;
    typ->ist_abgeschlossen = true;
    return typ;
}

// Die Methode der Closure: ihre Parameter hinter einem versteckten `ego` namens `$closure_…`, ihr Rumpf
static SYN_knoten_t*
sem_closure_methode(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* typ,
    const SEM_datentyp_vertrag_methode_t* vm)
{
    SYN_ausdruck_t* a = knoten->ausdruck;
    SPF_spanne_t spanne = a->routine.einfang->spanne;

    BIS_text_t versteckt = sem_markierung_neu(speicher, semantik, bis_text("$closure"));
    BIS_Feld(SYN_knoten_t) ego_namen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    bis_feld_zgr_hinzufügen(speicher, &ego_namen, syn_ausdruck_bezeichner(speicher, spanne, versteckt));
    SYN_knoten_t* ego_spez = syn_spezifizierung_bezeichner(speicher, spanne, typ->symbol->name);
    if (vm->ego_ist_zeiger)
    {
        ego_spez = syn_spezifizierung_zeiger(speicher, spanne, ego_spez);
    }

    BIS_Feld(Syn_Deklaration) parameter = bis_feld_zgr(speicher, sizeof(Syn_Deklaration));
    bis_feld_zgr_hinzufügen(speicher, &parameter, syn_deklaration_variable(
        speicher, spanne, ego_namen, ego_spez, syn_ausdruck_ungültig(speicher, spanne)));
    for (g32 i = 0; i < bis_feld_anzahl(a->routine.parameter); ++i)
    {
        bis_feld_zgr_hinzufügen(speicher, &parameter, bis_feld_zgr_element(a->routine.parameter, i));
    }

    SYN_knoten_t* routine = syn_ausdruck_routine(
        speicher, knoten->spanne, parameter, a->routine.rückgabe, a->routine.rumpf);
    routine->ausdruck->routine.rückgaben = a->routine.rückgaben;
    routine->ausdruck->routine.ist_methode = true;
    routine->ausdruck->routine.ego_ist_zeiger = vm->ego_ist_zeiger;

    BIS_Feld(SYN_knoten_t) namen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    bis_feld_zgr_hinzufügen(speicher, &namen, syn_ausdruck_bezeichner(speicher, knoten->spanne, vm->name));
    return syn_deklaration_routine(
        speicher, knoten->spanne, namen, syn_spezifizierung_ungültig(speicher, knoten->spanne), routine);
}

// Macht im Bereich der Closure-Methode die eingefangenen Namen sichtbar. Gerufen, bevor ihre Parameter
// dazukommen: ein gleichnamiger Parameter meldet sich dann selbst.
static void
sem_closure_namen_einführen(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* methode, SEM_datentyp_t* typ)
{
    methode->zone->ist_lambda = true;
    SYN_knoten_t* routine = methode->knoten->deklaration->routine.ausdruck;
    SYN_knoten_t* ego = bis_feld_zgr_element(routine->ausdruck->routine.parameter, 0);
    SYN_knoten_t* basis = bis_feld_zgr_element(ego->deklaration->namen, 0);
    for (g32 i = 0; i < bis_feld_anzahl(typ->symbol->zone->symbole); ++i)
    {
        SEM_symbol_t alias = *(SEM_symbol_t*)bis_feld_zgr_element(typ->symbol->zone->symbole, i);
        alias.mit_basis = basis;
        alias.ist_mit_alias = true;
        sem_registrieren_symbol(speicher, semantik, methode->zone, alias.name, &alias);
    }
}

// Nach der Signatur: Eingefangenes ist unveränderlich, und ohne `->` gilt die Rückgabe des Vertrags
static void
sem_closure_signatur_ergänzen(SEM_symbol_t* methode, const SEM_datentyp_t* vertrag_signatur)
{
    SYN_ausdruck_t* r = methode->knoten->deklaration->routine.ausdruck->ausdruck;
    SYN_knoten_t* ego = bis_feld_zgr_element(r->routine.parameter, 0);
    if (ego->symbol != NULL)
    {
        ego->symbol->zeigt_unveränderlich = true;
    }
    if (bis_feld_anzahl(r->routine.rückgaben) == 0 && !Spezifizierung_Gültig(r->routine.rückgabe))
    {
        methode->datentyp->routine.rückgabe = vertrag_signatur->routine.rückgabe;
        methode->datentyp->routine.rückgaben = vertrag_signatur->routine.rückgaben;
        methode->datentyp->routine.rückgabe_namen = vertrag_signatur->routine.rückgabe_namen;
        methode->datentyp->routine.rückgabe_standards = vertrag_signatur->routine.rückgabe_standards;
    }
}

// `(G32; *T) -> Bool` ohne das `ego` davor
static BIS_text_t
sem_closure_signatur_text(BIS_speicher_t* speicher, const SEM_datentyp_t* signatur)
{
    BIS_text_t text = bis_text("(");
    for (g32 i = 1; i < bis_feld_anzahl(signatur->routine.parameter); ++i)
    {
        text = sem_texte_verbinden(speicher, text, bis_text(i > 1 ? "; " : ""));
        text = sem_texte_verbinden(speicher, text,
            sem_typ_kurzname(speicher, *(SEM_datentyp_t**)bis_feld_zgr_element(signatur->routine.parameter, i)));
    }
    text = sem_texte_verbinden(speicher, text, bis_text(")"));
    g32 rückgaben = bis_feld_anzahl(signatur->routine.rückgaben);
    for (g32 i = 0; i < rückgaben; ++i)
    {
        text = sem_texte_verbinden(speicher, text, bis_text(i > 0 ? "; " : rückgaben > 1 ? " -> (" : " -> "));
        text = sem_texte_verbinden(speicher, text,
            sem_typ_kurzname(speicher, *(SEM_datentyp_t**)bis_feld_zgr_element(signatur->routine.rückgaben, i)));
    }
    return rückgaben > 1 ? sem_texte_verbinden(speicher, text, bis_text(")")) : text;
}

static void
sem_closure_signatur_melden(
    BIS_speicher_t* speicher, SEM_t* semantik, const SEM_impl_eintrag_t* impl,
    const SEM_datentyp_t* erwartet, const SEM_datentyp_t* vorhanden)
{
    BIS_text_t vertrag = sem_typ_kurzname(speicher, impl->vertrag_typ);
    BIS_text_t e = sem_closure_signatur_text(speicher, erwartet);
    BIS_text_t v = sem_closure_signatur_text(speicher, vorhanden);
    char text[640];
    snprintf(text, sizeof(text), "Die Closure passt nicht zum Vertrag »%.*s«: Er verlangt »%.*s«, sie ist »%.*s«.",
        (int)sem_closure_textlänge(vertrag), vertrag.daten, (int)sem_closure_textlänge(e), e.daten,
        (int)sem_closure_textlänge(v), v.daten);
    sem_closure_melden(speicher, semantik, impl->deklaration->spanne, text);
}

static const char*
sem_closure_verbot(const SYN_knoten_t* knoten)
{
    const SYN_ausdruck_t* a = knoten->ausdruck;
    if (a->routine.ist_methode)
    {
        return "Eine Closure nennt »ego« nicht als Parameter; »mit (ego)« fängt das der umgebenden Methode ein.";
    }
    if (bis_feld_anzahl(a->routine.generik_parameter) > 0)
    {
        return "Eine Closure ist nie generisch: ihre Parameter haben feste Typen.";
    }
    return sem_lambda_verbot(knoten);
}

// Alle Durchläufe teilen sich den Platz. Als `*dyn` kann der Empfänger den Zeiger aufheben; steht die Closure
// zuerst in einer Variablen, ist die Lebensdauer sichtbar
static void
sem_closure_schleife_prüfen(BIS_speicher_t* speicher, SEM_t* semantik, const SYN_knoten_t* knoten)
{
    const SYN_ausdruck_t* a = knoten->ausdruck;
    if (semantik->markierungen.anzahl_elemente == 0 || a->routine.closure_gebunden ||
        bis_feld_anzahl(a->routine.einfang->ausdruck->kompositum.eigenschaften) == 0)
    {
        return;
    }
    // Eine generische Routine wird je Ausprägung geprüft: eine Warnung genügt
    BIS_feld_t meldungen = semantik->diagnostik->meldungen;
    for (g32 i = 0; i < bis_feld_anzahl(meldungen); ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(meldungen, i);
        if (m->fehler != NULL && m->fehler->kennung == SPF_FEHLER_KENNUNG_CLOSURE_IN_SCHLEIFE &&
            m->spanne.von.versatz == knoten->spanne.von.versatz &&
            bis_text_ist_gleich(m->spanne.von.quelldatei, knoten->spanne.von.quelldatei))
        {
            return;
        }
    }
    spf_diagnostik_melden_warnung(speicher, semantik->diagnostik, knoten->spanne,
        bis_text("Alle Durchläufe der Schleife legen diese Closure an dieselbe Stelle. Behält der Empfänger den "
                 "Zeiger (Liste, Pool), sehen alle die Werte des letzten Durchlaufs. Braucht er ihn nur während "
                 "des Aufrufs, lege sie zuerst in eine Variable: f | *dyn V = (…) mit (…) { … }."),
        SPF_FEHLER_KENNUNG_CLOSURE_IN_SCHLEIFE);
}

// Je Vertrag ein `impl` für die Schablone `typ`: auch Oberverträge verlangen ihr eigenes
static void
sem_closure_impls_anlegen(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* typ,
    const SEM_closure_vertrag_t* v, BIS_Feld(SEM_impl_eintrag_t*)* erg)
{
    for (g32 i = 0; i < bis_feld_anzahl(v->verträge); ++i)
    {
        SEM_datentyp_t* vertrag = *(SEM_datentyp_t**)bis_feld_zgr_element(v->verträge, i);
        BIS_Feld(SYN_knoten_t) methoden = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
        if (vertrag == v->besitzer)
        {
            bis_feld_zgr_hinzufügen(
                speicher, &methoden, sem_closure_methode(speicher, semantik, knoten, typ, v->methode));
        }
        SEM_impl_eintrag_t* impl = bis_sf_anfügen(speicher, &semantik->impls);
        memset(impl, 0, sizeof(SEM_impl_eintrag_t));
        impl->deklaration = syn_deklaration_impl(speicher, knoten->spanne,
            syn_spezifizierung_ungültig(speicher, knoten->spanne),
            syn_spezifizierung_ungültig(speicher, knoten->spanne),
            methoden, bis_feld_zgr(speicher, sizeof(SYN_knoten_t)), bis_feld_zgr(speicher, sizeof(SYN_knoten_t)));
        impl->vertrag_typ = vertrag;
        impl->ziel_typ = typ;
        impl->ist_closure = true;
        impl->modul_quelle = bis_text("");
        impl->modul_zone = semantik->zone;
        impl->verworfen = semantik->in_definitionsprüfung > 0; // übersetzt wird erst die Ausprägung
        bis_sf_init(&impl->methoden);
        bis_sf_init(&impl->assoziierte_typen);
        bis_sf_init(&impl->assoziierte_konstanten);
        bis_feld_zgr_hinzufügen(speicher, erg, &impl);
    }
}

// Baut die Closure für `vertrag`. `knoten->datentyp` ist danach ihre Schablone oder ein Zeiger darauf.
static void
sem_closure_bauen(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* vertrag, SEM_closure_form_e form)
{
    SYN_ausdruck_t* a = knoten->ausdruck;
    knoten->datentyp = semantik->typen.ungültig;

    const char* grund = sem_closure_verbot(knoten);
    if (grund != NULL)
    {
        sem_closure_melden(speicher, semantik, knoten->spanne, grund);
        return;
    }
    SEM_closure_vertrag_t v;
    if (!sem_closure_vertrag_passt(speicher, semantik, vertrag, &v))
    {
        BIS_text_t name = sem_typ_kurzname(speicher, vertrag);
        char text[640];
        snprintf(text, sizeof(text),
            "Eine Closure kann »%.*s« nicht erfüllen: %s. Es geht nur ein Vertrag mit genau einer Methode ohne "
            "Vorgabe; sonst hilft eine Schablone mit »impl«.",
            (int)sem_closure_textlänge(name), name.daten, v.grund);
        sem_closure_melden(speicher, semantik, knoten->spanne, text);
        return;
    }

    char adresse[32];
    snprintf(adresse, sizeof(adresse), "%p:closure", (void*)speicher->Anfordern(speicher, 8));
    BIS_text_t name = sem_lambda_name(speicher, semantik, knoten->spanne, "Closure",
        sem_text_kopieren(speicher, adresse, (g64)strlen(adresse)));
    SEM_datentyp_t* typ = sem_closure_schablone(speicher, semantik, knoten, name);
    if (typ == NULL)
    {
        return;
    }
    if (a->routine.einfang == NULL)
    {
        a->routine.einfang = syn_ausdruck_kompositum(speicher, knoten->spanne,
            bis_feld_zgr(speicher, sizeof(SYN_ausdruck_kompositum_eigenschaft_t)), true, NULL);
    }
    a->routine.einfang->datentyp = typ;
    a->routine.closure_typ = typ;
    a->routine.closure_als_zeiger = form != SEM_CLOSURE_WERT;
    knoten->datentyp = form != SEM_CLOSURE_WERT ? sem_datentyp_zeiger(speicher, typ) : typ;

    BIS_Feld(SEM_impl_eintrag_t*) impls = bis_feld_zgr(speicher, sizeof(SEM_impl_eintrag_t*));
    sem_closure_impls_anlegen(speicher, semantik, knoten, typ, &v, &impls);
    if (form == SEM_CLOSURE_DYN)
    {
        sem_closure_schleife_prüfen(speicher, semantik, knoten);
    }

    SEM_datentyp_t* vorher_offen = semantik->lambda_ohne_rückgabe;
    w32 vorher_unentschieden = semantik->unentschieden;
    semantik->lambda_ohne_rückgabe = NULL;
    semantik->unentschieden = false;
    // Erst alle vorbereiten: der Rumpf einer Vorgabe kann die Methoden der Oberverträge rufen
    semantik->impl_vorbereitungen += 1;
    for (g32 i = 0; i < bis_feld_anzahl(impls); ++i)
    {
        sem_impl_eintrag_vorbereiten(
            speicher, semantik, *(SEM_impl_eintrag_t**)bis_feld_zgr_element(impls, i), NULL);
    }
    semantik->impl_vorbereitungen -= 1;
    for (g32 i = 0; i < bis_feld_anzahl(impls); ++i)
    {
        sem_impl_eintrag_analysieren(
            speicher, semantik, *(SEM_impl_eintrag_t**)bis_feld_zgr_element(impls, i), NULL);
    }
    for (g32 i = 0; i < bis_feld_anzahl(impls); ++i)
    {
        SEM_impl_eintrag_t* impl = *(SEM_impl_eintrag_t**)bis_feld_zgr_element(impls, i);
        impl->verworfen = impl->verworfen || semantik->unentschieden;
    }
    semantik->unentschieden = semantik->unentschieden || vorher_unentschieden;
    semantik->lambda_ohne_rückgabe = vorher_offen;
}

// Wie `sem_closure_bauen`. Meldungen aus der Auswahl einer Überladung verfallen, die Closure wird aber nur
// einmal gebaut: Sie warten bis zur eigentlichen Prüfung.
static void
sem_closure_für_vertrag(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* vertrag, SEM_closure_form_e form)
{
    SYN_ausdruck_t* a = knoten->ausdruck;
    if (a->routine.lambda != NULL)
    {
        // Vorab als gewöhnliches Lambda geprüft
        a->routine.lambda->verworfen = true;
        a->routine.lambda = NULL;
    }
    g32 anfang = bis_feld_anzahl(semantik->diagnostik->meldungen);
    sem_closure_bauen(speicher, semantik, knoten, vertrag, form);
    if (semantik->argumente_vorab == 0 || a->routine.closure_typ == NULL)
    {
        return;
    }
    a->routine.closure_meldungen = bis_feld_zgr(speicher, sizeof(SPF_meldung_t));
    for (g32 i = anfang; i < bis_feld_anzahl(semantik->diagnostik->meldungen); ++i)
    {
        SPF_meldung_t* kopie = speicher->Anfordern(speicher, sizeof(SPF_meldung_t));
        *kopie = *(SPF_meldung_t*)bis_feld_zgr_element(semantik->diagnostik->meldungen, i);
        bis_feld_zgr_hinzufügen(speicher, &a->routine.closure_meldungen, kopie);
    }
}

// Behandelt ein Lambda, wenn es hier eine Closure ist oder sein müsste; sonst bleibt es ein Routinenwert
static w32
sem_closure_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* erwartet)
{
    SYN_ausdruck_t* a = knoten->ausdruck;
    if (a->routine.closure_typ != NULL)
    {
        if (semantik->argumente_vorab == 0)
        {
            for (g32 i = 0; i < bis_feld_anzahl(a->routine.closure_meldungen); ++i)
            {
                spf_diagnostik_melden(speicher, semantik->diagnostik,
                    bis_feld_zgr_element(a->routine.closure_meldungen, i));
            }
            memset(&a->routine.closure_meldungen, 0, sizeof(a->routine.closure_meldungen));
        }
        knoten->datentyp = a->routine.closure_als_zeiger
            ? sem_datentyp_zeiger(speicher, a->routine.closure_typ) : a->routine.closure_typ;
        return true;
    }
    if (sem_datentyp_ist_dyn_zeiger(erwartet) && erwartet->zeiger.basis->dyn.vertrag != NULL)
    {
        sem_closure_für_vertrag(speicher, semantik, knoten, erwartet->zeiger.basis->dyn.vertrag, SEM_CLOSURE_DYN);
        return true;
    }
    if (a->routine.einfang == NULL)
    {
        return false;
    }
    sem_closure_melden(speicher, semantik, knoten->spanne,
        Datentyp_Gültig(erwartet) && erwartet->art == SPF_DATENTYP_ART_ROUTINE
            ? "Hier steht ein Routinentyp, und ein Routinenwert ist nur eine Adresse: Er kann nichts einfangen. Der "
              "Empfänger muss einen Vertrag nehmen, etwa »f | *dyn V« oder »f | *?F | V«."
            : "Hier steht nicht fest, welchen Vertrag die Closure erfüllt. Nenne ihn: "
              "f | *dyn V = (…) mit (…) { … }.");
    knoten->datentyp = semantik->typen.ungültig;
    return true;
}

// Außerhalb einer Routine gibt es keinen Rahmen, in dem die Closure hinter einem gespeicherten Zeiger weiterlebt.
// `init` ist der Anfangswert einer globalen Variablen oder eines `#umgebung`-Felds; als Argument eines Aufrufs
// darin darf eine Closure stehen.
static void
sem_closure_global_prüfen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* init)
{
    SYN_knoten_t* k = sem_ohne_klammern(init);
    if (k == NULL || k->ausdruck == NULL)
    {
        return;
    }
    SYN_ausdruck_t* a = k->ausdruck;
    if (k->art == AST_KNOTEN_AUSDRUCK_ROUTINE)
    {
        if (a->routine.closure_typ != NULL && a->routine.closure_als_zeiger)
        {
            sem_closure_melden(speicher, semantik, k->spanne,
                "Eine globale Variable kann keine Closure halten: Deren Daten liegen im Rahmen einer Routine. "
                "Nimm eine Schablone mit »impl« als zweite globale Variable und deren Adresse.");
        }
    }
    else if (k->art == AST_KNOTEN_AUSDRUCK_KOMPOSITUM)
    {
        for (g32 i = 0; i < bis_feld_anzahl(a->kompositum.eigenschaften); ++i)
        {
            SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(a->kompositum.eigenschaften, i);
            sem_closure_global_prüfen(speicher, semantik, e->ausdruck);
        }
    }
    else if (k->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KONSTRUKT)
    {
        sem_closure_global_prüfen(speicher, semantik, a->variante_konstrukt.kompositum);
    }
    else if (k->art == AST_KNOTEN_AUSDRUCK_AUFRUF && a->aufruf.basis != NULL &&
             a->aufruf.basis->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ)
    {
        for (g32 i = 0; i < bis_feld_anzahl(a->aufruf.argumente); ++i)
        {
            sem_closure_global_prüfen(speicher, semantik, bis_feld_zgr_element(a->aufruf.argumente, i));
        }
    }
}

// --- Generische Parameter -----------------------------------------------------------------------

// Ist der Parameter `spez` genau `?F` oder `*?F` mit einer Schranke, wird das Lambda `arg` dafür erst gebaut,
// wenn die übrigen Argumente die Typen in der Schranke bestimmt haben (`*?V | Reihung[T]`). Liefert den Index
// von F oder -1.
static g32
sem_closure_schranken_stelle(
    const SYN_knoten_t* arg, SYN_knoten_t* spez, BIS_Feld(SYN_generik_param_t*) gparams, w32* als_zeiger)
{
    SYN_ausdruck_t* a = sem_ist_lambda(arg);
    if (a == NULL || a->routine.closure_typ != NULL || !Spezifizierung_Gültig(spez))
    {
        return -1;
    }
    *als_zeiger = spez->art == AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER;
    if (*als_zeiger)
    {
        spez = spez->spezifizierung->zeiger.basis;
    }
    if (spez == NULL || spez->art != AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER || !spez->spezifizierung->ist_bestimmend)
    {
        return -1;
    }
    g32 stelle = sem_generik_index(gparams, spez->spezifizierung->bezeichner.name);
    if (stelle < 0 || bis_feld_anzahl(((SYN_generik_param_t*)bis_feld_zgr_element(gparams, stelle))->schranken) == 0)
    {
        return -1;
    }
    return stelle;
}

static void
sem_closure_schranke_auswerten(
    BIS_speicher_t* speicher, SEM_t* semantik, BIS_Feld(SYN_knoten_t*) schranken,
    SEM_datentyp_t** vertrag, const char** grund)
{
    for (g32 i = 0; i < bis_feld_anzahl(schranken); ++i)
    {
        SYN_knoten_t* spez = bis_feld_zgr_element(schranken, i);
        SEM_datentyp_t* dt = sem_generik_schranke_vorlage(semantik, spez) == NULL
            ? sem_spezifizierung_analysieren(speicher, semantik, spez) : NULL;
        if (!Datentyp_Gültig(dt) || dt->art != SPF_DATENTYP_ART_VERTRAG)
        {
            *grund = "Der Vertrag für diese Closure steht nicht fest: Er hängt an einem Typ, den kein anderes "
                     "Argument bestimmt.";
        }
        else if (*vertrag != NULL && *vertrag != dt)
        {
            *grund = "Der Parameter verlangt mehrere Verträge, eine Closure erfüllt genau einen.";
        }
        else
        {
            *vertrag = dt;
        }
    }
}

// Hängt eine Schranke des Typparameters an einem noch offenen?
static w32
sem_closure_schranke_offen(
    SYN_knoten_t* spez, BIS_Feld(SYN_generik_param_t*) gparams, const w32* gebunden)
{
    if (!Spezifizierung_Gültig(spez))
    {
        return false;
    }
    BIS_feld_t argumente;
    if (spez->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER)
    {
        g32 i = sem_generik_index(gparams, spez->spezifizierung->bezeichner.name);
        if (i >= 0 && !gebunden[i])
        {
            return true;
        }
        argumente = spez->spezifizierung->bezeichner.typ_argumente;
    }
    else if (spez->art == AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT)
    {
        argumente = spez->spezifizierung->assoziiert.typ_argumente;
    }
    else if (spez->art == AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER)
    {
        return sem_closure_schranke_offen(spez->spezifizierung->zeiger.basis, gparams, gebunden);
    }
    else if (spez->art == AST_KNOTEN_SPEZIFIZIERUNG_FELD)
    {
        return sem_closure_schranke_offen(spez->spezifizierung->feld.basis, gparams, gebunden);
    }
    else
    {
        return false;
    }
    for (g32 i = 0; i < bis_feld_anzahl(argumente); ++i)
    {
        if (sem_closure_schranke_offen(bis_feld_zgr_element(argumente, i), gparams, gebunden))
        {
            return true;
        }
    }
    return false;
}

// Der Vertrag, den der Typparameter an `stelle` mit den schon gebundenen Typen verlangt; sonst NULL und in `grund`,
// warum er nicht feststeht
static SEM_datentyp_t*
sem_closure_schranke_vertrag(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* vorlage, g32 stelle, SEM_datentyp_t** gebunden_typen,
    g64* gebunden_konst, w32* gebunden, w32* ist_konst, const char** grund)
{
    BIS_feld_t gparams = vorlage->knoten->deklaration->generik_parameter;
    g32 anzahl = bis_feld_anzahl(gparams);
    SYN_generik_param_t* gp = bis_feld_zgr_element(gparams, stelle);
    SEM_datentyp_t** typen = speicher->Anfordern(speicher, (g64)anzahl * (g64)sizeof(SEM_datentyp_t*));
    for (g32 i = 0; i < anzahl; ++i)
    {
        typen[i] = gebunden[i] && !ist_konst[i] ? gebunden_typen[i] : semantik->typen.ungültig;
    }

    SEM_datentyp_t* vertrag = NULL;
    *grund = NULL;
    for (g32 i = 0; i < bis_feld_anzahl(gp->schranken); ++i)
    {
        if (sem_closure_schranke_offen(bis_feld_zgr_element(gp->schranken, i), gparams, gebunden))
        {
            *grund = "Der Vertrag für diese Closure steht nicht fest: Er hängt an einem Typ, den kein anderes "
                     "Argument bestimmt.";
        }
    }
    if (*grund == NULL)
    {
        SEM_zone_t* vorher_global = semantik->global;
        SEM_zone_t* vorher_zone = semantik->zone;
        if (vorlage->zone != NULL && vorlage->zone->über != NULL)
        {
            semantik->global = vorlage->zone->über;
        }
        SEM_zone_t* zone = sem_generik_bindungs_zone_erstellen(
            speicher, semantik, gparams, typen, gebunden_konst, ist_konst, anzahl);
        semantik->global = vorher_global;

        semantik->zone = zone;
        sem_closure_schranke_auswerten(speicher, semantik, gp->schranken, &vertrag, grund);
        semantik->zone = vorher_zone;
    }

    return *grund == NULL ? vertrag : NULL;
}

// Baut die Closure `arg` für den Typparameter an `stelle`, dessen Schranke mit den schon gebundenen Typen
// ausgewertet wird
static void
sem_closure_für_schranke(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* arg, SEM_symbol_t* vorlage, g32 stelle, w32 als_zeiger,
    SEM_datentyp_t** gebunden_typen, g64* gebunden_konst, w32* gebunden, w32* ist_konst)
{
    const char* grund = NULL;
    SEM_datentyp_t* vertrag = sem_closure_schranke_vertrag(
        speicher, semantik, vorlage, stelle, gebunden_typen, gebunden_konst, gebunden, ist_konst, &grund);
    if (vertrag == NULL)
    {
        sem_closure_melden(speicher, semantik, arg->spanne,
            grund != NULL ? grund : "Der Vertrag für diese Closure steht nicht fest.");
        arg->datentyp = semantik->typen.ungültig;
        return;
    }
    SYN_knoten_t* knoten = sem_ohne_klammern(arg);
    sem_closure_für_vertrag(
        speicher, semantik, knoten, vertrag, als_zeiger ? SEM_CLOSURE_ZEIGER : SEM_CLOSURE_WERT);
    arg->datentyp = knoten->datentyp;
}
