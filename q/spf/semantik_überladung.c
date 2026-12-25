// Funktionsüberladung (sss-59j, k/overloading.md)
//
// Routinen gleichen Namens im selben Bereich bilden eine Kette (`SEM_symbol_t.überladung_nächste`). Nur das erste
// Glied steht im Namensindex der Zone. Am Aufruf wählt `sem_überladung_auflösen` genau ein Glied nach Anzahl und
// Typ der Argumente; danach läuft die Analyse wie bei einer einzelnen Routine.
//
// Wird nach `semantik_standard.c` eingebunden (benutzt dessen `sem_routine_syntax_parameter`).

static void sem_routinenwert_bilden(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, const SEM_symbol_t* symbol);

// Kann `dekl` neben `vorhanden` als Überladung stehen?
static w32
sem_überladung_möglich(const SEM_symbol_t* vorhanden, SYN_knoten_t* dekl)
{
    if (vorhanden == NULL || vorhanden->art != SYM_ROUTINE || vorhanden->knoten == NULL ||
        dekl == NULL || dekl->art != AST_KNOTEN_DEKLARATION_ROUTINE)
    {
        return false;
    }
    SYN_knoten_t* paar[2] = { vorhanden->knoten, dekl };
    for (g32 i = 0; i < 2; ++i)
    {
        SYN_knoten_t* d = paar[i];
        if (d->art != AST_KNOTEN_DEKLARATION_ROUTINE || d->deklaration == NULL ||
            d->deklaration->ist_fremd || d->deklaration->ist_fremd_bereich ||
            bis_feld_anzahl(d->deklaration->generik_parameter) > 0)
        {
            return false;
        }
        SYN_knoten_t* r = d->deklaration->routine.ausdruck;
        if (r == NULL || r->ausdruck == NULL || r->ausdruck->routine.ist_export ||
            r->ausdruck->routine.eingebaut != SYN_EINGEBAUT_KEINE)
        {
            return false;
        }
    }
    return true;
}

// Hängt `neu` ans Ende der Kette von `kopf`. `neu` steht nicht im Namensindex.
static SEM_symbol_t*
sem_überladung_anhängen(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* kopf, const SEM_symbol_t* neu)
{
    SEM_symbol_t* kopie = speicher->Anfordern(speicher, sizeof(SEM_symbol_t));
    if (kopie == NULL)
    {
        return NULL;
    }
    *kopie = *neu;
    kopie->überladung_nächste = NULL;

    SEM_symbol_t* ende = kopf;
    while (ende->überladung_nächste != NULL)
    {
        ende = ende->überladung_nächste;
    }
    ende->überladung_nächste = kopie;
    for (SEM_symbol_t* s = kopf; s != NULL; s = s->überladung_nächste)
    {
        s->ist_überladen = true;
    }
    sem_verweis(semantik, kopie->spanne, kopie);
    // Umbenennen und Verweise behandeln alle Überladungen als eine Routine
    sem_verweis_gruppe(semantik, kopie->name, kopie->spanne, kopf->spanne);
    return kopie;
}

// Schlüssel eines Parametertyps: gleiche Schlüssel, gleicher Typ
static BIS_text_t
sem_überladung_typ_schlüssel(BIS_speicher_t* speicher, SEM_datentyp_t* dt)
{
    char kopf[48];
    int n = snprintf(kopf, sizeof(kopf), "%d/%lld/", dt != NULL ? (int)dt->art : -1,
        dt != NULL ? (long long)dt->größe : 0LL);
    return sem_texte_verbinden(speicher, sem_text_kopieren(speicher, kopf, n > 0 ? (g64)n : 0),
        sem_typ_identität(speicher, dt));
}

static w32
sem_überladung_signatur_gleich(BIS_speicher_t* speicher, const SEM_datentyp_t* a, const SEM_datentyp_t* b)
{
    if (a == NULL || b == NULL)
    {
        return false;
    }
    g32 anzahl = bis_feld_anzahl(a->routine.parameter);
    if (anzahl != bis_feld_anzahl(b->routine.parameter))
    {
        return false;
    }
    for (g32 i = 0; i < anzahl; ++i)
    {
        SEM_datentyp_t* pa = *(SEM_datentyp_t**)bis_feld_zgr_element(a->routine.parameter, i);
        SEM_datentyp_t* pb = *(SEM_datentyp_t**)bis_feld_zgr_element(b->routine.parameter, i);
        if (pa != pb && !bis_text_ist_gleich(sem_überladung_typ_schlüssel(speicher, pa),
                                             sem_überladung_typ_schlüssel(speicher, pb)))
        {
            return false;
        }
    }
    return true;
}

// `(G32; Text)`: die Parametertypen einer Routine, für Meldungen und IR-Namen
static BIS_text_t
sem_überladung_parameter_text(BIS_speicher_t* speicher, const SEM_datentyp_t* routine_dt)
{
    BIS_text_t text = bis_text("(");
    if (routine_dt != NULL)
    {
        for (g32 i = 0; i < bis_feld_anzahl(routine_dt->routine.parameter); ++i)
        {
            SEM_datentyp_t* p = *(SEM_datentyp_t**)bis_feld_zgr_element(routine_dt->routine.parameter, i);
            if (i > 0)
            {
                text = sem_texte_verbinden(speicher, text, bis_text(";"));
            }
            text = sem_texte_verbinden(speicher, text, sem_typ_kurzname(speicher, p));
        }
    }
    return sem_texte_verbinden(speicher, text, bis_text(")"));
}

// Nach den Signaturen: zwei Glieder mit denselben Parametertypen sind ein Fehler (die Rückgabe unterscheidet nicht)
static void
sem_überladungen_prüfen(BIS_speicher_t* speicher, SEM_t* semantik)
{
    g32 anzahl = bis_feld_anzahl(semantik->asb->anweisungen);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        if (anweisung->art != AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }
        Syn_Deklaration* dekl = anweisung->anweisung->deklaration.deklaration;
        if (dekl == NULL || dekl->art != AST_KNOTEN_DEKLARATION_ROUTINE || dekl->deklaration == NULL ||
            dekl->deklaration->symbol == NULL || !dekl->deklaration->symbol->ist_überladen)
        {
            continue;
        }
        SEM_symbol_t* eigenes = dekl->deklaration->symbol;
        SEM_symbol_t* kopf = spf_sem_zone_symbol_suchen(semantik->zone, eigenes->name, false);
        for (SEM_symbol_t* s = kopf; s != NULL && s != eigenes; s = s->überladung_nächste)
        {
            if (s->knoten == eigenes->knoten)
            {
                break;
            }
            if (!s->ist_lokal_eingebunden && s->ist_lokal != eigenes->ist_lokal)
            {
                sem_lokal_melden(speicher, semantik, dekl->spanne, SPF_DIAGNOSTIK_SCHWERE_FEHLER,
                    "»%.*s« ist an einer Stelle #lokal und an einer anderen nicht: "
                    "alle Überladungen eines Namens sind lokal oder keine.", eigenes->name, bis_text(""));
                break;
            }
            if (sem_überladung_signatur_gleich(speicher, s->datentyp, eigenes->datentyp))
            {
                spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                    speicher, semantik->diagnostik, dekl->spanne, eigenes->name);
                break;
            }
        }
    }
}

// Ausdrücke, deren Typ erst der erwartete Parametertyp bestimmt: sie passen zu jedem Kandidaten
static w32
sem_überladung_ist_kontextabhängig(const SYN_knoten_t* arg)
{
    return arg->art == AST_KNOTEN_AUSDRUCK_KOMPOSITUM ||
           arg->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ ||
           arg->art == AST_KNOTEN_AUSDRUCK_UNDEFINIERT ||
           arg->art == AST_KNOTEN_AUSDRUCK_VARIADISCH ||
           sem_ist_lambda_ohne_rückgabe(arg) || sem_ist_closure(arg);
}

typedef struct
{
    SEM_symbol_t* symbol;
    w32 passt;
    g32 ungenau;  // Argumente, die nur durch Anpassung (Literal, Einbettung, `*dyn`) passen
    g32 aufgefüllt; // Standardwerte und variadische Reste
} SEM_überladung_kandidat_t;

// Wie gut passt ein Argument zu einem Parameter? -1: gar nicht, 0: genau, 1: durch Anpassung
static g32
sem_überladung_passung(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* arg, SEM_datentyp_t* parameter)
{
    if (sem_closure_passt_zu(speicher, semantik, arg, parameter))
    {
        return 0;
    }
    if ((sem_ist_closure(arg) || sem_datentyp_ist_dyn_zeiger(parameter)) && sem_ist_lambda(arg) != NULL &&
        Datentyp_Gültig(parameter))
    {
        return -1; // was etwas einfängt, erfüllt nur einen Vertrag
    }
    if (sem_ist_lambda_ohne_rückgabe(arg) && Datentyp_Gültig(parameter) && parameter->art != SPF_DATENTYP_ART_ROUTINE)
    {
        return -1;
    }
    if (sem_überladung_ist_kontextabhängig(arg) || !Datentyp_Gültig(arg->datentyp) || !Datentyp_Gültig(parameter))
    {
        return 0;
    }
    if (arg->symbol == semantik->typen.symbol_nichts)
    {
        return parameter->art == SPF_DATENTYP_ART_ZEIGER || parameter->art == SPF_DATENTYP_ART_EINHEIT ? 0 : -1;
    }
    if (!sem_typ_kompatibel_mit_dyn(semantik, parameter, arg->datentyp, false))
    {
        return -1;
    }
    if (arg->datentyp == parameter)
    {
        return 0;
    }
    if ((arg->datentyp->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0)
    {
        // Ein Literal ohne Typ ist genau in seiner Grundart: Ganzzahl als G32, Kommazahl als D64
        SEM_datentyp_t* grund = arg->datentyp->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL
            ? semantik->typen.dez64 : semantik->typen.g32;
        return (grund != NULL && parameter == grund) ? 0 : 1;
    }
    return bis_text_ist_gleich(sem_überladung_typ_schlüssel(speicher, arg->datentyp),
                               sem_überladung_typ_schlüssel(speicher, parameter)) ? 0 : 1;
}

// Wählt unter den Gliedern der Kette ab `kopf` das zu den Argumenten des Aufrufs `knoten` passende. `versatz`
// ist die Zahl der vorangestellten Parameter, die kein Argument bekommen (1: `ego` einer Methode). Liefert NULL,
// wenn keines oder mehrere passen (gemeldet) oder ein Argument ungültig ist (meldet sich selbst).
static SEM_symbol_t*
sem_überladung_wählen(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* kopf, SYN_knoten_t* knoten, g32 versatz)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    BIS_text_t name = kopf->name;
    g32 arg_anz = bis_feld_anzahl(ausdruck->aufruf.argumente);

    // Argumente ohne Erwartung vorab typisieren; die Meldungen kommen bei der eigentlichen Prüfung
    g32 gemeldet = bis_feld_anzahl(semantik->diagnostik->meldungen);
    semantik->argumente_vorab += 1;
    for (g32 a = 0; a < arg_anz; ++a)
    {
        SYN_knoten_t* arg = bis_feld_zgr_element(ausdruck->aufruf.argumente, a);
        if (!sem_überladung_ist_kontextabhängig(arg))
        {
            sem_ausdruck_analysieren(speicher, semantik, arg, NULL);
        }
    }
    semantik->argumente_vorab -= 1;
    bis_feld_kürzen(&semantik->diagnostik->meldungen, gemeldet);

    g32 kandidaten_anzahl = 0;
    for (SEM_symbol_t* s = kopf; s != NULL; s = s->überladung_nächste)
    {
        kandidaten_anzahl += 1;
    }
    SEM_überladung_kandidat_t* kandidaten =
        speicher->Anfordern(speicher, (g64)kandidaten_anzahl * (g64)sizeof(SEM_überladung_kandidat_t));
    w32 argument_ungültig = false;
    for (g32 a = 0; a < arg_anz; ++a)
    {
        SYN_knoten_t* arg = bis_feld_zgr_element(ausdruck->aufruf.argumente, a);
        argument_ungültig = argument_ungültig ||
            (!sem_überladung_ist_kontextabhängig(arg) && !Datentyp_Gültig(arg->datentyp));
    }

    g32 k = 0;
    for (SEM_symbol_t* s = kopf; s != NULL; s = s->überladung_nächste, ++k)
    {
        SEM_überladung_kandidat_t* kd = &kandidaten[k];
        memset(kd, 0, sizeof(*kd));
        kd->symbol = s;
        sem_routine_signatur_vorbereiten(speicher, semantik, s, s->knoten);
        SEM_datentyp_t* dt = s->datentyp;
        BIS_feld_t syn_params;
        if (dt == NULL || sem_routine_syntax_parameter(s->knoten, &syn_params) == NULL)
        {
            continue;
        }
        g32 p_anz = bis_feld_anzahl(dt->routine.parameter) - versatz;
        w32 variadisch = p_anz > 0 && syn_parameter_ist_variadisch(bis_feld_zgr_element(syn_params, p_anz - 1 + versatz));
        g32 fest = variadisch ? p_anz - 1 : p_anz;

        // Fehlende feste Parameter brauchen Standardwerte
        w32 passt = variadisch ? arg_anz >= 0 : arg_anz <= p_anz;
        for (g32 i = arg_anz; passt && i < fest; ++i)
        {
            SYN_knoten_t* p = bis_feld_zgr_element(syn_params, i + versatz);
            passt = p != NULL && p->deklaration != NULL && Ausdruck_Gültig(p->deklaration->initialisierung);
        }
        if (!passt)
        {
            continue;
        }
        kd->aufgefüllt = (arg_anz < fest ? fest - arg_anz : 0) + (variadisch ? 1 : 0);

        for (g32 a = 0; passt && a < arg_anz; ++a)
        {
            SYN_knoten_t* arg = bis_feld_zgr_element(ausdruck->aufruf.argumente, a);
            SEM_datentyp_t* parameter = NULL;
            if (a < fest)
            {
                parameter = *(SEM_datentyp_t**)bis_feld_zgr_element(dt->routine.parameter, a + versatz);
            }
            else
            {
                SEM_datentyp_t* folge = *(SEM_datentyp_t**)bis_feld_zgr_element(dt->routine.parameter, fest + versatz);
                if (arg->art == AST_KNOTEN_AUSDRUCK_VARIADISCH || folge == NULL ||
                    folge->art != SPF_DATENTYP_ART_FELD || folge->feld.basis == NULL ||
                    sem_datentyp_ist_dyn_zeiger(folge->feld.basis))
                {
                    continue; // die Prüfung folgt beim Aufruf
                }
                parameter = folge->feld.basis;
            }
            g32 g = sem_überladung_passung(speicher, semantik, arg, parameter);
            if (g < 0)
            {
                passt = false;
            }
            else
            {
                kd->ungenau += g;
            }
        }
        kd->passt = passt;
    }

    // Bestes Glied: erst wenige Anpassungen, dann wenige aufgefüllte Parameter
    g32 bester = -1;
    g32 gleichauf = 0;
    for (g32 i = 0; i < kandidaten_anzahl; ++i)
    {
        if (!kandidaten[i].passt)
        {
            continue;
        }
        if (bester < 0 || kandidaten[i].ungenau < kandidaten[bester].ungenau ||
            (kandidaten[i].ungenau == kandidaten[bester].ungenau &&
             kandidaten[i].aufgefüllt < kandidaten[bester].aufgefüllt))
        {
            bester = i;
            gleichauf = 1;
        }
        else if (kandidaten[i].ungenau == kandidaten[bester].ungenau &&
                 kandidaten[i].aufgefüllt == kandidaten[bester].aufgefüllt)
        {
            gleichauf += 1;
        }
    }

    if (bester >= 0 && (gleichauf == 1 || argument_ungültig))
    {
        return kandidaten[bester].symbol;
    }
    if (argument_ungültig)
    {
        return NULL; // die ungültigen Argumente melden sich bei der Prüfung selbst
    }

    // Meldung: die Argumente und die Kandidaten nennen
    BIS_text_t text = sem_texte_verbinden(speicher, bis_text(bester >= 0
        ? "Der Aufruf von '" : "Keine Überladung von '"), name);
    text = sem_texte_verbinden(speicher, text, bis_text(bester >= 0
        ? "' ist mehrdeutig; es passen:" : "' passt zu den Argumenten ("));
    if (bester < 0)
    {
        for (g32 a = 0; a < arg_anz; ++a)
        {
            SYN_knoten_t* arg = bis_feld_zgr_element(ausdruck->aufruf.argumente, a);
            text = sem_texte_verbinden(speicher, text, bis_text(a > 0 ? "; " : ""));
            text = sem_texte_verbinden(speicher, text,
                sem_überladung_ist_kontextabhängig(arg) ? bis_text("?") : sem_typ_kurzname(speicher, arg->datentyp));
        }
        text = sem_texte_verbinden(speicher, text, bis_text("). Es gibt:"));
    }
    for (g32 i = 0; i < kandidaten_anzahl; ++i)
    {
        if (bester >= 0 && !(kandidaten[i].passt && kandidaten[i].ungenau == kandidaten[bester].ungenau &&
                             kandidaten[i].aufgefüllt == kandidaten[bester].aufgefüllt))
        {
            continue;
        }
        text = sem_texte_verbinden(speicher, text, bis_text(" "));
        text = sem_texte_verbinden(speicher, text, name);
        text = sem_texte_verbinden(speicher, text,
            sem_überladung_parameter_text(speicher, kandidaten[i].symbol->datentyp));
    }
    spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, knoten->spanne, text);
    return NULL;
}

// Aufruf einer freien Routine: setzt `basis->symbol` und `basis->datentyp` auf das gewählte Glied
static w32
sem_überladung_auflösen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    SYN_knoten_t* basis = knoten->ausdruck->aufruf.basis;
    if (basis == NULL || basis->symbol == NULL || basis->symbol->art != SYM_ROUTINE || !basis->symbol->ist_überladen)
    {
        return true;
    }
    SEM_symbol_t* gewählt = sem_überladung_wählen(speicher, semantik, basis->symbol, knoten, 0);
    if (gewählt == NULL)
    {
        return false;
    }
    basis->symbol = gewählt;
    basis->datentyp = gewählt->datentyp;
    sem_verweis(semantik, basis->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT &&
            basis->ausdruck->eigenschaft.eigenschaft != NULL
        ? basis->ausdruck->eigenschaft.eigenschaft->spanne : basis->spanne, gewählt);
    return true;
}

// Aufruf einer Methode: `gefunden` ist die erste Methode des Namens; liefert die zu den Argumenten passende
// (oder `gefunden`, wenn nichts überladen ist), NULL nach einer Meldung.
static SEM_impl_methode_t*
sem_methode_überladung_wählen(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_impl_eintrag_t* imp,
    SEM_impl_methode_t* gefunden, g32 versatz)
{
    if (gefunden == NULL || gefunden->symbol == NULL || !gefunden->symbol->ist_überladen || imp == NULL)
    {
        return gefunden;
    }
    SEM_symbol_t* gewählt = sem_überladung_wählen(speicher, semantik, gefunden->symbol, knoten, versatz);
    if (gewählt == NULL)
    {
        return NULL;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&imp->methoden); ++i)
    {
        SEM_impl_methode_t* m = bis_sf_element(&imp->methoden, i);
        if (m->symbol == gewählt)
        {
            return m;
        }
    }
    return gefunden;
}

// Zwei Methoden gleichen Namens in einem `impl` (ohne Vertrag) sind Überladungen. `neu` ist die eben
// eingetragene; die IR-Namen aller Glieder bekommen die Parametertypen.
static void
sem_methode_überladung_eintragen(BIS_speicher_t* speicher, SEM_t* semantik, SEM_impl_eintrag_t* imp, SEM_impl_methode_t* neu)
{
    if (imp->vertrag_typ != NULL || neu->symbol == NULL)
    {
        return;
    }
    SEM_impl_methode_t* kopf = NULL;
    for (n64 i = 0; i < bis_sf_anzahl(&imp->methoden); ++i)
    {
        SEM_impl_methode_t* m = bis_sf_element(&imp->methoden, i);
        if (m != neu && bis_text_ist_gleich(m->name, neu->name))
        {
            kopf = m;
            break;
        }
    }
    if (kopf == NULL || kopf->symbol == NULL)
    {
        return;
    }
    // Wie bei freien Routinen: eine generische wird nicht überladen
    if (sem_ist_generische_routine(kopf->deklaration) || sem_ist_generische_routine(neu->deklaration))
    {
        spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
            speicher, semantik->diagnostik, neu->deklaration->spanne, neu->name);
        return;
    }
    // Gleiche Parametertypen sind kein Überladen
    for (SEM_symbol_t* s = kopf->symbol; s != NULL; s = s->überladung_nächste)
    {
        if (sem_überladung_signatur_gleich(speicher, s->datentyp, neu->symbol->datentyp))
        {
            spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                speicher, semantik->diagnostik, neu->deklaration->spanne, neu->name);
            return;
        }
    }
    SEM_symbol_t* ende = kopf->symbol;
    while (ende->überladung_nächste != NULL)
    {
        ende = ende->überladung_nächste;
    }
    ende->überladung_nächste = neu->symbol;
    {
        SYN_knoten_t* neu_name = bis_feld_zgr_element(neu->deklaration->deklaration->namen, 0);
        SYN_knoten_t* kopf_name = bis_feld_zgr_element(kopf->deklaration->deklaration->namen, 0);
        if (neu_name != NULL && kopf_name != NULL)
        {
            sem_verweis_gruppe(semantik, neu->name, neu_name->spanne, kopf_name->spanne);
        }
    }
    for (SEM_symbol_t* s = kopf->symbol; s != NULL; s = s->überladung_nächste)
    {
        s->ist_überladen = true;
    }
    // IR-Namen: `Typ::Name` wird `Typ::Name(Parametertypen)`
    for (n64 i = 0; i < bis_sf_anzahl(&imp->methoden); ++i)
    {
        SEM_impl_methode_t* m = bis_sf_element(&imp->methoden, i);
        if (m->symbol != NULL && m->symbol->ist_überladen && bis_text_ist_gleich(m->name, neu->name) &&
            m->ir_name.größe > 0 && m->ir_name.daten[m->ir_name.größe - 1] != ')')
        {
            m->ir_name = sem_texte_verbinden(speicher, m->ir_name, sem_überladung_parameter_text(speicher, m->symbol->datentyp));
        }
    }
}

static w32
sem_überladung_rückgaben_gleich(BIS_speicher_t* speicher, const SEM_datentyp_t* a, const SEM_datentyp_t* b)
{
    g32 anzahl = sem_routine_rückgaben_anzahl(a);
    w32 gleich = anzahl == sem_routine_rückgaben_anzahl(b);
    for (g32 i = 0; i < anzahl && gleich; ++i)
    {
        gleich = bis_text_ist_gleich(sem_überladung_typ_schlüssel(speicher, sem_routine_rückgabe(a, i)),
                                     sem_überladung_typ_schlüssel(speicher, sem_routine_rückgabe(b, i)));
    }
    return gleich;
}

// Eine überladene Routine als Wert (`f | (G32) -> G32 = Name`): der erwartete Routinentyp wählt das Glied
static void
sem_überladung_als_wert_wählen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* ziel, SEM_datentyp_t* erwartet)
{
    SEM_symbol_t* kopf = ziel->symbol;
    SEM_symbol_t* treffer = NULL;
    g32 treffer_anzahl = 0;
    if (Datentyp_Gültig(erwartet) && erwartet->art == SPF_DATENTYP_ART_ROUTINE)
    {
        for (SEM_symbol_t* s = kopf; s != NULL; s = s->überladung_nächste)
        {
            sem_routine_signatur_vorbereiten(speicher, semantik, s, s->knoten);
            if (s->datentyp != NULL && s->datentyp->routine.ist_c == erwartet->routine.ist_c &&
                sem_überladung_signatur_gleich(speicher, s->datentyp, erwartet) &&
                sem_überladung_rückgaben_gleich(speicher, s->datentyp, erwartet))
            {
                treffer = s;
                treffer_anzahl += 1;
            }
        }
    }
    if (treffer_anzahl == 1)
    {
        ziel->symbol = treffer;
        sem_routinenwert_bilden(speicher, semantik, ziel, treffer);
        sem_verweis(semantik, ziel->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT && ziel->ausdruck->eigenschaft.eigenschaft != NULL
            ? ziel->ausdruck->eigenschaft.eigenschaft->spanne : ziel->spanne, treffer);
        return;
    }
    BIS_text_t text = sem_texte_verbinden(speicher, bis_text("'"), kopf->name);
    text = sem_texte_verbinden(speicher, text, bis_text(treffer_anzahl == 0 && Datentyp_Gültig(erwartet) &&
        erwartet->art == SPF_DATENTYP_ART_ROUTINE
        ? "' ist überladen und keine Überladung hat die erwartete Signatur."
        : "' ist überladen: als Wert braucht es einen erwarteten Routinentyp, der eine Überladung bestimmt."));
    spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, ziel->spanne, text);
    ziel->datentyp = semantik->typen.ungültig;
}

// ---------------------------------------------------------------------------
// Operatoren (sss-59j): Verträge mit Typparameter für den rechten Operanden
// ---------------------------------------------------------------------------

static SEM_operator_verträge_t
sem_operator_verträge(g32 op)
{
    switch (op)
    {
        case AST_AUSDRUCK_BINÄR_ADDITION:
            return (SEM_operator_verträge_t){ "Addierbar", "Addiere", "AddierbarMit", "AddiereMit", false, 0 };
        case AST_AUSDRUCK_BINÄR_SUBTRAKTION:
            return (SEM_operator_verträge_t){ "Subtrahierbar", "Subtrahiere", "SubtrahierbarMit", "SubtrahiereMit", false, 0 };
        case AST_AUSDRUCK_BINÄR_MULTIPLIKATION:
            return (SEM_operator_verträge_t){ "Multiplizierbar", "Multipliziere", "MultiplizierbarMit", "MultipliziereMit", false, 0 };
        case AST_AUSDRUCK_BINÄR_DIVISION:
            return (SEM_operator_verträge_t){ "Dividierbar", "Dividiere", "DividierbarMit", "DividiereMit", false, 0 };
        case AST_AUSDRUCK_BINÄR_MODULO:
            return (SEM_operator_verträge_t){ "Modulierbar", "Modulo", "ModulierbarMit", "ModuloMit", false, 0 };
        case AST_AUSDRUCK_BINÄR_GLEICH:
            return (SEM_operator_verträge_t){ "Gleich", "IstGleich", "GleichMit", "IstGleichMit", false, 0 };
        case AST_AUSDRUCK_BINÄR_UNGLEICH:
            return (SEM_operator_verträge_t){ "Gleich", "IstGleich", "GleichMit", "IstGleichMit", true, 0 };
        case AST_AUSDRUCK_BINÄR_KLEINER:
        case AST_AUSDRUCK_BINÄR_KLEINER_GLEICH:
        case AST_AUSDRUCK_BINÄR_GRÖẞER:
        case AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH:
            return (SEM_operator_verträge_t){ "Ordnung", "Vergleiche", "OrdnungMit", "VergleicheMit", false, op };
        default:
            return (SEM_operator_verträge_t){ NULL, NULL, NULL, NULL, false, 0 };
    }
}

// `{ … }`, auch in Klammern
static w32
sem_ist_kompositum(const SYN_knoten_t* k)
{
    while (k->art == AST_KNOTEN_AUSDRUCK_KLAMMER)
    {
        k = k->ausdruck->klammer.ausdruck;
    }
    return k->art == AST_KNOTEN_AUSDRUCK_KOMPOSITUM;
}

// Der Typ für ein Kompositum rechts (`p == { /x = 1 }`, `d + { /tage = 3 }`), das selbst keinen hat: der linke,
// wenn es den Vertrag für gleiche Typen gibt, sonst das `R` des einzigen `…Mit[R]`. NULL: nicht bestimmt (sss-aml)
static SEM_datentyp_t*
sem_operator_kompositum_typ(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* links, g32 op)
{
    SEM_operator_verträge_t v = sem_operator_verträge(op);
    if (v.vertrag == NULL || !Datentyp_Gültig(links) ||
        (links->art != SPF_DATENTYP_ART_SCHABLONE && links->art != SPF_DATENTYP_ART_VEREINIGUNG &&
         links->art != SPF_DATENTYP_ART_VARIANTE))
    {
        return NULL;
    }
    SEM_impl_eintrag_t* imp = NULL;
    if (sem_vertrag_methode_nach_name_suchen(
            speicher, semantik, links, bis_text((char*)v.vertrag), NULL, false, bis_text((char*)v.methode), &imp) != NULL)
    {
        return links;
    }
    SEM_datentyp_t* erg = NULL;
    for (n64 i = 0; i < bis_sf_anzahl(&semantik->impls); ++i)
    {
        imp = bis_sf_element(&semantik->impls, i);
        if (imp->ist_generisch_vorlage || imp->verworfen || imp->ziel_typ == NULL || imp->vertrag_typ == NULL ||
            !sem_datentyp_ist_gleich_nominal(imp->ziel_typ, links))
        {
            continue;
        }
        SEM_datentyp_t* vt = imp->vertrag_typ;
        if (vt->generik_vorlage == NULL || vt->generik_vorlage->symbol == NULL ||
            !bis_text_ist_gleich(vt->generik_vorlage->symbol->name, bis_text((char*)v.vertrag_mit)) ||
            bis_feld_anzahl(vt->generik_typ_args) < 1)
        {
            continue;
        }
        SEM_datentyp_t* r = *(SEM_datentyp_t**)bis_feld_zgr_element(vt->generik_typ_args, 0);
        // Nur ein Verbund kann aus `{ … }` entstehen; `MultiplizierbarMit[D64]` steht nicht zur Wahl
        if (r->art != SPF_DATENTYP_ART_SCHABLONE && r->art != SPF_DATENTYP_ART_VEREINIGUNG)
        {
            continue;
        }
        if (erg != NULL)
        {
            return NULL;
        }
        erg = r;
    }
    return erg;
}

static void
sem_operator_eintragen(
    SEM_t* semantik, SYN_knoten_t* knoten, const SEM_impl_methode_t* methode, w32 negieren, g32 vgl_op)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    ausdruck->binär.operator_methode = methode->symbol;
    ausdruck->binär.operator_methode_name = methode->ir_name;
    ausdruck->binär.operator_negieren = negieren;
    ausdruck->binär.operator_vergleich_op = vgl_op;
    knoten->datentyp = (vgl_op != 0 || ausdruck->binär.op == AST_AUSDRUCK_BINÄR_GLEICH ||
                        ausdruck->binär.op == AST_AUSDRUCK_BINÄR_UNGLEICH)
        ? semantik->typen.bool_typ
        : methode->symbol->datentyp->routine.rückgabe;
}

// `2,0 * vek`: der eingebaute Typ links hat keine eigenen Verträge, also entscheidet der rechte Operand. Gesucht ist
// `…Mit[R] für L` mit R = Typ rechts; L darf der Typ links sein oder einer, zu dem er passt (sss-71y).
// Rückgabe wie bei sem_operator_gemischt_versuchen.
static g32
sem_operator_eingebaut_links_versuchen(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_operator_verträge_t v)
{
    SYN_knoten_t* links = knoten->ausdruck->binär.links;
    SEM_datentyp_t* rechts_typ = knoten->ausdruck->binär.rechts->datentyp;
    sem_impl_instanziieren(speicher, semantik, rechts_typ, v.vertrag_mit);
    SEM_impl_eintrag_t* treffer = NULL;
    SEM_impl_methode_t* methode = NULL;
    g32 bester = 0; // 3: derselbe Typ, 2: verlustfrei, 1: nur mit Verlust (gemeldet)
    for (n64 i = 0; i < bis_sf_anzahl(&semantik->impls) && bester < 3; ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, i);
        if (imp->ist_generisch_vorlage || imp->verworfen || !Datentyp_Gültig(imp->ziel_typ) || imp->vertrag_typ == NULL)
        {
            continue;
        }
        SEM_datentyp_t* vt = imp->vertrag_typ;
        if (vt->generik_vorlage == NULL || vt->generik_vorlage->symbol == NULL ||
            bis_feld_anzahl(vt->generik_typ_args) < 1 ||
            !bis_text_ist_gleich(vt->generik_vorlage->symbol->name, bis_text((char*)v.vertrag_mit)) ||
            !sem_datentyp_ist_gleich_nominal(*(SEM_datentyp_t**)bis_feld_zgr_element(vt->generik_typ_args, 0), rechts_typ))
        {
            continue;
        }
        g32 rang = sem_datentyp_ist_gleich_nominal(imp->ziel_typ, links->datentyp) ? 3
            : sem_datentypen_kompatibel(imp->ziel_typ, links->datentyp, false) ? 2
            : sem_datentypen_kompatibel(imp->ziel_typ, links->datentyp, true) ? 1 : 0;
        if (rang <= bester)
        {
            continue;
        }
        SEM_impl_methode_t* m = sem_impl_methode_in_eintrag_suchen(imp, bis_text((char*)v.methode_mit));
        if (m != NULL && m->symbol != NULL && m->symbol->datentyp != NULL &&
            bis_feld_anzahl(m->symbol->datentyp->routine.parameter) == 2)
        {
            bester = rang;
            treffer = imp;
            methode = m;
        }
    }
    if (treffer == NULL)
    {
        return 0;
    }
    // Eine Zahl ohne eigenen Typ passt sich dem Zieltyp an
    if ((links->datentyp->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) != 0)
    {
        sem_ausdruck_analysieren(speicher, semantik, links, treffer->ziel_typ);
    }
    if (Datentyp_Gültig(links->datentyp) && !sem_datentypen_kompatibel(treffer->ziel_typ, links->datentyp, false))
    {
        spf_diagnostik_melden_fehler_datentypen_inkompatibel(
            speicher, semantik->diagnostik, links->spanne, treffer->ziel_typ, links->datentyp);
        knoten->datentyp = semantik->typen.ungültig;
        return 2;
    }
    sem_operator_eintragen(semantik, knoten, methode, v.negieren, v.vergleich_op);
    return 1;
}

// Sucht `mv_name[R]` (R = Typ des rechten Operanden) für den linken Typ und verdrahtet den Operator.
// 0: kein passendes `impl`; 1: übernommen; 2: gefunden, aber der rechte Operand passt nicht (gemeldet).
static g32
sem_operator_gemischt_versuchen(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten,
    const char* mv_name, const char* mm_name, w32 negieren, g32 vgl_op)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    SYN_knoten_t* links = ausdruck->binär.links;
    SYN_knoten_t* rechts = ausdruck->binär.rechts;
    SEM_impl_eintrag_t* g_imp = NULL;
    SEM_impl_methode_t* g_m = sem_vertrag_methode_nach_name_suchen(
        speicher, semantik, links->datentyp, bis_text((char*)mv_name), rechts->datentyp, true,
        bis_text((char*)mm_name), &g_imp);
    if (g_m == NULL || g_m->symbol == NULL || g_m->symbol->datentyp == NULL ||
        bis_feld_anzahl(g_m->symbol->datentyp->routine.parameter) != 2)
    {
        return 0;
    }
    SEM_datentyp_t* p1 = *(SEM_datentyp_t**)bis_feld_zgr_element(g_m->symbol->datentyp->routine.parameter, 1);
    // Eine Zahl ohne eigenen Typ passt sich dem Parameter an
    sem_ausdruck_analysieren(speicher, semantik, rechts, p1);
    if (Datentyp_Gültig(p1) && Datentyp_Gültig(rechts->datentyp) &&
        !sem_typ_kompatibel_mit_dyn(semantik, p1, rechts->datentyp, false))
    {
        spf_diagnostik_melden_fehler_datentypen_inkompatibel(
            speicher, semantik->diagnostik, rechts->spanne, p1, rechts->datentyp);
        knoten->datentyp = semantik->typen.ungültig;
        return 2;
    }
    sem_operator_eintragen(semantik, knoten, g_m, negieren, vgl_op);
    return 1;
}

// Das Ziel darf zweimal ausgewertet werden: Namen, Felder, Klammern, `*p` und Indizes aus solchen Teilen
static w32
sem_ist_einfacher_lwert(const SYN_knoten_t* k)
{
    if (k == NULL || k->ausdruck == NULL)
    {
        return false;
    }
    switch (k->art)
    {
        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        case AST_KNOTEN_AUSDRUCK_GANZZAHL:
            return true;
        case AST_KNOTEN_AUSDRUCK_KLAMMER:
            return sem_ist_einfacher_lwert(k->ausdruck->klammer.ausdruck);
        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
            return sem_ist_einfacher_lwert(k->ausdruck->eigenschaft.basis) &&
                   k->ausdruck->eigenschaft.eigenschaft != NULL &&
                   k->ausdruck->eigenschaft.eigenschaft->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER;
        case AST_KNOTEN_AUSDRUCK_UNÄR:
            return k->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_DEREF && sem_ist_einfacher_lwert(k->ausdruck->unär.ausdruck);
        case AST_KNOTEN_AUSDRUCK_INDEX:
            return sem_ist_einfacher_lwert(k->ausdruck->index.basis) && sem_ist_einfacher_lwert(k->ausdruck->index.index);
        default:
            return false;
    }
}

// `a += b` auf einer Schablone oder Variante wird zu `a = a + b`, damit der überladene Operator gilt.
// Liefert false, wenn der Umbau nicht möglich ist (gemeldet).
static w32
sem_zusammengesetzte_zuweisung_umschreiben(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    SYN_anweisung_t* anweisung = knoten->anweisung;
    SPF_glied_t* op = anweisung->zuweisung.op;
    g32 binär_op = 0;
    switch (op->art)
    {
        case SPF_GLIED_ZUWEISUNG_PLUS:        binär_op = AST_AUSDRUCK_BINÄR_ADDITION; break;
        case SPF_GLIED_ZUWEISUNG_MINUS:       binär_op = AST_AUSDRUCK_BINÄR_SUBTRAKTION; break;
        case SPF_GLIED_ZUWEISUNG_STERN:       binär_op = AST_AUSDRUCK_BINÄR_MULTIPLIKATION; break;
        case SPF_GLIED_ZUWEISUNG_DOPPELPUNKT: binär_op = AST_AUSDRUCK_BINÄR_DIVISION; break;
        case SPF_GLIED_ZUWEISUNG_PROZENT:     binär_op = AST_AUSDRUCK_BINÄR_MODULO; break;
        default: return true;
    }
    SYN_knoten_t* links = anweisung->zuweisung.links;
    if (!sem_ist_einfacher_lwert(links))
    {
        spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, links->spanne,
            bis_text("Die zusammengesetzte Zuweisung an eine Schablone wertet das Ziel zweimal aus: links darf nur ein "
                     "Name, Feld, Index oder '*zeiger' aus einfachen Teilen stehen."));
        return false;
    }
    SYN_knoten_t* klon = syn_knoten_klonen(speicher, links);
    SYN_knoten_t* rechnung = syn_ausdruck_binär(speicher, knoten->spanne, binär_op, klon, anweisung->zuweisung.rechts);
    SPF_glied_t* einfach = speicher->Anfordern(speicher, sizeof(SPF_glied_t));
    *einfach = *op;
    einfach->art = SPF_GLIED_ZUWEISUNG;
    anweisung->zuweisung.op = einfach;
    anweisung->zuweisung.rechts = rechnung;
    return true;
}
