// Funktionsüberladung (sss-59j, sss-z6f, k/overloading.md)
//
// Freie Routinen gleichen Namens im selben Bereich bilden eine Kette (`SEM_symbol_t.überladung_nächste`), auch über
// Module hinweg: Ein `#import` ohne Namen hängt die des Moduls an. Nur das erste Glied steht im Namensindex der Zone.
// Methoden brauchen keine Kette: Alle `impl` ohne Vertrag für denselben Typ zählen, der Aufruf sammelt sie ein.
// Dort wählt `sem_überladung_wählen` genau eine nach Anzahl und Typ der Argumente; danach läuft die Analyse wie bei
// einer einzelnen Routine.
//
// Wird nach `semantik_standard.c` eingebunden (benutzt dessen `sem_routine_syntax_parameter`).

static void sem_routinenwert_bilden(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, const SEM_symbol_t* symbol);
static w32 sem_prägung_offen(const SYN_knoten_t* routine);
static g32 sem_closure_schranken_stelle(
    const SYN_knoten_t* arg, SYN_knoten_t* spez, BIS_Feld(SYN_generik_param_t*) gparams, w32* als_zeiger);
static w32 sem_closure_schranke_offen(
    SYN_knoten_t* spez, BIS_Feld(SYN_generik_param_t*) gparams, const w32* gebunden);
static SEM_datentyp_t* sem_closure_schranke_vertrag(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* vorlage, g32 stelle, SEM_datentyp_t** gebunden_typen,
    g64* gebunden_konst, w32* gebunden, w32* ist_konst, const char** grund);
static w32 sem_closure_passt_zu_vertrag(
    BIS_speicher_t* speicher, SEM_t* semantik, const SYN_knoten_t* arg, SEM_datentyp_t* vertrag);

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
            d->deklaration->ist_fremd || d->deklaration->ist_fremd_bereich)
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

static void
sem_überladung_kette_kennzeichnen(SEM_symbol_t* kopf)
{
    for (SEM_symbol_t* s = kopf; s != NULL; s = s->überladung_nächste)
    {
        s->ist_überladen = true;
    }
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
    sem_überladung_kette_kennzeichnen(kopf);
    sem_verweis(semantik, sem_symbol_anker(kopie), kopie);
    // Umbenennen und Verweise behandeln alle Überladungen als eine Routine
    sem_verweis_gruppe(semantik, kopie->name, sem_symbol_anker(kopie), sem_symbol_anker(kopf));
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

// Nennt das (vorab geprüfte) Argument einen Typ? Dann gehört es an eine Stelle `?T | typ` und ist kein Wert
static w32
sem_überladung_ist_typ(const SYN_knoten_t* arg)
{
    const SYN_knoten_t* k = sem_ohne_klammern(arg);
    if (k == NULL)
    {
        return false;
    }
    switch (k->art)
    {
        case AST_KNOTEN_AUSDRUCK_TYP:
        case AST_KNOTEN_AUSDRUCK_GENERIK_INSTANZ:
            return true;
        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
            return k->symbol != NULL && k->symbol->art == SYM_DATENTYP;
        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            const SEM_symbol_t* basis = k->ausdruck->eigenschaft.basis->symbol;
            return basis != NULL && basis->art == SYM_MODUL && k->symbol != NULL && k->symbol->art == SYM_DATENTYP;
        }
        case AST_KNOTEN_AUSDRUCK_INDEX:
            return sem_überladung_ist_typ(k->ausdruck->index.basis);
        case AST_KNOTEN_AUSDRUCK_UNÄR:
            return k->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_DEREF && sem_überladung_ist_typ(k->ausdruck->unär.ausdruck);
        default:
            return false;
    }
}

#include "spf/semantik_überladung_generik.c"

// Dieselben Parameter? Die Rückgabe unterscheidet nicht
static w32
sem_überladung_gleich(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* a, SEM_symbol_t* b)
{
    w32 generisch = sem_ist_generische_routine(a->knoten);
    if (generisch != sem_ist_generische_routine(b->knoten))
    {
        return false;
    }
    return generisch
        ? sem_überladung_vorlagen_gleich(speicher, semantik, a, b)
        : sem_überladung_signatur_gleich(speicher, a->datentyp, b->datentyp);
}

static BIS_text_t
sem_überladung_text(BIS_speicher_t* speicher, const SEM_symbol_t* symbol)
{
    return sem_texte_verbinden(speicher, symbol->name, sem_ist_generische_routine(symbol->knoten)
        ? sem_überladung_vorlage_text(speicher, symbol)
        : sem_überladung_parameter_text(speicher, symbol->datentyp));
}

// »Bezeichner bereits vorhanden«, je Stelle einmal: Die Methoden eines `impl[T]` entstehen für jeden Typ neu
static void
sem_überladung_doppelt_melden(BIS_speicher_t* speicher, SEM_t* semantik, SPF_spanne_t spanne, BIS_text_t name)
{
    for (g32 i = 0; i < bis_feld_anzahl(semantik->diagnostik->meldungen); ++i)
    {
        const SPF_meldung_t* m = bis_feld_zgr_element(semantik->diagnostik->meldungen, i);
        if (m->fehler->kennung == SPF_FEHLER_KENNUNG_BEZEICHNER_BEREITS_VORHANDEN &&
            m->spanne.von.versatz == spanne.von.versatz &&
            bis_text_ist_gleich(spf_stelle_datei(&m->spanne.von), spf_stelle_datei(&spanne.von)))
        {
            return;
        }
    }
    spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(speicher, semantik->diagnostik, spanne, name);
}

// Nach den Signaturen: zwei Glieder mit denselben Parametern sind ein Fehler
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
            if (sem_überladung_gleich(speicher, semantik, s, eigenes))
            {
                spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                    speicher, semantik->diagnostik, dekl->spanne, eigenes->name);
                break;
            }
        }
    }
}

// Ein `#import` ohne Namen bringt `symbol` (samt Kette) mit, und der Name `vorhanden` ist schon vergeben: durch ein
// anderes Modul oder, bei einem späten Import, durch eigene Routinen. Kopien der neuen Glieder kommen hinter die
// schon importierten und vor die eigenen (`spf_sem_symbol_eigenes`). Die Ketten der Module bleiben unberührt.
// Unwahr, wenn beides keine Überladungen sein können
static w32
sem_überladung_importieren(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* vorhanden, const SEM_symbol_t* symbol)
{
    for (const SEM_symbol_t* s = symbol; s != NULL; s = s->überladung_nächste)
    {
        if (!sem_überladung_möglich(vorhanden, s->knoten))
        {
            return false;
        }
    }
    SEM_symbol_t* kopf = vorhanden;
    for (const SEM_symbol_t* s = symbol; s != NULL; s = s->überladung_nächste)
    {
        SEM_symbol_t* kopie = speicher->Anfordern(speicher, sizeof(SEM_symbol_t));
        *kopie = *s;
        kopie->ist_lokal = true;
        kopie->ist_lokal_eingebunden = true;
        kopie->überladung_nächste = NULL;

        w32 bekannt = false; // dasselbe Modul über zwei Wege
        w32 doppelt = false;
        SEM_symbol_t* davor = NULL;
        for (SEM_symbol_t* v = kopf; v != NULL && !bekannt && !doppelt; v = v->überladung_nächste)
        {
            davor = v->ist_lokal_eingebunden ? v : davor;
            bekannt = v->knoten == s->knoten;
            // Eigene Routinen haben hier noch keine Signatur; die prüft `sem_überladungen_prüfen`
            doppelt = !bekannt && v->ist_lokal_eingebunden && sem_überladung_gleich(speicher, semantik, v, kopie);
        }
        if (doppelt)
        {
            sem_überladung_doppelt_melden(speicher, semantik, s->spanne, s->name);
        }
        if (bekannt || doppelt)
        {
            continue;
        }
        if (davor != NULL)
        {
            kopie->überladung_nächste = davor->überladung_nächste;
            davor->überladung_nächste = kopie;
        }
        else
        {
            kopie->überladung_nächste = kopf;
            kopf = kopie;
            spf_sem_zone_symbol_voranstellen(speicher, semantik->zone, kopie);
        }
        sem_verweis(semantik, sem_symbol_anker(kopie), kopie);
        sem_überladung_kette_kennzeichnen(kopf);
    }
    return true;
}

// --- Auswahl ------------------------------------------------------------------------------------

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

// Prüft, ob und wie gut `kd` zu den Argumenten des Aufrufs `knoten` passt. `versatz` ist die Zahl der vorangestellten
// Parameter, die kein Argument bekommen (1: `ego` hinter `x/M(…)`)
static void
sem_überladung_kandidat_prüfen(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_überladung_kandidat_t* kd, SYN_knoten_t* knoten, g32 versatz)
{
    SEM_symbol_t* s = kd->symbol;
    BIS_feld_t argumente = knoten->ausdruck->aufruf.argumente;
    g32 arg_anz = bis_feld_anzahl(argumente);
    BIS_feld_t syn_params;
    if (sem_routine_syntax_parameter(s->knoten, &syn_params) == NULL)
    {
        return;
    }
    if (sem_prägung_offen(s->knoten->deklaration->routine.ausdruck))
    {
        sem_prägung_deklaration_aufbauen(speicher, semantik, s->knoten);
        sem_routine_syntax_parameter(s->knoten, &syn_params);
    }
    w32 generisch = sem_ist_generische_routine(s->knoten);
    if (!generisch)
    {
        sem_routine_signatur_vorbereiten(speicher, semantik, s, s->knoten);
    }
    if (!Datentyp_Gültig(s->datentyp))
    {
        return;
    }

    // Argumente für `?T | typ` und `?n | G32` gehören zu keinem Parameter
    BIS_feld_t gparams = sem_überladung_generik_parameter(s);
    g32 davor = s->knoten->deklaration->routine.ausdruck->ausdruck->routine.ist_methode && versatz == 0 ? 1 : 0;
    SYN_knoten_t** werte = speicher->Anfordern(speicher, (g64)(arg_anz + 1) * (g64)sizeof(SYN_knoten_t*));
    g32* plätze = speicher->Anfordern(speicher, (g64)(arg_anz + 1) * (g64)sizeof(g32));
    g32 anzahl = 0;
    for (g32 g = 0; g < bis_feld_anzahl(gparams); ++g)
    {
        if (((SYN_generik_param_t*)bis_feld_zgr_element(gparams, g))->argument_position + davor >= arg_anz &&
            ((SYN_generik_param_t*)bis_feld_zgr_element(gparams, g))->argument_position >= 0)
        {
            return;
        }
    }
    for (g32 a = 0; a < arg_anz; ++a)
    {
        w32 herausgelöst = false;
        for (g32 g = 0; g < bis_feld_anzahl(gparams) && !herausgelöst; ++g)
        {
            g32 position = ((SYN_generik_param_t*)bis_feld_zgr_element(gparams, g))->argument_position;
            herausgelöst = position >= 0 && position + davor == a;
        }
        kd->stellen[a] = NULL;
        if (!herausgelöst)
        {
            werte[anzahl] = bis_feld_zgr_element(argumente, a);
            plätze[anzahl++] = a;
        }
    }

    // Fehlende feste Parameter brauchen Standardwerte
    g32 p_anz = bis_feld_anzahl(syn_params) - versatz;
    w32 variadisch = p_anz > 0 && syn_parameter_ist_variadisch(bis_feld_zgr_element(syn_params, p_anz - 1 + versatz));
    g32 fest = variadisch ? p_anz - 1 : p_anz;
    if (p_anz < 0 || (!variadisch && anzahl > p_anz))
    {
        return;
    }
    for (g32 i = anzahl; i < fest; ++i)
    {
        SYN_knoten_t* p = bis_feld_zgr_element(syn_params, i + versatz);
        if (p == NULL || p->deklaration == NULL || !Ausdruck_Gültig(p->deklaration->initialisierung))
        {
            return;
        }
    }
    kd->aufgefüllt = (anzahl < fest ? fest - anzahl : 0) + (variadisch ? 1 : 0);

    SEM_zone_t* zone = NULL;
    w32* ist_closure = speicher->Anfordern(speicher, (g64)(anzahl + 1) * (g64)sizeof(w32));
    memset(ist_closure, 0, (size_t)(anzahl + 1) * sizeof(w32));
    if (generisch)
    {
        zone = sem_überladung_vorlage_binden(speicher, semantik, kd, argumente, werte, anzahl, syn_params, versatz,
            fest, davor, ist_closure);
        if (zone == NULL)
        {
            return;
        }
    }

    w32 mit_closure = false;
    for (g32 a = 0; a < anzahl; ++a)
    {
        mit_closure = mit_closure || ist_closure[a];
    }
    for (g32 a = 0; a < anzahl; ++a)
    {
        SYN_knoten_t* arg = werte[a];
        g32 index = (a < fest ? a : fest) + versatz;
        SYN_knoten_t* spez = ((SYN_knoten_t*)bis_feld_zgr_element(syn_params, index))->deklaration->spezifizierung;
        kd->stellen[plätze[a]] = spez;
        if (ist_closure[a])
        {
            continue;
        }
        semantik->in_definitionsprüfung += mit_closure ? 1 : 0; // ihr Typ steht noch nicht fest
        SEM_datentyp_t* parameter = generisch
            ? sem_überladung_typ_in_zone(speicher, semantik, s, spez, zone)
            : *(SEM_datentyp_t**)bis_feld_zgr_element(s->datentyp->routine.parameter, index);
        semantik->in_definitionsprüfung -= mit_closure ? 1 : 0;
        if (generisch && !Datentyp_Gültig(parameter))
        {
            return;
        }
        if (arg->art == AST_KNOTEN_AUSDRUCK_VARIADISCH && a < fest)
        {
            return; // `..folge` gibt es nur für variadische Parameter
        }
        if (a >= fest)
        {
            if (!Datentyp_Gültig(parameter) || parameter->art != SPF_DATENTYP_ART_FELD ||
                parameter->feld.basis == NULL || sem_datentyp_ist_dyn_zeiger(parameter->feld.basis))
            {
                continue; // die Prüfung folgt beim Aufruf
            }
            if (arg->art == AST_KNOTEN_AUSDRUCK_VARIADISCH)
            {
                arg = bis_feld_zgr_element(arg->ausdruck->variadisch.elemente, 0);
                if (arg == NULL)
                {
                    continue;
                }
            }
            else
            {
                kd->stellen[plätze[a]] = spez->spezifizierung->feld.basis;
                parameter = parameter->feld.basis;
            }
        }
        if (sem_überladung_ist_typ(arg))
        {
            return;
        }
        g32 g = sem_überladung_passung(speicher, semantik, arg, parameter);
        if (g < 0)
        {
            return;
        }
        kd->ungenau += g;
        kd->ungültig += !sem_überladung_ist_kontextabhängig(arg) && !Datentyp_Gültig(arg->datentyp) ? 1 : 0;
    }
    kd->passt = true;
}

// < 0: `a` passt besser. Zuerst zählen wenige Anpassungen, dann wenige aufgefüllte Parameter
static g32
sem_überladung_güte_vergleichen(const SEM_überladung_kandidat_t* a, const SEM_überladung_kandidat_t* b)
{
    return a->ungültig != b->ungültig ? a->ungültig - b->ungültig
        : a->ungenau != b->ungenau ? a->ungenau - b->ungenau
        : a->aufgefüllt - b->aufgefüllt;
}

// Der beste passende Kandidat, -1 ohne. Passen mehrere gleich gut und ist keiner spezieller als alle anderen, ist
// `*mehrdeutig` wahr und das Ergebnis der erste von ihnen
static g32
sem_überladung_besten_wählen(
    BIS_speicher_t* speicher, const SEM_überladung_kandidat_t* kandidaten, g32 anzahl, g32 stellen, w32* mehrdeutig)
{
    g32 bester = -1;
    g32 gleichauf = 0;
    *mehrdeutig = false;
    for (g32 i = 0; i < anzahl; ++i)
    {
        if (!kandidaten[i].passt)
        {
            continue;
        }
        g32 v = bester < 0 ? -1 : sem_überladung_güte_vergleichen(&kandidaten[i], &kandidaten[bester]);
        gleichauf = v < 0 ? 1 : v == 0 ? gleichauf + 1 : gleichauf;
        bester = v < 0 ? i : bester;
    }
    if (gleichauf <= 1)
    {
        return bester;
    }
    for (g32 i = bester; i < anzahl; ++i)
    {
        w32 gewinnt = kandidaten[i].passt &&
            sem_überladung_güte_vergleichen(&kandidaten[i], &kandidaten[bester]) == 0;
        for (g32 k = bester; k < anzahl && gewinnt; ++k)
        {
            gewinnt = k == i || !kandidaten[k].passt ||
                sem_überladung_güte_vergleichen(&kandidaten[k], &kandidaten[bester]) != 0 ||
                sem_überladung_ist_spezieller(speicher, &kandidaten[i], &kandidaten[k], stellen);
        }
        if (gewinnt)
        {
            return i;
        }
    }
    *mehrdeutig = true;
    return bester;
}

// Verwirft die Meldungen ab `anfang`, die beim Vorabprüfen von `arg` an ihm selbst entstanden: Die eigentliche Prüfung
// wiederholt sie. Was anderswo steht, etwa im Rumpf einer dabei ausgeprägten Routine, käme nicht noch einmal
static void
sem_überladung_meldungen_verwerfen(BIS_speicher_t* speicher, SEM_t* semantik, g32 anfang, const SYN_knoten_t* arg)
{
    BIS_feld_t* meldungen = &semantik->diagnostik->meldungen;
    BIS_Feld(SPF_meldung_t) behalten = bis_feld_zgr(speicher, sizeof(SPF_meldung_t));
    for (g32 i = anfang; i < bis_feld_anzahl(*meldungen); ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(*meldungen, i);
        // Eine Erweiterung sieht den Knoten nur einmal
        if (m->fehler->kennung == SPF_FEHLER_KENNUNG_ERWEITERUNG_MELDUNG ||
            m->spanne.von.versatz < arg->spanne.von.versatz || m->spanne.von.versatz > arg->spanne.bis.versatz ||
            !bis_text_ist_gleich(spf_stelle_datei(&m->spanne.von), spf_stelle_datei(&arg->spanne.von)))
        {
            bis_feld_zgr_hinzufügen(speicher, &behalten, m);
        }
    }
    bis_feld_kürzen(meldungen, anfang);
    for (g32 i = 0; i < bis_feld_anzahl(behalten); ++i)
    {
        bis_feld_zgr_hinzufügen(speicher, meldungen, bis_feld_zgr_element(behalten, i));
    }
}

// Typisiert ein Argument ohne Erwartung; die Meldungen kommen bei der eigentlichen Prüfung
static void
sem_überladung_argument_vorab(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* arg)
{
    if (arg->art == AST_KNOTEN_AUSDRUCK_VARIADISCH && !arg->ausdruck->variadisch.ist_gepackt)
    {
        arg = bis_feld_zgr_element(arg->ausdruck->variadisch.elemente, 0); // `..folge`
    }
    if (arg == NULL || sem_überladung_ist_kontextabhängig(arg) || arg->art == AST_KNOTEN_AUSDRUCK_TYP)
    {
        return;
    }
    g32 gemeldet = bis_feld_anzahl(semantik->diagnostik->meldungen);
    semantik->argumente_vorab += 1;
    sem_ausdruck_analysieren(speicher, semantik, arg, NULL);
    semantik->argumente_vorab -= 1;
    sem_überladung_meldungen_verwerfen(speicher, semantik, gemeldet, arg);
}

// Wählt unter den Kandidaten den zu den Argumenten des Aufrufs `knoten` passenden. Liefert NULL, wenn keiner oder
// mehrere passen (gemeldet)
static SEM_überladung_kandidat_t*
sem_überladung_wählen(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_überladung_kandidat_t* kandidaten, g32 anzahl,
    SYN_knoten_t* knoten, g32 versatz)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    // Manche Aufrufe werden zweimal geprüft. Dann sind die Argumente schon aufgefüllt, gebündelt und um die Typen
    // gekürzt: Es bleibt bei der ersten Wahl
    for (g32 i = 0; i < anzahl && ausdruck->aufruf.überladung != NULL; ++i)
    {
        if (kandidaten[i].symbol->knoten == ausdruck->aufruf.überladung->knoten)
        {
            return &kandidaten[i];
        }
    }

    BIS_feld_t argumente = ausdruck->aufruf.argumente;
    g32 arg_anz = bis_feld_anzahl(argumente);
    for (g32 a = 0; a < arg_anz; ++a)
    {
        sem_überladung_argument_vorab(speicher, semantik, bis_feld_zgr_element(argumente, a));
    }

    // Die Proben melden nichts; auch die Sperre nach »Endlose Rekursion?« gilt erst mit ihrer Meldung
    g32 gemeldet = bis_feld_anzahl(semantik->diagnostik->meldungen);
    w32 vorher_unentschieden = semantik->unentschieden;
    w32 vorher_endlos = semantik->generik_endlos;
    for (g32 i = 0; i < anzahl; ++i)
    {
        kandidaten[i].stellen = speicher->Anfordern(speicher, (g64)(arg_anz + 1) * (g64)sizeof(SYN_knoten_t*));
        sem_überladung_kandidat_prüfen(speicher, semantik, &kandidaten[i], knoten, versatz);
        if (!sem_ist_generische_routine(kandidaten[i].symbol->knoten))
        {
            gemeldet = bis_feld_anzahl(semantik->diagnostik->meldungen); // höchstens aus der eigenen Signatur
            continue;
        }
        bis_feld_kürzen(&semantik->diagnostik->meldungen, gemeldet);
        semantik->unentschieden = vorher_unentschieden;
        semantik->generik_endlos = vorher_endlos;
    }

    w32 mehrdeutig = false;
    g32 bester = sem_überladung_besten_wählen(speicher, kandidaten, anzahl, arg_anz, &mehrdeutig);
    if (bester >= 0 && (!mehrdeutig || kandidaten[bester].ungültig > 0))
    {
        ausdruck->aufruf.überladung = kandidaten[bester].symbol;
        return &kandidaten[bester];
    }

    // Ungültige Argumente melden sich selbst, sofern ein Wert gemeint war
    for (g32 a = 0; a < arg_anz; ++a)
    {
        SYN_knoten_t* arg = bis_feld_zgr_element(argumente, a);
        if (!sem_überladung_ist_kontextabhängig(arg) && !sem_überladung_ist_typ(arg) && !Datentyp_Gültig(arg->datentyp))
        {
            sem_ausdruck_analysieren(speicher, semantik, arg, NULL);
        }
    }
    if (bis_feld_anzahl(semantik->diagnostik->meldungen) > gemeldet)
    {
        return NULL;
    }

    // Meldung: die Argumente und die Kandidaten nennen
    BIS_text_t text = sem_texte_verbinden(speicher, bis_text(bester >= 0
        ? "Der Aufruf von '" : "Keine Überladung von '"), kandidaten[0].symbol->name);
    text = sem_texte_verbinden(speicher, text, bis_text(bester >= 0
        ? "' ist mehrdeutig; es passen:" : "' passt zu den Argumenten ("));
    if (bester < 0)
    {
        for (g32 a = 0; a < arg_anz; ++a)
        {
            SYN_knoten_t* arg = bis_feld_zgr_element(argumente, a);
            text = sem_texte_verbinden(speicher, text, bis_text(a > 0 ? "; " : ""));
            text = sem_texte_verbinden(speicher, text,
                sem_überladung_ist_kontextabhängig(arg) || arg->datentyp == NULL
                    ? bis_text("?") : sem_typ_kurzname(speicher, arg->datentyp));
        }
        text = sem_texte_verbinden(speicher, text, bis_text("). Es gibt:"));
    }
    for (g32 i = 0; i < anzahl; ++i)
    {
        if (bester >= 0 && (!kandidaten[i].passt ||
                sem_überladung_güte_vergleichen(&kandidaten[i], &kandidaten[bester]) != 0))
        {
            continue;
        }
        BIS_text_t name = sem_überladung_text(speicher, kandidaten[i].symbol);
        text = sem_texte_verbinden(speicher, text, bis_text(" "));
        text = sem_texte_verbinden(speicher, text, name);
        if (kandidaten[i].abgelehnt.größe > 0)
        {
            text = sem_texte_verbinden(speicher, text, bis_text(" (lehnt ab: "));
            text = sem_texte_verbinden(speicher, text, kandidaten[i].abgelehnt);
            text = sem_texte_verbinden(speicher, text, bis_text(")"));
        }
        // Zwei Module, die einander nicht sehen, können dasselbe schreiben: Dann hilft nur die Datei weiter
        w32 zweimal = false;
        for (g32 k = 0; k < anzahl && !zweimal; ++k)
        {
            zweimal = k != i && bis_text_ist_gleich(name, sem_überladung_text(speicher, kandidaten[k].symbol));
        }
        if (zweimal)
        {
            text = sem_texte_verbinden(speicher, text, bis_text(" in "));
            text = sem_texte_verbinden(speicher, text, spf_stelle_datei(&kandidaten[i].symbol->knoten->spanne.von));
        }
    }
    spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, knoten->spanne, text);
    return NULL;
}

// --- Kandidaten ---------------------------------------------------------------------------------

static SEM_überladung_kandidat_t*
sem_überladung_kette_sammeln(BIS_speicher_t* speicher, SEM_symbol_t* kopf, g32* anzahl)
{
    *anzahl = 0;
    for (SEM_symbol_t* s = kopf; s != NULL; s = s->überladung_nächste)
    {
        *anzahl += 1;
    }
    SEM_überladung_kandidat_t* erg =
        speicher->Anfordern(speicher, (g64)*anzahl * (g64)sizeof(SEM_überladung_kandidat_t));
    memset(erg, 0, (size_t)*anzahl * sizeof(SEM_überladung_kandidat_t));
    g32 i = 0;
    for (SEM_symbol_t* s = kopf; s != NULL; s = s->überladung_nächste)
    {
        erg[i++].symbol = s;
    }
    return erg;
}

// Derselbe `impl`, vielleicht für denselben Typ ein zweites Mal ausgeprägt
static w32
sem_impl_ist_derselbe(const SEM_impl_eintrag_t* a, const SEM_impl_eintrag_t* b)
{
    return a == b || a->deklaration == b->deklaration || (a->vorlage != NULL && a->vorlage == b->vorlage);
}

static w32
sem_impl_hat_überladungen(const SEM_impl_eintrag_t* imp, SEM_datentyp_t* typ)
{
    return imp->vertrag_typ == NULL && !imp->ist_generisch_vorlage && imp->ziel_typ != NULL &&
        sem_datentyp_ist_gleich_nominal(imp->ziel_typ, typ);
}

static w32
sem_selbe_stelle(SPF_spanne_t a, SPF_spanne_t b)
{
    return a.von.versatz == b.von.versatz && bis_text_ist_gleich(spf_stelle_datei(&a.von), spf_stelle_datei(&b.von));
}

// Hat ein `impl` ohne Vertrag für `typ` außer `methode` noch eine dieses Namens? Meistens nicht, dann gibt es nichts zu
// wählen. Das merkt sich die Suche: Beim nächsten Aufruf zählen nur `impl`, die seitdem dazukamen. Methoden, die ein
// früheres erst später bekam, kennzeichnet `sem_impl_überladungen_eintragen`
static w32
sem_methode_ist_mehrfach(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* typ, const SEM_impl_methode_t* methode)
{
    if (methode->symbol->ist_überladen)
    {
        return true;
    }
    BIS_text_t schlüssel = { .daten = (char*)&methode->symbol, .größe = sizeof(methode->symbol) };
    n64 geprüft = (n64)(uintptr_t)bis_tabelle_suchen(semantik->einzelne_methoden, schlüssel);
    n64 anzahl = bis_sf_anzahl(&semantik->impls);
    for (n64 i = geprüft; i < bis_sf_anzahl(&semantik->impls); ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, i);
        if (!sem_impl_hat_überladungen(imp, typ))
        {
            continue;
        }
        for (n64 m = 0; m < bis_sf_anzahl(&imp->methoden); ++m)
        {
            const SEM_impl_methode_t* andere = bis_sf_element(&imp->methoden, m);
            if (andere->symbol != methode->symbol && bis_text_ist_gleich(andere->name, methode->name))
            {
                return true;
            }
        }
    }
    if (anzahl > geprüft)
    {
        bis_tabelle_setzen(speicher, semantik->einzelne_methoden, schlüssel, (void*)(uintptr_t)anzahl);
    }
    return false;
}

// Alle Methoden `name` aus den `impl` ohne Vertrag für `typ`, in der Reihenfolge der `impl`
static SEM_überladung_kandidat_t*
sem_methode_überladungen_sammeln(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* typ, BIS_text_t name, w32 nur_mit_ego, g32* anzahl)
{
    BIS_Feld(SEM_impl_eintrag_t*) quellen = bis_feld_zgr(speicher, sizeof(SEM_impl_eintrag_t*));
    BIS_Feld(SEM_impl_methode_t*) methoden = bis_feld_zgr(speicher, sizeof(SEM_impl_methode_t*));
    for (n64 i = 0; i < bis_sf_anzahl(&semantik->impls); ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, i);
        if (!sem_impl_hat_überladungen(imp, typ) || sem_impl_methode_in_eintrag_suchen(imp, name) == NULL)
        {
            continue;
        }
        w32 bekannt = false;
        for (g32 q = 0; q < bis_feld_anzahl(quellen) && !bekannt; ++q)
        {
            bekannt = sem_impl_ist_derselbe(*(SEM_impl_eintrag_t**)bis_feld_zgr_element(quellen, q), imp);
        }
        if (bekannt)
        {
            continue;
        }
        bis_feld_zgr_hinzufügen(speicher, &quellen, &imp);
        g32 vorige = bis_feld_anzahl(methoden);
        for (n64 m = 0; m < bis_sf_anzahl(&imp->methoden); ++m)
        {
            SEM_impl_methode_t* methode = bis_sf_element(&imp->methoden, m);
            if (methode->doppelt || methode->symbol == NULL || (nur_mit_ego && !methode->ist_methode) ||
                !bis_text_ist_gleich(methode->name, name))
            {
                continue;
            }
            // Ein Modul mit Parametern, zweimal importiert, bringt dieselbe Methode zweimal mit
            w32 doppelt = false;
            for (g32 v = 0; v < vorige && !doppelt; ++v)
            {
                SEM_impl_methode_t* andere = *(SEM_impl_methode_t**)bis_feld_zgr_element(methoden, v);
                doppelt = sem_selbe_stelle(andere->deklaration->spanne, methode->deklaration->spanne) &&
                    sem_überladung_gleich(speicher, semantik, andere->symbol, methode->symbol);
            }
            if (!doppelt)
            {
                bis_feld_zgr_hinzufügen(speicher, &methoden, &methode);
            }
        }
    }

    *anzahl = bis_feld_anzahl(methoden);
    SEM_überladung_kandidat_t* erg =
        speicher->Anfordern(speicher, (g64)(*anzahl + 1) * (g64)sizeof(SEM_überladung_kandidat_t));
    memset(erg, 0, (size_t)(*anzahl + 1) * sizeof(SEM_überladung_kandidat_t));
    for (g32 i = 0; i < *anzahl; ++i)
    {
        erg[i].methode = *(SEM_impl_methode_t**)bis_feld_zgr_element(methoden, i);
        erg[i].symbol = erg[i].methode->symbol;
    }
    return erg;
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
    g32 anzahl = 0;
    SEM_überladung_kandidat_t* kandidaten = sem_überladung_kette_sammeln(speicher, basis->symbol, &anzahl);
    const SEM_überladung_kandidat_t* gewählt = sem_überladung_wählen(speicher, semantik, kandidaten, anzahl, knoten, 0);
    if (gewählt == NULL)
    {
        return false;
    }
    basis->symbol = gewählt->symbol;
    basis->datentyp = gewählt->symbol->datentyp;
    sem_verweis(semantik, basis->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT &&
            basis->ausdruck->eigenschaft.eigenschaft != NULL
        ? basis->ausdruck->eigenschaft.eigenschaft->spanne : basis->spanne, gewählt->symbol);
    return true;
}

// Hinter `x/M(…)` zählt eine Funktion ohne `ego` nicht, auch wenn sie zuerst dasteht. Ohne andere bleibt es bei ihr
static SEM_impl_methode_t*
sem_methode_mit_ego(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_impl_eintrag_t* imp, SEM_impl_methode_t* gefunden)
{
    if (gefunden == NULL || gefunden->ist_methode || imp == NULL || imp->vertrag_typ != NULL)
    {
        return gefunden;
    }
    g32 anzahl = 0;
    const SEM_überladung_kandidat_t* kandidaten = sem_methode_überladungen_sammeln(
        speicher, semantik, imp->ziel_typ, gefunden->name, true, &anzahl);
    return anzahl > 0 ? kandidaten[0].methode : gefunden;
}

// `Typ/Methode` als Wert: Module, die einander nicht sehen, können denselben Typ um denselben Namen ergänzt haben
static void
sem_methode_überladung_kennzeichnen(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* typ, SEM_impl_methode_t* methode)
{
    g32 anzahl = 0;
    sem_methode_überladungen_sammeln(speicher, semantik, typ, methode->name, false, &anzahl);
    methode->symbol->ist_überladen = methode->symbol->ist_überladen || anzahl > 1;
}

// Aufruf einer Methode: `gefunden` ist die erste Methode des Namens; liefert die zu den Argumenten passende
// (oder `gefunden`, wenn nichts überladen ist), NULL nach einer Meldung.
static SEM_impl_methode_t*
sem_methode_überladung_wählen(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_impl_eintrag_t* imp,
    SEM_impl_methode_t* gefunden, g32 versatz)
{
    if (gefunden == NULL || gefunden->symbol == NULL || imp == NULL || imp->vertrag_typ != NULL ||
        !sem_methode_ist_mehrfach(speicher, semantik, imp->ziel_typ, gefunden))
    {
        return gefunden;
    }
    g32 anzahl = 0;
    SEM_überladung_kandidat_t* kandidaten = sem_methode_überladungen_sammeln(
        speicher, semantik, imp->ziel_typ, gefunden->name, versatz > 0, &anzahl);
    if (anzahl <= 1)
    {
        return gefunden;
    }
    const SEM_überladung_kandidat_t* gewählt =
        sem_überladung_wählen(speicher, semantik, kandidaten, anzahl, knoten, versatz);
    return gewählt != NULL ? gewählt->methode : NULL;
}

// --- Methoden eintragen -------------------------------------------------------------------------

// Methoden gleichen Namens in den `impl` (ohne Vertrag) eines Typs sind Überladungen. `imp` ist eben vorbereitet: Meldet
// Methoden mit denselben Parametern und gibt jeder einen IR-Namen, den im Programm keine andere trägt
static void
sem_impl_überladungen_eintragen(BIS_speicher_t* speicher, SEM_t* semantik, SEM_impl_eintrag_t* imp)
{
    if (imp->vertrag_typ != NULL || imp->ist_closure || imp->ist_generisch_vorlage || imp->ziel_typ == NULL)
    {
        return;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&semantik->impls); ++i)
    {
        SEM_impl_eintrag_t* anderes = bis_sf_element(&semantik->impls, i);
        if (!sem_impl_hat_überladungen(anderes, imp->ziel_typ) ||
            (anderes != imp && sem_impl_ist_derselbe(anderes, imp)))
        {
            continue;
        }
        for (n64 n = 0; n < bis_sf_anzahl(&imp->methoden); ++n)
        {
            SEM_impl_methode_t* neu = bis_sf_element(&imp->methoden, n);
            n64 bis = anderes == imp ? n : bis_sf_anzahl(&anderes->methoden);
            for (n64 m = 0; m < bis && !neu->doppelt; ++m)
            {
                SEM_impl_methode_t* da = bis_sf_element(&anderes->methoden, m);
                if (da->doppelt || !bis_text_ist_gleich(da->name, neu->name))
                {
                    continue;
                }
                if (sem_überladung_gleich(speicher, semantik, da->symbol, neu->symbol))
                {
                    if (!sem_selbe_stelle(da->deklaration->spanne, neu->deklaration->spanne))
                    {
                        neu->doppelt = true;
                        sem_überladung_doppelt_melden(speicher, semantik, neu->deklaration->spanne, neu->name);
                    }
                    continue;
                }
                da->symbol->ist_überladen = true;
                neu->symbol->ist_überladen = true;
                if (bis_text_ist_gleich(anderes->modul_quelle, imp->modul_quelle))
                {
                    SYN_knoten_t* neu_name = bis_feld_zgr_element(neu->deklaration->deklaration->namen, 0);
                    SYN_knoten_t* da_name = bis_feld_zgr_element(da->deklaration->deklaration->namen, 0);
                    sem_verweis_gruppe(semantik, neu->name, neu_name->spanne, da_name->spanne);
                }
            }
        }
    }

    // `Typ::Name`, bei mehreren im selben `impl` oder einem vergebenen Namen `Typ::Name(Parametertypen)`
    for (n64 n = 0; n < bis_sf_anzahl(&imp->methoden); ++n)
    {
        SEM_impl_methode_t* methode = bis_sf_element(&imp->methoden, n);
        if (sem_ist_generische_routine(methode->deklaration))
        {
            continue; // ihre Ausprägungen heißen für sich
        }
        w32 mehrfach = false;
        for (n64 m = 0; m < bis_sf_anzahl(&imp->methoden) && !mehrfach; ++m)
        {
            mehrfach = m != n && bis_text_ist_gleich(methode->name, bis_sf_element(&imp->methoden, m)->name);
        }
        BIS_text_t parameter = sem_überladung_parameter_text(speicher, methode->symbol->datentyp);
        SPF_stelle_t stelle = methode->deklaration->spanne.von;
        char zahl[24];
        int länge = snprintf(zahl, sizeof(zahl), "@%d", (int)stelle.versatz);
        BIS_text_t schlüssel = sem_texte_verbinden(speicher, spf_stelle_datei(&stelle),
            sem_text_kopieren(speicher, zahl, länge > 0 ? (g64)länge : 0));
        schlüssel = sem_texte_verbinden(speicher, schlüssel, parameter);
        const char* belegt = bis_tabelle_suchen(semantik->monomorph_typen_cache,
            sem_texte_verbinden(speicher, bis_text("methode:"), methode->ir_name));
        if (mehrfach || (belegt != NULL && strcmp(belegt, schlüssel.daten) != 0))
        {
            methode->ir_name = sem_texte_verbinden(speicher, methode->ir_name, parameter);
        }
        methode->ir_name = sem_ausprägung_name_eindeutig(
            speicher, semantik, "methode:", methode->ir_name, schlüssel);
    }
}

// --- Als Wert -----------------------------------------------------------------------------------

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

// Die Überladungen, zu denen `symbol` gehört: die Kette einer freien Routine oder die Methoden seines Typs
static SEM_überladung_kandidat_t*
sem_überladungen_sammeln(BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* symbol, g32* anzahl)
{
    for (n64 i = 0; symbol->überladung_nächste == NULL && i < bis_sf_anzahl(&semantik->impls); ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, i);
        for (n64 m = 0; imp->vertrag_typ == NULL && imp->ziel_typ != NULL && m < bis_sf_anzahl(&imp->methoden); ++m)
        {
            const SEM_impl_methode_t* methode = bis_sf_element(&imp->methoden, m);
            if (methode->symbol == symbol)
            {
                return sem_methode_überladungen_sammeln(
                    speicher, semantik, imp->ziel_typ, methode->name, false, anzahl);
            }
        }
    }
    return sem_überladung_kette_sammeln(speicher, symbol, anzahl);
}

// Eine überladene Routine als Wert (`f | (G32) -> G32 = Name`): der erwartete Routinentyp wählt das Glied. Eine feste
// Signatur geht vor; eine generische bleibt danach eine Vorlage, die `sem_generische_als_wert_wählen` ausprägt
static void
sem_überladung_als_wert_wählen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* ziel, SEM_datentyp_t* erwartet)
{
    g32 anzahl = 0;
    SEM_überladung_kandidat_t* kandidaten = sem_überladungen_sammeln(speicher, semantik, ziel->symbol, &anzahl);
    w32 hat_erwartung = Datentyp_Gültig(erwartet) && erwartet->art == SPF_DATENTYP_ART_ROUTINE;
    g32 stellen = hat_erwartung ? bis_feld_anzahl(erwartet->routine.parameter) : 0;
    g32 treffer = anzahl == 1 ? 0 : -1;
    g32 gemeldet = bis_feld_anzahl(semantik->diagnostik->meldungen);
    w32 passt_generisch = false;
    for (g32 i = 0; hat_erwartung && treffer < 0 && i < anzahl; ++i)
    {
        SEM_überladung_kandidat_t* kd = &kandidaten[i];
        if (sem_ist_generische_routine(kd->symbol->knoten))
        {
            kd->stellen = speicher->Anfordern(speicher, (g64)(stellen + 1) * (g64)sizeof(SYN_knoten_t*));
            kd->passt = !erwartet->routine.ist_c && sem_überladung_vorlage_als_wert(speicher, semantik, kd, erwartet);
            passt_generisch = passt_generisch || kd->passt;
            bis_feld_kürzen(&semantik->diagnostik->meldungen, gemeldet);
            continue;
        }
        sem_routine_signatur_vorbereiten(speicher, semantik, kd->symbol, kd->symbol->knoten);
        gemeldet = bis_feld_anzahl(semantik->diagnostik->meldungen);
        const SEM_datentyp_t* dt = kd->symbol->datentyp;
        if (Datentyp_Gültig(dt) && dt->routine.ist_c == erwartet->routine.ist_c &&
            sem_überladung_signatur_gleich(speicher, dt, erwartet) &&
            sem_überladung_rückgaben_gleich(speicher, dt, erwartet))
        {
            treffer = i;
        }
    }
    w32 mehrdeutig = false;
    if (treffer < 0 && passt_generisch)
    {
        treffer = sem_überladung_besten_wählen(speicher, kandidaten, anzahl, stellen, &mehrdeutig);
    }
    if (treffer >= 0 && !mehrdeutig)
    {
        SEM_symbol_t* gewählt = kandidaten[treffer].symbol;
        ziel->symbol = gewählt;
        ziel->datentyp = gewählt->datentyp;
        if (!sem_ist_generische_routine(gewählt->knoten))
        {
            sem_routinenwert_bilden(speicher, semantik, ziel, gewählt);
        }
        if (kandidaten[treffer].methode == NULL)
        {
            sem_verweis(semantik, ziel->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT &&
                    ziel->ausdruck->eigenschaft.eigenschaft != NULL
                ? ziel->ausdruck->eigenschaft.eigenschaft->spanne : ziel->spanne, gewählt);
        }
        else
        {
            sem_verweis_auf(semantik, kandidaten[treffer].methode->name, ziel->ausdruck->eigenschaft.eigenschaft->spanne,
                gewählt->knoten->spanne, SPF_NAME_METHODE, gewählt->datentyp);
        }
        return;
    }
    BIS_text_t text = sem_texte_verbinden(speicher, bis_text("'"), ziel->symbol->name);
    text = sem_texte_verbinden(speicher, text, bis_text(mehrdeutig
        ? "' ist überladen, und mehrere Überladungen passen gleich gut zur erwarteten Signatur."
        : hat_erwartung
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
