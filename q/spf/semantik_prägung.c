// Eingeprägte Argumente (sss-peev, k/baked-arguments.md): `Fünf || #prägen Addiere(a = 5).`
//
// Das Ergebnis ist eine eigene Routine: eine Kopie des Ziels, aus deren Signatur die genannten Parameter
// verschwunden sind. Im Rumpf stehen sie weiter unter ihrem Namen, mit dem festen Wert (`routine.eingeprägt`);
// Senker und Optimierer sehen sie wie eine Variable, die nur einmal geschrieben wird. Typ- und Wertparameter
// (`?T`, `?n`) bindet eine Zone wie bei einer Ausprägung. Bleiben welche offen, ist das Ergebnis wieder generisch.
//
// Signatur und Rumpf gelten im Bereich des Ziels (`routine.heimat_zone`), die Werte in dem von `#prägen`.

#define SEM_MAX_PRÄGUNG_TIEFE 16

static void
sem_prägung_melden(BIS_speicher_t* speicher, SEM_t* semantik, SPF_spanne_t spanne, const char* form, BIS_text_t name)
{
    char text[384];
    snprintf(text, sizeof(text), form, (int)(name.größe < 120 ? name.größe : 120), name.daten);
    spf_diagnostik_melden_fehler_generik(
        speicher, semantik->diagnostik, spanne, sem_text_kopieren(speicher, text, (g64)strlen(text)));
}

// Eine noch nicht aufgebaute oder fehlerhafte Prägung
static w32
sem_prägung_offen(const SYN_knoten_t* routine)
{
    return routine != NULL && routine->ausdruck != NULL && routine->ausdruck->routine.prägung_ziel != NULL &&
        routine->ausdruck->routine.prägung_zustand != SYN_PRÄGUNG_FERTIG;
}

// Die Routine (oder erste Überladung), die `Name` oder `Modul/Name` meint; NULL, wenn gemeldet
static SEM_symbol_t*
sem_prägung_ziel_suchen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    SEM_symbol_t* erg = NULL;
    SYN_knoten_t* name = knoten;
    if (knoten->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT)
    {
        name = knoten->ausdruck->eigenschaft.eigenschaft;
        SEM_symbol_t* basis = sem_prägung_ziel_suchen(speicher, semantik, knoten->ausdruck->eigenschaft.basis);
        if (basis == NULL)
        {
            return NULL;
        }
        if (basis->art != SYM_MODUL || basis->zone == NULL)
        {
            sem_prägung_melden(speicher, semantik, knoten->spanne,
                "Hinter '#prägen' steht eine Routine oder Modul/Routine; »%.*s« ist kein Modul. "
                "Methoden lassen sich noch nicht prägen.", basis->name);
            return NULL;
        }
        erg = sem_modul_symbol(basis->zone, name->ausdruck->bezeichner.wert);
        if (erg == NULL && sem_lokalen_namen_melden(
                speicher, semantik, basis->zone, name->ausdruck->bezeichner.wert, name->spanne))
        {
            return NULL;
        }
    }
    else
    {
        erg = sem_bezeichner_analysieren(speicher, semantik, name->ausdruck->bezeichner.wert);
    }
    if (!Symbol_Gültig(erg))
    {
        spf_diagnostik_melden_fehler_unbekannter_bezeichner(
            speicher, semantik->diagnostik, name->spanne, name->ausdruck->bezeichner.wert);
        return NULL;
    }
    sem_verweis(semantik, name->spanne, erg);
    return erg;
}

static g32
sem_prägung_parameter_index(BIS_feld_t parameter, BIS_text_t name)
{
    for (g32 i = 0; i < bis_feld_anzahl(parameter); ++i)
    {
        SYN_knoten_t* p = bis_feld_zgr_element(parameter, i);
        SYN_knoten_t* n = bis_feld_zgr_element(p->deklaration->namen, 0);
        if (n != NULL && bis_text_ist_gleich(SynAusdr_Text(n).wert, name))
        {
            return i;
        }
    }
    return -1;
}

// Erstes Argument, zu dem `dekl` keinen Parameter hat; NULL, wenn alle passen
static SYN_ausdruck_kompositum_eigenschaft_t*
sem_prägung_unbekanntes_argument(const SYN_knoten_t* dekl, BIS_feld_t argumente)
{
    for (g32 i = 0; i < bis_feld_anzahl(argumente); ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(argumente, i);
        if (sem_generik_index(dekl->deklaration->generik_parameter, e->name) < 0 &&
            sem_prägung_parameter_index(dekl->deklaration->routine.ausdruck->ausdruck->routine.parameter, e->name) < 0)
        {
            return e;
        }
    }
    return NULL;
}

// Wählt die Überladung, die alle genannten Parameter hat
static SEM_symbol_t*
sem_prägung_überladung_wählen(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_symbol_t* kopf, BIS_feld_t argumente, SPF_spanne_t spanne)
{
    SEM_symbol_t* erg = NULL;
    SYN_ausdruck_kompositum_eigenschaft_t* unbekannt = NULL;
    g32 treffer = 0;
    for (SEM_symbol_t* s = kopf; s != NULL; s = s->überladung_nächste)
    {
        SYN_knoten_t* dekl = s->knoten;
        if (s->art != SYM_ROUTINE || dekl == NULL || dekl->art != AST_KNOTEN_DEKLARATION_ROUTINE ||
            dekl->deklaration->routine.ausdruck == NULL)
        {
            sem_prägung_melden(speicher, semantik, spanne, "»%.*s« ist keine Routine und lässt sich nicht prägen.",
                kopf->name);
            return NULL;
        }
        if (sem_prägung_offen(dekl->deklaration->routine.ausdruck))
        {
            sem_prägung_deklaration_aufbauen(speicher, semantik, dekl);
            if (sem_prägung_offen(dekl->deklaration->routine.ausdruck))
            {
                return NULL; // gemeldet
            }
        }
        SYN_ausdruck_kompositum_eigenschaft_t* fehlt = sem_prägung_unbekanntes_argument(dekl, argumente);
        if (fehlt != NULL)
        {
            unbekannt = fehlt;
            continue;
        }
        treffer += 1;
        erg = s;
    }
    if (treffer == 0 && kopf->überladung_nächste != NULL)
    {
        sem_prägung_melden(speicher, semantik, spanne,
            "Keine Überladung von »%.*s« hat alle genannten Parameter.", kopf->name);
        return NULL;
    }
    if (treffer == 0)
    {
        sem_prägung_melden(speicher, semantik, unbekannt->spanne,
            "Die geprägte Routine hat keinen Parameter »%.*s«.", unbekannt->name);
        return NULL;
    }
    if (treffer > 1)
    {
        sem_prägung_melden(speicher, semantik, spanne,
            "Mehrere Überladungen von »%.*s« haben die genannten Parameter; '#prägen' braucht eine eindeutige.",
            kopf->name);
        return NULL;
    }
    return erg;
}

// Bindet einen Typ- oder Wertparameter an sein Argument
static w32
sem_prägung_generik_binden(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_generik_param_t* gp,
    SYN_ausdruck_kompositum_eigenschaft_t* argument,
    SEM_datentyp_t** typ,
    g64* wert)
{
    if (gp->ist_konst)
    {
        if (gp->konst_typ == NULL)
        {
            gp->konst_typ = syn_spezifizierung_bezeichner(speicher, gp->spanne, bis_text("N64")); // `[?N]T`
            gp->konst_typ->spezifizierung->bezeichner.typ_argumente = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
        }
        *typ = semantik->typen.n64;
        sem_verweis_auf(semantik, argument->name, argument->spanne, gp->spanne, SPF_NAME_PARAMETER, NULL);
        return sem_generik_wert_argument(speicher, semantik, gp, argument->ausdruck, wert);
    }
    *typ = sem_generik_typ_argument(speicher, semantik, argument->ausdruck);
    sem_verweis_auf(semantik, argument->name, argument->spanne, gp->spanne, SPF_NAME_TYPPARAMETER, *typ);
    return Datentyp_Gültig(*typ);
}

// Füllt `knoten` (AUSDRUCK_ROUTINE mit `prägung_ziel`) mit der Kopie des Ziels. Die offen gebliebenen
// Generik-Parameter und deren `wobei` kommen an `eigene`. Liefert false, wenn gemeldet.
static w32
sem_prägung_aufbauen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SYN_knoten_t* eigene)
{
    SYN_ausdruck_t* a = knoten->ausdruck;
    BIS_feld_t argumente = a->routine.prägung_argumente->ausdruck->kompositum.eigenschaften;
    if (a->routine.prägung_zustand == SYN_PRÄGUNG_LÄUFT)
    {
        spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, knoten->spanne,
            bis_text("Diese Prägung hängt von sich selbst ab."));
        return false;
    }
    a->routine.prägung_zustand = SYN_PRÄGUNG_LÄUFT;

    SEM_symbol_t* ziel = sem_prägung_ziel_suchen(speicher, semantik, a->routine.prägung_ziel);
    ziel = ziel != NULL
        ? sem_prägung_überladung_wählen(speicher, semantik, ziel, argumente, a->routine.prägung_ziel->spanne)
        : NULL;
    if (ziel == NULL)
    {
        return false;
    }
    const SYN_ausdruck_t* original = ziel->knoten->deklaration->routine.ausdruck->ausdruck;
    if (ziel->knoten->deklaration->ist_fremd || original->routine.eingebaut != SYN_EINGEBAUT_KEINE ||
        !Anweisung_Gültig(original->routine.rumpf))
    {
        sem_prägung_melden(speicher, semantik, a->routine.prägung_ziel->spanne,
            "»%.*s« ist fremd oder eingebaut, hat also keinen Rumpf in SSS, und lässt sich nicht prägen. "
            "Eine eigene Routine darum geht.", ziel->name);
        return false;
    }

    SEM_zone_t* heimat = ziel->zone != NULL && ziel->zone->über != NULL ? ziel->zone->über : semantik->global;
    SYN_knoten_t* klon = syn_knoten_klonen(speicher, ziel->knoten);
    SYN_ausdruck_t* q = klon->deklaration->routine.ausdruck->ausdruck;
    BIS_Feld(SYN_generik_param_t*) gparams = klon->deklaration->generik_parameter;
    sem_generik_arten_klären(semantik, ziel, gparams);

    g32 gp_anz = bis_feld_anzahl(gparams);
    g32 p_anz = bis_feld_anzahl(q->routine.parameter);
    SEM_datentyp_t** geb_t = speicher->Anfordern(speicher, (g64)(gp_anz + 1) * (g64)sizeof(SEM_datentyp_t*));
    g64* geb_k = speicher->Anfordern(speicher, (g64)(gp_anz + 1) * (g64)sizeof(g64));
    w32* geb_mask = speicher->Anfordern(speicher, (g64)(gp_anz + 1) * (g64)sizeof(w32));
    SYN_knoten_t** fest = speicher->Anfordern(speicher, (g64)(p_anz + 1) * (g64)sizeof(SYN_knoten_t*));
    memset(geb_t, 0, (size_t)(gp_anz + 1) * sizeof(SEM_datentyp_t*));
    memset(geb_k, 0, (size_t)(gp_anz + 1) * sizeof(g64));
    memset(geb_mask, 0, (size_t)(gp_anz + 1) * sizeof(w32));
    memset(fest, 0, (size_t)(p_anz + 1) * sizeof(SYN_knoten_t*));

    // 1. Jedes Argument seinem Parameter zuordnen
    for (g32 i = 0; i < bis_feld_anzahl(argumente); ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(argumente, i);
        g32 g = sem_generik_index(gparams, e->name);
        g32 p = g < 0 ? sem_prägung_parameter_index(q->routine.parameter, e->name) : -1;
        if (g >= 0 ? geb_mask[g] : fest[p] != NULL)
        {
            sem_prägung_melden(
                speicher, semantik, e->spanne, "Der Parameter »%.*s« ist hier zweimal genannt.", e->name);
            return false;
        }
        if (g >= 0)
        {
            if (!sem_prägung_generik_binden(
                    speicher, semantik, bis_feld_zgr_element(gparams, g), e, &geb_t[g], &geb_k[g]))
            {
                return false;
            }
            geb_mask[g] = true;
            continue;
        }
        SYN_knoten_t* parameter = bis_feld_zgr_element(q->routine.parameter, p);
        if (syn_parameter_ist_variadisch(parameter))
        {
            sem_prägung_melden(speicher, semantik, e->spanne,
                "»%.*s« ist variadisch; variable Argumente lassen sich nicht einprägen.", e->name);
            return false;
        }
        sem_verweis_auf(semantik, e->name, e->spanne, parameter->spanne, SPF_NAME_PARAMETER, NULL);
        fest[p] = e->ausdruck;
    }

    // 2. Ein Wert an einer `?`-Stelle bestimmt den Typ
    for (g32 p = 0; p < p_anz; ++p)
    {
        SYN_knoten_t* parameter = bis_feld_zgr_element(q->routine.parameter, p);
        if (fest[p] != NULL && sem_generik_hat_markierung(parameter->deklaration->spezifizierung))
        {
            sem_ausdruck_analysieren(speicher, semantik, fest[p], NULL);
            sem_generik_unifizieren(parameter->deklaration->spezifizierung,
                sem_typ_konkretisieren(semantik, fest[p]->datentyp), gparams, geb_t, geb_k, geb_mask);
        }
    }

    // 3. Stellen im Aufruf neu zählen: Typen und Werte (`?T | typ`, `?n | G32`) stehen dort zwischen den übrigen
    g32 stellen = p_anz + gp_anz;
    g32* neue_stelle = speicher->Anfordern(speicher, (g64)(stellen + 1) * (g64)sizeof(g32));
    g32 nächster = 0;
    g32 vergeben = 0;
    for (g32 stelle = 0; stelle < stellen; ++stelle)
    {
        g32 g = 0;
        while (g < gp_anz &&
               ((SYN_generik_param_t*)bis_feld_zgr_element(gparams, g))->argument_position != stelle)
        {
            g += 1;
        }
        w32 entfällt = g < gp_anz ? geb_mask[g] : nächster < p_anz && fest[nächster] != NULL;
        nächster += g < gp_anz ? 0 : 1;
        neue_stelle[stelle] = vergeben;
        vergeben += entfällt ? 0 : 1;
    }

    // 4. Gebundene von offenen Generik-Parametern trennen
    BIS_Feld(SYN_generik_param_t*) gebunden = bis_feld_zgr(speicher, sizeof(SYN_generik_param_t));
    BIS_Feld(SYN_generik_param_t*) offen = bis_feld_zgr(speicher, sizeof(SYN_generik_param_t));
    w32* ist_k = speicher->Anfordern(speicher, (g64)(gp_anz + 1) * (g64)sizeof(w32));
    for (g32 g = 0; g < gp_anz; ++g)
    {
        SYN_generik_param_t* gp = bis_feld_zgr_element(gparams, g);
        if (!geb_mask[g])
        {
            gp->argument_position = gp->argument_position < 0 ? -1 : neue_stelle[gp->argument_position];
            bis_feld_zgr_hinzufügen(speicher, &offen, gp);
            continue;
        }
        g32 n = bis_feld_anzahl(gebunden);
        geb_t[n] = gp->ist_konst ? semantik->typen.n64 : geb_t[g];
        geb_k[n] = geb_k[g];
        ist_k[n] = gp->ist_konst;
        bis_feld_zgr_hinzufügen(speicher, &gebunden, gp);
    }
    g32 gebunden_anz = bis_feld_anzahl(gebunden);
    if (q->routine.anpassen != NULL && gebunden_anz > 0)
    {
        if (bis_feld_anzahl(offen) > 0)
        {
            sem_prägung_melden(speicher, semantik, knoten->spanne,
                "»%.*s« hat ein '#anpassen': '#prägen' legt dann alle '?'-Parameter fest oder keinen.", ziel->name);
            return false;
        }
        SEM_anpassung_e urteil = sem_anpassen(semantik, ziel, geb_t, geb_k, ist_k, gebunden_anz);
        if (urteil == SEM_ANPASSUNG_ABGELEHNT)
        {
            BIS_text_t text = sem_texte_verbinden(speicher, ziel->name, bis_text("« lehnt die Prägung ab: "));
            sem_prägung_melden(speicher, semantik, knoten->spanne, "»%.*s",
                sem_texte_verbinden(speicher, text, semantik->anpassung_grund));
        }
        if (urteil != SEM_ANPASSUNG_GILT)
        {
            return false;
        }
    }
    if (gebunden_anz > 0)
    {
        SEM_zone_t* vorher_global = semantik->global;
        semantik->global = heimat;
        heimat = sem_generik_bindungs_zone_erstellen(speicher, semantik, gebunden, geb_t, geb_k, ist_k, gebunden_anz);
        semantik->global = vorher_global;
        for (g32 g = 0; semantik->in_definitionsprüfung > 0 && g < gebunden_anz; ++g)
        {
            // In einer Definitionsprüfung sind die Werte nur angenommen
            SYN_generik_param_t* gp = bis_feld_zgr_element(gebunden, g);
            SEM_symbol_t* wert = ist_k[g] ? spf_sem_zone_symbol_suchen(heimat, gp->name, false) : NULL;
            if (wert != NULL)
            {
                wert->ist_platzhalter = true;
            }
        }
        // `wobei` kann offene Parameter nennen; dann prüft es erst deren Ausprägung
        BIS_Feld(SYN_wobei_schranke_t*) wobei = bis_feld_anzahl(offen) == 0
            ? klon->deklaration->wobei_schranken
            : bis_feld_zgr(speicher, sizeof(SYN_wobei_schranke_t));
        if (!sem_generik_schranken_prüfen(
                speicher, semantik, gebunden, wobei, geb_t, ist_k, gebunden_anz, heimat, knoten->spanne, false))
        {
            return false;
        }
    }

    // 5. Parameter aufteilen
    BIS_Feld(Syn_Deklaration) übrig = bis_feld_zgr(speicher, sizeof(Syn_Deklaration));
    BIS_Feld(Syn_Deklaration) eingeprägt = q->routine.eingeprägt; // eine Prägung kann selbst das Ziel sein
    if (bis_feld_anzahl(eingeprägt) == 0)
    {
        eingeprägt = bis_feld_zgr(speicher, sizeof(Syn_Deklaration));
    }
    for (g32 p = 0; p < p_anz; ++p)
    {
        SYN_knoten_t* parameter = bis_feld_zgr_element(q->routine.parameter, p);
        if (fest[p] == NULL)
        {
            bis_feld_zgr_hinzufügen(speicher, &übrig, parameter);
            continue;
        }
        parameter->deklaration->initialisierung = fest[p];
        fest[p]->herkunft_zone = semantik->zone;
        bis_feld_zgr_hinzufügen(speicher, &eingeprägt, parameter);
    }

    a->routine.parameter = übrig;
    a->routine.eingeprägt = eingeprägt;
    a->routine.rückgabe = q->routine.rückgabe;
    a->routine.rückgaben = q->routine.rückgaben;
    a->routine.rumpf = q->routine.rumpf;
    a->routine.prozessor = q->routine.prozessor;
    a->routine.anpassen = bis_feld_anzahl(offen) > 0 ? q->routine.anpassen : NULL;
    a->routine.generik_parameter = offen;
    a->routine.wobei_schranken = klon->deklaration->wobei_schranken;
    a->routine.heimat_zone = heimat;
    eigene->deklaration->generik_parameter = offen;
    eigene->deklaration->wobei_schranken = klon->deklaration->wobei_schranken;
    a->routine.prägung_zustand = SYN_PRÄGUNG_FERTIG;
    return true;
}

// Baut `Name || #prägen …` auf, sobald jemand die Routine braucht; mehrfach wirkungslos
static void
sem_prägung_deklaration_aufbauen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* dekl)
{
    SYN_knoten_t* routine = dekl->deklaration->routine.ausdruck;
    SEM_symbol_t* symbol = dekl->deklaration->symbol;
    if (!sem_prägung_offen(routine) || routine->ausdruck->routine.prägung_zustand == SYN_PRÄGUNG_FEHLER ||
        symbol == NULL)
    {
        return;
    }
    SEM_zone_t* vorher = semantik->zone;
    semantik->zone = semantik->global;
    w32 ok = sem_prägung_aufbauen(speicher, semantik, routine, dekl);
    semantik->zone = vorher;
    if (!ok)
    {
        routine->ausdruck->routine.prägung_zustand = SYN_PRÄGUNG_FEHLER;
        symbol->datentyp = semantik->typen.ungültig;
        symbol->status = SYM_BEHANDELT;
        dekl->datentyp = semantik->typen.ungültig;
        return;
    }
    symbol->datentyp->ist_generisch_vorlage = bis_feld_anzahl(dekl->deklaration->generik_parameter) > 0;
    symbol->zone->über = routine->ausdruck->routine.heimat_zone;
}

// Vor den Signaturen: danach ist eine geprägte Routine wie jede andere
static void
sem_prägungen_aufbauen(BIS_speicher_t* speicher, SEM_t* semantik)
{
    for (g32 i = 0; i < bis_feld_anzahl(semantik->asb->anweisungen); ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        SYN_knoten_t* dekl = anweisung->art == AST_KNOTEN_ANWEISUNG_DEKLARATION
            ? anweisung->anweisung->deklaration.deklaration
            : NULL;
        if (dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_ROUTINE)
        {
            sem_prägung_deklaration_aufbauen(speicher, semantik, dekl);
        }
    }
}

// Die festen Werte: im Bereich der Routine sichtbar wie Parameter, aber nicht in ihrer Signatur
static void
sem_eingeprägte_vorbereiten(BIS_speicher_t* speicher, SEM_t* semantik, SEM_zone_t* zone, SYN_knoten_t* routine)
{
    BIS_feld_t eingeprägt = routine->ausdruck->routine.eingeprägt;
    for (g32 i = 0; i < bis_feld_anzahl(eingeprägt); ++i)
    {
        SYN_knoten_t* p = bis_feld_zgr_element(eingeprägt, i);
        SYN_knoten_t* wert = p->deklaration->initialisierung;
        SYN_knoten_t* name_knoten = bis_feld_zgr_element(p->deklaration->namen, 0);
        BIS_text_t name = SynAusdr_Text(name_knoten).wert;
        SEM_datentyp_t* dt = sem_spezifizierung_analysieren(speicher, semantik, p->deklaration->spezifizierung);
        if (!Datentyp_Gültig(dt))
        {
            spf_diagnostik_melden_fehler_datentyp_ermitteln(speicher, semantik->diagnostik, p->spanne);
            dt = semantik->typen.ungültig;
        }
        else if (Symbol_Gültig(dt->symbol))
        {
            sem_datentyp_abschließen(speicher, semantik, dt->symbol, dt, false);
        }

        sem_ausdruck_analysieren(speicher, semantik, wert, dt);
        if (Datentyp_Gültig(dt) && Datentyp_Gültig(wert->datentyp))
        {
            w32 leerer_zeiger = dt->art == SPF_DATENTYP_ART_ZEIGER && wert->symbol != NULL &&
                wert->symbol == semantik->typen.symbol_nichts;
            if (leerer_zeiger || !sem_typ_kompatibel_mit_dyn(semantik, dt, wert->datentyp, false))
            {
                spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                    speicher, semantik->diagnostik, wert->spanne, dt, wert->datentyp);
            }
            else if (!sem_ist_erstellungszeit_wert(semantik, wert))
            {
                sem_prägung_melden(speicher, semantik, wert->spanne,
                    "Der Wert für »%.*s« muss beim Erstellen feststehen: Literale, Konstanten ('N || …', auch mit "
                    "'#!'), Rechnungen damit und Routinen.", name);
            }
        }

        SEM_symbol_t symbol = sem_symbol_datentyp(speicher, p->spanne, SYM_KONSTANTE, SYM_BEHANDELT, name, dt);
        symbol.ist_parameter = true;
        SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, zone, name, &symbol);
        p->datentyp = dt;
        p->symbol = reg;
        name_knoten->symbol = reg;
    }
}

// `#prägen …` als Ausdruck: ein Routinenwert wie ein Lambda
static void
sem_prägung_ausdruck_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    if (ausdruck->routine.lambda != NULL)
    {
        if (!ausdruck->routine.lambda_vorläufig)
        {
            knoten->datentyp = sem_routinenwert_typ(speicher, ausdruck->routine.lambda->datentyp);
            return;
        }
        ausdruck->routine.lambda->verworfen = true;
        ausdruck->routine.lambda = NULL;
    }

    if (semantik->prägung_tiefe >= SEM_MAX_PRÄGUNG_TIEFE)
    {
        spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, knoten->spanne,
            bis_text("Endlose Rekursion: Diese Prägung entsteht in ihrem eigenen Rumpf immer wieder neu. Mit einem "
                     "Namen auf der obersten Ebene gibt es sie nur einmal: Name || #prägen …."));
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }

    char adresse[32];
    snprintf(adresse, sizeof(adresse), "%p:geprägt", (void*)speicher->Anfordern(speicher, 8));
    BIS_text_t schlüssel = sem_text_kopieren(speicher, adresse, (g64)strlen(adresse));
    BIS_text_t name = sem_lambda_name(speicher, semantik, knoten->spanne, "Prägung", schlüssel);

    BIS_Feld(SYN_knoten_t) namen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    bis_feld_zgr_hinzufügen(speicher, &namen, syn_ausdruck_bezeichner(speicher, knoten->spanne, name));
    SYN_knoten_t* dekl = syn_deklaration_routine(
        speicher, knoten->spanne, namen, syn_spezifizierung_ungültig(speicher, knoten->spanne), knoten);

    ausdruck->routine.prägung_zustand = SYN_PRÄGUNG_OFFEN;
    if (!sem_prägung_aufbauen(speicher, semantik, knoten, dekl))
    {
        ausdruck->routine.prägung_zustand = SYN_PRÄGUNG_FEHLER;
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    const char* grund = bis_feld_anzahl(dekl->deklaration->generik_parameter) > 0
        ? "Diese Prägung bleibt eine generische Routine: Als Wert muss sie auch die übrigen '?'-Parameter festlegen."
        : sem_routine_kein_wert_grund(dekl);
    if (grund != NULL)
    {
        spf_diagnostik_melden_fehler_routinenwert(
            speicher, semantik->diagnostik, knoten->spanne, bis_text((char*)grund));
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }

    BIS_Feld(SEM_datentyp_t*) parameter = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
    SEM_datentyp_t* datentyp = sem_datentyp_routine(speicher, parameter, NULL, dekl);
    datentyp->status = SPF_DATENTYP_STATUS_UNBEHANDELT;
    datentyp->ist_abgeschlossen = false;

    SEM_symbol_t* symbol = speicher->Anfordern(speicher, sizeof(SEM_symbol_t));
    *symbol = sem_symbol_datentyp(speicher, knoten->spanne, SYM_ROUTINE, SYM_IN_BEHANDLUNG, name, datentyp);
    symbol->zone = spf_sem_zone(speicher, name, ausdruck->routine.heimat_zone);
    symbol->knoten = dekl;
    datentyp->symbol = symbol;
    dekl->symbol = symbol;
    dekl->datentyp = datentyp;
    dekl->deklaration->symbol = symbol;
    ((SYN_knoten_t*)bis_feld_zgr_element(dekl->deklaration->namen, 0))->symbol = symbol;

    SEM_monomorph_routine_t* eintrag = bis_sf_anfügen(speicher, &semantik->monomorph_routinen);
    *eintrag = (SEM_monomorph_routine_t)
    {
        .schlüssel = name,
        .cache_schlüssel = schlüssel,
        .deklaration = dekl,
        .symbol = symbol,
        .datentyp = datentyp,
        .verworfen = semantik->in_definitionsprüfung > 0, // übersetzt wird erst die Ausprägung
    };
    bis_tabelle_setzen(speicher, semantik->monomorph_routinen_cache, schlüssel, eintrag);
    ausdruck->routine.lambda = eintrag;
    ausdruck->routine.lambda_vorläufig = semantik->argumente_vorab > 0;

    w32 vorher_unentschieden = semantik->unentschieden;
    semantik->unentschieden = false;
    semantik->prägung_tiefe += 1;
    sem_routine_analysieren(speicher, semantik, symbol, dekl);
    semantik->prägung_tiefe -= 1;
    eintrag->verworfen = eintrag->verworfen || semantik->unentschieden;
    semantik->unentschieden = semantik->unentschieden || vorher_unentschieden;
    symbol->status = SYM_BEHANDELT;

    knoten->datentyp = sem_routinenwert_typ(speicher, datentyp);
}
