// Methodenaufrufe über eine Schranke (sss-mi72, k/polymorphism.md 2.4)
//
// `s/M()` mit `s | *?F | V1` meint die Methode von V1, auch wenn der eingesetzte Typ ein eigenes `M` hat oder eines
// aus einem anderen Vertrag. Der ausgeprägte Rumpf sieht aber nur noch den eingesetzten Typ. Deshalb merkt sich die
// Definitionsprüfung am Aufruf der Vorlage, welcher Typparameter der Empfänger war, und die Zone der Ausprägung,
// welche Verträge für ihn verlangt sind (`SEM_zone_t/schranken`).
//
// Wird nach `semantik_methode.c` eingebunden.

// Die Methode `name` eines Vertrags oder seiner Oberverträge; `*von` ist der Vertrag, der sie deklariert
static SEM_datentyp_vertrag_methode_t*
sem_vertrag_methode_mit_ober_suchen(SEM_datentyp_t* vertrag, BIS_text_t name, SEM_datentyp_t** von, g32 tiefe)
{
    if (vertrag == NULL || vertrag->art != SPF_DATENTYP_ART_VERTRAG || tiefe > 32)
    {
        return NULL;
    }
    for (g32 i = 0; i < bis_feld_anzahl(vertrag->vertrag.methoden); ++i)
    {
        SEM_datentyp_vertrag_methode_t* vm = bis_feld_zgr_element(vertrag->vertrag.methoden, i);
        if (bis_text_ist_gleich(vm->name, name))
        {
            *von = vertrag;
            return vm;
        }
    }
    for (g32 i = 0; i < bis_feld_anzahl(vertrag->vertrag.super_verträge); ++i)
    {
        SEM_datentyp_t* ober = *(SEM_datentyp_t**)bis_feld_zgr_element(vertrag->vertrag.super_verträge, i);
        SEM_datentyp_vertrag_methode_t* vm = sem_vertrag_methode_mit_ober_suchen(ober, name, von, tiefe + 1);
        if (vm != NULL)
        {
            return vm;
        }
    }
    return NULL;
}

// Die Methode aus den Schranken eines offenen Typparameters. Verlangen zwei Schranken verschiedene Methoden dieses
// Namens, ist der Aufruf mehrdeutig
static SEM_datentyp_vertrag_methode_t*
sem_schranken_methode_suchen(
    BIS_Feld(SEM_datentyp_t*) schranken, BIS_text_t name, SEM_datentyp_t** von, w32* mehrdeutig)
{
    SEM_datentyp_vertrag_methode_t* erg = NULL;
    for (g32 i = 0; i < bis_feld_anzahl(schranken); ++i)
    {
        SEM_datentyp_t* v = NULL;
        SEM_datentyp_vertrag_methode_t* vm = sem_vertrag_methode_mit_ober_suchen(
            *(SEM_datentyp_t**)bis_feld_zgr_element(schranken, i), name, &v, 0);
        if (vm == NULL)
        {
            continue;
        }
        if (erg != NULL && v != *von)
        {
            *mehrdeutig = true;
            return NULL;
        }
        erg = vm;
        *von = v;
    }
    return erg;
}

// Der Vertrag mit der Methode `methode`, den eine Schranke in `zone` oder darüber für `typ` verlangt; mit `param` nur
// für den Typparameter dieses Namens. NULL, wenn es keinen gibt oder mehrere verschiedene
static SEM_datentyp_t*
sem_schranke_in_zone_suchen(SEM_zone_t* zone, const BIS_text_t* param, SEM_datentyp_t* typ, BIS_text_t methode)
{
    SEM_datentyp_t* erg = NULL;
    for (SEM_zone_t* z = zone; z != NULL; z = z->über)
    {
        w32 benannt = false;
        for (g32 i = 0; i < bis_feld_anzahl(z->schranken); ++i)
        {
            const SEM_schranke_t* s = bis_feld_zgr_element(z->schranken, i);
            if (param != NULL && !bis_text_ist_gleich(s->name, *param))
            {
                continue;
            }
            benannt = param != NULL;
            SEM_datentyp_t* v = NULL;
            if (!sem_datentyp_ist_gleich_nominal(s->typ, typ) ||
                sem_vertrag_methode_mit_ober_suchen(s->vertrag, methode, &v, 0) == NULL)
            {
                continue;
            }
            if (erg != NULL && erg != v)
            {
                return NULL;
            }
            erg = v;
        }
        if (benannt)
        {
            break; // ein gleichnamiger Parameter weiter außen ist ein anderer
        }
    }
    return erg;
}

// Führt die Definitionsprüfung der gerade ausgeprägten Vorlage nur aus, um ihre Aufrufe zu beschriften: Wer sie ruft,
// kann vor ihr stehen. Meldungen kommen von der gewöhnlichen Prüfung
static void
sem_vorlage_aufrufe_klären(BIS_speicher_t* speicher, SEM_t* semantik)
{
    SEM_symbol_t* vorlage = semantik->aktuelle_vorlage;
    if (vorlage == NULL || vorlage->knoten == NULL || vorlage->knoten->deklaration->aufrufe_geklärt)
    {
        return;
    }
    vorlage->knoten->deklaration->aufrufe_geklärt = true;

    SEM_zone_t* vorher_zone = semantik->zone;
    SEM_zone_t* vorher_global = semantik->global;
    SEM_datentyp_t* vorher_ego = semantik->aktuelles_ego_typ;
    SEM_impl_eintrag_t* vorher_impl = semantik->aktuelles_impl;
    g32 vorher_tiefe = semantik->rekursion_tiefe;
    BIS_feld_t vorher_meldungen = semantik->diagnostik->meldungen;

    if (vorlage->zone != NULL && vorlage->zone->über != NULL)
    {
        semantik->global = vorlage->zone->über;
    }
    semantik->zone = semantik->global;
    if (vorlage->methoden_impl != NULL)
    {
        semantik->aktuelles_ego_typ = vorlage->methoden_impl->ziel_typ;
        semantik->aktuelles_impl = vorlage->methoden_impl;
    }
    semantik->rekursion_tiefe = 0;
    semantik->tiefe_darunter += vorher_tiefe;
    semantik->diagnostik->meldungen = bis_feld_zgr(speicher, sizeof(SPF_meldung_t));

    sem_generik_routine_definition_prüfen(speicher, semantik, vorlage, vorlage->knoten);

    semantik->diagnostik->meldungen = vorher_meldungen;
    semantik->tiefe_darunter -= vorher_tiefe;
    semantik->rekursion_tiefe = vorher_tiefe;
    semantik->aktuelles_impl = vorher_impl;
    semantik->aktuelles_ego_typ = vorher_ego;
    semantik->global = vorher_global;
    semantik->zone = vorher_zone;
}

// Die nächste beschriftete Vorlage des Aufrufs, NULL ohne
static const SYN_knoten_t*
sem_aufruf_beschriftung(const SYN_knoten_t* aufruf)
{
    const SYN_knoten_t* erg = aufruf->ausdruck->aufruf.vorlage;
    while (erg != NULL && !erg->ausdruck->aufruf.empfänger_geklärt)
    {
        erg = erg->ausdruck->aufruf.vorlage;
    }
    return erg;
}

// Der Vertrag, dessen Methode `name` der Aufruf in einem ausgeprägten Rumpf meint; NULL: keine Schranke betrifft ihn.
// Ist `*sicher` unwahr, sagt nur der Typ des Empfängers, dass eine gemeint sein kann: Das zählt erst, wenn die
// gewöhnliche Suche mehrdeutig ist
static SEM_datentyp_t*
sem_aufruf_schranke(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* aufruf, SEM_datentyp_t* empfänger, BIS_text_t name,
    w32* sicher)
{
    *sicher = false;
    if (empfänger == NULL)
    {
        return NULL;
    }
    if (semantik->beschriftet_aufrufe)
    {
        for (SYN_knoten_t* v = aufruf->ausdruck->aufruf.vorlage; v != NULL; v = v->ausdruck->aufruf.vorlage)
        {
            v->ausdruck->aufruf.empfänger_geklärt = true;
            v->ausdruck->aufruf.empfänger_param = empfänger->art == SPF_DATENTYP_ART_GENERIK_PARAM
                ? empfänger->generik_param.name : bis_text("");
        }
    }
    if (aufruf->ausdruck->aufruf.vorlage == NULL)
    {
        return NULL;
    }

    // Meist verlangt keine Schranke die Methode: dann ist nichts zu klären
    w32 betroffen = false;
    for (SEM_zone_t* z = semantik->zone; z != NULL && !betroffen; z = z->über)
    {
        for (g32 i = 0; i < bis_feld_anzahl(z->schranken) && !betroffen; ++i)
        {
            const SEM_schranke_t* s = bis_feld_zgr_element(z->schranken, i);
            SEM_datentyp_t* v = NULL;
            betroffen = sem_datentyp_ist_gleich_nominal(s->typ, empfänger) &&
                sem_vertrag_methode_mit_ober_suchen(s->vertrag, name, &v, 0) != NULL;
        }
    }
    if (!betroffen)
    {
        return NULL;
    }

    const SYN_knoten_t* beschriftung = sem_aufruf_beschriftung(aufruf);
    if (beschriftung == NULL)
    {
        sem_vorlage_aufrufe_klären(speicher, semantik);
        beschriftung = sem_aufruf_beschriftung(aufruf);
    }
    if (beschriftung != NULL && beschriftung->ausdruck->aufruf.empfänger_param.größe > 0)
    {
        *sicher = true;
        return sem_schranke_in_zone_suchen(
            semantik->zone, &beschriftung->ausdruck->aufruf.empfänger_param, empfänger, name);
    }
    // Eine Vorgabe kennt von `Ego` nur ihren Vertrag
    BIS_text_t ego = bis_text(SCHLÜSSELWORT_EGO_TYP);
    SEM_datentyp_t* erg = sem_schranke_in_zone_suchen(semantik->zone, &ego, empfänger, name);
    if (erg != NULL)
    {
        *sicher = true;
        return erg;
    }
    return beschriftung == NULL ? sem_schranke_in_zone_suchen(semantik->zone, NULL, empfänger, name) : NULL;
}

// `sem_methode_für_typ_suchen` für einen Aufruf ohne genannten Vertrag: Eine Schranke geht vor
static SEM_impl_methode_t*
sem_methode_für_aufruf_suchen(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* aufruf, SEM_datentyp_t* typ, BIS_text_t name,
    SEM_impl_eintrag_t** impl, w32* mehrdeutig)
{
    w32 sicher = false;
    SEM_datentyp_t* vertrag = sem_aufruf_schranke(speicher, semantik, aufruf, typ, name, &sicher);
    if (vertrag != NULL && sicher)
    {
        SEM_impl_methode_t* erg = sem_methode_für_typ_suchen(speicher, semantik, typ, name, vertrag, impl, NULL);
        if (erg != NULL)
        {
            return erg;
        }
    }
    SEM_impl_methode_t* erg = sem_methode_für_typ_suchen(speicher, semantik, typ, name, NULL, impl, mehrdeutig);
    if (erg == NULL && *mehrdeutig && vertrag != NULL)
    {
        erg = sem_methode_für_typ_suchen(speicher, semantik, typ, name, vertrag, impl, NULL);
        *mehrdeutig = erg == NULL;
    }
    return erg;
}

// Die Signatur der Vertragsmethode `vm`; `zone` kennt `Ego` und die Namen des Vertrags
static SEM_datentyp_t*
sem_vertrag_methode_signatur(
    BIS_speicher_t* speicher, SEM_t* semantik, const SEM_datentyp_vertrag_methode_t* vm, SEM_zone_t* zone)
{
    SYN_knoten_t* klon = syn_knoten_klonen(speicher, vm->deklaration);
    BIS_Feld(SEM_datentyp_t*) parameter = bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*));
    SEM_datentyp_t* erg = sem_datentyp_routine(speicher, parameter, NULL, klon);
    erg->status = SPF_DATENTYP_STATUS_UNBEHANDELT;
    SEM_symbol_t symbol = sem_symbol_datentyp(speicher, klon->spanne, SYM_ROUTINE, SYM_UNBEHANDELT, vm->name, erg);
    symbol.zone = spf_sem_zone(speicher, vm->name, zone);
    SEM_zone_t* vorher_global = semantik->global;
    semantik->global = zone;
    sem_routine_signatur_vorbereiten(speicher, semantik, &symbol, klon);
    semantik->global = vorher_global;
    return erg;
}

// Ein Aufruf, dessen Methode nur aus einem Vertrag bekannt ist, weil `ego_typ` ein offener Typparameter ist.
// `vertrag` deklariert sie. `versatz` zählt die Parameter ohne Argument: 1 hinter `x/M(…)`, 0 hinter `Vertrag/M(x; …)`
static void
sem_vertrag_aufruf_analysieren(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* ego_typ,
    SEM_datentyp_t* vertrag, SEM_datentyp_vertrag_methode_t* vm, g32 versatz)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    SYN_knoten_t* basis = ausdruck->aufruf.basis;
    SEM_zone_t* gz = spf_sem_zone(speicher, bis_text("gp_call"), sem_vertrag_heimat(semantik, vertrag));
    SEM_symbol_t es = sem_symbol_datentyp(
        speicher, knoten->spanne, SYM_DATENTYP, SYM_BEHANDELT, bis_text(SCHLÜSSELWORT_EGO_TYP), ego_typ);
    sem_registrieren_symbol(speicher, semantik, gz, es.name, &es);
    if (sem_ist_generische_routine(vm->deklaration))
    {
        gz = sem_vertrag_methode_binden(speicher, semantik, knoten, vm, gz, versatz);
        if (gz == NULL)
        {
            knoten->datentyp = semantik->typen.ungültig;
            return;
        }
    }
    SEM_datentyp_t* mdt = sem_vertrag_methode_signatur(speicher, semantik, vm, gz);

    sem_argumente_vorbereiten(speicher, vm->deklaration, &ausdruck->aufruf.argumente, knoten->spanne, versatz);
    if (!sem_argumentzahl_prüfen(speicher, semantik, knoten, vm->deklaration,
            bis_feld_anzahl(mdt->routine.parameter), versatz))
    {
        knoten->datentyp = semantik->typen.ungültig;
        return;
    }
    for (g32 i = 0; i < bis_feld_anzahl(ausdruck->aufruf.argumente); ++i)
    {
        SYN_knoten_t* arg = bis_feld_zgr_element(ausdruck->aufruf.argumente, i);
        SEM_datentyp_t* pdt = (i + versatz < bis_feld_anzahl(mdt->routine.parameter))
            ? *(SEM_datentyp_t**)bis_feld_zgr_element(mdt->routine.parameter, i + versatz)
            : NULL;
        sem_ausdruck_analysieren(speicher, semantik, arg, pdt);
        if (Datentyp_Gültig(pdt) && Datentyp_Gültig(arg->datentyp) &&
            !sem_typ_kompatibel_mit_dyn(semantik, pdt, arg->datentyp, false))
        {
            spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                speicher, semantik->diagnostik, arg->spanne, pdt, arg->datentyp);
        }
    }
    sem_verweis_auf(semantik, vm->name, basis->ausdruck->eigenschaft.eigenschaft->spanne, vm->deklaration->spanne,
        SPF_NAME_METHODE, mdt);
    basis->datentyp = mdt;
    knoten->datentyp = mdt->routine.rückgabe != NULL ? mdt->routine.rückgabe : semantik->typen.einheit;
}
