// Methoden mit eigenen `?`-Parametern (sss-eja, k/polymorphism.md 2.7)
//
// Eine solche Methode ist eine Vorlage wie eine generische freie Routine: Sie bekommt keine Signatur und wird nie
// übersetzt. Ihr Symbol sieht über seine Zone das `impl` samt `Ego`; jeder Aufruf bindet die Parameter aus den
// Argumenten und prägt sie mit `sem_generik_routine_instanziieren` aus.
//
// Wird nach `semantik_closure.c` eingebunden (die Bindung baut auch Closures).

typedef struct
{
    SEM_datentyp_t** typen;
    g64* konst;
    w32* ist_konst;
    g32 anzahl;
} SEM_generik_bindung_t;

static w32
sem_ist_generische_routine(const SYN_knoten_t* dekl)
{
    return dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_ROUTINE &&
        bis_feld_anzahl(dekl->deklaration->generik_parameter) > 0;
}

// Bestimmt die Generik-Parameter von `vorlage` aus den Argumenten des Aufrufs `knoten`; nur die Argumente an den
// `?`-Stellen zählen. `versatz` ist die Zahl der Parameter ohne Argument (1: `ego` hinter `x/M(…)`). Meldet Fehler.
static w32
sem_generik_aufruf_binden(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_symbol_t* vorlage, g32 versatz,
    SEM_generik_bindung_t* erg)
{
    SYN_ausdruck_t* ausdruck = knoten->ausdruck;
    SYN_knoten_t* gdekl = vorlage->knoten;
    SYN_knoten_t* grausdr = gdekl->deklaration->routine.ausdruck;
    BIS_feld_t gparams = gdekl->deklaration->generik_parameter;
    g32 gp_anz = bis_feld_anzahl(gparams);
    BIS_feld_t rparams = grausdr->ausdruck->routine.parameter;
    g32 davor = grausdr->ausdruck->routine.ist_methode && versatz == 0 ? 1 : 0;
    sem_generik_arten_klären(semantik, vorlage, gparams);
    if (!sem_erstellungszeit_argumente_trennen(speicher, semantik, gparams, ausdruck, davor, knoten->spanne))
    {
        return false;
    }
    sem_argumente_vorbereiten(speicher, gdekl, &ausdruck->aufruf.argumente, knoten->spanne, versatz);
    g32 arg_anz = bis_feld_anzahl(ausdruck->aufruf.argumente);
    if (arg_anz != bis_feld_anzahl(rparams) - versatz)
    {
        spf_diagnostik_melden_fehler_ungültiger_ausdruck(speicher, semantik->diagnostik, knoten->spanne, knoten);
        return false;
    }

    SEM_datentyp_t** geb_t = speicher->Anfordern(speicher, (g64)gp_anz * (g64)sizeof(SEM_datentyp_t*));
    g64* geb_k = speicher->Anfordern(speicher, (g64)gp_anz * (g64)sizeof(g64));
    w32* geb_mask = speicher->Anfordern(speicher, (g64)gp_anz * (g64)sizeof(w32));
    w32* ist_k = speicher->Anfordern(speicher, (g64)gp_anz * (g64)sizeof(w32));
    memset(geb_t, 0, (size_t)gp_anz * sizeof(SEM_datentyp_t*));
    memset(geb_k, 0, (size_t)gp_anz * sizeof(g64));
    memset(geb_mask, 0, (size_t)gp_anz * sizeof(w32));
    g32 erstellungszeit = 0;
    w32 argument_fehler = false;
    w32 hat_closures = false;
    for (g32 gi = 0; gi < gp_anz; ++gi)
    {
        SYN_generik_param_t* gp = bis_feld_zgr_element(gparams, gi);
        ist_k[gi] = gp->ist_konst;
        if (gp->argument_position < 0)
        {
            continue;
        }
        SYN_knoten_t* arg = bis_feld_zgr_element(ausdruck->aufruf.erstellungszeit_argumente, erstellungszeit++);
        if (gp->ist_konst)
        {
            geb_mask[gi] = sem_generik_wert_argument(speicher, semantik, gp, arg, &geb_k[gi]);
        }
        else
        {
            geb_t[gi] = sem_generik_typ_argument(speicher, semantik, arg);
            geb_mask[gi] = Datentyp_Gültig(geb_t[gi]);
        }
        argument_fehler = argument_fehler || !geb_mask[gi];
    }
    if (argument_fehler)
    {
        return false;
    }

    for (g32 ai = 0; ai < arg_anz; ++ai)
    {
        SYN_knoten_t* arg = bis_feld_zgr_element(ausdruck->aufruf.argumente, ai);
        SYN_knoten_t* pdekl = bis_feld_zgr_element(rparams, ai + versatz);
        if (arg->art == AST_KNOTEN_AUSDRUCK_VARIADISCH && arg->ausdruck->variadisch.ist_gepackt &&
            syn_parameter_ist_variadisch(pdekl))
        {
            SYN_knoten_t* pspez = pdekl->deklaration->spezifizierung;
            SYN_knoten_t* espez = arg->ausdruck->variadisch.ist_spreizung
                ? pspez : pspez->spezifizierung->feld.basis;
            for (g32 ei = 0; sem_generik_hat_markierung(pspez) &&
                 ei < bis_feld_anzahl(arg->ausdruck->variadisch.elemente); ++ei)
            {
                SYN_knoten_t* element = bis_feld_zgr_element(arg->ausdruck->variadisch.elemente, ei);
                sem_ausdruck_analysieren(speicher, semantik, element, NULL);
                sem_generik_unifizieren(espez, sem_typ_konkretisieren(semantik, element->datentyp),
                    gparams, geb_t, geb_k, geb_mask);
            }
            continue;
        }
        // Nur Argumente an `?`-Stellen bestimmen etwas; die übrigen prüft später ihr Parametertyp
        if (!sem_generik_hat_markierung(pdekl->deklaration->spezifizierung))
        {
            continue;
        }
        w32 als_zeiger = false;
        if (sem_closure_schranken_stelle(arg, pdekl->deklaration->spezifizierung, gparams,
                &als_zeiger) >= 0)
        {
            hat_closures = true;
            continue;
        }
        sem_ausdruck_analysieren(speicher, semantik, arg, NULL);
        SEM_datentyp_t* konk = sem_typ_konkretisieren(semantik, arg->datentyp);
        sem_generik_unifizieren(pdekl->deklaration->spezifizierung, konk, gparams, geb_t, geb_k, geb_mask);
    }
    // Closures zuletzt: ihr Vertrag kann von den Typen der übrigen Argumente abhängen
    for (g32 ai = 0; hat_closures && ai < arg_anz; ++ai)
    {
        SYN_knoten_t* arg = bis_feld_zgr_element(ausdruck->aufruf.argumente, ai);
        SYN_knoten_t* pdekl = bis_feld_zgr_element(rparams, ai + versatz);
        w32 als_zeiger = false;
        g32 stelle = sem_closure_schranken_stelle(arg, pdekl->deklaration->spezifizierung, gparams,
            &als_zeiger);
        if (stelle < 0)
        {
            continue;
        }
        sem_closure_für_schranke(
            speicher, semantik, arg, vorlage, stelle, als_zeiger, geb_t, geb_k, geb_mask, ist_k);
        if (!Datentyp_Gültig(arg->datentyp))
        {
            return false; // gemeldet
        }
        sem_generik_unifizieren(
            pdekl->deklaration->spezifizierung, arg->datentyp, gparams, geb_t, geb_k, geb_mask);
    }

    w32 alle_gebunden = true;
    for (g32 gi = 0; gi < gp_anz; ++gi)
    {
        if (!geb_mask[gi])
        {
            SYN_generik_param_t* gp = bis_feld_zgr_element(gparams, gi);
            char buf[256];
            int n = snprintf(buf, sizeof(buf),
                "'%.*s' lässt sich nicht bestimmen: das Argument an der '?%.*s'-Stelle fehlt oder passt "
                "nicht (ohne variable Argumente hilft eine leere Folge: '..leer').",
                (int)gp->name.größe, gp->name.daten, (int)gp->name.größe, gp->name.daten);
            spf_diagnostik_melden_fehler_generik(
                speicher, semantik->diagnostik, knoten->spanne,
                sem_text_kopieren(speicher, buf, n > 0 ? (g64)n : 0));
            alle_gebunden = false;
        }
        else if (ist_k[gi])
        {
            geb_t[gi] = semantik->typen.n64;
        }
    }
    if (!alle_gebunden)
    {
        return false;
    }

    *erg = (SEM_generik_bindung_t){ .typen = geb_t, .konst = geb_k, .ist_konst = ist_k, .anzahl = gp_anz };
    return true;
}

// Prägt `methode` für den Aufruf `knoten` aus. Ohne eigene Parameter bleibt sie selbst das Ergebnis; NULL nach
// einer Meldung (auch, wenn `methode` schon NULL ist)
static SEM_impl_methode_t*
sem_methode_ausprägen(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_impl_methode_t* methode, g32 versatz)
{
    if (methode == NULL || !methode->symbol->datentyp->ist_generisch_vorlage)
    {
        return methode;
    }
    SEM_generik_bindung_t bindung;
    if (!sem_generik_aufruf_binden(speicher, semantik, knoten, methode->symbol, versatz, &bindung))
    {
        return NULL;
    }
    SEM_monomorph_routine_t* mono = sem_generik_routine_instanziieren(
        speicher, semantik, methode->symbol, bindung.typen, bindung.konst, bindung.ist_konst, bindung.anzahl,
        knoten->spanne);
    if (mono == NULL)
    {
        return NULL;
    }
    SEM_impl_methode_t* erg = speicher->Anfordern(speicher, sizeof(SEM_impl_methode_t));
    *erg = *methode;
    erg->symbol = mono->symbol;
    erg->ir_name = mono->schlüssel;
    erg->deklaration = mono->deklaration;
    return erg;
}

// Aufruf auf einem Typparameter: nur die Signatur im Vertrag ist bekannt. Liefert eine Zone über `ego_zone` mit den
// gebundenen Parametern, NULL nach einer Meldung
static SEM_zone_t*
sem_vertrag_methode_binden(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, const SEM_datentyp_vertrag_methode_t* vm,
    SEM_zone_t* ego_zone, g32 versatz)
{
    SEM_symbol_t vorlage = sem_symbol_datentyp(
        speicher, vm->deklaration->spanne, SYM_ROUTINE, SYM_BEHANDELT, vm->name, NULL);
    vorlage.knoten = vm->deklaration;
    vorlage.zone = spf_sem_zone(speicher, vm->name, ego_zone);
    SEM_generik_bindung_t b;
    if (!sem_generik_aufruf_binden(speicher, semantik, knoten, &vorlage, versatz, &b))
    {
        return NULL;
    }
    SYN_deklaration_t* dekl = vm->deklaration->deklaration;
    SEM_zone_t* vorher_global = semantik->global;
    semantik->global = ego_zone;
    SEM_zone_t* erg = sem_generik_bindungs_zone_erstellen(
        speicher, semantik, dekl->generik_parameter, b.typen, b.konst, b.ist_konst, b.anzahl);
    semantik->global = vorher_global;
    w32 passt = sem_generik_schranken_prüfen(
        speicher, semantik, dekl->generik_parameter, dekl->wobei_schranken, b.typen, b.ist_konst, b.anzahl, erg,
        knoten->spanne, false);
    return passt ? erg : NULL;
}

// Macht aus einer Methode mit eigenen Parametern eine Vorlage; `heimat` ist die Zone, deren Namen sie sieht.
// false: sie hat keine und braucht eine Signatur
static w32
sem_methode_als_vorlage(SEM_impl_eintrag_t* impl, SEM_symbol_t* symbol, SEM_zone_t* heimat)
{
    if (!sem_ist_generische_routine(symbol->knoten))
    {
        return false;
    }
    symbol->datentyp->ist_generisch_vorlage = true;
    symbol->methoden_impl = impl;
    sem_standardwerte_herkunft_merken(symbol->knoten, heimat);
    return true;
}

// Prüft den Rumpf mit offenen Parametern. Hat schon der Zieltyp offene, entfällt das: `Liste[T]/Paare(b | ?U)`
// mit `Liste[Paar[T; U]]` als Ergebnis verlangte sonst endlos sich selbst. Ein fester Zieltyp prüft denselben Rumpf
static void
sem_methode_definition_prüfen(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_impl_eintrag_t* impl, const SEM_impl_methode_t* methode)
{
    if (sem_enthält_generik_param(impl->ziel_typ, 0))
    {
        return;
    }
    SEM_zone_t* vorher_zone = semantik->zone;
    SEM_zone_t* vorher_global = semantik->global;
    semantik->zone = methode->symbol->zone->über;
    semantik->global = semantik->zone;
    sem_generik_routine_definition_prüfen(speicher, semantik, methode->symbol, methode->deklaration);
    semantik->zone = vorher_zone;
    semantik->global = vorher_global;
}

// Signatur aus `dekl` mit den Typen `typen` für ihre Parameter; `zone` erhält die Zone mit den Namen
static SEM_datentyp_t*
sem_methode_signatur_mit(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* dekl, BIS_text_t name, SEM_datentyp_t** typen,
    g64* konst, w32* ist_konst, SEM_zone_t* heimat, SEM_zone_t** zone)
{
    BIS_feld_t gparams = dekl->deklaration->generik_parameter;
    SEM_zone_t* vorher_global = semantik->global;
    semantik->global = heimat;
    *zone = sem_generik_bindungs_zone_erstellen(
        speicher, semantik, gparams, typen, konst, ist_konst, bis_feld_anzahl(gparams));
    SYN_knoten_t* klon = syn_knoten_klonen(speicher, dekl);
    SEM_datentyp_t* erg = sem_datentyp_routine(speicher, bis_feld_zgr(speicher, sizeof(SEM_datentyp_t*)), NULL, klon);
    erg->status = SPF_DATENTYP_STATUS_UNBEHANDELT;
    SEM_symbol_t symbol = sem_symbol_datentyp(speicher, klon->spanne, SYM_ROUTINE, SYM_UNBEHANDELT, name, erg);
    symbol.zone = spf_sem_zone(speicher, name, *zone);
    semantik->global = *zone;
    sem_routine_signatur_vorbereiten(speicher, semantik, &symbol, klon);
    semantik->global = vorher_global;
    return erg;
}

// Verlangt eine Methode vom Parameter `typ` nur, was dessen Schranken aus dem Vertrag (`erlaubt`) zusichern?
static w32
sem_methode_schranken_passen(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* typ, BIS_Feld(SYN_knoten_t*) verlangt,
    SEM_zone_t* impl_zone, BIS_Feld(SYN_knoten_t*) erlaubt, SEM_zone_t* vertrag_zone)
{
    SEM_zone_t* vorher_zone = semantik->zone;
    w32 erg = true;
    for (g32 i = 0; i < bis_feld_anzahl(verlangt) && erg; ++i)
    {
        SYN_knoten_t* schranke = bis_feld_zgr_element(verlangt, i);
        semantik->zone = impl_zone;
        SEM_datentyp_t* vorlage = sem_generik_schranke_vorlage(semantik, schranke);
        if (vorlage == NULL)
        {
            SEM_datentyp_t* vertrag = sem_spezifizierung_analysieren(speicher, semantik, schranke);
            erg = !Datentyp_Gültig(vertrag) || vertrag->art != SPF_DATENTYP_ART_VERTRAG ||
                sem_typ_implementiert_vertrag(semantik, typ, vertrag);
            continue;
        }
        semantik->zone = vertrag_zone;
        erg = false;
        for (g32 k = 0; k < bis_feld_anzahl(erlaubt) && !erg; ++k)
        {
            erg = sem_generik_schranke_vorlage(semantik, bis_feld_zgr_element(erlaubt, k)) == vorlage;
        }
    }
    semantik->zone = vorher_zone;
    return erg;
}

// Vergleicht eine Methode mit der des Vertrags, wenn eine davon eigene Parameter hat. Beide Signaturen entstehen mit
// denselben offenen Typen; die Namen dürfen sich unterscheiden, die Schranken im `impl` nicht enger sein
static void
sem_methode_generisch_vergleichen(
    BIS_speicher_t* speicher, SEM_t* semantik, const SEM_datentyp_vertrag_methode_t* vm,
    const SEM_impl_methode_t* methode, SEM_zone_t* vertrag_zone, SEM_zone_t* impl_zone)
{
    SYN_deklaration_t* v_dekl = vm->deklaration->deklaration;
    SYN_deklaration_t* i_dekl = methode->deklaration->deklaration;
    BIS_feld_t v_params = v_dekl->generik_parameter;
    BIS_feld_t i_params = i_dekl->generik_parameter;
    g32 anzahl = bis_feld_anzahl(v_params);

    SEM_symbol_t vorlage = sem_symbol_datentyp(
        speicher, vm->deklaration->spanne, SYM_ROUTINE, SYM_BEHANDELT, vm->name, NULL);
    vorlage.zone = spf_sem_zone(speicher, vm->name, vertrag_zone);
    sem_generik_arten_klären(semantik, &vorlage, v_params);
    sem_generik_arten_klären(semantik, methode->symbol, i_params);

    w32 passt = anzahl == bis_feld_anzahl(i_params);
    for (g32 i = 0; i < anzahl && passt; ++i)
    {
        SYN_generik_param_t* v = bis_feld_zgr_element(v_params, i);
        SYN_generik_param_t* m = bis_feld_zgr_element(i_params, i);
        passt = v->ist_konst == m->ist_konst && v->argument_position == m->argument_position;
    }

    w32 schranken_passen = true;
    if (passt)
    {
        SEM_datentyp_t** typen = speicher->Anfordern(speicher, (g64)anzahl * (g64)sizeof(SEM_datentyp_t*));
        g64* konst = speicher->Anfordern(speicher, (g64)anzahl * (g64)sizeof(g64));
        w32* ist_konst = speicher->Anfordern(speicher, (g64)anzahl * (g64)sizeof(w32));
        SEM_zone_t* vorher_zone = semantik->zone;
        w32 vorher_unentschieden = semantik->unentschieden;
        g32 meldungen_vorher = bis_feld_anzahl(semantik->diagnostik->meldungen);
        semantik->unentschieden = false;
        semantik->in_definitionsprüfung += 1;
        semantik->zone = vertrag_zone;
        for (g32 i = 0; i < anzahl; ++i)
        {
            SYN_generik_param_t* gp = bis_feld_zgr_element(v_params, i);
            ist_konst[i] = gp->ist_konst;
            konst[i] = i + 1; // verschieden, damit `[N]T` und `[M]T` sich unterscheiden
            typen[i] = semantik->typen.n64;
            if (!gp->ist_konst)
            {
                typen[i] = sem_datentyp_generik_param(speicher, gp->name, i);
                typen[i]->generik_param.identität = sem_generik_param_identität(speicher, semantik, gp);
            }
        }
        SEM_zone_t* v_zone = NULL;
        SEM_zone_t* i_zone = NULL;
        SEM_datentyp_t* erwartet = sem_methode_signatur_mit(
            speicher, semantik, vm->deklaration, vm->name, typen, konst, ist_konst, vertrag_zone, &v_zone);
        semantik->zone = impl_zone;
        SEM_datentyp_t* vorhanden = sem_methode_signatur_mit(
            speicher, semantik, methode->deklaration, methode->name, typen, konst, ist_konst, impl_zone, &i_zone);

        BIS_feld_t v_syn = v_dekl->routine.ausdruck->ausdruck->routine.parameter;
        BIS_feld_t i_syn = i_dekl->routine.ausdruck->ausdruck->routine.parameter;
        passt = bis_feld_anzahl(v_syn) == bis_feld_anzahl(i_syn) &&
            sem_datentypen_kompatibel(erwartet, vorhanden, false);
        // Aufrufer bündeln Argumente anhand der Syntax: '..T' muss auf beiden Seiten stehen
        for (g32 i = 0; i < bis_feld_anzahl(v_syn) && passt; ++i)
        {
            passt = syn_parameter_ist_variadisch(bis_feld_zgr_element(v_syn, i)) ==
                syn_parameter_ist_variadisch(bis_feld_zgr_element(i_syn, i));
        }

        semantik->zone = v_zone;
        for (g32 i = 0; i < anzahl; ++i)
        {
            BIS_feld_t schranken = ((SYN_generik_param_t*)bis_feld_zgr_element(v_params, i))->schranken;
            for (g32 s = 0; s < bis_feld_anzahl(schranken) && !ist_konst[i]; ++s)
            {
                SYN_knoten_t* spez = bis_feld_zgr_element(schranken, s);
                SEM_datentyp_t* vertrag = sem_generik_schranke_vorlage(semantik, spez) == NULL
                    ? sem_spezifizierung_analysieren(speicher, semantik, spez) : NULL;
                if (Datentyp_Gültig(vertrag) && vertrag->art == SPF_DATENTYP_ART_VERTRAG)
                {
                    bis_feld_zgr_hinzufügen(speicher, &typen[i]->generik_param.schranken, &vertrag);
                }
            }
        }
        for (g32 i = 0; i < anzahl && schranken_passen; ++i)
        {
            schranken_passen = ist_konst[i] || sem_methode_schranken_passen(speicher, semantik, typen[i],
                ((SYN_generik_param_t*)bis_feld_zgr_element(i_params, i))->schranken, i_zone,
                ((SYN_generik_param_t*)bis_feld_zgr_element(v_params, i))->schranken, v_zone);
        }
        // Schranken assoziierter Typen lassen sich nicht aufeinander abbilden: neue gelten als enger
        schranken_passen = schranken_passen &&
            bis_feld_anzahl(i_dekl->wobei_schranken) <= bis_feld_anzahl(v_dekl->wobei_schranken);

        semantik->zone = vorher_zone;
        semantik->in_definitionsprüfung -= 1;
        if (semantik->unentschieden)
        {
            sem_meldungen_verwerfen(speicher, semantik, meldungen_vorher, methode->deklaration->spanne);
            passt = true; // hängt an einem `#wenn`: erst die Ausprägung zeigt es
            schranken_passen = true;
        }
        semantik->unentschieden = vorher_unentschieden;
    }

    if (!passt || !schranken_passen)
    {
        spf_diagnostik_melden_fehler_vertrag(
            speicher, semantik->diagnostik, methode->deklaration->spanne,
            bis_text(!passt
                ? "Methodensignatur stimmt nicht mit der Vertragssignatur überein."
                : "Die Methode verlangt von ihren '?'-Parametern mehr als der Vertrag: Ihre Schranken müssen auch "
                  "dort stehen."));
    }
}
