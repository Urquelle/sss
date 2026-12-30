// Was eine Schablone über `mit basis | Basis.` außer Feldern und Methoden bekommt (sss-306, sss-4xn):
//
// - Verträge: `impl V für Basis` gilt auch für die einbettende Schablone. Dafür entsteht bei Bedarf ein `impl` ohne
//   Quelltext, dessen Methoden an `ego/basis` weiterreichen. Operatoren, `*dyn`, Schranken und Iteration finden es
//   wie jedes andere. Ein eigenes `impl` geht vor; bringen zwei Basen denselben Vertrag mit, gilt keiner davon.
// - Assoziierte Typen, Konstanten und Funktionen: `Abgeleitet/MAX` meint `Basis/MAX`. Nennt die Signatur einer
//   Funktion `Ego`, bleibt sie bei der Basis: `Spieler/Neu()` lieferte sonst still eine Entität.
//
// Aus demselben Grund erbt niemand einen Vertrag, der `Ego` anders als in einem Parameter `*Ego` nennt
// (`Addiere -> Ego`): Die Basis kann keinen Wert der abgeleiteten Schablone liefern.
//
// Wird nach `semantik_einbettung.c` eingebunden.

#define SEM_ERBE_VERTRAG "$vertrag"

static w32
sem_spez_ist_ego(const SYN_knoten_t* spez)
{
    return spez != NULL && spez->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER &&
        bis_text_ist_gleich(spez->spezifizierung->bezeichner.name, bis_text(SCHLÜSSELWORT_EGO_TYP));
}

// Kommt `Ego` vor? `Ego/Element` zählt nicht: Der assoziierte Typ ist bei Basis und Abgeleiteter derselbe
static w32
sem_spez_nennt_ego(const SYN_knoten_t* spez)
{
    if (!Spezifizierung_Gültig(spez))
    {
        return false;
    }
    BIS_feld_t argumente = {0};
    switch (spez->art)
    {
        case AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER:
            if (sem_spez_ist_ego(spez))
            {
                return true;
            }
            argumente = spez->spezifizierung->bezeichner.typ_argumente;
            break;
        case AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT:
            argumente = spez->spezifizierung->assoziiert.typ_argumente;
            break;
        case AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER:
            return sem_spez_nennt_ego(spez->spezifizierung->zeiger.basis);
        case AST_KNOTEN_SPEZIFIZIERUNG_FELD:
            return sem_spez_nennt_ego(spez->spezifizierung->feld.basis);
        case AST_KNOTEN_SPEZIFIZIERUNG_DYN:
            return sem_spez_nennt_ego(spez->spezifizierung->dyn.vertrag_spez);
        case AST_KNOTEN_SPEZIFIZIERUNG_ROUTINE:
        {
            BIS_feld_t parameter = spez->spezifizierung->routine.parameter;
            for (g32 i = 0; i < bis_feld_anzahl(parameter); ++i)
            {
                const SYN_knoten_t* p = bis_feld_zgr_element(parameter, i);
                if (p->deklaration != NULL && sem_spez_nennt_ego(p->deklaration->spezifizierung))
                {
                    return true;
                }
            }
            BIS_feld_t rückgaben = spez->spezifizierung->routine.rückgaben;
            for (g32 i = 0; i < bis_feld_anzahl(rückgaben); ++i)
            {
                const SYN_rückgabe_eintrag_t* r = bis_feld_zgr_element(rückgaben, i);
                if (sem_spez_nennt_ego(r->spezifizierung))
                {
                    return true;
                }
            }
            return sem_spez_nennt_ego(spez->spezifizierung->routine.rückgabe);
        }
        default: return false;
    }
    for (g32 i = 0; i < bis_feld_anzahl(argumente); ++i)
    {
        const SYN_knoten_t* a = bis_feld_zgr_element(argumente, i);
        if (a->kategorie == AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG && sem_spez_nennt_ego(a))
        {
            return true;
        }
    }
    return false;
}

// Nennt die Signatur `Ego`? Der Empfänger zählt nicht, mit `außer_zeiger` auch ein Parameter `*Ego` nicht
static w32
sem_signatur_nennt_ego(const SYN_knoten_t* dekl, w32 außer_zeiger)
{
    const SYN_knoten_t* routine = dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_ROUTINE
        ? dekl->deklaration->routine.ausdruck : NULL;
    if (routine == NULL || routine->ausdruck == NULL)
    {
        return false;
    }
    const SYN_ausdruck_t* r = routine->ausdruck;
    for (g32 i = r->routine.ist_methode ? 1 : 0; i < bis_feld_anzahl(r->routine.parameter); ++i)
    {
        const SYN_knoten_t* p = bis_feld_zgr_element(r->routine.parameter, i);
        const SYN_knoten_t* spez = p->deklaration->spezifizierung;
        w32 ist_zeiger_auf_ego = Spezifizierung_Gültig(spez) && spez->art == AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER &&
            !spez->spezifizierung->zeiger.ist_mehrfach && sem_spez_ist_ego(spez->spezifizierung->zeiger.basis);
        if (!(außer_zeiger && ist_zeiger_auf_ego) && sem_spez_nennt_ego(spez))
        {
            return true;
        }
    }
    for (g32 i = 0; i < bis_feld_anzahl(r->routine.rückgaben); ++i)
    {
        const SYN_rückgabe_eintrag_t* e = bis_feld_zgr_element(r->routine.rückgaben, i);
        if (sem_spez_nennt_ego(e->spezifizierung))
        {
            return true;
        }
    }
    return sem_spez_nennt_ego(r->routine.rückgabe);
}

// Lässt sich der Vertrag samt seinen Oberverträgen durch Weiterreichen an die Basis erfüllen?
static w32
sem_vertrag_ist_vererbbar(const SEM_datentyp_t* vertrag, g32 tiefe)
{
    if (vertrag == NULL || vertrag->art != SPF_DATENTYP_ART_VERTRAG || tiefe > SEM_EINBETTUNG_MAX_TIEFE)
    {
        return false;
    }
    for (g32 i = 0; i < bis_feld_anzahl(vertrag->vertrag.methoden); ++i)
    {
        const SEM_datentyp_vertrag_methode_t* vm = bis_feld_zgr_element(vertrag->vertrag.methoden, i);
        if (sem_signatur_nennt_ego(vm->deklaration, vm->ist_methode))
        {
            return false;
        }
    }
    for (g32 i = 0; i < bis_feld_anzahl(vertrag->vertrag.assoziierte_konstanten); ++i)
    {
        const SYN_knoten_t* k = bis_feld_zgr_element(vertrag->vertrag.assoziierte_konstanten, i);
        if (sem_spez_nennt_ego(k->deklaration->spezifizierung))
        {
            return false;
        }
    }
    for (g32 i = 0; i < bis_feld_anzahl(vertrag->vertrag.super_verträge); ++i)
    {
        if (!sem_vertrag_ist_vererbbar(
                *(SEM_datentyp_t**)bis_feld_zgr_element(vertrag->vertrag.super_verträge, i), tiefe + 1))
        {
            return false;
        }
    }
    return true;
}

static w32
sem_hat_einbettung(SEM_datentyp_t* datentyp)
{
    for (g32 i = 0; i < sem_einbettung_feld_anzahl(datentyp); ++i)
    {
        if (sem_einbettung_feld(datentyp, i)->ist_eingebettet)
        {
            return true;
        }
    }
    return false;
}

// Das einzige eingebettete Feld, dessen Typ `vertrag` erfüllt; NULL bei keinem oder mehreren. `früh`: Die `impl` sind
// noch nicht alle erfasst, es zählen auch ihre Köpfe
static SEM_datentyp_schablone_eigenschaft_t*
sem_erbe_feld(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* datentyp, SEM_datentyp_t* vertrag, w32 früh)
{
    SEM_datentyp_schablone_eigenschaft_t* erg = NULL;
    for (g32 i = 0; i < sem_einbettung_feld_anzahl(datentyp); ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* feld = sem_einbettung_feld(datentyp, i);
        if (!feld->ist_eingebettet)
        {
            continue;
        }
        w32 erfüllt = false;
        if (früh)
        {
            erfüllt = sem_schranke_erfüllt(speicher, semantik, feld->datentyp, vertrag);
        }
        else
        {
            if (feld->datentyp->generik_vorlage != NULL)
            {
                sem_impl_für_typ_instanziieren(speicher, semantik, feld->datentyp);
            }
            erfüllt = sem_impl_suchen(semantik, feld->datentyp, vertrag) != NULL ||
                sem_vertrag_erben(semantik, feld->datentyp, vertrag) != NULL;
        }
        if (erfüllt && erg != NULL)
        {
            return NULL;
        }
        erg = erfüllt ? feld : erg;
    }
    return erg;
}

// Bevor alle `impl` erfasst sind: Wird `typ` den Vertrag erben?
static w32
sem_erbe_absehbar(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* typ, SEM_datentyp_t* vertrag)
{
    if (!sem_einbettung_ist_verbund(typ) || typ->status == SPF_DATENTYP_STATUS_IN_BEHANDLUNG ||
        typ->ist_generisch_vorlage || typ->symbol == NULL)
    {
        return false;
    }
    sem_datentyp_abschließen(speicher, semantik, typ->symbol, typ, false);
    return sem_hat_einbettung(typ) && sem_vertrag_ist_vererbbar(vertrag, 0) &&
        sem_erbe_feld(speicher, semantik, typ, vertrag, true) != NULL;
}

// Der Rumpf einer weitergereichten Methode: `ergo $vertrag/Methode(&ego/basis; a; b).`
static SYN_knoten_t*
sem_erbe_rumpf(
    BIS_speicher_t* speicher, const SYN_knoten_t* dekl, const SEM_datentyp_vertrag_methode_t* vm, BIS_text_t feld)
{
    SPF_spanne_t spanne = dekl->spanne;
    const SYN_ausdruck_t* r = dekl->deklaration->routine.ausdruck->ausdruck;

    SYN_knoten_t* empfänger = syn_ausdruck_eigenschaft(speicher, spanne,
        syn_ausdruck_bezeichner(speicher, spanne, bis_text(SCHLÜSSELWORT_EGO)),
        syn_ausdruck_bezeichner(speicher, spanne, feld));
    if (vm->ego_ist_zeiger)
    {
        empfänger = syn_ausdruck_unär(speicher, spanne, AST_AUSDRUCK_UNÄR_ADRESSE, empfänger);
    }

    BIS_Feld(SYN_knoten_t*) argumente = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    bis_feld_zgr_hinzufügen(speicher, &argumente, empfänger);

    // `?T | typ` und `?n | G32` stehen im Aufruf an ihrer Stelle, aber nicht unter den Parametern
    BIS_feld_t generik = dekl->deklaration->generik_parameter;
    g32 parameter = 1;
    g32 anzahl = bis_feld_anzahl(r->routine.parameter);
    for (g32 stelle = 0;; ++stelle) // `ego` zählt dort nicht mit
    {
        const SYN_generik_param_t* fest = NULL;
        for (g32 g = 0; g < bis_feld_anzahl(generik) && fest == NULL; ++g)
        {
            const SYN_generik_param_t* gp = bis_feld_zgr_element(generik, g);
            fest = gp->argument_position == stelle ? gp : NULL;
        }
        if (fest != NULL)
        {
            bis_feld_zgr_hinzufügen(speicher, &argumente, syn_ausdruck_bezeichner(speicher, spanne, fest->name));
            continue;
        }
        if (parameter >= anzahl)
        {
            break;
        }
        SYN_knoten_t* p = bis_feld_zgr_element(r->routine.parameter, parameter++);
        SYN_knoten_t* name = bis_feld_zgr_element(p->deklaration->namen, 0);
        SYN_knoten_t* argument = syn_ausdruck_bezeichner(speicher, spanne, SynAusdr_Text(name).wert);
        argument->ausdruck->bezeichner.ist_eskapiert = name->ausdruck->bezeichner.ist_eskapiert;
        if (syn_parameter_ist_variadisch(p))
        {
            BIS_Feld(SYN_knoten_t*) elemente = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
            bis_feld_zgr_hinzufügen(speicher, &elemente, argument);
            argument = syn_ausdruck_variadisch(speicher, spanne, elemente, true);
        }
        bis_feld_zgr_hinzufügen(speicher, &argumente, argument);
    }

    SYN_knoten_t* aufruf = syn_ausdruck_aufruf(speicher, spanne,
        syn_ausdruck_eigenschaft(speicher, spanne,
            syn_ausdruck_bezeichner(speicher, spanne, bis_text(SEM_ERBE_VERTRAG)),
            syn_ausdruck_bezeichner(speicher, spanne, vm->name)),
        argumente);
    w32 liefert = Spezifizierung_Gültig(r->routine.rückgabe) || bis_feld_anzahl(r->routine.rückgaben) > 0;
    BIS_Feld(SYN_knoten_t*) anweisungen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    SYN_knoten_t* anweisung = NULL;
    if (liefert)
    {
        BIS_Feld(SYN_ergo_eintrag_t*) einträge = bis_feld_zgr(speicher, sizeof(SYN_ergo_eintrag_t));
        bis_feld_zgr_hinzufügen(speicher, &einträge, syn_ergo_eintrag(speicher, spanne, bis_text(""), false, aufruf));
        anweisung = syn_anweisung_res(speicher, spanne, aufruf);
        anweisung->anweisung->res.einträge = einträge;
    }
    else
    {
        anweisung = syn_anweisung_ausdruck(speicher, spanne, aufruf);
    }
    bis_feld_zgr_hinzufügen(speicher, &anweisungen, anweisung);
    return syn_anweisung_block(speicher, spanne, anweisungen);
}

// Macht aus der geklonten Methode des Vertrags eine, die an die Basis weiterreicht. `zone` ist die der Signaturen
static void
sem_erbe_methode_füllen(
    BIS_speicher_t* speicher, SEM_t* semantik, const SEM_impl_eintrag_t* impl, SEM_zone_t* zone,
    SYN_knoten_t* klon, const SEM_datentyp_vertrag_methode_t* vm)
{
    BIS_text_t name = bis_text(SEM_ERBE_VERTRAG);
    if (spf_sem_zone_symbol_suchen(zone, name, false) == NULL)
    {
        SEM_symbol_t symbol = sem_symbol_datentyp(
            speicher, klon->spanne, SYM_DATENTYP, SYM_BEHANDELT, name, impl->vertrag_typ);
        sem_registrieren_symbol(speicher, semantik, zone, name, &symbol);
    }
    klon->deklaration->routine.ausdruck->ausdruck->routine.rumpf =
        sem_erbe_rumpf(speicher, klon, vm, impl->geerbt_feld);
}

// Hat das `impl` alles, was der Vertrag verlangt? Fehlt etwas, ist es schon gemeldet oder kommt noch
static w32
sem_impl_ist_vollständig(SEM_impl_eintrag_t* impl)
{
    const SEM_datentyp_t* vertrag = impl->vertrag_typ;
    for (g32 i = 0; i < bis_feld_anzahl(vertrag->vertrag.methoden); ++i)
    {
        const SEM_datentyp_vertrag_methode_t* vm = bis_feld_zgr_element(vertrag->vertrag.methoden, i);
        if (sem_impl_methode_in_eintrag_suchen(impl, vm->name) == NULL)
        {
            return false;
        }
    }
    return bis_sf_anzahl(&impl->assoziierte_typen) >= (n64)bis_feld_anzahl(vertrag->vertrag.assoziierte_typen) &&
        bis_sf_anzahl(&impl->assoziierte_konstanten) >=
            (n64)bis_feld_anzahl(vertrag->vertrag.assoziierte_konstanten);
}

// Das `impl`, über das `typ` den Vertrag von einer Basis erbt; NULL, wenn es keines gibt
static SEM_impl_eintrag_t*
sem_vertrag_erben(SEM_t* semantik, SEM_datentyp_t* typ, SEM_datentyp_t* vertrag)
{
    if (!semantik->impls_erfasst || semantik->schöpfer == NULL || !sem_einbettung_ist_verbund(typ) ||
        typ->symbol == NULL || !sem_hat_einbettung(typ) || !sem_vertrag_ist_vererbbar(vertrag, 0))
    {
        return NULL;
    }
    BIS_speicher_t* speicher = semantik->schöpfer->pspeicher;
    SEM_datentyp_schablone_eigenschaft_t* feld = sem_erbe_feld(speicher, semantik, typ, vertrag, false);
    SEM_impl_eintrag_t* basis = feld != NULL ? sem_impl_suchen(semantik, feld->datentyp, vertrag) : NULL;
    if (basis == NULL || !sem_impl_ist_vollständig(basis))
    {
        return NULL;
    }
    // Wer den Vertrag erbt, erbt auch die Oberverträge: Hinter `*dyn` führt seine Methodentabelle zu ihren. Erfüllen
    // mehrere Basen einen davon, bleibt er offen; das zählt erst hinter `*dyn` (sem_dyn_tabellen_vorhanden)
    for (g32 i = 0; i < bis_feld_anzahl(vertrag->vertrag.super_verträge); ++i)
    {
        SEM_datentyp_t* ober = *(SEM_datentyp_t**)bis_feld_zgr_element(vertrag->vertrag.super_verträge, i);
        if (sem_impl_suchen(semantik, typ, ober) == NULL)
        {
            sem_vertrag_erben(semantik, typ, ober);
        }
    }

    SPF_spanne_t spanne = typ->symbol->spanne;
    SEM_impl_eintrag_t* erg = bis_sf_anfügen(speicher, &semantik->impls);
    memset(erg, 0, sizeof(SEM_impl_eintrag_t));
    erg->deklaration = syn_deklaration_impl(speicher, spanne,
        syn_spezifizierung_ungültig(speicher, spanne), syn_spezifizierung_ungültig(speicher, spanne),
        bis_feld_zgr(speicher, sizeof(SYN_knoten_t)), bis_feld_zgr(speicher, sizeof(SYN_knoten_t)),
        bis_feld_zgr(speicher, sizeof(SYN_knoten_t)));
    erg->vertrag_typ = vertrag;
    erg->ziel_typ = typ;
    erg->geerbt_feld = feld->name;
    erg->modul_quelle = bis_text("");
    erg->modul_zone = typ->modul_zone;
    erg->verworfen = sem_enthält_vorläufige_closure(typ, 0);
    erg->super_geprüft = true; // die `#annahme` des Vertrags hat die Basis erfüllt
    bis_sf_init(&erg->methoden);
    bis_sf_init(&erg->assoziierte_typen);
    bis_sf_init(&erg->assoziierte_konstanten);
    for (n64 i = 0; i < bis_sf_anzahl(&basis->assoziierte_typen); ++i)
    {
        SEM_impl_assoz_typ_t t = bis_sf_wert(&basis->assoziierte_typen, i);
        bis_sf_hinzufügen(speicher, &erg->assoziierte_typen, t);
    }
    for (n64 i = 0; i < bis_sf_anzahl(&basis->assoziierte_konstanten); ++i)
    {
        SEM_impl_assoz_konst_t k = bis_sf_wert(&basis->assoziierte_konstanten, i);
        bis_sf_hinzufügen(speicher, &erg->assoziierte_konstanten, k);
    }
    // Ohne Empfänger gibt es nichts weiterzureichen: dieselbe Routine
    for (n64 i = 0; i < bis_sf_anzahl(&basis->methoden); ++i)
    {
        SEM_impl_methode_t m = bis_sf_wert(&basis->methoden, i);
        if (!m.ist_methode)
        {
            m.ist_analysiert = true;
            bis_sf_hinzufügen(speicher, &erg->methoden, m);
        }
    }

    // Nichts davon steht im Quelltext
    SPF_verzeichnis_t* verzeichnis = semantik->verzeichnis;
    semantik->verzeichnis = NULL;
    semantik->impl_vorbereitungen += 1;
    sem_impl_eintrag_vorbereiten(speicher, semantik, erg, NULL);
    semantik->impl_vorbereitungen -= 1;
    if (semantik->impl_vorbereitungen > 0)
    {
        erg->rumpf_ausstehend = true;
        semantik->impl_ausstehend += 1;
    }
    else
    {
        sem_impl_eintrag_analysieren(speicher, semantik, erg, NULL);
    }
    semantik->verzeichnis = verzeichnis;
    return erg;
}

// Erfüllt eine Basis den Vertrag, ohne dass `typ` ihn erbt? Dann steht in der Meldung, warum
static w32
sem_erbe_hindernis_melden(
    BIS_speicher_t* speicher, SEM_t* semantik, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne,
    SEM_datentyp_t* typ, SEM_datentyp_t* vertrag)
{
    if (!semantik->impls_erfasst || vertrag == NULL || vertrag->art != SPF_DATENTYP_ART_VERTRAG)
    {
        return false;
    }
    SEM_datentyp_t* basis = NULL;
    for (g32 i = 0; i < sem_einbettung_feld_anzahl(typ) && basis == NULL; ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* feld = sem_einbettung_feld(typ, i);
        SEM_impl_eintrag_t* impl = feld->ist_eingebettet ? sem_impl_suchen(semantik, feld->datentyp, vertrag) : NULL;
        basis = impl != NULL && sem_impl_ist_vollständig(impl) ? feld->datentyp : NULL;
    }
    if (basis == NULL)
    {
        return false;
    }
    BIS_text_t t = sem_typ_kurzname(speicher, typ);
    BIS_text_t v = sem_typ_kurzname(speicher, vertrag);
    BIS_text_t b = sem_typ_kurzname(speicher, basis);
    char text[768];
    snprintf(text, sizeof(text), sem_vertrag_ist_vererbbar(vertrag, 0)
            ? "»%.*s« erbt »%.*s« nicht von »%.*s«: Mehrere eingebettete Schablonen erfüllen den Vertrag. "
              "Dafür braucht es ein eigenes 'impl'."
            : "»%.*s« erbt »%.*s« nicht von »%.*s«: Der Vertrag nennt »Ego« nicht nur als '*Ego'-Parameter, die Basis "
              "kann das nicht liefern. Dafür braucht es ein eigenes 'impl'.",
        (int)t.größe, (const char*)t.daten, (int)v.größe, (const char*)v.daten, (int)b.größe, (const char*)b.daten);
    spf_diagnostik_melden_fehler_generik(speicher, diagnostik, spanne, sem_mit_text(speicher, text));
    return true;
}

// Erbt alle Verträge namens `name` (auch `name[…]`), die eine Basis erfüllt; liefert, ob einer dazukam
static w32
sem_vertrag_nach_name_erben(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* typ, BIS_text_t name)
{
    if (!semantik->impls_erfasst || !sem_hat_einbettung(typ))
    {
        return false;
    }
    w32 erg = false;
    for (g32 f = 0; f < sem_einbettung_feld_anzahl(typ); ++f)
    {
        SEM_datentyp_schablone_eigenschaft_t* feld = sem_einbettung_feld(typ, f);
        if (!feld->ist_eingebettet)
        {
            continue;
        }
        if (feld->datentyp->generik_vorlage != NULL)
        {
            sem_impl_für_typ_instanziieren(speicher, semantik, feld->datentyp);
        }
        sem_vertrag_nach_name_erben(speicher, semantik, feld->datentyp, name);
        n64 anzahl = bis_sf_anzahl(&semantik->impls);
        for (n64 i = 0; i < anzahl; ++i)
        {
            SEM_impl_eintrag_t* impl = bis_sf_element(&semantik->impls, i);
            SEM_datentyp_t* v = impl->vertrag_typ;
            if (impl->ist_generisch_vorlage || impl->verworfen || v == NULL || impl->ziel_typ == NULL ||
                !sem_datentyp_ist_gleich_nominal(impl->ziel_typ, feld->datentyp))
            {
                continue;
            }
            const SEM_symbol_t* symbol = v->generik_vorlage != NULL ? v->generik_vorlage->symbol : v->symbol;
            if (symbol != NULL && bis_text_ist_gleich(symbol->name, name) &&
                sem_impl_suchen(semantik, typ, v) == NULL && sem_vertrag_erben(semantik, typ, v) != NULL)
            {
                erg = true;
            }
        }
    }
    return erg;
}

// --- Assoziierte Konstanten und Funktionen ------------------------------------------------------

typedef enum
{
    SEM_ASSOZIIERT_KEINS,
    SEM_ASSOZIIERT_ERBLICH,
    SEM_ASSOZIIERT_NENNT_EGO, // eine Funktion, die bei ihrem Typ bleibt
} SEM_assoziiert_e;

// Was `Typ/name` in den eigenen `impl` des Typs meint; geerbte Verträge zählen nicht
static SEM_assoziiert_e
sem_assoziiert_eigenes(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* typ, BIS_text_t name)
{
    if (typ->generik_vorlage != NULL)
    {
        sem_impl_für_typ_instanziieren(speicher, semantik, typ);
    }
    for (n64 i = 0; i < bis_sf_anzahl(&semantik->impls); ++i)
    {
        SEM_impl_eintrag_t* impl = bis_sf_element(&semantik->impls, i);
        if (impl->ist_generisch_vorlage || impl->ziel_typ == NULL || impl->geerbt_feld.größe > 0 ||
            !sem_datentyp_ist_gleich_nominal(impl->ziel_typ, typ))
        {
            continue;
        }
        for (n64 k = 0; k < bis_sf_anzahl(&impl->assoziierte_konstanten); ++k)
        {
            if (bis_text_ist_gleich(bis_sf_element(&impl->assoziierte_konstanten, k)->name, name))
            {
                return SEM_ASSOZIIERT_ERBLICH;
            }
        }
        for (n64 m = 0; m < bis_sf_anzahl(&impl->methoden); ++m)
        {
            const SEM_impl_methode_t* methode = bis_sf_element(&impl->methoden, m);
            if (bis_text_ist_gleich(methode->name, name))
            {
                return !methode->ist_methode && sem_signatur_nennt_ego(methode->deklaration, false)
                    ? SEM_ASSOZIIERT_NENNT_EGO : SEM_ASSOZIIERT_ERBLICH;
            }
        }
    }
    return SEM_ASSOZIIERT_KEINS;
}

// Der Typ, bei dem `Typ/name` steht: `typ` selbst oder eine Basis, sonst NULL. Zwei Basen: `*mehrere`.
// `*bei_ego` nennt die Basis mit einer Funktion dieses Namens, die `Ego` in der Signatur hat
static SEM_datentyp_t*
sem_assoziiert_besitzer(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* typ, BIS_text_t name, g32 tiefe,
    w32* mehrere, SEM_datentyp_t** bei_ego)
{
    if (typ == NULL || tiefe > SEM_EINBETTUNG_MAX_TIEFE)
    {
        return NULL;
    }
    SEM_assoziiert_e eigenes = sem_assoziiert_eigenes(speicher, semantik, typ, name);
    if (eigenes == SEM_ASSOZIIERT_NENNT_EGO && tiefe > 0)
    {
        *bei_ego = typ;
        return NULL;
    }
    if (eigenes != SEM_ASSOZIIERT_KEINS)
    {
        return typ;
    }
    if (tiefe == 0 && sem_einbettung_ist_verbund(typ) && typ->symbol != NULL &&
        typ->status != SPF_DATENTYP_STATUS_IN_BEHANDLUNG)
    {
        sem_datentyp_abschließen(speicher, semantik, typ->symbol, typ, false);
    }
    SEM_datentyp_t* erg = NULL;
    for (g32 i = 0; i < sem_einbettung_feld_anzahl(typ); ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* feld = sem_einbettung_feld(typ, i);
        SEM_datentyp_t* besitzer = feld->ist_eingebettet
            ? sem_assoziiert_besitzer(speicher, semantik, feld->datentyp, name, tiefe + 1, mehrere, bei_ego) : NULL;
        if (besitzer != NULL && erg != NULL)
        {
            *mehrere = true;
            return NULL;
        }
        erg = besitzer != NULL ? besitzer : erg;
    }
    return erg;
}

// `Abgeleitet/name` meint die Basis, bei der `name` steht: lenkt den Typ `basis` dorthin um. Unwahr nach einem Fehler
static w32
sem_assoziiert_umlenken(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t** basis, BIS_text_t name, SPF_spanne_t spanne)
{
    SEM_datentyp_t* typ = (*basis)->datentyp;
    if ((*basis)->symbol == NULL || (*basis)->symbol->art != SYM_DATENTYP || !sem_einbettung_ist_verbund(typ))
    {
        return true;
    }
    w32 mehrere = false;
    SEM_datentyp_t* bei_ego = NULL;
    SEM_datentyp_t* besitzer = sem_assoziiert_besitzer(speicher, semantik, typ, name, 0, &mehrere, &bei_ego);
    if (mehrere)
    {
        sem_mit_fehler(speicher, semantik, spanne,
            "mit: '%.*s' steht bei mehreren eingebetteten Schablonen; bitte die Basis nennen.", name);
        return false;
    }
    if (besitzer == NULL && bei_ego != NULL)
    {
        BIS_text_t b = sem_typ_kurzname(speicher, bei_ego);
        char text[512];
        snprintf(text, sizeof(text),
            "mit: »%.*s« nennt »Ego« in der Signatur und wird nicht geerbt; gemeint ist »%.*s/%.*s«.",
            (int)name.größe, (const char*)name.daten, (int)b.größe, (const char*)b.daten,
            (int)name.größe, (const char*)name.daten);
        spf_diagnostik_melden_fehler_mit(speicher, semantik->diagnostik, spanne, sem_mit_text(speicher, text));
        return false;
    }
    if (besitzer != NULL && besitzer != typ && besitzer->symbol != NULL)
    {
        SYN_knoten_t* neu = speicher->Anfordern(speicher, sizeof(SYN_knoten_t));
        *neu = **basis;
        neu->datentyp = besitzer;
        neu->symbol = besitzer->symbol;
        *basis = neu;
    }
    return true;
}

// --- Geerbte Felder in Mustern ------------------------------------------------------------------

// Sortiert `{ /x = 3; .. }` in das Muster des eingebetteten Feldes ein: `{ /basis = { /x = 3; .. }; .. }`
static void
sem_erbe_muster_gruppieren(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_muster_knoten_t* muster, SEM_datentyp_t* schablone)
{
    BIS_feld_t alte = muster->schablone.felder;
    if (!sem_hat_einbettung(schablone))
    {
        return;
    }
    BIS_Feld(SYN_muster_feld_t*) neue = bis_feld_zgr(speicher, sizeof(SYN_muster_feld_t));
    for (g32 i = 0; i < bis_feld_anzahl(alte); ++i)
    {
        SYN_muster_feld_t* f = bis_feld_zgr_element(alte, i);
        SEM_datentyp_schablone_eigenschaft_t* feld = sem_einbettung_hat_feld(schablone, f->name, 0)
            ? sem_einbettung_schritt(speicher, semantik, schablone, f->name, f->spanne) : NULL;
        if (feld == NULL)
        {
            bis_feld_zgr_hinzufügen(speicher, &neue, f);
            continue;
        }

        SYN_muster_feld_t* gruppe = NULL;
        for (g32 k = 0; k < bis_feld_anzahl(neue) && gruppe == NULL; ++k)
        {
            SYN_muster_feld_t* n = bis_feld_zgr_element(neue, k);
            gruppe = bis_text_ist_gleich(n->name, feld->name) ? n : NULL;
        }
        for (g32 k = i + 1; k < bis_feld_anzahl(alte) && gruppe == NULL; ++k)
        {
            SYN_muster_feld_t* n = bis_feld_zgr_element(alte, k);
            gruppe = bis_text_ist_gleich(n->name, feld->name) ? n : NULL;
        }
        if (gruppe != NULL && !gruppe->muster->ist_einbettung)
        {
            spf_diagnostik_melden_fehler_mit(speicher, semantik->diagnostik, f->spanne,
                bis_text("mit: Das Muster nennt das eingebettete Feld schon als Ganzes; das Feld gehört dort hinein."));
            continue;
        }
        if (gruppe == NULL)
        {
            SYN_muster_knoten_t* innen = syn_muster_knoten(speicher, SYN_MUSTER_SCHABLONE, f->spanne);
            innen->schablone.typ_name = bis_text("");
            innen->schablone.hat_rest = muster->schablone.hat_rest;
            innen->schablone.felder = bis_feld_zgr(speicher, sizeof(SYN_muster_feld_t));
            innen->ist_einbettung = true;
            SYN_muster_feld_t* eintrag = syn_muster_feld(speicher, f->spanne, feld->name, innen);
            bis_feld_zgr_hinzufügen(speicher, &neue, eintrag);
            gruppe = bis_feld_zgr_element(neue, bis_feld_anzahl(neue) - 1);
        }
        bis_feld_zgr_hinzufügen(speicher, &gruppe->muster->schablone.felder, f);
    }
    muster->schablone.felder = neue;
}
