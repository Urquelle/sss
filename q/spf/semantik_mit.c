// »mit«: macht Namen eines Moduls oder einer Schablone im aktuellen Gültigkeitsbereich sichtbar.
//
// Schablonen: Es entsteht eine versteckte Zeigervariable auf das Ziel (der Pfad wird so genau
// einmal ausgewertet). Jeder sichtbar gemachte Name ist ein Alias-Symbol, dessen Verwendung
// in `versteckt/name` umgeschrieben wird — Absenkung und Backends kennen dadurch kein »mit«.
// Ausnahme `mit umgebung…`: dort wird in `ziel/name` umgeschrieben, damit jeder Zugriff die
// gerade gültige Umgebung liest.

// Schreibt einen Bezeichner, der für einen »mit«-Alias steht, in `basis/name` um
static void
sem_mit_umschreiben(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    if (knoten == NULL || knoten->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER || knoten->ausdruck == NULL)
    {
        return;
    }

    BIS_text_t name = knoten->ausdruck->bezeichner.wert;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(semantik->zone, name, true);
    if (symbol == NULL || symbol->mit_basis == NULL || sem_lambda_fängt_ein(semantik, name))
    {
        return;
    }

    SYN_knoten_t* basis = syn_knoten_klonen(speicher, symbol->mit_basis);
    SYN_knoten_t* eigenschaft = syn_ausdruck_bezeichner(speicher, knoten->spanne, name);
    if (basis == NULL || eigenschaft == NULL)
    {
        return;
    }

    knoten->art = AST_KNOTEN_AUSDRUCK_EIGENSCHAFT;
    knoten->ausdruck->eigenschaft.basis = basis;
    knoten->ausdruck->eigenschaft.eigenschaft = eigenschaft;
    knoten->symbol = NULL;
    knoten->datentyp = NULL;
}

typedef struct SEM_mit_kontext_t
{
    BIS_speicher_t* speicher;
    SEM_t* semantik;
    SYN_knoten_t* anweisung;
    BIS_tabelle_t* eingeführt; // Namen, die diese Anweisung bereits behandelt hat
} SEM_mit_kontext_t;

static w32
sem_mit_ist_ausgewählt(SEM_mit_kontext_t* k, BIS_text_t name)
{
    BIS_feld_t auswahl = k->anweisung->anweisung->mit.auswahl;
    g32 anzahl = bis_feld_anzahl(auswahl);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_knoten_t* a = bis_feld_zgr_element(auswahl, i);
        if (bis_text_ist_gleich(a->ausdruck->bezeichner.wert, name))
        {
            return true;
        }
    }
    return anzahl == 0;
}

static void
sem_mit_einführen(SEM_mit_kontext_t* k, BIS_text_t name, SEM_symbol_t alias)
{
    if (!sem_mit_ist_ausgewählt(k, name) || bis_tabelle_enthält(k->eingeführt, name))
    {
        return;
    }
    bis_tabelle_setzen(k->speicher, k->eingeführt, name, k->anweisung);

    SEM_symbol_t* vorhanden = spf_sem_zone_symbol_suchen(k->semantik->zone, name, true);
    if (vorhanden != NULL)
    {
        // Dasselbe Symbol aus einem Modul (z. B. zusätzlich per #import) ist kein Konflikt
        if (alias.mit_basis == NULL && vorhanden->art == alias.art &&
            vorhanden->datentyp == alias.datentyp && vorhanden->knoten == alias.knoten)
        {
            return;
        }
        sem_mit_fehler(
            k->speicher, k->semantik, k->anweisung->spanne,
            "mit: '%.*s' ist bereits sichtbar; mit der Auswahl 'mit pfad/{...}.' einschränken.", name);
        return;
    }

    alias.name = name;
    alias.ist_mit_alias = true;
    sem_registrieren_symbol(k->speicher, k->semantik, k->semantik->zone, name, &alias);
    bis_feld_zgr_hinzufügen(k->speicher, &k->anweisung->anweisung->mit.symbole, &alias);
}

static void
sem_mit_modul(SEM_mit_kontext_t* k, SEM_zone_t* zone)
{
    SYN_knoten_t* pfad = k->anweisung->anweisung->mit.ziel;

    g32 anzahl = bis_feld_anzahl(zone->symbole);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SEM_symbol_t* symbol = spf_sem_symbol_eigenes(bis_feld_zgr_element(zone->symbole, i));
        if (symbol == NULL || symbol->ist_mit_alias || symbol->ist_umgebung || symbol->ist_lokal ||
            bis_text_ist_gleich(symbol->name, bis_text("Umgebung")))
        {
            continue;
        }

        SEM_symbol_t alias = *symbol;
        // Typen und Module werden direkt übernommen, Werte und Routinen als `modul/name` angesprochen
        if (symbol->art != SYM_DATENTYP && symbol->art != SYM_MODUL)
        {
            alias.mit_basis = pfad;
        }
        sem_mit_einführen(k, symbol->name, alias);
    }
}

static void
sem_mit_eingebettete(SEM_mit_kontext_t* k, SEM_datentyp_t* datentyp, SYN_knoten_t* wert_basis, g32 tiefe)
{
    if (tiefe > SEM_EINBETTUNG_MAX_TIEFE)
    {
        return;
    }

    SPF_spanne_t spanne = k->anweisung->spanne;
    for (g32 i = 0; i < sem_einbettung_feld_anzahl(datentyp); ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* eingebettet = sem_einbettung_feld(datentyp, i);
        if (!eingebettet->ist_eingebettet)
        {
            continue;
        }
        SEM_datentyp_t* basis = eingebettet->datentyp;

        for (g32 f = 0; f < sem_einbettung_feld_anzahl(basis); ++f)
        {
            SEM_datentyp_schablone_eigenschaft_t* feld = sem_einbettung_feld(basis, f);
            SEM_symbol_t alias = sem_symbol_datentyp(
                k->speicher, spanne, SYM_VARIABLE, SYM_BEHANDELT, feld->name, feld->datentyp);
            alias.mit_basis = wert_basis;
            sem_mit_einführen(k, feld->name, alias);
        }

        if (basis->generik_vorlage != NULL)
        {
            sem_impl_für_typ_instanziieren(k->speicher, k->semantik, basis);
        }
        for (n64 p = 0; p < bis_sf_anzahl(&k->semantik->impls); ++p)
        {
            SEM_impl_eintrag_t* impl = bis_sf_element(&k->semantik->impls, p);
            if (impl->ist_generisch_vorlage || impl->ziel_typ == NULL ||
                !sem_datentyp_ist_gleich_nominal(impl->ziel_typ, basis))
            {
                continue;
            }
            for (n64 m = 0; m < bis_sf_anzahl(&impl->methoden); ++m)
            {
                SEM_impl_methode_t* methode = bis_sf_element(&impl->methoden, m);
                if (methode->symbol == NULL || !methode->ist_methode)
                {
                    continue; // assoziierte Funktionen der Basis werden nicht vererbt
                }
                SEM_symbol_t alias = sem_symbol_datentyp(
                    k->speicher, spanne, SYM_ROUTINE, SYM_BEHANDELT, methode->name, methode->symbol->datentyp);
                alias.mit_basis = wert_basis;
                sem_mit_einführen(k, methode->name, alias);
            }
        }

        sem_mit_eingebettete(k, basis, wert_basis, tiefe + 1);
    }
}

// Beginnt das (bereits analysierte) Ziel bei der impliziten `umgebung`?
static w32
sem_mit_liest_umgebung(const SYN_knoten_t* ziel)
{
    while (ziel != NULL && ziel->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT)
    {
        ziel = ziel->ausdruck->eigenschaft.basis;
    }
    return ziel != NULL && ziel->symbol != NULL && ziel->symbol->ist_umgebung;
}

static void
sem_mit_schablone(SEM_mit_kontext_t* k, SEM_datentyp_t* datentyp, w32 ist_zeiger)
{
    BIS_speicher_t* speicher = k->speicher;
    SEM_t* semantik = k->semantik;
    SYN_knoten_t* knoten = k->anweisung;
    SPF_spanne_t spanne = knoten->spanne;
    SYN_knoten_t* ziel = knoten->anweisung->mit.ziel;

    if (knoten->anweisung->mit.versteckter_name.größe == 0)
    {
        knoten->anweisung->mit.versteckter_name = sem_markierung_neu(speicher, semantik, bis_text("$mit"));
    }
    BIS_text_t versteckt = knoten->anweisung->mit.versteckter_name;

    SYN_knoten_t* wert_basis = ziel;
    if (!sem_mit_liest_umgebung(ziel))
    {
        // versteckt |= &ziel.   bzw.   versteckt |= ziel.   wenn das Ziel bereits ein Zeiger ist
        SYN_knoten_t* init = syn_knoten_klonen(speicher, ziel);
        if (!ist_zeiger)
        {
            init = syn_ausdruck_unär(speicher, ziel->spanne, AST_AUSDRUCK_UNÄR_ADRESSE, init);
        }
        BIS_Feld(SYN_knoten_t*) namen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
        bis_feld_zgr_hinzufügen(speicher, &namen, syn_ausdruck_bezeichner(speicher, spanne, versteckt));
        SYN_knoten_t* deklaration = syn_deklaration_variable(speicher, spanne, namen, NULL, init);
        sem_deklaration_analysieren(speicher, semantik, versteckt, deklaration);
        // Der Zeiger darf nicht entsperren, was über den Namen unveränderlich ist (Wertparameter, »für«-Element)
        if (!ist_zeiger && deklaration->symbol != NULL)
        {
            deklaration->symbol->zeigt_unveränderlich = sem_ist_unveränderlich(ziel);
        }
        knoten->anweisung->mit.versteckte_deklaration = syn_anweisung_deklaration(speicher, spanne, deklaration);

        wert_basis = syn_ausdruck_bezeichner(speicher, spanne, versteckt);
    }

    // Felder
    sem_datentyp_abschließen(speicher, semantik, datentyp->symbol, datentyp, false);
    g32 feld_anzahl = bis_feld_anzahl(datentyp->schablone.eigenschaften);
    for (g32 i = 0; i < feld_anzahl; ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* feld = bis_feld_zgr_element(datentyp->schablone.eigenschaften, i);
        SEM_symbol_t alias = sem_symbol_datentyp(
            speicher, spanne, SYM_VARIABLE, SYM_BEHANDELT, feld->name, feld->datentyp);
        alias.mit_basis = wert_basis;
        sem_mit_einführen(k, feld->name, alias);
    }

    if (datentyp->symbol == NULL)
    {
        return;
    }

    // Verstecktes Typsymbol als Basis für assoziierte Funktionen und Konstanten
    char puffer[64];
    snprintf(puffer, sizeof(puffer), "%.*s_typ", (int)versteckt.größe, (const char*)versteckt.daten);
    BIS_text_t typ_name = sem_mit_text(speicher, puffer);
    SEM_symbol_t typ_symbol = *datentyp->symbol;
    typ_symbol.name = typ_name;
    typ_symbol.datentyp = datentyp;
    sem_registrieren_symbol(speicher, semantik, semantik->zone, typ_name, &typ_symbol);
    SYN_knoten_t* typ_basis = syn_ausdruck_bezeichner(speicher, spanne, typ_name);

    // Methoden, assoziierte Funktionen und Konstanten
    if (datentyp->generik_vorlage != NULL)
    {
        sem_impl_für_typ_instanziieren(speicher, semantik, datentyp);
    }
    for (n64 i = 0; i < bis_sf_anzahl(&semantik->impls); ++i)
    {
        SEM_impl_eintrag_t* impl = bis_sf_element(&semantik->impls, i);
        if (impl->ist_generisch_vorlage || impl->ziel_typ == NULL ||
            !sem_datentyp_ist_gleich_nominal(impl->ziel_typ, datentyp))
        {
            continue;
        }

        for (n64 m = 0; m < bis_sf_anzahl(&impl->methoden); ++m)
        {
            SEM_impl_methode_t* methode = bis_sf_element(&impl->methoden, m);
            if (methode->symbol == NULL)
            {
                continue;
            }
            SEM_symbol_t alias = sem_symbol_datentyp(
                speicher, spanne, SYM_ROUTINE, SYM_BEHANDELT, methode->name, methode->symbol->datentyp);
            alias.mit_basis = methode->ist_methode ? wert_basis : typ_basis;
            sem_mit_einführen(k, methode->name, alias);
        }

        for (n64 c = 0; c < bis_sf_anzahl(&impl->assoziierte_konstanten); ++c)
        {
            SEM_impl_assoz_konst_t* konstante = bis_sf_element(&impl->assoziierte_konstanten, c);
            SEM_symbol_t alias = sem_symbol_datentyp(
                speicher, spanne, SYM_KONSTANTE, SYM_BEHANDELT, konstante->name, konstante->datentyp);
            alias.mit_basis = typ_basis;
            sem_mit_einführen(k, konstante->name, alias);
        }
    }

    // Eingebettete Schablonen: der Zugriff `versteckt/name` findet den vollen Pfad selbst
    sem_mit_eingebettete(k, datentyp, wert_basis, 0);
}

// Ein Name der Auswahlliste meint ein Mitglied des Ziels: Modulname, Feld oder Methode
static void
sem_mit_auswahl_verweisen(SEM_t* semantik, SYN_knoten_t* ziel, BIS_text_t name, SPF_spanne_t anker)
{
    if (semantik->verzeichnis == NULL)
    {
        return;
    }
    if (ziel->symbol != NULL && ziel->symbol->art == SYM_MODUL && ziel->symbol->zone != NULL)
    {
        sem_verweis(semantik, anker, spf_sem_zone_symbol_suchen(ziel->symbol->zone, name, false));
        return;
    }

    SEM_datentyp_t* datentyp = ziel->datentyp;
    if (datentyp != NULL && datentyp->art == SPF_DATENTYP_ART_ZEIGER)
    {
        datentyp = datentyp->zeiger.basis;
    }
    if (!Datentyp_Gültig(datentyp))
    {
        return;
    }
    sem_verweis_glied(semantik, datentyp, name, anker);

    for (n64 i = 0; i < bis_sf_anzahl(&semantik->impls); ++i)
    {
        SEM_impl_eintrag_t* impl = bis_sf_element(&semantik->impls, i);
        if (impl->ist_generisch_vorlage || impl->ziel_typ == NULL ||
            !sem_datentyp_ist_gleich_nominal(impl->ziel_typ, datentyp))
        {
            continue;
        }
        for (n64 m = 0; m < bis_sf_anzahl(&impl->methoden); ++m)
        {
            SEM_impl_methode_t* methode = bis_sf_element(&impl->methoden, m);
            if (bis_text_ist_gleich(methode->name, name))
            {
                sem_verweis_auf(semantik, name, anker, methode->deklaration->spanne, SPF_NAME_METHODE,
                    methode->symbol != NULL ? methode->symbol->datentyp : NULL);
            }
        }
    }
}

static void
sem_mit_analysieren(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, w32 auf_dateiebene)
{
    SYN_knoten_t* ziel = knoten->anweisung->mit.ziel;
    if (ziel == NULL)
    {
        return;
    }

    // Auf Dateiebene zuerst nur das Symbol prüfen: globale Variablen sind dort nicht zulässig
    if (auf_dateiebene && ziel->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        SEM_symbol_t* s = spf_sem_zone_symbol_suchen(semantik->zone, ziel->ausdruck->bezeichner.wert, true);
        if (s != NULL && s->art != SYM_MODUL)
        {
            sem_mit_fehler(speicher, semantik, ziel->spanne,
                "mit: Auf Dateiebene sind nur Module erlaubt, '%.*s' ist keines.", s->name);
            return;
        }
    }

    sem_ausdruck_analysieren(speicher, semantik, ziel, NULL);

    SEM_mit_kontext_t k = {
        .speicher = speicher,
        .semantik = semantik,
        .anweisung = knoten,
        .eingeführt = bis_tabelle_erstellen(speicher),
    };
    bis_tabelle_init(speicher, k.eingeführt, 32);

    if (ziel->symbol != NULL && ziel->symbol->art == SYM_MODUL && ziel->symbol->zone != NULL)
    {
        sem_mit_modul(&k, ziel->symbol->zone);
    }
    else
    {
        SEM_datentyp_t* datentyp = ziel->datentyp;
        if (!Datentyp_Gültig(datentyp))
        {
            return; // Fehler am Ziel wurde bereits gemeldet
        }

        w32 ist_zeiger = datentyp->art == SPF_DATENTYP_ART_ZEIGER && !datentyp->zeiger.ist_mehrfach;
        if (ist_zeiger)
        {
            datentyp = datentyp->zeiger.basis;
        }

        w32 ist_typname = ziel->symbol != NULL && ziel->symbol->art == SYM_DATENTYP;
        if (auf_dateiebene || ist_typname || datentyp == NULL ||
            (datentyp->art != SPF_DATENTYP_ART_SCHABLONE && datentyp->art != SPF_DATENTYP_ART_VEREINIGUNG))
        {
            spf_diagnostik_melden_fehler_mit(
                speicher, semantik->diagnostik, ziel->spanne,
                bis_text(auf_dateiebene
                    ? "mit: Auf Dateiebene sind nur Module erlaubt."
                    : "mit erwartet ein Modul oder einen Wert bzw. Zeiger vom Typ einer Schablone oder Vereinigung."));
            return;
        }

        sem_mit_schablone(&k, datentyp, ist_zeiger);
    }

    // Jeder ausgewählte Name muss existieren
    BIS_feld_t auswahl = knoten->anweisung->mit.auswahl;
    for (g32 i = 0; i < bis_feld_anzahl(auswahl); ++i)
    {
        SYN_knoten_t* a = bis_feld_zgr_element(auswahl, i);
        BIS_text_t name = a->ausdruck->bezeichner.wert;
        w32 fehlt = !bis_tabelle_enthält(k.eingeführt, name);
        if (fehlt && ziel->symbol != NULL && ziel->symbol->art == SYM_MODUL
            && sem_lokalen_namen_melden(speicher, semantik, ziel->symbol->zone, name, a->spanne))
        {
            continue;
        }
        if (fehlt)
        {
            sem_mit_fehler(speicher, semantik, a->spanne, "mit: Das Ziel hat keinen Namen '%.*s'.", name);
        }
        else
        {
            sem_mit_auswahl_verweisen(semantik, ziel, name, a->spanne);
        }
    }
}

// Prüft, ob ein Vertrag `name` heißt oder `name` als Obervertrag besitzt
static w32
sem_vertrag_ist_oder_hat_super_name(SEM_datentyp_t* vertrag, BIS_text_t name, g32 tiefe)
{
    if (vertrag == NULL || vertrag->art != SPF_DATENTYP_ART_VERTRAG || tiefe > 16)
    {
        return false;
    }
    if (vertrag->symbol != NULL && bis_text_ist_gleich(vertrag->symbol->name, name))
    {
        return true;
    }
    g32 anz = bis_feld_anzahl(vertrag->vertrag.super_verträge);
    for (g32 i = 0; i < anz; ++i)
    {
        SEM_datentyp_t* sv = *(SEM_datentyp_t**)bis_feld_zgr_element(vertrag->vertrag.super_verträge, i);
        if (sem_vertrag_ist_oder_hat_super_name(sv, name, tiefe + 1))
        {
            return true;
        }
    }
    return false;
}

// Prüft, ob `dt` den Vertrag `MitRahmen` (mit `Beende(*ego)`) erfüllt (Wert, `*T`, `*dyn MitRahmen` oder `?R | MitRahmen`)
static w32
sem_mit_rahmen_typ_prüfen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SEM_datentyp_t* dt,
    SEM_symbol_t** out_beende_sym,
    BIS_text_t* out_beende_ir_name,
    w32* out_ist_dyn,
    g32* out_dyn_vtable_index,
    w32* out_ist_zeiger)
{
    *out_beende_sym = NULL;
    *out_beende_ir_name = (BIS_text_t){0};
    *out_ist_dyn = false;
    *out_dyn_vtable_index = 0;
    *out_ist_zeiger = false;

    if (!Datentyp_Gültig(dt))
    {
        return false;
    }

    // 1. Fat-Pointer `*dyn MitRahmen` (oder Untervertrag von MitRahmen)
    if (sem_datentyp_ist_dyn_zeiger(dt))
    {
        SEM_datentyp_t* vdt = dt->zeiger.basis->dyn.vertrag;
        if (!sem_vertrag_ist_oder_hat_super_name(vdt, bis_text("MitRahmen"), 0))
        {
            return false;
        }
        g32 m_anz = bis_feld_anzahl(vdt->vertrag.methoden);
        for (g32 i = 0; i < m_anz; ++i)
        {
            SEM_datentyp_vertrag_methode_t* vm = bis_feld_zgr_element(vdt->vertrag.methoden, i);
            if (vm != NULL && vm->ist_methode && bis_text_ist_gleich(vm->name, bis_text("Beende")))
            {
                *out_ist_dyn = true;
                *out_dyn_vtable_index = vm->vtable_index;
                return true;
            }
        }
        return false;
    }

    // 2. Generischer Typparameter `?R | MitRahmen` (bei Definitionsprüfung)
    if (dt->art == SPF_DATENTYP_ART_GENERIK_PARAM)
    {
        g32 s_anz = bis_feld_anzahl(dt->generik_param.schranken);
        for (g32 i = 0; i < s_anz; ++i)
        {
            SEM_datentyp_t* sc = *(SEM_datentyp_t**)bis_feld_zgr_element(dt->generik_param.schranken, i);
            if (sem_vertrag_ist_oder_hat_super_name(sc, bis_text("MitRahmen"), 0))
            {
                return true;
            }
        }
        return false;
    }

    // 3. Wert `T` oder Einzelzeiger `*T`
    w32 ist_zeiger = dt->art == SPF_DATENTYP_ART_ZEIGER && !dt->zeiger.ist_mehrfach && dt->zeiger.basis != NULL;
    SEM_datentyp_t* ziel_dt = ist_zeiger ? dt->zeiger.basis : dt;

    if (ziel_dt->art == SPF_DATENTYP_ART_GENERIK_PARAM)
    {
        g32 s_anz = bis_feld_anzahl(ziel_dt->generik_param.schranken);
        for (g32 i = 0; i < s_anz; ++i)
        {
            SEM_datentyp_t* sc = *(SEM_datentyp_t**)bis_feld_zgr_element(ziel_dt->generik_param.schranken, i);
            if (sem_vertrag_ist_oder_hat_super_name(sc, bis_text("MitRahmen"), 0))
            {
                *out_ist_zeiger = ist_zeiger;
                return true;
            }
        }
        return false;
    }

    SEM_impl_eintrag_t* imp = NULL;
    SEM_impl_methode_t* m = sem_vertrag_methode_nach_name_suchen(
        speicher, semantik, ziel_dt, bis_text("MitRahmen"), NULL, false, bis_text("Beende"), &imp);
    if (m != NULL && m->ist_methode && m->symbol != NULL && m->symbol->datentyp != NULL &&
        m->symbol->datentyp->art == SPF_DATENTYP_ART_ROUTINE &&
        bis_feld_anzahl(m->symbol->datentyp->routine.parameter) == 1 &&
        (m->symbol->datentyp->routine.rückgabe == NULL ||
         m->symbol->datentyp->routine.rückgabe->art == SPF_DATENTYP_ART_EINHEIT))
    {
        *out_beende_sym = m->symbol;
        *out_beende_ir_name = m->ir_name;
        *out_ist_zeiger = ist_zeiger;
        return true;
    }

    return false;
}

static w32
sem_mit_rahmen_analysieren(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* ziel_typ)
{
    SYN_anweisung_t* anweisung = knoten->anweisung;
    SYN_knoten_t* name_k = anweisung->mit_rahmen.name;
    SYN_knoten_t* spez = anweisung->mit_rahmen.spezifizierung;
    SYN_knoten_t* expr = anweisung->mit_rahmen.ausdruck;
    SYN_knoten_t* rumpf = anweisung->mit_rahmen.rumpf;

    SEM_datentyp_t* erwarteter_typ = NULL;
    if (spez != NULL)
    {
        erwarteter_typ = sem_spezifizierung_analysieren(speicher, semantik, spez);
        if (erwarteter_typ != NULL)
        {
            sem_datentyp_abschließen(speicher, semantik, erwarteter_typ->symbol, erwarteter_typ, false);
        }
    }

    SEM_datentyp_t* ausdruck_hinweis = erwarteter_typ;
    if (expr != NULL && expr->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ &&
        erwarteter_typ != NULL && erwarteter_typ->art != SPF_DATENTYP_ART_VARIANTE)
    {
        ausdruck_hinweis = NULL;
    }
    sem_ausdruck_analysieren(speicher, semantik, expr, ausdruck_hinweis);

    SEM_datentyp_t* expr_dt = (expr != NULL) ? expr->datentyp : NULL;
    if (Datentyp_Gültig(expr_dt))
    {
        expr_dt = sem_typ_konkretisieren(semantik, expr_dt);
        sem_datentyp_abschließen(speicher, semantik, expr_dt->symbol, expr_dt, false);
    }

    w32 ist_option = false;
    w32 rahmen_ok = false;
    SEM_datentyp_t* rahmen_typ = semantik->typen.ungültig;
    SEM_datentyp_t* option_typ = NULL;
    SEM_symbol_t* beende_sym = NULL;
    BIS_text_t beende_ir_name = {0};
    w32 ist_dyn = false;
    w32 ist_zeiger = false;
    g32 dyn_vtable_index = 0;

    if (Datentyp_Gültig(expr_dt))
    {
        // Explizites `*dyn MitRahmen` aus kompatiblem `*T` zulassen
        if (Datentyp_Gültig(erwarteter_typ) && sem_datentyp_ist_dyn_zeiger(erwarteter_typ) &&
            sem_typ_kompatibel_mit_dyn(semantik, erwarteter_typ, expr_dt, false) &&
            sem_mit_rahmen_typ_prüfen(
                speicher, semantik, erwarteter_typ,
                &beende_sym, &beende_ir_name, &ist_dyn, &dyn_vtable_index, &ist_zeiger))
        {
            rahmen_typ = erwarteter_typ;
            rahmen_ok = true;
        }
        else if (sem_mit_rahmen_typ_prüfen(
                speicher, semantik, expr_dt,
                &beende_sym, &beende_ir_name, &ist_dyn, &dyn_vtable_index, &ist_zeiger))
        {
            rahmen_typ = expr_dt;
            rahmen_ok = true;
        }
        else if (expr_dt->art == SPF_DATENTYP_ART_VARIANTE && bis_feld_anzahl(expr_dt->variante.einträge) == 2)
        {
            SEM_datentyp_variante_eintrag_t* e0 = bis_feld_zgr_element(expr_dt->variante.einträge, 0);
            SEM_datentyp_variante_eintrag_t* e1 = bis_feld_zgr_element(expr_dt->variante.einträge, 1);
            if (bis_text_ist_gleich(e0->name, bis_text("Nichts")) &&
                e0->art == SYN_VARIANTE_EINTRAG_EINHEIT && e0->tag == 0 &&
                bis_text_ist_gleich(e1->name, bis_text("Etwas")) &&
                e1->art == SYN_VARIANTE_EINTRAG_EINZEL && e1->tag == 1 &&
                Datentyp_Gültig(e1->einzel_typ))
            {
                ist_option = true;
                option_typ = expr_dt;
                SEM_datentyp_t* inner = e1->einzel_typ;
                sem_datentyp_abschließen(speicher, semantik, inner->symbol, inner, false);
                if (sem_mit_rahmen_typ_prüfen(
                        speicher, semantik, inner,
                        &beende_sym, &beende_ir_name, &ist_dyn, &dyn_vtable_index, &ist_zeiger))
                {
                    rahmen_typ = inner;
                    rahmen_ok = true;
                }
                else
                {
                    spf_diagnostik_melden_fehler_mit(
                        speicher, semantik->diagnostik, expr->spanne,
                        bis_text("mit-Block: Der ausgepackte Typ in Option[T] erfüllt den Vertrag 'MitRahmen' nicht."));
                }
            }
        }

        if (!rahmen_ok && !ist_option)
        {
            spf_diagnostik_melden_fehler_mit(
                speicher, semantik->diagnostik, expr->spanne,
                bis_text("mit-Block: Der Ausdruck erfüllt den Vertrag 'MitRahmen' nicht (erwartet T | MitRahmen oder Option[T])."));
        }
    }

    if (Datentyp_Gültig(erwarteter_typ) && Datentyp_Gültig(rahmen_typ))
    {
        if (!sem_typ_kompatibel_mit_dyn(semantik, erwarteter_typ, rahmen_typ, false))
        {
            spf_diagnostik_melden_fehler_datentypen_inkompatibel(
                speicher, semantik->diagnostik, expr->spanne, erwarteter_typ, rahmen_typ);
        }
        else if (!ist_option)
        {
            rahmen_typ = erwarteter_typ;
        }
    }
    else if (Datentyp_Gültig(erwarteter_typ) && !Datentyp_Gültig(rahmen_typ))
    {
        rahmen_typ = erwarteter_typ;
    }

    anweisung->mit_rahmen.ist_option = ist_option;
    anweisung->mit_rahmen.ist_dyn = ist_dyn;
    anweisung->mit_rahmen.ist_zeiger = ist_zeiger;
    anweisung->mit_rahmen.dyn_vtable_index = dyn_vtable_index;
    anweisung->mit_rahmen.rahmen_typ = rahmen_typ;
    anweisung->mit_rahmen.option_typ = option_typ;
    anweisung->mit_rahmen.beende_sym = beende_sym;
    anweisung->mit_rahmen.beende_ir_name = beende_ir_name;

    SEM_zone_t* rahmen_zone = spf_sem_zone(speicher, bis_text("mit_rahmen"), semantik->zone);
    sem_zone_betreten(speicher, semantik, rahmen_zone);
    w32 rumpf_ergo = false;
    {
        if (name_k != NULL && name_k->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER && name_k->ausdruck != NULL)
        {
            BIS_text_t var_name = name_k->ausdruck->bezeichner.wert;
            SEM_symbol_t var_sym = sem_symbol_datentyp(
                speicher, name_k->spanne, SYM_VARIABLE, SYM_BEHANDELT, var_name, rahmen_typ);
            SEM_symbol_t* reg = sem_registrieren_symbol(speicher, semantik, semantik->zone, var_name, &var_sym);
            if (!reg)
            {
                spf_diagnostik_melden_fehler_bezeichner_bereits_vorhanden(
                    speicher, semantik->diagnostik, name_k->spanne, var_name);
            }
            name_k->symbol = reg;
            name_k->datentyp = rahmen_typ;
            anweisung->mit_rahmen.rahmen_symbol = reg;
        }

        if (rumpf != NULL)
        {
            rumpf_ergo = sem_anweisung_analysieren(speicher, semantik, rumpf, ziel_typ);
        }
    }
    sem_zone_verlassen(semantik);

    return ist_option ? false : rumpf_ergo;
}
