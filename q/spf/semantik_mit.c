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
    if (symbol == NULL || symbol->mit_basis == NULL)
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
        SEM_symbol_t* symbol = bis_feld_zgr_element(zone->symbole, i);
        if (symbol->ist_mit_alias || symbol->ist_umgebung ||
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
        if (auf_dateiebene || ist_typname || datentyp == NULL || datentyp->art != SPF_DATENTYP_ART_SCHABLONE)
        {
            spf_diagnostik_melden_fehler_mit(
                speicher, semantik->diagnostik, ziel->spanne,
                bis_text(auf_dateiebene
                    ? "mit: Auf Dateiebene sind nur Module erlaubt."
                    : "mit erwartet ein Modul oder einen Wert bzw. Zeiger vom Typ einer Schablone."));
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
        if (!bis_tabelle_enthält(k.eingeführt, name))
        {
            sem_mit_fehler(speicher, semantik, a->spanne, "mit: Das Ziel hat keinen Namen '%.*s'.", name);
        }
        else
        {
            sem_mit_auswahl_verweisen(semantik, ziel, name, a->spanne);
        }
    }
}
