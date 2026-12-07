// Einbettung `mit basis | Basis.` in Schablonen.
//
// Alle Zugriffe werden in der Semantik auf den vollen Pfad umgeschrieben (`s/name` wird zu
// `s/basis/name`, `*Abgeleitet` als `*Basis` zu `&(s/basis)`), Absenkung und Backends bleiben
// dadurch unverändert.

#define SEM_EINBETTUNG_MAX_TIEFE 32

// Kopiert eine C-Zeichenkette in die Arena
static BIS_text_t
sem_mit_text(BIS_speicher_t* speicher, const char* quelle)
{
    g64 größe = (g64)strlen(quelle);
    char* daten = speicher->Anfordern(speicher, größe + 1);
    bis_speicher_kopieren(daten, (char*)quelle, größe + 1);
    return bis_text(daten);
}

static void
sem_mit_fehler(BIS_speicher_t* speicher, SEM_t* semantik, SPF_spanne_t spanne, const char* format, BIS_text_t name)
{
    char puffer[512];
    snprintf(puffer, sizeof(puffer), format, (int)name.größe, (const char*)name.daten);
    spf_diagnostik_melden_fehler_mit(
        speicher, semantik->diagnostik, spanne, sem_mit_text(speicher, puffer));
}

static SEM_datentyp_t*
sem_einbettung_schablone(SEM_datentyp_t* datentyp)
{
    if (datentyp != NULL && datentyp->art == SPF_DATENTYP_ART_ZEIGER && !datentyp->zeiger.ist_mehrfach)
    {
        datentyp = datentyp->zeiger.basis;
    }
    return (datentyp != NULL && datentyp->art == SPF_DATENTYP_ART_SCHABLONE) ? datentyp : NULL;
}

static g32
sem_einbettung_feld_anzahl(SEM_datentyp_t* datentyp)
{
    return datentyp != NULL && datentyp->art == SPF_DATENTYP_ART_SCHABLONE
        ? bis_feld_anzahl(datentyp->schablone.eigenschaften)
        : 0;
}

static SEM_datentyp_schablone_eigenschaft_t*
sem_einbettung_feld(SEM_datentyp_t* datentyp, g32 index)
{
    return bis_feld_zgr_element(datentyp->schablone.eigenschaften, index);
}

// Eigenes Feld oder eigene Methode, ohne Einbettungen
static w32
sem_einbettung_hat_eigenes(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* datentyp, BIS_text_t name)
{
    for (g32 i = 0; i < sem_einbettung_feld_anzahl(datentyp); ++i)
    {
        if (bis_text_ist_gleich(sem_einbettung_feld(datentyp, i)->name, name))
        {
            return true;
        }
    }
    w32 mehrdeutig = false;
    SEM_impl_methode_t* methode = sem_methode_für_typ_suchen(
        speicher, semantik, datentyp, name, NULL, NULL, &mehrdeutig);
    return mehrdeutig || (methode != NULL && methode->ist_methode);
}

static w32
sem_einbettung_hat(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* datentyp, BIS_text_t name, g32 tiefe)
{
    if (datentyp == NULL || tiefe > SEM_EINBETTUNG_MAX_TIEFE)
    {
        return false;
    }
    if (sem_einbettung_hat_eigenes(speicher, semantik, datentyp, name))
    {
        return true;
    }
    for (g32 i = 0; i < sem_einbettung_feld_anzahl(datentyp); ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* feld = sem_einbettung_feld(datentyp, i);
        if (feld->ist_eingebettet && sem_einbettung_hat(speicher, semantik, feld->datentyp, name, tiefe + 1))
        {
            return true;
        }
    }
    return false;
}

// Das eingebettete Feld, über das `name` erreichbar ist; NULL bei eigenem oder unbekanntem Namen
static SEM_datentyp_schablone_eigenschaft_t*
sem_einbettung_schritt(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* datentyp, BIS_text_t name, SPF_spanne_t spanne)
{
    if (datentyp == NULL || sem_einbettung_hat_eigenes(speicher, semantik, datentyp, name))
    {
        return NULL;
    }

    SEM_datentyp_schablone_eigenschaft_t* treffer = NULL;
    for (g32 i = 0; i < sem_einbettung_feld_anzahl(datentyp); ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* feld = sem_einbettung_feld(datentyp, i);
        if (!feld->ist_eingebettet || !sem_einbettung_hat(speicher, semantik, feld->datentyp, name, 1))
        {
            continue;
        }
        if (treffer != NULL)
        {
            spf_diagnostik_melden_fehler_mit(
                speicher, semantik->diagnostik, spanne,
                bis_text("mit: Der Name ist in mehreren eingebetteten Schablonen vorhanden; bitte den vollen Pfad angeben."));
            break;
        }
        treffer = feld;
    }
    return treffer;
}

// Baut den bereits typisierten Zugriff `basis/feld`, ohne `basis` erneut zu analysieren
static SYN_knoten_t*
sem_einbettung_zugriff(
    BIS_speicher_t* speicher, SYN_knoten_t* basis, SEM_datentyp_t* schablone,
    SEM_datentyp_schablone_eigenschaft_t* feld)
{
    SYN_knoten_t* name = syn_ausdruck_bezeichner(speicher, basis->spanne, feld->name);
    SYN_knoten_t* zugriff = syn_ausdruck_eigenschaft(speicher, basis->spanne, basis, name);
    SEM_symbol_t* symbol = (schablone->symbol != NULL && schablone->symbol->zone != NULL)
        ? spf_sem_zone_symbol_suchen(schablone->symbol->zone, feld->name, false)
        : NULL;
    name->symbol = symbol;
    name->datentyp = feld->datentyp;
    zugriff->symbol = symbol;
    zugriff->datentyp = feld->datentyp;
    return zugriff;
}

// Verlängert `basis` um die eingebetteten Felder, bis der Typ `name` selbst besitzt
static SYN_knoten_t*
sem_einbettung_pfad(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* basis, BIS_text_t name, SPF_spanne_t spanne)
{
    for (g32 tiefe = 0; tiefe < SEM_EINBETTUNG_MAX_TIEFE; ++tiefe)
    {
        if (basis == NULL || (basis->symbol != NULL && basis->symbol->art == SYM_DATENTYP))
        {
            break;
        }
        SEM_datentyp_t* schablone = sem_einbettung_schablone(basis->datentyp);
        SEM_datentyp_schablone_eigenschaft_t* feld = sem_einbettung_schritt(speicher, semantik, schablone, name, spanne);
        if (feld == NULL)
        {
            break;
        }
        basis = sem_einbettung_zugriff(speicher, basis, schablone, feld);
    }
    return basis;
}

// Das eingebettete Feld auf dem Weg von `von` zur Basis `zu`
static SEM_datentyp_schablone_eigenschaft_t*
sem_einbettung_weg_zu(SEM_datentyp_t* von, SEM_datentyp_t* zu, g32 tiefe)
{
    if (tiefe > SEM_EINBETTUNG_MAX_TIEFE)
    {
        return NULL;
    }
    for (g32 i = 0; i < sem_einbettung_feld_anzahl(von); ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* feld = sem_einbettung_feld(von, i);
        if (feld->ist_eingebettet &&
            (sem_datentyp_ist_gleich_nominal(feld->datentyp, zu) ||
             sem_einbettung_weg_zu(feld->datentyp, zu, tiefe + 1) != NULL))
        {
            return feld;
        }
    }
    return NULL;
}

// `*Abgeleitet`, wo `*Basis` erwartet wird, wird zu `&(wert/basis)` umgeschrieben (nur Zeiger)
static void
sem_einbettung_anpassen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* erwartet)
{
    if (erwartet == NULL || knoten == NULL || knoten->datentyp == NULL ||
        erwartet->art != SPF_DATENTYP_ART_ZEIGER || erwartet->zeiger.ist_mehrfach ||
        knoten->datentyp->art != SPF_DATENTYP_ART_ZEIGER || knoten->datentyp->zeiger.ist_mehrfach)
    {
        return;
    }

    SEM_datentyp_t* ziel = erwartet->zeiger.basis;
    SEM_datentyp_t* quelle = knoten->datentyp->zeiger.basis;
    if (ziel == NULL || quelle == NULL ||
        ziel->art != SPF_DATENTYP_ART_SCHABLONE || quelle->art != SPF_DATENTYP_ART_SCHABLONE ||
        sem_datentyp_ist_gleich_nominal(ziel, quelle))
    {
        return;
    }

    // Schablonen werden bei Bedarf abgeschlossen; erst danach sind die Einbettungen bekannt
    sem_datentyp_abschließen(speicher, semantik, quelle->symbol, quelle, false);
    if (sem_einbettung_weg_zu(quelle, ziel, 0) == NULL)
    {
        return;
    }

    w32 ist_konst = sem_datentyp_ist_konst(quelle);
    SYN_knoten_t* wert = speicher->Anfordern(speicher, sizeof(SYN_knoten_t));
    *wert = *knoten;

    SEM_datentyp_t* aktuell = quelle;
    while (!sem_datentyp_ist_gleich_nominal(aktuell, ziel))
    {
        SEM_datentyp_schablone_eigenschaft_t* feld = sem_einbettung_weg_zu(aktuell, ziel, 0);
        if (feld == NULL)
        {
            break;
        }
        wert = sem_einbettung_zugriff(speicher, wert, aktuell, feld);
        aktuell = feld->datentyp;
    }

    SYN_knoten_t* adresse = syn_ausdruck_unär(speicher, knoten->spanne, AST_AUSDRUCK_UNÄR_ADRESSE, wert);
    adresse->datentyp = sem_datentyp_zeiger(speicher, ist_konst ? sem_datentyp_mit_konst(speicher, aktuell) : aktuell);
    *knoten = *adresse;
}

// Gruppiert flache Initialisierungen `{ /name = ... }` unter das eingebettete Feld
static void
sem_einbettung_kompositum_gruppieren(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* schablone)
{
    BIS_feld_t alte = knoten->ausdruck->kompositum.eigenschaften;
    g32 anzahl = bis_feld_anzahl(alte);

    w32 nötig = false;
    for (g32 i = 0; i < anzahl && !nötig; ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(alte, i);
        nötig = e->ist_benamt && sem_einbettung_schritt(speicher, semantik, schablone, e->name, e->spanne) != NULL;
    }
    if (!nötig)
    {
        return;
    }

    BIS_Feld(SYN_ausdruck_kompositum_eigenschaft_t) neue =
        bis_feld_zgr(speicher, sizeof(SYN_ausdruck_kompositum_eigenschaft_t));

    // 1. Direkte Einträge übernehmen
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(alte, i);
        if (!e->ist_benamt || sem_einbettung_schritt(speicher, semantik, schablone, e->name, e->spanne) == NULL)
        {
            bis_feld_zgr_hinzufügen(speicher, &neue, e);
        }
    }

    // 2. Flache Einträge in das Kompositum ihres eingebetteten Feldes einsortieren
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(alte, i);
        if (!e->ist_benamt)
        {
            continue;
        }
        SEM_datentyp_schablone_eigenschaft_t* feld =
            sem_einbettung_schritt(speicher, semantik, schablone, e->name, e->spanne);
        if (feld == NULL)
        {
            continue;
        }

        SYN_knoten_t* gruppe = NULL;
        w32 belegt = false;
        for (g32 k = 0; k < bis_feld_anzahl(neue); ++k)
        {
            SYN_ausdruck_kompositum_eigenschaft_t* n = bis_feld_zgr_element(neue, k);
            if (n->ist_benamt && bis_text_ist_gleich(n->name, feld->name))
            {
                belegt = true;
                if (n->ausdruck != NULL && n->ausdruck->art == AST_KNOTEN_AUSDRUCK_KOMPOSITUM &&
                    n->ausdruck->ausdruck->kompositum.ist_benamt)
                {
                    gruppe = n->ausdruck;
                }
                break;
            }
        }

        if (belegt && gruppe == NULL)
        {
            spf_diagnostik_melden_fehler_mit(
                speicher, semantik->diagnostik, e->spanne,
                bis_text("mit: Das eingebettete Feld ist bereits als Ganzes initialisiert."));
            continue;
        }

        if (gruppe == NULL)
        {
            BIS_Feld(SYN_ausdruck_kompositum_eigenschaft_t) innen =
                bis_feld_zgr(speicher, sizeof(SYN_ausdruck_kompositum_eigenschaft_t));
            gruppe = syn_ausdruck_kompositum(speicher, e->spanne, innen, true, NULL);
            SYN_ausdruck_kompositum_eigenschaft_t* eintrag =
                syn_ausdruck_kompositum_eigenschaft(speicher, e->spanne, feld->name, gruppe, true);
            bis_feld_zgr_hinzufügen(speicher, &neue, eintrag);
        }
        bis_feld_zgr_hinzufügen(speicher, &gruppe->ausdruck->kompositum.eigenschaften, e);
    }

    knoten->ausdruck->kompositum.eigenschaften = neue;
}

// Sammelt Feldnamen und Basistypen der gesamten Einbettung und meldet Dopplungen
static void
sem_einbettung_felder_prüfen(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* datentyp,
    BIS_tabelle_t* namen, BIS_tabelle_t* typen, SPF_spanne_t spanne, g32 tiefe)
{
    if (tiefe > SEM_EINBETTUNG_MAX_TIEFE)
    {
        return;
    }
    for (g32 i = 0; i < sem_einbettung_feld_anzahl(datentyp); ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* feld = sem_einbettung_feld(datentyp, i);
        if (bis_tabelle_enthält(namen, feld->name))
        {
            spf_diagnostik_melden_fehler_eigenschaft_bereits_vorhanden(
                speicher, semantik->diagnostik, spanne, feld->name);
            continue;
        }
        bis_tabelle_setzen(speicher, namen, feld->name, feld);

        if (feld->ist_eingebettet && feld->datentyp->symbol != NULL)
        {
            if (bis_tabelle_enthält(typen, feld->datentyp->symbol->name))
            {
                spf_diagnostik_melden_fehler_mit(
                    speicher, semantik->diagnostik, spanne,
                    bis_text("mit: Dieselbe Schablone ist mehrfach eingebettet."));
                continue;
            }
            bis_tabelle_setzen(speicher, typen, feld->datentyp->symbol->name, feld);
            sem_einbettung_felder_prüfen(speicher, semantik, feld->datentyp, namen, typen, spanne, tiefe + 1);
        }
    }
}

static void
sem_einbettung_prüfen(BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* datentyp, SPF_spanne_t spanne)
{
    w32 hat_einbettung = false;
    for (g32 i = 0; i < sem_einbettung_feld_anzahl(datentyp); ++i)
    {
        hat_einbettung = hat_einbettung || sem_einbettung_feld(datentyp, i)->ist_eingebettet;
    }
    if (!hat_einbettung)
    {
        return;
    }

    BIS_tabelle_t* namen = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, namen, 32);
    BIS_tabelle_t* typen = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, typen, 16);
    sem_einbettung_felder_prüfen(speicher, semantik, datentyp, namen, typen, spanne, 0);
}

// Sammelt die Instanzmethoden eines Typs und seiner Basen
static void
sem_einbettung_methoden_sammeln(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_datentyp_t* datentyp,
    BIS_tabelle_t* gesehen, BIS_Feld(BIS_text_t)* namen, g32 tiefe)
{
    if (tiefe > SEM_EINBETTUNG_MAX_TIEFE)
    {
        return;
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
            if (methode->ist_methode && !bis_tabelle_enthält(gesehen, methode->name))
            {
                bis_tabelle_setzen(speicher, gesehen, methode->name, methode);
                bis_feld_zgr_hinzufügen(speicher, namen, &methode->name);
            }
        }
    }
    for (g32 i = 0; i < sem_einbettung_feld_anzahl(datentyp); ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* feld = sem_einbettung_feld(datentyp, i);
        if (feld->ist_eingebettet)
        {
            sem_einbettung_methoden_sammeln(speicher, semantik, feld->datentyp, gesehen, namen, tiefe + 1);
        }
    }
}

static w32
sem_einbettung_hat_feld(SEM_datentyp_t* datentyp, BIS_text_t name, g32 tiefe)
{
    if (tiefe > SEM_EINBETTUNG_MAX_TIEFE)
    {
        return false;
    }
    for (g32 i = 0; i < sem_einbettung_feld_anzahl(datentyp); ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* feld = sem_einbettung_feld(datentyp, i);
        if (bis_text_ist_gleich(feld->name, name) ||
            (feld->ist_eingebettet && sem_einbettung_hat_feld(feld->datentyp, name, tiefe + 1)))
        {
            return true;
        }
    }
    return false;
}

// Nach der Vorbereitung der impl-Blöcke: Methodennamen dürfen weder zwischen zwei Basen
// (ohne eigene Methode) noch mit Feldnamen kollidieren
static void
sem_einbettung_alle_methoden_prüfen(BIS_speicher_t* speicher, SEM_t* semantik)
{
    g32 anzahl = bis_feld_anzahl(semantik->global->symbole);
    for (g32 s = 0; s < anzahl; ++s)
    {
        SEM_symbol_t* symbol = bis_feld_zgr_element(semantik->global->symbole, s);
        SEM_datentyp_t* datentyp = symbol->datentyp;
        if (symbol->art != SYM_DATENTYP || datentyp == NULL || datentyp->art != SPF_DATENTYP_ART_SCHABLONE ||
            datentyp->ist_generisch_vorlage || datentyp->symbol == NULL || datentyp->deklaration == NULL ||
            symbol->ist_mit_alias)
        {
            continue;
        }
        sem_datentyp_abschließen(speicher, semantik, datentyp->symbol, datentyp, false);

        BIS_tabelle_t* von_basen = bis_tabelle_erstellen(speicher);
        bis_tabelle_init(speicher, von_basen, 32);
        for (g32 i = 0; i < sem_einbettung_feld_anzahl(datentyp); ++i)
        {
            SEM_datentyp_schablone_eigenschaft_t* feld = sem_einbettung_feld(datentyp, i);
            if (!feld->ist_eingebettet)
            {
                continue;
            }

            BIS_tabelle_t* gesehen = bis_tabelle_erstellen(speicher);
            bis_tabelle_init(speicher, gesehen, 16);
            BIS_Feld(BIS_text_t) namen = bis_feld_zgr(speicher, sizeof(BIS_text_t));
            sem_einbettung_methoden_sammeln(speicher, semantik, feld->datentyp, gesehen, &namen, 0);

            for (g32 n = 0; n < bis_feld_anzahl(namen); ++n)
            {
                BIS_text_t name = *(BIS_text_t*)bis_feld_zgr_element(namen, n);
                w32 mehrdeutig = false;
                SEM_impl_methode_t* eigene = sem_methode_für_typ_suchen(
                    speicher, semantik, datentyp, name, NULL, NULL, &mehrdeutig);
                if (sem_einbettung_hat_feld(datentyp, name, 0))
                {
                    sem_mit_fehler(speicher, semantik, datentyp->deklaration->spanne,
                        "mit: '%.*s' ist sowohl Feld als auch Methode einer eingebetteten Schablone.", name);
                }
                else if (eigene == NULL && !mehrdeutig)
                {
                    if (bis_tabelle_enthält(von_basen, name))
                    {
                        sem_mit_fehler(speicher, semantik, datentyp->deklaration->spanne,
                            "mit: Methode '%.*s' kommt aus mehreren eingebetteten Schablonen.", name);
                    }
                    bis_tabelle_setzen(speicher, von_basen, name, feld);
                }
            }
        }
    }
}
