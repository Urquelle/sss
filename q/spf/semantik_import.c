// Typparameter von Modulen (k/module-parameters.md): `#parameter (Element | typ | Gleich = G32)` im Modul und
// `#import "…" { /Element = Punkt }` beim Importeur.
//
// Ein übergebener Typ ist im Modul derselbe wie beim Importeur. Er muss samt seinen `impl` feststehen, bevor das
// Modul analysiert wird; Importe mit Typargumenten laufen deshalb erst nach der Registrierung der eigenen
// Deklarationen. Welche davon ein Typ braucht, bestimmen die Namen in ihren Gliedern (wie in bedingt.c), ohne die
// Rümpfe von Methoden: die werden ohnehin erst später geprüft und dürfen das Modul benutzen.
//
// Wird von semantik.c eingebunden.

static w32 bed_deklariert(SYN_knoten_t* knoten, BIS_text_t name);
static void sem_import_registrieren(SPF_schöpfer_t* schöpfer, SEM_t* semantik, SYN_knoten_t* anweisung);

static void
sem_import_melden(
    BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, BIS_text_t text,
    SPF_diagnostik_schwere_e schwere)
{
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne,
        spf_fehler_mit_schwere(speicher, text, SPF_FEHLER_KENNUNG_MODULPARAMETER, schwere));
}

// --- Was ein Typ braucht ------------------------------------------------------------------------

typedef struct SEM_bedarf_t
{
    SEM_t* semantik;
    BIS_SegmentFeld(BIS_text_t) namen;
    BIS_SegmentFeld(SYN_knoten_t*) elemente; // Deklarationen der Dateiebene
    w32 nur_fragen;     // nichts importieren, nur `braucht_späten` setzen
    w32 braucht_späten;
    w32 zyklus;         // etwas davon kommt aus einem Import, der gerade darauf wartet
    w32 unbekannt;      // ein Name, den vielleicht ein gerade laufender Import ohne eigenen Namen liefert
} SEM_bedarf_t;

static void sem_späten_import_ausführen(SEM_t* semantik, SEM_später_import_t* import);
static void sem_bedarf_sammeln(SEM_bedarf_t* b, const SPF_syntax_t* datei, g32 anfang, g32 ende);

static SPF_glied_t*
sem_glied(const SPF_syntax_t* datei, g32 i)
{
    return i >= 0 && i < bis_feld_anzahl(datei->glieder) ? bis_feld_zgr_element(datei->glieder, i) : NULL;
}

static w32
sem_glied_ist(const SPF_syntax_t* datei, g32 i, g32 art)
{
    const SPF_glied_t* g = sem_glied(datei, i);
    return g != NULL && (g32)g->art == art;
}

static w32
sem_ist_schlüsselwort(BIS_text_t name)
{
#define SEM_SCHLÜSSELWORT_VERGLEICH(NAME, WORT, KATEGORIE, DIREKTIVE) \
    if (bis_text_ist_gleich(name, bis_text(WORT))) return true;
    SPF_SCHLÜSSELWÖRTER(SEM_SCHLÜSSELWORT_VERGLEICH)
#undef SEM_SCHLÜSSELWORT_VERGLEICH
    return false;
}

static void
sem_bedarf_element(SEM_bedarf_t* b, SYN_knoten_t* knoten)
{
    for (n64 i = 0; i < bis_sf_anzahl(&b->elemente); ++i)
    {
        if (bis_sf_wert(&b->elemente, i) == knoten)
        {
            return;
        }
    }
    bis_sf_hinzufügen(b->semantik->schöpfer->pspeicher, &b->elemente, knoten);
    SYN_knoten_t* dekl = knoten->anweisung->deklaration.deklaration;
    // Der Wert einer Konstanten steht schon fest, ebenso ein übergebener Typ
    if (dekl->art != AST_KNOTEN_DEKLARATION_KONSTANTE && !dekl->deklaration->parameter_gesetzt
        && knoten->herkunft != NULL)
    {
        sem_bedarf_sammeln(b, knoten->herkunft, knoten->glied_anfang, knoten->glied_ende);
    }
}

static void
sem_bedarf_name(SEM_bedarf_t* b, BIS_text_t name)
{
    SEM_t* semantik = b->semantik;
    if (sem_ist_schlüsselwort(name) || spf_sem_zone_symbol_suchen(semantik->system, name, false) != NULL)
    {
        return;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&b->namen); ++i)
    {
        BIS_text_t vorhanden = bis_sf_wert(&b->namen, i);
        if (bis_text_ist_gleich(vorhanden, name))
        {
            return;
        }
    }
    bis_sf_hinzufügen(semantik->schöpfer->pspeicher, &b->namen, name);

    for (n64 i = 0; i < bis_sf_anzahl(&semantik->späte_importe); ++i)
    {
        SEM_später_import_t* import = bis_sf_element(&semantik->späte_importe, i);
        if (bis_text_ist_gleich(import->name, name))
        {
            b->braucht_späten = b->braucht_späten || !import->fertig;
            b->zyklus = b->zyklus || import->läuft;
            if (!b->nur_fragen)
            {
                sem_späten_import_ausführen(semantik, import);
            }
            return;
        }
    }

    w32 gefunden = false;
    BIS_Feld(SYN_knoten_t*) anweisungen = semantik->asb->anweisungen;
    for (g32 i = 0; i < bis_feld_anzahl(anweisungen); ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(anweisungen, i);
        if (bed_deklariert(k, name))
        {
            gefunden = true;
            sem_bedarf_element(b, k);
        }
    }
    if (gefunden || spf_sem_zone_symbol_suchen(semantik->global, name, false) != NULL)
    {
        return;
    }

    // Vielleicht bringt ihn ein Import ohne eigenen Namen mit
    for (n64 i = 0; i < bis_sf_anzahl(&semantik->späte_importe); ++i)
    {
        SEM_später_import_t* import = bis_sf_element(&semantik->späte_importe, i);
        if (import->name.größe > 0 || import->fertig)
        {
            continue;
        }
        b->braucht_späten = true;
        if (import->läuft)
        {
            b->unbekannt = true;
        }
        else if (!b->nur_fragen)
        {
            sem_späten_import_ausführen(semantik, import);
        }
    }
}

static void
sem_bedarf_sammeln(SEM_bedarf_t* b, const SPF_syntax_t* datei, g32 anfang, g32 ende)
{
    g32 klammern = 0;
    g32 signatur = -1; // Klammertiefe der Signatur hinter `|| (`, deren Rumpf nicht zählt
    for (g32 i = anfang; i < ende && sem_glied(datei, i) != NULL; ++i)
    {
        const SPF_glied_t* g = sem_glied(datei, i);
        switch (g->art)
        {
            case SPF_GLIED_RKLAMMER_AUF: klammern += 1; continue;
            case SPF_GLIED_RKLAMMER_ZU: klammern -= 1; continue;
            case SPF_GLIED_BALKEN:
            {
                if (sem_glied_ist(datei, i + 1, SPF_GLIED_BALKEN)
                    && sem_glied_ist(datei, i + 2, SPF_GLIED_RKLAMMER_AUF))
                {
                    signatur = klammern;
                }
                continue;
            }
            case SPF_GLIED_PUNKT:
            {
                signatur = signatur == klammern ? -1 : signatur;
                continue;
            }
            case SPF_GLIED_GKLAMMER_AUF:
            {
                if (signatur != klammern)
                {
                    continue;
                }
                signatur = -1;
                g32 tiefe = 0;
                for (; i < ende && sem_glied(datei, i) != NULL; ++i)
                {
                    tiefe += sem_glied_ist(datei, i, SPF_GLIED_GKLAMMER_AUF) ? 1
                           : sem_glied_ist(datei, i, SPF_GLIED_GKLAMMER_ZU) ? -1 : 0;
                    if (tiefe == 0)
                    {
                        break;
                    }
                }
                continue;
            }
            case SPF_GLIED_BEZEICHNER: break;
            default: continue;
        }
        // Keine Namen der Dateiebene: was hinter '/' steht, `?T` und alles, was `name | Typ` erst einführt
        w32 eingeführt = sem_glied_ist(datei, i + 1, SPF_GLIED_BALKEN)
            && (!sem_glied_ist(datei, i + 2, SPF_GLIED_BALKEN) || sem_glied_ist(datei, i + 3, SPF_GLIED_ZUWEISUNG));
        if (!eingeführt && !sem_glied_ist(datei, i - 1, SPF_GLIED_PISA)
            && !sem_glied_ist(datei, i - 1, SPF_GLIED_FRAGEZEICHEN))
        {
            sem_bedarf_name(b, g->text);
        }
    }
}

static SEM_bedarf_t
sem_bedarf(SEM_t* semantik, w32 nur_fragen)
{
    SEM_bedarf_t erg = { .semantik = semantik, .nur_fragen = nur_fragen };
    bis_sf_init(&erg.namen);
    bis_sf_init(&erg.elemente);
    return erg;
}

// Wartet die Deklaration auf einen späten Import?
static w32
sem_braucht_späten_import(SEM_t* semantik, const SYN_knoten_t* dekl)
{
    if (bis_sf_anzahl(&semantik->späte_importe) == 0)
    {
        return false;
    }
    BIS_Feld(SYN_knoten_t*) anweisungen = semantik->asb->anweisungen;
    for (g32 i = 0; i < bis_feld_anzahl(anweisungen); ++i)
    {
        const SYN_knoten_t* k = bis_feld_zgr_element(anweisungen, i);
        // Die Liste der `#umgebung`-Felder hält Kopien der Knoten
        if (k->art == AST_KNOTEN_ANWEISUNG_DEKLARATION && k->herkunft != NULL
            && k->anweisung->deklaration.deklaration->deklaration == dekl->deklaration)
        {
            SEM_bedarf_t b = sem_bedarf(semantik, true);
            sem_bedarf_sammeln(&b, k->herkunft, k->glied_anfang, k->glied_ende);
            return b.braucht_späten;
        }
    }
    return false;
}

// Wie die Pässe 2a und 2b, aber nur für die gesammelten Deklarationen; jene überspringen sie dann
static void
sem_bedarf_vorbereiten(SEM_bedarf_t* b)
{
    SEM_t* semantik = b->semantik;
    BIS_speicher_t* speicher = semantik->schöpfer->pspeicher;
    n64 anzahl = bis_sf_anzahl(&b->elemente);
    for (n64 i = 0; i < anzahl; ++i)
    {
        sem_vertrag_oder_alias_vorbereiten(
            speicher, semantik, bis_sf_wert(&b->elemente, i)->anweisung->deklaration.deklaration);
    }
    for (n64 i = 0; i < anzahl; ++i)
    {
        SYN_knoten_t* dekl = bis_sf_wert(&b->elemente, i)->anweisung->deklaration.deklaration;
        if (dekl->art == AST_KNOTEN_DEKLARATION_ROUTINE && dekl->deklaration->symbol != NULL
            && bis_feld_anzahl(dekl->deklaration->generik_parameter) == 0)
        {
            sem_routine_signatur_vorbereiten(speicher, semantik, dekl->deklaration->symbol, dekl);
        }
    }
    for (n64 i = 0; i < anzahl; ++i)
    {
        SYN_knoten_t* dekl = bis_sf_wert(&b->elemente, i)->anweisung->deklaration.deklaration;
        for (n64 k = 0; dekl->art == AST_KNOTEN_DEKLARATION_IMPL && k < bis_sf_anzahl(&semantik->impls); ++k)
        {
            SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, k);
            if (imp->deklaration == dekl && !imp->ist_generisch_vorlage)
            {
                sem_impl_eintrag_vorbereiten(speicher, semantik, imp, NULL);
            }
        }
    }
}

// --- Späte Importe ------------------------------------------------------------------------------

static SYN_knoten_t*
sem_import_argumente(const SYN_knoten_t* anweisung)
{
    if (anweisung->art == AST_KNOTEN_ANWEISUNG_IMPORT)
    {
        return anweisung->anweisung->import.argumente;
    }
    return SynAusdr_Import(SynDekl_Import(anweisung->anweisung->deklaration.deklaration).ausdruck).argumente;
}

// Übergibt der Import Typen? Dann wird er vorgemerkt
static w32
sem_späten_import_vormerken(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* anweisung)
{
    SYN_knoten_t* argumente = sem_import_argumente(anweisung);
    w32 spät = false;
    for (g32 i = 0; argumente != NULL && i < bis_feld_anzahl(argumente->ausdruck->kompositum.eigenschaften); ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e =
            bis_feld_zgr_element(argumente->ausdruck->kompositum.eigenschaften, i);
        spät = spät || e->ist_typ;
    }
    if (!spät)
    {
        return false;
    }
    SEM_später_import_t neu = { .anweisung = anweisung, .argumente = argumente, .name = bis_text("") };
    if (anweisung->art == AST_KNOTEN_ANWEISUNG_DEKLARATION)
    {
        SYN_knoten_t* dekl = anweisung->anweisung->deklaration.deklaration;
        SYN_knoten_t* name = bis_feld_zgr_element(dekl->deklaration->namen, 0);
        if (name != NULL && name->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
        {
            neu.name = SynAusdr_Text(name).wert;
        }
    }
    bis_sf_hinzufügen(speicher, &semantik->späte_importe, neu);
    return true;
}

// Der erste Name hinter `mit`, sonst leer
static BIS_text_t
sem_mit_erster_name(const SYN_knoten_t* knoten)
{
    const SYN_knoten_t* ziel = knoten->anweisung->mit.ziel;
    while (ziel != NULL && ziel->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT)
    {
        ziel = ziel->ausdruck->eigenschaft.basis;
    }
    return ziel != NULL && ziel->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER
        ? ziel->ausdruck->bezeichner.wert : bis_text("");
}

// `mit L.` auf Dateiebene; wartet `L` noch auf seinen Import, folgt es direkt danach
static void
sem_globale_mit_registrieren(BIS_speicher_t* speicher, SEM_t* semantik)
{
    g32 anzahl = bis_feld_anzahl(semantik->asb->anweisungen);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        if (anweisung->art != AST_KNOTEN_ANWEISUNG_MIT || anweisung->anweisung->mit.erledigt)
        {
            continue;
        }
        w32 warten = false;
        BIS_text_t name = sem_mit_erster_name(anweisung);
        for (n64 k = 0; k < bis_sf_anzahl(&semantik->späte_importe); ++k)
        {
            const SEM_später_import_t* import = bis_sf_element(&semantik->späte_importe, k);
            warten = warten || (!import->fertig && (bis_text_ist_gleich(import->name, name)
                || (import->name.größe == 0 && spf_sem_zone_symbol_suchen(semantik->global, name, true) == NULL)));
        }
        // Typen folgen in `sem_globale_mit_typen_registrieren`
        if (!warten && sem_mit_typ_suchen(semantik, anweisung->anweisung->mit.ziel) == NULL)
        {
            anweisung->anweisung->mit.erledigt = true;
            sem_mit_analysieren(speicher, semantik, anweisung, true, SEM_MIT_ALLES);
        }
    }
}

// `mit Farbe.` auf Dateiebene, in zwei Durchgängen (SEM_mit_stufe_e)
static void
sem_globale_mit_typen_registrieren(BIS_speicher_t* speicher, SEM_t* semantik, SEM_mit_stufe_e stufe)
{
    for (g32 i = 0; i < bis_feld_anzahl(semantik->asb->anweisungen); ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        if (anweisung->art == AST_KNOTEN_ANWEISUNG_MIT && !anweisung->anweisung->mit.erledigt)
        {
            anweisung->anweisung->mit.erledigt = stufe == SEM_MIT_NACH_FÄLLEN;
            sem_mit_analysieren(speicher, semantik, anweisung, true, stufe);
        }
    }
}

static void
sem_späten_import_zyklus_melden(SEM_t* semantik, SEM_später_import_t* import)
{
    if (!import->zyklus)
    {
        BIS_speicher_t* speicher = semantik->schöpfer->pspeicher;
        BIS_text_t text = sem_texte_verbinden(
            speicher, bis_text("Zyklus: ein hier übergebener Typ braucht selbst etwas aus »"), import->name);
        sem_import_melden(speicher, semantik->diagnostik, import->argumente->spanne,
            sem_texte_verbinden(speicher, text, bis_text("«, dem Modul, das ihn erst bekommt.")),
            SPF_DIAGNOSTIK_SCHWERE_FEHLER);
    }
    import->zyklus = true;
}

static void
sem_späten_import_ausführen(SEM_t* semantik, SEM_später_import_t* import)
{
    SPF_schöpfer_t* schöpfer = semantik->schöpfer;
    BIS_speicher_t* speicher = schöpfer->pspeicher;
    BIS_feld_t liste = import->argumente->ausdruck->kompositum.eigenschaften;
    if (import->fertig)
    {
        return;
    }
    if (import->läuft)
    {
        sem_späten_import_zyklus_melden(semantik, import);
        return;
    }
    import->läuft = true;

    g32 meldungen = bis_feld_anzahl(semantik->diagnostik->meldungen);
    SEM_bedarf_t b = sem_bedarf(semantik, false);
    for (g32 i = 0; i < bis_feld_anzahl(liste); ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(liste, i);
        if (e->ist_typ)
        {
            sem_bedarf_sammeln(&b, import->argumente->herkunft, e->glied_anfang, e->glied_ende);
        }
    }

    b.zyklus = b.zyklus || import->zyklus;
    // Im Kreis bleibt es bei den Standardtypen, damit wenigstens der Name des Moduls bekannt ist
    for (g32 i = 0; i < bis_feld_anzahl(liste) && !b.zyklus; ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(liste, i);
        if (!e->ist_typ)
        {
            continue;
        }
        SYN_knoten_t* spez = sem_ausdruck_als_typ(speicher, syn_knoten_klonen(speicher, e->ausdruck));
        if (spez == NULL)
        {
            sem_import_melden(speicher, semantik->diagnostik, e->spanne,
                bis_text("Dieser Parameter ist ein Typ: erwartet wird '/Name = Typ'."),
                SPF_DIAGNOSTIK_SCHWERE_FEHLER);
            continue;
        }
        SEM_datentyp_t* typ = sem_spezifizierung_analysieren(speicher, semantik, spez);
        if (Datentyp_Gültig(typ))
        {
            sem_datentyp_abschließen(speicher, semantik, typ->symbol, typ, false);
            e->typ = typ;
        }
    }
    if (!b.zyklus)
    {
        sem_bedarf_vorbereiten(&b);
        if (b.unbekannt && bis_feld_anzahl(semantik->diagnostik->meldungen) > meldungen)
        {
            sem_import_melden(speicher, semantik->diagnostik, import->argumente->spanne,
                bis_text("Ein hier übergebener Typ kann keine Namen aus diesem #import verwenden."),
                SPF_DIAGNOSTIK_SCHWERE_HINWEIS);
        }
    }

    w32 wurzel = spf_modul_wurzel_import_beginnen(schöpfer, semantik->asb->dateiname);
    sem_import_registrieren(schöpfer, semantik, import->anweisung);
    if (wurzel)
    {
        spf_modul_wurzel_import_beenden(schöpfer);
    }
    import->läuft = false;
    import->fertig = true;
    sem_globale_mit_registrieren(speicher, semantik);
}

// --- Übergebene Typen im Modul ------------------------------------------------------------------

typedef struct SEM_erreichbar_t
{
    BIS_speicher_t* speicher;
    BIS_tabelle_t* bekannt;
    w32 neu; // seit der letzten Runde kam etwas dazu
} SEM_erreichbar_t;

static BIS_text_t
sem_adresse_als_text(BIS_speicher_t* speicher, const void* adresse)
{
    char puffer[32];
    int n = snprintf(puffer, sizeof(puffer), "%p", adresse);
    return sem_text_kopieren(speicher, puffer, (g64)n);
}

static void sem_erreichbar_merken(SEM_erreichbar_t* e, SEM_datentyp_t* dt);

static void
sem_erreichbar_liste(SEM_erreichbar_t* e, BIS_Feld(SEM_datentyp_t*) liste)
{
    for (g32 i = 0; i < bis_feld_anzahl(liste); ++i)
    {
        sem_erreichbar_merken(e, *(SEM_datentyp_t**)bis_feld_zgr_element(liste, i));
    }
}

// Alle benannten Typen, zu denen ein Wert von `dt` führt
static void
sem_erreichbar_merken(SEM_erreichbar_t* e, SEM_datentyp_t* dt)
{
    while (dt != NULL && (dt->art == SPF_DATENTYP_ART_ZEIGER || dt->art == SPF_DATENTYP_ART_FELD))
    {
        dt = dt->art == SPF_DATENTYP_ART_ZEIGER ? dt->zeiger.basis : dt->feld.basis;
    }
    if (dt == NULL || dt->ist_generisch_vorlage || (dt->merkmale & SPF_DATENTYP_MERKMAL_INTRINSISCH) != 0)
    {
        return;
    }
    BIS_text_t schlüssel = sem_adresse_als_text(e->speicher, dt);
    if (bis_tabelle_suchen(e->bekannt, schlüssel) != NULL)
    {
        return;
    }
    bis_tabelle_setzen(e->speicher, e->bekannt, schlüssel, dt);
    e->neu = true;

    switch (dt->art)
    {
        case SPF_DATENTYP_ART_SCHABLONE:
        case SPF_DATENTYP_ART_VEREINIGUNG:
            for (g32 i = 0; i < bis_feld_anzahl(dt->schablone.eigenschaften); ++i)
            {
                SEM_datentyp_schablone_eigenschaft_t* feld = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
                sem_erreichbar_merken(e, feld->datentyp);
            }
            break;
        case SPF_DATENTYP_ART_VARIANTE:
            for (g32 i = 0; i < bis_feld_anzahl(dt->variante.einträge); ++i)
            {
                SEM_datentyp_variante_eintrag_t* fall = bis_feld_zgr_element(dt->variante.einträge, i);
                sem_erreichbar_merken(e, fall->einzel_typ);
                sem_erreichbar_merken(e, fall->felder_schablone);
                sem_erreichbar_liste(e, fall->tupel_typen);
            }
            break;
        case SPF_DATENTYP_ART_ROUTINE:
            sem_erreichbar_liste(e, dt->routine.parameter);
            sem_erreichbar_liste(e, dt->routine.rückgaben);
            break;
        default: break;
    }
    if (dt->generik_vorlage != NULL)
    {
        sem_erreichbar_liste(e, dt->generik_typ_args);
    }
}

// Steht der `impl` im selben Programm oder Modul wie sein Zieltyp?
static w32
sem_impl_gehört_zum_typ(const SEM_impl_eintrag_t* imp)
{
    const SEM_datentyp_t* typ = imp->ziel_typ->generik_vorlage != NULL
        ? imp->ziel_typ->generik_vorlage : imp->ziel_typ;
    return typ->modul_zone != NULL && typ->modul_zone == imp->modul_zone;
}

// Die `impl` der übergebenen Typen und aller Typen, zu denen sie führen: das Modul importiert deren Datei
// nicht. Nur die, die beim Typ selbst stehen: alle anderen stehen beim Vertrag, und den muss das Modul kennen,
// um etwas damit anzufangen. Geprüft und übersetzt werden die Methoden dort, wo sie stehen.
static void
sem_typgeber_impls_übernehmen(BIS_speicher_t* speicher, SEM_t* semantik)
{
    SEM_t* geber = semantik->typgeber;
    BIS_Feld(SYN_knoten_t*) anweisungen = semantik->asb->anweisungen;
    SEM_erreichbar_t e = { .speicher = speicher, .bekannt = bis_tabelle_erstellen(speicher) };
    bis_tabelle_init(speicher, e.bekannt, 64);
    for (g32 i = 0; i < bis_feld_anzahl(anweisungen); ++i)
    {
        SYN_knoten_t* dekl = sem_selbst_deklaration(bis_feld_zgr_element(anweisungen, i));
        if (dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_TYP_ALIAS && dekl->deklaration->parameter_gesetzt)
        {
            sem_erreichbar_merken(&e, dekl->deklaration->parameter_typ);
        }
    }

    BIS_tabelle_t* erledigt = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, erledigt, 64);
    do
    {
        e.neu = false;
        for (n64 i = 0; i < bis_sf_anzahl(&geber->impls); ++i)
        {
            SEM_impl_eintrag_t* imp = bis_sf_element(&geber->impls, i);
            if (imp->ist_generisch_vorlage || imp->verworfen || !imp->ist_vorbereitet || imp->ziel_typ == NULL
                || !sem_impl_gehört_zum_typ(imp))
            {
                continue;
            }
            BIS_text_t schlüssel = sem_adresse_als_text(speicher, imp);
            if (bis_tabelle_suchen(erledigt, schlüssel) != NULL
                || bis_tabelle_suchen(e.bekannt, sem_adresse_als_text(speicher, imp->ziel_typ)) == NULL)
            {
                continue;
            }
            bis_tabelle_setzen(speicher, erledigt, schlüssel, imp);
            for (n64 m = 0; m < bis_sf_anzahl(&imp->methoden); ++m)
            {
                SEM_impl_methode_t* methode = bis_sf_element(&imp->methoden, m);
                sem_erreichbar_merken(&e, methode->symbol->datentyp);
            }
            for (n64 a = 0; a < bis_sf_anzahl(&imp->assoziierte_typen); ++a)
            {
                SEM_impl_assoz_typ_t* assoziiert = bis_sf_element(&imp->assoziierte_typen, a);
                sem_erreichbar_merken(&e, assoziiert->datentyp);
            }
            if (sem_impl_vorhanden(semantik, imp))
            {
                continue;
            }
            SEM_impl_eintrag_t* neu = bis_sf_anfügen(speicher, &semantik->impls);
            *neu = *imp;
            neu->ist_analysiert = true;
            neu->rumpf_ausstehend = false;
            neu->super_geprüft = true;
            // Im Teilprogramm einer Bedingung fehlen die Rümpfe: der Importeur prüft sie erst später. Ruft sie eine,
            // baut bedingt_geber.c ihn samt Rümpfen auf
            neu->nur_signatur = imp->nur_signatur || (semantik->ist_teilprogramm && !geber->rümpfe_geprüft);
        }
    }
    while (e.neu);
}

// --- Schranken ----------------------------------------------------------------------------------

// Der Syntaxbaum des Programms oder Moduls mit dieser Dateiebene
static SYN_asb_t*
sem_asb_zu_zone(SEM_t* semantik, const SEM_zone_t* zone)
{
    for (SEM_t* s = semantik; s != NULL; s = s->typgeber)
    {
        if (s->global == zone)
        {
            return s->asb;
        }
    }
    SPF_modul_speicher_t* ms = semantik->schöpfer->module;
    for (n64 i = 0; ms != NULL && i < bis_sf_anzahl(&ms->module); ++i)
    {
        SPF_modul_t* modul = bis_sf_element(&ms->module, i);
        if (modul->zone == zone)
        {
            return modul->asb;
        }
    }
    return NULL;
}

// Das `#lade`, mit dem `asb` die Datei `pfad` einbindet, auch über andere Dateien
static w32
sem_lade_stelle_suchen(SEM_t* semantik, const SYN_asb_t* asb, BIS_text_t pfad, SPF_spanne_t* stelle)
{
    const SPF_syntax_t* letzte = NULL;
    for (g32 i = 0; asb != NULL && i < bis_feld_anzahl(asb->anweisungen); ++i)
    {
        const SYN_knoten_t* anweisung = bis_feld_zgr_element(asb->anweisungen, i);
        const SPF_syntax_t* datei = anweisung->herkunft;
        if (datei == NULL || datei == letzte)
        {
            continue;
        }
        letzte = datei;
        for (g32 k = 0; sem_glied(datei, k) != NULL; ++k)
        {
            const SPF_glied_t* text = sem_glied(datei, k + 2);
            if (!sem_glied_ist(datei, k, SPF_GLIED_RAUTE) || !sem_glied_ist(datei, k + 1, SPF_GLIED_BEZEICHNER)
                || !bis_text_ist_gleich(sem_glied(datei, k + 1)->text, bis_text(SCHLÜSSELWORT_LADE))
                || text == NULL || text->art != SPF_GLIED_TEXT)
            {
                continue;
            }
            // Die Bibliothek liegt woanders als neben der Datei: dort zählt das Ende des Pfads
            BIS_text_t ziel = spf_modul_pfad_auflösen(semantik->schöpfer, datei->quelle, text->text);
            w32 am_ende = pfad.größe > text->text.größe && text->text.größe > 0
                && pfad.daten[pfad.größe - text->text.größe - 1] == '/'
                && memcmp(pfad.daten + pfad.größe - text->text.größe, text->text.daten, (size_t)text->text.größe) == 0;
            if (bis_text_ist_gleich(ziel, pfad) || am_ende)
            {
                *stelle = spf_spanne_bereich(sem_glied(datei, k)->spanne, text->spanne);
                return true;
            }
        }
    }
    return false;
}

// Erfüllt `typ` einen Vertrag, der an derselben Stelle steht, aber aus einer anderen Einbindung stammt?
static SEM_datentyp_t*
sem_vertrag_aus_anderer_einbindung(SEM_t* semantik, SEM_datentyp_t* typ, const SEM_datentyp_t* vertrag)
{
    for (n64 i = 0; vertrag->deklaration != NULL && i < bis_sf_anzahl(&semantik->impls); ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, i);
        SEM_datentyp_t* v = imp->vertrag_typ;
        if (v != NULL && v != vertrag && v->deklaration != NULL && imp->ziel_typ != NULL
            && v->modul_zone != vertrag->modul_zone && sem_datentyp_ist_gleich_nominal(imp->ziel_typ, typ)
            && v->deklaration->spanne.von.versatz == vertrag->deklaration->spanne.von.versatz
            && bis_text_ist_gleich(
                spf_stelle_datei(&v->deklaration->spanne.von), spf_stelle_datei(&vertrag->deklaration->spanne.von)))
        {
            return v;
        }
    }
    return NULL;
}

// Meldet, dass `typ` die Schranke `vertrag` verletzt. `sonst`: der Text, wenn er den Vertrag einfach nicht
// erfüllt; stammt derselbe Vertrag aus zwei Einbindungen, nennt die Meldung beide
static void
sem_schranke_melden(
    BIS_speicher_t* speicher, SEM_t* semantik, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne,
    SEM_datentyp_t* typ, SEM_datentyp_t* vertrag, BIS_text_t sonst)
{
    SEM_datentyp_t* anderer = sem_vertrag_aus_anderer_einbindung(semantik, typ, vertrag);
    if (anderer == NULL && sem_erbe_hindernis_melden(speicher, semantik, diagnostik, spanne, typ, vertrag))
    {
        return;
    }
    if (anderer == NULL)
    {
        spf_diagnostik_melden_fehler_generik(speicher, diagnostik, spanne, sonst);
        return;
    }

    BIS_text_t pfad = spf_stelle_datei(&vertrag->deklaration->spanne.von);
    SYN_asb_t* einheiten[2] = {
        sem_asb_zu_zone(semantik, anderer->modul_zone), sem_asb_zu_zone(semantik, vertrag->modul_zone) };
    SPF_spanne_t stellen[2] = {0};
    w32 geladen[2] = {0};
    for (g32 i = 0; i < 2; ++i)
    {
        geladen[i] = sem_lade_stelle_suchen(semantik, einheiten[i], pfad, &stellen[i]);
    }
    BIS_text_t vname = sem_typ_kurzname(speicher, vertrag);
    BIS_text_t tname = sem_typ_kurzname(speicher, typ);
    BIS_text_t a = einheiten[0] != NULL ? einheiten[0]->dateiname : bis_text("?");
    BIS_text_t b = einheiten[1] != NULL ? einheiten[1]->dateiname : bis_text("?");
    char puffer[1024];
    if (geladen[0] || geladen[1])
    {
        snprintf(puffer, sizeof(puffer),
            "»%.*s« erfüllt »%.*s« nur aus einer anderen Einbindung von %.*s: in %.*s und in %.*s sind es zwei "
            "verschiedene Verträge. Nehmen beide Seiten #import statt #lade, ist es derselbe.",
            (int)tname.größe, tname.daten, (int)vname.größe, vname.daten, (int)pfad.größe, pfad.daten,
            (int)a.größe, a.daten, (int)b.größe, b.daten);
    }
    else
    {
        snprintf(puffer, sizeof(puffer),
            "»%.*s« erfüllt »%.*s« nur aus einer anderen Ausprägung von %.*s: mit anderen Modulparametern ist es "
            "ein eigener Vertrag.",
            (int)tname.größe, tname.daten, (int)vname.größe, vname.daten, (int)pfad.größe, pfad.daten);
    }
    spf_diagnostik_melden_fehler_generik(
        speicher, diagnostik, spanne, sem_text_kopieren(speicher, puffer, (g64)strlen(puffer)));
    for (g32 i = 0; i < 2; ++i)
    {
        if (geladen[i])
        {
            spf_diagnostik_melden_fehler(speicher, diagnostik, stellen[i],
                spf_fehler_mit_schwere(speicher, bis_text("Dieses #lade legt einen eigenen Vertrag an."),
                    SPF_FEHLER_KENNUNG_GENERIK_FEHLER, SPF_DIAGNOSTIK_SCHWERE_HINWEIS));
        }
    }
}

static void
sem_typparameter_schranken_prüfen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* dekl)
{
    SYN_deklaration_t* d = dekl->deklaration;
    SEM_datentyp_t* typ = d->symbol->datentyp;
    for (g32 i = 0; i < bis_feld_anzahl(d->parameter_schranken); ++i)
    {
        SYN_knoten_t* spez = bis_feld_zgr_element(d->parameter_schranken, i);
        SEM_datentyp_t* vertrag = sem_spezifizierung_analysieren(speicher, semantik, spez);
        if (!Datentyp_Gültig(vertrag) || !Datentyp_Gültig(typ))
        {
            continue;
        }
        if (vertrag->art != SPF_DATENTYP_ART_VERTRAG)
        {
            spf_diagnostik_melden_fehler_generik(speicher, semantik->diagnostik, spez->spanne,
                bis_text("Die Schranke eines Typparameters ist ein Vertrag."));
            continue;
        }
        if (sem_schranke_erfüllt(speicher, semantik, typ, vertrag))
        {
            continue;
        }
        BIS_text_t tname = sem_typ_kurzname(speicher, typ);
        BIS_text_t vname = sem_typ_kurzname(speicher, vertrag);
        char puffer[512];
        snprintf(puffer, sizeof(puffer),
            "»%.*s« erfüllt den Vertrag »%.*s« nicht, den der Modulparameter »%.*s« verlangt.",
            (int)tname.größe, tname.daten, (int)vname.größe, vname.daten,
            (int)d->symbol->name.größe, d->symbol->name.daten);
        if (d->parameter_gesetzt && semantik->schranken_diagnostik == NULL)
        {
            semantik->schranken_diagnostik = spf_diagnostik(speicher);
        }
        sem_schranke_melden(speicher, semantik,
            d->parameter_gesetzt ? semantik->schranken_diagnostik : semantik->diagnostik,
            d->parameter_gesetzt ? d->parameter_spanne : d->typ_alias.ziel->spanne,
            typ, vertrag, sem_text_kopieren(speicher, puffer, (g64)strlen(puffer)));
    }
}

// --- Dieselbe Datei per `#lade` und `#import` ---------------------------------------------------
//
// `#import "…"` ohne Namen macht alle Namen des Moduls sichtbar, auch die der Dateien, die es selbst lädt. Lädt das
// Programm eine dieser Dateien zusätzlich, gäbe es jede ihrer Deklarationen zweimal, als verschiedene Typen. Dann gilt
// das Modul, das `#lade` bringt nichts Neues. Was das Modul seinerseits importiert, behält es für sich und zählt nicht.

// Programmparameter ändern nichts am Modul: mit ihnen allein ist es dasselbe wie ohne Argumente
static w32
sem_import_hat_eigene_werte(const SYN_knoten_t* argumente)
{
    for (g32 i = 0; argumente != NULL && i < bis_feld_anzahl(argumente->ausdruck->kompositum.eigenschaften); ++i)
    {
        const SYN_ausdruck_kompositum_eigenschaft_t* e =
            bis_feld_zgr_element(argumente->ausdruck->kompositum.eigenschaften, i);
        if (!e->ist_programmweit)
        {
            return true;
        }
    }
    return false;
}

static void
sem_offener_import_merken(BIS_speicher_t* speicher, SEM_t* semantik, const SYN_knoten_t* knoten, SPF_modul_t* modul)
{
    for (n64 i = 0; i < bis_sf_anzahl(&semantik->offene_importe); ++i)
    {
        SEM_offener_import_t* vorhanden = bis_sf_element(&semantik->offene_importe, i);
        if (vorhanden->knoten == knoten)
        {
            vorhanden->modul = modul;
            return;
        }
    }
    SEM_offener_import_t offen = {
        .knoten = knoten,
        .modul = modul,
        .mit_argumenten = sem_import_hat_eigene_werte(knoten->anweisung->import.argumente),
    };
    bis_sf_hinzufügen(speicher, &semantik->offene_importe, offen);
}

static w32
sem_ist_offener_import_gemerkt(const SEM_t* semantik, const SYN_knoten_t* knoten)
{
    for (n64 i = 0; i < bis_sf_anzahl(&semantik->offene_importe); ++i)
    {
        if (((const SEM_offener_import_t*)bis_sf_element(&semantik->offene_importe, i))->knoten == knoten)
        {
            return true;
        }
    }
    return false;
}

// Lädt die Module der Importe ohne Namen und Argumente schon vor Pass 1; der bekommt sie dann aus dem
// Modulspeicher. Scheitert einer, meldet es erst Pass 1
static void
sem_offene_importe_vorziehen(SPF_schöpfer_t* schöpfer, SEM_t* semantik)
{
    BIS_speicher_t* speicher = schöpfer->pspeicher;
    w32 wurzel_gepusht = spf_modul_wurzel_import_beginnen(schöpfer, semantik->asb->dateiname);
    for (g32 i = 0; i < bis_feld_anzahl(semantik->asb->anweisungen); ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        if (anweisung->art != AST_KNOTEN_ANWEISUNG_IMPORT
            || sem_import_hat_eigene_werte(anweisung->anweisung->import.argumente)
            || sem_ist_offener_import_gemerkt(semantik, anweisung))
        {
            continue;
        }
        SPF_diagnostik_t* vorher = semantik->diagnostik;
        semantik->diagnostik = spf_diagnostik(speicher);
        SPF_modul_t* modul = spf_modul_importieren(
            schöpfer, semantik, anweisung->anweisung->import.dateiname, NULL, anweisung->spanne);
        if (modul != NULL && modul->status == SPF_MODUL_STATUS_GELADEN)
        {
            spf_diagnostik_übernehmen(speicher, vorher, semantik->diagnostik);
        }
        semantik->diagnostik = vorher;
        sem_offener_import_merken(speicher, semantik, anweisung, modul);
    }
    if (wurzel_gepusht)
    {
        spf_modul_wurzel_import_beenden(schöpfer);
    }
}

// Hat das Programm außer sich selbst Dateien geladen? Nur dann kann etwas doppelt sein
static w32
sem_hat_geladene_dateien(const SEM_t* semantik)
{
    const SPF_syntax_t* erste = NULL;
    for (g32 i = 0; i < bis_feld_anzahl(semantik->asb->anweisungen); ++i)
    {
        const SYN_knoten_t* anweisung = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        if (anweisung->herkunft != NULL)
        {
            if (erste != NULL && erste != anweisung->herkunft)
            {
                return true;
            }
            erste = anweisung->herkunft;
            if (!bis_text_ist_gleich(erste->quelle, semantik->asb->dateiname))
            {
                return true;
            }
        }
    }
    return false;
}

static void
sem_offene_dateien_sammeln(SEM_t* semantik, BIS_tabelle_t* dateien)
{
    SPF_schöpfer_t* schöpfer = semantik->schöpfer;
    BIS_speicher_t* speicher = schöpfer->pspeicher;
    for (n64 i = 0; i < bis_sf_anzahl(&semantik->offene_importe); ++i)
    {
        const SEM_offener_import_t* import = bis_sf_element(&semantik->offene_importe, i);
        SPF_modul_t* modul = import->modul;
        if (modul == NULL || modul->semantik == NULL || modul->asb == NULL || import->mit_argumenten)
        {
            continue;
        }
        const SPF_syntax_t* letzte = NULL;
        for (g32 k = 0; k < bis_feld_anzahl(modul->asb->anweisungen); ++k)
        {
            const SYN_knoten_t* anweisung = bis_feld_zgr_element(modul->asb->anweisungen, k);
            if (anweisung->herkunft != NULL && anweisung->herkunft != letzte)
            {
                letzte = anweisung->herkunft;
                bis_tabelle_setzen(
                    speicher, dateien, spf_modul_pfad_kanonisieren(schöpfer, letzte->quelle), modul);
            }
        }
    }
}

// Nimmt die Deklarationen aus dem Programm, die ein Import ohne Namen schon mitbringt. `mit X.` bleibt: solche
// Namen reicht ein Modul nicht weiter
void
sem_importierte_dateien_auslassen(SPF_schöpfer_t* schöpfer, SEM_t* semantik)
{
    BIS_speicher_t* speicher = schöpfer->pspeicher;
    if (!sem_hat_geladene_dateien(semantik))
    {
        return;
    }
    sem_offene_importe_vorziehen(schöpfer, semantik);
    if (bis_sf_anzahl(&semantik->offene_importe) == 0)
    {
        return;
    }
    BIS_tabelle_t* dateien = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, dateien, 64);
    sem_offene_dateien_sammeln(semantik, dateien);

    BIS_text_t wurzel = spf_modul_pfad_kanonisieren(schöpfer, semantik->asb->dateiname);
    BIS_Feld(SYN_knoten_t*) alle = semantik->asb->anweisungen;
    BIS_Feld(SYN_knoten_t*) bleibt = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    const SPF_syntax_t* letzte = NULL;
    w32 importiert = false;
    for (g32 i = 0; i < bis_feld_anzahl(alle); ++i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(alle, i);
        if (anweisung->herkunft != letzte)
        {
            letzte = anweisung->herkunft;
            BIS_text_t pfad = letzte != NULL
                ? spf_modul_pfad_kanonisieren(schöpfer, letzte->quelle) : bis_text("");
            importiert = letzte != NULL && !bis_text_ist_gleich(pfad, wurzel)
                && bis_tabelle_suchen(dateien, pfad) != NULL;
            SPF_auflösung_t* auflösung = semantik->asb->auflösung;
            if (importiert && auflösung != NULL && !spf_auflösung_ist_ausgelassen(auflösung, letzte))
            {
                bis_sf_hinzufügen(speicher, &auflösung->ausgelassene, letzte);
            }
        }
        if (!importiert || anweisung->art == AST_KNOTEN_ANWEISUNG_MIT)
        {
            bis_feld_zgr_hinzufügen(speicher, &bleibt, anweisung);
        }
    }
    if (bis_feld_anzahl(bleibt) < bis_feld_anzahl(alle))
    {
        semantik->asb->anweisungen = bleibt;
    }
}

// --- Ablauf -------------------------------------------------------------------------------------

static w32
sem_ist_typparameter(const SYN_knoten_t* dekl)
{
    return dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_TYP_ALIAS && dekl->deklaration->ist_parameter;
}

static w32
sem_hat_typparameter(const SEM_t* semantik)
{
    for (g32 i = 0; i < bis_feld_anzahl(semantik->asb->anweisungen); ++i)
    {
        if (sem_ist_typparameter(sem_selbst_deklaration(bis_feld_zgr_element(semantik->asb->anweisungen, i))))
        {
            return true;
        }
    }
    return false;
}

// Legt die Typen aus `#parameter` fest; alle Namen, die Standard und Schranken brauchen, sind danach importiert
static void
sem_typparameter_auflösen(BIS_speicher_t* speicher, SEM_t* semantik)
{
    BIS_Feld(SYN_knoten_t*) anweisungen = semantik->asb->anweisungen;
    for (g32 i = 0; i < bis_feld_anzahl(anweisungen); ++i)
    {
        SYN_knoten_t* dekl = sem_selbst_deklaration(bis_feld_zgr_element(anweisungen, i));
        if (sem_ist_typparameter(dekl) && dekl->deklaration->parameter_gesetzt && dekl->deklaration->symbol != NULL)
        {
            SEM_symbol_t* symbol = dekl->deklaration->symbol;
            symbol->datentyp = dekl->deklaration->parameter_typ;
            symbol->status = SYM_BEHANDELT;
            dekl->datentyp = symbol->datentyp;
        }
    }
    if (semantik->typgeber != NULL)
    {
        sem_typgeber_impls_übernehmen(speicher, semantik);
    }
    for (g32 i = 0; i < bis_feld_anzahl(anweisungen); ++i)
    {
        SYN_knoten_t* dekl = sem_selbst_deklaration(bis_feld_zgr_element(anweisungen, i));
        if (!sem_ist_typparameter(dekl) || dekl->deklaration->symbol == NULL)
        {
            continue;
        }
        w32 gesetzt = dekl->deklaration->parameter_gesetzt;
        SEM_bedarf_t b = sem_bedarf(semantik, false);
        sem_bedarf_sammeln(&b, dekl->herkunft, dekl->glied_anfang,
            gesetzt ? dekl->deklaration->parameter_zuweisung : dekl->glied_ende);
        if (!gesetzt)
        {
            sem_vertrag_oder_alias_vorbereiten(speicher, semantik, dekl);
            SEM_datentyp_t* typ = dekl->deklaration->symbol->datentyp;
            if (Datentyp_Gültig(typ))
            {
                sem_datentyp_abschließen(speicher, semantik, typ->symbol, typ, false);
            }
        }
    }
}

// Löst die Typparameter dieser Datei auf und holt die späten Importe nach. `unwahr`: diese Ausprägung des
// Moduls gibt es schon
static w32
sem_typen_übergeben(SPF_schöpfer_t* schöpfer, SEM_t* semantik, w32 hat_typparameter)
{
    BIS_speicher_t* speicher = schöpfer->pspeicher;
    w32 hat_späte = bis_sf_anzahl(&semantik->späte_importe) > 0;
    semantik->impl_vorbereitungen += 1; // Methodenrümpfe warten, wie in den folgenden Pässen
    if (hat_späte)
    {
        // Standardwerte wie `= umgebung/speicherwirt` brauchen sie schon
        semantik->umgebung_unfertig = true;
        sem_umgebung_typ_synthetisieren(speicher, semantik);
    }
    if (hat_typparameter)
    {
        sem_typparameter_auflösen(speicher, semantik);
        if (!spf_modul_ausprägung_eintragen(schöpfer, semantik))
        {
            return false;
        }
    }
    // Ein Teilprogramm meldet Verletzungen nicht noch einmal
    for (g32 i = 0; hat_typparameter && !semantik->ist_teilprogramm
            && i < bis_feld_anzahl(semantik->asb->anweisungen); ++i)
    {
        SYN_knoten_t* dekl = sem_selbst_deklaration(bis_feld_zgr_element(semantik->asb->anweisungen, i));
        if (sem_ist_typparameter(dekl) && dekl->deklaration->symbol != NULL)
        {
            sem_typparameter_schranken_prüfen(speicher, semantik, dekl);
        }
    }
    for (n64 i = 0; i < bis_sf_anzahl(&semantik->späte_importe); ++i)
    {
        sem_späten_import_ausführen(semantik, bis_sf_element(&semantik->späte_importe, i));
    }
    if (hat_späte)
    {
        semantik->umgebung_unfertig = false;
        sem_umgebung_nachholen(speicher, semantik);
    }
    semantik->impl_vorbereitungen -= 1;
    return true;
}
