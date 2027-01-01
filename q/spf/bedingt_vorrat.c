// Module, die sich Teilprogramme teilen (k/conditional-compilation.md, Abschnitt 9.4)
//
// Jedes Teilprogramm hat einen eigenen Modulspeicher und analysierte seine Module sonst jedes Mal neu. Das kostete fast
// die ganze Zeit und rund 10 MB je Auswertung. Darum bleiben die Module zu einer Liste von `#import` stehen: beim
// zweiten Bedarf entstehen sie einmal für sich, und ein Ausschnitt der Arena hält diesen Stand fest. Ein Teilprogramm
// darf an ihnen alles ändern (Ausprägungen, `umgebung`, Werte am Syntaxbaum); vor dem nächsten wird der Ausschnitt
// zurückgespielt. Was ein Teilprogramm selbst anlegt, liegt dahinter und bleibt: Werte, Typen und Meldungen daraus
// gelten weiter.
//
// Damit das Zurückspielen nichts Fremdes trifft, darf in dem Ausschnitt nur stehen, was zu den Modulen gehört. Tabellen
// des Schöpfers werden darum solange ausgetauscht. Was ein Modul dort einträgt (Erweiterungen, `#programmparameter`,
// Text aus `#einfügen`), ginge so verloren: solche Module lädt jedes Teilprogramm weiter selbst.
//
// Läuft ein Teilprogramm in einem anderen und braucht dieselben Module, bekommt es einen zweiten Stand.
//
// Wird von bedingt.c eingebunden.

// So viel dürfen alle Ausschnitte zusammen belegen
#if defined(__wasm__)
#define BED_VORRAT_MAX_GRÖSSE MB(64)
#else
#define BED_VORRAT_MAX_GRÖSSE MB(256)
#endif
// Erst beim zweiten Mal lohnt sich der Ausschnitt
#define BED_VORRAT_AB_BEDARF 2

typedef struct BED_vorratsstand_t
{
    BIS_speicher_ausschnitt_t ausschnitt;
    SPF_modul_speicher_t* module;
    SEM_t* semantik; // nie gestartet: hält nur den Plan der `umgebung` und die Ausprägungen
    w32 benutzt;
} BED_vorratsstand_t;

typedef struct BED_importliste_t
{
    BIS_text_t schlüssel;
    const SEM_zone_t* system;
    n64 bedarf;
    w32 ungeeignet;
    BIS_SegmentFeld(BED_vorratsstand_t) stände;
} BED_importliste_t;

typedef struct SPF_modulvorrat_t
{
    BIS_SegmentFeld(BED_importliste_t) listen;
    g64 größe;
    w32 lädt; // gerade entsteht ein Stand: in seinem Ausschnitt darf kein anderer liegen
} SPF_modulvorrat_t;

w32
spf_modulvorrat_lädt(const SPF_schöpfer_t* schöpfer)
{
    return schöpfer->modulvorrat != NULL && schöpfer->modulvorrat->lädt;
}

// Die Dateien hinter `#import`. Die mit Argumenten hängen vom Programm ab, sie lädt das Teilprogramm selbst
static void
bed_importe_ohne_argumente(BIS_speicher_t* speicher, const SYN_asb_t* asb, BED_texte_t* erg)
{
    for (g32 i = 0; i < bis_feld_anzahl(asb->anweisungen); ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(asb->anweisungen, i);
        const SYN_knoten_t* dekl = bed_deklaration(k);
        BIS_text_t datei = bis_text("");
        const SYN_knoten_t* argumente = NULL;
        if (k->art == AST_KNOTEN_ANWEISUNG_IMPORT)
        {
            datei = k->anweisung->import.dateiname;
            argumente = k->anweisung->import.argumente;
        }
        else if (dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_IMPORT)
        {
            SYN_knoten_t* ausdruck = SynDekl_Import(dekl).ausdruck;
            datei = SynAusdr_Import(ausdruck).dateiname;
            argumente = SynAusdr_Import(ausdruck).argumente;
        }
        if (datei.größe > 0 && argumente == NULL && !bed_text_enthalten(erg, datei))
        {
            bis_sf_hinzufügen(speicher, erg, datei);
        }
    }
}

// Alles, wovon abhängt, was beim Laden herauskommt
static BIS_text_t
bed_importliste_schlüssel(BED_t* b, BIS_text_t basis, BED_texte_t* dateien)
{
    BIS_speicher_t* sp = b->speicher;
    g64 ordner = basis.größe;
    while (ordner > 0 && basis.daten[ordner - 1] != '/' && basis.daten[ordner - 1] != '\\')
    {
        ordner -= 1;
    }
    // Die Plätze in der `umgebung` der REPL stehen fest, sobald eine Eingabe sie benutzt hat
    SPF_fortsetzung_t* f = b->schöpfer->fortsetzung;
    char zahlen[96];
    int n = snprintf(zahlen, sizeof(zahlen), "%llu|%lld|",
        f != NULL ? (unsigned long long)bis_sf_anzahl(&f->umgebung) : 0ULL, f != NULL ? (long long)f->umgebung_größe : 0LL);
    BIS_text_t erg = sem_texte_verbinden(
        sp, sem_text_kopieren(sp, zahlen, (g64)n), sem_text_kopieren(sp, basis.daten, ordner));
    for (n64 i = 0; i < bis_sf_anzahl(dateien); ++i)
    {
        erg = sem_texte_verbinden(sp, sem_texte_verbinden(sp, erg, bis_text("|")), bis_sf_wert(dateien, i));
    }
    return erg;
}

// Läuft ein Modul daraus gerade, ist sein Import ein Kreis, und den meldet nur das gewöhnliche Laden
static w32
bed_vorratsstand_im_kreis(const SPF_modul_speicher_t* stand, const SPF_modul_speicher_t* module)
{
    for (n64 i = 0; i < bis_sf_anzahl(&stand->module); ++i)
    {
        if (spf_modul_stapel_enthält(&module->import_stapel.basis, bis_sf_element(&stand->module, i)->pfad))
        {
            return true;
        }
    }
    return false;
}

// Lädt die Module in den leeren `stand`. `unwahr`: sie eignen sich nicht, und er ist unbrauchbar
static w32
bed_vorratsstand_laden(
    BED_t* b, BED_vorratsstand_t* stand, BED_texte_t* dateien, BIS_text_t basis, g32 geber_tiefe,
    const SPF_modul_speicher_t* ziel)
{
    BIS_speicher_t* sp = b->speicher;
    SPF_schöpfer_t* sch = b->schöpfer;
    SPF_modulvorrat_t* vorrat = sch->modulvorrat;
    SEM_zone_t* system = b->semantik->system;
    sem_vorspann_registrieren(sch, system); // gehört nicht in den Ausschnitt

    SPF_schöpfer_t vorher = *sch;
    SPF_gelesene_dateien_t gelesene;
    bis_sf_init(&gelesene);
    BIS_speicher_marke_t anfang = bis_speicher_marke(sp);

    stand->module = spf_modul_speicher_erstellen(sp);
    spf_modul_speicher_init(sp, stand->module);
    for (n64 i = 0; i < bis_sf_anzahl(&ziel->import_stapel); ++i)
    {
        BIS_text_t pfad = bis_sf_wert(&ziel->import_stapel, i);
        bis_sf_hinzufügen(sp, &stand->module->import_stapel, pfad);
    }
    sch->module = stand->module;
    sch->intern = bis_intern_erstellen(sp);
    bis_intern_init(sp, sch->intern, 256);
    sch->datei_erweiterungen = spf_datei_erweiterungen(sp);
    bis_sf_init(&sch->programmparameter);
    bis_sf_init(&sch->eingefügte);
    bis_sf_init(&sch->eingespeiste_quelltexte);
    sch->einfügen_im_ausdruck = false;
    sch->gelesene = vorher.gelesene != NULL ? &gelesene : NULL;
    sch->stamm_asb = NULL;
    sch->geprüfte_routinen = NULL;
    vorrat->lädt = true;

    SYN_asb_t* asb = sp->Anfordern(sp, sizeof(SYN_asb_t));
    *asb = (SYN_asb_t){ .dateiname = basis, .anweisungen = bis_feld_zgr(sp, sizeof(SYN_knoten_t)) };
    SEM_t* sem = sem_neu(sp, asb, system, spf_sem_zone(sp, bis_text("global"), system));
    sem->schöpfer = sch;
    sem->geber_tiefe = geber_tiefe;
    stand->semantik = sem;

    w32 geeignet = true;
    w32 wurzel = spf_modul_wurzel_import_beginnen(sch, basis);
    for (n64 i = 0; i < bis_sf_anzahl(dateien) && geeignet; ++i)
    {
        SPF_modul_t* modul = spf_modul_importieren(sch, sem, bis_sf_wert(dateien, i), NULL, spf_spanne());
        geeignet = modul != NULL && modul->status == SPF_MODUL_STATUS_GELADEN && !spf_diagnostik_hat_fehler(*sem->diagnostik);
    }
    if (wurzel)
    {
        spf_modul_wurzel_import_beenden(sch);
    }
    geeignet = geeignet && !spf_schöpfer_ist_abgebrochen(sch) && !sch->einfügen_im_ausdruck
        && bis_sf_anzahl(&sch->datei_erweiterungen->liste) == 0 && bis_sf_anzahl(&sch->programmparameter) == 0
        && bis_sf_anzahl(&sch->eingefügte) == 0 && bis_sf_anzahl(&sch->eingespeiste_quelltexte) == 0;

    vorrat->lädt = false;
    sch->module = vorher.module;
    sch->intern = vorher.intern;
    sch->datei_erweiterungen = vorher.datei_erweiterungen;
    sch->programmparameter = vorher.programmparameter;
    sch->eingefügte = vorher.eingefügte;
    sch->eingespeiste_quelltexte = vorher.eingespeiste_quelltexte;
    sch->einfügen_im_ausdruck = vorher.einfügen_im_ausdruck;
    sch->gelesene = vorher.gelesene;
    sch->stamm_asb = vorher.stamm_asb;
    sch->geprüfte_routinen = vorher.geprüfte_routinen;

    // Ohne Ausschnitt dient der Stand nur diesem einen Teilprogramm
    g64 größe = bis_speicher_größe_seit(sp, anfang);
    if (geeignet && vorrat->größe + größe <= BED_VORRAT_MAX_GRÖSSE
        && bis_speicher_ausschnitt_merken(sp, anfang, &stand->ausschnitt))
    {
        vorrat->größe += größe;
    }
    else
    {
        stand->ausschnitt = (BIS_speicher_ausschnitt_t){0};
    }
    for (n64 i = 0; i < bis_sf_anzahl(&gelesene); ++i)
    {
        SPF_gelesene_datei_t datei = bis_sf_wert(&gelesene, i);
        bis_sf_hinzufügen(sp, sch->gelesene, datei);
    }
    return geeignet;
}

// Ein freier Stand mit diesen Modulen, oder NULL: dann lädt das Teilprogramm sie selbst
static BED_vorratsstand_t*
bed_vorratsstand_nehmen(
    BED_t* b, BED_importliste_t* liste, BED_texte_t* dateien, BIS_text_t basis, g32 geber_tiefe,
    const SPF_modul_speicher_t* ziel)
{
    BIS_speicher_t* sp = b->speicher;
    liste->bedarf += 1;
    for (n64 i = 0; i < bis_sf_anzahl(&liste->stände) && !liste->ungeeignet; ++i)
    {
        BED_vorratsstand_t* da = bis_sf_element(&liste->stände, i);
        if (!da->benutzt)
        {
            return bis_speicher_ausschnitt_zurückspielen(sp, &da->ausschnitt)
                && !bed_vorratsstand_im_kreis(da->module, ziel) ? da : NULL;
        }
    }
    if (liste->ungeeignet || liste->bedarf < BED_VORRAT_AB_BEDARF || b->schöpfer->modulvorrat->lädt)
    {
        return NULL;
    }
    BED_vorratsstand_t* neu = sp->Anfordern(sp, sizeof(BED_vorratsstand_t));
    *neu = (BED_vorratsstand_t){0};
    w32 geeignet = bed_vorratsstand_laden(b, neu, dateien, basis, geber_tiefe, ziel);
    liste->ungeeignet = neu->ausschnitt.stücke == NULL; // auch zu groß: nicht jedes Mal wieder versuchen
    if (!liste->ungeeignet)
    {
        BED_vorratsstand_t stand = *neu;
        neu = bis_sf_hinzufügen(sp, &liste->stände, stand);
    }
    return geeignet ? neu : NULL;
}

// Vor `sem_starten`: gibt dem leeren `module` die Module, die `sem` ohne Argumente importiert
static void
bed_vorrat_einsetzen(BED_t* b, SPF_modul_speicher_t* module, SEM_t* sem)
{
    BIS_speicher_t* sp = b->speicher;
    SPF_schöpfer_t* sch = b->schöpfer;
    BED_texte_t dateien;
    bis_sf_init(&dateien);
    if (bis_sf_anzahl(&module->module) == 0 && !spf_schöpfer_hat_offene_einspeisungen(sch))
    {
        bed_importe_ohne_argumente(sp, sem->asb, &dateien);
    }
    if (bis_sf_anzahl(&dateien) == 0)
    {
        return;
    }
    if (sch->modulvorrat == NULL)
    {
        sch->modulvorrat = sp->Anfordern(sp, sizeof(SPF_modulvorrat_t));
        *sch->modulvorrat = (SPF_modulvorrat_t){0};
        bis_sf_init(&sch->modulvorrat->listen);
    }

    BIS_text_t basis = sem->asb->dateiname;
    BIS_text_t schlüssel = bed_importliste_schlüssel(b, basis, &dateien);
    BED_importliste_t* liste = NULL;
    for (n64 i = 0; i < bis_sf_anzahl(&sch->modulvorrat->listen) && liste == NULL; ++i)
    {
        BED_importliste_t* da = bis_sf_element(&sch->modulvorrat->listen, i);
        liste = da->system == sem->system && bis_text_ist_gleich(da->schlüssel, schlüssel) ? da : NULL;
    }
    if (liste == NULL)
    {
        if (!sch->modulvorrat->lädt)
        {
            BED_importliste_t neu = { .schlüssel = schlüssel, .system = sem->system, .bedarf = 1 };
            bis_sf_init(&neu.stände);
            bis_sf_hinzufügen(sp, &sch->modulvorrat->listen, neu);
        }
        return;
    }

    w32 wurzel = spf_modul_wurzel_import_beginnen(sch, basis);
    BED_vorratsstand_t* stand = bed_vorratsstand_nehmen(b, liste, &dateien, basis, sem->geber_tiefe, module);
    if (wurzel)
    {
        spf_modul_wurzel_import_beenden(sch);
    }
    if (stand == NULL)
    {
        return;
    }
    stand->benutzt = true;
    module->vorratsstand = stand;
    module->nach_pfad = stand->module->nach_pfad;
    module->module = stand->module->module;
    module->geladen_anzahl = stand->module->geladen_anzahl;
    module->lade_zugriffe = stand->module->lade_zugriffe;
    module->cache_treffer = stand->module->cache_treffer;
    for (n64 i = 0; i < bis_sf_anzahl(&module->module); ++i)
    {
        SEM_t* modul = bis_sf_element(&module->module, i)->semantik;
        if (modul != NULL)
        {
            modul->geber_tiefe = sem->geber_tiefe; // wie beim Laden durch dieses Teilprogramm
        }
    }
    sem->umgebung_plan = stand->semantik->umgebung_plan;
    sem->monomorph_typen_cache = stand->semantik->monomorph_typen_cache;
}

// Der nächste darf die Module zurücksetzen
static void
bed_vorratsstand_zurückgeben(SPF_modul_speicher_t* module)
{
    if (module->vorratsstand != NULL)
    {
        module->vorratsstand->benutzt = false;
        module->vorratsstand = NULL;
    }
}
