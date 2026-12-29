// Die Module der REPL bleiben zwischen den Eingaben analysiert (Teil von spf/repl.c).
//
// Jede Eingabe wird mit allen früheren zusammen übersetzt, und dabei kostet die Analyse der importierten Module am
// meisten. Sie steht darum in einer eigenen Arena. Eine Eingabe rechnet in dieser Arena weiter und darf an den
// Modulen alles ändern: neue Ausprägungen, `umgebung`-Felder, Werte am Syntaxbaum. Danach wird das Abbild der Arena
// zurückgespielt, und der Vorspann ist wieder, wie er war.

// Das Abbild braucht noch einmal so viel Speicher wie die Module (std/wieland.sss: 0,7 GB)
#if defined(__wasm__)
#define REPL_VORSPANN_MAX_GRÖSSE MB(256)
#else
#define REPL_VORSPANN_MAX_GRÖSSE GB(1)
#endif

typedef BIS_SegmentFeld(BIS_text_t) repl_texte_t;

struct SPF_repl_vorspann_t
{
    BIS_speicher_t speicher;
    BIS_speicher_abbild_t abbild;
    SPF_schöpfer_t schöpfer; // Module merken sich diese Adresse
    SPF_schöpfer_t schöpfer_vorher;
    SEM_t* semantik; // nie gestartet: hält nur `system`, den Plan der umgebung und die Ausprägungen
    n64 plan_felder;
    g64 umgebung_größe; // der Fortsetzung, für die der Plan passt
    repl_texte_t importe;
    SPF_gelesene_dateien_t dateien;
    w32 benutzt; // seit dem letzten Zurückspielen
};

// Der gelesene Quelltext einer Eingabe, und worin er analysiert wird
typedef struct repl_programm_t
{
    BIS_speicher_t* speicher;
    SPF_schöpfer_t* schöpfer;
    SPF_repl_vorspann_t* vorspann; // oder NULL
    w32 vorspann_neu;
    SPF_lexer_t* lexer;
    SPF_syntax_t* syntax;
    SYN_asb_t* asb;
} repl_programm_t;

static SPF_schöpfer_t
repl_schöpfer(SPF_repl_t* repl, BIS_speicher_t* speicher)
{
    SPF_schöpfer_t erg = spf_schöpfer(speicher, speicher, repl->bs);
    erg.erweiterungen = repl->erweiterungen;
    erg.ziel_sysv = repl->ziel_sysv;
    erg.ziel_web = repl->ziel_web;
    erg.fortsetzung = &repl->fortsetzung;
    erg.wachsende_quelle = bis_text("<repl>");
    return erg;
}

static void
repl_vorspann_freigeben(SPF_repl_t* repl)
{
    SPF_repl_vorspann_t* v = repl->vorspann;
    repl->vorspann = NULL;
    if (v != NULL)
    {
        bis_speicher_abbild_freigeben(&v->speicher, &v->abbild);
        bis_speicher_arena_zerstören(&v->speicher);
        repl->bs.Freigeben(v);
    }
}

// Nach einer verworfenen Eingabe: Ein `umgebung`-Feld, das sie als erste brachte, bekommt beim nächsten Mal einen
// neuen Platz. Steht es schon im Vorspann, muss der neu entstehen
static void
repl_vorspann_nach_verwerfen(SPF_repl_t* repl)
{
    SPF_repl_vorspann_t* v = repl->vorspann;
    for (n64 i = 0; v != NULL && i < v->plan_felder; ++i)
    {
        const SEM_umgebung_feld_t* feld = bis_sf_element(&v->semantik->umgebung_plan->felder, i);
        w32 bekannt = false;
        for (n64 k = 0; k < bis_sf_anzahl(&repl->fortsetzung.umgebung) && !bekannt; ++k)
        {
            const SPF_fortsetzung_platz_t* platz = bis_sf_element(&repl->fortsetzung.umgebung, k);
            bekannt = bis_text_ist_gleich(platz->name, feld->name) && platz->versatz == feld->versatz;
        }
        if (!bekannt)
        {
            repl_vorspann_freigeben(repl);
            return;
        }
    }
}

// Der Vorspann, wie er nach dem Bauen war; NULL, wenn es keinen gibt oder eine seiner Dateien nicht mehr passt
static SPF_repl_vorspann_t*
repl_vorspann_bereitstellen(SPF_repl_t* repl)
{
    SPF_repl_vorspann_t* v = repl->vorspann;
    if (v == NULL)
    {
        return NULL;
    }
    if (v->benutzt)
    {
        if (!bis_speicher_abbild_zurückspielen(&v->speicher, &v->abbild))
        {
            repl_vorspann_freigeben(repl);
            return NULL;
        }
        v->schöpfer = v->schöpfer_vorher;
        v->benutzt = false;
    }
    if (!spf_gelesene_dateien_unverändert(&repl->bs, &v->dateien))
    {
        repl_vorspann_freigeben(repl);
        return NULL;
    }
    // Beim Tippen gebaut (repl_farben.c), und seither kamen mit anderen Eingaben Felder dazu
    if (v->umgebung_größe != repl->fortsetzung.umgebung_größe)
    {
        repl_vorspann_nach_verwerfen(repl);
        v = repl->vorspann;
        if (v != NULL)
        {
            v->umgebung_größe = repl->fortsetzung.umgebung_größe;
        }
    }
    return v;
}

// Sammelt die Dateien hinter `#import`. Falsch, wenn ein Import Argumente hat oder in einem `#wenn` steht: dann hängt
// die Analyse der Module vom Programm ab
static w32
repl_importe_sammeln(BIS_speicher_t* speicher, const SYN_asb_t* asb, repl_texte_t* erg)
{
    for (g32 i = 0; i < bis_feld_anzahl(asb->anweisungen); ++i)
    {
        const SYN_knoten_t* k = bis_feld_zgr_element(asb->anweisungen, i);
        if (k == NULL)
        {
            continue;
        }
        BIS_text_t datei;
        const SYN_knoten_t* argumente;
        if (k->art == AST_KNOTEN_ANWEISUNG_IMPORT)
        {
            datei = k->anweisung->import.dateiname;
            argumente = k->anweisung->import.argumente;
        }
        else if (k->art == AST_KNOTEN_ANWEISUNG_DEKLARATION && k->anweisung->deklaration.deklaration != NULL &&
            k->anweisung->deklaration.deklaration->art == AST_KNOTEN_DEKLARATION_IMPORT)
        {
            SYN_knoten_t* ausdruck = SynDekl_Import(k->anweisung->deklaration.deklaration).ausdruck;
            datei = SynAusdr_Import(ausdruck).dateiname;
            argumente = SynAusdr_Import(ausdruck).argumente;
        }
        else if (k->art == AST_KNOTEN_ANWEISUNG_BEDINGT)
        {
            return false;
        }
        else
        {
            continue;
        }
        if (argumente != NULL)
        {
            return false;
        }
        char* kopie = (char*)speicher->Anfordern(speicher, datei.größe + 1);
        memcpy(kopie, datei.daten, (size_t)datei.größe);
        kopie[datei.größe] = '\0';
        bis_sf_hinzufügen(speicher, erg, bis_text(kopie));
    }
    return true;
}

static w32
repl_texte_gleich(repl_texte_t* a, repl_texte_t* b)
{
    n64 anzahl = bis_sf_anzahl(a);
    w32 erg = anzahl == bis_sf_anzahl(b);
    for (n64 i = 0; i < anzahl && erg; ++i)
    {
        erg = bis_text_ist_gleich(bis_sf_wert(a, i), bis_sf_wert(b, i));
    }
    return erg;
}

// Analysiert die Module wie der erste Durchgang der Semantik. Bei einem Fehler gibt es keinen Vorspann: die gewohnte
// Analyse meldet ihn dann an der richtigen Stelle
static SPF_repl_vorspann_t*
repl_vorspann_bauen(SPF_repl_t* repl, repl_texte_t* importe)
{
    repl_vorspann_freigeben(repl);
    SPF_repl_vorspann_t* v = (SPF_repl_vorspann_t*)repl->bs.Anfordern((g64)sizeof(SPF_repl_vorspann_t));
    if (v == NULL)
    {
        return NULL;
    }
    memset(v, 0, sizeof(*v));
    repl->vorspann = v;
    v->speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_speicher_t* sp = &v->speicher;
    bis_sf_init(&v->importe);
    bis_sf_init(&v->dateien);
    v->schöpfer = repl_schöpfer(repl, sp);
    v->schöpfer.gelesene = &v->dateien;

    BIS_text_t quelle = bis_text("<repl>");
    SPF_lexer_t* lexer = spf_lexer(sp, quelle, bis_text(""));
    SPF_syntax_t* syntax = spf_syntax(&v->schöpfer, quelle, spf_lexer_starten(&v->schöpfer, lexer, 0));
    SEM_zone_t* system = spf_sem_zone(sp, bis_text("system"), NULL);
    sem_system_zone_init(sp, system);
    v->semantik = sem_neu(sp, spf_syn_starten(syntax, 0), system, spf_sem_zone(sp, bis_text("global"), system));
    v->semantik->schöpfer = &v->schöpfer;

    w32 wurzel = spf_modul_wurzel_import_beginnen(&v->schöpfer, quelle);
    for (n64 i = 0; i < bis_sf_anzahl(importe); ++i)
    {
        BIS_text_t name = bis_sf_wert(importe, i);
        char* kopie = (char*)sp->Anfordern(sp, name.größe + 1);
        memcpy(kopie, name.daten, (size_t)name.größe + 1);
        bis_sf_hinzufügen(sp, &v->importe, bis_text(kopie));
        spf_modul_importieren(&v->schöpfer, v->semantik, bis_text(kopie), NULL, (SPF_spanne_t){0});
    }
    if (wurzel)
    {
        spf_modul_wurzel_import_beenden(&v->schöpfer);
    }

    v->schöpfer.gelesene = NULL;
    v->schöpfer_vorher = v->schöpfer;
    v->umgebung_größe = repl->fortsetzung.umgebung_größe;
    v->plan_felder = bis_sf_anzahl(&v->semantik->umgebung_plan->felder);
    w32 fehlerhaft = spf_diagnostik_hat_abbruchgrund(*v->semantik->diagnostik);
    if (fehlerhaft || bis_speicher_statistik(sp).aktuell_verwendet > REPL_VORSPANN_MAX_GRÖSSE ||
        !bis_speicher_abbild_erstellen(sp, &v->abbild))
    {
        repl->vorspann_zu_groß = !fehlerhaft; // nicht bei jeder Eingabe wieder versuchen
        repl_vorspann_freigeben(repl);
        return NULL;
    }
    return v;
}

static void
repl_programm_lesen(repl_programm_t* p, SPF_repl_vorspann_t* vorspann, SPF_schöpfer_t* eigener, BIS_text_t quelltext)
{
    p->vorspann = vorspann;
    p->schöpfer = vorspann != NULL ? &vorspann->schöpfer : eigener;
    p->speicher = p->schöpfer->pspeicher;
    if (vorspann != NULL)
    {
        vorspann->benutzt = true;
    }
    BIS_text_t quelle = bis_text("<repl>");
    p->lexer = spf_lexer(p->speicher, quelle, quelltext);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(p->schöpfer, p->lexer, 0);
    p->syntax = spf_syntax(p->schöpfer, quelle, glieder);
    p->asb = spf_syn_starten(p->syntax, 0);
}

// Liest den Quelltext und stellt den passenden Vorspann bereit. `eigener` gilt, wenn es keinen gibt
static repl_programm_t
repl_programm_beginnen(SPF_repl_t* repl, SPF_schöpfer_t* eigener, BIS_text_t quelltext)
{
    repl_programm_t erg = {0};
    SPF_repl_vorspann_t* v = repl_vorspann_bereitstellen(repl);
    repl_programm_lesen(&erg, v, eigener, quelltext);
    if (spf_diagnostik_hat_abbruchgrund(erg.lexer->diagnostik) ||
        spf_diagnostik_hat_abbruchgrund(erg.syntax->diagnostik))
    {
        return erg;
    }

    repl_texte_t importe;
    bis_sf_init(&importe);
    w32 geeignet = !repl->vorspann_zu_groß && repl_importe_sammeln(repl->fspeicher, erg.asb, &importe) && bis_sf_anzahl(&importe) > 0;
    if (geeignet && v != NULL && repl_texte_gleich(&importe, &v->importe))
    {
        return erg;
    }
    SPF_repl_vorspann_t* neu = geeignet ? repl_vorspann_bauen(repl, &importe) : NULL;
    if (neu != NULL || v != NULL)
    {
        repl_programm_lesen(&erg, neu, eigener, quelltext);
        erg.vorspann_neu = neu != NULL;
    }
    return erg;
}

static SEM_t*
repl_semantik_neu(const repl_programm_t* p)
{
    BIS_speicher_t* sp = p->speicher;
    SEM_zone_t* system = NULL;
    if (p->vorspann != NULL)
    {
        system = p->vorspann->semantik->system;
    }
    else
    {
        system = spf_sem_zone(sp, bis_text("system"), NULL);
        sem_system_zone_init(sp, system);
    }
    SEM_t* erg = sem_neu(sp, p->asb, system, spf_sem_zone(sp, bis_text("global"), system));
    if (p->vorspann != NULL)
    {
        // Wie bei einem Modul: Die geladenen haben ihre `#umgebung` und Ausprägungen hier eingetragen
        erg->umgebung_plan = p->vorspann->semantik->umgebung_plan;
        erg->monomorph_typen_cache = p->vorspann->semantik->monomorph_typen_cache;
    }
    return erg;
}
