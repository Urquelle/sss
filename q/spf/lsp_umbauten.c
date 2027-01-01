// textDocument/codeAction: Umbauten (`refactor.extract`, `refactor.inline`). Wird von lsp.c nach
// lsp_korrekturen.c eingebunden.
//
// Grundsatz: Ein Umbau wird nur angeboten, wenn er das Verhalten nicht ändern kann. Dafür
// - liest er die Struktur aus einem frisch geparsten Baum (die Semantik schreibt ihren Baum um),
//   die Typen aus der Analyse;
// - prüft er Auswertungsreihenfolge und Wirkungen streng (im Zweifel nein);
// - wird das Ergebnis probehalber analysiert: keine Fehler, dieselben Typen an den ersetzten Stellen.

#define UMBAU_NAMEN_MAX 1000

// Wie ein Knoten an seinem Elternknoten hängt. Nur Kanten, deren Auswertung feststeht, sind benannt.
typedef enum UMBAU_kante_e
{
    UMBAU_KANTE_SONST = 0,
    UMBAU_KANTE_BLOCK,       // Anweisung eines Blocks
    UMBAU_KANTE_DEKL,        // Anweisung -> Deklaration
    UMBAU_KANTE_NAME_DEKL,   // Deklaration -> Name
    UMBAU_KANTE_INIT,        // Deklaration -> Anfangswert
    UMBAU_KANTE_LINKS,       // Ziel einer Zuweisung
    UMBAU_KANTE_RECHTS,
    UMBAU_KANTE_WERT,        // der Wert einer Anweisung (`ergo`, `#ausgabe`, `weiche`, ...)
    UMBAU_KANTE_BEDINGUNG,   // `wenn` ohne Muster
    UMBAU_KANTE_BIN_LINKS,
    UMBAU_KANTE_BIN_RECHTS,
    UMBAU_KANTE_UNÄR,
    UMBAU_KANTE_ADRESSE,
    UMBAU_KANTE_KLAMMER,
    UMBAU_KANTE_INDEX_BASIS,
    UMBAU_KANTE_INDEX,
    UMBAU_KANTE_BASIS,       // `a/b`: a
    UMBAU_KANTE_FELDNAME,    // `a/b`: b
    UMBAU_KANTE_AUFRUF_BASIS,
    UMBAU_KANTE_ARGUMENT,
    UMBAU_KANTE_ELEMENT,     // Kompositum, Bereich, variadische Werte
    UMBAU_KANTE_MIT,
    UMBAU_KANTE_AUSFÜHREN,   // `#!`
    UMBAU_KANTE_FINAL,
} UMBAU_kante_e;

// Die Knoten liegen in Vorordnung (Kinder in Auswertungsreihenfolge): der Teilbaum ist [i, ende)
typedef struct UMBAU_knoten_t
{
    SYN_knoten_t* k;
    g32 eltern;
    g32 kante;
    g32 ende;
} UMBAU_knoten_t;

typedef struct UMBAU_baum_t
{
    BIS_speicher_t* speicher;
    BIS_SegmentFeld(UMBAU_knoten_t) knoten;
} UMBAU_baum_t;

typedef struct UMBAU_typ_t
{
    BIS_text_t text;
    g32 art;
    g64 anzahl;      // Feld: feste Länge oder -1
    g32 rückgaben;   // Routine: Zahl der Ergebnisse
} UMBAU_typ_t;

typedef struct UMBAU_t
{
    SPF_lsp_server_t* server;
    BIS_speicher_t* speicher;
    const SPF_lsp_dokument_t* dok;
    UMBAU_baum_t baum;      // frisch geparst
    BIS_tabelle_t* typen;   // »von:bis« -> UMBAU_typ_t, aus der Analyse
} UMBAU_t;

// --- Baum ---------------------------------------------------------------------------------------

static void umbau_sammeln(UMBAU_baum_t* b, SYN_knoten_t* k, g32 eltern, g32 kante);

static void
umbau_liste(UMBAU_baum_t* b, BIS_feld_t liste, g32 eltern, g32 kante)
{
    for (g32 i = 0; i < bis_feld_anzahl(liste); ++i)
    {
        umbau_sammeln(b, bis_feld_zgr_element(liste, i), eltern, kante);
    }
}

static void
umbau_muster(UMBAU_baum_t* b, BIS_feld_t muster, g32 eltern)
{
    for (g32 i = 0; i < bis_feld_anzahl(muster); ++i)
    {
        SYN_muster_t* m = bis_feld_zgr_element(muster, i);
        umbau_sammeln(b, m->wächter, eltern, UMBAU_KANTE_SONST);
        umbau_sammeln(b, m->anweisung, eltern, UMBAU_KANTE_SONST);
    }
}

static void
umbau_ausdruck_kinder(UMBAU_baum_t* b, SYN_knoten_t* k, g32 ich)
{
    SYN_ausdruck_t* a = k->ausdruck;
    switch (k->art)
    {
        case AST_KNOTEN_AUSDRUCK_BINÄR:
            umbau_sammeln(b, a->binär.links, ich, UMBAU_KANTE_BIN_LINKS);
            umbau_sammeln(b, a->binär.rechts, ich, UMBAU_KANTE_BIN_RECHTS);
            break;
        case AST_KNOTEN_AUSDRUCK_UNÄR:
            umbau_sammeln(b, a->unär.ausdruck, ich,
                a->unär.op == AST_AUSDRUCK_UNÄR_ADRESSE ? UMBAU_KANTE_ADRESSE : UMBAU_KANTE_UNÄR);
            break;
        case AST_KNOTEN_AUSDRUCK_KLAMMER:
            if (a->klammer.einfügung == NULL) // was eingefügt ist, steht nicht in dieser Datei
            {
                umbau_sammeln(b, a->klammer.ausdruck, ich, UMBAU_KANTE_KLAMMER);
            }
            break;
        case AST_KNOTEN_AUSDRUCK_INDEX:
            umbau_sammeln(b, a->index.basis, ich, UMBAU_KANTE_INDEX_BASIS);
            umbau_sammeln(b, a->index.index, ich, UMBAU_KANTE_INDEX);
            break;
        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
            umbau_sammeln(b, a->eigenschaft.basis, ich, UMBAU_KANTE_BASIS);
            umbau_sammeln(b, a->eigenschaft.eigenschaft, ich, UMBAU_KANTE_FELDNAME);
            break;
        case AST_KNOTEN_AUSDRUCK_AUFRUF:
            umbau_sammeln(b, a->aufruf.basis, ich, UMBAU_KANTE_AUFRUF_BASIS);
            umbau_liste(b, a->aufruf.argumente, ich, UMBAU_KANTE_ARGUMENT);
            break;
        case AST_KNOTEN_AUSDRUCK_AUSFÜHREN:
            umbau_sammeln(b, a->ausführen.ausdruck, ich, UMBAU_KANTE_AUSFÜHREN);
            break;
        case AST_KNOTEN_AUSDRUCK_CODE:
            for (g32 i = 0; i < bis_feld_anzahl(a->code->lücken); ++i)
            {
                const SYN_code_lücke_t* l = bis_feld_zgr_element(a->code->lücken, i);
                umbau_sammeln(b, l->ausdruck, ich, UMBAU_KANTE_SONST);
            }
            break;
        case AST_KNOTEN_AUSDRUCK_REIHE:
            umbau_sammeln(b, a->reihe.min, ich, UMBAU_KANTE_ELEMENT);
            umbau_sammeln(b, a->reihe.max, ich, UMBAU_KANTE_ELEMENT);
            break;
        case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
            for (g32 i = 0; i < bis_feld_anzahl(a->kompositum.eigenschaften); ++i)
            {
                SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(a->kompositum.eigenschaften, i);
                umbau_sammeln(b, e->ausdruck, ich, UMBAU_KANTE_ELEMENT);
            }
            break;
        case AST_KNOTEN_AUSDRUCK_ROUTINE:
            if (a->routine.prägung_ziel != NULL)
            {
                // Parameter und Rumpf stehen beim Ziel, nicht hier
                umbau_sammeln(b, a->routine.prägung_argumente, ich, UMBAU_KANTE_SONST);
                break;
            }
            umbau_liste(b, a->routine.parameter, ich, UMBAU_KANTE_SONST);
            umbau_sammeln(b, a->routine.einfang, ich, UMBAU_KANTE_SONST);
            umbau_sammeln(b, a->routine.rumpf, ich, UMBAU_KANTE_SONST);
            break;
        case AST_KNOTEN_AUSDRUCK_VARIANTE_KONSTRUKT:
            umbau_sammeln(b, a->variante_konstrukt.basis, ich, UMBAU_KANTE_SONST);
            umbau_sammeln(b, a->variante_konstrukt.kompositum, ich, UMBAU_KANTE_ELEMENT);
            break;
        case AST_KNOTEN_AUSDRUCK_WEICHE:
            umbau_sammeln(b, a->weiche.ausdruck, ich, UMBAU_KANTE_SONST);
            umbau_muster(b, a->weiche.muster, ich);
            break;
        case AST_KNOTEN_AUSDRUCK_VARIADISCH:
            umbau_liste(b, a->variadisch.elemente, ich, UMBAU_KANTE_ELEMENT);
            break;
        case AST_KNOTEN_AUSDRUCK_ODER_ERGO:
            umbau_sammeln(b, a->oder_ergo.ausdruck, ich, UMBAU_KANTE_SONST);
            break;
        case AST_KNOTEN_AUSDRUCK_GENERIK_INSTANZ:
            umbau_sammeln(b, a->generik_instanz.basis, ich, UMBAU_KANTE_SONST);
            break;
        case AST_KNOTEN_AUSDRUCK_ERWEITERUNG:
            umbau_liste(b, a->eigener->kinder, ich, UMBAU_KANTE_SONST);
            break;
        case AST_KNOTEN_AUSDRUCK_VERTRAG:
            umbau_liste(b, a->vertrag.methoden, ich, UMBAU_KANTE_SONST);
            break;
        default:
            break;
    }
}

static void
umbau_deklaration_kinder(UMBAU_baum_t* b, SYN_knoten_t* k, g32 ich)
{
    SYN_deklaration_t* d = k->deklaration;
    umbau_liste(b, d->namen, ich, UMBAU_KANTE_NAME_DEKL);
    switch (k->art)
    {
        case AST_KNOTEN_DEKLARATION_VARIABLE:
        case AST_KNOTEN_DEKLARATION_KONSTANTE:
            umbau_sammeln(b, d->initialisierung, ich, UMBAU_KANTE_INIT);
            break;
        case AST_KNOTEN_DEKLARATION_ROUTINE:
            umbau_sammeln(b, d->routine.ausdruck, ich, UMBAU_KANTE_SONST);
            break;
        case AST_KNOTEN_DEKLARATION_VERTRAG:
            umbau_sammeln(b, d->vertrag.ausdruck, ich, UMBAU_KANTE_SONST);
            break;
        case AST_KNOTEN_DEKLARATION_IMPL:
            umbau_liste(b, d->impl.methoden, ich, UMBAU_KANTE_SONST);
            break;
        default:
            break;
    }
}

static void
umbau_anweisung_kinder(UMBAU_baum_t* b, SYN_knoten_t* k, g32 ich)
{
    SYN_anweisung_t* a = k->anweisung;
    switch (k->art)
    {
        case AST_KNOTEN_ANWEISUNG_ZUWEISUNG:
            umbau_sammeln(b, a->zuweisung.links, ich, UMBAU_KANTE_LINKS);
            umbau_sammeln(b, a->zuweisung.rechts, ich, UMBAU_KANTE_RECHTS);
            break;
        case AST_KNOTEN_ANWEISUNG_WENN:
            umbau_sammeln(b, a->wenn.bedingung, ich,
                a->wenn.muster == NULL ? UMBAU_KANTE_BEDINGUNG : UMBAU_KANTE_SONST);
            umbau_sammeln(b, a->wenn.rumpf, ich, UMBAU_KANTE_SONST);
            umbau_sammeln(b, a->wenn.alternative, ich, UMBAU_KANTE_SONST);
            break;
        case AST_KNOTEN_ANWEISUNG_FÜR:
            umbau_sammeln(b, a->für.index, ich, UMBAU_KANTE_SONST);
            umbau_sammeln(b, a->für.bedingung, ich, UMBAU_KANTE_SONST);
            umbau_sammeln(b, a->für.rumpf, ich, UMBAU_KANTE_SONST);
            break;
        case AST_KNOTEN_ANWEISUNG_SOLANGE:
            umbau_sammeln(b, a->solange.bedingung, ich, UMBAU_KANTE_SONST);
            umbau_sammeln(b, a->solange.rumpf, ich, UMBAU_KANTE_SONST);
            break;
        case AST_KNOTEN_ANWEISUNG_BLOCK:
            umbau_liste(b, a->block.anweisungen, ich, UMBAU_KANTE_BLOCK);
            break;
        case AST_KNOTEN_ANWEISUNG_DEKLARATION:
            umbau_sammeln(b, a->deklaration.deklaration, ich, UMBAU_KANTE_DEKL);
            break;
        case AST_KNOTEN_ANWEISUNG_AUSDRUCK:
            umbau_sammeln(b, a->ausdruck.ausdruck, ich, UMBAU_KANTE_WERT);
            break;
        case AST_KNOTEN_ANWEISUNG_FINAL:
            umbau_sammeln(b, a->final.anweisung, ich, UMBAU_KANTE_FINAL);
            break;
        case AST_KNOTEN_ANWEISUNG_WEICHE:
            umbau_sammeln(b, a->weiche.ausdruck, ich, UMBAU_KANTE_WERT);
            umbau_muster(b, a->weiche.muster, ich);
            break;
        case AST_KNOTEN_ANWEISUNG_RES:
            // Bei einem einzelnen Wert ist `res.ausdruck` derselbe Knoten wie sein Eintrag
            if (bis_feld_anzahl(a->res.einträge) == 0)
            {
                umbau_sammeln(b, a->res.ausdruck, ich, UMBAU_KANTE_WERT);
            }
            for (g32 i = 0; i < bis_feld_anzahl(a->res.einträge); ++i)
            {
                SYN_ergo_eintrag_t* e = bis_feld_zgr_element(a->res.einträge, i);
                umbau_sammeln(b, e->ausdruck, ich, UMBAU_KANTE_WERT);
            }
            break;
        case AST_KNOTEN_ANWEISUNG_AUSGABE:
            umbau_sammeln(b, a->ausgabe.ausdruck, ich,
                a->ausgabe.art == SYN_AUSGABE_WERT ? UMBAU_KANTE_WERT : UMBAU_KANTE_SONST);
            break;
        case AST_KNOTEN_ANWEISUNG_WERT:
            umbau_sammeln(b, a->wert.ausdruck, ich, UMBAU_KANTE_SONST);
            break;
        case AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG:
            for (g32 i = 0; i < bis_feld_anzahl(a->mehrfach_bindung.ziele); ++i)
            {
                SYN_bindung_ziel_t* z = bis_feld_zgr_element(a->mehrfach_bindung.ziele, i);
                umbau_sammeln(b, z->ort, ich, UMBAU_KANTE_LINKS);
            }
            umbau_sammeln(b, a->mehrfach_bindung.ausdruck, ich, UMBAU_KANTE_WERT);
            break;
        case AST_KNOTEN_ANWEISUNG_ANNAHME:
            umbau_sammeln(b, a->annahme.bedingung, ich, UMBAU_KANTE_SONST);
            break;
        case AST_KNOTEN_ANWEISUNG_MIT:
            umbau_sammeln(b, a->mit.ziel, ich, UMBAU_KANTE_MIT);
            break;
        case AST_KNOTEN_ANWEISUNG_SCHIEBE_UMGEBUNG:
            umbau_sammeln(b, a->schiebe_umgebung.ausdruck, ich, UMBAU_KANTE_SONST);
            umbau_sammeln(b, a->schiebe_umgebung.rumpf, ich, UMBAU_KANTE_SONST);
            break;
        case AST_KNOTEN_ANWEISUNG_ERWEITERUNG:
            umbau_liste(b, a->eigener->kinder, ich, UMBAU_KANTE_SONST);
            break;
        case AST_KNOTEN_ANWEISUNG_MIT_RAHMEN:
            umbau_sammeln(b, a->mit_rahmen.ausdruck, ich, UMBAU_KANTE_SONST);
            umbau_sammeln(b, a->mit_rahmen.rumpf, ich, UMBAU_KANTE_SONST);
            break;
        default:
            break;
    }
}

static void
umbau_sammeln(UMBAU_baum_t* b, SYN_knoten_t* k, g32 eltern, g32 kante)
{
    if (k == NULL)
    {
        return;
    }
    g32 ich = (g32)bis_sf_anzahl(&b->knoten);
    UMBAU_knoten_t neu = { .k = k, .eltern = eltern, .kante = kante };
    bis_sf_hinzufügen(b->speicher, &b->knoten, neu);

    if (k->kategorie == AST_KNOTEN_KATEGORIE_AUSDRUCK)
    {
        umbau_ausdruck_kinder(b, k, ich);
    }
    else if (k->kategorie == AST_KNOTEN_KATEGORIE_DEKLARATION)
    {
        umbau_deklaration_kinder(b, k, ich);
    }
    else if (k->kategorie == AST_KNOTEN_KATEGORIE_ANWEISUNG)
    {
        umbau_anweisung_kinder(b, k, ich);
    }
    ((UMBAU_knoten_t*)bis_sf_element(&b->knoten, ich))->ende = (g32)bis_sf_anzahl(&b->knoten);
}

// Die Anweisungen der analysierten Datei (ohne das, was `#lade` mitbringt)
static void
umbau_baum_bauen(UMBAU_baum_t* b, BIS_speicher_t* speicher, const SYN_asb_t* asb, BIS_text_t datei)
{
    b->speicher = speicher;
    bis_sf_init(&b->knoten);
    for (g32 i = 0; asb != NULL && i < bis_feld_anzahl(asb->anweisungen); ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(asb->anweisungen, i);
        if (spf_stelle_datei(&k->spanne.von).daten != NULL && !lsp_pfade_gleich(spf_stelle_datei(&k->spanne.von), datei))
        {
            continue;
        }
        umbau_sammeln(b, k, -1, UMBAU_KANTE_SONST);
    }
}

static UMBAU_knoten_t*
umbau_knoten(const UMBAU_baum_t* b, g32 i)
{
    return bis_sf_element(&b->knoten, i);
}

static g32
umbau_anzahl(const UMBAU_baum_t* b)
{
    return (g32)bis_sf_anzahl(&b->knoten);
}

static g32
umbau_von(const UMBAU_baum_t* b, g32 i)
{
    return umbau_knoten(b, i)->k->spanne.von.versatz;
}

static g32
umbau_bis(const UMBAU_baum_t* b, g32 i)
{
    return umbau_knoten(b, i)->k->spanne.bis.versatz;
}

static g32
umbau_art(const UMBAU_baum_t* b, g32 i)
{
    return umbau_knoten(b, i)->k->art;
}

static w32
umbau_ist_ausdruck(const UMBAU_baum_t* b, g32 i)
{
    return umbau_knoten(b, i)->k->kategorie == AST_KNOTEN_KATEGORIE_AUSDRUCK;
}

// Der Ausdruck ohne seine äußeren Klammern
static g32
umbau_kern(const UMBAU_baum_t* b, g32 i)
{
    while (umbau_art(b, i) == AST_KNOTEN_AUSDRUCK_KLAMMER && umbau_knoten(b, i)->ende > i + 1)
    {
        i += 1;
    }
    return i;
}

// Der äußerste Klammerausdruck um `i` (oder `i` selbst)
static g32
umbau_schale(const UMBAU_baum_t* b, g32 i)
{
    while (umbau_knoten(b, i)->kante == UMBAU_KANTE_KLAMMER)
    {
        i = umbau_knoten(b, i)->eltern;
    }
    return i;
}

// --- Typen --------------------------------------------------------------------------------------

static BIS_text_t
umbau_schlüssel(char* puffer, g64 größe, g32 von, g32 bis)
{
    snprintf(puffer, (size_t)größe, "%d:%d", (int)von, (int)bis);
    return bis_text(puffer);
}

static BIS_tabelle_t*
umbau_typen_sammeln(UMBAU_t* u, const SPF_lsp_dokument_t* dok)
{
    BIS_tabelle_t* typen = bis_tabelle_erstellen(u->speicher);
    bis_tabelle_init(u->speicher, typen, 256);

    UMBAU_baum_t analyse;
    umbau_baum_bauen(&analyse, u->speicher, dok->asb, dok->quelle->name);
    for (g32 i = 0; i < umbau_anzahl(&analyse); ++i)
    {
        SEM_datentyp_t* dt = umbau_knoten(&analyse, i)->k->datentyp;
        if (!umbau_ist_ausdruck(&analyse, i) || dt == NULL)
        {
            continue;
        }
        char puffer[64];
        BIS_text_t schlüssel = umbau_schlüssel(puffer, sizeof(puffer), umbau_von(&analyse, i), umbau_bis(&analyse, i));
        if (bis_tabelle_suchen(typen, schlüssel) != NULL)
        {
            continue;
        }
        UMBAU_typ_t* typ = u->speicher->Anfordern(u->speicher, (g64)sizeof(UMBAU_typ_t));
        memset(typ, 0, sizeof(UMBAU_typ_t));
        typ->art = dt->art;
        typ->anzahl = dt->art == SPF_DATENTYP_ART_FELD ? dt->feld.anzahl : -1;
        typ->rückgaben = dt->art == SPF_DATENTYP_ART_ROUTINE ? bis_feld_anzahl(dt->routine.rückgaben) : 0;

        BIS_json_schreiber_t text;
        bis_json_schreiber_init(&text, u->server->bs);
        lsp_datentyp_formatieren(&text, dt, 0);
        BIS_text_t t = bis_json_schreiber_text(&text);
        typ->text = lsp_text_ablegen(u->speicher, t.daten, t.größe);
        bis_json_schreiber_zerstören(&text);

        schlüssel = lsp_text_ablegen(u->speicher, schlüssel.daten, schlüssel.größe);
        bis_tabelle_setzen(u->speicher, typen, schlüssel, typ);
    }
    return typen;
}

static const UMBAU_typ_t*
umbau_typ_bei(BIS_tabelle_t* typen, g32 von, g32 bis)
{
    char puffer[64];
    return bis_tabelle_suchen(typen, umbau_schlüssel(puffer, sizeof(puffer), von, bis));
}

static const UMBAU_typ_t*
umbau_typ(const UMBAU_t* u, g32 i)
{
    return umbau_typ_bei(u->typen, umbau_von(&u->baum, i), umbau_bis(&u->baum, i));
}

// Die Typen aller Ausdrücke im Teilbaum, der Reihe nach; leer, wenn die Wurzel keinen hat
static BIS_text_t
umbau_signatur(BIS_speicher_t* speicher, BIS_betriebssystem_t bs, const UMBAU_baum_t* b, BIS_tabelle_t* typen, g32 i)
{
    if (umbau_typ_bei(typen, umbau_von(b, i), umbau_bis(b, i)) == NULL)
    {
        return bis_text("");
    }
    BIS_json_schreiber_t text;
    bis_json_schreiber_init(&text, bs);
    for (g32 j = i; j < umbau_knoten(b, i)->ende; ++j)
    {
        if (!umbau_ist_ausdruck(b, j) || umbau_art(b, j) == AST_KNOTEN_AUSDRUCK_KLAMMER)
        {
            continue;
        }
        const UMBAU_typ_t* typ = umbau_typ_bei(typen, umbau_von(b, j), umbau_bis(b, j));
        if (typ != NULL)
        {
            bis_json_schreiber_roh(&text, typ->text.daten, typ->text.größe);
        }
        bis_json_schreiber_zeichen(&text, ';');
    }
    BIS_text_t t = bis_json_schreiber_text(&text);
    BIS_text_t erg = lsp_text_ablegen(speicher, t.daten, t.größe);
    bis_json_schreiber_zerstören(&text);
    return erg;
}

// --- Namen und Wirkungen ------------------------------------------------------------------------

static const SPF_name_stelle_t*
umbau_stelle(const UMBAU_t* u, g32 i)
{
    const SPF_name_stelle_t* s = spf_verzeichnis_stelle_bei(u->dok->verzeichnis, u->dok->quelle->name, umbau_von(&u->baum, i));
    return s != NULL && s->von == umbau_von(&u->baum, i) && s->bis == umbau_bis(&u->baum, i) ? s : NULL;
}

static BIS_text_t
umbau_name(const UMBAU_t* u, g32 i)
{
    BIS_text_t erg = {
        .daten = u->dok->quelle->inhalt.daten + umbau_von(&u->baum, i),
        .größe = umbau_bis(&u->baum, i) - umbau_von(&u->baum, i),
    };
    erg.länge = bis_text_länge(erg);
    return erg;
}

// Der Name, bei dem der Ort `i` beginnt (`a/b[c]` -> a); -1, wenn es keiner ist
static g32
umbau_wurzel(const UMBAU_baum_t* b, g32 i)
{
    for (;;)
    {
        g32 art = umbau_art(b, i);
        if (art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
        {
            return i;
        }
        if ((art != AST_KNOTEN_AUSDRUCK_KLAMMER && art != AST_KNOTEN_AUSDRUCK_EIGENSCHAFT &&
             art != AST_KNOTEN_AUSDRUCK_INDEX && art != AST_KNOTEN_AUSDRUCK_UNÄR) || umbau_knoten(b, i)->ende <= i + 1)
        {
            return -1;
        }
        i += 1;
    }
}

// Wird irgendwo die Adresse der Variable genommen? (`&x`, Methodenaufruf `x/M()`, `mit x`)
static w32
umbau_adresse_genommen(const UMBAU_t* u, BIS_text_t name)
{
    for (g32 i = 0; i < umbau_anzahl(&u->baum); ++i)
    {
        g32 kante = umbau_knoten(&u->baum, i)->kante;
        g32 ziel = -1;
        if (kante == UMBAU_KANTE_ADRESSE || kante == UMBAU_KANTE_MIT)
        {
            ziel = i;
        }
        else if (kante == UMBAU_KANTE_AUFRUF_BASIS && umbau_art(&u->baum, i) == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT)
        {
            ziel = i;
        }
        g32 w = ziel >= 0 ? umbau_wurzel(&u->baum, ziel) : -1;
        if (w >= 0 && bis_text_ist_gleich(umbau_name(u, w), name))
        {
            return true;
        }
    }
    return false;
}

// Die Routine, in der `i` steht; -1 auf oberster Ebene
static g32
umbau_routine(const UMBAU_baum_t* b, g32 i)
{
    while (i >= 0 && umbau_art(b, i) != AST_KNOTEN_AUSDRUCK_ROUTINE)
    {
        i = umbau_knoten(b, i)->eltern;
    }
    return i;
}

// Kann sich der Wert des Namens nur durch eine sichtbare Zuweisung an ihn selbst ändern?
static w32
umbau_name_beständig(const UMBAU_t* u, g32 i)
{
    const SPF_name_stelle_t* s = umbau_stelle(u, i);
    if (s == NULL)
    {
        return false;
    }
    if (s->art == SPF_NAME_KONSTANTE)
    {
        return true;
    }
    if ((s->art != SPF_NAME_VARIABLE && s->art != SPF_NAME_PARAMETER) || s->dekl_datei.daten == NULL ||
        !lsp_pfade_gleich(s->dekl_datei, u->dok->quelle->name))
    {
        return false;
    }
    g32 routine = umbau_routine(&u->baum, i);
    return routine >= 0 && s->dekl_von >= umbau_von(&u->baum, routine) && s->dekl_von < umbau_bis(&u->baum, routine) &&
        !umbau_adresse_genommen(u, umbau_name(u, i));
}

static w32
umbau_ist_umwandlung(const UMBAU_t* u, g32 aufruf)
{
    static const char* namen[] = { "G8", "G16", "G32", "G64", "G128", "N8", "N16", "N32", "N64", "N128", "D32", "D64" };
    g32 basis = aufruf + 1;
    if (basis >= umbau_knoten(&u->baum, aufruf)->ende || umbau_art(&u->baum, basis) != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        return false;
    }
    BIS_text_t name = umbau_name(u, basis);
    for (size_t i = 0; i < sizeof(namen) / sizeof(namen[0]); ++i)
    {
        if (bis_text_ist_gleich(name, bis_text((char*)namen[i])))
        {
            return true;
        }
    }
    return false;
}

static w32
umbau_ist_einfacher_typ(const UMBAU_typ_t* typ)
{
    return typ != NULL && (typ->art == SPF_DATENTYP_ART_GANZE_ZAHL || typ->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL ||
        typ->art == SPF_DATENTYP_ART_BOOL || typ->art == SPF_DATENTYP_ART_TEXT || typ->art == SPF_DATENTYP_ART_ZEIGER);
}

// Kann die Auswertung von `i` selbst etwas bewirken? Überladene Operatoren sind Aufrufe.
static w32
umbau_knoten_wirkt(const UMBAU_t* u, g32 i)
{
    if (!umbau_ist_ausdruck(&u->baum, i))
    {
        return false;
    }
    switch (umbau_art(&u->baum, i))
    {
        case AST_KNOTEN_AUSDRUCK_AUFRUF:
            return !umbau_ist_umwandlung(u, i);
        case AST_KNOTEN_AUSDRUCK_ODER_ERGO:
        case AST_KNOTEN_AUSDRUCK_AUSFÜHREN:
        case AST_KNOTEN_AUSDRUCK_ERWEITERUNG: // was daraus wird, steht hier noch nicht fest
            return true;
        case AST_KNOTEN_AUSDRUCK_BINÄR:
        {
            const UMBAU_typ_t* links = umbau_typ(u, umbau_kern(&u->baum, i + 1));
            // Literale haben nicht immer einen Typ; überladen sein können sie nicht
            g32 art = umbau_art(&u->baum, umbau_kern(&u->baum, i + 1));
            return art != AST_KNOTEN_AUSDRUCK_GANZZAHL && art != AST_KNOTEN_AUSDRUCK_DEZIMALZAHL &&
                !umbau_ist_einfacher_typ(links);
        }
        case AST_KNOTEN_AUSDRUCK_INDEX:
        {
            const UMBAU_typ_t* basis = umbau_typ(u, umbau_kern(&u->baum, i + 1));
            return basis == NULL || (basis->art != SPF_DATENTYP_ART_FELD && basis->art != SPF_DATENTYP_ART_ZEIGER &&
                basis->art != SPF_DATENTYP_ART_BÜNDEL && basis->art != SPF_DATENTYP_ART_TEXT);
        }
        default:
            return false;
    }
}

static w32
umbau_wirkt(const UMBAU_t* u, g32 i)
{
    for (g32 j = i; j < umbau_knoten(&u->baum, i)->ende; ++j)
    {
        if (umbau_knoten_wirkt(u, j))
        {
            return true;
        }
    }
    return false;
}

// Liefert die Auswertung von `i` vor und nach einem Aufruf denselben Wert?
static w32
umbau_beständig(const UMBAU_t* u, g32 i)
{
    for (g32 j = i; j < umbau_knoten(&u->baum, i)->ende; ++j)
    {
        SYN_knoten_t* k = umbau_knoten(&u->baum, j)->k;
        if (!umbau_ist_ausdruck(&u->baum, j) || umbau_knoten(&u->baum, j)->kante == UMBAU_KANTE_FELDNAME)
        {
            continue;
        }
        switch (k->art)
        {
            case AST_KNOTEN_AUSDRUCK_GANZZAHL:
            case AST_KNOTEN_AUSDRUCK_DEZIMALZAHL:
            case AST_KNOTEN_AUSDRUCK_TEXT:
            case AST_KNOTEN_AUSDRUCK_EINBETTEN:
            case AST_KNOTEN_AUSDRUCK_KLAMMER:
                break;
            case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
                if (!umbau_name_beständig(u, j))
                {
                    return false;
                }
                break;
            case AST_KNOTEN_AUSDRUCK_UNÄR:
                if (k->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_DEREF || k->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_ADRESSE)
                {
                    return false;
                }
                break;
            case AST_KNOTEN_AUSDRUCK_BINÄR:
                if (k->ausdruck->binär.op == AST_AUSDRUCK_BINÄR_DIVISION ||
                    k->ausdruck->binär.op == AST_AUSDRUCK_BINÄR_MODULO || umbau_knoten_wirkt(u, j))
                {
                    return false;
                }
                break;
            case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
            {
                const UMBAU_typ_t* basis = umbau_typ(u, umbau_kern(&u->baum, j + 1));
                if (basis == NULL || (basis->art != SPF_DATENTYP_ART_SCHABLONE && basis->art != SPF_DATENTYP_ART_VEREINIGUNG))
                {
                    return false;
                }
                break;
            }
            default:
                return false;
        }
    }
    return true;
}

// Darf der Ausdruck `i` vor die Anweisung `anweisung` gezogen werden, ohne dass sich etwas ändert?
static w32
umbau_verschiebbar(const UMBAU_t* u, g32 anweisung, g32 i)
{
    const UMBAU_baum_t* b = &u->baum;
    g32 weg[64];
    g32 tiefe = 0;
    for (g32 j = i; j != anweisung; j = umbau_knoten(b, j)->eltern)
    {
        if (j < 0 || tiefe >= 64)
        {
            return false;
        }
        weg[tiefe++] = j;
    }

    w32 wirkt = umbau_wirkt(u, i);
    w32 ort = false; // steht als Ort da, nicht als Wert
    for (g32 t = tiefe - 1; t >= 0; --t)
    {
        g32 kind = weg[t];
        g32 eltern = umbau_knoten(b, kind)->eltern;
        SYN_knoten_t* e = umbau_knoten(b, eltern)->k;
        switch (umbau_knoten(b, kind)->kante)
        {
            case UMBAU_KANTE_LINKS:
            case UMBAU_KANTE_ADRESSE: ort = true; break;
            case UMBAU_KANTE_INDEX:   ort = false; break;
            case UMBAU_KANTE_BIN_RECHTS:
                if (e->ausdruck->binär.op == AST_AUSDRUCK_BINÄR_LUND || e->ausdruck->binär.op == AST_AUSDRUCK_BINÄR_LODER)
                {
                    return false; // wird nur manchmal ausgewertet
                }
                break;
            case UMBAU_KANTE_DEKL:
            case UMBAU_KANTE_INIT:
            case UMBAU_KANTE_RECHTS:
            case UMBAU_KANTE_WERT:
            case UMBAU_KANTE_BEDINGUNG:
            case UMBAU_KANTE_BIN_LINKS:
            case UMBAU_KANTE_UNÄR:
            case UMBAU_KANTE_KLAMMER:
            case UMBAU_KANTE_INDEX_BASIS:
            case UMBAU_KANTE_BASIS:
            case UMBAU_KANTE_ARGUMENT:
            case UMBAU_KANTE_ELEMENT:
                break;
            default:
                return false;
        }

        // Was vorher ausgewertet wird (bei Zuweisungen: die andere Seite), darf nichts bewirken
        for (g32 g = eltern + 1; g < umbau_knoten(b, eltern)->ende; g = umbau_knoten(b, g)->ende)
        {
            w32 andere_seite = e->kategorie == AST_KNOTEN_KATEGORIE_ANWEISUNG &&
                e->art == AST_KNOTEN_ANWEISUNG_ZUWEISUNG && g != kind;
            if (g == kind || (g > kind && !andere_seite))
            {
                continue;
            }
            if (umbau_wirkt(u, g))
            {
                return false;
            }
            if (!wirkt)
            {
                continue;
            }
            // Der Aufruf liefe früher: Was vorher gelesen wird, darf er nicht ändern können
            g32 kern = umbau_kern(b, g);
            if (umbau_knoten(b, g)->kante == UMBAU_KANTE_LINKS && umbau_art(b, kern) == AST_KNOTEN_AUSDRUCK_BEZEICHNER &&
                (e->art == AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG ||
                 e->anweisung->zuweisung.op->art == SPF_GLIED_ZUWEISUNG))
            {
                continue; // wird nicht gelesen
            }
            if (umbau_knoten(b, g)->kante == UMBAU_KANTE_AUFRUF_BASIS)
            {
                g32 w = umbau_wurzel(b, kern);
                const SPF_name_stelle_t* s = w >= 0 && w != kern ? umbau_stelle(u, w) : NULL;
                if (s != NULL && (s->art == SPF_NAME_VARIABLE || s->art == SPF_NAME_PARAMETER) && !umbau_name_beständig(u, w))
                {
                    return false;
                }
                continue;
            }
            if (!umbau_beständig(u, g))
            {
                return false;
            }
        }
    }
    return !ort;
}

// --- Literale -----------------------------------------------------------------------------------

// Ein Literal hat keinen eigenen Typ: Es rechnet im Typ seiner Umgebung (`d64wert + 0,1`), auch wenn
// die Analyse an ihm den Vorgabetyp vermerkt. Für sich allein wäre `0,1` ein D32.

// Besteht `i` nur aus Literalen und Konstanten? `name` zählt dazu (die einzusetzende Variable)
static w32
umbau_nur_literale(const UMBAU_t* u, g32 i, BIS_text_t name)
{
    for (g32 j = i; j < umbau_knoten(&u->baum, i)->ende; ++j)
    {
        SYN_knoten_t* k = umbau_knoten(&u->baum, j)->k;
        switch (k->art)
        {
            case AST_KNOTEN_AUSDRUCK_GANZZAHL:
            case AST_KNOTEN_AUSDRUCK_DEZIMALZAHL:
            case AST_KNOTEN_AUSDRUCK_KLAMMER:
            case AST_KNOTEN_AUSDRUCK_BINÄR:
                break;
            case AST_KNOTEN_AUSDRUCK_UNÄR:
                if (k->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_DEREF || k->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_ADRESSE)
                {
                    return false;
                }
                break;
            case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
            {
                const SPF_name_stelle_t* s = umbau_stelle(u, j);
                if (!bis_text_ist_gleich(umbau_name(u, j), name) && (s == NULL || s->art != SPF_NAME_KONSTANTE))
                {
                    return false;
                }
                break;
            }
            default:
                return false;
        }
    }
    return true;
}

static BIS_text_t
umbau_typ_text(const UMBAU_t* u, g32 i)
{
    const UMBAU_typ_t* typ = umbau_typ(u, i);
    return typ != NULL ? typ->text : bis_text("");
}

static BIS_text_t
umbau_quelltext(const UMBAU_t* u, const SYN_knoten_t* k)
{
    if (k == NULL)
    {
        return bis_text("");
    }
    return lsp_text_ablegen(u->speicher, u->dok->quelle->inhalt.daten + k->spanne.von.versatz,
        k->spanne.bis.versatz - k->spanne.von.versatz);
}

// Der Ergebnistyp, wie er geschrieben steht, für den Wert `i` eines `ergo`
static BIS_text_t
umbau_rückgabetyp(const UMBAU_t* u, g32 i)
{
    const UMBAU_baum_t* b = &u->baum;
    g32 anweisung = umbau_knoten(b, i)->eltern;
    g32 routine = umbau_routine(b, anweisung);
    if (routine < 0 || umbau_art(b, anweisung) != AST_KNOTEN_ANWEISUNG_RES)
    {
        return bis_text("");
    }
    g32 stelle = 0;
    for (g32 j = anweisung + 1; j < i; j = umbau_knoten(b, j)->ende)
    {
        stelle += 1;
    }
    SYN_anweisung_t* ergo = umbau_knoten(b, anweisung)->k->anweisung;
    for (g32 e = 0; e < bis_feld_anzahl(ergo->res.einträge); ++e)
    {
        SYN_ergo_eintrag_t* eintrag = bis_feld_zgr_element(ergo->res.einträge, e);
        if (eintrag->ist_benamt)
        {
            return bis_text("");
        }
    }
    SYN_ausdruck_t* r = umbau_knoten(b, routine)->k->ausdruck;
    if (stelle < bis_feld_anzahl(r->routine.rückgaben))
    {
        SYN_rückgabe_eintrag_t* eintrag = bis_feld_zgr_element(r->routine.rückgaben, stelle);
        return umbau_quelltext(u, eintrag->spezifizierung);
    }
    return stelle == 0 ? umbau_quelltext(u, r->routine.rückgabe) : bis_text("");
}

// Der Typ, in dem ein Literal an der Stelle `i` rechnete; leer, wenn er nicht feststeht.
// `durch_rechnung`: auf dem Weg dorthin liegt ein Operator zwischen Literalen
static BIS_text_t
umbau_kontext(const UMBAU_t* u, g32 i, BIS_text_t name, w32* durch_rechnung)
{
    const UMBAU_baum_t* b = &u->baum;
    for (;;)
    {
        g32 p = umbau_knoten(b, i)->eltern;
        g32 kante = umbau_knoten(b, i)->kante;
        if (p < 0)
        {
            break;
        }
        SYN_knoten_t* eltern = umbau_knoten(b, p)->k;
        if (kante == UMBAU_KANTE_KLAMMER || kante == UMBAU_KANTE_UNÄR)
        {
            i = p;
            continue;
        }
        if (kante == UMBAU_KANTE_BIN_LINKS || kante == UMBAU_KANTE_BIN_RECHTS)
        {
            g32 op = eltern->ausdruck->binär.op;
            w32 versatz = op == AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS || op == AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS;
            if (versatz && kante == UMBAU_KANTE_BIN_RECHTS)
            {
                break; // die Schiebeweite richtet sich nicht nach der anderen Seite
            }
            g32 andere = kante == UMBAU_KANTE_BIN_LINKS ? umbau_knoten(b, i)->ende : p + 1;
            if (!versatz && !umbau_nur_literale(u, andere, name))
            {
                return umbau_typ_text(u, umbau_kern(b, andere));
            }
            *durch_rechnung = true;
            w32 vergleich = op >= AST_AUSDRUCK_BINÄR_GLEICH && op <= AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH;
            if (vergleich)
            {
                break;
            }
            i = p;
            continue;
        }
        if (kante == UMBAU_KANTE_INIT && eltern->kategorie == AST_KNOTEN_KATEGORIE_DEKLARATION)
        {
            return umbau_quelltext(u, eltern->deklaration->spezifizierung);
        }
        if (kante == UMBAU_KANTE_RECHTS)
        {
            return umbau_typ_text(u, umbau_kern(b, p + 1));
        }
        if (kante == UMBAU_KANTE_WERT)
        {
            return umbau_rückgabetyp(u, i);
        }
        break;
    }
    return bis_text("");
}

static w32
umbau_ist_zahltyp(BIS_text_t typ)
{
    if (typ.größe < 2 || (typ.daten[0] != 'G' && typ.daten[0] != 'N' && typ.daten[0] != 'D'))
    {
        return false;
    }
    for (g64 i = 1; i < typ.größe; ++i)
    {
        if (!isdigit((unsigned char)typ.daten[i]))
        {
            return false;
        }
    }
    return true;
}

// --- Schmale ganze Zahlen -----------------------------------------------------------------------

// G8, N8, G16 und N16 rechnen neben einem Literal in 32 Bit (`n8wert +% 10` kann 260 ergeben);
// gekürzt wird erst beim Speichern. Ein Umbau darf dieses Kürzen weder einfügen noch entfernen.
static w32
umbau_ist_schmal(BIS_text_t typ)
{
    return bis_text_ist_gleich(typ, bis_text("G8")) || bis_text_ist_gleich(typ, bis_text("N8")) ||
        bis_text_ist_gleich(typ, bis_text("G16")) || bis_text_ist_gleich(typ, bis_text("N16"));
}

static w32
umbau_ist_operator(g32 art)
{
    return art == AST_KNOTEN_AUSDRUCK_BINÄR || art == AST_KNOTEN_AUSDRUCK_UNÄR;
}

// Ist `i` (ohne Klammern) Operand eines Operators?
static w32
umbau_ist_operand(const UMBAU_baum_t* b, g32 i)
{
    return umbau_ist_operator(umbau_art(b, umbau_knoten(b, umbau_schale(b, i))->eltern));
}

// --- Gemeinsames --------------------------------------------------------------------------------

// Fehlerfrei analysiert? Sonst gibt es keine Umbauten
static w32
umbau_fehlerfrei(const SPF_lsp_dokument_t* dok)
{
    for (g32 i = 0; i < bis_feld_anzahl(dok->diagnostik->meldungen); ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(dok->diagnostik->meldungen, i);
        if (m->fehler->schwere == SPF_DIAGNOSTIK_SCHWERE_FEHLER)
        {
            return false;
        }
    }
    return true;
}

static SYN_asb_t*
umbau_parsen(UMBAU_t* u, BIS_text_t inhalt)
{
    SPF_schöpfer_t* schöpfer = u->speicher->Anfordern(u->speicher, (g64)sizeof(SPF_schöpfer_t));
    *schöpfer = spf_schöpfer(u->speicher, u->speicher, u->server->bs);
    schöpfer->erweiterungen = u->server->erweiterungen;
    spf_schöpfer_datei_leser_setzen(schöpfer, lsp_overlay_datei_lesen, u->server);
    SPF_lexer_t* lexer = spf_lexer(u->speicher, u->dok->quelle->name, inhalt);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);
    SPF_syntax_t* syntax = spf_syntax(schöpfer, u->dok->quelle->name, glieder);
    return spf_syn_starten(syntax, 0);
}

static w32
umbau_vorbereiten(UMBAU_t* u)
{
    SYN_asb_t* asb = umbau_parsen(u, u->dok->quelle->inhalt);
    umbau_baum_bauen(&u->baum, u->speicher, asb, u->dok->quelle->name);
    u->typen = umbau_typen_sammeln(u, u->dok);
    return umbau_anzahl(&u->baum) > 0;
}

// Stellen nach dem Ändern: `änderungen` sind aufsteigend und überschneiden sich nicht
static g32
umbau_versatz_danach(const LSP_einfügung_t* änderungen, g32 anzahl, g32 stelle)
{
    g32 erg = stelle;
    for (g32 i = 0; i < anzahl && änderungen[i].von < stelle; ++i)
    {
        erg += (g32)änderungen[i].text.größe - (änderungen[i].bis - änderungen[i].von);
    }
    return erg;
}

static BIS_text_t
umbau_anwenden(UMBAU_t* u, const LSP_einfügung_t* änderungen, g32 anzahl)
{
    BIS_text_t inhalt = u->dok->quelle->inhalt;
    g64 größe = inhalt.größe;
    for (g32 i = 0; i < anzahl; ++i)
    {
        größe += änderungen[i].text.größe - (änderungen[i].bis - änderungen[i].von);
    }
    char* neu = u->speicher->Anfordern(u->speicher, größe + 1);
    g64 n = 0;
    g32 gelesen = 0;
    for (g32 i = 0; i < anzahl; ++i)
    {
        memcpy(neu + n, inhalt.daten + gelesen, (size_t)(änderungen[i].von - gelesen));
        n += änderungen[i].von - gelesen;
        if (änderungen[i].text.größe > 0)
        {
            memcpy(neu + n, änderungen[i].text.daten, (size_t)änderungen[i].text.größe);
        }
        n += änderungen[i].text.größe;
        gelesen = änderungen[i].bis;
    }
    memcpy(neu + n, inhalt.daten + gelesen, (size_t)(inhalt.größe - gelesen));
    neu[größe] = '\0';
    return bis_text(neu);
}

// Analysiert den geänderten Text. Wahr, wenn er fehlerfrei ist und an jeder `stelle` (Bereich eines
// Ausdrucks im neuen Text) Ausdrücke mit der Signatur `soll` stehen (leer: nur fehlerfrei).
static w32
umbau_probe(
    UMBAU_t* u,
    BIS_text_t neu,
    const LSP_einfügung_t* stellen,
    g32 anzahl,
    BIS_text_t soll)
{
    // Eigenes Dokument, das nicht beim Server liegt
    SPF_lsp_dokument_t probe = {
        .aktiv = true,
        .pfad_puffer = u->dok->pfad_puffer,
        .pfad_länge = u->dok->pfad_länge,
        .text_puffer = (char*)neu.daten,
        .text_länge = neu.größe,
    };
    lsp_dokument_analysieren(u->server, &probe, true);
    w32 erg = probe.diagnostik != NULL && umbau_fehlerfrei(&probe);
    if (erg)
    {
        UMBAU_baum_t baum;
        umbau_baum_bauen(&baum, u->speicher, umbau_parsen(u, neu), u->dok->quelle->name);
        BIS_tabelle_t* typen = umbau_typen_sammeln(u, &probe);
        for (g32 s = 0; soll.größe > 0 && erg && s < anzahl; ++s)
        {
            erg = false;
            for (g32 i = 0; i < umbau_anzahl(&baum); ++i)
            {
                if (umbau_ist_ausdruck(&baum, i) && umbau_von(&baum, i) == stellen[s].von &&
                    umbau_bis(&baum, i) == stellen[s].bis)
                {
                    erg = bis_text_ist_gleich(umbau_signatur(u->speicher, u->server->bs, &baum, typen, i), soll);
                    break;
                }
            }
        }
    }
    lsp_dokument_analyse_freigeben(&probe);
    return erg;
}

static void
umbau_schreiben(
    LSP_korrekturen_t* k,
    const char* titel,
    const char* art,
    const LSP_einfügung_t* änderungen,
    g32 anzahl)
{
    BIS_json_schreiber_t* body = k->body;
    if (k->anzahl++ > 0)
    {
        bis_json_schreiber_zeichen(body, ',');
    }
    bis_json_schreiber_cstr(body, "{\"title\":");
    bis_json_schreiber_str(body, bis_text((char*)titel));
    bis_json_schreiber_cstr(body, ",\"kind\":");
    bis_json_schreiber_str(body, bis_text((char*)art));
    bis_json_schreiber_cstr(body, ",\"edit\":{\"changes\":{");
    bis_json_schreiber_str(body, k->uri);
    bis_json_schreiber_cstr(body, ":[");
    for (g32 i = 0; i < anzahl; ++i)
    {
        SPF_quelle_position_t a = spf_quelle_position(k->dok->quelle, änderungen[i].von);
        SPF_quelle_position_t b = spf_quelle_position(k->dok->quelle, änderungen[i].bis);
        bis_json_schreiber_cstr(body, i > 0 ? ",{\"range\":" : "{\"range\":");
        lsp_bereich_schreiben(body, a.zeile - 1, a.spalte_utf16 - 1, b.zeile - 1, b.spalte_utf16 - 1);
        bis_json_schreiber_cstr(body, ",\"newText\":");
        bis_json_schreiber_str(body, änderungen[i].text);
        bis_json_schreiber_zeichen(body, '}');
    }
    bis_json_schreiber_cstr(body, "]}}}");
}

// --- Ausdruck in Variable herausziehen ----------------------------------------------------------

// Die Glieder im Bereich, durch Leerzeichen getrennt: gleiche Schreibweise ohne Abstände
static BIS_text_t
umbau_schreibweise(UMBAU_t* u, g32 von, g32 bis)
{
    BIS_json_schreiber_t text;
    bis_json_schreiber_init(&text, u->server->bs);
    for (g32 i = 0; i < bis_feld_anzahl(u->dok->glieder); ++i)
    {
        SPF_glied_t* g = bis_feld_zgr_element(u->dok->glieder, i);
        g32 a = g->spanne.von.versatz;
        g32 b = g->spanne.bis.versatz;
        if (a >= von && b <= bis && b > a)
        {
            bis_json_schreiber_roh(&text, u->dok->quelle->inhalt.daten + a, b - a);
            bis_json_schreiber_zeichen(&text, ' ');
        }
    }
    BIS_text_t t = bis_json_schreiber_text(&text);
    BIS_text_t erg = lsp_text_ablegen(u->speicher, t.daten, t.größe);
    bis_json_schreiber_zerstören(&text);
    return erg;
}

// Ein in der Datei noch nicht vorkommender Name
static BIS_text_t
umbau_freier_name(UMBAU_t* u, const char* stamm)
{
    char name[64];
    for (g32 n = 1; n < UMBAU_NAMEN_MAX; ++n)
    {
        int länge = n == 1 ? snprintf(name, sizeof(name), "%s", stamm)
                           : snprintf(name, sizeof(name), "%s%d", stamm, (int)n);
        w32 belegt = false;
        for (g32 i = 0; !belegt && i < bis_feld_anzahl(u->dok->glieder); ++i)
        {
            SPF_glied_t* g = bis_feld_zgr_element(u->dok->glieder, i);
            belegt = g->art == SPF_GLIED_BEZEICHNER && bis_text_ist_gleich(g->text, bis_text(name));
        }
        if (!belegt)
        {
            return lsp_text_ablegen(u->speicher, name, länge);
        }
    }
    return bis_text("");
}

// Steht `i` im Kopf der Anweisung (nicht in einer Anweisung eines Blocks darin)?
static w32
umbau_im_kopf(const UMBAU_baum_t* b, g32 anweisung, g32 i)
{
    for (g32 j = i; j != anweisung; j = umbau_knoten(b, j)->eltern)
    {
        if (j < 0 || umbau_knoten(b, j)->kante == UMBAU_KANTE_BLOCK)
        {
            return false;
        }
    }
    return true;
}

static void
umbau_herausziehen(LSP_korrekturen_t* k, UMBAU_t* u, g32 von, g32 bis)
{
    const UMBAU_baum_t* b = &u->baum;
    BIS_text_t inhalt = u->dok->quelle->inhalt;

    // Genau ein Ausdruck markiert, mit oder ohne seine Klammern
    g32 n = -1;
    for (g32 i = 0; n < 0 && i < umbau_anzahl(b); ++i)
    {
        if (umbau_ist_ausdruck(b, i) && umbau_von(b, i) == von && umbau_bis(b, i) == bis)
        {
            n = umbau_kern(b, i);
        }
    }
    if (n < 0)
    {
        return;
    }
    g32 schale = umbau_schale(b, n);
    g32 anweisung = n;
    while (anweisung >= 0 && umbau_knoten(b, anweisung)->kante != UMBAU_KANTE_BLOCK)
    {
        anweisung = umbau_knoten(b, anweisung)->eltern;
    }
    const UMBAU_typ_t* typ = umbau_typ(u, n);
    if (anweisung < 0 || typ == NULL || typ->art == SPF_DATENTYP_ART_EINHEIT ||
        (typ->art == SPF_DATENTYP_ART_FELD && typ->anzahl >= 0))
    {
        return;
    }
    // Eine Anweisung, die nur aus dem Ausdruck besteht, hat keinen Wert, den man benennen könnte
    g32 über = umbau_knoten(b, schale)->eltern;
    if (umbau_art(b, über) == AST_KNOTEN_ANWEISUNG_AUSDRUCK)
    {
        return;
    }
    // Ein Name allein muss für einen Wert stehen, nicht für einen Typ oder ein Modul
    if (umbau_art(b, n) == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        const SPF_name_stelle_t* s = umbau_stelle(u, n);
        if (s == NULL || (s->art != SPF_NAME_VARIABLE && s->art != SPF_NAME_KONSTANTE &&
                          s->art != SPF_NAME_PARAMETER && s->art != SPF_NAME_ROUTINE))
        {
            return;
        }
    }
    // Als Basis eines Feldzugriffs zählt der Ort, eine Kopie wäre etwas anderes
    g32 kante = umbau_knoten(b, schale)->kante;
    if ((kante == UMBAU_KANTE_BASIS || kante == UMBAU_KANTE_INDEX_BASIS) &&
        (typ->art == SPF_DATENTYP_ART_SCHABLONE || typ->art == SPF_DATENTYP_ART_VEREINIGUNG || typ->art == SPF_DATENTYP_ART_FELD ||
            typ->art == SPF_DATENTYP_ART_BÜNDEL))
    {
        return;
    }
    if (umbau_art(b, n) == AST_KNOTEN_AUSDRUCK_AUFRUF)
    {
        const UMBAU_typ_t* routine = umbau_typ(u, umbau_kern(b, n + 1));
        if (routine != NULL && routine->rückgaben > 1)
        {
            return;
        }
    }
    if (!umbau_verschiebbar(u, anweisung, n))
    {
        return;
    }
    // Die neue Variable kürzt; das darf nur, wo ohnehin gleich in diesem Typ gespeichert wird
    if (umbau_ist_schmal(typ->text) && umbau_ist_operator(umbau_art(b, n)))
    {
        w32 teil = false;
        BIS_text_t ziel = umbau_kontext(u, schale, bis_text(""), &teil);
        if ((kante != UMBAU_KANTE_INIT && kante != UMBAU_KANTE_RECHTS) || !bis_text_ist_gleich(ziel, typ->text))
        {
            return;
        }
    }

    BIS_text_t signatur = umbau_signatur(u->speicher, u->server->bs, b, u->typen, n);
    BIS_text_t schreibweise = umbau_schreibweise(u, umbau_von(b, n), umbau_bis(b, n));
    BIS_text_t name = umbau_freier_name(u, "neu");
    if (signatur.größe <= 0 || name.größe <= 0)
    {
        return;
    }

    // Die Stellen: der markierte Ausdruck und, ohne Aufruf darin, seine Wiederholungen in der Anweisung
    g32 gesamt = 0;
    BIS_SegmentFeld(g32) stellen;
    bis_sf_init(&stellen);
    w32 wirkt = umbau_wirkt(u, n);
    for (g32 i = anweisung; i < umbau_knoten(b, anweisung)->ende; ++i)
    {
        if (!umbau_ist_ausdruck(b, i) || umbau_art(b, i) != umbau_art(b, n) ||
            !umbau_im_kopf(b, anweisung, i) ||
            !bis_text_ist_gleich(umbau_schreibweise(u, umbau_von(b, i), umbau_bis(b, i)), schreibweise))
        {
            continue;
        }
        gesamt += 1;
        if (i == n || (!wirkt && umbau_verschiebbar(u, anweisung, i) &&
                       bis_text_ist_gleich(umbau_signatur(u->speicher, u->server->bs, b, u->typen, i), signatur)))
        {
            bis_sf_hinzufügen(u->speicher, &stellen, i);
        }
    }

    // Einfügen: auf eigener Zeile, wenn die Anweisung eine hat, sonst direkt davor
    g32 anfang = umbau_von(b, anweisung);
    g32 zeile = anfang;
    while (zeile > 0 && (inhalt.daten[zeile - 1] == ' ' || inhalt.daten[zeile - 1] == '\t'))
    {
        zeile -= 1;
    }
    w32 eigene_zeile = zeile == 0 || inhalt.daten[zeile - 1] == '\n';
    const char* umbruch = zeile >= 2 && inhalt.daten[zeile - 2] == '\r' ? "\r\n" : "\n";

    g32 anzahl = (g32)bis_sf_anzahl(&stellen) + 1;
    LSP_einfügung_t* änderungen = u->speicher->Anfordern(u->speicher, (g64)anzahl * (g64)sizeof(LSP_einfügung_t));
    for (g32 i = 1; i < anzahl; ++i)
    {
        g32 s = umbau_schale(b, bis_sf_wert(&stellen, i - 1));
        änderungen[i] = (LSP_einfügung_t){ .von = umbau_von(b, s), .bis = umbau_bis(b, s), .text = name };
    }

    // Erst ohne Typ; ändert sich dadurch ein Typ, mit dem bisherigen
    BIS_text_t typ_text = typ->text;
    g32 erster = 0;
    w32 literal = false;
    if (umbau_nur_literale(u, n, bis_text("")))
    {
        w32 teil_einer_rechnung = false;
        BIS_text_t kontext = umbau_kontext(u, n, bis_text(""), &teil_einer_rechnung);
        // Ohne festen Typ der Umgebung ist bei Dezimalzahlen die Genauigkeit unbekannt
        if (kontext.größe == 0 && typ->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL)
        {
            return;
        }
        // Ganze Zahlen unter sich rechnen in G32; mit einer Variable eines anderen Typs nicht mehr
        if (teil_einer_rechnung && typ->art == SPF_DATENTYP_ART_GANZE_ZAHL &&
            !bis_text_ist_gleich(kontext, bis_text("G32")))
        {
            return;
        }
        // Als Variable rechnete der Nachbar nicht mehr in 32 Bit
        if (umbau_ist_schmal(kontext) && umbau_ist_operand(b, n))
        {
            return;
        }
        literal = umbau_ist_zahltyp(kontext) && !bis_text_ist_gleich(kontext, typ->text);
        if (literal)
        {
            typ_text = kontext;
            erster = 1;
        }
    }
    for (g32 mit_typ = erster; mit_typ < 2; ++mit_typ)
    {
        BIS_json_schreiber_t text;
        bis_json_schreiber_init(&text, u->server->bs);
        bis_json_schreiber_roh(&text, name.daten, name.größe);
        if (mit_typ)
        {
            bis_json_schreiber_cstr(&text, " | ");
            bis_json_schreiber_roh(&text, typ_text.daten, typ_text.größe);
            bis_json_schreiber_cstr(&text, " = ");
        }
        else
        {
            bis_json_schreiber_cstr(&text, " |= ");
        }
        g32 kopf = (g32)bis_json_schreiber_text(&text).größe;
        g32 länge = umbau_bis(b, n) - umbau_von(b, n);
        bis_json_schreiber_roh(&text, inhalt.daten + umbau_von(b, n), länge);
        bis_json_schreiber_cstr(&text, eigene_zeile ? "." : ". ");
        if (eigene_zeile)
        {
            bis_json_schreiber_cstr(&text, umbruch);
            bis_json_schreiber_roh(&text, inhalt.daten + zeile, anfang - zeile);
        }
        BIS_text_t t = bis_json_schreiber_text(&text);
        änderungen[0] = (LSP_einfügung_t){ .von = anfang, .bis = anfang, .text = lsp_text_ablegen(u->speicher, t.daten, t.größe) };
        bis_json_schreiber_zerstören(&text);

        LSP_einfügung_t init = { .von = anfang + kopf, .bis = anfang + kopf + länge };
        // Beim Literal mit ausgeschriebenem Typ darf an ihm selbst nun dieser vermerkt sein
        if (umbau_probe(u, umbau_anwenden(u, änderungen, anzahl), &init, 1, literal ? bis_text("") : signatur))
        {
            char titel[128];
            g32 ersetzt = anzahl - 1;
            if (gesamt <= 1)
            {
                snprintf(titel, sizeof(titel), "In Variable herausziehen");
            }
            else if (ersetzt == gesamt)
            {
                snprintf(titel, sizeof(titel), "In Variable herausziehen (%d Vorkommen)", (int)gesamt);
            }
            else
            {
                snprintf(titel, sizeof(titel), "In Variable herausziehen (%d von %d Vorkommen)", (int)ersetzt, (int)gesamt);
            }
            umbau_schreiben(k, titel, "refactor.extract", änderungen, anzahl);
            return;
        }
    }
}

// --- Variable einsetzen -------------------------------------------------------------------------

static w32
umbau_ist_atom(g32 art)
{
    return art == AST_KNOTEN_AUSDRUCK_GANZZAHL || art == AST_KNOTEN_AUSDRUCK_DEZIMALZAHL ||
        art == AST_KNOTEN_AUSDRUCK_TEXT || art == AST_KNOTEN_AUSDRUCK_EINBETTEN ||
        art == AST_KNOTEN_AUSDRUCK_BEZEICHNER ||
        art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT || art == AST_KNOTEN_AUSDRUCK_INDEX ||
        art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ;
}

// Steht dort ein ganzer Ausdruck, den keine Nachbarn anders binden können?
static w32
umbau_steht_frei(g32 kante)
{
    return kante == UMBAU_KANTE_ARGUMENT || kante == UMBAU_KANTE_WERT || kante == UMBAU_KANTE_INIT ||
        kante == UMBAU_KANTE_RECHTS || kante == UMBAU_KANTE_BEDINGUNG || kante == UMBAU_KANTE_INDEX ||
        kante == UMBAU_KANTE_KLAMMER;
}

// Liest die Verwendung nur den Wert? (kein Ziel, keine Adresse, kein Empfänger)
static w32
umbau_nur_gelesen(const UMBAU_t* u, g32 i, w32* in_final)
{
    const UMBAU_baum_t* b = &u->baum;
    w32 index = false;
    for (g32 j = i; j >= 0; j = umbau_knoten(b, j)->eltern)
    {
        switch (umbau_knoten(b, j)->kante)
        {
            case UMBAU_KANTE_INDEX: index = true; break;
            case UMBAU_KANTE_LINKS:
                if (!index) return false;
                break;
            case UMBAU_KANTE_ADRESSE:
                if (!index) return false;
                break;
            case UMBAU_KANTE_AUFRUF_BASIS:
            case UMBAU_KANTE_MIT:
            case UMBAU_KANTE_AUSFÜHREN:
                return false;
            case UMBAU_KANTE_FINAL: *in_final = true; break;
            default: break;
        }
    }
    return true;
}

// Die Anweisung von Block `block`, in der `i` steht; -1, wenn keine
static g32
umbau_anweisung_in(const UMBAU_baum_t* b, g32 block, g32 i)
{
    while (i >= 0 && umbau_knoten(b, i)->eltern != block)
    {
        i = umbau_knoten(b, i)->eltern;
    }
    return i;
}

// Wird `name` nach `ab` im Block neu belegt: Zuweisung, Mehrfachzuweisung oder neue Deklaration?
static w32
umbau_neu_belegt(const UMBAU_t* u, g32 block, g32 ab, BIS_text_t name)
{
    const UMBAU_baum_t* b = &u->baum;
    for (g32 i = ab; i < umbau_knoten(b, block)->ende; ++i)
    {
        SYN_knoten_t* k = umbau_knoten(b, i)->k;
        if (umbau_knoten(b, i)->kante == UMBAU_KANTE_LINKS)
        {
            g32 w = umbau_wurzel(b, i);
            if (w >= 0 && bis_text_ist_gleich(umbau_name(u, w), name))
            {
                return true;
            }
        }
        if (k->kategorie == AST_KNOTEN_KATEGORIE_ANWEISUNG && k->art == AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG)
        {
            for (g32 z = 0; z < bis_feld_anzahl(k->anweisung->mehrfach_bindung.ziele); ++z)
            {
                SYN_bindung_ziel_t* ziel = bis_feld_zgr_element(k->anweisung->mehrfach_bindung.ziele, z);
                if (bis_text_ist_gleich(ziel->name, name))
                {
                    return true;
                }
            }
        }
    }
    // Ein neuer Name gleicher Schreibweise würde den im eingesetzten Ausdruck verdecken
    g32 von = umbau_bis(b, ab - 1);
    g32 bis = umbau_bis(b, block);
    for (n64 i = 0; i < bis_sf_anzahl(&u->dok->verzeichnis->stellen); ++i)
    {
        const SPF_name_stelle_t* s = bis_sf_element(&u->dok->verzeichnis->stellen, i);
        if (s->ist_deklaration && s->von >= von && s->von < bis && lsp_pfade_gleich(s->datei, u->dok->quelle->name) &&
            bis_text_ist_gleich(s->name, name))
        {
            return true;
        }
    }
    return false;
}

static void
umbau_einsetzen(LSP_korrekturen_t* k, UMBAU_t* u, g32 von, g32 bis)
{
    const UMBAU_baum_t* b = &u->baum;
    BIS_text_t inhalt = u->dok->quelle->inhalt;

    const SPF_name_stelle_t* stelle = spf_verzeichnis_stelle_bei(u->dok->verzeichnis, u->dok->quelle->name, von);
    if (stelle == NULL || stelle->art != SPF_NAME_VARIABLE || bis > stelle->bis || stelle->dekl_datei.daten == NULL ||
        !lsp_pfade_gleich(stelle->dekl_datei, u->dok->quelle->name))
    {
        return;
    }

    // Die Deklaration: eine Anweisung eines Blocks mit genau einem Namen und einem Anfangswert
    g32 name_knoten = -1;
    for (g32 i = 0; name_knoten < 0 && i < umbau_anzahl(b); ++i)
    {
        if (umbau_knoten(b, i)->kante == UMBAU_KANTE_NAME_DEKL && umbau_von(b, i) == stelle->dekl_von)
        {
            name_knoten = i;
        }
    }
    if (name_knoten < 0)
    {
        return;
    }
    g32 dekl = umbau_knoten(b, name_knoten)->eltern;
    SYN_knoten_t* d = umbau_knoten(b, dekl)->k;
    g32 anweisung = umbau_knoten(b, dekl)->eltern;
    if (d->art != AST_KNOTEN_DEKLARATION_VARIABLE || bis_feld_anzahl(d->deklaration->namen) != 1 ||
        bis_feld_anzahl(d->deklaration->marken) != 0 || anweisung < 0 ||
        umbau_knoten(b, anweisung)->kante != UMBAU_KANTE_BLOCK)
    {
        return;
    }
    g32 block = umbau_knoten(b, anweisung)->eltern;
    g32 init = -1;
    for (g32 i = dekl + 1; i < umbau_knoten(b, dekl)->ende; i = umbau_knoten(b, i)->ende)
    {
        if (umbau_knoten(b, i)->kante == UMBAU_KANTE_INIT)
        {
            init = umbau_kern(b, i);
        }
    }
    if (init < 0 || umbau_art(b, init) == AST_KNOTEN_AUSDRUCK_UNDEFINIERT || umbau_wirkt(u, init))
    {
        return;
    }
    const UMBAU_typ_t* typ = umbau_typ(u, init);
    BIS_text_t signatur = umbau_signatur(u->speicher, u->server->bs, b, u->typen, init);
    BIS_text_t name = stelle->name;
    if (typ == NULL || signatur.größe <= 0 || (typ->art == SPF_DATENTYP_ART_FELD && typ->anzahl >= 0) ||
        umbau_adresse_genommen(u, name))
    {
        return;
    }

    // Mit der Variable entfiele das Kürzen
    if (umbau_ist_schmal(typ->text) && umbau_ist_operator(umbau_art(b, init)))
    {
        return;
    }

    // Reine Zahlen rechnen nach dem Einsetzen im Typ ihrer neuen Umgebung
    w32 literal = umbau_ist_zahltyp(typ->text) && umbau_nur_literale(u, init, bis_text(""));
    // Ganze Zahlen unter sich rechnen in G32; Bitmuster und große Werte füllen den Zieltyp
    w32 g32_typ = bis_text_ist_gleich(typ->text, bis_text("G32"));
    w32 breit = false;
    for (g32 i = init; literal && i < umbau_knoten(b, init)->ende; ++i)
    {
        SYN_knoten_t* x = umbau_knoten(b, i)->k;
        if (x->art == AST_KNOTEN_AUSDRUCK_BINÄR && typ->art == SPF_DATENTYP_ART_GANZE_ZAHL && !g32_typ)
        {
            return;
        }
        breit = breit || (x->art == AST_KNOTEN_AUSDRUCK_GANZZAHL && (x->ausdruck->ganzzahl.bitmuster ||
            x->ausdruck->ganzzahl.hoch != 0 || x->ausdruck->ganzzahl.wert > 0x7FFFFFFF));
    }

    // Die Verwendungen
    BIS_SegmentFeld(g32) uses;
    bis_sf_init(&uses);
    w32 in_final = false;
    g32 letzte_anweisung = -1;
    for (n64 i = 0; i < bis_sf_anzahl(&u->dok->verzeichnis->stellen); ++i)
    {
        const SPF_name_stelle_t* s = bis_sf_element(&u->dok->verzeichnis->stellen, i);
        if (s->ist_deklaration || s->dekl_von != stelle->dekl_von || s->dekl_datei.daten == NULL ||
            !lsp_pfade_gleich(s->dekl_datei, u->dok->quelle->name) || !lsp_pfade_gleich(s->datei, u->dok->quelle->name) ||
            !bis_text_ist_gleich(s->name, name))
        {
            continue;
        }
        g32 use = -1;
        for (g32 j = block + 1; use < 0 && j < umbau_knoten(b, block)->ende; ++j)
        {
            if (umbau_ist_ausdruck(b, j) && umbau_art(b, j) == AST_KNOTEN_AUSDRUCK_BEZEICHNER &&
                umbau_von(b, j) == s->von && umbau_bis(b, j) == s->bis)
            {
                use = j;
            }
        }
        const UMBAU_typ_t* use_typ = use >= 0 ? umbau_typ(u, use) : NULL;
        // Ein anderer Typ der Variable hieße: beim Einsetzen ginge eine Umwandlung verloren
        if (use < umbau_knoten(b, anweisung)->ende || use_typ == NULL || !bis_text_ist_gleich(use_typ->text, typ->text) ||
            !umbau_nur_gelesen(u, use, &in_final))
        {
            return;
        }
        if (literal && umbau_ist_schmal(typ->text) && umbau_ist_operand(b, use))
        {
            return;
        }
        if (literal)
        {
            w32 teil_einer_rechnung = false;
            BIS_text_t kontext = umbau_kontext(u, use, name, &teil_einer_rechnung);
            // Wo nichts den Typ festlegt, nimmt eine kleine Zahl G32 an; alles andere wäre geraten
            if ((kontext.größe > 0 ? !bis_text_ist_gleich(kontext, typ->text) : !g32_typ || breit) ||
                (teil_einer_rechnung && typ->art == SPF_DATENTYP_ART_GANZE_ZAHL && !g32_typ))
            {
                return;
            }
        }
        g32 in = umbau_anweisung_in(b, block, use);
        letzte_anweisung = in > letzte_anweisung ? in : letzte_anweisung;
        bis_sf_hinzufügen(u->speicher, &uses, use);
    }
    g32 verwendungen = (g32)bis_sf_anzahl(&uses);
    if (verwendungen == 0)
    {
        return;
    }

    // Was der Anfangswert liest, muss bis zu jeder Verwendung gleich bleiben
    w32 zerbrechlich = false; // liest Speicher, den andere ändern können
    w32 kann_anhalten = false;
    for (g32 i = init; i < umbau_knoten(b, init)->ende; ++i)
    {
        SYN_knoten_t* x = umbau_knoten(b, i)->k;
        if (!umbau_ist_ausdruck(b, i))
        {
            continue;
        }
        if (x->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER && umbau_knoten(b, i)->kante != UMBAU_KANTE_FELDNAME)
        {
            if (umbau_neu_belegt(u, block, umbau_knoten(b, anweisung)->ende, umbau_name(u, i)))
            {
                return;
            }
            zerbrechlich = zerbrechlich || !umbau_name_beständig(u, i);
        }
        else if (x->art == AST_KNOTEN_AUSDRUCK_INDEX ||
                 (x->art == AST_KNOTEN_AUSDRUCK_UNÄR && x->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_DEREF))
        {
            zerbrechlich = kann_anhalten = true;
        }
        else if (x->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT)
        {
            const UMBAU_typ_t* basis = umbau_typ(u, umbau_kern(b, i + 1));
            if (basis != NULL && basis->art == SPF_DATENTYP_ART_ZEIGER)
            {
                zerbrechlich = kann_anhalten = true;
            }
        }
        else if (x->art == AST_KNOTEN_AUSDRUCK_BINÄR && (x->ausdruck->binär.op == AST_AUSDRUCK_BINÄR_DIVISION ||
                 x->ausdruck->binär.op == AST_AUSDRUCK_BINÄR_MODULO))
        {
            kann_anhalten = true;
        }
    }
    if (zerbrechlich || kann_anhalten)
    {
        if (in_final)
        {
            return;
        }
        // Bis zur letzten Verwendung nichts, was schreiben könnte
        for (g32 i = umbau_knoten(b, anweisung)->ende; i < umbau_knoten(b, letzte_anweisung)->ende; ++i)
        {
            SYN_knoten_t* x = umbau_knoten(b, i)->k;
            if (umbau_knoten_wirkt(u, i) ||
                (x->kategorie == AST_KNOTEN_KATEGORIE_ANWEISUNG &&
                 (x->art == AST_KNOTEN_ANWEISUNG_MIT || x->art == AST_KNOTEN_ANWEISUNG_SCHIEBE_UMGEBUNG ||
                  x->art == AST_KNOTEN_ANWEISUNG_MIT_RAHMEN || x->art == AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG)))
            {
                return;
            }
            if (umbau_knoten(b, i)->kante == UMBAU_KANTE_LINKS &&
                (umbau_art(b, i) != AST_KNOTEN_AUSDRUCK_BEZEICHNER || !umbau_name_beständig(u, i)))
            {
                return;
            }
        }
    }
    if (kann_anhalten)
    {
        // Sonst könnte das Anhalten entfallen: gleich die nächste Anweisung muss den Wert immer auswerten
        g32 nächste = umbau_knoten(b, anweisung)->ende;
        w32 sicher = false;
        for (g32 i = 0; i < verwendungen; ++i)
        {
            g32 use = bis_sf_wert(&uses, i);
            sicher = sicher || (nächste < umbau_knoten(b, block)->ende &&
                use < umbau_knoten(b, nächste)->ende && umbau_verschiebbar(u, nächste, use));
        }
        if (!sicher)
        {
            return;
        }
    }

    // Die Deklaration löschen: mit ihrer Zeile, wenn dort sonst nichts steht
    g32 weg_von = umbau_von(b, anweisung);
    g32 weg_bis = umbau_bis(b, anweisung);
    for (g32 i = 0; i < bis_feld_anzahl(u->dok->glieder); ++i)
    {
        SPF_glied_t* g = bis_feld_zgr_element(u->dok->glieder, i);
        if (g->spanne.von.versatz >= weg_bis)
        {
            if (g->art == SPF_GLIED_PUNKT)
            {
                weg_bis = g->spanne.bis.versatz;
            }
            break;
        }
    }
    g32 ende = weg_bis;
    while (ende < (g32)inhalt.größe && (inhalt.daten[ende] == ' ' || inhalt.daten[ende] == '\t' || inhalt.daten[ende] == '\r'))
    {
        ende += 1;
    }
    g32 zeile = weg_von;
    while (zeile > 0 && (inhalt.daten[zeile - 1] == ' ' || inhalt.daten[zeile - 1] == '\t'))
    {
        zeile -= 1;
    }
    w32 eigene_zeile = zeile == 0 || inhalt.daten[zeile - 1] == '\n';
    w32 bis_zeilenende = ende >= (g32)inhalt.größe || inhalt.daten[ende] == '\n';
    if (eigene_zeile && bis_zeilenende)
    {
        weg_von = zeile;
        weg_bis = ende < (g32)inhalt.größe ? ende + 1 : ende;
    }
    else
    {
        while (weg_bis < (g32)inhalt.größe && (inhalt.daten[weg_bis] == ' ' || inhalt.daten[weg_bis] == '\t'))
        {
            weg_bis += 1;
        }
    }

    // Der Anfangswert, in Klammern, wo er sonst anders gebunden würde
    w32 atom = umbau_ist_atom(umbau_art(b, init));
    g32 länge = umbau_bis(b, init) - umbau_von(b, init);
    BIS_text_t kern = lsp_text_ablegen(u->speicher, inhalt.daten + umbau_von(b, init), länge);
    BIS_json_schreiber_t text;
    bis_json_schreiber_init(&text, u->server->bs);
    bis_json_schreiber_zeichen(&text, '(');
    bis_json_schreiber_roh(&text, kern.daten, kern.größe);
    bis_json_schreiber_zeichen(&text, ')');
    BIS_text_t t = bis_json_schreiber_text(&text);
    BIS_text_t umklammert = lsp_text_ablegen(u->speicher, t.daten, t.größe);
    bis_json_schreiber_zerstören(&text);

    // Aufsteigend: die Deklaration steht vor allen Verwendungen
    g32 anzahl = verwendungen + 1;
    LSP_einfügung_t* änderungen = u->speicher->Anfordern(u->speicher, (g64)anzahl * (g64)sizeof(LSP_einfügung_t));
    änderungen[0] = (LSP_einfügung_t){ .von = weg_von, .bis = weg_bis, .text = bis_text("") };
    for (g32 i = 1; i < anzahl; ++i)
    {
        g32 use = bis_sf_wert(&uses, i - 1);
        änderungen[i] = (LSP_einfügung_t){ .von = umbau_von(b, use), .bis = umbau_bis(b, use),
            .text = atom || umbau_steht_frei(umbau_knoten(b, use)->kante) ? kern : umklammert };
    }

    LSP_einfügung_t* stellen = u->speicher->Anfordern(u->speicher, (g64)verwendungen * (g64)sizeof(LSP_einfügung_t));
    for (g32 i = 1; i < anzahl; ++i)
    {
        g32 neu_von = umbau_versatz_danach(änderungen, anzahl, änderungen[i].von) +
            (änderungen[i].text.größe > länge ? 1 : 0);
        stellen[i - 1] = (LSP_einfügung_t){ .von = neu_von, .bis = neu_von + länge };
    }
    if (!umbau_probe(u, umbau_anwenden(u, änderungen, anzahl), stellen, verwendungen,
            literal ? bis_text("") : signatur))
    {
        return;
    }

    char titel[512];
    snprintf(titel, sizeof(titel), "Variable »%.*s« einsetzen", (int)name.größe, name.daten);
    umbau_schreiben(k, titel, "refactor.inline", änderungen, anzahl);
}

// --- Anbieten -----------------------------------------------------------------------------------

// `context.only`: eine verlangte Art umfasst auch ihre Unterarten
static w32
umbau_verlangt(const BIS_json_wert_t* context, const char* art)
{
    const BIS_json_wert_t* only = bis_json_objekt_feld(context, "only");
    if (only == NULL)
    {
        return true;
    }
    for (g64 i = 0; i < bis_json_feld_anzahl(only); ++i)
    {
        BIS_text_t t = bis_json_text_wert(bis_json_feld_element(only, i));
        if (t.größe > 0 && strncmp(art, t.daten, (size_t)t.größe) == 0 && (art[t.größe] == '\0' || art[t.größe] == '.'))
        {
            return true;
        }
    }
    return false;
}

static void
lsp_umbauten_anbieten(LSP_korrekturen_t* k, const BIS_json_wert_t* context, g32 von, g32 bis)
{
    const SPF_lsp_dokument_t* dok = k->dok;
    if (dok->verzeichnis == NULL || dok->semantik == NULL || !umbau_fehlerfrei(dok))
    {
        return;
    }
    BIS_text_t inhalt = dok->quelle->inhalt;
    while (von < bis && isspace((unsigned char)inhalt.daten[von]))
    {
        von += 1;
    }
    while (bis > von && isspace((unsigned char)inhalt.daten[bis - 1]))
    {
        bis -= 1;
    }

    // Erst die billigen Fragen, der Cursor wandert oft
    w32 ziehen = von < bis && umbau_verlangt(context, "refactor.extract");
    const SPF_name_stelle_t* s = spf_verzeichnis_stelle_bei(dok->verzeichnis, dok->quelle->name, von);
    w32 setzen = s != NULL && s->art == SPF_NAME_VARIABLE && bis <= s->bis && umbau_verlangt(context, "refactor.inline");
    if (!ziehen && !setzen)
    {
        return;
    }

    UMBAU_t u = { .server = k->server, .speicher = k->speicher, .dok = dok };
    if (!umbau_vorbereiten(&u))
    {
        return;
    }
    if (ziehen)
    {
        umbau_herausziehen(k, &u, von, bis);
    }
    if (setzen)
    {
        umbau_einsetzen(k, &u, von, bis);
    }
}
