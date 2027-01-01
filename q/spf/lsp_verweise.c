// textDocument/references über den Arbeitsordner. Wird von lsp.c eingebunden.
//
// Ausgewertet wird erst auf Anfrage: Aus den `#lade`-Anweisungen ergibt sich, welche Datei welche
// einbindet. Analysiert werden die obersten einbindenden Dateien, deren Teile den Namen enthalten,
// damit eine eingebundene Datei in ihrem Zusammenhang gelesen wird. Aus den Namensverzeichnissen
// dieser Läufe werden die Stellen mit derselben Deklaration gesammelt.

#define LSP_SUCHE_MAX_TIEFE  32
#define LSP_SUCHE_MAX_DATEIEN 5000

typedef struct LSP_datei_t
{
    BIS_text_t pfad;      // so, wie er an den Editor zurückgeht
    BIS_text_t schlüssel; // zum Vergleichen: vollständig, unter Windows klein geschrieben
    BIS_text_t inhalt;
    w32 lesbar;
    w32 gelesen;
    w32 enthält_name;
    w32 eingebunden;                     // Ziel eines `#lade`
    BIS_SegmentFeld(g32) lädt;           // Nummern der per `#lade` eingebundenen Dateien
    BIS_SegmentFeld(g32) importiert;     // Nummern der per `#import` geladenen Module
} LSP_datei_t;

typedef struct LSP_treffer_t
{
    g32 datei;
    g32 von, bis;
    g32 dekl_datei; // -1: eingebauter Name
    g32 dekl_von;
    g32 gruppe_datei; // -1: keine Gruppe
    g32 gruppe_von;
    w32 ist_deklaration;
    w32 neu; // gehört zum zweiten Namen (dem neuen beim Umbenennen)
    g32 art; // SPF_name_art_e
} LSP_treffer_t;

// Fehler eines Laufs; die Konfliktprüfung vergleicht sie vor und nach der Änderung
typedef struct LSP_fehler_t
{
    BIS_text_t text;
    g32 datei;
    g32 zeile; // 1-basiert
} LSP_fehler_t;

typedef struct LSP_ort_t
{
    g32 datei;
    g32 von;
} LSP_ort_t;

typedef struct LSP_suche_t
{
    SPF_lsp_server_t* server;
    BIS_speicher_t* speicher;
    SPF_schöpfer_t schöpfer;
    BIS_SegmentFeld(LSP_datei_t) dateien;
    BIS_tabelle_t* nummern; // Schlüssel -> Nummer + 1
    BIS_SegmentFeld(LSP_treffer_t) treffer;
    BIS_text_t namen[2];              // gesuchter Name und beim Umbenennen der neue
    BIS_SegmentFeld(g32) läufe;       // analysierte oberste Dateien
    BIS_SegmentFeld(LSP_fehler_t) fehler;
    BIS_SegmentFeld(LSP_ort_t) c_namen; // Deklarationen, deren Name zugleich der C-Name ist
} LSP_suche_t;

static BIS_text_t
lsp_text_ablegen(BIS_speicher_t* speicher, const char* daten, g64 größe)
{
    char* kopie = (char*)speicher->Anfordern(speicher, größe + 1);
    if (kopie == NULL)
    {
        return bis_text("");
    }
    if (größe > 0)
    {
        memcpy(kopie, daten, (size_t)größe);
    }
    kopie[größe] = '\0';
    return bis_text(kopie);
}

// Arbeitsordner aus `initialize`: `workspaceFolders`, sonst `rootUri` bzw. `rootPath`
static void
lsp_arbeitsordner_hinzufügen(SPF_lsp_server_t* server, BIS_text_t uri)
{
    char pfad[4096];
    g64 länge = 0;
    if (uri.größe > 0 && spf_lsp_uri_zu_pfad(uri, pfad, (g64)sizeof(pfad), &länge) && länge > 0)
    {
        BIS_text_t ordner = lsp_text_ablegen(&server->dauer_speicher, pfad, länge);
        bis_sf_hinzufügen(&server->dauer_speicher, &server->ordner, ordner);
    }
}

static void
lsp_arbeitsordner_übernehmen(SPF_lsp_server_t* server, const BIS_json_wert_t* params)
{
    bis_sf_leeren(&server->ordner);

    const BIS_json_wert_t* ordner = bis_json_objekt_feld(params, "workspaceFolders");
    for (g64 i = 0; ordner != NULL && ordner->art == BIS_JSON_FELD && i < bis_json_feld_anzahl(ordner); ++i)
    {
        lsp_arbeitsordner_hinzufügen(
            server, bis_json_text_wert(bis_json_objekt_feld(bis_json_feld_element(ordner, i), "uri")));
    }

    if (bis_sf_anzahl(&server->ordner) == 0)
    {
        lsp_arbeitsordner_hinzufügen(server, bis_json_text_wert(bis_json_objekt_feld(params, "rootUri")));
    }
    if (bis_sf_anzahl(&server->ordner) == 0)
    {
        BIS_text_t wurzel = bis_json_text_wert(bis_json_objekt_feld(params, "rootPath"));
        if (wurzel.größe > 0)
        {
            BIS_text_t kopie = lsp_text_ablegen(&server->dauer_speicher, wurzel.daten, wurzel.größe);
            bis_sf_hinzufügen(&server->dauer_speicher, &server->ordner, kopie);
        }
    }
}

static BIS_text_t
lsp_pfad_schlüssel(BIS_speicher_t* speicher, BIS_text_t pfad)
{
    char roh[4096];
    char voll[4096];
    int n = snprintf(roh, sizeof(roh), "%.*s", (int)pfad.größe, pfad.daten);
    if (n <= 0 || n >= (int)sizeof(roh))
    {
        return lsp_text_ablegen(speicher, pfad.daten, pfad.größe);
    }
    const char* quelle = bis_bs_vollständiger_pfad(roh, voll, (g64)sizeof(voll)) ? voll : roh;

    BIS_text_t erg = lsp_text_ablegen(speicher, quelle, (g64)strlen(quelle));
    for (g64 i = 0; i < erg.größe; ++i)
    {
        char z = erg.daten[i];
        z = z == '\\' ? '/' : z;
#if defined(_WIN32) || defined(WIN32)
        // Windows unterscheidet bei Pfaden keine Groß- und Kleinschreibung
        z = (z >= 'A' && z <= 'Z') ? (char)(z - 'A' + 'a') : z;
#endif
        erg.daten[i] = z;
    }
    return erg;
}

// Nummer der Datei; legt sie beim ersten Mal an
static g32
lsp_suche_datei(LSP_suche_t* suche, BIS_text_t pfad)
{
    BIS_text_t schlüssel = lsp_pfad_schlüssel(suche->speicher, pfad);
    void* vorhanden = bis_tabelle_suchen(suche->nummern, schlüssel);
    if (vorhanden != NULL)
    {
        return (g32)(intptr_t)vorhanden - 1;
    }

    LSP_datei_t datei = {
        .pfad = lsp_text_ablegen(suche->speicher, pfad.daten, pfad.größe),
        .schlüssel = schlüssel,
    };
    bis_sf_init(&datei.lädt);
    bis_sf_init(&datei.importiert);
    g32 nummer = (g32)bis_sf_anzahl(&suche->dateien);
    bis_sf_hinzufügen(suche->speicher, &suche->dateien, datei);
    bis_tabelle_setzen(suche->speicher, suche->nummern, schlüssel, (void*)(intptr_t)(nummer + 1));
    return nummer;
}

static void
lsp_suche_datei_lesen(LSP_suche_t* suche, LSP_datei_t* datei)
{
    if (datei->gelesen)
    {
        return;
    }
    datei->gelesen = true;

    BIS_datei_t inhalt = {0};
    if (spf_schöpfer_datei_einlesen(&suche->schöpfer, suche->speicher, datei->pfad, &inhalt))
    {
        datei->inhalt = inhalt.inhalt;
        datei->lesbar = true;
    }
}

// --- Arbeitsordner durchlaufen ------------------------------------------------------------------

typedef struct LSP_durchlauf_t
{
    LSP_suche_t* suche;
    BIS_text_t ordner;
    g32 tiefe;
} LSP_durchlauf_t;

static void lsp_suche_ordner(LSP_suche_t* suche, BIS_text_t ordner, g32 tiefe);

static void
lsp_suche_eintrag(const char* name, w32 ist_verzeichnis, void* kontext)
{
    LSP_durchlauf_t* d = (LSP_durchlauf_t*)kontext;
    // Versteckte Ordner und Dateien bleiben außen vor, ebenso `node_modules`
    if (name[0] == '.' || (ist_verzeichnis && strcmp(name, "node_modules") == 0))
    {
        return;
    }

    size_t länge = strlen(name);
    if (!ist_verzeichnis && (länge < 4 || strcmp(name + länge - 4, ".sss") != 0) &&
        !spf_erweiterungen_lesen_datei(d->suche->server->erweiterungen, bis_text((char*)name)))
    {
        return;
    }

    char voll[4096];
    BIS_text_t o = d->ordner;
    w32 hat_trenner = o.größe > 0 && bis_bs_pfad_ist_trenner(o.daten[o.größe - 1]);
    int n = snprintf(voll, sizeof(voll), "%.*s%s%s", (int)o.größe, o.daten, hat_trenner ? "" : "/", name);
    if (n <= 0 || n >= (int)sizeof(voll))
    {
        return;
    }

    if (ist_verzeichnis)
    {
        lsp_suche_ordner(d->suche, lsp_text_ablegen(d->suche->speicher, voll, n), d->tiefe + 1);
    }
    else if (bis_sf_anzahl(&d->suche->dateien) < LSP_SUCHE_MAX_DATEIEN)
    {
        lsp_suche_datei(d->suche, bis_text(voll));
    }
}

static void
lsp_suche_ordner(LSP_suche_t* suche, BIS_text_t ordner, g32 tiefe)
{
    if (tiefe > LSP_SUCHE_MAX_TIEFE)
    {
        return;
    }
    LSP_durchlauf_t d = { .suche = suche, .ordner = ordner, .tiefe = tiefe };
    bis_bs_verzeichnis_auflisten(ordner.daten, lsp_suche_eintrag, &d);
}

// --- Einbindungen -------------------------------------------------------------------------------

// Wo `#lade "name"` in `quelle` die Datei findet; dieselbe Reihenfolge wie beim Einlesen
static g32
lsp_suche_lade_ziel(LSP_suche_t* suche, BIS_text_t quelle, BIS_text_t name)
{
    BIS_datei_t datei = {0};
    BIS_text_t pfad = spf_modul_pfad_auflösen(&suche->schöpfer, quelle, name);
    if (pfad.größe > 0 && spf_schöpfer_datei_einlesen(&suche->schöpfer, suche->speicher, pfad, &datei))
    {
        return lsp_suche_datei(suche, pfad);
    }
    if (spf_schöpfer_datei_einlesen(&suche->schöpfer, suche->speicher, name, &datei))
    {
        return lsp_suche_datei(suche, name);
    }
    BIS_text_t ort = {0};
    if (spf_syn_aus_bibliothek_einlesen(&suche->schöpfer, name, &datei, &ort))
    {
        return lsp_suche_datei(suche, ort);
    }
    return -1;
}

static BIS_text_t
lsp_ohne_anführungszeichen(BIS_text_t text)
{
    if (text.größe >= 2 && text.daten[0] == '"' && text.daten[text.größe - 1] == '"')
    {
        text.daten += 1;
        text.größe -= 2;
    }
    else if (text.größe >= 4 && (n8)text.daten[0] == 0xC2 && (n8)text.daten[1] == 0xBB &&
             (n8)text.daten[text.größe - 2] == 0xC2 && (n8)text.daten[text.größe - 1] == 0xAB)
    {
        text.daten += 2;
        text.größe -= 4;
    }
    text.länge = bis_text_länge(text);
    return text;
}

static void
lsp_suche_einbindungen(LSP_suche_t* suche, g32 nummer, BIS_text_t name)
{
    LSP_datei_t* datei = bis_sf_element(&suche->dateien, nummer);
    lsp_suche_datei_lesen(suche, datei);
    if (!datei->lesbar || datei->inhalt.daten == NULL)
    {
        return;
    }
    datei->enthält_name = strstr(datei->inhalt.daten, name.daten) != NULL;
    // In der Datei eines Frontends kann eine Einbindung anders geschrieben sein
    if (strstr(datei->inhalt.daten, "#lade") == NULL && strstr(datei->inhalt.daten, "#import") == NULL &&
        spf_erweiterung_endung(suche->speicher, datei->pfad).größe == 0)
    {
        return;
    }

    SPF_lexer_t* lexer = spf_lexer(suche->speicher, datei->pfad, datei->inhalt);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&suche->schöpfer, lexer, 0);
    for (g32 i = 0; i + 2 < bis_feld_anzahl(glieder); ++i)
    {
        SPF_glied_t* raute = bis_feld_zgr_element(glieder, i);
        SPF_glied_t* wort = bis_feld_zgr_element(glieder, i + 1);
        SPF_glied_t* ziel = bis_feld_zgr_element(glieder, i + 2);
        if (raute->art != SPF_GLIED_RAUTE || wort->art != SPF_GLIED_BEZEICHNER || ziel->art != SPF_GLIED_TEXT)
        {
            continue;
        }
        w32 ist_lade = bis_text_ist_gleich(wort->text, bis_text(SCHLÜSSELWORT_LADE));
        if (!ist_lade && !bis_text_ist_gleich(wort->text, bis_text(SCHLÜSSELWORT_IMPORT)))
        {
            continue;
        }
        g32 z = lsp_suche_lade_ziel(suche, datei->pfad, lsp_ohne_anführungszeichen(ziel->text));
        if (z < 0 || z == nummer)
        {
            continue;
        }
        if (ist_lade)
        {
            bis_sf_hinzufügen(suche->speicher, &datei->lädt, z);
            LSP_datei_t* eingebunden = bis_sf_element(&suche->dateien, z);
            eingebunden->eingebunden = true;
        }
        else
        {
            bis_sf_hinzufügen(suche->speicher, &datei->importiert, z);
        }
    }
}

// Kommt der Name in der Datei oder in einer von ihr eingebundenen vor? `gesehen` verhindert Kreise.
static w32
lsp_suche_teile_enthalten(LSP_suche_t* suche, g32 nummer, w32* gesehen)
{
    if (gesehen[nummer])
    {
        return false;
    }
    gesehen[nummer] = true;

    LSP_datei_t* datei = bis_sf_element(&suche->dateien, nummer);
    w32 erg = datei->enthält_name;
    for (n64 i = 0; i < bis_sf_anzahl(&datei->lädt); ++i)
    {
        // Immer weiterlaufen: `gesehen` markiert zugleich alle Teile dieses Laufs
        erg = lsp_suche_teile_enthalten(suche, bis_sf_wert(&datei->lädt, i), gesehen) || erg;
    }
    return erg;
}

// --- Auswertung ---------------------------------------------------------------------------------

// Routinen, deren SSS-Name zugleich der C-Name ist: `fremd` ohne `= »…«` und `#export` ohne Namen
static void
lsp_suche_c_namen(LSP_suche_t* suche, const SPF_lsp_dokument_t* dok)
{
    for (g32 i = 0; dok->asb != NULL && i < bis_feld_anzahl(dok->asb->anweisungen); ++i)
    {
        SYN_knoten_t* a = bis_feld_zgr_element(dok->asb->anweisungen, i);
        if (a->art != AST_KNOTEN_ANWEISUNG_DEKLARATION || a->anweisung->deklaration.deklaration == NULL)
        {
            continue;
        }
        SYN_knoten_t* dekl = a->anweisung->deklaration.deklaration;
        if (dekl->art != AST_KNOTEN_DEKLARATION_ROUTINE || bis_feld_anzahl(dekl->deklaration->namen) < 1)
        {
            continue;
        }
        SYN_knoten_t* ausdruck = dekl->deklaration->routine.ausdruck;
        w32 gebunden = dekl->deklaration->ist_fremd && !dekl->deklaration->fremd_symbol_ausdrücklich;
        gebunden = gebunden || (ausdruck != NULL && ausdruck->ausdruck != NULL &&
            ausdruck->ausdruck->routine.ist_export && ausdruck->ausdruck->routine.export_name.größe == 0);

        SYN_knoten_t* name = bis_feld_zgr_element(dekl->deklaration->namen, 0);
        if (!gebunden || spf_stelle_datei(&name->spanne.von).daten == NULL || spf_stelle_eingefügt(&name->spanne.von) != NULL ||
            !bis_text_ist_gleich(name->ausdruck->bezeichner.wert, suche->namen[0]))
        {
            continue;
        }
        LSP_ort_t ort = {
            .datei = lsp_suche_datei(suche, spf_stelle_datei(&name->spanne.von)),
            .von = name->spanne.bis.versatz - (g32)suche->namen[0].größe,
        };
        bis_sf_hinzufügen(suche->speicher, &suche->c_namen, ort);
    }
}

static void
lsp_suche_analysieren(LSP_suche_t* suche, g32 nummer)
{
    LSP_datei_t* datei = bis_sf_element(&suche->dateien, nummer);
    if (!datei->lesbar)
    {
        return;
    }

    BIS_text_t inhalt = datei->inhalt;
    if (suche->server->ersatz != NULL)
    {
        BIS_text_t* neu = bis_tabelle_suchen(suche->server->ersatz, datei->schlüssel);
        inhalt = neu != NULL ? *neu : inhalt;
    }

    // Eigenes Dokument, das nicht beim Server liegt: Pfad und Text gehören der Suche
    SPF_lsp_dokument_t dok = {
        .aktiv = true,
        .pfad_puffer = datei->pfad.daten,
        .pfad_länge = datei->pfad.größe,
        .text_puffer = inhalt.daten,
        .text_länge = inhalt.größe,
    };
    lsp_dokument_analysieren(suche->server, &dok, false);

    for (n64 i = 0; dok.verzeichnis != NULL && i < bis_sf_anzahl(&dok.verzeichnis->stellen); ++i)
    {
        const SPF_name_stelle_t* s = bis_sf_element(&dok.verzeichnis->stellen, i);
        w32 neu = suche->namen[1].größe > 0 && bis_text_ist_gleich(s->name, suche->namen[1]);
        if (!neu && !bis_text_ist_gleich(s->name, suche->namen[0]))
        {
            continue;
        }
        LSP_treffer_t t = {
            .datei = lsp_suche_datei(suche, s->datei),
            .von = s->von,
            .bis = s->bis,
            .dekl_datei = s->dekl_datei.daten != NULL ? lsp_suche_datei(suche, s->dekl_datei) : -1,
            .dekl_von = s->dekl_von,
            .gruppe_datei = s->gruppe_datei.daten != NULL ? lsp_suche_datei(suche, s->gruppe_datei) : -1,
            .gruppe_von = s->gruppe_von,
            .ist_deklaration = s->ist_deklaration,
            .neu = neu,
            .art = s->art,
        };
        bis_sf_hinzufügen(suche->speicher, &suche->treffer, t);
    }

    for (g32 i = 0; dok.diagnostik != NULL && i < bis_feld_anzahl(dok.diagnostik->meldungen); ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(dok.diagnostik->meldungen, i);
        if (m->fehler == NULL || m->fehler->schwere != SPF_DIAGNOSTIK_SCHWERE_FEHLER)
        {
            continue;
        }
        const SPF_stelle_t* stelle = spf_stelle_ursprung(&m->spanne.von);
        LSP_fehler_t f = {
            .text = lsp_text_ablegen(suche->speicher, m->fehler->text.daten, m->fehler->text.größe),
            .datei = spf_stelle_datei(stelle).daten != NULL ? lsp_suche_datei(suche, spf_stelle_datei(stelle)) : nummer,
            .zeile = spf_stelle_text(stelle).daten != NULL
                ? (g32)spf_quelle_position_aus_text(spf_stelle_text(stelle), stelle->versatz).zeile : 0,
        };
        bis_sf_hinzufügen(suche->speicher, &suche->fehler, f);
    }
    lsp_suche_c_namen(suche, &dok);

    lsp_dokument_analyse_freigeben(&dok);
}

// Analysiert alle obersten Dateien, deren Teile den Namen enthalten
static void
lsp_suche_ausführen(LSP_suche_t* suche)
{
    BIS_text_t name = suche->namen[0];
    // Eingebundene Bibliotheksdateien kommen beim Durchlauf hinzu
    for (g32 i = 0; i < (g32)bis_sf_anzahl(&suche->dateien); ++i)
    {
        lsp_suche_einbindungen(suche, i, name);
    }

    g32 anzahl = (g32)bis_sf_anzahl(&suche->dateien);
    w32* gedeckt = suche->speicher->Anfordern(suche->speicher, (g64)anzahl * (g64)sizeof(w32));
    w32* gesehen = suche->speicher->Anfordern(suche->speicher, (g64)anzahl * (g64)sizeof(w32));
    memset(gedeckt, 0, (size_t)anzahl * sizeof(w32));

    // Erst die obersten Dateien, dann Reste (Kreise aus `#lade`)
    for (g32 durchgang = 0; durchgang < 2; ++durchgang)
    {
        for (g32 i = 0; i < anzahl; ++i)
        {
            LSP_datei_t* datei = bis_sf_element(&suche->dateien, i);
            if (durchgang == 0 ? datei->eingebunden : (gedeckt[i] || !datei->enthält_name))
            {
                continue;
            }
            memset(gesehen, 0, (size_t)anzahl * sizeof(w32));
            if (!lsp_suche_teile_enthalten(suche, i, gesehen))
            {
                continue;
            }
            for (g32 k = 0; k < anzahl; ++k)
            {
                gedeckt[k] = gedeckt[k] || gesehen[k];
            }
            bis_sf_hinzufügen(suche->speicher, &suche->läufe, i);
            lsp_suche_analysieren(suche, i);
        }
    }
}

static int
lsp_treffer_vergleichen(const void* a, const void* b)
{
    const LSP_treffer_t* links = a;
    const LSP_treffer_t* rechts = b;
    if (links->datei != rechts->datei)
    {
        return links->datei < rechts->datei ? -1 : 1;
    }
    return (links->von > rechts->von) - (links->von < rechts->von);
}

// Der Schlüssel, unter dem zusammengehört, was dieselbe Deklaration meint: die Deklaration, bei
// Umsetzungen einer Vertragsmethode die Methode im Vertrag. Die Gruppe kennt oft nur der Lauf, der
// die Umsetzung gesehen hat, daher wird sie über alle Treffer nachgeschlagen.
static void
lsp_treffer_schlüssel(const LSP_treffer_t* alle, n64 anzahl, const LSP_treffer_t* t, g32* datei, g32* von)
{
    *datei = t->dekl_datei;
    *von = t->dekl_von;
    if (t->gruppe_datei >= 0)
    {
        *datei = t->gruppe_datei;
        *von = t->gruppe_von;
        return;
    }
    for (n64 i = 0; i < anzahl; ++i)
    {
        if (alle[i].gruppe_datei >= 0 && alle[i].dekl_datei == t->dekl_datei && alle[i].dekl_von == t->dekl_von)
        {
            *datei = alle[i].gruppe_datei;
            *von = alle[i].gruppe_von;
            return;
        }
    }
}

// Bezeichner, der `byte` überdeckt oder unmittelbar davor endet
static BIS_text_t
lsp_name_bei_byte(const SPF_lsp_dokument_t* dok, g32 byte, g32* von)
{
    BIS_text_t dahinter = {0};
    for (g32 i = 0; i < bis_feld_anzahl(dok->glieder); ++i)
    {
        SPF_glied_t* g = bis_feld_zgr_element(dok->glieder, i);
        if (g->art != SPF_GLIED_BEZEICHNER || byte > g->spanne.bis.versatz || byte < g->spanne.von.versatz)
        {
            continue;
        }
        if (byte < g->spanne.bis.versatz)
        {
            *von = g->spanne.bis.versatz - (g32)g->text.größe;
            return g->text;
        }
        dahinter = g->text;
        *von = g->spanne.bis.versatz - (g32)g->text.größe;
    }
    return dahinter;
}

typedef struct LSP_ziele_t
{
    g32 datei[8];
    g32 von[8];
    g32 anzahl;
    g32 art;
} LSP_ziele_t;

// Durchsucht den Arbeitsbereich nach `name` (und `neuer_name`). `eigene` erhält die Nummer des Dokuments.
static void
lsp_suche_beginnen(
    LSP_suche_t* suche,
    SPF_lsp_server_t* server,
    BIS_speicher_t* speicher,
    const SPF_lsp_dokument_t* dok,
    BIS_text_t name,
    BIS_text_t neuer_name,
    g32* eigene)
{
    *suche = (LSP_suche_t){ .server = server, .speicher = speicher };
    suche->schöpfer = spf_schöpfer(speicher, speicher, server->bs);
    suche->schöpfer.erweiterungen = server->erweiterungen;
    spf_schöpfer_datei_leser_setzen(&suche->schöpfer, lsp_overlay_datei_lesen, server);
    bis_sf_init(&suche->dateien);
    bis_sf_init(&suche->treffer);
    bis_sf_init(&suche->läufe);
    bis_sf_init(&suche->fehler);
    bis_sf_init(&suche->c_namen);
    suche->nummern = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, suche->nummern, 256);
    suche->namen[0] = lsp_text_ablegen(speicher, name.daten, name.größe);
    suche->namen[1] = lsp_text_ablegen(speicher, neuer_name.daten, neuer_name.größe);

    // Geöffnete Dokumente zuerst, damit ihre Pfade zurückgehen, wie der Editor sie kennt
    *eigene = -1;
    for (n64 i = 0; i < bis_sf_anzahl(&server->dokumente); ++i)
    {
        SPF_lsp_dokument_t* offen = bis_sf_element(&server->dokumente, i);
        if (offen->aktiv && offen->pfad_länge > 0)
        {
            BIS_text_t pfad = lsp_text_ablegen(speicher, offen->pfad_puffer, offen->pfad_länge);
            g32 nummer = lsp_suche_datei(suche, pfad);
            if (offen == dok)
            {
                *eigene = nummer;
            }
        }
    }
    for (n64 i = 0; i < bis_sf_anzahl(&server->ordner); ++i)
    {
        lsp_suche_ordner(suche, bis_sf_wert(&server->ordner, i), 0);
    }

    lsp_suche_ausführen(suche);
}

// Alle Treffer zusammenhängend, nach Datei und Stelle geordnet
static LSP_treffer_t*
lsp_suche_treffer_ordnen(LSP_suche_t* suche, n64* anzahl)
{
    *anzahl = bis_sf_anzahl(&suche->treffer);
    LSP_treffer_t* alle = suche->speicher->Anfordern(
        suche->speicher, (g64)(*anzahl + 1) * (g64)sizeof(LSP_treffer_t));
    for (n64 i = 0; i < *anzahl; ++i)
    {
        alle[i] = bis_sf_wert(&suche->treffer, i);
    }
    qsort(alle, (size_t)*anzahl, sizeof(LSP_treffer_t), lsp_treffer_vergleichen);
    return alle;
}

// Was meint der Name unter dem Cursor? Je nach Einbindung kann es mehrere Antworten geben.
static void
lsp_suche_ziele(
    const LSP_treffer_t* alle, n64 anzahl, g32 datei, g32 von, LSP_ziele_t* ziele)
{
    *ziele = (LSP_ziele_t){0};
    for (n64 i = 0; i < anzahl && ziele->anzahl < 8; ++i)
    {
        if (alle[i].neu || alle[i].datei != datei || alle[i].von != von || alle[i].dekl_datei < 0)
        {
            continue;
        }
        lsp_treffer_schlüssel(
            alle, anzahl, &alle[i], &ziele->datei[ziele->anzahl], &ziele->von[ziele->anzahl]);
        ziele->art = alle[i].art;
        ziele->anzahl += 1;
    }
}

// Meint der Treffer eines der Ziele?
static w32
lsp_treffer_passt(const LSP_treffer_t* alle, n64 anzahl, const LSP_treffer_t* t, const LSP_ziele_t* ziele)
{
    if (t->neu || t->dekl_datei < 0)
    {
        return false;
    }
    g32 datei = 0;
    g32 von = 0;
    lsp_treffer_schlüssel(alle, anzahl, t, &datei, &von);
    for (g32 z = 0; z < ziele->anzahl; ++z)
    {
        if (ziele->datei[z] == datei && ziele->von[z] == von)
        {
            return true;
        }
    }
    return false;
}

static void
lsp_references_behandeln(
    SPF_lsp_server_t* server,
    const BIS_json_wert_t* id,
    const BIS_json_wert_t* params,
    BIS_json_schreiber_t* ausgabe)
{
    BIS_json_schreiber_t body;
    bis_json_schreiber_init(&body, server->bs);
    bis_json_schreiber_cstr(&body, "{\"jsonrpc\":\"2.0\",\"id\":");
    lsp_id_schreiben(&body, id);
    bis_json_schreiber_cstr(&body, ",\"result\":[");

    const BIS_json_wert_t* td = bis_json_objekt_feld(params, "textDocument");
    const BIS_json_wert_t* pos = bis_json_objekt_feld(params, "position");
    const BIS_json_wert_t* kontext = bis_json_objekt_feld(params, "context");
    BIS_text_t uri = bis_json_text_wert(bis_json_objekt_feld(td, "uri"));
    g32 zeile = (g32)bis_json_ganz_wert(bis_json_objekt_feld(pos, "line"), -1);
    g32 zeichen = (g32)bis_json_ganz_wert(bis_json_objekt_feld(pos, "character"), -1);
    const BIS_json_wert_t* mit_dekl_w = bis_json_objekt_feld(kontext, "includeDeclaration");
    w32 mit_deklaration = mit_dekl_w == NULL || bis_json_bool_wert(mit_dekl_w, true);

    SPF_lsp_dokument_t* dok = spf_lsp_dokument_suchen_uri(server, uri);
    g32 name_von = 0;
    BIS_text_t name = {0};
    if (dok != NULL && dok->hat_analyse && zeile >= 0 && zeichen >= 0)
    {
        name = lsp_name_bei_byte(dok, spf_lsp_position_zu_byte(dok->quelle, zeile, zeichen), &name_von);
    }

    if (name.größe > 0)
    {
        BIS_speicher_t speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
        LSP_suche_t suche;
        g32 eigene = -1;
        lsp_suche_beginnen(&suche, server, &speicher, dok, name, bis_text(""), &eigene);

        n64 anzahl = 0;
        LSP_treffer_t* alle = lsp_suche_treffer_ordnen(&suche, &anzahl);
        LSP_ziele_t ziele;
        lsp_suche_ziele(alle, anzahl, eigene, name_von, &ziele);

        g32 geschrieben = 0;
        for (n64 i = 0; i < anzahl && ziele.anzahl > 0; ++i)
        {
            const LSP_treffer_t* t = &alle[i];
            if ((t->ist_deklaration && !mit_deklaration) ||
                (i > 0 && alle[i - 1].datei == t->datei && alle[i - 1].von == t->von) ||
                !lsp_treffer_passt(alle, anzahl, t, &ziele))
            {
                continue;
            }

            LSP_datei_t* ort = bis_sf_element(&suche.dateien, t->datei);
            lsp_suche_datei_lesen(&suche, ort);
            char ziel_uri[4096];
            g64 uri_länge = 0;
            if (!ort->lesbar || !spf_lsp_pfad_zu_uri(ort->pfad, ziel_uri, (g64)sizeof(ziel_uri), &uri_länge))
            {
                continue;
            }
            SPF_quelle_position_t a = spf_quelle_position_aus_text(ort->inhalt, t->von);
            SPF_quelle_position_t b = spf_quelle_position_aus_text(ort->inhalt, t->bis);

            if (geschrieben++ > 0)
            {
                bis_json_schreiber_zeichen(&body, ',');
            }
            bis_json_schreiber_cstr(&body, "{\"uri\":");
            bis_json_schreiber_str(&body, (BIS_text_t){ .daten = ziel_uri, .größe = uri_länge, .länge = uri_länge });
            bis_json_schreiber_cstr(&body, ",\"range\":");
            lsp_bereich_schreiben(&body, a.zeile - 1, a.spalte_utf16 - 1, b.zeile - 1, b.spalte_utf16 - 1);
            bis_json_schreiber_zeichen(&body, '}');
        }

        bis_speicher_arena_zerstören(&speicher);
    }

    bis_json_schreiber_cstr(&body, "]}");
    lsp_frame_anhängen(ausgabe, &body);
    bis_json_schreiber_zerstören(&body);
}
