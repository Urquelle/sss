// textDocument/prepareRename und textDocument/rename. Wird von lsp.c nach lsp_verweise.c eingebunden.
//
// Sicher umbenannt wird, was das Namensverzeichnis der Deklaration zuordnet. Gleichnamige Bezeichner,
// die keine Analyse auflöst (nicht gewählte `#wenn`-Zweige, nicht ausgeprägte Vorlagen, fehlerhafte
// Stellen), gehen als »zur Bestätigung« an den Editor. Vor der Antwort wird die Änderung probehalber
// angewendet und neu analysiert: Löst sich danach eine Stelle anders auf oder entsteht ein Fehler,
// wird abgelehnt.

#define LSP_UNSICHER_KENNUNG "unsicher"

typedef struct LSP_änderung_t
{
    g32 datei;
    g32 von;
    w32 unsicher;
} LSP_änderung_t;

typedef BIS_SegmentFeld(LSP_änderung_t) LSP_änderungen_t;

static void
lsp_fehler_antworten(
    SPF_lsp_server_t* server,
    const BIS_json_wert_t* id,
    const char* meldung,
    BIS_json_schreiber_t* ausgabe)
{
    BIS_json_schreiber_t body;
    bis_json_schreiber_init(&body, server->bs);
    bis_json_schreiber_cstr(&body, "{\"jsonrpc\":\"2.0\",\"id\":");
    lsp_id_schreiben(&body, id);
    // -32803: RequestFailed; der Editor zeigt die Meldung an
    bis_json_schreiber_cstr(&body, ",\"error\":{\"code\":-32803,\"message\":");
    bis_json_schreiber_str(&body, bis_text((char*)meldung));
    bis_json_schreiber_cstr(&body, "}}");
    lsp_frame_anhängen(ausgabe, &body);
    bis_json_schreiber_zerstören(&body);
}

static void
lsp_editor_fähigkeiten_übernehmen(SPF_lsp_server_t* server, const BIS_json_wert_t* params)
{
    const BIS_json_wert_t* fähig = bis_json_objekt_feld(
        bis_json_objekt_feld(bis_json_objekt_feld(params, "capabilities"), "workspace"), "workspaceEdit");
    server->kann_annotationen =
        bis_json_bool_wert(bis_json_objekt_feld(fähig, "documentChanges"), false) &&
        bis_json_objekt_feld(fähig, "changeAnnotationSupport") != NULL;
}

static w32
lsp_ist_schlüsselwort(BIS_text_t wort)
{
#define X(NAME, WORT, KATEGORIE, DIREKTIVE) \
    if ((KATEGORIE) != SPF_WORT_NUR_DIREKTIVE && bis_text_ist_gleich(wort, bis_text(WORT))) return true;
    SPF_SCHLÜSSELWÖRTER(X)
#undef X
    return false;
}

// Schlüsselwörter sind auch als Feld (`s/wert`) und mit '@' als Name erlaubt: entscheidend ist dann, ob an
// der Stelle ein deklarierter Name steht. `ego` und `Ego` gibt die Sprache vor.
static w32
lsp_name_ist_vorgegeben(const SPF_lsp_dokument_t* dok, BIS_text_t name, g32 von)
{
    if (bis_text_ist_gleich(name, bis_text(SCHLÜSSELWORT_EGO)) ||
        bis_text_ist_gleich(name, bis_text(SCHLÜSSELWORT_EGO_TYP)))
    {
        return true;
    }
    if (!lsp_ist_schlüsselwort(name))
    {
        return false;
    }
    const SPF_name_stelle_t* s = spf_verzeichnis_stelle_bei(dok->verzeichnis, dok->quelle->name, von);
    return s == NULL || s->dekl_datei.daten == NULL;
}

static w32
lsp_ist_direktive(const SPF_lsp_dokument_t* dok, g32 von)
{
    return von > 0 && dok->quelle->inhalt.daten[von - 1] == '#';
}

// Ist `name` genau ein Bezeichner und kein Schlüsselwort?
static w32
lsp_name_ist_gültig(SPF_lsp_server_t* server, BIS_speicher_t* speicher, BIS_text_t name)
{
    if (name.größe <= 0 || name.größe > 255 || lsp_ist_schlüsselwort(name))
    {
        return false;
    }
    BIS_text_t kopie = lsp_text_ablegen(speicher, name.daten, name.größe);
    SPF_schöpfer_t schöpfer = spf_schöpfer(speicher, speicher, server->bs);
    schöpfer.erweiterungen = server->erweiterungen;
    SPF_lexer_t* lexer = spf_lexer(speicher, bis_text("<neuer name>"), kopie);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&schöpfer, lexer, 0);
    if (bis_feld_anzahl(glieder) < 1 || spf_diagnostik_hat_fehler(lexer->diagnostik))
    {
        return false;
    }
    SPF_glied_t* g = bis_feld_zgr_element(glieder, 0);
    SPF_glied_t* rest = bis_feld_anzahl(glieder) > 1 ? bis_feld_zgr_element(glieder, 1) : NULL;
    return g->art == SPF_GLIED_BEZEICHNER && !g->ist_eskapiert && g->text.größe == name.größe &&
        (rest == NULL || rest->art == SPF_GLIED_ENDE);
}

static BIS_text_t
lsp_dateiname(BIS_text_t pfad)
{
    g64 ab = pfad.größe;
    while (ab > 0 && !bis_bs_pfad_ist_trenner(pfad.daten[ab - 1]))
    {
        ab -= 1;
    }
    BIS_text_t erg = { .daten = pfad.daten + ab, .größe = pfad.größe - ab };
    erg.länge = bis_text_länge(erg);
    return erg;
}

// »Vorlage (datei:zeile)« als Meldung; `vorlage` darf `%.*s` für den Namen enthalten
static const char*
lsp_meldung_mit_ort(
    LSP_suche_t* suche, const char* vorlage, BIS_text_t name, g32 datei, g32 zeile)
{
    char text[2048];
    char kopf[1536];
    snprintf(kopf, sizeof(kopf), vorlage, (int)name.größe, name.daten);
    LSP_datei_t* d = bis_sf_element(&suche->dateien, datei);
    BIS_text_t n = lsp_dateiname(d->pfad);
    int länge = snprintf(text, sizeof(text), "%s (%.*s:%d)", kopf, (int)n.größe, n.daten, (int)zeile);
    return lsp_text_ablegen(suche->speicher, text, länge < (int)sizeof(text) ? länge : (int)sizeof(text) - 1).daten;
}

static g32
lsp_zeile(LSP_suche_t* suche, g32 datei, g32 von)
{
    LSP_datei_t* d = bis_sf_element(&suche->dateien, datei);
    lsp_suche_datei_lesen(suche, d);
    return d->lesbar ? (g32)spf_quelle_position_aus_text(d->inhalt, von).zeile : 0;
}

static w32
lsp_datei_ist_bibliothek(LSP_suche_t* suche, g32 datei)
{
    LSP_datei_t* d = bis_sf_element(&suche->dateien, datei);
    return spf_syn_pfad_ist_mitgeliefert(d->pfad);
}

// Hat die Datei selbst Fehler beim Lesen der Syntax? `zeile` erhält die erste Stelle.
static w32
lsp_syntaxfehler(LSP_suche_t* suche, g32 nummer, g32* zeile)
{
    LSP_datei_t* datei = bis_sf_element(&suche->dateien, nummer);
    lsp_suche_datei_lesen(suche, datei);
    if (!datei->lesbar)
    {
        return false;
    }

    BIS_speicher_t speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t schöpfer = spf_schöpfer(&speicher, &speicher, suche->server->bs);
    schöpfer.erweiterungen = suche->server->erweiterungen;
    spf_schöpfer_datei_leser_setzen(&schöpfer, lsp_overlay_datei_lesen, suche->server);
    SPF_lexer_t* lexer = spf_lexer(&speicher, datei->pfad, datei->inhalt);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&schöpfer, lexer, 0);
    SPF_syntax_t* syntax = spf_syntax(&schöpfer, datei->pfad, glieder);
    spf_syn_starten(syntax, 0);

    w32 erg = false;
    SPF_diagnostik_t* quellen[] = { &lexer->diagnostik, &syntax->diagnostik };
    for (g32 q = 0; q < 2 && !erg; ++q)
    {
        for (g32 i = 0; i < bis_feld_anzahl(quellen[q]->meldungen) && !erg; ++i)
        {
            SPF_meldung_t* m = bis_feld_zgr_element(quellen[q]->meldungen, i);
            if (m->fehler == NULL || m->fehler->schwere != SPF_DIAGNOSTIK_SCHWERE_FEHLER)
            {
                continue;
            }
            // Fehler eingebundener Dateien zählen bei diesen
            BIS_text_t ort = spf_stelle_datei(&m->spanne.von);
            if (ort.daten != NULL &&
                !bis_text_ist_gleich(lsp_pfad_schlüssel(&speicher, ort), datei->schlüssel))
            {
                continue;
            }
            *zeile = spf_stelle_text(&m->spanne.von).daten != NULL
                ? (g32)spf_quelle_position_aus_text(spf_stelle_text(&m->spanne.von), m->spanne.von.versatz).zeile : 1;
            erg = true;
        }
    }

    bis_speicher_arena_zerstören(&speicher);
    return erg;
}

// Alle über `#lade` (und `mit_import`) erreichbaren Dateien
static void
lsp_erreichbar(LSP_suche_t* suche, g32 nummer, w32 mit_import, w32* gesehen)
{
    if (gesehen[nummer])
    {
        return;
    }
    gesehen[nummer] = true;
    LSP_datei_t* datei = bis_sf_element(&suche->dateien, nummer);
    for (n64 i = 0; i < bis_sf_anzahl(&datei->lädt); ++i)
    {
        lsp_erreichbar(suche, bis_sf_wert(&datei->lädt, i), mit_import, gesehen);
    }
    for (n64 i = 0; mit_import && i < bis_sf_anzahl(&datei->importiert); ++i)
    {
        lsp_erreichbar(suche, bis_sf_wert(&datei->importiert, i), mit_import, gesehen);
    }
}

// Dateien, in denen die Deklaration sichtbar sein kann: die Teile jedes Laufs, der sie erreicht
static void
lsp_verwandte_dateien(LSP_suche_t* suche, const LSP_ziele_t* ziele, w32* verwandt, g32 anzahl)
{
    w32* gesehen = suche->speicher->Anfordern(suche->speicher, (g64)anzahl * (g64)sizeof(w32));
    memset(verwandt, 0, (size_t)anzahl * sizeof(w32));
    for (n64 l = 0; l < bis_sf_anzahl(&suche->läufe); ++l)
    {
        g32 wurzel = bis_sf_wert(&suche->läufe, l);
        memset(gesehen, 0, (size_t)anzahl * sizeof(w32));
        lsp_erreichbar(suche, wurzel, true, gesehen);
        w32 sieht = false;
        for (g32 z = 0; z < ziele->anzahl; ++z)
        {
            sieht = sieht || gesehen[ziele->datei[z]];
        }
        if (sieht)
        {
            memset(gesehen, 0, (size_t)anzahl * sizeof(w32));
            lsp_erreichbar(suche, wurzel, false, gesehen);
            for (g32 i = 0; i < anzahl; ++i)
            {
                verwandt[i] = verwandt[i] || gesehen[i];
            }
        }
    }
    for (g32 z = 0; z < ziele->anzahl; ++z)
    {
        verwandt[ziele->datei[z]] = true;
    }
}

// Die Deklaration auf Dateiebene, die `byte` enthält, und die Klammertiefe an dieser Stelle
static void
lsp_oberste_deklaration(
    BIS_Feld(SPF_glied_t*) glieder, g32 byte, g32* von, g32* bis, g32* tiefe_dort)
{
    g32 tiefe = 0;
    g32 rund = 0;
    g32 anfang = 0;
    w32 enthalten = false;
    *von = 0;
    *bis = INT32_MAX;
    *tiefe_dort = 0;

    for (g32 i = 0; i < bis_feld_anzahl(glieder); ++i)
    {
        SPF_glied_t* g = bis_feld_zgr_element(glieder, i);
        if (!enthalten && g->spanne.bis.versatz > byte)
        {
            enthalten = true;
            *tiefe_dort = tiefe + rund;
        }
        if (g->art == SPF_GLIED_GKLAMMER_AUF)
        {
            tiefe += 1;
        }
        else if (g->art == SPF_GLIED_GKLAMMER_ZU)
        {
            tiefe -= 1;
        }
        else if (g->art == SPF_GLIED_RKLAMMER_AUF || g->art == SPF_GLIED_EKLAMMER_AUF)
        {
            rund += 1;
        }
        else if (g->art == SPF_GLIED_RKLAMMER_ZU || g->art == SPF_GLIED_EKLAMMER_ZU)
        {
            rund -= 1;
        }

        w32 ende = tiefe <= 0 && rund <= 0 &&
            (g->art == SPF_GLIED_GKLAMMER_ZU || g->art == SPF_GLIED_PUNKT);
        if (ende)
        {
            if (enthalten)
            {
                *von = anfang;
                *bis = g->spanne.bis.versatz;
                return;
            }
            anfang = g->spanne.bis.versatz;
        }
    }
    *von = anfang;
}

static int
lsp_änderung_vergleichen(const void* a, const void* b)
{
    const LSP_änderung_t* links = a;
    const LSP_änderung_t* rechts = b;
    if (links->datei != rechts->datei)
    {
        return links->datei < rechts->datei ? -1 : 1;
    }
    return (links->von > rechts->von) - (links->von < rechts->von);
}

static BIS_Feld(SPF_glied_t*)
lsp_datei_glieder(LSP_suche_t* suche, const LSP_datei_t* datei)
{
    SPF_lexer_t* lexer = spf_lexer(suche->speicher, datei->pfad, datei->inhalt);
    return spf_lexer_starten(&suche->schöpfer, lexer, 0);
}

// Gleichnamige Bezeichner, die keine Analyse auflöst
static void
lsp_unsichere_stellen(
    LSP_suche_t* suche,
    const LSP_treffer_t* alle,
    n64 anzahl,
    const LSP_ziele_t* ziele,
    const w32* verwandt,
    g32 dateien,
    w32 in_bibliothek,
    LSP_änderungen_t* änderungen)
{
    // Lokale Namen gelten nur in ihrer Deklaration auf Dateiebene
    g32 lokal_datei = -1;
    g32 lokal_von = 0;
    g32 lokal_bis = 0;
    g32 art = ziele->art;
    if (art == SPF_NAME_PARAMETER || art == SPF_NAME_TYPPARAMETER || art == SPF_NAME_VARIABLE ||
        art == SPF_NAME_KONSTANTE || art == SPF_NAME_MARKE)
    {
        LSP_datei_t* d = bis_sf_element(&suche->dateien, ziele->datei[0]);
        lsp_suche_datei_lesen(suche, d);
        if (d->lesbar)
        {
            g32 tiefe = 0;
            lsp_oberste_deklaration(lsp_datei_glieder(suche, d), ziele->von[0], &lokal_von, &lokal_bis, &tiefe);
            if (art == SPF_NAME_PARAMETER || art == SPF_NAME_TYPPARAMETER || tiefe > 0)
            {
                lokal_datei = ziele->datei[0];
            }
        }
    }

    BIS_text_t name = suche->namen[0];
    for (g32 f = 0; f < dateien; ++f)
    {
        LSP_datei_t* d = bis_sf_element(&suche->dateien, f);
        if (!verwandt[f] || (lokal_datei >= 0 && f != lokal_datei) ||
            (!in_bibliothek && spf_syn_pfad_ist_mitgeliefert(d->pfad)))
        {
            continue;
        }
        lsp_suche_datei_lesen(suche, d);
        if (!d->lesbar || d->inhalt.daten == NULL || strstr(d->inhalt.daten, name.daten) == NULL)
        {
            continue;
        }

        BIS_Feld(SPF_glied_t*) glieder = lsp_datei_glieder(suche, d);
        n64 t = 0;
        while (t < anzahl && alle[t].datei < f)
        {
            t += 1;
        }
        for (g32 i = 0; i < bis_feld_anzahl(glieder); ++i)
        {
            SPF_glied_t* g = bis_feld_zgr_element(glieder, i);
            if (g->art != SPF_GLIED_BEZEICHNER || g->spanne.von.erzeugt || !bis_text_ist_gleich(g->text, name))
            {
                continue;
            }
            if (i > 0 && ((SPF_glied_t*)bis_feld_zgr_element(glieder, i - 1))->art == SPF_GLIED_RAUTE)
            {
                continue;
            }
            g32 von = g->spanne.bis.versatz - (g32)name.größe;
            if (lokal_datei >= 0 && (von < lokal_von || von >= lokal_bis))
            {
                continue;
            }
            while (t < anzahl && alle[t].datei == f && alle[t].von < von)
            {
                t += 1;
            }
            if (t < anzahl && alle[t].datei == f && alle[t].von == von)
            {
                continue; // eine Analyse kennt die Stelle
            }
            LSP_änderung_t ä = { .datei = f, .von = von, .unsicher = true };
            bis_sf_hinzufügen(suche->speicher, änderungen, ä);
        }
    }
}

// Versatz nach dem Umbenennen aller sicheren Stellen davor
static g32
lsp_versatz_danach(const LSP_änderung_t* sicher, n64 anzahl, g32 datei, g32 versatz, g32 unterschied)
{
    g32 davor = 0;
    for (n64 i = 0; i < anzahl; ++i)
    {
        davor += sicher[i].datei == datei && sicher[i].von < versatz;
    }
    return versatz + davor * unterschied;
}

static int
lsp_belegung_vergleichen(const void* a, const void* b)
{
    const LSP_treffer_t* l = a;
    const LSP_treffer_t* r = b;
    const g32 links[] = { l->datei, l->von, (g32)l->neu, l->dekl_datei, l->dekl_datei >= 0 ? l->dekl_von : 0 };
    const g32 rechts[] = { r->datei, r->von, (g32)r->neu, r->dekl_datei, r->dekl_datei >= 0 ? r->dekl_von : 0 };
    for (g32 i = 0; i < 5; ++i)
    {
        if (links[i] != rechts[i])
        {
            return links[i] < rechts[i] ? -1 : 1;
        }
    }
    return 0;
}

// Wendet die sicheren Änderungen probehalber an und analysiert neu. NULL, wenn nichts dagegen spricht.
static const char*
lsp_konflikt_prüfen(
    LSP_suche_t* suche,
    const LSP_treffer_t* alle,
    n64 anzahl,
    const LSP_änderung_t* sicher,
    n64 sichere)
{
    BIS_speicher_t* sp = suche->speicher;
    BIS_text_t alt = suche->namen[0];
    BIS_text_t neu = suche->namen[1];
    g32 unterschied = (g32)neu.größe - (g32)alt.größe;

    BIS_tabelle_t* ersatz = bis_tabelle_erstellen(sp);
    bis_tabelle_init(sp, ersatz, 16);
    for (n64 i = 0; i < sichere;)
    {
        n64 j = i;
        while (j < sichere && sicher[j].datei == sicher[i].datei)
        {
            j += 1;
        }
        LSP_datei_t* d = bis_sf_element(&suche->dateien, sicher[i].datei);
        lsp_suche_datei_lesen(suche, d);
        g64 größe = d->inhalt.größe + (g64)(j - i) * unterschied;
        char* ziel = (char*)sp->Anfordern(sp, größe + 1);
        g64 gelesen = 0;
        g64 geschrieben = 0;
        for (n64 k = i; k < j; ++k)
        {
            g64 stück = sicher[k].von - gelesen;
            memcpy(ziel + geschrieben, d->inhalt.daten + gelesen, (size_t)stück);
            geschrieben += stück;
            memcpy(ziel + geschrieben, neu.daten, (size_t)neu.größe);
            geschrieben += neu.größe;
            gelesen = sicher[k].von + alt.größe;
        }
        memcpy(ziel + geschrieben, d->inhalt.daten + gelesen, (size_t)(d->inhalt.größe - gelesen));
        ziel[größe] = '\0';

        BIS_text_t* inhalt = sp->Anfordern(sp, sizeof(BIS_text_t));
        *inhalt = (BIS_text_t){ .daten = ziel, .größe = größe };
        inhalt->länge = bis_text_länge(*inhalt);
        bis_tabelle_setzen(sp, ersatz, d->schlüssel, inhalt);
        i = j;
    }

    // Erwartung: dieselben Stellen mit denselben Deklarationen, nur verschoben und umbenannt
    LSP_treffer_t* erwartet = sp->Anfordern(sp, (g64)(anzahl + 1) * (g64)sizeof(LSP_treffer_t));
    n64 s = 0;
    for (n64 i = 0; i < anzahl; ++i)
    {
        LSP_treffer_t e = alle[i];
        while (s < sichere && (sicher[s].datei < e.datei || (sicher[s].datei == e.datei && sicher[s].von < e.von)))
        {
            s += 1;
        }
        e.neu = e.neu || (s < sichere && sicher[s].datei == e.datei && sicher[s].von == e.von);
        e.von = lsp_versatz_danach(sicher, sichere, e.datei, e.von, unterschied);
        if (e.dekl_datei >= 0)
        {
            e.dekl_von = lsp_versatz_danach(sicher, sichere, e.dekl_datei, e.dekl_von, unterschied);
        }
        erwartet[i] = e;
    }
    qsort(erwartet, (size_t)anzahl, sizeof(LSP_treffer_t), lsp_belegung_vergleichen);

    n64 fehler_vorher = bis_sf_anzahl(&suche->fehler);
    LSP_fehler_t* vorher = sp->Anfordern(sp, (g64)(fehler_vorher + 1) * (g64)sizeof(LSP_fehler_t));
    for (n64 i = 0; i < fehler_vorher; ++i)
    {
        vorher[i] = bis_sf_wert(&suche->fehler, i);
    }

    bis_sf_leeren(&suche->treffer);
    bis_sf_leeren(&suche->fehler);
    suche->server->ersatz = ersatz;
    for (n64 l = 0; l < bis_sf_anzahl(&suche->läufe); ++l)
    {
        lsp_suche_analysieren(suche, bis_sf_wert(&suche->läufe, l));
    }
    suche->server->ersatz = NULL;

    if ((n64)bis_sf_anzahl(&suche->fehler) > fehler_vorher)
    {
        // Die erste Meldung, die es vorher nicht gab
        for (n64 i = 0; i < bis_sf_anzahl(&suche->fehler); ++i)
        {
            LSP_fehler_t f = bis_sf_wert(&suche->fehler, i);
            w32 bekannt = false;
            for (n64 k = 0; k < fehler_vorher && !bekannt; ++k)
            {
                bekannt = bis_text_ist_gleich(vorher[k].text, f.text);
            }
            if (!bekannt || i + 1 == bis_sf_anzahl(&suche->fehler))
            {
                char vorlage[1024];
                snprintf(vorlage, sizeof(vorlage), "Mit »%%.*s« entstünde ein Fehler: %.*s",
                    (int)(f.text.größe < 700 ? f.text.größe : 700), f.text.daten);
                return lsp_meldung_mit_ort(suche, vorlage, neu, f.datei, f.zeile);
            }
        }
    }

    n64 nachher_anzahl = 0;
    LSP_treffer_t* nachher = lsp_suche_treffer_ordnen(suche, &nachher_anzahl);
    qsort(nachher, (size_t)nachher_anzahl, sizeof(LSP_treffer_t), lsp_belegung_vergleichen);

    const LSP_treffer_t* seiten[] = { erwartet, nachher };
    const n64 größen[] = { anzahl, nachher_anzahl };
    for (g32 seite = 0; seite < 2; ++seite)
    {
        for (n64 i = 0; i < größen[seite]; ++i)
        {
            const LSP_treffer_t* t = &seiten[seite][i];
            if (bsearch(t, seiten[1 - seite], (size_t)größen[1 - seite], sizeof(LSP_treffer_t),
                    lsp_belegung_vergleichen) != NULL)
            {
                continue;
            }
            LSP_datei_t* d = bis_sf_element(&suche->dateien, t->datei);
            BIS_text_t* inhalt = bis_tabelle_suchen(ersatz, d->schlüssel);
            lsp_suche_datei_lesen(suche, d);
            g32 zeile = (g32)spf_quelle_position_aus_text(inhalt != NULL ? *inhalt : d->inhalt, t->von).zeile;
            return lsp_meldung_mit_ort(
                suche, "Mit »%.*s« bekäme ein Name eine andere Bedeutung", neu, t->datei, zeile);
        }
    }
    return NULL;
}

static void
lsp_änderung_schreiben(
    BIS_json_schreiber_t* body, LSP_datei_t* datei, const LSP_änderung_t* ä, BIS_text_t alt, BIS_text_t neu)
{
    SPF_quelle_position_t a = spf_quelle_position_aus_text(datei->inhalt, ä->von);
    SPF_quelle_position_t b = spf_quelle_position_aus_text(datei->inhalt, ä->von + (g32)alt.größe);
    bis_json_schreiber_cstr(body, "{\"range\":");
    lsp_bereich_schreiben(body, a.zeile - 1, a.spalte_utf16 - 1, b.zeile - 1, b.spalte_utf16 - 1);
    bis_json_schreiber_cstr(body, ",\"newText\":");
    bis_json_schreiber_str(body, neu);
    if (ä->unsicher)
    {
        bis_json_schreiber_cstr(body, ",\"annotationId\":\"" LSP_UNSICHER_KENNUNG "\"");
    }
    bis_json_schreiber_zeichen(body, '}');
}

// Das WorkspaceEdit; `änderungen` sind nach Datei und Stelle geordnet
static void
lsp_änderungen_schreiben(
    LSP_suche_t* suche, BIS_json_schreiber_t* body, const LSP_änderung_t* änderungen, n64 anzahl)
{
    w32 annotationen = suche->server->kann_annotationen;
    w32 unsichere = false;
    bis_json_schreiber_cstr(body, annotationen ? "{\"documentChanges\":[" : "{\"changes\":{");

    g32 dateien = 0;
    for (n64 i = 0; i < anzahl;)
    {
        n64 j = i;
        while (j < anzahl && änderungen[j].datei == änderungen[i].datei)
        {
            j += 1;
        }
        LSP_datei_t* d = bis_sf_element(&suche->dateien, änderungen[i].datei);
        lsp_suche_datei_lesen(suche, d);
        char uri[4096];
        g64 uri_länge = 0;
        g32 hier = 0;
        for (n64 k = i; k < j; ++k)
        {
            hier += annotationen || !änderungen[k].unsicher;
        }
        if (hier > 0 && d->lesbar && spf_lsp_pfad_zu_uri(d->pfad, uri, (g64)sizeof(uri), &uri_länge))
        {
            if (dateien++ > 0)
            {
                bis_json_schreiber_zeichen(body, ',');
            }
            BIS_text_t u = { .daten = uri, .größe = uri_länge, .länge = uri_länge };
            if (annotationen)
            {
                bis_json_schreiber_cstr(body, "{\"textDocument\":{\"uri\":");
                bis_json_schreiber_str(body, u);
                bis_json_schreiber_cstr(body, ",\"version\":null},\"edits\":[");
            }
            else
            {
                bis_json_schreiber_str(body, u);
                bis_json_schreiber_cstr(body, ":[");
            }
            g32 geschrieben = 0;
            for (n64 k = i; k < j; ++k)
            {
                if (!annotationen && änderungen[k].unsicher)
                {
                    continue;
                }
                if (geschrieben++ > 0)
                {
                    bis_json_schreiber_zeichen(body, ',');
                }
                unsichere = unsichere || änderungen[k].unsicher;
                lsp_änderung_schreiben(body, d, &änderungen[k], suche->namen[0], suche->namen[1]);
            }
            bis_json_schreiber_cstr(body, annotationen ? "]}" : "]");
        }
        i = j;
    }

    bis_json_schreiber_zeichen(body, annotationen ? ']' : '}');
    if (unsichere)
    {
        bis_json_schreiber_cstr(body,
            ",\"changeAnnotations\":{\"" LSP_UNSICHER_KENNUNG "\":{\"label\":\"Nicht sicher zugeordnet\","
            "\"needsConfirmation\":true,\"description\":\"Gleichnamig, aber nicht aufgelöst (etwa in einem "
            "nicht gewählten #wenn-Zweig)\"}}");
    }
    bis_json_schreiber_zeichen(body, '}');
}

// Ohne Bestätigungsmöglichkeit bleiben unsichere Stellen unverändert; der Editor erfährt, welche
static void
lsp_ausgelassene_melden(
    LSP_suche_t* suche, const LSP_änderung_t* änderungen, n64 anzahl, BIS_json_schreiber_t* ausgabe)
{
    BIS_json_schreiber_t text;
    bis_json_schreiber_init(&text, suche->server->bs);
    g32 gezählt = 0;
    for (n64 i = 0; i < anzahl; ++i)
    {
        if (!änderungen[i].unsicher)
        {
            continue;
        }
        LSP_datei_t* d = bis_sf_element(&suche->dateien, änderungen[i].datei);
        BIS_text_t n = lsp_dateiname(d->pfad);
        char ort[1024];
        int länge = snprintf(ort, sizeof(ort), "%s%.*s:%d",
            gezählt++ == 0 ? "Nicht sicher zugeordnet und unverändert: " : ", ",
            (int)n.größe, n.daten, (int)lsp_zeile(suche, änderungen[i].datei, änderungen[i].von));
        bis_json_schreiber_roh(&text, ort, länge < (int)sizeof(ort) ? länge : (int)sizeof(ort) - 1);
    }

    if (gezählt > 0)
    {
        BIS_json_schreiber_t body;
        bis_json_schreiber_init(&body, suche->server->bs);
        bis_json_schreiber_cstr(&body,
            "{\"jsonrpc\":\"2.0\",\"method\":\"window/showMessage\",\"params\":{\"type\":2,\"message\":");
        bis_json_schreiber_str(&body, bis_json_schreiber_text(&text));
        bis_json_schreiber_cstr(&body, "}}");
        lsp_frame_anhängen(ausgabe, &body);
        bis_json_schreiber_zerstören(&body);
    }
    bis_json_schreiber_zerstören(&text);
}

// Dokument, Name unter dem Cursor und dessen Anfang
static SPF_lsp_dokument_t*
lsp_cursor_name(SPF_lsp_server_t* server, const BIS_json_wert_t* params, BIS_text_t* name, g32* von)
{
    const BIS_json_wert_t* td = bis_json_objekt_feld(params, "textDocument");
    const BIS_json_wert_t* pos = bis_json_objekt_feld(params, "position");
    g32 zeile = (g32)bis_json_ganz_wert(bis_json_objekt_feld(pos, "line"), -1);
    g32 zeichen = (g32)bis_json_ganz_wert(bis_json_objekt_feld(pos, "character"), -1);

    SPF_lsp_dokument_t* dok = spf_lsp_dokument_suchen_uri(
        server, bis_json_text_wert(bis_json_objekt_feld(td, "uri")));
    *name = (BIS_text_t){0};
    if (dok != NULL && dok->hat_analyse && zeile >= 0 && zeichen >= 0)
    {
        *name = lsp_name_bei_byte(dok, spf_lsp_position_zu_byte(dok->quelle, zeile, zeichen), von);
    }
    return dok;
}

static void
lsp_prepare_rename_behandeln(
    SPF_lsp_server_t* server,
    const BIS_json_wert_t* id,
    const BIS_json_wert_t* params,
    BIS_json_schreiber_t* ausgabe)
{
    BIS_text_t name = {0};
    g32 von = 0;
    SPF_lsp_dokument_t* dok = lsp_cursor_name(server, params, &name, &von);

    if (name.größe > 0)
    {
        if (lsp_ist_direktive(dok, von) || lsp_name_ist_vorgegeben(dok, name, von))
        {
            lsp_fehler_antworten(server, id, "Schlüsselwörter lassen sich nicht umbenennen.", ausgabe);
            return;
        }
        const SPF_name_stelle_t* s = spf_verzeichnis_stelle_bei(dok->verzeichnis, dok->quelle->name, von);
        if (s != NULL && s->dekl_datei.daten == NULL)
        {
            lsp_fehler_antworten(server, id, "Eingebaute Namen lassen sich nicht umbenennen.", ausgabe);
            return;
        }
        if (s != NULL && spf_syn_pfad_ist_mitgeliefert(s->dekl_datei) &&
            !spf_syn_pfad_ist_mitgeliefert(dok->quelle->name))
        {
            lsp_fehler_antworten(
                server, id, "Namen der mitgelieferten Bibliothek werden von außen nicht umbenannt.", ausgabe);
            return;
        }
    }

    BIS_json_schreiber_t body;
    bis_json_schreiber_init(&body, server->bs);
    bis_json_schreiber_cstr(&body, "{\"jsonrpc\":\"2.0\",\"id\":");
    lsp_id_schreiben(&body, id);
    bis_json_schreiber_cstr(&body, ",\"result\":");
    if (name.größe > 0)
    {
        SPF_quelle_position_t a = spf_quelle_position(dok->quelle, von);
        SPF_quelle_position_t b = spf_quelle_position(dok->quelle, von + (g32)name.größe);
        bis_json_schreiber_cstr(&body, "{\"range\":");
        lsp_bereich_schreiben(&body, a.zeile - 1, a.spalte_utf16 - 1, b.zeile - 1, b.spalte_utf16 - 1);
        bis_json_schreiber_cstr(&body, ",\"placeholder\":");
        bis_json_schreiber_str(&body, name);
        bis_json_schreiber_zeichen(&body, '}');
    }
    else
    {
        bis_json_schreiber_null(&body);
    }
    bis_json_schreiber_zeichen(&body, '}');
    lsp_frame_anhängen(ausgabe, &body);
    bis_json_schreiber_zerstören(&body);
}

// Führt das Umbenennen aus; liefert die Ablehnung als Text oder NULL, wenn `ausgabe` die Antwort enthält
static const char*
lsp_umbenennen(
    SPF_lsp_server_t* server,
    BIS_speicher_t* speicher,
    const SPF_lsp_dokument_t* dok,
    const BIS_json_wert_t* id,
    BIS_text_t name,
    g32 name_von,
    BIS_text_t neuer_name,
    BIS_json_schreiber_t* ausgabe)
{
    LSP_suche_t suche;
    g32 eigene = -1;
    lsp_suche_beginnen(&suche, server, speicher, dok, name, neuer_name, &eigene);
    if (eigene < 0)
    {
        return "Das Dokument ist dem Server nicht als Datei bekannt.";
    }

    g32 zeile = 0;
    if (lsp_syntaxfehler(&suche, eigene, &zeile))
    {
        return lsp_meldung_mit_ort(&suche, "Syntaxfehler verhindern das Umbenennen von »%.*s«", name, eigene, zeile);
    }

    n64 anzahl = 0;
    LSP_treffer_t* alle = lsp_suche_treffer_ordnen(&suche, &anzahl);
    LSP_ziele_t ziele;
    lsp_suche_ziele(alle, anzahl, eigene, name_von, &ziele);
    if (ziele.anzahl == 0)
    {
        return "Zu diesem Namen ist hier keine Deklaration bekannt (eingebauter Name, nicht gewählter "
               "#wenn-Zweig oder fehlerhafter Quelltext).";
    }

    LSP_änderungen_t änderungen;
    bis_sf_init(&änderungen);
    for (n64 i = 0; i < anzahl; ++i)
    {
        const LSP_treffer_t* t = &alle[i];
        LSP_änderung_t* letzte = bis_sf_letztes(&änderungen);
        if ((letzte != NULL && letzte->datei == t->datei && letzte->von == t->von) ||
            !lsp_treffer_passt(alle, anzahl, t, &ziele))
        {
            continue;
        }
        LSP_änderung_t ä = { .datei = t->datei, .von = t->von };
        bis_sf_hinzufügen(speicher, &änderungen, ä);
    }
    n64 sichere = bis_sf_anzahl(&änderungen);

    w32 in_bibliothek = spf_syn_pfad_ist_mitgeliefert(dok->quelle->name);
    if (!in_bibliothek)
    {
        w32 betrifft = false;
        for (n64 i = 0; i < sichere; ++i)
        {
            betrifft = betrifft || lsp_datei_ist_bibliothek(&suche, bis_sf_element(&änderungen, i)->datei);
        }
        for (g32 z = 0; z < ziele.anzahl; ++z)
        {
            betrifft = betrifft || lsp_datei_ist_bibliothek(&suche, ziele.datei[z]);
        }
        if (betrifft)
        {
            return "Namen der mitgelieferten Bibliothek werden von außen nicht umbenannt.";
        }
    }

    for (n64 i = 0; i < bis_sf_anzahl(&suche.c_namen); ++i)
    {
        LSP_ort_t ort = bis_sf_wert(&suche.c_namen, i);
        for (n64 k = 0; k < sichere; ++k)
        {
            LSP_änderung_t* ä = bis_sf_element(&änderungen, k);
            if (ä->datei == ort.datei && ä->von == ort.von)
            {
                return lsp_meldung_mit_ort(&suche,
                    "»%.*s« ist zugleich der C-Name; erst den C-Namen festschreiben (= »…« bzw. #export »…«)",
                    name, ort.datei, lsp_zeile(&suche, ort.datei, ort.von));
            }
        }
    }

    g32 dateien = (g32)bis_sf_anzahl(&suche.dateien);
    w32* verwandt = speicher->Anfordern(speicher, (g64)dateien * (g64)sizeof(w32));
    lsp_verwandte_dateien(&suche, &ziele, verwandt, dateien);
    for (g32 f = 0; f < dateien; ++f)
    {
        LSP_datei_t* d = bis_sf_element(&suche.dateien, f);
        if (verwandt[f] && d->enthält_name && lsp_syntaxfehler(&suche, f, &zeile))
        {
            return lsp_meldung_mit_ort(&suche, "Syntaxfehler verhindern das Umbenennen von »%.*s«", name, f, zeile);
        }
    }

    lsp_unsichere_stellen(&suche, alle, anzahl, &ziele, verwandt, dateien, in_bibliothek, &änderungen);

    n64 gesamt = bis_sf_anzahl(&änderungen);
    LSP_änderung_t* geordnet = speicher->Anfordern(speicher, (g64)(gesamt + 1) * (g64)sizeof(LSP_änderung_t));
    LSP_änderung_t* sicher = speicher->Anfordern(speicher, (g64)(sichere + 1) * (g64)sizeof(LSP_änderung_t));
    for (n64 i = 0; i < gesamt; ++i)
    {
        geordnet[i] = *bis_sf_element(&änderungen, i);
        if (i < sichere)
        {
            sicher[i] = geordnet[i];
        }
    }
    qsort(geordnet, (size_t)gesamt, sizeof(LSP_änderung_t), lsp_änderung_vergleichen);

    const char* konflikt = lsp_konflikt_prüfen(&suche, alle, anzahl, sicher, sichere);
    if (konflikt != NULL)
    {
        return konflikt;
    }

    BIS_json_schreiber_t body;
    bis_json_schreiber_init(&body, server->bs);
    bis_json_schreiber_cstr(&body, "{\"jsonrpc\":\"2.0\",\"id\":");
    lsp_id_schreiben(&body, id);
    bis_json_schreiber_cstr(&body, ",\"result\":");
    lsp_änderungen_schreiben(&suche, &body, geordnet, gesamt);
    bis_json_schreiber_zeichen(&body, '}');
    lsp_frame_anhängen(ausgabe, &body);
    bis_json_schreiber_zerstören(&body);

    if (!server->kann_annotationen)
    {
        lsp_ausgelassene_melden(&suche, geordnet, gesamt, ausgabe);
    }
    return NULL;
}

static void
lsp_rename_behandeln(
    SPF_lsp_server_t* server,
    const BIS_json_wert_t* id,
    const BIS_json_wert_t* params,
    BIS_json_schreiber_t* ausgabe)
{
    BIS_text_t name = {0};
    g32 von = 0;
    SPF_lsp_dokument_t* dok = lsp_cursor_name(server, params, &name, &von);
    BIS_text_t neuer_name = bis_json_text_wert(bis_json_objekt_feld(params, "newName"));

    BIS_speicher_t speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    const char* ablehnung = NULL;
    if (name.größe <= 0)
    {
        ablehnung = "Hier steht kein Name.";
    }
    else if (lsp_ist_direktive(dok, von) || lsp_name_ist_vorgegeben(dok, name, von))
    {
        ablehnung = "Schlüsselwörter lassen sich nicht umbenennen.";
    }
    else if (!lsp_name_ist_gültig(server, &speicher, neuer_name))
    {
        ablehnung = "Der neue Name ist kein gültiger Bezeichner oder ein Schlüsselwort.";
    }
    else if (bis_text_ist_gleich(name, neuer_name))
    {
        BIS_json_schreiber_t body;
        bis_json_schreiber_init(&body, server->bs);
        bis_json_schreiber_cstr(&body, "{\"jsonrpc\":\"2.0\",\"id\":");
        lsp_id_schreiben(&body, id);
        bis_json_schreiber_cstr(&body, ",\"result\":null}");
        lsp_frame_anhängen(ausgabe, &body);
        bis_json_schreiber_zerstören(&body);
    }
    else
    {
        ablehnung = lsp_umbenennen(server, &speicher, dok, id, name, von, neuer_name, ausgabe);
    }

    // Die Meldung kann in der Arena liegen: erst antworten, dann freigeben
    if (ablehnung != NULL)
    {
        lsp_fehler_antworten(server, id, ablehnung, ausgabe);
    }
    bis_speicher_arena_zerstören(&speicher);
}
