// textDocument/codeAction: Schnellkorrekturen zu den Meldungen (Umbauten: lsp_umbauten.c). Wird von lsp.c nach
// lsp_hervorhebung.c eingebunden.
//
// Die Semantik heftet an die betroffenen Meldungen eine Korrektur (`SPF_korrektur_t`). Daraus entstehen:
// fehlende Zweige einer `weiche`, `..` in einem Muster, ein ähnlicher Name, das passende `#lade` und
// `Bit/SchiebeLinks(a; b)` statt `a <| b`.

#define LSP_ABSTAND_MAX_ZEICHEN 64
#define LSP_VORSCHLÄGE_NAMEN    3
#define LSP_VORSCHLÄGE_LADE     5

#define LSP_BIT_NAME  "Bit"

typedef struct LSP_vorschlag_t
{
    BIS_text_t name;
    g32 abstand;
} LSP_vorschlag_t;

typedef struct LSP_korrekturen_t
{
    SPF_lsp_server_t* server;
    BIS_speicher_t* speicher;
    const SPF_lsp_dokument_t* dok;
    BIS_text_t uri;
    BIS_json_schreiber_t* body;
    g32 anzahl;
    BIS_tabelle_t* gesehen; // Titel und Stelle: dieselbe Korrektur nur einmal
} LSP_korrekturen_t;

// --- Ähnliche Namen -----------------------------------------------------------------------------

static g32
lsp_zeichen_zerlegen(BIS_text_t text, n32* ziel)
{
    g32 anzahl = 0;
    for (g64 i = 0; i < text.größe && anzahl < LSP_ABSTAND_MAX_ZEICHEN;)
    {
        n8 z = (n8)text.daten[i];
        g32 länge = z < 0x80 ? 1 : (z >> 5) == 0x6 ? 2 : (z >> 4) == 0xE ? 3 : 4;
        n32 wert = z;
        for (g32 k = 1; k < länge && i + k < text.größe; ++k)
        {
            wert = (wert << 8) | (n8)text.daten[i + k];
        }
        ziel[anzahl++] = wert;
        i += länge;
    }
    return anzahl;
}

// Zahl der Einfügungen, Löschungen, Ersetzungen und Vertauschungen benachbarter Zeichen
static g32
lsp_namen_abstand(BIS_text_t a, BIS_text_t b, g32* länge_a)
{
    n32 x[LSP_ABSTAND_MAX_ZEICHEN];
    n32 y[LSP_ABSTAND_MAX_ZEICHEN];
    g32 n = lsp_zeichen_zerlegen(a, x);
    g32 m = lsp_zeichen_zerlegen(b, y);
    *länge_a = n;

    g32 zeilen[3][LSP_ABSTAND_MAX_ZEICHEN + 1];
    for (g32 j = 0; j <= m; ++j)
    {
        zeilen[0][j] = j;
    }
    for (g32 i = 1; i <= n; ++i)
    {
        g32* jetzt = zeilen[i % 3];
        const g32* davor = zeilen[(i + 2) % 3];
        const g32* davor2 = zeilen[(i + 1) % 3];
        jetzt[0] = i;
        for (g32 j = 1; j <= m; ++j)
        {
            g32 wert = davor[j - 1] + (x[i - 1] != y[j - 1]);
            if (davor[j] + 1 < wert) wert = davor[j] + 1;
            if (jetzt[j - 1] + 1 < wert) wert = jetzt[j - 1] + 1;
            if (i > 1 && j > 1 && x[i - 1] == y[j - 2] && x[i - 2] == y[j - 1] && davor2[j - 2] + 1 < wert)
            {
                wert = davor2[j - 2] + 1;
            }
            jetzt[j] = wert;
        }
    }
    return zeilen[n % 3][m];
}

// Nimmt `kandidat` auf, wenn er nah genug an `gesucht` liegt; die besten stehen vorne
static void
lsp_vorschlag_prüfen(BIS_text_t gesucht, BIS_text_t kandidat, LSP_vorschlag_t* beste, g32* anzahl)
{
    if (kandidat.größe <= 0 || bis_text_ist_gleich(gesucht, kandidat))
    {
        return;
    }
    for (g64 i = 0; i < kandidat.größe; ++i)
    {
        // Ausprägungen und Hilfsnamen sind kein Quelltext
        if (kandidat.daten[i] == '<' || kandidat.daten[i] == '[' || kandidat.daten[i] == ' ')
        {
            return;
        }
    }
    g32 länge = 0;
    g32 abstand = lsp_namen_abstand(gesucht, kandidat, &länge);
    g32 grenze = länge / 3 > 1 ? länge / 3 : 1;
    if (abstand > grenze || länge < 2)
    {
        return;
    }
    for (g32 i = 0; i < *anzahl; ++i)
    {
        if (bis_text_ist_gleich(beste[i].name, kandidat))
        {
            return;
        }
    }
    g32 platz = *anzahl;
    while (platz > 0 && beste[platz - 1].abstand > abstand)
    {
        platz -= 1;
    }
    if (platz >= LSP_VORSCHLÄGE_NAMEN)
    {
        return;
    }
    g32 ende = *anzahl < LSP_VORSCHLÄGE_NAMEN ? *anzahl : LSP_VORSCHLÄGE_NAMEN - 1;
    for (g32 i = ende; i > platz; --i)
    {
        beste[i] = beste[i - 1];
    }
    beste[platz] = (LSP_vorschlag_t){ .name = kandidat, .abstand = abstand };
    *anzahl = ende + 1;
}

static void
lsp_ähnliche_namen(
    const SPF_lsp_dokument_t* dok, const SPF_korrektur_t* k, LSP_vorschlag_t* beste, g32* anzahl)
{
    *anzahl = 0;
    for (SEM_zone_t* zone = k->zone; zone != NULL; zone = k->nur_zone ? NULL : zone->über)
    {
        if (zone->nur_mitglieder && !k->nur_zone)
        {
            continue;
        }
        for (g32 i = 0; i < bis_feld_anzahl(zone->symbole); ++i)
        {
            SEM_symbol_t* s = spf_sem_zone_symbol(zone, i);
            s = k->nur_zone ? spf_sem_symbol_eigenes(s) : s;
            if (Symbol_Gültig(s) && (!k->nur_typen || s->art == SYM_DATENTYP) && !(k->nur_zone && s->ist_lokal))
            {
                lsp_vorschlag_prüfen(k->name, s->name, beste, anzahl);
            }
        }
    }

    // Methoden stehen nicht in der Zone ihres Typs
    for (n64 i = 0; k->datentyp != NULL && dok->semantik != NULL && i < bis_sf_anzahl(&dok->semantik->impls); ++i)
    {
        SEM_impl_eintrag_t* impl = bis_sf_element(&dok->semantik->impls, i);
        if (impl->ziel_typ == NULL || !sem_datentyp_ist_gleich_nominal(impl->ziel_typ, k->datentyp))
        {
            continue;
        }
        for (n64 m = 0; m < bis_sf_anzahl(&impl->methoden); ++m)
        {
            SEM_impl_methode_t* methode = bis_sf_element(&impl->methoden, m);
            lsp_vorschlag_prüfen(k->name, methode->name, beste, anzahl);
        }
    }
}

// --- Antwort ------------------------------------------------------------------------------------

typedef struct LSP_einfügung_t
{
    g32 von, bis; // Bytes im Dokument
    BIS_text_t text;
} LSP_einfügung_t;

static void
lsp_korrektur_schreiben(
    LSP_korrekturen_t* k,
    const SPF_meldung_t* meldung,
    const char* titel,
    w32 bevorzugt,
    const LSP_einfügung_t* änderungen,
    g32 anzahl)
{
    char schlüssel[1024];
    snprintf(schlüssel, sizeof(schlüssel), "%d:%s", änderungen[0].von, titel);
    if (bis_tabelle_suchen(k->gesehen, bis_text(schlüssel)) != NULL)
    {
        return;
    }
    BIS_text_t ablage = lsp_text_ablegen(k->speicher, schlüssel, (g64)strlen(schlüssel));
    bis_tabelle_setzen(k->speicher, k->gesehen, ablage, ablage.daten);

    BIS_json_schreiber_t* body = k->body;
    if (k->anzahl++ > 0)
    {
        bis_json_schreiber_zeichen(body, ',');
    }
    bis_json_schreiber_cstr(body, "{\"title\":");
    bis_json_schreiber_str(body, bis_text((char*)titel));
    bis_json_schreiber_cstr(body, ",\"kind\":\"quickfix\",\"diagnostics\":[{\"range\":");
    lsp_spanne_als_bereich_schreiben(body, k->dok->quelle, meldung->spanne);
    bis_json_schreiber_cstr(body, ",\"code\":");
    bis_json_schreiber_ganz(body, (g64)meldung->fehler->kennung);
    bis_json_schreiber_cstr(body, ",\"source\":\"sss\",\"message\":");
    bis_json_schreiber_str(body, meldung->fehler->text);
    bis_json_schreiber_cstr(body, "}]");
    if (bevorzugt)
    {
        bis_json_schreiber_cstr(body, ",\"isPreferred\":true");
    }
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

// Nummer des Gliedes, das bei `byte` endet bzw. dort die schließende Klammer ist; -1, wenn keines
static g32
lsp_klammer_zu_glied(const SPF_lsp_dokument_t* dok, g32 ende)
{
    for (g32 i = 0; i < bis_feld_anzahl(dok->glieder); ++i)
    {
        SPF_glied_t* g = bis_feld_zgr_element(dok->glieder, i);
        if (g->art == SPF_GLIED_GKLAMMER_ZU && g->spanne.bis.versatz == ende)
        {
            return i;
        }
    }
    return -1;
}

// --- Die einzelnen Korrekturen ------------------------------------------------------------------

static void
lsp_fälle_ergänzen(LSP_korrekturen_t* k, const SPF_meldung_t* meldung)
{
    const SPF_korrektur_t* korrektur = meldung->korrektur;
    g32 zu = lsp_klammer_zu_glied(k->dok, meldung->spanne.bis.versatz);
    if (zu < 1 || bis_feld_anzahl(korrektur->fälle) < 1)
    {
        return;
    }
    SPF_glied_t* klammer = bis_feld_zgr_element(k->dok->glieder, zu);
    SPF_glied_t* davor = bis_feld_zgr_element(k->dok->glieder, zu - 1);
    BIS_text_t inhalt = k->dok->quelle->inhalt;

    // Steht die Klammer allein auf ihrer Zeile, bekommt jeder Zweig eine eigene
    g32 zu_von = klammer->spanne.von.versatz;
    g32 zeile_ab = zu_von;
    while (zeile_ab > 0 && (inhalt.daten[zeile_ab - 1] == ' ' || inhalt.daten[zeile_ab - 1] == '\t'))
    {
        zeile_ab -= 1;
    }
    w32 eigene_zeile = zeile_ab == 0 || inhalt.daten[zeile_ab - 1] == '\n';
    g32 einzug = zu_von - zeile_ab;

    BIS_json_schreiber_t text;
    bis_json_schreiber_init(&text, k->server->bs);
    for (g32 i = 0; i < bis_feld_anzahl(korrektur->fälle); ++i)
    {
        BIS_text_t* muster = bis_feld_zgr_element(korrektur->fälle, i);
        if (eigene_zeile)
        {
            bis_json_schreiber_roh(&text, inhalt.daten + zeile_ab, einzug);
            bis_json_schreiber_cstr(&text, "    ");
        }
        bis_json_schreiber_roh(&text, muster->daten, muster->größe);
        bis_json_schreiber_cstr(&text, " => { unerreichbar. }");
        bis_json_schreiber_cstr(&text, eigene_zeile ? "\n" : " ");
    }
    BIS_text_t zweige = bis_json_schreiber_text(&text);

    LSP_einfügung_t änderungen[2];
    g32 anzahl = 0;
    // Ohne Punkt läse der Parser »1 /Fall« als Division
    if (davor->art != SPF_GLIED_PUNKT && davor->art != SPF_GLIED_GKLAMMER_ZU &&
        davor->art != SPF_GLIED_GKLAMMER_AUF)
    {
        g32 ende = davor->spanne.bis.versatz;
        änderungen[anzahl++] = (LSP_einfügung_t){ .von = ende, .bis = ende, .text = bis_text(".") };
    }
    g32 stelle = eigene_zeile ? zeile_ab : zu_von;
    änderungen[anzahl++] = (LSP_einfügung_t){ .von = stelle, .bis = stelle, .text = zweige };

    lsp_korrektur_schreiben(k, meldung, "Fehlende Zweige ergänzen", true, änderungen, anzahl);
    bis_json_schreiber_zerstören(&text);
}

static void
lsp_rest_ergänzen(LSP_korrekturen_t* k, const SPF_meldung_t* meldung)
{
    g32 zu = lsp_klammer_zu_glied(k->dok, meldung->spanne.bis.versatz);
    if (zu < 1)
    {
        return;
    }
    SPF_glied_t* davor = bis_feld_zgr_element(k->dok->glieder, zu - 1);
    SPF_glied_t* klammer = bis_feld_zgr_element(k->dok->glieder, zu);
    g32 ende = davor->spanne.bis.versatz;

    const char* text = "; ..";
    if (davor->art == SPF_GLIED_STRICHPUNKT)
    {
        text = " ..";
    }
    else if (davor->art == SPF_GLIED_GKLAMMER_AUF)
    {
        text = klammer->spanne.von.versatz == ende ? " .. " : " ..";
    }
    LSP_einfügung_t ä = { .von = ende, .bis = ende, .text = bis_text((char*)text) };
    lsp_korrektur_schreiben(k, meldung, "Übrige Felder mit .. übergehen", true, &ä, 1);
}

static void
lsp_namen_vorschlagen(LSP_korrekturen_t* k, const SPF_meldung_t* meldung)
{
    const SPF_korrektur_t* korrektur = meldung->korrektur;
    BIS_text_t name = korrektur->name;

    // Das Glied mit dem unbekannten Namen ab dem Anfang der Meldung
    g32 von = -1;
    for (g32 i = 0; i < bis_feld_anzahl(k->dok->glieder) && von < 0; ++i)
    {
        SPF_glied_t* g = bis_feld_zgr_element(k->dok->glieder, i);
        if (g->art == SPF_GLIED_BEZEICHNER && g->spanne.von.versatz >= meldung->spanne.von.versatz &&
            g->spanne.bis.versatz <= meldung->spanne.bis.versatz && bis_text_ist_gleich(g->text, name))
        {
            von = g->spanne.bis.versatz - (g32)name.größe;
        }
    }
    if (von < 0)
    {
        return;
    }

    LSP_vorschlag_t beste[LSP_VORSCHLÄGE_NAMEN];
    g32 anzahl = 0;
    lsp_ähnliche_namen(k->dok, korrektur, beste, &anzahl);
    for (g32 i = 0; i < anzahl; ++i)
    {
        char titel[512];
        snprintf(titel, sizeof(titel), "»%.*s« durch »%.*s« ersetzen",
            (int)name.größe, name.daten, (int)beste[i].name.größe, beste[i].name.daten);
        LSP_einfügung_t ä = { .von = von, .bis = von + (g32)name.größe, .text = beste[i].name };
        lsp_korrektur_schreiben(k, meldung, titel, false, &ä, 1);
    }
}

// --- Passendes `#lade` oder `#import` -----------------------------------------------------------

// Deklariert die Datei `name` auf oberster Ebene? Klammern von `#wenn` und `sonst` zählen nicht.
static w32
lsp_deklariert_oben(BIS_Feld(SPF_glied_t*) glieder, BIS_text_t name)
{
    n64 offen = 0; // je Bit eine Klammer: gesetzt, wenn sie einen eigenen Bereich öffnet
    g32 tiefe = 0;
    g32 bereiche = 0;
    w32 bedingt = false;
    for (g32 i = 0; i < bis_feld_anzahl(glieder); ++i)
    {
        SPF_glied_t* g = bis_feld_zgr_element(glieder, i);
        if (g->art == SPF_GLIED_BEZEICHNER)
        {
            bedingt = bedingt || bis_text_ist_gleich(g->text, bis_text(SCHLÜSSELWORT_SONST));
            if (i > 0 && bis_text_ist_gleich(g->text, bis_text(SCHLÜSSELWORT_WENN)))
            {
                SPF_glied_t* davor = bis_feld_zgr_element(glieder, i - 1);
                bedingt = bedingt || davor->art == SPF_GLIED_RAUTE;
            }
        }
        if (g->art == SPF_GLIED_GKLAMMER_AUF)
        {
            w32 eigener = !(bedingt && bereiche == 0);
            if (tiefe < 63)
            {
                offen = eigener ? offen | (1ULL << tiefe) : offen & ~(1ULL << tiefe);
            }
            tiefe += 1;
            bereiche += eigener;
            bedingt = false;
        }
        else if (g->art == SPF_GLIED_GKLAMMER_ZU && tiefe > 0)
        {
            tiefe -= 1;
            bereiche -= tiefe >= 63 || (offen & (1ULL << tiefe)) != 0;
        }
        else if (bereiche == 0 && g->art == SPF_GLIED_BEZEICHNER && bis_text_ist_gleich(g->text, name) &&
                 i + 1 < bis_feld_anzahl(glieder))
        {
            // Generische Deklarationen: `Name[T] || …`
            g32 j = i + 1;
            g32 eckig = 0;
            while (j < bis_feld_anzahl(glieder) - 1)
            {
                SPF_glied_t* n = bis_feld_zgr_element(glieder, j);
                if (n->art == SPF_GLIED_EKLAMMER_AUF)
                {
                    eckig += 1;
                }
                else if (eckig == 0)
                {
                    break;
                }
                else if (n->art == SPF_GLIED_EKLAMMER_ZU)
                {
                    eckig -= 1;
                }
                j += 1;
            }
            SPF_glied_t* danach = bis_feld_zgr_element(glieder, j);
            SPF_glied_t* davor = i > 0 ? bis_feld_zgr_element(glieder, i - 1) : NULL;
            w32 anfang = davor == NULL || davor->art == SPF_GLIED_PUNKT || davor->art == SPF_GLIED_TEXT ||
                davor->art == SPF_GLIED_GKLAMMER_ZU || davor->art == SPF_GLIED_GKLAMMER_AUF;
            if (anfang && (danach->art == SPF_GLIED_BALKEN || danach->art == SPF_GLIED_LODER))
            {
                return true;
            }
        }
    }
    return false;
}

// Pfad von der Datei `von` zur Datei `nach`, mit »/« (beide vollständig)
static BIS_text_t
lsp_relativer_pfad(BIS_speicher_t* speicher, const LSP_datei_t* von, const LSP_datei_t* nach)
{
    char voll[4096];
    if (!bis_bs_vollständiger_pfad(nach->pfad.daten, voll, (g64)sizeof(voll)))
    {
        return bis_text("");
    }
    for (char* z = voll; *z != '\0'; ++z)
    {
        if (*z == '\\') *z = '/';
    }

    // Gemeinsame Ordner, verglichen an den Schlüsseln
    g64 gemeinsam = 0;
    for (g64 i = 0; i < von->schlüssel.größe && i < nach->schlüssel.größe &&
         von->schlüssel.daten[i] == nach->schlüssel.daten[i]; ++i)
    {
        if (von->schlüssel.daten[i] == '/')
        {
            gemeinsam = i + 1;
        }
    }
    if (gemeinsam == 0 || gemeinsam > (g64)strlen(voll))
    {
        return bis_text("");
    }

    char erg[4096];
    int n = 0;
    erg[0] = '\0';
    for (g64 i = gemeinsam; i < von->schlüssel.größe && n < (int)sizeof(erg) - 4; ++i)
    {
        if (von->schlüssel.daten[i] == '/')
        {
            n += snprintf(erg + n, sizeof(erg) - (size_t)n, "../");
        }
    }
    n += snprintf(erg + n, sizeof(erg) - (size_t)n, "%s", voll + gemeinsam);
    return n < (int)sizeof(erg) ? lsp_text_ablegen(speicher, erg, n) : bis_text("");
}

// Setzt die Zeile mit `#lade` oder `#import` hinter die letzte vorhandene, sonst hinter den Kopfkommentar
static LSP_einfügung_t
lsp_lade_stelle(LSP_korrekturen_t* k, const char* einbindung)
{
    BIS_text_t inhalt = k->dok->quelle->inhalt;
    g32 hinter = -1;
    g32 tiefe = 0; // in einem `#wenn { … }` gälte die Zeile nur dort
    for (g32 i = 0; i + 2 < bis_feld_anzahl(k->dok->glieder); ++i)
    {
        SPF_glied_t* raute = bis_feld_zgr_element(k->dok->glieder, i);
        tiefe += (raute->art == SPF_GLIED_GKLAMMER_AUF) - (raute->art == SPF_GLIED_GKLAMMER_ZU);
        if (tiefe > 0)
        {
            continue;
        }
        SPF_glied_t* wort = bis_feld_zgr_element(k->dok->glieder, i + 1);
        SPF_glied_t* ziel = bis_feld_zgr_element(k->dok->glieder, i + 2);
        if (raute->art == SPF_GLIED_RAUTE && wort->art == SPF_GLIED_BEZEICHNER && ziel->art == SPF_GLIED_TEXT &&
            (bis_text_ist_gleich(wort->text, bis_text(SCHLÜSSELWORT_LADE)) ||
             bis_text_ist_gleich(wort->text, bis_text(SCHLÜSSELWORT_IMPORT)) ||
             bis_text_ist_gleich(wort->text, bis_text(SCHLÜSSELWORT_ERWEITERUNG)))) // bleibt vor allem anderen
        {
            hinter = ziel->spanne.bis.versatz;
        }
    }

    g32 stelle = 0;
    const char* abstand = "\n";
    if (hinter >= 0)
    {
        stelle = hinter;
        while (stelle < (g32)inhalt.größe && inhalt.daten[stelle] != '\n')
        {
            stelle += 1;
        }
        stelle += stelle < (g32)inhalt.größe;
    }
    else
    {
        // Kommentar- und Leerzeilen am Anfang überspringen
        while (stelle < (g32)inhalt.größe &&
               (inhalt.daten[stelle] == '\n' || inhalt.daten[stelle] == '\r' ||
                (inhalt.daten[stelle] == '#' && stelle + 1 < (g32)inhalt.größe && inhalt.daten[stelle + 1] == '#')))
        {
            // `##( … ##)`: hinter dessen Ende weiter
            if (stelle + 2 < (g32)inhalt.größe && inhalt.daten[stelle] == '#' && inhalt.daten[stelle + 2] == '(')
            {
                g32 tief = 0;
                do
                {
                    w32 rauten = stelle + 2 < (g32)inhalt.größe && inhalt.daten[stelle] == '#' && inhalt.daten[stelle + 1] == '#';
                    tief += rauten ? (inhalt.daten[stelle + 2] == '(') - (inhalt.daten[stelle + 2] == ')') : 0;
                    stelle += rauten ? 3 : 1;
                } while (tief > 0 && stelle < (g32)inhalt.größe);
            }
            while (stelle < (g32)inhalt.größe && inhalt.daten[stelle] != '\n')
            {
                stelle += 1;
            }
            stelle += stelle < (g32)inhalt.größe;
        }
        abstand = "\n\n";
    }

    char zeile[4200];
    int n = snprintf(zeile, sizeof(zeile), "%s%s", einbindung, abstand);
    return (LSP_einfügung_t){
        .von = stelle,
        .bis = stelle,
        .text = lsp_text_ablegen(k->speicher, zeile, n < (int)sizeof(zeile) ? n : 0),
    };
}

// Das Modul der Bibliothek, zu dem die Datei gehört: `#lade` verbindet dort nur Teile (»c_win64« gehört zu »c«,
// »wieland/kern« zu »wieland«)
static g32
lsp_bibliothek_modul(LSP_suche_t* suche, g32 teil, g32 anzahl)
{
    w32* geladen = suche->speicher->Anfordern(suche->speicher, (g64)anzahl * (g64)sizeof(w32));
    w32* gesehen = suche->speicher->Anfordern(suche->speicher, (g64)anzahl * (g64)sizeof(w32));
    memset(geladen, 0, (size_t)anzahl * sizeof(w32));
    for (g32 i = 0; i < anzahl; ++i)
    {
        LSP_datei_t* d = bis_sf_element(&suche->dateien, i);
        for (n64 k = 0; spf_syn_pfad_ist_mitgeliefert(d->pfad) && k < bis_sf_anzahl(&d->lädt); ++k)
        {
            geladen[bis_sf_wert(&d->lädt, k)] = true;
        }
    }
    for (g32 i = 0; geladen[teil] && i < anzahl; ++i)
    {
        LSP_datei_t* d = bis_sf_element(&suche->dateien, i);
        if (geladen[i] || !spf_syn_pfad_ist_mitgeliefert(d->pfad))
        {
            continue;
        }
        memset(gesehen, 0, (size_t)anzahl * sizeof(w32));
        lsp_erreichbar(suche, i, false, gesehen);
        if (gesehen[teil])
        {
            return i;
        }
    }
    return teil;
}

static void
lsp_lade_vorschlagen(LSP_korrekturen_t* k, const SPF_meldung_t* meldung)
{
    BIS_text_t name = lsp_text_ablegen(k->speicher, meldung->korrektur->name.daten, meldung->korrektur->name.größe);
    SPF_lsp_server_t* server = k->server;

    LSP_suche_t suche = { .server = server, .speicher = k->speicher };
    suche.schöpfer = spf_schöpfer(k->speicher, k->speicher, server->bs);
    suche.schöpfer.erweiterungen = server->erweiterungen;
    spf_schöpfer_datei_leser_setzen(&suche.schöpfer, lsp_overlay_datei_lesen, server);
    bis_sf_init(&suche.dateien);
    suche.nummern = bis_tabelle_erstellen(k->speicher);
    bis_tabelle_init(k->speicher, suche.nummern, 256);

    g32 eigene = lsp_suche_datei(&suche, k->dok->quelle->name);
    for (n64 i = 0; i < bis_sf_anzahl(&server->ordner); ++i)
    {
        lsp_suche_ordner(&suche, bis_sf_wert(&server->ordner, i), 0);
    }
    // Die mitgelieferte Bibliothek, neben dem Programm bzw. in ../d
    char programm[4096];
    if (bis_bs_programm_verzeichnis(programm, (g64)sizeof(programm)))
    {
        const char* orte[] = { "/std", "/../d/std" };
        for (g32 i = 0; i < 2; ++i)
        {
            char ort[8192];
            char voll[4096];
            snprintf(ort, sizeof(ort), "%s%s", programm, orte[i]);
            if (bis_bs_vollständiger_pfad(ort, voll, (g64)sizeof(voll)))
            {
                lsp_suche_ordner(&suche, lsp_text_ablegen(k->speicher, voll, (g64)strlen(voll)), 0);
            }
        }
    }
    for (g32 i = 0; i < (g32)bis_sf_anzahl(&suche.dateien); ++i)
    {
        lsp_suche_einbindungen(&suche, i, name);
    }

    g32 anzahl = (g32)bis_sf_anzahl(&suche.dateien);
    w32* schon = k->speicher->Anfordern(k->speicher, (g64)anzahl * (g64)sizeof(w32));
    memset(schon, 0, (size_t)anzahl * sizeof(w32));
    lsp_erreichbar(&suche, eigene, false, schon);

    g32 vorgeschlagen = 0;
    // Erst die Bibliothek, dann der Arbeitsordner
    for (g32 durchgang = 0; durchgang < 2; ++durchgang)
    {
        for (g32 f = 0; f < anzahl && vorgeschlagen < LSP_VORSCHLÄGE_LADE; ++f)
        {
            LSP_datei_t* datei = bis_sf_element(&suche.dateien, f);
            w32 bibliothek = spf_syn_pfad_ist_mitgeliefert(datei->pfad);
            if (!datei->enthält_name || schon[f] || bibliothek != (durchgang == 0) ||
                !lsp_deklariert_oben(lsp_datei_glieder(&suche, datei), name))
            {
                continue;
            }

            g32 ziel = bibliothek ? lsp_bibliothek_modul(&suche, f, anzahl) : f;

            LSP_datei_t* z = bis_sf_element(&suche.dateien, ziel);
            if (schon[ziel] || lsp_deklariert_oben(lsp_datei_glieder(&suche, z), bis_text(SSS_HAUPTMETHODE)))
            {
                continue; // ein Programm lädt man nicht
            }

            BIS_text_t pfad = {0};
            if (bibliothek)
            {
                pfad = spf_syn_modulname(z->pfad);
            }
            else
            {
                pfad = lsp_relativer_pfad(k->speicher, bis_sf_element(&suche.dateien, eigene), z);
            }
            if (pfad.größe <= 0)
            {
                continue;
            }

            char titel[1200];
            char zeile[1100];
            snprintf(zeile, sizeof(zeile), bibliothek ? "#import \"%.*s\"." : "#lade \"%.*s\"",
                (int)pfad.größe, pfad.daten);
            snprintf(titel, sizeof(titel), "%s ergänzen", zeile);
            LSP_einfügung_t ä = lsp_lade_stelle(k, zeile);
            lsp_korrektur_schreiben(k, meldung, titel, false, &ä, 1);
            vorgeschlagen += 1;
        }
    }
}

// Unter welchem Namen die Datei std/bit einbindet; leer ohne Namen, `daten == NULL`, wenn gar nicht
static BIS_text_t
lsp_bit_modulname(const SPF_lsp_dokument_t* dok)
{
    for (g32 i = 0; i + 2 < bis_feld_anzahl(dok->glieder); ++i)
    {
        const SPF_glied_t* raute = bis_feld_zgr_element(dok->glieder, i);
        const SPF_glied_t* wort = bis_feld_zgr_element(dok->glieder, i + 1);
        const SPF_glied_t* ziel = bis_feld_zgr_element(dok->glieder, i + 2);
        if (raute->art != SPF_GLIED_RAUTE || ziel->art != SPF_GLIED_TEXT ||
            !bis_text_ist_gleich(wort->text, bis_text(SCHLÜSSELWORT_IMPORT)) ||
            !bis_text_ist_gleich(ziel->text, bis_text(SPF_MODUL_BIT)))
        {
            continue;
        }
        // `Name || #import …`
        const SPF_glied_t* name = i >= 3 ? bis_feld_zgr_element(dok->glieder, i - 3) : NULL;
        const SPF_glied_t* balken = i >= 3 ? bis_feld_zgr_element(dok->glieder, i - 1) : NULL;
        return balken != NULL && balken->art == SPF_GLIED_BALKEN && name->art == SPF_GLIED_BEZEICHNER
            ? name->text : bis_text("");
    }
    return (BIS_text_t){0};
}

// `a <| b` wird `Bit/SchiebeLinks(a; b)`; Klammern genau um eine Seite oder um alles fallen dabei weg
static void
lsp_schieben_ersetzen(LSP_korrekturen_t* k, const SPF_meldung_t* meldung)
{
    const SPF_korrektur_t* korrektur = meldung->korrektur;
    BIS_text_t inhalt = k->dok->quelle->inhalt;
    struct { g32 von, bis, innen_von, innen_bis; } seiten[2] =
    {
        { korrektur->links.von.versatz, korrektur->links.bis.versatz, 0, 0 },
        { korrektur->rechts.von.versatz, korrektur->rechts.bis.versatz, 0, 0 },
    };
    for (g32 i = 0; i < 2; ++i)
    {
        g32 von = seiten[i].von;
        g32 bis = seiten[i].bis;
        if (von < 0 || bis > (g32)inhalt.größe || von >= bis)
        {
            return;
        }
        w32 geklammert = i == 0 ? korrektur->links_geklammert : korrektur->rechts_geklammert;
        seiten[i].innen_von = von + geklammert;
        seiten[i].innen_bis = bis - geklammert;
    }

    BIS_text_t modul = lsp_bit_modulname(k->dok);
    w32 fehlt = modul.daten == NULL;
    if (fehlt)
    {
        modul = bis_text(LSP_BIT_NAME);
    }
    char anfang[512];
    snprintf(anfang, sizeof(anfang), "%.*s%s%.*s(", (int)modul.größe, modul.daten, modul.größe > 0 ? "/" : "",
        (int)korrektur->name.größe, korrektur->name.daten);
    LSP_einfügung_t änderungen[4];
    g32 anzahl = 0;
    if (korrektur->außen.bis.versatz > korrektur->außen.von.versatz)
    {
        seiten[0].von = korrektur->außen.von.versatz;
        seiten[1].bis = korrektur->außen.bis.versatz;
    }
    änderungen[anzahl++] = (LSP_einfügung_t){ seiten[0].von, seiten[0].innen_von, bis_text(anfang) };
    änderungen[anzahl++] = (LSP_einfügung_t){ seiten[0].innen_bis, seiten[1].innen_von, bis_text("; ") };
    änderungen[anzahl++] = (LSP_einfügung_t){ seiten[1].innen_bis, seiten[1].bis, bis_text(")") };
    if (fehlt)
    {
        änderungen[anzahl++] = lsp_lade_stelle(k, LSP_BIT_NAME " || #import \"" SPF_MODUL_BIT "\".");
    }
    char titel[600];
    snprintf(titel, sizeof(titel), "Durch »%s…)« ersetzen", anfang);
    lsp_korrektur_schreiben(k, meldung, titel, true, änderungen, anzahl);
}

static void lsp_umbauten_anbieten(
    LSP_korrekturen_t* k, const BIS_json_wert_t* context, g32 von, g32 bis);

static void
lsp_code_action_behandeln(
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
    const BIS_json_wert_t* bereich = bis_json_objekt_feld(params, "range");
    const BIS_json_wert_t* anfang = bis_json_objekt_feld(bereich, "start");
    const BIS_json_wert_t* ende = bis_json_objekt_feld(bereich, "end");
    BIS_text_t uri = bis_json_text_wert(bis_json_objekt_feld(td, "uri"));
    SPF_lsp_dokument_t* dok = spf_lsp_dokument_suchen_uri(server, uri);

    if (dok != NULL && dok->hat_analyse && dok->diagnostik != NULL && anfang != NULL && ende != NULL)
    {
        g32 von = spf_lsp_position_zu_byte(dok->quelle,
            (g32)bis_json_ganz_wert(bis_json_objekt_feld(anfang, "line"), 0),
            (g32)bis_json_ganz_wert(bis_json_objekt_feld(anfang, "character"), 0));
        g32 bis = spf_lsp_position_zu_byte(dok->quelle,
            (g32)bis_json_ganz_wert(bis_json_objekt_feld(ende, "line"), 0),
            (g32)bis_json_ganz_wert(bis_json_objekt_feld(ende, "character"), 0));

        BIS_speicher_t speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
        LSP_korrekturen_t k = {
            .server = server,
            .speicher = &speicher,
            .dok = dok,
            .uri = uri,
            .body = &body,
            .gesehen = bis_tabelle_erstellen(&speicher),
        };
        bis_tabelle_init(&speicher, k.gesehen, 32);

        // Alle Vorschläge schreiben SSS. In der Datei eines Frontends hieße das etwas anderes
        w32 ist_sss = spf_erweiterung_endung(&speicher, dok->quelle->name).größe == 0;
        for (g32 i = 0; ist_sss && i < bis_feld_anzahl(dok->diagnostik->meldungen); ++i)
        {
            SPF_meldung_t* m = bis_feld_zgr_element(dok->diagnostik->meldungen, i);
            if (m == NULL || m->fehler == NULL || m->korrektur == NULL ||
                m->spanne.bis.versatz < von || m->spanne.von.versatz > bis ||
                (spf_stelle_datei(&m->spanne.von).daten != NULL &&
                 !lsp_pfade_gleich(spf_stelle_datei(&m->spanne.von), dok->quelle->name)))
            {
                continue;
            }
            switch (m->korrektur->art)
            {
                case SPF_KORREKTUR_FÄLLE: lsp_fälle_ergänzen(&k, m); break;
                case SPF_KORREKTUR_REST:  lsp_rest_ergänzen(&k, m); break;
                case SPF_KORREKTUR_SCHIEBEN: lsp_schieben_ersetzen(&k, m); break;
                case SPF_KORREKTUR_NAME:
                    lsp_namen_vorschlagen(&k, m);
                    if (!m->korrektur->nur_zone)
                    {
                        lsp_lade_vorschlagen(&k, m);
                    }
                    break;
                default: break;
            }
        }
        if (ist_sss)
        {
            lsp_umbauten_anbieten(&k, bis_json_objekt_feld(params, "context"), von, bis);
        }
        bis_speicher_arena_zerstören(&speicher);
    }

    bis_json_schreiber_cstr(&body, "]}");
    lsp_frame_anhängen(ausgabe, &body);
    bis_json_schreiber_zerstören(&body);
}
