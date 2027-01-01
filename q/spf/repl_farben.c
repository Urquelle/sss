// Farben für das, was in der REPL getippt wird (Teil von spf/repl.c).
//
// Schlüsselwörter, Texte, Zahlen und Kommentare kennt der Lexer, der bei jeder Taste läuft. Wofür ein Name steht,
// weiß nur die Semantik; sie ist zu langsam dafür und läuft in einem eigenen Faden (spf/repl_terminal.c). Bis ihr
// Ergebnis da ist, gilt das vorige, soweit sich der Text an der Stelle nicht geändert hat.

typedef struct repl_name_t
{
    g32 von, bis; // Bytes in der Eingabe
    const char* stil;
} repl_name_t;

typedef BIS_SegmentFeld(repl_name_t) repl_namen_t;

// Aufsteigend, ohne Überlappung
typedef BIS_SegmentFeld(DST_eingabe_farbe_t) repl_farben_t;

// Nur die 16 Grundfarben: Die passt jedes Terminal seinem Hintergrund an
#define REPL_STIL_SCHLÜSSELWORT "35"
#define REPL_STIL_TEXT          "32"
#define REPL_STIL_ZAHL          "33"
#define REPL_STIL_KOMMENTAR     "90"
#define REPL_STIL_TYP           "36"
#define REPL_STIL_ROUTINE       "94"
#define REPL_STIL_KONSTANTE     "33"
#define REPL_STIL_MODUL         "96"
#define REPL_STIL_PARAMETER     "3"
#define REPL_STIL_KLAMMER       "1;4"

static const char*
repl_stil_name(const SPF_name_stelle_t* s)
{
    switch (s->art)
    {
        case SPF_NAME_KONSTANTE:
        case SPF_NAME_VARIANTENFALL: return REPL_STIL_KONSTANTE;
        case SPF_NAME_ROUTINE:
        case SPF_NAME_METHODE:       return REPL_STIL_ROUTINE;
        case SPF_NAME_TYP:
        case SPF_NAME_TYPPARAMETER:  return REPL_STIL_TYP;
        case SPF_NAME_MODUL:
        case SPF_NAME_BIBLIOTHEK:    return REPL_STIL_MODUL;
        case SPF_NAME_PARAMETER:     return REPL_STIL_PARAMETER;
        case SPF_NAME_MARKE:         return REPL_STIL_SCHLÜSSELWORT;
        default:                     return NULL; // Variablen und Felder bleiben, wie sie sind
    }
}

static const char*
repl_stil_erweiterung(n32 farbe)
{
    switch (farbe)
    {
        case SSS_FARBE_SCHLÜSSELWORT: return REPL_STIL_SCHLÜSSELWORT;
        case SSS_FARBE_TEXT:          return REPL_STIL_TEXT;
        case SSS_FARBE_ZAHL:          return REPL_STIL_ZAHL;
        case SSS_FARBE_KOMMENTAR:     return REPL_STIL_KOMMENTAR;
        case SSS_FARBE_TYP:           return REPL_STIL_TYP;
        case SSS_FARBE_ROUTINE:       return REPL_STIL_ROUTINE;
        default:                      return NULL;
    }
}

static const char*
repl_stil_wort(BIS_text_t wort, w32 direktive)
{
#define X(NAME, WORT, KATEGORIE, DIREKTIVE) \
    if ((direktive ? (DIREKTIVE) != 0 : (KATEGORIE) != SPF_WORT_NUR_DIREKTIVE) && bis_text_ist_gleich(wort, bis_text(WORT))) \
        return (KATEGORIE) == SPF_WORT_DATENTYP ? REPL_STIL_TYP : REPL_STIL_SCHLÜSSELWORT;
    SPF_SCHLÜSSELWÖRTER(X)
#undef X
#define X(NAME, ART, MERKMALE, GRÖSSE) \
    if (!direktive && bis_text_ist_gleich(wort, bis_text(#NAME))) return REPL_STIL_TYP;
    SPF_SYSTEM_DATENTYPEN(X)
#undef X
    return NULL;
}

// Eine Erweiterung lädt erst, wer die Eingabe abschickt, nicht schon, wer sie tippt
static w32
repl_schaltet_erweiterung_ein(BIS_text_t text)
{
    return text.größe > 0 && strstr(text.daten, SCHLÜSSELWORT_ERWEITERUNG) != NULL;
}

static void
repl_farbe_anfügen(BIS_speicher_t* speicher, repl_farben_t* farben, g64 von, g64 bis, const char* stil)
{
    if (stil != NULL && von < bis)
    {
        DST_eingabe_farbe_t farbe = { .von = (g32)von, .bis = (g32)bis, .stil = stil };
        bis_sf_hinzufügen(speicher, farben, farbe);
    }
}

static g32
repl_klammer_richtung(g32 art)
{
    switch (art)
    {
        case SPF_GLIED_RKLAMMER_AUF:
        case SPF_GLIED_EKLAMMER_AUF:
        case SPF_GLIED_GKLAMMER_AUF: return 1;
        case SPF_GLIED_RKLAMMER_ZU:
        case SPF_GLIED_EKLAMMER_ZU:
        case SPF_GLIED_GKLAMMER_ZU:  return -1;
        default:                     return 0;
    }
}

// Die Klammer unter oder vor dem Cursor und ihr Gegenstück; -1, wenn eine von beiden fehlt
static void
repl_klammern_am_cursor(BIS_Feld(SPF_glied_t*) glieder, g64 cursor, g32* eine, g32* andere)
{
    *eine = -1;
    *andere = -1;
    g32 anzahl = bis_feld_anzahl(glieder) - 1;
    for (g32 i = 0; i < anzahl; ++i)
    {
        const SPF_glied_t* g = bis_feld_zgr_element(glieder, i);
        if (repl_klammer_richtung(g->art) != 0 && (g->spanne.von.versatz == cursor || g->spanne.bis.versatz == cursor))
        {
            *eine = i; // die unter dem Cursor kommt später und gilt
        }
    }
    if (*eine < 0)
    {
        return;
    }
    g32 richtung = repl_klammer_richtung(((SPF_glied_t*)bis_feld_zgr_element(glieder, *eine))->art);
    g32 tiefe = 0;
    for (g32 i = *eine; i >= 0 && i < anzahl; i += richtung)
    {
        tiefe += repl_klammer_richtung(((SPF_glied_t*)bis_feld_zgr_element(glieder, i))->art);
        if (tiefe == 0)
        {
            *andere = i;
            return;
        }
    }
    *eine = -1;
}

static void
repl_farben_bestimmen(
    SPF_repl_t* repl,
    BIS_speicher_t* speicher,
    BIS_text_t text,
    g64 cursor, // unter 0: keine Klammern hervorheben
    repl_namen_t* namen,
    repl_farben_t* erg)
{
    bis_sf_init(erg);
    if (text.größe > 0 && text.daten[0] == ':')
    {
        repl_farbe_anfügen(speicher, erg, 0, text.größe, repl_ist_befehl(repl_trimmen(text)) ? REPL_STIL_SCHLÜSSELWORT : NULL);
        return;
    }

    SPF_lexer_t* lexer = NULL;
    BIS_Feld(SPF_glied_t*) glieder = repl_glieder(repl, speicher, text, !repl_schaltet_erweiterung_ein(text), &lexer);
    g32 klammer_a = -1;
    g32 klammer_b = -1;
    repl_klammern_am_cursor(glieder, cursor, &klammer_a, &klammer_b);

    g64 davor = 0; // Ende des vorigen Glieds
    n64 name = 0;
    g32 anzahl = bis_feld_anzahl(glieder);
    for (g32 i = 0; i < anzahl; ++i)
    {
        const SPF_glied_t* g = bis_feld_zgr_element(glieder, i);
        w32 ende = i == anzahl - 1;
        g64 von = ende ? text.größe : g->spanne.von.versatz;
        g64 bis = ende ? text.größe : g->spanne.bis.versatz;

        // Zwischen den Gliedern stehen nur Leerraum und Kommentare
        while (davor < von && isspace((unsigned char)text.daten[davor]))
        {
            davor += 1;
        }
        g64 kommentar_bis = von;
        while (kommentar_bis > davor && isspace((unsigned char)text.daten[kommentar_bis - 1]))
        {
            kommentar_bis -= 1;
        }
        repl_farbe_anfügen(speicher, erg, davor, kommentar_bis, REPL_STIL_KOMMENTAR);
        if (ende)
        {
            break;
        }
        davor = bis;

        const SPF_glied_t* voriges = i > 0 ? bis_feld_zgr_element(glieder, i - 1) : NULL;
        const char* stil = i == klammer_a || i == klammer_b ? REPL_STIL_KLAMMER : NULL;
        switch (g->art)
        {
            case SPF_GLIED_GANZZAHL:
            case SPF_GLIED_DEZIMALZAHL: stil = REPL_STIL_ZAHL; break;
            case SPF_GLIED_TEXT:        stil = REPL_STIL_TEXT; break;
            case SPF_GLIED_EIGEN:       stil = repl_stil_erweiterung(g->eigen->farbe); break;
            case SPF_GLIED_RAUTE:
            {
                const SPF_glied_t* n = bis_feld_zgr_element(glieder, i + 1);
                w32 direktive = n->art == SPF_GLIED_BEZEICHNER && repl_stil_wort(n->text, true) != NULL;
                stil = direktive || n->art == SPF_GLIED_AUSRUFEZEICHEN ? REPL_STIL_SCHLÜSSELWORT : NULL;
                break;
            }
            case SPF_GLIED_AUSRUFEZEICHEN:
                stil = voriges != NULL && voriges->art == SPF_GLIED_RAUTE ? REPL_STIL_SCHLÜSSELWORT : NULL;
                break;
            case SPF_GLIED_BEZEICHNER:
            {
                w32 direktive = voriges != NULL && voriges->art == SPF_GLIED_RAUTE;
                // Hinter '/' darf jedes Wort ein Feld sein, mit '@' auch ein Name
                w32 mitglied = (voriges != NULL && voriges->art == SPF_GLIED_PISA) || text.daten[von] == '@';
                stil = mitglied ? NULL : repl_stil_wort(g->text, direktive);
                while (name < bis_sf_anzahl(namen) && bis_sf_wert(namen, name).bis < bis)
                {
                    name += 1;
                }
                if (name < bis_sf_anzahl(namen) && bis_sf_wert(namen, name).bis == bis &&
                    bis_sf_wert(namen, name).von == bis - g->text.größe && (stil == NULL || !direktive))
                {
                    stil = bis_sf_wert(namen, name).stil;
                }
                break;
            }
            default: break;
        }
        repl_farbe_anfügen(speicher, erg, von, bis, stil);
    }
}

// Überträgt die Namen von einem Text auf einen geänderten: was vor und hinter der Änderung steht, bleibt
static void
repl_namen_verschieben(BIS_speicher_t* speicher, repl_namen_t* alt, BIS_text_t alter, BIS_text_t neuer, repl_namen_t* erg)
{
    bis_sf_init(erg);
    g64 kürzer = alter.größe < neuer.größe ? alter.größe : neuer.größe;
    g64 vorn = 0;
    while (vorn < kürzer && alter.daten[vorn] == neuer.daten[vorn])
    {
        vorn += 1;
    }
    g64 hinten = 0;
    while (hinten < kürzer - vorn && alter.daten[alter.größe - 1 - hinten] == neuer.daten[neuer.größe - 1 - hinten])
    {
        hinten += 1;
    }
    g32 versatz = (g32)(neuer.größe - alter.größe);
    for (n64 i = 0; i < bis_sf_anzahl(alt); ++i)
    {
        repl_name_t n = bis_sf_wert(alt, i);
        if (n.bis > vorn)
        {
            if (n.von < alter.größe - hinten)
            {
                continue;
            }
            n.von += versatz;
            n.bis += versatz;
        }
        bis_sf_hinzufügen(speicher, erg, n);
    }
}

// Steht am Ende eines Blocks nach fertigen Anweisungen noch ein Ausdruck? Dann, wo er beginnt, sonst 0.
// So lässt sich beides zusammen einfügen, und der Ausdruck wird ausgegeben wie eine einzelne Eingabe
static g64
repl_letzter_ausdruck(SPF_repl_t* repl, BIS_speicher_t* speicher, BIS_text_t text)
{
    BIS_speicher_marke_t marke = bis_speicher_marke(speicher);
    SPF_lexer_t* lexer = NULL;
    BIS_Feld(SPF_glied_t*) glieder = repl_glieder(repl, speicher, text, true, &lexer);
    g64 erg = 0;
    g32 tiefe = 0;
    for (g32 i = 0; i + 2 < bis_feld_anzahl(glieder); ++i)
    {
        const SPF_glied_t* g = bis_feld_zgr_element(glieder, i);
        const SPF_glied_t* n = bis_feld_zgr_element(glieder, i + 1);
        tiefe += repl_klammer_richtung(g->art);
        if (tiefe == 0 && (g->art == SPF_GLIED_PUNKT || g->art == SPF_GLIED_GKLAMMER_ZU) &&
            memchr(text.daten + g->spanne.bis.versatz, '\n', (size_t)(n->spanne.von.versatz - g->spanne.bis.versatz)) != NULL)
        {
            erg = n->spanne.von.versatz;
        }
    }
    bis_speicher_bis_marke_zurücksetzen(speicher, marke);
    if (erg == 0)
    {
        return 0;
    }
    repl_befund_t rest = repl_untersuchen(repl, speicher, bis_text(text.daten + erg));
    return repl_ist_ausdruck(rest) && !rest.offen ? erg : 0;
}

// Schließt, was beim Tippen noch offen ist, damit die Semantik mehr erkennt
static BIS_text_t
repl_offenes_schließen(SPF_repl_t* repl, BIS_text_t text)
{
    BIS_speicher_t* sp = repl->fspeicher;
    repl_befund_t befund = repl_untersuchen(repl, sp, text);
    SPF_lexer_t* lexer = NULL;
    BIS_Feld(SPF_glied_t*) glieder = repl_glieder(repl, sp, text, true, &lexer);
    g32 anzahl = bis_feld_anzahl(glieder);
    char* offen = (char*)sp->Anfordern(sp, anzahl + 1);
    g32 tiefe = 0;
    for (g32 i = 0; i < anzahl; ++i)
    {
        g32 art = ((SPF_glied_t*)bis_feld_zgr_element(glieder, i))->art;
        g32 richtung = repl_klammer_richtung(art);
        if (richtung > 0)
        {
            offen[tiefe++] = art == SPF_GLIED_GKLAMMER_AUF ? '}' : art == SPF_GLIED_RKLAMMER_AUF ? ')' : ']';
        }
        else if (richtung < 0 && tiefe > 0)
        {
            tiefe -= 1;
        }
    }
    if (tiefe == 0 && !befund.rumpf_fehlt)
    {
        return text;
    }
    // Eine neue Zeile, damit kein Kommentar die Klammern verschluckt
    DST_puffer_t erg = {0};
    dst_puffer_anhängen(sp, &erg, text.daten, text.größe);
    dst_puffer_anhängen(sp, &erg, "\n", 1);
    while (tiefe > 0)
    {
        dst_puffer_anhängen(sp, &erg, &offen[--tiefe], 1);
    }
    if (befund.rumpf_fehlt)
    {
        dst_puffer_anhängen(sp, &erg, "{}", 2);
    }
    return bis_text(erg.daten);
}

// Lässt die Semantik über die Eingabe laufen, ohne etwas auszuführen oder zu merken. Darf in einem eigenen Faden
// laufen, solange niemand sonst die Sitzung ändert oder `repl->fspeicher` benutzt. `erg` liegt in `speicher`
static void
repl_namen_bestimmen(SPF_repl_t* repl, BIS_text_t eingabe, BIS_speicher_t* speicher, repl_namen_t* erg)
{
    bis_sf_init(erg);
    if (eingabe.größe == 0 || eingabe.daten[0] == ':' || repl_schaltet_erweiterung_ein(eingabe))
    {
        return;
    }
    BIS_speicher_marke_t marke = bis_speicher_marke(repl->fspeicher);
    repl_sitzung_beginnen(repl);

    // Derselbe Quelltext, wie ihn das Ausführen baut
    BIS_text_t text = repl_offenes_schließen(repl, eingabe);
    repl_befund_t befund = repl_untersuchen(repl, repl->fspeicher, text);
    repl_stück_t stücke[2] = {0};
    char* quelltext = NULL;
    g64 ab = repl_letzter_ausdruck(repl, repl->fspeicher, text);
    if (ab > 0 || repl_ist_ausdruck(befund))
    {
        DST_puffer_t oben = {0};
        dst_puffer_anhängen(repl->fspeicher, &oben, text.daten, ab);
        quelltext = repl_quelltext_ausdruck(repl, bis_text(oben.daten), bis_text(text.daten + ab), &stücke[1]);
        stücke[0] = (repl_stück_t){ .größe = ab, .quelle_von = (g64)bis_sf_anzahl(&repl->verlauf) };
        stücke[1].eingabe_von = ab;
    }
    else if (strncmp(text.daten, "#ausgabe", 8) == 0)
    {
        quelltext = repl_quelltext_bauen(repl->fspeicher, repl, bis_text(""), text);
        stücke[0] = (repl_stück_t){ .größe = text.größe, .quelle_von = (g64)strlen(quelltext) - 3 - text.größe };
    }
    else
    {
        BIS_text_t ganz = repl_mit_schlusspunkt(repl->fspeicher, text, befund);
        quelltext = repl_quelltext_bauen(repl->fspeicher, repl, ganz, bis_text(""));
        stücke[0] = (repl_stück_t){ .größe = text.größe, .quelle_von = (g64)bis_sf_anzahl(&repl->verlauf) };
    }

    SPF_schöpfer_t eigener = repl_schöpfer(repl, repl->fspeicher);
    repl_programm_t programm = repl_programm_beginnen(repl, &eigener, bis_text(quelltext));
    SEM_t* sem = repl_semantik_neu(&programm);
    SPF_verzeichnis_t* verzeichnis = spf_verzeichnis(programm.speicher);
    sem->verzeichnis = verzeichnis;
    sem_starten(programm.schöpfer, sem, true);
    sem->verzeichnis = NULL;

    // Wo ein Name aus einem Modul deklariert ist, spielt hier keine Rolle; so liest niemand dessen Datei
    BIS_text_t quelle = bis_text("<repl>");
    const SPF_quelle_t* ort = spf_quelle(programm.speicher, quelle, (BIS_text_t){0});
    for (n64 i = 0; i < bis_sf_anzahl(&verzeichnis->meldungen); ++i)
    {
        SPF_name_meldung_t* m = bis_sf_element(&verzeichnis->meldungen, i);
        if (!bis_text_ist_gleich(spf_stelle_datei(&m->anker.von), quelle))
        {
            m->anker = (SPF_spanne_t){ .von = { .quelle = ort, .versatz = (g32)strlen(quelltext) } };
        }
        if (!bis_text_ist_gleich(spf_stelle_datei(&m->dekl_anker.von), quelle))
        {
            m->dekl_anker = (SPF_spanne_t){0};
        }
        m->gruppe_anker = (SPF_spanne_t){0};
    }
    spf_verzeichnis_abschließen(verzeichnis, programm.schöpfer, quelle, bis_text(quelltext));

    for (n64 i = 0; i < bis_sf_anzahl(&verzeichnis->stellen); ++i)
    {
        const SPF_name_stelle_t* s = bis_sf_element(&verzeichnis->stellen, i);
        // Schlüsselwörter färbt der Lexer, außer sie sind hier ein deklarierter Name
        w32 vorgegeben = repl_stil_wort(s->name, false) != NULL && (s->dekl_datei.daten == NULL ||
            bis_text_ist_gleich(s->name, bis_text(SCHLÜSSELWORT_EGO)) ||
            bis_text_ist_gleich(s->name, bis_text(SCHLÜSSELWORT_EGO_TYP)));
        for (g32 k = 0; k < 2 && !vorgegeben; ++k)
        {
            g64 von = s->von - stücke[k].quelle_von;
            g64 bis = s->bis - stücke[k].quelle_von;
            if (von >= 0 && bis <= stücke[k].größe && stücke[k].eingabe_von + bis <= eingabe.größe)
            {
                repl_name_t name = {
                    .von = (g32)(stücke[k].eingabe_von + von),
                    .bis = (g32)(stücke[k].eingabe_von + bis),
                    .stil = repl_stil_name(s),
                };
                bis_sf_hinzufügen(speicher, erg, name);
            }
        }
    }
    bis_speicher_bis_marke_zurücksetzen(repl->fspeicher, marke);
}
