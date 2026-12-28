// Dienste einer Erweiterung für den Editor (k/extensions.md 6). Wird von erweiterung.c eingebunden.
//
// Der Lexer hat sich gemerkt, welche Bereiche der Datei wem gehören. Nur dort, wo keiner davon SSS ist, geht die Frage an die
// Erweiterung, und dann nur an sie: Namen von SSS bedeuten in ihrem Text nichts.

static BIS_text_t
erw_antwort_text(SSS_lauf_t* lauf, SSS_text_t text)
{
    BIS_text_t t = erw_eingabe(text);
    return erw_text_kopieren(lauf->speicher, t.daten, t.größe > 0 ? t.größe : 0);
}

static void
erw_zeige(SSS_lauf_t* lauf, SSS_text_t markdown)
{
    if (lauf->phase == ERW_PHASE_EDITOR && lauf->dienst == SSS_DIENST_HOVER)
    {
        lauf->antwort->hover = erw_antwort_text(lauf, markdown);
    }
}

static void
erw_sprungziel(SSS_lauf_t* lauf, SSS_text_t datei, int64_t anfang, int64_t ende)
{
    if (lauf->phase != ERW_PHASE_EDITOR || lauf->dienst != SSS_DIENST_SPRUNGZIEL)
    {
        return;
    }
    BIS_text_t ziel = erw_antwort_text(lauf, datei);
    lauf->antwort->hat_ziel = true;
    lauf->antwort->ziel_datei = ziel.größe > 0 ? ziel : lauf->quelle;
    lauf->antwort->ziel_anfang = anfang;
    lauf->antwort->ziel_ende = ende;
}

static void
erw_vorschlag(SSS_lauf_t* lauf, SSS_text_t text, SSS_text_t einzelheit, uint32_t farbe)
{
    if (lauf->phase != ERW_PHASE_EDITOR || lauf->dienst != SSS_DIENST_VERVOLLSTÄNDIGUNG)
    {
        return;
    }
    SPF_vorschlag_t neu = {
        .text = erw_antwort_text(lauf, text), .einzelheit = erw_antwort_text(lauf, einzelheit), .farbe = farbe };
    if (neu.text.größe > 0)
    {
        bis_sf_hinzufügen(lauf->speicher, &lauf->antwort->vorschläge, neu);
    }
}

static w32
erw_byte_im_wort(BIS_text_t t, g64 i)
{
    unsigned char z = i >= 0 && i < t.größe ? (unsigned char)t.daten[i] : 0;
    return (z >= 'a' && z <= 'z') || (z >= 'A' && z <= 'Z') || (z >= '0' && z <= '9') || z == '_' || z >= 0x80;
}

// Wem gehört `stelle`? NULL: dem Ersteller
static SPF_datei_erweiterung_t*
erw_besitzer(const SPF_lexer_t* lexer, g32 stelle, w32 am_schreiben)
{
    SPF_datei_erweiterung_t* erg = NULL;
    g32 tiefe = -1;
    for (n64 i = 0; i < bis_sf_anzahl(&lexer->aktive); ++i)
    {
        SPF_datei_erweiterung_t* da = bis_sf_wert(&lexer->aktive, i);
        for (n64 k = 0; k < bis_sf_anzahl(&da->bereiche); ++k)
        {
            const SPF_eigener_bereich_t* b = bis_sf_element(&da->bereiche, k);
            w32 darin = !am_schreiben ? stelle >= b->von && stelle < b->bis
                : b->offen ? stelle >= b->von && stelle <= b->bis : stelle > b->von && stelle < b->bis;
            if (darin && b->tiefe > tiefe)
            {
                tiefe = b->tiefe;
                erg = b->sss ? NULL : da;
            }
        }
    }
    return erg;
}

w32
spf_erweiterung_editor_fragen(SPF_schöpfer_t* schöpfer, SEM_t* semantik, const SPF_lexer_t* lexer, BIS_feld_t glieder,
    n32 dienst, g32 stelle, BIS_speicher_t* speicher, SPF_editor_antwort_t* antwort)
{
    *antwort = (SPF_editor_antwort_t){ .hover = bis_text(""), .ziel_datei = bis_text("") };
    bis_sf_init(&antwort->vorschläge);
    if (semantik == NULL || semantik->asb == NULL || bis_sf_anzahl(&lexer->aktive) == 0)
    {
        return false;
    }
    BIS_text_t text = lexer->inhalt;
    w32 schreibt = dienst == SSS_DIENST_VERVOLLSTÄNDIGUNG;
    g32 wort = stelle; // wo das Glied für `Vorschau` 0 beginnt oder schon läuft
    if (schreibt)
    {
        while (erw_byte_im_wort(text, (g64)wort - 1))
        {
            wort -= 1;
        }
    }
    else if (!erw_byte_im_wort(text, stelle) && erw_byte_im_wort(text, (g64)stelle - 1))
    {
        // Der Cursor steht hinter dem Wort, nach dem gefragt ist
        do
        {
            wort -= 1;
        } while (wort > 0 && !erw_zeichengrenze(text, wort));
        stelle = wort;
    }

    g32 anzahl = bis_feld_anzahl(glieder);
    g32 ab = 0;
    while (ab < anzahl && ((const SPF_glied_t*)bis_feld_zgr_element(glieder, ab))->spanne.bis.versatz <= wort)
    {
        ab += 1;
    }
    SPF_datei_erweiterung_t* von = erw_besitzer(lexer, stelle, schreibt);
    const SPF_glied_t* g = ab < anzahl ? bis_feld_zgr_element(glieder, ab) : NULL;
    if (!schreibt && g != NULL && g->art == SPF_GLIED_EIGEN && g->spanne.von.versatz <= stelle)
    {
        von = g->eigen->von; // auch die Ränder eines Rohblocks
    }
    if (von == NULL)
    {
        return false;
    }
    if (von->erweiterung->Editor == NULL)
    {
        return true;
    }
    SSS_lauf_t lauf = {
        .phase = ERW_PHASE_EDITOR, .speicher = speicher, .schöpfer = schöpfer, .semantik = semantik,
        .erweiterung = von->erweiterung, .von = von, .quelle = lexer->quelle, .inhalt = text, .glieder = &glieder,
        .glied_ab = ab, .dienst = dienst, .antwort = antwort,
    };
    erw_betreten(schöpfer->erweiterungen);
    von->erweiterung->Editor(&erw_ersteller, &lauf, dienst, stelle, &lauf.datei);
    erw_verlassen(schöpfer->erweiterungen);
    return true;
}
