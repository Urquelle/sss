// Eigene Syntax einer Erweiterung (k/extensions.md 2.1 bis 2.3). Wird von erweiterung.c eingebunden.
//
// Lexer: An einem Auslöser liefert die Erweiterung Glieder; eigene heißen SPF_GLIED_EIGEN. Parser: Steht so ein Glied an,
// liest die Erweiterung und liefert gewöhnliche Knoten oder einen eigenen. Semantik: Den eigenen ersetzt sie durch SSS aus
// einer Vorlage, bevor er geprüft wird; Senker und Backends sehen nie einen.

#define ERW_LEXER_MAX_TIEFE 32

static const SSS_ersteller_t erw_ersteller;

static BIS_text_t
erw_eingabe(SSS_text_t text)
{
    return (BIS_text_t){ .daten = text.daten != NULL ? (char*)text.daten : "", .größe = text.daten != NULL ? text.größe : 0 };
}

static void
erw_melden_text(SSS_lauf_t* lauf, SPF_spanne_t spanne, const char* format)
{
    BIS_speicher_t* sp = lauf->schöpfer->pspeicher;
    spf_diagnostik_melden_fehler(sp, lauf->diagnostik, spanne,
        spf_fehler(sp, spf_diagnostik_formatieren(sp, format, lauf->erweiterung->name.daten),
            SPF_FEHLER_KENNUNG_ERWEITERUNG_MELDUNG));
}

// --- Sperre --------------------------------------------------------------------------------------

// Alle Erweiterungen teilen sich eine Sperre: Liest eine über `Lesen` gewöhnliches SSS, kann darin eine zweite an der Reihe
// sein, und mit je einer eigenen Sperre könnten zwei Fäden aufeinander warten
static void
erw_betreten(SPF_erweiterungen_t* e)
{
    static _Thread_local char faden; // nur ihre Adresse zählt
    if (__atomic_load_n(&e->besitzer, __ATOMIC_ACQUIRE) != &faden)
    {
        bis_bs_sperre_sperren(&e->lauf_sperre);
        __atomic_store_n(&e->besitzer, &faden, __ATOMIC_RELEASE);
    }
    e->lauf_tiefe += 1;
}

static void
erw_verlassen(SPF_erweiterungen_t* e)
{
    e->lauf_tiefe -= 1;
    if (e->lauf_tiefe == 0)
    {
        __atomic_store_n(&e->besitzer, NULL, __ATOMIC_RELEASE);
        bis_bs_sperre_entsperren(&e->lauf_sperre);
    }
}

// --- Anmelden ------------------------------------------------------------------------------------

static void
erw_auslöser_anmelden(SSS_lauf_t* lauf, ERW_auslöser_art_e art, uint32_t nummer, SSS_text_t text, uint32_t klasse)
{
    BIS_text_t t = erw_eingabe(text);
    if (lauf->phase != ERW_PHASE_ANMELDEN)
    {
        return;
    }
    w32 gut = nummer != 0 && nummer != SSS_GLIED_BLOCKENDE;
    if (art == ERW_AUSLÖSER_KLASSE)
    {
        gut = gut && (klasse == SSS_KLASSE_ZIFFERN || klasse == SSS_KLASSE_WÖRTER);
    }
    else
    {
        gut = gut && t.größe > 0 && t.größe <= SPF_ERWEITERUNG_NAME_MAX && (unsigned char)t.daten[0] > ' ';
    }
    if (!gut)
    {
        lauf->fehlerhaft = true;
        return;
    }
    SPF_auslöser_t neu = {
        .art = art, .nummer = nummer, .klasse = klasse, .text = erw_text_kopieren(lauf->speicher, t.daten, t.größe) };
    bis_sf_hinzufügen(lauf->speicher, &lauf->erweiterung->auslöser, neu);
}

static void
erw_auslöser(SSS_lauf_t* lauf, uint32_t nummer, SSS_text_t text)
{
    erw_auslöser_anmelden(lauf, ERW_AUSLÖSER_TEXT, nummer, text, 0);
}

static void
erw_klasse(SSS_lauf_t* lauf, uint32_t nummer, uint32_t klasse)
{
    erw_auslöser_anmelden(lauf, ERW_AUSLÖSER_KLASSE, nummer, (SSS_text_t){0}, klasse);
}

static void
erw_rohblock(SSS_lauf_t* lauf, uint32_t nummer, SSS_text_t wort)
{
    erw_auslöser_anmelden(lauf, ERW_AUSLÖSER_ROHBLOCK, nummer, wort, 0);
}

static void
erw_operator(SSS_lauf_t* lauf, uint32_t nummer, uint32_t stärke)
{
    if (lauf->phase != ERW_PHASE_ANMELDEN)
    {
        return;
    }
    if (nummer == 0 || stärke < 1 || stärke > 89)
    {
        lauf->fehlerhaft = true;
        return;
    }
    SPF_eigener_operator_t neu = { .nummer = nummer, .stärke = stärke };
    bis_sf_hinzufügen(lauf->speicher, &lauf->erweiterung->operatoren, neu);
}

static void
erw_frontend(SSS_lauf_t* lauf, uint32_t nummer)
{
    if (lauf->phase != ERW_PHASE_ANMELDEN)
    {
        return;
    }
    lauf->frontend_falsch = lauf->frontend_falsch || nummer == 0 || nummer == SSS_GLIED_BLOCKENDE ||
        (lauf->erweiterung->frontend != 0 && lauf->erweiterung->frontend != nummer);
    lauf->erweiterung->frontend = nummer;
}

// Unter `e->sperre`
static ERW_anmeldung_e
erw_anmelden_lassen(SPF_erweiterungen_t* e, SPF_erweiterung_t* erweiterung)
{
    if (erweiterung->Anmelden == NULL)
    {
        return ERW_ANMELDUNG_GUT;
    }
    SSS_lauf_t lauf = { .phase = ERW_PHASE_ANMELDEN, .speicher = &e->speicher, .erweiterung = erweiterung };
    erweiterung->Anmelden(&erw_ersteller, &lauf);
    w32 kann_lesen = erweiterung->Lexen != NULL || erweiterung->Lesen != NULL;
    return lauf.frontend_falsch || (erweiterung->frontend != 0 && !kann_lesen) ? ERW_ANMELDUNG_FRONTEND
        : lauf.durchlauf_falsch || (erweiterung->durchlauf != 0 && erweiterung->Durchlaufen == NULL) ? ERW_ANMELDUNG_DURCHLAUF
        : lauf.backend_falsch || (erweiterung->liefert != 0 && erweiterung->Übersetzen == NULL) ? ERW_ANMELDUNG_BACKEND
        : lauf.eingriff_falsch || (bis_sf_anzahl(&erweiterung->eingriffe) > 0 && erweiterung->Eingreifen == NULL)
            ? ERW_ANMELDUNG_EINGRIFF
        : lauf.fehlerhaft || (bis_sf_anzahl(&erweiterung->auslöser) > 0 && !kann_lesen) ? ERW_ANMELDUNG_AUSLÖSER
        : ERW_ANMELDUNG_GUT;
}

// Belegen beide denselben Auslöser? Sein Text, sonst leer
static BIS_text_t
erw_doppelbelegung(const SPF_erweiterung_t* a, const SPF_erweiterung_t* b)
{
    for (n64 i = 0; i < bis_sf_anzahl(&a->auslöser); ++i)
    {
        const SPF_auslöser_t* x = bis_sf_element(&a->auslöser, i);
        for (n64 k = 0; k < bis_sf_anzahl(&b->auslöser); ++k)
        {
            const SPF_auslöser_t* y = bis_sf_element(&b->auslöser, k);
            if (x->art == ERW_AUSLÖSER_KLASSE && y->art == ERW_AUSLÖSER_KLASSE && x->klasse == y->klasse)
            {
                return bis_text(x->klasse == SSS_KLASSE_ZIFFERN ? "alle Zahlen" : "alle Wörter");
            }
            if (x->art != ERW_AUSLÖSER_KLASSE && y->art != ERW_AUSLÖSER_KLASSE && bis_text_ist_gleich(x->text, y->text))
            {
                return x->text;
            }
        }
    }
    return bis_text("");
}

// --- Speicher je Datei ---------------------------------------------------------------------------

static void*
erw_dateispeicher(SSS_lauf_t* lauf, int64_t größe)
{
    SPF_datei_erweiterung_t* von = lauf->von;
    if (von == NULL || größe <= 0 || größe > INT32_MAX)
    {
        return NULL;
    }
    if (von->merken == NULL || von->merken_größe < größe)
    {
        BIS_speicher_t* sp = lauf->schöpfer->pspeicher;
        char* neu = sp->Anfordern(sp, größe);
        memset(neu, 0, (size_t)größe);
        if (von->merken != NULL)
        {
            memcpy(neu, von->merken, (size_t)von->merken_größe);
        }
        von->merken = neu;
        von->merken_größe = größe;
    }
    return von->merken;
}

// --- Lexer ---------------------------------------------------------------------------------------

static w32
erw_zeichengrenze(BIS_text_t text, g64 versatz)
{
    return versatz >= text.größe || ((unsigned char)text.daten[versatz] & 0xC0) != 0x80;
}

// Gehört [anfang, ende) hinter das zuletzt gelieferte Glied?
static w32
erw_bereich_nehmen(SSS_lauf_t* lauf, int64_t anfang, int64_t ende)
{
    if (lauf->phase != ERW_PHASE_LEXEN || lauf->fehlerhaft)
    {
        return false;
    }
    BIS_text_t inhalt = lauf->lexer->inhalt;
    if (anfang < lauf->zuletzt || ende < anfang || ende > lauf->länge ||
        !erw_zeichengrenze(inhalt, lauf->ab + anfang) || !erw_zeichengrenze(inhalt, lauf->ab + ende))
    {
        lauf->fehlerhaft = true;
        return false;
    }
    lauf->zuletzt = ende;
    return true;
}

static SPF_spanne_t
erw_spanne(const SPF_lexer_t* lexer, g64 anfang, g64 ende)
{
    SPF_spanne_t erg = spf_spanne();
    erg.von = (SPF_stelle_t){ .quelldatei = lexer->quelle, .text = lexer->inhalt, .versatz = (g32)anfang };
    erg.bis.versatz = (g32)ende;
    spf_spanne_länge_berechnen(&erg);
    return erg;
}

static void
erw_bereich_merken(SSS_lauf_t* lauf, g64 von, g64 bis, w32 sss, w32 offen)
{
    if (!bis_text_ist_gleich(lauf->von->quelle, lauf->lexer->quelle))
    {
        return; // ein Bruchstück: Seine Versätze gelten nicht in der Datei, die im Editor steht
    }
    SPF_eigener_bereich_t neu = {
        .von = (g32)von, .bis = (g32)bis, .tiefe = 2 * (g32)lauf->lexer->tiefe + (sss ? 1 : 0), .sss = sss, .offen = offen };
    bis_sf_hinzufügen(lauf->schöpfer->pspeicher, &lauf->von->bereiche, neu);
}

static void
erw_eigenes_glied(SSS_lauf_t* lauf, g64 anfang, g64 ende, uint32_t nummer, uint32_t farbe)
{
    BIS_speicher_t* sp = lauf->schöpfer->pspeicher;
    SPF_lexer_t* lexer = lauf->lexer;
    SPF_eigenes_glied_t* eigen = sp->Anfordern(sp, sizeof(SPF_eigenes_glied_t));
    *eigen = (SPF_eigenes_glied_t){ .von = lauf->von, .nummer = nummer, .farbe = farbe };
    bis_sf_init(&eigen->namen);
    for (n64 i = 0; i < bis_sf_anzahl(&lauf->erweiterung->operatoren); ++i)
    {
        const SPF_eigener_operator_t* op = bis_sf_element(&lauf->erweiterung->operatoren, i);
        eigen->stärke = op->nummer == nummer ? op->stärke : eigen->stärke;
    }
    SPF_glied_t g = spf_glied(sp, SPF_GLIED_EIGEN, erw_spanne(lexer, anfang, ende));
    g.id = ++lexer->nächste_glied_id;
    g.eigen = eigen;
    bis_feld_zgr_hinzufügen(sp, lauf->glieder, &g);
}

static void
erw_glied(SSS_lauf_t* lauf, int64_t anfang, int64_t ende, uint32_t nummer, uint32_t farbe)
{
    if (nummer == 0 || nummer == SSS_GLIED_BLOCKENDE)
    {
        lauf->fehlerhaft = lauf->fehlerhaft || lauf->phase == ERW_PHASE_LEXEN;
        return;
    }
    if (erw_bereich_nehmen(lauf, anfang, ende))
    {
        erw_eigenes_glied(lauf, lauf->ab + anfang, lauf->ab + ende, nummer, farbe);
    }
}

static int64_t
erw_sss(SSS_lauf_t* lauf, int64_t anfang, int64_t ende)
{
    if (!erw_bereich_nehmen(lauf, anfang, ende))
    {
        return ende;
    }
    SPF_lexer_t* lexer = lauf->lexer;
    BIS_speicher_t* sp = lauf->schöpfer->pspeicher;
    if (lexer->tiefe >= ERW_LEXER_MAX_TIEFE)
    {
        erw_melden_text(lauf, erw_spanne(lexer, lauf->ab + anfang, lauf->ab + ende),
            "Die Blöcke der Erweiterung »%s« sind zu tief geschachtelt.");
        return ende;
    }
    // Derselbe Text, nur früher zu Ende
    SPF_lexer_t innen = *lexer;
    innen.inhalt.größe = lauf->ab + ende;
    innen.index = (n32)(lauf->ab + anfang);
    innen.tiefe += 1;
    g32 glied_ab = bis_feld_anzahl(*lauf->glieder);
    g32 meldung_ab = bis_feld_anzahl(innen.diagnostik.meldungen);
    g32 klammern = 0;
    for (;;)
    {
        spf_lexer_leerzeichen_einlesen(&innen);
        SPF_zeichen_t z = spf_lexer_nächstes_zeichen(&innen, 0);
        w32 zu = z.codepunkt == ')' || z.codepunkt == ']' || z.codepunkt == '}';
        if (z.codepunkt == '\0' || (zu && klammern == 0))
        {
            break;
        }
        klammern += z.codepunkt == '(' || z.codepunkt == '[' || z.codepunkt == '{' ? 1 : zu ? -1 : 0;
        if (!spf_erweiterung_auslösen(lauf->schöpfer, &innen, lauf->glieder))
        {
            spf_lexer_glied_einlesen(sp, &innen, lauf->glieder, z);
        }
    }
    for (g32 i = glied_ab; i < bis_feld_anzahl(*lauf->glieder); ++i)
    {
        ((SPF_glied_t*)bis_feld_zgr_element(*lauf->glieder, i))->spanne.von.text = lexer->inhalt;
    }
    for (g32 i = meldung_ab; i < bis_feld_anzahl(innen.diagnostik.meldungen); ++i)
    {
        ((SPF_meldung_t*)bis_feld_zgr_element(innen.diagnostik.meldungen, i))->spanne.von.text = lexer->inhalt;
    }
    lexer->diagnostik = innen.diagnostik;
    lexer->nächste_glied_id = innen.nächste_glied_id;
    lauf->zuletzt = (g64)innen.index - lauf->ab;
    erw_bereich_merken(lauf, lauf->ab + anfang, innen.index, true, true);
    return lauf->zuletzt;
}

static void
erw_melden_bereich(SSS_lauf_t* lauf, uint32_t schwere, int64_t anfang, int64_t ende, SSS_text_t text)
{
    w32 lexen = lauf->phase == ERW_PHASE_LEXEN;
    if (!lexen && lauf->phase != ERW_PHASE_LESEN)
    {
        return;
    }
    SPF_spanne_t s = lexen ? erw_spanne(lauf->lexer, lauf->ab, lauf->ab + lauf->länge) : lauf->anfang->spanne;
    g64 ab = s.von.versatz;
    g64 länge = s.bis.versatz - ab;
    // Ein Bereich außerhalb ist kein Grund, die Meldung zu verschlucken: Dann gilt sie dem nächsten Zeichen darin
    anfang = anfang < 0 ? 0 : anfang > länge ? länge : anfang;
    ende = ende < anfang ? anfang : ende > länge ? länge : ende;
    while (anfang > 0 && !erw_zeichengrenze(s.von.text, ab + anfang))
    {
        anfang -= 1;
    }
    while (ende < länge && !erw_zeichengrenze(s.von.text, ab + ende))
    {
        ende += 1;
    }
    s.von.versatz = (g32)(ab + anfang);
    s.bis.versatz = (g32)(ab + ende);
    spf_spanne_länge_berechnen(&s);
    erw_melden_an(lauf, schwere, s, text);
}

// Glieder aus einem Text, den der Quelltext nicht enthält; alle bekommen dieselbe Spanne
static void
erw_text_lexen(SSS_lauf_t* lauf, BIS_text_t text, SPF_spanne_t spanne, w32 vorlage, SPF_diagnostik_t* diagnostik,
    BIS_Feld(SPF_glied_t)* glieder)
{
    BIS_speicher_t* sp = lauf->schöpfer->pspeicher;
    SPF_lexer_t* lexer = spf_lexer(sp, spanne.von.quelldatei, erw_text_kopieren(sp, text.daten, text.größe));
    lexer->intern = lauf->schöpfer->intern;
    lexer->vorlage = vorlage;
    for (;;)
    {
        spf_lexer_leerzeichen_einlesen(lexer);
        g32 ab = bis_feld_anzahl(*glieder);
        w32 weiter = spf_lexer_glied_einlesen(sp, lexer, glieder, spf_lexer_nächstes_zeichen(lexer, 0));
        if (!weiter && !vorlage)
        {
            bis_feld_kürzen(glieder, ab); // das Dateiende gehört nicht dazu
        }
        for (g32 i = ab; i < bis_feld_anzahl(*glieder); ++i)
        {
            SPF_glied_t* g = bis_feld_zgr_element(*glieder, i);
            g->spanne = spanne;
            // Ein Name steht hier nicht im Quelltext: Verweise und Umbenennen dürfen ihn nicht suchen
            g->spanne.erzeugt = vorlage || g->art == SPF_GLIED_BEZEICHNER;
        }
        if (!weiter)
        {
            break;
        }
    }
    for (g32 i = 0; i < bis_feld_anzahl(lexer->diagnostik.meldungen); ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(lexer->diagnostik.meldungen, i);
        spf_diagnostik_melden_fehler(sp, diagnostik, spanne, m->fehler);
    }
}

static void
erw_stattdessen(SSS_lauf_t* lauf, int64_t anfang, int64_t ende, SSS_text_t text)
{
    if (erw_bereich_nehmen(lauf, anfang, ende))
    {
        erw_text_lexen(lauf, erw_eingabe(text), erw_spanne(lauf->lexer, lauf->ab + anfang, lauf->ab + ende), false,
            lauf->diagnostik, lauf->glieder);
    }
}

static w32
erw_ist_wortzeichen(SPF_lexer_t* lexer, g64 versatz)
{
    SPF_zeichen_t z = spf_lexer_nächstes_zeichen(lexer, (g16)versatz);
    return spf_zeichen_ist_letter(z) || spf_zeichen_ist_ziffer(z) || z.codepunkt == '_';
}

// Steht `text` hier als Ganzes, also `sql` nicht am Anfang von `sqlite`?
static w32
erw_steht_hier(SPF_lexer_t* lexer, BIS_text_t text)
{
    g64 rest = lexer->inhalt.größe - (g64)lexer->index;
    if (rest < text.größe || memcmp(lexer->inhalt.daten + lexer->index, text.daten, (size_t)text.größe) != 0)
    {
        return false;
    }
    g64 letztes = text.größe - 1;
    while (letztes > 0 && !erw_zeichengrenze(text, letztes))
    {
        letztes -= 1;
    }
    return !erw_ist_wortzeichen(lexer, letztes) || !erw_ist_wortzeichen(lexer, text.größe);
}

typedef struct ERW_block_t
{
    g64 klammer;           // `{` oder `{{`
    g64 anfang, ende;      // Inhalt
    g64 dahinter;
    w32 geschlossen;
} ERW_block_t;

// `{ … }` oder `{{ … }}` ab `versatz`; unwahr, wenn dort keine Klammer steht
static w32
erw_block_suchen(BIS_text_t t, g64 versatz, ERW_block_t* erg)
{
    g64 i = versatz;
    while (i < t.größe && (t.daten[i] == ' ' || t.daten[i] == '\t' || t.daten[i] == '\r' || t.daten[i] == '\n'))
    {
        i += 1;
    }
    if (i >= t.größe || t.daten[i] != '{')
    {
        return false;
    }
    w32 doppelt = i + 1 < t.größe && t.daten[i + 1] == '{';
    *erg = (ERW_block_t){ .klammer = i, .anfang = i + (doppelt ? 2 : 1), .ende = t.größe, .dahinter = t.größe };
    g64 tiefe = 1;
    for (i = erg->anfang; i < t.größe; ++i)
    {
        if (doppelt)
        {
            // In `{{ {x}}}` gehören die letzten beiden zum Block
            if (t.daten[i] == '}' && i + 1 < t.größe && t.daten[i + 1] == '}' &&
                (i + 2 >= t.größe || t.daten[i + 2] != '}'))
            {
                tiefe = 0;
            }
        }
        else if (t.daten[i] == '{')
        {
            tiefe += 1;
        }
        else if (t.daten[i] == '}')
        {
            tiefe -= 1;
        }
        if (tiefe == 0)
        {
            erg->ende = i;
            erg->dahinter = i + (doppelt ? 2 : 1);
            erg->geschlossen = true;
            break;
        }
    }
    return true;
}

// Ruft erweiterung_lexen für [ab, ab + länge). Liefert die gelesenen Bytes, 0 bei Ablehnung
static g64
erw_lexen_lassen(SSS_lauf_t* lauf, uint32_t nummer, g64 ab, g64 länge, w32 ganz)
{
    if (lauf->erweiterung->Lexen == NULL)
    {
        return 0;
    }
    lauf->ab = ab;
    lauf->länge = länge;
    lauf->zuletzt = 0;
    lauf->fehlerhaft = false;
    g32 glied_ab = bis_feld_anzahl(*lauf->glieder);
    n64 bereich_ab = bis_sf_anzahl(&lauf->von->bereiche);
    SSS_text_t text = { .daten = lauf->lexer->inhalt.daten + ab, .größe = länge };
    int64_t gelesen = lauf->erweiterung->Lexen(&erw_ersteller, lauf, nummer, &text);
    if (gelesen == 0 && !lauf->fehlerhaft)
    {
        bis_feld_kürzen(lauf->glieder, glied_ab);
        for (n64 i = bereich_ab; i < bis_sf_anzahl(&lauf->von->bereiche); ++i)
        {
            bis_sf_element(&lauf->von->bereiche, i)->bis = -1; // gilt nirgends
        }
        return 0;
    }
    if (ganz)
    {
        gelesen = länge > 0 ? länge : 1;
    }
    if (lauf->fehlerhaft || gelesen < lauf->zuletzt || gelesen > (ganz ? gelesen : länge) || gelesen < 0 ||
        (!ganz && !erw_zeichengrenze(lauf->lexer->inhalt, ab + gelesen)))
    {
        bis_feld_kürzen(lauf->glieder, glied_ab);
        erw_melden_text(lauf, lauf->hier, "Die Erweiterung »%s« liefert hier Glieder außerhalb ihres Bereichs.");
        return länge > 0 ? länge : 1; // der Rest wären nur Folgefehler
    }
    return gelesen;
}

BIS_text_t
spf_erweiterung_datei_lexen(
    SPF_schöpfer_t* schöpfer, SPF_lexer_t* lexer, BIS_text_t endung, BIS_feld_t* glieder, SPF_spanne_t* spanne)
{
    *spanne = erw_spanne(lexer, 0, 0);
    BIS_text_t meldung = erw_einschalten(schöpfer, lexer, endung, true);
    lexer->index = (n32)lexer->inhalt.größe;
    if (meldung.größe > 0 || lexer->inhalt.größe == 0)
    {
        return meldung;
    }
    SPF_datei_erweiterung_t* von = bis_sf_letztes(&schöpfer->datei_erweiterungen->liste);
    SSS_lauf_t lauf = {
        .phase = ERW_PHASE_LEXEN, .speicher = schöpfer->pspeicher, .schöpfer = schöpfer, .von = von,
        .erweiterung = von->erweiterung, .lexer = lexer, .glieder = glieder, .diagnostik = &lexer->diagnostik,
        .quelle = lexer->quelle, .inhalt = lexer->inhalt, .hier = *spanne,
    };
    n32 nummer = von->erweiterung->frontend;
    erw_bereich_merken(&lauf, 0, lexer->inhalt.größe, false, true);
    erw_betreten(schöpfer->erweiterungen);
    if (erw_lexen_lassen(&lauf, nummer, 0, lexer->inhalt.größe, true) == 0)
    {
        erw_eigenes_glied(&lauf, 0, lexer->inhalt.größe, nummer, SSS_FARBE_KEINE);
    }
    erw_verlassen(schöpfer->erweiterungen);
    return meldung;
}

static w32
erw_auslöser_bedienen(SPF_schöpfer_t* schöpfer, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder,
    SPF_datei_erweiterung_t* von, const SPF_auslöser_t* a)
{
    g64 hier = (g64)lexer->index;
    ERW_block_t block = {0};
    if (a->art == ERW_AUSLÖSER_ROHBLOCK && !erw_block_suchen(lexer->inhalt, hier + a->text.größe, &block))
    {
        return false;
    }
    SSS_lauf_t lauf = {
        .phase = ERW_PHASE_LEXEN, .speicher = schöpfer->pspeicher, .schöpfer = schöpfer, .von = von,
        .erweiterung = von->erweiterung, .lexer = lexer, .glieder = glieder, .diagnostik = &lexer->diagnostik,
        .quelle = lexer->quelle, .inhalt = lexer->inhalt,
        .hier = erw_spanne(lexer, hier, hier + (a->text.größe > 0 ? a->text.größe : 1)),
    };
    erw_betreten(schöpfer->erweiterungen);
    g64 bis = hier;
    if (a->art == ERW_AUSLÖSER_ROHBLOCK)
    {
        if (!block.geschlossen)
        {
            BIS_speicher_t* sp = schöpfer->pspeicher;
            spf_diagnostik_melden_fehler(sp, &lexer->diagnostik, lauf.hier,
                spf_fehler(sp, spf_diagnostik_formatieren(sp,
                    "Der Block »%s« ist nicht geschlossen. Steht im Inhalt eine einzelne Klammer, hilft %s {{ … }}.",
                    a->text.daten, a->text.daten), SPF_FEHLER_KENNUNG_GLIED_ERWARTET));
        }
        erw_eigenes_glied(&lauf, hier, hier + a->text.größe, a->nummer, SSS_FARBE_SCHLÜSSELWORT);
        erw_bereich_merken(&lauf, block.anfang, block.ende, false, true);
        if (erw_lexen_lassen(&lauf, a->nummer, block.anfang, block.ende - block.anfang, true) == 0)
        {
            erw_eigenes_glied(&lauf, block.anfang, block.ende, a->nummer, SSS_FARBE_KEINE);
        }
        erw_eigenes_glied(&lauf, block.ende, block.dahinter, SSS_GLIED_BLOCKENDE, SSS_FARBE_KEINE);
        bis = block.dahinter;
    }
    else
    {
        bis += erw_lexen_lassen(&lauf, a->nummer, hier, lexer->inhalt.größe - hier, false);
        erw_bereich_merken(&lauf, hier, bis, false, false);
    }
    erw_verlassen(schöpfer->erweiterungen);
    lexer->index = (n32)bis;
    return bis > hier;
}

w32
spf_erweiterung_auslösen(SPF_schöpfer_t* schöpfer, SPF_lexer_t* lexer, BIS_Feld(SPF_glied_t)* glieder)
{
    if (bis_sf_anzahl(&lexer->aktive) == 0)
    {
        return false;
    }
    // Der längste Text zuerst. Lehnt seine Erweiterung ab, ist der nächstkürzere an der Reihe
    for (g64 grenze = SPF_ERWEITERUNG_NAME_MAX + 1; grenze > 0;)
    {
        SPF_datei_erweiterung_t* von = NULL;
        const SPF_auslöser_t* bester = NULL;
        for (n64 i = 0; i < bis_sf_anzahl(&lexer->aktive); ++i)
        {
            SPF_datei_erweiterung_t* da = bis_sf_wert(&lexer->aktive, i);
            for (n64 k = 0; k < bis_sf_anzahl(&da->erweiterung->auslöser); ++k)
            {
                const SPF_auslöser_t* a = bis_sf_element(&da->erweiterung->auslöser, k);
                if (a->art != ERW_AUSLÖSER_KLASSE && a->text.größe < grenze &&
                    (bester == NULL || a->text.größe > bester->text.größe) && erw_steht_hier(lexer, a->text))
                {
                    bester = a;
                    von = da;
                }
            }
        }
        if (bester == NULL)
        {
            break;
        }
        if (erw_auslöser_bedienen(schöpfer, lexer, glieder, von, bester))
        {
            return true;
        }
        grenze = bester->text.größe;
    }

    SPF_zeichen_t z = spf_lexer_nächstes_zeichen(lexer, 0);
    uint32_t klasse = spf_zeichen_ist_ziffer(z) ? SSS_KLASSE_ZIFFERN
        : spf_zeichen_ist_letter(z) || z.codepunkt == '_' ? SSS_KLASSE_WÖRTER : 0;
    for (n64 i = 0; klasse != 0 && i < bis_sf_anzahl(&lexer->aktive); ++i)
    {
        SPF_datei_erweiterung_t* da = bis_sf_wert(&lexer->aktive, i);
        for (n64 k = 0; k < bis_sf_anzahl(&da->erweiterung->auslöser); ++k)
        {
            const SPF_auslöser_t* a = bis_sf_element(&da->erweiterung->auslöser, k);
            if (a->art == ERW_AUSLÖSER_KLASSE && a->klasse == klasse)
            {
                return erw_auslöser_bedienen(schöpfer, lexer, glieder, da, a);
            }
        }
    }
    return false;
}

void
spf_erweiterungen_übernehmen(SPF_schöpfer_t* schöpfer, SPF_lexer_t* lexer, BIS_text_t quelle, g32 versatz)
{
    SPF_datei_erweiterung_t* da = spf_erweiterung_der_datei(schöpfer, quelle, versatz, 0);
    for (g32 i = 1; da != NULL; ++i)
    {
        bis_sf_hinzufügen(schöpfer->pspeicher, &lexer->aktive, da);
        da = spf_erweiterung_der_datei(schöpfer, quelle, versatz, i);
    }
}

void
spf_erweiterungen_ausleihen(
    SPF_schöpfer_t* schöpfer, SPF_lexer_t* lexer, const SPF_schöpfer_t* woher, const SPF_stelle_t* stelle)
{
    BIS_speicher_t* sp = schöpfer->pspeicher;
    schöpfer->erweiterungen = woher->erweiterungen;
    const SPF_datei_erweiterung_t* da = spf_erweiterung_der_datei(woher, stelle->quelldatei, stelle->versatz, 0);
    for (g32 i = 1; da != NULL; ++i)
    {
        SPF_datei_erweiterung_t* kopie = sp->Anfordern(sp, sizeof(SPF_datei_erweiterung_t));
        *kopie = (SPF_datei_erweiterung_t){ .quelle = da->quelle, .erweiterung = da->erweiterung };
        bis_sf_init(&kopie->bereiche);
        if (da->merken != NULL)
        {
            kopie->merken = sp->Anfordern(sp, da->merken_größe);
            kopie->merken_größe = da->merken_größe;
            memcpy(kopie->merken, da->merken, (size_t)da->merken_größe);
        }
        bis_sf_hinzufügen(sp, &lexer->aktive, kopie);
        da = spf_erweiterung_der_datei(woher, stelle->quelldatei, stelle->versatz, i);
    }
}

// --- Vorlagen ------------------------------------------------------------------------------------

static SSS_knoten_t*
erw_knoten_neu(SSS_lauf_t* lauf, SYN_knoten_t* knoten)
{
    SSS_knoten_t* erg = lauf->speicher->Anfordern(lauf->speicher, sizeof(SSS_knoten_t));
    *erg = (SSS_knoten_t){ .knoten = knoten };
    return erg;
}

static SYN_eigener_t*
erw_eigener_von(SSS_lauf_t* lauf, const SSS_knoten_t* knoten)
{
    const SYN_knoten_t* k = knoten != NULL ? knoten->knoten : NULL;
    SYN_eigener_t* erg = k == NULL ? NULL
        : k->art == AST_KNOTEN_AUSDRUCK_ERWEITERUNG ? k->ausdruck->eigener
        : k->art == AST_KNOTEN_ANWEISUNG_ERWEITERUNG ? k->anweisung->eigener : NULL;
    return erg != NULL && erg->von == lauf->von ? erg : NULL;
}

static w32
erw_passt_an(const SYN_knoten_t* knoten, uint32_t ort)
{
    if (knoten == NULL)
    {
        return false;
    }
    switch (ort)
    {
        case SSS_ORT_AUSDRUCK:
        case SSS_ORT_OPERATOR:
            return knoten->kategorie == AST_KNOTEN_KATEGORIE_AUSDRUCK && Ausdruck_Gültig(knoten);
        case SSS_ORT_ANWEISUNG:
            return knoten->kategorie == AST_KNOTEN_KATEGORIE_ANWEISUNG && Anweisung_Gültig(knoten);
        case SSS_ORT_TYP:
            return knoten->kategorie == AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG && Spezifizierung_Gültig(knoten);
        default:                return false;
    }
}

static SYN_knoten_t*
erw_einlesen(SPF_syntax_t* syntax, uint32_t ort)
{
    BIS_speicher_t* sp = syntax->schöpfer->pspeicher;
    SYN_knoten_t* erg = ort == SSS_ORT_ANWEISUNG ? spf_syn_anweisung_einlesen(sp, syntax)
        : ort == SSS_ORT_TYP ? spf_syn_spezifizierung_einlesen(sp, syntax)
        : ort == SSS_ORT_AUSDRUCK ? spf_syn_ausdruck_einlesen(sp, syntax) : NULL;
    return erw_passt_an(erg, ort) ? erg : NULL;
}

// Knoten aus der Vorlage eines Eingriffs kommen zu diesem Zeitpunkt nicht noch einmal an dieselbe Erweiterung. Was für einen
// Platzhalter dasteht, behält seinen Stand; ein Name ist dafür neu entstanden (erw_vorlage)
static void
erw_stempeln(SSS_lauf_t* lauf, SYN_knoten_t* knoten, const SYN_eigener_t* kinder, BIS_Feld(g64) eingesetzt)
{
    for (g32 i = 0; i < bis_feld_anzahl(eingesetzt); ++i)
    {
        if (*(g64*)bis_feld_zgr_element(eingesetzt, i) == knoten->id)
        {
            return;
        }
    }
    const n8* stempel = lauf->stempel;
    for (g32 i = 0; knoten->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER && kinder != NULL && i < bis_feld_anzahl(kinder->kinder); ++i)
    {
        const SYN_knoten_t* kind = bis_feld_zgr_element(kinder->kinder, i);
        if (kind->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER && kind->spanne.von.versatz == knoten->spanne.von.versatz &&
            bis_text_ist_gleich(kind->ausdruck->bezeichner.wert, knoten->ausdruck->bezeichner.wert) &&
            bis_text_ist_gleich(kind->spanne.von.quelldatei, knoten->spanne.von.quelldatei))
        {
            stempel = kind->eingriffe;
            break;
        }
    }
    memcpy(knoten->eingriffe, stempel, sizeof(knoten->eingriffe));
    BIS_Feld(SYN_platz_t) plätze = syn_kinder_sammeln(lauf->speicher, knoten);
    for (g32 i = 0; i < bis_feld_anzahl(plätze); ++i)
    {
        erw_stempeln(lauf, ((SYN_platz_t*)bis_feld_zgr_element(plätze, i))->kind, kinder, eingesetzt);
    }
}

static SSS_knoten_t*
erw_vorlage(SSS_lauf_t* lauf, uint32_t ort, SSS_text_t text, SSS_knoten_t* eigener)
{
    w32 eingriff = lauf->phase == ERW_PHASE_EINGREIFEN;
    if (lauf->phase != ERW_PHASE_LESEN && lauf->phase != ERW_PHASE_ERSETZEN && !eingriff)
    {
        return NULL;
    }
    SPF_schöpfer_t* schöpfer = lauf->schöpfer;
    BIS_speicher_t* sp = schöpfer->pspeicher;
    SYN_eigener_t* kinder = erw_eigener_von(lauf, eigener);
    if (kinder == NULL && eingriff && eigener != NULL)
    {
        kinder = sp->Anfordern(sp, sizeof(SYN_eigener_t));
        *kinder = (SYN_eigener_t){ .von = lauf->von, .kinder = bis_feld_zgr(sp, sizeof(SYN_knoten_t)) };
        for (int64_t i = 0; i < erw_kinderzahl(lauf, eigener); ++i)
        {
            bis_feld_zgr_hinzufügen(sp, &kinder->kinder, eigener->kinder[i].knoten);
        }
    }
    SPF_spanne_t spanne = lauf->hier;
    SPF_diagnostik_t* diag = spf_diagnostik(sp);
    BIS_Feld(SPF_glied_t) glieder = bis_feld_zgr(sp, sizeof(SPF_glied_t));
    erw_text_lexen(lauf, erw_eingabe(text), spanne, true, diag, &glieder);

    for (g32 i = 0; i < bis_feld_anzahl(glieder); ++i)
    {
        // Ein Name geht auch dort, wo kein Ausdruck stehen darf, etwa in `$1 || schablone { … }`. Er behält seine
        // Stelle, damit der Editor ihn findet
        SPF_glied_t* g = bis_feld_zgr_element(glieder, i);
        const SYN_knoten_t* kind = g->art == SPF_GLIED_EINSATZ && kinder != NULL && g->einsatz >= 1 &&
            g->einsatz <= bis_feld_anzahl(kinder->kinder) ? bis_feld_zgr_element(kinder->kinder, g->einsatz - 1) : NULL;
        if (kind != NULL && kind->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER && kind->herkunft_zone == NULL)
        {
            const SPF_spanne_t* s = &kind->spanne;
            g->art = SPF_GLIED_BEZEICHNER;
            g->text = kind->ausdruck->bezeichner.wert;
            g->spanne = *s;
            g->ist_eskapiert = s->länge > 0 && s->von.text.daten != NULL && s->von.text.daten[s->von.versatz] == '@';
        }
    }

    SPF_syntax_t* syntax = spf_syntax(schöpfer, lauf->quelle, glieder);
    syntax->einsätze = kinder;
    syntax->einsätze_benutzt = kinder != NULL && bis_feld_anzahl(kinder->kinder) > 0
        ? sp->Anfordern(sp, (g64)bis_feld_anzahl(kinder->kinder) * (g64)sizeof(w32)) : NULL;
    if (syntax->einsätze_benutzt != NULL)
    {
        // Ein Eingriff setzt nur Kopien ein: Geprüfte Knoten müssen ihr Ergebnis vergessen
        for (g32 i = 0; i < bis_feld_anzahl(kinder->kinder); ++i)
        {
            syntax->einsätze_benutzt[i] = eingriff;
        }
    }
    BIS_Feld(g64) eingesetzt = bis_feld_zgr(sp, sizeof(g64));
    syntax->eingesetzt = eingriff ? &eingesetzt : NULL;
    if (lauf->phase == ERW_PHASE_LESEN)
    {
        syntax->auflösung = lauf->syntax->auflösung;
        syntax->geladene = lauf->syntax->geladene;
        syntax->nachlesen = lauf->syntax->nachlesen;
        syntax->export_sperre = lauf->syntax->export_sperre;
        syntax->bedingt_tiefe = lauf->syntax->bedingt_tiefe;
        for (g32 i = 0; i < bis_feld_anzahl(glieder); ++i)
        {
            const SPF_glied_t* g = bis_feld_zgr_element(glieder, i);
            if (g->art == SPF_GLIED_BEZEICHNER)
            {
                bis_sf_hinzufügen(sp, &lauf->anfang->eigen->namen, g->text);
            }
        }
    }
    else
    {
        // Über `#wenn` und Konstanten ist hier schon entschieden
        syntax->auflösung = spf_auflösung(sp);
        syntax->export_sperre = 1;
    }

    SYN_knoten_t* erg = NULL;
    if (!spf_diagnostik_hat_fehler(*diag))
    {
        erg = erw_einlesen(syntax, ort);
        spf_syn_passt(syntax, SPF_GLIED_PUNKT);
        spf_diagnostik_übernehmen(sp, diag, &syntax->diagnostik);
    }
    BIS_text_t grund = bis_text("");
    for (g32 i = 0; i < bis_feld_anzahl(diag->meldungen) && grund.größe == 0; ++i)
    {
        grund = ((SPF_meldung_t*)bis_feld_zgr_element(diag->meldungen, i))->fehler->text;
    }
    if (grund.größe == 0 && erg == NULL)
    {
        grund = bis_text("Sie hat hier die falsche Form.");
    }
    else if (grund.größe == 0 && !spf_syn_dateiende(syntax))
    {
        grund = bis_text("Hinter ihrem Ende steht noch etwas.");
    }
    else if (grund.größe == 0 && lauf->phase != ERW_PHASE_LESEN && !spf_auflösung_ist_leer(syntax->auflösung))
    {
        grund = bis_text("#wenn und Konstanten gehen nur, solange die Erweiterung liest (erweiterung_lesen).");
    }
    if (grund.größe > 0)
    {
        BIS_text_t vorlage = erw_eingabe(text);
        lauf->fehlerhaft = lauf->fehlerhaft || eingriff;
        spf_diagnostik_melden_fehler(sp, lauf->diagnostik, spanne,
            spf_fehler(sp, spf_diagnostik_formatieren(sp,
                "Die Vorlage »%.*s« der Erweiterung »%s« ist kein gültiges SSS: %.*s",
                (int)(vorlage.größe < 200 ? vorlage.größe : 200), vorlage.daten, lauf->erweiterung->name.daten,
                (int)grund.größe, grund.daten), SPF_FEHLER_KENNUNG_ERWEITERUNG_MELDUNG));
        return NULL;
    }
    if (eingriff)
    {
        erw_stempeln(lauf, erg, kinder, eingesetzt);
    }
    return erw_knoten_neu(lauf, erg);
}

SYN_knoten_t*
spf_erweiterung_einsatz(SPF_syntax_t* syntax, g32 kategorie)
{
    const SPF_glied_t* g = spf_syn_glied(syntax, 0);
    BIS_speicher_t* sp = syntax->schöpfer->pspeicher;
    SYN_eigener_t* eigener = syntax->einsätze;
    g32 index = g->einsatz - 1;
    SYN_knoten_t* kind = eigener != NULL && index >= 0 && index < bis_feld_anzahl(eigener->kinder)
        ? bis_feld_zgr_element(eigener->kinder, index) : NULL;
    if (kind == NULL)
    {
        spf_diagnostik_melden_fehler(sp, &syntax->diagnostik, g->spanne,
            spf_fehler(sp, spf_diagnostik_formatieren(sp, "Für $%d gibt es kein Kind.", (int)g->einsatz),
                SPF_FEHLER_KENNUNG_ERWEITERUNG_MELDUNG));
        return NULL;
    }
    if (kind->kategorie != (AST_knoten_kategorie_e)kategorie)
    {
        return NULL;
    }
    spf_syn_weiter(syntax, 1);
    if (syntax->einsätze_benutzt[index])
    {
        SYN_knoten_t* kopie = syn_knoten_klonen(sp, kind);
        if (syntax->eingesetzt != NULL)
        {
            bis_feld_zgr_hinzufügen(sp, syntax->eingesetzt, &kopie->id);
        }
        return kopie;
    }
    syntax->einsätze_benutzt[index] = true;
    return kind;
}

// --- Parser --------------------------------------------------------------------------------------

static uint32_t
erw_vorschau(SSS_lauf_t* lauf, int64_t versatz, SSS_glied_t* erg)
{
    if (erg != NULL)
    {
        *erg = (SSS_glied_t){ .text = { .daten = "" }, .stelle = { .datei = { .daten = "" } } };
    }
    const SPF_glied_t* g = NULL;
    if (erg != NULL && lauf->phase == ERW_PHASE_LESEN && versatz >= 0 &&
        versatz < bis_feld_anzahl(lauf->syntax->glieder) - lauf->syntax->glied_index)
    {
        g = spf_syn_glied(lauf->syntax, (g32)versatz);
    }
    else if (erg != NULL && lauf->phase == ERW_PHASE_EDITOR && versatz >= -(int64_t)lauf->glied_ab &&
        versatz < bis_feld_anzahl(*lauf->glieder) - lauf->glied_ab)
    {
        g = bis_feld_zgr_element(*lauf->glieder, lauf->glied_ab + (g32)versatz);
    }
    if (g == NULL || g->art == SPF_GLIED_ENDE)
    {
        return 0;
    }
    erg->nummer = g->art == SPF_GLIED_EIGEN && g->eigen->von == lauf->von ? g->eigen->nummer : 0;
    erg->text = erw_text(g->text);
    erw_stelle_schreiben(&g->spanne, &erg->stelle);
    return 1;
}

static void
erw_weiter(SSS_lauf_t* lauf)
{
    if (lauf->phase == ERW_PHASE_LESEN && !spf_syn_dateiende(lauf->syntax))
    {
        spf_syn_weiter(lauf->syntax, 1);
    }
}

static uint32_t
erw_erwarte(SSS_lauf_t* lauf, SSS_text_t text)
{
    if (lauf->phase != ERW_PHASE_LESEN)
    {
        return 0;
    }
    const SPF_glied_t* g = spf_syn_glied(lauf->syntax, 0);
    if (g->art != SPF_GLIED_ENDE && g->art != SPF_GLIED_TEXT && bis_text_ist_gleich(g->text, erw_eingabe(text)))
    {
        spf_syn_weiter(lauf->syntax, 1);
        return 1;
    }
    BIS_speicher_t* sp = lauf->schöpfer->pspeicher;
    spf_diagnostik_melden_fehler(sp, lauf->diagnostik, g->spanne,
        spf_fehler(sp, spf_diagnostik_formatieren(sp, "Hier fehlt »%.*s«. (Erweiterung »%s«)",
            (int)erw_eingabe(text).größe, erw_eingabe(text).daten, lauf->erweiterung->name.daten),
            SPF_FEHLER_KENNUNG_ERWEITERUNG_MELDUNG));
    return 0;
}

static SSS_knoten_t*
erw_lesen(SSS_lauf_t* lauf, uint32_t ort)
{
    if (lauf->phase != ERW_PHASE_LESEN)
    {
        return NULL;
    }
    SYN_knoten_t* erg;
    if (ort == SSS_ORT_AUSDRUCK && lauf->bindung > 0)
    {
        erg = spf_syn_pratt_ausdruck_einlesen(lauf->schöpfer->pspeicher, lauf->syntax, lauf->bindung);
        erg = erw_passt_an(erg, ort) ? erg : NULL;
    }
    else
    {
        erg = erw_einlesen(lauf->syntax, ort);
    }
    return erg != NULL ? erw_knoten_neu(lauf, erg) : NULL;
}

static SSS_knoten_t*
erw_eigener(SSS_lauf_t* lauf, uint32_t ort, uint32_t nummer, SSS_text_t text)
{
    if ((lauf->phase != ERW_PHASE_LESEN && lauf->phase != ERW_PHASE_EINGREIFEN) ||
        (ort != SSS_ORT_AUSDRUCK && ort != SSS_ORT_ANWEISUNG && ort != SSS_ORT_OPERATOR))
    {
        return NULL;
    }
    BIS_speicher_t* sp = lauf->schöpfer->pspeicher;
    SYN_eigener_t* eigener = sp->Anfordern(sp, sizeof(SYN_eigener_t));
    BIS_text_t t = erw_eingabe(text);
    *eigener = (SYN_eigener_t){ .von = lauf->von, .nummer = nummer,
        .text = { .daten = erw_text_kopieren(sp, t.daten, t.größe).daten, .größe = t.größe },
        .kinder = bis_feld_zgr(sp, sizeof(SYN_knoten_t)) };
    SYN_knoten_t* erg;
    if (ort == SSS_ORT_ANWEISUNG)
    {
        erg = syn_anweisung(sp, AST_KNOTEN_ANWEISUNG_ERWEITERUNG, lauf->hier);
        erg->anweisung->eigener = eigener;
    }
    else
    {
        erg = syn_ausdruck(sp, AST_KNOTEN_AUSDRUCK_ERWEITERUNG, lauf->hier);
        erg->ausdruck->eigener = eigener;
    }
    return erw_knoten_neu(lauf, erg);
}

static void
erw_anhängen(SSS_lauf_t* lauf, SSS_knoten_t* eigener, SSS_knoten_t* kind)
{
    SYN_eigener_t* e = erw_eigener_von(lauf, eigener);
    if ((lauf->phase != ERW_PHASE_LESEN && lauf->phase != ERW_PHASE_EINGREIFEN) || e == NULL || kind == NULL || kind->knoten == NULL || kind == eigener)
    {
        return;
    }
    bis_feld_zgr_hinzufügen(lauf->schöpfer->pspeicher, &e->kinder, kind->knoten);
    eigener->gesammelt = false;
    eigener->anzahl = 0;
}

static uint32_t
erw_nummer(SSS_lauf_t* lauf, SSS_knoten_t* eigener)
{
    const SYN_eigener_t* e = erw_eigener_von(lauf, eigener);
    return e != NULL ? e->nummer : 0;
}

static void
erw_benutzt(SSS_lauf_t* lauf, SSS_text_t name)
{
    if (lauf->phase == ERW_PHASE_ANMELDEN && erw_eingabe(name).größe > 0)
    {
        BIS_text_t kopie = erw_text_kopieren(lauf->speicher, name.daten, name.größe);
        bis_sf_hinzufügen(lauf->speicher, &lauf->erweiterung->namen, kopie);
    }
    if (lauf->phase == ERW_PHASE_LESEN && name.größe > 0)
    {
        BIS_speicher_t* sp = lauf->schöpfer->pspeicher;
        BIS_text_t kopie = erw_text_kopieren(sp, name.daten, name.größe);
        bis_sf_hinzufügen(sp, &lauf->anfang->eigen->namen, kopie);
    }
}

static SYN_knoten_t*
erw_ungültig(BIS_speicher_t* sp, uint32_t ort, SPF_spanne_t spanne)
{
    SYN_knoten_t* erg = ort == SSS_ORT_ANWEISUNG ? syn_anweisung_ungültig(sp, spanne)
        : ort == SSS_ORT_TYP ? syn_spezifizierung_ungültig(sp, spanne) : syn_ausdruck_ungültig(sp, spanne);
    erg->fehler_gemeldet = true;
    return erg;
}

SYN_knoten_t*
spf_erweiterung_lesen(SPF_syntax_t* syntax, g32 ort, SYN_knoten_t* links)
{
    SPF_schöpfer_t* schöpfer = syntax->schöpfer;
    BIS_speicher_t* sp = schöpfer->pspeicher;
    SPF_glied_t* anfang = spf_syn_glied(syntax, 0);
    SPF_datei_erweiterung_t* von = anfang->eigen->von;
    g32 index = syntax->glied_index;
    g32 gemeldet = bis_feld_anzahl(syntax->diagnostik.meldungen);
    SSS_lauf_t lauf = {
        .phase = ERW_PHASE_LESEN, .speicher = sp, .schöpfer = schöpfer, .von = von, .erweiterung = von->erweiterung,
        .syntax = syntax, .anfang = anfang, .diagnostik = &syntax->diagnostik, .hier = anfang->spanne,
        .quelle = syntax->quelle, .inhalt = anfang->spanne.von.text,
        .bindung = ort == SSS_ORT_OPERATOR ? (g32)anfang->eigen->stärke + 1 : 0,
    };
    SYN_knoten_t* erg = NULL;
    if (von->erweiterung->Lesen != NULL)
    {
        erw_betreten(schöpfer->erweiterungen);
        SSS_knoten_t* k = von->erweiterung->Lesen(
            &erw_ersteller, &lauf, (uint32_t)ort, links != NULL ? erw_knoten_neu(&lauf, links) : NULL);
        erw_verlassen(schöpfer->erweiterungen);
        erg = k != NULL ? k->knoten : NULL;
    }
    w32 fehler = bis_feld_anzahl(syntax->diagnostik.meldungen) > gemeldet;
    if (erg == NULL && !fehler && ort == SSS_ORT_ANWEISUNG && syntax->glied_index == index)
    {
        return NULL; // keine Anweisung: weiter als Ausdruck
    }
    SPF_spanne_t spanne = anfang->spanne;
    if (syntax->glied_index > index)
    {
        spanne = spf_spanne_bereich(links != NULL ? links->spanne : spanne, spf_syn_glied(syntax, -1)->spanne);
    }
    else
    {
        spf_syn_weiter(syntax, 1); // sonst käme der Parser nicht voran
    }
    if (!erw_passt_an(erg, (uint32_t)ort))
    {
        if (!fehler)
        {
            erw_melden_text(&lauf, spanne, erg == NULL
                ? "Die Erweiterung »%s« kann ihr Glied hier nicht lesen."
                : "Die Erweiterung »%s« liefert hier einen Knoten, der an diese Stelle nicht passt.");
        }
        return erw_ungültig(sp, (uint32_t)ort, spanne);
    }
    if (erg->art == AST_KNOTEN_AUSDRUCK_ERWEITERUNG || erg->art == AST_KNOTEN_ANWEISUNG_ERWEITERUNG)
    {
        erg->spanne = spanne;
    }
    return erg;
}

// --- Semantik ------------------------------------------------------------------------------------

static w32
erw_ist_feldname(const SSS_knoten_t* knoten)
{
    const SYN_knoten_t* e = knoten->eltern != NULL ? knoten->eltern->knoten : NULL;
    return e != NULL && e->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT &&
        e->ausdruck->eigenschaft.eigenschaft == knoten->knoten;
}

// Eigene Knoten in einem Kind werden zuerst ersetzt, ebenso was vor der Prüfung eingreift. Sonst entstünde der Ersatz bei
// jeder Probe neu, und das bei Verschachtelung auf jeder Ebene. In Routinen und `weiche` gelten Namen, die es hier noch
// nicht gibt
static void
erw_innere_ersetzen(SEM_t* semantik, SYN_knoten_t* knoten, w32 ist_aufruf_basis)
{
    for (;;)
    {
        if (knoten->art == AST_KNOTEN_AUSDRUCK_ERWEITERUNG)
        {
            spf_erweiterung_knoten_ersetzen(semantik, knoten);
        }
        else if ((ist_aufruf_basis && knoten->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT) ||
            !spf_erweiterung_vorher(semantik, knoten))
        {
            break;
        }
    }
    if (knoten->kategorie != AST_KNOTEN_KATEGORIE_AUSDRUCK || knoten->art == AST_KNOTEN_AUSDRUCK_ROUTINE ||
        knoten->art == AST_KNOTEN_AUSDRUCK_WEICHE)
    {
        return;
    }
    BIS_speicher_t* sp = semantik->schöpfer->pspeicher;
    BIS_Feld(SYN_platz_t) plätze = syn_kinder_sammeln(sp, knoten);
    for (g32 i = 0; i < bis_feld_anzahl(plätze); ++i)
    {
        if (knoten->art != AST_KNOTEN_AUSDRUCK_EIGENSCHAFT || i == 0) // dahinter steht der Name eines Felds
        {
            erw_innere_ersetzen(semantik, ((SYN_platz_t*)bis_feld_zgr_element(plätze, i))->kind,
                knoten->art == AST_KNOTEN_AUSDRUCK_AUFRUF && i == 0);
        }
    }
}

// Der Typ eines Kindes, bevor es im Ersatz steht: an einer Kopie geprüft, die nichts meldet
static SEM_datentyp_t*
erw_typ_vorab(SSS_lauf_t* lauf, SSS_knoten_t* knoten)
{
    if (knoten->vorab_geprüft || knoten->knoten->art == AST_KNOTEN_AUSDRUCK_ROUTINE)
    {
        return knoten->vorab;
    }
    knoten->vorab_geprüft = true;
    SEM_t* semantik = lauf->semantik;
    BIS_speicher_t* sp = lauf->schöpfer->pspeicher;
    erw_innere_ersetzen(semantik, knoten->knoten,
        knoten->eltern != NULL && knoten->eltern->knoten != NULL &&
        knoten->eltern->knoten->art == AST_KNOTEN_AUSDRUCK_AUFRUF &&
        knoten->eltern->knoten->ausdruck->aufruf.basis == knoten->knoten);
    g32 gemeldet = bis_feld_anzahl(semantik->diagnostik->meldungen);
    w32 unentschieden = semantik->unentschieden;
    w32 endlos = semantik->generik_endlos;
    SPF_verzeichnis_t* verzeichnis = semantik->verzeichnis;
    semantik->verzeichnis = NULL;
    SYN_knoten_t* probe = syn_knoten_klonen(sp, knoten->knoten);
    sem_ausdruck_analysieren(sp, semantik, probe, NULL);
    semantik->verzeichnis = verzeichnis;
    semantik->unentschieden = unentschieden;
    semantik->generik_endlos = endlos;
    if (bis_feld_anzahl(semantik->diagnostik->meldungen) == gemeldet)
    {
        knoten->vorab = probe->datentyp;
    }
    bis_feld_kürzen(&semantik->diagnostik->meldungen, gemeldet);
    return knoten->vorab;
}

// Auf Dateiebene stehen alle Namen vor der Semantik fest
static w32
erw_deklariert(const SYN_knoten_t* anweisung)
{
    return anweisung->art == AST_KNOTEN_ANWEISUNG_DEKLARATION || anweisung->art == AST_KNOTEN_ANWEISUNG_LADE ||
        anweisung->art == AST_KNOTEN_ANWEISUNG_IMPORT || anweisung->art == AST_KNOTEN_ANWEISUNG_MIT ||
        anweisung->art == AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG;
}

static void
erw_einsetzen(SYN_knoten_t* knoten, const SYN_knoten_t* ersatz)
{
    SYN_knoten_t alt = *knoten;
    *knoten = *ersatz;
    knoten->id = alt.id;
    knoten->ist_aufruf_ziel = alt.ist_aufruf_ziel;
    knoten->darf_name_sein = alt.darf_name_sein;
    knoten->herkunft_zone = ersatz->herkunft_zone != NULL ? ersatz->herkunft_zone : alt.herkunft_zone;
    knoten->herkunft = alt.herkunft;
    knoten->glied_anfang = alt.glied_anfang;
    knoten->glied_ende = alt.glied_ende;
}

void
spf_erweiterung_knoten_ersetzen(SEM_t* semantik, SYN_knoten_t* knoten)
{
    w32 ist_anweisung = knoten->art == AST_KNOTEN_ANWEISUNG_ERWEITERUNG;
    uint32_t ort = ist_anweisung ? SSS_ORT_ANWEISUNG : SSS_ORT_AUSDRUCK;
    SYN_eigener_t* eigener = ist_anweisung ? knoten->anweisung->eigener : knoten->ausdruck->eigener;
    SPF_schöpfer_t* schöpfer = semantik->schöpfer;
    if (semantik->in_definitionsprüfung > 0)
    {
        // Was daraus wird, hängt von Typen ab, die erst die Ausprägung kennt: wie bei `#wenn` wird nur sie geprüft. Die
        // Kinder kommen trotzdem dran, damit der Editor ihre Namen kennt
        semantik->unentschieden = true;
        for (g32 i = 0; i < bis_feld_anzahl(eigener->kinder); ++i)
        {
            SYN_knoten_t* kind = bis_feld_zgr_element(eigener->kinder, i);
            if (kind->kategorie == AST_KNOTEN_KATEGORIE_AUSDRUCK)
            {
                sem_ausdruck_analysieren(schöpfer->pspeicher, semantik, kind, NULL);
            }
            else if (kind->kategorie == AST_KNOTEN_KATEGORIE_ANWEISUNG)
            {
                sem_anweisung_analysieren(schöpfer->pspeicher, semantik, kind, NULL);
            }
        }
        knoten->art = ist_anweisung ? AST_KNOTEN_ANWEISUNG_UNGÜLTIG : AST_KNOTEN_AUSDRUCK_UNGÜLTIG;
        knoten->datentyp = semantik->typen.ungültig;
        knoten->fehler_gemeldet = true;
        return;
    }
    SSS_lauf_t lauf = {
        .phase = ERW_PHASE_ERSETZEN, .speicher = schöpfer->pspeicher, .schöpfer = schöpfer, .semantik = semantik,
        .von = eigener->von, .erweiterung = eigener->von->erweiterung, .diagnostik = semantik->diagnostik,
        .hier = knoten->spanne, .quelle = knoten->spanne.von.quelldatei, .inhalt = knoten->spanne.von.text,
    };
    SYN_knoten_t alt = *knoten;
    SSS_knoten_t wurzel = { .knoten = &alt };
    lauf.wurzel = &wurzel;
    g32 gemeldet = bis_feld_anzahl(semantik->diagnostik->meldungen);
    SYN_knoten_t* ersatz = NULL;
    if (lauf.erweiterung->Ersetzen != NULL)
    {
        erw_betreten(schöpfer->erweiterungen);
        SSS_knoten_t* k = lauf.erweiterung->Ersetzen(&erw_ersteller, &lauf, &wurzel);
        erw_verlassen(schöpfer->erweiterungen);
        ersatz = k != NULL && k != &wurzel ? k->knoten : NULL;
    }
    if (ersatz != NULL && ist_anweisung && semantik->zone == semantik->global && erw_deklariert(ersatz))
    {
        erw_melden_text(&lauf, knoten->spanne, "Die Erweiterung »%s« deklariert erst beim Ersetzen etwas auf Dateiebene. "
            "Dort müssen alle Namen schon nach dem Lesen feststehen (erweiterung_lesen).");
        ersatz = NULL;
    }
    if (!erw_passt_an(ersatz, ort))
    {
        if (bis_feld_anzahl(semantik->diagnostik->meldungen) == gemeldet)
        {
            erw_melden_text(&lauf, knoten->spanne, "Die Erweiterung »%s« liefert keinen Ersatz für ihren Knoten.");
        }
        ersatz = erw_ungültig(schöpfer->pspeicher, ort, knoten->spanne);
        ersatz->datentyp = semantik->typen.ungültig;
    }
    erw_einsetzen(knoten, ersatz);
}
