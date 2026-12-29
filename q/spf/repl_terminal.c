// Die REPL im Terminal: verbindet Zeileneditor (dst/eingabe.c), Farben (spf/repl_farben.c) und Ausführung (Teil von
// spf/repl.c).
//
// Während getippt wird, darf ein zweiter Faden die Semantik über die Eingabe laufen lassen. Ihm gehört dann die
// Sitzung: Der Hauptfaden liest von ihr nur, was sich beim Tippen nicht ändert, und wartet vor dem Ausführen.

#define REPL_PAUSE_MS       60  // so lange ohne Taste, dann beginnt die Semantik
#define REPL_NACHSEHEN_MS   15  // solange sie läuft
#define REPL_ESC_MS         50  // danach war ESC eine Taste und nicht der Anfang einer Folge
#define REPL_SCHLUSSFARBEN_MS 150 // so lange wartet das letzte Bild einer Eingabe auf seine Farben

typedef struct repl_terminal_t
{
    SPF_repl_t* repl;
    DST_eingabe_t eingabe;
    w32 farbig;
    g32 spalten, zeilen;

    BIS_speicher_t bild;  // je Bild und für kurze Fragen
    BIS_speicher_t alt;   // Text und Namen der letzten fertigen Analyse
    BIS_text_t alt_text;
    repl_namen_t alt_namen;

    // Die laufende Analyse
    BIS_speicher_t neu;
    BIS_text_t neu_text;
    repl_namen_t neu_namen;
    BIS_faden_t faden;
    w32 läuft;
    g32 fertig; // atomar
    n64 begonnen_ns;
    d64 letzte_ms;
} repl_terminal_t;

SPF_repl_ergebnis_t
spf_repl_block_ausführen(
    SPF_repl_t* repl,
    BIS_text_t block,
    FILE* ausgabe,
    SPF_ausgabe_puffer_t* ausgabe_puffer)
{
    SPF_repl_ergebnis_t erg = {0};
    BIS_speicher_marke_t marke = bis_speicher_marke(repl->fspeicher);
    g64 ab = block.größe > 0 && block.daten[0] != ':' ? repl_letzter_ausdruck(repl, repl->fspeicher, block) : 0;
    DST_puffer_t teile[2] = {0};
    dst_puffer_anhängen(repl->fspeicher, &teile[0], block.daten, ab > 0 ? ab : block.größe);
    dst_puffer_anhängen(repl->fspeicher, &teile[1], block.daten + ab, ab > 0 ? block.größe - ab : 0);
    for (g32 i = 0; i < 2; ++i)
    {
        if (i > 0 && (teile[i].größe == 0 || !erg.erfolgreich))
        {
            break;
        }
        erg = spf_repl_zeile_ausführen(repl, bis_text(teile[i].daten), ausgabe, ausgabe_puffer);
        if (erg.unvollständig)
        {
            erg = spf_repl_abschließen(repl, ausgabe, ausgabe_puffer);
        }
    }
    bis_speicher_bis_marke_zurücksetzen(repl->fspeicher, marke);
    return erg;
}

static w32
repl_terminal_vollständig(void* kontext, BIS_text_t text)
{
    repl_terminal_t* t = (repl_terminal_t*)kontext;
    BIS_text_t getrimmt = repl_trimmen(text);
    if (getrimmt.größe == 0 || (getrimmt.daten[0] == ':' && memchr(getrimmt.daten, '\n', (size_t)getrimmt.größe) == NULL))
    {
        return true;
    }
    repl_befund_t befund = repl_untersuchen(t->repl, &t->bild, text);
    if (befund.offen || !befund.rumpf_fehlt)
    {
        return !befund.offen;
    }
    // Ein Kopf ohne Rumpf endet mit einer Leerzeile
    g64 i = text.größe;
    while (i > 0 && (text.daten[i - 1] == ' ' || text.daten[i - 1] == '\t'))
    {
        i -= 1;
    }
    return i > 0 && text.daten[i - 1] == '\n';
}

static void
repl_terminal_schreiben(const char* daten, g64 größe)
{
    fflush(stdout);
    bis_bs_leitung_schreiben(stdout, daten, größe);
}

static void
repl_terminal_zeichnen(repl_terminal_t* t, w32 abschluss)
{
    t->bild.Zurücksetzen(&t->bild);
    repl_farben_t farben;
    bis_sf_init(&farben);
    if (t->farbig)
    {
        BIS_text_t text = dst_eingabe_text(&t->eingabe);
        repl_namen_t namen;
        repl_namen_verschieben(&t->bild, &t->alt_namen, t->alt_text, text, &namen);
        repl_farben_bestimmen(t->repl, &t->bild, text, abschluss ? -1 : t->eingabe.cursor, &namen, &farben);
    }
    g32 anzahl = (g32)bis_sf_anzahl(&farben);
    DST_eingabe_farbe_t* feld =
        (DST_eingabe_farbe_t*)t->bild.Anfordern(&t->bild, (g64)(anzahl + 1) * (g64)sizeof(DST_eingabe_farbe_t));
    for (g32 i = 0; i < anzahl; ++i)
    {
        feld[i] = bis_sf_wert(&farben, i);
    }
    DST_puffer_t ziel = {0};
    dst_eingabe_zeichnen(&t->eingabe, feld, anzahl, t->spalten, t->zeilen, abschluss, &t->bild, &ziel);
    repl_terminal_schreiben(ziel.daten, ziel.größe);
}

static void
repl_terminal_faden(void* kontext)
{
    repl_terminal_t* t = (repl_terminal_t*)kontext;
    repl_namen_bestimmen(t->repl, t->neu_text, &t->neu, &t->neu_namen);
    __atomic_store_n(&t->fertig, 1, __ATOMIC_RELEASE);
}

static void
repl_terminal_analyse_beginnen(repl_terminal_t* t)
{
    BIS_text_t text = dst_eingabe_text(&t->eingabe);
    t->neu.Zurücksetzen(&t->neu);
    DST_puffer_t kopie = {0};
    dst_puffer_anhängen(&t->neu, &kopie, text.daten, text.größe);
    t->neu_text = bis_text(kopie.daten);
    t->fertig = 0;
    t->begonnen_ns = bis_bs_zeit_ns(&t->repl->bs);
    t->läuft = bis_bs_faden_starten(&t->faden, repl_terminal_faden, t);
    t->farbig = t->farbig && t->läuft;
}

// Wahr, wenn es neue Namen gibt
static w32
repl_terminal_analyse_übernehmen(repl_terminal_t* t, w32 warten)
{
    if (!t->läuft || (!warten && !__atomic_load_n(&t->fertig, __ATOMIC_ACQUIRE)))
    {
        return false;
    }
    bis_bs_faden_warten(&t->faden);
    t->läuft = false;
    t->letzte_ms = bis_bs_zeit_differenz_ms(t->begonnen_ns, bis_bs_zeit_ns(&t->repl->bs));
    BIS_speicher_t frei = t->alt;
    t->alt = t->neu;
    t->neu = frei;
    t->alt_text = t->neu_text;
    t->alt_namen = t->neu_namen;
    return true;
}

static w32
repl_terminal_analyse_fehlt(const repl_terminal_t* t)
{
    return t->farbig && !t->läuft && !bis_text_ist_gleich(t->alt_text, dst_eingabe_text(&t->eingabe));
}

// Vor dem letzten Bild: Meist fehlen nur die Farben der letzten Tasten, und die Semantik ist schnell
static void
repl_terminal_schlussfarben(repl_terminal_t* t)
{
    n64 anfang = bis_bs_zeit_ns(&t->repl->bs);
    while (t->farbig && bis_bs_zeit_differenz_ms(anfang, bis_bs_zeit_ns(&t->repl->bs)) < REPL_SCHLUSSFARBEN_MS)
    {
        repl_terminal_analyse_übernehmen(t, false);
        if (repl_terminal_analyse_fehlt(t))
        {
            if (t->letzte_ms > REPL_SCHLUSSFARBEN_MS)
            {
                return;
            }
            repl_terminal_analyse_beginnen(t);
        }
        if (!t->läuft)
        {
            return;
        }
        bis_bs_schlafen_ms(1);
    }
}

static void
repl_terminal_größe(repl_terminal_t* t)
{
    if (!bis_bs_konsole_größe(&t->spalten, &t->zeilen))
    {
        t->spalten = 80;
        t->zeilen = 24;
    }
}

// Liest eine Eingabe bis zum Abschicken, Verwerfen oder Ende
static DST_eingabe_ereignis_e
repl_terminal_lesen(repl_terminal_t* t)
{
    w32 zeichnen = true;
    w32 abgelaufen = false;
    for (;;)
    {
        DST_eingabe_ereignis_e ereignis = dst_eingabe_schritt(&t->eingabe, abgelaufen);
        abgelaufen = false;
        if (ereignis == DST_EINGABE_GEÄNDERT)
        {
            zeichnen = true;
            continue;
        }
        if (ereignis == DST_EINGABE_LEEREN)
        {
            repl_terminal_schreiben("\x1b[H\x1b[2J", 7);
            dst_eingabe_bild_vergessen(&t->eingabe);
            zeichnen = true;
            continue;
        }
        if (ereignis != DST_EINGABE_NICHTS)
        {
            if (ereignis == DST_EINGABE_ABGESCHICKT)
            {
                repl_terminal_schlussfarben(t);
            }
            repl_terminal_zeichnen(t, true);
            return ereignis;
        }

        if (zeichnen)
        {
            repl_terminal_zeichnen(t, false);
            zeichnen = false;
        }
        w32 halbe_taste = t->eingabe.tasten.größe > 0 && !t->eingabe.fügt_ein;
        w32 fehlt = repl_terminal_analyse_fehlt(t);
        g32 warten = halbe_taste ? REPL_ESC_MS : t->läuft ? REPL_NACHSEHEN_MS : fehlt ? REPL_PAUSE_MS : -1;
        char tasten[1024];
        g64 n = bis_bs_konsole_tasten_lesen(tasten, (g64)sizeof(tasten), warten);
        if (n < 0)
        {
            repl_terminal_zeichnen(t, true);
            return DST_EINGABE_ENDE;
        }
        if (n > 0)
        {
            dst_eingabe_tasten(&t->eingabe, tasten, n);
            continue;
        }

        g32 spalten = t->spalten;
        g32 zeilen = t->zeilen;
        repl_terminal_größe(t);
        zeichnen = spalten != t->spalten || zeilen != t->zeilen;
        abgelaufen = halbe_taste;
        if (repl_terminal_analyse_übernehmen(t, false))
        {
            zeichnen = true;
        }
        else if (fehlt && !halbe_taste)
        {
            repl_terminal_analyse_beginnen(t);
        }
    }
}

// Hat die letzte Ausgabe ihre Zeile nicht beendet, soll das erste Bild sie nicht überschreiben: So viele Leerzeichen,
// wie das Fenster breit ist, führen genau dann in die nächste Zeile
static void
repl_terminal_neue_zeile(repl_terminal_t* t)
{
    DST_puffer_t leer = {0};
    t->bild.Zurücksetzen(&t->bild);
    for (g32 i = 0; i < t->spalten; ++i)
    {
        dst_puffer_anhängen(&t->bild, &leer, " ", 1);
    }
    static const char anfang[] = "\x1b[0m\x1b[?2004h"; // ab hier meldet das Terminal, was eingefügt wird
    repl_terminal_schreiben(anfang, (g64)sizeof(anfang) - 1);
    repl_terminal_schreiben(leer.daten, leer.größe);
    repl_terminal_schreiben("\r", 1);
}

w32
spf_repl_terminal(SPF_repl_t* repl, w32 mit_verlauf)
{
    if (!bis_bs_konsole_roh(true))
    {
        return false;
    }

    repl_terminal_t t;
    memset(&t, 0, sizeof(t));
    t.repl = repl;
    const char* ohne_farbe = getenv("NO_COLOR"); // https://no-color.org
    t.farbig = ohne_farbe == NULL || ohne_farbe[0] == '\0';
    t.bild = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    t.alt = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    t.neu = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    t.alt_text = bis_text("");
    bis_sf_init(&t.alt_namen);
    dst_eingabe_init(&t.eingabe, repl_terminal_vollständig, &t);

    char pfad[4096];
    static const char datei[] = "/verlauf";
    mit_verlauf = mit_verlauf && bis_bs_zustand_verzeichnis(pfad, (g64)(sizeof(pfad) - sizeof(datei)));
    if (mit_verlauf)
    {
        strcat(pfad, datei);
        dst_eingabe_verlauf_laden(&t.eingabe, &repl->bs, pfad);
    }

    while (!repl->beenden && bis_bs_konsole_roh(true))
    {
        dst_eingabe_beginnen(&t.eingabe);
        repl_terminal_größe(&t);
        repl_terminal_neue_zeile(&t);
        DST_eingabe_ereignis_e ereignis = repl_terminal_lesen(&t);
        static const char ende[] = "\x1b[?2004l";
        repl_terminal_schreiben(ende, (g64)sizeof(ende) - 1);
        // Das laufende Programm bekommt das Terminal, wie es war: mit Strg+C, Echo und Zeilen
        bis_bs_konsole_roh(false);
        repl_terminal_analyse_übernehmen(&t, true);
        if (ereignis == DST_EINGABE_ENDE)
        {
            break;
        }
        if (ereignis != DST_EINGABE_ABGESCHICKT)
        {
            continue;
        }

        BIS_text_t text = dst_eingabe_text(&t.eingabe);
        BIS_text_t getrimmt = repl_trimmen(text);
        // Nur am Ende gekürzt: Ein Leerzeichen davor hält die Eingabe aus dem Verlauf
        BIS_text_t eintrag = { .daten = text.daten, .größe = getrimmt.größe > 0 ? getrimmt.daten + getrimmt.größe - text.daten : 0 };
        if (dst_eingabe_verlauf_merken(&t.eingabe, eintrag) && mit_verlauf)
        {
            dst_eingabe_verlauf_anhängen(&t.eingabe, pfad, eintrag);
        }
        spf_repl_block_ausführen(repl, text, stdout, NULL);
        fflush(stdout);
        // Die Bedeutung der Namen kann sich geändert haben
        t.alt_text = bis_text("");
        bis_sf_init(&t.alt_namen);
    }

    bis_bs_konsole_roh(false);
    dst_eingabe_zerstören(&t.eingabe);
    bis_speicher_arena_zerstören(&t.neu);
    bis_speicher_arena_zerstören(&t.alt);
    bis_speicher_arena_zerstören(&t.bild);
    return true;
}
