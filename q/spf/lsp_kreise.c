// Globale Variablen, deren Anfangswerte über Routinen voneinander abhängen (E0025, Teil von spf/lsp.c)
//
// `x |= L(). L || () -> G32 { ergo x. }` erkennt erst der Senker (spf/senker_reihenfolge.c), denn dort sind
// überladene Operatoren, Vertragsmethoden und Rümpfe aufgelöst. Das ganze Programm zu senken kostet bei großen
// Programmen eine halbe Sekunde (ohne Optimierung gebaut), und bei jedem Tastendruck ist das zu viel. Es geschieht darum
// nur, wenn ein Kreis denkbar ist: Ein Anfangswert ruft etwas, und eine Routine nennt eine Variable mit Anfangswert.

// Eine Anweisung auf Dateiebene. Deklarationen von Routinen, Typen und Implementierungen stehen nicht in der Liste
typedef struct LSP_kreis_anweisung_t
{
    BIS_text_t datei;
    g32 von;
    g32 bis;
    w32 ist_variable;
    w32 ruft;         // der Anfangswert kann eine Routine rufen, auch über einen Operator
    w32 hängt_ab;     // er ruft oder nennt einen anderen Namen
    w32 hat_routine;  // darin steht ein Routinenrumpf
} LSP_kreis_anweisung_t;

static void
lsp_kreis_knoten_lesen(BIS_speicher_t* sp, SYN_knoten_t* k, LSP_kreis_anweisung_t* a)
{
    if (k == NULL || k->kategorie == AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG)
    {
        return;
    }
    if (k->kategorie == AST_KNOTEN_KATEGORIE_AUSDRUCK)
    {
        switch (k->art)
        {
            case AST_KNOTEN_AUSDRUCK_ROUTINE:
                a->hat_routine = true;
                return;
            case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
                a->hängt_ab = true;
                break;
            case AST_KNOTEN_AUSDRUCK_GANZZAHL:
            case AST_KNOTEN_AUSDRUCK_DEZIMALZAHL:
            case AST_KNOTEN_AUSDRUCK_TEXT:
            case AST_KNOTEN_AUSDRUCK_KLAMMER:
            case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
            case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
            case AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ:
            case AST_KNOTEN_AUSDRUCK_VARIANTE_KONSTRUKT:
            case AST_KNOTEN_AUSDRUCK_UNDEFINIERT:
            case AST_KNOTEN_AUSDRUCK_EINBETTEN:
                break;
            default:
                a->ruft = true;
                a->hängt_ab = true;
                break;
        }
    }
    BIS_Feld(SYN_platz_t) kinder = syn_kinder_sammeln(sp, k);
    for (g32 i = 0; i < bis_feld_anzahl(kinder); ++i)
    {
        lsp_kreis_knoten_lesen(sp, ((SYN_platz_t*)bis_feld_zgr_element(kinder, i))->kind, a);
    }
}

static int
lsp_kreis_anweisungen_vergleichen(const void* links, const void* rechts)
{
    const LSP_kreis_anweisung_t* a = links;
    const LSP_kreis_anweisung_t* b = rechts;
    int erg = spf_verzeichnis_text_vergleichen(a->datei, b->datei);
    return erg != 0 ? erg : (a->von > b->von) - (a->von < b->von);
}

// Die Anweisung, in der das Byte liegt, sonst NULL
static const LSP_kreis_anweisung_t*
lsp_kreis_anweisung_bei(const LSP_kreis_anweisung_t* liste, g32 anzahl, BIS_text_t datei, g32 byte)
{
    LSP_kreis_anweisung_t gesucht = { .datei = datei, .von = byte };
    g32 links = 0;
    g32 rechts = anzahl; // danach: die erste, die hinter dem Byte beginnt
    while (links < rechts)
    {
        g32 mitte = links + (rechts - links) / 2;
        if (lsp_kreis_anweisungen_vergleichen(&liste[mitte], &gesucht) <= 0)
        {
            links = mitte + 1;
        }
        else
        {
            rechts = mitte;
        }
    }
    if (links == 0)
    {
        return NULL;
    }
    const LSP_kreis_anweisung_t* a = &liste[links - 1];
    return byte < a->bis && bis_text_ist_gleich(a->datei, datei) ? a : NULL;
}

static LSP_kreis_anweisung_t*
lsp_kreis_anweisungen_sammeln(BIS_speicher_t* sp, const SYN_asb_t* asb, g32* anzahl)
{
    g32 gesamt = bis_feld_anzahl(asb->anweisungen);
    LSP_kreis_anweisung_t* liste = sp->Anfordern(sp, ((g64)gesamt + 1) * (g64)sizeof(LSP_kreis_anweisung_t));
    *anzahl = 0;
    for (g32 i = 0; liste != NULL && i < gesamt; ++i)
    {
        SYN_knoten_t* anw = bis_feld_zgr_element(asb->anweisungen, i);
        if (anw == NULL || anw->anweisung == NULL)
        {
            continue;
        }
        LSP_kreis_anweisung_t a = {
            .datei = spf_stelle_datei(&anw->spanne.von),
            .von = anw->spanne.von.versatz,
            .bis = anw->spanne.bis.versatz,
        };
        if (anw->art == AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            const SYN_knoten_t* dekl = anw->anweisung->deklaration.deklaration;
            if (dekl == NULL || dekl->art != AST_KNOTEN_DEKLARATION_VARIABLE || dekl->deklaration == NULL)
            {
                continue;
            }
            a.ist_variable = true;
            lsp_kreis_knoten_lesen(sp, dekl->deklaration->initialisierung, &a);
        }
        else
        {
            a.ist_variable = anw->art == AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG &&
                anw->anweisung->mehrfach_bindung.ist_global;
            if (a.ist_variable)
            {
                lsp_kreis_knoten_lesen(sp, anw->anweisung->mehrfach_bindung.ausdruck, &a);
            }
            else
            {
                lsp_kreis_knoten_lesen(sp, anw, &a);
            }
        }
        liste[(*anzahl)++] = a;
    }
    qsort(liste, (size_t)*anzahl, sizeof(*liste), lsp_kreis_anweisungen_vergleichen);
    return liste;
}

static w32
lsp_kreis_denkbar(const SPF_verzeichnis_t* verzeichnis, const LSP_kreis_anweisung_t* liste, g32 anzahl)
{
    w32 ruft = false;
    for (g32 i = 0; i < anzahl && !ruft; ++i)
    {
        ruft = liste[i].ist_variable && liste[i].ruft;
    }
    if (!ruft)
    {
        return false;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&verzeichnis->stellen); ++i)
    {
        const SPF_name_stelle_t* s = bis_sf_element(&verzeichnis->stellen, i);
        if (s->ist_deklaration || s->art != SPF_NAME_VARIABLE)
        {
            continue;
        }
        const LSP_kreis_anweisung_t* ziel = lsp_kreis_anweisung_bei(liste, anzahl, s->dekl_datei, s->dekl_von);
        if (ziel == NULL || !ziel->ist_variable || !ziel->hängt_ab)
        {
            continue;
        }
        // Außerhalb der Liste stehen nur Deklarationen, die Rümpfe haben können
        const LSP_kreis_anweisung_t* ort = lsp_kreis_anweisung_bei(liste, anzahl, s->datei, s->von);
        if (ort == NULL || ort->hat_routine)
        {
            return true;
        }
    }
    return false;
}

static void
lsp_kreis_senken(BIS_speicher_t* sp, SPF_lsp_dokument_t* dok, SPF_diagnostik_t* diagnostik)
{
    SPF_senker_t* senker = spf_senker_erstellen(sp);
    spf_senker_init(sp, senker, &dok->schöpfer, dok->asb, dok->semantik);
    senker->diagnostik = diagnostik;
    spf_senker_ausführen(senker);
}

// Nur für ein Dokument ohne Fehler und mit abgeschlossenem Namensverzeichnis
static void
lsp_kreise_melden(SPF_lsp_dokument_t* dok)
{
    // Das gesenkte Programm braucht danach niemand mehr
    BIS_speicher_t wegwerf = bis_speicher_scratch_erstellen(0);
    g32 anzahl = 0;
    LSP_kreis_anweisung_t* liste = lsp_kreis_anweisungen_sammeln(&wegwerf, dok->asb, &anzahl);
    if (lsp_kreis_denkbar(dok->verzeichnis, liste, anzahl))
    {
        SPF_diagnostik_t* gefunden = spf_diagnostik(&wegwerf);
        lsp_kreis_senken(&wegwerf, dok, gefunden);
        BIS_speicher_t* sp = &dok->analyse_arena;
        for (g32 i = 0; i < bis_feld_anzahl(gefunden->meldungen); ++i)
        {
            const SPF_meldung_t* m = bis_feld_zgr_element(gefunden->meldungen, i);
            // Kreise in Modulen zeigt der Editor dort
            if (m->fehler->kennung == SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT &&
                lsp_kreis_anweisung_bei(liste, anzahl, spf_stelle_datei(&m->spanne.von), m->spanne.von.versatz) != NULL)
            {
                spf_diagnostik_melden_fehler_kreis(sp, dok->diagnostik, m->spanne,
                    spf_diagnostik_formatieren(sp, "%.*s", (int)m->fehler->text.größe, m->fehler->text.daten));
            }
        }
    }
    bis_speicher_scratch_zerstören(&wegwerf);
}
