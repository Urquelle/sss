// `#code { … }` und seine Lücken `#(…)` (k/code-generation.md, Abschnitt 3). Wird von syntax.c eingebunden.
//
// Beim Schreiben zählt nur die Syntax: Eine zweite Analyse liest eine Kopie der Glieder, in der jede Lücke ein Name ist,
// und ihr Baum entfällt danach. Es bleibt der Quelltext zwischen den Lücken; gelesen wird er noch einmal dort, wo ein
// `#einfügen` ihn einsetzt.
//
// Form des Quelltexts, auch in Werten vom Typ `Code`: Eine Liste endet mit einem Zeilenumbruch, ein einzelner
// Ausdruck oder Typ nie.

// Jede Ebene liest ihren Inhalt höchstens dreimal: als Ausdruck, als Typ und als Liste
#define SPF_CODE_MAX_TIEFE 8

static w32
spf_syn_ist_code(SPF_syntax_t* syntax)
{
    return spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_CODE);
}

static w32
spf_syn_ist_lücke(SPF_syntax_t* syntax)
{
    return spf_syn_ist(syntax, SPF_GLIED_RAUTE, 0) && spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_AUF, 1);
}

// Die Namen in `#code` gelten erst an der Einfügestelle: spf/bedingt.c sieht dort nur neutrale Glieder und statt des
// Worts `code` den Typ `Code`, damit dessen `impl` dazugehört
static void
spf_syn_glied_ausblenden(SPF_syntax_t* syntax, SPF_glied_t* glied)
{
    if (glied->im_code == NULL)
    {
        glied->im_code = syntax->schöpfer->pspeicher->Anfordern(syntax->schöpfer->pspeicher, sizeof(SPF_glied_t));
        *glied->im_code = (SPF_glied_t){ .id = glied->id, .art = SPF_GLIED_ILLEGAL, .spanne = glied->spanne, .text = bis_text("") };
    }
}

// Index der '}' zur '{' an der Stelle `auf`; -1: Sie fehlt
static g32
spf_syn_klammer_zu(const SPF_syntax_t* syntax, g32 auf)
{
    g32 tiefe = 0;
    for (g32 i = auf; i < bis_feld_anzahl(syntax->glieder); ++i)
    {
        SPF_glied_art_e art = ((SPF_glied_t*)bis_feld_zgr_element(syntax->glieder, i))->art;
        tiefe += art == SPF_GLIED_GKLAMMER_AUF ? 1 : art == SPF_GLIED_GKLAMMER_ZU ? -1 : 0;
        if (tiefe == 0)
        {
            return i;
        }
    }
    return -1;
}

// Steht hier eine Lücke für eine Liste von Anweisungen oder Mitgliedern? Dann überliest sie das samt dem '.' dahinter.
// Allein steht sie nur, wenn das nächste Glied sicher nicht zu ihr gehört; der Punkt macht es immer eindeutig.
static w32
spf_syn_listen_lücke(SPF_syntax_t* syntax)
{
    if (syntax->code == NULL || !spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0))
    {
        return false;
    }
    w32 punkt = spf_syn_ist(syntax, SPF_GLIED_PUNKT, 1);
    if (!punkt && !spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1) && !spf_syn_ist(syntax, SPF_GLIED_RAUTE, 1)
        && !spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 1) && !spf_syn_ist(syntax, SPF_GLIED_ENDE, 1))
    {
        return false;
    }
    g32 stelle = spf_syn_glied(syntax, 0)->spanne.von.versatz;
    for (g32 i = 0; i < bis_feld_anzahl(syntax->code->lücken); ++i)
    {
        SYN_code_lücke_t* l = bis_feld_zgr_element(syntax->code->lücken, i);
        if (l->spanne.von.versatz == stelle)
        {
            l->art = punkt ? SYN_LÜCKE_LISTE_PUNKT : SYN_LÜCKE_LISTE;
            l->bis = spf_syn_glied(syntax, punkt ? 1 : 0)->spanne.bis.versatz;
            spf_syn_weiter(syntax, punkt ? 2 : 1);
            return true;
        }
    }
    return false;
}

BIS_Feld(SYN_platz_t)
spf_syn_code_kinder(BIS_speicher_t* speicher, SYN_knoten_t* knoten)
{
    if (knoten->art == AST_KNOTEN_AUSDRUCK_KLAMMER && knoten->ausdruck->klammer.einfügung != NULL)
    {
        return syn_kinder_sammeln(speicher, knoten->ausdruck->klammer.einfügung);
    }
    return syn_kinder_sammeln(speicher, knoten);
}

// Die Lücken, für die im Baum der zweiten Analyse ein Ausdruck oder Typ steht; alle übrigen stehen für einen Namen
static void
spf_syn_code_lücken_einordnen(BIS_speicher_t* speicher, SYN_knoten_t* knoten, SYN_code_t* code)
{
    w32 ist_typ = knoten->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER
        && !knoten->spezifizierung->ist_bestimmend // `?#(name)`
        && bis_feld_anzahl(knoten->spezifizierung->bezeichner.typ_argumente) == 0;
    if (ist_typ || knoten->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        for (g32 i = 0; i < bis_feld_anzahl(code->lücken); ++i)
        {
            SYN_code_lücke_t* l = bis_feld_zgr_element(code->lücken, i);
            if (l->spanne.von.versatz == knoten->spanne.von.versatz)
            {
                l->art = ist_typ ? SYN_LÜCKE_TYP : SYN_LÜCKE_AUSDRUCK;
            }
        }
        return;
    }
    BIS_Feld(SYN_platz_t) plätze = spf_syn_code_kinder(speicher, knoten);
    for (g32 i = 0; i < bis_feld_anzahl(plätze); ++i)
    {
        const SYN_platz_t* p = bis_feld_zgr_element(plätze, i);
        w32 ist_name = (knoten->kategorie == AST_KNOTEN_KATEGORIE_DEKLARATION && p->liste == &knoten->deklaration->namen)
            || (knoten->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT
                && p->einzelfeld == &knoten->ausdruck->eigenschaft.eigenschaft)
            || (knoten->art == AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT // `#(modul)/Typ`
                && p->einzelfeld == &knoten->spezifizierung->assoziiert.basis_spez);
        if (!ist_name)
        {
            spf_syn_code_lücken_einordnen(speicher, p->kind, code);
        }
    }
}

enum { SPF_CODE_ALS_AUSDRUCK, SPF_CODE_ALS_TYP, SPF_CODE_ALS_LISTE };

// Liest `innen` ganz als Ausdruck, Typ oder Liste; `unwahr`: So lässt es sich nicht lesen
static w32
spf_syn_code_lesen_als(BIS_speicher_t* speicher, SPF_syntax_t* innen, g32 versuch, BIS_Feld(SYN_knoten_t)* gelesen)
{
    *gelesen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    if (versuch != SPF_CODE_ALS_LISTE)
    {
        bis_feld_zgr_hinzufügen(speicher, gelesen, versuch == SPF_CODE_ALS_TYP
            ? spf_syn_spezifizierung_einlesen(speicher, innen) : spf_syn_ausdruck_einlesen(speicher, innen));
    }
    while (versuch == SPF_CODE_ALS_LISTE && !spf_syn_dateiende(innen))
    {
        spf_syn_element_einlesen(speicher, innen, gelesen, true);
    }
    return !spf_diagnostik_hat_fehler(innen->diagnostik) && spf_syn_dateiende(innen);
}

// Liest die Glieder des Inhalts und meldet Fehler in `syntax`; `unwahr`, wenn es welche gibt
static w32
spf_syn_code_prüfen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SPF_glied_t) glieder, SYN_code_t* code)
{
    g32 anzahl = bis_feld_anzahl(glieder) - 1; // ohne das Dateiende
    w32 mit_punkt = anzahl == 0
        || ((SPF_glied_t*)bis_feld_zgr_element(glieder, anzahl - 1))->art == SPF_GLIED_PUNKT;
    for (g32 versuch = mit_punkt ? SPF_CODE_ALS_LISTE : SPF_CODE_ALS_AUSDRUCK; versuch <= SPF_CODE_ALS_LISTE; ++versuch)
    {
        w32 als_liste = versuch == SPF_CODE_ALS_LISTE;
        for (g32 i = 0; i < bis_feld_anzahl(code->lücken); ++i)
        {
            SYN_code_lücke_t* l = bis_feld_zgr_element(code->lücken, i);
            l->art = SYN_LÜCKE_NAME;
            l->bis = l->spanne.bis.versatz;
        }
        SPF_syntax_t* innen = spf_syntax(syntax->schöpfer, syntax->quelle, glieder);
        innen->einfügung = syntax->einfügung;
        innen->code = code;
        innen->code_tiefe = syntax->code_tiefe + 1;
        innen->rekursion_tiefe = syntax->rekursion_tiefe;
        innen->nachlesen = true; // nichts eintragen, und `#fehler` gilt erst an der Einfügestelle

        BIS_Feld(SYN_knoten_t) gelesen = {0};
        w32 fehler = !spf_syn_code_lesen_als(speicher, innen, versuch, &gelesen);
        if (fehler && !als_liste)
        {
            continue;
        }
        spf_diagnostik_übernehmen(speicher, &syntax->diagnostik, &innen->diagnostik);
        code->ist_ausdruck = !als_liste;
        for (g32 i = 0; !fehler && bis_feld_anzahl(code->lücken) > 0 && i < bis_feld_anzahl(gelesen); ++i)
        {
            spf_syn_code_lücken_einordnen(speicher, bis_feld_zgr_element(gelesen, i), code);
        }
        return !fehler;
    }
    return false;
}

static BIS_text_t
spf_syn_code_ausschnitt(BIS_text_t quelle, g32 von, g32 bis)
{
    BIS_text_t erg = { .daten = quelle.daten + von, .größe = bis > von ? bis - von : 0 };
    erg.länge = bis_text_länge(erg);
    return erg;
}

static w32
spf_syn_ist_leerraum(char z)
{
    return z == ' ' || z == '\t' || z == '\n' || z == '\r';
}

// Verteilt den Quelltext zwischen `auf` ('{') und `zu` ('}') auf die Lücken; `glieder` ist der Inhalt mit Dateiende
static void
spf_syn_code_zerteilen(
    BIS_speicher_t* speicher, SYN_code_t* code, BIS_Feld(SPF_glied_t) glieder, const SPF_glied_t* auf, const SPF_glied_t* zu)
{
    BIS_text_t quelle = spf_stelle_text(&auf->spanne.von);
    g32 von = auf->spanne.bis.versatz;
    g32 bis = zu->spanne.von.versatz;
    if (code->ist_ausdruck)
    {
        von = ((SPF_glied_t*)bis_feld_zgr_element(glieder, 0))->spanne.von.versatz;
        bis = ((SPF_glied_t*)bis_feld_zgr_element(glieder, bis_feld_anzahl(glieder) - 2))->spanne.bis.versatz;
    }
    else
    {
        // Leere Zeilen am Anfang entfallen; steht der Code nicht in der Zeile der '{', bleibt seine Einrückung
        g32 zeile = -1;
        g32 i = von;
        for (; i < bis && spf_syn_ist_leerraum(quelle.daten[i]); ++i)
        {
            zeile = quelle.daten[i] == '\n' ? i + 1 : zeile;
        }
        von = zeile >= 0 ? zeile : i;
        while (bis > von && spf_syn_ist_leerraum(quelle.daten[bis - 1]))
        {
            bis -= 1;
        }
    }

    for (g32 i = 0; i < bis_feld_anzahl(code->lücken); ++i)
    {
        SYN_code_lücke_t* l = bis_feld_zgr_element(code->lücken, i);
        l->davor = spf_syn_code_ausschnitt(quelle, von, l->spanne.von.versatz);
        l->quelltext = spf_syn_code_ausschnitt(quelle, l->spanne.von.versatz, l->spanne.bis.versatz);
        von = l->bis;
    }
    code->ende = spf_syn_code_ausschnitt(quelle, von, bis);
    if (!code->ist_ausdruck)
    {
        char* kopie = speicher->Anfordern(speicher, code->ende.größe + 2);
        memcpy(kopie, code->ende.daten, (size_t)code->ende.größe);
        kopie[code->ende.größe] = '\n';
        kopie[code->ende.größe + 1] = '\0';
        code->ende = spf_syn_code_ausschnitt((BIS_text_t){ .daten = kopie }, 0, code->ende.größe + 1);
    }
}

// Liest die Lücke an der aktuellen Stelle samt ihrem Ausdruck; `unwahr` nach einem Fehler
static w32
spf_syn_lücke_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SYN_code_lücke_t* lücke)
{
    SPF_glied_t* raute = spf_syn_weiter(syntax, 1);
    SPF_glied_t* klammer = spf_syn_weiter(syntax, 1);
    SPF_spanne_t kopf = spf_spanne_bereich(raute->spanne, klammer->spanne);
    if (spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_ZU, 0))
    {
        spf_syn_bedingt_melden(speicher, syntax, spf_spanne_bereich(kopf, spf_syn_weiter(syntax, 1)->spanne),
            bis_text("Die Lücke ist leer: In '#(…)' steht ein Ausdruck, der Text oder Code ergibt."));
        return false;
    }
    g32 in_bedingung = syntax->in_bedingung;
    g32 gemeldet = bis_feld_anzahl(syntax->diagnostik.meldungen);
    syntax->in_bedingung = 0;
    lücke->ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
    syntax->in_bedingung = in_bedingung;
    SPF_glied_t* zu = spf_syn_erwarte(speicher, syntax, SPF_GLIED_RKLAMMER_ZU);
    lücke->spanne = spf_spanne_bereich(kopf, zu != NULL ? zu->spanne : lücke->ausdruck->spanne);
    return zu != NULL && bis_feld_anzahl(syntax->diagnostik.meldungen) == gemeldet;
}

// `#(…)`, wo kein `#code` darum steht
static SYN_knoten_t*
spf_syn_lücke_ablehnen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_spanne_t spanne = spf_spanne_bereich(spf_syn_glied(syntax, 0)->spanne, spf_syn_glied(syntax, 1)->spanne);
    spf_syn_bedingt_melden(speicher, syntax, spanne, bis_text("Eine Lücke '#(…)' gibt es nur in '#code { … }'."));
    SYN_code_lücke_t lücke = {0};
    spf_syn_lücke_einlesen(speicher, syntax, &lücke);
    SYN_knoten_t* erg = syn_ausdruck_ungültig(speicher, spanne);
    erg->fehler_gemeldet = true;
    return erg;
}

static SYN_knoten_t*
spf_syn_code_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* raute = spf_syn_glied(syntax, 0);
    g32 anfang = syntax->glied_index;
    g32 auf = anfang + 2;
    SYN_knoten_t* ungültig = syn_ausdruck_ungültig(speicher, raute->spanne);
    ungültig->fehler_gemeldet = true;
    spf_syn_weiter(syntax, 2);
    if (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 0))
    {
        spf_syn_bedingt_melden(speicher, syntax, raute->spanne, bis_text("Erwartet wird '#code { … }'."));
        return ungültig;
    }
    g32 zu = spf_syn_klammer_zu(syntax, auf);
    if (zu < 0 || syntax->code_tiefe >= SPF_CODE_MAX_TIEFE)
    {
        spf_syn_bedingt_melden(speicher, syntax, spf_syn_glied(syntax, 0)->spanne, zu < 0
            ? bis_text("Zu dieser '{' fehlt die '}'.") : bis_text("#code ist zu tief verschachtelt (höchstens 8 Ebenen)."));
        syntax->glied_index = zu < 0 ? bis_feld_anzahl(syntax->glieder) - 1 : zu + 1;
        return ungültig;
    }

    SYN_code_t* code = speicher->Anfordern(speicher, sizeof(SYN_code_t));
    *code = (SYN_code_t){ .lücken = bis_feld_zgr(speicher, sizeof(SYN_code_lücke_t)) };
    BIS_Feld(SPF_glied_t) glieder = bis_feld_zgr(speicher, sizeof(SPF_glied_t));
    w32 gut = true;
    g32 fremd_bis = 0; // bis dorthin reicht ein inneres `#code`, dem seine Lücken selbst gehören
    for (g32 i = anfang; i <= zu; ++i)
    {
        syntax->glied_index = i;
        if (i > auf && i >= fremd_bis && spf_syn_ist_code(syntax))
        {
            fremd_bis = spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 2) ? spf_syn_klammer_zu(syntax, i + 2) + 1 : 0;
        }
        SPF_glied_t* g = spf_syn_glied(syntax, 0);
        if (i <= auf || i < fremd_bis || i == zu || !spf_syn_ist_lücke(syntax))
        {
            if (i > auf && i < zu)
            {
                bis_feld_zgr_hinzufügen(speicher, &glieder, g);
            }
            w32 ist_wort = i == anfang + 1 && g->im_code == NULL;
            spf_syn_glied_ausblenden(syntax, g);
            if (ist_wort)
            {
                g->im_code->art = SPF_GLIED_BEZEICHNER;
                g->im_code->text = bis_text("Code");
            }
            continue;
        }

        SYN_code_lücke_t lücke = {0};
        spf_syn_glied_ausblenden(syntax, g);
        spf_syn_glied_ausblenden(syntax, spf_syn_glied(syntax, 1));
        if (!spf_syn_lücke_einlesen(speicher, syntax, &lücke) || syntax->glied_index > zu)
        {
            gut = false;
            break;
        }
        i = syntax->glied_index - 1;
        spf_syn_glied_ausblenden(syntax, spf_syn_glied(syntax, -1));

        char name[32];
        snprintf(name, sizeof(name), "Lücke%d", bis_feld_anzahl(code->lücken) + 1);
        char* kopie = speicher->Anfordern(speicher, (g64)strlen(name) + 1);
        strcpy(kopie, name);
        SPF_glied_t platzhalter = spf_glied_mit_text(g->id, SPF_GLIED_BEZEICHNER, lücke.spanne, bis_text(kopie));
        bis_feld_zgr_hinzufügen(speicher, &glieder, &platzhalter);
        bis_feld_zgr_hinzufügen(speicher, &code->lücken, &lücke);
    }

    const SPF_glied_t* klammer_auf = bis_feld_zgr_element(syntax->glieder, auf);
    const SPF_glied_t* klammer_zu = bis_feld_zgr_element(syntax->glieder, zu);
    SPF_glied_t ende = spf_glied_mit_text(klammer_zu->id, SPF_GLIED_ENDE, klammer_zu->spanne, bis_text(""));
    bis_feld_zgr_hinzufügen(speicher, &glieder, &ende);
    syntax->glied_index = zu + 1;
    if (!gut || !spf_syn_code_prüfen(speicher, syntax, glieder, code))
    {
        return ungültig;
    }
    spf_syn_code_zerteilen(speicher, code, glieder, klammer_auf, klammer_zu);
    return syn_ausdruck_code(speicher, spf_spanne_bereich(raute->spanne, klammer_zu->spanne), code);
}

// `#(…)` außerhalb von `#code` oder `#code { … }`, als Wert eines Blocks: `wenn b { #code { 1 } } sonst { … }`
static SYN_knoten_t*
spf_syn_code_anweisung_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SYN_knoten_t* knoten = spf_syn_ausdruck_einlesen(speicher, syntax);
    if (knoten->art != AST_KNOTEN_AUSDRUCK_UNGÜLTIG)
    {
        return syn_anweisung_ausdruck(speicher, knoten->spanne, knoten);
    }
    if (!spf_syn_passt(syntax, SPF_GLIED_PUNKT) && !spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0)
        && !spf_syn_dateiende(syntax))
    {
        spf_syn_synchronisieren(syntax);
    }
    return syn_anweisung_ungültig(speicher, knoten->spanne);
}

// --- Knoten von Code (k/code-generation.md, Abschnitt 3.3) ---

static BIS_text_t
spf_syn_erster_fehler(BIS_feld_t meldungen, BIS_text_t sonst)
{
    for (g32 i = 0; i < bis_feld_anzahl(meldungen); ++i)
    {
        const SPF_meldung_t* m = bis_feld_zgr_element(meldungen, i);
        if (m->fehler->schwere == SPF_DIAGNOSTIK_SCHWERE_FEHLER)
        {
            return m->fehler->text;
        }
    }
    return sonst;
}

w32
spf_syn_code_lesen(
    SPF_schöpfer_t* schöpfer, SPF_lexer_t* lexer, BIS_Feld(SYN_knoten_t)* gelesen, w32* ist_liste, BIS_text_t* meldung)
{
    BIS_speicher_t* speicher = schöpfer->pspeicher;
    BIS_text_t text = lexer->inhalt;
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);
    *ist_liste = text.größe == 0 || text.daten[text.größe - 1] == '\n';
    BIS_feld_t meldungen = lexer->diagnostik.meldungen;
    for (g32 versuch = *ist_liste ? SPF_CODE_ALS_LISTE : SPF_CODE_ALS_AUSDRUCK;
         !spf_diagnostik_hat_fehler(lexer->diagnostik) && versuch <= SPF_CODE_ALS_LISTE; ++versuch)
    {
        // Ein Ausdruck hat keinen Zeilenumbruch am Ende. Was weder Ausdruck noch Typ ist, meldet der erste Versuch
        if (versuch == SPF_CODE_ALS_LISTE && !*ist_liste)
        {
            break;
        }
        SPF_syntax_t* syntax = spf_syntax(schöpfer, lexer->quelle, glieder);
        syntax->code_tiefe = 1;
        syntax->nachlesen = true;
        if (spf_syn_code_lesen_als(speicher, syntax, versuch, gelesen))
        {
            return true;
        }
        if (versuch != SPF_CODE_ALS_TYP)
        {
            meldungen = syntax->diagnostik.meldungen;
        }
    }
    *meldung = spf_syn_erster_fehler(meldungen, bis_text("Hinter dem Ausdruck steht noch etwas"));
    return false;
}

SYN_knoten_t*
spf_syn_routine_rumpf(const SYN_knoten_t* dekl)
{
    if (dekl != NULL && dekl->art == AST_KNOTEN_ANWEISUNG_DEKLARATION)
    {
        dekl = dekl->anweisung->deklaration.deklaration;
    }
    if (dekl == NULL || dekl->art != AST_KNOTEN_DEKLARATION_ROUTINE)
    {
        return NULL;
    }
    const SYN_knoten_t* routine = dekl->deklaration->routine.ausdruck;
    SYN_knoten_t* rumpf = routine != NULL && routine->ausdruck != NULL ? routine->ausdruck->routine.rumpf : NULL;
    return Anweisung_Gültig(rumpf) && rumpf->spanne.von.versatz > dekl->spanne.von.versatz ? rumpf : NULL;
}

SYN_knoten_t*
spf_syn_deklaration_nachlesen(
    SPF_schöpfer_t* schöpfer, SPF_lexer_t* lexer, g32 versatz, BIS_text_t* meldung)
{
    BIS_speicher_t* speicher = schöpfer->pspeicher;
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, versatz);
    BIS_Feld(SYN_knoten_t) gelesen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    BIS_feld_t meldungen = lexer->diagnostik.meldungen;
    if (!spf_diagnostik_hat_fehler(lexer->diagnostik))
    {
        SPF_syntax_t* syntax = spf_syntax(schöpfer, lexer->quelle, glieder);
        syntax->nachlesen = true;
        spf_syn_element_einlesen(speicher, syntax, &gelesen, true);
        if (bis_feld_anzahl(gelesen) == 1 && !spf_diagnostik_hat_fehler(syntax->diagnostik))
        {
            return bis_feld_zgr_element(gelesen, 0);
        }
        meldungen = syntax->diagnostik.meldungen;
    }
    *meldung = spf_syn_erster_fehler(meldungen, bis_text("Dort steht keine Deklaration"));
    return NULL;
}

// Ist das nächste Zeichen ab `i`, das zu keinem Kommentar gehört, ein '.'?
static w32
spf_syn_folgt_punkt(BIS_text_t quelle, g64 i)
{
    while (i < quelle.größe)
    {
        if (spf_syn_ist_leerraum(quelle.daten[i]))
        {
            i += 1;
        }
        else if (i + 1 < quelle.größe && quelle.daten[i] == '#' && quelle.daten[i + 1] == '#')
        {
            w32 block = i + 2 < quelle.größe && quelle.daten[i + 2] == '(';
            i += 2;
            while (i < quelle.größe && (block ? i + 2 < quelle.größe && memcmp(quelle.daten + i, "##)", 3) != 0
                                              : quelle.daten[i] != '\n'))
            {
                i += 1;
            }
            i += block ? 3 : 0;
        }
        else
        {
            return quelle.daten[i] == '.';
        }
    }
    return false;
}

static BIS_text_t
spf_syn_code_verbinden(BIS_speicher_t* speicher, BIS_text_t links, const char* mitte, BIS_text_t rechts)
{
    g64 breite = (g64)strlen(mitte);
    char* daten = speicher->Anfordern(speicher, links.größe + breite + rechts.größe + 1);
    if (links.größe > 0) memcpy(daten, links.daten, (size_t)links.größe);
    memcpy(daten + links.größe, mitte, (size_t)breite);
    if (rechts.größe > 0) memcpy(daten + links.größe + breite, rechts.daten, (size_t)rechts.größe);
    daten[links.größe + breite + rechts.größe] = '\0';
    return spf_syn_code_ausschnitt((BIS_text_t){ .daten = daten }, 0, (g32)(links.größe + breite + rechts.größe));
}

// `#wenn`, `#annahme` oder `#einfügen` als ganzes Element: Seine Glieder merken sich nur die Bedingung
static BIS_text_t
spf_syn_bedingt_quelltext(const SYN_knoten_t* knoten)
{
    BIS_feld_t glieder = knoten->herkunft->glieder;
    g32 ende = knoten->anweisung->bedingt.sonst_ende > 0 ? knoten->anweisung->bedingt.sonst_ende : knoten->anweisung->bedingt.dann_ende;
    if (ende == 0) // bis zum '.', bei `#annahme` steht davor die Meldung
    {
        ende = knoten->glied_ende;
        while (ende < bis_feld_anzahl(glieder)
            && ((const SPF_glied_t*)bis_feld_zgr_element(glieder, ende++))->art == SPF_GLIED_TEXT)
        {
        }
    }
    const SPF_glied_t* letztes = bis_feld_zgr_element(glieder, ende - 1);
    return spf_syn_code_ausschnitt(
        spf_stelle_text(&knoten->spanne.von), knoten->spanne.von.versatz, letztes->spanne.bis.versatz);
}

BIS_text_t
spf_syn_knoten_code(BIS_speicher_t* speicher, SYN_knoten_t* knoten, SYN_knoten_t* eltern, SYN_kontext_e kontext)
{
    BIS_text_t text = syn_knoten_quelltext(knoten);
    // Ein letztes `sonst { … }` steht im Baum als `wenn wahr { … }`
    if (knoten->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER && bis_text_ist_gleich(text, bis_text(SCHLÜSSELWORT_SONST)))
    {
        return knoten->ausdruck->bezeichner.wert;
    }
    if (knoten->art == AST_KNOTEN_ANWEISUNG_WENN
        && bis_text_ist_gleich(syn_knoten_quelltext(knoten->anweisung->wenn.bedingung), bis_text(SCHLÜSSELWORT_SONST)))
    {
        return spf_syn_knoten_code(speicher, knoten->anweisung->wenn.rumpf, knoten, SYN_KONTEXT_ANWEISUNG_BLOCK);
    }
    // Der Empfänger `*ego` ist zugleich sein Typ
    BIS_text_t ego = bis_text(SCHLÜSSELWORT_EGO);
    BIS_text_t ego_typ = bis_text(SCHLÜSSELWORT_EGO_TYP);
    if (knoten->kategorie == AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG && bis_text_ist_gleich(text, ego))
    {
        return ego_typ;
    }
    if (knoten->kategorie == AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG
        && bis_text_ist_gleich(text, spf_syn_code_verbinden(speicher, bis_text("*"), "", ego)))
    {
        return spf_syn_code_verbinden(speicher, bis_text("*"), "", ego_typ);
    }
    if (knoten->kategorie == AST_KNOTEN_KATEGORIE_AUSDRUCK || knoten->kategorie == AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG)
    {
        return text;
    }
    BIS_text_t leer = bis_text("");
    BIS_text_t quelle = spf_stelle_text(&knoten->spanne.von);
    g32 von = knoten->spanne.von.versatz;
    SYN_knoten_t* dekl = knoten->kategorie == AST_KNOTEN_KATEGORIE_DEKLARATION ? knoten
        : knoten->art == AST_KNOTEN_ANWEISUNG_DEKLARATION ? knoten->anweisung->deklaration.deklaration : NULL;
    if (kontext == SYN_KONTEXT_PARAMETER && dekl != NULL && bis_feld_anzahl(dekl->deklaration->namen) == 1)
    {
        // `a, b | T` sind zwei Parameter mit einem gemeinsamen Typ, `*ego` steht für `ego | *Ego`
        text = syn_knoten_quelltext(bis_feld_zgr_element(dekl->deklaration->namen, 0));
        SYN_knoten_t* spez = dekl->deklaration->spezifizierung;
        BIS_text_t typ = spez != NULL ? spf_syn_knoten_code(speicher, spez, knoten, SYN_KONTEXT_SPEZIFIZIERUNG) : leer;
        const SYN_knoten_t* init = dekl->deklaration->initialisierung;
        BIS_text_t standard = init == NULL || init->art == AST_KNOTEN_AUSDRUCK_UNGÜLTIG ? leer : syn_knoten_quelltext(init);
        text = typ.größe > 0 ? spf_syn_code_verbinden(speicher, text, " | ", typ) : text;
        text = standard.größe > 0
            ? spf_syn_code_verbinden(speicher, text, typ.größe > 0 ? " = " : " |= ", standard) : text;
        text = spf_syn_code_verbinden(speicher, text, ".", leer);
    }
    else
    {
        // Elemente einer Liste kennen ihre Glieder samt dem '.' am Ende
        const SYN_knoten_t* stelle = knoten->herkunft == NULL && eltern != NULL
            && eltern->art == AST_KNOTEN_ANWEISUNG_DEKLARATION ? eltern : knoten;
        BIS_text_t kopf = leer;
        w32 aus_gliedern = stelle->herkunft != NULL && stelle->glied_ende > stelle->glied_anfang
            && stelle->glied_ende <= bis_feld_anzahl(stelle->herkunft->glieder);
        if (aus_gliedern && knoten->art == AST_KNOTEN_ANWEISUNG_BEDINGT)
        {
            text = spf_syn_bedingt_quelltext(knoten);
        }
        else if (aus_gliedern)
        {
            const SPF_glied_t* g = bis_feld_zgr_element(stelle->herkunft->glieder, stelle->glied_anfang);
            const SPF_glied_t* bis = bis_feld_zgr_element(stelle->herkunft->glieder, stelle->glied_ende - 1);
            const SPF_glied_t* auf = g;
            for (g32 i = stelle->glied_anfang; i < stelle->glied_ende && auf->art != SPF_GLIED_GKLAMMER_AUF; ++i)
            {
                auf = bis_feld_zgr_element(stelle->herkunft->glieder, i);
            }
            if (g->art == SPF_GLIED_BEZEICHNER && bis_text_ist_gleich(g->text, bis_text(SCHLÜSSELWORT_FREMD))
                && auf->art == SPF_GLIED_GKLAMMER_AUF && auf->spanne.von.versatz < von)
            {
                // Von den Mitgliedern eines `fremd`-Blocks reicht jedes über den ganzen Block
                kopf = spf_syn_code_ausschnitt(spf_stelle_text(&g->spanne.von), g->spanne.von.versatz, auf->spanne.bis.versatz);
            }
            else
            {
                quelle = spf_stelle_text(&g->spanne.von);
                von = g->spanne.von.versatz;
                text = spf_syn_code_ausschnitt(quelle, von, bis->spanne.bis.versatz);
            }
        }
        char ende = text.größe > 0 ? text.daten[text.größe - 1] : '.';
        if (ende != '.')
        {
            w32 punkt = spf_syn_folgt_punkt(quelle, von + text.größe);
            if (!punkt && knoten->art == AST_KNOTEN_ANWEISUNG_AUSDRUCK)
            {
                return text; // der Wert eines Blocks: `{ 3 }`
            }
            text = punkt || ende != '}' ? spf_syn_code_verbinden(speicher, text, ".", leer) : text;
        }
        if (kopf.größe > 0)
        {
            text = spf_syn_code_verbinden(speicher, spf_syn_code_verbinden(speicher, kopf, " ", text), " }", leer);
        }
    }

    for (g32 i = dekl != NULL ? bis_feld_anzahl(dekl->deklaration->marken) - 1 : -1; i >= 0; --i)
    {
        const SYN_marke_t* m = bis_feld_zgr_element(dekl->deklaration->marken, i);
        if (m->spanne.von.versatz < von || kontext == SYN_KONTEXT_PARAMETER)
        {
            text = spf_syn_code_verbinden(
                speicher, spf_syn_code_verbinden(speicher, bis_text("#marke "), "", m->wert), " ", text);
        }
    }
    w32 ist_lokal = dekl != NULL ? dekl->deklaration->ist_lokal
        : knoten->art == AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG && knoten->anweisung->mehrfach_bindung.ist_lokal;
    return spf_syn_code_verbinden(
        speicher, ist_lokal ? spf_syn_code_verbinden(speicher, bis_text("#lokal "), "", text) : text, "\n", leer);
}
