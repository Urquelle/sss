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

// Die Namen in `#code` gelten erst an der Einfügestelle: spf/bedingt.c sieht dort nur neutrale Glieder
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
    BIS_Feld(SYN_platz_t) plätze = syn_kinder_sammeln(speicher, knoten);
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

// Liest die Glieder des Inhalts und meldet Fehler in `syntax`; `unwahr`, wenn es welche gibt
static w32
spf_syn_code_prüfen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SPF_glied_t) glieder, SYN_code_t* code)
{
    g32 anzahl = bis_feld_anzahl(glieder) - 1; // ohne das Dateiende
    w32 mit_punkt = anzahl == 0
        || ((SPF_glied_t*)bis_feld_zgr_element(glieder, anzahl - 1))->art == SPF_GLIED_PUNKT;
    enum { ALS_AUSDRUCK, ALS_TYP, ALS_LISTE };
    for (g32 versuch = mit_punkt ? ALS_LISTE : ALS_AUSDRUCK; versuch <= ALS_LISTE; ++versuch)
    {
        w32 als_liste = versuch == ALS_LISTE;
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

        BIS_Feld(SYN_knoten_t) gelesen = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
        if (!als_liste)
        {
            bis_feld_zgr_hinzufügen(speicher, &gelesen, versuch == ALS_TYP
                ? spf_syn_spezifizierung_einlesen(speicher, innen) : spf_syn_ausdruck_einlesen(speicher, innen));
        }
        while (als_liste && !spf_syn_dateiende(innen))
        {
            spf_syn_element_einlesen(speicher, innen, &gelesen, true);
        }
        w32 fehler = spf_diagnostik_hat_fehler(innen->diagnostik);
        if (!als_liste && (fehler || !spf_syn_dateiende(innen)))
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
    BIS_text_t quelle = auf->spanne.von.text;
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
            spf_syn_glied_ausblenden(syntax, g);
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
