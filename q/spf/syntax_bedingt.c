// Bedingte Übersetzung (k/conditional-compilation.md): `#wenn`, `sonst #wenn`, `#fehler`, `#annahme`; dazu
// `#einfügen` (k/code-generation.md), das denselben Knoten benutzt und in denselben Runden drankommt.
// Wird von syntax.c eingebunden.
//
// Der Parser entscheidet nichts: er legt eigene Knoten an und trägt sie in die Auflösung der
// Übersetzungseinheit ein. spf/bedingt.c wertet die Bedingungen aus, spf_syn_bedingt_flachlegen
// ersetzt entschiedene `#wenn` durch den gewählten Zweig.

static void
spf_syn_bedingt_melden(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_spanne_t spanne, BIS_text_t nachricht)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, nachricht, SPF_FEHLER_KENNUNG_BEDINGT_FEHLER);
    spf_diagnostik_melden_fehler(speicher, &syntax->diagnostik, spanne, fehler);
}

// Steht an der aktuellen Stelle `#wort`?
static w32
spf_syn_ist_direktive(SPF_syntax_t* syntax, const char* wort)
{
    return spf_syn_ist(syntax, SPF_GLIED_RAUTE, 0)
        && spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1)
        && bis_text_ist_gleich(spf_syn_glied(syntax, 1)->text, bis_text((char*)wort));
}

static w32
spf_syn_ist_parameter_direktive(SPF_syntax_t* syntax)
{
    return spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_PARAMETER)
        || spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_PROGRAMMPARAMETER);
}

static void
spf_syn_herkunft_setzen(SPF_syntax_t* syntax, SYN_knoten_t* knoten, g32 anfang)
{
    knoten->herkunft = syntax;
    knoten->glied_anfang = anfang;
    knoten->glied_ende = syntax->glied_index;
}

static void spf_syn_element_einlesen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_knoten_t*)* liste, w32 dateiebene);

// `{ … }` eines Zweigs
static void
spf_syn_zweig_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_feld_t* liste, SPF_liste_e art)
{
    if (!spf_syn_passt(syntax, SPF_GLIED_GKLAMMER_AUF))
    {
        spf_syn_bedingt_melden(speicher, syntax, spf_syn_glied(syntax, 0)->spanne,
            bis_text("Nach der Bedingung von #wenn bzw. nach 'sonst' steht '{'."));
        return;
    }

    syntax->bedingt_tiefe += 1;
    if (art == SPF_LISTE_ANWEISUNGEN || art == SPF_LISTE_DATEI)
    {
        while (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
        {
            spf_syn_element_einlesen(speicher, syntax, liste, art == SPF_LISTE_DATEI);
        }
    }
    else
    {
        while (spf_syn_listen_element(speicher, syntax, liste, art))
        {
        }
    }
    syntax->bedingt_tiefe -= 1;

    spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_ZU);
}

// `#wenn` und `#fehler` stehen in einer `variante` als eigener Eintrag
static void
spf_syn_bedingt_anfügen(
    BIS_speicher_t* speicher, BIS_feld_t* liste, SPF_liste_e art, SYN_knoten_t* knoten)
{
    if (art == SPF_LISTE_VARIANTE)
    {
        SYN_variante_eintrag_t* eintrag =
            syn_variante_eintrag(speicher, knoten->spanne, bis_text(""), SYN_VARIANTE_EINTRAG_BEDINGT);
        eintrag->bedingt = knoten;
        bis_feld_zgr_hinzufügen(speicher, liste, eintrag);
        return;
    }
    bis_feld_zgr_hinzufügen(speicher, liste, knoten);
}

// `anfang_glieder`: 2 für `#wenn`, 1 für ein (fehlerhaftes) `wenn` ohne '#'
static SYN_knoten_t*
spf_syn_bedingt_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, g32 art, g32 anfang_glieder)
{
    SPF_glied_t* anfang = spf_syn_glied(syntax, 0);
    if (!spf_syn_tiefe_betreten(speicher, syntax))
    {
        return syn_anweisung_ungültig(speicher, anfang->spanne);
    }
    spf_syn_weiter(syntax, anfang_glieder);

    g32 bedingung_anfang = syntax->glied_index;
    syntax->in_bedingung += 1;
    SYN_knoten_t* bedingung = spf_syn_ausdruck_einlesen(speicher, syntax);
    syntax->in_bedingung -= 1;

    SYN_knoten_t* erg = syn_anweisung_bedingt(speicher, spf_spanne_bereich(anfang->spanne, bedingung->spanne));
    spf_syn_herkunft_setzen(syntax, erg, bedingung_anfang);
    erg->anweisung->bedingt.bedingung = bedingung;
    erg->anweisung->bedingt.varianten = art == SPF_LISTE_VARIANTE;
    if (art == SPF_LISTE_VARIANTE)
    {
        // Listen speichern ihre Elemente als Kopie: hier sind es Einträge, keine Knoten
        erg->anweisung->bedingt.dann = bis_feld_zgr(speicher, sizeof(SYN_variante_eintrag_t));
        erg->anweisung->bedingt.sonst = bis_feld_zgr(speicher, sizeof(SYN_variante_eintrag_t));
    }

    // Eingetragen wird vor den Zweigen: äußere `#wenn` stehen in der Liste vor den inneren
    if (!syntax->nachlesen)
    {
        spf_auflösung_bedingt_merken(speicher, syntax, erg);
    }
    else
    {
        spf_auflösung_entscheidung_übernehmen(syntax, erg);
    }

    erg->anweisung->bedingt.dann_anfang = syntax->glied_index;
    spf_syn_zweig_einlesen(speicher, syntax, &erg->anweisung->bedingt.dann, (SPF_liste_e)art);
    erg->anweisung->bedingt.dann_ende = syntax->glied_index;

    if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_SONST, 0))
    {
        spf_syn_weiter(syntax, 1);
        erg->anweisung->bedingt.sonst_anfang = syntax->glied_index;
        w32 ohne_raute = spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_WENN, 0);
        if (ohne_raute)
        {
            spf_syn_bedingt_melden(speicher, syntax, spf_syn_glied(syntax, 0)->spanne,
                bis_text("Eine Kette wird mit 'sonst #wenn' geschrieben."));
        }

        if (ohne_raute || spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_WENN))
        {
            syntax->bedingt_tiefe += 1;
            SYN_knoten_t* weiteres = spf_syn_bedingt_einlesen(speicher, syntax, art, ohne_raute ? 1 : 2);
            syntax->bedingt_tiefe -= 1;
            spf_syn_bedingt_anfügen(speicher, &erg->anweisung->bedingt.sonst, (SPF_liste_e)art, weiteres);
        }
        else
        {
            spf_syn_zweig_einlesen(speicher, syntax, &erg->anweisung->bedingt.sonst, (SPF_liste_e)art);
        }
        erg->anweisung->bedingt.sonst_ende = syntax->glied_index;
    }

    spf_syn_tiefe_verlassen(syntax);
    return erg;
}

// `#fehler »Meldung«`: außerhalb von `#wenn` sofort gemeldet, sonst erst mit dem gewählten Zweig
static void
spf_syn_fehler_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_knoten_t*)* liste, g32 art)
{
    SPF_glied_t* raute = spf_syn_weiter(syntax, 2);
    if (!spf_syn_ist(syntax, SPF_GLIED_TEXT, 0))
    {
        spf_syn_bedingt_melden(speicher, syntax, raute->spanne, bis_text("Erwartet wird '#fehler »Meldung«'."));
        return;
    }
    SPF_glied_t* text = spf_syn_weiter(syntax, 1);
    spf_syn_passt(syntax, SPF_GLIED_PUNKT);

    if (syntax->bedingt_tiefe == 0)
    {
        if (!syntax->nachlesen)
        {
            spf_syn_bedingt_melden(speicher, syntax, spf_spanne_bereich(raute->spanne, text->spanne), text->text);
        }
        return;
    }
    if (liste != NULL)
    {
        SYN_knoten_t* erg = syn_anweisung_fehler(speicher, spf_spanne_bereich(raute->spanne, text->spanne));
        erg->anweisung->fehler.meldung = text->text;
        spf_syn_bedingt_anfügen(speicher, liste, (SPF_liste_e)art, erg);
    }
}

// `#annahme bedingung »Meldung«.` steht für `#wenn bedingung { } sonst { #fehler »Meldung« }`; die Meldung
// darf fehlen. `im_vertrag`: Entschieden wird erst je `impl`, die Auflösung kennt den Knoten nicht.
static SYN_knoten_t*
spf_syn_annahme_direktive_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, g32 art, w32 im_vertrag)
{
    SPF_glied_t* raute = spf_syn_weiter(syntax, 2);
    g32 bedingung_anfang = syntax->glied_index;
    syntax->in_bedingung += 1;
    SYN_knoten_t* bedingung = spf_syn_ausdruck_einlesen(speicher, syntax);
    syntax->in_bedingung -= 1;

    SPF_spanne_t spanne = spf_spanne_bereich(raute->spanne, bedingung->spanne);
    SYN_knoten_t* erg = syn_anweisung_bedingt(speicher, spanne);
    spf_syn_herkunft_setzen(syntax, erg, bedingung_anfang);
    erg->anweisung->bedingt.bedingung = bedingung;
    erg->anweisung->bedingt.ist_annahme = true;
    erg->anweisung->bedingt.varianten = art == SPF_LISTE_VARIANTE;
    if (art == SPF_LISTE_VARIANTE)
    {
        erg->anweisung->bedingt.dann = bis_feld_zgr(speicher, sizeof(SYN_variante_eintrag_t));
        erg->anweisung->bedingt.sonst = bis_feld_zgr(speicher, sizeof(SYN_variante_eintrag_t));
    }

    BIS_text_t meldung = bis_text("Die Annahme ist nicht erfüllt.");
    if (spf_syn_ist(syntax, SPF_GLIED_TEXT, 0))
    {
        meldung = spf_syn_weiter(syntax, 1)->text;
    }
    spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
    SYN_knoten_t* fehler = syn_anweisung_fehler(speicher, spanne);
    fehler->anweisung->fehler.meldung = meldung;
    spf_syn_bedingt_anfügen(speicher, &erg->anweisung->bedingt.sonst, (SPF_liste_e)art, fehler);

    if (im_vertrag)
    {
        erg->anweisung->bedingt.abhängig = true;
    }
    else if (!syntax->nachlesen)
    {
        spf_auflösung_bedingt_merken(speicher, syntax, erg);
    }
    else
    {
        spf_auflösung_entscheidung_übernehmen(syntax, erg);
    }
    return erg;
}

static void spf_syn_herkunft_block(SPF_syntax_t* syntax, BIS_Feld(SYN_knoten_t*) liste, g32 ab, g32 anfang, g32 ende);
static void spf_syn_lokal_vermerken(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SYN_knoten_t* knoten);

// --- `#einfügen` (k/code-generation.md) -----------------------------------------------------------

BIS_text_t
spf_syn_quelle_ursprung(const SPF_syntax_t* syntax)
{
    while (syntax->einfügung != NULL)
    {
        syntax = syntax->einfügung->knoten->herkunft;
    }
    return syntax->quelle;
}

// `#einfügen Text`: Der Ausdruck wird ausgewertet wie die Bedingung eines `#wenn`, sein Text danach an dieser Stelle
// gelesen. Als Element einer Liste endet es mit einem Punkt
static SYN_knoten_t*
spf_syn_einfügen_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, g32 art)
{
    SPF_glied_t* raute = spf_syn_weiter(syntax, 2);
    g32 anfang = syntax->glied_index;
    g32 in_bedingung = syntax->in_bedingung;
    syntax->in_bedingung = 0;
    SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
    syntax->in_bedingung = in_bedingung;
    SYN_knoten_t* erg = syn_anweisung_bedingt(speicher, spf_spanne_bereich(raute->spanne, ausdruck->spanne));
    spf_syn_herkunft_setzen(syntax, erg, anfang);
    erg->anweisung->bedingt.bedingung = ausdruck;
    erg->anweisung->bedingt.varianten = art == SPF_LISTE_VARIANTE;
    if (art != SPF_LISTE_AUSDRUCK)
    {
        spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
    }

    SPF_einfügung_t* e = speicher->Anfordern(speicher, sizeof(SPF_einfügung_t));
    *e = (SPF_einfügung_t){
        .knoten = erg,
        .art = art,
        .fremd_bibliothek = syntax->fremd_bibliothek,
        .fremd_bibliothek_spanne = syntax->fremd_bibliothek_spanne,
        .fremd_bereich = syntax->fremd_bereich,
        .hat_block_parameter = syntax->block_parameter != NULL,
        .export_sperre = syntax->export_sperre,
        .in_vertrag = syntax->in_vertrag,
        .in_bedingung = in_bedingung,
        .rekursion_tiefe = syntax->rekursion_tiefe,
    };
    if (e->hat_block_parameter)
    {
        e->block_parameter = *syntax->block_parameter;
    }
    erg->anweisung->bedingt.einfügung = e;

    if (!syntax->nachlesen)
    {
        spf_auflösung_bedingt_merken(speicher, syntax, erg);
        return erg;
    }
    spf_auflösung_entscheidung_übernehmen(syntax, erg);
    if (erg->anweisung->bedingt.entschieden && e->syntax != NULL)
    {
        spf_syn_einfügung_einlesen(speicher, erg, true);
    }
    return erg;
}

// In einem Ausdruck. Das Ergebnis zählt, als stünde es in Klammern, und ist darum ein Klammerknoten; sein Inhalt fehlt,
// bis die Auflösung (bedingt.c) oder die Semantik je Ausprägung den Text kennt
static SYN_knoten_t*
spf_syn_einfügen_ausdruck_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SYN_knoten_t* einfügung = spf_syn_einfügen_einlesen(speicher, syntax, SPF_LISTE_AUSDRUCK);
    SYN_knoten_t* offen = syn_ausdruck_ungültig(speicher, einfügung->spanne);
    offen->fehler_gemeldet = true;
    SYN_knoten_t* erg = syn_ausdruck_klammer(speicher, einfügung->spanne, offen);
    erg->ausdruck->klammer.einfügung = einfügung;
    einfügung->anweisung->bedingt.einfügung->klammer = erg;
    if (bis_feld_anzahl(einfügung->anweisung->bedingt.dann) > 0)
    {
        erg->ausdruck->klammer.ausdruck = bis_feld_zgr_element(einfügung->anweisung->bedingt.dann, 0);
    }
    syntax->schöpfer->einfügen_im_ausdruck = true;
    return erg;
}

// Der ganze Text ist ein Ausdruck; sonst bleibt `liste` leer und der Fehler ist gemeldet
static void
spf_syn_eingefügten_ausdruck_einlesen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, SYN_knoten_t* knoten, BIS_feld_t* liste)
{
    SPF_einfügung_t* e = knoten->anweisung->bedingt.einfügung;
    if (spf_syn_dateiende(syntax))
    {
        spf_syn_bedingt_melden(speicher, syntax, knoten->spanne,
            bis_text("Hier erwartet #einfügen genau einen Ausdruck, der Text ist aber leer."));
        return;
    }
    syntax->in_bedingung = e->in_bedingung;
    syntax->rekursion_tiefe = e->rekursion_tiefe;
    syntax->operator_tiefe = 0;
    g32 gemeldet = bis_feld_anzahl(syntax->diagnostik.meldungen);
    SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
    if (!spf_syn_dateiende(syntax))
    {
        if (bis_feld_anzahl(syntax->diagnostik.meldungen) == gemeldet)
        {
            spf_syn_bedingt_melden(speicher, syntax, spf_syn_glied(syntax, 0)->spanne, bis_text(
                "Mehr als ein Ausdruck: Wo ein Ausdruck steht, fügt #einfügen genau einen ein, ohne Punkt am Ende."));
        }
        return;
    }
    const SPF_einfügung_t* außen = knoten->herkunft->einfügung;
    e->operatoren = syntax->operator_tiefe
        + (außen != NULL && außen->art == SPF_LISTE_AUSDRUCK ? außen->operatoren : 0);
    if (e->operatoren > SPF_SYNTAX_MAX_OPERATOREN)
    {
        spf_syn_operatoren_melden(speicher, syntax, ausdruck->spanne);
        return;
    }
    if (ausdruck->art != AST_KNOTEN_AUSDRUCK_UNGÜLTIG)
    {
        bis_feld_zgr_hinzufügen(speicher, liste, ausdruck);
    }
}

void
spf_syn_einfügung_einlesen(BIS_speicher_t* speicher, SYN_knoten_t* knoten, w32 nachlesen)
{
    SPF_einfügung_t* e = knoten->anweisung->bedingt.einfügung;
    SPF_syntax_t* syntax = e->syntax;
    SPF_liste_e art = (SPF_liste_e)e->art;
    BIS_feld_t* liste = &knoten->anweisung->bedingt.dann;
    *liste = bis_feld_zgr(speicher, art == SPF_LISTE_VARIANTE ? sizeof(SYN_variante_eintrag_t) : sizeof(SYN_knoten_t));

    // Beim Nachlesen kann derselbe Text schon weiter außen gelesen werden
    SPF_syntax_t vorher = *syntax;
    syntax->glied_index = 0;
    syntax->bedingt_tiefe = 0;
    syntax->rekursion_tiefe = 0;
    syntax->nachlesen = nachlesen;
    syntax->fremd_bibliothek = e->fremd_bibliothek;
    syntax->fremd_bibliothek_spanne = e->fremd_bibliothek_spanne;
    syntax->fremd_bereich = e->fremd_bereich;
    syntax->block_parameter = e->hat_block_parameter ? &e->block_parameter : NULL;
    syntax->export_sperre = e->export_sperre;
    syntax->in_vertrag = e->in_vertrag;
    if (nachlesen)
    {
        syntax->diagnostik.meldungen = bis_feld_zgr(speicher, sizeof(SPF_meldung_t));
    }

    if (art == SPF_LISTE_AUSDRUCK)
    {
        spf_syn_eingefügten_ausdruck_einlesen(speicher, syntax, knoten, liste);
    }
    else if (art == SPF_LISTE_ANWEISUNGEN || art == SPF_LISTE_DATEI)
    {
        while (!spf_syn_dateiende(syntax))
        {
            spf_syn_element_einlesen(speicher, syntax, liste, art == SPF_LISTE_DATEI);
        }
    }
    else
    {
        while (spf_syn_listen_element(speicher, syntax, liste, art))
        {
        }
        if (!spf_syn_dateiende(syntax))
        {
            spf_syn_bedingt_melden(speicher, syntax, spf_syn_glied(syntax, 0)->spanne,
                bis_text("Diese '}' schließt nichts: Eingefügter Code endet in der Klammer, in der er steht."));
        }
    }
    if (e->block != NULL)
    {
        spf_syn_herkunft_block(e->block, *liste, 0, e->block_anfang, e->block_ende);
    }
    for (g32 i = 0; e->ist_lokal && i < bis_feld_anzahl(*liste); ++i)
    {
        spf_syn_lokal_vermerken(speicher, syntax, bis_feld_zgr_element(*liste, i));
    }

    if (nachlesen)
    {
        *syntax = vorher;
        return;
    }
    syntax->block_parameter = NULL;
}

// Die Mitglieder eines `fremd`-Blocks reichen für das erneute Einlesen bis zum Blockanfang zurück
static void
spf_syn_herkunft_block(SPF_syntax_t* syntax, BIS_Feld(SYN_knoten_t*) liste, g32 ab, g32 anfang, g32 ende)
{
    for (g32 i = ab; i < bis_feld_anzahl(liste); ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(liste, i);
        if (k->art == AST_KNOTEN_ANWEISUNG_BEDINGT)
        {
            if (k->anweisung->bedingt.einfügung != NULL)
            {
                k->anweisung->bedingt.einfügung->block = syntax;
                k->anweisung->bedingt.einfügung->block_anfang = anfang;
                k->anweisung->bedingt.einfügung->block_ende = ende;
            }
            spf_syn_herkunft_block(syntax, k->anweisung->bedingt.dann, 0, anfang, ende);
            spf_syn_herkunft_block(syntax, k->anweisung->bedingt.sonst, 0, anfang, ende);
        }
        else if (k->art != AST_KNOTEN_ANWEISUNG_FEHLER)
        {
            spf_syn_herkunft_setzen(syntax, k, anfang);
            k->glied_ende = ende;
        }
    }
}

// --- Modulparameter (k/module-parameters.md) -----------------------------------------------------

static void
spf_syn_parameter_melden(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_spanne_t spanne, const char* text)
{
    spf_diagnostik_melden_fehler(speicher, &syntax->diagnostik, spanne,
        spf_fehler(speicher, bis_text((char*)text), SPF_FEHLER_KENNUNG_MODULPARAMETER));
}

// Nach einem Fehler: bis zum ';' oder zur ')' der Liste
static void
spf_syn_parameter_überspringen(SPF_syntax_t* syntax)
{
    g32 tiefe = 0;
    while (!spf_syn_dateiende(syntax))
    {
        SPF_glied_art_e art = spf_syn_glied(syntax, 0)->art;
        if (tiefe == 0 && (art == SPF_GLIED_STRICHPUNKT || art == SPF_GLIED_RKLAMMER_ZU))
        {
            return;
        }
        if (art == SPF_GLIED_RKLAMMER_AUF || art == SPF_GLIED_GKLAMMER_AUF || art == SPF_GLIED_EKLAMMER_AUF)
        {
            tiefe += 1;
        }
        else if (art == SPF_GLIED_RKLAMMER_ZU || art == SPF_GLIED_GKLAMMER_ZU || art == SPF_GLIED_EKLAMMER_ZU)
        {
            tiefe -= 1;
        }
        spf_syn_weiter(syntax, 1);
    }
}

// `typ = Standard` oder `typ | Vertrag ∧ Vertrag = Standard` hinter `Name |`: ein Typ-Alias, den der
// Importeur setzen darf; NULL nach einem Fehler
static SYN_knoten_t*
spf_syn_typparameter_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_glied_t* name)
{
    spf_syn_weiter(syntax, 1); // 'typ'
    BIS_Feld(SYN_knoten_t*) schranken = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    if (spf_syn_passt(syntax, SPF_GLIED_BALKEN))
    {
        do
        {
            SYN_knoten_t* schranke = spf_syn_spezifizierung_einlesen(speicher, syntax);
            if (!Spezifizierung_Gültig(schranke))
            {
                return NULL; // gemeldet
            }
            bis_feld_zgr_hinzufügen(speicher, &schranken, schranke);
        }
        while (spf_syn_passt(syntax, SPF_GLIED_LUND));
    }
    g32 zuweisung = syntax->glied_index;
    if (!spf_syn_passt(syntax, SPF_GLIED_ZUWEISUNG))
    {
        spf_syn_parameter_melden(speicher, syntax, name->spanne,
            "Jeder Modulparameter braucht einen Standardwert: 'Name | typ = Typ'.");
        return NULL;
    }
    SYN_knoten_t* ziel = spf_syn_spezifizierung_einlesen(speicher, syntax);
    if (!Spezifizierung_Gültig(ziel))
    {
        return NULL;
    }

    BIS_Feld(Syn_Ausdruck) namen = bis_feld_zgr(speicher, sizeof(Syn_Ausdruck));
    bis_feld_zgr_hinzufügen(speicher, &namen, syn_ausdruck_bezeichner(speicher, name->spanne, name->text));
    SYN_knoten_t* dekl = syn_deklaration_typ_alias(
        speicher, spf_spanne_bereich(name->spanne, ziel->spanne), namen, ziel);
    dekl->deklaration->parameter_zuweisung = zuweisung;
    dekl->deklaration->parameter_schranken = schranken;
    return dekl;
}

// `Name | Typ = Standard`: eine Konstante mit Typ
static SYN_knoten_t*
spf_syn_wertparameter_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_glied_t* name)
{
    SYN_knoten_t* spezifizierung = spf_syn_spezifizierung_einlesen(speicher, syntax);
    g32 zuweisung = syntax->glied_index;
    if (!spf_syn_passt(syntax, SPF_GLIED_ZUWEISUNG))
    {
        spf_syn_parameter_melden(speicher, syntax, name->spanne,
            "Jeder Modulparameter braucht einen Standardwert: 'Name | Typ = Standard'.");
        return NULL;
    }
    SYN_knoten_t* ausdruck = spf_syn_ausdruck_einlesen(speicher, syntax);
    if (ausdruck->art != AST_KNOTEN_AUSDRUCK_AUSFÜHREN)
    {
        ausdruck = syn_ausdruck_ausführen(speicher, ausdruck->spanne, ausdruck);
    }

    BIS_Feld(Syn_Ausdruck) namen = bis_feld_zgr(speicher, sizeof(Syn_Ausdruck));
    bis_feld_zgr_hinzufügen(speicher, &namen, syn_ausdruck_bezeichner(speicher, name->spanne, name->text));
    SYN_knoten_t* dekl = syn_deklaration(
        speicher, AST_KNOTEN_DEKLARATION_KONSTANTE, spf_spanne_bereich(name->spanne, ausdruck->spanne),
        namen, spezifizierung, ausdruck);
    dekl->deklaration->parameter_zuweisung = zuweisung;
    return dekl;
}

// Ein Eintrag aus `#parameter (…)` oder `#programmparameter (…)`, auch mit `#lokal` davor; NULL nach einem Fehler
static SYN_knoten_t*
spf_syn_parameter_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, w32 programmweit)
{
    w32 ist_lokal = spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_LOKAL);
    if (ist_lokal)
    {
        spf_syn_weiter(syntax, 2);
    }
    g32 anfang_index = syntax->glied_index;
    SPF_glied_t* name = spf_syn_glied(syntax, 0);
    if (!spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 0) || !spf_syn_ist(syntax, SPF_GLIED_BALKEN, 1) ||
        spf_syn_ist(syntax, SPF_GLIED_BALKEN, 2))
    {
        spf_syn_parameter_melden(speicher, syntax, name->spanne, "Ein Modulparameter hat die Form 'Name | Typ = Standard'.");
        return NULL;
    }
    spf_syn_name_prüfen(speicher, syntax, name);
    spf_syn_weiter(syntax, 2);
    if (programmweit && spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_TYP, 0))
    {
        spf_syn_parameter_melden(speicher, syntax, name->spanne,
            "#programmparameter nimmt nur Konstanten auf; ein Typ steht in #parameter.");
        return NULL;
    }

    SYN_knoten_t* dekl = spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_TYP, 0)
        ? spf_syn_typparameter_einlesen(speicher, syntax, name)
        : spf_syn_wertparameter_einlesen(speicher, syntax, name);
    if (dekl == NULL)
    {
        return NULL;
    }
    dekl->deklaration->ist_parameter = true;
    dekl->deklaration->ist_programmweit = programmweit;
    dekl->deklaration->ist_lokal = ist_lokal;
    spf_syn_herkunft_setzen(syntax, dekl, anfang_index);
    spf_auflösung_konstante_merken(speicher, syntax, dekl);

    SYN_knoten_t* erg = syn_anweisung_deklaration(speicher, dekl->spanne, dekl);
    spf_syn_herkunft_setzen(syntax, erg, anfang_index);
    return erg;
}

// `#parameter (Name | Typ = Standard; …).` oder `#programmparameter (…).`: je Parameter eine eigene Anweisung.
// `liste` ist NULL, wo die Direktive nicht stehen darf
static void
spf_syn_parameter_liste_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_knoten_t*)* liste)
{
    w32 programmweit = spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_PROGRAMMPARAMETER);
    w32* schon_da = programmweit ? &syntax->hat_programmparameter : &syntax->hat_parameter;
    SPF_glied_t* raute = spf_syn_weiter(syntax, 2);
    if (liste == NULL || syntax->bedingt_tiefe > 0 || syntax->einfügung != NULL)
    {
        const char* grund = syntax->einfügung != NULL
            ? (programmweit ? "#programmparameter steht nicht in eingefügtem Code: Wer importiert, muss ihn vorher kennen."
                : "#parameter steht nicht in eingefügtem Code: Wer importiert, muss die Parameter vorher kennen.")
            : programmweit ? "#programmparameter steht nur auf Dateiebene und nicht in einem #wenn."
            : "#parameter steht nur auf Dateiebene und nicht in einem #wenn.";
        spf_syn_parameter_melden(speicher, syntax, raute->spanne, grund);
        liste = NULL;
    }
    else if (*schon_da)
    {
        spf_syn_parameter_melden(speicher, syntax, raute->spanne, programmweit
            ? "Eine Datei hat höchstens ein #programmparameter; alle Programmparameter stehen in einer Liste."
            : "Eine Datei hat höchstens ein #parameter; alle Parameter stehen in einer Liste.");
        liste = NULL;
    }
    *schon_da = *schon_da || liste != NULL;

    // Wo die Direktive nicht stehen darf, wird nur gelesen, um Folgefehler zu vermeiden
    w32 nachlesen = syntax->nachlesen;
    syntax->nachlesen = nachlesen || liste == NULL;
    spf_syn_erwarte(speicher, syntax, SPF_GLIED_RKLAMMER_AUF);
    while (!spf_syn_ist(syntax, SPF_GLIED_RKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
    {
        SYN_knoten_t* parameter = spf_syn_parameter_einlesen(speicher, syntax, programmweit);
        if (parameter == NULL)
        {
            spf_syn_parameter_überspringen(syntax);
        }
        else if (liste != NULL)
        {
            bis_feld_zgr_hinzufügen(speicher, liste, parameter);
            spf_schöpfer_syntax_knoten_erstellt(syntax->schöpfer, syntax->quelle, parameter);
        }
        if (!spf_syn_passt(syntax, SPF_GLIED_STRICHPUNKT))
        {
            break;
        }
    }
    spf_syn_erwarte(speicher, syntax, SPF_GLIED_RKLAMMER_ZU);
    spf_syn_erwarte(speicher, syntax, SPF_GLIED_PUNKT);
    syntax->nachlesen = nachlesen;
}

// `{ /Name = Wert; … }` hinter dem Dateinamen eines `#import`; NULL, wenn nichts übergeben wird
static SYN_knoten_t*
spf_syn_import_argumente_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_text_t dateiname)
{
    if (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, 0))
    {
        return NULL;
    }
    g32 anfang_index = syntax->glied_index;
    syntax->in_import_argumenten = true;
    SYN_knoten_t* erg = spf_syn_kompositum_ausdruck_einlesen(speicher, syntax);
    if (erg->art != AST_KNOTEN_AUSDRUCK_KOMPOSITUM || bis_feld_anzahl(erg->ausdruck->kompositum.eigenschaften) == 0)
    {
        return NULL;
    }
    spf_syn_herkunft_setzen(syntax, erg, anfang_index);

    BIS_feld_t argumente = erg->ausdruck->kompositum.eigenschaften;
    for (g32 i = 0; i < bis_feld_anzahl(argumente); ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(argumente, i);
        if (!e->ist_benamt)
        {
            spf_syn_parameter_melden(speicher, syntax, e->spanne,
                "Modulparameter werden mit Namen gesetzt: '#import \"…\" { /Name = Wert }'.");
            return NULL;
        }
        for (g32 j = 0; j < i; ++j)
        {
            SYN_ausdruck_kompositum_eigenschaft_t* davor = bis_feld_zgr_element(argumente, j);
            if (bis_text_ist_gleich(davor->name, e->name))
            {
                spf_syn_parameter_melden(speicher, syntax, e->spanne, "Dieser Modulparameter ist schon gesetzt.");
                return NULL;
            }
        }
    }
    spf_auflösung_import_merken(speicher, syntax, erg, dateiname);
    return erg;
}

// --- `#lokal` (k/module-parameters.md, Abschnitt 4) ------------------------------------------------

static void
spf_syn_lokal_melden(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_spanne_t spanne, const char* text)
{
    spf_diagnostik_melden_fehler(speicher, &syntax->diagnostik, spanne,
        spf_fehler(speicher, bis_text((char*)text), SPF_FEHLER_KENNUNG_LOKALER_NAME));
}

// Vermerkt `#lokal` an einer eingelesenen Anweisung, auch in beiden Zweigen eines `#wenn`
static void
spf_syn_lokal_vermerken(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SYN_knoten_t* knoten)
{
    const char* grund = "#lokal steht vor einer Deklaration mit Namen.";
    const char* import_grund = "Ein #import gilt immer nur im eigenen Modul; #lokal davor ist überflüssig und entfällt.";
    switch (knoten->art)
    {
        case AST_KNOTEN_ANWEISUNG_BEDINGT:
            if (knoten->anweisung->bedingt.einfügung != NULL)
            {
                knoten->anweisung->bedingt.einfügung->ist_lokal = true;
            }
            for (g32 i = 0; i < bis_feld_anzahl(knoten->anweisung->bedingt.dann); ++i)
            {
                spf_syn_lokal_vermerken(speicher, syntax, bis_feld_zgr_element(knoten->anweisung->bedingt.dann, i));
            }
            for (g32 i = 0; i < bis_feld_anzahl(knoten->anweisung->bedingt.sonst); ++i)
            {
                spf_syn_lokal_vermerken(speicher, syntax, bis_feld_zgr_element(knoten->anweisung->bedingt.sonst, i));
            }
            return;
        case AST_KNOTEN_ANWEISUNG_FEHLER:
        case AST_KNOTEN_ANWEISUNG_UNGÜLTIG: return;
        case AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG:
            knoten->anweisung->mehrfach_bindung.ist_lokal = true;
            return;
        case AST_KNOTEN_ANWEISUNG_DEKLARATION:
        {
            SYN_knoten_t* dekl = knoten->anweisung->deklaration.deklaration;
            if (dekl == NULL || dekl->art == AST_KNOTEN_DEKLARATION_UNGÜLTIG)
            {
                return;
            }
            if (dekl->art == AST_KNOTEN_DEKLARATION_IMPORT)
            {
                grund = import_grund;
                break;
            }
            if (dekl->art != AST_KNOTEN_DEKLARATION_IMPL && dekl->art != AST_KNOTEN_DEKLARATION_UMGEBUNG_FELD)
            {
                dekl->deklaration->ist_lokal = true;
                return;
            }
            grund = dekl->art == AST_KNOTEN_DEKLARATION_IMPL
                ? "Ein 'impl' kann nicht lokal sein; #lokal steht vor seinem Typ oder Vertrag."
                : "Ein Feld der Umgebung gilt im ganzen Programm und kann nicht lokal sein.";
        } break;
        case AST_KNOTEN_ANWEISUNG_IMPORT:
            grund = import_grund;
            break;
        case AST_KNOTEN_ANWEISUNG_LADE:
            grund = "#lade kann nicht lokal sein; #lokal steht in der geladenen Datei vor den einzelnen Namen.";
            break;
        default: break;
    }
    spf_syn_lokal_melden(speicher, syntax, knoten->spanne, grund);
}

// `#lokal Deklaration` oder `#lokal { … }`, ein Block ohne eigenen Bereich
static void
spf_syn_lokal_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_knoten_t*)* liste)
{
    spf_syn_weiter(syntax, 2);
    g32 vorher = bis_feld_anzahl(*liste);
    w32 block = spf_syn_passt(syntax, SPF_GLIED_GKLAMMER_AUF);
    do
    {
        if (block && spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0))
        {
            break;
        }
        if (spf_syn_ist_parameter_direktive(syntax))
        {
            spf_syn_lokal_melden(speicher, syntax, spf_syn_glied(syntax, 0)->spanne,
                "In einer Parameterliste steht #lokal vor dem einzelnen Namen: '#parameter (#lokal Name | Typ = Wert).'");
        }
        spf_syn_element_einlesen(speicher, syntax, liste, true);
    }
    while (block && !spf_syn_dateiende(syntax));
    if (block)
    {
        spf_syn_erwarte(speicher, syntax, SPF_GLIED_GKLAMMER_ZU);
    }
    for (g32 i = vorher; i < bis_feld_anzahl(*liste); ++i)
    {
        spf_syn_lokal_vermerken(speicher, syntax, bis_feld_zgr_element(*liste, i));
    }
}

// Hinter `mit name |` in `#code`: Ein Feld endet mit '.', die Anweisung `mit name | Typ = wert { … }` hat einen Block
static w32
spf_syn_code_ist_einbettung(SPF_syntax_t* syntax, g32 k)
{
    g32 tiefe = 0;
    for (;; ++k)
    {
        SPF_glied_art_e art = spf_syn_glied(syntax, k)->art;
        if (art == SPF_GLIED_ENDE || (tiefe == 0 && art == SPF_GLIED_GKLAMMER_ZU))
        {
            return false;
        }
        if (tiefe == 0 && (art == SPF_GLIED_PUNKT || art == SPF_GLIED_GKLAMMER_AUF))
        {
            // `mit b | B = { … }.`: die Klammer gehört zum Wert
            return art == SPF_GLIED_PUNKT || spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, k - 1);
        }
        tiefe += art == SPF_GLIED_RKLAMMER_AUF || art == SPF_GLIED_EKLAMMER_AUF ? 1
            : art == SPF_GLIED_RKLAMMER_ZU || art == SPF_GLIED_EKLAMMER_ZU ? -1 : 0;
    }
}

// Mitglieder, die keine Anweisung sind: In `#code` steht nicht fest, wo der Code hinkommt. Liest `mit name | Typ.`, ein
// Feld mit `#marke` und die Einträge `Name | { … }.` und `#marke m Name.`; `unwahr`: Hier steht nichts davon
static w32
spf_syn_code_mitglied(BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_knoten_t*)* liste)
{
    g32 vorher_index = syntax->glied_index;
    g32 k = 0; // hinter den Marken
    while (spf_syn_ist(syntax, SPF_GLIED_RAUTE, k) && spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, k + 1)
        && bis_text_ist_gleich(spf_syn_glied(syntax, k + 1)->text, bis_text(SCHLÜSSELWORT_MARKE)))
    {
        k += 2;
        while (spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, k) && spf_syn_ist(syntax, SPF_GLIED_KOMMA, k + 1))
        {
            k += 2;
        }
        if (!spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, k))
        {
            return false;
        }
        k += 1;
    }
    if (!spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, k))
    {
        return false;
    }
    w32 mit_feldern = spf_syn_ist(syntax, SPF_GLIED_BALKEN, k + 1) && spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_AUF, k + 2);
    w32 einfach = k > 0 && (spf_syn_ist(syntax, SPF_GLIED_PUNKT, k + 1) || spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, k + 1));
    w32 einbettung = spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_MIT, k)
        && spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, k + 1) && spf_syn_ist(syntax, SPF_GLIED_BALKEN, k + 2)
        && spf_syn_code_ist_einbettung(syntax, k + 3);
    g32 balken = k + 1; // hinter den Namen `a, b`
    while (spf_syn_ist(syntax, SPF_GLIED_KOMMA, balken) && spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, balken + 1))
    {
        balken += 2;
    }
    w32 feld = k > 0 && spf_syn_ist(syntax, SPF_GLIED_BALKEN, balken) && !spf_syn_ist(syntax, SPF_GLIED_BALKEN, balken + 1)
        && !spf_syn_ist(syntax, SPF_GLIED_ZUWEISUNG, balken + 1);
    if (!mit_feldern && !einfach && !einbettung && !feld)
    {
        return false;
    }

    BIS_Feld(SYN_marke_t*) marken = spf_syn_marken_einlesen(speicher, syntax);
    SYN_knoten_t* erg = NULL;
    if (mit_feldern)
    {
        // Im Baum eine Schablone mit dem Namen des Eintrags, wie ihn auch die Semantik versteht
        BIS_Feld(SYN_variante_eintrag_t*) einträge = bis_feld_zgr(speicher, sizeof(SYN_variante_eintrag_t));
        BIS_Feld(Syn_Ausdruck) namen = bis_feld_zgr(speicher, sizeof(Syn_Ausdruck));
        SPF_glied_t* name = spf_syn_glied(syntax, 0);
        bis_feld_zgr_hinzufügen(speicher, &namen, syn_ausdruck_bezeichner(speicher, name->spanne, name->text));
        spf_syn_variante_mitglied(speicher, syntax, &einträge, marken);
        const SYN_variante_eintrag_t* eintrag = bis_feld_zgr_element(einträge, 0);
        erg = syn_deklaration_schablone(speicher, eintrag->spanne, namen, eintrag->felder);
        erg->deklaration->marken = marken;
        erg = syn_anweisung_deklaration(speicher, eintrag->spanne, erg);
    }
    else if (einfach)
    {
        erg = spf_syn_anweisung_einlesen(speicher, syntax); // die Marken stehen nur im Text
        spf_syn_passt(syntax, SPF_GLIED_PUNKT);
    }
    else
    {
        BIS_Feld(SYN_knoten_t*) felder = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
        spf_syn_schablone_mitglied(speicher, syntax, &felder, marken, false);
        if (bis_feld_anzahl(felder) == 0)
        {
            return true; // schon gemeldet
        }
        SYN_knoten_t* eigenschaft = bis_feld_zgr_element(felder, 0);
        erg = syn_anweisung_deklaration(speicher, eigenschaft->spanne, eigenschaft);
    }
    spf_syn_herkunft_setzen(syntax, erg, vorher_index);
    bis_feld_zgr_hinzufügen(speicher, liste, erg);
    return true;
}

// Ein Element einer Folge von Anweisungen: auf Dateiebene auch `fremd`-Blöcke, `#parameter` und `#lokal`
static void
spf_syn_element_einlesen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_knoten_t*)* liste, w32 dateiebene)
{
    g32 vorher_index = syntax->glied_index;
    if (spf_syn_listen_lücke(syntax))
    {
        return;
    }
    if (dateiebene && spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_LOKAL))
    {
        spf_syn_lokal_einlesen(speicher, syntax, liste);
        return;
    }
    if (dateiebene && spf_syn_ist_parameter_direktive(syntax))
    {
        spf_syn_parameter_liste_einlesen(speicher, syntax, liste);
        return;
    }
    if (syntax->nachlesen && spf_auflösung_ist_parameter(syntax, vorher_index))
    {
        SYN_knoten_t* parameter = spf_syn_parameter_einlesen(speicher, syntax, false);
        if (parameter != NULL)
        {
            bis_feld_zgr_hinzufügen(speicher, liste, parameter);
        }
        return;
    }
    if (dateiebene && (spf_syn_ist_fremd_block(syntax) || spf_syn_ist_fremd_bereich(syntax)))
    {
        g32 vorher_anzahl = bis_feld_anzahl(*liste);
        spf_syn_fremd_block_einlesen(speicher, syntax, liste);
        spf_syn_herkunft_block(syntax, *liste, vorher_anzahl, vorher_index, syntax->glied_index);
        return;
    }
    if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_WENN))
    {
        g32 art = dateiebene ? SPF_LISTE_DATEI : SPF_LISTE_ANWEISUNGEN;
        bis_feld_zgr_hinzufügen(speicher, liste, spf_syn_bedingt_einlesen(speicher, syntax, art, 2));
        return;
    }
    if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_EINFÜGEN))
    {
        g32 art = dateiebene ? SPF_LISTE_DATEI : SPF_LISTE_ANWEISUNGEN;
        bis_feld_zgr_hinzufügen(speicher, liste, spf_syn_einfügen_einlesen(speicher, syntax, art));
        return;
    }
    if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_ANNAHME))
    {
        bis_feld_zgr_hinzufügen(
            speicher, liste, spf_syn_annahme_direktive_einlesen(speicher, syntax, SPF_LISTE_ANWEISUNGEN, false));
        return;
    }
    if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_FEHLER))
    {
        spf_syn_fehler_einlesen(speicher, syntax, liste, SPF_LISTE_ANWEISUNGEN);
        return;
    }

    if (dateiebene && syntax->code_tiefe > 0 && spf_syn_code_mitglied(speicher, syntax, liste))
    {
        return;
    }
    SYN_knoten_t* knoten = spf_syn_anweisung_einlesen(speicher, syntax);
    if (!dateiebene || syntax->code_tiefe > 0) // auch in `#wenn` in `#code` können Anweisungen stehen
    {
        spf_syn_passt(syntax, SPF_GLIED_PUNKT);
    }
    if (syntax->glied_index == vorher_index)
    {
        spf_diagnostik_melden_fehler_unbekannte_anweisung(
            speicher, &syntax->diagnostik, spf_syn_glied(syntax, 0)->spanne, knoten);
        spf_syn_weiter(syntax, 1);
        return;
    }
    spf_syn_herkunft_setzen(syntax, knoten, vorher_index);
    bis_feld_zgr_hinzufügen(speicher, liste, knoten);
}

// Ein Element einer Mitglieder-Liste; `unwahr` am Ende der Liste
static w32
spf_syn_listen_element(BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_feld_t* liste, SPF_liste_e art)
{
    if (spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0) || spf_syn_dateiende(syntax))
    {
        return false;
    }
    if (spf_syn_listen_lücke(syntax))
    {
        return true;
    }
    if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_LOKAL))
    {
        spf_syn_lokal_melden(speicher, syntax, spf_syn_weiter(syntax, 2)->spanne,
            "#lokal steht nur auf Dateiebene; Felder, Einträge und Methoden sind so sichtbar wie ihr Typ.");
        return true;
    }
    BIS_Feld(SYN_marke_t*) marken = spf_syn_marken_einlesen(speicher, syntax);
    if (spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0) || spf_syn_dateiende(syntax))
    {
        spf_syn_marken_verboten(speicher, syntax, marken);
        return false;
    }
    w32 annahme = spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_ANNAHME);
    w32 einfügen = spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_EINFÜGEN);
    if (annahme || einfügen || spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_WENN)
        || spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_FEHLER))
    {
        spf_syn_marken_verboten(speicher, syntax, marken);
    }
    if (einfügen)
    {
        spf_syn_bedingt_anfügen(speicher, liste, art, spf_syn_einfügen_einlesen(speicher, syntax, art));
        return true;
    }
    if (annahme)
    {
        spf_syn_bedingt_anfügen(speicher, liste, art, spf_syn_annahme_direktive_einlesen(speicher, syntax, art, false));
        return true;
    }
    if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_WENN))
    {
        spf_syn_bedingt_anfügen(speicher, liste, art, spf_syn_bedingt_einlesen(speicher, syntax, art, 2));
        return true;
    }
    if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_FEHLER))
    {
        spf_syn_fehler_einlesen(speicher, syntax, liste, art);
        return true;
    }
    switch (art)
    {
        case SPF_LISTE_SCHABLONE: return spf_syn_schablone_mitglied(speicher, syntax, liste, marken, false);
        case SPF_LISTE_VEREINIGUNG: return spf_syn_schablone_mitglied(speicher, syntax, liste, marken, true);
        case SPF_LISTE_FELDER: return spf_syn_feld_mitglied(speicher, syntax, liste, marken);
        case SPF_LISTE_VARIANTE: return spf_syn_variante_mitglied(speicher, syntax, liste, marken);
        case SPF_LISTE_IMPL: return spf_syn_impl_mitglied(speicher, syntax, liste, marken);
        case SPF_LISTE_FREMD: return spf_syn_fremd_mitglied(speicher, syntax, liste, marken);
        case SPF_LISTE_ANWEISUNGEN:
        case SPF_LISTE_DATEI:
        case SPF_LISTE_AUSDRUCK: break;
    }
    return false;
}

static w32
spf_syn_hat_bedingt(BIS_Feld(SYN_knoten_t*) liste)
{
    for (g32 i = 0; i < bis_feld_anzahl(liste); ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(liste, i);
        if (k->art == AST_KNOTEN_ANWEISUNG_BEDINGT)
        {
            return true;
        }
    }
    return false;
}

// Ersetzt entschiedene `#wenn` durch den gewählten Zweig und führt auf Dateiebene `#lade` aus.
// Abhängige bleiben stehen; ohne `auflösung` (erneutes Einlesen) entfallen Unentschiedenes und `#fehler`.
static void
spf_syn_bedingt_flachlegen(
    BIS_speicher_t* speicher,
    struct SPF_auflösung_t* auflösung,
    BIS_Feld(SYN_knoten_t*) quelle,
    BIS_Feld(SYN_knoten_t*)* ziel,
    w32 dateiebene)
{
    g32 anzahl = bis_feld_anzahl(quelle);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_knoten_t* knoten = bis_feld_zgr_element(quelle, i);
        if (knoten->art == AST_KNOTEN_ANWEISUNG_BEDINGT)
        {
            if (knoten->anweisung->bedingt.entschieden)
            {
                spf_syn_bedingt_flachlegen(speicher, auflösung,
                    knoten->anweisung->bedingt.wahr ? knoten->anweisung->bedingt.dann : knoten->anweisung->bedingt.sonst,
                    ziel, dateiebene);
            }
            else if (auflösung != NULL || knoten->anweisung->bedingt.abhängig)
            {
                bis_feld_zgr_hinzufügen(speicher, ziel, knoten);
            }
        }
        else if (knoten->art == AST_KNOTEN_ANWEISUNG_FEHLER)
        {
            if (auflösung != NULL)
            {
                spf_syn_bedingt_melden(speicher, auflösung->syntax_für_meldungen, knoten->spanne,
                    knoten->anweisung->fehler.meldung);
            }
        }
        else if (dateiebene && knoten->art == AST_KNOTEN_ANWEISUNG_LADE && auflösung != NULL)
        {
            // Der Pfad gilt relativ zur Datei, in der das `#lade` steht
            SPF_syntax_t* datei = knoten->herkunft;
            SPF_syntax_t* meldungen = auflösung->syntax_für_meldungen;
            if (datei == meldungen)
            {
                spf_syn_lade_verarbeiten(datei, knoten, ziel);
                continue;
            }
            SPF_diagnostik_t vorher = datei->diagnostik;
            datei->diagnostik.meldungen = bis_feld_zgr(speicher, sizeof(SPF_meldung_t));
            auflösung->syntax_für_meldungen = datei;
            spf_syn_lade_verarbeiten(datei, knoten, ziel);
            auflösung->syntax_für_meldungen = meldungen;
            spf_diagnostik_übernehmen(speicher, &meldungen->diagnostik, &datei->diagnostik);
            datei->diagnostik = vorher;
        }
        else
        {
            bis_feld_zgr_hinzufügen(speicher, ziel, knoten);
        }
    }
}

static void
spf_syn_variante_flachlegen(
    BIS_speicher_t* speicher,
    struct SPF_auflösung_t* auflösung,
    BIS_Feld(SYN_variante_eintrag_t*) quelle,
    BIS_Feld(SYN_variante_eintrag_t*)* ziel)
{
    for (g32 i = 0; i < bis_feld_anzahl(quelle); ++i)
    {
        SYN_variante_eintrag_t* eintrag = bis_feld_zgr_element(quelle, i);
        if (eintrag->art != SYN_VARIANTE_EINTRAG_BEDINGT)
        {
            if (eintrag->art == SYN_VARIANTE_EINTRAG_FELDER && spf_syn_hat_bedingt(eintrag->felder))
            {
                BIS_Feld(SYN_knoten_t*) felder = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
                spf_syn_bedingt_flachlegen(speicher, auflösung, eintrag->felder, &felder, false);
                eintrag->felder = felder;
            }
            bis_feld_zgr_hinzufügen(speicher, ziel, eintrag);
            continue;
        }
        SYN_knoten_t* k = eintrag->bedingt;
        if (k->art == AST_KNOTEN_ANWEISUNG_FEHLER)
        {
            if (auflösung != NULL)
            {
                spf_syn_bedingt_melden(speicher, auflösung->syntax_für_meldungen, k->spanne,
                    k->anweisung->fehler.meldung);
            }
        }
        else if (k->anweisung->bedingt.entschieden)
        {
            spf_syn_variante_flachlegen(speicher, auflösung,
                k->anweisung->bedingt.wahr ? k->anweisung->bedingt.dann : k->anweisung->bedingt.sonst, ziel);
        }
        else if (auflösung != NULL || k->anweisung->bedingt.abhängig)
        {
            bis_feld_zgr_hinzufügen(speicher, ziel, eintrag);
        }
    }
}

// Legt eine gemerkte Liste flach; bei `impl` werden die Mitglieder danach neu verteilt
static void
spf_syn_liste_flachlegen(
    BIS_speicher_t* speicher,
    struct SPF_auflösung_t* auflösung,
    SPF_liste_e art,
    BIS_feld_t* liste,
    SYN_knoten_t* dekl)
{
    BIS_Feld(SYN_knoten_t*) flach = bis_feld_zgr(speicher,
        art == SPF_LISTE_VARIANTE ? sizeof(SYN_variante_eintrag_t) : sizeof(SYN_knoten_t));
    if (art == SPF_LISTE_VARIANTE)
    {
        spf_syn_variante_flachlegen(speicher, auflösung, *liste, &flach);
    }
    else
    {
        spf_syn_bedingt_flachlegen(speicher, auflösung, *liste, &flach, false);
    }
    *liste = flach;
    if (art == SPF_LISTE_IMPL)
    {
        spf_syn_impl_verteilen(speicher, flach, dekl);
    }
}

static void
spf_syn_liste_abschließen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_liste_e art, BIS_feld_t* liste, SYN_knoten_t* dekl)
{
    if (syntax->nachlesen)
    {
        spf_syn_liste_flachlegen(speicher, NULL, art, liste, dekl);
        return;
    }
    if (art == SPF_LISTE_IMPL)
    {
        spf_syn_impl_verteilen(speicher, *liste, dekl);
    }
    spf_auflösung_liste_merken(speicher, syntax->auflösung, art, liste, dekl);
}
