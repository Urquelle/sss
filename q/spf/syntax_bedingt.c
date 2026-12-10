// Bedingte Übersetzung (k/conditional-compilation.md): `#wenn`, `sonst #wenn`, `#fehler`.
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
spf_syn_zweig_einlesen(
    BIS_speicher_t* speicher,
    SPF_syntax_t* syntax,
    BIS_Feld(SYN_knoten_t*)* liste,
    w32 dateiebene)
{
    if (!spf_syn_passt(syntax, SPF_GLIED_GKLAMMER_AUF))
    {
        spf_syn_bedingt_melden(speicher, syntax, spf_syn_glied(syntax, 0)->spanne,
            bis_text("Nach der Bedingung von #wenn bzw. nach 'sonst' steht '{'."));
        return;
    }

    syntax->bedingt_tiefe += 1;
    while (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
    {
        spf_syn_element_einlesen(speicher, syntax, liste, dateiebene);
    }
    syntax->bedingt_tiefe -= 1;

    spf_syn_erwarte(syntax, SPF_GLIED_GKLAMMER_ZU);
}

// `anfang_glieder`: 2 für `#wenn`, 1 für ein (fehlerhaftes) `wenn` ohne '#'
static SYN_knoten_t*
spf_syn_bedingt_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, w32 dateiebene, g32 anfang_glieder)
{
    SPF_glied_t* anfang = spf_syn_glied(syntax, 0);
    if (!spf_syn_tiefe_betreten(speicher, syntax))
    {
        return syn_anweisung_ungültig(speicher, anfang->spanne);
    }
    spf_syn_weiter(syntax, anfang_glieder);

    g32 bedingung_anfang = syntax->glied_index;
    SYN_knoten_t* bedingung = spf_syn_ausdruck_einlesen(speicher, syntax);

    SYN_knoten_t* erg = syn_anweisung_bedingt(speicher, spf_spanne_bereich(anfang->spanne, bedingung->spanne));
    spf_syn_herkunft_setzen(syntax, erg, bedingung_anfang);
    erg->anweisung->bedingt.bedingung = bedingung;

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
    spf_syn_zweig_einlesen(speicher, syntax, &erg->anweisung->bedingt.dann, dateiebene);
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
            SYN_knoten_t* weiteres = spf_syn_bedingt_einlesen(speicher, syntax, dateiebene, ohne_raute ? 1 : 2);
            syntax->bedingt_tiefe -= 1;
            bis_feld_zgr_hinzufügen(speicher, &erg->anweisung->bedingt.sonst, weiteres);
        }
        else
        {
            spf_syn_zweig_einlesen(speicher, syntax, &erg->anweisung->bedingt.sonst, dateiebene);
        }
        erg->anweisung->bedingt.sonst_ende = syntax->glied_index;
    }

    spf_syn_tiefe_verlassen(syntax);
    return erg;
}

// `#fehler »Meldung«`: außerhalb von `#wenn` sofort gemeldet, sonst erst mit dem gewählten Zweig
static void
spf_syn_fehler_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_knoten_t*)* liste)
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
        bis_feld_zgr_hinzufügen(speicher, liste, erg);
    }
}

// Ein Element einer Folge von Anweisungen: auf Dateiebene auch `fremd`-Blöcke
static void
spf_syn_element_einlesen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_knoten_t*)* liste, w32 dateiebene)
{
    g32 vorher_index = syntax->glied_index;
    if (dateiebene && (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_FREMD, 0) || spf_syn_ist_fremd_bereich(syntax)))
    {
        g32 vorher_anzahl = bis_feld_anzahl(*liste);
        spf_syn_fremd_block_einlesen(speicher, syntax, liste);
        for (g32 i = vorher_anzahl; i < bis_feld_anzahl(*liste); ++i)
        {
            spf_syn_herkunft_setzen(syntax, bis_feld_zgr_element(*liste, i), vorher_index);
        }
        return;
    }
    if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_WENN))
    {
        bis_feld_zgr_hinzufügen(speicher, liste, spf_syn_bedingt_einlesen(speicher, syntax, dateiebene, 2));
        return;
    }
    if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_FEHLER))
    {
        spf_syn_fehler_einlesen(speicher, syntax, liste);
        return;
    }

    SYN_knoten_t* knoten = spf_syn_anweisung_einlesen(speicher, syntax);
    if (!dateiebene)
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

// Ersetzt entschiedene `#wenn` durch den gewählten Zweig und führt auf Dateiebene `#lade` aus.
// `auflösung` == NULL (erneutes Einlesen): Unentschiedenes und `#fehler` entfallen.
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
            else if (auflösung != NULL)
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
