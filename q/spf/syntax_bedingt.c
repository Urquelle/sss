// Bedingte Übersetzung (k/conditional-compilation.md): `#wenn`, `sonst #wenn`, `#fehler`.
// Wird von syntax.c eingebunden.
//
// Der Parser legt eigene Knoten an; spf_syn_bedingt_auflösen ersetzt sie danach durch den gewählten
// Zweig. In Stufe 1 sind Bedingungen nur aus eingebauten Konstanten und Literalen gebildet und werden
// deshalb schon beim Einlesen entschieden. So ist beim Einlesen eines Zweigs bekannt, ob er verworfen
// ist, und darin liegende `#wenn`/`#fehler` bleiben wirkungslos.

typedef enum SPF_bedingt_art_e
{
    SPF_BEDINGT_BOOL,
    SPF_BEDINGT_ZAHL,
    SPF_BEDINGT_TEXT,
    SPF_BEDINGT_KONSTANTE, // BETRIEBSSYSTEM, ARCHITEKTUR
    SPF_BEDINGT_VARIANTE,  // `/Name`
} SPF_bedingt_art_e;

typedef struct SPF_bedingt_wert_t
{
    SPF_bedingt_art_e art;
    w32 wahr;
    g64 zahl;
    BIS_text_t text;                // Text, Variantenname bzw. Wert der Konstante
    const char* const* varianten;   // Konstante: erlaubte Varianten, mit NULL abgeschlossen
    const char* typ_name;
} SPF_bedingt_wert_t;

static const char* const spf_bedingt_betriebssysteme[] = { "Windows", "Linux", NULL };
static const char* const spf_bedingt_architekturen[] = { "X64", NULL };

#define SPF_BEDINGT_NUR_STUFE_1 \
    "In #wenn sind bisher nur BETRIEBSSYSTEM, ARCHITEKTUR und Literale mit Vergleichen und ∧ ∨ ¬ erlaubt."

static void
spf_syn_bedingt_melden(BIS_speicher_t* speicher, SPF_syntax_t* syntax, SPF_spanne_t spanne, BIS_text_t nachricht)
{
    SPF_fehler_t* fehler = spf_fehler(speicher, nachricht, SPF_FEHLER_KENNUNG_BEDINGT_FEHLER);
    spf_diagnostik_melden_fehler(speicher, &syntax->diagnostik, spanne, fehler);
}

static BIS_text_t
spf_syn_bedingt_text(BIS_speicher_t* speicher, const char* format, const char* a, BIS_text_t b)
{
    char puffer[512];
    snprintf(puffer, sizeof(puffer), format, a, (int)b.größe, b.daten != NULL ? b.daten : "");
    g64 länge = (g64)strlen(puffer);
    char* kopie = speicher->Anfordern(speicher, länge + 1);
    memcpy(kopie, puffer, (size_t)länge + 1);
    return bis_text(kopie);
}

static w32 spf_syn_bedingung_auswerten(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, SYN_knoten_t* knoten, SPF_bedingt_wert_t* erg);

static w32
spf_syn_bedingung_vergleichen(
    BIS_speicher_t* speicher,
    SPF_syntax_t* syntax,
    SYN_knoten_t* knoten,
    SPF_bedingt_wert_t links,
    SPF_bedingt_wert_t rechts,
    SPF_bedingt_wert_t* erg)
{
    g32 op = knoten->ausdruck->binär.op;
    w32 gleichheit = op == AST_AUSDRUCK_BINÄR_GLEICH || op == AST_AUSDRUCK_BINÄR_UNGLEICH;

    if (links.art == SPF_BEDINGT_VARIANTE && rechts.art == SPF_BEDINGT_KONSTANTE)
    {
        SPF_bedingt_wert_t tausch = links;
        links = rechts;
        rechts = tausch;
    }

    w32 gleich = false;
    if (links.art == SPF_BEDINGT_KONSTANTE && rechts.art == SPF_BEDINGT_VARIANTE && gleichheit)
    {
        w32 bekannt = false;
        for (g32 i = 0; links.varianten[i] != NULL; ++i)
        {
            bekannt = bekannt || bis_text_ist_gleich(rechts.text, bis_text((char*)links.varianten[i]));
        }
        if (!bekannt)
        {
            spf_syn_bedingt_melden(speicher, syntax, knoten->spanne,
                spf_syn_bedingt_text(speicher, "%s hat keine Variante /%.*s.", links.typ_name, rechts.text));
            return false;
        }
        gleich = bis_text_ist_gleich(links.text, rechts.text);
    }
    else if (links.art == SPF_BEDINGT_BOOL && rechts.art == SPF_BEDINGT_BOOL && gleichheit)
    {
        gleich = (links.wahr != 0) == (rechts.wahr != 0);
    }
    else if (links.art == SPF_BEDINGT_TEXT && rechts.art == SPF_BEDINGT_TEXT && gleichheit)
    {
        gleich = bis_text_ist_gleich(links.text, rechts.text);
    }
    else if (links.art == SPF_BEDINGT_ZAHL && rechts.art == SPF_BEDINGT_ZAHL)
    {
        gleich = links.zahl == rechts.zahl;
        if (!gleichheit)
        {
            erg->wahr = op == AST_AUSDRUCK_BINÄR_KLEINER        ? links.zahl <  rechts.zahl
                      : op == AST_AUSDRUCK_BINÄR_KLEINER_GLEICH ? links.zahl <= rechts.zahl
                      : op == AST_AUSDRUCK_BINÄR_GRÖẞER         ? links.zahl >  rechts.zahl
                                                                : links.zahl >= rechts.zahl;
            return true;
        }
    }
    else
    {
        spf_syn_bedingt_melden(speicher, syntax, knoten->spanne,
            bis_text("Diese Werte sind in #wenn nicht vergleichbar."));
        return false;
    }

    erg->wahr = op == AST_AUSDRUCK_BINÄR_UNGLEICH ? !gleich : gleich;
    return true;
}

// Liefert false, wenn der Ausdruck nicht auswertbar ist (dann ist bereits gemeldet).
// INFO: die Verschachtelungstiefe ist durch den Ausdrucksparser begrenzt.
static w32
spf_syn_bedingung_auswerten(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, SYN_knoten_t* knoten, SPF_bedingt_wert_t* erg)
{
    *erg = (SPF_bedingt_wert_t){ .art = SPF_BEDINGT_BOOL };

    switch (knoten->art)
    {
        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            BIS_text_t name = knoten->ausdruck->bezeichner.wert;
            if (bis_text_ist_gleich(name, bis_text(SCHLÜSSELWORT_WAHR)) ||
                bis_text_ist_gleich(name, bis_text(SCHLÜSSELWORT_UNWAHR)))
            {
                erg->wahr = bis_text_ist_gleich(name, bis_text(SCHLÜSSELWORT_WAHR));
                return true;
            }
            if (bis_text_ist_gleich(name, bis_text("BETRIEBSSYSTEM")))
            {
                erg->art = SPF_BEDINGT_KONSTANTE;
                erg->typ_name = "BETRIEBSSYSTEM";
                erg->varianten = spf_bedingt_betriebssysteme;
                erg->text = bis_text(syntax->schöpfer->ziel_sysv ? "Linux" : "Windows");
                return true;
            }
            if (bis_text_ist_gleich(name, bis_text("ARCHITEKTUR")))
            {
                erg->art = SPF_BEDINGT_KONSTANTE;
                erg->typ_name = "ARCHITEKTUR";
                erg->varianten = spf_bedingt_architekturen;
                erg->text = bis_text("X64");
                return true;
            }
        } break;

        case AST_KNOTEN_AUSDRUCK_GANZZAHL:
        {
            erg->art = SPF_BEDINGT_ZAHL;
            erg->zahl = (g64)knoten->ausdruck->ganzzahl.wert;
            return true;
        }

        case AST_KNOTEN_AUSDRUCK_TEXT:
        {
            erg->art = SPF_BEDINGT_TEXT;
            erg->text = knoten->ausdruck->text.wert;
            return true;
        }

        case AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ:
        {
            erg->art = SPF_BEDINGT_VARIANTE;
            erg->text = knoten->ausdruck->variante_kurz.name;
            return true;
        }

        case AST_KNOTEN_AUSDRUCK_KLAMMER:
        {
            return spf_syn_bedingung_auswerten(speicher, syntax, knoten->ausdruck->klammer.ausdruck, erg);
        }

        case AST_KNOTEN_AUSDRUCK_UNÄR:
        {
            g32 op = knoten->ausdruck->unär.op;
            SPF_bedingt_wert_t wert;
            if (op != AST_AUSDRUCK_UNÄR_NEGIERUNG && op != AST_AUSDRUCK_UNÄR_MINUS)
            {
                break;
            }
            if (!spf_syn_bedingung_auswerten(speicher, syntax, knoten->ausdruck->unär.ausdruck, &wert))
            {
                return false;
            }
            if (op == AST_AUSDRUCK_UNÄR_NEGIERUNG)
            {
                if (wert.art != SPF_BEDINGT_BOOL)
                {
                    spf_syn_bedingt_melden(speicher, syntax, knoten->spanne, bis_text("'¬' erwartet Bool."));
                    return false;
                }
                erg->wahr = !wert.wahr;
                return true;
            }
            if (wert.art != SPF_BEDINGT_ZAHL)
            {
                spf_syn_bedingt_melden(speicher, syntax, knoten->spanne, bis_text("'-' erwartet eine Zahl."));
                return false;
            }
            erg->art = SPF_BEDINGT_ZAHL;
            erg->zahl = (g64)(0ULL - (unsigned long long)wert.zahl);
            return true;
        }

        case AST_KNOTEN_AUSDRUCK_BINÄR:
        {
            g32 op = knoten->ausdruck->binär.op;
            w32 logisch = op == AST_AUSDRUCK_BINÄR_LUND || op == AST_AUSDRUCK_BINÄR_LODER;
            w32 vergleich = op == AST_AUSDRUCK_BINÄR_GLEICH || op == AST_AUSDRUCK_BINÄR_UNGLEICH
                || op == AST_AUSDRUCK_BINÄR_KLEINER || op == AST_AUSDRUCK_BINÄR_KLEINER_GLEICH
                || op == AST_AUSDRUCK_BINÄR_GRÖẞER || op == AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH;
            if (!logisch && !vergleich)
            {
                break;
            }

            SPF_bedingt_wert_t links;
            SPF_bedingt_wert_t rechts;
            if (!spf_syn_bedingung_auswerten(speicher, syntax, knoten->ausdruck->binär.links, &links) ||
                !spf_syn_bedingung_auswerten(speicher, syntax, knoten->ausdruck->binär.rechts, &rechts))
            {
                return false;
            }
            if (vergleich)
            {
                return spf_syn_bedingung_vergleichen(speicher, syntax, knoten, links, rechts, erg);
            }
            if (links.art != SPF_BEDINGT_BOOL || rechts.art != SPF_BEDINGT_BOOL)
            {
                spf_syn_bedingt_melden(speicher, syntax, knoten->spanne, bis_text("'∧' und '∨' erwarten Bool."));
                return false;
            }
            erg->wahr = op == AST_AUSDRUCK_BINÄR_LUND ? (links.wahr && rechts.wahr) : (links.wahr || rechts.wahr);
            return true;
        }

        default:
            break;
    }

    spf_syn_bedingt_melden(speicher, syntax, knoten->spanne, bis_text(SPF_BEDINGT_NUR_STUFE_1));
    return false;
}

// Steht an der aktuellen Stelle `#wort`?
static w32
spf_syn_ist_direktive(SPF_syntax_t* syntax, const char* wort)
{
    return spf_syn_ist(syntax, SPF_GLIED_RAUTE, 0)
        && spf_syn_ist(syntax, SPF_GLIED_BEZEICHNER, 1)
        && bis_text_ist_gleich(spf_syn_glied(syntax, 1)->text, bis_text((char*)wort));
}

static void spf_syn_element_einlesen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_knoten_t*)* liste, w32 dateiebene);

// `{ … }` eines Zweigs
static void
spf_syn_zweig_einlesen(
    BIS_speicher_t* speicher,
    SPF_syntax_t* syntax,
    BIS_Feld(SYN_knoten_t*)* liste,
    w32 dateiebene,
    w32 verworfen)
{
    if (!spf_syn_passt(syntax, SPF_GLIED_GKLAMMER_AUF))
    {
        spf_syn_bedingt_melden(speicher, syntax, spf_syn_glied(syntax, 0)->spanne,
            bis_text("Nach der Bedingung von #wenn bzw. nach 'sonst' steht '{'."));
        return;
    }

    syntax->verworfen_tiefe += verworfen ? 1 : 0;
    while (!spf_syn_ist(syntax, SPF_GLIED_GKLAMMER_ZU, 0) && !spf_syn_dateiende(syntax))
    {
        spf_syn_element_einlesen(speicher, syntax, liste, dateiebene);
    }
    syntax->verworfen_tiefe -= verworfen ? 1 : 0;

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

    SYN_knoten_t* bedingung = spf_syn_ausdruck_einlesen(speicher, syntax);

    w32 entschieden = false;
    w32 wahr = false;
    SPF_bedingt_wert_t wert;
    if (syntax->verworfen_tiefe == 0 && spf_syn_bedingung_auswerten(speicher, syntax, bedingung, &wert))
    {
        if (wert.art == SPF_BEDINGT_BOOL)
        {
            entschieden = true;
            wahr = wert.wahr != 0;
        }
        else
        {
            spf_syn_bedingt_melden(speicher, syntax, bedingung->spanne,
                bis_text("Die Bedingung von #wenn muss Bool sein."));
        }
    }

    SYN_knoten_t* erg = syn_anweisung_bedingt(speicher, spf_spanne_bereich(anfang->spanne, bedingung->spanne));
    erg->anweisung->bedingt.bedingung = bedingung;
    erg->anweisung->bedingt.entschieden = entschieden;
    erg->anweisung->bedingt.wahr = wahr;

    // Ohne Entscheidung (Fehler) wird kein Zweig übernommen
    spf_syn_zweig_einlesen(speicher, syntax, &erg->anweisung->bedingt.dann, dateiebene, !(entschieden && wahr));

    if (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_SONST, 0))
    {
        spf_syn_weiter(syntax, 1);
        w32 verworfen = !(entschieden && !wahr);
        w32 ohne_raute = spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_WENN, 0);
        if (ohne_raute)
        {
            spf_syn_bedingt_melden(speicher, syntax, spf_syn_glied(syntax, 0)->spanne,
                bis_text("Eine Kette wird mit 'sonst #wenn' geschrieben."));
        }

        if (ohne_raute || spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_WENN))
        {
            syntax->verworfen_tiefe += verworfen ? 1 : 0;
            SYN_knoten_t* weiteres = spf_syn_bedingt_einlesen(speicher, syntax, dateiebene, ohne_raute ? 1 : 2);
            syntax->verworfen_tiefe -= verworfen ? 1 : 0;
            bis_feld_zgr_hinzufügen(speicher, &erg->anweisung->bedingt.sonst, weiteres);
        }
        else
        {
            spf_syn_zweig_einlesen(speicher, syntax, &erg->anweisung->bedingt.sonst, dateiebene, verworfen);
        }
    }

    spf_syn_tiefe_verlassen(syntax);
    return erg;
}

// `#fehler »Meldung«`
static SYN_knoten_t*
spf_syn_fehler_einlesen(BIS_speicher_t* speicher, SPF_syntax_t* syntax)
{
    SPF_glied_t* raute = spf_syn_weiter(syntax, 2);
    if (!spf_syn_ist(syntax, SPF_GLIED_TEXT, 0))
    {
        spf_syn_bedingt_melden(speicher, syntax, raute->spanne, bis_text("Erwartet wird '#fehler »Meldung«'."));
        return syn_anweisung_ungültig(speicher, raute->spanne);
    }
    SPF_glied_t* text = spf_syn_weiter(syntax, 1);
    spf_syn_passt(syntax, SPF_GLIED_PUNKT);

    SYN_knoten_t* erg = syn_anweisung_fehler(speicher, spf_spanne_bereich(raute->spanne, text->spanne));
    erg->anweisung->fehler.meldung = text->text;
    return erg;
}

// Ein Element einer Folge von Anweisungen: auf Dateiebene auch `fremd`-Blöcke
static void
spf_syn_element_einlesen(
    BIS_speicher_t* speicher, SPF_syntax_t* syntax, BIS_Feld(SYN_knoten_t*)* liste, w32 dateiebene)
{
    if (dateiebene && (spf_syn_ist_schlüsselwort(syntax, SCHLÜSSELWORT_FREMD, 0) || spf_syn_ist_fremd_bereich(syntax)))
    {
        spf_syn_fremd_block_einlesen(speicher, syntax, liste);
        return;
    }
    if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_WENN))
    {
        bis_feld_zgr_hinzufügen(speicher, liste, spf_syn_bedingt_einlesen(speicher, syntax, dateiebene, 2));
        return;
    }
    if (spf_syn_ist_direktive(syntax, SCHLÜSSELWORT_FEHLER))
    {
        bis_feld_zgr_hinzufügen(speicher, liste, spf_syn_fehler_einlesen(speicher, syntax));
        return;
    }

    g32 vorher_index = syntax->glied_index;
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
    bis_feld_zgr_hinzufügen(speicher, liste, knoten);
}

// Ersetzt `#wenn` durch den gewählten Zweig und führt auf Dateiebene dessen `#lade` aus.
static void
spf_syn_bedingt_auflösen(
    BIS_speicher_t* speicher,
    SPF_syntax_t* syntax,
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
                spf_syn_bedingt_auflösen(speicher, syntax,
                    knoten->anweisung->bedingt.wahr ? knoten->anweisung->bedingt.dann : knoten->anweisung->bedingt.sonst,
                    ziel, dateiebene);
            }
        }
        else if (knoten->art == AST_KNOTEN_ANWEISUNG_FEHLER)
        {
            if (syntax->verworfen_tiefe == 0)
            {
                spf_syn_bedingt_melden(speicher, syntax, knoten->spanne, knoten->anweisung->fehler.meldung);
            }
        }
        else if (dateiebene && knoten->art == AST_KNOTEN_ANWEISUNG_LADE)
        {
            spf_syn_lade_verarbeiten(syntax, knoten, ziel);
        }
        else
        {
            bis_feld_zgr_hinzufügen(speicher, ziel, knoten);
        }
    }
}
