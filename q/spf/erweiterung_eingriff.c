// Eingriffe einer Erweiterung in gewöhnliche Knoten (k/extensions.md 2.3): vor der Prüfung, danach oder statt eines Fehlers.
// Wird von erweiterung.c eingebunden.
//
// Der Ersatz tritt an die Stelle des Knotens und wird normal geprüft. Damit das endet, zählt jeder Knoten, wie viele
// Erweiterungen seiner Datei er je Zeitpunkt hinter sich hat. Neue Knoten erben den Stand des ersetzten, um diese eine
// Erweiterung weiter; so sieht jede auch, was die vorigen geliefert haben.

#define ERW_EINGRIFF_MAX 250 // passt in SYN_knoten_t.eingriffe

// --- Anmelden ------------------------------------------------------------------------------------

static w32
erw_eingriff_möglich(uint32_t zeitpunkt, uint32_t art)
{
    if (zeitpunkt == SSS_STATT_FEHLER)
    {
        return art >= SSS_FEHLER_NAME && art <= SSS_FEHLER_UMWANDLUNG;
    }
    if (zeitpunkt != SSS_VOR_PRÜFUNG && zeitpunkt != SSS_NACH_PRÜFUNG)
    {
        return false;
    }
    switch (art)
    {
        case SSS_KNOTEN_AUSDRUCK_GANZZAHL:
        case SSS_KNOTEN_AUSDRUCK_DEZIMALZAHL:
        case SSS_KNOTEN_AUSDRUCK_TEXT:
        case SSS_KNOTEN_AUSDRUCK_BEZEICHNER:
        case SSS_KNOTEN_AUSDRUCK_BINÄR:
        case SSS_KNOTEN_AUSDRUCK_UNÄR:
        case SSS_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        case SSS_KNOTEN_AUSDRUCK_INDEX:
        case SSS_KNOTEN_AUSDRUCK_AUFRUF:
        case SSS_KNOTEN_AUSDRUCK_KOMPOSITUM:
        case SSS_KNOTEN_AUSDRUCK_AUSFÜHREN:
        case SSS_KNOTEN_AUSDRUCK_ROUTINE:
        case SSS_KNOTEN_AUSDRUCK_ZERLEGEN:
        case SSS_KNOTEN_AUSDRUCK_WEICHE:
        case SSS_KNOTEN_AUSDRUCK_VARIANTE_KURZ:
        case SSS_KNOTEN_AUSDRUCK_VARIANTE_KONSTRUKT:
        case SSS_KNOTEN_AUSDRUCK_ODER_ERGO:
        case SSS_KNOTEN_AUSDRUCK_GENERIK_INSTANZ:
        case SSS_KNOTEN_AUSDRUCK_TYP_ALS:
        case SSS_KNOTEN_AUSDRUCK_UNDEFINIERT:
        case SSS_KNOTEN_AUSDRUCK_EINBETTEN:
        case SSS_KNOTEN_AUSDRUCK_CODE:
        case SSS_KNOTEN_ANWEISUNG_ZUWEISUNG:
        case SSS_KNOTEN_ANWEISUNG_WENN:
        case SSS_KNOTEN_ANWEISUNG_FÜR:
        case SSS_KNOTEN_ANWEISUNG_BLOCK:
        case SSS_KNOTEN_ANWEISUNG_DEKLARATION:
        case SSS_KNOTEN_ANWEISUNG_AUSDRUCK:
        case SSS_KNOTEN_ANWEISUNG_FINAL:
        case SSS_KNOTEN_ANWEISUNG_WEICHE:
        case SSS_KNOTEN_ANWEISUNG_ERGO:
        case SSS_KNOTEN_ANWEISUNG_SOLANGE:
        case SSS_KNOTEN_ANWEISUNG_WEITER:
        case SSS_KNOTEN_ANWEISUNG_SPRUNG:
        case SSS_KNOTEN_ANWEISUNG_RAUS:
        case SSS_KNOTEN_ANWEISUNG_MARKIERUNG:
        case SSS_KNOTEN_ANWEISUNG_AUSGABE:
        case SSS_KNOTEN_ANWEISUNG_WERT:
        case SSS_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG:
        case SSS_KNOTEN_ANWEISUNG_ANNAHME:
        case SSS_KNOTEN_ANWEISUNG_UNERREICHBAR:
        case SSS_KNOTEN_ANWEISUNG_MIT_UMGEBUNG:
        case SSS_KNOTEN_ANWEISUNG_MIT:
        case SSS_KNOTEN_ANWEISUNG_MIT_RAHMEN:
            return true;
        default:
            return false;
    }
}

static void
erw_eingriff(SSS_lauf_t* lauf, uint32_t zeitpunkt, uint32_t art)
{
    if (lauf->phase != ERW_PHASE_ANMELDEN)
    {
        return;
    }
    if (!erw_eingriff_möglich(zeitpunkt, art))
    {
        lauf->eingriff_falsch = true;
        return;
    }
    SPF_eingriff_t neu = { .zeitpunkt = zeitpunkt, .art = art };
    bis_sf_hinzufügen(lauf->speicher, &lauf->erweiterung->eingriffe, neu);
}

static w32
erw_greift_ein(const SPF_erweiterung_t* erweiterung, uint32_t zeitpunkt, uint32_t art)
{
    for (n64 i = 0; i < bis_sf_anzahl(&erweiterung->eingriffe); ++i)
    {
        const SPF_eingriff_t* e = bis_sf_element(&erweiterung->eingriffe, i);
        if (e->zeitpunkt == zeitpunkt && e->art == art)
        {
            return true;
        }
    }
    return false;
}

// --- Auskunft ------------------------------------------------------------------------------------

static SSS_text_t
erw_zieltyp(SSS_lauf_t* lauf)
{
    return erw_text(lauf->ziel != NULL ? sem_typ_kurzname(lauf->speicher, lauf->ziel) : bis_text(""));
}

static SSS_text_t
erw_zeichen(SSS_lauf_t* lauf, SSS_knoten_t* knoten)
{
    (void)lauf;
    const SYN_knoten_t* k = knoten != NULL ? knoten->knoten : NULL;
    const char* erg = "";
    if (k != NULL && k->art == AST_KNOTEN_ANWEISUNG_ZUWEISUNG)
    {
        switch (k->anweisung->zuweisung.op != NULL ? k->anweisung->zuweisung.op->art : SPF_GLIED_ZUWEISUNG)
        {
            case SPF_GLIED_ZUWEISUNG_PLUS:        erg = "+="; break;
            case SPF_GLIED_ZUWEISUNG_MINUS:       erg = "-="; break;
            case SPF_GLIED_ZUWEISUNG_STERN:       erg = "*="; break;
            case SPF_GLIED_ZUWEISUNG_DOPPELPUNKT: erg = ":="; break;
            case SPF_GLIED_ZUWEISUNG_PROZENT:     erg = "%="; break;
            default:                              erg = "="; break;
        }
    }
    else if (k != NULL && k->art == AST_KNOTEN_AUSDRUCK_UNÄR)
    {
        switch (k->ausdruck->unär.op)
        {
            case AST_AUSDRUCK_UNÄR_MINUS:        erg = "-"; break;
            case AST_AUSDRUCK_UNÄR_NEGIERUNG:    erg = "¬"; break;
            case AST_AUSDRUCK_UNÄR_INVERTIERUNG: erg = "~"; break;
            case AST_AUSDRUCK_UNÄR_ADRESSE:      erg = "&"; break;
            case AST_AUSDRUCK_UNÄR_DEREF:        erg = "*"; break;
            default: break;
        }
    }
    else if (k != NULL && k->art == AST_KNOTEN_AUSDRUCK_BINÄR)
    {
        switch (k->ausdruck->binär.op)
        {
            case AST_AUSDRUCK_BINÄR_ADDITION:           erg = "+"; break;
            case AST_AUSDRUCK_BINÄR_SUBTRAKTION:        erg = "-"; break;
            case AST_AUSDRUCK_BINÄR_MULTIPLIKATION:     erg = "*"; break;
            case AST_AUSDRUCK_BINÄR_DIVISION:           erg = ":"; break;
            case AST_AUSDRUCK_BINÄR_MODULO:             erg = "%"; break;
            case AST_AUSDRUCK_BINÄR_GLEICH:             erg = "=="; break;
            case AST_AUSDRUCK_BINÄR_UNGLEICH:           erg = "!="; break;
            case AST_AUSDRUCK_BINÄR_KLEINER:            erg = "<"; break;
            case AST_AUSDRUCK_BINÄR_KLEINER_GLEICH:     erg = "<="; break;
            case AST_AUSDRUCK_BINÄR_GRÖẞER:             erg = ">"; break;
            case AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH:      erg = ">="; break;
            case AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS:  erg = "<|"; break;
            case AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS: erg = "|>"; break;
            case AST_AUSDRUCK_BINÄR_LUND:               erg = "∧"; break;
            case AST_AUSDRUCK_BINÄR_LODER:              erg = "∨"; break;
            case AST_AUSDRUCK_BINÄR_ADD_UMBRUCH:        erg = "+%"; break;
            case AST_AUSDRUCK_BINÄR_SUB_UMBRUCH:        erg = "-%"; break;
            case AST_AUSDRUCK_BINÄR_MUL_UMBRUCH:        erg = "*%"; break;
            case AST_AUSDRUCK_BINÄR_ERFÜLLT:            erg = "|"; break;
            default: break;
        }
    }
    return erw_text(bis_text((char*)erg));
}

// --- Eingreifen ----------------------------------------------------------------------------------

w32
spf_erweiterung_hat_eingriffe(const SEM_t* semantik)
{
    return semantik->schöpfer != NULL && semantik->schöpfer->datei_erweiterungen->eingriffe;
}

SPF_eingriff_stand_t
spf_erweiterung_stand(const SEM_t* semantik)
{
    return (SPF_eingriff_stand_t){
        .meldungen = bis_feld_anzahl(semantik->diagnostik->meldungen),
        .annahmen = bis_feld_anzahl(semantik->annahmen),
        .sprünge = semantik->marken_aktiv ? bis_feld_anzahl(semantik->marken_sprünge) : 0,
        .marken = semantik->marken_aktiv ? bis_feld_anzahl(semantik->marken_deklariert) : 0,
    };
}

SPF_datei_erweiterung_t*
spf_erweiterung_der_datei(const SPF_schöpfer_t* schöpfer, BIS_text_t quelle, g32 versatz, g32 index)
{
    SPF_datei_erweiterungen_t* dateien = schöpfer->datei_erweiterungen;
    for (n64 i = 0; i < bis_sf_anzahl(&dateien->liste); ++i)
    {
        SPF_datei_erweiterung_t* da = bis_sf_element(&dateien->liste, i);
        if (da->überholt || da->erweiterung == NULL || (g64)da->ab > versatz || !bis_text_ist_gleich(da->quelle, quelle))
        {
            continue;
        }
        if (index == 0)
        {
            return da->für != NULL ? da->für : da;
        }
        index -= 1;
    }
    return NULL;
}

static w32
erw_im_bereich(const SPF_spanne_t* innen, const SPF_spanne_t* außen)
{
    return innen->von.versatz >= außen->von.versatz && innen->von.versatz <= außen->bis.versatz &&
        bis_text_ist_gleich(innen->von.quelldatei, außen->von.quelldatei);
}

// Steht unter den Meldungen [ab, bis) ein Fehler im Bereich von `spanne`?
static w32
erw_hat_fehler(const SEM_t* semantik, g32 ab, g32 bis, const SPF_spanne_t* spanne)
{
    for (g32 i = ab; i < bis; ++i)
    {
        const SPF_meldung_t* m = bis_feld_zgr_element(semantik->diagnostik->meldungen, i);
        if (m->fehler->schwere == SPF_DIAGNOSTIK_SCHWERE_FEHLER && (spanne == NULL || erw_im_bereich(&m->spanne, spanne)))
        {
            return true;
        }
    }
    return false;
}

// Was die Prüfung des alten Knotens hinterlassen hat, gilt für den Ersatz nicht. Meldungen von Erweiterungen bleiben, denn
// sie sehen den alten Knoten nicht noch einmal
static void
erw_spuren_entfernen(SEM_t* semantik, const SPF_spanne_t* spanne, const SPF_eingriff_stand_t* stand, g32 meldungen_bis)
{
    BIS_speicher_t* sp = semantik->schöpfer->pspeicher;
    BIS_feld_t* meldungen = &semantik->diagnostik->meldungen;
    BIS_Feld(SPF_meldung_t) übrig = bis_feld_zgr(sp, sizeof(SPF_meldung_t));
    for (g32 i = stand->meldungen; i < bis_feld_anzahl(*meldungen); ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(*meldungen, i);
        if (i >= meldungen_bis || m->fehler->kennung == SPF_FEHLER_KENNUNG_ERWEITERUNG_MELDUNG ||
            !erw_im_bereich(&m->spanne, spanne))
        {
            bis_feld_zgr_hinzufügen(sp, &übrig, m);
        }
    }
    bis_feld_kürzen(meldungen, stand->meldungen);
    for (g32 i = 0; i < bis_feld_anzahl(übrig); ++i)
    {
        bis_feld_zgr_hinzufügen(sp, meldungen, bis_feld_zgr_element(übrig, i));
    }

    if (stand->annahmen < bis_feld_anzahl(semantik->annahmen))
    {
        BIS_Feld(SEM_annahme_t) annahmen = bis_feld_zgr(sp, sizeof(SEM_annahme_t));
        for (g32 i = 0; i < bis_feld_anzahl(semantik->annahmen); ++i)
        {
            SEM_annahme_t* a = bis_feld_zgr_element(semantik->annahmen, i);
            if (i < stand->annahmen || !erw_im_bereich(&a->bedingung->spanne, spanne))
            {
                bis_feld_zgr_hinzufügen(sp, &annahmen, a);
            }
        }
        semantik->annahmen = annahmen;
    }
    if (semantik->marken_aktiv)
    {
        // Lambdas führen eigene Listen: Hier kam seit `stand` nur dazu, was im alten Knoten steht
        bis_feld_kürzen(&semantik->marken_sprünge, stand->sprünge);
        bis_feld_kürzen(&semantik->marken_deklariert, stand->marken);
    }
}

typedef struct ERW_frage_t
{
    uint32_t zeitpunkt;
    uint32_t fehler; // SSS_fehler_e oder 0
    SPF_eingriff_zähler_e zähler;
    SEM_datentyp_t* ziel;
    SPF_eingriff_stand_t stand;
    g32 eigene_ab; // ab hier stehen die Meldungen des Fehlers, um den es geht
} ERW_frage_t;

static w32
erw_kommt_infrage(const SEM_t* semantik, const SYN_knoten_t* knoten, const ERW_frage_t* frage)
{
    g32 anzahl = bis_feld_anzahl(semantik->diagnostik->meldungen);
    switch (frage->zähler)
    {
        case SPF_EINGRIFF_VOR:
            return true;
        case SPF_EINGRIFF_NACH:
        case SPF_EINGRIFF_UMWANDLUNG:
            return !erw_hat_fehler(semantik, frage->stand.meldungen, anzahl, &knoten->spanne);
        case SPF_EINGRIFF_STATT:
            return !erw_hat_fehler(semantik, frage->stand.meldungen, frage->eigene_ab, &knoten->spanne) &&
                erw_hat_fehler(semantik, frage->eigene_ab, anzahl, &knoten->spanne);
    }
    return false;
}

// Fragt eine Erweiterung. Wahr, wenn an der Stelle von `knoten` jetzt etwas anderes steht
static w32
erw_fragen(SEM_t* semantik, SYN_knoten_t* knoten, const ERW_frage_t* frage, SPF_datei_erweiterung_t* von, g32 index)
{
    SPF_schöpfer_t* schöpfer = semantik->schöpfer;
    BIS_speicher_t* sp = schöpfer->pspeicher;
    w32 ist_anweisung = knoten->kategorie == AST_KNOTEN_KATEGORIE_ANWEISUNG;
    uint32_t ort = ist_anweisung ? SSS_ORT_ANWEISUNG : SSS_ORT_AUSDRUCK;

    // Die Erweiterung bekommt eine Kopie, die bleibt, auch wenn sie den Knoten selbst in den Ersatz einsetzt
    SYN_knoten_t* alt = sp->Anfordern(sp, sizeof(SYN_knoten_t));
    *alt = *knoten;
    alt->eingriffe[frage->zähler] = (n8)(index + 1);
    SSS_knoten_t wurzel = { .knoten = alt };
    SSS_lauf_t lauf = {
        .phase = ERW_PHASE_EINGREIFEN, .speicher = sp, .schöpfer = schöpfer, .semantik = semantik, .von = von,
        .erweiterung = von->erweiterung, .diagnostik = semantik->diagnostik, .hier = knoten->spanne,
        .quelle = knoten->spanne.von.quelldatei, .inhalt = knoten->spanne.von.text, .wurzel = &wurzel,
        .zeitpunkt = frage->zeitpunkt, .ziel = frage->ziel,
    };
    memcpy(lauf.stempel, alt->eingriffe, sizeof(lauf.stempel));
    g32 gemeldet = bis_feld_anzahl(semantik->diagnostik->meldungen);
    erw_betreten(schöpfer->erweiterungen);
    SSS_knoten_t* k = lauf.erweiterung->Eingreifen(&erw_ersteller, &lauf, frage->zeitpunkt, frage->fehler, &wurzel);
    erw_verlassen(schöpfer->erweiterungen);

    w32 bleibt = k == NULL || k->knoten == NULL || k->knoten == alt;
    // Eine Vorlage, die kein SSS ist, meldet der Ersteller. Statt eines Fehlers zählt auch, was die Erweiterung selbst meldet
    w32 gescheitert = lauf.fehlerhaft || (frage->zeitpunkt == SSS_STATT_FEHLER &&
        erw_hat_fehler(semantik, gemeldet, bis_feld_anzahl(semantik->diagnostik->meldungen), NULL));
    if (bleibt && !gescheitert)
    {
        if (frage->zeitpunkt != SSS_STATT_FEHLER)
        {
            knoten->eingriffe[frage->zähler] = (n8)(index + 1);
        }
        return false;
    }

    SYN_knoten_t* ersatz = bleibt ? NULL : syn_knoten_klonen(sp, k->knoten);
    if (!bleibt && (!erw_passt_an(ersatz, ort) || ersatz->art == AST_KNOTEN_AUSDRUCK_ERWEITERUNG ||
        ersatz->art == AST_KNOTEN_ANWEISUNG_ERWEITERUNG))
    {
        erw_melden_text(&lauf, knoten->spanne,
            "Die Erweiterung »%s« liefert hier einen Ersatz, der an diese Stelle nicht passt.");
        ersatz = NULL;
    }
    else if (!bleibt && ist_anweisung && semantik->zone == semantik->global && erw_deklariert(ersatz))
    {
        erw_melden_text(&lauf, knoten->spanne, "Die Erweiterung »%s« deklariert erst bei einem Eingriff etwas auf "
            "Dateiebene. Dort müssen alle Namen schon nach dem Lesen feststehen (erweiterung_lesen).");
        ersatz = NULL;
    }
    else if (!bleibt && ist_anweisung && frage->zeitpunkt == SSS_NACH_PRÜFUNG &&
        (erw_deklariert(knoten) || knoten->art == AST_KNOTEN_ANWEISUNG_MARKIERUNG))
    {
        erw_melden_text(&lauf, knoten->spanne, "Die Erweiterung »%s« ersetzt eine Deklaration nach ihrer Prüfung. Das geht "
            "nur davor: Ihr Name ist schon vergeben.");
        ersatz = NULL;
    }
    if (ersatz == NULL)
    {
        ersatz = erw_ungültig(sp, ort, knoten->spanne);
        ersatz->datentyp = semantik->typen.ungültig;
    }
    else if (knoten->art == AST_KNOTEN_ANWEISUNG_BLOCK && ersatz->art != AST_KNOTEN_ANWEISUNG_BLOCK)
    {
        // Wo ein Block steht, etwa als Rumpf, braucht der Senker wieder einen
        SYN_knoten_t* block = syn_anweisung(sp, AST_KNOTEN_ANWEISUNG_BLOCK, knoten->spanne);
        block->anweisung->block.anweisungen = bis_feld_zgr(sp, sizeof(SYN_knoten_t));
        bis_feld_zgr_hinzufügen(sp, &block->anweisung->block.anweisungen, ersatz);
        memcpy(block->eingriffe, lauf.stempel, sizeof(block->eingriffe));
        ersatz = block;
    }
    if (frage->zeitpunkt != SSS_VOR_PRÜFUNG)
    {
        erw_spuren_entfernen(semantik, &knoten->spanne, &frage->stand, gemeldet);
    }
    erw_einsetzen(knoten, ersatz);
    return true;
}

static w32
erw_eingreifen(SEM_t* semantik, SYN_knoten_t* knoten, const ERW_frage_t* frage)
{
    uint32_t art = frage->fehler != 0 ? frage->fehler : (uint32_t)spf_erweiterung_knotenart(knoten->art);
    for (g32 i = knoten->eingriffe[frage->zähler]; i < ERW_EINGRIFF_MAX; ++i)
    {
        SPF_datei_erweiterung_t* von = spf_erweiterung_der_datei(
            semantik->schöpfer, knoten->spanne.von.quelldatei, knoten->spanne.von.versatz, i);
        if (von == NULL)
        {
            break;
        }
        if (!erw_greift_ein(von->erweiterung, frage->zeitpunkt, art) || !erw_kommt_infrage(semantik, knoten, frage))
        {
            continue;
        }
        if (semantik->in_definitionsprüfung > 0)
        {
            // Wie bei einem eigenen Knoten: Was daraus wird, hängt von Typen ab, die erst die Ausprägung kennt
            semantik->unentschieden = true;
            return false;
        }
        if (erw_fragen(semantik, knoten, frage, von, i))
        {
            return true;
        }
    }
    return false;
}

w32
spf_erweiterung_vorher(SEM_t* semantik, SYN_knoten_t* knoten)
{
    // Eine Deklaration auf Dateiebene ist schon bekannt, bevor die Prüfung beginnt
    if (!spf_erweiterung_hat_eingriffe(semantik) ||
        (knoten->kategorie == AST_KNOTEN_KATEGORIE_ANWEISUNG && semantik->zone == semantik->global && erw_deklariert(knoten)))
    {
        return false;
    }
    ERW_frage_t frage = { .zeitpunkt = SSS_VOR_PRÜFUNG, .zähler = SPF_EINGRIFF_VOR };
    return erw_eingreifen(semantik, knoten, &frage);
}

w32
spf_erweiterung_nachher(SEM_t* semantik, SYN_knoten_t* knoten, const SPF_eingriff_stand_t* stand)
{
    ERW_frage_t frage = { .zeitpunkt = SSS_NACH_PRÜFUNG, .zähler = SPF_EINGRIFF_NACH, .stand = *stand };
    return erw_eingreifen(semantik, knoten, &frage);
}

w32
spf_erweiterung_statt_fehler(SEM_t* semantik, SYN_knoten_t* knoten, const SPF_eingriff_stand_t* stand)
{
    ERW_frage_t frage = { .zeitpunkt = SSS_STATT_FEHLER, .fehler = semantik->fehlt, .zähler = SPF_EINGRIFF_STATT,
        .stand = *stand, .eigene_ab = semantik->fehlt_ab };
    return erw_eingreifen(semantik, knoten, &frage);
}

w32
spf_erweiterung_umwandeln(SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* ziel)
{
    if (!spf_erweiterung_hat_eingriffe(semantik) || !Datentyp_Gültig(ziel) || !Datentyp_Gültig(knoten->datentyp))
    {
        return false;
    }
    // Der Wert ist schon geprüft: Welche Listen dabei gewachsen sind, weiß hier niemand mehr
    ERW_frage_t frage = { .zeitpunkt = SSS_STATT_FEHLER, .fehler = SSS_FEHLER_UMWANDLUNG, .ziel = ziel,
        .zähler = SPF_EINGRIFF_UMWANDLUNG, .stand = spf_erweiterung_stand(semantik) };
    frage.stand.meldungen = 0;
    return erw_eingreifen(semantik, knoten, &frage);
}
