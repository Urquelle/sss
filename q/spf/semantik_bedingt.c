// Vom Typ- oder Wertparameter abhängige `#wenn` (k/conditional-compilation.md Abschnitt 7).
// Wird von semantik.c eingebunden.
//
// Solche Bedingungen bleiben im Syntaxbaum stehen und werden an der geklonten Ausprägung entschieden:
// ihre Parameter sind dort in der Zone gebunden. Konstanten, Literale, Wertparameter, Typvergleiche und
// `T | Vertrag` entscheidet der Auswerter hier; ein Teilausdruck mit Aufrufen läuft wie in anderen
// Bedingungen als kleines Programm auf der VM (spf/bedingt.c).
//
// Mit offenen Parametern (Definitionsprüfung) lässt sich nichts entscheiden. Dann wird
// `semantik->unentschieden` gesetzt, und die Meldungen dieser Prüfung werden verworfen: die Routine
// wird nur je Ausprägung geprüft.

typedef enum SEM_bedingt_art_e
{
    SEM_BEDINGT_BOOL,
    SEM_BEDINGT_ZAHL,
    SEM_BEDINGT_DEZIMAL,
    SEM_BEDINGT_TEXT,
    SEM_BEDINGT_CODE, // `text` ist sein Quelltext
    SEM_BEDINGT_VARIANTE, // Wert einer Variante: `typ` und `zahl` (Marke)
    SEM_BEDINGT_KURZ,     // `/Name`
    SEM_BEDINGT_TYP,
} SEM_bedingt_art_e;

typedef struct SEM_bedingt_wert_t
{
    SEM_bedingt_art_e art;
    g64 zahl;
    d64 dezimal;
    BIS_text_t text;
    SEM_datentyp_t* typ;
    SEM_datentyp_t* subjekt; // Ergebnis von `T | Vertrag`: für `T | Gleich ∧ Ordnung`
} SEM_bedingt_wert_t;

static w32 sem_bedingt_auswerten(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_bedingt_wert_t* erg);
static w32 sem_einfügung_einsetzen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* klammer);

// Enthält der Typ einen noch offenen Typparameter?
static w32
sem_enthält_generik_param(const SEM_datentyp_t* dt, g32 tiefe)
{
    if (dt == NULL || tiefe > 16)
    {
        return false;
    }
    if (dt->art == SPF_DATENTYP_ART_GENERIK_PARAM || dt->ist_vorläufig)
    {
        return true;
    }
    if (dt->art == SPF_DATENTYP_ART_ZEIGER)
    {
        return sem_enthält_generik_param(dt->zeiger.basis, tiefe + 1);
    }
    if (dt->art == SPF_DATENTYP_ART_FELD)
    {
        return sem_enthält_generik_param(dt->feld.basis, tiefe + 1);
    }
    if (dt->generik_vorlage != NULL)
    {
        for (g32 i = 0; i < bis_feld_anzahl(dt->generik_typ_args); ++i)
        {
            SEM_datentyp_t* arg = *(SEM_datentyp_t**)bis_feld_zgr_element(dt->generik_typ_args, i);
            if (sem_enthält_generik_param(arg, tiefe + 1))
            {
                return true;
            }
        }
    }
    return false;
}

static void
sem_bedingt_melden(BIS_speicher_t* speicher, SEM_t* semantik, SPF_spanne_t spanne, const char* text)
{
    spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, spanne,
        spf_fehler(speicher, bis_text((char*)text), SPF_FEHLER_KENNUNG_BEDINGT_FEHLER));
}

static w32
sem_bedingt_unentschieden(SEM_t* semantik)
{
    semantik->unentschieden = true;
    return false;
}

static w32
sem_bedingt_typ(SEM_t* semantik, SEM_datentyp_t* dt, SEM_bedingt_wert_t* erg)
{
    if (!Datentyp_Gültig(dt))
    {
        return false;
    }
    if (sem_enthält_generik_param(dt, 0))
    {
        return sem_bedingt_unentschieden(semantik);
    }
    erg->art = SEM_BEDINGT_TYP;
    erg->typ = dt;
    return true;
}

static const SEM_zone_t*
sem_bedingt_programmzone(const SEM_datentyp_t* dt)
{
    const SEM_zone_t* z = dt->modul_zone != NULL ? dt->modul_zone : dt->symbol != NULL ? dt->symbol->zone : NULL;
    while (z != NULL && z->über != NULL && z->über->über != NULL)
    {
        z = z->über;
    }
    return z;
}

static w32 sem_bedingt_typ_gleich(const SEM_t* semantik, SEM_datentyp_t* a, SEM_datentyp_t* b);

// Ein Teilprogramm legt die Typen, die es nennt, neu an; hineingereicht bekommt es die des Hauptprogramms. Beide
// meinen denselben, wenn sie an derselben Stelle deklariert sind
static w32
sem_bedingt_typ_wiedererkannt(const SEM_t* semantik, SEM_datentyp_t* a, SEM_datentyp_t* b)
{
    const SEM_datentyp_t* va = a->generik_vorlage != NULL ? a->generik_vorlage : a;
    const SEM_datentyp_t* vb = b->generik_vorlage != NULL ? b->generik_vorlage : b;
    if (semantik->schöpfer->module->teilprogramm == NULL || va->deklaration == NULL || vb->deklaration == NULL ||
        va->deklaration->spanne.von.versatz != vb->deklaration->spanne.von.versatz ||
        !bis_text_ist_gleich(va->deklaration->spanne.von.quelldatei, vb->deklaration->spanne.von.quelldatei) ||
        sem_bedingt_programmzone(va) == sem_bedingt_programmzone(vb))
    {
        return false;
    }
    if (a->generik_vorlage == NULL || b->generik_vorlage == NULL)
    {
        return a->generik_vorlage == b->generik_vorlage;
    }
    g32 anzahl = bis_feld_anzahl(a->generik_typ_args);
    w32 gleich = anzahl == bis_feld_anzahl(b->generik_typ_args);
    for (g32 i = 0; i < anzahl && gleich; ++i)
    {
        gleich = *(g64*)bis_feld_zgr_element(a->generik_konst_args, i) ==
                *(g64*)bis_feld_zgr_element(b->generik_konst_args, i) &&
            sem_bedingt_typ_gleich(semantik, *(SEM_datentyp_t**)bis_feld_zgr_element(a->generik_typ_args, i),
                *(SEM_datentyp_t**)bis_feld_zgr_element(b->generik_typ_args, i));
    }
    return gleich;
}

static w32
sem_bedingt_typ_gleich(const SEM_t* semantik, SEM_datentyp_t* a, SEM_datentyp_t* b)
{
    if (a == b)
    {
        return true;
    }
    if (a == NULL || b == NULL || a->art != b->art)
    {
        return false;
    }
    if (a->art == SPF_DATENTYP_ART_ZEIGER)
    {
        return a->zeiger.ist_mehrfach == b->zeiger.ist_mehrfach
            && sem_bedingt_typ_gleich(semantik, a->zeiger.basis, b->zeiger.basis);
    }
    if (a->art == SPF_DATENTYP_ART_FELD)
    {
        return a->feld.anzahl == b->feld.anzahl && sem_bedingt_typ_gleich(semantik, a->feld.basis, b->feld.basis);
    }
    if (a->art == SPF_DATENTYP_ART_ROUTINE)
    {
        // Jede Schreibweise legt ihren Typ neu an, auch jeder Alias
        g32 parameter = bis_feld_anzahl(a->routine.parameter);
        g32 rückgaben = sem_routine_rückgaben_anzahl(a);
        w32 gleich = a->routine.ist_c == b->routine.ist_c && parameter == bis_feld_anzahl(b->routine.parameter)
            && rückgaben == sem_routine_rückgaben_anzahl(b);
        for (g32 i = 0; i < parameter && gleich; ++i)
        {
            gleich = sem_bedingt_typ_gleich(semantik, *(SEM_datentyp_t**)bis_feld_zgr_element(a->routine.parameter, i),
                *(SEM_datentyp_t**)bis_feld_zgr_element(b->routine.parameter, i));
        }
        for (g32 i = 0; i < rückgaben && gleich; ++i)
        {
            gleich = sem_bedingt_typ_gleich(semantik, sem_routine_rückgabe(a, i), sem_routine_rückgabe(b, i));
        }
        return gleich;
    }
    return sem_datentyp_ist_gleich_nominal(a, b) || sem_bedingt_typ_wiedererkannt(semantik, a, b);
}

static w32
sem_bedingt_symbol(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_symbol_t* symbol, SEM_bedingt_wert_t* erg)
{
    if (symbol->art == SYM_DATENTYP)
    {
        return sem_bedingt_typ(semantik, symbol->datentyp, erg);
    }
    if (symbol->ist_platzhalter)
    {
        return sem_bedingt_unentschieden(semantik);
    }
    if (symbol->hat_konst_wert)
    {
        erg->art = symbol->datentyp != NULL && symbol->datentyp->art == SPF_DATENTYP_ART_BOOL
            ? SEM_BEDINGT_BOOL : SEM_BEDINGT_ZAHL;
        erg->zahl = symbol->konst_ganz_wert;
        return true;
    }
    if (symbol->konst_ausdruck != NULL && symbol->konst_ausdruck->wert != NULL)
    {
        BIS_wert_t* w = symbol->konst_ausdruck->wert;
        if (symbol->datentyp != NULL && symbol->datentyp->art == SPF_DATENTYP_ART_VARIANTE)
        {
            erg->art = SEM_BEDINGT_VARIANTE;
            erg->typ = symbol->datentyp;
            erg->zahl = w->wert_g64;
            return true;
        }
        switch (w->art)
        {
            case BIS_WERT_ART_WAHRHEITSWERT: erg->art = SEM_BEDINGT_BOOL; erg->zahl = w->wert_w32 != 0; return true;
            case BIS_WERT_ART_GANZZAHL:
                erg->art = symbol->datentyp->art == SPF_DATENTYP_ART_BOOL ? SEM_BEDINGT_BOOL : SEM_BEDINGT_ZAHL;
                erg->zahl = w->wert_g64;
                return true;
            case BIS_WERT_ART_DEZIMALZAHL: erg->art = SEM_BEDINGT_DEZIMAL; erg->dezimal = w->wert_d64; return true;
            case BIS_WERT_ART_TEXT:
                erg->art = symbol->datentyp->art == SPF_DATENTYP_ART_CODE ? SEM_BEDINGT_CODE : SEM_BEDINGT_TEXT;
                erg->text = w->wert_txt;
                return true;
            default: break;
        }
    }
    sem_bedingt_melden(speicher, semantik, knoten->spanne,
        "Die Bedingung von #wenn muss zur Übersetzungszeit feststehen.");
    return false;
}

// Marke der Variante `name` von `typ`
static w32
sem_bedingt_marke(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_datentyp_t* typ, BIS_text_t name, g64* marke)
{
    sem_datentyp_abschließen(speicher, semantik, typ->symbol, typ, false);
    g32 index = sem_datentyp_variante_suchen(typ, name);
    if (index < 0)
    {
        sem_bedingt_melden(speicher, semantik, knoten->spanne, "Diese Variante gibt es im verglichenen Typ nicht.");
        return false;
    }
    SEM_datentyp_variante_eintrag_t* eintrag = bis_feld_zgr_element(typ->variante.einträge, index);
    *marke = eintrag->tag;
    return true;
}

static w32
sem_bedingt_vergleichen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_bedingt_wert_t l,
    SEM_bedingt_wert_t r,
    SEM_bedingt_wert_t* erg)
{
    g32 op = knoten->ausdruck->binär.op;
    w32 gleichheit = op == AST_AUSDRUCK_BINÄR_GLEICH || op == AST_AUSDRUCK_BINÄR_UNGLEICH;
    w32 gleich = false;

    if (l.art == SEM_BEDINGT_KURZ && r.art == SEM_BEDINGT_VARIANTE)
    {
        SEM_bedingt_wert_t tausch = l;
        l = r;
        r = tausch;
    }

    if (gleichheit && l.art == SEM_BEDINGT_TYP && r.art == SEM_BEDINGT_TYP)
    {
        gleich = sem_bedingt_typ_gleich(semantik, l.typ, r.typ);
    }
    else if (gleichheit && l.art == SEM_BEDINGT_VARIANTE && r.art == SEM_BEDINGT_KURZ)
    {
        g64 marke = 0;
        if (!sem_bedingt_marke(speicher, semantik, knoten, l.typ, r.text, &marke))
        {
            return false;
        }
        gleich = marke == l.zahl;
    }
    else if (gleichheit && l.art == SEM_BEDINGT_VARIANTE && r.art == SEM_BEDINGT_VARIANTE && l.typ == r.typ)
    {
        gleich = l.zahl == r.zahl;
    }
    else if (gleichheit && l.art == SEM_BEDINGT_BOOL && r.art == SEM_BEDINGT_BOOL)
    {
        gleich = (l.zahl != 0) == (r.zahl != 0);
    }
    else if (gleichheit && l.art == SEM_BEDINGT_TEXT && r.art == SEM_BEDINGT_TEXT)
    {
        gleich = bis_text_ist_gleich(l.text, r.text);
    }
    else if (!gleichheit && l.art == SEM_BEDINGT_TEXT && r.art == SEM_BEDINGT_TEXT)
    {
        g32 v = bis_text_vergleichen(l.text, r.text);
        erg->art = SEM_BEDINGT_BOOL;
        erg->zahl = op == AST_AUSDRUCK_BINÄR_KLEINER        ? v < 0
                  : op == AST_AUSDRUCK_BINÄR_KLEINER_GLEICH ? v <= 0
                  : op == AST_AUSDRUCK_BINÄR_GRÖẞER         ? v > 0
                                                            : v >= 0;
        return true;
    }
    else if ((l.art == SEM_BEDINGT_ZAHL || l.art == SEM_BEDINGT_DEZIMAL)
             && (r.art == SEM_BEDINGT_ZAHL || r.art == SEM_BEDINGT_DEZIMAL))
    {
        w32 ganz = l.art == SEM_BEDINGT_ZAHL && r.art == SEM_BEDINGT_ZAHL;
        d64 a = l.art == SEM_BEDINGT_ZAHL ? (d64)l.zahl : l.dezimal;
        d64 b = r.art == SEM_BEDINGT_ZAHL ? (d64)r.zahl : r.dezimal;
        w32 kleiner = ganz ? l.zahl < r.zahl : a < b;
        w32 größer = ganz ? l.zahl > r.zahl : a > b;
        gleich = !kleiner && !größer;
        if (!gleichheit)
        {
            erg->art = SEM_BEDINGT_BOOL;
            erg->zahl = op == AST_AUSDRUCK_BINÄR_KLEINER        ? kleiner
                      : op == AST_AUSDRUCK_BINÄR_KLEINER_GLEICH ? !größer
                      : op == AST_AUSDRUCK_BINÄR_GRÖẞER         ? größer
                                                                : !kleiner;
            return true;
        }
    }
    else
    {
        sem_bedingt_melden(speicher, semantik, knoten->spanne, "Diese Werte sind in #wenn nicht vergleichbar.");
        return false;
    }

    erg->art = SEM_BEDINGT_BOOL;
    erg->zahl = op == AST_AUSDRUCK_BINÄR_UNGLEICH ? !gleich : gleich;
    return true;
}

static w32
sem_bedingt_vertrag(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    SYN_knoten_t* knoten,
    SEM_datentyp_t* typ,
    SEM_bedingt_wert_t vertrag,
    SEM_bedingt_wert_t* erg)
{
    if (typ == NULL || vertrag.art != SEM_BEDINGT_TYP || vertrag.typ->art != SPF_DATENTYP_ART_VERTRAG)
    {
        sem_bedingt_melden(speicher, semantik, knoten->spanne, "Erwartet wird 'Typ | Vertrag'.");
        return false;
    }
    erg->art = SEM_BEDINGT_BOOL;
    erg->zahl = sem_schranke_erfüllt(speicher, semantik, typ, vertrag.typ);
    erg->subjekt = typ;
    return true;
}

// Steht in `knoten` ein Aufruf? Dann entscheidet ihn die VM
static w32
sem_bedingt_hat_aufruf(const SYN_knoten_t* knoten)
{
    if (knoten == NULL || knoten->ausdruck == NULL)
    {
        return false;
    }
    switch (knoten->art)
    {
        case AST_KNOTEN_AUSDRUCK_AUFRUF:
        case AST_KNOTEN_AUSDRUCK_CODE:
        case AST_KNOTEN_AUSDRUCK_AUSFÜHREN: return true;
        case AST_KNOTEN_AUSDRUCK_BINÄR:
            return sem_bedingt_hat_aufruf(knoten->ausdruck->binär.links) ||
                sem_bedingt_hat_aufruf(knoten->ausdruck->binär.rechts);
        case AST_KNOTEN_AUSDRUCK_UNÄR: return sem_bedingt_hat_aufruf(knoten->ausdruck->unär.ausdruck);
        case AST_KNOTEN_AUSDRUCK_KLAMMER: return sem_bedingt_hat_aufruf(knoten->ausdruck->klammer.ausdruck);
        case AST_KNOTEN_AUSDRUCK_INDEX:
            return sem_bedingt_hat_aufruf(knoten->ausdruck->index.basis) ||
                sem_bedingt_hat_aufruf(knoten->ausdruck->index.index);
        case AST_KNOTEN_AUSDRUCK_REIHE:
            return sem_bedingt_hat_aufruf(knoten->ausdruck->reihe.min) ||
                sem_bedingt_hat_aufruf(knoten->ausdruck->reihe.max);
        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT: return sem_bedingt_hat_aufruf(knoten->ausdruck->eigenschaft.basis);
        default: return false;
    }
}

// Wert eines auf der VM ausgeführten Teilausdrucks
static w32
sem_bedingt_vm(SEM_t* semantik, SYN_knoten_t* knoten, SEM_bedingt_wert_t* erg)
{
    SYN_knoten_t* ziel = spf_bedingt_abhängig_ausführen(semantik, knoten);
    if (ziel == NULL)
    {
        return false;
    }
    BIS_wert_t* wert = ziel->wert;
    if (ziel->datentyp->art == SPF_DATENTYP_ART_VARIANTE)
    {
        erg->art = SEM_BEDINGT_VARIANTE;
        erg->typ = ziel->datentyp;
        erg->zahl = wert->wert_g64;
        return true;
    }
    switch (wert->art)
    {
        case BIS_WERT_ART_WAHRHEITSWERT: erg->art = SEM_BEDINGT_BOOL; erg->zahl = wert->wert_w32 != 0; break;
        case BIS_WERT_ART_DEZIMALZAHL: erg->art = SEM_BEDINGT_DEZIMAL; erg->dezimal = wert->wert_d64; break;
        case BIS_WERT_ART_TEXT:
            erg->art = ziel->datentyp->art == SPF_DATENTYP_ART_CODE ? SEM_BEDINGT_CODE : SEM_BEDINGT_TEXT;
            erg->text = wert->wert_txt;
            break;
        default:
            erg->art = ziel->datentyp->art == SPF_DATENTYP_ART_BOOL ? SEM_BEDINGT_BOOL : SEM_BEDINGT_ZAHL;
            erg->zahl = wert->wert_g64;
            break;
    }
    return true;
}

static w32
sem_bedingt_binär(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_bedingt_wert_t* erg)
{
    g32 op = knoten->ausdruck->binär.op;
    SEM_bedingt_wert_t l = {0};
    SEM_bedingt_wert_t r = {0};
    if (!sem_bedingt_auswerten(speicher, semantik, knoten->ausdruck->binär.links, &l))
    {
        return false;
    }
    // Ein Aufruf rechts darf sich auf die linke Seite verlassen: `HatFeld(T; »x«) ∧ FeldTyp(T; »x«) == …`
    if (l.art == SEM_BEDINGT_BOOL && l.subjekt == NULL &&
        ((op == AST_AUSDRUCK_BINÄR_LUND && !l.zahl) || (op == AST_AUSDRUCK_BINÄR_LODER && l.zahl)) &&
        sem_bedingt_hat_aufruf(knoten->ausdruck->binär.rechts))
    {
        *erg = l;
        return true;
    }
    if (!sem_bedingt_auswerten(speicher, semantik, knoten->ausdruck->binär.rechts, &r))
    {
        return false;
    }

    if (op == AST_AUSDRUCK_BINÄR_ERFÜLLT)
    {
        return sem_bedingt_vertrag(speicher, semantik, knoten, l.art == SEM_BEDINGT_TYP ? l.typ : NULL, r, erg);
    }

    if (op == AST_AUSDRUCK_BINÄR_LUND || op == AST_AUSDRUCK_BINÄR_LODER)
    {
        // `T | Gleich ∧ Ordnung` wie bei den Schranken
        if (op == AST_AUSDRUCK_BINÄR_LUND && l.subjekt != NULL && r.art == SEM_BEDINGT_TYP)
        {
            SEM_bedingt_wert_t zweiter = {0};
            if (!sem_bedingt_vertrag(speicher, semantik, knoten, l.subjekt, r, &zweiter))
            {
                return false;
            }
            r = zweiter;
        }
        if (l.art != SEM_BEDINGT_BOOL || r.art != SEM_BEDINGT_BOOL)
        {
            sem_bedingt_melden(speicher, semantik, knoten->spanne, "'∧' und '∨' erwarten Bool.");
            return false;
        }
        erg->art = SEM_BEDINGT_BOOL;
        erg->zahl = op == AST_AUSDRUCK_BINÄR_LUND ? (l.zahl && r.zahl) : (l.zahl || r.zahl);
        erg->subjekt = l.subjekt;
        return true;
    }

    if (op >= AST_AUSDRUCK_BINÄR_GLEICH && op <= AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH)
    {
        return sem_bedingt_vergleichen(speicher, semantik, knoten, l, r, erg);
    }

    if (l.art == SEM_BEDINGT_ZAHL && r.art == SEM_BEDINGT_ZAHL)
    {
        unsigned long long a = (unsigned long long)l.zahl;
        unsigned long long b = (unsigned long long)r.zahl;
        erg->art = SEM_BEDINGT_ZAHL;
        switch (op)
        {
            case AST_AUSDRUCK_BINÄR_ADDITION: erg->zahl = (g64)(a + b); return true;
            case AST_AUSDRUCK_BINÄR_SUBTRAKTION: erg->zahl = (g64)(a - b); return true;
            case AST_AUSDRUCK_BINÄR_MULTIPLIKATION: erg->zahl = (g64)(a * b); return true;
            case AST_AUSDRUCK_BINÄR_DIVISION:
            case AST_AUSDRUCK_BINÄR_MODULO:
                if (r.zahl == 0 || (r.zahl == -1 && a == (1ULL << 63)))
                {
                    sem_bedingt_melden(speicher, semantik, knoten->spanne, "Division durch null oder Überlauf.");
                    return false;
                }
                erg->zahl = op == AST_AUSDRUCK_BINÄR_DIVISION ? l.zahl / r.zahl : l.zahl % r.zahl;
                return true;
            default: break;
        }
    }

    sem_bedingt_melden(speicher, semantik, knoten->spanne,
        "Diese Verknüpfung ist in einer vom Parameter abhängigen Bedingung nicht möglich.");
    return false;
}

// INFO: die Verschachtelungstiefe ist durch den Ausdrucksparser begrenzt
static w32
sem_bedingt_auswerten(
    BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, SEM_bedingt_wert_t* erg)
{
    // `∧`, `∨`, `¬` und Klammern zerlegt der Auswerter selbst, damit daneben `T | Vertrag` stehen kann
    w32 verknüpfung = knoten->art == AST_KNOTEN_AUSDRUCK_KLAMMER ||
        (knoten->art == AST_KNOTEN_AUSDRUCK_BINÄR && (knoten->ausdruck->binär.op == AST_AUSDRUCK_BINÄR_LUND ||
            knoten->ausdruck->binär.op == AST_AUSDRUCK_BINÄR_LODER)) ||
        (knoten->art == AST_KNOTEN_AUSDRUCK_UNÄR && knoten->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_NEGIERUNG);
    if (!verknüpfung && sem_bedingt_hat_aufruf(knoten))
    {
        return sem_bedingt_vm(semantik, knoten, erg);
    }

    switch (knoten->art)
    {
        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            BIS_text_t name = knoten->ausdruck->bezeichner.wert;
            if (bis_text_ist_gleich(name, bis_text(SCHLÜSSELWORT_WAHR)) ||
                bis_text_ist_gleich(name, bis_text(SCHLÜSSELWORT_UNWAHR)))
            {
                erg->art = SEM_BEDINGT_BOOL;
                erg->zahl = bis_text_ist_gleich(name, bis_text(SCHLÜSSELWORT_WAHR));
                return true;
            }
            SEM_symbol_t* symbol = sem_bezeichner_analysieren(speicher, semantik, name);
            if (!Symbol_Gültig(symbol) && sem_lokalen_namen_melden(speicher, semantik, NULL, name, knoten->spanne))
            {
                return false;
            }
            if (!Symbol_Gültig(symbol))
            {
                spf_diagnostik_melden_fehler_unbekannter_bezeichner(
                    speicher, semantik->diagnostik, knoten->spanne, name);
                sem_korrektur_name(speicher, semantik, semantik->zone, name, false);
                return false;
            }
            sem_verweis(semantik, knoten->spanne, symbol);
            return sem_bedingt_symbol(speicher, semantik, knoten, symbol, erg);
        }

        case AST_KNOTEN_AUSDRUCK_GANZZAHL:
            erg->art = SEM_BEDINGT_ZAHL;
            erg->zahl = knoten->ausdruck->ganzzahl.normiert;
            return true;

        case AST_KNOTEN_AUSDRUCK_DEZIMALZAHL:
            erg->art = SEM_BEDINGT_DEZIMAL;
            erg->dezimal = knoten->ausdruck->dezimalzahl.wert;
            return true;

        case AST_KNOTEN_AUSDRUCK_TEXT:
            erg->art = SEM_BEDINGT_TEXT;
            erg->text = knoten->ausdruck->text.wert;
            return true;

        case AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ:
            erg->art = SEM_BEDINGT_KURZ;
            erg->text = knoten->ausdruck->variante_kurz.name;
            return true;

        case AST_KNOTEN_AUSDRUCK_KLAMMER:
        {
            if (knoten->ausdruck->klammer.einfügung == NULL)
            {
                return sem_bedingt_auswerten(speicher, semantik, knoten->ausdruck->klammer.ausdruck, erg);
            }
            if (!sem_einfügung_einsetzen(speicher, semantik, knoten))
            {
                return false;
            }
            // Was die VM hier braucht, steht im eingefügten Text
            const SYN_knoten_t* direktive = knoten->ausdruck->klammer.einfügung;
            SPF_syntax_t* text = direktive->anweisung->bedingt.einfügung->syntax;
            SYN_knoten_t* umgebend = syn_anweisung_bedingt(speicher, direktive->spanne);
            umgebend->herkunft = text;
            umgebend->glied_ende = bis_feld_anzahl(text->glieder);
            SYN_knoten_t* vorher = semantik->bedingt_wenn;
            semantik->bedingt_wenn = umgebend;
            w32 bekannt = sem_bedingt_auswerten(speicher, semantik, knoten->ausdruck->klammer.ausdruck, erg);
            semantik->bedingt_wenn = vorher;
            return bekannt;
        }

        case AST_KNOTEN_AUSDRUCK_TYP:
        case AST_KNOTEN_AUSDRUCK_INDEX:
        case AST_KNOTEN_AUSDRUCK_GENERIK_INSTANZ:
            return sem_bedingt_typ(semantik, sem_generik_typ_argument(speicher, semantik, knoten), erg);

        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            // `Farbe/Rot`, `Modul/NAME`, `G32/MAX`, `T/BITS` oder assoziierte Konstante `Typ/NAME`
            SYN_knoten_t* basis = knoten->ausdruck->eigenschaft.basis;
            SYN_knoten_t* name = knoten->ausdruck->eigenschaft.eigenschaft;
            if (basis->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER || name->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
            {
                break;
            }
            BIS_text_t mname = name->ausdruck->bezeichner.wert;
            SEM_symbol_t* b = sem_bezeichner_analysieren(speicher, semantik, basis->ausdruck->bezeichner.wert);
            if (Symbol_Gültig(b) && b->art == SYM_MODUL && b->zone != NULL)
            {
                SEM_symbol_t* s = sem_modul_symbol(b->zone, mname);
                if (s == NULL && sem_lokalen_namen_melden(speicher, semantik, b->zone, mname, name->spanne))
                {
                    return false;
                }
                if (s != NULL)
                {
                    sem_verweis(semantik, basis->spanne, b);
                    sem_verweis(semantik, name->spanne, s);
                    return sem_bedingt_symbol(speicher, semantik, knoten, s, erg);
                }
            }
            if (Symbol_Gültig(b) && b->art == SYM_DATENTYP && Datentyp_Gültig(b->datentyp))
            {
                if (b->datentyp->art == SPF_DATENTYP_ART_GENERIK_PARAM)
                {
                    return sem_bedingt_unentschieden(semantik);
                }
                SEM_typkonst_t tk = {0};
                if (sem_typkonstante_suchen(b->datentyp, mname, &tk))
                {
                    SEM_datentyp_t* kdt = tk.typ_ist_n64 ? semantik->typen.n64 : b->datentyp;
                    sem_verweis(semantik, basis->spanne, b);
                    sem_verweis_auf(semantik, mname, name->spanne, spf_spanne(), SPF_NAME_KONSTANTE, kdt);
                    if (tk.art == SPF_TYPKONST_GANZ)
                    {
                        erg->art = SEM_BEDINGT_ZAHL;
                        erg->zahl = tk.unten;
                        return true;
                    }
                    if (tk.art == SPF_TYPKONST_DEZIMAL)
                    {
                        erg->art = SEM_BEDINGT_DEZIMAL;
                        erg->dezimal = tk.dezimal;
                        return true;
                    }
                    // 128-Bit-Konstanten (G128/N128 MIN/MAX) über die VM auswerten
                    return sem_bedingt_vm(semantik, knoten, erg);
                }
                if (b->datentyp->art == SPF_DATENTYP_ART_VARIANTE)
                {
                    erg->art = SEM_BEDINGT_VARIANTE;
                    erg->typ = b->datentyp;
                    sem_verweis(semantik, basis->spanne, b);
                    sem_verweis_glied(semantik, b->datentyp, mname, name->spanne);
                    return sem_bedingt_marke(
                        speicher, semantik, knoten, b->datentyp, mname, &erg->zahl);
                }
                // Assoziierter Typ `Ego/Element`
                SEM_datentyp_t* assoziiert = sem_assoz_typ_suchen(semantik, b->datentyp, NULL, mname);
                if (assoziiert != NULL)
                {
                    sem_verweis(semantik, basis->spanne, b);
                    sem_verweis_auf(semantik, mname, name->spanne, name->spanne, SPF_NAME_TYP, assoziiert);
                    return sem_bedingt_typ(semantik, assoziiert, erg);
                }
                // Assoziierte Konstante aus `impl`, auch dem einer eingebetteten Schablone
                w32 mehrere = false;
                SEM_datentyp_t* bei_ego = NULL;
                SEM_datentyp_t* besitzer = sem_assoziiert_besitzer(
                    speicher, semantik, b->datentyp, mname, 0, &mehrere, &bei_ego);
                besitzer = besitzer != NULL ? besitzer : b->datentyp;
                for (n64 ii = 0; ii < bis_sf_anzahl(&semantik->impls); ++ii)
                {
                    SEM_impl_eintrag_t* imp = bis_sf_element(&semantik->impls, ii);
                    if (imp->ist_generisch_vorlage || imp->ziel_typ == NULL) continue;
                    if (!sem_datentyp_ist_gleich_nominal(imp->ziel_typ, besitzer)) continue;
                    for (n64 ki = 0; ki < bis_sf_anzahl(&imp->assoziierte_konstanten); ++ki)
                    {
                        SEM_impl_assoz_konst_t* ak = bis_sf_element(&imp->assoziierte_konstanten, ki);
                        if (bis_text_ist_gleich(ak->name, mname))
                        {
                            sem_verweis(semantik, basis->spanne, b);
                            sem_verweis_auf(semantik, mname, name->spanne, ak->spanne, SPF_NAME_KONSTANTE, ak->datentyp);
                            if (ak->hat_wert)
                            {
                                erg->art = SEM_BEDINGT_ZAHL;
                                erg->zahl = ak->wert;
                                return true;
                            }
                            if (ak->ausdruck != NULL)
                            {
                                return sem_bedingt_auswerten(speicher, semantik, ak->ausdruck, erg);
                            }
                        }
                    }
                }
            }
            break;
        }

        case AST_KNOTEN_AUSDRUCK_UNÄR:
        {
            g32 op = knoten->ausdruck->unär.op;
            if (op == AST_AUSDRUCK_UNÄR_DEREF) // `*G32`
            {
                return sem_bedingt_typ(semantik, sem_generik_typ_argument(speicher, semantik, knoten), erg);
            }
            SEM_bedingt_wert_t wert = {0};
            if (!sem_bedingt_auswerten(speicher, semantik, knoten->ausdruck->unär.ausdruck, &wert))
            {
                return false;
            }
            if (op == AST_AUSDRUCK_UNÄR_NEGIERUNG && wert.art == SEM_BEDINGT_BOOL)
            {
                erg->art = SEM_BEDINGT_BOOL;
                erg->zahl = !wert.zahl;
                return true;
            }
            if (op == AST_AUSDRUCK_UNÄR_MINUS && wert.art == SEM_BEDINGT_ZAHL)
            {
                erg->art = SEM_BEDINGT_ZAHL;
                erg->zahl = (g64)(0ULL - (unsigned long long)wert.zahl);
                return true;
            }
            break;
        }

        case AST_KNOTEN_AUSDRUCK_BINÄR:
            return sem_bedingt_binär(speicher, semantik, knoten, erg);

        case AST_KNOTEN_AUSDRUCK_CODE:
            if (bis_feld_anzahl(knoten->ausdruck->code->lücken) > 0)
            {
                return sem_bedingt_vm(semantik, knoten, erg);
            }
            erg->art = SEM_BEDINGT_CODE;
            erg->text = knoten->ausdruck->code->ende;
            return true;

        default:
            break;
    }

    sem_bedingt_melden(speicher, semantik, knoten->spanne,
        "In einer vom Parameter abhängigen Bedingung sind nur Konstanten, Literale, Wertparameter, "
        "Typvergleiche, 'T | Vertrag' und Aufrufe erlaubt.");
    return false;
}

// `unwahr`, wenn sich die Bedingung nicht entscheiden lässt (gemeldet oder noch offen)
static w32
sem_bedingt_entscheiden(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, w32* wahr)
{
    // `#annahme` prüft das Hauptprogramm. Im Teilprogramm einer Bedingung riefe sie sich selbst auf, sobald die
    // Bedingung nach dem Typ fragt, in dessen Methode sie steht
    if (knoten->anweisung->bedingt.ist_annahme && semantik->ist_teilprogramm)
    {
        semantik->unentschieden = semantik->unentschieden || semantik->in_definitionsprüfung > 0;
        *wahr = true;
        return semantik->in_definitionsprüfung == 0;
    }
    SYN_knoten_t* bedingung = knoten->anweisung->bedingt.bedingung;
    SEM_bedingt_wert_t wert = {0};
    SYN_knoten_t* vorher = semantik->bedingt_wenn;
    semantik->bedingt_wenn = knoten;
    w32 entschieden = sem_bedingt_auswerten(speicher, semantik, bedingung, &wert);
    semantik->bedingt_wenn = vorher;
    if (!entschieden)
    {
        return false;
    }
    if (wert.art != SEM_BEDINGT_BOOL)
    {
        sem_bedingt_melden(speicher, semantik, bedingung->spanne, knoten->anweisung->bedingt.ist_annahme
            ? "Die Bedingung von #annahme muss Bool sein." : "Die Bedingung von #wenn muss Bool sein.");
        return false;
    }
    *wahr = wert.zahl != 0;
    return true;
}

// Der gewählte Zweig; bei einem `#einfügen` der Code, den sein Text ergibt. `unwahr` wie bei sem_bedingt_entscheiden
static w32
sem_bedingt_zweig(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten, BIS_feld_t* zweig)
{
    if (knoten->anweisung->bedingt.einfügung == NULL)
    {
        w32 wahr = false;
        if (!sem_bedingt_entscheiden(speicher, semantik, knoten, &wahr))
        {
            return false;
        }
        *zweig = wahr ? knoten->anweisung->bedingt.dann : knoten->anweisung->bedingt.sonst;
        return true;
    }
    SEM_bedingt_wert_t wert = {0};
    SYN_knoten_t* vorher = semantik->bedingt_wenn;
    semantik->bedingt_wenn = knoten;
    w32 bekannt = sem_bedingt_auswerten(speicher, semantik, knoten->anweisung->bedingt.bedingung, &wert);
    semantik->bedingt_wenn = vorher;
    if (!bekannt)
    {
        return false;
    }
    if (wert.art != SEM_BEDINGT_TEXT && wert.art != SEM_BEDINGT_CODE)
    {
        sem_bedingt_melden(speicher, semantik, knoten->spanne, "#einfügen erwartet einen Text oder Code.");
        return false;
    }
    return spf_bedingt_abhängig_einfügen(semantik, knoten, wert.text, zweig);
}

// Sorgt dafür, dass ein `#einfügen` im Ausdruck (`klammer`) seinen Inhalt hat: den aus der Auflösung oder den dieser
// Ausprägung. `unwahr`: gescheitert (gemeldet) oder mit offenen Parametern noch nicht zu entscheiden
static w32
sem_einfügung_einsetzen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* klammer)
{
    SYN_ausdruck_t* a = klammer->ausdruck;
    if (a->klammer.ausdruck->art != AST_KNOTEN_AUSDRUCK_UNGÜLTIG)
    {
        return true;
    }
    SYN_knoten_t* e = a->klammer.einfügung;
    if (e->anweisung->bedingt.entschieden || !e->anweisung->bedingt.abhängig)
    {
        // Eine Kopie von vor der Auflösung, z. B. der Standardwert von `a, b | G32 = …`
        if (bis_feld_anzahl(e->anweisung->bedingt.dann) > 0)
        {
            a->klammer.ausdruck = syn_knoten_klonen(speicher, bis_feld_zgr_element(e->anweisung->bedingt.dann, 0));
            return true;
        }
        if (semantik->ist_teilprogramm) // im Hauptprogramm steht die Meldung schon, dieses darf nicht laufen
        {
            sem_bedingt_melden(speicher, semantik, klammer->spanne, "Dieses #einfügen ergab keinen Ausdruck.");
        }
        return false;
    }

    // Die Ausprägungen teilen sich den Knoten der Vorlage
    SYN_knoten_t* eigene = syn_knoten_klonen(speicher, e);
    BIS_Feld(SYN_knoten_t*) zweig = {0};
    if (!sem_bedingt_zweig(speicher, semantik, eigene, &zweig) || bis_feld_anzahl(zweig) == 0)
    {
        return false;
    }
    eigene->anweisung->bedingt.entschieden = true;
    eigene->anweisung->bedingt.wahr = true;
    a->klammer.einfügung = eigene;
    a->klammer.ausdruck = bis_feld_zgr_element(zweig, 0);
    return true;
}

// Setzt ein, bevor die Semantik die Form der Kinder ansieht (Lambda, Kompositum, Bereich). Was scheitert, meldet erst
// die Prüfung des Kindes selbst
static void
sem_einfügungen_der_kinder(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    BIS_Feld(SYN_platz_t) plätze = syn_kinder_sammeln(speicher, knoten);
    for (g32 i = 0; i < bis_feld_anzahl(plätze); ++i)
    {
        SYN_knoten_t* k = ((SYN_platz_t*)bis_feld_zgr_element(plätze, i))->kind;
        if (k->art == AST_KNOTEN_DEKLARATION_VARIABLE && knoten->art == AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            sem_einfügungen_der_kinder(speicher, semantik, k);
        }
        for (; k->art == AST_KNOTEN_AUSDRUCK_KLAMMER; k = k->ausdruck->klammer.ausdruck)
        {
            g32 vorher = bis_feld_anzahl(semantik->diagnostik->meldungen);
            if (k->ausdruck->klammer.einfügung != NULL && !sem_einfügung_einsetzen(speicher, semantik, k))
            {
                bis_feld_kürzen(&semantik->diagnostik->meldungen, vorher);
                break;
            }
        }
    }
}

static void
sem_bedingt_fehler_knoten(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* knoten)
{
    spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, knoten->spanne,
        spf_fehler(speicher, knoten->anweisung->fehler.meldung, SPF_FEHLER_KENNUNG_BEDINGT_FEHLER));
}

static void
sem_bedingt_knoten_anfügen(
    BIS_speicher_t* speicher, SEM_t* semantik, BIS_Feld(SYN_knoten_t*) quelle, BIS_Feld(SYN_knoten_t*)* ziel)
{
    for (g32 i = 0; i < bis_feld_anzahl(quelle); ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(quelle, i);
        if (k->art == AST_KNOTEN_ANWEISUNG_BEDINGT)
        {
            BIS_Feld(SYN_knoten_t*) zweig = {0};
            if (sem_bedingt_zweig(speicher, semantik, k, &zweig))
            {
                sem_bedingt_knoten_anfügen(speicher, semantik, zweig, ziel);
            }
        }
        else if (k->art == AST_KNOTEN_ANWEISUNG_FEHLER)
        {
            sem_bedingt_fehler_knoten(speicher, semantik, k);
        }
        else
        {
            bis_feld_zgr_hinzufügen(speicher, ziel, k);
        }
    }
}

// Ersetzt in einem Block das `#wenn` bzw. `#fehler` an Stelle `stelle`: erst hier, damit die
// Bedingung die davor deklarierten lokalen Konstanten sieht
static void
sem_bedingt_ersetzen(BIS_speicher_t* speicher, SEM_t* semantik, BIS_Feld(SYN_knoten_t*)* liste, g32 stelle)
{
    BIS_Feld(SYN_knoten_t*) neu = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    for (g32 i = 0; i < bis_feld_anzahl(*liste); ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(*liste, i);
        if (i != stelle)
        {
            bis_feld_zgr_hinzufügen(speicher, &neu, k);
            continue;
        }
        if (k->art == AST_KNOTEN_ANWEISUNG_FEHLER)
        {
            sem_bedingt_fehler_knoten(speicher, semantik, k);
            continue;
        }
        BIS_Feld(SYN_knoten_t*) zweig = {0};
        if (sem_bedingt_zweig(speicher, semantik, k, &zweig))
        {
            for (g32 z = 0; z < bis_feld_anzahl(zweig); ++z)
            {
                bis_feld_zgr_hinzufügen(speicher, &neu, bis_feld_zgr_element(zweig, z));
            }
        }
    }
    *liste = neu;
}

static w32
sem_hat_abhängiges_wenn(BIS_Feld(SYN_knoten_t*) liste)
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

// Legt die abhängigen `#wenn` einer Liste in der aktuellen Zone flach
static void
sem_bedingt_flachlegen(BIS_speicher_t* speicher, SEM_t* semantik, BIS_Feld(SYN_knoten_t*)* liste)
{
    if (!sem_hat_abhängiges_wenn(*liste))
    {
        return;
    }
    BIS_Feld(SYN_knoten_t*) flach = bis_feld_zgr(speicher, sizeof(SYN_knoten_t));
    sem_bedingt_knoten_anfügen(speicher, semantik, *liste, &flach);
    *liste = flach;
}

static void
sem_bedingt_einträge_anfügen(
    BIS_speicher_t* speicher,
    SEM_t* semantik,
    BIS_Feld(SYN_variante_eintrag_t*) quelle,
    BIS_Feld(SYN_variante_eintrag_t*)* ziel)
{
    for (g32 i = 0; i < bis_feld_anzahl(quelle); ++i)
    {
        SYN_variante_eintrag_t* e = bis_feld_zgr_element(quelle, i);
        if (e->art != SYN_VARIANTE_EINTRAG_BEDINGT)
        {
            if (e->art == SYN_VARIANTE_EINTRAG_FELDER)
            {
                sem_bedingt_flachlegen(speicher, semantik, &e->felder);
            }
            bis_feld_zgr_hinzufügen(speicher, ziel, e);
            continue;
        }
        if (e->bedingt->art == AST_KNOTEN_ANWEISUNG_FEHLER)
        {
            sem_bedingt_fehler_knoten(speicher, semantik, e->bedingt);
            continue;
        }
        BIS_Feld(SYN_variante_eintrag_t*) zweig = {0};
        if (sem_bedingt_zweig(speicher, semantik, e->bedingt, &zweig))
        {
            sem_bedingt_einträge_anfügen(speicher, semantik, zweig, ziel);
        }
    }
}

// Enthält die Vorlage (`schablone` oder `variante`) ein abhängiges `#wenn`?
static w32
sem_vorlage_hat_abhängiges_wenn(const SYN_knoten_t* dekl)
{
    if (dekl->art == AST_KNOTEN_DEKLARATION_SCHABLONE)
    {
        return sem_hat_abhängiges_wenn(dekl->deklaration->schablone.eigenschaften);
    }
    if (dekl->art == AST_KNOTEN_DEKLARATION_VEREINIGUNG)
    {
        return sem_hat_abhängiges_wenn(dekl->deklaration->vereinigung.eigenschaften);
    }
    if (dekl->art == AST_KNOTEN_DEKLARATION_VARIANTE)
    {
        BIS_Feld(SYN_variante_eintrag_t*) einträge = dekl->deklaration->variante.ausdruck->ausdruck->variante.einträge;
        for (g32 i = 0; i < bis_feld_anzahl(einträge); ++i)
        {
            SYN_variante_eintrag_t* e = bis_feld_zgr_element(einträge, i);
            if (e->art == SYN_VARIANTE_EINTRAG_BEDINGT
                || (e->art == SYN_VARIANTE_EINTRAG_FELDER && sem_hat_abhängiges_wenn(e->felder)))
            {
                return true;
            }
        }
    }
    return false;
}

// Entscheidet die `#wenn` einer geklonten Vorlage in der Zone mit den gebundenen Parametern
static void
sem_vorlage_flachlegen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* klon)
{
    if (klon->art == AST_KNOTEN_DEKLARATION_SCHABLONE)
    {
        sem_bedingt_flachlegen(speicher, semantik, &klon->deklaration->schablone.eigenschaften);
        return;
    }
    if (klon->art == AST_KNOTEN_DEKLARATION_VEREINIGUNG)
    {
        sem_bedingt_flachlegen(speicher, semantik, &klon->deklaration->vereinigung.eigenschaften);
        return;
    }
    if (klon->art != AST_KNOTEN_DEKLARATION_VARIANTE)
    {
        return;
    }
    SYN_ausdruck_t* variante = klon->deklaration->variante.ausdruck->ausdruck;
    BIS_Feld(SYN_variante_eintrag_t*) flach = bis_feld_zgr(speicher, sizeof(SYN_variante_eintrag_t));
    sem_bedingt_einträge_anfügen(speicher, semantik, variante->variante.einträge, &flach);
    variante->variante.einträge = flach;
}

// Entfernt die seit `ab` gemeldeten Meldungen innerhalb von `spanne`
static void
sem_meldungen_verwerfen(BIS_speicher_t* speicher, SEM_t* semantik, g32 ab, SPF_spanne_t spanne)
{
    BIS_feld_t alle = semantik->diagnostik->meldungen;
    BIS_feld_t behalten = bis_feld_zgr(speicher, sizeof(SPF_meldung_t));
    for (g32 i = 0; i < bis_feld_anzahl(alle); ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(alle, i);
        if (i >= ab && bis_text_ist_gleich(m->spanne.von.quelldatei, spanne.von.quelldatei)
            && m->spanne.von.versatz >= spanne.von.versatz && m->spanne.von.versatz <= spanne.bis.versatz)
        {
            continue;
        }
        bis_feld_zgr_hinzufügen(speicher, &behalten, m);
    }
    semantik->diagnostik->meldungen = behalten;
}
