// Ersetzt kurze Verzweigungen durch eine Auswahl (If-Umwandlung). Teil von opt.c.
//
// `wenn x > hoch { hoch = x. }` springt bei zufälligen Zahlen oft falsch voraus, und das kostet ein Vielfaches der
// Rechnung. Ohne Sprung rechnet der Prozessor beide Seiten und behält einen Wert (CMOV). Das lohnt nur, wenn die Seiten
// fast nichts kosten und nichts bewirken.
//
// Eine Rechnung, die bei Überlauf anhält, darf nicht auf Verdacht laufen. Aus `wenn x > 100 { s = s + n. }` wird darum
// s = s + (x > 100 ? n : 0): Die geprüfte Rechnung läuft immer, und mit 0 hält sie nie an.
//
// SPF_IR_OP_WÄHLEN kennt nur das x64-Backend. Es ruft den Durchlauf kurz vor der Befehlsauswahl auf und bekommt eine
// Kopie der Routine: Dasselbe Modul kann danach noch in die VM oder an ein anderes Ziel gehen.

enum
{
    WÄ_MAX_BEFEHLE = 2, // so viele Befehle beider Seiten zusammen laufen danach immer; Konstanten zählen nicht
    WÄ_MAX_WERTE = 2,   // so viele Werte wählt eine Verzweigung höchstens aus
    WÄ_MAX_RUNDEN = 4,  // aus einer inneren Verzweigung wird erst dann eine äußere kurz genug
};

// Eine Seite der Verzweigung: ein eigener kurzer Block oder gleich der Sprung zum Zusammenfluss
typedef struct OPT_seite_t
{
    g32 block;      // UNGÜLTIG: kein eigener Block
    g32 ziel;
    g32 arg_start;
    g32 arg_anzahl;
    g32 befehle;
    const SPF_ir_anweisung_t* geprüfte; // ihr letzter Befehl, wenn er bei Überlauf anhält, sonst NULL
} OPT_seite_t;

static w32
wä_typ_passt(SPF_ir_typ_e typ)
{
    return typ == SPF_IR_TYP_BOOL || (spf_ir_typ_ist_ganzzahl(typ) && !spf_ir_typ_ist_128(typ));
}

static w32
wä_ist_konstante(SPF_ir_op_e op)
{
    return op == SPF_IR_OP_KONST_GANZ || op == SPF_IR_OP_KONST_BOOL;
}

// Darf der Befehl auch laufen, wenn sein Ergebnis niemand will, und kostet er höchstens einen Takt?
static w32
wä_ist_billig(const SPF_ir_routine_t* r, const SPF_ir_anweisung_t* a, w32 geprüft)
{
    switch (a->op)
    {
        case SPF_IR_OP_KONST_GANZ:
        case SPF_IR_OP_KONST_BOOL:
        case SPF_IR_OP_KOPIE:
        case SPF_IR_OP_WANDELN:
        case SPF_IR_OP_ADD:
        case SPF_IR_OP_SUB:
        case SPF_IR_OP_NEG:
        case SPF_IR_OP_ADD_UMBRUCH:
        case SPF_IR_OP_SUB_UMBRUCH:
        case SPF_IR_OP_BIT_NICHT:
        case SPF_IR_OP_BIT_UND:
        case SPF_IR_OP_BIT_ODER:
        case SPF_IR_OP_BIT_XOR:
            return opt_anweisung_ist_rein(a, geprüft) && a->ziel >= 0 && wä_typ_passt(a->typ) &&
                (a->op1 < 0 || wä_typ_passt(bis_sf_wert(&r->wert_typen, (n64)a->op1)));
        default:
            return false;
    }
}

// Hält bei Überlauf an, aber nie, wenn op2 null ist
static w32
wä_ist_geprüfte_summe(const SPF_ir_anweisung_t* a, w32 geprüft)
{
    return geprüft && (a->op == SPF_IR_OP_ADD || a->op == SPF_IR_OP_SUB) && a->ziel >= 0 &&
        spf_ir_typ_ist_ganzzahl(a->typ) && !spf_ir_typ_ist_128(a->typ);
}

static OPT_seite_t
wä_seite(SPF_ir_routine_t* r, g32 von, g32 ziel, g32 arg_start, g32 arg_anzahl, w32 geprüft)
{
    OPT_seite_t direkt = {
        .block = SPF_IR_BLOCK_UNGÜLTIG, .ziel = ziel, .arg_start = arg_start, .arg_anzahl = arg_anzahl
    };
    SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)ziel);
    n64 anzahl = bis_sf_anzahl(&b->anweisungen);
    if (ziel == von || ziel == 0 || arg_anzahl > 0 || bis_sf_anzahl(&b->parameter) > 0 ||
        bis_sf_anzahl(&b->vorgänger) != 1 || anzahl == 0)
    {
        return direkt;
    }
    const SPF_ir_anweisung_t* schluss = bis_sf_letztes(&b->anweisungen);
    if (schluss->op != SPF_IR_OP_SPRUNG)
    {
        return direkt;
    }
    OPT_seite_t seite = {
        .block = ziel, .ziel = schluss->block_dann, .arg_start = schluss->arg_start, .arg_anzahl = schluss->arg_anzahl
    };
    for (n64 i = 0; i + 1 < anzahl; ++i)
    {
        const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, i);
        seite.befehle += wä_ist_konstante(a->op) ? 0 : 1;
        if (i + 2 == anzahl && seite.befehle <= WÄ_MAX_BEFEHLE && wä_ist_geprüfte_summe(a, geprüft))
        {
            seite.geprüfte = a;
            break;
        }
        if (!wä_ist_billig(r, a, geprüft) || seite.befehle > WÄ_MAX_BEFEHLE)
        {
            return direkt;
        }
    }
    return seite;
}

// Rechnet nur eine Seite geprüft, und zwar mit dem Wert, den die andere unverändert weitergibt, liefert es, was sie
// dazuzählt oder abzieht; sonst UNGÜLTIG
static g32
wä_summand(SPF_ir_routine_t* r, const OPT_seite_t* dann, const OPT_seite_t* sonst)
{
    if ((dann->geprüfte != NULL) == (sonst->geprüfte != NULL))
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }
    const SPF_ir_anweisung_t* a = dann->geprüfte != NULL ? dann->geprüfte : sonst->geprüfte;
    for (g32 k = 0; k < dann->arg_anzahl; ++k)
    {
        g32 d = bis_sf_wert(&r->aufruf_argumente, (n64)(dann->arg_start + k));
        g32 s = bis_sf_wert(&r->aufruf_argumente, (n64)(sonst->arg_start + k));
        g32 gerechnet = dann->geprüfte != NULL ? d : s;
        g32 bleibt = dann->geprüfte != NULL ? s : d;
        if (d == s)
        {
            continue;
        }
        if (gerechnet != a->ziel)
        {
            return SPF_IR_WERT_UNGÜLTIG;
        }
        return a->op1 == bleibt ? a->op2 : a->op == SPF_IR_OP_ADD && a->op2 == bleibt ? a->op1 : SPF_IR_WERT_UNGÜLTIG;
    }
    return SPF_IR_WERT_UNGÜLTIG;
}

// Findet zu der Verzweigung am Ende von `block` beide Seiten; false: Sie bleibt ein Sprung
static w32
wä_passt(SPF_ir_routine_t* r, g32 block, w32 geprüft, OPT_seite_t* dann, OPT_seite_t* sonst)
{
    SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)block);
    const SPF_ir_anweisung_t* v = bis_sf_anzahl(&b->anweisungen) > 0 ? bis_sf_letztes(&b->anweisungen) : NULL;
    if (v == NULL || v->op != SPF_IR_OP_VERZWEIGUNG || v->op1 < 0)
    {
        return false;
    }
    *dann = wä_seite(r, block, v->block_dann, v->arg_start, v->arg_anzahl, geprüft);
    *sonst = wä_seite(r, block, v->block_sonst, v->sonst_arg_start, v->sonst_arg_anzahl, geprüft);
    // Springt eine Seite zu der anderen, ist die andere selbst der Zusammenfluss
    if (dann->ziel != sonst->ziel && dann->ziel == v->block_sonst)
    {
        *sonst = (OPT_seite_t){ .block = SPF_IR_BLOCK_UNGÜLTIG, .ziel = v->block_sonst,
            .arg_start = v->sonst_arg_start, .arg_anzahl = v->sonst_arg_anzahl };
    }
    else if (dann->ziel != sonst->ziel && sonst->ziel == v->block_dann)
    {
        *dann = (OPT_seite_t){ .block = SPF_IR_BLOCK_UNGÜLTIG, .ziel = v->block_dann,
            .arg_start = v->arg_start, .arg_anzahl = v->arg_anzahl };
    }
    if (dann->ziel != sonst->ziel || dann->ziel == block || dann->arg_anzahl != sonst->arg_anzahl ||
        dann->befehle + sonst->befehle > WÄ_MAX_BEFEHLE)
    {
        return false;
    }
    g32 werte = 0;
    for (g32 k = 0; k < dann->arg_anzahl; ++k)
    {
        g32 d = bis_sf_wert(&r->aufruf_argumente, (n64)(dann->arg_start + k));
        g32 s = bis_sf_wert(&r->aufruf_argumente, (n64)(sonst->arg_start + k));
        werte += d != s ? 1 : 0;
        if (d != s && !wä_typ_passt(bis_sf_wert(&r->wert_typen, (n64)d)))
        {
            return false;
        }
    }
    if (dann->geprüfte != NULL || sonst->geprüfte != NULL)
    {
        return werte == 1 && wä_summand(r, dann, sonst) != SPF_IR_WERT_UNGÜLTIG;
    }
    return werte > 0 && werte <= WÄ_MAX_WERTE;
}

// Wählt nach `v` zwischen den Werten `d` und `s`; liefert den gewählten
static g32
wä_wahl_anfügen(
    BIS_speicher_t* speicher, SPF_ir_routine_t* r, SPF_ir_block_t* b, const SPF_ir_anweisung_t* v, g32 d, g32 s)
{
    SPF_ir_typ_e typ = bis_sf_wert(&r->wert_typen, (n64)d);
    SPF_ir_anweisung_t w = {
        .op = SPF_IR_OP_WÄHLEN,
        .typ = typ,
        .ziel = spf_ir_wert_neu(speicher, r, typ),
        .op1 = v->op1,
        .op2 = d,
        .block_dann = SPF_IR_BLOCK_UNGÜLTIG,
        .block_sonst = SPF_IR_BLOCK_UNGÜLTIG,
        .arg_start = (g32)bis_sf_anzahl(&r->aufruf_argumente),
        .arg_anzahl = 1,
        .ort = v->ort,
    };
    bis_sf_hinzufügen(speicher, &r->aufruf_argumente, s);
    bis_sf_hinzufügen(speicher, &b->anweisungen, w);
    return w.ziel;
}

// Die geprüfte Rechnung `a` läuft ab jetzt immer, zählt aber 0 dazu, wenn ihre Seite nicht dran ist
static void
wä_summe_anfügen(
    BIS_speicher_t* speicher, SPF_ir_routine_t* r, SPF_ir_block_t* b, const SPF_ir_anweisung_t* v, SPF_ir_anweisung_t a,
    g32 summand, w32 bei_wahr)
{
    SPF_ir_anweisung_t null = {
        .op = SPF_IR_OP_KONST_GANZ,
        .typ = a.typ,
        .ziel = spf_ir_wert_neu(speicher, r, a.typ),
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .block_dann = SPF_IR_BLOCK_UNGÜLTIG,
        .block_sonst = SPF_IR_BLOCK_UNGÜLTIG,
        .ort = a.ort,
    };
    bis_sf_hinzufügen(speicher, &b->anweisungen, null);
    a.op1 = a.op1 == summand ? a.op2 : a.op1;
    a.op2 = bei_wahr
        ? wä_wahl_anfügen(speicher, r, b, v, summand, null.ziel)
        : wä_wahl_anfügen(speicher, r, b, v, null.ziel, summand);
    bis_sf_hinzufügen(speicher, &b->anweisungen, a);
}

static void
wä_umbauen(BIS_speicher_t* speicher, SPF_ir_routine_t* r, g32 block, const OPT_seite_t* dann, const OPT_seite_t* sonst)
{
    g32 summand = wä_summand(r, dann, sonst);
    SPF_ir_anweisung_t geprüfte = {0};
    if (summand != SPF_IR_WERT_UNGÜLTIG)
    {
        geprüfte = dann->geprüfte != NULL ? *dann->geprüfte : *sonst->geprüfte;
    }
    SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)block);
    SPF_ir_anweisung_t v = bis_sf_wert(&b->anweisungen, bis_sf_anzahl(&b->anweisungen) - 1);
    bis_sf_entfernen_ende(&b->anweisungen);
    const OPT_seite_t* seiten[] = { dann, sonst };
    for (size_t k = 0; k < sizeof(seiten) / sizeof(seiten[0]); ++k)
    {
        if (seiten[k]->block == SPF_IR_BLOCK_UNGÜLTIG)
        {
            continue;
        }
        SPF_ir_block_t* quelle = bis_sf_element(&r->blöcke, (n64)seiten[k]->block);
        n64 schluss = seiten[k]->geprüfte != NULL ? 2 : 1; // der Sprung, davor die geprüfte Rechnung
        for (n64 i = 0; i + schluss < bis_sf_anzahl(&quelle->anweisungen); ++i)
        {
            bis_sf_hinzufügen(speicher, &b->anweisungen, bis_sf_wert(&quelle->anweisungen, i));
        }
    }

    g32 gewählt[WÄ_MAX_WERTE];
    g32 anzahl = 0;
    for (g32 k = 0; k < dann->arg_anzahl; ++k)
    {
        g32 d = bis_sf_wert(&r->aufruf_argumente, (n64)(dann->arg_start + k));
        g32 s = bis_sf_wert(&r->aufruf_argumente, (n64)(sonst->arg_start + k));
        if (d == s)
        {
            continue;
        }
        if (summand != SPF_IR_WERT_UNGÜLTIG)
        {
            wä_summe_anfügen(speicher, r, b, &v, geprüfte, summand, dann->geprüfte != NULL);
            gewählt[anzahl++] = geprüfte.ziel;
            continue;
        }
        gewählt[anzahl++] = wä_wahl_anfügen(speicher, r, b, &v, d, s);
    }

    SPF_ir_anweisung_t sprung = {
        .op = SPF_IR_OP_SPRUNG,
        .typ = SPF_IR_TYP_EINHEIT,
        .ziel = SPF_IR_WERT_UNGÜLTIG,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .block_dann = dann->ziel,
        .block_sonst = SPF_IR_BLOCK_UNGÜLTIG,
        .arg_start = (g32)bis_sf_anzahl(&r->aufruf_argumente),
        .arg_anzahl = dann->arg_anzahl,
        .ort = v.ort,
    };
    anzahl = 0;
    for (g32 k = 0; k < dann->arg_anzahl; ++k)
    {
        g32 d = bis_sf_wert(&r->aufruf_argumente, (n64)(dann->arg_start + k));
        g32 s = bis_sf_wert(&r->aufruf_argumente, (n64)(sonst->arg_start + k));
        bis_sf_hinzufügen(speicher, &r->aufruf_argumente, d == s ? d : gewählt[anzahl++]);
    }
    bis_sf_hinzufügen(speicher, &b->anweisungen, sprung);
}

// Eigene Blöcke, Werte und Argumente; der Rest wird nur gelesen
static SPF_ir_routine_t*
wä_kopieren(BIS_speicher_t* speicher, SPF_ir_routine_t* r)
{
    SPF_ir_routine_t* neu = speicher->Anfordern(speicher, (g64)sizeof(SPF_ir_routine_t));
    *neu = *r;
    bis_sf_init(&neu->blöcke);
    bis_sf_init(&neu->wert_typen);
    bis_sf_init(&neu->aufruf_argumente);
    for (n64 i = 0; i < bis_sf_anzahl(&r->wert_typen); ++i)
    {
        bis_sf_hinzufügen(speicher, &neu->wert_typen, bis_sf_wert(&r->wert_typen, i));
    }
    for (n64 i = 0; i < bis_sf_anzahl(&r->aufruf_argumente); ++i)
    {
        bis_sf_hinzufügen(speicher, &neu->aufruf_argumente, bis_sf_wert(&r->aufruf_argumente, i));
    }
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        SPF_ir_block_t* alt = bis_sf_element(&r->blöcke, bi);
        SPF_ir_block_t b = *alt;
        bis_sf_init(&b.parameter);
        bis_sf_init(&b.anweisungen);
        bis_sf_init(&b.vorgänger);
        bis_sf_init(&b.nachfolger);
        for (n64 i = 0; i < bis_sf_anzahl(&alt->parameter); ++i)
        {
            bis_sf_hinzufügen(speicher, &b.parameter, bis_sf_wert(&alt->parameter, i));
        }
        for (n64 i = 0; i < bis_sf_anzahl(&alt->anweisungen); ++i)
        {
            bis_sf_hinzufügen(speicher, &b.anweisungen, bis_sf_wert(&alt->anweisungen, i));
        }
        bis_sf_hinzufügen(speicher, &neu->blöcke, b);
    }
    return neu;
}

SPF_ir_routine_t*
spf_opt_routine_sprünge_ersetzen(BIS_speicher_t* speicher, SPF_ir_routine_t* r, SPF_sicherheits_modus_e modus)
{
    w32 geprüft = modus == SPF_SICHERHEIT_DEBUG || modus == SPF_SICHERHEIT_RELEASE_SICHER;
    SPF_ir_routine_t* erg = r;
    spf_ir_cfg_neu_aufbauen(speicher, r);
    for (g32 runde = 0; runde < WÄ_MAX_RUNDEN; ++runde)
    {
        w32 geändert = false;
        for (n64 bi = 0; bi < bis_sf_anzahl(&erg->blöcke); ++bi)
        {
            OPT_seite_t dann;
            OPT_seite_t sonst;
            if (!wä_passt(erg, (g32)bi, geprüft, &dann, &sonst))
            {
                continue;
            }
            if (erg == r)
            {
                erg = wä_kopieren(speicher, r);
            }
            wä_umbauen(speicher, erg, (g32)bi, &dann, &sonst);
            spf_ir_cfg_neu_aufbauen(speicher, erg);
            geändert = true;
        }
        if (!geändert)
        {
            break;
        }
        SPF_opt_statistik_t stat = {0};
        spf_opt_routine_cfg_vereinfachen(speicher, speicher, erg, &stat); // die Seiten sind jetzt unerreichbar
    }
    return erg;
}
