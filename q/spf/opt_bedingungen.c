// Streicht Prüfungen, die immer gleich ausgehen, vor allem die der Grenzen in Schleifen. Teil von opt.c.
//
//     für i | 1..n - 1 { a[i - 1] = b[i + 1]. }
//
// Steht die Bedingung einer Schleife am Ende der Runde (opt_schleifen.c), führen nur Wege in den Rumpf, auf denen
// i < n - 1 gerade geprüft wurde. Daraus folgt i + 1 < n. Zwei Fragen genügen dafür:
//
//   - Zwischen welchen Zahlen liegt ein Wert? (bd_bereich)
//   - Ist x + c immer kleiner als y? (bd_ist_kleiner)
//
// Beide gehen rückwärts: von einem Block zu dem, der ihn beherrscht, und bei einem Blockparameter über jeden Weg, der
// ihn belegt. Gerechnet wird mit den wahren Zahlen, nicht mit ihren Bits; ein Befehl zählt nur mit, wenn er nicht
// umbrechen kann. Das gilt auch für den geprüften: Wäre er übergelaufen, stünde das Programm schon.
// Wem Schritte oder Tiefe ausgehen, der weiß nichts, und die Prüfung bleibt.

typedef __int128 OPT_zahl_t;

enum
{
    BD_MAX_TIEFE = 12,          // so viele Blöcke und Rechenschritte geht eine Frage zurück
    BD_MAX_SCHRITTE = 400,      // so viel darf eine Frage insgesamt kosten
    BD_BITS_64 = 64,
};

typedef struct OPT_bereich_t
{
    OPT_zahl_t von;
    OPT_zahl_t bis;     // einschließlich
} OPT_bereich_t;

typedef struct OPT_bedingungen_t
{
    SPF_ir_routine_t* r;
    OPT_dominatoren_t dom;
    w32 geprüft;                        // ADD, SUB und MUL halten bei Überlauf an
    g32 wert_anz;
    const SPF_ir_anweisung_t** def;     // [Werte] NULL bei Parametern
    g32* def_block;                     // [Werte]
    OPT_bereich_t* annahme;             // [Werte] was für einen Blockparameter gelten soll, der gerade untersucht wird
    n8* wird_untersucht;                // [Werte]
    g32 schritte;
} OPT_bedingungen_t;

// `wert` + `plus`, als wahre Zahlen
typedef struct OPT_summe_t
{
    g32 wert;
    OPT_zahl_t plus;
} OPT_summe_t;

// a + abstand < b
typedef struct OPT_tatsache_t
{
    g32 a;
    g32 b;
    OPT_zahl_t abstand;
} OPT_tatsache_t;

static OPT_bereich_t bd_bereich(OPT_bedingungen_t* k, g32 wert, g32 block, g32 tiefe);
static OPT_bereich_t bd_bereich_auf_dem_weg(OPT_bedingungen_t* k, g32 wert, g32 von, w32 dann, g32 tiefe);

// --- Zahlen ---

static w32
bd_typ_zählt(SPF_ir_typ_e typ)
{
    return spf_ir_typ_ist_ganzzahl(typ) && !spf_ir_typ_ist_128(typ);
}

static SPF_ir_typ_e
bd_typ(const OPT_bedingungen_t* k, g32 wert)
{
    return bis_sf_wert(&k->r->wert_typen, (n64)wert);
}

static OPT_bereich_t
bd_bereich_des_typs(SPF_ir_typ_e typ)
{
    g64 bits = spf_ir_typ_byte_größe(typ) * 8;
    if (!bd_typ_zählt(typ))
    {
        bits = BD_BITS_64 + 1; // umfasst alles, was vorkommen kann
        return (OPT_bereich_t){ .von = -((OPT_zahl_t)1 << bits), .bis = (OPT_zahl_t)1 << bits };
    }
    return spf_ir_typ_ist_vorzeichenlos(typ)
        ? (OPT_bereich_t){ .von = 0, .bis = ((OPT_zahl_t)1 << bits) - 1 }
        : (OPT_bereich_t){ .von = -((OPT_zahl_t)1 << (bits - 1)), .bis = ((OPT_zahl_t)1 << (bits - 1)) - 1 };
}

static w32
bd_liegt_in(OPT_bereich_t innen, OPT_bereich_t außen)
{
    return innen.von >= außen.von && innen.bis <= außen.bis;
}

static OPT_bereich_t
bd_schnitt(OPT_bereich_t a, OPT_bereich_t b)
{
    OPT_bereich_t erg = { .von = a.von > b.von ? a.von : b.von, .bis = a.bis < b.bis ? a.bis : b.bis };
    return erg.von <= erg.bis ? erg : a; // leer: Dorthin kommt niemand
}

static OPT_bereich_t
bd_hülle(OPT_bereich_t a, OPT_bereich_t b)
{
    return (OPT_bereich_t){ .von = a.von < b.von ? a.von : b.von, .bis = a.bis > b.bis ? a.bis : b.bis };
}

static w32
bd_ist_konstante(const OPT_bedingungen_t* k, g32 wert, OPT_zahl_t* zahl)
{
    const SPF_ir_anweisung_t* a = k->def[wert];
    if (a == NULL || a->op != SPF_IR_OP_KONST_GANZ || !bd_typ_zählt(a->typ))
    {
        return false;
    }
    *zahl = a->typ == SPF_IR_TYP_N64 ? (OPT_zahl_t)(n64)a->ganz_wert : (OPT_zahl_t)a->ganz_wert;
    return true;
}

// N64 -> G64 -> N64 liefert dieselben Bits, auch wenn die Zahl in G64 nicht passt. Der Senker schreibt das für jeden
// Index, den er prüft. Liefert den Wert davor, sonst UNGÜLTIG
static g32
bd_hin_und_zurück(const OPT_bedingungen_t* k, const SPF_ir_anweisung_t* a)
{
    const SPF_ir_anweisung_t* hin = a->op == SPF_IR_OP_WANDELN ? k->def[a->op1] : NULL;
    if (hin == NULL || hin->op != SPF_IR_OP_WANDELN || !bd_typ_zählt(hin->typ) || bd_typ(k, hin->op1) != a->typ ||
        spf_ir_typ_byte_größe(hin->typ) < spf_ir_typ_byte_größe(a->typ))
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }
    return hin->op1;
}

static w32
bd_ist_summe(const SPF_ir_anweisung_t* a)
{
    return a->op == SPF_IR_OP_ADD || a->op == SPF_IR_OP_SUB ||
        a->op == SPF_IR_OP_ADD_UMBRUCH || a->op == SPF_IR_OP_SUB_UMBRUCH;
}

static OPT_bereich_t
bd_bereich_der_summe(const SPF_ir_anweisung_t* a, OPT_bereich_t x, OPT_bereich_t y)
{
    return a->op == SPF_IR_OP_ADD || a->op == SPF_IR_OP_ADD_UMBRUCH
        ? (OPT_bereich_t){ .von = x.von + y.von, .bis = x.bis + y.bis }
        : (OPT_bereich_t){ .von = x.von - y.bis, .bis = x.bis - y.von };
}

// Zieht ab, was nur umwandelt oder eine feste Zahl dazuzählt, solange die wahre Zahl dabei dieselbe bleibt
static OPT_summe_t
bd_summe(OPT_bedingungen_t* k, g32 wert, g32 block, g32 tiefe)
{
    OPT_summe_t erg = { .wert = wert };
    for (; tiefe > 0; --tiefe)
    {
        const SPF_ir_anweisung_t* a = k->def[erg.wert];
        if (a == NULL || !bd_typ_zählt(a->typ))
        {
            break;
        }
        OPT_bereich_t typ = bd_bereich_des_typs(a->typ);
        g32 davor = bd_hin_und_zurück(k, a);
        if (davor != SPF_IR_WERT_UNGÜLTIG)
        {
            erg.wert = davor;
            continue;
        }
        if (a->op == SPF_IR_OP_WANDELN && bd_typ_zählt(bd_typ(k, a->op1)))
        {
            if (!bd_liegt_in(bd_bereich_des_typs(bd_typ(k, a->op1)), typ) &&
                !bd_liegt_in(bd_bereich(k, a->op1, block, tiefe - 1), typ))
            {
                break;
            }
            erg.wert = a->op1;
            continue;
        }
        OPT_zahl_t zahl = 0;
        if (!bd_ist_summe(a) || !bd_ist_konstante(k, a->op2, &zahl))
        {
            break;
        }
        w32 hält_an = k->geprüft && (a->op == SPF_IR_OP_ADD || a->op == SPF_IR_OP_SUB);
        OPT_bereich_t fest = { .von = zahl, .bis = zahl };
        if (!hält_an && !bd_liegt_in(bd_bereich_der_summe(a, bd_bereich(k, a->op1, block, tiefe - 1), fest), typ))
        {
            break;
        }
        erg.plus += a->op == SPF_IR_OP_ADD || a->op == SPF_IR_OP_ADD_UMBRUCH ? zahl : -zahl;
        erg.wert = a->op1;
    }
    return erg;
}

// --- Was auf einem Weg gilt ---

// Was die Verzweigung am Ende von `von` über den Weg nach dann oder sonst sagt. false: nichts
static w32
bd_tatsache(const OPT_bedingungen_t* k, g32 von, w32 dann, OPT_tatsache_t erg[2], g32* anzahl)
{
    *anzahl = 0;
    const SPF_ir_anweisung_t* v = bis_sf_letztes(&bis_sf_element(&k->r->blöcke, (n64)von)->anweisungen);
    if (v->op != SPF_IR_OP_VERZWEIGUNG || v->block_dann == v->block_sonst)
    {
        return false;
    }
    const SPF_ir_anweisung_t* a = k->def[v->op1];
    while (a != NULL && a->op == SPF_IR_OP_NICHT)
    {
        dann = !dann;
        a = k->def[a->op1];
    }
    if (a == NULL || a->op1 < 0 || a->op2 < 0 || !bd_typ_zählt(bd_typ(k, a->op1)) || !bd_typ_zählt(bd_typ(k, a->op2)))
    {
        return false;
    }
    OPT_tatsache_t vorn = { .a = a->op1, .b = a->op2 };     // op1 < op2
    OPT_tatsache_t hinten = { .a = a->op2, .b = a->op1 };   // op2 < op1
    OPT_tatsache_t vorn_gleich = { .a = a->op1, .b = a->op2, .abstand = -1 };
    OPT_tatsache_t hinten_gleich = { .a = a->op2, .b = a->op1, .abstand = -1 };
    switch (a->op)
    {
        case SPF_IR_OP_KLEINER: erg[(*anzahl)++] = dann ? vorn : hinten_gleich; return true;
        case SPF_IR_OP_KLEINER_GLEICH: erg[(*anzahl)++] = dann ? vorn_gleich : hinten; return true;
        case SPF_IR_OP_GRÖSSER: erg[(*anzahl)++] = dann ? hinten : vorn_gleich; return true;
        case SPF_IR_OP_GRÖSSER_GLEICH: erg[(*anzahl)++] = dann ? hinten_gleich : vorn; return true;
        case SPF_IR_OP_GLEICH:
        case SPF_IR_OP_UNGLEICH:
            if (dann != (a->op == SPF_IR_OP_GLEICH))
            {
                return false;
            }
            erg[(*anzahl)++] = vorn_gleich;
            erg[(*anzahl)++] = hinten_gleich;
            return true;
        default: return false;
    }
}

// Der einzige Block, der nach `block` führt, und auf welchem Weg; sonst UNGÜLTIG
static g32
bd_einziger_weg(const OPT_bedingungen_t* k, g32 block, w32* dann)
{
    const SPF_ir_block_t* b = bis_sf_element(&k->r->blöcke, (n64)block);
    if (block == 0 || bis_sf_anzahl(&b->vorgänger) != 1)
    {
        return SPF_IR_BLOCK_UNGÜLTIG;
    }
    g32 von = bis_sf_wert(&b->vorgänger, 0);
    *dann = bis_sf_letztes(&bis_sf_element(&k->r->blöcke, (n64)von)->anweisungen)->block_dann == block;
    return von;
}

// --- Zwischen welchen Zahlen liegt ein Wert? ---

// Engt `b` mit dem ein, was auf dem Weg aus `von` gilt
static OPT_bereich_t
bd_einengen(OPT_bedingungen_t* k, g32 wert, OPT_bereich_t b, g32 von, w32 dann, g32 tiefe)
{
    OPT_tatsache_t t[2];
    g32 anzahl = 0;
    bd_tatsache(k, von, dann, t, &anzahl);
    for (g32 i = 0; i < anzahl; ++i)
    {
        if (t[i].a == wert && t[i].b != wert)
        {
            b.bis = bd_schnitt(b, (OPT_bereich_t){ .von = b.von,
                .bis = bd_bereich(k, t[i].b, von, tiefe - 1).bis - 1 - t[i].abstand }).bis;
        }
        else if (t[i].b == wert && t[i].a != wert)
        {
            b.von = bd_schnitt(b, (OPT_bereich_t){ .bis = b.bis,
                .von = bd_bereich(k, t[i].a, von, tiefe - 1).von + 1 + t[i].abstand }).von;
        }
    }
    return b;
}

// Alles, was die Wege nach `block` seinem Parameter `nr` geben
static OPT_bereich_t
bd_bereich_der_wege(OPT_bedingungen_t* k, g32 block, n64 nr, g32 tiefe)
{
    const SPF_ir_block_t* b = bis_sf_element(&k->r->blöcke, (n64)block);
    OPT_bereich_t erg = {0};
    w32 erster = true;
    for (n64 i = 0; i < bis_sf_anzahl(&b->vorgänger); ++i)
    {
        g32 von = bis_sf_wert(&b->vorgänger, i);
        if (k->dom.idom[von] == SPF_IR_BLOCK_UNGÜLTIG)
        {
            continue; // unerreichbar
        }
        const SPF_ir_anweisung_t* s = bis_sf_letztes(&bis_sf_element(&k->r->blöcke, (n64)von)->anweisungen);
        for (g32 weg = 0; weg < (s->op == SPF_IR_OP_VERZWEIGUNG ? 2 : 1); ++weg)
        {
            w32 dann = weg == 0;
            if ((dann ? s->block_dann : s->block_sonst) != block)
            {
                continue;
            }
            g32 arg = bis_sf_wert(&k->r->aufruf_argumente, (n64)(dann ? s->arg_start : s->sonst_arg_start) + nr);
            OPT_bereich_t hier = bd_bereich_auf_dem_weg(k, arg, von, dann, tiefe);
            erg = erster ? hier : bd_hülle(erg, hier);
            erster = false;
        }
    }
    return erster ? bd_bereich_des_typs(bd_typ(k, bis_sf_wert(&b->parameter, nr))) : erg;
}

// Ein Parameter einer Schleife hängt von sich selbst ab: Annehmen, was vor der ersten Runde gilt, und nachsehen, ob es
// nach jeder Runde noch gilt. Die Seite, für die das nicht stimmt, wird so weit wie der Typ
static OPT_bereich_t
bd_bereich_des_parameters(OPT_bedingungen_t* k, g32 wert, g32 tiefe)
{
    g32 block = k->def_block[wert];
    OPT_bereich_t typ = bd_bereich_des_typs(bd_typ(k, wert));
    if (k->wird_untersucht[wert])
    {
        return k->annahme[wert];
    }
    const SPF_ir_block_t* b = bis_sf_element(&k->r->blöcke, (n64)block);
    n64 nr = 0;
    while (nr < bis_sf_anzahl(&b->parameter) && bis_sf_wert(&b->parameter, nr) != wert)
    {
        ++nr;
    }
    if (nr == bis_sf_anzahl(&b->parameter) || block == 0 || tiefe <= 0)
    {
        return typ;
    }

    w32 schleife = false;
    OPT_bereich_t start = typ;
    w32 erster = true;
    for (n64 i = 0; i < bis_sf_anzahl(&b->vorgänger); ++i)
    {
        g32 von = bis_sf_wert(&b->vorgänger, i);
        schleife = schleife || sl_ist_rücksprung(&k->dom, von, block);
    }
    for (n64 i = 0; schleife && i < bis_sf_anzahl(&b->vorgänger); ++i)
    {
        g32 von = bis_sf_wert(&b->vorgänger, i);
        const SPF_ir_anweisung_t* s = bis_sf_letztes(&bis_sf_element(&k->r->blöcke, (n64)von)->anweisungen);
        if (k->dom.idom[von] == SPF_IR_BLOCK_UNGÜLTIG || sl_ist_rücksprung(&k->dom, von, block))
        {
            continue;
        }
        for (g32 weg = 0; weg < (s->op == SPF_IR_OP_VERZWEIGUNG ? 2 : 1); ++weg)
        {
            if ((weg == 0 ? s->block_dann : s->block_sonst) == block)
            {
                g32 arg = bis_sf_wert(&k->r->aufruf_argumente, (n64)(weg == 0 ? s->arg_start : s->sonst_arg_start) + nr);
                OPT_bereich_t hier = bd_bereich_auf_dem_weg(k, arg, von, weg == 0, tiefe - 1);
                start = erster ? hier : bd_hülle(start, hier);
                erster = false;
            }
        }
    }
    if (!schleife)
    {
        return bd_schnitt(typ, bd_bereich_der_wege(k, block, nr, tiefe - 1));
    }

    enum { RUNDEN = 3 }; // jede macht höchstens noch eine der zwei Seiten weit
    OPT_bereich_t annahme = start;
    k->wird_untersucht[wert] = 1;
    for (g32 runde = 0; runde < RUNDEN; ++runde)
    {
        k->annahme[wert] = annahme;
        OPT_bereich_t danach = bd_bereich_der_wege(k, block, nr, tiefe - 1);
        if (bd_liegt_in(danach, annahme))
        {
            k->wird_untersucht[wert] = 0;
            return bd_schnitt(typ, danach);
        }
        annahme.von = danach.von < annahme.von ? typ.von : annahme.von;
        annahme.bis = danach.bis > annahme.bis ? typ.bis : annahme.bis;
    }
    k->wird_untersucht[wert] = 0;
    return typ;
}

static OPT_bereich_t
bd_bereich_der_rechnung(OPT_bedingungen_t* k, g32 wert, g32 block, g32 tiefe)
{
    OPT_bereich_t typ = bd_bereich_des_typs(bd_typ(k, wert));
    const SPF_ir_anweisung_t* a = k->def[wert];
    OPT_zahl_t zahl = 0;
    if (a == NULL)
    {
        return bd_bereich_des_parameters(k, wert, tiefe);
    }
    if (bd_ist_konstante(k, wert, &zahl))
    {
        return (OPT_bereich_t){ .von = zahl, .bis = zahl };
    }
    if (!bd_typ_zählt(a->typ) || tiefe <= 0)
    {
        return typ;
    }
    g32 davor = bd_hin_und_zurück(k, a);
    if (davor != SPF_IR_WERT_UNGÜLTIG)
    {
        return bd_bereich(k, davor, block, tiefe - 1);
    }
    if (a->op == SPF_IR_OP_WANDELN && bd_typ_zählt(bd_typ(k, a->op1)))
    {
        OPT_bereich_t x = bd_bereich(k, a->op1, block, tiefe - 1);
        return bd_liegt_in(x, typ) ? x : typ;
    }
    if (bd_ist_summe(a))
    {
        OPT_bereich_t s = bd_bereich_der_summe(
            a, bd_bereich(k, a->op1, block, tiefe - 1), bd_bereich(k, a->op2, block, tiefe - 1));
        w32 hält_an = k->geprüft && (a->op == SPF_IR_OP_ADD || a->op == SPF_IR_OP_SUB);
        return bd_liegt_in(s, typ) ? s : hält_an ? bd_schnitt(typ, s) : typ;
    }
    if (a->op == SPF_IR_OP_MOD && bd_ist_konstante(k, a->op2, &zahl) && zahl > 0)
    {
        OPT_bereich_t x = bd_bereich(k, a->op1, block, tiefe - 1);
        return (OPT_bereich_t){ .von = x.von >= 0 ? 0 : 1 - zahl, .bis = zahl - 1 };
    }
    return typ;
}

// Die wahre Zahl `wert`, von `block` aus gesehen: seine Rechnung, eingeengt durch jede Verzweigung auf dem Weg hierher
static OPT_bereich_t
bd_bereich(OPT_bedingungen_t* k, g32 wert, g32 block, g32 tiefe)
{
    OPT_bereich_t erg = bd_bereich_des_typs(bd_typ(k, wert));
    if (tiefe <= 0 || ++k->schritte > BD_MAX_SCHRITTE)
    {
        return erg;
    }
    erg = bd_bereich_der_rechnung(k, wert, block, tiefe);
    if (erg.von == erg.bis || !bd_typ_zählt(bd_typ(k, wert)))
    {
        return erg;
    }
    // Nur bis zu dem Block, in dem der Wert entsteht; weiter oben wäre es der aus der vorigen Runde
    for (g32 b = block, n = 0; b != k->def_block[wert] && b != 0 && n < BD_MAX_TIEFE; b = k->dom.idom[b], ++n)
    {
        w32 dann = false;
        g32 von = bd_einziger_weg(k, b, &dann);
        if (von != SPF_IR_BLOCK_UNGÜLTIG)
        {
            erg = bd_einengen(k, wert, erg, von, dann, tiefe);
        }
    }
    return erg;
}

static OPT_bereich_t
bd_bereich_auf_dem_weg(OPT_bedingungen_t* k, g32 wert, g32 von, w32 dann, g32 tiefe)
{
    return bd_einengen(k, wert, bd_bereich(k, wert, von, tiefe), von, dann, tiefe);
}

// --- Ist x + c immer kleiner als y? ---

static w32 bd_ist_kleiner(OPT_bedingungen_t* k, OPT_summe_t x, g32 y, g32 block, g32 tiefe);

// Sagt die Verzweigung am Ende von `von` auf diesem Weg x + plus < y?
static w32
bd_weg_sagt_kleiner(OPT_bedingungen_t* k, OPT_summe_t x, g32 y, g32 von, w32 dann, g32 tiefe)
{
    OPT_tatsache_t t[2];
    g32 anzahl = 0;
    bd_tatsache(k, von, dann, t, &anzahl);
    for (g32 i = 0; i < anzahl; ++i)
    {
        OPT_summe_t a = bd_summe(k, t[i].a, von, tiefe);
        OPT_summe_t b = bd_summe(k, t[i].b, von, tiefe);
        if (a.wert == x.wert && b.wert == y && a.plus + t[i].abstand - b.plus >= x.plus)
        {
            return true;
        }
    }
    return false;
}

// Gilt es auf jedem Weg nach `block`, mit dem, was der Weg den Parametern gibt?
static w32
bd_alle_wege_kleiner(OPT_bedingungen_t* k, OPT_summe_t x, g32 y, g32 block, g32 tiefe)
{
    const SPF_ir_block_t* b = bis_sf_element(&k->r->blöcke, (n64)block);
    for (n64 i = 0; i < bis_sf_anzahl(&b->vorgänger); ++i)
    {
        g32 von = bis_sf_wert(&b->vorgänger, i);
        if (k->dom.idom[von] == SPF_IR_BLOCK_UNGÜLTIG)
        {
            continue;
        }
        const SPF_ir_anweisung_t* s = bis_sf_letztes(&bis_sf_element(&k->r->blöcke, (n64)von)->anweisungen);
        for (g32 weg = 0; weg < (s->op == SPF_IR_OP_VERZWEIGUNG ? 2 : 1); ++weg)
        {
            w32 dann = weg == 0;
            if ((dann ? s->block_dann : s->block_sonst) != block)
            {
                continue;
            }
            g32 x_hier = x.wert;
            g32 y_hier = y;
            for (n64 p = 0; p < bis_sf_anzahl(&b->parameter); ++p)
            {
                g32 param = bis_sf_wert(&b->parameter, p);
                g32 arg = bis_sf_wert(&k->r->aufruf_argumente, (n64)(dann ? s->arg_start : s->sonst_arg_start) + p);
                x_hier = param == x.wert ? arg : x_hier;
                y_hier = param == y ? arg : y_hier;
            }
            OPT_summe_t xs = bd_summe(k, x_hier, von, tiefe - 1);
            OPT_summe_t ys = bd_summe(k, y_hier, von, tiefe - 1);
            xs.plus += x.plus - ys.plus;
            if (!bd_weg_sagt_kleiner(k, xs, ys.wert, von, dann, tiefe - 1) &&
                !bd_ist_kleiner(k, xs, ys.wert, von, tiefe - 1))
            {
                return false;
            }
        }
    }
    return true;
}

static w32
bd_ist_kleiner(OPT_bedingungen_t* k, OPT_summe_t x, g32 y, g32 block, g32 tiefe)
{
    if (x.wert == y)
    {
        return x.plus < 0;
    }
    while (tiefe-- > 0 && ++k->schritte <= BD_MAX_SCHRITTE)
    {
        w32 dann = false;
        g32 von = bd_einziger_weg(k, block, &dann);
        if (von != SPF_IR_BLOCK_UNGÜLTIG && bd_weg_sagt_kleiner(k, x, y, von, dann, tiefe))
        {
            return true;
        }
        w32 x_hier = k->def_block[x.wert] == block;
        w32 y_hier = k->def_block[y] == block;
        if (block == 0 || (x_hier && k->def[x.wert] != NULL) || (y_hier && k->def[y] != NULL))
        {
            return false; // weiter oben stünde unter diesem Namen der Wert aus der vorigen Runde
        }
        if (x_hier || y_hier)
        {
            return bd_alle_wege_kleiner(k, x, y, block, tiefe);
        }
        block = k->dom.idom[block];
    }
    return false;
}

// --- Prüfungen streichen ---

static w32
bd_folgt_kleiner(OPT_bedingungen_t* k, g32 a, g32 b, g32 abstand, g32 block)
{
    k->schritte = 0;
    OPT_bereich_t x = bd_bereich(k, a, block, BD_MAX_TIEFE);
    OPT_bereich_t y = bd_bereich(k, b, block, BD_MAX_TIEFE);
    if (x.bis + abstand < y.von)
    {
        return true;
    }
    k->schritte = 0;
    OPT_summe_t xs = bd_summe(k, a, block, BD_MAX_TIEFE);
    OPT_summe_t ys = bd_summe(k, b, block, BD_MAX_TIEFE);
    xs.plus += abstand - ys.plus;
    return bd_ist_kleiner(k, xs, ys.wert, block, BD_MAX_TIEFE);
}

// 1: immer wahr, 0: nie, -1: unbekannt
static g32
bd_vergleich(OPT_bedingungen_t* k, const SPF_ir_anweisung_t* a, g32 block)
{
    if (a == NULL || a->op1 < 0 || a->op2 < 0 || !bd_typ_zählt(bd_typ(k, a->op1)) || !bd_typ_zählt(bd_typ(k, a->op2)))
    {
        return -1;
    }
    switch (a->op)
    {
        case SPF_IR_OP_KLEINER:
            return bd_folgt_kleiner(k, a->op1, a->op2, 0, block) ? 1 : bd_folgt_kleiner(k, a->op2, a->op1, -1, block) ? 0 : -1;
        case SPF_IR_OP_KLEINER_GLEICH:
            return bd_folgt_kleiner(k, a->op1, a->op2, -1, block) ? 1 : bd_folgt_kleiner(k, a->op2, a->op1, 0, block) ? 0 : -1;
        case SPF_IR_OP_GRÖSSER:
            return bd_folgt_kleiner(k, a->op2, a->op1, 0, block) ? 1 : bd_folgt_kleiner(k, a->op1, a->op2, -1, block) ? 0 : -1;
        case SPF_IR_OP_GRÖSSER_GLEICH:
            return bd_folgt_kleiner(k, a->op2, a->op1, -1, block) ? 1 : bd_folgt_kleiner(k, a->op1, a->op2, 0, block) ? 0 : -1;
        default:
            return -1;
    }
}

w32
spf_opt_routine_bedingungen(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* r, SPF_sicherheits_modus_e modus, SPF_opt_statistik_t* stat)
{
    if (speicher == NULL || r == NULL || bis_sf_anzahl(&r->blöcke) < 2)
    {
        return false;
    }
    g32 wert_anz = r->nächste_wert_id;
    OPT_bedingungen_t k = {
        .r = r,
        .dom = opt_dominatoren_berechnen(arbeit, r),
        .geprüft = modus == SPF_SICHERHEIT_DEBUG || modus == SPF_SICHERHEIT_RELEASE_SICHER,
        .wert_anz = wert_anz,
        .def = arbeit->Anfordern(arbeit, ((g64)wert_anz + 1) * (g64)sizeof(SPF_ir_anweisung_t*)),
        .def_block = arbeit->Anfordern(arbeit, ((g64)wert_anz + 1) * (g64)sizeof(g32)),
        .annahme = arbeit->Anfordern(arbeit, ((g64)wert_anz + 1) * (g64)sizeof(OPT_bereich_t)),
        .wird_untersucht = arbeit->Anfordern(arbeit, (g64)wert_anz + 1),
    };
    memset(k.wird_untersucht, 0, (size_t)wert_anz + 1);
    for (g32 i = 0; i < wert_anz; ++i)
    {
        k.def[i] = NULL;
        k.def_block[i] = 0;
    }
    n64 block_anz = bis_sf_anzahl(&r->blöcke);
    for (n64 bi = 0; bi < block_anz; ++bi)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        for (n64 i = 0; i < bis_sf_anzahl(&b->parameter); ++i)
        {
            k.def_block[bis_sf_wert(&b->parameter, i)] = (g32)bi;
        }
        for (n64 i = 0; i < bis_sf_anzahl(&b->anweisungen); ++i)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, i);
            if (a->ziel >= 0)
            {
                k.def[a->ziel] = a;
                k.def_block[a->ziel] = (g32)bi;
            }
        }
    }

    // Erst alle Fragen, dann ändern: Die Antworten stützen sich auf die Verzweigungen, die dabei wegfallen
    n8* ausgang = arbeit->Anfordern(arbeit, (g64)block_anz); // 1: immer dann, 2: immer sonst
    BIS_SegmentFeld(SPF_ir_anweisung_t*) ungeprüft;
    bis_sf_init(&ungeprüft);
    for (n64 bi = 0; bi < block_anz; ++bi)
    {
        ausgang[bi] = 0;
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        if (k.dom.idom[bi] == SPF_IR_BLOCK_UNGÜLTIG || bis_sf_anzahl(&b->anweisungen) == 0)
        {
            continue;
        }
        const SPF_ir_anweisung_t* v = bis_sf_letztes(&b->anweisungen);
        if (v->op == SPF_IR_OP_VERZWEIGUNG && v->block_dann != v->block_sonst)
        {
            g32 wahr = bd_vergleich(&k, k.def[v->op1], (g32)bi);
            ausgang[bi] = wahr == 1 ? 1 : wahr == 0 ? 2 : 0;
        }
        for (n64 i = 0; k.geprüft && i < bis_sf_anzahl(&b->anweisungen); ++i)
        {
            SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, i);
            OPT_zahl_t zahl = 0;
            if ((a->op != SPF_IR_OP_ADD && a->op != SPF_IR_OP_SUB) || !bd_typ_zählt(a->typ) ||
                !bd_ist_konstante(&k, a->op2, &zahl))
            {
                continue;
            }
            k.schritte = 0;
            OPT_bereich_t s = bd_bereich_der_summe(
                a, bd_bereich(&k, a->op1, (g32)bi, BD_MAX_TIEFE), (OPT_bereich_t){ .von = zahl, .bis = zahl });
            if (bd_liegt_in(s, bd_bereich_des_typs(a->typ)))
            {
                bis_sf_hinzufügen(arbeit, &ungeprüft, a);
            }
        }
    }

    g32 gestrichen = 0;
    for (n64 i = 0; i < bis_sf_anzahl(&ungeprüft); ++i)
    {
        SPF_ir_anweisung_t* a = bis_sf_wert(&ungeprüft, i);
        a->op = a->op == SPF_IR_OP_ADD ? SPF_IR_OP_ADD_UMBRUCH : SPF_IR_OP_SUB_UMBRUCH;
        gestrichen += 1;
    }
    w32 wege_geändert = false;
    for (n64 bi = 0; bi < block_anz; ++bi)
    {
        if (ausgang[bi] == 0)
        {
            continue;
        }
        SPF_ir_anweisung_t* v = bis_sf_letztes(&bis_sf_element(&r->blöcke, bi)->anweisungen);
        SPF_ir_anweisung_t s = opt_sprung(ausgang[bi] == 1 ? v->block_dann : v->block_sonst, v->ort);
        s.arg_start = ausgang[bi] == 1 ? v->arg_start : v->sonst_arg_start;
        s.arg_anzahl = ausgang[bi] == 1 ? v->arg_anzahl : v->sonst_arg_anzahl;
        *v = s;
        wege_geändert = true;
        gestrichen += 1;
    }
    if (wege_geändert)
    {
        spf_ir_cfg_neu_aufbauen(speicher, r);
    }
    if (stat != NULL)
    {
        stat->prüfungen_gestrichen += gestrichen;
    }
    return gestrichen > 0;
}
