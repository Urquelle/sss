// Stellt Schleifen um und holt Unveränderliches aus ihnen heraus (Loop Rotation und LICM). Teil von opt.c.
//
// Der Senker prüft die Bedingung am Anfang jeder Runde. Ob der Rumpf überhaupt läuft, steht vor der Schleife also nicht
// fest, und ein Ladebefehl darf nicht dorthin: Er könnte über einen ungültigen Zeiger gehen, den die Schleife nie anfasst.
// Deshalb steht die Bedingung danach zweimal da:
//
//     Frage ──nein──────────────┐         einmal, vor der Schleife
//       │ ja                    │
//     Vorblock                  │         hierher kommt, was in jeder Runde gleich ist
//       │                       │
//     Rumpf ◄───┐               │
//       …       │ ja            │
//     Kopf ─────┘ ──nein──► Ausgang       am Ende jeder Runde
//
// Im Vorblock steht fest, dass die erste Runde läuft. Nebenbei spart jede Runde einen Sprung.

enum
{
    SL_MAX_SCHLEIFEN = 32,  // so viele Schleifen einer Routine werden angesehen
    SL_MAX_KOPF = 12,       // so viele Befehle werden höchstens verdoppelt
    SL_MAX_GEHOLT = 12,     // so viele Werte holt eine Schleife; jeder belegt in ihr ein Register
    SL_MAX_TIEFE = 6,       // so lang darf die Kette der Operanden sein, die mitkommen
};

// --- Schleifen finden ---

typedef struct OPT_schleife_t
{
    g32 kopf;
    g32 anzahl;
    g32* blöcke;    // in der Reihenfolge, in der sie gefunden wurden; der Kopf zuerst
    n8* drin;       // [Blöcke]
} OPT_schleife_t;

static w32
sl_dominiert(const OPT_dominatoren_t* dom, g32 oben, g32 unten)
{
    while (unten != oben && unten != 0 && dom->idom[unten] != SPF_IR_BLOCK_UNGÜLTIG)
    {
        unten = dom->idom[unten];
    }
    return unten == oben;
}

static w32
sl_ist_rücksprung(const OPT_dominatoren_t* dom, g32 von, g32 kopf)
{
    return dom->idom[von] != SPF_IR_BLOCK_UNGÜLTIG && sl_dominiert(dom, kopf, von);
}

// Die Schleife mit diesem Kopf: alle Blöcke, die ihn erreichen, ohne sie zu verlassen. false: Hier beginnt keine
static w32
sl_schleife(BIS_speicher_t* arbeit, SPF_ir_routine_t* r, const OPT_dominatoren_t* dom, g32 kopf, OPT_schleife_t* erg)
{
    n64 block_anz = bis_sf_anzahl(&r->blöcke);
    SPF_ir_block_t* k = bis_sf_element(&r->blöcke, (n64)kopf);
    w32 gefunden = false;
    for (n64 i = 0; i < bis_sf_anzahl(&k->vorgänger) && !gefunden; ++i)
    {
        gefunden = sl_ist_rücksprung(dom, bis_sf_wert(&k->vorgänger, i), kopf);
    }
    if (!gefunden || dom->idom[kopf] == SPF_IR_BLOCK_UNGÜLTIG || kopf == 0)
    {
        return false;
    }
    *erg = (OPT_schleife_t){
        .kopf = kopf,
        .blöcke = arbeit->Anfordern(arbeit, (g64)block_anz * (g64)sizeof(g32)),
        .drin = arbeit->Anfordern(arbeit, (g64)block_anz),
    };
    memset(erg->drin, 0, (size_t)block_anz);
    erg->drin[kopf] = 1;
    erg->blöcke[erg->anzahl++] = kopf;
    for (g32 fertig = 0; fertig < erg->anzahl; ++fertig)
    {
        g32 hier = erg->blöcke[fertig];
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)hier);
        for (n64 i = 0; i < bis_sf_anzahl(&b->vorgänger); ++i)
        {
            g32 von = bis_sf_wert(&b->vorgänger, i);
            if (erg->drin[von] || dom->idom[von] == SPF_IR_BLOCK_UNGÜLTIG ||
                (hier == kopf && !sl_ist_rücksprung(dom, von, kopf)))
            {
                continue;
            }
            erg->drin[von] = 1;
            erg->blöcke[erg->anzahl++] = von;
        }
    }
    return true;
}

// Köpfe aller Schleifen, innere vor äußeren
static g32
sl_köpfe(SPF_ir_routine_t* r, const OPT_dominatoren_t* dom, g32 köpfe[SL_MAX_SCHLEIFEN])
{
    g32 anzahl = 0;
    for (g32 i = dom->rpo_anzahl; i-- > 0 && anzahl < SL_MAX_SCHLEIFEN;)
    {
        g32 b_id = dom->rpo[i];
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)b_id);
        w32 kopf = false;
        for (n64 k = 0; k < bis_sf_anzahl(&b->vorgänger) && !kopf; ++k)
        {
            kopf = b_id != 0 && sl_ist_rücksprung(dom, bis_sf_wert(&b->vorgänger, k), b_id);
        }
        if (kopf)
        {
            köpfe[anzahl++] = b_id;
        }
    }
    return anzahl;
}

// --- Reihenfolge der Blöcke ---
//
// Die Registervergabe zählt ein Register von der ersten bis zur letzten Stelle, an der ein Wert gebraucht wird, und zwar
// in der Reihenfolge der Blöcke. Ein Vorblock am Ende der Routine würde alles Herausgeholte bis dorthin am Leben halten.

typedef struct OPT_reihe_t
{
    g32* danach;    // [Blöcke] der nächste, sonst UNGÜLTIG. Block 0 ist immer der erste
} OPT_reihe_t;

static void
sl_reihe_einfügen(OPT_reihe_t* reihe, g32 nach, g32 block)
{
    reihe->danach[block] = reihe->danach[nach];
    reihe->danach[nach] = block;
}

static void
sl_reihe_herstellen(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* r, const OPT_reihe_t* reihe)
{
    n64 anzahl = bis_sf_anzahl(&r->blöcke);
    g32* neu = arbeit->Anfordern(arbeit, (g64)anzahl * (g64)sizeof(g32));
    g32 stelle = 0;
    for (g32 b = 0; b != SPF_IR_BLOCK_UNGÜLTIG; b = reihe->danach[b])
    {
        neu[b] = stelle++;
    }
    for (n64 i = 0; i < anzahl; ++i)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, i);
        b->id = neu[i];
        if (bis_sf_anzahl(&b->anweisungen) == 0)
        {
            continue;
        }
        SPF_ir_anweisung_t* a = bis_sf_letztes(&b->anweisungen);
        if (a->op == SPF_IR_OP_SPRUNG || a->op == SPF_IR_OP_VERZWEIGUNG)
        {
            a->block_dann = neu[a->block_dann];
        }
        if (a->op == SPF_IR_OP_VERZWEIGUNG)
        {
            a->block_sonst = neu[a->block_sonst];
        }
    }
    // Jeder Tausch bringt einen Block an seinen Platz; ein Block ist fast 1 KiB groß, darum keine zweite Liste
    for (n64 i = 0; i < anzahl; ++i)
    {
        while ((n64)bis_sf_wert(&r->blöcke, i).id != i)
        {
            n64 ziel = (n64)bis_sf_wert(&r->blöcke, i).id;
            SPF_ir_block_t b = bis_sf_wert(&r->blöcke, ziel);
            bis_sf_wert(&r->blöcke, ziel) = bis_sf_wert(&r->blöcke, i);
            bis_sf_wert(&r->blöcke, i) = b;
        }
    }
    spf_ir_cfg_neu_aufbauen(speicher, r);
}

// --- Umstellen ---

typedef struct OPT_umstellen_t
{
    BIS_speicher_t* speicher;
    BIS_speicher_t* arbeit;
    SPF_ir_routine_t* r;
    g32 wert_anz;   // vor dem Umstellen
    n8* im_kopf;    // [alte Werte] der Kopf berechnet ihn
    g32* kopie;     // [alte Werte] derselbe Wert in der Frage vor der Schleife
} OPT_umstellen_t;

// Ein neuer Block, der nur weiterspringt. Die Werte des Kopfs, die man dahinter braucht, nimmt er als Parameter
typedef struct OPT_zugang_t
{
    g32 block;
    g32* ersatz;    // [alte Werte] Parameter oder UNGÜLTIG
    g32* werte;     // die Werte des Kopfs in der Reihenfolge der Parameter
    g32 anzahl;
} OPT_zugang_t;

static void
sl_sprungziele_ändern(SPF_ir_anweisung_t* a, g32 von, g32 nach)
{
    if (a->op == SPF_IR_OP_SPRUNG || a->op == SPF_IR_OP_VERZWEIGUNG)
    {
        a->block_dann = a->block_dann == von ? nach : a->block_dann;
    }
    if (a->op == SPF_IR_OP_VERZWEIGUNG)
    {
        a->block_sonst = a->block_sonst == von ? nach : a->block_sonst;
    }
}

static g32
sl_argumente_anfügen(BIS_speicher_t* speicher, SPF_ir_routine_t* r, const g32* werte, g32 anzahl, const g32* ersatz)
{
    g32 start = (g32)bis_sf_anzahl(&r->aufruf_argumente);
    for (g32 i = 0; i < anzahl; ++i)
    {
        g32 neu = ersatz != NULL ? ersatz[werte[i]] : werte[i];
        bis_sf_hinzufügen(speicher, &r->aufruf_argumente, neu);
    }
    return start;
}

static w32
sl_kopf_passt(const SPF_ir_block_t* k)
{
    g32 befehle = 0;
    for (n64 i = 0; i + 1 < bis_sf_anzahl(&k->anweisungen); ++i)
    {
        const SPF_ir_anweisung_t* a = bis_sf_element(&k->anweisungen, i);
        // Hier geht es nur ums Verdoppeln; ob ein Befehl anhalten kann, ist gleich
        if (a->op == SPF_IR_OP_ALLOKA || a->op == SPF_IR_OP_PARAMETER || a->ziel < 0 ||
            (a->op != SPF_IR_OP_LADEN && a->op != SPF_IR_OP_DIV && a->op != SPF_IR_OP_MOD && !opt_anweisung_ist_rein(a, false)))
        {
            return false;
        }
        befehle += a->op == SPF_IR_OP_KONST_GANZ || a->op == SPF_IR_OP_KONST_BOOL ? 0 : 1;
    }
    return befehle <= SL_MAX_KOPF;
}

// Merkt sich in `zugang`, welche Werte des Kopfs `a` liest
static void
sl_gelesene_merken(const OPT_umstellen_t* u, OPT_zugang_t* zugang, const SPF_ir_anweisung_t* a)
{
    g32 einzeln[] = { a->op1, a->op2 };
    for (g32 i = 0; i < 2 + a->arg_anzahl + a->sonst_arg_anzahl; ++i)
    {
        g32 v = i < 2 ? einzeln[i]
            : bis_sf_wert(&u->r->aufruf_argumente,
                (n64)(i < 2 + a->arg_anzahl ? a->arg_start + i - 2 : a->sonst_arg_start + i - 2 - a->arg_anzahl));
        if (v >= 0 && v < u->wert_anz && u->im_kopf[v] && zugang->ersatz[v] == SPF_IR_WERT_UNGÜLTIG)
        {
            zugang->ersatz[v] = 0; // die Nummer vergibt sl_zugang_anlegen
            zugang->werte[zugang->anzahl++] = v;
        }
    }
}

static OPT_zugang_t
sl_zugang(const OPT_umstellen_t* u)
{
    OPT_zugang_t z = {
        .block = SPF_IR_BLOCK_UNGÜLTIG,
        .ersatz = u->arbeit->Anfordern(u->arbeit, (g64)(u->wert_anz + 1) * (g64)sizeof(g32)),
        .werte = u->arbeit->Anfordern(u->arbeit, (g64)(u->wert_anz + 1) * (g64)sizeof(g32)),
    };
    for (g32 i = 0; i < u->wert_anz; ++i)
    {
        z.ersatz[i] = SPF_IR_WERT_UNGÜLTIG;
    }
    return z;
}

// Legt den Block an: Er nimmt `zugang->werte` und springt mit den Argumenten des Kopfs nach `ziel`
static void
sl_zugang_anlegen(
    OPT_umstellen_t* u, OPT_zugang_t* zugang, const char* name, g32 ziel, g32 arg_start, g32 arg_anzahl, SPF_ir_ort_t ort)
{
    SPF_ir_block_t* b = spf_ir_block_hinzufügen(u->speicher, u->r, bis_text((char*)name));
    zugang->block = b->id;
    for (g32 i = 0; i < zugang->anzahl; ++i)
    {
        g32 v = zugang->werte[i];
        zugang->ersatz[v] = spf_ir_wert_neu(u->speicher, u->r, bis_sf_wert(&u->r->wert_typen, (n64)v));
        bis_sf_hinzufügen(u->speicher, &b->parameter, zugang->ersatz[v]);
    }
    SPF_ir_anweisung_t s = opt_sprung(ziel, ort);
    s.arg_start = (g32)bis_sf_anzahl(&u->r->aufruf_argumente);
    s.arg_anzahl = arg_anzahl;
    for (g32 i = 0; i < arg_anzahl; ++i)
    {
        g32 v = opt_ersatz_auflösen(zugang->ersatz, u->wert_anz, bis_sf_wert(&u->r->aufruf_argumente, (n64)(arg_start + i)));
        bis_sf_hinzufügen(u->speicher, &u->r->aufruf_argumente, v);
    }
    bis_sf_hinzufügen(u->speicher, &b->anweisungen, s);
}

// Konstanten braucht niemand als Parameter herumzureichen: Sie ziehen vor die Schleife
static void
sl_konstanten_hinaus(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* r, g32 kopf, g32 davor)
{
    SPF_ir_block_t* k = bis_sf_element(&r->blöcke, (n64)kopf);
    SPF_ir_block_t* ziel = bis_sf_element(&r->blöcke, (n64)davor);
    OPT_anweisungen_t bleibt;
    bis_sf_init(&bleibt);
    SPF_ir_anweisung_t schluss = *bis_sf_letztes(&ziel->anweisungen);
    bis_sf_entfernen_ende(&ziel->anweisungen);
    for (n64 i = 0; i < bis_sf_anzahl(&k->anweisungen); ++i)
    {
        SPF_ir_anweisung_t a = bis_sf_wert(&k->anweisungen, i);
        switch (a.op)
        {
            case SPF_IR_OP_KONST_GANZ:
            case SPF_IR_OP_KONST_DEZIMAL:
            case SPF_IR_OP_KONST_BOOL:
            case SPF_IR_OP_KONST_TEXT:
            case SPF_IR_OP_KONST_NICHTS:
            case SPF_IR_OP_KONST_BÜNDEL:
            case SPF_IR_OP_GLOBAL_ADRESSE:
                bis_sf_hinzufügen(speicher, &ziel->anweisungen, a);
                break;
            default:
                bis_sf_hinzufügen(arbeit, &bleibt, a);
                break;
        }
    }
    bis_sf_hinzufügen(speicher, &ziel->anweisungen, schluss);
    opt_anweisungen_übernehmen(speicher, k, &bleibt);
}

// true: Die Blöcke sind andere als vorher, `dom` gilt nicht mehr
static w32
sl_umstellen(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* r, const OPT_dominatoren_t* dom, g32 kopf, OPT_reihe_t* reihe)
{
    OPT_schleife_t sl;
    if (!sl_kopf_passt(bis_sf_element(&r->blöcke, (n64)kopf)) || !sl_schleife(arbeit, r, dom, kopf, &sl))
    {
        return false;
    }
    const SPF_ir_anweisung_t v = *bis_sf_letztes(&bis_sf_element(&r->blöcke, (n64)kopf)->anweisungen);
    if (v.op != SPF_IR_OP_VERZWEIGUNG || sl.drin[v.block_dann] == sl.drin[v.block_sonst])
    {
        return false; // die Schleife endet nicht im Kopf
    }
    w32 dann_drin = sl.drin[v.block_dann];
    g32 innen = dann_drin ? v.block_dann : v.block_sonst;
    g32 außen = dann_drin ? v.block_sonst : v.block_dann;
    if (innen == kopf || bis_sf_letztes(&bis_sf_element(&r->blöcke, (n64)außen)->anweisungen)->op == SPF_IR_OP_PANIK)
    {
        return false; // prüft schon am Ende, oder der Ausgang ist nur eine Falle
    }

    sl_konstanten_hinaus(speicher, arbeit, r, kopf, dom->idom[kopf]);
    OPT_umstellen_t u = {
        .speicher = speicher,
        .arbeit = arbeit,
        .r = r,
        .wert_anz = r->nächste_wert_id,
        .im_kopf = arbeit->Anfordern(arbeit, (g64)r->nächste_wert_id + 1),
        .kopie = arbeit->Anfordern(arbeit, (g64)(r->nächste_wert_id + 1) * (g64)sizeof(g32)),
    };
    memset(u.im_kopf, 0, (size_t)u.wert_anz + 1);
    for (g32 i = 0; i < u.wert_anz; ++i)
    {
        u.kopie[i] = i;
    }
    SPF_ir_block_t* k = bis_sf_element(&r->blöcke, (n64)kopf);
    for (n64 i = 0; i < bis_sf_anzahl(&k->parameter); ++i)
    {
        u.im_kopf[bis_sf_wert(&k->parameter, i)] = 1;
    }
    for (n64 i = 0; i + 1 < bis_sf_anzahl(&k->anweisungen); ++i)
    {
        u.im_kopf[bis_sf_element(&k->anweisungen, i)->ziel] = 1;
    }

    // Wer liest hinter dem Kopf, was er berechnet? Nur wer allein über einen der beiden Wege kommt, kennt den neuen Wert
    w32 innen_allein = bis_sf_anzahl(&bis_sf_element(&r->blöcke, (n64)innen)->vorgänger) == 1;
    w32 außen_allein = bis_sf_anzahl(&bis_sf_element(&r->blöcke, (n64)außen)->vorgänger) == 1;
    n64 block_anz = bis_sf_anzahl(&r->blöcke);
    n8* seite = arbeit->Anfordern(arbeit, (g64)block_anz); // 1: hinter `innen`, 2: hinter `außen`
    OPT_zugang_t rumpf = sl_zugang(&u);
    OPT_zugang_t ausgang = sl_zugang(&u);
    OPT_zugang_t fremd = sl_zugang(&u);
    for (n64 bi = 0; bi < block_anz; ++bi)
    {
        seite[bi] = 0;
        if ((g32)bi == kopf || dom->idom[bi] == SPF_IR_BLOCK_UNGÜLTIG)
        {
            continue;
        }
        seite[bi] = innen_allein && sl_dominiert(dom, innen, (g32)bi) ? 1
            : außen_allein && sl_dominiert(dom, außen, (g32)bi) ? 2 : 0;
        OPT_zugang_t* zugang = seite[bi] == 1 ? &rumpf : seite[bi] == 2 ? &ausgang : &fremd;
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            sl_gelesene_merken(&u, zugang, bis_sf_element(&b->anweisungen, ai));
        }
        if (fremd.anzahl > 0)
        {
            return false; // dort kämen zwei Fassungen zusammen
        }
    }
    SPF_ir_anweisung_t weiter = { .op = SPF_IR_OP_SPRUNG, .op1 = -1, .op2 = -1,
        .arg_start = dann_drin ? v.arg_start : v.sonst_arg_start,
        .arg_anzahl = dann_drin ? v.arg_anzahl : v.sonst_arg_anzahl };
    SPF_ir_anweisung_t hinaus = { .op = SPF_IR_OP_SPRUNG, .op1 = -1, .op2 = -1,
        .arg_start = dann_drin ? v.sonst_arg_start : v.arg_start,
        .arg_anzahl = dann_drin ? v.sonst_arg_anzahl : v.arg_anzahl };
    sl_gelesene_merken(&u, &rumpf, &weiter);
    sl_gelesene_merken(&u, &ausgang, &hinaus);

    sl_zugang_anlegen(&u, &rumpf, "schleife_rumpf", innen, weiter.arg_start, weiter.arg_anzahl, v.ort);
    sl_zugang_anlegen(&u, &ausgang, "schleife_ausgang", außen, hinaus.arg_start, hinaus.arg_anzahl, v.ort);

    // Die Frage vor der Schleife: der Kopf noch einmal, mit eigenen Werten
    g32 frage = spf_ir_block_hinzufügen(speicher, r, bis_text("schleife_frage"))->id;
    g32 vorblock = spf_ir_block_hinzufügen(speicher, r, bis_text("schleife_vorblock"))->id;
    k = bis_sf_element(&r->blöcke, (n64)kopf);
    SPF_ir_block_t* f = bis_sf_element(&r->blöcke, (n64)frage);
    for (n64 i = 0; i < bis_sf_anzahl(&k->parameter); ++i)
    {
        g32 alt = bis_sf_wert(&k->parameter, i);
        u.kopie[alt] = spf_ir_wert_neu(speicher, r, bis_sf_wert(&r->wert_typen, (n64)alt));
        bis_sf_hinzufügen(speicher, &f->parameter, u.kopie[alt]);
    }
    for (n64 i = 0; i + 1 < bis_sf_anzahl(&k->anweisungen); ++i)
    {
        SPF_ir_anweisung_t a = bis_sf_wert(&k->anweisungen, i);
        g32 alt = a.ziel;
        a.op1 = a.op1 >= 0 ? u.kopie[a.op1] : a.op1;
        a.op2 = a.op2 >= 0 ? u.kopie[a.op2] : a.op2;
        g32 start = (g32)bis_sf_anzahl(&r->aufruf_argumente);
        for (g32 m = 0; m < a.arg_anzahl; ++m)
        {
            bis_sf_hinzufügen(speicher, &r->aufruf_argumente, u.kopie[bis_sf_wert(&r->aufruf_argumente, (n64)(a.arg_start + m))]);
        }
        a.arg_start = a.arg_anzahl > 0 ? start : a.arg_start;
        a.ziel = spf_ir_wert_neu(speicher, r, bis_sf_wert(&r->wert_typen, (n64)alt));
        u.kopie[alt] = a.ziel;
        bis_sf_hinzufügen(speicher, &f->anweisungen, a);
    }

    // Beide Verzweigungen führen durch die neuen Zugänge
    for (g32 i = 0; i < 2; ++i)
    {
        w32 vorn = i == 0;
        const g32* ersatz = vorn ? u.kopie : NULL;
        SPF_ir_anweisung_t a = v;
        a.op1 = vorn ? u.kopie[v.op1] : v.op1;
        g32 rumpf_args = vorn ? 0 : sl_argumente_anfügen(speicher, r, rumpf.werte, rumpf.anzahl, ersatz);
        g32 rumpf_anzahl = vorn ? 0 : rumpf.anzahl;
        g32 ausgang_args = sl_argumente_anfügen(speicher, r, ausgang.werte, ausgang.anzahl, ersatz);
        g32 rumpf_ziel = vorn ? vorblock : rumpf.block;
        a.block_dann = dann_drin ? rumpf_ziel : ausgang.block;
        a.arg_start = dann_drin ? rumpf_args : ausgang_args;
        a.arg_anzahl = dann_drin ? rumpf_anzahl : ausgang.anzahl;
        a.block_sonst = dann_drin ? ausgang.block : rumpf_ziel;
        a.sonst_arg_start = dann_drin ? ausgang_args : rumpf_args;
        a.sonst_arg_anzahl = dann_drin ? ausgang.anzahl : rumpf_anzahl;
        if (vorn)
        {
            bis_sf_hinzufügen(speicher, &f->anweisungen, a);
        }
        else
        {
            *bis_sf_letztes(&k->anweisungen) = a;
        }
    }
    SPF_ir_anweisung_t s = opt_sprung(rumpf.block, v.ort);
    s.arg_start = sl_argumente_anfügen(speicher, r, rumpf.werte, rumpf.anzahl, u.kopie);
    s.arg_anzahl = rumpf.anzahl;
    bis_sf_hinzufügen(speicher, &bis_sf_element(&r->blöcke, (n64)vorblock)->anweisungen, s);

    // Frage, Vorblock und Zugang vor die Schleife, der Kopf an ihr Ende, dahinter der Ausgang
    g32 davor = 0;
    while (!sl.drin[reihe->danach[davor]])
    {
        davor = reihe->danach[davor];
    }
    g32 letzter = davor;
    for (g32 b = davor; b != SPF_IR_BLOCK_UNGÜLTIG; b = reihe->danach[b])
    {
        if (reihe->danach[b] == kopf)
        {
            reihe->danach[b] = reihe->danach[kopf];
        }
        letzter = sl.drin[b] ? b : letzter;
    }
    sl_reihe_einfügen(reihe, letzter, kopf);
    sl_reihe_einfügen(reihe, kopf, ausgang.block);
    sl_reihe_einfügen(reihe, davor, rumpf.block);
    sl_reihe_einfügen(reihe, davor, vorblock);
    sl_reihe_einfügen(reihe, davor, frage);

    for (n64 bi = 0; bi < block_anz; ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        if (!sl.drin[bi] && bis_sf_anzahl(&b->anweisungen) > 0)
        {
            sl_sprungziele_ändern(bis_sf_letztes(&b->anweisungen), kopf, frage);
        }
        for (n64 ai = 0; seite[bi] != 0 && ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            opt_anweisung_operanden_ersetzen(r, bis_sf_element(&b->anweisungen, ai),
                seite[bi] == 1 ? rumpf.ersatz : ausgang.ersatz, u.wert_anz);
        }
    }
    spf_ir_cfg_neu_aufbauen(speicher, r);
    return true;
}

// --- Herausholen ---

typedef struct OPT_holen_t
{
    OPT_werte_t w;
    BIS_speicher_t* speicher;
    w32 geprüft;
    const OPT_schleife_t* sl;
    g32 vorblock;
    g32* def_block;             // [Werte]
    SPF_ir_anweisung_t** def;   // [Werte] NULL bei Parametern
    g32 geholt;
    w32 geändert;
} OPT_holen_t;

// Kostet im Rumpf fast nichts: Die Befehlsauswahl faltet ihn in den Benutzer. Er kommt nur mit, wenn ihn jemand braucht
static w32
sl_ist_beiwerk(SPF_ir_op_e op)
{
    switch (op)
    {
        case SPF_IR_OP_KONST_GANZ:
        case SPF_IR_OP_KONST_DEZIMAL:
        case SPF_IR_OP_KONST_BOOL:
        case SPF_IR_OP_KONST_TEXT:
        case SPF_IR_OP_KONST_NICHTS:
        case SPF_IR_OP_KONST_BÜNDEL:
        case SPF_IR_OP_GLOBAL_ADRESSE:
        case SPF_IR_OP_VTABLE_ADRESSE:
        case SPF_IR_OP_ROUTINE_ADRESSE:
        case SPF_IR_OP_ADRESSE_VERSATZ:
        case SPF_IR_OP_ADRESSE_INDEX:
        case SPF_IR_OP_KOPIE:
        case SPF_IR_OP_WANDELN:
        case SPF_IR_OP_NICHT:
        case SPF_IR_OP_GLEICH:
        case SPF_IR_OP_UNGLEICH:
        case SPF_IR_OP_KLEINER:
        case SPF_IR_OP_KLEINER_GLEICH:
        case SPF_IR_OP_GRÖSSER:
        case SPF_IR_OP_GRÖSSER_GLEICH:
            return true;
        default:
            return false;
    }
}

static w32
sl_ist_rechnung(const OPT_holen_t* h, const SPF_ir_anweisung_t* a)
{
    return a->ziel >= 0 && a->op != SPF_IR_OP_ALLOKA && a->op != SPF_IR_OP_PARAMETER &&
        a->op != SPF_IR_OP_UMGEBUNG_LADEN && a->op != SPF_IR_OP_RÜCKRUF_ADRESSE && opt_anweisung_ist_rein(a, h->geprüft);
}

// Ist der Wert in jeder Runde derselbe und steht er vor der Schleife schon bereit, oder lässt er sich dort ausrechnen?
static w32
sl_ist_fest(const OPT_holen_t* h, g32 wert, g32 tiefe)
{
    if (wert < 0 || !h->sl->drin[h->def_block[wert]])
    {
        return true;
    }
    const SPF_ir_anweisung_t* a = h->def[wert];
    return tiefe > 0 && a != NULL && sl_ist_beiwerk(a->op) && a->arg_anzahl == 0 &&
        sl_ist_fest(h, a->op1, tiefe - 1) && sl_ist_fest(h, a->op2, tiefe - 1);
}

static void
sl_holen(OPT_holen_t* h, g32 wert)
{
    if (wert < 0 || !h->sl->drin[h->def_block[wert]])
    {
        return;
    }
    SPF_ir_anweisung_t a = *h->def[wert];
    sl_holen(h, a.op1);
    sl_holen(h, a.op2);
    for (g32 i = 0; i < a.arg_anzahl; ++i)
    {
        sl_holen(h, bis_sf_wert(&h->w.r->aufruf_argumente, (n64)(a.arg_start + i)));
    }
    *h->def[wert] = (SPF_ir_anweisung_t){ .op = SPF_IR_OP_UNGÜLTIG, .ziel = SPF_IR_WERT_UNGÜLTIG }; // räumt sl_lücken_schließen weg
    SPF_ir_block_t* b = bis_sf_element(&h->w.r->blöcke, (n64)h->vorblock);
    SPF_ir_anweisung_t schluss = *bis_sf_letztes(&b->anweisungen);
    *bis_sf_letztes(&b->anweisungen) = a;
    h->def[wert] = bis_sf_letztes(&b->anweisungen);
    h->def_block[wert] = h->vorblock;
    bis_sf_hinzufügen(h->speicher, &b->anweisungen, schluss);
    h->geändert = true;
}

// Bleibt der Speicher, den `a` liest, während der ganzen Schleife gleich?
static w32
sl_ladung_ist_fest(const OPT_holen_t* h, const SPF_ir_anweisung_t* a)
{
    OPT_ort_t ort = we_ort(&h->w, a->op1);
    g64 bytes = spf_ir_typ_byte_größe(a->typ);
    for (g32 i = 0; i < h->sl->anzahl; ++i)
    {
        const OPT_block_änderungen_t* ä = &h->w.änderungen[h->sl->blöcke[i]];
        if (ä->zu_viele)
        {
            return false;
        }
        for (g32 k = 0; k < ä->anzahl; ++k)
        {
            if (we_trifft(&h->w, &ä->liste[k], &ort, bytes) &&
                !(a->typ_trennt && spf_ir_zugriffe_getrennt(ä->liste[k].typ, a->typ)))
            {
                return false;
            }
        }
    }
    return true;
}

// `läuft_immer`: Betritt jemand die Schleife, kommt er sicher hier an. Liefert, ob das auch noch am Ende des Blocks gilt
static w32
sl_block_leeren(OPT_holen_t* h, g32 b_id, w32 läuft_immer)
{
    SPF_ir_block_t* b = bis_sf_element(&h->w.r->blöcke, (n64)b_id);
    n64 anzahl = bis_sf_anzahl(&b->anweisungen);
    if (bis_sf_letztes(&b->anweisungen)->op == SPF_IR_OP_PANIK)
    {
        return false;
    }
    for (n64 ai = 0; ai + 1 < anzahl && h->geholt < SL_MAX_GEHOLT; ++ai)
    {
        const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
        if (a->op == SPF_IR_OP_UNGÜLTIG)
        {
            continue; // schon geholt
        }
        w32 rechnung = sl_ist_rechnung(h, a);
        w32 laden = a->op == SPF_IR_OP_LADEN && a->ziel >= 0;
        if ((!rechnung && !laden) || sl_ist_beiwerk(a->op))
        {
            // Wer hier anhält, kommt an das Laden dahinter nicht mehr
            läuft_immer = läuft_immer && (rechnung || a->op == SPF_IR_OP_SPEICHERN);
            continue;
        }
        w32 fest = sl_ist_fest(h, a->op1, SL_MAX_TIEFE) && sl_ist_fest(h, a->op2, SL_MAX_TIEFE);
        for (g32 i = 0; i < a->arg_anzahl && fest; ++i)
        {
            fest = sl_ist_fest(h, bis_sf_wert(&h->w.r->aufruf_argumente, (n64)(a->arg_start + i)), SL_MAX_TIEFE);
        }
        if (fest && (rechnung || (läuft_immer && sl_ladung_ist_fest(h, a))))
        {
            h->geholt += 1;
            sl_holen(h, a->ziel);
        }
    }
    return läuft_immer;
}

static void
sl_lücken_schließen(SPF_ir_routine_t* r)
{
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        n64 bleibt = 0;
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            SPF_ir_anweisung_t a = bis_sf_wert(&b->anweisungen, ai);
            if (a.op != SPF_IR_OP_UNGÜLTIG)
            {
                *bis_sf_element(&b->anweisungen, bleibt++) = a;
            }
        }
        opt_anweisungen_kürzen(b, bleibt);
    }
}

// Der eine Block, der von außen in die Schleife springt und sonst nirgendwohin; sonst UNGÜLTIG
static g32
sl_vorblock(SPF_ir_routine_t* r, const OPT_schleife_t* sl)
{
    const SPF_ir_block_t* k = bis_sf_element(&r->blöcke, (n64)sl->kopf);
    g32 erg = SPF_IR_BLOCK_UNGÜLTIG;
    for (n64 i = 0; i < bis_sf_anzahl(&k->vorgänger); ++i)
    {
        g32 von = bis_sf_wert(&k->vorgänger, i);
        if (sl->drin[von])
        {
            continue;
        }
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)von);
        if (erg != SPF_IR_BLOCK_UNGÜLTIG || bis_sf_letztes(&b->anweisungen)->op != SPF_IR_OP_SPRUNG)
        {
            return SPF_IR_BLOCK_UNGÜLTIG;
        }
        erg = von;
    }
    return erg;
}

static w32
sl_unveränderliches_holen(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* r, w32 geprüft)
{
    OPT_holen_t h = { .w = we_anlegen(arbeit, r), .speicher = speicher, .geprüft = geprüft };
    g32 köpfe[SL_MAX_SCHLEIFEN];
    g32 anzahl = sl_köpfe(r, &h.w.dom, köpfe);
    h.def_block = arbeit->Anfordern(arbeit, (g64)h.w.wert_anz * (g64)sizeof(g32));
    h.def = arbeit->Anfordern(arbeit, (g64)h.w.wert_anz * (g64)sizeof(SPF_ir_anweisung_t*));
    for (g32 i = 0; i < h.w.wert_anz; ++i)
    {
        h.def_block[i] = 0;
        h.def[i] = NULL;
    }
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        for (n64 i = 0; i < bis_sf_anzahl(&b->parameter); ++i)
        {
            h.def_block[bis_sf_wert(&b->parameter, i)] = (g32)bi;
        }
        for (n64 i = 0; i < bis_sf_anzahl(&b->anweisungen); ++i)
        {
            SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, i);
            if (a->ziel >= 0)
            {
                h.def_block[a->ziel] = (g32)bi;
                h.def[a->ziel] = a;
            }
        }
    }
    for (g32 s = 0; s < anzahl; ++s)
    {
        OPT_schleife_t sl;
        if (!sl_schleife(arbeit, r, &h.w.dom, köpfe[s], &sl))
        {
            continue;
        }
        h.vorblock = sl_vorblock(r, &sl);
        if (h.vorblock == SPF_IR_BLOCK_UNGÜLTIG)
        {
            continue;
        }
        h.sl = &sl;
        h.geholt = 0;
        // Der Kopf läuft in der ersten Runde auf jeden Fall, dazu alles, wohin er ohne Verzweigung führt
        n8* immer = arbeit->Anfordern(arbeit, (g64)bis_sf_anzahl(&r->blöcke));
        memset(immer, 0, (size_t)bis_sf_anzahl(&r->blöcke));
        immer[sl.kopf] = 1;
        for (g32 i = 0; i < h.w.dom.rpo_anzahl; ++i)
        {
            g32 b_id = h.w.dom.rpo[i];
            if (!sl.drin[b_id] || !sl_block_leeren(&h, b_id, immer[b_id]))
            {
                continue;
            }
            const SPF_ir_anweisung_t* schluss = bis_sf_letztes(&bis_sf_element(&r->blöcke, (n64)b_id)->anweisungen);
            if (schluss->op == SPF_IR_OP_SPRUNG && sl.drin[schluss->block_dann])
            {
                immer[schluss->block_dann] = 1;
            }
        }
    }
    sl_lücken_schließen(r);
    return h.geändert;
}

w32
spf_opt_routine_unveränderliches(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* r, SPF_sicherheits_modus_e modus)
{
    w32 geprüft = modus == SPF_SICHERHEIT_DEBUG || modus == SPF_SICHERHEIT_RELEASE_SICHER;
    return speicher != NULL && r != NULL && bis_sf_anzahl(&r->blöcke) >= 2 &&
        sl_unveränderliches_holen(speicher, arbeit, r, geprüft);
}

w32
spf_opt_routine_schleifen(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* r, SPF_sicherheits_modus_e modus, SPF_opt_statistik_t* stat)
{
    if (speicher == NULL || r == NULL || bis_sf_anzahl(&r->blöcke) < 2)
    {
        return false;
    }
    // Vorgänger und Nachfolger stimmen noch von der Nachbereinigung
    OPT_dominatoren_t dom = opt_dominatoren_berechnen(arbeit, r);
    g32 köpfe[SL_MAX_SCHLEIFEN];
    g32 anzahl = sl_köpfe(r, &dom, köpfe);
    if (anzahl == 0)
    {
        return false;
    }
    enum { NEUE_JE_SCHLEIFE = 4 };
    n64 blöcke = bis_sf_anzahl(&r->blöcke);
    OPT_reihe_t reihe = {
        .danach = arbeit->Anfordern(arbeit, ((g64)blöcke + anzahl * NEUE_JE_SCHLEIFE) * (g64)sizeof(g32)),
    };
    for (n64 i = 0; i < blöcke; ++i)
    {
        reihe.danach[i] = i + 1 < blöcke ? (g32)i + 1 : SPF_IR_BLOCK_UNGÜLTIG;
    }
    g32 umgestellt = 0;
    for (g32 i = 0; i < anzahl; ++i)
    {
        if (sl_umstellen(speicher, arbeit, r, &dom, köpfe[i], &reihe))
        {
            umgestellt += 1;
            dom = opt_dominatoren_berechnen(arbeit, r);
        }
    }
    w32 geholt = spf_opt_routine_unveränderliches(speicher, arbeit, r, modus);
    if (umgestellt > 0)
    {
        sl_reihe_herstellen(speicher, arbeit, r, &reihe);
    }
    if (stat != NULL)
    {
        stat->schleifen_umgestellt += umgestellt;
    }
    return umgestellt > 0 || geholt;
}
