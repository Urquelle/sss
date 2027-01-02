// Spart Kopien zwischen Plätzen (ALLOKA), Plätze, die niemand liest, und 0 in leere Plätze. Teil von opt.c.
//
// Routinen mit Varianten, Option und mehreren Ergebnissen reichen dieselben Bytes oft weiter, vor allem nach dem Einbetten:
//
//     kopieren a <- quelle      kopieren b <- a      kopieren ziel <- b
//
// Vier Schritte, die sich gegenseitig nützen:
//   1. Lesen an der Quelle: Solange sich weder `a` noch `quelle` ändert, liest man statt aus `a` gleich aus `quelle`.
//   2. Zusammenlegen: Ist die Kopie der einzige Berührungspunkt zweier Plätze, genügt einer, und sie entfällt.
//   3. Nullen: Eine Kopie aus einem Platz, den niemand beschreibt, ist ein NULLEN.
//   4. Streichen: In einen Platz, den niemand liest, muss auch niemand schreiben.

enum
{
    PL_MAX_KOPIEN = 16,     // so viele Kopien merkt sich ein Block
    PL_MAX_NUTZUNGEN = 64,  // mehr Stellen je Platz lohnen die Suche nicht
    PL_MAX_BLÖCKE = 400,
    PL_MAX_RUNDEN = 8,
};

static w32
pl_hat_kopien(SPF_ir_routine_t* r)
{
    w32 platz = false;
    w32 kopie = false;
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            SPF_ir_op_e op = bis_sf_element(&b->anweisungen, ai)->op;
            platz = platz || op == SPF_IR_OP_ALLOKA;
            kopie = kopie || op == SPF_IR_OP_KOPIEREN || op == SPF_IR_OP_NULLEN;
            if (platz && kopie)
            {
                return true;
            }
        }
    }
    return false;
}

// --- 1. An der Quelle lesen ---

typedef struct OPT_kopie_t
{
    OPT_ort_t ziel;
    OPT_ort_t quelle;
    g64 bytes;
} OPT_kopie_t;

// Bleibt die Adresse gültig, bis etwas den Speicher ändert? Was ein Aufruf liefert, hält nur bis zur nächsten ALLOKA
static w32
pl_quelle_hält(const OPT_werte_t* w, OPT_ort_t ort)
{
    if (!ort.fest || ort.basis < 0 || ort.basis >= w->wert_anz)
    {
        return false;
    }
    switch (w->herkunft[ort.basis].op)
    {
        case SPF_IR_OP_ALLOKA:
        case SPF_IR_OP_PARAMETER:
        case SPF_IR_OP_GLOBAL_ADRESSE:
        case SPF_IR_OP_KONST_TEXT:
        case SPF_IR_OP_UMGEBUNG_LADEN:
        case SPF_IR_OP_LADEN:
            return true;
        default:
            return false;
    }
}

static w32
pl_ist_platz(const OPT_werte_t* w, g32 basis)
{
    return we_herkunft(w, basis, SPF_IR_OP_ALLOKA) != NULL;
}

// Steht, was an `ort` liegt, auch an der Quelle einer Kopie? Dann zeigt `ort` danach dorthin
static w32
pl_zur_quelle(const OPT_kopie_t* kopien, g32 anzahl, OPT_ort_t* ort, g64 bytes)
{
    for (g32 i = 0; ort->fest && i < anzahl; ++i)
    {
        const OPT_kopie_t* k = &kopien[i];
        if (k->ziel.basis == ort->basis && ort->abstand >= k->ziel.abstand &&
            ort->abstand + bytes <= k->ziel.abstand + k->bytes)
        {
            *ort = (OPT_ort_t){ .basis = k->quelle.basis, .fest = true,
                .abstand = k->quelle.abstand + (ort->abstand - k->ziel.abstand) };
            return true;
        }
    }
    return false;
}

static g32
pl_adresse_anfügen(
    BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* r, OPT_anweisungen_t* liste, OPT_ort_t ort,
    SPF_ir_ort_t stelle)
{
    if (ort.abstand == 0)
    {
        return ort.basis;
    }
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_ADRESSE_VERSATZ,
        .typ = SPF_IR_TYP_ZEIGER,
        .ziel = spf_ir_wert_neu(speicher, r, SPF_IR_TYP_ZEIGER),
        .op1 = ort.basis,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = ort.abstand,
        .block_dann = SPF_IR_BLOCK_UNGÜLTIG,
        .block_sonst = SPF_IR_BLOCK_UNGÜLTIG,
        .ort = stelle,
    };
    bis_sf_hinzufügen(arbeit, liste, a);
    return a.ziel;
}

// Erst wenn im Block hinter einer Kopie in einen eigenen Platz noch etwas liest, lohnt es sich, ihn durchzugehen
static w32
pl_liest_nach_kopie(const OPT_werte_t* w, const SPF_ir_block_t* b)
{
    w32 kopiert = false;
    for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
    {
        const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
        if (kopiert && (a->op == SPF_IR_OP_LADEN || a->op == SPF_IR_OP_KOPIEREN))
        {
            return true;
        }
        kopiert = kopiert || (a->op == SPF_IR_OP_KOPIEREN && we_ist_eigen(w, we_ort(w, a->op1).basis));
    }
    return false;
}

static g32
pl_an_der_quelle_lesen(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, const OPT_werte_t* w)
{
    SPF_ir_routine_t* r = w->r;
    g32 gespart = 0;
    for (g32 k = 0; k < w->dom.rpo_anzahl; ++k)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)w->dom.rpo[k]);
        if (!pl_liest_nach_kopie(w, b))
        {
            continue;
        }
        OPT_kopie_t kopien[PL_MAX_KOPIEN];
        g32 anzahl = 0;
        g32 hier = 0;
        OPT_anweisungen_t neu;
        bis_sf_init(&neu);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            SPF_ir_anweisung_t a = bis_sf_wert(&b->anweisungen, ai);
            OPT_ort_t quelle = we_ort(w, a.op == SPF_IR_OP_KOPIEREN ? a.op2 : a.op1);
            OPT_ort_t ziel = we_ort(w, a.op1);
            if (a.op == SPF_IR_OP_LADEN && anzahl > 0 && a.ziel >= 0 &&
                pl_zur_quelle(kopien, anzahl, &quelle, spf_ir_typ_byte_größe(a.typ)))
            {
                a.op1 = pl_adresse_anfügen(speicher, arbeit, r, &neu, quelle, a.ort);
                a.typ_trennt = false; // was der Typ über die Kopie sagt, gilt nicht für ihre Quelle
                hier += 1;
            }
            else if (a.op == SPF_IR_OP_KOPIEREN && a.ganz_wert > 0)
            {
                if (anzahl > 0 && pl_zur_quelle(kopien, anzahl, &quelle, a.ganz_wert))
                {
                    hier += 1;
                    if (ziel.fest && quelle.basis == ziel.basis && quelle.abstand == ziel.abstand)
                    {
                        continue; // zurück, woher es kam
                    }
                    w32 im_selben = quelle.basis == ziel.basis; // könnte sich überlappen
                    a.op2 = im_selben ? a.op2 : pl_adresse_anfügen(speicher, arbeit, r, &neu, quelle, a.ort);
                }
            }
            bis_sf_hinzufügen(arbeit, &neu, a);

            OPT_änderung_t ä;
            w32 ändert = we_änderung(w, &a, &ä);
            g32 bleiben = 0;
            for (g32 i = 0; i < anzahl; ++i)
            {
                w32 hält = !ändert ||
                    (!we_trifft(w, &ä, &kopien[i].ziel, kopien[i].bytes) && !we_trifft(w, &ä, &kopien[i].quelle, kopien[i].bytes));
                if (a.op == SPF_IR_OP_ALLOKA)
                {
                    hält = hält && pl_ist_platz(w, kopien[i].quelle.basis);
                }
                if (hält)
                {
                    kopien[bleiben++] = kopien[i];
                }
            }
            anzahl = bleiben;
            if (a.op == SPF_IR_OP_KOPIEREN && a.ganz_wert > 0 && ziel.fest && we_ist_eigen(w, ziel.basis) &&
                quelle.basis != ziel.basis && pl_quelle_hält(w, quelle) && anzahl < PL_MAX_KOPIEN)
            {
                kopien[anzahl++] = (OPT_kopie_t){ .ziel = ziel, .quelle = quelle, .bytes = a.ganz_wert };
            }
        }
        if (hier > 0)
        {
            opt_anweisungen_übernehmen(speicher, b, &neu);
            gespart += hier;
        }
    }
    return gespart;
}

// --- 2. Plätze zusammenlegen ---

typedef struct OPT_stelle_t
{
    g32 block;
    g32 nummer; // der Anweisung im Block
} OPT_stelle_t;

typedef struct OPT_kopierplatz_t
{
    g32 wert;
    g64 bytes;
    OPT_stelle_t ort;
    OPT_stelle_t nutzungen[PL_MAX_NUTZUNGEN];
    g32 anzahl;
    w32 zu_viele;
    w32 vergeben; // in dieser Runde schon an einem Zusammenlegen beteiligt
} OPT_kopierplatz_t;

typedef struct OPT_kopierplätze_t
{
    OPT_werte_t w;
    OPT_kopierplatz_t* plätze;
    g32 anzahl;
    g32* nummer;    // [Werte] in `plätze`, sonst -1
    n8* gesehen;    // [Blöcke]
    g32* offen;     // [Blöcke]
} OPT_kopierplätze_t;

static void
pl_nutzung_merken(OPT_kopierplätze_t* p, g32 wert, OPT_stelle_t stelle)
{
    OPT_ort_t ort = we_ort(&p->w, wert);
    g32 n = ort.basis >= 0 && ort.basis < p->w.wert_anz ? p->nummer[ort.basis] : -1;
    if (n < 0)
    {
        return;
    }
    OPT_kopierplatz_t* platz = &p->plätze[n];
    if (platz->anzahl > 0 && platz->nutzungen[platz->anzahl - 1].block == stelle.block &&
        platz->nutzungen[platz->anzahl - 1].nummer == stelle.nummer)
    {
        return;
    }
    if (platz->anzahl == PL_MAX_NUTZUNGEN)
    {
        platz->zu_viele = true;
        return;
    }
    platz->nutzungen[platz->anzahl++] = stelle;
}

// Rechnet nur mit der Adresse; wer das Ergebnis nutzt, zählt selbst
static w32
pl_ist_adressrechnung(SPF_ir_op_e op)
{
    return op == SPF_IR_OP_ADRESSE_VERSATZ || op == SPF_IR_OP_ADRESSE_INDEX || op == SPF_IR_OP_KOPIE;
}

static OPT_kopierplätze_t
pl_plätze_suchen(BIS_speicher_t* arbeit, const OPT_werte_t* w)
{
    OPT_kopierplätze_t p = { .w = *w };
    const SPF_ir_routine_t* r = w->r;
    n64 block_anz = bis_sf_anzahl(&r->blöcke);
    p.nummer = arbeit->Anfordern(arbeit, ((g64)p.w.wert_anz + 1) * (g64)sizeof(g32));
    p.gesehen = arbeit->Anfordern(arbeit, (g64)block_anz + 1);
    p.offen = arbeit->Anfordern(arbeit, ((g64)block_anz + 1) * (g64)sizeof(g32));
    g32 platz_anz = 0;
    for (g32 i = 0; i < p.w.wert_anz; ++i)
    {
        p.nummer[i] = -1;
        platz_anz += pl_ist_platz(&p.w, i) ? 1 : 0;
    }
    p.plätze = arbeit->Anfordern(arbeit, ((g64)platz_anz + 1) * (g64)sizeof(OPT_kopierplatz_t));
    for (n64 bi = 0; bi < block_anz; ++bi)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            if (a->op == SPF_IR_OP_ALLOKA && pl_ist_platz(&p.w, a->ziel))
            {
                OPT_kopierplatz_t* platz = &p.plätze[p.anzahl];
                platz->wert = a->ziel;
                platz->bytes = a->ganz_wert;
                platz->ort = (OPT_stelle_t){ .block = (g32)bi, .nummer = (g32)ai };
                platz->anzahl = 0;
                platz->zu_viele = false;
                platz->vergeben = false;
                p.nummer[a->ziel] = p.anzahl++;
            }
        }
    }
    for (n64 bi = 0; bi < block_anz; ++bi)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        for (n64 ai = 0; p.w.dom.idom[bi] != SPF_IR_BLOCK_UNGÜLTIG && ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            if (pl_ist_adressrechnung(a->op))
            {
                continue;
            }
            OPT_stelle_t stelle = { .block = (g32)bi, .nummer = (g32)ai };
            pl_nutzung_merken(&p, a->op1, stelle);
            pl_nutzung_merken(&p, a->op2, stelle);
            for (g32 m = 0; m < a->arg_anzahl && a->arg_start >= 0; ++m)
            {
                pl_nutzung_merken(&p, bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + m)), stelle);
            }
            for (g32 m = 0; a->op == SPF_IR_OP_VERZWEIGUNG && m < a->sonst_arg_anzahl && a->sonst_arg_start >= 0; ++m)
            {
                pl_nutzung_merken(&p, bis_sf_wert(&r->aufruf_argumente, (n64)(a->sonst_arg_start + m)), stelle);
            }
        }
    }
    return p;
}

// Sieht sich einen Block ab `ab` an. true: Dort steht eine Nutzung von `ziel`. `weiter`: Der Weg führt über ihn hinaus;
// an `halt` (UNGÜLTIG: keiner) endet er
static w32
pl_block_ansehen(const OPT_kopierplatz_t* ziel, g32 block, g32 ab, OPT_stelle_t halt, w32* weiter)
{
    w32 gehalten = halt.block == block && halt.nummer >= ab;
    *weiter = !gehalten;
    for (g32 i = 0; i < ziel->anzahl; ++i)
    {
        OPT_stelle_t n = ziel->nutzungen[i];
        if (n.block == block && n.nummer >= ab && (!gehalten || n.nummer < halt.nummer))
        {
            return true;
        }
    }
    return false;
}

// Kommt man von einer der Stellen `von` (sie selbst zählen nicht) zu einer Nutzung von `ziel`, ohne über `halt` zu gehen?
static w32
pl_erreicht(OPT_kopierplätze_t* p, const OPT_stelle_t* von, g32 von_anzahl, const OPT_kopierplatz_t* ziel, OPT_stelle_t halt)
{
    SPF_ir_routine_t* r = p->w.r;
    memset(p->gesehen, 0, (size_t)bis_sf_anzahl(&r->blöcke));
    g32 offen = 0;
    for (g32 i = 0; i < von_anzahl || offen > 0;)
    {
        g32 block;
        g32 ab = 0;
        if (offen > 0)
        {
            block = p->offen[--offen];
        }
        else
        {
            block = von[i].block;
            ab = von[i].nummer + 1;
            ++i;
        }
        w32 weiter = false;
        if (pl_block_ansehen(ziel, block, ab, halt, &weiter))
        {
            return true;
        }
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)block);
        for (n64 k = 0; weiter && k < bis_sf_anzahl(&b->nachfolger); ++k)
        {
            g32 nach = bis_sf_wert(&b->nachfolger, k);
            if (!p->gesehen[nach])
            {
                p->gesehen[nach] = 1;
                p->offen[offen++] = nach;
            }
        }
    }
    return false;
}

static const OPT_stelle_t PL_KEIN_HALT = { .block = SPF_IR_BLOCK_UNGÜLTIG };

// Läuft der Block höchstens einmal? Eine ALLOKA in einer Schleife ist in jeder Runde ein neuer, leerer Platz
static w32
pl_läuft_einmal(OPT_kopierplätze_t* p, g32 block)
{
    OPT_kopierplatz_t hier = { .nutzungen = { { .block = block } }, .anzahl = 1 };
    return block == 0 || !pl_erreicht(p, hier.nutzungen, 1, &hier, PL_KEIN_HALT);
}

static w32
pl_steht_vor(const OPT_kopierplätze_t* p, OPT_stelle_t a, OPT_stelle_t b)
{
    return a.block == b.block ? a.nummer < b.nummer : sl_dominiert(&p->w.dom, a.block, b.block);
}

// `kopieren b <- a` ist die einzige Stelle, an der sich beide berühren: Wer `b` benutzt hat, kommt nie mehr zu `a` oder zur
// Kopie, und wer `a` benutzt hat, kommt nur über die Kopie zu `b`
static w32
pl_darf_zusammen(OPT_kopierplätze_t* p, const OPT_kopierplatz_t* a, const OPT_kopierplatz_t* b, OPT_stelle_t kopie)
{
    if (a->zu_viele || b->zu_viele || a->vergeben || b->vergeben || p->w.entkommt[a->wert] ||
        (!pl_steht_vor(p, a->ort, b->ort) && !pl_steht_vor(p, b->ort, a->ort)) ||
        !pl_läuft_einmal(p, a->ort.block) || !pl_läuft_einmal(p, b->ort.block))
    {
        return false;
    }
    // Die Nutzungen ohne die Kopie selbst
    OPT_kopierplatz_t nur_a = { .anzahl = 0 };
    OPT_kopierplatz_t nur_b = { .anzahl = 0 };
    OPT_kopierplatz_t nur_kopie = { .nutzungen = { kopie }, .anzahl = 1 };
    for (g32 i = 0; i < a->anzahl; ++i)
    {
        if (a->nutzungen[i].block != kopie.block || a->nutzungen[i].nummer != kopie.nummer)
        {
            nur_a.nutzungen[nur_a.anzahl++] = a->nutzungen[i];
        }
    }
    for (g32 i = 0; i < b->anzahl; ++i)
    {
        if (b->nutzungen[i].block != kopie.block || b->nutzungen[i].nummer != kopie.nummer)
        {
            nur_b.nutzungen[nur_b.anzahl++] = b->nutzungen[i];
        }
    }
    return !pl_erreicht(p, nur_b.nutzungen, nur_b.anzahl, &nur_kopie, PL_KEIN_HALT) &&
        !pl_erreicht(p, nur_b.nutzungen, nur_b.anzahl, &nur_a, PL_KEIN_HALT) &&
        !pl_erreicht(p, nur_a.nutzungen, nur_a.anzahl, &nur_b, kopie);
}

static w32
pl_kopiert_zwischen_plätzen(const OPT_werte_t* w)
{
    for (g32 k = 0; k < w->dom.rpo_anzahl; ++k)
    {
        const SPF_ir_block_t* b = bis_sf_element(&w->r->blöcke, (n64)w->dom.rpo[k]);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            if (a->op == SPF_IR_OP_KOPIEREN && pl_ist_platz(w, we_ort(w, a->op1).basis) && we_ist_eigen(w, we_ort(w, a->op2).basis))
            {
                return true;
            }
        }
    }
    return false;
}

static g32
pl_zusammenlegen(BIS_speicher_t* arbeit, const OPT_werte_t* w)
{
    SPF_ir_routine_t* r = w->r;
    n64 block_anz = bis_sf_anzahl(&r->blöcke);
    if (block_anz > PL_MAX_BLÖCKE || !pl_kopiert_zwischen_plätzen(w))
    {
        return 0;
    }
    OPT_kopierplätze_t p = pl_plätze_suchen(arbeit, w);
    g32 wert_anz = p.w.wert_anz;
    g32* ersatz = arbeit->Anfordern(arbeit, ((g64)wert_anz + 1) * (g64)sizeof(g32));
    for (g32 i = 0; i < wert_anz; ++i)
    {
        ersatz[i] = SPF_IR_WERT_UNGÜLTIG;
    }
    const SPF_ir_anweisung_t weg = { .op = SPF_IR_OP_UNGÜLTIG, .ziel = SPF_IR_WERT_UNGÜLTIG,
        .op1 = SPF_IR_WERT_UNGÜLTIG, .op2 = SPF_IR_WERT_UNGÜLTIG };
    g32 gespart = 0;
    for (g32 k = 0; k < p.w.dom.rpo_anzahl; ++k)
    {
        g32 bi = p.w.dom.rpo[k];
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            SPF_ir_anweisung_t* kopie = bis_sf_element(&b->anweisungen, ai);
            if (kopie->op != SPF_IR_OP_KOPIEREN)
            {
                continue;
            }
            OPT_ort_t nach = we_ort(&p.w, kopie->op1);
            OPT_ort_t von = we_ort(&p.w, kopie->op2);
            g32 nb = nach.fest && nach.abstand == 0 && nach.basis >= 0 && nach.basis < wert_anz ? p.nummer[nach.basis] : -1;
            g32 na = von.fest && von.abstand == 0 && von.basis >= 0 && von.basis < wert_anz ? p.nummer[von.basis] : -1;
            if (na < 0 || nb < 0 || na == nb || p.plätze[nb].bytes != kopie->ganz_wert || p.plätze[na].bytes < kopie->ganz_wert ||
                !pl_darf_zusammen(&p, &p.plätze[na], &p.plätze[nb], (OPT_stelle_t){ .block = bi, .nummer = (g32)ai }))
            {
                continue;
            }
            OPT_kopierplatz_t* pa = &p.plätze[na];
            OPT_kopierplatz_t* pb = &p.plätze[nb];
            SPF_ir_anweisung_t* platz_a = bis_sf_element(&bis_sf_element(&r->blöcke, (n64)pa->ort.block)->anweisungen, (n64)pa->ort.nummer);
            SPF_ir_anweisung_t* platz_b = bis_sf_element(&bis_sf_element(&r->blöcke, (n64)pb->ort.block)->anweisungen, (n64)pb->ort.nummer);
            if (!pl_steht_vor(&p, pa->ort, pb->ort))
            {
                *platz_b = *platz_a; // der gemeinsame Platz muss vor beiden stehen
                platz_b = platz_a;
            }
            *platz_b = weg;
            *kopie = weg;
            ersatz[pb->wert] = pa->wert;
            pa->vergeben = true;
            pb->vergeben = true;
            gespart += 1;
        }
    }
    if (gespart == 0)
    {
        return 0;
    }
    // Die Plätze können verschiedene Typen gehabt haben: Über sie ist jetzt nichts mehr bekannt
    for (n64 bi = 0; bi < block_anz; ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            OPT_ort_t ort = we_ort(&p.w, a->op1);
            if ((a->op == SPF_IR_OP_LADEN || a->op == SPF_IR_OP_SPEICHERN) && ort.basis >= 0 && ort.basis < wert_anz &&
                p.nummer[ort.basis] >= 0 && p.plätze[p.nummer[ort.basis]].vergeben)
            {
                a->typ_trennt = false;
            }
        }
    }
    opt_routine_alle_operanden_ersetzen(r, ersatz, wert_anz);
    sl_lücken_schließen(r);
    return gespart;
}

// --- 3. Kopien aus leeren Plätzen ---

static g32
pl_leere_kopien_nullen(BIS_speicher_t* arbeit, const OPT_werte_t* w)
{
    n8* beschrieben = arbeit->Anfordern(arbeit, (g64)w->wert_anz + 1);
    memset(beschrieben, 0, (size_t)w->wert_anz + 1);
    for (g32 k = 0; k < w->dom.rpo_anzahl; ++k)
    {
        const SPF_ir_block_t* b = bis_sf_element(&w->r->blöcke, (n64)w->dom.rpo[k]);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            OPT_änderung_t ä;
            if (we_änderung(w, bis_sf_element(&b->anweisungen, ai), &ä) && !ä.alles && ä.ort.basis >= 0)
            {
                beschrieben[ä.ort.basis] = 1;
            }
        }
    }
    g32 gespart = 0;
    for (g32 k = 0; k < w->dom.rpo_anzahl; ++k)
    {
        SPF_ir_block_t* b = bis_sf_element(&w->r->blöcke, (n64)w->dom.rpo[k]);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            OPT_ort_t von = we_ort(w, a->op2);
            if (a->op == SPF_IR_OP_KOPIEREN && a->ganz_wert > 0 && von.fest && we_ist_eigen(w, von.basis) && !beschrieben[von.basis])
            {
                a->op = SPF_IR_OP_NULLEN;
                a->op2 = SPF_IR_WERT_UNGÜLTIG;
                gespart += 1;
            }
        }
    }
    return gespart;
}

// --- 4. Schreiben streichen ---

static g32
pl_schreiben_streichen(BIS_speicher_t* arbeit, const OPT_werte_t* w, w32 geprüft)
{
    n8* gelesen = arbeit->Anfordern(arbeit, (g64)w->wert_anz + 1);
    memset(gelesen, 0, (size_t)w->wert_anz + 1);
    for (g32 k = 0; k < w->dom.rpo_anzahl; ++k)
    {
        const SPF_ir_block_t* b = bis_sf_element(&w->r->blöcke, (n64)w->dom.rpo[k]);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            OPT_ort_t eins = we_ort(w, a->op1);
            OPT_ort_t zwei = we_ort(w, a->op2);
            switch (a->op)
            {
                case SPF_IR_OP_ADRESSE_VERSATZ:
                case SPF_IR_OP_ADRESSE_INDEX:
                case SPF_IR_OP_KOPIE:
                case SPF_IR_OP_SPEICHERN: // gibt es op2 weiter, zählt der Platz als entkommen
                case SPF_IR_OP_NULLEN:
                    break;
                case SPF_IR_OP_KOPIEREN:
                    if (zwei.basis >= 0) gelesen[zwei.basis] = 1;
                    break;
                default:
                    if (eins.basis >= 0) gelesen[eins.basis] = 1;
                    if (zwei.basis >= 0) gelesen[zwei.basis] = 1;
                    break;
            }
        }
    }
    g32 gespart = 0;
    for (g32 k = 0; k < w->dom.rpo_anzahl; ++k)
    {
        SPF_ir_block_t* b = bis_sf_element(&w->r->blöcke, (n64)w->dom.rpo[k]);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            OPT_ort_t ort = we_ort(w, a->op1);
            if ((a->op != SPF_IR_OP_SPEICHERN && a->op != SPF_IR_OP_KOPIEREN && a->op != SPF_IR_OP_NULLEN) ||
                !we_ist_eigen(w, ort.basis) || gelesen[ort.basis])
            {
                continue;
            }
            // Mit Prüfungen soll ein ungültiger Zeiger auch dann auffallen, wenn niemand braucht, was dort steht
            OPT_ort_t von = we_ort(w, a->op2);
            w32 von_sicher = von.basis >= 0 && von.basis < w->wert_anz &&
                (w->herkunft[von.basis].op == SPF_IR_OP_ALLOKA || w->herkunft[von.basis].op == SPF_IR_OP_GLOBAL_ADRESSE);
            if (geprüft && (!ort.fest || (a->op == SPF_IR_OP_KOPIEREN && !von_sicher)))
            {
                continue;
            }
            *a = (SPF_ir_anweisung_t){ .op = SPF_IR_OP_UNGÜLTIG, .ziel = SPF_IR_WERT_UNGÜLTIG };
            gespart += 1;
        }
    }
    if (gespart > 0)
    {
        sl_lücken_schließen(w->r);
    }
    return gespart;
}

// --- Nullen in leere Plätze ---
//
//     platz = alloka 32      speichern platz, 0 (4 Bytes)      kopieren ziel <- platz (32 Bytes)
//
// Der Platz ist schon leer. Das schmale Schreiben kostet mehr als einen Befehl: Liest gleich danach jemand breiter, wartet
// der Prozessor, bis es im Zwischenspeicher steht.

enum
{
    PL_MAX_LEER_BYTES = 64, // ein Bit je Byte
    PL_MAX_NULLEN = 8,
    PL_MAX_WEITE = 64,      // so viele Befehle hinter der ALLOKA
};

static n64
pl_bytes(g64 von, g64 anzahl)
{
    return (anzahl >= PL_MAX_LEER_BYTES ? ~0ULL : (1ULL << anzahl) - 1) << von;
}

static w32
pl_zeigt_auf(const OPT_werte_t* w, const SPF_ir_anweisung_t* a, g32 platz)
{
    w32 erg = we_ort(w, a->op1).basis == platz || we_ort(w, a->op2).basis == platz;
    for (g32 m = 0; !erg && m < a->arg_anzahl && a->arg_start >= 0; ++m)
    {
        erg = we_ort(w, bis_sf_wert(&w->r->aufruf_argumente, (n64)(a->arg_start + m))).basis == platz;
    }
    for (g32 m = 0; !erg && a->op == SPF_IR_OP_VERZWEIGUNG && m < a->sonst_arg_anzahl && a->sonst_arg_start >= 0; ++m)
    {
        erg = we_ort(w, bis_sf_wert(&w->r->aufruf_argumente, (n64)(a->sonst_arg_start + m))).basis == platz;
    }
    return erg;
}

static w32
pl_ist_null(const OPT_werte_t* w, const SPF_ir_anweisung_t* a)
{
    return spf_ir_typ_byte_größe(a->typ) <= 8 &&
        (we_herkunft(w, a->op2, SPF_IR_OP_KONST_NICHTS) != NULL ||
         (we_herkunft(w, a->op2, SPF_IR_OP_KONST_GANZ) != NULL && w->herkunft[a->op2].ganz_wert == 0));
}

// Die Anweisungen hinter der ALLOKA `ab`, bis jemand liest. Ist der Platz dann noch nicht ganz beschrieben, muss er
// ohnehin genullt werden, und kein Schreiben von 0 wird gebraucht. Sonst bleibt alles: Es erspart das Nullen
static g32
pl_nullen_streichen(const OPT_werte_t* w, SPF_ir_block_t* b, n64 ab)
{
    const SPF_ir_anweisung_t* alloka = bis_sf_element(&b->anweisungen, ab);
    g32 platz = alloka->ziel;
    g64 größe = alloka->ganz_wert;
    SPF_ir_anweisung_t* nullen[PL_MAX_NULLEN];
    g32 anzahl = 0;
    n64 beschrieben = 0;
    w32 gelesen = false;
    n64 ende = bis_sf_anzahl(&b->anweisungen);
    ende = ende - ab > PL_MAX_WEITE ? ab + PL_MAX_WEITE : ende;
    for (n64 ai = ab + 1; ai < ende && !gelesen; ++ai)
    {
        SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
        if (pl_ist_adressrechnung(a->op) || !pl_zeigt_auf(w, a, platz))
        {
            continue;
        }
        OPT_ort_t ort = we_ort(w, a->op1);
        g64 bytes = a->op == SPF_IR_OP_SPEICHERN ? spf_ir_typ_byte_größe(a->typ) : a->ganz_wert;
        w32 schreibt = (a->op == SPF_IR_OP_SPEICHERN || a->op == SPF_IR_OP_KOPIEREN || a->op == SPF_IR_OP_NULLEN) &&
            we_ort(w, a->op2).basis != platz;
        if (!schreibt)
        {
            gelesen = true;
            break;
        }
        if (!ort.fest || ort.abstand < 0 || bytes <= 0 || ort.abstand + bytes > größe)
        {
            return 0;
        }
        n64 hier = pl_bytes(ort.abstand, bytes);
        if (a->op == SPF_IR_OP_SPEICHERN && (beschrieben & hier) == 0 && anzahl < PL_MAX_NULLEN && pl_ist_null(w, a))
        {
            nullen[anzahl++] = a;
        }
        beschrieben |= hier;
    }
    if (!gelesen || beschrieben == pl_bytes(0, größe))
    {
        return 0;
    }
    for (g32 i = 0; i < anzahl; ++i)
    {
        *nullen[i] = (SPF_ir_anweisung_t){ .op = SPF_IR_OP_UNGÜLTIG, .ziel = SPF_IR_WERT_UNGÜLTIG };
    }
    return anzahl;
}

w32
spf_opt_routine_leere_plätze(BIS_speicher_t* arbeit, SPF_ir_routine_t* r, SPF_opt_statistik_t* stat)
{
    OPT_werte_t w = { 0 }; // entsteht erst, wenn ein Platz im Block noch beschrieben wird
    g32 gespart = 0;
    for (n64 bi = 0; r != NULL && bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        n64 letztes = 0; // SPEICHERN
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            letztes = bis_sf_element(&b->anweisungen, ai)->op == SPF_IR_OP_SPEICHERN ? ai : letztes;
        }
        for (n64 ai = 0; ai < letztes; ++ai)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            if (a->op == SPF_IR_OP_ALLOKA && a->ganz_wert > 0 && a->ganz_wert <= PL_MAX_LEER_BYTES)
            {
                if (w.r == NULL) w = we_orte_anlegen(arbeit, r, opt_dominatoren_berechnen(arbeit, r));
                gespart += pl_nullen_streichen(&w, b, ai);
            }
        }
    }
    if (gespart > 0)
    {
        sl_lücken_schließen(r);
    }
    if (stat != NULL)
    {
        stat->kopien_gespart += gespart;
    }
    return gespart > 0;
}

w32
spf_opt_routine_plätze(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* r, SPF_sicherheits_modus_e modus, SPF_opt_statistik_t* stat)
{
    if (speicher == NULL || r == NULL || bis_sf_anzahl(&r->blöcke) == 0 || !pl_hat_kopien(r))
    {
        return false;
    }
    w32 geprüft = modus == SPF_SICHERHEIT_DEBUG || modus == SPF_SICHERHEIT_RELEASE_SICHER;
    OPT_dominatoren_t dom = opt_dominatoren_berechnen(arbeit, r);
    g32 gespart = 0;
    for (g32 runde = 0; runde < PL_MAX_RUNDEN; ++runde)
    {
        // Was ein Schritt ändert, muss der nächste neu auswerten. Der Ablauf bleibt gleich
        OPT_werte_t w = we_orte_anlegen(arbeit, r, dom);
        g32 gelesen = pl_an_der_quelle_lesen(speicher, arbeit, &w);
        if (gelesen > 0) w = we_orte_anlegen(arbeit, r, dom);
        g32 zusammen = pl_zusammenlegen(arbeit, &w);
        if (zusammen > 0) w = we_orte_anlegen(arbeit, r, dom);
        g32 hier = gelesen + zusammen + pl_leere_kopien_nullen(arbeit, &w);
        hier += pl_schreiben_streichen(arbeit, &w, geprüft);
        gespart += hier;
        if (hier == 0)
        {
            break;
        }
    }
    if (stat != NULL)
    {
        stat->kopien_gespart += gespart;
    }
    return gespart > 0;
}
