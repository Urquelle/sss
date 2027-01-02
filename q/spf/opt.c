#include "rt/sss_128.h"
#include "spf/opt.h"

#include <float.h>
#include <limits.h>
#include <math.h>
#include <string.h>

SPF_opt_stufe_e
spf_opt_stufe_von_modus(SPF_sicherheits_modus_e modus)
{
    switch (modus)
    {
        case SPF_SICHERHEIT_DEBUG:          return SPF_OPT_STUFE_O0;
        case SPF_SICHERHEIT_RELEASE_SICHER: return SPF_OPT_STUFE_O2;
        case SPF_SICHERHEIT_RELEASE_SCHNELL:return SPF_OPT_STUFE_O2;
        case SPF_SICHERHEIT_RELEASE_KLEIN:  return SPF_OPT_STUFE_OS;
        default:                            return SPF_OPT_STUFE_O0;
    }
}

static g32
opt_ersatz_auflösen(const g32* ersatz, g32 wert_anz, g32 id)
{
    g32 schritte = 0;
    while (id >= 0 && id < wert_anz && ersatz[id] != SPF_IR_WERT_UNGÜLTIG && ersatz[id] != id && schritte < 1024)
    {
        id = ersatz[id];
        schritte += 1;
    }
    return id;
}

static void
opt_anweisung_operanden_ersetzen(SPF_ir_routine_t* r, SPF_ir_anweisung_t* a, const g32* ersatz, g32 wert_anz)
{
    if (a->op1 != SPF_IR_WERT_UNGÜLTIG)
    {
        a->op1 = opt_ersatz_auflösen(ersatz, wert_anz, a->op1);
    }
    if (a->op2 != SPF_IR_WERT_UNGÜLTIG)
    {
        a->op2 = opt_ersatz_auflösen(ersatz, wert_anz, a->op2);
    }

    if (a->arg_anzahl > 0 && a->arg_start >= 0)
    {
        for (g32 k = 0; k < a->arg_anzahl; ++k)
        {
            g32* slot = bis_sf_element(&r->aufruf_argumente, (n64)(a->arg_start + k));
            *slot = opt_ersatz_auflösen(ersatz, wert_anz, *slot);
        }
    }

    if (a->op == SPF_IR_OP_VERZWEIGUNG && a->sonst_arg_anzahl > 0 && a->sonst_arg_start >= 0)
    {
        for (g32 k = 0; k < a->sonst_arg_anzahl; ++k)
        {
            g32* slot = bis_sf_element(&r->aufruf_argumente, (n64)(a->sonst_arg_start + k));
            *slot = opt_ersatz_auflösen(ersatz, wert_anz, *slot);
        }
    }
}

static void
opt_routine_alle_operanden_ersetzen(SPF_ir_routine_t* r, const g32* ersatz, g32 wert_anz)
{
    n64 b_anz = bis_sf_anzahl(&r->blöcke);
    for (n64 bi = 0; bi < b_anz; ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        n64 a_anz = bis_sf_anzahl(&b->anweisungen);
        for (n64 ai = 0; ai < a_anz; ++ai)
        {
            SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            opt_anweisung_operanden_ersetzen(r, a, ersatz, wert_anz);
        }
    }
}

// Ein Wert von 16 oder 32 Byte: 128-Bit-Zahl oder Bündel
static w32
opt_ist_breit(SPF_ir_typ_e typ)
{
    return spf_ir_typ_ist_128(typ) || spf_ir_typ_ist_bündel(typ);
}

// Füllt `typ` einen Platz von `größe` Bytes? Ab 16 Byte sonst nicht: dann ist es ein Aggregat
static w32
opt_typ_passt(SPF_ir_typ_e typ, g64 größe)
{
    return größe >= 16 ? opt_ist_breit(typ) && spf_ir_typ_byte_größe(typ) == größe : spf_ir_typ_byte_größe(typ) <= größe;
}

static SPF_ir_anweisung_t
opt_null_konstante(SPF_ir_typ_e typ, g32 ziel)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_KONST_GANZ,
        .typ = typ,
        .ziel = ziel,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = 0,
        .dezimal_wert = 0.0,
    };

    if (typ == SPF_IR_TYP_BOOL)
    {
        a.op = SPF_IR_OP_KONST_BOOL;
    }
    else if (spf_ir_typ_ist_dezimal(typ))
    {
        a.op = SPF_IR_OP_KONST_DEZIMAL;
    }
    else if (typ == SPF_IR_TYP_EINHEIT)
    {
        a.op = SPF_IR_OP_KONST_NICHTS;
    }
    else if (spf_ir_typ_ist_bündel(typ))
    {
        a.op = SPF_IR_OP_KONST_BÜNDEL;
    }

    return a;
}

// --- Pass: CFG-Vereinfachung (unerreichbare Bloecke entfernen & lineare Ketten verschmelzen) ---

typedef BIS_SegmentFeld(SPF_ir_anweisung_t) OPT_anweisungen_t;

// Ersetzt die Anweisungen eines Blocks und nutzt dafür den Speicher der alten. `neu` darf aus dem Arbeitsspeicher kommen
static void
opt_anweisungen_übernehmen(BIS_speicher_t* speicher, SPF_ir_block_t* b, const OPT_anweisungen_t* neu)
{
    bis_sf_leeren(&b->anweisungen);
    for (n64 i = 0; i < bis_sf_anzahl(neu); ++i)
    {
        bis_sf_hinzufügen(speicher, &b->anweisungen, bis_sf_wert(neu, i));
    }
}

static void
opt_anweisungen_kürzen(SPF_ir_block_t* b, n64 anzahl)
{
    while (bis_sf_anzahl(&b->anweisungen) > anzahl)
    {
        bis_sf_entfernen_ende(&b->anweisungen);
    }
}

// Stellt `vorn` vor die Anweisungen des Einstiegs
static void
opt_einstieg_voranstellen(
    BIS_speicher_t* speicher,
    BIS_speicher_t* arbeit,
    SPF_ir_routine_t* r,
    OPT_anweisungen_t* vorn)
{
    SPF_ir_block_t* einstieg = bis_sf_element(&r->blöcke, 0);
    for (n64 i = 0; i < bis_sf_anzahl(&einstieg->anweisungen); ++i)
    {
        bis_sf_hinzufügen(arbeit, vorn, bis_sf_wert(&einstieg->anweisungen, i));
    }
    opt_anweisungen_übernehmen(speicher, einstieg, vorn);
}

// Rückt an Ort und Stelle zusammen: ein Block belegt fast 1 KiB, eine Kopie bliebe bis zum Ende in der Arena
static void
opt_blöcke_kompaktieren(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* r, const n8* behalten)
{
    n64 b_anz = bis_sf_anzahl(&r->blöcke);
    g32* alt_zu_neu = (g32*)arbeit->Anfordern(arbeit, (g64)(b_anz > 0 ? b_anz : 1) * (g64)sizeof(g32));

    g32 neu_id = 0;
    for (n64 i = 0; i < b_anz; ++i)
    {
        if (behalten[i])
        {
            alt_zu_neu[i] = neu_id;
            if ((n64)neu_id != i)
            {
                bis_sf_wert(&r->blöcke, neu_id) = bis_sf_wert(&r->blöcke, i);
            }
            bis_sf_element(&r->blöcke, neu_id)->id = neu_id;
            neu_id += 1;
        }
        else
        {
            alt_zu_neu[i] = SPF_IR_BLOCK_UNGÜLTIG;
        }
    }

    while (bis_sf_anzahl(&r->blöcke) > (n64)neu_id)
    {
        bis_sf_entfernen_ende(&r->blöcke);
    }

    n64 neu_anz = bis_sf_anzahl(&r->blöcke);
    for (n64 i = 0; i < neu_anz; ++i)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, i);
        n64 a_anz = bis_sf_anzahl(&b->anweisungen);
        if (a_anz == 0)
        {
            continue;
        }
        SPF_ir_anweisung_t* t = bis_sf_element(&b->anweisungen, a_anz - 1);
        if (t->op == SPF_IR_OP_SPRUNG && t->block_dann >= 0 && (n64)t->block_dann < b_anz)
        {
            t->block_dann = alt_zu_neu[t->block_dann];
        }
        else if (t->op == SPF_IR_OP_VERZWEIGUNG)
        {
            if (t->block_dann >= 0 && (n64)t->block_dann < b_anz)
            {
                t->block_dann = alt_zu_neu[t->block_dann];
            }
            if (t->block_sonst >= 0 && (n64)t->block_sonst < b_anz)
            {
                t->block_sonst = alt_zu_neu[t->block_sonst];
            }
        }
    }

    spf_ir_cfg_neu_aufbauen(speicher, r);
}

w32
spf_opt_routine_cfg_vereinfachen(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* r, SPF_opt_statistik_t* stat)
{
    if (speicher == NULL || r == NULL || bis_sf_anzahl(&r->blöcke) == 0)
    {
        return false;
    }

    w32 geändert = false;
    spf_ir_cfg_neu_aufbauen(speicher, r);

    // 1. Unerreichbare Bloecke per BFS ab Einstiegsblock bb_0 entfernen
    {
        n64 b_anz = bis_sf_anzahl(&r->blöcke);
        n8* erreichbar = (n8*)arbeit->Anfordern(arbeit, (g64)b_anz);
        g32* warteschlange = (g32*)arbeit->Anfordern(arbeit, (g64)b_anz * (g64)sizeof(g32));
        g32 kopf = 0, ende = 0;

        erreichbar[0] = 1;
        warteschlange[ende++] = 0;

        while (kopf < ende)
        {
            g32 cur = warteschlange[kopf++];
            SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)cur);
            n64 n_anz = bis_sf_anzahl(&b->nachfolger);
            for (n64 k = 0; k < n_anz; ++k)
            {
                g32 succ = bis_sf_wert(&b->nachfolger, k);
                if (succ >= 0 && (n64)succ < b_anz && !erreichbar[succ])
                {
                    erreichbar[succ] = 1;
                    warteschlange[ende++] = succ;
                }
            }
        }

        g64 entfernt = 0;
        for (n64 i = 0; i < b_anz; ++i)
        {
            if (!erreichbar[i])
            {
                entfernt += 1;
            }
        }

        if (entfernt > 0)
        {
            opt_blöcke_kompaktieren(speicher, arbeit, r, erreichbar);
            geändert = true;
            if (stat != NULL)
            {
                stat->blöcke_entfernt += entfernt;
            }
        }
    }

    // 2. Triviale lineare Blockketten verschmelzen: A -> sprung B(args), B hat nur Vorgaenger A.
    // Alle in einem Durchgang: A übernimmt mit B dessen Nachfolger, deren Zahl der Vorgänger bleibt also gleich.
    // Die Nummern in `vorgänger` veralten dabei; springt A nach B, ist dessen einziger Vorgänger aber immer A
    {
        n64 b_anz = bis_sf_anzahl(&r->blöcke);
        w32 runde_geändert = false;
        n8* behalten = (n8*)arbeit->Anfordern(arbeit, (g64)(b_anz > 0 ? b_anz : 1));
        for (n64 i = 0; i < b_anz; ++i)
        {
            behalten[i] = 1;
        }

        for (n64 i = 0; i < b_anz;)
        {
            SPF_ir_block_t* a = bis_sf_element(&r->blöcke, i);
            n64 a_anz = bis_sf_anzahl(&a->anweisungen);
            if (!behalten[i] || a_anz == 0)
            {
                ++i;
                continue;
            }
            SPF_ir_anweisung_t term = bis_sf_wert(&a->anweisungen, a_anz - 1);
            if (term.op != SPF_IR_OP_SPRUNG)
            {
                ++i;
                continue;
            }

            g32 b_id = term.block_dann;
            if (b_id <= 0 || (n64)b_id == i || (n64)b_id >= b_anz || !behalten[b_id])
            {
                ++i;
                continue;
            }

            SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)b_id);
            if (bis_sf_anzahl(&b->vorgänger) != 1)
            {
                ++i;
                continue;
            }

            // A's SPRUNG entfernen, Block-Parameter von B per KOPIE binden und B's Anweisungen anhaengen
            bis_sf_entfernen_ende(&a->anweisungen);
            a->abgeschlossen = false;

            n64 bp_anz = bis_sf_anzahl(&b->parameter);
            for (n64 p = 0; p < bp_anz; ++p)
            {
                g32 param_id = bis_sf_wert(&b->parameter, p);
                g32 arg_id = bis_sf_wert(&r->aufruf_argumente, (n64)(term.arg_start + (g32)p));
                SPF_ir_anweisung_t kop = {
                    .op = SPF_IR_OP_KOPIE,
                    .typ = bis_sf_wert(&r->wert_typen, (n64)param_id),
                    .ziel = param_id,
                    .op1 = arg_id,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                    .ort = term.ort,
                };
                bis_sf_hinzufügen(speicher, &a->anweisungen, kop);
            }

            n64 b_anw_anz = bis_sf_anzahl(&b->anweisungen);
            for (n64 k = 0; k < b_anw_anz; ++k)
            {
                SPF_ir_anweisung_t anw = bis_sf_wert(&b->anweisungen, k);
                bis_sf_hinzufügen(speicher, &a->anweisungen, anw);
            }
            a->abgeschlossen = b->abgeschlossen;

            behalten[b_id] = 0;
            runde_geändert = true;
            geändert = true;
            if (stat != NULL)
            {
                stat->blöcke_verschmolzen += 1;
            }
            // Bei A bleiben: sein neues Ende kann wieder ein solcher Sprung sein
        }

        if (runde_geändert)
        {
            opt_blöcke_kompaktieren(speicher, arbeit, r, behalten);
        }
    }

    return geändert;
}

// --- Analyse: Dominator-Baum (Cooper-Harvey-Kennedy auf umgekehrter Postorder) ---

// Setzt aktuelle Vorgänger und Nachfolger voraus
typedef struct OPT_dominatoren_t
{
    g32* rpo;       // [rpo_anzahl] erreichbare Blöcke, jeder nach seinen Dominatoren
    g32 rpo_anzahl;
    g32* idom;      // [Blöcke] nächster Dominator; der Einstieg hat sich selbst, Unerreichbare UNGÜLTIG
    g32* kopf;      // [Blöcke] erstes Kind im Baum oder UNGÜLTIG
    g32* nächstes;  // [Blöcke] nächstes Geschwister oder UNGÜLTIG
} OPT_dominatoren_t;

static void
opt_dom_dfs(
    SPF_ir_routine_t* r,
    g32 b,
    n8* besucht,
    g32* postorder,
    g32* po_anz)
{
    besucht[b] = 1;
    SPF_ir_block_t* blk = bis_sf_element(&r->blöcke, (n64)b);
    n64 n_anz = bis_sf_anzahl(&blk->nachfolger);
    for (n64 i = 0; i < n_anz; ++i)
    {
        g32 succ = bis_sf_wert(&blk->nachfolger, i);
        if (succ >= 0 && !besucht[succ])
        {
            opt_dom_dfs(r, succ, besucht, postorder, po_anz);
        }
    }
    postorder[(*po_anz)++] = b;
}

static g32
opt_dom_schnitt(const g32* idom, const g32* rpo_pos, g32 b1, g32 b2)
{
    g32 f1 = b1;
    g32 f2 = b2;
    while (f1 != f2)
    {
        while (rpo_pos[f1] > rpo_pos[f2])
        {
            f1 = idom[f1];
        }
        while (rpo_pos[f2] > rpo_pos[f1])
        {
            f2 = idom[f2];
        }
    }
    return f1;
}

static OPT_dominatoren_t
opt_dominatoren_berechnen(BIS_speicher_t* arbeit, SPF_ir_routine_t* r)
{
    g32 block_anz = (g32)bis_sf_anzahl(&r->blöcke);
    n8* besucht = (n8*)arbeit->Anfordern(arbeit, (g64)block_anz);
    g32* postorder = (g32*)arbeit->Anfordern(arbeit, (g64)block_anz * (g64)sizeof(g32));
    g32 po_anz = 0;
    opt_dom_dfs(r, 0, besucht, postorder, &po_anz);

    g32* rpo = (g32*)arbeit->Anfordern(arbeit, (g64)po_anz * (g64)sizeof(g32));
    g32* rpo_pos = (g32*)arbeit->Anfordern(arbeit, (g64)block_anz * (g64)sizeof(g32));
    for (g32 i = 0; i < block_anz; ++i) rpo_pos[i] = block_anz;
    for (g32 i = 0; i < po_anz; ++i)
    {
        rpo[i] = postorder[po_anz - 1 - i];
        rpo_pos[rpo[i]] = i;
    }

    g32* idom = (g32*)arbeit->Anfordern(arbeit, (g64)block_anz * (g64)sizeof(g32));
    for (g32 i = 0; i < block_anz; ++i) idom[i] = SPF_IR_BLOCK_UNGÜLTIG;
    idom[0] = 0;

    w32 dom_geändert = true;
    while (dom_geändert)
    {
        dom_geändert = false;
        for (g32 idx = 1; idx < po_anz; ++idx)
        {
            g32 b_id = rpo[idx];
            SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)b_id);
            g32 neu_idom = SPF_IR_BLOCK_UNGÜLTIG;
            n64 p_anz = bis_sf_anzahl(&b->vorgänger);
            for (n64 pi = 0; pi < p_anz; ++pi)
            {
                g32 p = bis_sf_wert(&b->vorgänger, pi);
                if (p >= 0 && p < block_anz && idom[p] != SPF_IR_BLOCK_UNGÜLTIG)
                {
                    if (neu_idom == SPF_IR_BLOCK_UNGÜLTIG)
                    {
                        neu_idom = p;
                    }
                    else
                    {
                        neu_idom = opt_dom_schnitt(idom, rpo_pos, p, neu_idom);
                    }
                }
            }
            if (neu_idom != SPF_IR_BLOCK_UNGÜLTIG && idom[b_id] != neu_idom)
            {
                idom[b_id] = neu_idom;
                dom_geändert = true;
            }
        }
    }

    // Dominator-Tree Kinder-Listen aufbauen
    g32* dom_kopf = (g32*)arbeit->Anfordern(arbeit, (g64)block_anz * (g64)sizeof(g32));
    g32* dom_nächstes = (g32*)arbeit->Anfordern(arbeit, (g64)block_anz * (g64)sizeof(g32));
    for (g32 i = 0; i < block_anz; ++i)
    {
        dom_kopf[i] = SPF_IR_BLOCK_UNGÜLTIG;
        dom_nächstes[i] = SPF_IR_BLOCK_UNGÜLTIG;
    }
    for (g32 b_id = 1; b_id < block_anz; ++b_id)
    {
        if (idom[b_id] >= 0 && idom[b_id] < block_anz)
        {
            dom_nächstes[b_id] = dom_kopf[idom[b_id]];
            dom_kopf[idom[b_id]] = b_id;
        }
    }

    return (OPT_dominatoren_t){
        .rpo = rpo,
        .rpo_anzahl = po_anz,
        .idom = idom,
        .kopf = dom_kopf,
        .nächstes = dom_nächstes,
    };
}

// --- Analyse: Kreise in Graphen (Tarjan) ---

// Knoten, die sich gegenseitig erreichen, bekommen dieselbe Gruppe; wer nur erreicht wird, hat die kleinere Nummer.
// Die Kanten von Knoten i stehen in kanten[kanten_ab[i] .. kanten_ab[i + 1]). Ohne Rekursion, denn Wege können lang sein
static void
opt_gruppen_suchen(BIS_speicher_t* arbeit, const g32* kanten_ab, const g32* kanten, g32 knoten_anz, g32* gruppe)
{
    g64 bytes = (g64)(knoten_anz + 1) * (g64)sizeof(g32);
    g32* besuch = arbeit->Anfordern(arbeit, bytes);     // Reihenfolge des Besuchs ab 1, 0: noch nicht
    g32* frühester = arbeit->Anfordern(arbeit, bytes);  // frühester Besuch, der von hier erreichbar ist
    g32* weiter = arbeit->Anfordern(arbeit, bytes);     // nächste Kante
    g32* weg = arbeit->Anfordern(arbeit, bytes);
    g32* offen = arbeit->Anfordern(arbeit, bytes);      // besucht, aber noch ohne Gruppe
    memset(besuch, 0, (size_t)bytes);
    g32 besuche = 0;
    g32 gruppen = 0;
    g32 offen_anz = 0;
    for (g32 i = 0; i < knoten_anz; ++i)
    {
        gruppe[i] = -1;
    }
    for (g32 start = 0; start < knoten_anz; ++start)
    {
        g32 tiefe = 0;
        if (besuch[start] == 0)
        {
            weg[tiefe++] = start;
        }
        while (tiefe > 0)
        {
            g32 hier = weg[tiefe - 1];
            if (besuch[hier] == 0)
            {
                besuch[hier] = frühester[hier] = ++besuche;
                weiter[hier] = kanten_ab[hier];
                offen[offen_anz++] = hier;
            }
            if (weiter[hier] < kanten_ab[hier + 1])
            {
                g32 ziel = kanten[weiter[hier]++];
                if (besuch[ziel] == 0)
                {
                    weg[tiefe++] = ziel;
                }
                else if (gruppe[ziel] < 0 && besuch[ziel] < frühester[hier])
                {
                    frühester[hier] = besuch[ziel];
                }
                continue;
            }
            tiefe -= 1;
            if (tiefe > 0 && frühester[hier] < frühester[weg[tiefe - 1]])
            {
                frühester[weg[tiefe - 1]] = frühester[hier];
            }
            if (frühester[hier] == besuch[hier])
            {
                g32 letzter = -1;
                while (letzter != hier)
                {
                    letzter = offen[--offen_anz];
                    gruppe[letzter] = gruppen;
                }
                gruppen += 1;
            }
        }
    }
}

// Welche Blöcke können mehr als einmal laufen? Setzt aktuelle Nachfolger voraus
static n8*
opt_blöcke_in_schleifen(BIS_speicher_t* arbeit, const SPF_ir_routine_t* r)
{
    g32 block_anz = (g32)bis_sf_anzahl(&r->blöcke);
    g32 kanten_anz = 0;
    for (g32 i = 0; i < block_anz; ++i)
    {
        kanten_anz += (g32)bis_sf_anzahl(&bis_sf_element(&r->blöcke, (n64)i)->nachfolger);
    }
    g32* kanten_ab = arbeit->Anfordern(arbeit, (g64)(block_anz + 1) * (g64)sizeof(g32));
    g32* kanten = arbeit->Anfordern(arbeit, (g64)(kanten_anz + 1) * (g64)sizeof(g32));
    g32* gruppe = arbeit->Anfordern(arbeit, (g64)(block_anz + 1) * (g64)sizeof(g32));
    g32* mitglieder = arbeit->Anfordern(arbeit, (g64)(block_anz + 1) * (g64)sizeof(g32));
    n8* erg = arbeit->Anfordern(arbeit, (g64)block_anz + 1);
    memset(mitglieder, 0, (size_t)(block_anz + 1) * sizeof(g32));
    memset(erg, 0, (size_t)block_anz + 1);
    g32 stelle = 0;
    for (g32 i = 0; i < block_anz; ++i)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)i);
        kanten_ab[i] = stelle;
        for (n64 k = 0; k < bis_sf_anzahl(&b->nachfolger); ++k)
        {
            g32 nach = bis_sf_wert(&b->nachfolger, k);
            kanten[stelle++] = nach;
            erg[i] |= nach == i;
        }
    }
    kanten_ab[block_anz] = stelle;
    opt_gruppen_suchen(arbeit, kanten_ab, kanten, block_anz, gruppe);
    for (g32 i = 0; i < block_anz; ++i)
    {
        mitglieder[gruppe[i]] += 1;
    }
    for (g32 i = 0; i < block_anz; ++i)
    {
        erg[i] |= mitglieder[gruppe[i]] > 1;
    }
    return erg;
}

// --- Pass: Mem2Reg (Dominanzgrenze, Block-Parameter & SSA-Umbenennung) ---

typedef BIS_SegmentFeld(g32) OPT_g32_feld_t;

typedef struct OPT_mem2reg_kontext_t OPT_mem2reg_kontext_t;
struct OPT_mem2reg_kontext_t
{
    BIS_speicher_t* speicher;
    BIS_speicher_t* arbeit;
    SPF_ir_routine_t* r;
    g32 block_anz;
    g32 wert_anz;
    g32 prom_anz;
    g32* alloka_zu_var;         // [wert_anz] -> var_idx oder -1
    SPF_ir_typ_e* var_typen;    // [prom_anz]
    g32* block_param_matrix;    // [block_anz * prom_anz] -> param wert_id oder UNGÜLTIG
    g32* ersatz;                // [wert_anz]
    g32* dom_kopf;              // [block_anz] Linked-List Kopf der Dom-Tree-Kinder
    g32* dom_nächstes;          // [block_anz] Linked-List Naechster Geschwisterblock
    OPT_g32_feld_t* stapel;     // [prom_anz] SSA-Umbenennungsstapel; ganz unten liegt die 0 aus dem Einstieg
};

static void
opt_mem2reg_umbenennen(OPT_mem2reg_kontext_t* ktx, g32 b_id)
{
    SPF_ir_routine_t* r = ktx->r;
    SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)b_id);

    g32* gepusht = (g32*)ktx->arbeit->Anfordern(ktx->arbeit, (g64)ktx->prom_anz * (g64)sizeof(g32));

    // 1. Block-Parameter dieses Blocks auf die jeweiligen Variablen-Stapel legen
    for (g32 v = 0; v < ktx->prom_anz; ++v)
    {
        g32 pid = ktx->block_param_matrix[b_id * ktx->prom_anz + v];
        if (pid != SPF_IR_WERT_UNGÜLTIG)
        {
            bis_sf_hinzufügen(ktx->arbeit, &ktx->stapel[v], pid);
            gepusht[v] += 1;
        }
    }

    // 2. Anweisungen umbenennen und befoerderte ALLOKA / LADEN / SPEICHERN / NULLEN entfernen
    OPT_anweisungen_t neu_anw = {0};

    n64 a_anz = bis_sf_anzahl(&b->anweisungen);
    for (n64 ai = 0; ai < a_anz; ++ai)
    {
        SPF_ir_anweisung_t a = bis_sf_wert(&b->anweisungen, ai);

        // Operanden aktualisieren (fuer Terminator-Block-Args separat unten)
        if (a.op1 != SPF_IR_WERT_UNGÜLTIG)
        {
            a.op1 = opt_ersatz_auflösen(ktx->ersatz, ktx->wert_anz, a.op1);
        }
        if (a.op2 != SPF_IR_WERT_UNGÜLTIG)
        {
            a.op2 = opt_ersatz_auflösen(ktx->ersatz, ktx->wert_anz, a.op2);
        }
        // Sprünge und Verzweigungen folgen unten, weil sie dabei weitere Argumente bekommen
        if (a.op != SPF_IR_OP_SPRUNG && a.op != SPF_IR_OP_VERZWEIGUNG &&
            a.arg_anzahl > 0 && a.arg_start >= 0)
        {
            for (g32 k = 0; k < a.arg_anzahl; ++k)
            {
                g32* slot = bis_sf_element(&r->aufruf_argumente, (n64)(a.arg_start + k));
                *slot = opt_ersatz_auflösen(ktx->ersatz, ktx->wert_anz, *slot);
            }
        }

        if (a.op == SPF_IR_OP_ALLOKA && a.ziel >= 0 && a.ziel < ktx->wert_anz &&
            ktx->alloka_zu_var[a.ziel] >= 0)
        {
            continue; // Befoerderte Alloka entfernen
        }

        if (a.op == SPF_IR_OP_SPEICHERN && a.op1 >= 0 && a.op1 < ktx->wert_anz &&
            ktx->alloka_zu_var[a.op1] >= 0)
        {
            g32 v = ktx->alloka_zu_var[a.op1];
            bis_sf_hinzufügen(ktx->arbeit, &ktx->stapel[v], a.op2);
            gepusht[v] += 1;
            continue;
        }

        if (a.op == SPF_IR_OP_NULLEN && a.op1 >= 0 && a.op1 < ktx->wert_anz &&
            ktx->alloka_zu_var[a.op1] >= 0)
        {
            g32 v = ktx->alloka_zu_var[a.op1];
            g32 null_id = bis_sf_wert(&ktx->stapel[v], 0);
            bis_sf_hinzufügen(ktx->arbeit, &ktx->stapel[v], null_id);
            gepusht[v] += 1;
            continue;
        }

        if (a.op == SPF_IR_OP_LADEN && a.op1 >= 0 && a.op1 < ktx->wert_anz &&
            ktx->alloka_zu_var[a.op1] >= 0)
        {
            g32 v = ktx->alloka_zu_var[a.op1];
            n64 s_anz = bis_sf_anzahl(&ktx->stapel[v]);
            g32 akt = bis_sf_wert(&ktx->stapel[v], s_anz - 1);
            if (a.ziel >= 0 && a.ziel < ktx->wert_anz)
            {
                ktx->ersatz[a.ziel] = akt;
            }
            continue;
        }

        // 3. Terminator-Kanten mit aktuellen Variablenwerten fuer Nachfolger-Block-Parameter fuellen
        if (a.op == SPF_IR_OP_SPRUNG)
        {
            g32 ziel_b = a.block_dann;
            g32 neue_args = 0;
            for (g32 v = 0; v < ktx->prom_anz; ++v)
            {
                if (ktx->block_param_matrix[ziel_b * ktx->prom_anz + v] != SPF_IR_WERT_UNGÜLTIG)
                {
                    neue_args += 1;
                }
            }
            if (neue_args > 0)
            {
                g32 alt_start = a.arg_start;
                g32 alt_anz = a.arg_anzahl;
                g32 neu_start = (g32)bis_sf_anzahl(&r->aufruf_argumente);
                for (g32 k = 0; k < alt_anz; ++k)
                {
                    g32 av = bis_sf_wert(&r->aufruf_argumente, (n64)(alt_start + k));
                    av = opt_ersatz_auflösen(ktx->ersatz, ktx->wert_anz, av);
                    bis_sf_hinzufügen(ktx->speicher, &r->aufruf_argumente, av);
                }
                for (g32 v = 0; v < ktx->prom_anz; ++v)
                {
                    if (ktx->block_param_matrix[ziel_b * ktx->prom_anz + v] != SPF_IR_WERT_UNGÜLTIG)
                    {
                        n64 s_anz = bis_sf_anzahl(&ktx->stapel[v]);
                        g32 akt = bis_sf_wert(&ktx->stapel[v], s_anz - 1);
                        bis_sf_hinzufügen(ktx->speicher, &r->aufruf_argumente, akt);
                    }
                }
                a.arg_start = neu_start;
                a.arg_anzahl = alt_anz + neue_args;
            }
            else if (a.arg_anzahl > 0)
            {
                for (g32 k = 0; k < a.arg_anzahl; ++k)
                {
                    g32* slot = bis_sf_element(&r->aufruf_argumente, (n64)(a.arg_start + k));
                    *slot = opt_ersatz_auflösen(ktx->ersatz, ktx->wert_anz, *slot);
                }
            }
        }
        else if (a.op == SPF_IR_OP_VERZWEIGUNG)
        {
            g32 dann_b = a.block_dann;
            g32 neue_dann = 0;
            for (g32 v = 0; v < ktx->prom_anz; ++v)
            {
                if (ktx->block_param_matrix[dann_b * ktx->prom_anz + v] != SPF_IR_WERT_UNGÜLTIG)
                {
                    neue_dann += 1;
                }
            }
            if (neue_dann > 0)
            {
                g32 alt_start = a.arg_start;
                g32 alt_anz = a.arg_anzahl;
                g32 neu_start = (g32)bis_sf_anzahl(&r->aufruf_argumente);
                for (g32 k = 0; k < alt_anz; ++k)
                {
                    g32 av = bis_sf_wert(&r->aufruf_argumente, (n64)(alt_start + k));
                    av = opt_ersatz_auflösen(ktx->ersatz, ktx->wert_anz, av);
                    bis_sf_hinzufügen(ktx->speicher, &r->aufruf_argumente, av);
                }
                for (g32 v = 0; v < ktx->prom_anz; ++v)
                {
                    if (ktx->block_param_matrix[dann_b * ktx->prom_anz + v] != SPF_IR_WERT_UNGÜLTIG)
                    {
                        n64 s_anz = bis_sf_anzahl(&ktx->stapel[v]);
                        g32 akt = bis_sf_wert(&ktx->stapel[v], s_anz - 1);
                        bis_sf_hinzufügen(ktx->speicher, &r->aufruf_argumente, akt);
                    }
                }
                a.arg_start = neu_start;
                a.arg_anzahl = alt_anz + neue_dann;
            }
            else if (a.arg_anzahl > 0)
            {
                for (g32 k = 0; k < a.arg_anzahl; ++k)
                {
                    g32* slot = bis_sf_element(&r->aufruf_argumente, (n64)(a.arg_start + k));
                    *slot = opt_ersatz_auflösen(ktx->ersatz, ktx->wert_anz, *slot);
                }
            }

            g32 sonst_b = a.block_sonst;
            g32 neue_sonst = 0;
            for (g32 v = 0; v < ktx->prom_anz; ++v)
            {
                if (ktx->block_param_matrix[sonst_b * ktx->prom_anz + v] != SPF_IR_WERT_UNGÜLTIG)
                {
                    neue_sonst += 1;
                }
            }
            if (neue_sonst > 0)
            {
                g32 alt_start = a.sonst_arg_start;
                g32 alt_anz = a.sonst_arg_anzahl;
                g32 neu_start = (g32)bis_sf_anzahl(&r->aufruf_argumente);
                for (g32 k = 0; k < alt_anz; ++k)
                {
                    g32 av = bis_sf_wert(&r->aufruf_argumente, (n64)(alt_start + k));
                    av = opt_ersatz_auflösen(ktx->ersatz, ktx->wert_anz, av);
                    bis_sf_hinzufügen(ktx->speicher, &r->aufruf_argumente, av);
                }
                for (g32 v = 0; v < ktx->prom_anz; ++v)
                {
                    if (ktx->block_param_matrix[sonst_b * ktx->prom_anz + v] != SPF_IR_WERT_UNGÜLTIG)
                    {
                        n64 s_anz = bis_sf_anzahl(&ktx->stapel[v]);
                        g32 akt = bis_sf_wert(&ktx->stapel[v], s_anz - 1);
                        bis_sf_hinzufügen(ktx->speicher, &r->aufruf_argumente, akt);
                    }
                }
                a.sonst_arg_start = neu_start;
                a.sonst_arg_anzahl = alt_anz + neue_sonst;
            }
            else if (a.sonst_arg_anzahl > 0)
            {
                for (g32 k = 0; k < a.sonst_arg_anzahl; ++k)
                {
                    g32* slot = bis_sf_element(&r->aufruf_argumente, (n64)(a.sonst_arg_start + k));
                    *slot = opt_ersatz_auflösen(ktx->ersatz, ktx->wert_anz, *slot);
                }
            }
        }

        bis_sf_hinzufügen(ktx->arbeit, &neu_anw, a);
    }

    opt_anweisungen_übernehmen(ktx->speicher, b, &neu_anw);

    // 4. Rekursion ueber Dominator-Baum-Kinder
    for (g32 kind = ktx->dom_kopf[b_id]; kind != SPF_IR_BLOCK_UNGÜLTIG; kind = ktx->dom_nächstes[kind])
    {
        opt_mem2reg_umbenennen(ktx, kind);
    }

    // 5. Stapel wieder auf Stand vor diesem Block zuruecksetzen
    for (g32 v = 0; v < ktx->prom_anz; ++v)
    {
        for (g32 p = 0; p < gepusht[v]; ++p)
        {
            bis_sf_entfernen_ende(&ktx->stapel[v]);
        }
    }
}

// Fragt eine Routine mit `#prozessor` beim Eintritt nach dem Prozessor, beginnt ihr Rumpf erst im zweiten Block. Seine
// Variablen sollen trotzdem in Register: Ihre Plätze ziehen in den ersten um, beide Blöcke laufen genau einmal
static void
opt_plätze_vor_die_frage(BIS_speicher_t* speicher, SPF_ir_routine_t* r)
{
    SPF_ir_block_t* erster = bis_sf_element(&r->blöcke, 0);
    const SPF_ir_anweisung_t* schluss = bis_sf_anzahl(&erster->anweisungen) > 0 ? bis_sf_letztes(&erster->anweisungen) : NULL;
    if (r->prozessor == SPF_PROZESSOR_GRUND || schluss == NULL || schluss->op != SPF_IR_OP_VERZWEIGUNG)
    {
        return;
    }
    SPF_ir_block_t* rumpf = bis_sf_element(&r->blöcke, (n64)schluss->block_dann);
    BIS_SegmentFeld(SPF_ir_anweisung_t) vorn = {0};
    BIS_SegmentFeld(SPF_ir_anweisung_t) hinten = {0};
    BIS_SegmentFeld(SPF_ir_anweisung_t) rest = {0};
    w32 gefragt = false;
    for (n64 i = 0; i < bis_sf_anzahl(&erster->anweisungen); ++i)
    {
        SPF_ir_anweisung_t a = bis_sf_wert(&erster->anweisungen, i);
        gefragt = gefragt || (a.op == SPF_IR_OP_PROZESSOR_KANN && a.ganz_hoch == 1 && a.ziel == schluss->op1);
        if (gefragt) bis_sf_hinzufügen(speicher, &hinten, a);
        else         bis_sf_hinzufügen(speicher, &vorn, a);
    }
    if (!gefragt || rumpf == erster || bis_sf_anzahl(&rumpf->vorgänger) != 1)
    {
        return;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&rumpf->anweisungen); ++i)
    {
        SPF_ir_anweisung_t a = bis_sf_wert(&rumpf->anweisungen, i);
        if (a.op == SPF_IR_OP_ALLOKA) bis_sf_hinzufügen(speicher, &vorn, a);
        else                          bis_sf_hinzufügen(speicher, &rest, a);
    }
    for (n64 i = 0; i < bis_sf_anzahl(&hinten); ++i)
    {
        bis_sf_hinzufügen(speicher, &vorn, bis_sf_wert(&hinten, i));
    }
    erster->anweisungen.basis = vorn.basis;
    rumpf->anweisungen.basis = rest.basis;
}

w32
spf_opt_routine_mem2reg(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* r, SPF_opt_statistik_t* stat)
{
    if (speicher == NULL || r == NULL || bis_sf_anzahl(&r->blöcke) == 0 || r->nächste_wert_id <= 0)
    {
        return false;
    }

    // Sicherstellen, dass alle Bloecke erreichbar sind und CFG aktuell ist
    spf_opt_routine_cfg_vereinfachen(speicher, arbeit, r, stat);
    opt_plätze_vor_die_frage(speicher, r);

    g32 block_anz = (g32)bis_sf_anzahl(&r->blöcke);
    g32 wert_anz = r->nächste_wert_id;

    // 1. Befoerderbare skalare ALLOKAs im Einstiegsblock finden (nicht adressgenommen!)
    n8* ist_kandidat = (n8*)arbeit->Anfordern(arbeit, (g64)wert_anz);
    g64* alloka_größe = (g64*)arbeit->Anfordern(arbeit, (g64)wert_anz * (g64)sizeof(g64));
    SPF_ir_typ_e* kand_typ = (SPF_ir_typ_e*)arbeit->Anfordern(arbeit, (g64)wert_anz * (g64)sizeof(SPF_ir_typ_e));
    n8* hat_typ = (n8*)arbeit->Anfordern(arbeit, (g64)wert_anz);

    SPF_ir_block_t* einstieg = bis_sf_element(&r->blöcke, 0);
    n64 e_anz = bis_sf_anzahl(&einstieg->anweisungen);
    for (n64 i = 0; i < e_anz; ++i)
    {
        SPF_ir_anweisung_t* a = bis_sf_element(&einstieg->anweisungen, i);
        if (a->op == SPF_IR_OP_ALLOKA && a->ziel >= 0 && a->ziel < wert_anz &&
            a->ganz_wert > 0 && (a->ganz_wert <= 8 || a->ganz_wert == 16 || a->ganz_wert == 32))
        {
            ist_kandidat[a->ziel] = 1;
            alloka_größe[a->ziel] = a->ganz_wert;
        }
    }

    // Alle Verwendungen pruefen: jede andere Nutzung als op1 von LADEN/SPEICHERN/NULLEN disqualifiziert!
    for (g32 bi = 0; bi < block_anz; ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)bi);
        n64 a_anz = bis_sf_anzahl(&b->anweisungen);
        for (n64 ai = 0; ai < a_anz; ++ai)
        {
            SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);

            if (a->op == SPF_IR_OP_LADEN)
            {
                if (a->op1 >= 0 && a->op1 < wert_anz && ist_kandidat[a->op1])
                {
                    if (a->typ == SPF_IR_TYP_EINHEIT || !opt_typ_passt(a->typ, alloka_größe[a->op1]))
                    {
                        ist_kandidat[a->op1] = 0;
                    }
                    else if (!hat_typ[a->op1])
                    {
                        hat_typ[a->op1] = 1;
                        kand_typ[a->op1] = a->typ;
                    }
                    else if (kand_typ[a->op1] != a->typ)
                    {
                        ist_kandidat[a->op1] = 0;
                    }
                }
                if (a->op2 >= 0 && a->op2 < wert_anz)
                {
                    ist_kandidat[a->op2] = 0;
                }
            }
            else if (a->op == SPF_IR_OP_SPEICHERN)
            {
                if (a->op1 >= 0 && a->op1 < wert_anz && ist_kandidat[a->op1])
                {
                    SPF_ir_typ_e styp = (a->op2 >= 0 && a->op2 < wert_anz)
                        ? bis_sf_wert(&r->wert_typen, (n64)a->op2)
                        : a->typ;
                    if (styp == SPF_IR_TYP_EINHEIT || a->typ != styp || !opt_typ_passt(styp, alloka_größe[a->op1]))
                    {
                        ist_kandidat[a->op1] = 0;
                    }
                    else if (!hat_typ[a->op1])
                    {
                        hat_typ[a->op1] = 1;
                        kand_typ[a->op1] = styp;
                    }
                    else if (kand_typ[a->op1] != styp)
                    {
                        ist_kandidat[a->op1] = 0;
                    }
                }
                // Adresse als gespeicherter Wert entkommt!
                if (a->op2 >= 0 && a->op2 < wert_anz)
                {
                    ist_kandidat[a->op2] = 0;
                }
            }
            else if (a->op == SPF_IR_OP_NULLEN)
            {
                // Den ganzen Platz zu nullen setzt die Variable auf 0, welchen Typ sie auch hat. So beginnt jede
                // Runde einer Schleife mit ihren lokalen Variablen (senker.c)
                if (a->op1 >= 0 && a->op1 < wert_anz && a->ganz_wert < alloka_größe[a->op1])
                {
                    ist_kandidat[a->op1] = 0;
                }
            }
            else
            {
                if (a->op1 >= 0 && a->op1 < wert_anz) ist_kandidat[a->op1] = 0;
                if (a->op2 >= 0 && a->op2 < wert_anz) ist_kandidat[a->op2] = 0;
                if (a->arg_anzahl > 0 && a->arg_start >= 0)
                {
                    for (g32 k = 0; k < a->arg_anzahl; ++k)
                    {
                        g32 av = bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + k));
                        if (av >= 0 && av < wert_anz) ist_kandidat[av] = 0;
                    }
                }
                if (a->op == SPF_IR_OP_VERZWEIGUNG && a->sonst_arg_anzahl > 0 && a->sonst_arg_start >= 0)
                {
                    for (g32 k = 0; k < a->sonst_arg_anzahl; ++k)
                    {
                        g32 av = bis_sf_wert(&r->aufruf_argumente, (n64)(a->sonst_arg_start + k));
                        if (av >= 0 && av < wert_anz) ist_kandidat[av] = 0;
                    }
                }
            }
        }
    }

    g32* alloka_zu_var = (g32*)arbeit->Anfordern(arbeit, (g64)wert_anz * (g64)sizeof(g32));
    g32 prom_anz = 0;
    for (g32 w = 0; w < wert_anz; ++w)
    {
        if (ist_kandidat[w] && hat_typ[w])
        {
            alloka_zu_var[w] = prom_anz++;
        }
        else
        {
            alloka_zu_var[w] = -1;
        }
    }

    if (prom_anz == 0)
    {
        return false;
    }

    SPF_ir_typ_e* var_typen = (SPF_ir_typ_e*)arbeit->Anfordern(arbeit, (g64)prom_anz * (g64)sizeof(SPF_ir_typ_e));
    for (g32 w = 0; w < wert_anz; ++w)
    {
        if (alloka_zu_var[w] >= 0)
        {
            var_typen[alloka_zu_var[w]] = kand_typ[w];
        }
    }

    // 2. Dominator-Baum
    OPT_dominatoren_t dom = opt_dominatoren_berechnen(arbeit, r);
    const g32* idom = dom.idom;

    // 3. Dominanzgrenze (DF) berechnen
    n8* df_matrix = (n8*)arbeit->Anfordern(arbeit, (g64)block_anz * (g64)block_anz);
    for (g32 b_id = 0; b_id < block_anz; ++b_id)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)b_id);
        n64 p_anz = bis_sf_anzahl(&b->vorgänger);
        if (p_anz < 2)
        {
            continue;
        }
        for (n64 pi = 0; pi < p_anz; ++pi)
        {
            g32 runner = bis_sf_wert(&b->vorgänger, pi);
            g32 schutz = 0;
            while (runner >= 0 && runner != idom[b_id] && schutz < block_anz)
            {
                df_matrix[runner * block_anz + b_id] = 1;
                runner = idom[runner];
                schutz += 1;
            }
        }
    }

    // 4. Iterierte Dominanzgrenze -> Block-Parameter fuer jede befoerderte Variable einfuegen
    g32* block_param_matrix = (g32*)arbeit->Anfordern(
        arbeit, (g64)block_anz * (g64)prom_anz * (g64)sizeof(g32));
    for (g32 i = 0; i < block_anz * prom_anz; ++i)
    {
        block_param_matrix[i] = SPF_IR_WERT_UNGÜLTIG;
    }

    // Je Block und Variable: Der Block schreibt sie (1); ihr Wert am Anfang des Blocks wird noch gelesen (2).
    // Nur dort lohnt ein Parameter, sonst reichten Schleifen Werte weiter, die niemand braucht
    n8* zugriff = (n8*)arbeit->Anfordern(arbeit, (g64)block_anz * (g64)prom_anz);
    for (g32 bi = 0; bi < block_anz; ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)bi);
        n64 a_anz = bis_sf_anzahl(&b->anweisungen);
        for (n64 ai = 0; ai < a_anz; ++ai)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            w32 liest = a->op == SPF_IR_OP_LADEN;
            if ((!liest && a->op != SPF_IR_OP_SPEICHERN && a->op != SPF_IR_OP_NULLEN) ||
                a->op1 < 0 || a->op1 >= wert_anz || alloka_zu_var[a->op1] < 0)
            {
                continue;
            }
            n8* z = &zugriff[bi * prom_anz + alloka_zu_var[a->op1]];
            *z |= !liest ? 1 : (*z & 1) == 0 ? 2 : 0;
        }
    }

    g32* arbeitsliste = (g32*)arbeit->Anfordern(arbeit, (g64)block_anz * (g64)sizeof(g32));
    n8* in_liste = (n8*)arbeit->Anfordern(arbeit, (g64)block_anz);

    for (g32 v = 0; v < prom_anz; ++v)
    {
        // Rückwärts bis zu den Blöcken, die schreiben
        g32 al_anz = 0;
        for (g32 bi = 0; bi < block_anz; ++bi)
        {
            if ((zugriff[bi * prom_anz + v] & 2) != 0)
            {
                arbeitsliste[al_anz++] = bi;
            }
        }
        while (al_anz > 0)
        {
            SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)arbeitsliste[--al_anz]);
            for (n64 pi = 0; pi < bis_sf_anzahl(&b->vorgänger); ++pi)
            {
                g32 von = bis_sf_wert(&b->vorgänger, pi);
                if (von >= 0 && von < block_anz && zugriff[von * prom_anz + v] == 0)
                {
                    zugriff[von * prom_anz + v] = 2;
                    arbeitsliste[al_anz++] = von;
                }
            }
        }

        memset(in_liste, 0, (size_t)block_anz);
        for (g32 bi = 0; bi < block_anz; ++bi)
        {
            if ((zugriff[bi * prom_anz + v] & 1) != 0)
            {
                in_liste[bi] = 1;
                arbeitsliste[al_anz++] = bi;
            }
        }

        while (al_anz > 0)
        {
            g32 d = arbeitsliste[--al_anz];
            for (g32 y = 1; y < block_anz; ++y)
            {
                if (df_matrix[d * block_anz + y] &&
                    (zugriff[y * prom_anz + v] & 2) != 0 &&
                    block_param_matrix[y * prom_anz + v] == SPF_IR_WERT_UNGÜLTIG)
                {
                    g32 pid = spf_ir_block_parameter_hinzufügen(speicher, r, y, var_typen[v]);
                    block_param_matrix[y * prom_anz + v] = pid;
                    if (!in_liste[y])
                    {
                        in_liste[y] = 1;
                        arbeitsliste[al_anz++] = y;
                    }
                }
            }
        }
    }

    // 5. Null-Initialisierungskonstanten am Anfang von bb_0 fuer jede befoerderte Variable anlegen
    OPT_anweisungen_t einstieg_neu = {0};
    OPT_g32_feld_t* stapel = (OPT_g32_feld_t*)arbeit->Anfordern(
        arbeit, (g64)prom_anz * (g64)sizeof(OPT_g32_feld_t));
    SPF_ir_ort_t* var_orte = arbeit->Anfordern(arbeit, (g64)prom_anz * (g64)sizeof(SPF_ir_ort_t));
    const SPF_ir_block_t* erster = bis_sf_element(&r->blöcke, 0);
    for (n64 i = 0; i < bis_sf_anzahl(&erster->anweisungen); ++i)
    {
        const SPF_ir_anweisung_t* a = bis_sf_element(&erster->anweisungen, i);
        if (a->op == SPF_IR_OP_ALLOKA && a->ziel >= 0 && a->ziel < wert_anz && alloka_zu_var[a->ziel] >= 0)
        {
            var_orte[alloka_zu_var[a->ziel]] = a->ort;
        }
    }
    for (g32 v = 0; v < prom_anz; ++v)
    {
        bis_sf_init(&stapel[v]);
        g32 null_id = spf_ir_wert_neu(speicher, r, var_typen[v]);
        SPF_ir_anweisung_t nk = opt_null_konstante(var_typen[v], null_id);
        nk.ort = var_orte[v];
        bis_sf_hinzufügen(arbeit, &einstieg_neu, nk);
        bis_sf_hinzufügen(arbeit, &stapel[v], null_id);
    }
    opt_einstieg_voranstellen(speicher, arbeit, r, &einstieg_neu);

    // 6. SSA-Umbenennung entlang des Dominator-Baums
    g32 neu_wert_anz = r->nächste_wert_id;
    g32* ersatz = (g32*)arbeit->Anfordern(arbeit, (g64)neu_wert_anz * (g64)sizeof(g32));
    for (g32 i = 0; i < neu_wert_anz; ++i)
    {
        ersatz[i] = SPF_IR_WERT_UNGÜLTIG;
    }

    // alloka_zu_var auf neu_wert_anz erweitern (neue Werte sind keine Allokas)
    g32* alloka_zu_var_voll = (g32*)arbeit->Anfordern(arbeit, (g64)neu_wert_anz * (g64)sizeof(g32));
    for (g32 i = 0; i < neu_wert_anz; ++i)
    {
        alloka_zu_var_voll[i] = i < wert_anz ? alloka_zu_var[i] : -1;
    }

    OPT_mem2reg_kontext_t ktx = {
        .speicher = speicher,
        .arbeit = arbeit,
        .r = r,
        .block_anz = block_anz,
        .wert_anz = neu_wert_anz,
        .prom_anz = prom_anz,
        .alloka_zu_var = alloka_zu_var_voll,
        .var_typen = var_typen,
        .block_param_matrix = block_param_matrix,
        .ersatz = ersatz,
        .dom_kopf = dom.kopf,
        .dom_nächstes = dom.nächstes,
        .stapel = stapel,
    };

    opt_mem2reg_umbenennen(&ktx, 0);
    opt_routine_alle_operanden_ersetzen(r, ersatz, neu_wert_anz);
    spf_ir_cfg_neu_aufbauen(speicher, r);

    if (stat != NULL)
    {
        stat->mem2reg_variablen += prom_anz;
    }

    return true;
}

// --- Pass: Constant Folding & Copy Propagation ---

typedef struct OPT_konst_wert_t OPT_konst_wert_t;
struct OPT_konst_wert_t
{
    n8 bekannt;
    SPF_ir_op_e art; // KONST_GANZ, KONST_DEZIMAL, KONST_BOOL, KONST_TEXT, KONST_NICHTS, KONST_BÜNDEL
    SPF_ir_typ_e typ;
    g64 g;
    g64 hoch; // obere Hälfte bei G128/N128 und Bündeln; ein Bündel zu 32 Byte hat zweimal dieselben 16.
              // Nicht bekannt und `art` = BÜNDEL_FÜGEN: g und hoch sind die Werte, aus denen es gefügt ist
    d64 d;
};

static w32
opt_konst_ist_128(const OPT_konst_wert_t* konst, g32 wert_anz, g32 id)
{
    return id >= 0 && id < wert_anz && konst[id].bekannt && spf_ir_typ_ist_128(konst[id].typ);
}

// Anweisung mit 128-Bit-Ergebnis oder -Operand falten. Die 64-Bit-Regeln dürfen solche
// Werte nie sehen: sie betrachten nur die untere Hälfte.
static w32
opt_128_falten(SPF_ir_anweisung_t* a, OPT_konst_wert_t* konst, g32 wert_anz, w32 prüfe_überlauf)
{
    if (a->ziel < 0 || a->ziel >= wert_anz)
    {
        return false;
    }

    OPT_konst_wert_t erg = { .bekannt = 1, .art = SPF_IR_OP_KONST_GANZ, .typ = a->typ };
    if (a->op == SPF_IR_OP_KONST_GANZ)
    {
        erg.g = a->ganz_wert;
        erg.hoch = a->ganz_hoch;
        konst[a->ziel] = erg;
        return false;
    }

    if (a->op1 < 0 || a->op1 >= wert_anz || !konst[a->op1].bekannt || konst[a->op1].art == SPF_IR_OP_KONST_DEZIMAL)
    {
        return false;
    }
    OPT_konst_wert_t k1 = konst[a->op1];
    sss_u128 x = sss_128_neu((n64)k1.g, spf_ir_typ_ist_128(k1.typ) ? (n64)k1.hoch : 0);
    sss_u128 r = { 0, 0 };

    if (a->op == SPF_IR_OP_WANDELN)
    {
        SPF_ir_typ_e von = (SPF_ir_typ_e)a->ganz_wert;
        if (!spf_ir_typ_ist_ganzzahl(a->typ) && a->typ != SPF_IR_TYP_BOOL)
        {
            return false;
        }
        if (!spf_ir_typ_ist_128(von) && !spf_ir_typ_ist_vorzeichenlos(von) && von != SPF_IR_TYP_BOOL && k1.g < 0)
        {
            x.hi = ~0ULL;
        }
        if (a->typ == SPF_IR_TYP_BOOL)
        {
            erg.art = SPF_IR_OP_KONST_BOOL;
            r.lo = sss_128_null(x) ? 0 : 1;
        }
        else
        {
            r = x;
            switch (a->typ)
            {
                case SPF_IR_TYP_G8:  r.lo = (n64)(g64)(g8)x.lo; break;
                case SPF_IR_TYP_G16: r.lo = (n64)(g64)(g16)x.lo; break;
                case SPF_IR_TYP_G32: r.lo = (n64)(g64)(g32)x.lo; break;
                case SPF_IR_TYP_N8:  r.lo = (n8)x.lo; break;
                case SPF_IR_TYP_N16: r.lo = (n16)x.lo; break;
                case SPF_IR_TYP_N32: r.lo = (n32)x.lo; break;
                default: break;
            }
        }
    }
    else if (a->op == SPF_IR_OP_NEG)
    {
        r = sss_128_neg(x);
    }
    else if (a->op == SPF_IR_OP_BIT_NICHT)
    {
        r = sss_128_neu(~x.lo, ~x.hi);
    }
    else
    {
        if (a->op2 < 0 || a->op2 >= wert_anz || !konst[a->op2].bekannt || konst[a->op2].art != SPF_IR_OP_KONST_GANZ)
        {
            return false;
        }
        sss_u128 y = sss_128_neu((n64)konst[a->op2].g,
            spf_ir_typ_ist_128(konst[a->op2].typ) ? (n64)konst[a->op2].hoch : 0);
        w32 ist_vergleich = a->op >= SPF_IR_OP_GLEICH && a->op <= SPF_IR_OP_GRÖSSER_GLEICH;
        w32 vorzeichen = (ist_vergleich ? k1.typ : a->typ) == SPF_IR_TYP_G128;
        int art = -1;
        int prüfen = 0;

        if (ist_vergleich)
        {
            int v = sss_128_vergleich(x, y, vorzeichen);
            erg.art = SPF_IR_OP_KONST_BOOL;
            r.lo = a->op == SPF_IR_OP_GLEICH ? v == 0
                : a->op == SPF_IR_OP_UNGLEICH ? v != 0
                : a->op == SPF_IR_OP_KLEINER ? v < 0
                : a->op == SPF_IR_OP_KLEINER_GLEICH ? v <= 0
                : a->op == SPF_IR_OP_GRÖSSER ? v > 0
                : v >= 0;
        }
        else
        {
            switch (a->op)
            {
                case SPF_IR_OP_ADD:             art = SSS_128_ADD; prüfen = prüfe_überlauf != 0; break;
                case SPF_IR_OP_SUB:             art = SSS_128_SUB; prüfen = prüfe_überlauf != 0; break;
                case SPF_IR_OP_MUL:             art = SSS_128_MUL; prüfen = prüfe_überlauf != 0; break;
                case SPF_IR_OP_ADD_UMBRUCH:     art = SSS_128_ADD; break;
                case SPF_IR_OP_SUB_UMBRUCH:     art = SSS_128_SUB; break;
                case SPF_IR_OP_MUL_UMBRUCH:     art = SSS_128_MUL; break;
                case SPF_IR_OP_DIV:             art = SSS_128_DIV; break;
                case SPF_IR_OP_MOD:             art = SSS_128_MOD; break;
                case SPF_IR_OP_SCHIEBEN_LINKS:  art = SSS_128_SCHIEBEN_LINKS; break;
                case SPF_IR_OP_SCHIEBEN_RECHTS: art = SSS_128_SCHIEBEN_RECHTS; break;
                case SPF_IR_OP_BIT_UND:         r = sss_128_neu(x.lo & y.lo, x.hi & y.hi); break;
                case SPF_IR_OP_BIT_ODER:        r = sss_128_neu(x.lo | y.lo, x.hi | y.hi); break;
                case SPF_IR_OP_BIT_XOR:         r = sss_128_neu(x.lo ^ y.lo, x.hi ^ y.hi); break;
                default:                        return false;
            }
            // Überlauf und Division durch Null bleiben der Laufzeit überlassen
            if (art >= 0 && sss_128_rechnen(art, &r, x, y, vorzeichen, prüfen) != SSS_128_OK)
            {
                return false;
            }
        }
    }

    erg.typ = erg.art == SPF_IR_OP_KONST_BOOL ? SPF_IR_TYP_BOOL : a->typ;
    erg.g = (g64)r.lo;
    erg.hoch = spf_ir_typ_ist_128(erg.typ) ? (g64)r.hi : 0;
    konst[a->ziel] = erg;

    a->op = erg.art;
    a->op1 = SPF_IR_WERT_UNGÜLTIG;
    a->op2 = SPF_IR_WERT_UNGÜLTIG;
    a->ganz_wert = erg.g;
    a->ganz_hoch = erg.hoch;
    return true;
}

// FÜGEN merken, HÄLFTE durch das ersetzen, was gefügt wurde
static w32
opt_bündel_hälften(SPF_ir_anweisung_t* a, OPT_konst_wert_t* konst, g32 wert_anz)
{
    if (a->op == SPF_IR_OP_BÜNDEL_FÜGEN)
    {
        const OPT_konst_wert_t* u = &konst[a->op1];
        const OPT_konst_wert_t* o = &konst[a->op2];
        konst[a->ziel] = (OPT_konst_wert_t){ .art = a->op, .typ = a->typ, .g = a->op1, .hoch = a->op2 };
        if (!u->bekannt || !o->bekannt || u->g != o->g || u->hoch != o->hoch)
        {
            return false;
        }
        konst[a->ziel] = (OPT_konst_wert_t){
            .bekannt = 1, .art = SPF_IR_OP_KONST_BÜNDEL, .typ = a->typ, .g = u->g, .hoch = u->hoch };
    }
    else
    {
        const OPT_konst_wert_t q = konst[a->op1];
        if (!q.bekannt && q.art == SPF_IR_OP_BÜNDEL_FÜGEN)
        {
            a->op = SPF_IR_OP_KOPIE;
            a->op1 = (g32)(a->ganz_wert == 0 ? q.g : q.hoch);
            a->ganz_wert = 0;
            return a->op1 < wert_anz;
        }
        if (!q.bekannt)
        {
            return false;
        }
        konst[a->ziel] = q;
        konst[a->ziel].typ = a->typ;
    }
    a->op = SPF_IR_OP_KONST_BÜNDEL;
    a->ganz_wert = konst[a->ziel].g;
    a->ganz_hoch = konst[a->ziel].hoch;
    a->op1 = a->op2 = SPF_IR_WERT_UNGÜLTIG;
    return true;
}

// Rechnet BÜNDEL_RECHNEN in jeder Hälfte für sich?
static w32
opt_bündel_je_hälfte(g64 rechnung)
{
    switch (rechnung)
    {
        case SPF_BÜNDEL_VERZAHNEN_UNTEN:
        case SPF_BÜNDEL_VERZAHNEN_OBEN:
        case SPF_BÜNDEL_ERWEITERN_UNTEN:
        case SPF_BÜNDEL_ERWEITERN_OBEN:
        case SPF_BÜNDEL_VERENGEN:
            return false;
        default:
            return true;
    }
}

// Anweisung mit einem Bündel als Ergebnis oder Operand. Falten lässt sich nur, was lauter Konstanten liest
static w32
opt_bündel_falten(
    const SPF_ir_routine_t* r, SPF_ir_anweisung_t* a, OPT_konst_wert_t* konst, g32 wert_anz, w32 prüfe_überlauf)
{
    if (a->ziel < 0 || a->ziel >= wert_anz)
    {
        return false;
    }
    if (a->op == SPF_IR_OP_KONST_BÜNDEL)
    {
        konst[a->ziel] = (OPT_konst_wert_t){
            .bekannt = 1, .art = a->op, .typ = a->typ, .g = a->ganz_wert, .hoch = a->ganz_hoch };
        return false;
    }
    if (a->op == SPF_IR_OP_BÜNDEL_FÜGEN || a->op == SPF_IR_OP_BÜNDEL_HÄLFTE)
    {
        return opt_bündel_hälften(a, konst, wert_anz);
    }

    // op1, op2 und das Argument von WÄHLEN
    g32 werte[3] = { a->op1, a->op2, SPF_IR_WERT_UNGÜLTIG };
    switch (a->op)
    {
        case SPF_IR_OP_LADEN:
        case SPF_IR_OP_SPEICHERN:
        case SPF_IR_OP_PARAMETER:
        case SPF_IR_OP_AUFRUF:
        case SPF_IR_OP_AUFRUF_INDIREKT:
        case SPF_IR_OP_RÜCKGABE:
        case SPF_IR_OP_ERGEBNIS:
        case SPF_IR_OP_MATHE:
            return false;
        case SPF_IR_OP_BÜNDEL_WÄHLEN:
            werte[2] = bis_sf_wert(&r->aufruf_argumente, (n64)a->arg_start);
            break;
        default:
            break;
    }
    SPF_ir_bündel_t b[3] = {{{0}}};
    for (g32 i = 0; i < 3; ++i)
    {
        if (werte[i] == SPF_IR_WERT_UNGÜLTIG)
        {
            continue;
        }
        if (werte[i] < 0 || werte[i] >= wert_anz || !konst[werte[i]].bekannt)
        {
            return false;
        }
        b[i].teil[0] = (n64)konst[werte[i]].g;
        b[i].teil[1] = (n64)konst[werte[i]].hoch;
    }
    SPF_ir_typ_e quelle = werte[0] >= 0 ? konst[werte[0]].typ : a->typ;
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(a->typ);
    SPF_ir_typ_e typ = spf_ir_typ_hälfte(a->typ); // bei 32 Byte sind beide Hälften gleich: eine rechnen
    if (spf_ir_typ_ist_breites_bündel(quelle) || typ != a->typ)
    {
        if (a->op == SPF_IR_OP_BÜNDEL_BITS || (a->op == SPF_IR_OP_BÜNDEL_RECHNEN && !opt_bündel_je_hälfte(a->ganz_wert)))
        {
            return false;
        }
        quelle = spf_ir_typ_hälfte(quelle);
    }

    OPT_konst_wert_t erg = { .bekannt = 1, .art = SPF_IR_OP_KONST_BÜNDEL, .typ = a->typ };
    if (a->op == SPF_IR_OP_BÜNDEL_BITS)
    {
        erg.art = SPF_IR_OP_KONST_GANZ;
        erg.g = (g64)spf_ir_bündel_bits_auswerten(&b[0], quelle, a->ganz_wert);
    }
    else if (a->op == SPF_IR_OP_BÜNDEL_BAHN_LESEN)
    {
        w32 dezimal = spf_ir_typ_ist_dezimal(a->typ);
        erg.art = dezimal ? SPF_IR_OP_KONST_DEZIMAL : SPF_IR_OP_KONST_GANZ;
        erg.d = dezimal ? spf_ir_bündel_bahn_dezimal(&b[0], a->typ, (g32)a->ganz_wert) : 0.0;
        erg.g = dezimal ? 0 : spf_ir_bündel_bahn_ganz(&b[0], a->typ, (g32)a->ganz_wert);
        if (dezimal && erg.d != erg.d)
        {
            return false; // die Bits einer NaN überstehen den Weg über double nicht sicher
        }
    }
    else
    {
        SPF_ir_bündel_t neu = b[0];
        if (a->op == SPF_IR_OP_BÜNDEL_ALLE || a->op == SPF_IR_OP_BÜNDEL_BAHN_SETZEN)
        {
            const OPT_konst_wert_t* zahl = &konst[werte[a->op == SPF_IR_OP_BÜNDEL_ALLE ? 0 : 1]];
            g32 ab = a->op == SPF_IR_OP_BÜNDEL_ALLE ? 0 : (g32)a->ganz_wert;
            g32 bis = a->op == SPF_IR_OP_BÜNDEL_ALLE ? spf_ir_typ_bahnen(typ) : ab + 1;
            for (g32 i = ab; i < bis; ++i)
            {
                if (spf_ir_typ_ist_dezimal(bahn))
                {
                    spf_ir_bündel_bahn_dezimal_setzen(&neu, bahn, i, zahl->d);
                }
                else
                {
                    spf_ir_bündel_bahn_ganz_setzen(&neu, bahn, i, zahl->g);
                }
            }
        }
        else
        {
            if (a->op == SPF_IR_OP_BÜNDEL_ORDNEN)
            {
                b[1] = (SPF_ir_bündel_t){ .teil = { (n64)a->ganz_wert, (n64)a->ganz_hoch } };
            }
            w32 schieben = a->op == SPF_IR_OP_SCHIEBEN_LINKS || a->op == SPF_IR_OP_SCHIEBEN_RECHTS;
            if (!spf_ir_bündel_rechnen(a->op, typ, quelle, schieben ? (g64)b[1].teil[0] : a->ganz_wert,
                    &b[0], &b[1], &b[2], &neu) && (prüfe_überlauf || a->op == SPF_IR_OP_DIV))
            {
                return false; // die Falle bleibt zur Laufzeit
            }
        }
        erg.g = (g64)neu.teil[0];
        erg.hoch = (g64)neu.teil[1];
    }

    konst[a->ziel] = erg;
    a->op = erg.art;
    a->op1 = SPF_IR_WERT_UNGÜLTIG;
    a->op2 = SPF_IR_WERT_UNGÜLTIG;
    a->arg_anzahl = 0;
    a->ganz_wert = erg.g;
    a->ganz_hoch = erg.hoch;
    a->dezimal_wert = erg.d;
    a->panik_routine = 0;
    return true;
}

static w32
opt_konst_ganz_rechnen(
    SPF_ir_op_e op,
    SPF_ir_typ_e typ,
    g64 a,
    g64 b,
    w32 prüfe_überlauf,
    g64* erg)
{
    w32 ist_add = (op == SPF_IR_OP_ADD || op == SPF_IR_OP_ADD_UMBRUCH);
    w32 ist_sub = (op == SPF_IR_OP_SUB || op == SPF_IR_OP_SUB_UMBRUCH);
    w32 umbruch = (op == SPF_IR_OP_ADD_UMBRUCH || op == SPF_IR_OP_SUB_UMBRUCH || op == SPF_IR_OP_MUL_UMBRUCH);
    w32 ov = false;

    switch (typ)
    {
        case SPF_IR_TYP_G8:
        {
            g8 va = (g8)a, vb = (g8)b, vr = 0;
            ov = ist_add ? __builtin_add_overflow(va, vb, &vr)
               : ist_sub ? __builtin_sub_overflow(va, vb, &vr)
               : __builtin_mul_overflow(va, vb, &vr);
            if (!umbruch && prüfe_überlauf && ov) return false;
            *erg = (g64)vr;
            return true;
        }
        case SPF_IR_TYP_G16:
        {
            g16 va = (g16)a, vb = (g16)b, vr = 0;
            ov = ist_add ? __builtin_add_overflow(va, vb, &vr)
               : ist_sub ? __builtin_sub_overflow(va, vb, &vr)
               : __builtin_mul_overflow(va, vb, &vr);
            if (!umbruch && prüfe_überlauf && ov) return false;
            *erg = (g64)vr;
            return true;
        }
        case SPF_IR_TYP_G32:
        {
            g32 va = (g32)a, vb = (g32)b, vr = 0;
            ov = ist_add ? __builtin_add_overflow(va, vb, &vr)
               : ist_sub ? __builtin_sub_overflow(va, vb, &vr)
               : __builtin_mul_overflow(va, vb, &vr);
            if (!umbruch && prüfe_überlauf && ov) return false;
            *erg = (g64)vr;
            return true;
        }
        case SPF_IR_TYP_G64:
        {
            g64 vr = 0;
            ov = ist_add ? __builtin_add_overflow(a, b, &vr)
               : ist_sub ? __builtin_sub_overflow(a, b, &vr)
               : __builtin_mul_overflow(a, b, &vr);
            if (!umbruch && prüfe_überlauf && ov) return false;
            *erg = vr;
            return true;
        }
        case SPF_IR_TYP_N8:
        {
            n8 va = (n8)(n64)a, vb = (n8)(n64)b, vr = 0;
            ov = ist_add ? __builtin_add_overflow(va, vb, &vr)
               : ist_sub ? __builtin_sub_overflow(va, vb, &vr)
               : __builtin_mul_overflow(va, vb, &vr);
            if (!umbruch && prüfe_überlauf && ov) return false;
            *erg = (g64)(n64)vr;
            return true;
        }
        case SPF_IR_TYP_N16:
        {
            n16 va = (n16)(n64)a, vb = (n16)(n64)b, vr = 0;
            ov = ist_add ? __builtin_add_overflow(va, vb, &vr)
               : ist_sub ? __builtin_sub_overflow(va, vb, &vr)
               : __builtin_mul_overflow(va, vb, &vr);
            if (!umbruch && prüfe_überlauf && ov) return false;
            *erg = (g64)(n64)vr;
            return true;
        }
        case SPF_IR_TYP_N32:
        {
            n32 va = (n32)(n64)a, vb = (n32)(n64)b, vr = 0;
            ov = ist_add ? __builtin_add_overflow(va, vb, &vr)
               : ist_sub ? __builtin_sub_overflow(va, vb, &vr)
               : __builtin_mul_overflow(va, vb, &vr);
            if (!umbruch && prüfe_überlauf && ov) return false;
            *erg = (g64)(n64)vr;
            return true;
        }
        case SPF_IR_TYP_N64:
        {
            n64 va = (n64)a, vb = (n64)b, vr = 0;
            ov = ist_add ? __builtin_add_overflow(va, vb, &vr)
               : ist_sub ? __builtin_sub_overflow(va, vb, &vr)
               : __builtin_mul_overflow(va, vb, &vr);
            if (!umbruch && prüfe_überlauf && ov) return false;
            *erg = (g64)vr;
            return true;
        }
        default:
            return false;
    }
}

w32
spf_opt_routine_konstanten_falten(
    BIS_speicher_t* speicher,
    BIS_speicher_t* arbeit,
    SPF_ir_routine_t* r,
    SPF_sicherheits_modus_e modus,
    SPF_opt_statistik_t* stat)
{
    if (speicher == NULL || r == NULL || r->nächste_wert_id <= 0)
    {
        return false;
    }

    w32 prüfe_überlauf = (modus == SPF_SICHERHEIT_DEBUG || modus == SPF_SICHERHEIT_RELEASE_SICHER);
    g32 wert_anz = r->nächste_wert_id;
    OPT_konst_wert_t* konst = (OPT_konst_wert_t*)arbeit->Anfordern(
        arbeit, (g64)wert_anz * (g64)sizeof(OPT_konst_wert_t));
    g32* ersatz = (g32*)arbeit->Anfordern(arbeit, (g64)wert_anz * (g64)sizeof(g32));

    w32 gesamt_geändert = false;

    for (g32 runde = 0; runde < 16; ++runde)
    {
        w32 runde_geändert = false;
        memset(konst, 0, (size_t)wert_anz * sizeof(OPT_konst_wert_t));
        for (g32 i = 0; i < wert_anz; ++i)
        {
            ersatz[i] = SPF_IR_WERT_UNGÜLTIG;
        }

        // 1. Triviale Block-Parameter erkennen (alle eingehenden Kanten liefern denselben Wert)
        n64 b_anz = bis_sf_anzahl(&r->blöcke);
        for (n64 bi = 1; bi < b_anz; ++bi)
        {
            SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
            n64 bp_anz = bis_sf_anzahl(&b->parameter);
            if (bp_anz == 0 || bis_sf_anzahl(&b->vorgänger) == 0)
            {
                continue;
            }

            for (n64 pi = 0; pi < bp_anz; ++pi)
            {
                g32 param_id = bis_sf_wert(&b->parameter, pi);
                g32 einheitlich = SPF_IR_WERT_UNGÜLTIG;
                w32 eindeutig = true;

                n64 p_anz = bis_sf_anzahl(&b->vorgänger);
                for (n64 vi = 0; vi < p_anz && eindeutig; ++vi)
                {
                    g32 pred_id = bis_sf_wert(&b->vorgänger, vi);
                    SPF_ir_block_t* pred = bis_sf_element(&r->blöcke, (n64)pred_id);
                    n64 pa_anz = bis_sf_anzahl(&pred->anweisungen);
                    if (pa_anz == 0)
                    {
                        eindeutig = false;
                        break;
                    }
                    SPF_ir_anweisung_t* term = bis_sf_element(&pred->anweisungen, pa_anz - 1);
                    if (term->op == SPF_IR_OP_SPRUNG && term->block_dann == (g32)bi)
                    {
                        g32 av = bis_sf_wert(&r->aufruf_argumente, (n64)(term->arg_start + (g32)pi));
                        if (av != param_id)
                        {
                            if (einheitlich == SPF_IR_WERT_UNGÜLTIG) einheitlich = av;
                            else if (einheitlich != av) eindeutig = false;
                        }
                    }
                    else if (term->op == SPF_IR_OP_VERZWEIGUNG)
                    {
                        if (term->block_dann == (g32)bi)
                        {
                            g32 av = bis_sf_wert(&r->aufruf_argumente, (n64)(term->arg_start + (g32)pi));
                            if (av != param_id)
                            {
                                if (einheitlich == SPF_IR_WERT_UNGÜLTIG) einheitlich = av;
                                else if (einheitlich != av) eindeutig = false;
                            }
                        }
                        if (term->block_sonst == (g32)bi)
                        {
                            g32 av = bis_sf_wert(&r->aufruf_argumente, (n64)(term->sonst_arg_start + (g32)pi));
                            if (av != param_id)
                            {
                                if (einheitlich == SPF_IR_WERT_UNGÜLTIG) einheitlich = av;
                                else if (einheitlich != av) eindeutig = false;
                            }
                        }
                    }
                }

                if (eindeutig && einheitlich != SPF_IR_WERT_UNGÜLTIG)
                {
                    ersatz[param_id] = einheitlich;
                }
            }
        }

        // 2. Konstanten sammeln & KOPIE-Ketten aufloesen
        for (n64 bi = 0; bi < b_anz; ++bi)
        {
            SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
            n64 a_anz = bis_sf_anzahl(&b->anweisungen);
            for (n64 ai = 0; ai < a_anz; ++ai)
            {
                SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
                opt_anweisung_operanden_ersetzen(r, a, ersatz, wert_anz);

                if (a->op == SPF_IR_OP_KOPIE && a->ziel >= 0 && a->ziel < wert_anz && a->op1 >= 0 && a->op1 < wert_anz)
                {
                    ersatz[a->ziel] = opt_ersatz_auflösen(ersatz, wert_anz, a->op1);
                    if (konst[a->op1].bekannt)
                    {
                        konst[a->ziel] = konst[a->op1];
                    }
                    continue;
                }

                if (a->op == SPF_IR_OP_PROZESSOR_KANN && a->ganz_hoch == 0 && a->ganz_wert <= (g64)r->prozessor)
                {
                    a->op = SPF_IR_OP_KONST_BOOL; // sonst liefe die Routine gar nicht
                    a->ganz_wert = 1;
                }

                if (spf_ir_typ_ist_bündel(a->typ) || a->op == SPF_IR_OP_BÜNDEL_BAHN_LESEN || a->op == SPF_IR_OP_BÜNDEL_BITS)
                {
                    if (opt_bündel_falten(r, a, konst, wert_anz, prüfe_überlauf))
                    {
                        runde_geändert = true;
                        gesamt_geändert = true;
                        if (stat != NULL) stat->konstanten_gefaltet += 1;
                    }
                    continue;
                }

                if (spf_ir_typ_ist_128(a->typ) ||
                    opt_konst_ist_128(konst, wert_anz, a->op1) || opt_konst_ist_128(konst, wert_anz, a->op2))
                {
                    if (opt_128_falten(a, konst, wert_anz, prüfe_überlauf))
                    {
                        runde_geändert = true;
                        gesamt_geändert = true;
                        if (stat != NULL) stat->konstanten_gefaltet += 1;
                    }
                    continue;
                }

                if ((a->op == SPF_IR_OP_KONST_GANZ || a->op == SPF_IR_OP_KONST_DEZIMAL ||
                     a->op == SPF_IR_OP_KONST_BOOL || a->op == SPF_IR_OP_KONST_TEXT ||
                     a->op == SPF_IR_OP_KONST_NICHTS) &&
                    a->ziel >= 0 && a->ziel < wert_anz)
                {
                    konst[a->ziel].bekannt = 1;
                    konst[a->ziel].art = a->op;
                    konst[a->ziel].typ = a->typ;
                    konst[a->ziel].g = a->ganz_wert;
                    konst[a->ziel].d = a->typ == SPF_IR_TYP_D32 ? (d64)(d32)a->dezimal_wert : a->dezimal_wert;
                    continue;
                }

                // 3. Konstante Verzweigung zu unbedingtem Sprung falten
                if (a->op == SPF_IR_OP_VERZWEIGUNG && a->op1 >= 0 && a->op1 < wert_anz &&
                    konst[a->op1].bekannt && konst[a->op1].art == SPF_IR_OP_KONST_BOOL)
                {
                    w32 nimm_dann = (konst[a->op1].g != 0);
                    a->op = SPF_IR_OP_SPRUNG;
                    a->op1 = SPF_IR_WERT_UNGÜLTIG;
                    a->op2 = SPF_IR_WERT_UNGÜLTIG;
                    if (nimm_dann)
                    {
                        a->block_sonst = SPF_IR_BLOCK_UNGÜLTIG;
                        a->sonst_arg_start = 0;
                        a->sonst_arg_anzahl = 0;
                    }
                    else
                    {
                        a->block_dann = a->block_sonst;
                        a->arg_start = a->sonst_arg_start;
                        a->arg_anzahl = a->sonst_arg_anzahl;
                        a->block_sonst = SPF_IR_BLOCK_UNGÜLTIG;
                        a->sonst_arg_start = 0;
                        a->sonst_arg_anzahl = 0;
                    }
                    runde_geändert = true;
                    gesamt_geändert = true;
                    if (stat != NULL)
                    {
                        stat->zweige_gefaltet += 1;
                    }
                    continue;
                }

                // 4. Algebraische Identitaeten (ohne Risiko von Fallen)
                if ((a->op == SPF_IR_OP_ADD || a->op == SPF_IR_OP_ADD_UMBRUCH) &&
                    spf_ir_typ_ist_ganzzahl(a->typ) && a->op1 >= 0 && a->op2 >= 0)
                {
                    if (konst[a->op2].bekannt && konst[a->op2].art == SPF_IR_OP_KONST_GANZ && konst[a->op2].g == 0)
                    {
                        a->op = SPF_IR_OP_KOPIE;
                        a->op2 = SPF_IR_WERT_UNGÜLTIG;
                        ersatz[a->ziel] = a->op1;
                        runde_geändert = true;
                        gesamt_geändert = true;
                        if (stat != NULL) stat->konstanten_gefaltet += 1;
                        continue;
                    }
                    if (konst[a->op1].bekannt && konst[a->op1].art == SPF_IR_OP_KONST_GANZ && konst[a->op1].g == 0)
                    {
                        a->op = SPF_IR_OP_KOPIE;
                        a->op1 = a->op2;
                        a->op2 = SPF_IR_WERT_UNGÜLTIG;
                        ersatz[a->ziel] = a->op1;
                        runde_geändert = true;
                        gesamt_geändert = true;
                        if (stat != NULL) stat->konstanten_gefaltet += 1;
                        continue;
                    }
                }
                else if ((a->op == SPF_IR_OP_SUB || a->op == SPF_IR_OP_SUB_UMBRUCH) &&
                         spf_ir_typ_ist_ganzzahl(a->typ) && a->op1 >= 0 && a->op2 >= 0 &&
                         konst[a->op2].bekannt && konst[a->op2].art == SPF_IR_OP_KONST_GANZ && konst[a->op2].g == 0)
                {
                    a->op = SPF_IR_OP_KOPIE;
                    a->op2 = SPF_IR_WERT_UNGÜLTIG;
                    ersatz[a->ziel] = a->op1;
                    runde_geändert = true;
                    gesamt_geändert = true;
                    if (stat != NULL) stat->konstanten_gefaltet += 1;
                    continue;
                }
                else if ((a->op == SPF_IR_OP_MUL || a->op == SPF_IR_OP_MUL_UMBRUCH) &&
                         spf_ir_typ_ist_ganzzahl(a->typ) && a->op1 >= 0 && a->op2 >= 0)
                {
                    if (konst[a->op2].bekannt && konst[a->op2].art == SPF_IR_OP_KONST_GANZ && konst[a->op2].g == 1)
                    {
                        a->op = SPF_IR_OP_KOPIE;
                        a->op2 = SPF_IR_WERT_UNGÜLTIG;
                        ersatz[a->ziel] = a->op1;
                        runde_geändert = true;
                        gesamt_geändert = true;
                        if (stat != NULL) stat->konstanten_gefaltet += 1;
                        continue;
                    }
                    if (konst[a->op1].bekannt && konst[a->op1].art == SPF_IR_OP_KONST_GANZ && konst[a->op1].g == 1)
                    {
                        a->op = SPF_IR_OP_KOPIE;
                        a->op1 = a->op2;
                        a->op2 = SPF_IR_WERT_UNGÜLTIG;
                        ersatz[a->ziel] = a->op1;
                        runde_geändert = true;
                        gesamt_geändert = true;
                        if (stat != NULL) stat->konstanten_gefaltet += 1;
                        continue;
                    }
                    if ((konst[a->op2].bekannt && konst[a->op2].art == SPF_IR_OP_KONST_GANZ && konst[a->op2].g == 0) ||
                        (konst[a->op1].bekannt && konst[a->op1].art == SPF_IR_OP_KONST_GANZ && konst[a->op1].g == 0))
                    {
                        a->op = SPF_IR_OP_KONST_GANZ;
                        a->op1 = SPF_IR_WERT_UNGÜLTIG;
                        a->op2 = SPF_IR_WERT_UNGÜLTIG;
                        a->ganz_wert = 0;
                        konst[a->ziel] = (OPT_konst_wert_t){ .bekannt = 1, .art = SPF_IR_OP_KONST_GANZ, .typ = a->typ, .g = 0 };
                        runde_geändert = true;
                        gesamt_geändert = true;
                        if (stat != NULL) stat->konstanten_gefaltet += 1;
                        continue;
                    }
                }

                // 5. Vollstaendiges Constant Folding fuer unaere & binaere reine Operationen
                if (a->ziel < 0 || a->ziel >= wert_anz)
                {
                    continue;
                }

                w32 hat_k1 = (a->op1 >= 0 && a->op1 < wert_anz && konst[a->op1].bekannt);
                w32 hat_k2 = (a->op2 >= 0 && a->op2 < wert_anz && konst[a->op2].bekannt);

                if (hat_k1 && a->op == SPF_IR_OP_NEG)
                {
                    if (spf_ir_typ_ist_dezimal(a->typ) && konst[a->op1].art == SPF_IR_OP_KONST_DEZIMAL)
                    {
                        d64 erg_d = -konst[a->op1].d;
                        a->op = SPF_IR_OP_KONST_DEZIMAL;
                        a->op1 = SPF_IR_WERT_UNGÜLTIG;
                        a->dezimal_wert = erg_d;
                        konst[a->ziel] = (OPT_konst_wert_t){ .bekannt = 1, .art = SPF_IR_OP_KONST_DEZIMAL, .typ = a->typ, .d = erg_d };
                        runde_geändert = true;
                        gesamt_geändert = true;
                        if (stat != NULL) stat->konstanten_gefaltet += 1;
                    }
                    else if (spf_ir_typ_ist_ganzzahl(a->typ) && konst[a->op1].art == SPF_IR_OP_KONST_GANZ)
                    {
                        g64 erg_g = 0;
                        if (opt_konst_ganz_rechnen(SPF_IR_OP_SUB, a->typ, 0, konst[a->op1].g, prüfe_überlauf, &erg_g))
                        {
                            a->op = SPF_IR_OP_KONST_GANZ;
                            a->op1 = SPF_IR_WERT_UNGÜLTIG;
                            a->ganz_wert = erg_g;
                            konst[a->ziel] = (OPT_konst_wert_t){ .bekannt = 1, .art = SPF_IR_OP_KONST_GANZ, .typ = a->typ, .g = erg_g };
                            runde_geändert = true;
                            gesamt_geändert = true;
                            if (stat != NULL) stat->konstanten_gefaltet += 1;
                        }
                    }
                }
                else if (hat_k1 && a->op == SPF_IR_OP_NICHT && konst[a->op1].art == SPF_IR_OP_KONST_BOOL)
                {
                    g64 erg_b = konst[a->op1].g == 0 ? 1 : 0;
                    a->op = SPF_IR_OP_KONST_BOOL;
                    a->op1 = SPF_IR_WERT_UNGÜLTIG;
                    a->ganz_wert = erg_b;
                    konst[a->ziel] = (OPT_konst_wert_t){ .bekannt = 1, .art = SPF_IR_OP_KONST_BOOL, .typ = SPF_IR_TYP_BOOL, .g = erg_b };
                    runde_geändert = true;
                    gesamt_geändert = true;
                    if (stat != NULL) stat->konstanten_gefaltet += 1;
                }
                else if (hat_k1 && a->op == SPF_IR_OP_BIT_NICHT && spf_ir_typ_ist_ganzzahl(a->typ) &&
                         konst[a->op1].art == SPF_IR_OP_KONST_GANZ)
                {
                    g64 erg_g = spf_ir_ganz_kürzen(~konst[a->op1].g, a->typ);
                    a->op = SPF_IR_OP_KONST_GANZ;
                    a->op1 = SPF_IR_WERT_UNGÜLTIG;
                    a->ganz_wert = erg_g;
                    konst[a->ziel] = (OPT_konst_wert_t){ .bekannt = 1, .art = SPF_IR_OP_KONST_GANZ, .typ = a->typ, .g = erg_g };
                    runde_geändert = true;
                    gesamt_geändert = true;
                    if (stat != NULL) stat->konstanten_gefaltet += 1;
                }
                else if (hat_k1 && a->op == SPF_IR_OP_WANDELN)
                {
                    SPF_ir_typ_e von = konst[a->op1].typ;
                    SPF_ir_typ_e nach = a->typ;
                    if (spf_ir_typ_ist_dezimal(nach))
                    {
                        d64 erg_d = 0.0;
                        if (konst[a->op1].art == SPF_IR_OP_KONST_DEZIMAL)
                        {
                            d64 d = konst[a->op1].d;
                            if (nach == SPF_IR_TYP_D32 && isfinite(d) && (d > (d64)FLT_MAX || d < -(d64)FLT_MAX))
                            {
                                continue;
                            }
                            erg_d = (nach == SPF_IR_TYP_D32) ? (d64)(d32)d : d;
                        }
                        else if (konst[a->op1].art == SPF_IR_OP_KONST_GANZ || konst[a->op1].art == SPF_IR_OP_KONST_BOOL)
                        {
                            erg_d = spf_ir_typ_ist_vorzeichenlos(von)
                                ? (d64)(n64)konst[a->op1].g
                                : (d64)konst[a->op1].g;
                            if (nach == SPF_IR_TYP_D32) erg_d = (d64)(d32)erg_d;
                        }
                        else
                        {
                            continue;
                        }
                        a->op = SPF_IR_OP_KONST_DEZIMAL;
                        a->op1 = SPF_IR_WERT_UNGÜLTIG;
                        a->dezimal_wert = erg_d;
                        konst[a->ziel] = (OPT_konst_wert_t){ .bekannt = 1, .art = SPF_IR_OP_KONST_DEZIMAL, .typ = nach, .d = erg_d };
                        runde_geändert = true;
                        gesamt_geändert = true;
                        if (stat != NULL) stat->konstanten_gefaltet += 1;
                    }
                    else if (nach == SPF_IR_TYP_BOOL)
                    {
                        g64 erg_b = 0;
                        if (konst[a->op1].art == SPF_IR_OP_KONST_DEZIMAL)
                        {
                            erg_b = konst[a->op1].d != 0.0 ? 1 : 0;
                        }
                        else if (konst[a->op1].art == SPF_IR_OP_KONST_GANZ || konst[a->op1].art == SPF_IR_OP_KONST_BOOL)
                        {
                            erg_b = konst[a->op1].g != 0 ? 1 : 0;
                        }
                        else
                        {
                            continue;
                        }
                        a->op = SPF_IR_OP_KONST_BOOL;
                        a->op1 = SPF_IR_WERT_UNGÜLTIG;
                        a->ganz_wert = erg_b;
                        konst[a->ziel] = (OPT_konst_wert_t){ .bekannt = 1, .art = SPF_IR_OP_KONST_BOOL, .typ = SPF_IR_TYP_BOOL, .g = erg_b };
                        runde_geändert = true;
                        gesamt_geändert = true;
                        if (stat != NULL) stat->konstanten_gefaltet += 1;
                    }
                    else if (spf_ir_typ_ist_ganzzahl(nach))
                    {
                        g64 basis = 0;
                        if (konst[a->op1].art == SPF_IR_OP_KONST_DEZIMAL)
                        {
                            d64 d = konst[a->op1].d;
                            if (!(d >= -9223372036854775808.0 && d < 9223372036854775808.0))
                            {
                                continue;
                            }
                            basis = (g64)d;
                        }
                        else if (konst[a->op1].art == SPF_IR_OP_KONST_GANZ || konst[a->op1].art == SPF_IR_OP_KONST_BOOL)
                        {
                            basis = konst[a->op1].g;
                        }
                        else
                        {
                            continue;
                        }
                        g64 erg_g = spf_ir_ganz_kürzen(basis, nach);
                        a->op = SPF_IR_OP_KONST_GANZ;
                        a->op1 = SPF_IR_WERT_UNGÜLTIG;
                        a->ganz_wert = erg_g;
                        konst[a->ziel] = (OPT_konst_wert_t){ .bekannt = 1, .art = SPF_IR_OP_KONST_GANZ, .typ = nach, .g = erg_g };
                        runde_geändert = true;
                        gesamt_geändert = true;
                        if (stat != NULL) stat->konstanten_gefaltet += 1;
                    }
                }
                else if (hat_k1 && hat_k2)
                {
                    if (a->op == SPF_IR_OP_ADD || a->op == SPF_IR_OP_SUB || a->op == SPF_IR_OP_MUL ||
                        a->op == SPF_IR_OP_ADD_UMBRUCH || a->op == SPF_IR_OP_SUB_UMBRUCH || a->op == SPF_IR_OP_MUL_UMBRUCH)
                    {
                        if (spf_ir_typ_ist_dezimal(a->typ) &&
                            konst[a->op1].art == SPF_IR_OP_KONST_DEZIMAL &&
                            konst[a->op2].art == SPF_IR_OP_KONST_DEZIMAL)
                        {
                            d64 v1 = konst[a->op1].d, v2 = konst[a->op2].d;
                            d64 erg_d = (a->op == SPF_IR_OP_ADD) ? (v1 + v2)
                                      : (a->op == SPF_IR_OP_SUB) ? (v1 - v2) : (v1 * v2);
                            if (a->typ == SPF_IR_TYP_D32) erg_d = (d64)(d32)erg_d;
                            a->op = SPF_IR_OP_KONST_DEZIMAL;
                            a->op1 = SPF_IR_WERT_UNGÜLTIG;
                            a->op2 = SPF_IR_WERT_UNGÜLTIG;
                            a->dezimal_wert = erg_d;
                            konst[a->ziel] = (OPT_konst_wert_t){ .bekannt = 1, .art = SPF_IR_OP_KONST_DEZIMAL, .typ = a->typ, .d = erg_d };
                            runde_geändert = true;
                            gesamt_geändert = true;
                            if (stat != NULL) stat->konstanten_gefaltet += 1;
                        }
                        else if (spf_ir_typ_ist_ganzzahl(a->typ) &&
                                 konst[a->op1].art == SPF_IR_OP_KONST_GANZ &&
                                 konst[a->op2].art == SPF_IR_OP_KONST_GANZ)
                        {
                            g64 erg_g = 0;
                            if (opt_konst_ganz_rechnen(a->op, a->typ, konst[a->op1].g, konst[a->op2].g, prüfe_überlauf, &erg_g))
                            {
                                a->op = SPF_IR_OP_KONST_GANZ;
                                a->op1 = SPF_IR_WERT_UNGÜLTIG;
                                a->op2 = SPF_IR_WERT_UNGÜLTIG;
                                a->ganz_wert = erg_g;
                                konst[a->ziel] = (OPT_konst_wert_t){ .bekannt = 1, .art = SPF_IR_OP_KONST_GANZ, .typ = a->typ, .g = erg_g };
                                runde_geändert = true;
                                gesamt_geändert = true;
                                if (stat != NULL) stat->konstanten_gefaltet += 1;
                            }
                        }
                    }
                    else if (a->op == SPF_IR_OP_DIV || a->op == SPF_IR_OP_MOD)
                    {
                        if (a->op == SPF_IR_OP_DIV && spf_ir_typ_ist_dezimal(a->typ) &&
                            konst[a->op1].art == SPF_IR_OP_KONST_DEZIMAL &&
                            konst[a->op2].art == SPF_IR_OP_KONST_DEZIMAL &&
                            konst[a->op2].d != 0.0)
                        {
                            d64 erg_d = konst[a->op1].d / konst[a->op2].d;
                            if (a->typ == SPF_IR_TYP_D32) erg_d = (d64)(d32)erg_d;
                            a->op = SPF_IR_OP_KONST_DEZIMAL;
                            a->op1 = SPF_IR_WERT_UNGÜLTIG;
                            a->op2 = SPF_IR_WERT_UNGÜLTIG;
                            a->dezimal_wert = erg_d;
                            konst[a->ziel] = (OPT_konst_wert_t){ .bekannt = 1, .art = SPF_IR_OP_KONST_DEZIMAL, .typ = a->typ, .d = erg_d };
                            runde_geändert = true;
                            gesamt_geändert = true;
                            if (stat != NULL) stat->konstanten_gefaltet += 1;
                        }
                        else if (spf_ir_typ_ist_ganzzahl(a->typ) &&
                                 konst[a->op1].art == SPF_IR_OP_KONST_GANZ &&
                                 konst[a->op2].art == SPF_IR_OP_KONST_GANZ &&
                                 konst[a->op2].g != 0)
                        {
                            g64 erg_g = 0;
                            if (spf_ir_typ_ist_vorzeichenlos(a->typ))
                            {
                                n64 u1 = (n64)konst[a->op1].g, u2 = (n64)konst[a->op2].g;
                                erg_g = spf_ir_ganz_kürzen((g64)(a->op == SPF_IR_OP_DIV ? (u1 / u2) : (u1 % u2)), a->typ);
                            }
                            else
                            {
                                erg_g = spf_ir_ganz_teilen(
                                    konst[a->op1].g, konst[a->op2].g, a->op == SPF_IR_OP_MOD, a->typ);
                            }
                            a->op = SPF_IR_OP_KONST_GANZ;
                            a->op1 = SPF_IR_WERT_UNGÜLTIG;
                            a->op2 = SPF_IR_WERT_UNGÜLTIG;
                            a->ganz_wert = erg_g;
                            konst[a->ziel] = (OPT_konst_wert_t){ .bekannt = 1, .art = SPF_IR_OP_KONST_GANZ, .typ = a->typ, .g = erg_g };
                            runde_geändert = true;
                            gesamt_geändert = true;
                            if (stat != NULL) stat->konstanten_gefaltet += 1;
                        }
                    }
                    else if ((a->op == SPF_IR_OP_BIT_UND || a->op == SPF_IR_OP_BIT_ODER ||
                              a->op == SPF_IR_OP_BIT_XOR || a->op == SPF_IR_OP_SCHIEBEN_LINKS ||
                              a->op == SPF_IR_OP_SCHIEBEN_RECHTS) &&
                             spf_ir_typ_ist_ganzzahl(a->typ) &&
                             konst[a->op1].art == SPF_IR_OP_KONST_GANZ &&
                             konst[a->op2].art == SPF_IR_OP_KONST_GANZ)
                    {
                        n64 u1 = (n64)konst[a->op1].g;
                        n64 u2 = (n64)konst[a->op2].g;
                        g64 erg_g = 0;
                        if (a->op == SPF_IR_OP_BIT_UND) erg_g = spf_ir_ganz_kürzen((g64)(u1 & u2), a->typ);
                        else if (a->op == SPF_IR_OP_BIT_ODER) erg_g = spf_ir_ganz_kürzen((g64)(u1 | u2), a->typ);
                        else if (a->op == SPF_IR_OP_BIT_XOR) erg_g = spf_ir_ganz_kürzen((g64)(u1 ^ u2), a->typ);
                        else if (a->op == SPF_IR_OP_SCHIEBEN_LINKS && u2 < 64) erg_g = spf_ir_ganz_kürzen((g64)(u1 << u2), a->typ);
                        else if (a->op == SPF_IR_OP_SCHIEBEN_RECHTS && u2 < 64)
                        {
                            erg_g = spf_ir_typ_ist_vorzeichenlos(a->typ)
                                ? spf_ir_ganz_kürzen((g64)(u1 >> u2), a->typ)
                                : spf_ir_ganz_kürzen(konst[a->op1].g >> u2, a->typ);
                        }
                        else
                        {
                            continue;
                        }
                        a->op = SPF_IR_OP_KONST_GANZ;
                        a->op1 = SPF_IR_WERT_UNGÜLTIG;
                        a->op2 = SPF_IR_WERT_UNGÜLTIG;
                        a->ganz_wert = erg_g;
                        konst[a->ziel] = (OPT_konst_wert_t){ .bekannt = 1, .art = SPF_IR_OP_KONST_GANZ, .typ = a->typ, .g = erg_g };
                        runde_geändert = true;
                        gesamt_geändert = true;
                        if (stat != NULL) stat->konstanten_gefaltet += 1;
                    }
                    else if (a->op >= SPF_IR_OP_GLEICH && a->op <= SPF_IR_OP_GRÖSSER_GLEICH)
                    {
                        w32 erg_b = false;
                        w32 gefaltet = false;
                        SPF_ir_typ_e vtyp = konst[a->op1].typ;

                        if (konst[a->op1].art == SPF_IR_OP_KONST_DEZIMAL &&
                            konst[a->op2].art == SPF_IR_OP_KONST_DEZIMAL)
                        {
                            d64 d1 = konst[a->op1].d, d2 = konst[a->op2].d;
                            if (a->op == SPF_IR_OP_GLEICH) erg_b = (d1 == d2);
                            else if (a->op == SPF_IR_OP_UNGLEICH) erg_b = (d1 != d2);
                            else if (a->op == SPF_IR_OP_KLEINER) erg_b = (d1 < d2);
                            else if (a->op == SPF_IR_OP_KLEINER_GLEICH) erg_b = (d1 <= d2);
                            else if (a->op == SPF_IR_OP_GRÖSSER) erg_b = (d1 > d2);
                            else if (a->op == SPF_IR_OP_GRÖSSER_GLEICH) erg_b = (d1 >= d2);
                            gefaltet = true;
                        }
                        else if ((konst[a->op1].art == SPF_IR_OP_KONST_GANZ || konst[a->op1].art == SPF_IR_OP_KONST_BOOL) &&
                                 (konst[a->op2].art == SPF_IR_OP_KONST_GANZ || konst[a->op2].art == SPF_IR_OP_KONST_BOOL))
                        {
                            if (spf_ir_typ_ist_vorzeichenlos(vtyp))
                            {
                                n64 u1 = (n64)konst[a->op1].g, u2 = (n64)konst[a->op2].g;
                                if (a->op == SPF_IR_OP_GLEICH) erg_b = (u1 == u2);
                                else if (a->op == SPF_IR_OP_UNGLEICH) erg_b = (u1 != u2);
                                else if (a->op == SPF_IR_OP_KLEINER) erg_b = (u1 < u2);
                                else if (a->op == SPF_IR_OP_KLEINER_GLEICH) erg_b = (u1 <= u2);
                                else if (a->op == SPF_IR_OP_GRÖSSER) erg_b = (u1 > u2);
                                else if (a->op == SPF_IR_OP_GRÖSSER_GLEICH) erg_b = (u1 >= u2);
                            }
                            else
                            {
                                g64 s1 = konst[a->op1].g, s2 = konst[a->op2].g;
                                if (a->op == SPF_IR_OP_GLEICH) erg_b = (s1 == s2);
                                else if (a->op == SPF_IR_OP_UNGLEICH) erg_b = (s1 != s2);
                                else if (a->op == SPF_IR_OP_KLEINER) erg_b = (s1 < s2);
                                else if (a->op == SPF_IR_OP_KLEINER_GLEICH) erg_b = (s1 <= s2);
                                else if (a->op == SPF_IR_OP_GRÖSSER) erg_b = (s1 > s2);
                                else if (a->op == SPF_IR_OP_GRÖSSER_GLEICH) erg_b = (s1 >= s2);
                            }
                            gefaltet = true;
                        }

                        if (gefaltet)
                        {
                            a->op = SPF_IR_OP_KONST_BOOL;
                            a->op1 = SPF_IR_WERT_UNGÜLTIG;
                            a->op2 = SPF_IR_WERT_UNGÜLTIG;
                            a->ganz_wert = erg_b ? 1 : 0;
                            konst[a->ziel] = (OPT_konst_wert_t){ .bekannt = 1, .art = SPF_IR_OP_KONST_BOOL, .typ = SPF_IR_TYP_BOOL, .g = erg_b ? 1 : 0 };
                            runde_geändert = true;
                            gesamt_geändert = true;
                            if (stat != NULL) stat->konstanten_gefaltet += 1;
                        }
                    }
                }
            }
        }

        // Alle Ersatz-Eintraege global durchsetzen
        w32 hat_ersatz = false;
        for (g32 i = 0; i < wert_anz; ++i)
        {
            if (ersatz[i] != SPF_IR_WERT_UNGÜLTIG && ersatz[i] != i)
            {
                hat_ersatz = true;
                break;
            }
        }
        if (hat_ersatz)
        {
            opt_routine_alle_operanden_ersetzen(r, ersatz, wert_anz);
        }

        if (runde_geändert)
        {
            spf_ir_cfg_neu_aufbauen(speicher, r);
        }
        else
        {
            break;
        }
    }

    return gesamt_geändert;
}

// --- Pass: Dead Code Elimination (DCE) ---

static w32
opt_anweisung_ist_rein(const SPF_ir_anweisung_t* a, w32 prüfe_überlauf)
{
    switch (a->op)
    {
        case SPF_IR_OP_KONST_GANZ:
        case SPF_IR_OP_KONST_DEZIMAL:
        case SPF_IR_OP_KONST_BOOL:
        case SPF_IR_OP_KONST_TEXT:
        case SPF_IR_OP_KONST_NICHTS:
        case SPF_IR_OP_PARAMETER:
        case SPF_IR_OP_KOPIE:
        case SPF_IR_OP_WANDELN:
        case SPF_IR_OP_ADD_UMBRUCH:
        case SPF_IR_OP_SUB_UMBRUCH:
        case SPF_IR_OP_MUL_UMBRUCH:
        case SPF_IR_OP_GLEICH:
        case SPF_IR_OP_UNGLEICH:
        case SPF_IR_OP_KLEINER:
        case SPF_IR_OP_KLEINER_GLEICH:
        case SPF_IR_OP_GRÖSSER:
        case SPF_IR_OP_GRÖSSER_GLEICH:
        case SPF_IR_OP_NICHT:
        case SPF_IR_OP_BIT_NICHT:
        case SPF_IR_OP_BIT_UND:
        case SPF_IR_OP_BIT_ODER:
        case SPF_IR_OP_BIT_XOR:
        case SPF_IR_OP_SCHIEBEN_LINKS:
        case SPF_IR_OP_SCHIEBEN_RECHTS:
        case SPF_IR_OP_ALLOKA:
        case SPF_IR_OP_GLOBAL_ADRESSE:
        case SPF_IR_OP_VTABLE_ADRESSE:
        case SPF_IR_OP_ROUTINE_ADRESSE:
        case SPF_IR_OP_RÜCKRUF_ADRESSE:
        case SPF_IR_OP_ADRESSE_VERSATZ:
        case SPF_IR_OP_ADRESSE_INDEX:
        case SPF_IR_OP_UMGEBUNG_LADEN:
        case SPF_IR_OP_KONST_BÜNDEL:
        case SPF_IR_OP_BÜNDEL_ALLE:
        case SPF_IR_OP_BÜNDEL_BAHN_LESEN:
        case SPF_IR_OP_BÜNDEL_BAHN_SETZEN:
        case SPF_IR_OP_BÜNDEL_WÄHLEN:
        case SPF_IR_OP_BÜNDEL_BITS:
        case SPF_IR_OP_BÜNDEL_ORDNEN:
        case SPF_IR_OP_BÜNDEL_RECHNEN:
        case SPF_IR_OP_BÜNDEL_FÜGEN:
        case SPF_IR_OP_BÜNDEL_HÄLFTE:
        case SPF_IR_OP_PROZESSOR_KANN:
            return true;

        case SPF_IR_OP_ADD:
        case SPF_IR_OP_SUB:
        case SPF_IR_OP_MUL:
        case SPF_IR_OP_NEG:
            return !prüfe_überlauf || spf_ir_typ_ist_dezimal(spf_ir_typ_bahn(a->typ));

        default:
            return false;
    }
}

// Darf entfallen, wenn niemand den Wert braucht. Ein Laden über einen ungültigen Zeiger stürzt nur in den geprüften
// Modi verlässlich ab, darum bleibt es dort. Nicht zu verwechseln mit »rein«: Zwei gleiche LADEN können Verschiedenes liefern
static w32
opt_anweisung_ist_entbehrlich(const SPF_ir_anweisung_t* a, w32 geprüft)
{
    return (a->op == SPF_IR_OP_LADEN && !geprüft) || opt_anweisung_ist_rein(a, geprüft);
}

w32
spf_opt_routine_toter_code(
    BIS_speicher_t* speicher,
    BIS_speicher_t* arbeit,
    SPF_ir_routine_t* r,
    SPF_sicherheits_modus_e modus,
    SPF_opt_statistik_t* stat)
{
    if (speicher == NULL || r == NULL || r->nächste_wert_id <= 0)
    {
        return false;
    }

    w32 prüfe_überlauf = (modus == SPF_SICHERHEIT_DEBUG || modus == SPF_SICHERHEIT_RELEASE_SICHER);
    g32 wert_anz = r->nächste_wert_id;
    g32* nutzungen = (g32*)arbeit->Anfordern(arbeit, (g64)wert_anz * (g64)sizeof(g32));

    w32 gesamt_geändert = false;

    for (g32 runde = 0; runde < 32; ++runde)
    {
        w32 runde_geändert = false;
        memset(nutzungen, 0, (size_t)wert_anz * sizeof(g32));

        n64 b_anz = bis_sf_anzahl(&r->blöcke);
        for (n64 bi = 0; bi < b_anz; ++bi)
        {
            SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
            n64 a_anz = bis_sf_anzahl(&b->anweisungen);
            for (n64 ai = 0; ai < a_anz; ++ai)
            {
                SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
                if (a->op1 >= 0 && a->op1 < wert_anz) nutzungen[a->op1] += 1;
                if (a->op2 >= 0 && a->op2 < wert_anz) nutzungen[a->op2] += 1;

                if (a->arg_anzahl > 0 && a->arg_start >= 0)
                {
                    for (g32 k = 0; k < a->arg_anzahl; ++k)
                    {
                        g32 av = bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + k));
                        if (av >= 0 && av < wert_anz)
                        {
                            // Selbst-Schleife eines Block-Parameters zaehlt nicht als echte Nutzung
                            w32 selbst = false;
                            if (a->op == SPF_IR_OP_SPRUNG || a->op == SPF_IR_OP_VERZWEIGUNG)
                            {
                                SPF_ir_block_t* zb = bis_sf_element(&r->blöcke, (n64)a->block_dann);
                                if ((n64)k < bis_sf_anzahl(&zb->parameter) && bis_sf_wert(&zb->parameter, (n64)k) == av)
                                {
                                    selbst = true;
                                }
                            }
                            if (!selbst) nutzungen[av] += 1;
                        }
                    }
                }
                if (a->op == SPF_IR_OP_VERZWEIGUNG && a->sonst_arg_anzahl > 0 && a->sonst_arg_start >= 0)
                {
                    SPF_ir_block_t* sb = bis_sf_element(&r->blöcke, (n64)a->block_sonst);
                    for (g32 k = 0; k < a->sonst_arg_anzahl; ++k)
                    {
                        g32 av = bis_sf_wert(&r->aufruf_argumente, (n64)(a->sonst_arg_start + k));
                        if (av >= 0 && av < wert_anz)
                        {
                            w32 selbst = ((n64)k < bis_sf_anzahl(&sb->parameter) && bis_sf_wert(&sb->parameter, (n64)k) == av);
                            if (!selbst) nutzungen[av] += 1;
                        }
                    }
                }
            }
        }

        // 1. Tote reine Anweisungen entfernen
        for (n64 bi = 0; bi < b_anz; ++bi)
        {
            SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
            n64 a_anz = bis_sf_anzahl(&b->anweisungen);
            w32 block_hat_tote = false;
            for (n64 ai = 0; ai < a_anz; ++ai)
            {
                SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
                if (a->ziel >= 0 && a->ziel < wert_anz && nutzungen[a->ziel] == 0 &&
                    opt_anweisung_ist_entbehrlich(a, prüfe_überlauf))
                {
                    block_hat_tote = true;
                    break;
                }
            }

            if (block_hat_tote)
            {
                n64 bleibt = 0;
                for (n64 ai = 0; ai < a_anz; ++ai)
                {
                    SPF_ir_anweisung_t a = bis_sf_wert(&b->anweisungen, ai);
                    if (a.ziel >= 0 && a.ziel < wert_anz && nutzungen[a.ziel] == 0 &&
                        opt_anweisung_ist_entbehrlich(&a, prüfe_überlauf))
                    {
                        runde_geändert = true;
                        gesamt_geändert = true;
                        if (stat != NULL) stat->tote_anweisungen_entfernt += 1;
                        continue;
                    }
                    *bis_sf_element(&b->anweisungen, bleibt++) = a;
                }
                opt_anweisungen_kürzen(b, bleibt);
            }
        }

        // 2. Ungenutzte Block-Parameter entfernen (und passende Argumente an allen Vorgaengern kuerzen)
        for (n64 bi = 1; bi < b_anz; ++bi)
        {
            SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
            n64 bp_anz = bis_sf_anzahl(&b->parameter);
            if (bp_anz == 0)
            {
                continue;
            }

            w32 hat_tote_params = false;
            for (n64 pi = 0; pi < bp_anz; ++pi)
            {
                g32 pid = bis_sf_wert(&b->parameter, pi);
                if (pid >= 0 && pid < wert_anz && nutzungen[pid] == 0)
                {
                    hat_tote_params = true;
                    break;
                }
            }
            if (!hat_tote_params)
            {
                continue;
            }

            n8* behalten = (n8*)arbeit->Anfordern(arbeit, (g64)bp_anz);
            BIS_SegmentFeld(g32) neu_params = {0};
            bis_sf_init(&neu_params);
            for (n64 pi = 0; pi < bp_anz; ++pi)
            {
                g32 pid = bis_sf_wert(&b->parameter, pi);
                if (pid >= 0 && pid < wert_anz && nutzungen[pid] == 0)
                {
                    behalten[pi] = 0;
                    runde_geändert = true;
                    gesamt_geändert = true;
                    if (stat != NULL) stat->tote_block_parameter_entfernt += 1;
                }
                else
                {
                    behalten[pi] = 1;
                    bis_sf_hinzufügen(speicher, &neu_params, pid);
                }
            }
            b->parameter.basis = neu_params.basis;

            // Alle Kanten auf Block `bi` anpassen
            for (n64 qi = 0; qi < b_anz; ++qi)
            {
                SPF_ir_block_t* qb = bis_sf_element(&r->blöcke, qi);
                n64 qa_anz = bis_sf_anzahl(&qb->anweisungen);
                if (qa_anz == 0) continue;
                SPF_ir_anweisung_t* term = bis_sf_element(&qb->anweisungen, qa_anz - 1);

                if ((term->op == SPF_IR_OP_SPRUNG || term->op == SPF_IR_OP_VERZWEIGUNG) &&
                    term->block_dann == (g32)bi && term->arg_anzahl == (g32)bp_anz)
                {
                    g32 alt_start = term->arg_start;
                    g32 neu_start = (g32)bis_sf_anzahl(&r->aufruf_argumente);
                    g32 neu_anz = 0;
                    for (n64 pi = 0; pi < bp_anz; ++pi)
                    {
                        if (behalten[pi])
                        {
                            bis_sf_hinzufügen(speicher, &r->aufruf_argumente,
                                bis_sf_wert(&r->aufruf_argumente, (n64)(alt_start + (g32)pi)));
                            neu_anz += 1;
                        }
                    }
                    term->arg_start = neu_anz > 0 ? neu_start : 0;
                    term->arg_anzahl = neu_anz;
                }

                if (term->op == SPF_IR_OP_VERZWEIGUNG &&
                    term->block_sonst == (g32)bi && term->sonst_arg_anzahl == (g32)bp_anz)
                {
                    g32 alt_start = term->sonst_arg_start;
                    g32 neu_start = (g32)bis_sf_anzahl(&r->aufruf_argumente);
                    g32 neu_anz = 0;
                    for (n64 pi = 0; pi < bp_anz; ++pi)
                    {
                        if (behalten[pi])
                        {
                            bis_sf_hinzufügen(speicher, &r->aufruf_argumente,
                                bis_sf_wert(&r->aufruf_argumente, (n64)(alt_start + (g32)pi)));
                            neu_anz += 1;
                        }
                    }
                    term->sonst_arg_start = neu_anz > 0 ? neu_start : 0;
                    term->sonst_arg_anzahl = neu_anz;
                }
            }
        }

        if (!runde_geändert)
        {
            break;
        }
    }

    return gesamt_geändert;
}

// --- Werte neu nummerieren ---

typedef struct OPT_nummern_t
{
    SPF_ir_routine_t* r;
    BIS_speicher_t* arbeit;
    g32* neu;                   // [alte Werte] neue Nummer oder UNGÜLTIG
    BIS_SegmentFeld(SPF_ir_typ_e) typen;
    BIS_SegmentFeld(g32) argumente;
} OPT_nummern_t;

static g32
opt_nummer_vergeben(OPT_nummern_t* n, g32 wert)
{
    n->neu[wert] = (g32)bis_sf_anzahl(&n->typen);
    bis_sf_hinzufügen(n->arbeit, &n->typen, bis_sf_wert(&n->r->wert_typen, (n64)wert));
    return n->neu[wert];
}

static g32
opt_argumente_umnummerieren(OPT_nummern_t* n, g32 start, g32 anzahl)
{
    g32 erg = (g32)bis_sf_anzahl(&n->argumente);
    for (g32 i = 0; i < anzahl; ++i)
    {
        bis_sf_hinzufügen(n->arbeit, &n->argumente, n->neu[bis_sf_wert(&n->r->aufruf_argumente, (n64)(start + i))]);
    }
    return erg;
}

// Einbetten und Zerlegen lassen viele Nummern ohne Wert zurück. Für jede legt die VM ein Register an, und jede Tabelle
// der Backends und der Aufrufer, die diese Routine einbetten, hätte einen leeren Platz dafür
static void
opt_werte_verdichten(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* r)
{
    OPT_nummern_t n = {
        .r = r,
        .arbeit = arbeit,
        .neu = arbeit->Anfordern(arbeit, (g64)(r->nächste_wert_id + 1) * (g64)sizeof(g32)),
    };
    for (g32 i = 0; i < r->nächste_wert_id; ++i)
    {
        n.neu[i] = SPF_IR_WERT_UNGÜLTIG;
    }
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        for (n64 pi = 0; pi < bis_sf_anzahl(&b->parameter); ++pi)
        {
            bis_sf_wert(&b->parameter, pi) = opt_nummer_vergeben(&n, bis_sf_wert(&b->parameter, pi));
        }
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            a->ziel = a->ziel >= 0 ? opt_nummer_vergeben(&n, a->ziel) : a->ziel;
        }
    }
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            a->op1 = a->op1 >= 0 ? n.neu[a->op1] : a->op1;
            a->op2 = a->op2 >= 0 ? n.neu[a->op2] : a->op2;
            a->arg_start = opt_argumente_umnummerieren(&n, a->arg_start, a->arg_anzahl);
            a->sonst_arg_start = opt_argumente_umnummerieren(&n, a->sonst_arg_start, a->sonst_arg_anzahl);
        }
    }
    for (n64 vi = 0; vi < bis_sf_anzahl(&r->variablen); ++vi)
    {
        SPF_ir_variable_t* v = bis_sf_element(&r->variablen, vi);
        v->adresse = v->adresse >= 0 ? n.neu[v->adresse] : v->adresse;
    }

    bis_sf_leeren(&r->wert_typen);
    for (n64 i = 0; i < bis_sf_anzahl(&n.typen); ++i)
    {
        bis_sf_hinzufügen(speicher, &r->wert_typen, bis_sf_wert(&n.typen, i));
    }
    bis_sf_leeren(&r->aufruf_argumente);
    for (n64 i = 0; i < bis_sf_anzahl(&n.argumente); ++i)
    {
        bis_sf_hinzufügen(speicher, &r->aufruf_argumente, bis_sf_wert(&n.argumente, i));
    }
    r->nächste_wert_id = (g32)bis_sf_anzahl(&n.typen);
}

#include "spf/opt_zerlegen.c"
#include "spf/opt_werte.c"
#include "spf/opt_wählen.c"

// --- Pass: Funktions-Inlining ---

enum
{
    EIN_MAX_JE_ROUTINE = 16,        // so viele Aufrufe ersetzt eine Routine
    EIN_MAX_BEFEHLE = 40,
    EIN_MAX_BEFEHLE_EINMALIG = 80,  // wird nur an einer Stelle gerufen
    EIN_MAX_BEFEHLE_KLEIN = 12,
    EIN_MAX_BEFEHLE_KLEIN_EINMALIG = 32,
    EIN_MAX_PLATZ = 512,            // Bytes an Plätzen der Gerufenen; der Aufrufer nullt sie schon beim Eintritt
    EIN_MAX_PLATZ_JE_ROUTINE = 2048,
    EIN_RUFT_KAUM_EIN = 3 * EIN_MAX_BEFEHLE_EINMALIG, // ab hier wartet kein Aufrufer mehr auf die fertige Routine
};

static g32
opt_routine_anweisungen_zählen(const SPF_ir_routine_t* r)
{
    g32 summe = 0;
    n64 b_anz = bis_sf_anzahl(&r->blöcke);
    for (n64 i = 0; i < b_anz; ++i)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, i);
        summe += (g32)bis_sf_anzahl(&b->anweisungen);
    }
    return summe;
}

// Bytes der Plätze, die beim Einbetten zum Aufrufer wandern; -1: Die Routine lässt sich nicht einbetten
static g64
opt_routine_einbettbare_plätze(BIS_speicher_t* arbeit, const SPF_ir_routine_t* r)
{
    g64 bytes = 0;
    const n8* in_schleife = NULL;
    n64 b_anz = bis_sf_anzahl(&r->blöcke);
    for (n64 bi = 0; bi < b_anz; ++bi)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        n64 a_anz = bis_sf_anzahl(&b->anweisungen);
        for (n64 ai = 0; ai < a_anz; ++ai)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            if (a->op == SPF_IR_OP_UMGEBUNG_SETZEN ||
                (a->op == SPF_IR_OP_AUFRUF && a->ganz_wert == (g64)r->id))
            {
                return -1;
            }
            if (a->op == SPF_IR_OP_ALLOKA)
            {
                if (bi != 0 && in_schleife == NULL)
                {
                    in_schleife = opt_blöcke_in_schleifen(arbeit, r);
                }
                // In einer Schleife der Gerufenen bekäme jede Runde neuen Speicher
                if ((bi != 0 && in_schleife[bi]) || a->ganz_wert <= 0 || a->ganz_wert > EIN_MAX_PLATZ - bytes)
                {
                    return -1;
                }
                bytes += a->ganz_wert;
            }
        }
    }
    return b_anz > 0 ? bytes : -1;
}

static g32
opt_rückgabestellen_zählen(const SPF_ir_routine_t* r)
{
    g32 anzahl = 0;
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        const SPF_ir_anweisung_t* schluss = bis_sf_letztes(&b->anweisungen);
        anzahl += schluss != NULL && schluss->op == SPF_IR_OP_RÜCKGABE ? 1 : 0;
    }
    return anzahl;
}

typedef struct OPT_klon_t
{
    BIS_speicher_t* speicher;
    BIS_speicher_t* arbeit;
    SPF_ir_modul_t* modul;
    SPF_ir_routine_t* aufrufer;
    const SPF_ir_routine_t* ziel;
    SPF_ir_anweisung_t aufruf;
    w32 in_schleife;            // der Aufruf kann mehrmals laufen
    OPT_anweisungen_t* plätze;  // ALLOKA, die in den Einstieg des Aufrufers gehören; dort werden sie nur einmal genullt
    g32* argumente;             // [aufruf.arg_anzahl]
    g32* wert_karte;            // [Werte der Gerufenen]
    g32* block_karte;           // [Blöcke der Gerufenen] NULL: Sie hat nur einen, und er geht im Block des Aufrufs auf
    // Für ein Profil: Benachbarte Anweisungen haben meist dieselbe Rufstelle, dann reicht ein Eintrag
    g32 rufstelle_innen;
    g32 rufstelle_neu;
} OPT_klon_t;

// Kopiert Argumente der Gerufenen zu denen des Aufrufers
static g32
opt_argumente_klonen(OPT_klon_t* k, g32 start, g32 anzahl)
{
    g32 erg = (g32)bis_sf_anzahl(&k->aufrufer->aufruf_argumente);
    for (g32 i = 0; i < anzahl; ++i)
    {
        g32 alt = bis_sf_wert(&k->ziel->aufruf_argumente, (n64)(start + i));
        bis_sf_hinzufügen(k->speicher, &k->aufrufer->aufruf_argumente, k->wert_karte[alt]);
    }
    return erg;
}

// Hängt die Anweisung der Gerufenen an `nach` an, mit den Werten und Blöcken des Aufrufers. Keine RÜCKGABE
static void
opt_anweisung_klonen(OPT_klon_t* k, BIS_speicher_t* speicher, OPT_anweisungen_t* nach, SPF_ir_anweisung_t a)
{
    if (a.op == SPF_IR_OP_PROZESSOR_KANN)
    {
        a.ganz_hoch = 0; // der Aufrufer hat schon geprüft
    }
    if (a.ort.quelle == 0 && a.op >= SPF_IR_OP_ATOMAR_LADEN && a.op <= SPF_IR_OP_ATOMAR_TAUSCHEN_WENN)
    {
        a.ort = k->aufruf.ort; // für die Suche nach Datenrennen: Der Rumpf von `#eingebaut` hat keinen Quelltext
    }
    if (k->modul->profil)
    {
        // 0: Diese Anweisung hat der Optimierer erzeugt, sie gehört zu der davor
        if (a.rufstelle > 0 && a.rufstelle != k->rufstelle_innen)
        {
            k->rufstelle_innen = a.rufstelle;
            k->rufstelle_neu = spf_ir_rufstelle_einbetten(k->speicher, k->modul, a.rufstelle, k->aufruf.rufstelle);
        }
        a.rufstelle = k->rufstelle_neu;
    }
    else if (a.op == SPF_IR_OP_AUFRUF || a.op == SPF_IR_OP_AUFRUF_INDIREKT || a.op == SPF_IR_OP_STAPELVERLAUF ||
        a.panik_routine > 0)
    {
        a.rufstelle = spf_ir_rufstelle_einbetten(k->speicher, k->modul, a.rufstelle, k->aufruf.rufstelle);
    }

    if (a.op == SPF_IR_OP_PARAMETER && a.ganz_wert >= 0 && a.ganz_wert < k->aufruf.arg_anzahl)
    {
        a.op = SPF_IR_OP_KOPIE;
        a.ziel = k->wert_karte[a.ziel];
        a.op1 = k->argumente[a.ganz_wert];
        a.op2 = SPF_IR_WERT_UNGÜLTIG;
        a.ganz_wert = 0;
        bis_sf_hinzufügen(speicher, nach, a);
        return;
    }

    if (a.ziel != SPF_IR_WERT_UNGÜLTIG) a.ziel = k->wert_karte[a.ziel];
    if (a.op1 != SPF_IR_WERT_UNGÜLTIG)  a.op1 = k->wert_karte[a.op1];
    if (a.op2 != SPF_IR_WERT_UNGÜLTIG)  a.op2 = k->wert_karte[a.op2];
    if (a.arg_anzahl > 0)
    {
        a.arg_start = opt_argumente_klonen(k, a.arg_start, a.arg_anzahl);
    }
    switch (a.op)
    {
        case SPF_IR_OP_ALLOKA:
            bis_sf_hinzufügen(k->arbeit, k->plätze, a);
            if (!k->in_schleife)
            {
                return;
            }
            a.op = SPF_IR_OP_NULLEN;
            a.typ = SPF_IR_TYP_EINHEIT;
            a.op1 = a.ziel;
            a.ziel = SPF_IR_WERT_UNGÜLTIG;
            break;
        case SPF_IR_OP_VERZWEIGUNG:
            if (a.sonst_arg_anzahl > 0)
            {
                a.sonst_arg_start = opt_argumente_klonen(k, a.sonst_arg_start, a.sonst_arg_anzahl);
            }
            a.block_dann = k->block_karte[a.block_dann];
            a.block_sonst = k->block_karte[a.block_sonst];
            break;
        case SPF_IR_OP_SPRUNG:
            a.block_dann = k->block_karte[a.block_dann];
            break;
        default:
            break;
    }
    bis_sf_hinzufügen(speicher, nach, a);
}

// Schreibt den Rest des Blocks hinter dem Aufruf; `ergebnisse` sind die Rückgaben der Gerufenen
static void
opt_rest_nach_aufruf(
    OPT_klon_t* k,
    BIS_speicher_t* speicher,
    OPT_anweisungen_t* nach,
    const SPF_ir_block_t* b,
    n64 aufruf_idx,
    const g32* ergebnisse,
    g32 ergebnis_anz)
{
    SPF_ir_anweisung_t kopie = {
        .op = SPF_IR_OP_KOPIE,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
    };
    if (ergebnis_anz >= 1 && k->aufruf.ziel != SPF_IR_WERT_UNGÜLTIG)
    {
        kopie.typ = bis_sf_wert(&k->aufrufer->wert_typen, (n64)k->aufruf.ziel);
        kopie.ziel = k->aufruf.ziel;
        kopie.op1 = ergebnisse[0];
        kopie.ort = k->aufruf.ort;
        bis_sf_hinzufügen(speicher, nach, kopie);
    }

    // Bis zum nächsten Aufruf liest ERGEBNIS die Rückgaben des eingebetteten; davor kann ein KOPIEREN der ersten
    // Rückgabe stehen (Schablone als Wert).
    w32 gehört_zum_aufruf = true;
    for (n64 ai = aufruf_idx + 1; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
    {
        SPF_ir_anweisung_t a = bis_sf_wert(&b->anweisungen, ai);
        gehört_zum_aufruf = gehört_zum_aufruf && a.op != SPF_IR_OP_AUFRUF && a.op != SPF_IR_OP_AUFRUF_INDIREKT;
        if (gehört_zum_aufruf && a.op == SPF_IR_OP_ERGEBNIS && a.ganz_wert >= 0 && a.ganz_wert < ergebnis_anz)
        {
            kopie.typ = bis_sf_wert(&k->aufrufer->wert_typen, (n64)a.ziel);
            kopie.ziel = a.ziel;
            kopie.op1 = ergebnisse[a.ganz_wert];
            kopie.ort = a.ort;
            a = kopie;
        }
        bis_sf_hinzufügen(speicher, nach, a);
    }
}

enum
{
    EIN_MAX_ERGEBNISSE = 16,
};

typedef struct OPT_ergebnisplatz_t
{
    g32 wert;   // ALLOKA im Aufrufer; UNGÜLTIG: keiner nötig
    g64 bytes;
} OPT_ergebnisplatz_t;

static g32
opt_rückgabe_wert(const SPF_ir_routine_t* r, const SPF_ir_anweisung_t* a, g32 nummer)
{
    return a->arg_anzahl > nummer ? bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + nummer)) : a->op1;
}

// Wie groß ist der Verbund, den alle RÜCKGABEN als Ergebnis `nummer` liefern? 0: Es ist keiner, oder jemand liefert einen
// Platz, den die Routine nicht selbst angelegt hat
static g64
opt_ergebnis_bytes(OPT_klon_t* k, g32 nummer)
{
    const SPF_ir_routine_t* r = k->ziel;
    g64* größen = k->arbeit->Anfordern(k->arbeit, ((g64)r->nächste_wert_id + 1) * (g64)sizeof(g64));
    memset(größen, 0, ((size_t)r->nächste_wert_id + 1) * sizeof(g64));
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            if (a->op == SPF_IR_OP_ALLOKA && a->ziel >= 0)
            {
                größen[a->ziel] = a->ganz_wert;
            }
        }
    }
    g64 bytes = 0;
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        const SPF_ir_anweisung_t* a = bis_sf_anzahl(&b->anweisungen) > 0 ? bis_sf_letztes(&b->anweisungen) : NULL;
        if (a == NULL || a->op != SPF_IR_OP_RÜCKGABE)
        {
            continue;
        }
        g32 wert = opt_rückgabe_wert(r, a, nummer);
        g64 hier = wert >= 0 ? größen[wert] : 0;
        if (hier <= 0 || (bytes > 0 && hier != bytes))
        {
            return 0;
        }
        bytes = hier;
    }
    return bytes;
}

// Mehrere Stellen liefern einen Verbund: Sie schreiben alle in denselben Platz. Sonst flössen ihre Adressen hinter dem
// Aufruf zusammen, und spf_opt_routine_zerlegen könnte keinen der Plätze auflösen
static void
opt_ergebnisplätze_anlegen(OPT_klon_t* k, OPT_ergebnisplatz_t* plätze, g32 anzahl)
{
    w32 nötig = opt_rückgabestellen_zählen(k->ziel) > 1;
    for (g32 i = 0; i < anzahl; ++i)
    {
        g64 bytes = !nötig ? 0 : bis_sf_anzahl(&k->ziel->rückgabe_typen) > 1 ? opt_ergebnis_bytes(k, i) : k->ziel->rückgabe_bytes;
        plätze[i] = (OPT_ergebnisplatz_t){ .wert = SPF_IR_WERT_UNGÜLTIG, .bytes = bytes };
        if (bytes <= 0)
        {
            continue;
        }
        SPF_ir_anweisung_t platz = {
            .op = SPF_IR_OP_ALLOKA,
            .typ = SPF_IR_TYP_ZEIGER,
            .ziel = spf_ir_wert_neu(k->speicher, k->aufrufer, SPF_IR_TYP_ZEIGER),
            .op1 = SPF_IR_WERT_UNGÜLTIG,
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ganz_wert = bytes,
            .rufstelle = k->aufruf.rufstelle,
            .ort = k->aufruf.ort,
        };
        bis_sf_hinzufügen(k->arbeit, k->plätze, platz);
        plätze[i].wert = platz.ziel;
    }
}

static SPF_ir_anweisung_t
opt_sprung(g32 nach, SPF_ir_ort_t ort)
{
    return (SPF_ir_anweisung_t){
        .op = SPF_IR_OP_SPRUNG,
        .typ = SPF_IR_TYP_EINHEIT,
        .ziel = SPF_IR_WERT_UNGÜLTIG,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .block_dann = nach,
        .block_sonst = SPF_IR_BLOCK_UNGÜLTIG,
        .ort = ort,
    };
}

// Was die RÜCKGABE `a` der Gerufenen liefert, in Werten des Aufrufers
static void
opt_rückgaben_lesen(const OPT_klon_t* k, const SPF_ir_anweisung_t* a, g32* ergebnisse, g32 anzahl)
{
    for (g32 i = 0; i < anzahl; ++i)
    {
        ergebnisse[i] = k->wert_karte[opt_rückgabe_wert(k->ziel, a, i)];
    }
}

// Ersetzt den Aufruf `aufruf_idx` in Block `block_id`. Vorgänger und Nachfolger stimmen danach nicht mehr
static void
opt_aufruf_einbetten(OPT_klon_t* k, g32 block_id, n64 aufruf_idx)
{
    BIS_speicher_t* speicher = k->speicher;
    BIS_speicher_t* arbeit = k->arbeit;
    SPF_ir_routine_t* aufrufer = k->aufrufer;
    const SPF_ir_routine_t* ziel = k->ziel;
    SPF_ir_block_t* b = bis_sf_element(&aufrufer->blöcke, (n64)block_id);
    k->aufruf = bis_sf_wert(&b->anweisungen, aufruf_idx);
    aufrufer->liest_standardwirt = aufrufer->liest_standardwirt || ziel->liest_standardwirt;

    // Vor dem Klonen sichern: Das Feld der Argumente wächst dabei
    k->argumente = arbeit->Anfordern(arbeit, (g64)(k->aufruf.arg_anzahl + 1) * (g64)sizeof(g32));
    for (g32 i = 0; i < k->aufruf.arg_anzahl; ++i)
    {
        k->argumente[i] = bis_sf_wert(&aufrufer->aufruf_argumente, (n64)(k->aufruf.arg_start + i));
    }
    g32 z_wert_anz = ziel->nächste_wert_id;
    k->wert_karte = arbeit->Anfordern(arbeit, (g64)(z_wert_anz + 1) * (g64)sizeof(g32));
    for (g32 w = 0; w < z_wert_anz; ++w)
    {
        k->wert_karte[w] = spf_ir_wert_neu(speicher, aufrufer, bis_sf_wert(&ziel->wert_typen, (n64)w));
    }

    n64 rtypen_anz = bis_sf_anzahl(&ziel->rückgabe_typen);
    g32 ergebnis_anz = rtypen_anz > EIN_MAX_ERGEBNISSE ? EIN_MAX_ERGEBNISSE
        : rtypen_anz > 1 ? (g32)rtypen_anz
        : ziel->rückgabe_typ != SPF_IR_TYP_EINHEIT ? 1 : 0;
    g32 ergebnisse[EIN_MAX_ERGEBNISSE];

    // Nur ein Block: Er passt an die Stelle des Aufrufs, und der Ablauf ändert sich nicht
    n64 z_block_anz = bis_sf_anzahl(&ziel->blöcke);
    const SPF_ir_block_t* z_einstieg = bis_sf_element(&ziel->blöcke, 0);
    n64 z_anw_anz = bis_sf_anzahl(&z_einstieg->anweisungen);
    if (z_block_anz == 1 && bis_sf_wert(&z_einstieg->anweisungen, z_anw_anz - 1).op == SPF_IR_OP_RÜCKGABE)
    {
        OPT_anweisungen_t neu = {0};
        for (n64 ai = 0; ai + 1 < z_anw_anz; ++ai)
        {
            opt_anweisung_klonen(k, arbeit, &neu, bis_sf_wert(&z_einstieg->anweisungen, ai));
        }
        opt_rückgaben_lesen(k, bis_sf_element(&z_einstieg->anweisungen, z_anw_anz - 1), ergebnisse, ergebnis_anz);
        opt_rest_nach_aufruf(k, arbeit, &neu, b, aufruf_idx, ergebnisse, ergebnis_anz);
        opt_anweisungen_kürzen(b, aufruf_idx);
        for (n64 ai = 0; ai < bis_sf_anzahl(&neu); ++ai)
        {
            bis_sf_hinzufügen(speicher, &b->anweisungen, bis_sf_wert(&neu, ai));
        }
        return;
    }

    // Sonst geht es nach der Gerufenen in einem eigenen Block weiter, der ihre Rückgaben als Parameter bekommt
    g32 nach_block_id = spf_ir_block_hinzufügen(speicher, aufrufer, bis_text("inline_nach"))->id;
    for (g32 i = 0; i < ergebnis_anz; ++i)
    {
        SPF_ir_typ_e typ = rtypen_anz > 1 ? bis_sf_wert(&ziel->rückgabe_typen, (n64)i) : ziel->rückgabe_typ;
        ergebnisse[i] = spf_ir_block_parameter_hinzufügen(speicher, aufrufer, nach_block_id, typ);
    }
    SPF_ir_block_t* nach_block = bis_sf_element(&aufrufer->blöcke, (n64)nach_block_id);
    opt_rest_nach_aufruf(k, speicher, (OPT_anweisungen_t*)&nach_block->anweisungen, b, aufruf_idx, ergebnisse, ergebnis_anz);
    nach_block->abgeschlossen = b->abgeschlossen;

    k->block_karte = arbeit->Anfordern(arbeit, (g64)z_block_anz * (g64)sizeof(g32));
    for (n64 bi = 0; bi < z_block_anz; ++bi)
    {
        k->block_karte[bi] = spf_ir_block_hinzufügen(speicher, aufrufer, bis_text("inline"))->id;
    }
    OPT_ergebnisplatz_t plätze[EIN_MAX_ERGEBNISSE];
    opt_ergebnisplätze_anlegen(k, plätze, ergebnis_anz);

    for (n64 bi = 0; bi < z_block_anz; ++bi)
    {
        const SPF_ir_block_t* qb = bis_sf_element(&ziel->blöcke, bi);
        SPF_ir_block_t* zb = bis_sf_element(&aufrufer->blöcke, (n64)k->block_karte[bi]);
        OPT_anweisungen_t* nach = (OPT_anweisungen_t*)&zb->anweisungen;
        for (n64 pi = 0; pi < bis_sf_anzahl(&qb->parameter); ++pi)
        {
            bis_sf_hinzufügen(speicher, &zb->parameter, k->wert_karte[bis_sf_wert(&qb->parameter, pi)]);
        }
        for (n64 ai = 0; ai < bis_sf_anzahl(&qb->anweisungen); ++ai)
        {
            SPF_ir_anweisung_t a = bis_sf_wert(&qb->anweisungen, ai);
            if (a.op != SPF_IR_OP_RÜCKGABE)
            {
                opt_anweisung_klonen(k, speicher, nach, a);
                continue;
            }
            g32 geliefert[EIN_MAX_ERGEBNISSE];
            opt_rückgaben_lesen(k, &a, geliefert, ergebnis_anz);
            for (g32 i = 0; i < ergebnis_anz; ++i)
            {
                if (plätze[i].wert == SPF_IR_WERT_UNGÜLTIG)
                {
                    continue;
                }
                SPF_ir_anweisung_t kopieren = {
                    .op = SPF_IR_OP_KOPIEREN,
                    .typ = SPF_IR_TYP_EINHEIT,
                    .ziel = SPF_IR_WERT_UNGÜLTIG,
                    .op1 = plätze[i].wert,
                    .op2 = geliefert[i],
                    .ganz_wert = plätze[i].bytes,
                    .rufstelle = k->aufruf.rufstelle,
                    .ort = a.ort,
                };
                bis_sf_hinzufügen(speicher, nach, kopieren);
                geliefert[i] = plätze[i].wert;
            }
            SPF_ir_anweisung_t sprung = opt_sprung(nach_block_id, a.ort);
            sprung.arg_start = (g32)bis_sf_anzahl(&aufrufer->aufruf_argumente);
            sprung.arg_anzahl = ergebnis_anz;
            for (g32 i = 0; i < ergebnis_anz; ++i)
            {
                bis_sf_hinzufügen(speicher, &aufrufer->aufruf_argumente, geliefert[i]);
            }
            bis_sf_hinzufügen(speicher, nach, sprung);
        }
        zb->abgeschlossen = true;
    }

    // Der Block des Aufrufs endet nun mit dem Sprung in die Gerufene
    b = bis_sf_element(&aufrufer->blöcke, (n64)block_id);
    opt_anweisungen_kürzen(b, aufruf_idx);
    bis_sf_hinzufügen(speicher, &b->anweisungen, opt_sprung(k->block_karte[0], k->aufruf.ort));
    b->abgeschlossen = true;
}

// In welcher Reihenfolge die Routinen an der Reihe sind: Gerufene vor ihren Aufrufern, damit diese die fertige, schon
// bereinigte Fassung einbetten. Routinen derselben Ebene rufen einander nicht und lassen sich zugleich bereinigen
typedef struct OPT_rufordnung_t
{
    g32* reihenfolge;   // [Routinen] nach Ebene, darin nach Nummer
    g32* ebenen_ab;     // [ebenen + 1] Anfang in `reihenfolge`
    g32 ebenen;
    g32* gruppe;        // [Routinen] gleiche Nummer: Die Routinen rufen sich gegenseitig
    g32* aufrufe;       // [Routinen] so oft wird sie gerufen
} OPT_rufordnung_t;

static OPT_rufordnung_t
opt_rufordnung_erstellen(BIS_speicher_t* speicher, SPF_ir_modul_t* modul)
{
    g32 rout_anz = (g32)bis_sf_anzahl(&modul->routinen);
    g64 bytes = (g64)(rout_anz + 1) * (g64)sizeof(g32);
    OPT_rufordnung_t o = {
        .reihenfolge = speicher->Anfordern(speicher, bytes),
        .ebenen_ab = speicher->Anfordern(speicher, bytes),
        .gruppe = speicher->Anfordern(speicher, bytes),
        .aufrufe = speicher->Anfordern(speicher, bytes),
    };
    memset(o.aufrufe, 0, (size_t)bytes);

    g32* kanten_ab = speicher->Anfordern(speicher, bytes);
    w32* wartet = speicher->Anfordern(speicher, bytes);
    for (g32 ri = 0; ri < rout_anz; ++ri)
    {
        g32 größe = opt_routine_anweisungen_zählen(bis_sf_element(&modul->routinen, (n64)ri));
        wartet[ri] = größe > 0 && größe < EIN_RUFT_KAUM_EIN;
    }
    BIS_SegmentFeld(g32) ziele = {0};
    for (g32 ri = 0; ri < rout_anz; ++ri)
    {
        const SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, (n64)ri);
        kanten_ab[ri] = (g32)bis_sf_anzahl(&ziele);
        for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
        {
            const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
            for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
            {
                const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
                if (a->op != SPF_IR_OP_AUFRUF || a->ganz_wert < 0 || a->ganz_wert >= rout_anz)
                {
                    continue;
                }
                o.aufrufe[a->ganz_wert] += 1;
                if (wartet[a->ganz_wert])
                {
                    bis_sf_hinzufügen(speicher, &ziele, (g32)a->ganz_wert);
                }
            }
        }
    }
    g32 kanten_anz = (g32)bis_sf_anzahl(&ziele);
    kanten_ab[rout_anz] = kanten_anz;
    g32* kanten = speicher->Anfordern(speicher, (g64)(kanten_anz + 1) * (g64)sizeof(g32));
    for (g32 i = 0; i < kanten_anz; ++i)
    {
        kanten[i] = bis_sf_wert(&ziele, (n64)i);
    }
    opt_gruppen_suchen(speicher, kanten_ab, kanten, rout_anz, o.gruppe);

    // Nach Gruppen aufsteigend: Alle Gerufenen außerhalb der eigenen Gruppe haben ihre Ebene dann schon
    g32* nach_gruppe = speicher->Anfordern(speicher, bytes);
    g32* anfang = speicher->Anfordern(speicher, bytes);
    g32* ebene = speicher->Anfordern(speicher, bytes); // [Gruppen]
    memset(anfang, 0, (size_t)bytes);
    memset(ebene, 0, (size_t)bytes);
    for (g32 ri = 0; ri < rout_anz; ++ri)
    {
        anfang[o.gruppe[ri] + 1] += 1;
    }
    for (g32 i = 0; i < rout_anz; ++i)
    {
        anfang[i + 1] += anfang[i];
    }
    for (g32 ri = 0; ri < rout_anz; ++ri)
    {
        nach_gruppe[anfang[o.gruppe[ri]]++] = ri;
    }
    for (g32 i = 0; i < rout_anz; ++i)
    {
        g32 ri = nach_gruppe[i];
        g32 eigene = o.gruppe[ri];
        for (g32 k = kanten_ab[ri]; k < kanten_ab[ri + 1]; ++k)
        {
            g32 andere = o.gruppe[kanten[k]];
            if (andere != eigene && ebene[andere] >= ebene[eigene])
            {
                ebene[eigene] = ebene[andere] + 1;
            }
        }
        o.ebenen = ebene[eigene] + 1 > o.ebenen ? ebene[eigene] + 1 : o.ebenen;
    }

    memset(o.ebenen_ab, 0, (size_t)bytes);
    for (g32 ri = 0; ri < rout_anz; ++ri)
    {
        o.ebenen_ab[ebene[o.gruppe[ri]] + 1] += 1;
    }
    for (g32 i = 0; i < o.ebenen; ++i)
    {
        o.ebenen_ab[i + 1] += o.ebenen_ab[i];
        anfang[i] = o.ebenen_ab[i];
    }
    for (g32 ri = 0; ri < rout_anz; ++ri)
    {
        o.reihenfolge[anfang[ebene[o.gruppe[ri]]]++] = ri;
    }
    return o;
}

// Was über eine Gerufene zu wissen ist, damit es nicht an jeder Rufstelle neu gesucht wird
typedef struct OPT_gerufene_t
{
    w32 bekannt;        // false auch, sobald sich die Routine geändert hat
    w32 einbettbar;
    g32 größe;
    g64 plätze;
} OPT_gerufene_t;

typedef struct OPT_einbetten_t
{
    BIS_speicher_t* speicher;
    BIS_speicher_t* arbeit;
    SPF_ir_modul_t* modul;
    OPT_rufordnung_t ordnung;
    OPT_gerufene_t* gerufene; // [Routinen]
    g32 max_befehle;
    g32 max_befehle_einmalig;
    w32 fasern;
} OPT_einbetten_t;

static const OPT_gerufene_t*
opt_gerufene_ansehen(OPT_einbetten_t* e, g32 id)
{
    OPT_gerufene_t* g = &e->gerufene[id];
    if (!g->bekannt)
    {
        const SPF_ir_routine_t* r = bis_sf_element(&e->modul->routinen, (n64)id);
        g->bekannt = true;
        g->größe = opt_routine_anweisungen_zählen(r);
        g->plätze = -1;
        if (g->größe > 0 && g->größe <= e->max_befehle_einmalig)
        {
            g->plätze = opt_routine_einbettbare_plätze(e->arbeit, r);
        }
        // Wo die Adresse von errno steht, wird keine Faser unterbrochen. Das soll nicht für den ganzen Aufrufer gelten
        g->einbettbar = g->plätze >= 0 && !(e->fasern && spf_ir_holt_fehlerstelle(e->modul, r));
    }
    return g;
}

// Ersetzt Aufrufe in der Routine durch die Rümpfe der Gerufenen. Liefert, wie viele
static g32
opt_routine_aufrufe_einbetten(OPT_einbetten_t* e, SPF_ir_routine_t* aufrufer)
{
    n64 rout_anz = bis_sf_anzahl(&e->modul->routinen);
    g64 platz = 0;
    g32 eingebettet = 0;
    BIS_SegmentFeld(n8) in_schleife = {0}; // [Blöcke]
    OPT_anweisungen_t plätze = {0};

    for (n64 bi = 0; bi < bis_sf_anzahl(&aufrufer->blöcke) && eingebettet < EIN_MAX_JE_ROUTINE; ++bi)
    {
        // Die Blöcke werden mehr, während sie läuft: Der Rest hinter einem ersetzten Aufruf kommt weiter hinten dran
        for (n64 ai = 0; ai < bis_sf_anzahl(&bis_sf_element(&aufrufer->blöcke, bi)->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(&bis_sf_element(&aufrufer->blöcke, bi)->anweisungen, ai);
            if (a->op != SPF_IR_OP_AUFRUF || a->ganz_wert < 0 || (n64)a->ganz_wert >= rout_anz)
            {
                continue;
            }
            g32 ziel_id = (g32)a->ganz_wert;
            if (ziel_id == e->modul->init_routine_id || e->ordnung.gruppe[ziel_id] == e->ordnung.gruppe[aufrufer->id])
            {
                continue;
            }
            const OPT_gerufene_t* g = opt_gerufene_ansehen(e, ziel_id);
            g32 max_befehle = e->ordnung.aufrufe[ziel_id] == 1 ? e->max_befehle_einmalig : e->max_befehle;
            if (!g->einbettbar || g->größe > max_befehle || platz + g->plätze > EIN_MAX_PLATZ_JE_ROUTINE)
            {
                continue;
            }
            // Ihre Befehle gibt es im Aufrufer nur, wenn er dasselbe voraussetzt
            const SPF_ir_routine_t* ziel = bis_sf_element(&e->modul->routinen, (n64)ziel_id);
            if (ziel->prozessor > aufrufer->prozessor)
            {
                continue;
            }
            if (eingebettet == 0)
            {
                spf_ir_cfg_neu_aufbauen(e->speicher, aufrufer);
                const n8* anfangs = opt_blöcke_in_schleifen(e->arbeit, aufrufer);
                for (n64 i = 0; i < bis_sf_anzahl(&aufrufer->blöcke); ++i)
                {
                    bis_sf_hinzufügen(e->arbeit, &in_schleife, anfangs[i]);
                }
            }
            w32 hier = bis_sf_wert(&in_schleife, bi) != 0;
            OPT_klon_t k = {
                .speicher = e->speicher,
                .arbeit = e->arbeit,
                .modul = e->modul,
                .aufrufer = aufrufer,
                .ziel = ziel,
                .in_schleife = hier,
                .plätze = &plätze,
            };
            opt_aufruf_einbetten(&k, (g32)bi, ai);
            platz += g->plätze;
            eingebettet += 1;
            if (bis_sf_anzahl(&in_schleife) == bis_sf_anzahl(&aufrufer->blöcke))
            {
                ai -= 1; // der Rumpf steht jetzt genau hier, auch er kann Aufrufe enthalten
                if (eingebettet == EIN_MAX_JE_ROUTINE) break;
                continue;
            }
            bis_sf_hinzufügen(e->arbeit, &in_schleife, hier); // der Rest des Blocks
            while (bis_sf_anzahl(&in_schleife) < bis_sf_anzahl(&aufrufer->blöcke))
            {
                bis_sf_hinzufügen(e->arbeit, &in_schleife, 1); // die Gerufene könnte selbst eine Schleife haben
            }
            break;
        }
    }
    if (bis_sf_anzahl(&plätze) > 0)
    {
        opt_einstieg_voranstellen(e->speicher, e->arbeit, aufrufer, &plätze);
    }
    if (eingebettet > 0)
    {
        spf_ir_cfg_neu_aufbauen(e->speicher, aufrufer);
    }
    return eingebettet;
}

// --- Pipeline-Orchestrierung mit Verifier nach jedem Pass & Event-System ---

#include "spf/opt_schleifen.c"
#include "spf/opt_bedingungen.c"
#include "spf/opt_plätze.c"

typedef enum OPT_routine_pass_e
{
    OPT_PASS_MEM2REG = 0,
    OPT_PASS_KONSTANTEN = 1,
    OPT_PASS_CFG = 2,
    OPT_PASS_DCE = 3,
    OPT_PASS_NACHBEREINIGUNG = 4,
    OPT_PASS_SCHLEIFEN = 5,
} OPT_routine_pass_e;

// Was ein Pass an einer Routine bewirkt hat, für das Ereignis »Durchlauf« (k/workbench.md)
typedef struct OPT_messung_t
{
    g32 befehle_vorher;
    g32 befehle_nachher;
    g32 faden;
    n64 dauer_ns;
    n64 ende_ns;
} OPT_messung_t;

// Die Routinen, die ein Pass bearbeitet. `nummern` NULL: alle
typedef struct OPT_auswahl_t
{
    const g32* nummern;
    g32 anzahl;
} OPT_auswahl_t;

typedef struct OPT_parallel_kontext_t
{
    BIS_speicher_t* speicher;
    BIS_speicher_t* arbeit;
    SPF_ir_modul_t* modul;
    OPT_routine_pass_e pass;
    OPT_auswahl_t auswahl;
    const n8* eingebettet;    // [Routinen] hat Aufrufe ersetzt; nur für die Nachbereinigung
    SPF_opt_statistik_t* lokale_stats;
    OPT_messung_t* messungen; // [Routinen] NULL: niemand hört zu
    SPF_schöpfer_t* schöpfer; // seine Uhr; während des Passes liest jeder Faden sie nur
} OPT_parallel_kontext_t;

static void
opt_statistik_addieren(SPF_opt_statistik_t* ziel, const SPF_opt_statistik_t* quelle)
{
    if (ziel == NULL || quelle == NULL)
    {
        return;
    }

    ziel->mem2reg_variablen += quelle->mem2reg_variablen;
    ziel->konstanten_gefaltet += quelle->konstanten_gefaltet;
    ziel->zweige_gefaltet += quelle->zweige_gefaltet;
    ziel->blöcke_entfernt += quelle->blöcke_entfernt;
    ziel->blöcke_verschmolzen += quelle->blöcke_verschmolzen;
    ziel->tote_anweisungen_entfernt += quelle->tote_anweisungen_entfernt;
    ziel->tote_block_parameter_entfernt += quelle->tote_block_parameter_entfernt;
    ziel->aufrufe_eingebettet += quelle->aufrufe_eingebettet;
    ziel->verbunde_zerlegt += quelle->verbunde_zerlegt;
    ziel->gleiche_werte += quelle->gleiche_werte;
    ziel->schleifen_umgestellt += quelle->schleifen_umgestellt;
    ziel->prüfungen_gestrichen += quelle->prüfungen_gestrichen;
    ziel->kopien_gespart += quelle->kopien_gespart;
    ziel->pässe_ausgeführt += quelle->pässe_ausgeführt;
}

enum
{
    OPT_MAX_PLATZ_RUNDEN = 3,
};

static void
opt_routine_pass_einzeln(
    BIS_speicher_t* speicher,
    BIS_speicher_t* arbeit,
    SPF_ir_modul_t* modul,
    SPF_ir_routine_t* r,
    OPT_routine_pass_e pass,
    w32 eingebettet,
    SPF_opt_statistik_t* stat)
{
    switch (pass)
    {
        case OPT_PASS_MEM2REG:
            spf_opt_routine_mem2reg(speicher, arbeit, r, stat);
            break;
        case OPT_PASS_KONSTANTEN:
            spf_opt_routine_konstanten_falten(speicher, arbeit, r, modul->sicherheits_modus, stat);
            break;
        case OPT_PASS_CFG:
            spf_opt_routine_cfg_vereinfachen(speicher, arbeit, r, stat);
            break;
        case OPT_PASS_DCE:
            spf_opt_routine_toter_code(speicher, arbeit, r, modul->sicherheits_modus, stat);
            break;
        case OPT_PASS_NACHBEREINIGUNG:
            if (eingebettet)
            {
                // Erst die Blöcke verschmelzen: Sonst kämen die Adressen der Ergebnisse als Block-Parameter an
                spf_opt_routine_cfg_vereinfachen(speicher, arbeit, r, stat);
                spf_opt_routine_konstanten_falten(speicher, arbeit, r, modul->sicherheits_modus, stat);
                // Kommt auf jedem Weg derselbe Platz an, braucht ihn niemand mehr als Parameter. Solange er noch an den
                // Kanten steht, gälte er als weitergegeben
                spf_opt_routine_toter_code(speicher, arbeit, r, modul->sicherheits_modus, stat);
            }
            if (spf_opt_routine_zerlegen(speicher, arbeit, r, stat) || eingebettet)
            {
                spf_opt_routine_mem2reg(speicher, arbeit, r, stat);
            }
            w32 zerlegt = true;
            for (g32 runde = 0; zerlegt && runde < OPT_MAX_PLATZ_RUNDEN &&
                 spf_opt_routine_plätze(speicher, arbeit, r, modul->sicherheits_modus, stat); ++runde)
            {
                // Ein gemeinsamer Platz lässt sich oft ganz in Register zerlegen, und danach lassen sich die Teile zusammenlegen
                zerlegt = spf_opt_routine_zerlegen(speicher, arbeit, r, stat);
                if (zerlegt)
                {
                    spf_opt_routine_mem2reg(speicher, arbeit, r, stat);
                }
            }
            spf_opt_routine_gleiche_werte(speicher, arbeit, r, stat);
            spf_opt_routine_konstanten_falten(speicher, arbeit, r, modul->sicherheits_modus, stat);
            spf_opt_routine_cfg_vereinfachen(speicher, arbeit, r, stat);
            spf_opt_routine_leere_plätze(arbeit, r, stat);
            spf_opt_routine_toter_code(speicher, arbeit, r, modul->sicherheits_modus, stat);
            opt_werte_verdichten(speicher, arbeit, r);
            break;
        case OPT_PASS_SCHLEIFEN:
            if (spf_opt_routine_schleifen(speicher, arbeit, r, modul->sicherheits_modus, stat))
            {
                spf_opt_routine_gleiche_werte(speicher, arbeit, r, stat);
                spf_opt_routine_konstanten_falten(speicher, arbeit, r, modul->sicherheits_modus, stat);
                spf_opt_routine_cfg_vereinfachen(speicher, arbeit, r, stat);
                spf_opt_routine_toter_code(speicher, arbeit, r, modul->sicherheits_modus, stat);
                opt_werte_verdichten(speicher, arbeit, r);
            }
            // Ohne Prüfungen lohnt sich die Suche nicht: Was sie fände, hat der Nutzer selbst geschrieben
            if ((modul->sicherheits_modus == SPF_SICHERHEIT_DEBUG || modul->sicherheits_modus == SPF_SICHERHEIT_RELEASE_SICHER) &&
                spf_opt_routine_bedingungen(speicher, arbeit, r, modul->sicherheits_modus, stat))
            {
                // Hinter einer gestrichenen Prüfung ist mehr sicher, dass es in jeder Runde läuft
                spf_opt_routine_cfg_vereinfachen(speicher, arbeit, r, stat);
                spf_opt_routine_toter_code(speicher, arbeit, r, modul->sicherheits_modus, stat);
                if (spf_opt_routine_unveränderliches(speicher, arbeit, r, modul->sicherheits_modus))
                {
                    spf_opt_routine_gleiche_werte(speicher, arbeit, r, stat);
                    spf_opt_routine_cfg_vereinfachen(speicher, arbeit, r, stat);
                    spf_opt_routine_toter_code(speicher, arbeit, r, modul->sicherheits_modus, stat);
                }
                opt_werte_verdichten(speicher, arbeit, r);
            }
            break;
    }
}

static const char*
opt_pass_name(OPT_routine_pass_e pass)
{
    switch (pass)
    {
        case OPT_PASS_MEM2REG: return "mem2reg";
        case OPT_PASS_KONSTANTEN: return "konstanten_falten";
        case OPT_PASS_CFG: return "cfg_vereinfachen";
        case OPT_PASS_DCE: return "toter_code";
        case OPT_PASS_NACHBEREINIGUNG: return "nachbereinigung";
        case OPT_PASS_SCHLEIFEN: return "schleifen";
    }
    return "";
}

static void
opt_routine_gemessen(OPT_parallel_kontext_t* ctx, g32 index, g32 faden, SPF_opt_statistik_t* stat)
{
    SPF_ir_routine_t* r = bis_sf_element(&ctx->modul->routinen, (n64)index);
    w32 eingebettet = ctx->eingebettet != NULL && ctx->eingebettet[index];
    BIS_speicher_t* arbeit = &ctx->arbeit[faden];
    arbeit->Zurücksetzen(arbeit);
    if (ctx->messungen == NULL)
    {
        opt_routine_pass_einzeln(ctx->speicher, arbeit, ctx->modul, r, ctx->pass, eingebettet, stat);
        return;
    }
    OPT_messung_t* m = &ctx->messungen[index];
    m->befehle_vorher = spf_ir_routine_befehle(r);
    m->faden = faden;
    n64 anfang = spf_schöpfer_zeit_ns(ctx->schöpfer);
    opt_routine_pass_einzeln(ctx->speicher, arbeit, ctx->modul, r, ctx->pass, eingebettet, stat);
    m->ende_ns = spf_schöpfer_zeit_ns(ctx->schöpfer);
    m->dauer_ns = m->ende_ns - anfang;
    m->befehle_nachher = spf_ir_routine_befehle(r);
}

static g32
opt_ausgewählt(const OPT_auswahl_t* auswahl, g32 i)
{
    return auswahl->nummern != NULL ? auswahl->nummern[i] : i;
}

static void
opt_routine_parallel_aufgabe(g32 aufgabe_index, g32 arbeiter_index, void* kontext)
{
    OPT_parallel_kontext_t* ctx = (OPT_parallel_kontext_t*)kontext;
    if (ctx == NULL || ctx->modul == NULL)
    {
        return;
    }
    g32 index = opt_ausgewählt(&ctx->auswahl, aufgabe_index);
    opt_routine_gemessen(ctx, index, arbeiter_index, &ctx->lokale_stats[aufgabe_index]);
}

// Erst nach dem Pass, in Routinenreihenfolge: so ist die Folge der Ereignisse unabhängig von den Fäden
static void
opt_messungen_melden(SPF_schöpfer_t* schöpfer, OPT_parallel_kontext_t* ctx, n64 rout_anz)
{
    for (n64 i = 0; i < rout_anz && ctx->messungen != NULL; ++i)
    {
        SPF_ir_routine_t* r = bis_sf_element(&ctx->modul->routinen, i);
        OPT_messung_t* m = &ctx->messungen[i];
        if (r->ist_fremd)
        {
            continue;
        }
        SPF_ereignis_t ereignis = {
            .art = SPF_EREIGNIS_ART_DURCHLAUF,
            .quelle = bis_text(""),
            .zeitstempel_ns = m->ende_ns,
            .faden = m->faden,
            .routine = {
                .name = r->name,
                .pass = bis_text((char*)opt_pass_name(ctx->pass)),
                .befehle_vorher = m->befehle_vorher,
                .befehle = m->befehle_nachher,
                .dauer_ns = m->dauer_ns,
            },
        };
        if (spf_schöpfer_ereignis_melden(schöpfer, &ereignis) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
            spf_schöpfer_ist_abgebrochen(schöpfer))
        {
            return;
        }
    }
}

static OPT_messung_t*
opt_messungen_anlegen(BIS_speicher_t* speicher, SPF_schöpfer_t* schöpfer, n64 rout_anz)
{
    if (!spf_schöpfer_hat_empfänger(schöpfer))
    {
        return NULL;
    }
    OPT_messung_t* erg = speicher->Anfordern(speicher, (g64)(rout_anz + 1) * (g64)sizeof(OPT_messung_t));
    memset(erg, 0, (size_t)(rout_anz + 1) * sizeof(OPT_messung_t));
    return erg;
}

// Führt den Pass aus `ctx` für die ausgewählten Routinen aus, nach Möglichkeit mehrere zugleich
static void
opt_auswahl_ausführen(BIS_speicher_t* speicher, SPF_schöpfer_t* schöpfer, OPT_parallel_kontext_t* ctx, SPF_opt_statistik_t* stat)
{
    g32 anzahl = ctx->auswahl.anzahl;
    if (schöpfer != NULL &&
        schöpfer->pool != NULL &&
        bis_pool_fäden_anzahl(schöpfer->pool) > 1 &&
        anzahl > 1)
    {
        SPF_opt_statistik_t* lokale_stats = (SPF_opt_statistik_t*)speicher->Anfordern(
            speicher, (g64)anzahl * (g64)sizeof(SPF_opt_statistik_t));
        if (lokale_stats != NULL)
        {
            memset(lokale_stats, 0, (size_t)anzahl * sizeof(SPF_opt_statistik_t));

            BIS_sperre_speicher_t sperre_sp;
            bis_sperre_speicher_init(&sperre_sp, speicher);
            ctx->speicher = &sperre_sp.speicher;
            ctx->lokale_stats = lokale_stats;

            bis_pool_parallel_für(schöpfer->pool, anzahl, opt_routine_parallel_aufgabe, ctx);
            bis_sperre_speicher_zerstören(&sperre_sp);
            ctx->speicher = speicher;

            for (g32 i = 0; i < anzahl; ++i)
            {
                opt_statistik_addieren(stat, &lokale_stats[i]);
            }
            return;
        }
    }

    for (g32 i = 0; i < anzahl; ++i)
    {
        opt_routine_gemessen(ctx, opt_ausgewählt(&ctx->auswahl, i), 0, stat);
    }
}

static void
opt_routinen_ausführen(
    BIS_speicher_t* speicher,
    BIS_speicher_t* arbeit,
    SPF_schöpfer_t* schöpfer,
    SPF_ir_modul_t* modul,
    OPT_routine_pass_e pass,
    SPF_opt_statistik_t* stat)
{
    n64 rout_anz = bis_sf_anzahl(&modul->routinen);
    if (rout_anz == 0)
    {
        return;
    }

    OPT_parallel_kontext_t ctx = {
        .speicher = speicher,
        .arbeit = arbeit,
        .modul = modul,
        .pass = pass,
        .auswahl = { .anzahl = (g32)rout_anz },
        .messungen = opt_messungen_anlegen(speicher, schöpfer, rout_anz),
        .schöpfer = schöpfer,
    };
    opt_auswahl_ausführen(speicher, schöpfer, &ctx, stat);
    opt_messungen_melden(schöpfer, &ctx, rout_anz);
}

static w32
opt_pass_verifizieren(
    BIS_speicher_t* speicher,
    SPF_schöpfer_t* schöpfer,
    SPF_ir_modul_t* modul,
    const char* pass_name,
    SPF_diagnostik_t* diagnostik,
    SPF_opt_statistik_t* stat)
{
    if (stat != NULL)
    {
        stat->pässe_ausgeführt += 1;
    }

    spf_schöpfer_ir_optimierung_beendet(schöpfer, bis_text("<ir>"), modul, bis_text((char*)pass_name), diagnostik);
    return spf_ir_modul_prüfen(speicher, modul, diagnostik);
}

void
spf_opt_variablen_abgleichen(BIS_speicher_t* speicher, SPF_ir_modul_t* modul)
{
    for (n64 ri = 0; ri < bis_sf_anzahl(&modul->routinen); ++ri)
    {
        SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, ri);
        n64 anzahl = bis_sf_anzahl(&r->variablen);
        if (anzahl == 0 || r->nächste_wert_id <= 0)
        {
            continue;
        }
        n8* vorhanden = speicher->Anfordern(speicher, (g64)r->nächste_wert_id);
        memset(vorhanden, 0, (size_t)r->nächste_wert_id);
        for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
        {
            SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
            for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
            {
                const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
                if (a->ziel != SPF_IR_WERT_UNGÜLTIG)
                {
                    vorhanden[a->ziel] = 1;
                }
            }
        }
        for (n64 vi = 0; vi < anzahl; ++vi)
        {
            SPF_ir_variable_t* v = bis_sf_element(&r->variablen, vi);
            if (v->adresse != SPF_IR_WERT_UNGÜLTIG && !vorhanden[v->adresse])
            {
                v->adresse = SPF_IR_WERT_UNGÜLTIG;
            }
        }
    }
}

static w32
opt_durchläufe_ausführen(
    BIS_speicher_t* speicher,
    BIS_speicher_t* arbeit, // einer je Faden
    SPF_schöpfer_t* schöpfer,
    SPF_ir_modul_t* modul,
    SPF_opt_stufe_e stufe,
    SPF_diagnostik_t* diagnostik,
    SPF_opt_statistik_t* stat_erg)
{
    if (speicher == NULL || modul == NULL)
    {
        return false;
    }

    SPF_opt_statistik_t lokal_stat = {0};
    SPF_opt_statistik_t* stat = stat_erg != NULL ? stat_erg : &lokal_stat;
    if (stat_erg != NULL)
    {
        memset(stat_erg, 0, sizeof(SPF_opt_statistik_t));
    }

    // Eingangs-Verifier
    if (!spf_ir_modul_prüfen(speicher, modul, diagnostik))
    {
        return false;
    }

    if (stufe == SPF_OPT_STUFE_O0)
    {
        return true;
    }

    // 1. Mem2Reg (Block-Parameter-SSA, pro Routine parallelisierbar)
    if (spf_schöpfer_ir_optimierung_begonnen(schöpfer, bis_text("<ir>"), modul, bis_text("mem2reg"), diagnostik) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
        spf_schöpfer_ist_abgebrochen(schöpfer))
    {
        return false;
    }
    opt_routinen_ausführen(speicher, arbeit, schöpfer, modul, OPT_PASS_MEM2REG, stat);
    if (!opt_pass_verifizieren(speicher, schöpfer, modul, "mem2reg", diagnostik, stat))
    {
        return false;
    }

    // 2. Constant Folding & Copy Propagation (pro Routine parallelisierbar)
    if (spf_schöpfer_ir_optimierung_begonnen(schöpfer, bis_text("<ir>"), modul, bis_text("konstanten_falten"), diagnostik) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
        spf_schöpfer_ist_abgebrochen(schöpfer))
    {
        return false;
    }
    opt_routinen_ausführen(speicher, arbeit, schöpfer, modul, OPT_PASS_KONSTANTEN, stat);
    if (!opt_pass_verifizieren(speicher, schöpfer, modul, "konstanten_falten", diagnostik, stat))
    {
        return false;
    }

    // 3. CFG-Vereinfachung (pro Routine parallelisierbar)
    if (spf_schöpfer_ir_optimierung_begonnen(schöpfer, bis_text("<ir>"), modul, bis_text("cfg_vereinfachen"), diagnostik) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
        spf_schöpfer_ist_abgebrochen(schöpfer))
    {
        return false;
    }
    opt_routinen_ausführen(speicher, arbeit, schöpfer, modul, OPT_PASS_CFG, stat);
    if (!opt_pass_verifizieren(speicher, schöpfer, modul, "cfg_vereinfachen", diagnostik, stat))
    {
        return false;
    }

    // 4. Dead Code Elimination (DCE, pro Routine parallelisierbar)
    if (spf_schöpfer_ir_optimierung_begonnen(schöpfer, bis_text("<ir>"), modul, bis_text("toter_code"), diagnostik) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
        spf_schöpfer_ist_abgebrochen(schöpfer))
    {
        return false;
    }
    opt_routinen_ausführen(speicher, arbeit, schöpfer, modul, OPT_PASS_DCE, stat);
    if (!opt_pass_verifizieren(speicher, schöpfer, modul, "toter_code", diagnostik, stat))
    {
        return false;
    }

    // 5. Inlining und Nachbereinigung (bei -O2 und -Os), Ebene für Ebene von den Gerufenen zu den Aufrufern.
    // Eingebettet wird der Reihe nach, bereinigt parallel. Nach außen sind es zwei Durchläufe nacheinander
    if (stufe == SPF_OPT_STUFE_O2 || stufe == SPF_OPT_STUFE_OS)
    {
        if (spf_schöpfer_ir_optimierung_begonnen(schöpfer, bis_text("<ir>"), modul, bis_text("einbetten"), diagnostik) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
            spf_schöpfer_ist_abgebrochen(schöpfer))
        {
            return false;
        }
        n64 rout_anz = bis_sf_anzahl(&modul->routinen);
        w32 klein = stufe == SPF_OPT_STUFE_OS;
        OPT_einbetten_t ein = {
            .speicher = speicher,
            .arbeit = &arbeit[0],
            .modul = modul,
            .ordnung = opt_rufordnung_erstellen(speicher, modul),
            .gerufene = speicher->Anfordern(speicher, (g64)(rout_anz + 1) * (g64)sizeof(OPT_gerufene_t)),
            .max_befehle = klein ? EIN_MAX_BEFEHLE_KLEIN : EIN_MAX_BEFEHLE,
            .max_befehle_einmalig = klein ? EIN_MAX_BEFEHLE_KLEIN_EINMALIG : EIN_MAX_BEFEHLE_EINMALIG,
            .fasern = spf_ir_startet_fasern(modul),
        };
        const OPT_rufordnung_t* ordnung = &ein.ordnung;
        n8* eingebettet = speicher->Anfordern(speicher, (g64)rout_anz + 1);
        memset(eingebettet, 0, (size_t)rout_anz + 1);
        OPT_parallel_kontext_t ctx = {
            .speicher = speicher,
        .arbeit = arbeit,
            .modul = modul,
            .pass = OPT_PASS_NACHBEREINIGUNG,
            .eingebettet = eingebettet,
            .messungen = opt_messungen_anlegen(speicher, schöpfer, rout_anz),
            .schöpfer = schöpfer,
        };
        w32 messen = ctx.messungen != NULL;
        // Einbetten arbeitet am ganzen Modul: ein Durchlauf ohne Routinennamen
        SPF_ereignis_t ereignis = {
            .art = SPF_EREIGNIS_ART_DURCHLAUF,
            .quelle = bis_text(""),
            .routine = { .name = bis_text(""), .pass = bis_text("einbetten") },
        };
        for (g32 e = 0; e < ordnung->ebenen; ++e)
        {
            ctx.auswahl = (OPT_auswahl_t){
                .nummern = &ordnung->reihenfolge[ordnung->ebenen_ab[e]],
                .anzahl = ordnung->ebenen_ab[e + 1] - ordnung->ebenen_ab[e],
            };
            n64 anfang = messen ? spf_schöpfer_zeit_ns(schöpfer) : 0;
            for (g32 i = 0; i < ctx.auswahl.anzahl; ++i)
            {
                SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, (n64)ctx.auswahl.nummern[i]);
                ereignis.routine.befehle_vorher += messen ? spf_ir_routine_befehle(r) : 0;
                arbeit[0].Zurücksetzen(&arbeit[0]);
                g32 anzahl = opt_routine_aufrufe_einbetten(&ein, r);
                ereignis.routine.befehle += messen ? spf_ir_routine_befehle(r) : 0;
                eingebettet[ctx.auswahl.nummern[i]] = anzahl > 0;
                stat->aufrufe_eingebettet += anzahl;
            }
            ereignis.routine.dauer_ns += messen ? spf_schöpfer_zeit_ns(schöpfer) - anfang : 0;
            opt_auswahl_ausführen(speicher, schöpfer, &ctx, stat);
            for (g32 i = 0; i < ctx.auswahl.anzahl; ++i)
            {
                ein.gerufene[ctx.auswahl.nummern[i]].bekannt = false;
            }
            if (spf_schöpfer_ist_abgebrochen(schöpfer))
            {
                return false;
            }
        }
        if (messen)
        {
            spf_schöpfer_ereignis_melden(schöpfer, &ereignis);
        }
        // Geprüft wird erst unten: Die Nachbereinigung ist hier auch schon fertig
        stat->pässe_ausgeführt += 1;
        spf_schöpfer_ir_optimierung_beendet(schöpfer, bis_text("<ir>"), modul, bis_text("einbetten"), diagnostik);
        if (spf_schöpfer_ir_optimierung_begonnen(schöpfer, bis_text("<ir>"), modul, bis_text("nachbereinigung"), diagnostik) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
            spf_schöpfer_ist_abgebrochen(schöpfer))
        {
            return false;
        }
        opt_messungen_melden(schöpfer, &ctx, rout_anz);
        if (!opt_pass_verifizieren(speicher, schöpfer, modul, "nachbereinigung", diagnostik, stat))
        {
            return false;
        }
    }

    // 6. Schleifen, erst wenn alles eingebettet ist. Die Bedingung steht danach doppelt da, darum nicht bei -Os
    if (stufe == SPF_OPT_STUFE_O2)
    {
        if (spf_schöpfer_ir_optimierung_begonnen(schöpfer, bis_text("<ir>"), modul, bis_text("schleifen"), diagnostik) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
            spf_schöpfer_ist_abgebrochen(schöpfer))
        {
            return false;
        }
        opt_routinen_ausführen(speicher, arbeit, schöpfer, modul, OPT_PASS_SCHLEIFEN, stat);
        if (!opt_pass_verifizieren(speicher, schöpfer, modul, "schleifen", diagnostik, stat))
        {
            return false;
        }
    }

    spf_opt_variablen_abgleichen(speicher, modul);
    return true;
}

w32
spf_opt_modul_ausführen(
    BIS_speicher_t* speicher,
    SPF_schöpfer_t* schöpfer,
    SPF_ir_modul_t* modul,
    SPF_opt_stufe_e stufe,
    SPF_diagnostik_t* diagnostik,
    SPF_opt_statistik_t* stat_erg)
{
    if (speicher == NULL || modul == NULL)
    {
        return false;
    }
    g32 fäden = schöpfer != NULL && schöpfer->pool != NULL ? bis_pool_fäden_anzahl(schöpfer->pool) : 1;
    BIS_speicher_t* arbeit = speicher->Anfordern(speicher, (g64)(fäden + 1) * (g64)sizeof(BIS_speicher_t));
    for (g32 i = 0; i <= fäden; ++i)
    {
        arbeit[i] = bis_speicher_scratch_erstellen(BIS_SPEICHER_BLOCK_START_GRÖSSE);
    }
    w32 erg = opt_durchläufe_ausführen(speicher, arbeit, schöpfer, modul, stufe, diagnostik, stat_erg);
    for (g32 i = 0; i <= fäden; ++i)
    {
        bis_speicher_scratch_zerstören(&arbeit[i]);
    }
    return erg;
}
