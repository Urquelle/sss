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

// Rückt an Ort und Stelle zusammen: ein Block belegt fast 1 KiB, eine Kopie bliebe bis zum Ende in der Arena
static void
opt_blöcke_kompaktieren(BIS_speicher_t* speicher, SPF_ir_routine_t* r, const n8* behalten)
{
    n64 b_anz = bis_sf_anzahl(&r->blöcke);
    g32* alt_zu_neu = (g32*)speicher->Anfordern(speicher, (g64)(b_anz > 0 ? b_anz : 1) * (g64)sizeof(g32));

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
spf_opt_routine_cfg_vereinfachen(BIS_speicher_t* speicher, SPF_ir_routine_t* r, SPF_opt_statistik_t* stat)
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
        n8* erreichbar = (n8*)speicher->Anfordern(speicher, (g64)b_anz);
        g32* warteschlange = (g32*)speicher->Anfordern(speicher, (g64)b_anz * (g64)sizeof(g32));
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
            opt_blöcke_kompaktieren(speicher, r, erreichbar);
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
        n8* behalten = (n8*)speicher->Anfordern(speicher, (g64)(b_anz > 0 ? b_anz : 1));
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
            opt_blöcke_kompaktieren(speicher, r, behalten);
        }
    }

    return geändert;
}

// --- Pass: Mem2Reg (Dominator-Baum, Dominanzgrenze, Block-Parameter & SSA-Umbenennung) ---

typedef BIS_SegmentFeld(g32) OPT_g32_feld_t;

typedef struct OPT_mem2reg_kontext_t OPT_mem2reg_kontext_t;
struct OPT_mem2reg_kontext_t
{
    BIS_speicher_t* speicher;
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
opt_mem2reg_dfs_rpo(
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
            opt_mem2reg_dfs_rpo(r, succ, besucht, postorder, po_anz);
        }
    }
    postorder[(*po_anz)++] = b;
}

static g32
opt_mem2reg_dom_schnitt(const g32* idom, const g32* rpo_pos, g32 b1, g32 b2)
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

static void
opt_mem2reg_umbenennen(OPT_mem2reg_kontext_t* ktx, g32 b_id)
{
    SPF_ir_routine_t* r = ktx->r;
    SPF_ir_block_t* b = bis_sf_element(&r->blöcke, (n64)b_id);

    g32* gepusht = (g32*)ktx->speicher->Anfordern(ktx->speicher, (g64)ktx->prom_anz * (g64)sizeof(g32));

    // 1. Block-Parameter dieses Blocks auf die jeweiligen Variablen-Stapel legen
    for (g32 v = 0; v < ktx->prom_anz; ++v)
    {
        g32 pid = ktx->block_param_matrix[b_id * ktx->prom_anz + v];
        if (pid != SPF_IR_WERT_UNGÜLTIG)
        {
            bis_sf_hinzufügen(ktx->speicher, &ktx->stapel[v], pid);
            gepusht[v] += 1;
        }
    }

    // 2. Anweisungen umbenennen und befoerderte ALLOKA / LADEN / SPEICHERN / NULLEN entfernen
    BIS_SegmentFeld(SPF_ir_anweisung_t) neu_anw = {0};
    bis_sf_init(&neu_anw);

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
            bis_sf_hinzufügen(ktx->speicher, &ktx->stapel[v], a.op2);
            gepusht[v] += 1;
            continue;
        }

        if (a.op == SPF_IR_OP_NULLEN && a.op1 >= 0 && a.op1 < ktx->wert_anz &&
            ktx->alloka_zu_var[a.op1] >= 0)
        {
            g32 v = ktx->alloka_zu_var[a.op1];
            g32 null_id = bis_sf_wert(&ktx->stapel[v], 0);
            bis_sf_hinzufügen(ktx->speicher, &ktx->stapel[v], null_id);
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

        bis_sf_hinzufügen(ktx->speicher, &neu_anw, a);
    }

    b->anweisungen.basis = neu_anw.basis;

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
spf_opt_routine_mem2reg(BIS_speicher_t* speicher, SPF_ir_routine_t* r, SPF_opt_statistik_t* stat)
{
    if (speicher == NULL || r == NULL || bis_sf_anzahl(&r->blöcke) == 0 || r->nächste_wert_id <= 0)
    {
        return false;
    }

    // Sicherstellen, dass alle Bloecke erreichbar sind und CFG aktuell ist
    spf_opt_routine_cfg_vereinfachen(speicher, r, stat);
    opt_plätze_vor_die_frage(speicher, r);

    g32 block_anz = (g32)bis_sf_anzahl(&r->blöcke);
    g32 wert_anz = r->nächste_wert_id;

    // 1. Befoerderbare skalare ALLOKAs im Einstiegsblock finden (nicht adressgenommen!)
    n8* ist_kandidat = (n8*)speicher->Anfordern(speicher, (g64)wert_anz);
    g64* alloka_größe = (g64*)speicher->Anfordern(speicher, (g64)wert_anz * (g64)sizeof(g64));
    SPF_ir_typ_e* kand_typ = (SPF_ir_typ_e*)speicher->Anfordern(speicher, (g64)wert_anz * (g64)sizeof(SPF_ir_typ_e));
    n8* hat_typ = (n8*)speicher->Anfordern(speicher, (g64)wert_anz);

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

    g32* alloka_zu_var = (g32*)speicher->Anfordern(speicher, (g64)wert_anz * (g64)sizeof(g32));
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

    SPF_ir_typ_e* var_typen = (SPF_ir_typ_e*)speicher->Anfordern(speicher, (g64)prom_anz * (g64)sizeof(SPF_ir_typ_e));
    for (g32 w = 0; w < wert_anz; ++w)
    {
        if (alloka_zu_var[w] >= 0)
        {
            var_typen[alloka_zu_var[w]] = kand_typ[w];
        }
    }

    // 2. Dominator-Baum berechnen (Cooper-Harvey-Kennedy auf RPO)
    n8* besucht = (n8*)speicher->Anfordern(speicher, (g64)block_anz);
    g32* postorder = (g32*)speicher->Anfordern(speicher, (g64)block_anz * (g64)sizeof(g32));
    g32 po_anz = 0;
    opt_mem2reg_dfs_rpo(r, 0, besucht, postorder, &po_anz);

    g32* rpo = (g32*)speicher->Anfordern(speicher, (g64)po_anz * (g64)sizeof(g32));
    g32* rpo_pos = (g32*)speicher->Anfordern(speicher, (g64)block_anz * (g64)sizeof(g32));
    for (g32 i = 0; i < block_anz; ++i) rpo_pos[i] = block_anz;
    for (g32 i = 0; i < po_anz; ++i)
    {
        rpo[i] = postorder[po_anz - 1 - i];
        rpo_pos[rpo[i]] = i;
    }

    g32* idom = (g32*)speicher->Anfordern(speicher, (g64)block_anz * (g64)sizeof(g32));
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
                        neu_idom = opt_mem2reg_dom_schnitt(idom, rpo_pos, p, neu_idom);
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
    g32* dom_kopf = (g32*)speicher->Anfordern(speicher, (g64)block_anz * (g64)sizeof(g32));
    g32* dom_nächstes = (g32*)speicher->Anfordern(speicher, (g64)block_anz * (g64)sizeof(g32));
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

    // 3. Dominanzgrenze (DF) berechnen
    n8* df_matrix = (n8*)speicher->Anfordern(speicher, (g64)block_anz * (g64)block_anz);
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
    g32* block_param_matrix = (g32*)speicher->Anfordern(
        speicher, (g64)block_anz * (g64)prom_anz * (g64)sizeof(g32));
    for (g32 i = 0; i < block_anz * prom_anz; ++i)
    {
        block_param_matrix[i] = SPF_IR_WERT_UNGÜLTIG;
    }

    // Je Block und Variable: Der Block schreibt sie (1); ihr Wert am Anfang des Blocks wird noch gelesen (2).
    // Nur dort lohnt ein Parameter, sonst reichten Schleifen Werte weiter, die niemand braucht
    n8* zugriff = (n8*)speicher->Anfordern(speicher, (g64)block_anz * (g64)prom_anz);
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

    g32* arbeitsliste = (g32*)speicher->Anfordern(speicher, (g64)block_anz * (g64)sizeof(g32));
    n8* in_liste = (n8*)speicher->Anfordern(speicher, (g64)block_anz);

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
    BIS_SegmentFeld(SPF_ir_anweisung_t) einstieg_neu = {0};
    bis_sf_init(&einstieg_neu);
    OPT_g32_feld_t* stapel = (OPT_g32_feld_t*)speicher->Anfordern(
        speicher, (g64)prom_anz * (g64)sizeof(OPT_g32_feld_t));
    for (g32 v = 0; v < prom_anz; ++v)
    {
        bis_sf_init(&stapel[v]);
        g32 null_id = spf_ir_wert_neu(speicher, r, var_typen[v]);
        SPF_ir_anweisung_t nk = opt_null_konstante(var_typen[v], null_id);
        bis_sf_hinzufügen(speicher, &einstieg_neu, nk);
        bis_sf_hinzufügen(speicher, &stapel[v], null_id);
    }
    SPF_ir_block_t* e0 = bis_sf_element(&r->blöcke, 0);
    n64 e0_anz = bis_sf_anzahl(&e0->anweisungen);
    for (n64 i = 0; i < e0_anz; ++i)
    {
        bis_sf_hinzufügen(speicher, &einstieg_neu, bis_sf_wert(&e0->anweisungen, i));
    }
    e0->anweisungen.basis = einstieg_neu.basis;

    // 6. SSA-Umbenennung entlang des Dominator-Baums
    g32 neu_wert_anz = r->nächste_wert_id;
    g32* ersatz = (g32*)speicher->Anfordern(speicher, (g64)neu_wert_anz * (g64)sizeof(g32));
    for (g32 i = 0; i < neu_wert_anz; ++i)
    {
        ersatz[i] = SPF_IR_WERT_UNGÜLTIG;
    }

    // alloka_zu_var auf neu_wert_anz erweitern (neue Werte sind keine Allokas)
    g32* alloka_zu_var_voll = (g32*)speicher->Anfordern(speicher, (g64)neu_wert_anz * (g64)sizeof(g32));
    for (g32 i = 0; i < neu_wert_anz; ++i)
    {
        alloka_zu_var_voll[i] = i < wert_anz ? alloka_zu_var[i] : -1;
    }

    OPT_mem2reg_kontext_t ktx = {
        .speicher = speicher,
        .r = r,
        .block_anz = block_anz,
        .wert_anz = neu_wert_anz,
        .prom_anz = prom_anz,
        .alloka_zu_var = alloka_zu_var_voll,
        .var_typen = var_typen,
        .block_param_matrix = block_param_matrix,
        .ersatz = ersatz,
        .dom_kopf = dom_kopf,
        .dom_nächstes = dom_nächstes,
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
    OPT_konst_wert_t* konst = (OPT_konst_wert_t*)speicher->Anfordern(
        speicher, (g64)wert_anz * (g64)sizeof(OPT_konst_wert_t));
    g32* ersatz = (g32*)speicher->Anfordern(speicher, (g64)wert_anz * (g64)sizeof(g32));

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

w32
spf_opt_routine_toter_code(
    BIS_speicher_t* speicher,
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
    g32* nutzungen = (g32*)speicher->Anfordern(speicher, (g64)wert_anz * (g64)sizeof(g32));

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
                    opt_anweisung_ist_rein(a, prüfe_überlauf))
                {
                    block_hat_tote = true;
                    break;
                }
            }

            if (block_hat_tote)
            {
                BIS_SegmentFeld(SPF_ir_anweisung_t) neu = {0};
                bis_sf_init(&neu);
                for (n64 ai = 0; ai < a_anz; ++ai)
                {
                    SPF_ir_anweisung_t a = bis_sf_wert(&b->anweisungen, ai);
                    if (a.ziel >= 0 && a.ziel < wert_anz && nutzungen[a.ziel] == 0 &&
                        opt_anweisung_ist_rein(&a, prüfe_überlauf))
                    {
                        runde_geändert = true;
                        gesamt_geändert = true;
                        if (stat != NULL) stat->tote_anweisungen_entfernt += 1;
                        continue;
                    }
                    bis_sf_hinzufügen(speicher, &neu, a);
                }
                b->anweisungen.basis = neu.basis;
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

            n8* behalten = (n8*)speicher->Anfordern(speicher, (g64)bp_anz);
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

// --- Pass: Funktions-Inlining ---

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

static w32
opt_routine_ist_einbettbar(const SPF_ir_routine_t* r, g32 aufrufer_id)
{
    n64 b_anz = bis_sf_anzahl(&r->blöcke);
    if (b_anz == 0)
    {
        return false;
    }

    for (n64 bi = 0; bi < b_anz; ++bi)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        n64 a_anz = bis_sf_anzahl(&b->anweisungen);
        for (n64 ai = 0; ai < a_anz; ++ai)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            // Keine Selbst-/wechselseitige Rekursion, keine Frame-Allokas (Schleifen-Stack) und keine Umgebungsaenderung
            if (a->op == SPF_IR_OP_ALLOKA || a->op == SPF_IR_OP_UMGEBUNG_SETZEN)
            {
                return false;
            }
            if (a->op == SPF_IR_OP_AUFRUF &&
                (a->ganz_wert == (g64)r->id || a->ganz_wert == (g64)aufrufer_id))
            {
                return false;
            }
        }
    }
    return true;
}

static w32
opt_aufruf_einbetten(
    BIS_speicher_t* speicher,
    SPF_ir_modul_t* modul,
    SPF_ir_routine_t* aufrufer,
    g32 block_id,
    n64 aufruf_idx,
    const SPF_ir_routine_t* ziel)
{
    SPF_ir_block_t* b = bis_sf_element(&aufrufer->blöcke, (n64)block_id);
    SPF_ir_anweisung_t aufruf = bis_sf_wert(&b->anweisungen, aufruf_idx);

    n64 b_anw_anz = bis_sf_anzahl(&b->anweisungen);

    // Argumente des Aufrufs lokal sichern
    g32 param_anz = aufruf.arg_anzahl;
    g32* aufruf_args = NULL;
    if (param_anz > 0)
    {
        aufruf_args = (g32*)speicher->Anfordern(speicher, (g64)param_anz * (g64)sizeof(g32));
        for (g32 k = 0; k < param_anz; ++k)
        {
            aufruf_args[k] = bis_sf_wert(&aufrufer->aufruf_argumente, (n64)(aufruf.arg_start + k));
        }
    }

    // Fortsetzungsblock nach dem Aufruf erzeugen (mit Block-Parametern fuer Rueckgabewerte)
    SPF_ir_block_t* nach_block = spf_ir_block_hinzufügen(speicher, aufrufer, bis_text("inline_nach"));
    g32 nach_block_id = nach_block->id;

    n64 rtypen_anz = bis_sf_anzahl(&ziel->rückgabe_typen);
    g32 ret_anz = 0;
    g32 ret_params[16];
    if (rtypen_anz > 1)
    {
        ret_anz = (g32)(rtypen_anz > 16 ? 16 : rtypen_anz);
        for (g32 k = 0; k < ret_anz; ++k)
        {
            SPF_ir_typ_e rt = bis_sf_wert(&ziel->rückgabe_typen, (n64)k);
            ret_params[k] = spf_ir_block_parameter_hinzufügen(speicher, aufrufer, nach_block_id, rt);
        }
    }
    else if (ziel->rückgabe_typ != SPF_IR_TYP_EINHEIT)
    {
        ret_anz = 1;
        ret_params[0] = spf_ir_block_parameter_hinzufügen(speicher, aufrufer, nach_block_id, ziel->rückgabe_typ);
    }

    // Zeiger auf Bloecke nach evtl. Wachstum frisch holen
    nach_block = bis_sf_element(&aufrufer->blöcke, (n64)nach_block_id);
    b = bis_sf_element(&aufrufer->blöcke, (n64)block_id);

    // Rueckgabewerte in urspruengliche Aufruf-/Ergebnis-SSA-Ziele kopieren
    if (ret_anz >= 1 && aufruf.ziel != SPF_IR_WERT_UNGÜLTIG)
    {
        SPF_ir_anweisung_t kop = {
            .op = SPF_IR_OP_KOPIE,
            .typ = bis_sf_wert(&aufrufer->wert_typen, (n64)aufruf.ziel),
            .ziel = aufruf.ziel,
            .op1 = ret_params[0],
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ort = aufruf.ort,
        };
        bis_sf_hinzufügen(speicher, &nach_block->anweisungen, kop);
    }

    // Restliche Anweisungen aus `b` in `nach_block` verschieben. Bis zum nächsten Aufruf liest ERGEBNIS die
    // Rückgaben des eingebetteten; davor kann ein KOPIEREN der ersten Rückgabe stehen (Schablone als Wert).
    w32 gehört_zum_aufruf = true;
    for (n64 ai = aufruf_idx + 1; ai < b_anw_anz; ++ai)
    {
        SPF_ir_anweisung_t a = bis_sf_wert(&b->anweisungen, ai);
        if (a.op == SPF_IR_OP_AUFRUF || a.op == SPF_IR_OP_AUFRUF_INDIREKT)
        {
            gehört_zum_aufruf = false;
        }
        if (gehört_zum_aufruf && a.op == SPF_IR_OP_ERGEBNIS && a.ganz_wert >= 0 && a.ganz_wert < ret_anz)
        {
            a = (SPF_ir_anweisung_t){
                .op = SPF_IR_OP_KOPIE,
                .typ = bis_sf_wert(&aufrufer->wert_typen, (n64)a.ziel),
                .ziel = a.ziel,
                .op1 = ret_params[a.ganz_wert],
                .op2 = SPF_IR_WERT_UNGÜLTIG,
                .ort = a.ort,
            };
        }
        bis_sf_hinzufügen(speicher, &nach_block->anweisungen, a);
    }
    nach_block->abgeschlossen = b->abgeschlossen;

    // Wert-ID-Mapping und Block-ID-Mapping fuer geklonte Ziel-Routine
    g32 z_wert_anz = ziel->nächste_wert_id;
    g32* wert_karte = (g32*)speicher->Anfordern(
        speicher, (g64)(z_wert_anz > 0 ? z_wert_anz : 1) * (g64)sizeof(g32));
    for (g32 w = 0; w < z_wert_anz; ++w)
    {
        wert_karte[w] = spf_ir_wert_neu(speicher, aufrufer, bis_sf_wert(&ziel->wert_typen, (n64)w));
    }

    n64 z_block_anz = bis_sf_anzahl(&ziel->blöcke);
    g32* block_karte = (g32*)speicher->Anfordern(
        speicher, (g64)(z_block_anz > 0 ? z_block_anz : 1) * (g64)sizeof(g32));
    aufrufer->liest_standardwirt = aufrufer->liest_standardwirt || ziel->liest_standardwirt;
    for (n64 bi = 0; bi < z_block_anz; ++bi)
    {
        SPF_ir_block_t* klon = spf_ir_block_hinzufügen(speicher, aufrufer, bis_text("inline"));
        block_karte[bi] = klon->id;
    }

    // Für ein Profil: Benachbarte Anweisungen haben meist dieselbe Rufstelle, dann reicht ein Eintrag
    g32 rufstelle_innen = 0;
    g32 rufstelle_neu = 0;

    // Geklonte Bloecke fuellen
    for (n64 bi = 0; bi < z_block_anz; ++bi)
    {
        const SPF_ir_block_t* qb = bis_sf_element(&ziel->blöcke, bi);
        SPF_ir_block_t* zb = bis_sf_element(&aufrufer->blöcke, (n64)block_karte[bi]);

        // Block-Parameter uebernehmen
        n64 qp_anz = bis_sf_anzahl(&qb->parameter);
        for (n64 pi = 0; pi < qp_anz; ++pi)
        {
            g32 alt_pid = bis_sf_wert(&qb->parameter, pi);
            bis_sf_hinzufügen(speicher, &zb->parameter, wert_karte[alt_pid]);
        }

        n64 qa_anz = bis_sf_anzahl(&qb->anweisungen);
        for (n64 ai = 0; ai < qa_anz; ++ai)
        {
            SPF_ir_anweisung_t a = bis_sf_wert(&qb->anweisungen, ai);

            if (a.op == SPF_IR_OP_PROZESSOR_KANN)
            {
                a.ganz_hoch = 0; // der Aufrufer hat schon geprüft
            }
            if (a.ort.quelle == 0 && a.op >= SPF_IR_OP_ATOMAR_LADEN && a.op <= SPF_IR_OP_ATOMAR_TAUSCHEN_WENN)
            {
                a.ort = aufruf.ort; // für die Suche nach Datenrennen: Der Rumpf von `#eingebaut` hat keinen Quelltext
            }

            if (modul->profil)
            {
                // 0: Diese Anweisung hat der Optimierer erzeugt, sie gehört zu der davor
                if (a.rufstelle > 0 && a.rufstelle != rufstelle_innen)
                {
                    rufstelle_innen = a.rufstelle;
                    rufstelle_neu = spf_ir_rufstelle_einbetten(speicher, modul, a.rufstelle, aufruf.rufstelle);
                }
                a.rufstelle = rufstelle_neu;
            }
            else if (a.op == SPF_IR_OP_AUFRUF || a.op == SPF_IR_OP_AUFRUF_INDIREKT || a.op == SPF_IR_OP_STAPELVERLAUF ||
                a.panik_routine > 0)
            {
                a.rufstelle = spf_ir_rufstelle_einbetten(speicher, modul, a.rufstelle, aufruf.rufstelle);
            }

            if (a.op == SPF_IR_OP_PARAMETER)
            {
                g32 p_idx = (g32)a.ganz_wert;
                if (p_idx >= 0 && p_idx < param_anz)
                {
                    a.op = SPF_IR_OP_KOPIE;
                    a.ziel = wert_karte[a.ziel];
                    a.op1 = aufruf_args[p_idx];
                    a.op2 = SPF_IR_WERT_UNGÜLTIG;
                    a.ganz_wert = 0;
                    bis_sf_hinzufügen(speicher, &zb->anweisungen, a);
                    continue;
                }
            }

            if (a.ziel != SPF_IR_WERT_UNGÜLTIG) a.ziel = wert_karte[a.ziel];
            if (a.op1 != SPF_IR_WERT_UNGÜLTIG)  a.op1 = wert_karte[a.op1];
            if (a.op2 != SPF_IR_WERT_UNGÜLTIG)  a.op2 = wert_karte[a.op2];

            if (a.op == SPF_IR_OP_RÜCKGABE)
            {
                SPF_ir_anweisung_t sprung = {
                    .op = SPF_IR_OP_SPRUNG,
                    .typ = SPF_IR_TYP_EINHEIT,
                    .ziel = SPF_IR_WERT_UNGÜLTIG,
                    .op1 = SPF_IR_WERT_UNGÜLTIG,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                    .block_dann = nach_block_id,
                    .block_sonst = SPF_IR_BLOCK_UNGÜLTIG,
                    .ort = a.ort,
                };

                if (ret_anz > 0)
                {
                    g32 neu_start = (g32)bis_sf_anzahl(&aufrufer->aufruf_argumente);
                    if (a.arg_anzahl > 0)
                    {
                        for (g32 k = 0; k < ret_anz; ++k)
                        {
                            g32 alt_v = bis_sf_wert(&ziel->aufruf_argumente, (n64)(a.arg_start + k));
                            bis_sf_hinzufügen(speicher, &aufrufer->aufruf_argumente, wert_karte[alt_v]);
                        }
                    }
                    else if (a.op1 != SPF_IR_WERT_UNGÜLTIG)
                    {
                        bis_sf_hinzufügen(speicher, &aufrufer->aufruf_argumente, a.op1);
                    }
                    sprung.arg_start = neu_start;
                    sprung.arg_anzahl = ret_anz;
                }

                bis_sf_hinzufügen(speicher, &zb->anweisungen, sprung);
                zb->abgeschlossen = true;
                continue;
            }

            // Argument-Slices in `aufrufer->aufruf_argumente` umkopieren
            if (a.arg_anzahl > 0)
            {
                g32 alt_start = a.arg_start;
                g32 neu_start = (g32)bis_sf_anzahl(&aufrufer->aufruf_argumente);
                for (g32 k = 0; k < a.arg_anzahl; ++k)
                {
                    g32 alt_v = bis_sf_wert(&ziel->aufruf_argumente, (n64)(alt_start + k));
                    bis_sf_hinzufügen(speicher, &aufrufer->aufruf_argumente, wert_karte[alt_v]);
                }
                a.arg_start = neu_start;
            }
            if (a.op == SPF_IR_OP_VERZWEIGUNG && a.sonst_arg_anzahl > 0)
            {
                g32 alt_start = a.sonst_arg_start;
                g32 neu_start = (g32)bis_sf_anzahl(&aufrufer->aufruf_argumente);
                for (g32 k = 0; k < a.sonst_arg_anzahl; ++k)
                {
                    g32 alt_v = bis_sf_wert(&ziel->aufruf_argumente, (n64)(alt_start + k));
                    bis_sf_hinzufügen(speicher, &aufrufer->aufruf_argumente, wert_karte[alt_v]);
                }
                a.sonst_arg_start = neu_start;
            }

            if (a.op == SPF_IR_OP_SPRUNG)
            {
                a.block_dann = block_karte[a.block_dann];
            }
            else if (a.op == SPF_IR_OP_VERZWEIGUNG)
            {
                a.block_dann = block_karte[a.block_dann];
                a.block_sonst = block_karte[a.block_sonst];
            }

            bis_sf_hinzufügen(speicher, &zb->anweisungen, a);
        }
        zb->abgeschlossen = qb->abgeschlossen;
    }

    // Ursprungsblock `b` vor dem Aufruf abschneiden und per SPRUNG in den geklonten Einstieg leiten
    b = bis_sf_element(&aufrufer->blöcke, (n64)block_id);
    BIS_SegmentFeld(SPF_ir_anweisung_t) vor_anw = {0};
    bis_sf_init(&vor_anw);
    for (n64 ai = 0; ai < aufruf_idx; ++ai)
    {
        bis_sf_hinzufügen(speicher, &vor_anw, bis_sf_wert(&b->anweisungen, ai));
    }
    SPF_ir_anweisung_t einstieg_sprung = {
        .op = SPF_IR_OP_SPRUNG,
        .typ = SPF_IR_TYP_EINHEIT,
        .ziel = SPF_IR_WERT_UNGÜLTIG,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .block_dann = block_karte[0],
        .block_sonst = SPF_IR_BLOCK_UNGÜLTIG,
        .ort = aufruf.ort,
    };
    bis_sf_hinzufügen(speicher, &vor_anw, einstieg_sprung);
    b->anweisungen.basis = vor_anw.basis;
    b->abgeschlossen = true;

    spf_ir_cfg_neu_aufbauen(speicher, aufrufer);
    return true;
}

w32
spf_opt_modul_einbetten(
    BIS_speicher_t* speicher,
    SPF_ir_modul_t* modul,
    SPF_opt_stufe_e stufe,
    SPF_opt_statistik_t* stat)
{
    if (speicher == NULL || modul == NULL || stufe == SPF_OPT_STUFE_O0 || stufe == SPF_OPT_STUFE_O1)
    {
        return false;
    }

    n64 rout_anz = bis_sf_anzahl(&modul->routinen);
    if (rout_anz <= 1)
    {
        return false;
    }

    g32 max_anw_allgemein = (stufe == SPF_OPT_STUFE_OS) ? 12 : 40;
    g32 max_anw_einmalig  = (stufe == SPF_OPT_STUFE_OS) ? 32 : 80;

    // Aufruf-Haeufigkeit jeder Routine im Modul zaehlen
    g32* aufruf_zähler = (g32*)speicher->Anfordern(speicher, (g64)rout_anz * (g64)sizeof(g32));
    for (n64 ri = 0; ri < rout_anz; ++ri)
    {
        SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, ri);
        n64 b_anz = bis_sf_anzahl(&r->blöcke);
        for (n64 bi = 0; bi < b_anz; ++bi)
        {
            SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
            n64 a_anz = bis_sf_anzahl(&b->anweisungen);
            for (n64 ai = 0; ai < a_anz; ++ai)
            {
                SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
                if (a->op == SPF_IR_OP_AUFRUF && a->ganz_wert >= 0 && (n64)a->ganz_wert < rout_anz)
                {
                    aufruf_zähler[a->ganz_wert] += 1;
                }
            }
        }
    }

    w32 gesamt_geändert = false;
    w32 fasern = spf_ir_startet_fasern(modul);

    for (n64 ri = 0; ri < rout_anz; ++ri)
    {
        SPF_ir_routine_t* aufrufer = bis_sf_element(&modul->routinen, ri);
        g32 eingebettet_hier = 0;

        for (g32 versuch = 0; versuch < 16 && eingebettet_hier < 16; ++versuch)
        {
            w32 gefunden = false;
            n64 b_anz = bis_sf_anzahl(&aufrufer->blöcke);

            for (n64 bi = 0; bi < b_anz && !gefunden; ++bi)
            {
                SPF_ir_block_t* b = bis_sf_element(&aufrufer->blöcke, bi);
                n64 a_anz = bis_sf_anzahl(&b->anweisungen);
                for (n64 ai = 0; ai < a_anz; ++ai)
                {
                    SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
                    if (a->op != SPF_IR_OP_AUFRUF || a->ganz_wert < 0 || (n64)a->ganz_wert >= rout_anz)
                    {
                        continue;
                    }

                    g32 ziel_id = (g32)a->ganz_wert;
                    if (ziel_id == aufrufer->id || ziel_id == modul->init_routine_id)
                    {
                        continue;
                    }

                    SPF_ir_routine_t* ziel = bis_sf_element(&modul->routinen, (n64)ziel_id);
                    // Ihre Befehle gibt es im Aufrufer nur, wenn er dasselbe voraussetzt
                    if (ziel->prozessor > aufrufer->prozessor || !opt_routine_ist_einbettbar(ziel, aufrufer->id))
                    {
                        continue;
                    }

                    // Wo die Adresse von errno steht, wird keine Faser unterbrochen. Das soll nicht für den ganzen Aufrufer gelten
                    if (fasern && spf_ir_holt_fehlerstelle(modul, ziel))
                    {
                        continue;
                    }

                    g32 z_größe = opt_routine_anweisungen_zählen(ziel);
                    g32 limit = (aufruf_zähler[ziel_id] == 1) ? max_anw_einmalig : max_anw_allgemein;
                    if (z_größe <= 0 || z_größe > limit)
                    {
                        continue;
                    }

                    if (opt_aufruf_einbetten(speicher, modul, aufrufer, (g32)bi, ai, ziel))
                    {
                        eingebettet_hier += 1;
                        gefunden = true;
                        gesamt_geändert = true;
                        if (stat != NULL)
                        {
                            stat->aufrufe_eingebettet += 1;
                        }
                        break;
                    }
                }
            }

            if (!gefunden)
            {
                break;
            }
        }
    }

    return gesamt_geändert;
}

// --- Pipeline-Orchestrierung mit Verifier nach jedem Pass & Event-System ---

typedef enum OPT_routine_pass_e
{
    OPT_PASS_MEM2REG = 0,
    OPT_PASS_KONSTANTEN = 1,
    OPT_PASS_CFG = 2,
    OPT_PASS_DCE = 3,
    OPT_PASS_NACHBEREINIGUNG = 4,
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

typedef struct OPT_parallel_kontext_t
{
    BIS_speicher_t* speicher;
    SPF_ir_modul_t* modul;
    OPT_routine_pass_e pass;
    SPF_opt_statistik_t* lokale_stats;
    OPT_messung_t* messungen; // NULL: niemand hört zu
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
    ziel->pässe_ausgeführt += quelle->pässe_ausgeführt;
}

static void
opt_routine_pass_einzeln(
    BIS_speicher_t* speicher,
    SPF_ir_modul_t* modul,
    SPF_ir_routine_t* r,
    OPT_routine_pass_e pass,
    SPF_opt_statistik_t* stat)
{
    switch (pass)
    {
        case OPT_PASS_MEM2REG:
            spf_opt_routine_mem2reg(speicher, r, stat);
            break;
        case OPT_PASS_KONSTANTEN:
            spf_opt_routine_konstanten_falten(speicher, r, modul->sicherheits_modus, stat);
            break;
        case OPT_PASS_CFG:
            spf_opt_routine_cfg_vereinfachen(speicher, r, stat);
            break;
        case OPT_PASS_DCE:
            spf_opt_routine_toter_code(speicher, r, modul->sicherheits_modus, stat);
            break;
        case OPT_PASS_NACHBEREINIGUNG:
            spf_opt_routine_konstanten_falten(speicher, r, modul->sicherheits_modus, stat);
            spf_opt_routine_cfg_vereinfachen(speicher, r, stat);
            spf_opt_routine_toter_code(speicher, r, modul->sicherheits_modus, stat);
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
    }
    return "";
}

static void
opt_routine_gemessen(OPT_parallel_kontext_t* ctx, g32 index, g32 faden, SPF_opt_statistik_t* stat)
{
    SPF_ir_routine_t* r = bis_sf_element(&ctx->modul->routinen, (n64)index);
    if (ctx->messungen == NULL)
    {
        opt_routine_pass_einzeln(ctx->speicher, ctx->modul, r, ctx->pass, stat);
        return;
    }
    OPT_messung_t* m = &ctx->messungen[index];
    m->befehle_vorher = spf_ir_routine_befehle(r);
    m->faden = faden;
    n64 anfang = spf_schöpfer_zeit_ns(ctx->schöpfer);
    opt_routine_pass_einzeln(ctx->speicher, ctx->modul, r, ctx->pass, stat);
    m->ende_ns = spf_schöpfer_zeit_ns(ctx->schöpfer);
    m->dauer_ns = m->ende_ns - anfang;
    m->befehle_nachher = spf_ir_routine_befehle(r);
}

static void
opt_routine_parallel_aufgabe(g32 aufgabe_index, g32 arbeiter_index, void* kontext)
{
    OPT_parallel_kontext_t* ctx = (OPT_parallel_kontext_t*)kontext;
    if (ctx == NULL || ctx->modul == NULL)
    {
        return;
    }
    opt_routine_gemessen(ctx, aufgabe_index, arbeiter_index, &ctx->lokale_stats[aufgabe_index]);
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

static void
opt_routinen_ausführen(
    BIS_speicher_t* speicher,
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
        .modul = modul,
        .pass = pass,
        .schöpfer = schöpfer,
    };
    if (spf_schöpfer_hat_empfänger(schöpfer))
    {
        ctx.messungen = speicher->Anfordern(speicher, (g64)rout_anz * (g64)sizeof(OPT_messung_t));
        memset(ctx.messungen, 0, (size_t)rout_anz * sizeof(OPT_messung_t));
    }

    if (schöpfer != NULL &&
        schöpfer->pool != NULL &&
        bis_pool_fäden_anzahl(schöpfer->pool) > 1 &&
        rout_anz > 1)
    {
        SPF_opt_statistik_t* lokale_stats = (SPF_opt_statistik_t*)speicher->Anfordern(
            speicher, (g64)rout_anz * (g64)sizeof(SPF_opt_statistik_t));
        if (lokale_stats != NULL)
        {
            memset(lokale_stats, 0, (size_t)rout_anz * sizeof(SPF_opt_statistik_t));

            BIS_sperre_speicher_t sperre_sp;
            bis_sperre_speicher_init(&sperre_sp, speicher);
            ctx.speicher = &sperre_sp.speicher;
            ctx.lokale_stats = lokale_stats;

            bis_pool_parallel_für(schöpfer->pool, (g32)rout_anz, opt_routine_parallel_aufgabe, &ctx);
            bis_sperre_speicher_zerstören(&sperre_sp);

            for (n64 i = 0; i < rout_anz; ++i)
            {
                opt_statistik_addieren(stat, &lokale_stats[i]);
            }
            opt_messungen_melden(schöpfer, &ctx, rout_anz);
            return;
        }
    }

    for (n64 i = 0; i < rout_anz; ++i)
    {
        opt_routine_gemessen(&ctx, (g32)i, 0, stat);
    }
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
    opt_routinen_ausführen(speicher, schöpfer, modul, OPT_PASS_MEM2REG, stat);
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
    opt_routinen_ausführen(speicher, schöpfer, modul, OPT_PASS_KONSTANTEN, stat);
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
    opt_routinen_ausführen(speicher, schöpfer, modul, OPT_PASS_CFG, stat);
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
    opt_routinen_ausführen(speicher, schöpfer, modul, OPT_PASS_DCE, stat);
    if (!opt_pass_verifizieren(speicher, schöpfer, modul, "toter_code", diagnostik, stat))
    {
        return false;
    }

    // 5. Inlining (bei -O2 und -Os) + Nachbereinigung (ConstFold -> CFG -> DCE, parallelisierbar)
    if (stufe == SPF_OPT_STUFE_O2 || stufe == SPF_OPT_STUFE_OS)
    {
        if (spf_schöpfer_ir_optimierung_begonnen(schöpfer, bis_text("<ir>"), modul, bis_text("einbetten"), diagnostik) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
            spf_schöpfer_ist_abgebrochen(schöpfer))
        {
            return false;
        }
        g32 befehle_vorher = 0;
        w32 messen = spf_schöpfer_hat_empfänger(schöpfer);
        for (n64 i = 0; messen && i < bis_sf_anzahl(&modul->routinen); ++i)
        {
            befehle_vorher += spf_ir_routine_befehle(bis_sf_element(&modul->routinen, i));
        }
        n64 anfang = messen ? spf_schöpfer_zeit_ns(schöpfer) : 0;
        w32 eingebettet = spf_opt_modul_einbetten(speicher, modul, stufe, stat);
        if (messen)
        {
            // Einbetten arbeitet am ganzen Modul: ein Durchlauf ohne Routinennamen
            SPF_ereignis_t ereignis = {
                .art = SPF_EREIGNIS_ART_DURCHLAUF,
                .quelle = bis_text(""),
                .routine = {
                    .name = bis_text(""),
                    .pass = bis_text("einbetten"),
                    .befehle_vorher = befehle_vorher,
                    .dauer_ns = spf_schöpfer_zeit_ns(schöpfer) - anfang,
                },
            };
            for (n64 i = 0; i < bis_sf_anzahl(&modul->routinen); ++i)
            {
                ereignis.routine.befehle += spf_ir_routine_befehle(bis_sf_element(&modul->routinen, i));
            }
            spf_schöpfer_ereignis_melden(schöpfer, &ereignis);
        }
        if (!opt_pass_verifizieren(speicher, schöpfer, modul, "einbetten", diagnostik, stat))
        {
            return false;
        }

        if (eingebettet)
        {
            if (spf_schöpfer_ir_optimierung_begonnen(schöpfer, bis_text("<ir>"), modul, bis_text("nachbereinigung"), diagnostik) == SPF_EREIGNIS_ANTWORT_ABBRECHEN ||
                spf_schöpfer_ist_abgebrochen(schöpfer))
            {
                return false;
            }
            opt_routinen_ausführen(speicher, schöpfer, modul, OPT_PASS_NACHBEREINIGUNG, stat);
            if (!opt_pass_verifizieren(speicher, schöpfer, modul, "nachbereinigung", diagnostik, stat))
            {
                return false;
            }
        }
    }

    spf_opt_variablen_abgleichen(speicher, modul);
    return true;
}
