#include "spf/x64_regalloc.h"

#include <stdlib.h>
#include <string.h>

typedef struct SPF_x64_intervall_t SPF_x64_intervall_t;
struct SPF_x64_intervall_t
{
    g32 wert_id;
    g32 start;
    g32 ende;
    w32 ist_dezimal;
    w32 überlebt_aufruf;
    g32 reg;
    w32 breit;    // 128 Bit: braucht ein Registerpaar bzw. zwei Slots
    g32 reg_hoch;
    g32 spill_slot;
};

// 128-Bit-Operationen, die über die Laufzeit gehen
static w32
x64_128_ruft_auf(const SPF_ir_anweisung_t* ia)
{
    switch (ia->op)
    {
        case SPF_IR_OP_MUL:
        case SPF_IR_OP_MUL_UMBRUCH:
        case SPF_IR_OP_DIV:
        case SPF_IR_OP_MOD:
        case SPF_IR_OP_SCHIEBEN_LINKS:
        case SPF_IR_OP_SCHIEBEN_RECHTS:
            return spf_ir_typ_ist_128(ia->typ);

        case SPF_IR_OP_WANDELN:
        {
            SPF_ir_typ_e von = (SPF_ir_typ_e)ia->ganz_wert;
            return (spf_ir_typ_ist_128(ia->typ) && spf_ir_typ_ist_dezimal(von)) ||
                   (spf_ir_typ_ist_128(von) && spf_ir_typ_ist_dezimal(ia->typ));
        }

        default:
            return false;
    }
}

static w32
x64_anweisung_ruft_auf(SPF_ir_routine_t* routine, const SPF_ir_anweisung_t* ia)
{
    if (x64_128_ruft_auf(ia))
    {
        return true;
    }

    switch (ia->op)
    {
        case SPF_IR_OP_AUFRUF:
        case SPF_IR_OP_AUFRUF_INDIREKT:
        case SPF_IR_OP_ALLOKA:
        case SPF_IR_OP_KOPIEREN:
        case SPF_IR_OP_NULLEN:
        case SPF_IR_OP_SPEICHER_KOPIEREN:
        case SPF_IR_OP_SPEICHER_SETZEN:
        case SPF_IR_OP_SPEICHER_VERGLEICHEN:
        case SPF_IR_OP_MATHE:
        case SPF_IR_OP_FADEN_STARTEN:
        case SPF_IR_OP_FADEN_WARTEN:
        case SPF_IR_OP_FADEN_LOSLÖSEN:
        case SPF_IR_OP_LECK_MELDEN:
        case SPF_IR_OP_PROTOKOLL_ZEILE:
        case SPF_IR_OP_WERKBANK:
        case SPF_IR_OP_AUSGABE:
        case SPF_IR_OP_UMGEBUNG_LADEN:
        case SPF_IR_OP_UMGEBUNG_SETZEN:
        case SPF_IR_OP_UMGEBUNG_MERKEN:
        case SPF_IR_OP_TEXT_VERGLEICHEN:
        case SPF_IR_OP_ERGEBNIS:
        case SPF_IR_OP_PANIK:
            return true;

        // Vergleiche auf Texten rufen die Laufzeit auf
        case SPF_IR_OP_GLEICH:
        case SPF_IR_OP_UNGLEICH:
        case SPF_IR_OP_KLEINER:
        case SPF_IR_OP_KLEINER_GLEICH:
        case SPF_IR_OP_GRÖSSER:
        case SPF_IR_OP_GRÖSSER_GLEICH:
            if (ia->op1 >= 0 && (n64)ia->op1 < bis_sf_anzahl(&routine->wert_typen) &&
                bis_sf_wert(&routine->wert_typen, (n64)ia->op1) == SPF_IR_TYP_TEXT)
            {
                return true;
            }
            return false;

        case SPF_IR_OP_RÜCKGABE:
            return ia->arg_anzahl > 1;

        default:
            return false;
    }
}

static inline void
x64_bit_setzen(n64* satz, g32 bit)
{
    satz[(n32)bit >> 6] |= (1ULL << ((n32)bit & 63));
}

static inline w32
x64_bit_testen(const n64* satz, g32 bit)
{
    return (satz[(n32)bit >> 6] & (1ULL << ((n32)bit & 63))) != 0;
}

static void
x64_intervall_erweitern(SPF_x64_intervall_t* iv, g32 punkt)
{
    if (iv->start < 0 || punkt < iv->start)
    {
        iv->start = punkt;
    }
    if (punkt > iv->ende)
    {
        iv->ende = punkt;
    }
}

static void
x64_benutzung_markieren(n64* b_use, const n64* b_def, g32 wert_id, g32 wert_anz)
{
    if (wert_id >= 0 && wert_id < wert_anz && !x64_bit_testen(b_def, wert_id))
    {
        x64_bit_setzen(b_use, wert_id);
    }
}

static int
x64_intervall_vergleich_start(const void* a, const void* b)
{
    const SPF_x64_intervall_t* ia = *(const SPF_x64_intervall_t* const*)a;
    const SPF_x64_intervall_t* ib = *(const SPF_x64_intervall_t* const*)b;
    if (ia->start != ib->start)
    {
        return ia->start < ib->start ? -1 : 1;
    }
    if (ia->ende != ib->ende)
    {
        return ia->ende < ib->ende ? -1 : 1;
    }
    return ia->wert_id < ib->wert_id ? -1 : 1;
}

static w32
x64_ist_callee_saved_gpr(SPF_x64_ziel_e ziel, g32 reg)
{
    if (reg == SPF_X64_RBX || reg == SPF_X64_R12 || reg == SPF_X64_R13 ||
        reg == SPF_X64_R14 || reg == SPF_X64_R15)
    {
        return true;
    }
    if (ziel == SPF_X64_ZIEL_WIN64 && (reg == SPF_X64_RSI || reg == SPF_X64_RDI))
    {
        return true;
    }
    return false;
}

static w32
x64_ist_callee_saved_xmm(SPF_x64_ziel_e ziel, g32 xmm)
{
    return ziel == SPF_X64_ZIEL_WIN64 && xmm >= SPF_X64_XMM6 && xmm <= SPF_X64_XMM15;
}

// Zwei Slots bei 128 Bit: der höhere Index ist die niedrigere Adresse (untere Hälfte)
static void
x64_auslagern(SPF_x64_intervall_t* iv, g32* spill_zähler)
{
    iv->reg = -1;
    iv->reg_hoch = -1;
    iv->spill_slot = *spill_zähler + (iv->breit ? 1 : 0);
    *spill_zähler += iv->breit ? 2 : 1;
}

static void
x64_aktiv_einfügen(SPF_x64_intervall_t** aktiv, g32* aktiv_anz, SPF_x64_intervall_t* iv)
{
    g32 pos = *aktiv_anz;
    while (pos > 0 && aktiv[pos - 1]->ende > iv->ende)
    {
        aktiv[pos] = aktiv[pos - 1];
        pos -= 1;
    }
    aktiv[pos] = iv;
    *aktiv_anz += 1;
}

static void
x64_linear_scan_klasse(
    BIS_speicher_t* speicher,
    SPF_x64_intervall_t** liste,
    g32 anzahl,
    const g32* caller_regs,
    g32 caller_anzahl,
    const g32* callee_regs,
    g32 callee_anzahl,
    g32* spill_zähler)
{
    if (anzahl <= 0)
    {
        return;
    }

    qsort(liste, (size_t)anzahl, sizeof(SPF_x64_intervall_t*), x64_intervall_vergleich_start);

    // Aktive Intervalle sortiert nach steigendem Ende
    SPF_x64_intervall_t** aktiv = (SPF_x64_intervall_t**)speicher->Anfordern(
        speicher, (g64)anzahl * (g64)sizeof(SPF_x64_intervall_t*));
    g32 aktiv_anz = 0;

    w32 belegt[16] = {0};

    for (g32 i = 0; i < anzahl; ++i)
    {
        SPF_x64_intervall_t* cur = liste[i];

        // 1. Abgelaufene Intervalle freigeben (ende < cur->start)
        g32 neu_anz = 0;
        for (g32 j = 0; j < aktiv_anz; ++j)
        {
            if (aktiv[j]->ende < cur->start)
            {
                if (aktiv[j]->reg >= 0 && aktiv[j]->reg < 16)
                {
                    belegt[aktiv[j]->reg] = false;
                }
                if (aktiv[j]->breit && aktiv[j]->reg_hoch >= 0 && aktiv[j]->reg_hoch < 16)
                {
                    belegt[aktiv[j]->reg_hoch] = false;
                }
            }
            else
            {
                aktiv[neu_anz++] = aktiv[j];
            }
        }
        aktiv_anz = neu_anz;

        if (cur->breit)
        {
            // Zwei freie Register oder gleich auf den Stapel
            g32 paar[2] = { -1, -1 };
            g32 gefunden = 0;
            for (g32 k = 0; !cur->überlebt_aufruf && k < caller_anzahl && gefunden < 2; ++k)
            {
                if (!belegt[caller_regs[k]]) paar[gefunden++] = caller_regs[k];
            }
            for (g32 k = 0; k < callee_anzahl && gefunden < 2; ++k)
            {
                if (!belegt[callee_regs[k]]) paar[gefunden++] = callee_regs[k];
            }
            if (gefunden == 2)
            {
                cur->reg = paar[0];
                cur->reg_hoch = paar[1];
                belegt[paar[0]] = true;
                belegt[paar[1]] = true;
                x64_aktiv_einfügen(aktiv, &aktiv_anz, cur);
            }
            else
            {
                x64_auslagern(cur, spill_zähler);
            }
            continue;
        }

        // 2. Freies Register suchen (bei Aufruf-Überleben nur Callee-Saved)
        g32 gewählt = -1;
        if (!cur->überlebt_aufruf)
        {
            for (g32 k = 0; k < caller_anzahl; ++k)
            {
                if (!belegt[caller_regs[k]])
                {
                    gewählt = caller_regs[k];
                    break;
                }
            }
        }
        if (gewählt < 0)
        {
            for (g32 k = 0; k < callee_anzahl; ++k)
            {
                if (!belegt[callee_regs[k]])
                {
                    gewählt = callee_regs[k];
                    break;
                }
            }
        }

        if (gewählt >= 0)
        {
            cur->reg = gewählt;
            belegt[gewählt] = true;
            // Sortiert nach steigendem Ende in aktiv einfügen
            g32 pos = aktiv_anz;
            while (pos > 0 && aktiv[pos - 1]->ende > cur->ende)
            {
                aktiv[pos] = aktiv[pos - 1];
                pos -= 1;
            }
            aktiv[pos] = cur;
            aktiv_anz += 1;
        }
        else
        {
            // 3. Spill-Heuristik nach Poletto & Sarkar:
            // Wähle den letzten passenden aktiven Kandidaten mit größerem Ende
            g32 opfer_idx = -1;
            for (g32 j = aktiv_anz - 1; j >= 0; --j)
            {
                if (aktiv[j]->ende <= cur->ende)
                {
                    break;
                }
                if (cur->überlebt_aufruf)
                {
                    w32 ist_cs = false;
                    for (g32 k = 0; k < callee_anzahl; ++k)
                    {
                        if (callee_regs[k] == aktiv[j]->reg)
                        {
                            ist_cs = true;
                            break;
                        }
                    }
                    if (!ist_cs)
                    {
                        continue;
                    }
                }
                opfer_idx = j;
                break;
            }

            if (opfer_idx >= 0)
            {
                SPF_x64_intervall_t* opfer = aktiv[opfer_idx];
                cur->reg = opfer->reg;
                if (opfer->breit && opfer->reg_hoch >= 0)
                {
                    belegt[opfer->reg_hoch] = false; // die andere Hälfte wird frei
                }
                x64_auslagern(opfer, spill_zähler);

                // Opfer aus aktiv entfernen
                for (g32 j = opfer_idx; j + 1 < aktiv_anz; ++j)
                {
                    aktiv[j] = aktiv[j + 1];
                }
                aktiv_anz -= 1;

                // cur sortiert nach ende einfügen
                g32 pos = aktiv_anz;
                while (pos > 0 && aktiv[pos - 1]->ende > cur->ende)
                {
                    aktiv[pos] = aktiv[pos - 1];
                    pos -= 1;
                }
                aktiv[pos] = cur;
                aktiv_anz += 1;
            }
            else
            {
                x64_auslagern(cur, spill_zähler);
            }
        }
    }
}

SPF_x64_regalloc_t*
spf_x64_regalloc_erstellen(BIS_speicher_t* speicher)
{
    if (speicher == NULL)
    {
        return NULL;
    }
    SPF_x64_regalloc_t* ra = (SPF_x64_regalloc_t*)speicher->Anfordern(
        speicher, (g64)sizeof(SPF_x64_regalloc_t));
    if (ra != NULL)
    {
        memset(ra, 0, sizeof(SPF_x64_regalloc_t));
    }
    return ra;
}

void
spf_x64_regalloc_init(SPF_x64_regalloc_t* ra)
{
    if (ra != NULL)
    {
        memset(ra, 0, sizeof(SPF_x64_regalloc_t));
    }
}

void
spf_x64_regalloc_berechnen(
    BIS_speicher_t* speicher,
    SPF_x64_regalloc_t* ra,
    SPF_ir_routine_t* routine,
    SPF_x64_ziel_e ziel)
{
    if (speicher == NULL || ra == NULL || routine == NULL)
    {
        return;
    }

    spf_x64_regalloc_init(ra);
    g32 wert_anz = routine->nächste_wert_id;
    ra->wert_anzahl = wert_anz;
    if (wert_anz <= 0)
    {
        return;
    }

    ra->orte = (SPF_x64_wert_ort_t*)speicher->Anfordern(
        speicher, (g64)wert_anz * (g64)sizeof(SPF_x64_wert_ort_t));
    memset(ra->orte, 0, (size_t)wert_anz * sizeof(SPF_x64_wert_ort_t));

    n64 block_anz = bis_sf_anzahl(&routine->blöcke);
    if (block_anz == 0)
    {
        return;
    }

    g32* block_start = (g32*)speicher->Anfordern(speicher, (g64)block_anz * (g64)sizeof(g32));
    g32* block_ende  = (g32*)speicher->Anfordern(speicher, (g64)block_anz * (g64)sizeof(g32));

    SPF_x64_intervall_t* intervalle = (SPF_x64_intervall_t*)speicher->Anfordern(
        speicher, (g64)wert_anz * (g64)sizeof(SPF_x64_intervall_t));
    for (g32 v = 0; v < wert_anz; ++v)
    {
        SPF_ir_typ_e t = (n64)v < bis_sf_anzahl(&routine->wert_typen)
            ? bis_sf_wert(&routine->wert_typen, (n64)v)
            : SPF_IR_TYP_G64;
        intervalle[v] = (SPF_x64_intervall_t){
            .wert_id = v,
            .start = -1,
            .ende = -1,
            .ist_dezimal = spf_ir_typ_ist_dezimal(t),
            .überlebt_aufruf = false,
            .reg = -1,
            .breit = spf_ir_typ_ist_128(t),
            .reg_hoch = -1,
            .spill_slot = -1,
        };
    }

    g32 wörter = (wert_anz + 63) / 64;
    if (wörter <= 0) wörter = 1;

    n64* use_sets = (n64*)speicher->Anfordern(speicher, (g64)(block_anz * (n64)wörter) * (g64)sizeof(n64));
    n64* def_sets = (n64*)speicher->Anfordern(speicher, (g64)(block_anz * (n64)wörter) * (g64)sizeof(n64));
    n64* live_in  = (n64*)speicher->Anfordern(speicher, (g64)(block_anz * (n64)wörter) * (g64)sizeof(n64));
    n64* live_out = (n64*)speicher->Anfordern(speicher, (g64)(block_anz * (n64)wörter) * (g64)sizeof(n64));
    memset(use_sets, 0, (size_t)(block_anz * (n64)wörter) * sizeof(n64));
    memset(def_sets, 0, (size_t)(block_anz * (n64)wörter) * sizeof(n64));
    memset(live_in,  0, (size_t)(block_anz * (n64)wörter) * sizeof(n64));
    memset(live_out, 0, (size_t)(block_anz * (n64)wörter) * sizeof(n64));

    BIS_SegmentFeld(g32) aufruf_punkte;
    bis_sf_init(&aufruf_punkte);

    // 1. Programmpunkte vergeben + lokale use/def-Mengen + direkte Intervallgrenzen sammeln
    g32 punkt = 0;
    for (n64 bi = 0; bi < block_anz; ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&routine->blöcke, bi);
        n64* b_use = use_sets + bi * (n64)wörter;
        n64* b_def = def_sets + bi * (n64)wörter;

        block_start[bi] = punkt;
        // Block-Parameter werden am Blockeingang definiert
        n64 p_anz = bis_sf_anzahl(&b->parameter);
        for (n64 pi = 0; pi < p_anz; ++pi)
        {
            g32 pid = bis_sf_wert(&b->parameter, pi);
            if (pid >= 0 && pid < wert_anz)
            {
                x64_bit_setzen(b_def, pid);
                x64_intervall_erweitern(&intervalle[pid], punkt);
            }
        }
        punkt += 1;

        n64 a_anz = bis_sf_anzahl(&b->anweisungen);
        for (n64 ai = 0; ai < a_anz; ++ai)
        {
            SPF_ir_anweisung_t* ia = bis_sf_element(&b->anweisungen, ai);

            // Operanden (Benutzungen)
            if (ia->op1 >= 0 && ia->op1 < wert_anz)
            {
                x64_benutzung_markieren(b_use, b_def, ia->op1, wert_anz);
                x64_intervall_erweitern(&intervalle[ia->op1], punkt);
            }
            if (ia->op2 >= 0 && ia->op2 < wert_anz)
            {
                x64_benutzung_markieren(b_use, b_def, ia->op2, wert_anz);
                x64_intervall_erweitern(&intervalle[ia->op2], punkt);
            }
            // Argumentlisten haben Aufrufe, Sprünge und einige Operationen (atomar, Fäden)
            if (ia->arg_anzahl > 0 || ia->sonst_arg_anzahl > 0)
            {
                for (g32 k = 0; k < ia->arg_anzahl; ++k)
                {
                    g32 aid = bis_sf_wert(&routine->aufruf_argumente, (n64)(ia->arg_start + k));
                    if (aid >= 0 && aid < wert_anz)
                    {
                        x64_benutzung_markieren(b_use, b_def, aid, wert_anz);
                        x64_intervall_erweitern(&intervalle[aid], punkt);
                    }
                }
                if (ia->op == SPF_IR_OP_VERZWEIGUNG)
                {
                    for (g32 k = 0; k < ia->sonst_arg_anzahl; ++k)
                    {
                        g32 aid = bis_sf_wert(&routine->aufruf_argumente, (n64)(ia->sonst_arg_start + k));
                        if (aid >= 0 && aid < wert_anz)
                        {
                            x64_benutzung_markieren(b_use, b_def, aid, wert_anz);
                            x64_intervall_erweitern(&intervalle[aid], punkt);
                        }
                    }
                }
            }

            // Aufrufpunkt merken (alle Werte, die über diesen Punkt hinaus leben, kreuzen den Call)
            if (x64_anweisung_ruft_auf(routine, ia))
            {
                bis_sf_hinzufügen(speicher, &aufruf_punkte, punkt);
            }

            // Definition
            if (ia->ziel >= 0 && ia->ziel < wert_anz)
            {
                x64_bit_setzen(b_def, ia->ziel);
                x64_intervall_erweitern(&intervalle[ia->ziel], punkt);
            }

            punkt += 1;
        }
        block_ende[bi] = punkt - 1;
    }

    // 2. Rückwärts-Datenflussanalyse für live_in / live_out (korrekt auch über Schleifen!)
    w32 geändert = true;
    while (geändert)
    {
        geändert = false;
        for (g64 bi = (g64)block_anz - 1; bi >= 0; --bi)
        {
            SPF_ir_block_t* b = bis_sf_element(&routine->blöcke, (n64)bi);
            n64* out = live_out + (n64)bi * (n64)wörter;
            n64* in  = live_in  + (n64)bi * (n64)wörter;
            n64* use = use_sets + (n64)bi * (n64)wörter;
            n64* def = def_sets + (n64)bi * (n64)wörter;

            // out[b] = union_{s in succ(b)} in[s]
            n64 nf_anz = bis_sf_anzahl(&b->nachfolger);
            for (n64 ni = 0; ni < nf_anz; ++ni)
            {
                g32 sid = bis_sf_wert(&b->nachfolger, ni);
                if (sid >= 0 && (n64)sid < block_anz)
                {
                    n64* s_in = live_in + (n64)sid * (n64)wörter;
                    for (g32 w = 0; w < wörter; ++w)
                    {
                        n64 neu = out[w] | s_in[w];
                        if (neu != out[w])
                        {
                            out[w] = neu;
                            geändert = true;
                        }
                    }
                }
            }

            // in[b] = use[b] | (out[b] & ~def[b])
            for (g32 w = 0; w < wörter; ++w)
            {
                n64 neu = use[w] | (out[w] & ~def[w]);
                if (neu != in[w])
                {
                    in[w] = neu;
                    geändert = true;
                }
            }
        }
    }

    // 3. Intervalle um alle Blöcke erweitern, in denen ein Wert live_in oder live_out ist
    for (n64 bi = 0; bi < block_anz; ++bi)
    {
        n64* in  = live_in  + bi * (n64)wörter;
        n64* out = live_out + bi * (n64)wörter;
        for (g32 v = 0; v < wert_anz; ++v)
        {
            if (x64_bit_testen(in, v) || x64_bit_testen(out, v))
            {
                x64_intervall_erweitern(&intervalle[v], block_start[bi]);
                x64_intervall_erweitern(&intervalle[v], block_ende[bi]);
            }
        }
    }

    // 4. Prüfen, welche Intervalle einen Funktionsaufruf überleben
    n64 call_anz = bis_sf_anzahl(&aufruf_punkte);
    for (g32 v = 0; v < wert_anz; ++v)
    {
        if (intervalle[v].start < 0)
        {
            continue;
        }
        // Wert wird bei start definiert und bis ende genutzt:
        // wenn ein Aufruf bei c stattfindet mit start < c <= ende (oder start == c? nein, Ziel wird NACH dem Call geschrieben!),
        // dann muss der Wert den Call überleben.
        for (n64 ci = 0; ci < call_anz; ++ci)
        {
            g32 cp = bis_sf_wert(&aufruf_punkte, ci);
            if (cp > intervalle[v].start && cp <= intervalle[v].ende)
            {
                intervalle[v].überlebt_aufruf = true;
                break;
            }
        }
    }

    // 5. Intervalle in GPR- und XMM-Klassen aufteilen
    SPF_x64_intervall_t** gpr_liste = (SPF_x64_intervall_t**)speicher->Anfordern(
        speicher, (g64)wert_anz * (g64)sizeof(SPF_x64_intervall_t*));
    SPF_x64_intervall_t** xmm_liste = (SPF_x64_intervall_t**)speicher->Anfordern(
        speicher, (g64)wert_anz * (g64)sizeof(SPF_x64_intervall_t*));
    g32 gpr_anz = 0;
    g32 xmm_anz = 0;

    for (g32 v = 0; v < wert_anz; ++v)
    {
        if (intervalle[v].start < 0)
        {
            continue;
        }
        if (intervalle[v].ist_dezimal)
        {
            xmm_liste[xmm_anz++] = &intervalle[v];
        }
        else
        {
            gpr_liste[gpr_anz++] = &intervalle[v];
        }
    }

    // 6. Linear-Scan pro Klasse ausführen
    // Scratch-Register (NIE vergeben): GPR = RAX, RCX, RDX, R10, R11; XMM = XMM0, XMM1
    // R15 ist reserviert: darin läuft die umgebung von Aufruf zu Aufruf mit
    g32 spill_zähler = 0;

    if (ziel == SPF_X64_ZIEL_WIN64)
    {
        static const g32 win64_gpr_caller[] = { SPF_X64_R8, SPF_X64_R9 };
        static const g32 win64_gpr_callee[] = {
            SPF_X64_RBX, SPF_X64_RSI, SPF_X64_RDI,
            SPF_X64_R12, SPF_X64_R13, SPF_X64_R14
        };
        static const g32 win64_xmm_caller[] = {
            SPF_X64_XMM2, SPF_X64_XMM3, SPF_X64_XMM4, SPF_X64_XMM5
        };
        static const g32 win64_xmm_callee[] = {
            SPF_X64_XMM6, SPF_X64_XMM7, SPF_X64_XMM8, SPF_X64_XMM9,
            SPF_X64_XMM10, SPF_X64_XMM11, SPF_X64_XMM12, SPF_X64_XMM13,
            SPF_X64_XMM14, SPF_X64_XMM15
        };
        x64_linear_scan_klasse(
            speicher, gpr_liste, gpr_anz,
            win64_gpr_caller, (g32)(sizeof(win64_gpr_caller) / sizeof(g32)),
            win64_gpr_callee, (g32)(sizeof(win64_gpr_callee) / sizeof(g32)),
            &spill_zähler);
        x64_linear_scan_klasse(
            speicher, xmm_liste, xmm_anz,
            win64_xmm_caller, (g32)(sizeof(win64_xmm_caller) / sizeof(g32)),
            win64_xmm_callee, (g32)(sizeof(win64_xmm_callee) / sizeof(g32)),
            &spill_zähler);
    }
    else
    {
        static const g32 sysv_gpr_caller[] = {
            SPF_X64_RDI, SPF_X64_RSI, SPF_X64_R8, SPF_X64_R9
        };
        static const g32 sysv_gpr_callee[] = {
            SPF_X64_RBX, SPF_X64_R12, SPF_X64_R13, SPF_X64_R14
        };
        static const g32 sysv_xmm_caller[] = {
            SPF_X64_XMM2, SPF_X64_XMM3, SPF_X64_XMM4, SPF_X64_XMM5,
            SPF_X64_XMM6, SPF_X64_XMM7, SPF_X64_XMM8, SPF_X64_XMM9,
            SPF_X64_XMM10, SPF_X64_XMM11, SPF_X64_XMM12, SPF_X64_XMM13,
            SPF_X64_XMM14, SPF_X64_XMM15
        };
        x64_linear_scan_klasse(
            speicher, gpr_liste, gpr_anz,
            sysv_gpr_caller, (g32)(sizeof(sysv_gpr_caller) / sizeof(g32)),
            sysv_gpr_callee, (g32)(sizeof(sysv_gpr_callee) / sizeof(g32)),
            &spill_zähler);
        x64_linear_scan_klasse(
            speicher, xmm_liste, xmm_anz,
            sysv_xmm_caller, (g32)(sizeof(sysv_xmm_caller) / sizeof(g32)),
            NULL, 0,
            &spill_zähler);
    }

    // 7. Ergebnisse in ra->orte übertragen
    ra->spill_anzahl = spill_zähler;
    for (g32 v = 0; v < wert_anz; ++v)
    {
        SPF_x64_intervall_t* iv = &intervalle[v];
        SPF_x64_wert_ort_t* ort = &ra->orte[v];
        ort->ist_dezimal = iv->ist_dezimal;
        ort->start_punkt = iv->start;
        ort->ende_punkt = iv->ende;
        ort->überlebt_aufruf = iv->überlebt_aufruf;

        if (iv->start < 0)
        {
            ort->art = SPF_X64_ORT_UNBENUTZT;
            ort->reg = -1;
        }
        else if (iv->breit && iv->reg >= 0)
        {
            ort->art = SPF_X64_ORT_PAAR;
            ort->reg = iv->reg;
            ort->reg_hoch = iv->reg_hoch;
            ra->gpr_zugewiesen += 2;
            if (x64_ist_callee_saved_gpr(ziel, iv->reg))
            {
                ra->genutzte_callee_gpr_maske |= (1U << (n32)iv->reg);
            }
            if (x64_ist_callee_saved_gpr(ziel, iv->reg_hoch))
            {
                ra->genutzte_callee_gpr_maske |= (1U << (n32)iv->reg_hoch);
            }
        }
        else if (iv->reg >= 0)
        {
            ort->art = iv->ist_dezimal ? SPF_X64_ORT_XMM : SPF_X64_ORT_GPR;
            ort->reg = iv->reg;
            if (iv->ist_dezimal)
            {
                ra->xmm_zugewiesen += 1;
                if (x64_ist_callee_saved_xmm(ziel, iv->reg))
                {
                    ra->genutzte_callee_xmm_maske |= (1U << (n32)iv->reg);
                }
            }
            else
            {
                ra->gpr_zugewiesen += 1;
                if (x64_ist_callee_saved_gpr(ziel, iv->reg))
                {
                    ra->genutzte_callee_gpr_maske |= (1U << (n32)iv->reg);
                }
            }
        }
        else
        {
            ort->art = SPF_X64_ORT_STAPEL;
            ort->reg = -1;
            ort->stapel_versatz = (iv->spill_slot + 1) * 8;
        }
    }
}
