#include "spf/treiber.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static g32 variable_finden(IR_treiber_t* treiber, BIS_text_t name)
{
    g32 anz = bis_feld_anzahl(treiber->variablen);
    for (g32 i = 0; i < anz; ++i)
    {
        IR_treiber_variable_t* v = bis_feld_zgr_element(treiber->variablen, i);
        if (bis_text_ist_gleich(v->name, name))
            return i;
    }
    return -1;
}

static void variable_setzen(IR_treiber_t* treiber, BIS_text_t name, g32 wert)
{
    g32 idx = variable_finden(treiber, name);
    if (idx >= 0)
    {
        IR_treiber_variable_t* v = bis_feld_zgr_element(treiber->variablen, idx);
        v->wert = wert;
        v->definiert = 1;
    }
    else
    {
        IR_treiber_variable_t v;
        v.name = name;
        v.wert = wert;
        v.definiert = 1;
        bis_feld_zgr_hinzufügen(treiber->speicher, &treiber->variablen, &v);
    }
}

static g32 variable_lesen(IR_treiber_t* treiber, BIS_text_t name)
{
    g32 idx = variable_finden(treiber, name);
    if (idx >= 0)
    {
        IR_treiber_variable_t* v = bis_feld_zgr_element(treiber->variablen, idx);
        return v->wert;
    }
    return 0;
}

static void variable_text_setzen(IR_treiber_t* treiber, BIS_text_t name, BIS_text_t wert)
{
    g32 idx = variable_finden(treiber, name);
    if (idx >= 0)
    {
        IR_treiber_variable_t* v = bis_feld_zgr_element(treiber->variablen, idx);
        v->text_wert = wert;
        v->ist_text = 1;
        v->definiert = 1;
    }
    else
    {
        IR_treiber_variable_t v;
        v.name = name;
        v.wert = 0;
        v.text_wert = wert;
        v.ist_text = 1;
        v.definiert = 1;
        bis_feld_zgr_hinzufügen(treiber->speicher, &treiber->variablen, &v);
    }
}

static w32 variable_ist_text(IR_treiber_t* treiber, BIS_text_t name)
{
    g32 idx = variable_finden(treiber, name);
    if (idx >= 0)
    {
        IR_treiber_variable_t* v = bis_feld_zgr_element(treiber->variablen, idx);
        return v->ist_text;
    }
    return 0;
}

static BIS_text_t variable_text_lesen(IR_treiber_t* treiber, BIS_text_t name)
{
    g32 idx = variable_finden(treiber, name);
    if (idx >= 0)
    {
        IR_treiber_variable_t* v = bis_feld_zgr_element(treiber->variablen, idx);
        return v->text_wert;
    }
    return bis_text("");
}

static g32 operand_wert(IR_treiber_t* treiber, IR_operator_t* op)
{
    if (!op) return 0;
    if (op->art == SPF_IR_OPERAND_ART_KONSTANTE)
        return atoi(op->wert.daten);
    return variable_lesen(treiber, op->wert);
}

// ==================== MARKIERUNGEN ====================

static void markierungen_sammeln(IR_treiber_t* treiber,
    BIS_feld_t anweisungen, BIS_Feld(IR_treiber_markierung_t)* marks)
{
    g32 anz = bis_feld_anzahl(anweisungen);
    for (g32 i = 0; i < anz; ++i)
    {
        IR_knoten_t* k = *(IR_knoten_t**)bis_feld_zgr_element(anweisungen, i);
        if (k->art != IR_KNOTEN_ART_ANWEISUNG) continue;
        if (k->anweisung->art == SPF_IR_ANWEISUNG_ART_MARKIERUNG)
        {
            IR_treiber_markierung_t m;
            m.name = k->anweisung->ziel;
            m.index = i;
            bis_feld_zgr_hinzufügen(treiber->speicher, marks, &m);
        }
    }
}

static g32 markierung_finden(BIS_feld_t marks, BIS_text_t name)
{
    g32 anz = bis_feld_anzahl(marks);
    for (g32 i = 0; i < anz; ++i)
    {
        IR_treiber_markierung_t* m = bis_feld_zgr_element(marks, i);
        if (bis_text_ist_gleich(m->name, name))
            return m->index;
    }
    return -1;
}

// ==================== ROUTINEN-AUSFÜHRUNG ====================

static IR_knoten_t* routine_finden(BIS_feld_t anweisungen, BIS_text_t name)
{
    g32 anz = bis_feld_anzahl(anweisungen);
    for (g32 i = 0; i < anz; ++i)
    {
        IR_knoten_t* k = *(IR_knoten_t**)bis_feld_zgr_element(anweisungen, i);
        if (k->art == IR_KNOTEN_ART_ROUTINE &&
            bis_text_ist_gleich(k->routine->name, name))
            return k;
    }
    return NULL;
}

static g32 routine_ausführen(IR_treiber_t* treiber, IR_knoten_t* routine)
{
    if (!routine || routine->art != IR_KNOTEN_ART_ROUTINE)
        return 0;

    BIS_feld_t rumpf = routine->routine->rumpf;
    BIS_Feld(IR_treiber_markierung_t) marks =
        bis_feld_zgr(treiber->speicher, sizeof(IR_treiber_markierung_t));
    markierungen_sammeln(treiber, rumpf, &marks);

    g32 anz = bis_feld_anzahl(rumpf);
    treiber->rückgabe = 0;

    for (g32 ip = 0; ip < anz; ++ip)
    {
        IR_knoten_t* k = *(IR_knoten_t**)bis_feld_zgr_element(rumpf, ip);
        if (k->art != IR_KNOTEN_ART_ANWEISUNG) continue;

        IR_anweisung_t* a = k->anweisung;

        switch (a->art)
        {
            case SPF_IR_ANWEISUNG_ART_KONSTANTE:
            {
                if (a->datentyp && a->datentyp->art == SPF_DATENTYP_ART_TEXT)
                {
                    variable_text_setzen(treiber, a->ziel, a->operatoren[0]->wert);
                }
                else
                {
                    g32 w = operand_wert(treiber, a->operatoren[0]);
                    variable_setzen(treiber, a->ziel, w);
                }
                break;
            }

            case SPF_IR_ANWEISUNG_ART_IDENTITÄT:
            {
                if (a->datentyp && a->datentyp->art == SPF_DATENTYP_ART_TEXT)
                {
                    if (a->operatoren[0] && variable_ist_text(treiber, a->operatoren[0]->wert))
                    {
                        variable_text_setzen(treiber, a->ziel, variable_text_lesen(treiber, a->operatoren[0]->wert));
                    }
                    else
                    {
                        variable_text_setzen(treiber, a->ziel, bis_text(""));
                    }
                }
                else
                {
                    if (a->operatoren[0])
                    {
                        g32 w = operand_wert(treiber, a->operatoren[0]);
                        variable_setzen(treiber, a->ziel, w);
                    }
                    else
                    {
                        variable_setzen(treiber, a->ziel, 0);
                    }
                }
                break;
            }

            case SPF_IR_ANWEISUNG_ART_LADEN:
            {
                BIS_text_t src = a->operatoren[0]->wert;
                if (variable_ist_text(treiber, src))
                {
                    variable_text_setzen(treiber, a->ziel, variable_text_lesen(treiber, src));
                }
                else
                {
                    g32 w = operand_wert(treiber, a->operatoren[0]);
                    variable_setzen(treiber, a->ziel, w);
                }
                break;
            }

            case SPF_IR_ANWEISUNG_ART_SPEICHERN:
            {
                BIS_text_t ziel = a->operatoren[0]->wert;
                BIS_text_t src = a->operatoren[1]->wert;
                if (variable_ist_text(treiber, src))
                {
                    variable_text_setzen(treiber, ziel, variable_text_lesen(treiber, src));
                }
                else
                {
                    g32 w = operand_wert(treiber, a->operatoren[1]);
                    variable_setzen(treiber, ziel, w);
                }
                break;
            }

            case SPF_IR_ANWEISUNG_ART_ADDITION:
            {
                g32 l = operand_wert(treiber, a->operatoren[0]);
                g32 r = operand_wert(treiber, a->operatoren[1]);
                variable_setzen(treiber, a->ziel, l + r);
                break;
            }

            case SPF_IR_ANWEISUNG_ART_SUBTRAKTION:
            {
                g32 l = operand_wert(treiber, a->operatoren[0]);
                g32 r = operand_wert(treiber, a->operatoren[1]);
                variable_setzen(treiber, a->ziel, l - r);
                break;
            }

            case SPF_IR_ANWEISUNG_ART_MULTIPLIKATION:
            {
                g32 l = operand_wert(treiber, a->operatoren[0]);
                g32 r = operand_wert(treiber, a->operatoren[1]);
                variable_setzen(treiber, a->ziel, l * r);
                break;
            }

            case SPF_IR_ANWEISUNG_ART_DIVISION:
            {
                g32 l = operand_wert(treiber, a->operatoren[0]);
                g32 r = operand_wert(treiber, a->operatoren[1]);
                variable_setzen(treiber, a->ziel, r ? l / r : 0);
                break;
            }

            case SPF_IR_ANWEISUNG_ART_GLEICH:
            {
                g32 l = operand_wert(treiber, a->operatoren[0]);
                g32 r = operand_wert(treiber, a->operatoren[1]);
                variable_setzen(treiber, a->ziel, l == r);
                break;
            }

            case SPF_IR_ANWEISUNG_ART_UNGLEICH:
            {
                g32 l = operand_wert(treiber, a->operatoren[0]);
                g32 r = operand_wert(treiber, a->operatoren[1]);
                variable_setzen(treiber, a->ziel, l != r);
                break;
            }

            case SPF_IR_ANWEISUNG_ART_KLEINER:
            {
                g32 l = operand_wert(treiber, a->operatoren[0]);
                g32 r = operand_wert(treiber, a->operatoren[1]);
                variable_setzen(treiber, a->ziel, l < r);
                break;
            }

            case SPF_IR_ANWEISUNG_ART_KLEINER_GLEICH:
            {
                g32 l = operand_wert(treiber, a->operatoren[0]);
                g32 r = operand_wert(treiber, a->operatoren[1]);
                variable_setzen(treiber, a->ziel, l <= r);
                break;
            }

            case SPF_IR_ANWEISUNG_ART_GRÖSSER:
            {
                g32 l = operand_wert(treiber, a->operatoren[0]);
                g32 r = operand_wert(treiber, a->operatoren[1]);
                variable_setzen(treiber, a->ziel, l > r);
                break;
            }

            case SPF_IR_ANWEISUNG_ART_GRÖSSER_GLEICH:
            {
                g32 l = operand_wert(treiber, a->operatoren[0]);
                g32 r = operand_wert(treiber, a->operatoren[1]);
                variable_setzen(treiber, a->ziel, l >= r);
                break;
            }

            case SPF_IR_ANWEISUNG_ART_NICHT:
            {
                g32 w = operand_wert(treiber, a->operatoren[0]);
                variable_setzen(treiber, a->ziel, !w);
                break;
            }

            case SPF_IR_ANWEISUNG_ART_UND:
            {
                g32 l = operand_wert(treiber, a->operatoren[0]);
                g32 r = operand_wert(treiber, a->operatoren[1]);
                variable_setzen(treiber, a->ziel, l && r);
                break;
            }

            case SPF_IR_ANWEISUNG_ART_ODER:
            {
                g32 l = operand_wert(treiber, a->operatoren[0]);
                g32 r = operand_wert(treiber, a->operatoren[1]);
                variable_setzen(treiber, a->ziel, l || r);
                break;
            }

            case SPF_IR_ANWEISUNG_ART_MINUS:
            {
                g32 w = operand_wert(treiber, a->operatoren[0]);
                variable_setzen(treiber, a->ziel, -w);
                break;
            }

            case SPF_IR_ANWEISUNG_ART_MARKIERUNG:
                break;

            case SPF_IR_ANWEISUNG_ART_SPRUNG:
            {
                g32 ziel = markierung_finden(marks, a->markierungen[0]);
                if (ziel >= 0) ip = ziel;
                break;
            }

            case SPF_IR_ANWEISUNG_ART_SPRUNG_B:
            {
                g32 bed = operand_wert(treiber, a->operatoren[0]);
                g32 ziel = bed
                    ? markierung_finden(marks, a->markierungen[0])
                    : markierung_finden(marks, a->markierungen[1]);
                if (ziel >= 0) ip = ziel;
                break;
            }

            case SPF_IR_ANWEISUNG_ART_AUFRUF:
            {
                BIS_text_t ziel_name = a->operatoren[0]->wert;
                IR_knoten_t* ziel = routine_finden(treiber->anweisungen, ziel_name);
                if (ziel)
                {
                    g32 erg = routine_ausführen(treiber, ziel);
                    if (a->ziel.daten && a->ziel.größe > 0)
                        variable_setzen(treiber, a->ziel, erg);
                }
                break;
            }

            case SPF_IR_ANWEISUNG_ART_RES:
            {
                g32 w = a->operatoren[0]
                    ? operand_wert(treiber, a->operatoren[0])
                    : 0;
                treiber->rückgabe = w;
                return w;
            }

            case SPF_IR_ANWEISUNG_ART_AUSGABE:
            {
                if (a->operatoren[0])
                {
                    BIS_text_t op_name = a->operatoren[0]->wert;
                    if (variable_ist_text(treiber, op_name))
                    {
                        BIS_text_t txt = variable_text_lesen(treiber, op_name);
                        bis_text_ausgeben(txt, stdout);
                        fprintf(stdout, "\n");
                    }
                    else
                    {
                        g32 w = operand_wert(treiber, a->operatoren[0]);
                        fprintf(stdout, "%d\n", w);
                    }
                }
                break;
            }

            case SPF_IR_ANWEISUNG_ART_NICHT_TUN:
                break;

            default:
                break;
        }
    }

    return treiber->rückgabe;
}

// ==================== TREIBER ====================

IR_treiber_t*
ir_treiber(BIS_speicher_t* speicher)
{
    IR_treiber_t* erg = speicher->Anfordern(speicher, sizeof(IR_treiber_t));
    erg->speicher = speicher;
    erg->hauptmethode = NULL;
    erg->variablen = bis_feld_zgr(speicher, sizeof(IR_treiber_variable_t));
    erg->ip = 0;
    erg->läuft = 0;
    erg->rückgabe = 0;
    return erg;
}

g32 ir_treiber_starten(IR_treiber_t* treiber, BIS_feld_t anweisungen)
{
    treiber->anweisungen = anweisungen;
    treiber->hauptmethode = routine_finden(anweisungen, bis_text("Ausführen"));

    if (!treiber->hauptmethode)
    {
        fprintf(stdout, "Fehler: keine Hauptmethode 'Ausführen' gefunden\n");
        return 0;
    }

    treiber->läuft = 1;
    g32 erg = routine_ausführen(treiber, treiber->hauptmethode);
    treiber->läuft = 0;
    return erg;
}
