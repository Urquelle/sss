#include "spf/transformator.h"
#include "spf/asb.h"
#include <stdio.h>
#include <string.h>

static BIS_text_t bis_text_kopieren(BIS_speicher_t* s, BIS_text_t t)
{
    if (!t.daten) return bis_text("");
    char* neu = s->Anfordern(s, t.größe + 1);
    memcpy(neu, t.daten, t.größe);
    neu[t.größe] = '\0';
    return (BIS_text_t){ .daten = neu, .größe = t.größe, .länge = t.länge };
}

static IR_operator_t* ir_operator_variable(BIS_speicher_t* s, BIS_text_t name)
{
    IR_operator_t* op = s->Anfordern(s, sizeof(IR_operator_t));
    op->art = SPF_IR_OPERAND_ART_VARIABLE;
    op->wert = name;
    return op;
}

static IR_operator_t* ir_operator_konstante(BIS_speicher_t* s, BIS_text_t wert)
{
    IR_operator_t* op = s->Anfordern(s, sizeof(IR_operator_t));
    op->art = SPF_IR_OPERAND_ART_KONSTANTE;
    op->wert = wert;
    return op;
}

static SYN_knoten_t* asb_routine_finden(IR_transformator_t* t, BIS_text_t name)
{
    g32 anz = bis_feld_anzahl(t->asb->anweisungen);
    for (g32 i = 0; i < anz; ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(t->asb->anweisungen, i);
        if (!k || k->art != AST_KNOTEN_ANWEISUNG_DEKLARATION) continue;
        SYN_knoten_t* d = k->anweisung->deklaration.deklaration;
        if (!d || d->art != AST_KNOTEN_DEKLARATION_ROUTINE) continue;
        if (bis_feld_anzahl(d->deklaration->namen) < 1) continue;
        Syn_Ausdruck* n = bis_feld_zgr_element(d->deklaration->namen, 0);
        if (n && bis_text_ist_gleich(SynAusdr_Text(n).wert, name))
            return d;
    }
    return NULL;
}

static void ir_hinzufügen(IR_transformator_t* t, IR_knoten_t* k)
{
    if (t->aktuelle_routine)
    {
        bis_feld_zgr_hinzufügen(t->speicher,
            &t->aktuelle_routine->routine->rumpf, &k);
    }
    else
    {
        bis_feld_zgr_hinzufügen(t->speicher, &t->ir_anweisungen, &k);
    }
}

// ==================== VARIABLE / MARKIERUNG ====================

BIS_text_t ir_frische_variable(IR_transformator_t* t)
{
    char buf[64];
    sprintf(buf, "t%d", t->index++);
    return bis_text_kopieren(t->speicher, bis_text(buf));
}

BIS_text_t ir_frische_markierung(IR_transformator_t* t)
{
    char buf[64];
    sprintf(buf, "L%d", t->index++);
    return bis_text_kopieren(t->speicher, bis_text(buf));
}

// ==================== HILFSFUNKTIONEN ====================

IR_knoten_t* ir_load(BIS_speicher_t* speicher, BIS_text_t ziel, BIS_text_t adresse)
{
    IR_operator_t* op = ir_operator_variable(speicher, adresse);
    return ir_anweisung(speicher, SPF_IR_ANWEISUNG_ART_LADEN, ziel, NULL, op, NULL);
}

IR_knoten_t* ir_store(BIS_speicher_t* speicher, BIS_text_t adresse, BIS_text_t wert)
{
    IR_operator_t* op1 = ir_operator_variable(speicher, adresse);
    IR_operator_t* op2 = ir_operator_variable(speicher, wert);
    return ir_anweisung(speicher, SPF_IR_ANWEISUNG_ART_SPEICHERN, bis_text(""), NULL, op1, op2);
}

// ==================== ERSTELLUNG ====================

IR_transformator_t*
ir_transformator(BIS_speicher_t* speicher)
{
    IR_transformator_t* erg = speicher->Anfordern(speicher, sizeof(IR_transformator_t));
    erg->speicher = speicher;
    erg->index = 0;
    erg->ir_anweisungen = bis_feld_zgr(speicher, sizeof(IR_knoten_t*));
    erg->aktuelle_routine = NULL;
    return erg;
}

void ir_transformator_init(IR_transformator_t* transformator, SYN_asb_t* asb)
{
    transformator->asb = asb;
}

IR_knoten_t* ir_knoten(BIS_speicher_t* speicher, g32 art)
{
    IR_knoten_t* k = speicher->Anfordern(speicher, sizeof(IR_knoten_t));
    k->art = art;
    return k;
}

IR_knoten_t* ir_routine(BIS_speicher_t* speicher, SEM_symbol_t* symbol)
{
    IR_knoten_t* k = ir_knoten(speicher, IR_KNOTEN_ART_ROUTINE);
    k->routine = speicher->Anfordern(speicher, sizeof(IR_routine_t));
    k->routine->name = bis_text_kopieren(speicher, symbol->name);
    k->routine->rumpf = bis_feld_zgr(speicher, sizeof(IR_knoten_t*));
    return k;
}

IR_knoten_t* ir_anweisung(BIS_speicher_t* speicher, g32 art, BIS_text_t ziel,
                         SEM_datentyp_t* dt, IR_operator_t* op1, IR_operator_t* op2)
{
    IR_knoten_t* k = ir_knoten(speicher, IR_KNOTEN_ART_ANWEISUNG);
    k->anweisung = speicher->Anfordern(speicher, sizeof(IR_anweisung_t));
    k->anweisung->art = art;
    k->anweisung->ziel = ziel;
    k->anweisung->datentyp = dt;
    k->anweisung->operatoren[0] = op1;
    k->anweisung->operatoren[1] = op2;
    k->anweisung->markierungen[0] = bis_text("");
    k->anweisung->markierungen[1] = bis_text("");
    return k;
}

// ==================== OPERATOR-MAPPING ====================

static g32 binär_op_zu_ir(g32 bin_op)
{
    switch (bin_op)
    {
        case AST_AUSDRUCK_BINÄR_ADDITION:       return SPF_IR_ANWEISUNG_ART_ADDITION;
        case AST_AUSDRUCK_BINÄR_SUBTRAKTION:    return SPF_IR_ANWEISUNG_ART_SUBTRAKTION;
        case AST_AUSDRUCK_BINÄR_MULTIPLIKATION: return SPF_IR_ANWEISUNG_ART_MULTIPLIKATION;
        case AST_AUSDRUCK_BINÄR_DIVISION:       return SPF_IR_ANWEISUNG_ART_DIVISION;
        case AST_AUSDRUCK_BINÄR_GLEICH:         return SPF_IR_ANWEISUNG_ART_GLEICH;
        case AST_AUSDRUCK_BINÄR_UNGLEICH:       return SPF_IR_ANWEISUNG_ART_UNGLEICH;
        case AST_AUSDRUCK_BINÄR_KLEINER:        return SPF_IR_ANWEISUNG_ART_KLEINER;
        case AST_AUSDRUCK_BINÄR_KLEINER_GLEICH: return SPF_IR_ANWEISUNG_ART_KLEINER_GLEICH;
        case AST_AUSDRUCK_BINÄR_GRÖẞER:         return SPF_IR_ANWEISUNG_ART_GRÖSSER;
        case AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH:  return SPF_IR_ANWEISUNG_ART_GRÖSSER_GLEICH;
        default:                                return SPF_IR_ANWEISUNG_ART_UNBEKANNT;
    }
}

static g32 zuweisung_op_zu_ir(g32 op_art)
{
    switch (op_art)
    {
        case SPF_GLIED_ZUWEISUNG_PLUS:     return SPF_IR_ANWEISUNG_ART_ADDITION;
        case SPF_GLIED_ZUWEISUNG_MINUS:    return SPF_IR_ANWEISUNG_ART_SUBTRAKTION;
        case SPF_GLIED_ZUWEISUNG_STERN:    return SPF_IR_ANWEISUNG_ART_MULTIPLIKATION;
        case SPF_GLIED_ZUWEISUNG_PISA:     return SPF_IR_ANWEISUNG_ART_DIVISION;
        default:                           return SPF_IR_ANWEISUNG_ART_UNBEKANNT;
    }
}

static g32 unär_op_zu_ir(g32 un_op)
{
    switch (un_op)
    {
        case AST_AUSDRUCK_UNÄR_MINUS:        return SPF_IR_ANWEISUNG_ART_MINUS;
        case AST_AUSDRUCK_UNÄR_NEGIERUNG:    return SPF_IR_ANWEISUNG_ART_NICHT;
        case AST_AUSDRUCK_UNÄR_INVERTIERUNG: return SPF_IR_ANWEISUNG_ART_NICHT;
        default:                             return SPF_IR_ANWEISUNG_ART_UNBEKANNT;
    }
}

// ==================== L-VALUE ADRESSE ====================

BIS_text_t emit_lvalue_adresse(IR_transformator_t* t, Syn_Ausdruck* ausdruck, IR_knoten_t* routine)
{
    if (!Ausdruck_Gültig(ausdruck))
    {
        return bis_text("ungültig_adresse");
    }

    switch (ausdruck->art)
    {
        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
            if (ausdruck->ausdruck == NULL)
            {
                return bis_text("unbekannt");
            }

            return ausdruck->symbol
                   ? ausdruck->symbol->name
                   : bis_text("unbekannt");

        case AST_KNOTEN_AUSDRUCK_INDEX:
            return ir_frische_variable(t);

        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            Syn_Ausdruck* basis = ausdruck->ausdruck->eigenschaft.basis;
            Syn_Ausdruck* eigenschaft = ausdruck->ausdruck->eigenschaft.eigenschaft;
            BIS_text_t basis_name = emit_lvalue_adresse(t, basis, routine);
            BIS_text_t field_name = eigenschaft->symbol
                                  ? eigenschaft->symbol->name
                                  : bis_text("?");
            char buf[256];
            snprintf(buf, sizeof(buf), "%.*s.%.*s",
                (int)basis_name.größe, basis_name.daten,
                (int)field_name.größe, field_name.daten);
            return bis_text_kopieren(t->speicher, bis_text(buf));
        }

        default:
            return emit_ausdruck(t, ausdruck, routine);
    }
}

// ==================== AUSDRUCK (R-Value) ====================

BIS_text_t emit_ausdruck(IR_transformator_t* t, Syn_Ausdruck* ausdruck, IR_knoten_t* routine)
{
    if (!Ausdruck_Gültig(ausdruck)) return bis_text("ungültig");

    switch (ausdruck->art)
    {
        case AST_KNOTEN_AUSDRUCK_GANZZAHL:
        {
            BIS_text_t dest = ir_frische_variable(t);
            char buf[32];
            sprintf(buf, "%d", ausdruck->wert->wert_g32);
            IR_operator_t* op = ir_operator_konstante(t->speicher,
                bis_text_kopieren(t->speicher, bis_text(buf)));
            IR_knoten_t* k = ir_anweisung(t->speicher,
                SPF_IR_ANWEISUNG_ART_KONSTANTE, dest,
                ausdruck->datentyp, op, NULL);
            ir_hinzufügen(t, k);
            return dest;
        }

        case AST_KNOTEN_AUSDRUCK_TEXT:
        {
            BIS_text_t dest = ir_frische_variable(t);
            BIS_text_t txt = ausdruck->ausdruck->text.wert;
            IR_operator_t* op = ir_operator_konstante(t->speicher,
                bis_text_kopieren(t->speicher, txt));
            IR_knoten_t* k = ir_anweisung(t->speicher,
                SPF_IR_ANWEISUNG_ART_KONSTANTE, dest,
                ausdruck->datentyp, op, NULL);
            ir_hinzufügen(t, k);
            return dest;
        }

        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            BIS_text_t dest = ir_frische_variable(t);
            BIS_text_t name = ausdruck->symbol
                            ? ausdruck->symbol->name
                            : bis_text("unbekannt");
            IR_operator_t* op = ir_operator_variable(t->speicher, name);
            IR_knoten_t* k = ir_anweisung(t->speicher,
                SPF_IR_ANWEISUNG_ART_LADEN, dest,
                ausdruck->datentyp, op, NULL);
            ir_hinzufügen(t, k);
            return dest;
        }

        case AST_KNOTEN_AUSDRUCK_BINÄR:
        {
            BIS_text_t l = emit_ausdruck(t, ausdruck->ausdruck->binär.links, routine);
            BIS_text_t r = emit_ausdruck(t, ausdruck->ausdruck->binär.rechts, routine);
            BIS_text_t dest = ir_frische_variable(t);
            g32 ir_art = binär_op_zu_ir(ausdruck->ausdruck->binär.op);
            IR_operator_t* op1 = ir_operator_variable(t->speicher, l);
            IR_operator_t* op2 = ir_operator_variable(t->speicher, r);
            IR_knoten_t* k = ir_anweisung(t->speicher, ir_art, dest,
                ausdruck->datentyp, op1, op2);
            ir_hinzufügen(t, k);
            return dest;
        }

        case AST_KNOTEN_AUSDRUCK_UNÄR:
        {
            BIS_text_t operand = emit_ausdruck(t, ausdruck->ausdruck->unär.ausdruck, routine);
            BIS_text_t dest = ir_frische_variable(t);
            g32 ir_art = unär_op_zu_ir(ausdruck->ausdruck->unär.op);
            IR_operator_t* op1 = ir_operator_variable(t->speicher, operand);
            IR_knoten_t* k = ir_anweisung(t->speicher, ir_art, dest,
                ausdruck->datentyp, op1, NULL);
            ir_hinzufügen(t, k);
            return dest;
        }

        case AST_KNOTEN_AUSDRUCK_AUFRUF:
        {
            BIS_text_t dest = ir_frische_variable(t);
            BIS_text_t name = bis_text("unbekannt");
            Syn_Ausdruck* aufruf_basis = ausdruck->ausdruck->aufruf.basis;
            if (aufruf_basis && aufruf_basis->ausdruck && aufruf_basis->symbol)
            {
                name = aufruf_basis->symbol->name;

                SYN_knoten_t* rd = asb_routine_finden(t, name);
                if (rd && rd->deklaration && rd->deklaration->routine.ausdruck)
                {
                    SYN_ausdruck_t* ra = rd->deklaration->routine.ausdruck->ausdruck;
                    if (ra)
                    {
                        g32 p_anz = bis_feld_anzahl(ra->routine.parameter);
                        g32 a_anz = bis_feld_anzahl(ausdruck->ausdruck->aufruf.argumente);
                        g32 anz = p_anz < a_anz ? p_anz : a_anz;
                        for (g32 i = 0; i < anz; ++i)
                        {
                            Syn_Deklaration* p = bis_feld_zgr_element(ra->routine.parameter, i);
                            SYN_knoten_t* arg = bis_feld_zgr_element(ausdruck->ausdruck->aufruf.argumente, i);
                            if (p && p->symbol && arg)
                            {
                                BIS_text_t arg_val = emit_ausdruck(t, arg, routine);
                                IR_operator_t* ziel = ir_operator_variable(t->speicher, p->symbol->name);
                                IR_operator_t* wert = ir_operator_variable(t->speicher, arg_val);
                                IR_knoten_t* store = ir_anweisung(t->speicher,
                                    SPF_IR_ANWEISUNG_ART_SPEICHERN, bis_text(""),
                                    arg->datentyp, ziel, wert);
                                ir_hinzufügen(t, store);
                            }
                        }
                    }
                }
            }
            IR_operator_t* op = ir_operator_variable(t->speicher, name);
            IR_knoten_t* k = ir_anweisung(t->speicher,
                SPF_IR_ANWEISUNG_ART_AUFRUF, dest,
                ausdruck->datentyp, op, NULL);
            ir_hinzufügen(t, k);
            return dest;
        }

        case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
            return ir_frische_variable(t);

        case AST_KNOTEN_AUSDRUCK_INDEX:
        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            BIS_text_t adresse = emit_lvalue_adresse(t, ausdruck, routine);
            BIS_text_t dest = ir_frische_variable(t);
            IR_operator_t* op = ir_operator_variable(t->speicher, adresse);
            IR_knoten_t* k = ir_anweisung(t->speicher,
                SPF_IR_ANWEISUNG_ART_LADEN, dest,
                ausdruck->datentyp, op, NULL);
            ir_hinzufügen(t, k);
            return dest;
        }

        default:
            return ir_frische_variable(t);
    }
}

// ==================== ZUWEISUNG ====================

static void emit_zuweisung(IR_transformator_t* t, Syn_Anweisung* anw, IR_knoten_t* routine)
{
    if (!anw) return;

    Syn_Ausdruck* links  = anw->anweisung->zuweisung.links;
    Syn_Ausdruck* rechts = anw->anweisung->zuweisung.rechts;
    SPF_glied_t* op = anw->anweisung->zuweisung.op;

    if (op && op->art != SPF_GLIED_ZUWEISUNG)
    {
        g32 ir_op = zuweisung_op_zu_ir(op->art);
        BIS_text_t lvalue_adresse = emit_lvalue_adresse(t, links, routine);
        BIS_text_t lvalue = emit_ausdruck(t, links, routine);
        BIS_text_t rvalue = emit_ausdruck(t, rechts, routine);
        BIS_text_t dest = ir_frische_variable(t);
        IR_operator_t* a_op1 = ir_operator_variable(t->speicher, lvalue);
        IR_operator_t* a_op2 = ir_operator_variable(t->speicher, rvalue);
        IR_knoten_t* ak = ir_anweisung(t->speicher, ir_op, dest,
            rechts->datentyp, a_op1, a_op2);
        ir_hinzufügen(t, ak);
        IR_operator_t* s_op1 = ir_operator_variable(t->speicher, lvalue_adresse);
        IR_operator_t* s_op2 = ir_operator_variable(t->speicher, dest);
        IR_knoten_t* store = ir_anweisung(t->speicher,
            SPF_IR_ANWEISUNG_ART_SPEICHERN, bis_text(""),
            rechts->datentyp, s_op1, s_op2);
        ir_hinzufügen(t, store);
    }
    else
    {
        BIS_text_t lvalue_adresse = emit_lvalue_adresse(t, links, routine);
        BIS_text_t rvalue = emit_ausdruck(t, rechts, routine);
        IR_operator_t* op1 = ir_operator_variable(t->speicher, lvalue_adresse);
        IR_operator_t* op2 = ir_operator_variable(t->speicher, rvalue);
        IR_knoten_t* store = ir_anweisung(t->speicher,
            SPF_IR_ANWEISUNG_ART_SPEICHERN, bis_text(""),
            rechts->datentyp, op1, op2);
        ir_hinzufügen(t, store);
    }
}

// ==================== KONTROLLFLUSS ====================

static void emit_markierung(IR_transformator_t* t, BIS_text_t name)
{
    IR_knoten_t* k = ir_anweisung(t->speicher,
        SPF_IR_ANWEISUNG_ART_MARKIERUNG, name, NULL, NULL, NULL);
    ir_hinzufügen(t, k);
}

static void emit_sprung(IR_transformator_t* t, BIS_text_t ziel)
{
    IR_knoten_t* k = ir_anweisung(t->speicher,
        SPF_IR_ANWEISUNG_ART_SPRUNG, bis_text(""), NULL, NULL, NULL);
    k->anweisung->markierungen[0] = ziel;
    ir_hinzufügen(t, k);
}

static void emit_sprung_b(IR_transformator_t* t, IR_operator_t* bedingung,
                          BIS_text_t wahr, BIS_text_t falsch)
{
    IR_knoten_t* k = ir_anweisung(t->speicher,
        SPF_IR_ANWEISUNG_ART_SPRUNG_B, bis_text(""), NULL, bedingung, NULL);
    k->anweisung->markierungen[0] = wahr;
    k->anweisung->markierungen[1] = falsch;
    ir_hinzufügen(t, k);
}

// ==================== ANWEISUNG ====================

void ir_transformator_anweisung_verarbeiten(
    BIS_speicher_t* speicher,
    IR_transformator_t* t,
    IR_knoten_t* routine,
    Syn_Anweisung* anw)
{
    if (!anw) return;

    switch (anw->art)
    {
        case AST_KNOTEN_ANWEISUNG_ZUWEISUNG:
        {
            emit_zuweisung(t, anw, routine);
        } break;

        case AST_KNOTEN_ANWEISUNG_AUSDRUCK:
        {
            emit_ausdruck(t, anw->anweisung->ausdruck.ausdruck, routine);
        } break;

        case AST_KNOTEN_ANWEISUNG_BLOCK:
        {
            g32 anz = bis_feld_anzahl(anw->anweisung->block.anweisungen);
            for (g32 i = 0; i < anz; ++i)
            {
                Syn_Anweisung* kind = bis_feld_zgr_element(
                    anw->anweisung->block.anweisungen, i);
                ir_transformator_anweisung_verarbeiten(speicher, t, routine, kind);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_WENN:
        {
            BIS_text_t dann_mark = ir_frische_markierung(t);
            BIS_text_t end_mark = ir_frische_markierung(t);
            Syn_Ausdruck* bedingung = anw->anweisung->wenn.bedingung;
            Syn_Anweisung* rumpf = anw->anweisung->wenn.rumpf;
            Syn_Anweisung* altern = anw->anweisung->wenn.alternative;

            BIS_text_t bed_op = emit_ausdruck(t, bedingung, routine);
            IR_operator_t* bed_op_op = ir_operator_variable(t->speicher, bed_op);

            if (altern)
            {
                BIS_text_t sonst_mark = ir_frische_markierung(t);
                emit_sprung_b(t, bed_op_op, dann_mark, sonst_mark);
                emit_markierung(t, dann_mark);
                ir_transformator_anweisung_verarbeiten(speicher, t, routine, rumpf);
                emit_sprung(t, end_mark);
                emit_markierung(t, sonst_mark);
                ir_transformator_anweisung_verarbeiten(speicher, t, routine, altern);
            }
            else
            {
                emit_sprung_b(t, bed_op_op, dann_mark, end_mark);
                emit_markierung(t, dann_mark);
                ir_transformator_anweisung_verarbeiten(speicher, t, routine, rumpf);
            }

            emit_markierung(t, end_mark);
        } break;

        case AST_KNOTEN_ANWEISUNG_SOLANGE:
        {
            BIS_text_t begin_mark = ir_frische_markierung(t);
            BIS_text_t koerper_mark = ir_frische_markierung(t);
            BIS_text_t end_mark = ir_frische_markierung(t);
            Syn_Ausdruck* bedingung = anw->anweisung->solange.bedingung;
            Syn_Anweisung* rumpf = anw->anweisung->solange.rumpf;

            emit_markierung(t, begin_mark);
            BIS_text_t bed_op = emit_ausdruck(t, bedingung, routine);
            IR_operator_t* bed_op_op = ir_operator_variable(t->speicher, bed_op);
            emit_sprung_b(t, bed_op_op, koerper_mark, end_mark);
            emit_markierung(t, koerper_mark);
            ir_transformator_anweisung_verarbeiten(speicher, t, routine, rumpf);
            emit_sprung(t, begin_mark);
            emit_markierung(t, end_mark);
        } break;

        case AST_KNOTEN_ANWEISUNG_FÜR:
        {
            Syn_Ausdruck* index = anw->anweisung->für.index;
            Syn_Ausdruck* bedingung = anw->anweisung->für.bedingung;
            Syn_Anweisung* rumpf = anw->anweisung->für.rumpf;

            if (index && bedingung && bedingung->art == AST_KNOTEN_AUSDRUCK_REIHE)
            {
                BIS_text_t var_name = index->symbol ? index->symbol->name : bis_text("i");
                Syn_Ausdruck* min_ast = bedingung->ausdruck->reihe.min;
                Syn_Ausdruck* max_ast = bedingung->ausdruck->reihe.max;

                BIS_text_t beginn = ir_frische_markierung(t);
                BIS_text_t rumpf_mark = ir_frische_markierung(t);
                BIS_text_t end_mark = ir_frische_markierung(t);

                IR_knoten_t* k_id = ir_anweisung(speicher,
                    SPF_IR_ANWEISUNG_ART_IDENTITÄT, var_name,
                    NULL, NULL, NULL);
                ir_hinzufügen(t, k_id);

                BIS_text_t min_op = emit_ausdruck(t, min_ast, routine);
                IR_operator_t* s1 = ir_operator_variable(t->speicher, var_name);
                IR_operator_t* s2 = ir_operator_variable(t->speicher, min_op);
                IR_knoten_t* init = ir_anweisung(speicher,
                    SPF_IR_ANWEISUNG_ART_SPEICHERN, bis_text(""),
                    NULL, s1, s2);
                ir_hinzufügen(t, init);

                emit_markierung(t, beginn);

                BIS_text_t max_op = emit_ausdruck(t, max_ast, routine);
                BIS_text_t lv = emit_ausdruck(t, index, routine);
                BIS_text_t bed_dest = ir_frische_variable(t);
                IR_operator_t* b1 = ir_operator_variable(t->speicher, lv);
                IR_operator_t* b2 = ir_operator_variable(t->speicher, max_op);
                IR_knoten_t* bed = ir_anweisung(speicher,
                    SPF_IR_ANWEISUNG_ART_KLEINER_GLEICH, bed_dest,
                    NULL, b1, b2);
                ir_hinzufügen(t, bed);

                IR_operator_t* bed_op = ir_operator_variable(t->speicher, bed_dest);
                emit_sprung_b(t, bed_op, rumpf_mark, end_mark);
                emit_markierung(t, rumpf_mark);

                ir_transformator_anweisung_verarbeiten(speicher, t, routine, rumpf);

                BIS_text_t lv2 = emit_ausdruck(t, index, routine);
                BIS_text_t eins = ir_frische_variable(t);
                char eins_buf[8];
                sprintf(eins_buf, "1");
                IR_operator_t* eins_op = ir_operator_konstante(t->speicher,
                    bis_text_kopieren(t->speicher, bis_text(eins_buf)));
                IR_knoten_t* eins_k = ir_anweisung(t->speicher,
                    SPF_IR_ANWEISUNG_ART_KONSTANTE, eins,
                    NULL, eins_op, NULL);
                ir_hinzufügen(t, eins_k);

                BIS_text_t ink_dest = ir_frische_variable(t);
                IR_operator_t* i1 = ir_operator_variable(t->speicher, lv2);
                IR_operator_t* i2 = ir_operator_variable(t->speicher, eins);
                IR_knoten_t* ink = ir_anweisung(t->speicher,
                    SPF_IR_ANWEISUNG_ART_ADDITION, ink_dest,
                    NULL, i1, i2);
                ir_hinzufügen(t, ink);

                IR_operator_t* st1 = ir_operator_variable(t->speicher, var_name);
                IR_operator_t* st2 = ir_operator_variable(t->speicher, ink_dest);
                IR_knoten_t* store = ir_anweisung(speicher,
                    SPF_IR_ANWEISUNG_ART_SPEICHERN, bis_text(""),
                    NULL, st1, st2);
                ir_hinzufügen(t, store);

                emit_sprung(t, beginn);
                emit_markierung(t, end_mark);
            }
            else
            {
                BIS_text_t begin_mark = ir_frische_markierung(t);
                BIS_text_t koerper_mark = ir_frische_markierung(t);
                BIS_text_t end_mark   = ir_frische_markierung(t);

                emit_markierung(t, begin_mark);
                BIS_text_t bed_op = emit_ausdruck(t, bedingung, routine);
                IR_operator_t* bed_op_op = ir_operator_variable(t->speicher, bed_op);
                emit_sprung_b(t, bed_op_op, koerper_mark, end_mark);
                emit_markierung(t, koerper_mark);
                ir_transformator_anweisung_verarbeiten(speicher, t, routine, rumpf);
                emit_sprung(t, begin_mark);
                emit_markierung(t, end_mark);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_RES:
        {
            BIS_text_t wert = emit_ausdruck(t,
                anw->anweisung->res.ausdruck, routine);
            IR_operator_t* op = ir_operator_variable(t->speicher, wert);
            IR_knoten_t* k = ir_anweisung(t->speicher,
                SPF_IR_ANWEISUNG_ART_RES, bis_text(""), NULL, op, NULL);
            ir_hinzufügen(t, k);
        } break;

        case AST_KNOTEN_ANWEISUNG_AUSGABE:
        {
            BIS_text_t wert = emit_ausdruck(t,
                anw->anweisung->ausgabe.ausdruck, routine);
            IR_operator_t* op = ir_operator_variable(t->speicher, wert);
            IR_knoten_t* k = ir_anweisung(t->speicher,
                SPF_IR_ANWEISUNG_ART_AUSGABE, bis_text(""),
                anw->anweisung->ausgabe.ausdruck->datentyp, op, NULL);
            ir_hinzufügen(t, k);
        } break;

        case AST_KNOTEN_ANWEISUNG_SPRUNG:
        {
            BIS_text_t ziel = SynAusdr_Text(
                SynAnw_Sprung(anw).markierung).wert;

            emit_sprung(t, ziel);
        } break;

        case AST_KNOTEN_ANWEISUNG_MARKIERUNG:
        {
            BIS_text_t name = anw->anweisung->markierung.markierung;
            emit_markierung(t, name);
        } break;

        case AST_KNOTEN_ANWEISUNG_WEITER:
        case AST_KNOTEN_ANWEISUNG_RAUS:
            break;

        case AST_KNOTEN_ANWEISUNG_DEKLARATION:
        {
            ir_transformator_deklaration_verarbeiten(speicher, t,
                routine, anw);
        } break;

        default:
            break;
    }
}

// ==================== DEKLARATION ====================

void ir_transformator_deklaration_verarbeiten(
    BIS_speicher_t* speicher,
    IR_transformator_t* t,
    IR_knoten_t* routine,
    SYN_knoten_t* knoten)
{
    if (!knoten) return;

    SYN_anweisung_t* anw = knoten->anweisung;
    Syn_Deklaration* d = anw->deklaration.deklaration;

    if (d == NULL) return;

    switch (d->art)
    {
        case AST_KNOTEN_DEKLARATION_VARIABLE:
        {
            if (d->symbol == NULL) break;

            IR_knoten_t* k = ir_anweisung(speicher,
                SPF_IR_ANWEISUNG_ART_IDENTITÄT, d->symbol->name,
                knoten->datentyp, NULL, NULL);
            ir_hinzufügen(t, k);

            Syn_Ausdruck* init = d->deklaration->initialisierung;
            if (init && Ausdruck_Gültig(init))
            {
                if (init->art == AST_KNOTEN_AUSDRUCK_KOMPOSITUM)
                {
                    BIS_text_t base_name = d->symbol->name;
                    g32 f_anz = bis_feld_anzahl(init->ausdruck->kompositum.eigenschaften);
                    for (g32 i = 0; i < f_anz; ++i)
                    {
                        SYN_ausdruck_kompositum_eigenschaft_t* f =
                            bis_feld_zgr_element(init->ausdruck->kompositum.eigenschaften, i);
                        BIS_text_t fval = emit_ausdruck(t, f->ausdruck, routine);
                        char buf[256];
                        snprintf(buf, sizeof(buf), "%.*s.%.*s",
                            (int)base_name.größe, base_name.daten,
                            (int)f->name.größe, f->name.daten);
                        BIS_text_t addr = bis_text_kopieren(t->speicher, bis_text(buf));
                        IR_operator_t* op1 = ir_operator_variable(t->speicher, addr);
                        IR_operator_t* op2 = ir_operator_variable(t->speicher, fval);
                        IR_knoten_t* store = ir_anweisung(speicher,
                            SPF_IR_ANWEISUNG_ART_SPEICHERN, bis_text(""),
                            f->ausdruck->datentyp, op1, op2);
                        ir_hinzufügen(t, store);
                    }
                }
                else
                {
                    BIS_text_t rvalue = emit_ausdruck(t, init, routine);
                    IR_operator_t* op1 = ir_operator_variable(t->speicher,
                        d->symbol->name);
                    IR_operator_t* op2 = ir_operator_variable(t->speicher, rvalue);
                    IR_knoten_t* store = ir_anweisung(speicher,
                        SPF_IR_ANWEISUNG_ART_SPEICHERN, bis_text(""),
                        init->datentyp, op1, op2);
                    ir_hinzufügen(t, store);
                }
            }
        } break;

        case AST_KNOTEN_DEKLARATION_SCHABLONE:
            break;

        case AST_KNOTEN_DEKLARATION_ROUTINE:
        {
            if (d->symbol == NULL) break;

            IR_knoten_t* neue_routine = ir_routine(speicher, d->symbol);
            IR_knoten_t* vorherige_routine = t->aktuelle_routine;
            t->aktuelle_routine = neue_routine;

            SYN_ausdruck_t* routine_ausdruck = d->deklaration->routine.ausdruck->ausdruck;

            g32 p_anz = bis_feld_anzahl(routine_ausdruck->routine.parameter);
            for (g32 i = 0; i < p_anz; ++i)
            {
                Syn_Deklaration* p = bis_feld_zgr_element(routine_ausdruck->routine.parameter, i);
                if (p && p->symbol)
                {
                    IR_knoten_t* k = ir_anweisung(speicher,
                        SPF_IR_ANWEISUNG_ART_IDENTITÄT,
                        p->symbol->name,
                        p->datentyp, NULL, NULL);
                    ir_hinzufügen(t, k);
                }
            }

            ir_transformator_anweisung_verarbeiten(speicher, t, neue_routine, routine_ausdruck->routine.rumpf);
            t->aktuelle_routine = vorherige_routine;
            ir_hinzufügen(t, neue_routine);
        } break;
    }
}

void ir_transformator_starten(BIS_speicher_t* speicher, IR_transformator_t* t)
{
    g32 anz = bis_feld_anzahl(t->asb->anweisungen);
    for (g32 i = 0; i < anz; ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(t->asb->anweisungen, i);
        if (k->art == AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            ir_transformator_deklaration_verarbeiten(speicher, t, NULL, k);
        }
        else
        {
            ir_transformator_anweisung_verarbeiten(speicher, t,
                t->aktuelle_routine, k);
        }
    }
}

// ==================== AUSGABE ====================

static const char* ir_art_name(g32 art)
{
    switch (art)
    {
        case SPF_IR_ANWEISUNG_ART_KONSTANTE:             return "const";
        case SPF_IR_ANWEISUNG_ART_IDENTITÄT:             return "id";
        case SPF_IR_ANWEISUNG_ART_LADEN:                 return "load";
        case SPF_IR_ANWEISUNG_ART_SPEICHERN:             return "store";
        case SPF_IR_ANWEISUNG_ART_LADEN_EIGENSCHAFT:     return "load.eig";
        case SPF_IR_ANWEISUNG_ART_SPEICHERN_EIGENSCHAFT: return "store.eig";
        case SPF_IR_ANWEISUNG_ART_VERZWEIGUNG:           return "br";
        case SPF_IR_ANWEISUNG_ART_SPRUNG:                return "jmp";
        case SPF_IR_ANWEISUNG_ART_ADDITION:              return "add";
        case SPF_IR_ANWEISUNG_ART_SUBTRAKTION:           return "sub";
        case SPF_IR_ANWEISUNG_ART_MULTIPLIKATION:        return "mul";
        case SPF_IR_ANWEISUNG_ART_DIVISION:              return "div";
        case SPF_IR_ANWEISUNG_ART_AUFRUF:                return "call";
        case SPF_IR_ANWEISUNG_ART_GLEICH:                return "eq";
        case SPF_IR_ANWEISUNG_ART_UNGLEICH:              return "ne";
        case SPF_IR_ANWEISUNG_ART_KLEINER:               return "lt";
        case SPF_IR_ANWEISUNG_ART_KLEINER_GLEICH:        return "le";
        case SPF_IR_ANWEISUNG_ART_GRÖSSER:               return "gt";
        case SPF_IR_ANWEISUNG_ART_GRÖSSER_GLEICH:        return "ge";
        case SPF_IR_ANWEISUNG_ART_NICHT:                 return "not";
        case SPF_IR_ANWEISUNG_ART_UND:                   return "and";
        case SPF_IR_ANWEISUNG_ART_ODER:                  return "or";
        case SPF_IR_ANWEISUNG_ART_MINUS:                 return "neg";
        case SPF_IR_ANWEISUNG_ART_MARKIERUNG:            return "";
        case SPF_IR_ANWEISUNG_ART_SPRUNG_B:              return "br";
        case SPF_IR_ANWEISUNG_ART_RES:                   return "ret";
        case SPF_IR_ANWEISUNG_ART_AUSGABE:               return "print";
        case SPF_IR_ANWEISUNG_ART_NICHT_TUN:             return "nop";
        default:                                         return "???";
    }
}

static void ir_operand_ausgeben(IR_operator_t* op, FILE* ausgabe)
{
    if (!op) return;
    switch (op->art)
    {
        case SPF_IR_OPERAND_ART_VARIABLE:
            bis_text_ausgeben(op->wert, ausgabe);
            break;
        case SPF_IR_OPERAND_ART_KONSTANTE:
            bis_text_ausgeben(op->wert, ausgabe);
            break;
    }
}

void ir_ausgeben(BIS_feld_t anweisungen, FILE* ausgabe)
{
    g32 anz = bis_feld_anzahl(anweisungen);

    for (g32 i = 0; i < anz; ++i)
    {
        IR_knoten_t* k = *(IR_knoten_t**)bis_feld_zgr_element(anweisungen, i);

        if (k->art == IR_KNOTEN_ART_ROUTINE)
        {
            fprintf(ausgabe, "\nRoutine: ");
            bis_text_ausgeben(k->routine->name, ausgabe);
            fprintf(ausgabe, "\n");
            ir_ausgeben(k->routine->rumpf, ausgabe);
            continue;
        }

        if (k->art != IR_KNOTEN_ART_ANWEISUNG) continue;

        IR_anweisung_t* a = k->anweisung;

        if (a->art == SPF_IR_ANWEISUNG_ART_MARKIERUNG)
        {
            fprintf(ausgabe, "  ");
            bis_text_ausgeben(a->ziel, ausgabe);
            fprintf(ausgabe, ":\n");
            continue;
        }

        fprintf(ausgabe, "    ");

        if (a->ziel.daten && a->ziel.größe > 0)
        {
            bis_text_ausgeben(a->ziel, ausgabe);
            fprintf(ausgabe, " = ");
        }

        fprintf(ausgabe, "%s", ir_art_name(a->art));

        if (a->operatoren[0] && a->operatoren[0]->art != 0)
        {
            fprintf(ausgabe, " ");
            ir_operand_ausgeben(a->operatoren[0], ausgabe);
        }

        if (a->operatoren[1] && a->operatoren[1]->art != 0)
        {
            fprintf(ausgabe, ", ");
            ir_operand_ausgeben(a->operatoren[1], ausgabe);
        }

        if (a->markierungen[0].daten && a->markierungen[0].größe > 0)
        {
            fprintf(ausgabe, " .");
            bis_text_ausgeben(a->markierungen[0], ausgabe);
        }

        if (a->markierungen[1].daten && a->markierungen[1].größe > 0)
        {
            fprintf(ausgabe, ", .");
            bis_text_ausgeben(a->markierungen[1], ausgabe);
        }

        fprintf(ausgabe, "\n");
    }
}
