#include "spf/transformator.h"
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

static void ir_hinzufügen(IR_transformator_t* t, IR_knoten_t* k)
{
    bis_feld_zgr_hinzufügen(t->speicher, &t->ir_anweisungen, &k);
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
    return ir_anweisung(speicher, SPF_IR_ANWEISUNG_ART_LOAD, ziel, NULL, op, NULL);
}

IR_knoten_t* ir_store(BIS_speicher_t* speicher, BIS_text_t adresse, BIS_text_t wert)
{
    IR_operator_t* op1 = ir_operator_variable(speicher, adresse);
    IR_operator_t* op2 = ir_operator_variable(speicher, wert);
    return ir_anweisung(speicher, SPF_IR_ANWEISUNG_ART_STORE, bis_text(""), NULL, op1, op2);
}

// ==================== ERSTELLUNG ====================

IR_transformator_t*
ir_transformator(BIS_speicher_t* speicher)
{
    IR_transformator_t* erg = speicher->Anfordern(speicher, sizeof(IR_transformator_t));
    erg->speicher = speicher;
    erg->index = 0;
    erg->knoten = bis_feld_zgr(speicher, sizeof(SEM_knoten_t));
    erg->ir_anweisungen = bis_feld_zgr(speicher, sizeof(IR_knoten_t));
    erg->aktuelle_routine = NULL;
    return erg;
}

void ir_transformator_init(IR_transformator_t* t, BIS_Feld(SEM_knoten_t*) knoten)
{
    t->knoten = knoten;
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

static g32 unär_op_zu_ir(g32 un_op)
{
    switch (un_op)
    {
        case AST_AUSDRUCK_UNÄR_MINUS:       return SPF_IR_ANWEISUNG_ART_MINUS;
        case AST_AUSDRUCK_UNÄR_NEGIERUNG:   return SPF_IR_ANWEISUNG_ART_NICHT;
        case AST_AUSDRUCK_UNÄR_INVERTIERUNG: return SPF_IR_ANWEISUNG_ART_NICHT;
        default:                             return SPF_IR_ANWEISUNG_ART_UNBEKANNT;
    }
}

// ==================== L-VALUE ADRESSE ====================

BIS_text_t emit_lvalue_adresse(IR_transformator_t* t, Sem_Ausdruck* ausdruck, IR_knoten_t* routine)
{
    if (!sem_ausdruck_gültig(ausdruck))
    {
        return bis_text("ungültig_adresse");
    }

    switch (ausdruck->art)
    {
        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
            if (ausdruck->ausdruck == NULL || ausdruck->ausdruck->operand == NULL)
            {
                return bis_text("unbekannt");
            }
            return ausdruck->ausdruck->operand->symbol
                   ? ausdruck->ausdruck->operand->symbol->name
                   : bis_text("unbekannt");

        case AST_KNOTEN_AUSDRUCK_INDEX:
        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
            return ir_frische_variable(t);

        default:
            return emit_ausdruck(t, ausdruck, routine);
    }
}

// ==================== AUSDRUCK (R-Value) ====================

BIS_text_t emit_ausdruck(IR_transformator_t* t, Sem_Ausdruck* ausdruck, IR_knoten_t* routine)
{
    if (!sem_ausdruck_gültig(ausdruck)) return bis_text("ungültig");

    switch (ausdruck->art)
    {
        case AST_KNOTEN_AUSDRUCK_GANZZAHL:
        {
            BIS_text_t dest = ir_frische_variable(t);
            char buf[32];
            sprintf(buf, "%d", ausdruck->ausdruck->operand->wert->wert_g32);
            IR_operator_t* op = ir_operator_konstante(t->speicher,
                bis_text_kopieren(t->speicher, bis_text(buf)));
            IR_knoten_t* k = ir_anweisung(t->speicher,
                SPF_IR_ANWEISUNG_ART_KONSTANTE, dest,
                ausdruck->ausdruck->operand->datentyp, op, NULL);
            ir_hinzufügen(t, k);
            return dest;
        }

        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            BIS_text_t dest = ir_frische_variable(t);
            BIS_text_t name = ausdruck->ausdruck->operand->symbol
                            ? ausdruck->ausdruck->operand->symbol->name
                            : bis_text("unbekannt");
            IR_operator_t* op = ir_operator_variable(t->speicher, name);
            IR_knoten_t* k = ir_anweisung(t->speicher,
                SPF_IR_ANWEISUNG_ART_LOAD, dest,
                ausdruck->ausdruck->operand->datentyp, op, NULL);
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
                ausdruck->ausdruck->operand->datentyp, op1, op2);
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
                ausdruck->ausdruck->operand->datentyp, op1, NULL);
            ir_hinzufügen(t, k);
            return dest;
        }

        case AST_KNOTEN_AUSDRUCK_AUFRUF:
        {
            BIS_text_t dest = ir_frische_variable(t);
            BIS_text_t name = bis_text("unbekannt");
            Sem_Ausdruck* aufruf_basis = ausdruck->ausdruck->aufruf.basis;
            if (aufruf_basis && aufruf_basis->ausdruck && aufruf_basis->ausdruck->operand
                && aufruf_basis->ausdruck->operand->symbol)
            {
                name = aufruf_basis->ausdruck->operand->symbol->name;
            }
            IR_operator_t* op = ir_operator_variable(t->speicher, name);
            IR_knoten_t* k = ir_anweisung(t->speicher,
                SPF_IR_ANWEISUNG_ART_AUFRUF, dest,
                ausdruck->ausdruck->operand->datentyp, op, NULL);
            ir_hinzufügen(t, k);
            return dest;
        }

        case AST_KNOTEN_AUSDRUCK_INDEX:
        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            BIS_text_t adresse = emit_lvalue_adresse(t, ausdruck, routine);
            BIS_text_t dest = ir_frische_variable(t);
            IR_operator_t* op = ir_operator_variable(t->speicher, adresse);
            IR_knoten_t* k = ir_anweisung(t->speicher,
                SPF_IR_ANWEISUNG_ART_LOAD, dest,
                ausdruck->ausdruck->operand->datentyp, op, NULL);
            ir_hinzufügen(t, k);
            return dest;
        }

        default:
            return ir_frische_variable(t);
    }
}

// ==================== ZUWEISUNG ====================

static void emit_zuweisung(IR_transformator_t* t, Sem_Anweisung* anw, IR_knoten_t* routine)
{
    if (!anw) return;

    Sem_Ausdruck* links  = anw->anweisung->zuweisung.links;
    Sem_Ausdruck* rechts = anw->anweisung->zuweisung.rechts;

    BIS_text_t lvalue_adresse = emit_lvalue_adresse(t, links, routine);
    BIS_text_t rvalue         = emit_ausdruck(t, rechts, routine);

    IR_operator_t* op1 = ir_operator_variable(t->speicher, lvalue_adresse);
    IR_operator_t* op2 = ir_operator_variable(t->speicher, rvalue);
    IR_knoten_t* store = ir_anweisung(t->speicher,
        SPF_IR_ANWEISUNG_ART_STORE, bis_text(""),
        NULL, op1, op2);
    ir_hinzufügen(t, store);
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
    Sem_Anweisung* anw)
{
    if (!anw) return;

    switch (anw->art)
    {
        case AST_KNOTEN_ANWEISUNG_ZUWEISUNG:
            emit_zuweisung(t, anw, routine);
            break;

        case AST_KNOTEN_ANWEISUNG_AUSDRUCK:
            emit_ausdruck(t, anw->anweisung->ausdruck.ausdruck, routine);
            break;

        case AST_KNOTEN_ANWEISUNG_BLOCK:
        {
            g32 anz = bis_feld_anzahl(anw->anweisung->block.anweisungen);
            for (g32 i = 0; i < anz; ++i)
            {
                Sem_Anweisung* child = bis_feld_zgr_element(
                    anw->anweisung->block.anweisungen, i);
                ir_transformator_anweisung_verarbeiten(speicher, t, routine, child);
            }
            break;
        }

        case AST_KNOTEN_ANWEISUNG_WENN:
        {
            BIS_text_t dann_mark = ir_frische_markierung(t);
            BIS_text_t end_mark  = ir_frische_markierung(t);
            Sem_Ausdruck* bedingung = anw->anweisung->wenn.bedingung;
            Sem_Anweisung* rumpf    = anw->anweisung->wenn.rumpf;
            Sem_Anweisung* altern   = anw->anweisung->wenn.alternative;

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
            break;
        }

        case AST_KNOTEN_ANWEISUNG_SOLANGE:
        {
            BIS_text_t begin_mark = ir_frische_markierung(t);
            BIS_text_t koerper_mark = ir_frische_markierung(t);
            BIS_text_t end_mark   = ir_frische_markierung(t);
            Sem_Ausdruck* bedingung = anw->anweisung->solange.bedingung;
            Sem_Anweisung* rumpf    = anw->anweisung->solange.rumpf;

            emit_markierung(t, begin_mark);
            BIS_text_t bed_op = emit_ausdruck(t, bedingung, routine);
            IR_operator_t* bed_op_op = ir_operator_variable(t->speicher, bed_op);
            emit_sprung_b(t, bed_op_op, koerper_mark, end_mark);
            emit_markierung(t, koerper_mark);
            ir_transformator_anweisung_verarbeiten(speicher, t, routine, rumpf);
            emit_sprung(t, begin_mark);
            emit_markierung(t, end_mark);
            break;
        }

        case AST_KNOTEN_ANWEISUNG_FÜR:
        {
            BIS_text_t begin_mark = ir_frische_markierung(t);
            BIS_text_t koerper_mark = ir_frische_markierung(t);
            BIS_text_t end_mark   = ir_frische_markierung(t);
            Sem_Ausdruck* bedingung = anw->anweisung->für.bedingung;
            Sem_Anweisung* rumpf    = anw->anweisung->für.rumpf;

            emit_markierung(t, begin_mark);
            BIS_text_t bed_op = emit_ausdruck(t, bedingung, routine);
            IR_operator_t* bed_op_op = ir_operator_variable(t->speicher, bed_op);
            emit_sprung_b(t, bed_op_op, koerper_mark, end_mark);
            emit_markierung(t, koerper_mark);
            ir_transformator_anweisung_verarbeiten(speicher, t, routine, rumpf);
            emit_sprung(t, begin_mark);
            emit_markierung(t, end_mark);
            break;
        }

        case AST_KNOTEN_ANWEISUNG_RES:
        {
            BIS_text_t wert = emit_ausdruck(t,
                anw->anweisung->res.ausdruck, routine);
            IR_operator_t* op = ir_operator_variable(t->speicher, wert);
            IR_knoten_t* k = ir_anweisung(t->speicher,
                SPF_IR_ANWEISUNG_ART_RES, bis_text(""), NULL, op, NULL);
            ir_hinzufügen(t, k);
            break;
        }

        case AST_KNOTEN_ANWEISUNG_SPRUNG:
        {
            BIS_text_t ziel = anw->anweisung->sprung.markierung;
            emit_sprung(t, ziel);
            break;
        }

        case AST_KNOTEN_ANWEISUNG_MARKIERUNG:
        {
            BIS_text_t name = anw->anweisung->markierung.markierung;
            emit_markierung(t, name);
            break;
        }

        case AST_KNOTEN_ANWEISUNG_WEITER:
        case AST_KNOTEN_ANWEISUNG_RAUS:
            break;

        default:
            break;
    }
}

// ==================== DEKLARATION ====================

void ir_transformator_deklaration_verarbeiten(
    BIS_speicher_t* speicher,
    IR_transformator_t* t,
    IR_knoten_t* routine,
    SEM_knoten_t* knoten)
{
    if (!knoten) return;

    SEM_deklaration_t* d = knoten->deklaration;

    if (d == NULL) return;

    switch (knoten->art)
    {
        case AST_KNOTEN_DEKLARATION_VARIABLE:
        {
            if (d->symbol == NULL) break;

            IR_knoten_t* k = ir_anweisung(speicher,
                SPF_IR_ANWEISUNG_ART_IDENTITÄT, d->symbol->name,
                d->datentyp, NULL, NULL);
            ir_hinzufügen(t, k);

            if (d->initialisierung && sem_ausdruck_gültig(d->initialisierung))
            {
                BIS_text_t rvalue = emit_ausdruck(t, d->initialisierung, routine);
                IR_operator_t* op1 = ir_operator_variable(t->speicher,
                    d->symbol->name);
                IR_operator_t* op2 = ir_operator_variable(t->speicher, rvalue);
                IR_knoten_t* store = ir_anweisung(speicher,
                    SPF_IR_ANWEISUNG_ART_STORE, bis_text(""),
                    NULL, op1, op2);
                ir_hinzufügen(t, store);
            }
            break;
        }

        case AST_KNOTEN_DEKLARATION_ROUTINE:
        {
            if (d->symbol == NULL) break;

            IR_knoten_t* neue_routine = ir_routine(speicher, d->symbol);
            t->aktuelle_routine = neue_routine;

            g32 p_anz = bis_feld_anzahl(d->routine.parameter);
            for (g32 i = 0; i < p_anz; ++i)
            {
                Sem_Deklaration* p = bis_feld_zgr_element(d->routine.parameter, i);
                if (p && p->deklaration && p->deklaration->symbol)
                {
                    IR_knoten_t* k = ir_anweisung(speicher,
                        SPF_IR_ANWEISUNG_ART_IDENTITÄT,
                        p->deklaration->symbol->name,
                        p->deklaration->datentyp, NULL, NULL);
                    ir_hinzufügen(t, k);
                }
            }

            g32 r_anz = bis_feld_anzahl(d->routine.rumpf);
            for (g32 i = 0; i < r_anz; ++i)
            {
                Sem_Anweisung* a = bis_feld_zgr_element(d->routine.rumpf, i);
                ir_transformator_anweisung_verarbeiten(speicher, t, neue_routine, a);
            }

            ir_hinzufügen(t, neue_routine);
            break;
        }
    }
}

void ir_transformator_starten(BIS_speicher_t* speicher, IR_transformator_t* t)
{
    g32 anz = bis_feld_anzahl(t->knoten);
    for (g32 i = 0; i < anz; ++i)
    {
        SEM_knoten_t* k = bis_feld_zgr_element(t->knoten, i);
        if (k->art == AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            ir_transformator_deklaration_verarbeiten(speicher, t, NULL, k);
        }
        else
        {
            ir_transformator_anweisung_verarbeiten(speicher, t,
                t->aktuelle_routine, (Sem_Anweisung*)k);
        }
    }
}

// ==================== AUSGABE ====================

static const char* ir_art_name(g32 art)
{
    switch (art)
    {
        case SPF_IR_ANWEISUNG_ART_KONSTANTE:       return "const";
        case SPF_IR_ANWEISUNG_ART_IDENTITÄT:       return "id";
        case SPF_IR_ANWEISUNG_ART_LOAD:            return "load";
        case SPF_IR_ANWEISUNG_ART_STORE:           return "store";
        case SPF_IR_ANWEISUNG_ART_LOAD_EIGENSCHAFT: return "load.eig";
        case SPF_IR_ANWEISUNG_ART_STORE_EIGENSCHAFT: return "store.eig";
        case SPF_IR_ANWEISUNG_ART_VERZWEIGUNG:     return "br";
        case SPF_IR_ANWEISUNG_ART_SPRUNG:          return "jmp";
        case SPF_IR_ANWEISUNG_ART_ADDITION:        return "add";
        case SPF_IR_ANWEISUNG_ART_SUBTRAKTION:     return "sub";
        case SPF_IR_ANWEISUNG_ART_MULTIPLIKATION:  return "mul";
        case SPF_IR_ANWEISUNG_ART_DIVISION:        return "div";
        case SPF_IR_ANWEISUNG_ART_AUFRUF:          return "call";
        case SPF_IR_ANWEISUNG_ART_GLEICH:          return "eq";
        case SPF_IR_ANWEISUNG_ART_UNGLEICH:        return "ne";
        case SPF_IR_ANWEISUNG_ART_KLEINER:         return "lt";
        case SPF_IR_ANWEISUNG_ART_KLEINER_GLEICH:  return "le";
        case SPF_IR_ANWEISUNG_ART_GRÖSSER:         return "gt";
        case SPF_IR_ANWEISUNG_ART_GRÖSSER_GLEICH:  return "ge";
        case SPF_IR_ANWEISUNG_ART_NICHT:           return "not";
        case SPF_IR_ANWEISUNG_ART_UND:             return "and";
        case SPF_IR_ANWEISUNG_ART_ODER:            return "or";
        case SPF_IR_ANWEISUNG_ART_MINUS:           return "neg";
        case SPF_IR_ANWEISUNG_ART_MARKIERUNG:      return "";
        case SPF_IR_ANWEISUNG_ART_SPRUNG_B:        return "br";
        case SPF_IR_ANWEISUNG_ART_RES:             return "ret";
        default:                                   return "???";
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
