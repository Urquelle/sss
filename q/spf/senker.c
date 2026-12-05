#include "spf/senker.h"

#include "bis/wert.h"
#include "spf/modul.h"
#include "spf/schlüsselwörter.h"

#include <string.h>

static g32 senker_ausdruck_senken(SPF_senker_t* s, SYN_knoten_t* knoten);
static g32 senker_lwert_adresse(SPF_senker_t* s, SYN_knoten_t* knoten);
static void senker_anweisung_senken(SPF_senker_t* s, SYN_knoten_t* knoten);
static void senker_kompositum_in_ziel_senken(SPF_senker_t* s, SYN_knoten_t* knoten, g32 ziel_adr, SEM_datentyp_t* ziel_dt);

static w32
senker_ist_aggregat(SEM_datentyp_t* dt)
{
    if (dt == NULL)
    {
        return false;
    }
    return dt->art == SPF_DATENTYP_ART_SCHABLONE || dt->art == SPF_DATENTYP_ART_FELD;
}

static g64
senker_datentyp_größe(SEM_datentyp_t* dt)
{
    if (dt == NULL)
    {
        return 8;
    }
    if (dt->größe > 0)
    {
        return dt->größe;
    }
    g64 ir_gr = spf_ir_typ_byte_größe(spf_ir_typ_von_datentyp(dt));
    return ir_gr > 0 ? ir_gr : 8;
}

static SPF_ir_typ_e
senker_wert_typ(SPF_senker_t* s, g32 wert_id)
{
    if (s->aktuelle_routine == NULL ||
        wert_id < 0 ||
        (n64)wert_id >= bis_sf_anzahl(&s->aktuelle_routine->wert_typen))
    {
        return SPF_IR_TYP_EINHEIT;
    }
    return bis_sf_wert(&s->aktuelle_routine->wert_typen, (n64)wert_id);
}

static w32
senker_block_abgeschlossen(SPF_senker_t* s)
{
    if (s->aktuelle_routine == NULL || s->aktueller_block < 0)
    {
        return true;
    }
    SPF_ir_block_t* b = bis_sf_element(&s->aktuelle_routine->blöcke, (n64)s->aktueller_block);
    return b == NULL || b->abgeschlossen;
}

static g32
senker_emit(SPF_senker_t* s, SPF_ir_anweisung_t anw, w32 mit_ziel)
{
    if (senker_block_abgeschlossen(s))
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }

    if (mit_ziel && anw.typ != SPF_IR_TYP_EINHEIT)
    {
        anw.ziel = spf_ir_wert_neu(s->speicher, s->aktuelle_routine, anw.typ);
    }
    else
    {
        anw.ziel = SPF_IR_WERT_UNGÜLTIG;
    }

    spf_ir_anweisung_anfügen(s->speicher, s->aktuelle_routine, s->aktueller_block, anw);
    return anw.ziel;
}

static g32
senker_konst_ganz(SPF_senker_t* s, SPF_ir_typ_e typ, g64 wert)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_KONST_GANZ,
        .typ = typ,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = wert,
    };
    return senker_emit(s, a, true);
}

static g32
senker_konst_dezimal(SPF_senker_t* s, SPF_ir_typ_e typ, d64 wert)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_KONST_DEZIMAL,
        .typ = typ,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .dezimal_wert = wert,
    };
    return senker_emit(s, a, true);
}

static g32
senker_konst_bool(SPF_senker_t* s, w32 wert)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_KONST_BOOL,
        .typ = SPF_IR_TYP_BOOL,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = wert ? 1 : 0,
    };
    return senker_emit(s, a, true);
}

static g32
senker_konst_text(SPF_senker_t* s, BIS_text_t text)
{
    g32 idx = spf_ir_text_internieren(s->speicher, s->modul, text);
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_KONST_TEXT,
        .typ = SPF_IR_TYP_TEXT,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = idx,
    };
    return senker_emit(s, a, true);
}

static g32
senker_konst_nichts(SPF_senker_t* s)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_KONST_NICHTS,
        .typ = SPF_IR_TYP_ZEIGER,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = 0,
    };
    return senker_emit(s, a, true);
}

static g32
senker_wert_anpassen(SPF_senker_t* s, g32 wert_id, SPF_ir_typ_e ziel_typ)
{
    if (wert_id == SPF_IR_WERT_UNGÜLTIG || ziel_typ == SPF_IR_TYP_EINHEIT)
    {
        return wert_id;
    }

    SPF_ir_typ_e quell_typ = senker_wert_typ(s, wert_id);
    if (quell_typ == ziel_typ || quell_typ == SPF_IR_TYP_EINHEIT)
    {
        return wert_id;
    }

    if ((spf_ir_typ_ist_ganzzahl(quell_typ) || spf_ir_typ_ist_dezimal(quell_typ) || quell_typ == SPF_IR_TYP_BOOL) &&
        (spf_ir_typ_ist_ganzzahl(ziel_typ) || spf_ir_typ_ist_dezimal(ziel_typ) || ziel_typ == SPF_IR_TYP_BOOL))
    {
        SPF_ir_anweisung_t a = {
            .op = SPF_IR_OP_WANDELN,
            .typ = ziel_typ,
            .op1 = wert_id,
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ganz_wert = (g64)quell_typ,
        };
        return senker_emit(s, a, true);
    }

    return wert_id;
}

static void
senker_emit_sprung(SPF_senker_t* s, g32 ziel_block)
{
    if (senker_block_abgeschlossen(s))
    {
        return;
    }

    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_SPRUNG,
        .typ = SPF_IR_TYP_EINHEIT,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .block_dann = ziel_block,
        .block_sonst = SPF_IR_BLOCK_UNGÜLTIG,
    };
    senker_emit(s, a, false);
}

static void
senker_emit_verzweigung(SPF_senker_t* s, g32 bedingung, g32 dann_block, g32 sonst_block)
{
    if (senker_block_abgeschlossen(s))
    {
        return;
    }

    g32 bed = senker_wert_anpassen(s, bedingung, SPF_IR_TYP_BOOL);
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_VERZWEIGUNG,
        .typ = SPF_IR_TYP_EINHEIT,
        .op1 = bed,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .block_dann = dann_block,
        .block_sonst = sonst_block,
    };
    senker_emit(s, a, false);
}

static void
senker_emit_rückgabe(SPF_senker_t* s, g32 wert_id)
{
    if (senker_block_abgeschlossen(s))
    {
        return;
    }

    g32 erg = wert_id;
    if (s->aktuelle_routine->rückgabe_typ != SPF_IR_TYP_EINHEIT)
    {
        if (erg == SPF_IR_WERT_UNGÜLTIG)
        {
            if (spf_ir_typ_ist_dezimal(s->aktuelle_routine->rückgabe_typ))
            {
                erg = senker_konst_dezimal(s, s->aktuelle_routine->rückgabe_typ, 0.0);
            }
            else if (s->aktuelle_routine->rückgabe_typ == SPF_IR_TYP_BOOL)
            {
                erg = senker_konst_bool(s, false);
            }
            else if (s->aktuelle_routine->rückgabe_typ == SPF_IR_TYP_TEXT)
            {
                erg = senker_konst_text(s, bis_text(""));
            }
            else if (s->aktuelle_routine->rückgabe_typ == SPF_IR_TYP_ZEIGER)
            {
                erg = senker_konst_nichts(s);
            }
            else
            {
                erg = senker_konst_ganz(s, s->aktuelle_routine->rückgabe_typ, 0);
            }
        }
        else
        {
            erg = senker_wert_anpassen(s, erg, s->aktuelle_routine->rückgabe_typ);
        }
    }
    else
    {
        erg = SPF_IR_WERT_UNGÜLTIG;
    }

    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_RÜCKGABE,
        .typ = SPF_IR_TYP_EINHEIT,
        .op1 = erg,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
    };
    senker_emit(s, a, false);
}

static g32
senker_emit_alloka(SPF_senker_t* s, g64 byte_größe)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_ALLOKA,
        .typ = SPF_IR_TYP_ZEIGER,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = byte_größe > 0 ? byte_größe : 8,
    };
    return senker_emit(s, a, true);
}

static g32
senker_emit_laden(SPF_senker_t* s, g32 adresse, SPF_ir_typ_e typ)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_LADEN,
        .typ = typ,
        .op1 = adresse,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
    };
    return senker_emit(s, a, true);
}

static void
senker_emit_speichern(SPF_senker_t* s, g32 adresse, g32 wert, SPF_ir_typ_e ziel_typ)
{
    g32 angepasst = senker_wert_anpassen(s, wert, ziel_typ);
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_SPEICHERN,
        .typ = ziel_typ,
        .op1 = adresse,
        .op2 = angepasst,
    };
    senker_emit(s, a, false);
}

static void
senker_emit_kopieren(SPF_senker_t* s, g32 ziel_adr, g32 quell_adr, g64 byte_größe)
{
    if (byte_größe <= 0)
    {
        return;
    }

    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_KOPIEREN,
        .typ = SPF_IR_TYP_EINHEIT,
        .op1 = ziel_adr,
        .op2 = quell_adr,
        .ganz_wert = byte_größe,
    };
    senker_emit(s, a, false);
}

static SPF_senker_symbol_eintrag_t*
senker_lokal_suchen(SPF_senker_t* s, SEM_symbol_t* sym, BIS_text_t name)
{
    n64 anz = bis_sf_anzahl(&s->lokale_symbole);
    // Rueckwaerts suchen fuer korrektes Shadowing in inneren Bloecken
    for (n64 i = anz; i > 0; --i)
    {
        SPF_senker_symbol_eintrag_t* e = bis_sf_element(&s->lokale_symbole, i - 1);
        if (sym != NULL && e->symbol == sym)
        {
            return e;
        }
    }
    if (name.daten != NULL && name.größe > 0)
    {
        for (n64 i = anz; i > 0; --i)
        {
            SPF_senker_symbol_eintrag_t* e = bis_sf_element(&s->lokale_symbole, i - 1);
            if (bis_text_ist_gleich(e->name, name))
            {
                return e;
            }
        }
    }
    return NULL;
}

static SPF_senker_symbol_eintrag_t*
senker_modul_symbol_suchen(SPF_senker_t* s, SEM_symbol_t* sym, BIS_text_t name)
{
    n64 anz = bis_sf_anzahl(&s->modul_symbole);
    if (sym != NULL)
    {
        for (n64 i = 0; i < anz; ++i)
        {
            SPF_senker_symbol_eintrag_t* e = bis_sf_element(&s->modul_symbole, i);
            if (e->symbol == sym)
            {
                return e;
            }
            // Bei aus Modulen uebernommenen Symbol-Kopien auch knoten vergleichen
            if (sym->knoten != NULL && e->symbol != NULL && e->symbol->knoten == sym->knoten)
            {
                return e;
            }
        }
    }
    if (name.daten != NULL && name.größe > 0)
    {
        for (n64 i = 0; i < anz; ++i)
        {
            SPF_senker_symbol_eintrag_t* e = bis_sf_element(&s->modul_symbole, i);
            if (bis_text_ist_gleich(e->name, name))
            {
                return e;
            }
        }
    }
    return NULL;
}

static void
senker_final_ausführen_bis(SPF_senker_t* s, n64 ziel_tiefe)
{
    if (s->final_aktiv)
    {
        return;
    }

    s->final_aktiv = true;
    n64 aktuell = bis_sf_anzahl(&s->final_stapel);
    for (n64 i = aktuell; i > ziel_tiefe; --i)
    {
        SYN_knoten_t* fin = bis_sf_wert(&s->final_stapel, i - 1);
        if (fin != NULL && !senker_block_abgeschlossen(s))
        {
            senker_anweisung_senken(s, fin);
        }
    }
    s->final_aktiv = false;
}

static g32
senker_markierung_block_suchen_oder_anlegen(SPF_senker_t* s, BIS_text_t name)
{
    n64 anz = bis_sf_anzahl(&s->markierungen);
    for (n64 i = 0; i < anz; ++i)
    {
        SPF_senker_markierung_t* m = bis_sf_element(&s->markierungen, i);
        if (bis_text_ist_gleich(m->name, name))
        {
            return m->block_id;
        }
    }

    SPF_ir_block_t* b = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, name);
    SPF_senker_markierung_t neu = {
        .name = name,
        .block_id = b->id,
    };
    bis_sf_hinzufügen(s->speicher, &s->markierungen, neu);
    return b->id;
}

static g32
senker_option_variante_index(SEM_datentyp_t* option_dt, BIS_text_t name)
{
    if (option_dt == NULL || option_dt->art != SPF_DATENTYP_ART_OPTION)
    {
        return 0;
    }

    g32 anz = bis_feld_anzahl(option_dt->option.eigenschaften);
    for (g32 i = 0; i < anz; ++i)
    {
        SEM_datentyp_option_eigenschaft_t* e = bis_feld_zgr_element(option_dt->option.eigenschaften, i);
        if (e != NULL && bis_text_ist_gleich(e->name, name))
        {
            return i;
        }
    }
    return 0;
}

static g64
senker_schablone_feld_versatz(SEM_datentyp_t* schablone_dt, BIS_text_t name, SEM_datentyp_t** feld_dt_erg)
{
    if (schablone_dt == NULL || schablone_dt->art != SPF_DATENTYP_ART_SCHABLONE)
    {
        return 0;
    }

    g32 anz = bis_feld_anzahl(schablone_dt->schablone.eigenschaften);
    for (g32 i = 0; i < anz; ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(schablone_dt->schablone.eigenschaften, i);
        if (e != NULL && bis_text_ist_gleich(e->name, name))
        {
            if (feld_dt_erg != NULL)
            {
                *feld_dt_erg = e->datentyp;
            }
            return e->versatz;
        }
    }
    return 0;
}

static g32
senker_lwert_adresse(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    if (knoten == NULL)
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }

    switch (knoten->art)
    {
        case AST_KNOTEN_AUSDRUCK_KLAMMER:
            return senker_lwert_adresse(s, knoten->ausdruck->klammer.ausdruck);

        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            BIS_text_t name = SynAusdr_Text(knoten).wert;
            SPF_senker_symbol_eintrag_t* lok = senker_lokal_suchen(s, knoten->symbol, name);
            if (lok != NULL)
            {
                return lok->wert_id;
            }

            SPF_senker_symbol_eintrag_t* mod = senker_modul_symbol_suchen(s, knoten->symbol, name);
            if (mod != NULL && mod->global_id >= 0)
            {
                SPF_ir_anweisung_t a = {
                    .op = SPF_IR_OP_GLOBAL_ADRESSE,
                    .typ = SPF_IR_TYP_ZEIGER,
                    .op1 = SPF_IR_WERT_UNGÜLTIG,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                    .ganz_wert = mod->global_id,
                };
                return senker_emit(s, a, true);
            }
            return SPF_IR_WERT_UNGÜLTIG;
        }

        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            SYN_knoten_t* basis = knoten->ausdruck->eigenschaft.basis;
            SYN_knoten_t* eig = knoten->ausdruck->eigenschaft.eigenschaft;

            if (basis != NULL && basis->symbol != NULL && basis->symbol->art == SYM_MODUL)
            {
                // Globale Variable aus einem importierten Modul
                BIS_text_t feld_name = eig != NULL ? SynAusdr_Text(eig).wert : bis_text("");
                SPF_senker_symbol_eintrag_t* mod = senker_modul_symbol_suchen(s, knoten->symbol, feld_name);
                if (mod != NULL && mod->global_id >= 0)
                {
                    SPF_ir_anweisung_t a = {
                        .op = SPF_IR_OP_GLOBAL_ADRESSE,
                        .typ = SPF_IR_TYP_ZEIGER,
                        .op1 = SPF_IR_WERT_UNGÜLTIG,
                        .op2 = SPF_IR_WERT_UNGÜLTIG,
                        .ganz_wert = mod->global_id,
                    };
                    return senker_emit(s, a, true);
                }
                return SPF_IR_WERT_UNGÜLTIG;
            }

            SEM_datentyp_t* basis_dt = basis != NULL ? basis->datentyp : NULL;
            g32 basis_adr = SPF_IR_WERT_UNGÜLTIG;

            if (basis_dt != NULL && basis_dt->art == SPF_DATENTYP_ART_ZEIGER)
            {
                // Auto-Dereferenzierung ueber Zeiger auf Schablone
                basis_adr = senker_ausdruck_senken(s, basis);
                basis_dt = basis_dt->zeiger.basis;
            }
            else
            {
                basis_adr = senker_lwert_adresse(s, basis);
                if (basis_adr == SPF_IR_WERT_UNGÜLTIG)
                {
                    basis_adr = senker_ausdruck_senken(s, basis);
                }
            }

            BIS_text_t feld_name = eig != NULL ? SynAusdr_Text(eig).wert : bis_text("");
            g64 versatz = senker_schablone_feld_versatz(basis_dt, feld_name, NULL);

            SPF_ir_anweisung_t a = {
                .op = SPF_IR_OP_ADRESSE_VERSATZ,
                .typ = SPF_IR_TYP_ZEIGER,
                .op1 = basis_adr,
                .op2 = SPF_IR_WERT_UNGÜLTIG,
                .ganz_wert = versatz,
            };
            return senker_emit(s, a, true);
        }

        case AST_KNOTEN_AUSDRUCK_INDEX:
        {
            SYN_knoten_t* basis = knoten->ausdruck->index.basis;
            SYN_knoten_t* idx_knoten = knoten->ausdruck->index.index;

            SEM_datentyp_t* basis_dt = basis != NULL ? basis->datentyp : NULL;
            g32 basis_adr = SPF_IR_WERT_UNGÜLTIG;
            g64 elem_größe = 8;

            if (basis_dt != NULL && basis_dt->art == SPF_DATENTYP_ART_ZEIGER)
            {
                basis_adr = senker_ausdruck_senken(s, basis);
                elem_größe = senker_datentyp_größe(basis_dt->zeiger.basis);
            }
            else
            {
                basis_adr = senker_lwert_adresse(s, basis);
                if (basis_adr == SPF_IR_WERT_UNGÜLTIG)
                {
                    basis_adr = senker_ausdruck_senken(s, basis);
                }
                if (basis_dt != NULL && basis_dt->art == SPF_DATENTYP_ART_FELD)
                {
                    elem_größe = senker_datentyp_größe(basis_dt->feld.basis);
                }
            }

            g32 idx_wert = senker_ausdruck_senken(s, idx_knoten);
            idx_wert = senker_wert_anpassen(s, idx_wert, SPF_IR_TYP_G64);

            SPF_ir_anweisung_t a = {
                .op = SPF_IR_OP_ADRESSE_INDEX,
                .typ = SPF_IR_TYP_ZEIGER,
                .op1 = basis_adr,
                .op2 = idx_wert,
                .ganz_wert = elem_größe,
            };
            return senker_emit(s, a, true);
        }

        case AST_KNOTEN_AUSDRUCK_UNÄR:
        {
            if (knoten->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_DEREF)
            {
                return senker_ausdruck_senken(s, knoten->ausdruck->unär.ausdruck);
            }
            return SPF_IR_WERT_UNGÜLTIG;
        }

        default:
            return SPF_IR_WERT_UNGÜLTIG;
    }
}

static void
senker_kompositum_in_ziel_senken(SPF_senker_t* s, SYN_knoten_t* knoten, g32 ziel_adr, SEM_datentyp_t* ziel_dt)
{
    if (knoten == NULL || knoten->art != AST_KNOTEN_AUSDRUCK_KOMPOSITUM || ziel_adr == SPF_IR_WERT_UNGÜLTIG)
    {
        return;
    }

    if (ziel_dt == NULL)
    {
        ziel_dt = knoten->datentyp;
    }

    BIS_feld_t eigenschaften = knoten->ausdruck->kompositum.eigenschaften;
    g32 anz = bis_feld_anzahl(eigenschaften);

    for (g32 i = 0; i < anz; ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(eigenschaften, i);
        if (e == NULL || e->ausdruck == NULL)
        {
            continue;
        }

        g64 versatz = 0;
        SEM_datentyp_t* feld_dt = e->ausdruck->datentyp;

        if (ziel_dt != NULL && ziel_dt->art == SPF_DATENTYP_ART_SCHABLONE)
        {
            if (e->ist_benamt)
            {
                versatz = senker_schablone_feld_versatz(ziel_dt, e->name, &feld_dt);
            }
            else if (i < bis_feld_anzahl(ziel_dt->schablone.eigenschaften))
            {
                SEM_datentyp_schablone_eigenschaft_t* se =
                    bis_feld_zgr_element(ziel_dt->schablone.eigenschaften, i);
                if (se != NULL)
                {
                    versatz = se->versatz;
                    feld_dt = se->datentyp;
                }
            }
        }
        else if (ziel_dt != NULL && ziel_dt->art == SPF_DATENTYP_ART_FELD)
        {
            feld_dt = ziel_dt->feld.basis;
            versatz = (g64)i * senker_datentyp_größe(feld_dt);
        }

        SPF_ir_anweisung_t adr_anw = {
            .op = SPF_IR_OP_ADRESSE_VERSATZ,
            .typ = SPF_IR_TYP_ZEIGER,
            .op1 = ziel_adr,
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ganz_wert = versatz,
        };
        g32 feld_adr = senker_emit(s, adr_anw, true);

        if (e->ausdruck->art == AST_KNOTEN_AUSDRUCK_KOMPOSITUM && senker_ist_aggregat(feld_dt))
        {
            senker_kompositum_in_ziel_senken(s, e->ausdruck, feld_adr, feld_dt);
        }
        else if (senker_ist_aggregat(feld_dt))
        {
            g32 quell_adr = senker_ausdruck_senken(s, e->ausdruck);
            senker_emit_kopieren(s, feld_adr, quell_adr, senker_datentyp_größe(feld_dt));
        }
        else
        {
            g32 wert = senker_ausdruck_senken(s, e->ausdruck);
            SPF_ir_typ_e ir_typ = spf_ir_typ_von_datentyp(feld_dt);
            if (ir_typ == SPF_IR_TYP_EINHEIT)
            {
                ir_typ = senker_wert_typ(s, wert);
            }
            senker_emit_speichern(s, feld_adr, wert, ir_typ);
        }
    }
}

static g32
senker_ausdruck_senken(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    if (knoten == NULL || senker_block_abgeschlossen(s))
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }

    switch (knoten->art)
    {
        case AST_KNOTEN_AUSDRUCK_GANZZAHL:
        {
            SPF_ir_typ_e t = spf_ir_typ_von_datentyp(knoten->datentyp);
            if (!spf_ir_typ_ist_ganzzahl(t))
            {
                t = SPF_IR_TYP_G32;
            }
            return senker_konst_ganz(s, t, (g64)knoten->ausdruck->ganzzahl.wert);
        }

        case AST_KNOTEN_AUSDRUCK_DEZIMALZAHL:
        {
            SPF_ir_typ_e t = spf_ir_typ_von_datentyp(knoten->datentyp);
            if (!spf_ir_typ_ist_dezimal(t))
            {
                t = SPF_IR_TYP_D32;
            }
            return senker_konst_dezimal(s, t, (d64)knoten->ausdruck->dezimalzahl.wert);
        }

        case AST_KNOTEN_AUSDRUCK_TEXT:
            return senker_konst_text(s, knoten->ausdruck->text.wert);

        case AST_KNOTEN_AUSDRUCK_KLAMMER:
            return senker_ausdruck_senken(s, knoten->ausdruck->klammer.ausdruck);

        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        {
            BIS_text_t name = SynAusdr_Text(knoten).wert;

            if (bis_text_ist_gleich(name, bis_text(SCHLÜSSELWORT_WAHR)))
            {
                return senker_konst_bool(s, true);
            }
            if (bis_text_ist_gleich(name, bis_text(SCHLÜSSELWORT_UNWAHR)))
            {
                return senker_konst_bool(s, false);
            }
            if (bis_text_ist_gleich(name, bis_text(SCHLÜSSELWORT_NICHTS)))
            {
                return senker_konst_nichts(s);
            }

            // Option-Variante direkt?
            if (knoten->datentyp != NULL && knoten->datentyp->art == SPF_DATENTYP_ART_OPTION &&
                knoten->symbol != NULL && knoten->symbol->art != SYM_VARIABLE)
            {
                g32 tag = senker_option_variante_index(knoten->datentyp, name);
                return senker_konst_ganz(s, SPF_IR_TYP_G32, tag);
            }

            g32 adr = senker_lwert_adresse(s, knoten);
            if (adr == SPF_IR_WERT_UNGÜLTIG)
            {
                return senker_konst_ganz(s, SPF_IR_TYP_G32, 0);
            }

            if (senker_ist_aggregat(knoten->datentyp))
            {
                return adr;
            }

            SPF_ir_typ_e t = spf_ir_typ_von_datentyp(knoten->datentyp);
            if (t == SPF_IR_TYP_EINHEIT)
            {
                t = SPF_IR_TYP_G32;
            }
            return senker_emit_laden(s, adr, t);
        }

        case AST_KNOTEN_AUSDRUCK_UNÄR:
        {
            g32 op_art = knoten->ausdruck->unär.op;
            SYN_knoten_t* innen = knoten->ausdruck->unär.ausdruck;

            if (op_art == AST_AUSDRUCK_UNÄR_ADRESSE)
            {
                return senker_lwert_adresse(s, innen);
            }
            if (op_art == AST_AUSDRUCK_UNÄR_DEREF)
            {
                g32 zgr = senker_ausdruck_senken(s, innen);
                if (senker_ist_aggregat(knoten->datentyp))
                {
                    return zgr;
                }
                SPF_ir_typ_e t = spf_ir_typ_von_datentyp(knoten->datentyp);
                if (t == SPF_IR_TYP_EINHEIT) t = SPF_IR_TYP_G32;
                return senker_emit_laden(s, zgr, t);
            }

            g32 operand = senker_ausdruck_senken(s, innen);
            SPF_ir_typ_e t = senker_wert_typ(s, operand);

            if (op_art == AST_AUSDRUCK_UNÄR_MINUS)
            {
                SPF_ir_anweisung_t a = {
                    .op = SPF_IR_OP_NEG,
                    .typ = t,
                    .op1 = operand,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                };
                return senker_emit(s, a, true);
            }
            if (op_art == AST_AUSDRUCK_UNÄR_NEGIERUNG)
            {
                g32 b = senker_wert_anpassen(s, operand, SPF_IR_TYP_BOOL);
                SPF_ir_anweisung_t a = {
                    .op = SPF_IR_OP_NICHT,
                    .typ = SPF_IR_TYP_BOOL,
                    .op1 = b,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                };
                return senker_emit(s, a, true);
            }
            if (op_art == AST_AUSDRUCK_UNÄR_INVERTIERUNG)
            {
                SPF_ir_anweisung_t a = {
                    .op = SPF_IR_OP_BIT_NICHT,
                    .typ = t,
                    .op1 = operand,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                };
                return senker_emit(s, a, true);
            }

            return operand;
        }

        case AST_KNOTEN_AUSDRUCK_BINÄR:
        {
            g32 op_art = knoten->ausdruck->binär.op;

            // Short-Circuit fuer logisches UND / ODER ueber echte CFG-Basisbloecke!
            if (op_art == AST_AUSDRUCK_BINÄR_LUND || op_art == AST_AUSDRUCK_BINÄR_LODER)
            {
                g32 erg_slot = senker_emit_alloka(s, 1);
                g32 links = senker_ausdruck_senken(s, knoten->ausdruck->binär.links);
                links = senker_wert_anpassen(s, links, SPF_IR_TYP_BOOL);

                SPF_ir_block_t* b_rechts = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("logik_rechts"));
                SPF_ir_block_t* b_kurz   = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("logik_kurz"));
                SPF_ir_block_t* b_ende   = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("logik_ende"));

                if (op_art == AST_AUSDRUCK_BINÄR_LUND)
                {
                    senker_emit_verzweigung(s, links, b_rechts->id, b_kurz->id);
                }
                else
                {
                    senker_emit_verzweigung(s, links, b_kurz->id, b_rechts->id);
                }

                // Kurzschluss-Block
                s->aktueller_block = b_kurz->id;
                g32 kurz_wert = senker_konst_bool(s, op_art == AST_AUSDRUCK_BINÄR_LODER);
                senker_emit_speichern(s, erg_slot, kurz_wert, SPF_IR_TYP_BOOL);
                senker_emit_sprung(s, b_ende->id);

                // Rechte Seite nur wenn noetig auswerten
                s->aktueller_block = b_rechts->id;
                g32 rechts = senker_ausdruck_senken(s, knoten->ausdruck->binär.rechts);
                rechts = senker_wert_anpassen(s, rechts, SPF_IR_TYP_BOOL);
                senker_emit_speichern(s, erg_slot, rechts, SPF_IR_TYP_BOOL);
                senker_emit_sprung(s, b_ende->id);

                s->aktueller_block = b_ende->id;
                return senker_emit_laden(s, erg_slot, SPF_IR_TYP_BOOL);
            }

            g32 links = senker_ausdruck_senken(s, knoten->ausdruck->binär.links);
            g32 rechts = senker_ausdruck_senken(s, knoten->ausdruck->binär.rechts);

            SPF_ir_typ_e lt = senker_wert_typ(s, links);
            SPF_ir_typ_e rt = senker_wert_typ(s, rechts);
            SPF_ir_typ_e gemeinsamer_typ = lt;

            if (spf_ir_typ_ist_dezimal(lt) || spf_ir_typ_ist_dezimal(rt))
            {
                gemeinsamer_typ = (lt == SPF_IR_TYP_D64 || rt == SPF_IR_TYP_D64) ? SPF_IR_TYP_D64 : SPF_IR_TYP_D32;
            }
            else if (spf_ir_typ_ist_ganzzahl(lt) && spf_ir_typ_ist_ganzzahl(rt))
            {
                gemeinsamer_typ = spf_ir_typ_byte_größe(lt) >= spf_ir_typ_byte_größe(rt) ? lt : rt;
            }

            links = senker_wert_anpassen(s, links, gemeinsamer_typ);
            rechts = senker_wert_anpassen(s, rechts, gemeinsamer_typ);

            SPF_ir_op_e ir_op = SPF_IR_OP_ADD;
            SPF_ir_typ_e erg_typ = gemeinsamer_typ;

            switch (op_art)
            {
                case AST_AUSDRUCK_BINÄR_ADDITION:          ir_op = SPF_IR_OP_ADD; break;
                case AST_AUSDRUCK_BINÄR_SUBTRAKTION:       ir_op = SPF_IR_OP_SUB; break;
                case AST_AUSDRUCK_BINÄR_MULTIPLIKATION:    ir_op = SPF_IR_OP_MUL; break;
                case AST_AUSDRUCK_BINÄR_DIVISION:          ir_op = SPF_IR_OP_DIV; break;
                case AST_AUSDRUCK_BINÄR_MODULO:            ir_op = SPF_IR_OP_MOD; break;
                case AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS: ir_op = SPF_IR_OP_SCHIEBEN_LINKS; break;
                case AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS:ir_op = SPF_IR_OP_SCHIEBEN_RECHTS; break;
                case AST_AUSDRUCK_BINÄR_GLEICH:            ir_op = SPF_IR_OP_GLEICH; erg_typ = SPF_IR_TYP_BOOL; break;
                case AST_AUSDRUCK_BINÄR_UNGLEICH:          ir_op = SPF_IR_OP_UNGLEICH; erg_typ = SPF_IR_TYP_BOOL; break;
                case AST_AUSDRUCK_BINÄR_KLEINER:           ir_op = SPF_IR_OP_KLEINER; erg_typ = SPF_IR_TYP_BOOL; break;
                case AST_AUSDRUCK_BINÄR_KLEINER_GLEICH:    ir_op = SPF_IR_OP_KLEINER_GLEICH; erg_typ = SPF_IR_TYP_BOOL; break;
                case AST_AUSDRUCK_BINÄR_GRÖẞER:            ir_op = SPF_IR_OP_GRÖSSER; erg_typ = SPF_IR_TYP_BOOL; break;
                case AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH:     ir_op = SPF_IR_OP_GRÖSSER_GLEICH; erg_typ = SPF_IR_TYP_BOOL; break;
                default: break;
            }

            SPF_ir_anweisung_t a = {
                .op = ir_op,
                .typ = erg_typ,
                .op1 = links,
                .op2 = rechts,
            };
            return senker_emit(s, a, true);
        }

        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            SYN_knoten_t* basis = knoten->ausdruck->eigenschaft.basis;
            SYN_knoten_t* eig = knoten->ausdruck->eigenschaft.eigenschaft;
            BIS_text_t feld_name = eig != NULL ? SynAusdr_Text(eig).wert : bis_text("");

            // Option-Variante: Farbe/Rot
            if (basis != NULL && basis->symbol != NULL && basis->symbol->art == SYM_DATENTYP &&
                basis->symbol->datentyp != NULL && basis->symbol->datentyp->art == SPF_DATENTYP_ART_OPTION)
            {
                g32 tag = senker_option_variante_index(basis->symbol->datentyp, feld_name);
                return senker_konst_ganz(s, SPF_IR_TYP_G32, tag);
            }

            g32 adr = senker_lwert_adresse(s, knoten);
            if (adr == SPF_IR_WERT_UNGÜLTIG)
            {
                return senker_konst_ganz(s, SPF_IR_TYP_G32, 0);
            }
            if (senker_ist_aggregat(knoten->datentyp))
            {
                return adr;
            }

            SPF_ir_typ_e t = spf_ir_typ_von_datentyp(knoten->datentyp);
            if (t == SPF_IR_TYP_EINHEIT) t = SPF_IR_TYP_G32;
            return senker_emit_laden(s, adr, t);
        }

        case AST_KNOTEN_AUSDRUCK_INDEX:
        {
            g32 adr = senker_lwert_adresse(s, knoten);
            if (adr == SPF_IR_WERT_UNGÜLTIG)
            {
                return senker_konst_ganz(s, SPF_IR_TYP_G32, 0);
            }
            if (senker_ist_aggregat(knoten->datentyp))
            {
                return adr;
            }

            SPF_ir_typ_e t = spf_ir_typ_von_datentyp(knoten->datentyp);
            if (t == SPF_IR_TYP_EINHEIT) t = SPF_IR_TYP_G32;
            return senker_emit_laden(s, adr, t);
        }

        case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
        {
            g64 größe = senker_datentyp_größe(knoten->datentyp);
            g32 adr = senker_emit_alloka(s, größe);
            senker_kompositum_in_ziel_senken(s, knoten, adr, knoten->datentyp);
            return adr;
        }

        case AST_KNOTEN_AUSDRUCK_AUFRUF:
        {
            SYN_knoten_t* basis = knoten->ausdruck->aufruf.basis;
            SEM_symbol_t* ziel_sym = basis != NULL ? basis->symbol : NULL;
            BIS_text_t ziel_name = bis_text("");

            if (basis != NULL && basis->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
            {
                ziel_name = SynAusdr_Text(basis).wert;
            }
            else if (basis != NULL && basis->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT &&
                     basis->ausdruck->eigenschaft.eigenschaft != NULL)
            {
                ziel_name = SynAusdr_Text(basis->ausdruck->eigenschaft.eigenschaft).wert;
            }

            SPF_senker_symbol_eintrag_t* mod = senker_modul_symbol_suchen(s, ziel_sym, ziel_name);
            g32 routine_id = (mod != NULL) ? mod->routine_id : SPF_IR_ROUTINE_UNGÜLTIG;
            if (routine_id == SPF_IR_ROUTINE_UNGÜLTIG)
            {
                SPF_ir_routine_t* r = spf_ir_routine_suchen(s->modul, ziel_name);
                if (r != NULL)
                {
                    routine_id = r->id;
                }
            }

            if (routine_id == SPF_IR_ROUTINE_UNGÜLTIG)
            {
                return SPF_IR_WERT_UNGÜLTIG;
            }

            SPF_ir_routine_t* ziel_r = bis_sf_element(&s->modul->routinen, (n64)routine_id);
            BIS_feld_t argumente = knoten->ausdruck->aufruf.argumente;
            g32 arg_anzahl = bis_feld_anzahl(argumente);

            // Argumente zuerst auswerten (wichtig bei verschachtelten Aufrufen!)
            g32* arg_ids = NULL;
            if (arg_anzahl > 0)
            {
                arg_ids = (g32*)s->speicher->Anfordern(s->speicher, (g64)arg_anzahl * (g64)sizeof(g32));
                for (g32 i = 0; i < arg_anzahl; ++i)
                {
                    SYN_knoten_t* arg = bis_feld_zgr_element(argumente, i);
                    g32 w = senker_ausdruck_senken(s, arg);
                    if ((n64)i < bis_sf_anzahl(&ziel_r->parameter_typen))
                    {
                        SPF_ir_typ_e erw = bis_sf_wert(&ziel_r->parameter_typen, (n64)i);
                        w = senker_wert_anpassen(s, w, erw);
                    }
                    arg_ids[i] = w;
                }
            }

            g32 arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente);
            for (g32 i = 0; i < arg_anzahl; ++i)
            {
                bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, arg_ids[i]);
            }

            SPF_ir_anweisung_t a = {
                .op = SPF_IR_OP_AUFRUF,
                .typ = ziel_r->rückgabe_typ,
                .op1 = SPF_IR_WERT_UNGÜLTIG,
                .op2 = SPF_IR_WERT_UNGÜLTIG,
                .ganz_wert = routine_id,
                .arg_start = arg_start,
                .arg_anzahl = arg_anzahl,
            };
            return senker_emit(s, a, ziel_r->rückgabe_typ != SPF_IR_TYP_EINHEIT);
        }

        case AST_KNOTEN_AUSDRUCK_AUSFÜHREN:
        {
            // Falls Comptime (#!) den Ausdruck bereits zu einer Konstante gefaltet hat:
            if (knoten->wert != NULL)
            {
                switch (knoten->wert->art)
                {
                    case BIS_WERT_ART_GANZZAHL:
                    {
                        SPF_ir_typ_e t = spf_ir_typ_von_datentyp(knoten->datentyp);
                        if (!spf_ir_typ_ist_ganzzahl(t)) t = SPF_IR_TYP_G32;
                        return senker_konst_ganz(s, t, knoten->wert->wert_g64);
                    }
                    case BIS_WERT_ART_DEZIMALZAHL:
                    {
                        SPF_ir_typ_e t = spf_ir_typ_von_datentyp(knoten->datentyp);
                        if (!spf_ir_typ_ist_dezimal(t)) t = SPF_IR_TYP_D64;
                        return senker_konst_dezimal(s, t, knoten->wert->wert_d64);
                    }
                    case BIS_WERT_ART_WAHRHEITSWERT:
                        return senker_konst_bool(s, knoten->wert->wert_w32);
                    case BIS_WERT_ART_TEXT:
                        return senker_konst_text(s, knoten->wert->wert_txt);
                    default:
                        break;
                }
            }
            return senker_ausdruck_senken(s, knoten->ausdruck->ausführen.ausdruck);
        }

        default:
            return SPF_IR_WERT_UNGÜLTIG;
    }
}

static void
senker_lokale_variable_senken(SPF_senker_t* s, SYN_knoten_t* dekl_knoten)
{
    if (dekl_knoten == NULL || dekl_knoten->deklaration == NULL)
    {
        return;
    }

    BIS_feld_t namen = dekl_knoten->deklaration->namen;
    SYN_knoten_t* init = dekl_knoten->deklaration->initialisierung;
    g32 anz = bis_feld_anzahl(namen);

    for (g32 i = 0; i < anz; ++i)
    {
        SYN_knoten_t* name_knoten = bis_feld_zgr_element(namen, i);
        BIS_text_t name = SynAusdr_Text(name_knoten).wert;
        SEM_symbol_t* sym = name_knoten->symbol != NULL ? name_knoten->symbol : dekl_knoten->symbol;
        SEM_datentyp_t* dt = (sym != NULL && sym->datentyp != NULL) ? sym->datentyp : dekl_knoten->datentyp;
        if (dt == NULL && init != NULL)
        {
            dt = init->datentyp;
        }

        g64 größe = senker_datentyp_größe(dt);
        g32 slot = senker_emit_alloka(s, größe);

        SPF_senker_symbol_eintrag_t eintrag = {
            .symbol = sym,
            .name = name,
            .wert_id = slot,
            .global_id = -1,
            .routine_id = SPF_IR_ROUTINE_UNGÜLTIG,
            .datentyp = dt,
        };
        bis_sf_hinzufügen(s->speicher, &s->lokale_symbole, eintrag);

        if (init != NULL && syn_ausdruck_gültig(init))
        {
            if (init->art == AST_KNOTEN_AUSDRUCK_KOMPOSITUM && senker_ist_aggregat(dt))
            {
                senker_kompositum_in_ziel_senken(s, init, slot, dt);
            }
            else if (senker_ist_aggregat(dt))
            {
                g32 quell_adr = senker_ausdruck_senken(s, init);
                senker_emit_kopieren(s, slot, quell_adr, größe);
            }
            else
            {
                g32 init_wert = senker_ausdruck_senken(s, init);
                SPF_ir_typ_e ir_typ = spf_ir_typ_von_datentyp(dt);
                if (ir_typ == SPF_IR_TYP_EINHEIT) ir_typ = senker_wert_typ(s, init_wert);
                senker_emit_speichern(s, slot, init_wert, ir_typ);
            }
        }
    }
}

static void
senker_anweisung_senken(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    if (knoten == NULL || knoten->anweisung == NULL || senker_block_abgeschlossen(s))
    {
        return;
    }

    SYN_anweisung_t* anw = knoten->anweisung;

    switch (knoten->art)
    {
        case AST_KNOTEN_ANWEISUNG_UNGÜLTIG:
        case AST_KNOTEN_ANWEISUNG_IMPORT:
        case AST_KNOTEN_ANWEISUNG_LADE:
            break;

        case AST_KNOTEN_ANWEISUNG_DEKLARATION:
        {
            SYN_knoten_t* dekl = anw->deklaration.deklaration;
            if (dekl != NULL && dekl->art == AST_KNOTEN_DEKLARATION_VARIABLE)
            {
                senker_lokale_variable_senken(s, dekl);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_BLOCK:
        {
            n64 vorher_symbole = bis_sf_anzahl(&s->lokale_symbole);
            n64 vorher_final = bis_sf_anzahl(&s->final_stapel);

            g32 anz = bis_feld_anzahl(anw->block.anweisungen);
            for (g32 i = 0; i < anz; ++i)
            {
                if (senker_block_abgeschlossen(s))
                {
                    break;
                }
                SYN_knoten_t* kind = bis_feld_zgr_element(anw->block.anweisungen, i);
                senker_anweisung_senken(s, kind);
            }

            if (!senker_block_abgeschlossen(s))
            {
                senker_final_ausführen_bis(s, vorher_final);
            }
            s->final_stapel.basis.anzahl = vorher_final;
            s->lokale_symbole.basis.anzahl = vorher_symbole;
        } break;

        case AST_KNOTEN_ANWEISUNG_FINAL:
        {
            bis_sf_hinzufügen(s->speicher, &s->final_stapel, anw->final.anweisung);
        } break;

        case AST_KNOTEN_ANWEISUNG_AUSDRUCK:
        {
            senker_ausdruck_senken(s, anw->ausdruck.ausdruck);
        } break;

        case AST_KNOTEN_ANWEISUNG_AUSGABE:
        {
            g32 wert = senker_ausdruck_senken(s, anw->ausgabe.ausdruck);
            if (wert != SPF_IR_WERT_UNGÜLTIG)
            {
                SPF_ir_anweisung_t a = {
                    .op = SPF_IR_OP_AUSGABE,
                    .typ = senker_wert_typ(s, wert),
                    .op1 = wert,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                };
                senker_emit(s, a, false);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_ZUWEISUNG:
        {
            SYN_knoten_t* links = anw->zuweisung.links;
            SYN_knoten_t* rechts = anw->zuweisung.rechts;
            g32 op_art = anw->zuweisung.op != NULL ? anw->zuweisung.op->art : SPF_GLIED_ZUWEISUNG;

            g32 ziel_adr = senker_lwert_adresse(s, links);
            if (ziel_adr == SPF_IR_WERT_UNGÜLTIG)
            {
                break;
            }

            SEM_datentyp_t* ziel_dt = links->datentyp;
            if (op_art == SPF_GLIED_ZUWEISUNG && senker_ist_aggregat(ziel_dt))
            {
                if (rechts->art == AST_KNOTEN_AUSDRUCK_KOMPOSITUM)
                {
                    senker_kompositum_in_ziel_senken(s, rechts, ziel_adr, ziel_dt);
                }
                else
                {
                    g32 quell_adr = senker_ausdruck_senken(s, rechts);
                    senker_emit_kopieren(s, ziel_adr, quell_adr, senker_datentyp_größe(ziel_dt));
                }
                break;
            }

            g32 rechts_wert = senker_ausdruck_senken(s, rechts);
            SPF_ir_typ_e ziel_typ = spf_ir_typ_von_datentyp(ziel_dt);
            if (ziel_typ == SPF_IR_TYP_EINHEIT)
            {
                ziel_typ = senker_wert_typ(s, rechts_wert);
            }

            if (op_art != SPF_GLIED_ZUWEISUNG)
            {
                g32 alt = senker_emit_laden(s, ziel_adr, ziel_typ);
                g32 rhs = senker_wert_anpassen(s, rechts_wert, ziel_typ);
                SPF_ir_op_e ir_op = SPF_IR_OP_ADD;
                switch (op_art)
                {
                    case SPF_GLIED_ZUWEISUNG_PLUS:        ir_op = SPF_IR_OP_ADD; break;
                    case SPF_GLIED_ZUWEISUNG_MINUS:       ir_op = SPF_IR_OP_SUB; break;
                    case SPF_GLIED_ZUWEISUNG_STERN:       ir_op = SPF_IR_OP_MUL; break;
                    case SPF_GLIED_ZUWEISUNG_DOPPELPUNKT: ir_op = SPF_IR_OP_DIV; break;
                    case SPF_GLIED_ZUWEISUNG_PROZENT:     ir_op = SPF_IR_OP_MOD; break;
                    default: break;
                }
                SPF_ir_anweisung_t rechen = {
                    .op = ir_op,
                    .typ = ziel_typ,
                    .op1 = alt,
                    .op2 = rhs,
                };
                rechts_wert = senker_emit(s, rechen, true);
            }

            senker_emit_speichern(s, ziel_adr, rechts_wert, ziel_typ);
        } break;

        case AST_KNOTEN_ANWEISUNG_WENN:
        {
            g32 bed = senker_ausdruck_senken(s, anw->wenn.bedingung);
            w32 hat_alt = anw->wenn.alternative != NULL &&
                          anw->wenn.alternative->art != AST_KNOTEN_ANWEISUNG_UNGÜLTIG;

            SPF_ir_block_t* b_dann = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("wenn_dann"));
            SPF_ir_block_t* b_alt  = hat_alt ? spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("wenn_sonst")) : NULL;
            SPF_ir_block_t* b_ende = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("wenn_ende"));

            senker_emit_verzweigung(s, bed, b_dann->id, hat_alt ? b_alt->id : b_ende->id);

            s->aktueller_block = b_dann->id;
            senker_anweisung_senken(s, anw->wenn.rumpf);
            senker_emit_sprung(s, b_ende->id);

            if (hat_alt)
            {
                s->aktueller_block = b_alt->id;
                senker_anweisung_senken(s, anw->wenn.alternative);
                senker_emit_sprung(s, b_ende->id);
            }

            s->aktueller_block = b_ende->id;
        } break;

        case AST_KNOTEN_ANWEISUNG_SOLANGE:
        {
            SPF_ir_block_t* b_kopf  = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("solange_kopf"));
            SPF_ir_block_t* b_rumpf = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("solange_rumpf"));
            SPF_ir_block_t* b_ende  = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("solange_ende"));

            senker_emit_sprung(s, b_kopf->id);

            s->aktueller_block = b_kopf->id;
            g32 bed = senker_ausdruck_senken(s, anw->solange.bedingung);
            senker_emit_verzweigung(s, bed, b_rumpf->id, b_ende->id);

            SPF_senker_schleife_t sch = {
                .weiter_block = b_kopf->id,
                .raus_block = b_ende->id,
                .final_tiefe = bis_sf_anzahl(&s->final_stapel),
            };
            bis_sf_hinzufügen(s->speicher, &s->schleifen, sch);

            s->aktueller_block = b_rumpf->id;
            senker_anweisung_senken(s, anw->solange.rumpf);
            senker_emit_sprung(s, b_kopf->id);

            bis_sf_entfernen_ende(&s->schleifen);
            s->aktueller_block = b_ende->id;
        } break;

        case AST_KNOTEN_ANWEISUNG_FÜR:
        {
            SYN_knoten_t* bed_knoten = anw->für.bedingung;
            if (bed_knoten == NULL || bed_knoten->art != AST_KNOTEN_AUSDRUCK_REIHE)
            {
                break;
            }

            n64 vorher_symbole = bis_sf_anzahl(&s->lokale_symbole);

            g32 min_wert = senker_ausdruck_senken(s, bed_knoten->ausdruck->reihe.min);
            g32 max_wert = senker_ausdruck_senken(s, bed_knoten->ausdruck->reihe.max);
            SPF_ir_typ_e idx_typ = SPF_IR_TYP_G32;
            if (spf_ir_typ_ist_ganzzahl(senker_wert_typ(s, min_wert)))
            {
                idx_typ = senker_wert_typ(s, min_wert);
            }
            min_wert = senker_wert_anpassen(s, min_wert, idx_typ);
            max_wert = senker_wert_anpassen(s, max_wert, idx_typ);

            g32 idx_slot = senker_emit_alloka(s, spf_ir_typ_byte_größe(idx_typ));
            senker_emit_speichern(s, idx_slot, min_wert, idx_typ);

            if (anw->für.index != NULL && anw->für.index->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
            {
                SPF_senker_symbol_eintrag_t eintrag = {
                    .symbol = anw->für.index->symbol,
                    .name = SynAusdr_Text(anw->für.index).wert,
                    .wert_id = idx_slot,
                    .global_id = -1,
                    .routine_id = SPF_IR_ROUTINE_UNGÜLTIG,
                    .datentyp = anw->für.index->datentyp,
                };
                bis_sf_hinzufügen(s->speicher, &s->lokale_symbole, eintrag);
            }

            SPF_ir_block_t* b_kopf    = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("für_kopf"));
            SPF_ir_block_t* b_rumpf   = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("für_rumpf"));
            SPF_ir_block_t* b_schritt = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("für_schritt"));
            SPF_ir_block_t* b_ende    = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("für_ende"));

            senker_emit_sprung(s, b_kopf->id);

            s->aktueller_block = b_kopf->id;
            g32 akt = senker_emit_laden(s, idx_slot, idx_typ);
            SPF_ir_anweisung_t vergl = {
                .op = SPF_IR_OP_KLEINER_GLEICH,
                .typ = SPF_IR_TYP_BOOL,
                .op1 = akt,
                .op2 = max_wert,
            };
            g32 weiter_gehen = senker_emit(s, vergl, true);
            senker_emit_verzweigung(s, weiter_gehen, b_rumpf->id, b_ende->id);

            SPF_senker_schleife_t sch = {
                .weiter_block = b_schritt->id,
                .raus_block = b_ende->id,
                .final_tiefe = bis_sf_anzahl(&s->final_stapel),
            };
            bis_sf_hinzufügen(s->speicher, &s->schleifen, sch);

            s->aktueller_block = b_rumpf->id;
            senker_anweisung_senken(s, anw->für.rumpf);
            senker_emit_sprung(s, b_schritt->id);

            s->aktueller_block = b_schritt->id;
            g32 akt2 = senker_emit_laden(s, idx_slot, idx_typ);
            g32 eins = senker_konst_ganz(s, idx_typ, 1);
            SPF_ir_anweisung_t inc = {
                .op = SPF_IR_OP_ADD,
                .typ = idx_typ,
                .op1 = akt2,
                .op2 = eins,
            };
            g32 neu = senker_emit(s, inc, true);
            senker_emit_speichern(s, idx_slot, neu, idx_typ);
            senker_emit_sprung(s, b_kopf->id);

            bis_sf_entfernen_ende(&s->schleifen);
            s->lokale_symbole.basis.anzahl = vorher_symbole;
            s->aktueller_block = b_ende->id;
        } break;

        case AST_KNOTEN_ANWEISUNG_WEICHE:
        {
            g32 ziel_wert = senker_ausdruck_senken(s, anw->weiche.ausdruck);
            SPF_ir_typ_e ziel_typ = senker_wert_typ(s, ziel_wert);
            SPF_ir_block_t* b_ende = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("weiche_ende"));

            g32 anz = bis_feld_anzahl(anw->weiche.muster);
            for (g32 i = 0; i < anz; ++i)
            {
                SYN_muster_t* m = bis_feld_zgr_element(anw->weiche.muster, i);
                SPF_ir_block_t* b_arm = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("weiche_arm"));
                SPF_ir_block_t* b_nächster = (i + 1 < anz)
                    ? spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("weiche_prüf"))
                    : b_ende;

                g32 muster_wert = senker_ausdruck_senken(s, m->muster);
                muster_wert = senker_wert_anpassen(s, muster_wert, ziel_typ);

                SPF_ir_anweisung_t gl = {
                    .op = SPF_IR_OP_GLEICH,
                    .typ = SPF_IR_TYP_BOOL,
                    .op1 = ziel_wert,
                    .op2 = muster_wert,
                };
                g32 passt = senker_emit(s, gl, true);
                senker_emit_verzweigung(s, passt, b_arm->id, b_nächster->id);

                s->aktueller_block = b_arm->id;
                senker_anweisung_senken(s, m->anweisung);
                senker_emit_sprung(s, b_ende->id);

                s->aktueller_block = b_nächster->id;
            }

            if (s->aktueller_block != b_ende->id)
            {
                senker_emit_sprung(s, b_ende->id);
                s->aktueller_block = b_ende->id;
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_WEITER:
        {
            if (!bis_sf_leer(&s->schleifen))
            {
                SPF_senker_schleife_t* sch = bis_sf_letztes(&s->schleifen);
                senker_final_ausführen_bis(s, sch->final_tiefe);
                senker_emit_sprung(s, sch->weiter_block);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_RAUS:
        {
            if (!bis_sf_leer(&s->schleifen))
            {
                SPF_senker_schleife_t* sch = bis_sf_letztes(&s->schleifen);
                senker_final_ausführen_bis(s, sch->final_tiefe);
                senker_emit_sprung(s, sch->raus_block);
            }
        } break;

        case AST_KNOTEN_ANWEISUNG_RES:
        {
            g32 wert = SPF_IR_WERT_UNGÜLTIG;
            if (anw->res.ausdruck != NULL && syn_ausdruck_gültig(anw->res.ausdruck))
            {
                wert = senker_ausdruck_senken(s, anw->res.ausdruck);
            }
            senker_final_ausführen_bis(s, 0);
            senker_emit_rückgabe(s, wert);
        } break;

        case AST_KNOTEN_ANWEISUNG_MARKIERUNG:
        {
            g32 ziel_block = senker_markierung_block_suchen_oder_anlegen(s, anw->markierung.markierung);
            senker_emit_sprung(s, ziel_block);
            s->aktueller_block = ziel_block;
        } break;

        case AST_KNOTEN_ANWEISUNG_SPRUNG:
        {
            if (anw->sprung.markierung != NULL && anw->sprung.markierung->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
            {
                g32 ziel_block = senker_markierung_block_suchen_oder_anlegen(
                    s, SynAusdr_Text(anw->sprung.markierung).wert);
                senker_emit_sprung(s, ziel_block);
            }
        } break;

        default:
            break;
    }
}

static void
senker_asb_deklarationen_registrieren(SPF_senker_t* s, SYN_asb_t* asb, BIS_text_t modul_präfix)
{
    if (asb == NULL)
    {
        return;
    }

    g32 anz = bis_feld_anzahl(asb->anweisungen);
    for (g32 i = 0; i < anz; ++i)
    {
        SYN_knoten_t* anw = bis_feld_zgr_element(asb->anweisungen, i);
        if (anw == NULL || anw->art != AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }

        SYN_knoten_t* dekl = anw->anweisung->deklaration.deklaration;
        if (dekl == NULL || dekl->deklaration == NULL)
        {
            continue;
        }

        if (dekl->art == AST_KNOTEN_DEKLARATION_ROUTINE)
        {
            SYN_knoten_t* name_knoten = bis_feld_zgr_element(dekl->deklaration->namen, 0);
            BIS_text_t kurz_name = SynAusdr_Text(name_knoten).wert;
            SEM_symbol_t* sym = name_knoten->symbol != NULL ? name_knoten->symbol : dekl->symbol;

            // Pruefe ob genau diese Routine-Deklaration bereits registriert wurde
            if (sym != NULL && senker_modul_symbol_suchen(s, sym, bis_text("")) != NULL)
            {
                continue;
            }

            BIS_text_t voll_name = kurz_name;
            if (modul_präfix.daten != NULL && modul_präfix.größe > 0)
            {
                g64 ges = modul_präfix.größe + 2 + kurz_name.größe;
                char* buf = (char*)s->speicher->Anfordern(s->speicher, ges + 1);
                memcpy(buf, modul_präfix.daten, (size_t)modul_präfix.größe);
                buf[modul_präfix.größe] = ':';
                buf[modul_präfix.größe + 1] = ':';
                memcpy(buf + modul_präfix.größe + 2, kurz_name.daten, (size_t)kurz_name.größe);
                buf[ges] = '\0';
                voll_name = bis_text(buf);
            }

            SEM_datentyp_t* r_dt = (sym != NULL && sym->datentyp != NULL) ? sym->datentyp : dekl->datentyp;
            SPF_ir_typ_e rückgabe = SPF_IR_TYP_EINHEIT;
            if (r_dt != NULL && r_dt->art == SPF_DATENTYP_ART_ROUTINE && r_dt->routine.rückgabe != NULL)
            {
                rückgabe = spf_ir_typ_von_datentyp(r_dt->routine.rückgabe);
            }

            SPF_ir_routine_t* r = spf_ir_routine_hinzufügen(s->speicher, s->modul, voll_name, rückgabe);

            SYN_knoten_t* r_ausdruck = dekl->deklaration->routine.ausdruck;
            if (r_ausdruck != NULL && r_ausdruck->ausdruck != NULL)
            {
                BIS_feld_t params = r_ausdruck->ausdruck->routine.parameter;
                g32 p_anz = bis_feld_anzahl(params);
                for (g32 p = 0; p < p_anz; ++p)
                {
                    SYN_knoten_t* pk = bis_feld_zgr_element(params, p);
                    SYN_knoten_t* pn = bis_feld_zgr_element(pk->deklaration->namen, 0);
                    BIS_text_t pname = SynAusdr_Text(pn).wert;
                    SEM_datentyp_t* pdt = (pk->symbol != NULL && pk->symbol->datentyp != NULL)
                        ? pk->symbol->datentyp
                        : pk->datentyp;
                    SPF_ir_typ_e pt = spf_ir_typ_von_datentyp(pdt);
                    if (pt == SPF_IR_TYP_EINHEIT) pt = SPF_IR_TYP_G32;
                    bis_sf_hinzufügen(s->speicher, &r->parameter_typen, pt);
                    bis_sf_hinzufügen(s->speicher, &r->parameter_namen, pname);
                }
            }

            SPF_senker_symbol_eintrag_t eintrag = {
                .symbol = sym,
                .name = voll_name,
                .wert_id = SPF_IR_WERT_UNGÜLTIG,
                .global_id = -1,
                .routine_id = r->id,
                .datentyp = r_dt,
            };
            bis_sf_hinzufügen(s->speicher, &s->modul_symbole, eintrag);

            if (modul_präfix.größe == 0 && bis_text_ist_gleich(kurz_name, bis_text("Ausführen")))
            {
                s->modul->haupt_routine_id = r->id;
            }
        }
        else if (dekl->art == AST_KNOTEN_DEKLARATION_VARIABLE)
        {
            BIS_feld_t namen = dekl->deklaration->namen;
            g32 n_anz = bis_feld_anzahl(namen);
            for (g32 n = 0; n < n_anz; ++n)
            {
                SYN_knoten_t* nk = bis_feld_zgr_element(namen, n);
                BIS_text_t name = SynAusdr_Text(nk).wert;
                SEM_symbol_t* sym = nk->symbol != NULL ? nk->symbol : dekl->symbol;
                if (sym != NULL && senker_modul_symbol_suchen(s, sym, bis_text("")) != NULL)
                {
                    continue;
                }

                SEM_datentyp_t* dt = (sym != NULL && sym->datentyp != NULL) ? sym->datentyp : dekl->datentyp;
                SPF_ir_typ_e t = spf_ir_typ_von_datentyp(dt);
                if (t == SPF_IR_TYP_EINHEIT) t = SPF_IR_TYP_G32;
                g64 größe = senker_datentyp_größe(dt);
                g64 ausr = (dt != NULL && dt->ausrichtung > 0) ? dt->ausrichtung : 8;

                SPF_ir_global_t* g = spf_ir_global_hinzufügen(s->speicher, s->modul, name, t, größe, ausr);
                SPF_senker_symbol_eintrag_t eintrag = {
                    .symbol = sym,
                    .name = name,
                    .wert_id = SPF_IR_WERT_UNGÜLTIG,
                    .global_id = g->id,
                    .routine_id = SPF_IR_ROUTINE_UNGÜLTIG,
                    .datentyp = dt,
                };
                bis_sf_hinzufügen(s->speicher, &s->modul_symbole, eintrag);
            }
        }
    }
}

static void
senker_asb_rümpfe_senken(SPF_senker_t* s, SYN_asb_t* asb, SPF_ir_routine_t* init_routine, g32* init_block_id)
{
    if (asb == NULL)
    {
        return;
    }

    g32 anz = bis_feld_anzahl(asb->anweisungen);
    for (g32 i = 0; i < anz; ++i)
    {
        SYN_knoten_t* anw = bis_feld_zgr_element(asb->anweisungen, i);
        if (anw == NULL || anw->art != AST_KNOTEN_ANWEISUNG_DEKLARATION)
        {
            continue;
        }

        SYN_knoten_t* dekl = anw->anweisung->deklaration.deklaration;
        if (dekl == NULL || dekl->deklaration == NULL)
        {
            continue;
        }

        if (dekl->art == AST_KNOTEN_DEKLARATION_ROUTINE)
        {
            SYN_knoten_t* name_knoten = bis_feld_zgr_element(dekl->deklaration->namen, 0);
            SEM_symbol_t* sym = name_knoten->symbol != NULL ? name_knoten->symbol : dekl->symbol;
            BIS_text_t name = SynAusdr_Text(name_knoten).wert;

            SPF_senker_symbol_eintrag_t* eintrag = senker_modul_symbol_suchen(s, sym, name);
            if (eintrag == NULL || eintrag->routine_id == SPF_IR_ROUTINE_UNGÜLTIG)
            {
                continue;
            }

            SPF_ir_routine_t* r = bis_sf_element(&s->modul->routinen, (n64)eintrag->routine_id);
            if (bis_sf_anzahl(&r->blöcke) > 0)
            {
                continue; // Bereits gesenkt
            }

            s->aktuelle_routine = r;
            bis_sf_leeren(&s->lokale_symbole);
            bis_sf_leeren(&s->schleifen);
            bis_sf_leeren(&s->final_stapel);
            bis_sf_leeren(&s->markierungen);
            s->final_aktiv = false;

            SPF_ir_block_t* einstieg = spf_ir_block_hinzufügen(s->speicher, r, bis_text("einstieg"));
            s->aktueller_block = einstieg->id;

            SYN_knoten_t* r_ausdruck = dekl->deklaration->routine.ausdruck;
            if (r_ausdruck != NULL && r_ausdruck->ausdruck != NULL)
            {
                // Parameter in lokale Stack-Slots uebernehmen (damit sie mutierbar & adressierbar sind!)
                BIS_feld_t params = r_ausdruck->ausdruck->routine.parameter;
                g32 p_anz = bis_feld_anzahl(params);
                for (g32 p = 0; p < p_anz; ++p)
                {
                    SYN_knoten_t* pk = bis_feld_zgr_element(params, p);
                    SYN_knoten_t* pn = bis_feld_zgr_element(pk->deklaration->namen, 0);
                    BIS_text_t pname = SynAusdr_Text(pn).wert;
                    SEM_symbol_t* psym = pk->symbol != NULL ? pk->symbol : pn->symbol;
                    SEM_datentyp_t* pdt = (psym != NULL && psym->datentyp != NULL) ? psym->datentyp : pk->datentyp;
                    SPF_ir_typ_e pt = bis_sf_wert(&r->parameter_typen, (n64)p);

                    SPF_ir_anweisung_t p_anw = {
                        .op = SPF_IR_OP_PARAMETER,
                        .typ = pt,
                        .op1 = SPF_IR_WERT_UNGÜLTIG,
                        .op2 = SPF_IR_WERT_UNGÜLTIG,
                        .ganz_wert = p,
                    };
                    g32 p_wert = senker_emit(s, p_anw, true);

                    g32 slot = senker_emit_alloka(s, spf_ir_typ_byte_größe(pt));
                    senker_emit_speichern(s, slot, p_wert, pt);

                    SPF_senker_symbol_eintrag_t pe = {
                        .symbol = psym,
                        .name = pname,
                        .wert_id = slot,
                        .global_id = -1,
                        .routine_id = SPF_IR_ROUTINE_UNGÜLTIG,
                        .datentyp = pdt,
                    };
                    bis_sf_hinzufügen(s->speicher, &s->lokale_symbole, pe);
                }

                // Rumpf senken
                if (r_ausdruck->ausdruck->routine.rumpf != NULL)
                {
                    senker_anweisung_senken(s, r_ausdruck->ausdruck->routine.rumpf);
                }
            }

            // Impliziter Abschluss, falls letzter Block noch keinen Terminator hat
            if (!senker_block_abgeschlossen(s))
            {
                senker_final_ausführen_bis(s, 0);
                senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
            }

            // Garantiere, dass jeder Basisblock der Routine sauber mit einem Terminator endet
            n64 b_anz = bis_sf_anzahl(&r->blöcke);
            for (n64 bi = 0; bi < b_anz; ++bi)
            {
                SPF_ir_block_t* blk = bis_sf_element(&r->blöcke, bi);
                if (!blk->abgeschlossen)
                {
                    s->aktueller_block = blk->id;
                    senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
                }
            }
        }
        else if (dekl->art == AST_KNOTEN_DEKLARATION_VARIABLE && init_routine != NULL && init_block_id != NULL)
        {
            SYN_knoten_t* init = dekl->deklaration->initialisierung;
            if (init == NULL || !syn_ausdruck_gültig(init))
            {
                continue;
            }

            s->aktuelle_routine = init_routine;
            s->aktueller_block = *init_block_id;
            bis_sf_leeren(&s->lokale_symbole);
            bis_sf_leeren(&s->schleifen);
            bis_sf_leeren(&s->final_stapel);
            bis_sf_leeren(&s->markierungen);

            BIS_feld_t namen = dekl->deklaration->namen;
            g32 n_anz = bis_feld_anzahl(namen);
            for (g32 n = 0; n < n_anz; ++n)
            {
                SYN_knoten_t* nk = bis_feld_zgr_element(namen, n);
                SEM_symbol_t* sym = nk->symbol != NULL ? nk->symbol : dekl->symbol;
                BIS_text_t name = SynAusdr_Text(nk).wert;
                SPF_senker_symbol_eintrag_t* ge = senker_modul_symbol_suchen(s, sym, name);
                if (ge == NULL || ge->global_id < 0)
                {
                    continue;
                }

                SPF_ir_anweisung_t g_adr_anw = {
                    .op = SPF_IR_OP_GLOBAL_ADRESSE,
                    .typ = SPF_IR_TYP_ZEIGER,
                    .op1 = SPF_IR_WERT_UNGÜLTIG,
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                    .ganz_wert = ge->global_id,
                };
                g32 g_adr = senker_emit(s, g_adr_anw, true);

                if (init->art == AST_KNOTEN_AUSDRUCK_KOMPOSITUM && senker_ist_aggregat(ge->datentyp))
                {
                    senker_kompositum_in_ziel_senken(s, init, g_adr, ge->datentyp);
                }
                else if (senker_ist_aggregat(ge->datentyp))
                {
                    g32 quell_adr = senker_ausdruck_senken(s, init);
                    senker_emit_kopieren(s, g_adr, quell_adr, senker_datentyp_größe(ge->datentyp));
                }
                else
                {
                    g32 wert = senker_ausdruck_senken(s, init);
                    SPF_ir_typ_e t = spf_ir_typ_von_datentyp(ge->datentyp);
                    if (t == SPF_IR_TYP_EINHEIT) t = senker_wert_typ(s, wert);
                    senker_emit_speichern(s, g_adr, wert, t);
                }
            }

            *init_block_id = s->aktueller_block;
        }
    }
}

SPF_senker_t*
spf_senker_erstellen(BIS_speicher_t* speicher)
{
    if (speicher == NULL)
    {
        return NULL;
    }

    SPF_senker_t* erg = (SPF_senker_t*)speicher->Anfordern(speicher, (g64)sizeof(SPF_senker_t));
    if (erg != NULL)
    {
        memset(erg, 0, sizeof(SPF_senker_t));
    }
    return erg;
}

void
spf_senker_init(
    BIS_speicher_t* speicher,
    SPF_senker_t* senker,
    SPF_schöpfer_t* schöpfer,
    SYN_asb_t* asb,
    SEM_t* semantik)
{
    if (speicher == NULL || senker == NULL)
    {
        return;
    }

    memset(senker, 0, sizeof(SPF_senker_t));
    senker->speicher = speicher;
    senker->schöpfer = schöpfer;
    senker->asb = asb;
    senker->semantik = semantik;
    senker->diagnostik = semantik != NULL ? semantik->diagnostik : spf_diagnostik(speicher);
    senker->modul = spf_ir_modul_erstellen(speicher);
    spf_ir_modul_init(speicher, senker->modul);

    bis_sf_init(&senker->modul_symbole);
    bis_sf_init(&senker->lokale_symbole);
    bis_sf_init(&senker->schleifen);
    bis_sf_init(&senker->final_stapel);
    bis_sf_init(&senker->markierungen);
    senker->aktueller_block = SPF_IR_BLOCK_UNGÜLTIG;
}

SPF_ir_modul_t*
spf_senker_ausführen(SPF_senker_t* senker)
{
    if (senker == NULL || senker->asb == NULL)
    {
        return NULL;
    }

    // Pass 1: Alle Routinen & Globale registrieren (importierte Module + Haupt-ASB)
    if (senker->schöpfer != NULL && senker->schöpfer->module != NULL)
    {
        n64 mod_anz = bis_sf_anzahl(&senker->schöpfer->module->module);
        for (n64 i = 0; i < mod_anz; ++i)
        {
            SPF_modul_t* m = bis_sf_element(&senker->schöpfer->module->module, i);
            if (m != NULL && m->status == SPF_MODUL_STATUS_GELADEN && m->asb != NULL)
            {
                senker_asb_deklarationen_registrieren(senker, m->asb, m->schlüssel);
            }
        }
    }
    senker_asb_deklarationen_registrieren(senker, senker->asb, bis_text(""));

    // Interne __init Routine fuer globale Variablen-Initialisierungen
    SPF_ir_routine_t* init_r = spf_ir_routine_hinzufügen(
        senker->speicher, senker->modul, bis_text("__init"), SPF_IR_TYP_EINHEIT);
    SPF_ir_block_t* init_b = spf_ir_block_hinzufügen(senker->speicher, init_r, bis_text("einstieg"));
    g32 init_block_id = init_b->id;
    senker->modul->init_routine_id = init_r->id;

    // Pass 2: Alle Routinenruempfe & globale Initialisierungen senken
    if (senker->schöpfer != NULL && senker->schöpfer->module != NULL)
    {
        n64 mod_anz = bis_sf_anzahl(&senker->schöpfer->module->module);
        for (n64 i = 0; i < mod_anz; ++i)
        {
            SPF_modul_t* m = bis_sf_element(&senker->schöpfer->module->module, i);
            if (m != NULL && m->status == SPF_MODUL_STATUS_GELADEN && m->asb != NULL)
            {
                senker_asb_rümpfe_senken(senker, m->asb, init_r, &init_block_id);
            }
        }
    }
    senker_asb_rümpfe_senken(senker, senker->asb, init_r, &init_block_id);

    // __init sauber mit RÜCKGABE abschliessen
    senker->aktuelle_routine = init_r;
    senker->aktueller_block = init_block_id;
    if (!senker_block_abgeschlossen(senker))
    {
        senker_emit_rückgabe(senker, SPF_IR_WERT_UNGÜLTIG);
    }

    // Sicherstellen, dass jede deklarierte Signatur-Routine mindestens einen Block besitzt
    n64 r_anz = bis_sf_anzahl(&senker->modul->routinen);
    for (n64 i = 0; i < r_anz; ++i)
    {
        SPF_ir_routine_t* r = bis_sf_element(&senker->modul->routinen, i);
        if (bis_sf_anzahl(&r->blöcke) == 0)
        {
            SPF_ir_block_t* b = spf_ir_block_hinzufügen(senker->speicher, r, bis_text("einstieg"));
            senker->aktuelle_routine = r;
            senker->aktueller_block = b->id;
            senker_emit_rückgabe(senker, SPF_IR_WERT_UNGÜLTIG);
        }
    }

    return senker->modul;
}

SPF_ir_routine_t*
spf_senker_ausdruck_routine_hinzufügen(
    SPF_senker_t* senker,
    BIS_text_t routine_name,
    SYN_knoten_t* ausdruck)
{
    if (senker == NULL || senker->modul == NULL || ausdruck == NULL)
    {
        return NULL;
    }

    SPF_ir_typ_e erg_typ = spf_ir_typ_von_datentyp(ausdruck->datentyp);
    SPF_ir_routine_t* r = spf_ir_routine_hinzufügen(senker->speicher, senker->modul, routine_name, erg_typ);
    SPF_ir_block_t* einstieg = spf_ir_block_hinzufügen(senker->speicher, r, bis_text("einstieg"));

    senker->aktuelle_routine = r;
    senker->aktueller_block = einstieg->id;
    bis_sf_leeren(&senker->lokale_symbole);
    bis_sf_leeren(&senker->schleifen);
    bis_sf_leeren(&senker->final_stapel);
    bis_sf_leeren(&senker->markierungen);
    senker->final_aktiv = false;

    g32 wert = senker_ausdruck_senken(senker, ausdruck);
    if (!senker_block_abgeschlossen(senker))
    {
        senker_emit_rückgabe(senker, wert);
    }

    return r;
}
