#include "rt/sss_128.h"
#include "spf/ir.h"

#include "spf/backend.h"
#include "spf/fehler.h"
#include "spf/symbol.h"
#include "bis/bs.h"

#include <stdio.h>
#include <string.h>

#include "spf/ir_bündel.c"

SPF_ir_modul_t*
spf_ir_modul_erstellen(BIS_speicher_t* speicher)
{
    if (speicher == NULL)
    {
        return NULL;
    }

    SPF_ir_modul_t* erg = (SPF_ir_modul_t*)speicher->Anfordern(speicher, (g64)sizeof(SPF_ir_modul_t));
    if (erg != NULL)
    {
        memset(erg, 0, sizeof(SPF_ir_modul_t));
    }
    return erg;
}

void
spf_ir_modul_init(BIS_speicher_t* speicher, SPF_ir_modul_t* modul)
{
    if (speicher == NULL || modul == NULL)
    {
        return;
    }

    memset(modul, 0, sizeof(SPF_ir_modul_t));
    bis_sf_init(&modul->routinen);
    modul->routinen_nach_name = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, modul->routinen_nach_name, 32);

    bis_sf_init(&modul->globale);
    modul->globale_nach_name = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, modul->globale_nach_name, 32);

    bis_sf_init(&modul->vtables);
    modul->vtables_nach_name = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, modul->vtables_nach_name, 16);

    bis_sf_init(&modul->bibliotheken);
    bis_sf_init(&modul->quellen);
    bis_sf_init(&modul->rufstellen);
    bis_sf_init(&modul->rufstelle_routinen);
    bis_sf_init(&modul->texte);
    bis_sf_init(&modul->texte_binär);
    modul->texte_index = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, modul->texte_index, 32);
    // Nummer 0 ist der leere Text, damit genullter Speicher ein gültiger leerer Text ist
    spf_ir_text_internieren(speicher, modul, bis_text(""));

    modul->haupt_routine_id = SPF_IR_ROUTINE_UNGÜLTIG;
    modul->init_routine_id = SPF_IR_ROUTINE_UNGÜLTIG;
}

SPF_ir_typ_e
spf_ir_typ_von_datentyp(SEM_datentyp_t* dt)
{
    if (dt == NULL)
    {
        return SPF_IR_TYP_EINHEIT;
    }

    switch (dt->art)
    {
        case SPF_DATENTYP_ART_EINHEIT:
        case SPF_DATENTYP_ART_UNGÜLTIG:
            return SPF_IR_TYP_EINHEIT;

        case SPF_DATENTYP_ART_BOOL:
            return SPF_IR_TYP_BOOL;

        case SPF_DATENTYP_ART_GANZE_ZAHL:
        {
            w32 vorzeichenlos = (dt->merkmale & SPF_DATENTYP_MERKMAL_VORZEICHENLOS) != 0;
            if (dt->größe <= 1) return vorzeichenlos ? SPF_IR_TYP_N8 : SPF_IR_TYP_G8;
            if (dt->größe <= 2) return vorzeichenlos ? SPF_IR_TYP_N16 : SPF_IR_TYP_G16;
            if (dt->größe <= 4) return vorzeichenlos ? SPF_IR_TYP_N32 : SPF_IR_TYP_G32;
            if (dt->größe <= 8) return vorzeichenlos ? SPF_IR_TYP_N64 : SPF_IR_TYP_G64;
            return vorzeichenlos ? SPF_IR_TYP_N128 : SPF_IR_TYP_G128;
        }

        case SPF_DATENTYP_ART_DEZIMAL_ZAHL:
            return dt->größe <= 4 ? SPF_IR_TYP_D32 : SPF_IR_TYP_D64;

        case SPF_DATENTYP_ART_VARIANTE:
            if (dt->variante.hat_payload)
            {
                return SPF_IR_TYP_ZEIGER;
            }
            return dt->variante.tag_typ != NULL
                ? spf_ir_typ_von_datentyp(dt->variante.tag_typ)
                : SPF_IR_TYP_G32;

        case SPF_DATENTYP_ART_ZEIGER:
        case SPF_DATENTYP_ART_TEXT:
        case SPF_DATENTYP_ART_CODE:
        case SPF_DATENTYP_ART_SCHABLONE:
        case SPF_DATENTYP_ART_VEREINIGUNG:
        case SPF_DATENTYP_ART_FELD:
        case SPF_DATENTYP_ART_ROUTINE:
            return SPF_IR_TYP_ZEIGER;

        case SPF_DATENTYP_ART_BÜNDEL:
            return spf_ir_typ_bündel_von(spf_ir_typ_von_datentyp(dt->bündel.basis), dt->größe);

        default:
            return SPF_IR_TYP_G64;
    }
}

g64
spf_ir_typ_byte_größe(SPF_ir_typ_e typ)
{
    switch (typ)
    {
        case SPF_IR_TYP_EINHEIT: return 0;
        case SPF_IR_TYP_BOOL:    return 1;
        case SPF_IR_TYP_G8:
        case SPF_IR_TYP_N8:      return 1;
        case SPF_IR_TYP_G16:
        case SPF_IR_TYP_N16:     return 2;
        case SPF_IR_TYP_G32:
        case SPF_IR_TYP_N32:
        case SPF_IR_TYP_D32:     return 4;
        case SPF_IR_TYP_G64:
        case SPF_IR_TYP_N64:
        case SPF_IR_TYP_D64:
        case SPF_IR_TYP_ZEIGER:
        case SPF_IR_TYP_TEXT:    return 8;
        case SPF_IR_TYP_G128:
        case SPF_IR_TYP_N128:    return 16;
        default:                 return spf_ir_typ_ist_breites_bündel(typ) ? 32 : spf_ir_typ_ist_bündel(typ) ? 16 : 8;
    }
}

// 0: Der Typ sagt nichts über den Speicher
static g32
ir_speicher_klasse(SPF_ir_typ_e typ)
{
    switch (typ)
    {
        case SPF_IR_TYP_G16:
        case SPF_IR_TYP_N16:    return 1;
        case SPF_IR_TYP_G32:
        case SPF_IR_TYP_N32:    return 2;
        case SPF_IR_TYP_G64:
        case SPF_IR_TYP_N64:    return 3;
        case SPF_IR_TYP_D32:    return 4;
        case SPF_IR_TYP_D64:    return 5;
        case SPF_IR_TYP_ZEIGER: return 6;
        default:                return 0;
    }
}

w32
spf_ir_zugriffe_getrennt(SPF_ir_typ_e a, SPF_ir_typ_e b)
{
    g32 ka = ir_speicher_klasse(a);
    g32 kb = ir_speicher_klasse(b);
    return ka != 0 && kb != 0 && ka != kb;
}

g64
spf_ir_ganz_kürzen(g64 wert, SPF_ir_typ_e typ)
{
    switch (typ)
    {
        case SPF_IR_TYP_G8:  return (g64)(g8)wert;
        case SPF_IR_TYP_G16: return (g64)(g16)wert;
        case SPF_IR_TYP_G32: return (g64)(g32)wert;
        case SPF_IR_TYP_G64: return wert;
        case SPF_IR_TYP_N8:  return (g64)(n64)(n8)(n64)wert;
        case SPF_IR_TYP_N16: return (g64)(n64)(n16)(n64)wert;
        case SPF_IR_TYP_N32: return (g64)(n64)(n32)(n64)wert;
        case SPF_IR_TYP_N64: return wert;
        default:             return wert;
    }
}

g64
spf_ir_ganz_teilen(g64 a, g64 b, w32 rest, SPF_ir_typ_e typ)
{
    if (b == -1)
    {
        // INT64_MIN / -1 löst im Prozessor einen Fehler aus
        return rest ? 0 : spf_ir_ganz_kürzen((g64)(0 - (n64)a), typ);
    }
    return rest ? a % b : spf_ir_ganz_kürzen(a / b, typ);
}

w32
spf_ir_typ_ist_128(SPF_ir_typ_e typ)
{
    return typ == SPF_IR_TYP_G128 || typ == SPF_IR_TYP_N128;
}

w32
spf_ir_typ_ist_ganzzahl(SPF_ir_typ_e typ)
{
    return (typ >= SPF_IR_TYP_G8 && typ <= SPF_IR_TYP_N64) || spf_ir_typ_ist_128(typ);
}

w32
spf_ir_typ_ist_vorzeichenlos(SPF_ir_typ_e typ)
{
    return (typ >= SPF_IR_TYP_N8 && typ <= SPF_IR_TYP_N64) || typ == SPF_IR_TYP_N128;
}

w32
spf_ir_typ_ist_dezimal(SPF_ir_typ_e typ)
{
    return typ == SPF_IR_TYP_D32 || typ == SPF_IR_TYP_D64;
}

w32
spf_ir_op_ist_terminator(SPF_ir_op_e op)
{
    return op == SPF_IR_OP_SPRUNG ||
           op == SPF_IR_OP_VERZWEIGUNG ||
           op == SPF_IR_OP_RÜCKGABE ||
           op == SPF_IR_OP_PANIK;
}

g32
spf_ir_routine_befehle(SPF_ir_routine_t* routine)
{
    g32 anzahl = 0;
    for (n64 i = 0; i < bis_sf_anzahl(&routine->blöcke); ++i)
    {
        SPF_ir_block_t* b = bis_sf_element(&routine->blöcke, i);
        anzahl += (g32)bis_sf_anzahl(&b->anweisungen);
    }
    return anzahl;
}

// Folgeblöcke über den Terminator; liefert die Anzahl (0 bis 2)
static g32
ir_nachfolger(SPF_ir_block_t* b, g32 ziele[2])
{
    n64 anzahl = bis_sf_anzahl(&b->anweisungen);
    if (anzahl == 0)
    {
        return 0;
    }
    SPF_ir_anweisung_t* letzte = bis_sf_element(&b->anweisungen, anzahl - 1);
    if (letzte->op == SPF_IR_OP_SPRUNG)
    {
        ziele[0] = letzte->block_dann;
        return 1;
    }
    if (letzte->op == SPF_IR_OP_VERZWEIGUNG)
    {
        ziele[0] = letzte->block_dann;
        ziele[1] = letzte->block_sonst;
        return letzte->block_dann == letzte->block_sonst ? 1 : 2;
    }
    return 0;
}

w32
spf_ir_liefert_fehlerstelle(const SPF_ir_routine_t* routine)
{
    return routine->ist_fremd &&
        (bis_text_ist_gleich(routine->fremd_symbol, bis_text("__errno_location")) ||
            bis_text_ist_gleich(routine->fremd_symbol, bis_text("_errno")));
}

static w32
ir_ruft_fehlerstelle(const SPF_ir_modul_t* modul, const SPF_ir_routine_t* routine, w32 auch_hülle)
{
    for (n64 b = 0; b < bis_sf_anzahl(&routine->blöcke); ++b)
    {
        const SPF_ir_block_t* block = bis_sf_element(&routine->blöcke, b);
        for (n64 a = 0; a < bis_sf_anzahl(&block->anweisungen); ++a)
        {
            const SPF_ir_anweisung_t* ia = bis_sf_element(&block->anweisungen, a);
            if (ia->op != SPF_IR_OP_AUFRUF || ia->ganz_wert < 0 || (n64)ia->ganz_wert >= bis_sf_anzahl(&modul->routinen))
            {
                continue;
            }
            const SPF_ir_routine_t* ziel = bis_sf_element(&modul->routinen, (n64)ia->ganz_wert);
            if (spf_ir_liefert_fehlerstelle(ziel) ||
                (auch_hülle && ziel->rückgabe_typ == SPF_IR_TYP_ZEIGER && ir_ruft_fehlerstelle(modul, ziel, false)))
            {
                return true;
            }
        }
    }
    return false;
}

w32
spf_ir_holt_fehlerstelle(const SPF_ir_modul_t* modul, const SPF_ir_routine_t* routine)
{
    return ir_ruft_fehlerstelle(modul, routine, true);
}

w32
spf_ir_startet_fasern(const SPF_ir_modul_t* modul)
{
    for (n64 r = 0; r < bis_sf_anzahl(&modul->routinen); ++r)
    {
        const SPF_ir_routine_t* routine = bis_sf_element(&modul->routinen, r);
        for (n64 b = 0; b < bis_sf_anzahl(&routine->blöcke); ++b)
        {
            const SPF_ir_block_t* block = bis_sf_element(&routine->blöcke, b);
            for (n64 a = 0; a < bis_sf_anzahl(&block->anweisungen); ++a)
            {
                if (bis_sf_element(&block->anweisungen, a)->op == SPF_IR_OP_FASER_STARTEN)
                {
                    return true;
                }
            }
        }
    }
    return false;
}

// McCabe als Entscheidungen + 1; gleich Kanten - Knoten + 2, wenn alle Ausgänge (`ergo`, Panik) in ein
// gemeinsames Ende münden. Nur erreichbare Blöcke zählen: der Senker hinterlässt vor der Optimierung tote.
g32
spf_ir_routine_komplexität(SPF_ir_routine_t* routine)
{
    n64 blöcke = bis_sf_anzahl(&routine->blöcke);
    if (blöcke == 0)
    {
        return 0;
    }
    BIS_speicher_t speicher = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    n8* gesehen = speicher.Anfordern(&speicher, (g64)blöcke);
    g32* offen = speicher.Anfordern(&speicher, (g64)blöcke * (g64)sizeof(g32));
    memset(gesehen, 0, (size_t)blöcke);
    g64 offen_anzahl = 0;
    offen[offen_anzahl++] = 0;
    gesehen[0] = 1;
    g64 entscheidungen = 0;
    while (offen_anzahl > 0)
    {
        g32 id = offen[--offen_anzahl];
        g32 ziele[2];
        g32 n = ir_nachfolger(bis_sf_element(&routine->blöcke, (n64)id), ziele);
        entscheidungen += n > 1 ? n - 1 : 0;
        for (g32 k = 0; k < n; ++k)
        {
            if (ziele[k] >= 0 && (n64)ziele[k] < blöcke && !gesehen[ziele[k]])
            {
                gesehen[ziele[k]] = 1;
                offen[offen_anzahl++] = ziele[k];
            }
        }
    }
    bis_speicher_arena_zerstören(&speicher);
    return (g32)(entscheidungen + 1);
}

const char*
spf_ir_typ_name(SPF_ir_typ_e typ)
{
    switch (typ)
    {
        case SPF_IR_TYP_EINHEIT: return "Einheit";
        case SPF_IR_TYP_BOOL:    return "Bool";
        case SPF_IR_TYP_G8:      return "G8";
        case SPF_IR_TYP_G16:     return "G16";
        case SPF_IR_TYP_G32:     return "G32";
        case SPF_IR_TYP_G64:     return "G64";
        case SPF_IR_TYP_N8:      return "N8";
        case SPF_IR_TYP_N16:     return "N16";
        case SPF_IR_TYP_N32:     return "N32";
        case SPF_IR_TYP_N64:     return "N64";
        case SPF_IR_TYP_D32:     return "D32";
        case SPF_IR_TYP_D64:     return "D64";
        case SPF_IR_TYP_ZEIGER:  return "zgr";
        case SPF_IR_TYP_TEXT:    return "Text";
        case SPF_IR_TYP_G128:    return "g128";
        case SPF_IR_TYP_N128:    return "n128";
        case SPF_IR_TYP_G8X16:   return "G8x16";
        case SPF_IR_TYP_G16X8:   return "G16x8";
        case SPF_IR_TYP_G32X4:   return "G32x4";
        case SPF_IR_TYP_G64X2:   return "G64x2";
        case SPF_IR_TYP_N8X16:   return "N8x16";
        case SPF_IR_TYP_N16X8:   return "N16x8";
        case SPF_IR_TYP_N32X4:   return "N32x4";
        case SPF_IR_TYP_N64X2:   return "N64x2";
        case SPF_IR_TYP_D32X4:   return "D32x4";
        case SPF_IR_TYP_D64X2:   return "D64x2";
        case SPF_IR_TYP_G8X32:   return "G8x32";
        case SPF_IR_TYP_G16X16:  return "G16x16";
        case SPF_IR_TYP_G32X8:   return "G32x8";
        case SPF_IR_TYP_G64X4:   return "G64x4";
        case SPF_IR_TYP_N8X32:   return "N8x32";
        case SPF_IR_TYP_N16X16:  return "N16x16";
        case SPF_IR_TYP_N32X8:   return "N32x8";
        case SPF_IR_TYP_N64X4:   return "N64x4";
        case SPF_IR_TYP_D32X8:   return "D32x8";
        case SPF_IR_TYP_D64X4:   return "D64x4";
        default:                 return "?";
    }
}

const char*
spf_ir_op_name(SPF_ir_op_e op)
{
    switch (op)
    {
        case SPF_IR_OP_KONST_GANZ:      return "konst.ganz";
        case SPF_IR_OP_KONST_DEZIMAL:   return "konst.dez";
        case SPF_IR_OP_KONST_BOOL:      return "konst.bool";
        case SPF_IR_OP_KONST_TEXT:      return "konst.text";
        case SPF_IR_OP_KONST_NICHTS:    return "konst.nichts";
        case SPF_IR_OP_PARAMETER:       return "param";
        case SPF_IR_OP_ADD:             return "add";
        case SPF_IR_OP_SUB:             return "sub";
        case SPF_IR_OP_MUL:             return "mul";
        case SPF_IR_OP_DIV:             return "div";
        case SPF_IR_OP_MOD:             return "mod";
        case SPF_IR_OP_NEG:             return "neg";
        case SPF_IR_OP_ADD_UMBRUCH:     return "add.umbruch";
        case SPF_IR_OP_SUB_UMBRUCH:     return "sub.umbruch";
        case SPF_IR_OP_MUL_UMBRUCH:     return "mul.umbruch";
        case SPF_IR_OP_GLEICH:          return "gl";
        case SPF_IR_OP_UNGLEICH:        return "ungl";
        case SPF_IR_OP_KLEINER:         return "kl";
        case SPF_IR_OP_KLEINER_GLEICH:  return "klgl";
        case SPF_IR_OP_GRÖSSER:         return "gr";
        case SPF_IR_OP_GRÖSSER_GLEICH:  return "grgl";
        case SPF_IR_OP_NICHT:           return "nicht";
        case SPF_IR_OP_BIT_NICHT:       return "bit.nicht";
        case SPF_IR_OP_BIT_UND:         return "bit.und";
        case SPF_IR_OP_BIT_ODER:        return "bit.oder";
        case SPF_IR_OP_BIT_XOR:         return "bit.xor";
        case SPF_IR_OP_SCHIEBEN_LINKS:  return "shl";
        case SPF_IR_OP_SCHIEBEN_RECHTS: return "shr";
        case SPF_IR_OP_WANDELN:         return "wandeln";
        case SPF_IR_OP_KOPIE:           return "kopie";
        case SPF_IR_OP_ALLOKA:          return "alloka";
        case SPF_IR_OP_GLOBAL_ADRESSE:  return "global.adr";
        case SPF_IR_OP_VTABLE_ADRESSE:  return "vtable.adr";
        case SPF_IR_OP_ROUTINE_ADRESSE: return "routine.adr";
        case SPF_IR_OP_RÜCKRUF_ADRESSE: return "rückruf.adr";
        case SPF_IR_OP_ADRESSE_VERSATZ: return "adr.versatz";
        case SPF_IR_OP_ADRESSE_INDEX:   return "adr.index";
        case SPF_IR_OP_LADEN:           return "laden";
        case SPF_IR_OP_SPEICHERN:       return "speichern";
        case SPF_IR_OP_KOPIEREN:        return "kopieren";
        case SPF_IR_OP_NULLEN:          return "nullen";
        case SPF_IR_OP_SPEICHER_KOPIEREN:    return "speicher.kopieren";
        case SPF_IR_OP_SPEICHER_SETZEN:      return "speicher.setzen";
        case SPF_IR_OP_SPEICHER_VERGLEICHEN: return "speicher.vergleichen";
        case SPF_IR_OP_MATHE:                return "mathe";
        case SPF_IR_OP_ATOMAR_LADEN:        return "atomar.laden";
        case SPF_IR_OP_ATOMAR_SPEICHERN:    return "atomar.speichern";
        case SPF_IR_OP_ATOMAR_ADDIEREN:     return "atomar.addieren";
        case SPF_IR_OP_ATOMAR_TAUSCHEN:     return "atomar.tauschen";
        case SPF_IR_OP_ATOMAR_TAUSCHEN_WENN: return "atomar.tauschen_wenn";
        case SPF_IR_OP_FADEN_STARTEN:       return "faden.starten";
        case SPF_IR_OP_FADEN_WARTEN:        return "faden.warten";
        case SPF_IR_OP_FADEN_LOSLÖSEN:      return "faden.loslösen";
        case SPF_IR_OP_FASER_STARTEN:       return "faser.starten";
        case SPF_IR_OP_FASER_NACHGEBEN:     return "faser.nachgeben";
        case SPF_IR_OP_ADRESSE_WARTEN:      return "adresse.warten";
        case SPF_IR_OP_ADRESSE_WECKEN:      return "adresse.wecken";
        case SPF_IR_OP_FASER_DIENST:        return "faser.dienst";
        case SPF_IR_OP_LECK_MELDEN:         return "leck.melden";
        case SPF_IR_OP_PROTOKOLL_ZEILE:     return "protokoll.zeile";
        case SPF_IR_OP_WERKBANK:            return "werkbank";
        case SPF_IR_OP_AUFRUF:          return "aufruf";
        case SPF_IR_OP_AUFRUF_INDIREKT: return "aufruf.indirekt";
        case SPF_IR_OP_ERGEBNIS:        return "ergebnis";
        case SPF_IR_OP_AUSGABE:         return "ausgabe";
        case SPF_IR_OP_UMGEBUNG_LADEN:  return "umgebung.laden";
        case SPF_IR_OP_UMGEBUNG_SETZEN: return "umgebung.setzen";
        case SPF_IR_OP_UMGEBUNG_MERKEN: return "umgebung.merken";
        case SPF_IR_OP_TEXT_VERGLEICHEN: return "text.vergleichen";
        case SPF_IR_OP_SPRUNG:          return "sprung";
        case SPF_IR_OP_VERZWEIGUNG:     return "verzweigung";
        case SPF_IR_OP_RÜCKGABE:        return "ergo";
        case SPF_IR_OP_PANIK:           return "panik";
        case SPF_IR_OP_PROGRAMM_ARGUMENTE:  return "programm.argumente";
        case SPF_IR_OP_KONST_BÜNDEL:       return "konst.bündel";
        case SPF_IR_OP_BÜNDEL_ALLE:        return "bündel.alle";
        case SPF_IR_OP_BÜNDEL_BAHN_LESEN:  return "bündel.lesen";
        case SPF_IR_OP_BÜNDEL_BAHN_SETZEN: return "bündel.setzen";
        case SPF_IR_OP_BÜNDEL_WÄHLEN:      return "bündel.wählen";
        case SPF_IR_OP_BÜNDEL_BITS:        return "bündel.bits";
        case SPF_IR_OP_BÜNDEL_ORDNEN:      return "bündel.ordnen";
        case SPF_IR_OP_BÜNDEL_RECHNEN:     return "bündel.rechnen";
        case SPF_IR_OP_BÜNDEL_FÜGEN:       return "bündel.fügen";
        case SPF_IR_OP_BÜNDEL_HÄLFTE:      return "bündel.hälfte";
        case SPF_IR_OP_PROZESSOR_KANN:     return "prozessor.kann";
        case SPF_IR_OP_STAPELVERLAUF:      return "stapelverlauf";
        case SPF_IR_OP_WÄHLEN:             return "wählen";
        default:                        return "ungültig";
    }
}

SPF_ir_routine_t*
spf_ir_routine_hinzufügen(
    BIS_speicher_t* speicher,
    SPF_ir_modul_t* modul,
    BIS_text_t name,
    SPF_ir_typ_e rückgabe_typ)
{
    if (speicher == NULL || modul == NULL)
    {
        return NULL;
    }

    SPF_ir_routine_t* r = bis_sf_anfügen(speicher, &modul->routinen);
    if (r == NULL)
    {
        return NULL;
    }

    r->id = (g32)(bis_sf_anzahl(&modul->routinen) - 1);
    r->name = name;
    r->rückgabe_typ = rückgabe_typ;
    bis_sf_init(&r->rückgabe_typen);
    bis_sf_init(&r->parameter_typen);
    bis_sf_init(&r->parameter_namen);
    bis_sf_init(&r->blöcke);
    bis_sf_init(&r->wert_typen);
    bis_sf_init(&r->aufruf_argumente);
    bis_sf_init(&r->parameter_stapel);
    bis_sf_init(&r->parameter_nische);
    bis_sf_init(&r->variablen);
    r->nächste_wert_id = 0;

    if (name.daten != NULL && name.größe > 0)
    {
        bis_tabelle_setzen(speicher, modul->routinen_nach_name, name, r);
    }

    return r;
}

SPF_ir_routine_t*
spf_ir_routine_suchen(SPF_ir_modul_t* modul, BIS_text_t name)
{
    if (modul == NULL || modul->routinen_nach_name == NULL || name.daten == NULL)
    {
        return NULL;
    }

    return (SPF_ir_routine_t*)bis_tabelle_suchen(modul->routinen_nach_name, name);
}

SPF_ir_global_t*
spf_ir_global_hinzufügen(
    BIS_speicher_t* speicher,
    SPF_ir_modul_t* modul,
    BIS_text_t name,
    SPF_ir_typ_e typ,
    g64 byte_größe,
    g64 ausrichtung)
{
    if (speicher == NULL || modul == NULL)
    {
        return NULL;
    }

    SPF_ir_global_t* g = bis_sf_anfügen(speicher, &modul->globale);
    if (g == NULL)
    {
        return NULL;
    }

    g->id = (g32)(bis_sf_anzahl(&modul->globale) - 1);
    g->name = name;
    g->typ = typ;
    g->byte_größe = byte_größe > 0 ? byte_größe : 8;
    g->ausrichtung = ausrichtung > 0 ? ausrichtung : 8;

    if (name.daten != NULL && name.größe > 0)
    {
        bis_tabelle_setzen(speicher, modul->globale_nach_name, name, g);
    }

    return g;
}

SPF_ir_global_t*
spf_ir_global_suchen(SPF_ir_modul_t* modul, BIS_text_t name)
{
    if (modul == NULL || modul->globale_nach_name == NULL || name.daten == NULL)
    {
        return NULL;
    }

    return (SPF_ir_global_t*)bis_tabelle_suchen(modul->globale_nach_name, name);
}

SPF_ir_vtable_t*
spf_ir_vtable_hinzufügen(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, BIS_text_t name)
{
    if (speicher == NULL || modul == NULL) return NULL;
    SPF_ir_vtable_t* vt = bis_sf_anfügen(speicher, &modul->vtables);
    if (vt == NULL) return NULL;
    vt->id = (g32)(bis_sf_anzahl(&modul->vtables) - 1);
    vt->name = name;
    vt->typ = NULL;
    vt->vertrag = NULL;
    bis_sf_init(&vt->methoden_ids);
    bis_sf_init(&vt->ober_ids);
    if (name.daten != NULL && name.größe > 0)
    {
        bis_tabelle_setzen(speicher, modul->vtables_nach_name, name, vt);
    }
    return vt;
}

SPF_ir_vtable_t*
spf_ir_vtable_suchen(SPF_ir_modul_t* modul, BIS_text_t name)
{
    if (modul == NULL || modul->vtables_nach_name == NULL || name.daten == NULL) return NULL;
    return (SPF_ir_vtable_t*)bis_tabelle_suchen(modul->vtables_nach_name, name);
}

BIS_text_t
spf_ir_kurzname(BIS_text_t name)
{
    for (g64 i = 0; i + 6 <= name.größe; ++i)
    {
        if (memcmp(name.daten + i, ".sss::", 6) == 0)
        {
            return (BIS_text_t){ .daten = name.daten + i + 6, .größe = name.größe - i - 6 };
        }
    }
    return name;
}

g32
spf_ir_rufstelle_einbetten(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, g32 innen, g32 außen)
{
    if (innen <= 0 || außen <= 0)
    {
        return innen > 0 ? innen : außen;
    }
    SPF_ir_rufstelle_t neu = bis_sf_wert(&modul->rufstellen, (n64)innen - 1);
    neu.außen = spf_ir_rufstelle_einbetten(speicher, modul, neu.außen, außen);
    bis_sf_hinzufügen(speicher, &modul->rufstellen, neu);
    if (modul->profil)
    {
        bis_sf_hinzufügen(speicher, &modul->rufstelle_routinen, bis_sf_wert(&modul->rufstelle_routinen, (n64)innen - 1));
    }
    return (g32)bis_sf_anzahl(&modul->rufstellen);
}

void
spf_ir_profil_vorbereiten(BIS_speicher_t* speicher, SPF_ir_modul_t* modul)
{
    modul->profil = true;
    for (n64 i = 0; i < bis_sf_anzahl(&modul->rufstellen); ++i)
    {
        bis_sf_hinzufügen(speicher, &modul->rufstelle_routinen, 0);
    }
    for (n64 ri = 0; ri < bis_sf_anzahl(&modul->routinen); ++ri)
    {
        SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, ri);
        g32 eigene = 0;
        for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
        {
            SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
            for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
            {
                SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
                if (a->rufstelle > 0)
                {
                    *bis_sf_element(&modul->rufstelle_routinen, (n64)a->rufstelle - 1) = r->id;
                    continue;
                }
                if (eigene == 0)
                {
                    SPF_ir_rufstelle_t neu = { .routine = SPF_IR_RUFSTELLE_NUR_PROFIL };
                    bis_sf_hinzufügen(speicher, &modul->rufstellen, neu);
                    bis_sf_hinzufügen(speicher, &modul->rufstelle_routinen, r->id);
                    eigene = (g32)bis_sf_anzahl(&modul->rufstellen);
                }
                a->rufstelle = eigene;
            }
        }
    }
}

g32
spf_ir_text_internieren(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, BIS_text_t text)
{
    if (speicher == NULL || modul == NULL)
    {
        return -1;
    }

    if (text.daten == NULL)
    {
        text = bis_text("");
    }

    void* vorhanden = bis_tabelle_suchen(modul->texte_index, text);
    if (vorhanden != NULL)
    {
        return (g32)((intptr_t)vorhanden - 1);
    }

    // Kopiere Text in Arena fuer stabile Lebensdauer
    char* kopie = (char*)speicher->Anfordern(speicher, text.größe + 1);
    if (text.größe > 0)
    {
        memcpy(kopie, text.daten, (size_t)text.größe);
    }
    kopie[text.größe] = '\0';
    // Nicht bis_text(): Texte dürfen Nullbytes enthalten, maßgeblich ist die Größe
    BIS_text_t dauerhaft = { .daten = kopie, .größe = text.größe };
    dauerhaft.länge = bis_text_länge(dauerhaft);

    bis_sf_hinzufügen(speicher, &modul->texte, dauerhaft);
    bis_sf_hinzufügen(speicher, &modul->texte_binär, (n8)0);
    g32 idx = (g32)(bis_sf_anzahl(&modul->texte) - 1);
    bis_tabelle_setzen(speicher, modul->texte_index, dauerhaft, (void*)(intptr_t)(idx + 1));
    return idx;
}

g32
spf_ir_daten_internieren(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, BIS_text_t daten)
{
    if (speicher == NULL || modul == NULL)
    {
        return -1;
    }

    if (daten.daten == NULL || daten.größe <= 0)
    {
        return 0; // Nummer 0 ist leer (Länge 0, gültiger Zeiger auf '\0')
    }

    void* vorhanden = bis_tabelle_suchen(modul->texte_index, daten);
    if (vorhanden != NULL)
    {
        return (g32)((intptr_t)vorhanden - 1);
    }

    char* kopie = (char*)speicher->Anfordern(speicher, daten.größe + 1);
    memcpy(kopie, daten.daten, (size_t)daten.größe);
    kopie[daten.größe] = '\0';

    BIS_text_t dauerhaft = { .daten = kopie, .größe = daten.größe, .länge = daten.größe };
    bis_sf_hinzufügen(speicher, &modul->texte, dauerhaft);
    bis_sf_hinzufügen(speicher, &modul->texte_binär, (n8)1);
    g32 idx = (g32)(bis_sf_anzahl(&modul->texte) - 1);
    bis_tabelle_setzen(speicher, modul->texte_index, dauerhaft, (void*)(intptr_t)(idx + 1));
    return idx;
}

g32
spf_ir_quelle_eintragen(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, BIS_text_t name, BIS_text_t inhalt)
{
    n64 anzahl = bis_sf_anzahl(&modul->quellen);
    for (n64 i = 0; i < anzahl; ++i)
    {
        if (((SPF_ir_quelle_t*)bis_sf_element(&modul->quellen, i))->inhalt.daten == inhalt.daten)
        {
            return (g32)i + 1;
        }
    }
    SPF_ir_quelle_t quelle = { .name = name, .inhalt = inhalt, .verweis = spf_quelle(speicher, name, inhalt) };
    bis_sf_hinzufügen(speicher, &modul->quellen, quelle);
    return (g32)anzahl + 1;
}

SPF_ir_quelle_t*
spf_ir_ort_auflösen(SPF_ir_modul_t* modul, SPF_ir_ort_t ort, g32* zeile, g32* spalte)
{
    *zeile = 0;
    *spalte = 0;
    if (modul == NULL || ort.quelle < 1 || (n64)ort.quelle > bis_sf_anzahl(&modul->quellen))
    {
        return NULL;
    }
    SPF_ir_quelle_t* erg = bis_sf_element(&modul->quellen, (n64)ort.quelle - 1);
    spf_quelle_zeiger_setzen(&erg->zeiger, erg->inhalt, ort.versatz, zeile, spalte);
    return erg;
}

SPF_ir_block_t*
spf_ir_block_hinzufügen(
    BIS_speicher_t* speicher,
    SPF_ir_routine_t* routine,
    BIS_text_t name)
{
    if (speicher == NULL || routine == NULL)
    {
        return NULL;
    }

    SPF_ir_block_t* b = bis_sf_anfügen(speicher, &routine->blöcke);
    if (b == NULL)
    {
        return NULL;
    }

    b->id = (g32)(bis_sf_anzahl(&routine->blöcke) - 1);
    b->name = name;
    bis_sf_init(&b->parameter);
    bis_sf_init(&b->anweisungen);
    bis_sf_init(&b->vorgänger);
    bis_sf_init(&b->nachfolger);
    b->abgeschlossen = false;

    return b;
}

g32
spf_ir_block_parameter_hinzufügen(
    BIS_speicher_t* speicher,
    SPF_ir_routine_t* routine,
    g32 block_id,
    SPF_ir_typ_e typ)
{
    if (speicher == NULL || routine == NULL ||
        block_id < 0 || (n64)block_id >= bis_sf_anzahl(&routine->blöcke))
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }

    g32 wert_id = spf_ir_wert_neu(speicher, routine, typ);
    if (wert_id == SPF_IR_WERT_UNGÜLTIG)
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }

    SPF_ir_block_t* b = bis_sf_element(&routine->blöcke, (n64)block_id);
    bis_sf_hinzufügen(speicher, &b->parameter, wert_id);
    return wert_id;
}

void
spf_ir_cfg_neu_aufbauen(BIS_speicher_t* speicher, SPF_ir_routine_t* routine)
{
    if (speicher == NULL || routine == NULL)
    {
        return;
    }

    n64 b_anz = bis_sf_anzahl(&routine->blöcke);
    for (n64 i = 0; i < b_anz; ++i)
    {
        SPF_ir_block_t* b = bis_sf_element(&routine->blöcke, i);
        b->id = (g32)i;
        bis_sf_leeren(&b->vorgänger);
        bis_sf_leeren(&b->nachfolger);
        b->abgeschlossen = false;
    }

    for (n64 i = 0; i < b_anz; ++i)
    {
        SPF_ir_block_t* b = bis_sf_element(&routine->blöcke, i);
        n64 a_anz = bis_sf_anzahl(&b->anweisungen);
        if (a_anz == 0)
        {
            continue;
        }
        SPF_ir_anweisung_t* letzte = bis_sf_element(&b->anweisungen, a_anz - 1);
        if (spf_ir_op_ist_terminator(letzte->op))
        {
            b->abgeschlossen = true;
            if (letzte->op == SPF_IR_OP_SPRUNG)
            {
                spf_ir_block_verbinden(speicher, routine, (g32)i, letzte->block_dann);
            }
            else if (letzte->op == SPF_IR_OP_VERZWEIGUNG)
            {
                spf_ir_block_verbinden(speicher, routine, (g32)i, letzte->block_dann);
                spf_ir_block_verbinden(speicher, routine, (g32)i, letzte->block_sonst);
            }
        }
    }
}

void
spf_ir_block_verbinden(
    BIS_speicher_t* speicher,
    SPF_ir_routine_t* routine,
    g32 von_block_id,
    g32 nach_block_id)
{
    if (speicher == NULL || routine == NULL ||
        von_block_id < 0 || nach_block_id < 0 ||
        (n64)von_block_id >= bis_sf_anzahl(&routine->blöcke) ||
        (n64)nach_block_id >= bis_sf_anzahl(&routine->blöcke))
    {
        return;
    }

    SPF_ir_block_t* von = bis_sf_element(&routine->blöcke, (n64)von_block_id);
    SPF_ir_block_t* nach = bis_sf_element(&routine->blöcke, (n64)nach_block_id);

    w32 schon_da = false;
    for (n64 i = 0; i < bis_sf_anzahl(&von->nachfolger); ++i)
    {
        if (bis_sf_wert(&von->nachfolger, i) == nach_block_id)
        {
            schon_da = true;
            break;
        }
    }
    if (!schon_da)
    {
        bis_sf_hinzufügen(speicher, &von->nachfolger, nach_block_id);
        bis_sf_hinzufügen(speicher, &nach->vorgänger, von_block_id);
    }
}

g32
spf_ir_wert_neu(BIS_speicher_t* speicher, SPF_ir_routine_t* routine, SPF_ir_typ_e typ)
{
    if (speicher == NULL || routine == NULL)
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }

    g32 id = routine->nächste_wert_id;
    routine->nächste_wert_id += 1;
    bis_sf_hinzufügen(speicher, &routine->wert_typen, typ);
    routine->hatte_breite_werte = routine->hatte_breite_werte || spf_ir_typ_ist_breites_bündel(typ);
    return id;
}

SPF_ir_anweisung_t*
spf_ir_anweisung_anfügen(
    BIS_speicher_t* speicher,
    SPF_ir_routine_t* routine,
    g32 block_id,
    SPF_ir_anweisung_t anweisung)
{
    if (speicher == NULL || routine == NULL ||
        block_id < 0 || (n64)block_id >= bis_sf_anzahl(&routine->blöcke))
    {
        return NULL;
    }

    SPF_ir_block_t* block = bis_sf_element(&routine->blöcke, (n64)block_id);
    if (block->abgeschlossen)
    {
        return NULL;
    }

    SPF_ir_anweisung_t* erg = bis_sf_hinzufügen(speicher, &block->anweisungen, anweisung);
    if (spf_ir_op_ist_terminator(anweisung.op))
    {
        block->abgeschlossen = true;
        if (anweisung.op == SPF_IR_OP_SPRUNG)
        {
            spf_ir_block_verbinden(speicher, routine, block_id, anweisung.block_dann);
        }
        else if (anweisung.op == SPF_IR_OP_VERZWEIGUNG)
        {
            spf_ir_block_verbinden(speicher, routine, block_id, anweisung.block_dann);
            spf_ir_block_verbinden(speicher, routine, block_id, anweisung.block_sonst);
        }
    }

    return erg;
}

static void
spf_ir_prüf_fehler(BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, const char* text)
{
    if (speicher == NULL || diagnostik == NULL)
    {
        return;
    }

    size_t len = strlen(text);
    char* kopie = (char*)speicher->Anfordern(speicher, (g64)len + 1);
    memcpy(kopie, text, len + 1);
    SPF_fehler_t* fehler = spf_fehler(speicher, bis_text(kopie), SPF_FEHLER_KENNUNG_UNGÜLTIGE_ANWEISUNG);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spf_spanne(), fehler);
}

// Ein D32 steht im x64-Backend anders im Register als ein D64. Wo ein Befehl eine Kommazahl erwartet, muss der
// Operand darum genau diesen Typ haben; dazwischen steht immer WANDELN. Dasselbe gilt für die Form eines Bündels.
static w32
ir_komma_passt(const SPF_ir_routine_t* r, g32 wert, SPF_ir_typ_e typ)
{
    if (wert < 0 || (n64)wert >= bis_sf_anzahl(&r->wert_typen))
    {
        return true;
    }
    SPF_ir_typ_e hat = bis_sf_wert(&r->wert_typen, (n64)wert);
    return hat == typ || (hat != SPF_IR_TYP_D32 && typ != SPF_IR_TYP_D32 &&
        !spf_ir_typ_ist_bündel(hat) && !spf_ir_typ_ist_bündel(typ));
}

static w32
ir_kommazahlen_passen(const SPF_ir_modul_t* modul, const SPF_ir_routine_t* r, const SPF_ir_anweisung_t* a)
{
    if (!ir_komma_passt(r, a->ziel, a->typ) && !(a->op >= SPF_IR_OP_GLEICH && a->op <= SPF_IR_OP_GRÖSSER_GLEICH))
    {
        return false;
    }
    switch (a->op)
    {
        case SPF_IR_OP_ADD:
        case SPF_IR_OP_SUB:
        case SPF_IR_OP_MUL:
        case SPF_IR_OP_DIV:
        case SPF_IR_OP_ADD_UMBRUCH:
        case SPF_IR_OP_SUB_UMBRUCH:
        case SPF_IR_OP_MUL_UMBRUCH:
        case SPF_IR_OP_MATHE:
            return ir_komma_passt(r, a->op1, a->typ) && ir_komma_passt(r, a->op2, a->typ);
        case SPF_IR_OP_BIT_UND:
        case SPF_IR_OP_BIT_ODER:
        case SPF_IR_OP_BIT_XOR:
            return ir_komma_passt(r, a->op1, a->typ) && ir_komma_passt(r, a->op2, a->typ);
        case SPF_IR_OP_NEG:
        case SPF_IR_OP_KOPIE:
        case SPF_IR_OP_AUSGABE:
        case SPF_IR_OP_BIT_NICHT:
        case SPF_IR_OP_SCHIEBEN_LINKS:
        case SPF_IR_OP_SCHIEBEN_RECHTS:
        case SPF_IR_OP_BÜNDEL_BAHN_SETZEN:
        case SPF_IR_OP_BÜNDEL_ORDNEN:
            return ir_komma_passt(r, a->op1, a->typ);
        case SPF_IR_OP_BÜNDEL_ALLE:
            return ir_komma_passt(r, a->op1, spf_ir_typ_bahn(a->typ));
        case SPF_IR_OP_BÜNDEL_WÄHLEN:
            return a->arg_anzahl == 1 && ir_komma_passt(r, a->op1, spf_ir_typ_maske(a->typ)) &&
                ir_komma_passt(r, a->op2, a->typ) &&
                ir_komma_passt(r, bis_sf_wert(&r->aufruf_argumente, (n64)a->arg_start), a->typ);
        case SPF_IR_OP_BÜNDEL_FÜGEN:
            return ir_komma_passt(r, a->op1, spf_ir_typ_hälfte(a->typ)) && ir_komma_passt(r, a->op2, spf_ir_typ_hälfte(a->typ));
        case SPF_IR_OP_WANDELN:
            return ir_komma_passt(r, a->op1, (SPF_ir_typ_e)a->ganz_wert);
        case SPF_IR_OP_SPEICHERN:
            return ir_komma_passt(r, a->op2, a->typ);
        case SPF_IR_OP_GLEICH:
        case SPF_IR_OP_UNGLEICH:
        case SPF_IR_OP_KLEINER:
        case SPF_IR_OP_KLEINER_GLEICH:
        case SPF_IR_OP_GRÖSSER:
        case SPF_IR_OP_GRÖSSER_GLEICH:
            return a->op1 < 0 || (n64)a->op1 >= bis_sf_anzahl(&r->wert_typen) ||
                   ir_komma_passt(r, a->op2, bis_sf_wert(&r->wert_typen, (n64)a->op1));
        case SPF_IR_OP_AUFRUF:
        {
            if (a->ganz_wert < 0 || (n64)a->ganz_wert >= bis_sf_anzahl(&modul->routinen))
            {
                return true;
            }
            const SPF_ir_routine_t* ziel = bis_sf_element(&modul->routinen, (n64)a->ganz_wert);
            for (g32 k = 0; k < a->arg_anzahl && (n64)k < bis_sf_anzahl(&ziel->parameter_typen) &&
                            (n64)(a->arg_start + k) < bis_sf_anzahl(&r->aufruf_argumente); ++k)
            {
                if (!ir_komma_passt(r, bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + k)),
                        bis_sf_wert(&ziel->parameter_typen, (n64)k)))
                {
                    return false;
                }
            }
            return a->ziel == SPF_IR_WERT_UNGÜLTIG || ir_komma_passt(r, a->ziel, ziel->rückgabe_typ);
        }
        case SPF_IR_OP_RÜCKGABE:
            for (g32 k = 0; k < a->arg_anzahl && (n64)k < bis_sf_anzahl(&r->rückgabe_typen) &&
                            (n64)(a->arg_start + k) < bis_sf_anzahl(&r->aufruf_argumente); ++k)
            {
                if (!ir_komma_passt(r, bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + k)),
                        bis_sf_wert(&r->rückgabe_typen, (n64)k)))
                {
                    return false;
                }
            }
            return a->arg_anzahl > 0 || ir_komma_passt(r, a->op1, r->rückgabe_typ);
        default:
            return true;
    }
}

w32
spf_ir_modul_prüfen(
    BIS_speicher_t* speicher,
    SPF_ir_modul_t* modul,
    SPF_diagnostik_t* diagnostik)
{
    if (modul == NULL)
    {
        spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Modul ist NULL");
        return false;
    }

    return spf_ir_routinen_prüfen(speicher, modul, 0, diagnostik);
}

w32
spf_ir_routinen_prüfen(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, n64 ab, SPF_diagnostik_t* diagnostik)
{
    w32 ok = true;
    n64 routinen_anzahl = bis_sf_anzahl(&modul->routinen);

    for (n64 r_idx = ab; r_idx < routinen_anzahl; ++r_idx)
    {
        SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, r_idx);
        n64 block_anzahl = bis_sf_anzahl(&r->blöcke);
        g32 wert_anzahl = r->nächste_wert_id;

        if (r->ist_fremd && block_anzahl == 0)
        {
            continue;
        }

        if (block_anzahl == 0)
        {
            spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Routine besitzt keine Basisblöcke");
            ok = false;
            continue;
        }

        // Pruefe Single-Assignment: jede Wert-ID darf hoechstens 1x definiert sein
        n8* definiert = NULL;
        if (wert_anzahl > 0 && speicher != NULL)
        {
            definiert = (n8*)speicher->Anfordern(speicher, (g64)wert_anzahl);
            memset(definiert, 0, (size_t)wert_anzahl);
        }

        for (n64 b_idx = 0; b_idx < block_anzahl; ++b_idx)
        {
            SPF_ir_block_t* b = bis_sf_element(&r->blöcke, b_idx);
            n64 param_anzahl = bis_sf_anzahl(&b->parameter);
            if (b_idx == 0 && param_anzahl > 0)
            {
                spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Einstiegsblock darf keine Block-Parameter besitzen");
                ok = false;
            }
            for (n64 p_idx = 0; p_idx < param_anzahl; ++p_idx)
            {
                g32 pid = bis_sf_wert(&b->parameter, p_idx);
                if (pid < 0 || pid >= wert_anzahl)
                {
                    spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Block-Parameter-Wert-ID außerhalb des gültigen Bereichs");
                    ok = false;
                }
                else if (definiert != NULL)
                {
                    if (definiert[pid])
                    {
                        spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Doppelte SSA-Definition eines Block-Parameters");
                        ok = false;
                    }
                    definiert[pid] = 1;
                }
            }

            n64 anw_anzahl = bis_sf_anzahl(&b->anweisungen);

            if (anw_anzahl == 0)
            {
                spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Leerer Basisblock ohne Terminator");
                ok = false;
                continue;
            }

            for (n64 a_idx = 0; a_idx < anw_anzahl; ++a_idx)
            {
                SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, a_idx);
                w32 ist_letzte = (a_idx + 1 == anw_anzahl);
                w32 ist_term = spf_ir_op_ist_terminator(a->op);

                if (ist_term && !ist_letzte)
                {
                    spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Terminator vor Ende des Basisblocks");
                    ok = false;
                }
                if (ist_letzte && !ist_term)
                {
                    spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Basisblock endet nicht mit Terminator");
                    ok = false;
                }

                // Ziel-Wert-ID pruefen (SSA Single-Assignment)
                if (a->ziel != SPF_IR_WERT_UNGÜLTIG)
                {
                    if (a->ziel < 0 || a->ziel >= wert_anzahl)
                    {
                        spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Ziel-Wert-ID außerhalb des gültigen Bereichs");
                        ok = false;
                    }
                    else if (definiert != NULL)
                    {
                        if (definiert[a->ziel])
                        {
                            spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Doppelte SSA-Definition derselben Wert-ID");
                            ok = false;
                        }
                        definiert[a->ziel] = 1;
                    }
                }

                // Operanden-Wert-IDs pruefen
                if (a->op1 != SPF_IR_WERT_UNGÜLTIG && (a->op1 < 0 || a->op1 >= wert_anzahl))
                {
                    spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Operand op1 außerhalb des gültigen Bereichs");
                    ok = false;
                }
                if (a->op2 != SPF_IR_WERT_UNGÜLTIG && (a->op2 < 0 || a->op2 >= wert_anzahl))
                {
                    spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Operand op2 außerhalb des gültigen Bereichs");
                    ok = false;
                }

                if (!ir_kommazahlen_passen(modul, r, a))
                {
                    char meldung[256];
                    snprintf(meldung, sizeof(meldung),
                        "IR-Verifier: D32, D64 oder Bündel ohne WANDELN gemischt (%s %s in »%.*s«)", spf_ir_op_name(a->op),
                        spf_ir_typ_name(a->typ), (int)(r->name.größe < 120 ? r->name.größe : 120), r->name.daten);
                    spf_ir_prüf_fehler(speicher, diagnostik, meldung);
                    ok = false;
                }

                // Spezifische Op-Pruefungen
                if (a->op == SPF_IR_OP_KOPIE)
                {
                    if (a->ziel == SPF_IR_WERT_UNGÜLTIG || a->op1 == SPF_IR_WERT_UNGÜLTIG)
                    {
                        spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: KOPIE benötigt gültiges Ziel und Quelle");
                        ok = false;
                    }
                }
                else if (a->op == SPF_IR_OP_SPRUNG)
                {
                    if (a->block_dann < 0 || (n64)a->block_dann >= block_anzahl)
                    {
                        spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Ungültiges Sprungziel");
                        ok = false;
                    }
                    else
                    {
                        SPF_ir_block_t* ziel_b = bis_sf_element(&r->blöcke, (n64)a->block_dann);
                        n64 erw_params = bis_sf_anzahl(&ziel_b->parameter);
                        if ((n64)a->arg_anzahl != erw_params)
                        {
                            spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Sprung-Argumentanzahl stimmt nicht mit Block-Parametern überein");
                            ok = false;
                        }
                        else if (a->arg_anzahl > 0)
                        {
                            if (a->arg_start < 0 || (n64)(a->arg_start + a->arg_anzahl) > bis_sf_anzahl(&r->aufruf_argumente))
                            {
                                spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Sprung-Argumentbereich ungültig");
                                ok = false;
                            }
                            else
                            {
                                for (g32 k = 0; k < a->arg_anzahl; ++k)
                                {
                                    g32 arg_id = bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + k));
                                    g32 param_id = bis_sf_wert(&ziel_b->parameter, (n64)k);
                                    if (arg_id < 0 || arg_id >= wert_anzahl)
                                    {
                                        spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Ungültige Sprung-Argument-Wert-ID");
                                        ok = false;
                                    }
                                    else if (bis_sf_wert(&r->wert_typen, (n64)arg_id) != bis_sf_wert(&r->wert_typen, (n64)param_id))
                                    {
                                        spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Sprung-Argumenttyp stimmt nicht mit Block-Parameter überein");
                                        ok = false;
                                    }
                                }
                            }
                        }
                    }
                }
                else if (a->op == SPF_IR_OP_VERZWEIGUNG)
                {
                    if (a->block_dann < 0 || (n64)a->block_dann >= block_anzahl ||
                        a->block_sonst < 0 || (n64)a->block_sonst >= block_anzahl)
                    {
                        spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Ungültiges Verzweigungsziel");
                        ok = false;
                    }
                    else
                    {
                        SPF_ir_block_t* dann_b = bis_sf_element(&r->blöcke, (n64)a->block_dann);
                        SPF_ir_block_t* sonst_b = bis_sf_element(&r->blöcke, (n64)a->block_sonst);
                        if ((n64)a->arg_anzahl != bis_sf_anzahl(&dann_b->parameter))
                        {
                            spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Dann-Argumentanzahl stimmt nicht mit Block-Parametern überein");
                            ok = false;
                        }
                        else if (a->arg_anzahl > 0)
                        {
                            if (a->arg_start < 0 || (n64)(a->arg_start + a->arg_anzahl) > bis_sf_anzahl(&r->aufruf_argumente))
                            {
                                spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Dann-Argumentbereich ungültig");
                                ok = false;
                            }
                            else
                            {
                                for (g32 k = 0; k < a->arg_anzahl; ++k)
                                {
                                    g32 arg_id = bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + k));
                                    g32 param_id = bis_sf_wert(&dann_b->parameter, (n64)k);
                                    if (arg_id < 0 || arg_id >= wert_anzahl ||
                                        bis_sf_wert(&r->wert_typen, (n64)arg_id) != bis_sf_wert(&r->wert_typen, (n64)param_id))
                                    {
                                        spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Ungültiges Dann-Block-Argument");
                                        ok = false;
                                    }
                                }
                            }
                        }

                        if ((n64)a->sonst_arg_anzahl != bis_sf_anzahl(&sonst_b->parameter))
                        {
                            spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Sonst-Argumentanzahl stimmt nicht mit Block-Parametern überein");
                            ok = false;
                        }
                        else if (a->sonst_arg_anzahl > 0)
                        {
                            if (a->sonst_arg_start < 0 || (n64)(a->sonst_arg_start + a->sonst_arg_anzahl) > bis_sf_anzahl(&r->aufruf_argumente))
                            {
                                spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Sonst-Argumentbereich ungültig");
                                ok = false;
                            }
                            else
                            {
                                for (g32 k = 0; k < a->sonst_arg_anzahl; ++k)
                                {
                                    g32 arg_id = bis_sf_wert(&r->aufruf_argumente, (n64)(a->sonst_arg_start + k));
                                    g32 param_id = bis_sf_wert(&sonst_b->parameter, (n64)k);
                                    if (arg_id < 0 || arg_id >= wert_anzahl ||
                                        bis_sf_wert(&r->wert_typen, (n64)arg_id) != bis_sf_wert(&r->wert_typen, (n64)param_id))
                                    {
                                        spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Ungültiges Sonst-Block-Argument");
                                        ok = false;
                                    }
                                }
                            }
                        }
                    }
                    if (a->op1 == SPF_IR_WERT_UNGÜLTIG || a->op1 < 0 || a->op1 >= wert_anzahl)
                    {
                        spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Verzweigung ohne gültige Bedingung");
                        ok = false;
                    }
                    else if (bis_sf_wert(&r->wert_typen, (n64)a->op1) != SPF_IR_TYP_BOOL)
                    {
                        spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Verzweigungsbedingung muss Typ Bool haben");
                        ok = false;
                    }
                }
                else if (a->op == SPF_IR_OP_AUFRUF)
                {
                    if (a->ganz_wert < 0 || (n64)a->ganz_wert >= routinen_anzahl)
                    {
                        spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Aufruf einer ungültigen Routine-ID");
                        ok = false;
                    }
                    else
                    {
                        SPF_ir_routine_t* ziel_r = bis_sf_element(&modul->routinen, (n64)a->ganz_wert);
                        // Mit Rückgabe in Registern ist das letzte Argument der Puffer für RAX/RDX/XMM0/XMM1 (geht nicht an C)
                        n64 erwartet = bis_sf_anzahl(&ziel_r->parameter_typen) + (ziel_r->fremd_rückgabe_anzahl > 0 ? 1 : 0);
                        if (ziel_r->ist_c_variadisch
                                ? (n64)a->arg_anzahl < erwartet
                                : (n64)a->arg_anzahl != erwartet)
                        {
                            spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Falsche Argumentanzahl bei Aufruf");
                            ok = false;
                        }
                    }

                    if (a->arg_anzahl > 0 &&
                        (a->arg_start < 0 || (n64)(a->arg_start + a->arg_anzahl) > bis_sf_anzahl(&r->aufruf_argumente)))
                    {
                        spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Aufruf-Argumentbereich ungültig");
                        ok = false;
                    }
                    else
                    {
                        for (g32 k = 0; k < a->arg_anzahl; ++k)
                        {
                            g32 arg_id = bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + k));
                            if (arg_id < 0 || arg_id >= wert_anzahl)
                            {
                                spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Ungültige Argument-Wert-ID bei Aufruf");
                                ok = false;
                            }
                        }
                    }
                }
                else if (a->op == SPF_IR_OP_AUFRUF_INDIREKT)
                {
                    if (a->op1 == SPF_IR_WERT_UNGÜLTIG || a->op1 < 0 || a->op1 >= wert_anzahl)
                    {
                        spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Indirekter Aufruf ohne gültiges Zielregister");
                        ok = false;
                    }
                    if (a->arg_anzahl > 0 &&
                        (a->arg_start < 0 || (n64)(a->arg_start + a->arg_anzahl) > bis_sf_anzahl(&r->aufruf_argumente)))
                    {
                        spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Indirekter Aufruf-Argumentbereich ungültig");
                        ok = false;
                    }
                    else
                    {
                        for (g32 k = 0; k < a->arg_anzahl; ++k)
                        {
                            g32 arg_id = bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + k));
                            if (arg_id < 0 || arg_id >= wert_anzahl)
                            {
                                spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Ungültige Argument-Wert-ID bei indirektem Aufruf");
                                ok = false;
                            }
                        }
                    }
                }
                else if (a->op == SPF_IR_OP_ROUTINE_ADRESSE || a->op == SPF_IR_OP_RÜCKRUF_ADRESSE)
                {
                    if (a->ganz_wert < 0 || (n64)a->ganz_wert >= routinen_anzahl)
                    {
                        spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Adresse einer ungültigen Routine-ID");
                        ok = false;
                    }
                }
                else if (a->op == SPF_IR_OP_VTABLE_ADRESSE)
                {
                    if (a->ganz_wert < 0 || (n64)a->ganz_wert >= bis_sf_anzahl(&modul->vtables))
                    {
                        spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Ungültige VTable-ID");
                        ok = false;
                    }
                }
                else if (a->op == SPF_IR_OP_RÜCKGABE && a->arg_anzahl > 0)
                {
                    if (a->arg_start < 0 || (n64)(a->arg_start + a->arg_anzahl) > bis_sf_anzahl(&r->aufruf_argumente))
                    {
                        spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Rückgabe-Argumentbereich ungültig");
                        ok = false;
                    }
                    else
                    {
                        for (g32 k = 0; k < a->arg_anzahl; ++k)
                        {
                            g32 arg_id = bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + k));
                            if (arg_id < 0 || arg_id >= wert_anzahl)
                            {
                                spf_ir_prüf_fehler(speicher, diagnostik, "IR-Verifier: Ungültige Wert-ID bei Mehrfach-Rückgabe");
                                ok = false;
                            }
                        }
                    }
                }
            }
        }
    }

    return ok;
}

// Erste statisch erreichbare Routine, die fremd ist bzw. bei `fäden` einen Faden startet. Mit
// `markierung` wird stattdessen alles Erreichbare samt Exporten markiert; mit `vorhanden` zählen nur fremde
// Routinen, die es nicht gibt.
static SPF_ir_routine_t*
spf_ir_erreichbar(
    BIS_speicher_t* speicher, SPF_ir_modul_t* modul, g32 start_id, w32 fäden, w32 mit_standardwirt, n8** markierung,
    SPF_ir_vorhanden_fn vorhanden)
{
    n64 anzahl = modul != NULL ? bis_sf_anzahl(&modul->routinen) : 0;
    if (anzahl == 0)
    {
        return NULL;
    }
    n8* gesehen = speicher->Anfordern(speicher, (g64)anzahl);
    g32* offen = speicher->Anfordern(speicher, (g64)anzahl * (g64)sizeof(g32));
    memset(gesehen, 0, (size_t)anzahl);
    n64 offen_anz = 0;

#define IR_VORMERKEN(ID)                                           \
    do                                                             \
    {                                                              \
        g64 id_ = (ID);                                            \
        if (id_ >= 0 && (n64)id_ < anzahl && !gesehen[id_])        \
        {                                                          \
            gesehen[id_] = 1;                                      \
            offen[offen_anz++] = (g32)id_;                         \
        }                                                          \
    } while (0)
#define IR_VTABLE_VORMERKEN(ID)                                                \
    do                                                                         \
    {                                                                          \
        SPF_ir_vtable_t* vt_ = bis_sf_element(&modul->vtables, (n64)(ID));     \
        for (n64 m_ = 0; m_ < bis_sf_anzahl(&vt_->methoden_ids); ++m_)         \
        {                                                                      \
            IR_VORMERKEN(bis_sf_wert(&vt_->methoden_ids, m_));                 \
        }                                                                      \
        /* Jede Tabelle nennt die Oberverträge aller Stufen selbst */          \
        for (n64 o_ = 0; o_ < bis_sf_anzahl(&vt_->ober_ids); ++o_)             \
        {                                                                      \
            SPF_ir_vtable_t* ob_ = bis_sf_wert(&vt_->ober_ids, o_) >= 0        \
                ? bis_sf_element(&modul->vtables, (n64)bis_sf_wert(&vt_->ober_ids, o_)) : NULL; \
            for (n64 m_ = 0; ob_ != NULL && m_ < bis_sf_anzahl(&ob_->methoden_ids); ++m_) \
            {                                                                  \
                IR_VORMERKEN(bis_sf_wert(&ob_->methoden_ids, m_));             \
            }                                                                  \
        }                                                                      \
    } while (0)

    // Der Anfangswert von umgebung/speicherwirt zählt erst, wenn erreichbarer Code das Feld liest:
    // sonst gälte jedes Programm mit std/speicher.sss als fremd (k/memory-safety-and-context.md)
    w32 standardwirt_gelesen = false;
    g32 zurückgestellt[4];
    g32 zurückgestellt_anz = 0;

    IR_VORMERKEN(start_id);
    IR_VORMERKEN(modul->init_routine_id);
    if (markierung != NULL)
    {
        for (n64 i = 0; i < anzahl; ++i)
        {
            SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, i);
            if (r->ist_export)
            {
                IR_VORMERKEN((g32)i);
            }
        }
        *markierung = gesehen;
    }

    while (offen_anz > 0)
    {
        SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, (n64)offen[--offen_anz]);
        standardwirt_gelesen = standardwirt_gelesen || r->liest_standardwirt;
        if (markierung == NULL && !fäden && r->ist_fremd)
        {
            w32 bekannt = r->fremd_bibliothek >= 0 &&
                (n64)r->fremd_bibliothek < bis_sf_anzahl(&modul->bibliotheken);
            if (vorhanden == NULL ||
                !vorhanden(bekannt ? bis_sf_element(&modul->bibliotheken, (n64)r->fremd_bibliothek) : NULL, r->fremd_symbol))
            {
                return r;
            }
        }
        n64 b_anz = bis_sf_anzahl(&r->blöcke);
        for (n64 bi = 0; bi < b_anz; ++bi)
        {
            SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
            n64 a_anz = bis_sf_anzahl(&b->anweisungen);
            for (n64 ai = 0; ai < a_anz; ++ai)
            {
                SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
                // Wo es keine Fäden gibt, meldet `Faser/Starten` selbst einen Fehler, den das Programm behandeln kann
                if (fäden && (a->op == SPF_IR_OP_FADEN_STARTEN || (a->op == SPF_IR_OP_FASER_STARTEN && bis_bs_hat_fäden())))
                {
                    return r;
                }
                if (a->panik_routine > 0)
                {
                    IR_VORMERKEN(a->panik_routine - 1);
                }
                if (a->op == SPF_IR_OP_AUFRUF || a->op == SPF_IR_OP_ROUTINE_ADRESSE || a->op == SPF_IR_OP_RÜCKRUF_ADRESSE)
                {
                    IR_VORMERKEN(a->ganz_wert);
                }
                else if (a->op == SPF_IR_OP_VTABLE_ADRESSE &&
                         a->ganz_wert >= 0 && (n64)a->ganz_wert < bis_sf_anzahl(&modul->vtables))
                {
                    if (a->standard_wirt && markierung == NULL)
                    {
                        if (mit_standardwirt && zurückgestellt_anz < 4)
                        {
                            zurückgestellt[zurückgestellt_anz++] = (g32)a->ganz_wert;
                        }
                        continue;
                    }
                    IR_VTABLE_VORMERKEN(a->ganz_wert);
                }
            }
        }
        if (offen_anz == 0 && standardwirt_gelesen)
        {
            while (zurückgestellt_anz > 0)
            {
                IR_VTABLE_VORMERKEN(zurückgestellt[--zurückgestellt_anz]);
            }
        }
    }
#undef IR_VORMERKEN
#undef IR_VTABLE_VORMERKEN
    return NULL;
}

SPF_ir_routine_t*
spf_ir_fremd_erreichbar(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, g32 start_id)
{
    return spf_ir_erreichbar(speicher, modul, start_id, false, true, NULL, NULL);
}

SPF_ir_routine_t*
spf_ir_fremd_ausdrücklich_erreichbar(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, g32 start_id)
{
    return spf_ir_erreichbar(speicher, modul, start_id, false, false, NULL, NULL);
}

SPF_ir_routine_t*
spf_ir_fremd_fehlend(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, g32 start_id, SPF_ir_vorhanden_fn vorhanden)
{
    return spf_ir_erreichbar(speicher, modul, start_id, false, false, NULL, vorhanden);
}

n8*
spf_ir_laufzeit_routinen(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, g32 start_id)
{
    n8* markierung = NULL;
    spf_ir_erreichbar(speicher, modul, start_id, false, true, &markierung, NULL);
    return markierung;
}

SPF_ir_routine_t*
spf_ir_werkbank_erreichbar(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, g32 start_id, w32 auch_knoten)
{
    n8* markierung = spf_ir_laufzeit_routinen(speicher, modul, start_id);
    for (n64 i = 0; markierung != NULL && i < bis_sf_anzahl(&modul->routinen); ++i)
    {
        SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, i);
        for (n64 b = 0; markierung[i] && b < bis_sf_anzahl(&r->blöcke); ++b)
        {
            SPF_ir_block_t* block = bis_sf_element(&r->blöcke, b);
            for (n64 a = 0; a < bis_sf_anzahl(&block->anweisungen); ++a)
            {
                const SPF_ir_anweisung_t* ruf = bis_sf_element(&block->anweisungen, a);
                w32 nur_knoten = ruf->ganz_wert == SPF_WERKBANK_CODE_KNOTEN ||
                    ruf->ganz_wert == SPF_WERKBANK_SYMBOL_RUMPF || spf_werkbank_ruf_ist_knoten(ruf->ganz_wert);
                if (ruf->op == SPF_IR_OP_WERKBANK && ruf->ganz_wert != SPF_WERKBANK_CODE_BAUEN && (auch_knoten || !nur_knoten))
                {
                    return r;
                }
            }
        }
    }
    return NULL;
}

w32
spf_ir_fäden_erreichbar(BIS_speicher_t* speicher, SPF_ir_modul_t* modul, g32 start_id)
{
    return spf_ir_erreichbar(speicher, modul, start_id, true, false, NULL, NULL) != NULL;
}

static void
ir_datentyp_ausgeben(const SEM_datentyp_t* dt, FILE* ausgabe)
{
    for (g32 tiefe = 0; dt != NULL && tiefe < 8; ++tiefe)
    {
        if (dt->art == SPF_DATENTYP_ART_ZEIGER)
        {
            fprintf(ausgabe, dt->zeiger.ist_mehrfach ? "[*]" : "*");
            dt = dt->zeiger.basis;
        }
        else if (dt->art == SPF_DATENTYP_ART_FELD)
        {
            if (dt->feld.anzahl >= 0) fprintf(ausgabe, "[%lld]", (long long)dt->feld.anzahl);
            else fprintf(ausgabe, "[]");
            dt = dt->feld.basis;
        }
        else
        {
            BIS_text_t name = dt->monomorph_name.größe > 0 ? dt->monomorph_name
                : dt->symbol != NULL ? dt->symbol->name : bis_text("?");
            fprintf(ausgabe, "%.*s", (int)name.größe, name.daten);
            return;
        }
    }
}

// Mit Dateinamen nur, wenn die Stelle in einer anderen Datei als `gewohnt` liegt (eingebettete Routinen)
static void
ir_ort_ausgeben(SPF_ir_modul_t* modul, SPF_ir_ort_t ort, g32 gewohnt, FILE* ausgabe)
{
    g32 zeile = 0;
    g32 spalte = 0;
    SPF_ir_quelle_t* quelle = spf_ir_ort_auflösen(modul, ort, &zeile, &spalte);
    if (quelle == NULL)
    {
        return;
    }
    fprintf(ausgabe, "  ; ");
    if (ort.quelle != gewohnt)
    {
        fprintf(ausgabe, "%.*s:", (int)quelle->name.größe, quelle->name.daten);
    }
    fprintf(ausgabe, "%d:%d", zeile, spalte);
}

static void
ir_variablen_ausgeben(SPF_ir_modul_t* modul, const SPF_ir_routine_t* r, FILE* ausgabe)
{
    for (n64 i = 0; i < bis_sf_anzahl(&r->variablen); ++i)
    {
        const SPF_ir_variable_t* v = bis_sf_element(&r->variablen, i);
        fprintf(ausgabe, "  %s %.*s | ", v->ist_parameter ? "parameter" : "variable", (int)v->name.größe, v->name.daten);
        ir_datentyp_ausgeben(v->datentyp, ausgabe);
        if (v->adresse != SPF_IR_WERT_UNGÜLTIG)
        {
            fprintf(ausgabe, " @ %%v%d", v->adresse);
        }
        g32 zeile = 0;
        g32 spalte = 0;
        SPF_ir_ort_t ende = { .quelle = v->quelle, .versatz = v->bis };
        if (v->bis >= 0 && spf_ir_ort_auflösen(modul, ende, &zeile, &spalte) != NULL)
        {
            ir_ort_ausgeben(modul, (SPF_ir_ort_t){ .quelle = v->quelle, .versatz = v->von }, r->ort.quelle, ausgabe);
            fprintf(ausgabe, " bis %d:%d", zeile, spalte);
        }
        fprintf(ausgabe, "\n");
    }
}

void
spf_ir_modul_ausgeben(SPF_ir_modul_t* modul, FILE* ausgabe)
{
    if (modul == NULL || ausgabe == NULL)
    {
        return;
    }

    n64 glob_anzahl = bis_sf_anzahl(&modul->globale);
    for (n64 i = 0; i < glob_anzahl; ++i)
    {
        SPF_ir_global_t* g = bis_sf_element(&modul->globale, i);
        fprintf(ausgabe, "global @%.*s : %s [%lld B]\n",
            (int)g->name.größe, g->name.daten, spf_ir_typ_name(g->typ), (long long)g->byte_größe);
    }

    n64 rout_anzahl = bis_sf_anzahl(&modul->routinen);
    for (n64 r_idx = 0; r_idx < rout_anzahl; ++r_idx)
    {
        SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, r_idx);
        fprintf(ausgabe, "\nroutine @%.*s(", (int)r->name.größe, r->name.daten);
        n64 p_anz = bis_sf_anzahl(&r->parameter_typen);
        for (n64 p = 0; p < p_anz; ++p)
        {
            if (p > 0) fprintf(ausgabe, "; ");
            BIS_text_t pname = p < bis_sf_anzahl(&r->parameter_namen) ? bis_sf_wert(&r->parameter_namen, p) : bis_text("p");
            fprintf(ausgabe, "%.*s: %s",
                (int)pname.größe, pname.daten, spf_ir_typ_name(bis_sf_wert(&r->parameter_typen, p)));
        }
        if (bis_sf_anzahl(&r->rückgabe_typen) > 1)
        {
            fprintf(ausgabe, ") -> (");
            for (n64 k = 0; k < bis_sf_anzahl(&r->rückgabe_typen); ++k)
            {
                if (k > 0) fprintf(ausgabe, "; ");
                fprintf(ausgabe, "%s", spf_ir_typ_name(bis_sf_wert(&r->rückgabe_typen, k)));
            }
            fprintf(ausgabe, ") {\n");
        }
        else
        {
            fprintf(ausgabe, ") -> %s {\n", spf_ir_typ_name(r->rückgabe_typ));
        }
        if (r->ist_fremd)
        {
            fprintf(ausgabe, "  fremd »%.*s«\n", (int)r->fremd_symbol.größe, r->fremd_symbol.daten);
        }
        if (r->ist_export)
        {
            fprintf(ausgabe, "  #export »%.*s«\n", (int)r->export_symbol.größe, r->export_symbol.daten);
        }
        if (r->ort.quelle > 0)
        {
            fprintf(ausgabe, "  quelle");
            ir_ort_ausgeben(modul, r->ort, 0, ausgabe);
            fprintf(ausgabe, "\n");
        }
        ir_variablen_ausgeben(modul, r, ausgabe);

        n64 b_anz = bis_sf_anzahl(&r->blöcke);
        for (n64 b_idx = 0; b_idx < b_anz; ++b_idx)
        {
            SPF_ir_block_t* b = bis_sf_element(&r->blöcke, b_idx);
            fprintf(ausgabe, "  %.*s_%d", (int)b->name.größe, b->name.daten, b->id);
            n64 bp_anz = bis_sf_anzahl(&b->parameter);
            if (bp_anz > 0)
            {
                fprintf(ausgabe, "(");
                for (n64 p = 0; p < bp_anz; ++p)
                {
                    g32 pid = bis_sf_wert(&b->parameter, p);
                    if (p > 0) fprintf(ausgabe, "; ");
                    fprintf(ausgabe, "%%v%d: %s", pid, spf_ir_typ_name(bis_sf_wert(&r->wert_typen, (n64)pid)));
                }
                fprintf(ausgabe, ")");
            }
            fprintf(ausgabe, ":\n");

            n64 a_anz = bis_sf_anzahl(&b->anweisungen);
            for (n64 a_idx = 0; a_idx < a_anz; ++a_idx)
            {
                SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, a_idx);
                fprintf(ausgabe, "    ");
                if (a->ziel != SPF_IR_WERT_UNGÜLTIG)
                {
                    fprintf(ausgabe, "%%v%d : %s = ", a->ziel, spf_ir_typ_name(a->typ));
                }
                fprintf(ausgabe, "%s", spf_ir_op_name(a->op));

                switch (a->op)
                {
                    case SPF_IR_OP_KONST_GANZ:
                        if (spf_ir_typ_ist_128(a->typ))
                        {
                            char zahl[48];
                            sss_128_text(zahl, sss_128_neu((n64)a->ganz_wert, (n64)a->ganz_hoch), a->typ == SPF_IR_TYP_G128);
                            fprintf(ausgabe, " %s", zahl);
                            break;
                        }
                        fprintf(ausgabe, " %lld", (long long)a->ganz_wert);
                        break;
                    case SPF_IR_OP_ROUTINE_ADRESSE:
                    case SPF_IR_OP_RÜCKRUF_ADRESSE:
                    {
                        SPF_ir_routine_t* zr = bis_sf_element(&modul->routinen, (n64)a->ganz_wert);
                        fprintf(ausgabe, " @%.*s", (int)zr->name.größe, zr->name.daten);
                    } break;

                    case SPF_IR_OP_PARAMETER:
                    case SPF_IR_OP_ERGEBNIS:
                    case SPF_IR_OP_ALLOKA:
                    case SPF_IR_OP_GLOBAL_ADRESSE:
                    case SPF_IR_OP_VTABLE_ADRESSE:
                        fprintf(ausgabe, " %lld", (long long)a->ganz_wert);
                        break;
                    case SPF_IR_OP_KONST_DEZIMAL:
                        fprintf(ausgabe, " %g", a->dezimal_wert);
                        break;
                    case SPF_IR_OP_KONST_BOOL:
                        fprintf(ausgabe, " %s", a->ganz_wert ? "wahr" : "unwahr");
                        break;
                    case SPF_IR_OP_KONST_TEXT:
                        if (a->ganz_wert >= 0 && (n64)a->ganz_wert < bis_sf_anzahl(&modul->texte))
                        {
                            BIS_text_t t = bis_sf_wert(&modul->texte, (n64)a->ganz_wert);
                            w32 ist_binär = (n64)a->ganz_wert < bis_sf_anzahl(&modul->texte_binär)
                                && bis_sf_wert(&modul->texte_binär, (n64)a->ganz_wert) != 0;
                            if (ist_binär)
                            {
                                fprintf(ausgabe, " <daten %lld B>", (long long)t.größe);
                            }
                            else
                            {
                                fprintf(ausgabe, " »%.*s«", (int)t.größe, t.daten);
                            }
                        }
                        break;
                    case SPF_IR_OP_ADRESSE_VERSATZ:
                        fprintf(ausgabe, " %%v%d, +%lld", a->op1, (long long)a->ganz_wert);
                        break;
                    case SPF_IR_OP_ADRESSE_INDEX:
                        fprintf(ausgabe, " %%v%d, %%v%d * %lld", a->op1, a->op2, (long long)a->ganz_wert);
                        break;
                    case SPF_IR_OP_NULLEN:
                        fprintf(ausgabe, " %%v%d [%lld B]", a->op1, (long long)a->ganz_wert);
                        break;
                    case SPF_IR_OP_KOPIEREN:
                        fprintf(ausgabe, " %%v%d <- %%v%d [%lld B]", a->op1, a->op2, (long long)a->ganz_wert);
                        break;
                    case SPF_IR_OP_AUFRUF:
                    {
                        SPF_ir_routine_t* zr = bis_sf_element(&modul->routinen, (n64)a->ganz_wert);
                        fprintf(ausgabe, " @%.*s(", (int)zr->name.größe, zr->name.daten);
                        for (g32 k = 0; k < a->arg_anzahl; ++k)
                        {
                            if (k > 0) fprintf(ausgabe, "; ");
                            fprintf(ausgabe, "%%v%d", bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + k)));
                        }
                        fprintf(ausgabe, ")");
                    } break;
                    case SPF_IR_OP_AUFRUF_INDIREKT:
                    {
                        fprintf(ausgabe, " %%v%d(", a->op1);
                        for (g32 k = 0; k < a->arg_anzahl; ++k)
                        {
                            if (k > 0) fprintf(ausgabe, "; ");
                            fprintf(ausgabe, "%%v%d", bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + k)));
                        }
                        fprintf(ausgabe, ")");
                    } break;
                    case SPF_IR_OP_SPRUNG:
                        fprintf(ausgabe, " bb_%d", a->block_dann);
                        if (a->arg_anzahl > 0)
                        {
                            fprintf(ausgabe, "(");
                            for (g32 k = 0; k < a->arg_anzahl; ++k)
                            {
                                if (k > 0) fprintf(ausgabe, "; ");
                                fprintf(ausgabe, "%%v%d", bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + k)));
                            }
                            fprintf(ausgabe, ")");
                        }
                        break;
                    case SPF_IR_OP_VERZWEIGUNG:
                        fprintf(ausgabe, " %%v%d ? bb_%d", a->op1, a->block_dann);
                        if (a->arg_anzahl > 0)
                        {
                            fprintf(ausgabe, "(");
                            for (g32 k = 0; k < a->arg_anzahl; ++k)
                            {
                                if (k > 0) fprintf(ausgabe, "; ");
                                fprintf(ausgabe, "%%v%d", bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + k)));
                            }
                            fprintf(ausgabe, ")");
                        }
                        fprintf(ausgabe, " : bb_%d", a->block_sonst);
                        if (a->sonst_arg_anzahl > 0)
                        {
                            fprintf(ausgabe, "(");
                            for (g32 k = 0; k < a->sonst_arg_anzahl; ++k)
                            {
                                if (k > 0) fprintf(ausgabe, "; ");
                                fprintf(ausgabe, "%%v%d", bis_sf_wert(&r->aufruf_argumente, (n64)(a->sonst_arg_start + k)));
                            }
                            fprintf(ausgabe, ")");
                        }
                        break;
                    case SPF_IR_OP_RÜCKGABE:
                        if (a->arg_anzahl > 0)
                        {
                            fprintf(ausgabe, " (");
                            for (g32 k = 0; k < a->arg_anzahl; ++k)
                            {
                                if (k > 0) fprintf(ausgabe, "; ");
                                fprintf(ausgabe, "%%v%d", bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + k)));
                            }
                            fprintf(ausgabe, ")");
                        }
                        else if (a->op1 != SPF_IR_WERT_UNGÜLTIG)
                        {
                            fprintf(ausgabe, " %%v%d", a->op1);
                        }
                        break;
                    case SPF_IR_OP_KONST_BÜNDEL:
                        fprintf(ausgabe, " 0x%016llx%016llx",
                            (unsigned long long)a->ganz_hoch, (unsigned long long)a->ganz_wert);
                        break;
                    case SPF_IR_OP_BÜNDEL_BAHN_LESEN:
                    case SPF_IR_OP_BÜNDEL_BITS:
                    case SPF_IR_OP_BÜNDEL_HÄLFTE:
                        fprintf(ausgabe, " %%v%d, %lld", a->op1, (long long)a->ganz_wert);
                        break;
                    case SPF_IR_OP_BÜNDEL_ORDNEN:
                        fprintf(ausgabe, " %%v%d, 0x%016llx%016llx", a->op1,
                            (unsigned long long)a->ganz_hoch, (unsigned long long)a->ganz_wert);
                        break;
                    case SPF_IR_OP_BÜNDEL_BAHN_SETZEN:
                        fprintf(ausgabe, " %%v%d, %%v%d, %lld", a->op1, a->op2, (long long)a->ganz_wert);
                        break;
                    case SPF_IR_OP_BÜNDEL_WÄHLEN:
                        fprintf(ausgabe, " %%v%d ? %%v%d : %%v%d", a->op1, a->op2,
                            bis_sf_wert(&r->aufruf_argumente, (n64)a->arg_start));
                        break;
                    case SPF_IR_OP_BÜNDEL_RECHNEN:
                        fprintf(ausgabe, " #%lld %%v%d", (long long)a->ganz_wert, a->op1);
                        if (a->op2 != SPF_IR_WERT_UNGÜLTIG)
                        {
                            fprintf(ausgabe, ", %%v%d", a->op2);
                        }
                        break;
                    default:
                        if (a->op1 != SPF_IR_WERT_UNGÜLTIG)
                        {
                            fprintf(ausgabe, " %%v%d", a->op1);
                        }
                        if (a->op2 != SPF_IR_WERT_UNGÜLTIG)
                        {
                            fprintf(ausgabe, ", %%v%d", a->op2);
                        }
                        break;
                }
                ir_ort_ausgeben(modul, a->ort, r->ort.quelle, ausgabe);
                fprintf(ausgabe, "\n");
            }
        }
        fprintf(ausgabe, "}\n");
    }
}

#include "spf/ir_teilen.c"
