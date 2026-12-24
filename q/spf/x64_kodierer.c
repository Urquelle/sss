#include "spf/x64_kodierer.h"

#include <string.h>

SPF_x64_ziel_e
spf_x64_ziel_host(void)
{
#if defined(_WIN32) || defined(WIN32)
    return SPF_X64_ZIEL_WIN64;
#else
    return SPF_X64_ZIEL_SYSV;
#endif
}

static inline void
x64_u8(SPF_x64_kodierer_t* kod, n8 b)
{
    bis_sf_hinzufügen(kod->speicher, &kod->bytes, b);
}

static inline void
x64_u32(SPF_x64_kodierer_t* kod, n32 v)
{
    x64_u8(kod, (n8)(v & 0xFFU));
    x64_u8(kod, (n8)((v >> 8) & 0xFFU));
    x64_u8(kod, (n8)((v >> 16) & 0xFFU));
    x64_u8(kod, (n8)((v >> 24) & 0xFFU));
}

static inline void
x64_u64(SPF_x64_kodierer_t* kod, n64 v)
{
    x64_u32(kod, (n32)(v & 0xFFFFFFFFULL));
    x64_u32(kod, (n32)((v >> 32) & 0xFFFFFFFFULL));
}

static inline void
x64_rex(SPF_x64_kodierer_t* kod, w32 w, g32 r_reg, g32 x_reg, g32 b_reg, w32 erzwingen)
{
    n8 rex = 0x40;
    if (w) rex |= 0x08;
    if (r_reg >= 8) rex |= 0x04;
    if (x_reg >= 8) rex |= 0x02;
    if (b_reg >= 8) rex |= 0x01;
    if (rex != 0x40 || erzwingen)
    {
        x64_u8(kod, rex);
    }
}

static inline void
x64_modrm_rr(SPF_x64_kodierer_t* kod, g32 reg, g32 rm)
{
    x64_u8(kod, (n8)(0xC0 | ((reg & 7) << 3) | (rm & 7)));
}

static void
x64_modrm_mem(SPF_x64_kodierer_t* kod, g32 reg, SPF_x64_reg_e basis, g32 disp)
{
    g32 r = reg & 7;
    g32 b = (g32)basis & 7;
    w32 braucht_sib = (b == 4); // RSP / R12

    if (disp == 0 && b != 5) // RBP / R13 braucht disp8=0
    {
        x64_u8(kod, (n8)((0 << 6) | (r << 3) | b));
        if (braucht_sib) x64_u8(kod, 0x24);
    }
    else if (disp >= -128 && disp <= 127)
    {
        x64_u8(kod, (n8)((1 << 6) | (r << 3) | b));
        if (braucht_sib) x64_u8(kod, 0x24);
        x64_u8(kod, (n8)(g8)disp);
    }
    else
    {
        x64_u8(kod, (n8)((2 << 6) | (r << 3) | b));
        if (braucht_sib) x64_u8(kod, 0x24);
        x64_u32(kod, (n32)disp);
    }
}

SPF_x64_kodierer_t*
spf_x64_kodierer_erstellen(BIS_speicher_t* speicher)
{
    if (speicher == NULL)
    {
        return NULL;
    }
    SPF_x64_kodierer_t* kod = (SPF_x64_kodierer_t*)speicher->Anfordern(
        speicher, (g64)sizeof(SPF_x64_kodierer_t));
    if (kod != NULL)
    {
        memset(kod, 0, sizeof(SPF_x64_kodierer_t));
    }
    return kod;
}

void
spf_x64_kodierer_init(BIS_speicher_t* speicher, SPF_x64_kodierer_t* kod)
{
    if (speicher == NULL || kod == NULL)
    {
        return;
    }
    memset(kod, 0, sizeof(SPF_x64_kodierer_t));
    kod->speicher = speicher;
    bis_sf_init(&kod->bytes);
    bis_sf_init(&kod->reloks);
    bis_sf_init(&kod->marken_versätze);
    bis_sf_init(&kod->marken_fixups);
    bis_sf_init(&kod->kürzungen);
}

n32
spf_x64_kod_position(const SPF_x64_kodierer_t* kod)
{
    if (kod == NULL)
    {
        return 0;
    }
    return (n32)bis_sf_anzahl(&kod->bytes);
}

void
spf_x64_kod_ausrichten(SPF_x64_kodierer_t* kod, n32 ausrichtung, n8 füllbyte)
{
    if (kod == NULL || ausrichtung <= 1)
    {
        return;
    }
    while ((spf_x64_kod_position(kod) % ausrichtung) != 0)
    {
        x64_u8(kod, füllbyte);
    }
}

void
spf_x64_kod_marken_zurücksetzen(SPF_x64_kodierer_t* kod)
{
    if (kod == NULL)
    {
        return;
    }
    bis_sf_leeren(&kod->marken_versätze);
    bis_sf_leeren(&kod->marken_fixups);
    bis_sf_leeren(&kod->kürzungen);
}

g32
spf_x64_kod_marke_neu(SPF_x64_kodierer_t* kod)
{
    g32 id = (g32)bis_sf_anzahl(&kod->marken_versätze);
    bis_sf_hinzufügen(kod->speicher, &kod->marken_versätze, -1);
    return id;
}

void
spf_x64_kod_marke_setzen(SPF_x64_kodierer_t* kod, g32 marke_id)
{
    if (kod == NULL || marke_id < 0 || (n64)marke_id >= bis_sf_anzahl(&kod->marken_versätze))
    {
        return;
    }
    g32* slot = bis_sf_element(&kod->marken_versätze, (n64)marke_id);
    *slot = (g32)spf_x64_kod_position(kod);
}

w32
spf_x64_kod_marken_auflösen(SPF_x64_kodierer_t* kod)
{
    if (kod == NULL)
    {
        return false;
    }
    n64 anz = bis_sf_anzahl(&kod->marken_fixups);
    for (n64 i = 0; i < anz; ++i)
    {
        SPF_x64_marke_fixup_t f = bis_sf_wert(&kod->marken_fixups, i);
        if (f.marke_id < 0 || (n64)f.marke_id >= bis_sf_anzahl(&kod->marken_versätze))
        {
            return false;
        }
        g32 ziel = bis_sf_wert(&kod->marken_versätze, (n64)f.marke_id);
        if (ziel < 0)
        {
            return false;
        }
        if (f.kurz)
        {
            g32 rel8 = ziel - (g32)(f.patch_versatz + 1);
            if (rel8 < -128 || rel8 > 127)
            {
                return false;
            }
            *bis_sf_element(&kod->bytes, (n64)f.patch_versatz) = (n8)(g8)rel8;
            continue;
        }
        g32 rel = ziel - (g32)(f.patch_versatz + 4);
        n32 u = (n32)rel;
        *bis_sf_element(&kod->bytes, (n64)f.patch_versatz + 0) = (n8)(u & 0xFFU);
        *bis_sf_element(&kod->bytes, (n64)f.patch_versatz + 1) = (n8)((u >> 8) & 0xFFU);
        *bis_sf_element(&kod->bytes, (n64)f.patch_versatz + 2) = (n8)((u >> 16) & 0xFFU);
        *bis_sf_element(&kod->bytes, (n64)f.patch_versatz + 3) = (n8)((u >> 24) & 0xFFU);
    }
    return true;
}

// Letzte Kürzung mit `ab` <= stelle; davor fällt nichts weg
n32
spf_x64_kod_neue_stelle(const SPF_x64_kodierer_t* kod, n32 alte)
{
    n64 unten = 0;
    n64 oben = bis_sf_anzahl(&kod->kürzungen);
    while (unten < oben)
    {
        n64 mitte = (unten + oben) / 2;
        if (bis_sf_element(&kod->kürzungen, mitte)->ab <= alte) unten = mitte + 1;
        else oben = mitte;
    }
    return unten == 0 ? alte : alte - bis_sf_element(&kod->kürzungen, unten - 1)->gespart;
}

// Bytes vor dem Abstand eines Sprungs: 1 bei JMP (E9), 2 bei Jcc (0F 8x), 0 bei LEA
static n32
x64_sprung_kopf(const SPF_x64_kodierer_t* kod, n32 patch_versatz)
{
    n8 davor = bis_sf_wert(&kod->bytes, (n64)patch_versatz - 1);
    return davor == 0xE9 ? 1 : (davor & 0xF0) == 0x80 ? 2 : 0;
}

void
spf_x64_kod_sprünge_kürzen(SPF_x64_kodierer_t* kod)
{
    n64 anzahl = bis_sf_anzahl(&kod->marken_fixups);
    bis_sf_leeren(&kod->kürzungen);

    // Jeder verkürzte Sprung bringt andere näher an ihr Ziel, darum so oft, bis nichts mehr dazukommt.
    // Die Einträge stehen in der Reihenfolge des Codes
    for (w32 geändert = true; geändert;)
    {
        geändert = false;
        for (n64 i = 0; i < anzahl; ++i)
        {
            SPF_x64_marke_fixup_t* f = bis_sf_element(&kod->marken_fixups, i);
            n32 kopf = f->kurz ? 0 : x64_sprung_kopf(kod, f->patch_versatz);
            g32 ziel = f->marke_id >= 0 && (n64)f->marke_id < bis_sf_anzahl(&kod->marken_versätze)
                ? bis_sf_wert(&kod->marken_versätze, (n64)f->marke_id) : -1;
            if (kopf == 0 || ziel < 0)
            {
                continue;
            }
            g32 von = (g32)spf_x64_kod_neue_stelle(kod, f->patch_versatz + 4);
            g32 abstand = (g32)spf_x64_kod_neue_stelle(kod, (n32)ziel) - von;
            // Nach hinten zählt der eigene Sprung mit: Er endet dann um seine Kürzung früher
            if (abstand < 0) abstand += (g32)kopf + 2;
            if (abstand >= -128 && abstand <= 127)
            {
                f->kurz = true;
                geändert = true;
            }
        }
        if (!geändert)
        {
            break;
        }
        n32 gespart = 0;
        bis_sf_leeren(&kod->kürzungen);
        for (n64 i = 0; i < anzahl; ++i)
        {
            const SPF_x64_marke_fixup_t* f = bis_sf_element(&kod->marken_fixups, i);
            if (f->kurz)
            {
                gespart += x64_sprung_kopf(kod, f->patch_versatz) + 2; // 5 oder 6 Bytes werden 2
                bis_sf_hinzufügen(kod->speicher, &kod->kürzungen,
                    ((SPF_x64_kürzung_t){ .ab = f->patch_versatz + 4, .gespart = gespart }));
            }
        }
    }
    if (bis_sf_anzahl(&kod->kürzungen) == 0)
    {
        return;
    }

    n32 ende = spf_x64_kod_position(kod);
    n32 erste = bis_sf_element(&kod->kürzungen, 0)->ab;
    n32 schreiben = 0;
    n32 lesen = 0;
    for (n64 i = 0; i < anzahl; ++i)
    {
        SPF_x64_marke_fixup_t* f = bis_sf_element(&kod->marken_fixups, i);
        n32 alt = f->patch_versatz;
        if (!f->kurz)
        {
            f->patch_versatz = spf_x64_kod_neue_stelle(kod, alt);
            continue;
        }
        n32 kopf = x64_sprung_kopf(kod, alt);
        n8 befehl = kopf == 1 ? 0xEB : (n8)(0x70 | (bis_sf_wert(&kod->bytes, (n64)alt - 1) & 0x0F));
        if (lesen == 0)
        {
            schreiben = alt - kopf;
            lesen = schreiben;
        }
        for (; lesen < alt - kopf; ++lesen, ++schreiben)
        {
            *bis_sf_element(&kod->bytes, (n64)schreiben) = bis_sf_wert(&kod->bytes, (n64)lesen);
        }
        *bis_sf_element(&kod->bytes, (n64)schreiben) = befehl;
        f->patch_versatz = schreiben + 1;
        schreiben += 2;
        lesen = alt + 4;
    }
    for (; lesen < ende; ++lesen, ++schreiben)
    {
        *bis_sf_element(&kod->bytes, (n64)schreiben) = bis_sf_wert(&kod->bytes, (n64)lesen);
    }
    for (; schreiben < ende; ++schreiben)
    {
        bis_sf_entfernen_ende(&kod->bytes);
    }

    for (n64 i = 0; i < bis_sf_anzahl(&kod->marken_versätze); ++i)
    {
        g32* m = bis_sf_element(&kod->marken_versätze, i);
        *m = *m < 0 ? *m : (g32)spf_x64_kod_neue_stelle(kod, (n32)*m);
    }
    for (n64 i = bis_sf_anzahl(&kod->reloks); i-- > 0;)
    {
        SPF_x64_relok_t* r = bis_sf_element(&kod->reloks, i);
        if (r->versatz < erste)
        {
            break; // ab hier frühere Stellen
        }
        r->versatz = spf_x64_kod_neue_stelle(kod, r->versatz);
    }
}

void
spf_x64_push(SPF_x64_kodierer_t* kod, SPF_x64_reg_e reg)
{
    x64_rex(kod, false, 0, 0, (g32)reg, false);
    x64_u8(kod, (n8)(0x50 + ((g32)reg & 7)));
}

void
spf_x64_pop(SPF_x64_kodierer_t* kod, SPF_x64_reg_e reg)
{
    x64_rex(kod, false, 0, 0, (g32)reg, false);
    x64_u8(kod, (n8)(0x58 + ((g32)reg & 7)));
}

void
spf_x64_ret(SPF_x64_kodierer_t* kod)
{
    x64_u8(kod, 0xC3);
}

void
spf_x64_ud2(SPF_x64_kodierer_t* kod)
{
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x0B);
}

void
spf_x64_nop(SPF_x64_kodierer_t* kod)
{
    x64_u8(kod, 0x90);
}

void
spf_x64_mov_rr(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src)
{
    if (dst == src)
    {
        return;
    }
    x64_rex(kod, true, (g32)src, 0, (g32)dst, false);
    x64_u8(kod, 0x89);
    x64_modrm_rr(kod, (g32)src, (g32)dst);
}

void
spf_x64_mov_ri64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, g64 imm)
{
    if (imm == 0)
    {
        spf_x64_xor_r32_r32(kod, dst, dst);
        return;
    }
    if (imm > 0 && imm <= 0x7FFFFFFFLL)
    {
        // mov r32, imm32 (null-erweitert automatisch auf 64 Bit)
        x64_rex(kod, false, 0, 0, (g32)dst, false);
        x64_u8(kod, (n8)(0xB8 + ((g32)dst & 7)));
        x64_u32(kod, (n32)imm);
        return;
    }
    if (imm >= -2147483648LL && imm <= 2147483647LL)
    {
        // mov r/m64, sign-extended imm32
        x64_rex(kod, true, 0, 0, (g32)dst, false);
        x64_u8(kod, 0xC7);
        x64_modrm_rr(kod, 0, (g32)dst);
        x64_u32(kod, (n32)(g32)imm);
        return;
    }
    // movabs r64, imm64
    x64_rex(kod, true, 0, 0, (g32)dst, false);
    x64_u8(kod, (n8)(0xB8 + ((g32)dst & 7)));
    x64_u64(kod, (n64)imm);
}

void
spf_x64_mov_rm64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e basis, g32 disp)
{
    x64_rex(kod, true, (g32)dst, 0, (g32)basis, false);
    x64_u8(kod, 0x8B);
    x64_modrm_mem(kod, (g32)dst, basis, disp);
}

void
spf_x64_mov_mr64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e basis, g32 disp, SPF_x64_reg_e src)
{
    x64_rex(kod, true, (g32)src, 0, (g32)basis, false);
    x64_u8(kod, 0x89);
    x64_modrm_mem(kod, (g32)src, basis, disp);
}

void
spf_x64_mov_rm32_zext(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e basis, g32 disp)
{
    x64_rex(kod, false, (g32)dst, 0, (g32)basis, false);
    x64_u8(kod, 0x8B);
    x64_modrm_mem(kod, (g32)dst, basis, disp);
}

void
spf_x64_movsxd_rm32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e basis, g32 disp)
{
    x64_rex(kod, true, (g32)dst, 0, (g32)basis, false);
    x64_u8(kod, 0x63);
    x64_modrm_mem(kod, (g32)dst, basis, disp);
}

void
spf_x64_movzx_rm16(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e basis, g32 disp)
{
    x64_rex(kod, false, (g32)dst, 0, (g32)basis, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0xB7);
    x64_modrm_mem(kod, (g32)dst, basis, disp);
}

void
spf_x64_movsx_rm16(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e basis, g32 disp)
{
    x64_rex(kod, true, (g32)dst, 0, (g32)basis, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0xBF);
    x64_modrm_mem(kod, (g32)dst, basis, disp);
}

void
spf_x64_movzx_rm8(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e basis, g32 disp)
{
    x64_rex(kod, false, (g32)dst, 0, (g32)basis, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0xB6);
    x64_modrm_mem(kod, (g32)dst, basis, disp);
}

void
spf_x64_movsx_rm8(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e basis, g32 disp)
{
    x64_rex(kod, true, (g32)dst, 0, (g32)basis, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0xBE);
    x64_modrm_mem(kod, (g32)dst, basis, disp);
}

void
spf_x64_mov_mr32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e basis, g32 disp, SPF_x64_reg_e src)
{
    x64_rex(kod, false, (g32)src, 0, (g32)basis, false);
    x64_u8(kod, 0x89);
    x64_modrm_mem(kod, (g32)src, basis, disp);
}

void
spf_x64_xchg_mr(SPF_x64_kodierer_t* kod, w32 breit, SPF_x64_reg_e basis, SPF_x64_reg_e reg)
{
    // mit Speicheroperand immer gesperrt, ein LOCK-Präfix ist unnötig
    x64_rex(kod, breit, (g32)reg, 0, (g32)basis, false);
    x64_u8(kod, 0x87);
    x64_modrm_mem(kod, (g32)reg, basis, 0);
}

void
spf_x64_lock_xadd_mr(SPF_x64_kodierer_t* kod, w32 breit, SPF_x64_reg_e basis, SPF_x64_reg_e reg)
{
    x64_u8(kod, 0xF0);
    x64_rex(kod, breit, (g32)reg, 0, (g32)basis, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0xC1);
    x64_modrm_mem(kod, (g32)reg, basis, 0);
}

void
spf_x64_lock_cmpxchg_mr(SPF_x64_kodierer_t* kod, w32 breit, SPF_x64_reg_e basis, SPF_x64_reg_e src)
{
    x64_u8(kod, 0xF0);
    x64_rex(kod, breit, (g32)src, 0, (g32)basis, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0xB1);
    x64_modrm_mem(kod, (g32)src, basis, 0);
}

void
spf_x64_mov_mr16(SPF_x64_kodierer_t* kod, SPF_x64_reg_e basis, g32 disp, SPF_x64_reg_e src)
{
    x64_u8(kod, 0x66);
    x64_rex(kod, false, (g32)src, 0, (g32)basis, false);
    x64_u8(kod, 0x89);
    x64_modrm_mem(kod, (g32)src, basis, disp);
}

void
spf_x64_mov_mr8(SPF_x64_kodierer_t* kod, SPF_x64_reg_e basis, g32 disp, SPF_x64_reg_e src)
{
    x64_rex(kod, false, (g32)src, 0, (g32)basis, (g32)src >= 4);
    x64_u8(kod, 0x88);
    x64_modrm_mem(kod, (g32)src, basis, disp);
}

void
spf_x64_movsx_r64_r8(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src)
{
    x64_rex(kod, true, (g32)dst, 0, (g32)src, true);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0xBE);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
}

void
spf_x64_movzx_r64_r8(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src)
{
    x64_rex(kod, false, (g32)dst, 0, (g32)src, (g32)src >= 4);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0xB6);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
}

void
spf_x64_movsx_r64_r16(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src)
{
    x64_rex(kod, true, (g32)dst, 0, (g32)src, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0xBF);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
}

void
spf_x64_movzx_r64_r16(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src)
{
    x64_rex(kod, false, (g32)dst, 0, (g32)src, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0xB7);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
}

void
spf_x64_movsxd_r64_r32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src)
{
    x64_rex(kod, true, (g32)dst, 0, (g32)src, false);
    x64_u8(kod, 0x63);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
}

void
spf_x64_mov_r32_r32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src)
{
    x64_rex(kod, false, (g32)src, 0, (g32)dst, false);
    x64_u8(kod, 0x89);
    x64_modrm_rr(kod, (g32)src, (g32)dst);
}

void
spf_x64_lea_rm(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e basis, g32 disp)
{
    x64_rex(kod, true, (g32)dst, 0, (g32)basis, false);
    x64_u8(kod, 0x8D);
    x64_modrm_mem(kod, (g32)dst, basis, disp);
}

void
spf_x64_lea_rip_relok(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, BIS_text_t symbol, g64 addend)
{
    x64_rex(kod, true, (g32)dst, 0, 0, false);
    x64_u8(kod, 0x8D);
    x64_u8(kod, (n8)((0 << 6) | (((g32)dst & 7) << 3) | 5));
    n32 patch_pos = spf_x64_kod_position(kod);
    x64_u32(kod, 0);

    SPF_x64_relok_t rel = {
        .versatz = patch_pos,
        .art = SPF_X64_RELOK_DATA_REL32,
        .symbol = symbol,
        .addend = addend,
    };
    bis_sf_hinzufügen(kod->speicher, &kod->reloks, rel);
}

void
spf_x64_add_ri32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, g32 imm)
{
    if (imm == 0)
    {
        return;
    }
    x64_rex(kod, true, 0, 0, (g32)dst, false);
    if (imm >= -128 && imm <= 127)
    {
        x64_u8(kod, 0x83);
        x64_modrm_rr(kod, 0, (g32)dst);
        x64_u8(kod, (n8)(g8)imm);
    }
    else
    {
        x64_u8(kod, 0x81);
        x64_modrm_rr(kod, 0, (g32)dst);
        x64_u32(kod, (n32)imm);
    }
}

void
spf_x64_sub_ri32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, g32 imm)
{
    if (imm == 0)
    {
        return;
    }
    x64_rex(kod, true, 0, 0, (g32)dst, false);
    if (imm >= -128 && imm <= 127)
    {
        x64_u8(kod, 0x83);
        x64_modrm_rr(kod, 5, (g32)dst);
        x64_u8(kod, (n8)(g8)imm);
    }
    else
    {
        x64_u8(kod, 0x81);
        x64_modrm_rr(kod, 5, (g32)dst);
        x64_u32(kod, (n32)imm);
    }
}

void
spf_x64_add_rr_breite(SPF_x64_kodierer_t* kod, g32 breite_bits, SPF_x64_reg_e dst, SPF_x64_reg_e src)
{
    if (breite_bits == 8)
    {
        x64_rex(kod, false, (g32)src, 0, (g32)dst, (g32)src >= 4 || (g32)dst >= 4);
        x64_u8(kod, 0x00);
        x64_modrm_rr(kod, (g32)src, (g32)dst);
    }
    else if (breite_bits == 16)
    {
        x64_u8(kod, 0x66);
        x64_rex(kod, false, (g32)src, 0, (g32)dst, false);
        x64_u8(kod, 0x01);
        x64_modrm_rr(kod, (g32)src, (g32)dst);
    }
    else if (breite_bits == 32)
    {
        x64_rex(kod, false, (g32)src, 0, (g32)dst, false);
        x64_u8(kod, 0x01);
        x64_modrm_rr(kod, (g32)src, (g32)dst);
    }
    else
    {
        x64_rex(kod, true, (g32)src, 0, (g32)dst, false);
        x64_u8(kod, 0x01);
        x64_modrm_rr(kod, (g32)src, (g32)dst);
    }
}

void
spf_x64_sub_rr_breite(SPF_x64_kodierer_t* kod, g32 breite_bits, SPF_x64_reg_e dst, SPF_x64_reg_e src)
{
    if (breite_bits == 8)
    {
        x64_rex(kod, false, (g32)src, 0, (g32)dst, (g32)src >= 4 || (g32)dst >= 4);
        x64_u8(kod, 0x28);
        x64_modrm_rr(kod, (g32)src, (g32)dst);
    }
    else if (breite_bits == 16)
    {
        x64_u8(kod, 0x66);
        x64_rex(kod, false, (g32)src, 0, (g32)dst, false);
        x64_u8(kod, 0x29);
        x64_modrm_rr(kod, (g32)src, (g32)dst);
    }
    else if (breite_bits == 32)
    {
        x64_rex(kod, false, (g32)src, 0, (g32)dst, false);
        x64_u8(kod, 0x29);
        x64_modrm_rr(kod, (g32)src, (g32)dst);
    }
    else
    {
        x64_rex(kod, true, (g32)src, 0, (g32)dst, false);
        x64_u8(kod, 0x29);
        x64_modrm_rr(kod, (g32)src, (g32)dst);
    }
}

void
spf_x64_imul_rr_breite(SPF_x64_kodierer_t* kod, g32 breite_bits, SPF_x64_reg_e dst, SPF_x64_reg_e src)
{
    if (breite_bits == 16)
    {
        x64_u8(kod, 0x66);
        x64_rex(kod, false, (g32)dst, 0, (g32)src, false);
        x64_u8(kod, 0x0F);
        x64_u8(kod, 0xAF);
        x64_modrm_rr(kod, (g32)dst, (g32)src);
    }
    else if (breite_bits == 32)
    {
        x64_rex(kod, false, (g32)dst, 0, (g32)src, false);
        x64_u8(kod, 0x0F);
        x64_u8(kod, 0xAF);
        x64_modrm_rr(kod, (g32)dst, (g32)src);
    }
    else
    {
        x64_rex(kod, true, (g32)dst, 0, (g32)src, false);
        x64_u8(kod, 0x0F);
        x64_u8(kod, 0xAF);
        x64_modrm_rr(kod, (g32)dst, (g32)src);
    }
}

void
spf_x64_imul_r8_rax(SPF_x64_kodierer_t* kod, SPF_x64_reg_e src)
{
    // imul r/m8 (AX = AL * src, setzt OF/CF bei 8-Bit-Vorzeichen-Überlauf)
    x64_rex(kod, false, 0, 0, (g32)src, (g32)src >= 4);
    x64_u8(kod, 0xF6);
    x64_modrm_rr(kod, 5, (g32)src);
}

void
spf_x64_mul_rax_breite(SPF_x64_kodierer_t* kod, g32 breite_bits, SPF_x64_reg_e src)
{
    if (breite_bits == 8)
    {
        x64_rex(kod, false, 0, 0, (g32)src, (g32)src >= 4);
        x64_u8(kod, 0xF6);
        x64_modrm_rr(kod, 4, (g32)src);
    }
    else if (breite_bits == 16)
    {
        x64_u8(kod, 0x66);
        x64_rex(kod, false, 0, 0, (g32)src, false);
        x64_u8(kod, 0xF7);
        x64_modrm_rr(kod, 4, (g32)src);
    }
    else if (breite_bits == 32)
    {
        x64_rex(kod, false, 0, 0, (g32)src, false);
        x64_u8(kod, 0xF7);
        x64_modrm_rr(kod, 4, (g32)src);
    }
    else
    {
        x64_rex(kod, true, 0, 0, (g32)src, false);
        x64_u8(kod, 0xF7);
        x64_modrm_rr(kod, 4, (g32)src);
    }
}

void
spf_x64_cqo(SPF_x64_kodierer_t* kod)
{
    x64_u8(kod, 0x48);
    x64_u8(kod, 0x99);
}

void
spf_x64_idiv_r64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e divisor)
{
    x64_rex(kod, true, 0, 0, (g32)divisor, false);
    x64_u8(kod, 0xF7);
    x64_modrm_rr(kod, 7, (g32)divisor);
}

void
spf_x64_div_r64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e divisor)
{
    x64_rex(kod, true, 0, 0, (g32)divisor, false);
    x64_u8(kod, 0xF7);
    x64_modrm_rr(kod, 6, (g32)divisor);
}

void
spf_x64_neg_r64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst)
{
    x64_rex(kod, true, 0, 0, (g32)dst, false);
    x64_u8(kod, 0xF7);
    x64_modrm_rr(kod, 3, (g32)dst);
}

void
spf_x64_not_r64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst)
{
    x64_rex(kod, true, 0, 0, (g32)dst, false);
    x64_u8(kod, 0xF7);
    x64_modrm_rr(kod, 2, (g32)dst);
}

void
spf_x64_and_rr(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src)
{
    x64_rex(kod, true, (g32)src, 0, (g32)dst, false);
    x64_u8(kod, 0x21);
    x64_modrm_rr(kod, (g32)src, (g32)dst);
}

void
spf_x64_and_ri32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, g32 imm)
{
    x64_rex(kod, true, 0, 0, (g32)dst, false);
    if (imm >= -128 && imm <= 127)
    {
        x64_u8(kod, 0x83);
        x64_modrm_rr(kod, 4, (g32)dst);
        x64_u8(kod, (n8)(g8)imm);
    }
    else
    {
        x64_u8(kod, 0x81);
        x64_modrm_rr(kod, 4, (g32)dst);
        x64_u32(kod, (n32)imm);
    }
}

void
spf_x64_or_rr(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src)
{
    x64_rex(kod, true, (g32)src, 0, (g32)dst, false);
    x64_u8(kod, 0x09);
    x64_modrm_rr(kod, (g32)src, (g32)dst);
}

void
spf_x64_adc_rr(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src)
{
    x64_rex(kod, true, (g32)src, 0, (g32)dst, false);
    x64_u8(kod, 0x11);
    x64_modrm_rr(kod, (g32)src, (g32)dst);
}

void
spf_x64_sbb_rr(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src)
{
    x64_rex(kod, true, (g32)src, 0, (g32)dst, false);
    x64_u8(kod, 0x19);
    x64_modrm_rr(kod, (g32)src, (g32)dst);
}

void
spf_x64_xor_rr(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src)
{
    x64_rex(kod, true, (g32)src, 0, (g32)dst, false);
    x64_u8(kod, 0x31);
    x64_modrm_rr(kod, (g32)src, (g32)dst);
}

void
spf_x64_xor_r32_r32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src)
{
    x64_rex(kod, false, (g32)src, 0, (g32)dst, false);
    x64_u8(kod, 0x31);
    x64_modrm_rr(kod, (g32)src, (g32)dst);
}

void
spf_x64_shl_r64_cl(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst)
{
    x64_rex(kod, true, 0, 0, (g32)dst, false);
    x64_u8(kod, 0xD3);
    x64_modrm_rr(kod, 4, (g32)dst);
}

void
spf_x64_shr_r64_cl(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst)
{
    x64_rex(kod, true, 0, 0, (g32)dst, false);
    x64_u8(kod, 0xD3);
    x64_modrm_rr(kod, 5, (g32)dst);
}

void
spf_x64_sar_r64_cl(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst)
{
    x64_rex(kod, true, 0, 0, (g32)dst, false);
    x64_u8(kod, 0xD3);
    x64_modrm_rr(kod, 7, (g32)dst);
}

void
spf_x64_shr_r64_imm8(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, n8 imm)
{
    x64_rex(kod, true, 0, 0, (g32)dst, false);
    x64_u8(kod, 0xC1);
    x64_modrm_rr(kod, 5, (g32)dst);
    x64_u8(kod, imm);
}

void
spf_x64_cmp_rr(SPF_x64_kodierer_t* kod, SPF_x64_reg_e a, SPF_x64_reg_e b)
{
    // cmp a, b (39 /r: cmp r/m64, r64 -> a - b)
    x64_rex(kod, true, (g32)b, 0, (g32)a, false);
    x64_u8(kod, 0x39);
    x64_modrm_rr(kod, (g32)b, (g32)a);
}

void
spf_x64_test_rr(SPF_x64_kodierer_t* kod, SPF_x64_reg_e a, SPF_x64_reg_e b)
{
    x64_rex(kod, true, (g32)b, 0, (g32)a, false);
    x64_u8(kod, 0x85);
    x64_modrm_rr(kod, (g32)b, (g32)a);
}

void
spf_x64_setcc_r8(SPF_x64_kodierer_t* kod, SPF_x64_bed_e bed, SPF_x64_reg_e dst)
{
    x64_rex(kod, false, 0, 0, (g32)dst, (g32)dst >= 4);
    x64_u8(kod, 0x0F);
    x64_u8(kod, (n8)(0x90 + ((g32)bed & 0xF)));
    x64_modrm_rr(kod, 0, (g32)dst);
}

void
spf_x64_jmp_marke(SPF_x64_kodierer_t* kod, g32 marke_id)
{
    x64_u8(kod, 0xE9);
    SPF_x64_marke_fixup_t fix = {
        .patch_versatz = spf_x64_kod_position(kod),
        .marke_id = marke_id,
    };
    x64_u32(kod, 0);
    bis_sf_hinzufügen(kod->speicher, &kod->marken_fixups, fix);
}

void
spf_x64_jcc_marke(SPF_x64_kodierer_t* kod, SPF_x64_bed_e bed, g32 marke_id)
{
    x64_u8(kod, 0x0F);
    x64_u8(kod, (n8)(0x80 + ((g32)bed & 0xF)));
    SPF_x64_marke_fixup_t fix = {
        .patch_versatz = spf_x64_kod_position(kod),
        .marke_id = marke_id,
    };
    x64_u32(kod, 0);
    bis_sf_hinzufügen(kod->speicher, &kod->marken_fixups, fix);
}

void
spf_x64_call_relok(SPF_x64_kodierer_t* kod, BIS_text_t symbol)
{
    x64_u8(kod, 0xE8);
    n32 patch_pos = spf_x64_kod_position(kod);
    x64_u32(kod, 0);
    SPF_x64_relok_t rel = {
        .versatz = patch_pos,
        .art = SPF_X64_RELOK_CALL_REL32,
        .symbol = symbol,
        .addend = 0,
    };
    bis_sf_hinzufügen(kod->speicher, &kod->reloks, rel);
}

void
spf_x64_call_r64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e ziel_reg)
{
    x64_rex(kod, false, 0, 0, (g32)ziel_reg, false);
    x64_u8(kod, 0xFF);
    x64_modrm_rr(kod, 2, (g32)ziel_reg);
}

void
spf_x64_movsd_xx(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_xmm_e src)
{
    if (dst == src)
    {
        return;
    }
    x64_u8(kod, 0xF2);
    x64_rex(kod, false, (g32)dst, 0, (g32)src, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x10);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
}

void
spf_x64_movsd_xm(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_reg_e basis, g32 disp)
{
    x64_u8(kod, 0xF2);
    x64_rex(kod, false, (g32)dst, 0, (g32)basis, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x10);
    x64_modrm_mem(kod, (g32)dst, basis, disp);
}

void
spf_x64_movsd_mx(SPF_x64_kodierer_t* kod, SPF_x64_reg_e basis, g32 disp, SPF_x64_xmm_e src)
{
    x64_u8(kod, 0xF2);
    x64_rex(kod, false, (g32)src, 0, (g32)basis, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x11);
    x64_modrm_mem(kod, (g32)src, basis, disp);
}

void
spf_x64_movsd_x_rip_relok(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, BIS_text_t symbol, g64 addend)
{
    x64_u8(kod, 0xF2);
    x64_rex(kod, false, (g32)dst, 0, 0, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x10);
    x64_u8(kod, (n8)((0 << 6) | (((g32)dst & 7) << 3) | 5));
    n32 patch_pos = spf_x64_kod_position(kod);
    x64_u32(kod, 0);

    SPF_x64_relok_t rel = {
        .versatz = patch_pos,
        .art = SPF_X64_RELOK_DATA_REL32,
        .symbol = symbol,
        .addend = addend,
    };
    bis_sf_hinzufügen(kod->speicher, &kod->reloks, rel);
}

void
spf_x64_movss_xm(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_reg_e basis, g32 disp)
{
    x64_u8(kod, 0xF3);
    x64_rex(kod, false, (g32)dst, 0, (g32)basis, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x10);
    x64_modrm_mem(kod, (g32)dst, basis, disp);
}

void
spf_x64_movss_mx(SPF_x64_kodierer_t* kod, SPF_x64_reg_e basis, g32 disp, SPF_x64_xmm_e src)
{
    x64_u8(kod, 0xF3);
    x64_rex(kod, false, (g32)src, 0, (g32)basis, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x11);
    x64_modrm_mem(kod, (g32)src, basis, disp);
}

void
spf_x64_cvtss2sd(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_xmm_e src)
{
    x64_u8(kod, 0xF3);
    x64_rex(kod, false, (g32)dst, 0, (g32)src, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x5A);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
}

void
spf_x64_cvtsd2ss(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_xmm_e src)
{
    x64_u8(kod, 0xF2);
    x64_rex(kod, false, (g32)dst, 0, (g32)src, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x5A);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
}

void
spf_x64_addsd(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_xmm_e src)
{
    x64_u8(kod, 0xF2);
    x64_rex(kod, false, (g32)dst, 0, (g32)src, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x58);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
}

void
spf_x64_subsd(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_xmm_e src)
{
    x64_u8(kod, 0xF2);
    x64_rex(kod, false, (g32)dst, 0, (g32)src, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x5C);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
}

void
spf_x64_mulsd(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_xmm_e src)
{
    x64_u8(kod, 0xF2);
    x64_rex(kod, false, (g32)dst, 0, (g32)src, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x59);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
}

void
spf_x64_divsd(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_xmm_e src)
{
    x64_u8(kod, 0xF2);
    x64_rex(kod, false, (g32)dst, 0, (g32)src, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x5E);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
}

void
spf_x64_ucomisd(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e a, SPF_x64_xmm_e b)
{
    x64_u8(kod, 0x66);
    x64_rex(kod, false, (g32)a, 0, (g32)b, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x2E);
    x64_modrm_rr(kod, (g32)a, (g32)b);
}

void
spf_x64_xorpd(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_xmm_e src)
{
    x64_u8(kod, 0x66);
    x64_rex(kod, false, (g32)dst, 0, (g32)src, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x57);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
}

void
spf_x64_movq_xr(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_reg_e src)
{
    x64_u8(kod, 0x66);
    x64_rex(kod, true, (g32)dst, 0, (g32)src, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x6E);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
}

void
spf_x64_movq_rx(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_xmm_e src)
{
    x64_u8(kod, 0x66);
    x64_rex(kod, true, (g32)src, 0, (g32)dst, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x7E);
    x64_modrm_rr(kod, (g32)src, (g32)dst);
}

void
spf_x64_cvtsi2sd_xr(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_reg_e src)
{
    x64_u8(kod, 0xF2);
    x64_rex(kod, true, (g32)dst, 0, (g32)src, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x2A);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
}

void
spf_x64_cvttsd2si_rx(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_xmm_e src)
{
    x64_u8(kod, 0xF2);
    x64_rex(kod, true, (g32)dst, 0, (g32)src, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x2C);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
}

void
spf_x64_cvttss2si_rx(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_xmm_e src)
{
    x64_u8(kod, 0xF3);
    x64_rex(kod, true, (g32)dst, 0, (g32)src, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x2C);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
}

// --- Vom JIT der VM gebraucht (vm_jit.c) ---

void
spf_x64_alu_ri32(SPF_x64_kodierer_t* kod, w32 breit, SPF_x64_alu_e op, SPF_x64_reg_e dst, g32 imm)
{
    x64_rex(kod, breit, 0, 0, (g32)dst, false);
    w32 kurz = imm >= -128 && imm <= 127;
    x64_u8(kod, kurz ? 0x83 : 0x81);
    x64_modrm_rr(kod, (g32)op, (g32)dst);
    if (kurz)
    {
        x64_u8(kod, (n8)(g8)imm);
    }
    else
    {
        x64_u32(kod, (n32)imm);
    }
}

void
spf_x64_cmp_rm64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e a, SPF_x64_reg_e basis, g32 disp)
{
    x64_rex(kod, true, (g32)a, 0, (g32)basis, false);
    x64_u8(kod, 0x3B);
    x64_modrm_mem(kod, (g32)a, basis, disp);
}

void
spf_x64_imul_rri32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src, g32 imm)
{
    x64_rex(kod, true, (g32)dst, 0, (g32)src, false);
    x64_u8(kod, 0x69);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
    x64_u32(kod, (n32)imm);
}

void
spf_x64_shl_r64_imm8(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, n8 imm)
{
    x64_rex(kod, true, 0, 0, (g32)dst, false);
    x64_u8(kod, 0xC1);
    x64_modrm_rr(kod, 4, (g32)dst);
    x64_u8(kod, imm);
}

void
spf_x64_sar_r64_imm8(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, n8 imm)
{
    x64_rex(kod, true, 0, 0, (g32)dst, false);
    x64_u8(kod, 0xC1);
    x64_modrm_rr(kod, 7, (g32)dst);
    x64_u8(kod, imm);
}

void
spf_x64_div_r32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e divisor)
{
    x64_rex(kod, false, 0, 0, (g32)divisor, false);
    x64_u8(kod, 0xF7);
    x64_modrm_rr(kod, 6, (g32)divisor);
}

void
spf_x64_mov_mi32(SPF_x64_kodierer_t* kod, w32 breit, SPF_x64_reg_e basis, g32 disp, g32 imm)
{
    x64_rex(kod, breit, 0, 0, (g32)basis, false);
    x64_u8(kod, 0xC7);
    x64_modrm_mem(kod, 0, basis, disp);
    x64_u32(kod, (n32)imm);
}

void
spf_x64_lea_rmi(
    SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e basis, SPF_x64_reg_e index, g32 skala, g32 disp)
{
    g32 potenz = skala == 8 ? 3 : skala == 4 ? 2 : skala == 2 ? 1 : 0;
    w32 kurz = disp >= -128 && disp <= 127;
    x64_rex(kod, true, (g32)dst, (g32)index, (g32)basis, false);
    x64_u8(kod, 0x8D);
    x64_u8(kod, (n8)((kurz ? 0x40 : 0x80) | (((g32)dst & 7) << 3) | 4));
    x64_u8(kod, (n8)((potenz << 6) | (((g32)index & 7) << 3) | ((g32)basis & 7)));
    if (kurz)
    {
        x64_u8(kod, (n8)(g8)disp);
    }
    else
    {
        x64_u32(kod, (n32)disp);
    }
}

void
spf_x64_jmp_r64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e ziel_reg)
{
    x64_rex(kod, false, 0, 0, (g32)ziel_reg, false);
    x64_u8(kod, 0xFF);
    x64_modrm_rr(kod, 4, (g32)ziel_reg);
}

void
spf_x64_jmp_m64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e basis, g32 disp)
{
    x64_rex(kod, false, 0, 0, (g32)basis, false);
    x64_u8(kod, 0xFF);
    x64_modrm_mem(kod, 4, basis, disp);
}

void
spf_x64_lea_marke(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, g32 marke_id)
{
    x64_rex(kod, true, (g32)dst, 0, 0, false);
    x64_u8(kod, 0x8D);
    x64_u8(kod, (n8)((((g32)dst & 7) << 3) | 5));
    SPF_x64_marke_fixup_t fix = {
        .patch_versatz = spf_x64_kod_position(kod),
        .marke_id = marke_id,
    };
    x64_u32(kod, 0);
    bis_sf_hinzufügen(kod->speicher, &kod->marken_fixups, fix);
}

void
spf_x64_jmp_stelle(SPF_x64_kodierer_t* kod, g64 ziel)
{
    x64_u8(kod, 0xE9);
    x64_u32(kod, (n32)(g32)(ziel - ((g64)spf_x64_kod_position(kod) + 4)));
}

void
spf_x64_movaps_xx(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_xmm_e src)
{
    if (dst == src)
    {
        return;
    }
    x64_rex(kod, false, (g32)dst, 0, (g32)src, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x28);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
}

void
spf_x64_movups_xm(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_reg_e basis, g32 disp)
{
    x64_rex(kod, false, (g32)dst, 0, (g32)basis, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x10);
    x64_modrm_mem(kod, (g32)dst, basis, disp);
}

void
spf_x64_movups_mx(SPF_x64_kodierer_t* kod, SPF_x64_reg_e basis, g32 disp, SPF_x64_xmm_e src)
{
    x64_rex(kod, false, (g32)src, 0, (g32)basis, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x11);
    x64_modrm_mem(kod, (g32)src, basis, disp);
}

void
spf_x64_sqrtsd(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_xmm_e src)
{
    x64_u8(kod, 0xF2);
    x64_rex(kod, false, (g32)dst, 0, (g32)src, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, 0x51);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
}

// --- Befehlsauswahl des Backends (x64.c) ---

static void
x64_modrm_adresse(SPF_x64_kodierer_t* kod, g32 reg, SPF_x64_adresse_t adr)
{
    if (adr.index == SPF_X64_REG_KEIN)
    {
        x64_modrm_mem(kod, reg, adr.basis, adr.disp);
        return;
    }
    g32 potenz = adr.skala == 8 ? 3 : adr.skala == 4 ? 2 : adr.skala == 2 ? 1 : 0;
    w32 ohne = adr.disp == 0 && ((g32)adr.basis & 7) != 5; // RBP / R13 brauchen disp8 = 0
    w32 kurz = adr.disp >= -128 && adr.disp <= 127;
    x64_u8(kod, (n8)((ohne ? 0x00 : kurz ? 0x40 : 0x80) | ((reg & 7) << 3) | 4));
    x64_u8(kod, (n8)((potenz << 6) | (((g32)adr.index & 7) << 3) | ((g32)adr.basis & 7)));
    if (ohne)
    {
        return;
    }
    if (kurz)
    {
        x64_u8(kod, (n8)(g8)adr.disp);
    }
    else
    {
        x64_u32(kod, (n32)adr.disp);
    }
}

void
spf_x64_mem(SPF_x64_kodierer_t* kod, SPF_x64_mem_e befehl, g32 reg, SPF_x64_adresse_t adr)
{
    static const struct { n8 präfix; n8 breit; n8 mit_0f; n8 op; } tafel[SPF_X64_MEM_ANZAHL] = {
        [SPF_X64_MEM_LADEN_Z8]         = { 0x00, 0, 1, 0xB6 },
        [SPF_X64_MEM_LADEN_S8]         = { 0x00, 1, 1, 0xBE },
        [SPF_X64_MEM_LADEN_Z16]        = { 0x00, 0, 1, 0xB7 },
        [SPF_X64_MEM_LADEN_S16]        = { 0x00, 1, 1, 0xBF },
        [SPF_X64_MEM_LADEN_Z32]        = { 0x00, 0, 0, 0x8B },
        [SPF_X64_MEM_LADEN_S32]        = { 0x00, 1, 0, 0x63 },
        [SPF_X64_MEM_LADEN_64]         = { 0x00, 1, 0, 0x8B },
        [SPF_X64_MEM_SPEICHERN_8]      = { 0x00, 0, 0, 0x88 },
        [SPF_X64_MEM_SPEICHERN_16]     = { 0x66, 0, 0, 0x89 },
        [SPF_X64_MEM_SPEICHERN_32]     = { 0x00, 0, 0, 0x89 },
        [SPF_X64_MEM_SPEICHERN_64]     = { 0x00, 1, 0, 0x89 },
        [SPF_X64_MEM_LEA]              = { 0x00, 1, 0, 0x8D },
        [SPF_X64_MEM_MOVSS_LADEN]      = { 0xF3, 0, 1, 0x10 },
        [SPF_X64_MEM_MOVSS_SPEICHERN]  = { 0xF3, 0, 1, 0x11 },
        [SPF_X64_MEM_MOVSD_LADEN]      = { 0xF2, 0, 1, 0x10 },
        [SPF_X64_MEM_MOVSD_SPEICHERN]  = { 0xF2, 0, 1, 0x11 },
        [SPF_X64_MEM_MOVUPS_LADEN]     = { 0x00, 0, 1, 0x10 },
        [SPF_X64_MEM_MOVUPS_SPEICHERN] = { 0x00, 0, 1, 0x11 },
    };
    if (tafel[befehl].präfix != 0)
    {
        x64_u8(kod, tafel[befehl].präfix);
    }
    g32 index = adr.index == SPF_X64_REG_KEIN ? 0 : (g32)adr.index;
    // SPL, BPL, SIL und DIL gibt es nur mit REX
    x64_rex(kod, tafel[befehl].breit, reg, index, (g32)adr.basis, befehl == SPF_X64_MEM_SPEICHERN_8 && reg >= 4);
    if (tafel[befehl].mit_0f)
    {
        x64_u8(kod, 0x0F);
    }
    x64_u8(kod, tafel[befehl].op);
    x64_modrm_adresse(kod, reg, adr);
}

void
spf_x64_mem_imm(SPF_x64_kodierer_t* kod, g32 breite_bits, SPF_x64_adresse_t adr, g32 imm)
{
    if (breite_bits == 16)
    {
        x64_u8(kod, 0x66);
    }
    g32 index = adr.index == SPF_X64_REG_KEIN ? 0 : (g32)adr.index;
    x64_rex(kod, breite_bits == 64, 0, index, (g32)adr.basis, false);
    x64_u8(kod, breite_bits == 8 ? 0xC6 : 0xC7);
    x64_modrm_adresse(kod, 0, adr);
    if (breite_bits == 8)
    {
        x64_u8(kod, (n8)imm);
    }
    else if (breite_bits == 16)
    {
        x64_u8(kod, (n8)imm);
        x64_u8(kod, (n8)((n32)imm >> 8));
    }
    else
    {
        x64_u32(kod, (n32)imm);
    }
}

void
spf_x64_cmp_mem8_null(SPF_x64_kodierer_t* kod, SPF_x64_adresse_t adr)
{
    x64_rex(kod, false, 0, adr.index == SPF_X64_REG_KEIN ? 0 : (g32)adr.index, (g32)adr.basis, false);
    x64_u8(kod, 0x80);
    x64_modrm_adresse(kod, (g32)SPF_X64_ALU_CMP, adr);
    x64_u8(kod, 0);
}

void
spf_x64_alu_rr(SPF_x64_kodierer_t* kod, w32 breit, SPF_x64_alu_e op, SPF_x64_reg_e dst, SPF_x64_reg_e src)
{
    x64_rex(kod, breit, (g32)src, 0, (g32)dst, false);
    x64_u8(kod, (n8)((g32)op * 8 + 1));
    x64_modrm_rr(kod, (g32)src, (g32)dst);
}

void
spf_x64_alu_rm(
    SPF_x64_kodierer_t* kod, w32 breit, SPF_x64_alu_e op, SPF_x64_reg_e dst, SPF_x64_reg_e basis, g32 disp)
{
    x64_rex(kod, breit, (g32)dst, 0, (g32)basis, false);
    x64_u8(kod, (n8)((g32)op * 8 + 3));
    x64_modrm_mem(kod, (g32)dst, basis, disp);
}

void
spf_x64_imul_rri(SPF_x64_kodierer_t* kod, w32 breit, SPF_x64_reg_e dst, SPF_x64_reg_e src, g32 imm)
{
    w32 kurz = imm >= -128 && imm <= 127;
    x64_rex(kod, breit, (g32)dst, 0, (g32)src, false);
    x64_u8(kod, kurz ? 0x6B : 0x69);
    x64_modrm_rr(kod, (g32)dst, (g32)src);
    if (kurz)
    {
        x64_u8(kod, (n8)(g8)imm);
    }
    else
    {
        x64_u32(kod, (n32)imm);
    }
}

void
spf_x64_cdq(SPF_x64_kodierer_t* kod)
{
    x64_u8(kod, 0x99);
}

void
spf_x64_idiv_r32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e divisor)
{
    x64_rex(kod, false, 0, 0, (g32)divisor, false);
    x64_u8(kod, 0xF7);
    x64_modrm_rr(kod, 7, (g32)divisor);
}

static void
x64_sse_kopf(SPF_x64_kodierer_t* kod, SPF_x64_sse_e op, g32 reg, g32 rm)
{
    if ((n32)op >> 8 != 0)
    {
        x64_u8(kod, (n8)((n32)op >> 8));
    }
    x64_rex(kod, false, reg, 0, rm, false);
    x64_u8(kod, 0x0F);
    x64_u8(kod, (n8)((n32)op & 0xFFU));
}

void
spf_x64_sse_xx(SPF_x64_kodierer_t* kod, SPF_x64_sse_e op, SPF_x64_xmm_e a, SPF_x64_xmm_e b)
{
    x64_sse_kopf(kod, op, (g32)a, (g32)b);
    x64_modrm_rr(kod, (g32)a, (g32)b);
}

void
spf_x64_sse_xm(SPF_x64_kodierer_t* kod, SPF_x64_sse_e op, SPF_x64_xmm_e a, SPF_x64_reg_e basis, g32 disp)
{
    x64_sse_kopf(kod, op, (g32)a, (g32)basis);
    x64_modrm_mem(kod, (g32)a, basis, disp);
}

void
spf_x64_sse_x_rip_relok(SPF_x64_kodierer_t* kod, SPF_x64_sse_e op, SPF_x64_xmm_e a, BIS_text_t symbol, g64 addend)
{
    x64_sse_kopf(kod, op, (g32)a, 0);
    x64_u8(kod, (n8)((((g32)a & 7) << 3) | 5));
    SPF_x64_relok_t rel = {
        .versatz = spf_x64_kod_position(kod),
        .art = SPF_X64_RELOK_DATA_REL32,
        .symbol = symbol,
        .addend = addend,
    };
    x64_u32(kod, 0);
    bis_sf_hinzufügen(kod->speicher, &kod->reloks, rel);
}
