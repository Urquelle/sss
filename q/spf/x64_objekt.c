#include "spf/x64_objekt.h"

#include "bis/tabelle.h"

#include <string.h>

typedef struct SPF_x64_binaer_t SPF_x64_binaer_t;
struct SPF_x64_binaer_t
{
    BIS_speicher_t* speicher;
    BIS_SegmentFeld(n8) daten;
};

static void
bin_init(BIS_speicher_t* speicher, SPF_x64_binaer_t* b)
{
    b->speicher = speicher;
    bis_sf_init(&b->daten);
}

static n32
bin_pos(const SPF_x64_binaer_t* b)
{
    return (n32)bis_sf_anzahl(&b->daten);
}

static void
bin_u8(SPF_x64_binaer_t* b, n8 v)
{
    bis_sf_hinzufügen(b->speicher, &b->daten, v);
}

static void
bin_u16(SPF_x64_binaer_t* b, n16 v)
{
    bin_u8(b, (n8)(v & 0xFFU));
    bin_u8(b, (n8)((v >> 8) & 0xFFU));
}

static void
bin_u32(SPF_x64_binaer_t* b, n32 v)
{
    bin_u8(b, (n8)(v & 0xFFU));
    bin_u8(b, (n8)((v >> 8) & 0xFFU));
    bin_u8(b, (n8)((v >> 16) & 0xFFU));
    bin_u8(b, (n8)((v >> 24) & 0xFFU));
}

static void
bin_u64(SPF_x64_binaer_t* b, n64 v)
{
    bin_u32(b, (n32)(v & 0xFFFFFFFFULL));
    bin_u32(b, (n32)((v >> 32) & 0xFFFFFFFFULL));
}

static void
bin_bytes(SPF_x64_binaer_t* b, const void* zgr, n32 größe)
{
    const n8* p = (const n8*)zgr;
    for (n32 i = 0; i < größe; ++i)
    {
        bin_u8(b, p[i]);
    }
}

static void
bin_nullen(SPF_x64_binaer_t* b, n32 anzahl)
{
    for (n32 i = 0; i < anzahl; ++i)
    {
        bin_u8(b, 0);
    }
}

static void
bin_ausrichten(SPF_x64_binaer_t* b, n32 ausrichtung)
{
    if (ausrichtung <= 1) return;
    while ((bin_pos(b) % ausrichtung) != 0)
    {
        bin_u8(b, 0);
    }
}

static void
bin_patchen_u32(SPF_x64_binaer_t* b, n32 pos, n32 v)
{
    *bis_sf_element(&b->daten, (n64)pos + 0) = (n8)(v & 0xFFU);
    *bis_sf_element(&b->daten, (n64)pos + 1) = (n8)((v >> 8) & 0xFFU);
    *bis_sf_element(&b->daten, (n64)pos + 2) = (n8)((v >> 16) & 0xFFU);
    *bis_sf_element(&b->daten, (n64)pos + 3) = (n8)((v >> 24) & 0xFFU);
}

static void
bin_patchen_u64(SPF_x64_binaer_t* b, n32 pos, n64 v)
{
    bin_patchen_u32(b, pos, (n32)(v & 0xFFFFFFFFULL));
    bin_patchen_u32(b, pos + 4, (n32)((v >> 32) & 0xFFFFFFFFULL));
}

static w32
bin_flach_kopieren(BIS_speicher_t* speicher, const SPF_x64_binaer_t* b, SPF_x64_objekt_puffer_t* erg)
{
    n64 gr = bis_sf_anzahl(&b->daten);
    n8* ziel = (n8*)speicher->Anfordern(speicher, (g64)(gr > 0 ? gr : 1));
    if (ziel == NULL)
    {
        return false;
    }
    for (n64 i = 0; i < gr; ++i)
    {
        ziel[i] = bis_sf_wert(&b->daten, i);
    }
    erg->daten = ziel;
    erg->größe = gr;
    return true;
}

static n32
strtab_hinzufügen(SPF_x64_binaer_t* strtab, BIS_text_t name)
{
    n32 pos = bin_pos(strtab);
    if (name.daten != NULL && name.größe > 0)
    {
        bin_bytes(strtab, name.daten, (n32)name.größe);
    }
    bin_u8(strtab, 0);
    return pos;
}

// =========================================================================
// COFF .obj (Windows x86-64)
// =========================================================================

#define COFF_MACHINE_AMD64           0x8664U
#define COFF_REL_AMD64_ADDR64        0x0001U
#define COFF_REL_AMD64_ADDR32NB      0x0003U
#define COFF_REL_AMD64_REL32         0x0004U
#define COFF_REL_AMD64_SECTION       0x000AU
#define COFF_REL_AMD64_SECREL        0x000BU
#define COFF_SYM_CLASS_EXTERNAL      2U
#define COFF_SYM_CLASS_STATIC        3U
#define COFF_SCN_CNT_CODE            0x00000020U
#define COFF_SCN_CNT_INIT_DATA       0x00000040U
#define COFF_SCN_CNT_UNINIT_DATA     0x00000080U
#define COFF_SCN_LNK_NRELOC_OVFL     0x01000000U
#define COFF_SCN_ALIGN_1BYTES        0x00100000U
#define COFF_SCN_ALIGN_4BYTES        0x00300000U
#define COFF_SCN_ALIGN_8BYTES        0x00400000U
#define COFF_SCN_ALIGN_16BYTES       0x00500000U
#define COFF_SCN_ALIGN_64BYTES       0x00700000U
#define COFF_SCN_MEM_DISCARDABLE     0x02000000U
#define COFF_SCN_MEM_EXECUTE         0x20000000U
#define COFF_SCN_MEM_READ            0x40000000U
#define COFF_SCN_MEM_WRITE           0x80000000U

static void
coff_name8_schreiben(SPF_x64_binaer_t* b, const char* name)
{
    char buf[8] = {0};
    size_t len = strlen(name);
    if (len > 8) len = 8;
    memcpy(buf, name, len);
    bin_bytes(b, buf, 8);
}

static void
coff_symbol_schreiben(
    SPF_x64_binaer_t* b,
    SPF_x64_binaer_t* strtab,
    BIS_text_t name,
    n32 wert,
    g16 sektion_nr,
    n16 typ,
    n8 klasse)
{
    if (name.größe <= 8)
    {
        char buf[8] = {0};
        if (name.daten != NULL && name.größe > 0)
        {
            memcpy(buf, name.daten, (size_t)name.größe);
        }
        bin_bytes(b, buf, 8);
    }
    else
    {
        n32 off = strtab_hinzufügen(strtab, name);
        bin_u32(b, 0);
        bin_u32(b, off);
    }
    bin_u32(b, wert);
    bin_u16(b, (n16)sektion_nr);
    bin_u16(b, typ);
    bin_u8(b, klasse);
    bin_u8(b, 0); // NumberOfAuxSymbols
}

typedef BIS_SegmentFeld(SPF_x64_symbol_t) SPF_x64_symbol_feld_t;

static n32
coff_sym_suchen_oder_extern(
    BIS_speicher_t* speicher,
    BIS_tabelle_t* sym_index,
    SPF_x64_symbol_feld_t* sym_liste,
    BIS_text_t name)
{
    void* gefunden = bis_tabelle_suchen(sym_index, name);
    if (gefunden != NULL)
    {
        return (n32)((uintptr_t)gefunden - 1);
    }
    n32 idx = (n32)bis_sf_anzahl(sym_liste);
    SPF_x64_symbol_t ext = {
        .name = name,
        .sektion = SPF_X64_SEKT_EXTERN,
        .versatz = 0,
        .ist_global = true,
        .ist_funktion = false,
    };
    bis_sf_hinzufügen(speicher, sym_liste, ext);
    bis_tabelle_setzen(speicher, sym_index, name, (void*)(uintptr_t)(idx + 1));
    return idx;
}

static n16
coff_relok_typ(SPF_x64_relok_art_e art)
{
    switch (art)
    {
        case SPF_X64_RELOK_ADDR64:      return (n16)COFF_REL_AMD64_ADDR64;
        case SPF_X64_RELOK_BILD32:      return (n16)COFF_REL_AMD64_ADDR32NB;
        case SPF_X64_RELOK_ABSCHNITT32: return (n16)COFF_REL_AMD64_SECREL;
        case SPF_X64_RELOK_ABSCHNITT16: return (n16)COFF_REL_AMD64_SECTION;
        default:                        return (n16)COFF_REL_AMD64_REL32;
    }
}

w32
spf_x64_objekt_coff_erzeugen(
    BIS_speicher_t* speicher,
    const SPF_x64_objekt_eingabe_t* eingabe,
    SPF_x64_objekt_puffer_t* erg)
{
    if (speicher == NULL || eingabe == NULL || erg == NULL)
    {
        return false;
    }

    // Symboltabelle aufbauen: zuerst 4 Sektionssymbole (.text, .rdata, .rdata$r, .bss)
    SPF_x64_symbol_feld_t sym_liste;
    bis_sf_init(&sym_liste);
    BIS_tabelle_t* sym_index = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, sym_index, 64);

    static const char* sekt_namen[4] = { ".text", ".rdata", ".rdata$r", ".bss" };
    for (g32 s = 0; s < 4; ++s)
    {
        BIS_text_t sn = bis_text((char*)sekt_namen[s]);
        n32 idx = (n32)bis_sf_anzahl(&sym_liste);
        SPF_x64_symbol_t ss = {
            .name = sn,
            .sektion = (SPF_x64_sektion_e)(s + 1),
            .versatz = 0,
            .ist_global = false,
            .ist_funktion = false,
        };
        bis_sf_hinzufügen(speicher, &sym_liste, ss);
        bis_tabelle_setzen(speicher, sym_index, sn, (void*)(uintptr_t)(idx + 1));
    }
    for (n32 z = 0; z < eingabe->zusatz_anzahl; ++z)
    {
        BIS_text_t sn = bis_text((char*)eingabe->zusätze[z].name);
        SPF_x64_symbol_t ss = { .name = sn, .sektion = (SPF_x64_sektion_e)(5 + z) };
        n32 idx = (n32)bis_sf_anzahl(&sym_liste);
        bis_sf_hinzufügen(speicher, &sym_liste, ss);
        bis_tabelle_setzen(speicher, sym_index, sn, (void*)(uintptr_t)(idx + 1));
    }

    // Benutzerdefinierte Symbole registrieren
    for (n32 i = 0; i < eingabe->symbol_anzahl; ++i)
    {
        SPF_x64_symbol_t s = eingabe->symbole[i];
        if (bis_tabelle_suchen(sym_index, s.name) == NULL)
        {
            n32 idx = (n32)bis_sf_anzahl(&sym_liste);
            bis_sf_hinzufügen(speicher, &sym_liste, s);
            bis_tabelle_setzen(speicher, sym_index, s.name, (void*)(uintptr_t)(idx + 1));
        }
    }

    // Relokations-Symbole sicherstellen (ggf. als EXTERN anfügen)
    for (n32 i = 0; i < eingabe->text_relok_anzahl; ++i)
    {
        (void)coff_sym_suchen_oder_extern(speicher, sym_index, &sym_liste, eingabe->text_reloks[i].symbol);
    }
    for (n32 i = 0; i < eingabe->relro_relok_anzahl; ++i)
    {
        (void)coff_sym_suchen_oder_extern(speicher, sym_index, &sym_liste, eingabe->relro_reloks[i].symbol);
    }

    // Kopien der Rohsektionen, damit In-Place-Addends eingetragen werden können
    n8* text_kopie = NULL;
    if (eingabe->text_größe > 0)
    {
        text_kopie = (n8*)speicher->Anfordern(speicher, (g64)eingabe->text_größe);
        memcpy(text_kopie, eingabe->text_bytes, eingabe->text_größe);
        for (n32 i = 0; i < eingabe->text_relok_anzahl; ++i)
        {
            SPF_x64_relok_t r = eingabe->text_reloks[i];
            if (r.addend != 0 && r.versatz + 4 <= eingabe->text_größe)
            {
                n32 v = (n32)(g32)r.addend;
                text_kopie[r.versatz + 0] = (n8)(v & 0xFFU);
                text_kopie[r.versatz + 1] = (n8)((v >> 8) & 0xFFU);
                text_kopie[r.versatz + 2] = (n8)((v >> 16) & 0xFFU);
                text_kopie[r.versatz + 3] = (n8)((v >> 24) & 0xFFU);
            }
        }
    }

    n8* relro_kopie = NULL;
    if (eingabe->relro_größe > 0)
    {
        relro_kopie = (n8*)speicher->Anfordern(speicher, (g64)eingabe->relro_größe);
        memcpy(relro_kopie, eingabe->relro_bytes, eingabe->relro_größe);
        for (n32 i = 0; i < eingabe->relro_relok_anzahl; ++i)
        {
            SPF_x64_relok_t r = eingabe->relro_reloks[i];
            if (r.art == SPF_X64_RELOK_ADDR64 && r.addend != 0 && r.versatz + 8 <= eingabe->relro_größe)
            {
                n64 v = (n64)r.addend;
                for (n32 k = 0; k < 8; ++k)
                {
                    relro_kopie[r.versatz + k] = (n8)((v >> (k * 8)) & 0xFFULL);
                }
            }
        }
    }

    // Datei-Offsets berechnen
    // Header: 20 Bytes, je Sektion 40 Bytes, auf 16 ausgerichtet
    n32 text_off = 0, rodata_off = 0, relro_off = 0;
    n32 text_rel_off = 0, relro_rel_off = 0;
    n32 cur = (20 + (4 + eingabe->zusatz_anzahl) * 40 + 15) & ~15U;
    n32 zusatz_off[SPF_X64_MAX_ZUSÄTZE] = {0};
    n32 zusatz_rel_off[SPF_X64_MAX_ZUSÄTZE] = {0};

    if (eingabe->text_größe > 0)
    {
        text_off = cur;
        cur += eingabe->text_größe;
        if ((cur % 16) != 0) cur += 16 - (cur % 16);
    }
    if (eingabe->rodata_größe > 0)
    {
        rodata_off = cur;
        cur += eingabe->rodata_größe;
        if ((cur % 16) != 0) cur += 16 - (cur % 16);
    }
    if (eingabe->relro_größe > 0)
    {
        relro_off = cur;
        cur += eingabe->relro_größe;
        if ((cur % 16) != 0) cur += 16 - (cur % 16);
    }

    for (n32 z = 0; z < eingabe->zusatz_anzahl; ++z)
    {
        zusatz_off[z] = cur;
        cur += eingabe->zusätze[z].größe;
        if ((cur % 16) != 0) cur += 16 - (cur % 16);
    }

    w32 text_ovfl = eingabe->text_relok_anzahl >= 0xFFFFU;
    if (eingabe->text_relok_anzahl > 0)
    {
        text_rel_off = cur;
        cur += (eingabe->text_relok_anzahl + (text_ovfl ? 1U : 0U)) * 10U;
    }

    w32 relro_ovfl = eingabe->relro_relok_anzahl >= 0xFFFFU;
    if (eingabe->relro_relok_anzahl > 0)
    {
        relro_rel_off = cur;
        cur += (eingabe->relro_relok_anzahl + (relro_ovfl ? 1U : 0U)) * 10U;
    }

    for (n32 z = 0; z < eingabe->zusatz_anzahl; ++z)
    {
        n32 anzahl = eingabe->zusätze[z].relok_anzahl;
        zusatz_rel_off[z] = anzahl > 0 ? cur : 0;
        cur += anzahl > 0 ? (anzahl + (anzahl >= 0xFFFFU ? 1U : 0U)) * 10U : 0U;
    }

    n32 symtab_off = cur;
    n32 sym_anz = (n32)bis_sf_anzahl(&sym_liste);

    SPF_x64_binaer_t bin;
    bin_init(speicher, &bin);

    // 1. IMAGE_FILE_HEADER (20 Bytes)
    bin_u16(&bin, (n16)COFF_MACHINE_AMD64);
    bin_u16(&bin, (n16)(4 + eingabe->zusatz_anzahl)); // NumberOfSections
    bin_u32(&bin, 0); // TimeDateStamp
    bin_u32(&bin, symtab_off);
    bin_u32(&bin, sym_anz);
    bin_u16(&bin, 0); // SizeOfOptionalHeader
    bin_u16(&bin, 0); // Characteristics

    // 2. 4x IMAGE_SECTION_HEADER (je 40 Bytes)
    // Sektion 1: .text
    coff_name8_schreiben(&bin, ".text");
    bin_u32(&bin, 0);
    bin_u32(&bin, 0);
    bin_u32(&bin, eingabe->text_größe);
    bin_u32(&bin, text_off);
    bin_u32(&bin, text_rel_off);
    bin_u32(&bin, 0);
    bin_u16(&bin, (n16)(text_ovfl ? 0xFFFFU : eingabe->text_relok_anzahl));
    bin_u16(&bin, 0);
    bin_u32(&bin, COFF_SCN_CNT_CODE | COFF_SCN_ALIGN_64BYTES | COFF_SCN_MEM_EXECUTE | COFF_SCN_MEM_READ |
                  (text_ovfl ? COFF_SCN_LNK_NRELOC_OVFL : 0U));

    // Sektion 2: .rdata
    coff_name8_schreiben(&bin, ".rdata");
    bin_u32(&bin, 0);
    bin_u32(&bin, 0);
    bin_u32(&bin, eingabe->rodata_größe);
    bin_u32(&bin, rodata_off);
    bin_u32(&bin, 0);
    bin_u32(&bin, 0);
    bin_u16(&bin, 0);
    bin_u16(&bin, 0);
    bin_u32(&bin, COFF_SCN_CNT_INIT_DATA | COFF_SCN_ALIGN_16BYTES | COFF_SCN_MEM_READ);

    // Sektion 3: .rdata$r
    coff_name8_schreiben(&bin, ".rdata$r");
    bin_u32(&bin, 0);
    bin_u32(&bin, 0);
    bin_u32(&bin, eingabe->relro_größe);
    bin_u32(&bin, relro_off);
    bin_u32(&bin, relro_rel_off);
    bin_u32(&bin, 0);
    bin_u16(&bin, (n16)(relro_ovfl ? 0xFFFFU : eingabe->relro_relok_anzahl));
    bin_u16(&bin, 0);
    bin_u32(&bin, COFF_SCN_CNT_INIT_DATA | COFF_SCN_ALIGN_8BYTES | COFF_SCN_MEM_READ |
                  (relro_ovfl ? COFF_SCN_LNK_NRELOC_OVFL : 0U));

    // Sektion 4: .bss
    coff_name8_schreiben(&bin, ".bss");
    bin_u32(&bin, 0);
    bin_u32(&bin, 0);
    bin_u32(&bin, eingabe->bss_größe);
    bin_u32(&bin, 0);
    bin_u32(&bin, 0);
    bin_u32(&bin, 0);
    bin_u16(&bin, 0);
    bin_u16(&bin, 0);
    bin_u32(&bin, COFF_SCN_CNT_UNINIT_DATA | COFF_SCN_ALIGN_16BYTES | COFF_SCN_MEM_READ | COFF_SCN_MEM_WRITE);

    for (n32 z = 0; z < eingabe->zusatz_anzahl; ++z)
    {
        const SPF_x64_zusatz_t* zusatz = &eingabe->zusätze[z];
        w32 ovfl = zusatz->relok_anzahl >= 0xFFFFU;
        coff_name8_schreiben(&bin, zusatz->name);
        bin_u32(&bin, 0);
        bin_u32(&bin, 0);
        bin_u32(&bin, zusatz->größe);
        bin_u32(&bin, zusatz_off[z]);
        bin_u32(&bin, zusatz_rel_off[z]);
        bin_u32(&bin, 0);
        bin_u16(&bin, (n16)(ovfl ? 0xFFFFU : zusatz->relok_anzahl));
        bin_u16(&bin, 0);
        bin_u32(&bin, COFF_SCN_CNT_INIT_DATA | COFF_SCN_MEM_READ |
                      (zusatz->ausrichtung >= 4 ? COFF_SCN_ALIGN_4BYTES : COFF_SCN_ALIGN_1BYTES) |
                      (zusatz->wird_geladen ? 0U : COFF_SCN_MEM_DISCARDABLE) |
                      (ovfl ? COFF_SCN_LNK_NRELOC_OVFL : 0U));
    }

    bin_ausrichten(&bin, 16);

    // 3. Sektionsrohdaten
    if (eingabe->text_größe > 0)
    {
        bin_bytes(&bin, text_kopie, eingabe->text_größe);
        bin_ausrichten(&bin, 16);
    }
    if (eingabe->rodata_größe > 0)
    {
        bin_bytes(&bin, eingabe->rodata_bytes, eingabe->rodata_größe);
        bin_ausrichten(&bin, 16);
    }
    if (eingabe->relro_größe > 0)
    {
        bin_bytes(&bin, relro_kopie, eingabe->relro_größe);
        bin_ausrichten(&bin, 16);
    }

    for (n32 z = 0; z < eingabe->zusatz_anzahl; ++z)
    {
        bin_bytes(&bin, eingabe->zusätze[z].bytes, eingabe->zusätze[z].größe);
        bin_ausrichten(&bin, 16);
    }

    // 4. Relokationen (.text)
    if (eingabe->text_relok_anzahl > 0)
    {
        if (text_ovfl)
        {
            bin_u32(&bin, eingabe->text_relok_anzahl + 1U);
            bin_u32(&bin, 0);
            bin_u16(&bin, 0);
        }
        for (n32 i = 0; i < eingabe->text_relok_anzahl; ++i)
        {
            SPF_x64_relok_t r = eingabe->text_reloks[i];
            n32 sidx = coff_sym_suchen_oder_extern(speicher, sym_index, &sym_liste, r.symbol);
            n16 rtyp = coff_relok_typ(r.art);
            bin_u32(&bin, r.versatz);
            bin_u32(&bin, sidx);
            bin_u16(&bin, rtyp);
        }
    }

    // 5. Relokationen (.rdata$r)
    if (eingabe->relro_relok_anzahl > 0)
    {
        if (relro_ovfl)
        {
            bin_u32(&bin, eingabe->relro_relok_anzahl + 1U);
            bin_u32(&bin, 0);
            bin_u16(&bin, 0);
        }
        for (n32 i = 0; i < eingabe->relro_relok_anzahl; ++i)
        {
            SPF_x64_relok_t r = eingabe->relro_reloks[i];
            n32 sidx = coff_sym_suchen_oder_extern(speicher, sym_index, &sym_liste, r.symbol);
            n16 rtyp = coff_relok_typ(r.art);
            bin_u32(&bin, r.versatz);
            bin_u32(&bin, sidx);
            bin_u16(&bin, rtyp);
        }
    }

    for (n32 z = 0; z < eingabe->zusatz_anzahl; ++z)
    {
        const SPF_x64_zusatz_t* zusatz = &eingabe->zusätze[z];
        if (zusatz->relok_anzahl >= 0xFFFFU)
        {
            bin_u32(&bin, zusatz->relok_anzahl + 1U);
            bin_u32(&bin, 0);
            bin_u16(&bin, 0);
        }
        for (n32 i = 0; i < zusatz->relok_anzahl; ++i)
        {
            bin_u32(&bin, zusatz->reloks[i].versatz);
            bin_u32(&bin, coff_sym_suchen_oder_extern(speicher, sym_index, &sym_liste, zusatz->reloks[i].symbol));
            bin_u16(&bin, coff_relok_typ(zusatz->reloks[i].art));
        }
    }

    // 6. Symboltabelle + Stringtabelle
    SPF_x64_binaer_t strtab;
    bin_init(speicher, &strtab);
    bin_u32(&strtab, 4); // Platzhalter für Stringtabellen-Gesamtgröße

    for (n32 i = 0; i < sym_anz; ++i)
    {
        SPF_x64_symbol_t s = bis_sf_wert(&sym_liste, (n64)i);
        n16 typ = s.ist_funktion ? 0x20U : 0x00U;
        n8 klasse = s.ist_global ? (n8)COFF_SYM_CLASS_EXTERNAL : (n8)COFF_SYM_CLASS_STATIC;
        coff_symbol_schreiben(&bin, &strtab, s.name, s.versatz, (g16)s.sektion, typ, klasse);
    }

    bin_patchen_u32(&strtab, 0, bin_pos(&strtab));
    n32 str_gr = bin_pos(&strtab);
    for (n32 i = 0; i < str_gr; ++i)
    {
        bin_u8(&bin, bis_sf_wert(&strtab.daten, (n64)i));
    }

    return bin_flach_kopieren(speicher, &bin, erg);
}

// =========================================================================
// ELF64 .o (Linux x86-64, PIE-kompatibel)
// =========================================================================

#define ELF_ET_REL            1U
#define ELF_EM_X86_64         62U
#define ELF_SHT_NULL          0U
#define ELF_SHT_PROGBITS      1U
#define ELF_SHT_SYMTAB        2U
#define ELF_SHT_STRTAB        3U
#define ELF_SHT_RELA          4U
#define ELF_SHT_NOBITS        8U
#define ELF_SHF_WRITE         0x1ULL
#define ELF_SHF_ALLOC         0x2ULL
#define ELF_SHF_EXECINSTR     0x4ULL
#define ELF_SHF_INFO_LINK     0x40ULL
#define ELF_STB_LOCAL         0U
#define ELF_STB_GLOBAL        1U
#define ELF_STT_NOTYPE        0U
#define ELF_STT_OBJECT        1U
#define ELF_STT_FUNC          2U
#define ELF_STT_SECTION       3U
#define ELF_STT_TLS           6U
#define ELF_R_X86_64_64       1U
#define ELF_R_X86_64_PC32     2U
#define ELF_R_X86_64_PLT32    4U
#define ELF_R_X86_64_32       10U
#define ELF_R_X86_64_GOTTPOFF 22U
#define ELF_KOPF_SEKTIONEN    11U // feste Sektionen 0..10, dahinter die Zusätze

static void
elf64_shdr_schreiben(
    SPF_x64_binaer_t* b,
    n32 name_off,
    n32 typ,
    n64 flags,
    n64 offset,
    n64 größe,
    n32 link,
    n32 info,
    n64 ausrichtung,
    n64 entsize)
{
    bin_u32(b, name_off);
    bin_u32(b, typ);
    bin_u64(b, flags);
    bin_u64(b, 0); // sh_addr
    bin_u64(b, offset);
    bin_u64(b, größe);
    bin_u32(b, link);
    bin_u32(b, info);
    bin_u64(b, ausrichtung);
    bin_u64(b, entsize);
}

static void
elf64_sym_schreiben(
    SPF_x64_binaer_t* b,
    n32 name_off,
    n8 bind,
    n8 typ,
    n16 shndx,
    n64 wert,
    n64 größe)
{
    bin_u32(b, name_off);
    bin_u8(b, (n8)(((bind & 0xF) << 4) | (typ & 0xF)));
    bin_u8(b, 0); // st_other
    bin_u16(b, shndx);
    bin_u64(b, wert);
    bin_u64(b, größe);
}

static BIS_text_t
elf_sektion_alias(BIS_text_t name)
{
    // Mapping der logischen Sektionsnamen (COFF-Alias -> ELF-Name)
    if (bis_text_ist_gleich(name, bis_text(".rdata")))   return bis_text(".rodata");
    if (bis_text_ist_gleich(name, bis_text(".rdata$r"))) return bis_text(".data.rel.ro");
    return name;
}

w32
spf_x64_objekt_elf64_erzeugen(
    BIS_speicher_t* speicher,
    const SPF_x64_objekt_eingabe_t* eingabe,
    SPF_x64_objekt_puffer_t* erg)
{
    if (speicher == NULL || eingabe == NULL || erg == NULL)
    {
        return false;
    }

    // Symbole sortieren:
    // 0: NULL
    // 1..4: Sektionssymbole (.text=1, .rodata=2, .data.rel.ro=3, .bss=4)
    // 5..L-1: lokale Symbole
    // L..N-1: globale & externe Symbole (ELF verlangt alle STB_LOCAL vor STB_GLOBAL)
    BIS_SegmentFeld(SPF_x64_symbol_t) lokale;
    BIS_SegmentFeld(SPF_x64_symbol_t) globale;
    bis_sf_init(&lokale);
    bis_sf_init(&globale);

    BIS_tabelle_t* gesehen = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, gesehen, 64);

    static const char* elf_sekt_namen[4] = { ".text", ".rodata", ".data.rel.ro", ".bss" };
    for (g32 s = 0; s < 4; ++s)
    {
        bis_tabelle_setzen(speicher, gesehen, bis_text((char*)elf_sekt_namen[s]), (void*)(uintptr_t)1);
    }

    for (n32 i = 0; i < eingabe->symbol_anzahl; ++i)
    {
        SPF_x64_symbol_t s = eingabe->symbole[i];
        s.name = elf_sektion_alias(s.name);
        if (bis_tabelle_suchen(gesehen, s.name) != NULL)
        {
            continue;
        }
        bis_tabelle_setzen(speicher, gesehen, s.name, (void*)(uintptr_t)1);
        if (s.ist_global)
        {
            bis_sf_hinzufügen(speicher, &globale, s);
        }
        else
        {
            bis_sf_hinzufügen(speicher, &lokale, s);
        }
    }

    // Externe Relokations-Symbole als globale UND-Symbole aufnehmen
    for (n32 i = 0; i < eingabe->text_relok_anzahl; ++i)
    {
        BIS_text_t sn = elf_sektion_alias(eingabe->text_reloks[i].symbol);
        if (bis_tabelle_suchen(gesehen, sn) == NULL)
        {
            bis_tabelle_setzen(speicher, gesehen, sn, (void*)(uintptr_t)1);
            SPF_x64_symbol_t ext = {
                .name = sn,
                .sektion = SPF_X64_SEKT_EXTERN,
                .versatz = 0,
                .ist_global = true,
                .ist_funktion = false,
                .ist_fadenlokal = eingabe->text_reloks[i].art == SPF_X64_RELOK_FADENLOKAL,
            };
            bis_sf_hinzufügen(speicher, &globale, ext);
        }
    }
    for (n32 i = 0; i < eingabe->relro_relok_anzahl; ++i)
    {
        BIS_text_t sn = elf_sektion_alias(eingabe->relro_reloks[i].symbol);
        if (bis_tabelle_suchen(gesehen, sn) == NULL)
        {
            bis_tabelle_setzen(speicher, gesehen, sn, (void*)(uintptr_t)1);
            SPF_x64_symbol_t ext = {
                .name = sn,
                .sektion = SPF_X64_SEKT_EXTERN,
                .versatz = 0,
                .ist_global = true,
                .ist_funktion = false,
            };
            bis_sf_hinzufügen(speicher, &globale, ext);
        }
    }

    // Symboltabelle + .strtab bauen
    SPF_x64_binaer_t symtab;
    SPF_x64_binaer_t strtab;
    bin_init(speicher, &symtab);
    bin_init(speicher, &strtab);
    bin_u8(&strtab, 0); // Index 0 = ""

    BIS_tabelle_t* sym_index = bis_tabelle_erstellen(speicher);
    bis_tabelle_init(speicher, sym_index, 64);

    // 0: NULL-Symbol
    elf64_sym_schreiben(&symtab, 0, ELF_STB_LOCAL, ELF_STT_NOTYPE, 0, 0, 0);
    n32 cur_sym = 1;

    // 1..4: Sektionssymbole
    for (g32 s = 0; s < 4; ++s)
    {
        elf64_sym_schreiben(&symtab, 0, ELF_STB_LOCAL, ELF_STT_SECTION, (n16)(s + 1), 0, 0);
        bis_tabelle_setzen(speicher, sym_index, bis_text((char*)elf_sekt_namen[s]), (void*)(uintptr_t)(cur_sym + 1));
        cur_sym += 1;
    }
    for (n32 z = 0; z < eingabe->zusatz_anzahl; ++z)
    {
        elf64_sym_schreiben(&symtab, 0, ELF_STB_LOCAL, ELF_STT_SECTION, (n16)(ELF_KOPF_SEKTIONEN + z), 0, 0);
        bis_tabelle_setzen(
            speicher, sym_index, bis_text((char*)eingabe->zusätze[z].name), (void*)(uintptr_t)(cur_sym + 1));
        cur_sym += 1;
    }

    // Lokale Symbole
    n64 lok_anz = bis_sf_anzahl(&lokale);
    for (n64 i = 0; i < lok_anz; ++i)
    {
        SPF_x64_symbol_t s = bis_sf_wert(&lokale, i);
        n32 noff = strtab_hinzufügen(&strtab, s.name);
        n8 styp = s.ist_funktion ? (n8)ELF_STT_FUNC : (n8)ELF_STT_OBJECT;
        elf64_sym_schreiben(&symtab, noff, ELF_STB_LOCAL, styp, (n16)s.sektion, (n64)s.versatz, 0);
        bis_tabelle_setzen(speicher, sym_index, s.name, (void*)(uintptr_t)(cur_sym + 1));
        cur_sym += 1;
    }

    n32 erster_global_index = cur_sym;

    // Globale & externe Symbole
    n64 glob_anz = bis_sf_anzahl(&globale);
    for (n64 i = 0; i < glob_anz; ++i)
    {
        SPF_x64_symbol_t s = bis_sf_wert(&globale, i);
        n32 noff = strtab_hinzufügen(&strtab, s.name);
        n8 styp = (s.sektion == SPF_X64_SEKT_EXTERN)
            ? (s.ist_fadenlokal ? (n8)ELF_STT_TLS : (n8)ELF_STT_NOTYPE)
            : (s.ist_funktion ? (n8)ELF_STT_FUNC : (n8)ELF_STT_OBJECT);
        elf64_sym_schreiben(&symtab, noff, ELF_STB_GLOBAL, styp, (n16)s.sektion, (n64)s.versatz, 0);
        bis_tabelle_setzen(speicher, sym_index, s.name, (void*)(uintptr_t)(cur_sym + 1));
        cur_sym += 1;
    }

    // .rela.text bauen
    SPF_x64_binaer_t rela_text;
    bin_init(speicher, &rela_text);
    for (n32 i = 0; i < eingabe->text_relok_anzahl; ++i)
    {
        SPF_x64_relok_t r = eingabe->text_reloks[i];
        BIS_text_t sn = elf_sektion_alias(r.symbol);
        void* p = bis_tabelle_suchen(sym_index, sn);
        n32 sidx = p != NULL ? (n32)((uintptr_t)p - 1) : 0;
        n32 rtyp = ELF_R_X86_64_PC32;
        g64 addend = r.addend - 4;
        if (r.art == SPF_X64_RELOK_CALL_REL32)
        {
            rtyp = ELF_R_X86_64_PLT32;
            addend = r.addend - 4;
        }
        else if (r.art == SPF_X64_RELOK_FADENLOKAL)
        {
            rtyp = ELF_R_X86_64_GOTTPOFF;
        }
        else if (r.art == SPF_X64_RELOK_ADDR64)
        {
            rtyp = ELF_R_X86_64_64;
            addend = r.addend;
        }
        bin_u64(&rela_text, (n64)r.versatz);
        bin_u64(&rela_text, (((n64)sidx) << 32) | (n64)rtyp);
        bin_u64(&rela_text, (n64)addend);
    }

    // .rela.data.rel.ro bauen
    SPF_x64_binaer_t rela_relro;
    bin_init(speicher, &rela_relro);
    for (n32 i = 0; i < eingabe->relro_relok_anzahl; ++i)
    {
        SPF_x64_relok_t r = eingabe->relro_reloks[i];
        BIS_text_t sn = elf_sektion_alias(r.symbol);
        void* p = bis_tabelle_suchen(sym_index, sn);
        n32 sidx = p != NULL ? (n32)((uintptr_t)p - 1) : 0;
        n32 rtyp = (r.art == SPF_X64_RELOK_ADDR64) ? ELF_R_X86_64_64 : ELF_R_X86_64_PC32;
        g64 addend = (r.art == SPF_X64_RELOK_ADDR64) ? r.addend : (r.addend - 4);
        bin_u64(&rela_relro, (n64)r.versatz);
        bin_u64(&rela_relro, (((n64)sidx) << 32) | (n64)rtyp);
        bin_u64(&rela_relro, (n64)addend);
    }

    // .shstrtab bauen
    SPF_x64_binaer_t shstrtab;
    bin_init(speicher, &shstrtab);
    bin_u8(&shstrtab, 0);
    n32 sh_text       = strtab_hinzufügen(&shstrtab, bis_text(".text"));
    n32 sh_rodata     = strtab_hinzufügen(&shstrtab, bis_text(".rodata"));
    n32 sh_relro      = strtab_hinzufügen(&shstrtab, bis_text(".data.rel.ro"));
    n32 sh_bss        = strtab_hinzufügen(&shstrtab, bis_text(".bss"));
    n32 sh_rela_text  = strtab_hinzufügen(&shstrtab, bis_text(".rela.text"));
    n32 sh_rela_relro = strtab_hinzufügen(&shstrtab, bis_text(".rela.data.rel.ro"));
    n32 sh_symtab     = strtab_hinzufügen(&shstrtab, bis_text(".symtab"));
    n32 sh_shstrtab   = strtab_hinzufügen(&shstrtab, bis_text(".shstrtab"));
    n32 sh_strtab     = strtab_hinzufügen(&shstrtab, bis_text(".strtab"));
    n32 sh_gnustack   = strtab_hinzufügen(&shstrtab, bis_text(".note.GNU-stack"));
    n32 sh_zusatz_rela[SPF_X64_MAX_ZUSÄTZE] = {0}; // ".rela.x"; der Name des Abschnitts selbst steckt hinten drin
    n32 zusatz_rela_anzahl = 0;
    for (n32 z = 0; z < eingabe->zusatz_anzahl; ++z)
    {
        sh_zusatz_rela[z] = bin_pos(&shstrtab);
        bin_bytes(&shstrtab, ".rela", 5);
        strtab_hinzufügen(&shstrtab, bis_text((char*)eingabe->zusätze[z].name));
        zusatz_rela_anzahl += eingabe->zusätze[z].relok_anzahl > 0 ? 1 : 0;
    }

    // ELF64-Gesamtdatei zusammensetzen
    SPF_x64_binaer_t bin;
    bin_init(speicher, &bin);

    // Elf64_Ehdr (64 Bytes)
    bin_u8(&bin, 0x7F); bin_u8(&bin, 'E'); bin_u8(&bin, 'L'); bin_u8(&bin, 'F');
    bin_u8(&bin, 2); // ELFCLASS64
    bin_u8(&bin, 1); // ELFDATA2LSB
    bin_u8(&bin, 1); // EV_CURRENT
    bin_u8(&bin, 0); // ELFOSABI_NONE
    bin_nullen(&bin, 8);
    bin_u16(&bin, (n16)ELF_ET_REL);
    bin_u16(&bin, (n16)ELF_EM_X86_64);
    bin_u32(&bin, 1); // e_version
    bin_u64(&bin, 0); // e_entry
    bin_u64(&bin, 0); // e_phoff
    n32 e_shoff_pos = bin_pos(&bin);
    bin_u64(&bin, 0); // e_shoff (wird gepatcht)
    bin_u32(&bin, 0); // e_flags
    bin_u16(&bin, 64); // e_ehsize
    bin_u16(&bin, 0);  // e_phentsize
    bin_u16(&bin, 0);  // e_phnum
    bin_u16(&bin, 64); // e_shentsize
    bin_u16(&bin, (n16)(ELF_KOPF_SEKTIONEN + eingabe->zusatz_anzahl + zusatz_rela_anzahl)); // e_shnum
    bin_u16(&bin, 8);  // e_shstrndx (.shstrtab)

    // Sektionsdaten schreiben
    bin_ausrichten(&bin, SPF_X64_CACHEZEILE);
    n64 off_text = bin_pos(&bin);
    if (eingabe->text_größe > 0)
    {
        bin_bytes(&bin, eingabe->text_bytes, eingabe->text_größe);
    }

    bin_ausrichten(&bin, 16);
    n64 off_rodata = bin_pos(&bin);
    if (eingabe->rodata_größe > 0)
    {
        bin_bytes(&bin, eingabe->rodata_bytes, eingabe->rodata_größe);
    }

    bin_ausrichten(&bin, 8);
    n64 off_relro = bin_pos(&bin);
    if (eingabe->relro_größe > 0)
    {
        bin_bytes(&bin, eingabe->relro_bytes, eingabe->relro_größe);
    }

    n64 off_bss = bin_pos(&bin);

    bin_ausrichten(&bin, 8);
    n64 off_rela_text = bin_pos(&bin);
    n32 gr_rela_text = bin_pos(&rela_text);
    for (n32 i = 0; i < gr_rela_text; ++i) bin_u8(&bin, bis_sf_wert(&rela_text.daten, (n64)i));

    bin_ausrichten(&bin, 8);
    n64 off_rela_relro = bin_pos(&bin);
    n32 gr_rela_relro = bin_pos(&rela_relro);
    for (n32 i = 0; i < gr_rela_relro; ++i) bin_u8(&bin, bis_sf_wert(&rela_relro.daten, (n64)i));

    bin_ausrichten(&bin, 8);
    n64 off_symtab = bin_pos(&bin);
    n32 gr_symtab = bin_pos(&symtab);
    for (n32 i = 0; i < gr_symtab; ++i) bin_u8(&bin, bis_sf_wert(&symtab.daten, (n64)i));

    n64 off_shstrtab = bin_pos(&bin);
    n32 gr_shstrtab = bin_pos(&shstrtab);
    for (n32 i = 0; i < gr_shstrtab; ++i) bin_u8(&bin, bis_sf_wert(&shstrtab.daten, (n64)i));

    n64 off_strtab = bin_pos(&bin);
    n32 gr_strtab = bin_pos(&strtab);
    for (n32 i = 0; i < gr_strtab; ++i) bin_u8(&bin, bis_sf_wert(&strtab.daten, (n64)i));

    n64 off_gnustack = bin_pos(&bin);

    n64 off_zusatz[SPF_X64_MAX_ZUSÄTZE] = {0};
    n64 off_zusatz_rela[SPF_X64_MAX_ZUSÄTZE] = {0};
    for (n32 z = 0; z < eingabe->zusatz_anzahl; ++z)
    {
        const SPF_x64_zusatz_t* zusatz = &eingabe->zusätze[z];
        bin_ausrichten(&bin, 8);
        off_zusatz[z] = bin_pos(&bin);
        bin_bytes(&bin, zusatz->bytes, zusatz->größe);
        bin_ausrichten(&bin, 8);
        off_zusatz_rela[z] = bin_pos(&bin);
        for (n32 i = 0; i < zusatz->relok_anzahl; ++i)
        {
            const SPF_x64_relok_t* r = &zusatz->reloks[i];
            void* p = bis_tabelle_suchen(sym_index, elf_sektion_alias(r->symbol));
            n32 sidx = p != NULL ? (n32)((uintptr_t)p - 1) : 0;
            n32 rtyp = r->art == SPF_X64_RELOK_ADDR64 ? ELF_R_X86_64_64
                : r->art == SPF_X64_RELOK_ADDR32 ? ELF_R_X86_64_32 : ELF_R_X86_64_PC32;
            bin_u64(&bin, (n64)r->versatz);
            bin_u64(&bin, (((n64)sidx) << 32) | (n64)rtyp);
            bin_u64(&bin, (n64)r->addend);
        }
    }

    // Sektionsheader-Tabelle (8-Byte ausgerichtet)
    bin_ausrichten(&bin, 8);
    n64 shoff = bin_pos(&bin);
    bin_patchen_u64(&bin, e_shoff_pos, shoff);

    // 0: NULL
    elf64_shdr_schreiben(&bin, 0, ELF_SHT_NULL, 0, 0, 0, 0, 0, 0, 0);
    // 1: .text
    elf64_shdr_schreiben(&bin, sh_text, ELF_SHT_PROGBITS, ELF_SHF_ALLOC | ELF_SHF_EXECINSTR, off_text, eingabe->text_größe, 0, 0, SPF_X64_CACHEZEILE, 0);
    // 2: .rodata
    elf64_shdr_schreiben(&bin, sh_rodata, ELF_SHT_PROGBITS, ELF_SHF_ALLOC, off_rodata, eingabe->rodata_größe, 0, 0, 16, 0);
    // 3: .data.rel.ro
    elf64_shdr_schreiben(&bin, sh_relro, ELF_SHT_PROGBITS, ELF_SHF_ALLOC | ELF_SHF_WRITE, off_relro, eingabe->relro_größe, 0, 0, 8, 0);
    // 4: .bss
    elf64_shdr_schreiben(&bin, sh_bss, ELF_SHT_NOBITS, ELF_SHF_ALLOC | ELF_SHF_WRITE, off_bss, eingabe->bss_größe, 0, 0, 16, 0);
    // 5: .rela.text
    elf64_shdr_schreiben(&bin, sh_rela_text, ELF_SHT_RELA, ELF_SHF_INFO_LINK, off_rela_text, gr_rela_text, 7, 1, 8, 24);
    // 6: .rela.data.rel.ro
    elf64_shdr_schreiben(&bin, sh_rela_relro, ELF_SHT_RELA, ELF_SHF_INFO_LINK, off_rela_relro, gr_rela_relro, 7, 3, 8, 24);
    // 7: .symtab
    elf64_shdr_schreiben(&bin, sh_symtab, ELF_SHT_SYMTAB, 0, off_symtab, gr_symtab, 9, erster_global_index, 8, 24);
    // 8: .shstrtab
    elf64_shdr_schreiben(&bin, sh_shstrtab, ELF_SHT_STRTAB, 0, off_shstrtab, gr_shstrtab, 0, 0, 1, 0);
    // 9: .strtab
    elf64_shdr_schreiben(&bin, sh_strtab, ELF_SHT_STRTAB, 0, off_strtab, gr_strtab, 0, 0, 1, 0);
    // 10: .note.GNU-stack
    elf64_shdr_schreiben(&bin, sh_gnustack, ELF_SHT_PROGBITS, 0, off_gnustack, 0, 0, 0, 1, 0);
    // 11..: Zusätze, dahinter ihre Relokationen
    for (n32 z = 0; z < eingabe->zusatz_anzahl; ++z)
    {
        const SPF_x64_zusatz_t* zusatz = &eingabe->zusätze[z];
        elf64_shdr_schreiben(&bin, sh_zusatz_rela[z] + 5, ELF_SHT_PROGBITS, zusatz->wird_geladen ? ELF_SHF_ALLOC : 0,
            off_zusatz[z], zusatz->größe, 0, 0, zusatz->ausrichtung, 0);
    }
    for (n32 z = 0; z < eingabe->zusatz_anzahl; ++z)
    {
        const SPF_x64_zusatz_t* zusatz = &eingabe->zusätze[z];
        if (zusatz->relok_anzahl > 0)
        {
            elf64_shdr_schreiben(&bin, sh_zusatz_rela[z], ELF_SHT_RELA, ELF_SHF_INFO_LINK, off_zusatz_rela[z],
                (n64)zusatz->relok_anzahl * 24, 7, ELF_KOPF_SEKTIONEN + z, 8, 24);
        }
    }

    return bin_flach_kopieren(speicher, &bin, erg);
}

w32
spf_x64_objekt_erzeugen(
    BIS_speicher_t* speicher,
    SPF_x64_ziel_e ziel,
    const SPF_x64_objekt_eingabe_t* eingabe,
    SPF_x64_objekt_puffer_t* erg)
{
    if (ziel == SPF_X64_ZIEL_WIN64)
    {
        return spf_x64_objekt_coff_erzeugen(speicher, eingabe, erg);
    }
    return spf_x64_objekt_elf64_erzeugen(speicher, eingabe, erg);
}
