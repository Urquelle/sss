#ifndef __SPF_X64_KODIERER_H__
#define __SPF_X64_KODIERER_H__

#include "bis/definitionen.h"
#include "bis/segment_feld.h"
#include "bis/speicher.h"
#include "bis/text.h"

typedef enum SPF_x64_ziel_e
{
    SPF_X64_ZIEL_WIN64 = 0, // Windows x86-64 (COFF .obj, Win64 ABI)
    SPF_X64_ZIEL_SYSV  = 1, // Linux x86-64   (ELF64 .o, SysV AMD64 ABI)
} SPF_x64_ziel_e;

typedef enum SPF_x64_reg_e
{
    SPF_X64_RAX = 0,
    SPF_X64_RCX = 1,
    SPF_X64_RDX = 2,
    SPF_X64_RBX = 3,
    SPF_X64_RSP = 4,
    SPF_X64_RBP = 5,
    SPF_X64_RSI = 6,
    SPF_X64_RDI = 7,
    SPF_X64_R8  = 8,
    SPF_X64_R9  = 9,
    SPF_X64_R10 = 10,
    SPF_X64_R11 = 11,
    SPF_X64_R12 = 12,
    SPF_X64_R13 = 13,
    SPF_X64_R14 = 14,
    SPF_X64_R15 = 15,
    SPF_X64_REG_KEIN = -1,
} SPF_x64_reg_e;

typedef enum SPF_x64_xmm_e
{
    SPF_X64_XMM0  = 0,
    SPF_X64_XMM1  = 1,
    SPF_X64_XMM2  = 2,
    SPF_X64_XMM3  = 3,
    SPF_X64_XMM4  = 4,
    SPF_X64_XMM5  = 5,
    SPF_X64_XMM6  = 6,
    SPF_X64_XMM7  = 7,
    SPF_X64_XMM8  = 8,
    SPF_X64_XMM9  = 9,
    SPF_X64_XMM10 = 10,
    SPF_X64_XMM11 = 11,
    SPF_X64_XMM12 = 12,
    SPF_X64_XMM13 = 13,
    SPF_X64_XMM14 = 14,
    SPF_X64_XMM15 = 15,
    SPF_X64_XMM_KEIN = -1,
} SPF_x64_xmm_e;

typedef enum SPF_x64_bed_e
{
    SPF_X64_BED_O  = 0x0, // Überlauf (OF=1)
    SPF_X64_BED_NO = 0x1,
    SPF_X64_BED_B  = 0x2, // Vorzeichenlos < / Übertrag (CF=1)
    SPF_X64_BED_AE = 0x3, // Vorzeichenlos >= (CF=0)
    SPF_X64_BED_E  = 0x4, // Gleich (ZF=1)
    SPF_X64_BED_NE = 0x5, // Ungleich (ZF=0)
    SPF_X64_BED_BE = 0x6, // Vorzeichenlos <=
    SPF_X64_BED_A  = 0x7, // Vorzeichenlos >
    SPF_X64_BED_S  = 0x8,
    SPF_X64_BED_NS = 0x9,
    SPF_X64_BED_P  = 0xA, // Parität (PF=1, NaN)
    SPF_X64_BED_NP = 0xB, // Keine Parität (PF=0)
    SPF_X64_BED_L  = 0xC, // Vorzeichenbehaftet <
    SPF_X64_BED_GE = 0xD, // Vorzeichenbehaftet >=
    SPF_X64_BED_LE = 0xE, // Vorzeichenbehaftet <=
    SPF_X64_BED_G  = 0xF, // Vorzeichenbehaftet >
} SPF_x64_bed_e;

typedef enum SPF_x64_relok_art_e
{
    SPF_X64_RELOK_CALL_REL32 = 0, // PC-relativer Funktionsaufruf (COFF REL32 / ELF PLT32)
    SPF_X64_RELOK_DATA_REL32 = 1, // RIP-relativer Datenzugriff   (COFF REL32 / ELF PC32)
    SPF_X64_RELOK_ADDR64     = 2, // Absoluter 64-Bit-Zeiger      (COFF ADDR64 / ELF R_X86_64_64)
    // Nur in Zusatzabschnitten (SPF_x64_zusatz_t)
    SPF_X64_RELOK_ADDR32     = 3, // Absolute 32-Bit-Adresse, hier Versatz in einem Abschnitt (ELF R_X86_64_32)
    SPF_X64_RELOK_PC32       = 4, // Abstand von der Stelle selbst                            (ELF R_X86_64_PC32)
    SPF_X64_RELOK_BILD32     = 5, // Abstand vom Anfang des Abbilds                           (COFF ADDR32NB)
    SPF_X64_RELOK_ABSCHNITT32 = 6, // Versatz im Abschnitt                                    (COFF SECREL)
    SPF_X64_RELOK_ABSCHNITT16 = 7, // Nummer des Abschnitts                                   (COFF SECTION)
    // Nur in .text: Abstand zum Eintrag, in dem der Versatz einer fadenlokalen Variable steht
    SPF_X64_RELOK_FADENLOKAL = 8, //                                                          (ELF R_X86_64_GOTTPOFF)
} SPF_x64_relok_art_e;

typedef struct SPF_x64_relok_t SPF_x64_relok_t;
struct SPF_x64_relok_t
{
    n32 versatz;
    SPF_x64_relok_art_e art;
    BIS_text_t symbol;
    g64 addend;
};

typedef struct SPF_x64_marke_fixup_t SPF_x64_marke_fixup_t;
struct SPF_x64_marke_fixup_t
{
    n32 patch_versatz;
    g32 marke_id;
    w32 kurz; // nur ein Byte Abstand
    n8 dahinter; // Bytes des Befehls hinter dem Abstand
};

// Ab dieser Stelle im langen Code (hinter einem verkürzten Sprung oder am Kopf einer ausgerichteten Schleife)
// fallen insgesamt so viele Bytes weg; negativ, wenn die Füllung davor länger ist
typedef struct SPF_x64_kürzung_t
{
    n32 ab;
    g32 gespart;
} SPF_x64_kürzung_t;

// Schleife, die in möglichst wenigen Cachezeilen liegen soll. Stellen im langen Code
typedef struct SPF_x64_ausrichtung_t
{
    n32 von;
    n32 bis;
    n32 füllung; // Bytes NOP vor `von`
} SPF_x64_ausrichtung_t;

#define SPF_X64_CACHEZEILE 64
#define SPF_X64_MARKE_OFFEN (-0x7FFFFFFF - 1) // Versatz einer Marke, die noch niemand gesetzt hat

typedef struct SPF_x64_kodierer_t SPF_x64_kodierer_t;
struct SPF_x64_kodierer_t
{
    BIS_speicher_t* speicher;
    BIS_SegmentFeld(n8) bytes;
    BIS_SegmentFeld(SPF_x64_relok_t) reloks;
    BIS_SegmentFeld(g32) marken_versätze;
    BIS_SegmentFeld(SPF_x64_marke_fixup_t) marken_fixups;
    BIS_SegmentFeld(SPF_x64_kürzung_t) kürzungen;         // der laufenden Routine
    BIS_SegmentFeld(SPF_x64_ausrichtung_t) ausrichtungen; // der laufenden Routine, nach `von` geordnet
    n32 ausrichten_höchstens; // längere Schleifen bleiben, wo sie sind; 0: eine Cachezeile
    // Für Routinen mit `#prozessor /Avx2`; alles andere bleibt bei der alten Kodierung
    w32 vex;          // Befehle auf XMM-Registern mit VEX kodieren
    w32 breit;        // solange es gilt, rechnen spf_x64_vek_…, MOVAPS, MOVUPS und XORPD auf 32 Byte (nur mit `vex`)
    w32 oben_benutzt; // vor jedem Aufruf VZEROUPPER
};

SPF_x64_ziel_e spf_x64_ziel_host(void);

SPF_x64_kodierer_t* spf_x64_kodierer_erstellen(BIS_speicher_t* speicher);
void spf_x64_kodierer_init(BIS_speicher_t* speicher, SPF_x64_kodierer_t* kod);
n32 spf_x64_kod_position(const SPF_x64_kodierer_t* kod);
void spf_x64_kod_ausrichten(SPF_x64_kodierer_t* kod, n32 ausrichtung, n8 füllbyte);

// Lokale Sprungmarken (pro Routine)
void spf_x64_kod_marken_zurücksetzen(SPF_x64_kodierer_t* kod);
g32 spf_x64_kod_marke_neu(SPF_x64_kodierer_t* kod);
void spf_x64_kod_marke_setzen(SPF_x64_kodierer_t* kod, g32 marke_id);
w32 spf_x64_kod_marken_auflösen(SPF_x64_kodierer_t* kod);
// Merkt die Schleife von `von` bis `bis` für spf_x64_kod_sprünge_kürzen vor, in der Reihenfolge des Codes. Sie
// bekommt NOPs vor den Kopf, wenn sie dadurch in weniger Cachezeilen passt (bis `ausrichten_höchstens` Bytes). Dafür
// muss der Kodierer auf einer Cachezeile beginnen
void spf_x64_kod_schleife_ausrichten(SPF_x64_kodierer_t* kod, n32 von, n32 bis);
// Vor spf_x64_kod_marken_auflösen: Sprünge zu Marken, die nah genug liegen, bekommen ihre kurze Form, und der
// Code rückt zusammen. Marken und Relokationen ziehen mit; andere gemerkte Stellen übersetzt
// spf_x64_kod_neue_stelle, bis die Marken zurückgesetzt werden (am Kopf einer Schleife: hinter die Füllung).
// Im Code der Routine darf sonst nichts ausgerichtet sein
void spf_x64_kod_sprünge_kürzen(SPF_x64_kodierer_t* kod);
n32 spf_x64_kod_neue_stelle(const SPF_x64_kodierer_t* kod, n32 alte);

// Stapel & Rahmen
void spf_x64_push(SPF_x64_kodierer_t* kod, SPF_x64_reg_e reg);
void spf_x64_pop(SPF_x64_kodierer_t* kod, SPF_x64_reg_e reg);
void spf_x64_ret(SPF_x64_kodierer_t* kod);
void spf_x64_ud2(SPF_x64_kodierer_t* kod);
void spf_x64_nop(SPF_x64_kodierer_t* kod);

// Datenbewegung (GPR)
void spf_x64_mov_rr(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src);
void spf_x64_mov_ri64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, g64 imm);
void spf_x64_mov_rm64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e basis, g32 disp);
void spf_x64_mov_mr64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e basis, g32 disp, SPF_x64_reg_e src);
void spf_x64_mov_rm32_zext(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e basis, g32 disp);
void spf_x64_movsxd_rm32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e basis, g32 disp);
void spf_x64_movzx_rm16(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e basis, g32 disp);
void spf_x64_movsx_rm16(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e basis, g32 disp);
void spf_x64_movzx_rm8(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e basis, g32 disp);
void spf_x64_movsx_rm8(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e basis, g32 disp);
void spf_x64_mov_mr32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e basis, g32 disp, SPF_x64_reg_e src);
// Atomar auf [basis]; `reg` erhält den alten Wert. `breit`: 64 statt 32 Bit
void spf_x64_xchg_mr(SPF_x64_kodierer_t* kod, w32 breit, SPF_x64_reg_e basis, SPF_x64_reg_e reg);
void spf_x64_lock_xadd_mr(SPF_x64_kodierer_t* kod, w32 breit, SPF_x64_reg_e basis, SPF_x64_reg_e reg);
// Vergleicht [basis] mit RAX, schreibt bei Gleichheit `src`; RAX erhält den alten Wert
void spf_x64_lock_cmpxchg_mr(SPF_x64_kodierer_t* kod, w32 breit, SPF_x64_reg_e basis, SPF_x64_reg_e src);
void spf_x64_mov_mr16(SPF_x64_kodierer_t* kod, SPF_x64_reg_e basis, g32 disp, SPF_x64_reg_e src);
void spf_x64_mov_mr8(SPF_x64_kodierer_t* kod, SPF_x64_reg_e basis, g32 disp, SPF_x64_reg_e src);

// Register-Erweiterung (Sign/Zero Extend)
void spf_x64_movsx_r64_r8(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src);
void spf_x64_movzx_r64_r8(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src);
void spf_x64_movsx_r64_r16(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src);
void spf_x64_movzx_r64_r16(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src);
void spf_x64_movsxd_r64_r32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src);
void spf_x64_mov_r32_r32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src);

// Adressberechnung & RIP-relativer Zugriff
void spf_x64_lea_rm(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e basis, g32 disp);
void spf_x64_lea_rip_relok(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, BIS_text_t symbol, g64 addend);

// Arithmetik & Logik (64-Bit + exakte Breiten für Überlaufprüfung)
void spf_x64_add_ri32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, g32 imm);
void spf_x64_sub_ri32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, g32 imm);
void spf_x64_add_rr_breite(SPF_x64_kodierer_t* kod, g32 breite_bits, SPF_x64_reg_e dst, SPF_x64_reg_e src);
void spf_x64_sub_rr_breite(SPF_x64_kodierer_t* kod, g32 breite_bits, SPF_x64_reg_e dst, SPF_x64_reg_e src);
void spf_x64_imul_rr_breite(SPF_x64_kodierer_t* kod, g32 breite_bits, SPF_x64_reg_e dst, SPF_x64_reg_e src);
void spf_x64_imul_r8_rax(SPF_x64_kodierer_t* kod, SPF_x64_reg_e src);
void spf_x64_imul_rax_r64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e src);
void spf_x64_mul_rax_breite(SPF_x64_kodierer_t* kod, g32 breite_bits, SPF_x64_reg_e src);
void spf_x64_cqo(SPF_x64_kodierer_t* kod);
void spf_x64_idiv_r64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e divisor);
void spf_x64_div_r64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e divisor);
void spf_x64_neg_r64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst);
void spf_x64_not_r64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst);
void spf_x64_and_rr(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src);
void spf_x64_and_ri32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, g32 imm);
void spf_x64_or_rr(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src);
void spf_x64_adc_rr(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src); // mit Übertrag
void spf_x64_sbb_rr(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src); // mit Borgen
void spf_x64_xor_rr(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src);
void spf_x64_xor_r32_r32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src);
void spf_x64_shl_r64_cl(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst);
void spf_x64_shr_r64_cl(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst);
void spf_x64_sar_r64_cl(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst);
void spf_x64_shr_r64_imm8(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, n8 imm);
void spf_x64_cmp_rr(SPF_x64_kodierer_t* kod, SPF_x64_reg_e a, SPF_x64_reg_e b);
void spf_x64_test_rr(SPF_x64_kodierer_t* kod, SPF_x64_reg_e a, SPF_x64_reg_e b);
void spf_x64_setcc_r8(SPF_x64_kodierer_t* kod, SPF_x64_bed_e bed, SPF_x64_reg_e dst);
void spf_x64_cmovcc_rr(SPF_x64_kodierer_t* kod, SPF_x64_bed_e bed, SPF_x64_reg_e dst, SPF_x64_reg_e src);
void spf_x64_null_ohne_flags(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst); // spf_x64_mov_ri64 nimmt XOR und verändert sie
// Rechnen mit Konstante; der Wert ist zugleich die Befehlserweiterung im ModRM-Byte
typedef enum SPF_x64_alu_e
{
    SPF_X64_ALU_ADD = 0,
    SPF_X64_ALU_OR  = 1,
    SPF_X64_ALU_AND = 4,
    SPF_X64_ALU_SUB = 5,
    SPF_X64_ALU_XOR = 6,
    SPF_X64_ALU_CMP = 7,
} SPF_x64_alu_e;
void spf_x64_alu_ri32(SPF_x64_kodierer_t* kod, w32 breit, SPF_x64_alu_e op, SPF_x64_reg_e dst, g32 imm);
void spf_x64_cmp_rm64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e a, SPF_x64_reg_e basis, g32 disp);
void spf_x64_imul_rri32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e src, g32 imm);
void spf_x64_shl_r64_imm8(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, n8 imm);
void spf_x64_sar_r64_imm8(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, n8 imm);
void spf_x64_div_r32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e divisor);
void spf_x64_mov_mi32(SPF_x64_kodierer_t* kod, w32 breit, SPF_x64_reg_e basis, g32 disp, g32 imm);
// dst = basis + index * skala + disp; skala 1, 2, 4 oder 8, index nie RSP
void spf_x64_lea_rmi(
    SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_reg_e basis, SPF_x64_reg_e index, g32 skala, g32 disp);

// basis + index * skala + disp; ohne Index ist er SPF_X64_REG_KEIN
typedef struct SPF_x64_adresse_t
{
    SPF_x64_reg_e basis;
    SPF_x64_reg_e index; // nie RSP
    g32 skala;           // 1, 2, 4 oder 8
    g32 disp;
} SPF_x64_adresse_t;

// Befehle mit Speicheroperand; schmale Werte werden beim Laden auf 64 Bit erweitert (Z: Nullen, S: Vorzeichen)
typedef enum SPF_x64_mem_e
{
    SPF_X64_MEM_LADEN_Z8,
    SPF_X64_MEM_LADEN_S8,
    SPF_X64_MEM_LADEN_Z16,
    SPF_X64_MEM_LADEN_S16,
    SPF_X64_MEM_LADEN_Z32,
    SPF_X64_MEM_LADEN_S32,
    SPF_X64_MEM_LADEN_64,
    SPF_X64_MEM_SPEICHERN_8,
    SPF_X64_MEM_SPEICHERN_16,
    SPF_X64_MEM_SPEICHERN_32,
    SPF_X64_MEM_SPEICHERN_64,
    SPF_X64_MEM_LEA,
    SPF_X64_MEM_MOVSS_LADEN, // ab hier ist das Register ein XMM
    SPF_X64_MEM_MOVSS_SPEICHERN,
    SPF_X64_MEM_MOVSD_LADEN,
    SPF_X64_MEM_MOVSD_SPEICHERN,
    SPF_X64_MEM_MOVUPS_LADEN,
    SPF_X64_MEM_MOVUPS_SPEICHERN,
    SPF_X64_MEM_VMOVUPS_LADEN, // 32 Byte, nur mit VEX
    SPF_X64_MEM_VMOVUPS_SPEICHERN,
    SPF_X64_MEM_ANZAHL,
} SPF_x64_mem_e;
void spf_x64_mem(SPF_x64_kodierer_t* kod, SPF_x64_mem_e befehl, g32 reg, SPF_x64_adresse_t adr);
// Konstante speichern; bei 64 Bit wird `imm` mit Vorzeichen erweitert
void spf_x64_mem_imm(SPF_x64_kodierer_t* kod, g32 breite_bits, SPF_x64_adresse_t adr, g32 imm);
// Vergleicht das Byte an `adr` mit 0
void spf_x64_cmp_mem8_null(SPF_x64_kodierer_t* kod, SPF_x64_adresse_t adr);

// dst = dst op src; `breit`: 64 statt 32 Bit
void spf_x64_alu_rr(SPF_x64_kodierer_t* kod, w32 breit, SPF_x64_alu_e op, SPF_x64_reg_e dst, SPF_x64_reg_e src);
void spf_x64_alu_rm(
    SPF_x64_kodierer_t* kod, w32 breit, SPF_x64_alu_e op, SPF_x64_reg_e dst, SPF_x64_reg_e basis, g32 disp);
void spf_x64_imul_rri(SPF_x64_kodierer_t* kod, w32 breit, SPF_x64_reg_e dst, SPF_x64_reg_e src, g32 imm);
void spf_x64_cdq(SPF_x64_kodierer_t* kod);
void spf_x64_idiv_r32(SPF_x64_kodierer_t* kod, SPF_x64_reg_e divisor);

// Skalare SSE2-Befehle: a = a op b, b in einem Register, im Speicher oder in den Festdaten. SD rechnet in
// double, SS in float. Der Wert ist das Pflichtpräfix (0: keins), gefolgt vom Befehlsbyte nach 0F
typedef enum SPF_x64_sse_e
{
    SPF_X64_SSE_SQRTSD  = 0xF251,
    SPF_X64_SSE_ADDSD   = 0xF258,
    SPF_X64_SSE_MULSD   = 0xF259,
    SPF_X64_SSE_SUBSD   = 0xF25C,
    SPF_X64_SSE_DIVSD   = 0xF25E,
    SPF_X64_SSE_UCOMISD = 0x662E,
    SPF_X64_SSE_SQRTSS  = 0xF351,
    SPF_X64_SSE_ADDSS   = 0xF358,
    SPF_X64_SSE_MULSS   = 0xF359,
    SPF_X64_SSE_SUBSS   = 0xF35C,
    SPF_X64_SSE_DIVSS   = 0xF35E,
    SPF_X64_SSE_UCOMISS = 0x002E,
} SPF_x64_sse_e;
void spf_x64_sse_xx(SPF_x64_kodierer_t* kod, SPF_x64_sse_e op, SPF_x64_xmm_e a, SPF_x64_xmm_e b);
void spf_x64_sse_xm(SPF_x64_kodierer_t* kod, SPF_x64_sse_e op, SPF_x64_xmm_e a, SPF_x64_reg_e basis, g32 disp);
void spf_x64_sse_x_rip_relok(SPF_x64_kodierer_t* kod, SPF_x64_sse_e op, SPF_x64_xmm_e a, BIS_text_t symbol, g64 addend);

// Befehle auf alle 16 Byte eines XMM-Registers (Bündel) und was dafür zwischen XMM und GPR kopiert.
// Pflichtpräfix (0: keins), Tafel (0: 0F, 1: 0F 38, 2: 0F 3A) und Befehlsbyte; SPF_X64_VEK_BREIT verlangt REX.W
#define SPF_X64_VEK_BREIT 0x01000000U
typedef enum SPF_x64_vek_e
{
    SPF_X64_VEK_MOVUPS     = 0x000010, // lädt, egal wie ausgerichtet
    SPF_X64_VEK_ADDPS      = 0x000058,
    SPF_X64_VEK_MULPS      = 0x000059,
    SPF_X64_VEK_SUBPS      = 0x00005C,
    SPF_X64_VEK_MINPS      = 0x00005D,
    SPF_X64_VEK_DIVPS      = 0x00005E,
    SPF_X64_VEK_MAXPS      = 0x00005F,
    SPF_X64_VEK_SQRTPS     = 0x000051,
    SPF_X64_VEK_CMPPS      = 0x0000C2, // imm: 0 gleich, 1 kleiner, 2 kleiner gleich, 4 ungleich oder NaN
    SPF_X64_VEK_ADDPD      = 0x660058,
    SPF_X64_VEK_MULPD      = 0x660059,
    SPF_X64_VEK_SUBPD      = 0x66005C,
    SPF_X64_VEK_MINPD      = 0x66005D,
    SPF_X64_VEK_DIVPD      = 0x66005E,
    SPF_X64_VEK_MAXPD      = 0x66005F,
    SPF_X64_VEK_SQRTPD     = 0x660051,
    SPF_X64_VEK_CMPPD      = 0x6600C2,
    SPF_X64_VEK_ROUNDPS    = 0x660208, // imm: 9 ab, 10 auf, 11 zur Null
    SPF_X64_VEK_ROUNDPD    = 0x660209,
    SPF_X64_VEK_CVTDQ2PS   = 0x00005B,
    SPF_X64_VEK_CVTTPS2DQ  = 0xF3005B,
    SPF_X64_VEK_CVTPS2PD   = 0x00005A,
    SPF_X64_VEK_CVTPD2PS   = 0x66005A,

    SPF_X64_VEK_PADDB      = 0x6600FC,
    SPF_X64_VEK_PADDW      = 0x6600FD,
    SPF_X64_VEK_PADDD      = 0x6600FE,
    SPF_X64_VEK_PADDQ      = 0x6600D4,
    SPF_X64_VEK_PSUBB      = 0x6600F8,
    SPF_X64_VEK_PSUBW      = 0x6600F9,
    SPF_X64_VEK_PSUBD      = 0x6600FA,
    SPF_X64_VEK_PSUBQ      = 0x6600FB,
    SPF_X64_VEK_PADDSB     = 0x6600EC,
    SPF_X64_VEK_PADDSW     = 0x6600ED,
    SPF_X64_VEK_PADDUSB    = 0x6600DC,
    SPF_X64_VEK_PADDUSW    = 0x6600DD,
    SPF_X64_VEK_PSUBSB     = 0x6600E8,
    SPF_X64_VEK_PSUBSW     = 0x6600E9,
    SPF_X64_VEK_PSUBUSB    = 0x6600D8,
    SPF_X64_VEK_PSUBUSW    = 0x6600D9,
    SPF_X64_VEK_PMULLW     = 0x6600D5,
    SPF_X64_VEK_PMULLD     = 0x660140,
    SPF_X64_VEK_PMULHW     = 0x6600E5,
    SPF_X64_VEK_PMULHUW    = 0x6600E4,
    SPF_X64_VEK_PMULUDQ    = 0x6600F4,
    SPF_X64_VEK_PMULDQ     = 0x660128,
    SPF_X64_VEK_PMADDWD    = 0x6600F5,
    SPF_X64_VEK_PAVGB      = 0x6600E0,
    SPF_X64_VEK_PAVGW      = 0x6600E3,
    SPF_X64_VEK_PABSB      = 0x66011C,
    SPF_X64_VEK_PABSW      = 0x66011D,
    SPF_X64_VEK_PABSD      = 0x66011E,
    SPF_X64_VEK_PMINSB     = 0x660138,
    SPF_X64_VEK_PMINSW     = 0x6600EA,
    SPF_X64_VEK_PMINSD     = 0x660139,
    SPF_X64_VEK_PMINUB     = 0x6600DA,
    SPF_X64_VEK_PMINUW     = 0x66013A,
    SPF_X64_VEK_PMINUD     = 0x66013B,
    SPF_X64_VEK_PMAXSB     = 0x66013C,
    SPF_X64_VEK_PMAXSW     = 0x6600EE,
    SPF_X64_VEK_PMAXSD     = 0x66013D,
    SPF_X64_VEK_PMAXUB     = 0x6600DE,
    SPF_X64_VEK_PMAXUW     = 0x66013E,
    SPF_X64_VEK_PMAXUD     = 0x66013F,

    SPF_X64_VEK_PCMPEQB    = 0x660074,
    SPF_X64_VEK_PCMPEQW    = 0x660075,
    SPF_X64_VEK_PCMPEQD    = 0x660076,
    SPF_X64_VEK_PCMPEQQ    = 0x660129,
    SPF_X64_VEK_PCMPGTB    = 0x660064,
    SPF_X64_VEK_PCMPGTW    = 0x660065,
    SPF_X64_VEK_PCMPGTD    = 0x660066,
    SPF_X64_VEK_PCMPGTQ    = 0x660137,
    SPF_X64_VEK_PTEST      = 0x660117,
    SPF_X64_VEK_PAND       = 0x6600DB,
    SPF_X64_VEK_PANDN      = 0x6600DF, // a = ¬a ∧ b
    SPF_X64_VEK_POR        = 0x6600EB,
    SPF_X64_VEK_PXOR       = 0x6600EF,
    SPF_X64_VEK_PBLENDVB   = 0x660110, // Maske in XMM0: wo das oberste Bit eines Bytes steht, gilt b
    SPF_X64_VEK_BLENDVPD   = 0x660115,

    SPF_X64_VEK_PSLLW      = 0x6600F1, // Weite in den unteren 64 Bit von b
    SPF_X64_VEK_PSLLD      = 0x6600F2,
    SPF_X64_VEK_PSLLQ      = 0x6600F3,
    SPF_X64_VEK_PSRLW      = 0x6600D1,
    SPF_X64_VEK_PSRLD      = 0x6600D2,
    SPF_X64_VEK_PSRLQ      = 0x6600D3,
    SPF_X64_VEK_PSRAW      = 0x6600E1,
    SPF_X64_VEK_PSRAD      = 0x6600E2,
    SPF_X64_VEK_SCHIEBEN_W = 0x660071, // Weite in imm; reg wählt: 2 rechts, 4 rechts mit Vorzeichen, 6 links
    SPF_X64_VEK_SCHIEBEN_D = 0x660072,
    SPF_X64_VEK_SCHIEBEN_Q = 0x660073, // auch 3 rechts und 7 links um Bytes, über alle 16 hinweg

    SPF_X64_VEK_PSHUFB     = 0x660100,
    SPF_X64_VEK_PSHUFD     = 0x660070,
    SPF_X64_VEK_PSHUFLW    = 0xF20070,
    SPF_X64_VEK_PUNPCKLBW  = 0x660060,
    SPF_X64_VEK_PUNPCKLWD  = 0x660061,
    SPF_X64_VEK_PUNPCKLDQ  = 0x660062,
    SPF_X64_VEK_PUNPCKLQDQ = 0x66006C,
    SPF_X64_VEK_PUNPCKHBW  = 0x660068,
    SPF_X64_VEK_PUNPCKHWD  = 0x660069,
    SPF_X64_VEK_PUNPCKHDQ  = 0x66006A,
    SPF_X64_VEK_PUNPCKHQDQ = 0x66006D,
    SPF_X64_VEK_PACKSSWB   = 0x660063,
    SPF_X64_VEK_PACKUSWB   = 0x660067,
    SPF_X64_VEK_PACKSSDW   = 0x66006B,
    SPF_X64_VEK_PACKUSDW   = 0x66012B,
    SPF_X64_VEK_PMOVSXBW   = 0x660120,
    SPF_X64_VEK_PMOVSXWD   = 0x660123,
    SPF_X64_VEK_PMOVSXDQ   = 0x660125,
    SPF_X64_VEK_PMOVZXBW   = 0x660130,
    SPF_X64_VEK_PMOVZXWD   = 0x660133,
    SPF_X64_VEK_PMOVZXDQ   = 0x660135,
    SPF_X64_VEK_INSERTPS   = 0x660221, // imm: Zielbahn << 4
    SPF_X64_VEK_MOVSD      = 0xF20010, // nur die untere Hälfte

    // reg ist das XMM, rm das GPR
    SPF_X64_VEK_MOVD       = 0x66006E,
    SPF_X64_VEK_PINSRB     = 0x660220,
    SPF_X64_VEK_PINSRW     = 0x6600C4,
    SPF_X64_VEK_PINSRD     = 0x660222,
    SPF_X64_VEK_PINSRQ     = 0x660222 | SPF_X64_VEK_BREIT,
    SPF_X64_VEK_PEXTRB     = 0x660214,
    SPF_X64_VEK_PEXTRD     = 0x660216,
    SPF_X64_VEK_PEXTRQ     = 0x660216 | SPF_X64_VEK_BREIT,
    SPF_X64_VEK_MOVD_GPR   = 0x66007E,
    // reg ist das GPR, rm das XMM
    SPF_X64_VEK_PEXTRW     = 0x6600C5,
    SPF_X64_VEK_PMOVMSKB   = 0x6600D7,
    SPF_X64_VEK_MOVMSKPS   = 0x000050,
    SPF_X64_VEK_MOVMSKPD   = 0x660050,
    // beide GPR, 32 Bit
    SPF_X64_VEK_POPCNT     = 0xF300B8,
    SPF_X64_VEK_BSF        = 0x0000BC,
    SPF_X64_VEK_BSF_64     = 0x0000BC | SPF_X64_VEK_BREIT,

    // Nur mit VEX
    SPF_X64_VEK_VBROADCASTSS = 0x660118, // die unterste Bahn von b überallhin
    SPF_X64_VEK_VBROADCASTSD = 0x660119,
    SPF_X64_VEK_VPBROADCASTB = 0x660178,
    SPF_X64_VEK_VPBROADCASTW = 0x660179,
    SPF_X64_VEK_VPBROADCASTD = 0x660158,
    SPF_X64_VEK_VPBROADCASTQ = 0x660159,
    SPF_X64_VEK_VPBLENDD     = 0x660202, // imm: welche 32-Bit-Bahnen aus b kommen
    SPF_X64_VEK_VPERMQ       = 0x660200 | SPF_X64_VEK_BREIT, // imm: je 2 Bit die Stelle
    SPF_X64_VEK_VPERM2I128   = 0x660246, // imm: 0x20 beide unteren Hälften, 0x31 beide oberen
    SPF_X64_VEK_VINSERTI128  = 0x660238, // imm 1: b (16 Byte) wird die obere Hälfte
    SPF_X64_VEK_VEXTRACTI128 = 0x660239, // imm 1: reg ist die Quelle, rm bekommt ihre obere Hälfte
} SPF_x64_vek_e;
// `imm` -1: der Befehl hat keins. Ein Operand im Speicher muss auf 16 Byte ausgerichtet sein
void spf_x64_vek_rr(SPF_x64_kodierer_t* kod, SPF_x64_vek_e op, g32 reg, g32 rm, g32 imm);
void spf_x64_vek_rm(SPF_x64_kodierer_t* kod, SPF_x64_vek_e op, g32 reg, SPF_x64_reg_e basis, g32 disp, g32 imm);
void spf_x64_vek_rip_relok(
    SPF_x64_kodierer_t* kod, SPF_x64_vek_e op, g32 reg, BIS_text_t symbol, g64 addend, g32 imm);
// Operand sind die Festdaten an einer Marke derselben Routine
void spf_x64_vek_marke(SPF_x64_kodierer_t* kod, SPF_x64_vek_e op, g32 reg, g32 marke_id, g32 imm);
// Füllt mit INT3 auf eine durch 16 teilbare Stelle auf und legt dort 16 Byte ab
void spf_x64_kod_festdaten(SPF_x64_kodierer_t* kod, n64 unten, n64 oben, g32 marke_id);

void spf_x64_bts_r64_imm8(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, n8 bit); // setzt das Bit
void spf_x64_vzeroupper(SPF_x64_kodierer_t* kod); // nullt die oberen Hälften aller YMM-Register

// Kontrollfluss & Aufrufe
void spf_x64_jmp_marke(SPF_x64_kodierer_t* kod, g32 marke_id);
void spf_x64_jcc_marke(SPF_x64_kodierer_t* kod, SPF_x64_bed_e bed, g32 marke_id);
void spf_x64_call_relok(SPF_x64_kodierer_t* kod, BIS_text_t symbol);

// Fadenlokale Variable aus 32-Bit-Zahlen: Nach dem Holen ihrer Stelle lässt sie sich setzen und mit 0 vergleichen. Überschreibt
// R10 und `hilf` (Win64) und hält nur bis zum nächsten Aufruf, denn danach läuft eine Faser vielleicht auf einem anderen Faden
void spf_x64_fadenlokal_holen(SPF_x64_kodierer_t* kod, SPF_x64_ziel_e ziel, BIS_text_t symbol);
void spf_x64_fadenlokal_setzen(SPF_x64_kodierer_t* kod, SPF_x64_ziel_e ziel, g32 versatz, g32 imm);
void spf_x64_fadenlokal_cmp_null(SPF_x64_kodierer_t* kod, SPF_x64_ziel_e ziel, g32 versatz);
void spf_x64_call_r64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e ziel_reg);
void spf_x64_jmp_r64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e ziel_reg);
void spf_x64_jmp_m64(SPF_x64_kodierer_t* kod, SPF_x64_reg_e basis, g32 disp);
// Adresse einer Marke derselben Routine (RIP-relativ)
void spf_x64_lea_marke(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, g32 marke_id);
// Sprung zu einer festen Stelle vor diesem Code: `ziel` ist ihr Abstand vom Anfang des Kodierers, also negativ
void spf_x64_jmp_stelle(SPF_x64_kodierer_t* kod, g64 ziel);

// SSE2 Gleitkomma (d64 / d32)
void spf_x64_movsd_xx(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_xmm_e src);
void spf_x64_movsd_xm(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_reg_e basis, g32 disp);
void spf_x64_movsd_mx(SPF_x64_kodierer_t* kod, SPF_x64_reg_e basis, g32 disp, SPF_x64_xmm_e src);
void spf_x64_movsd_x_rip_relok(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, BIS_text_t symbol, g64 addend);
void spf_x64_movss_xm(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_reg_e basis, g32 disp);
void spf_x64_movss_mx(SPF_x64_kodierer_t* kod, SPF_x64_reg_e basis, g32 disp, SPF_x64_xmm_e src);
void spf_x64_cvtss2sd(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_xmm_e src);
void spf_x64_cvtsd2ss(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_xmm_e src);
void spf_x64_addsd(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_xmm_e src);
void spf_x64_subsd(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_xmm_e src);
void spf_x64_mulsd(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_xmm_e src);
void spf_x64_divsd(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_xmm_e src);
void spf_x64_ucomisd(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e a, SPF_x64_xmm_e b);
void spf_x64_xorpd(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_xmm_e src);
void spf_x64_movq_xr(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_reg_e src);
void spf_x64_movq_rx(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_xmm_e src);
void spf_x64_cvtsi2sd_xr(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_reg_e src);
void spf_x64_movaps_xx(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_xmm_e src);
void spf_x64_movups_xm(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_reg_e basis, g32 disp);
void spf_x64_movups_mx(SPF_x64_kodierer_t* kod, SPF_x64_reg_e basis, g32 disp, SPF_x64_xmm_e src);
void spf_x64_sqrtsd(SPF_x64_kodierer_t* kod, SPF_x64_xmm_e dst, SPF_x64_xmm_e src);
void spf_x64_cvttsd2si_rx(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_xmm_e src);
void spf_x64_cvttss2si_rx(SPF_x64_kodierer_t* kod, SPF_x64_reg_e dst, SPF_x64_xmm_e src);

#endif
