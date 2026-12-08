// Prüfungen für reservierte Namen (sss-n7u). Nutzt die Hilfen aus x64_ und fremd_prüfungen.c.
#include "namen_prüfungen.h"

static void
namen_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Namen_Prüfer* prüfer,
    BIS_text_t name,
    Namen_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

Namen_Prüfer
namen_prüfer(void)
{
    Namen_Prüfer erg = {0};
    return erg;
}

void
namen_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Namen_Prüfer* prüfer, FILE* ausgabe)
{
    namen_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Reservierte Namen & '@'-Form"), namen_prüfer_reserviert_prüfen, ausgabe);
}

Prüfung_Ergebnis
namen_prüfer_reserviert_prüfen(SPF_schöpfer_t* schöpfer, Namen_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

    static const char* const fälle[] = {
        "R || () { nichts | G32 = 5. }",
        "R || () { wahr |= 5. }",
        "unwahr | G32 = 5.",
        "R || (nichts | G32) { }",
        "S || schablone { undefiniert | G32. }",
        "nichts || () { }",
        "Z || () -> (G32; G32) { ergo 1; 2. }\nR || () { a; nichts |= Z(). }",
        "R || () { für wahr | 0..2 { } }",
        "R || () { weiche 3 { nichts => { } } }",
        "R || () { weiche 3 { x als unwahr => { } sonst => { } } }",
        "V || variante { A | { x | G32. }. }\nR || (v | V) { weiche v { /A { /nichts } => { } } }",
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, fälle[i], "ist reserviert"), "Reservierter Name nicht gemeldet");
    }
    TEST_ANNAHME(qs_fremd_meldet(bs, "R || () -> G32 { ergo @nichts. }", "Unbekannter Bezeichner"),
        "'@nichts' ohne Deklaration muss unbekannt sein");

    // Mit '@' ist der Name erlaubt; das Wort ohne '@' bleibt das Literal
    const char* escape =
        "S || schablone { @nichts | G32. }\n"
        "F || (@wahr | G32; @unwahr | G32) -> G32 { ergo @wahr + @unwahr. }\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "  @nichts | G32 = 5.\n"
        "  annahme(@nichts == 5).\n"
        "  annahme(F(2; 3) == 5).\n"
        "  @wahr | Bool = unwahr.\n"
        "  annahme(¬@wahr ∧ wahr).\n"
        "  s | S. s/@nichts = 7.\n"
        "  annahme(s/@nichts == 7).\n"
        "  ergo 0.\n"
        "}\n";
    SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
        &sp, bs, bis_text("e/qs_namen.sss"), bis_text((char*)escape), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
    TEST_ANNAHME(modul != NULL, "IR fehlt");
    SPF_diagnostik_t* diag = spf_diagnostik(&sp);
    SPF_backend_t backend = spf_vm_backend();
    void* art = backend.Übersetzen(&sp, modul, diag);
    TEST_ANNAHME(art != NULL, "VM-Übersetzung");
    SPF_backend_optionen_t opt = {0};
    SPF_backend_ergebnis_t erg = backend.Ausführen(&sp, art, bis_text("Ausführen"), opt);
    TEST_ANNAHME(erg.erfolgreich, "VM-Ausführung");

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}
