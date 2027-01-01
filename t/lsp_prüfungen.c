#include "lsp_prüfungen.h"
#include "spf/dokumentation.h"

#include <stdio.h>
#include <string.h>

#include "spf/schlüsselwörter.h"
#include "spf/syntax.h"

LSP_Prüfer
lsp_prüfer(void)
{
    LSP_Prüfer erg = {0};
    return erg;
}

void
lsp_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    LSP_Prüfer* prüfer,
    BIS_text_t name,
    LSP_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

void
lsp_prüfer_alle_prüfungen_ausführen(
    SPF_schöpfer_t* schöpfer,
    LSP_Prüfer* prüfer,
    FILE* ausgabe)
{
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("LSP Lebenszyklus (initialize/shutdown/exit) & URI-Konvertierung"),
        lsp_prüfer_lebenszyklus_und_uri_prüfen, ausgabe);
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("LSP In-Memory-Overlay (didOpen/didChange/didSave/didClose) & publishDiagnostics"),
        lsp_prüfer_overlay_und_diagnosen_prüfen, ausgabe);
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("LSP hover & documentSymbol (Schablone, Variante, Routine, Feld)"),
        lsp_prüfer_hover_und_document_symbol_prüfen, ausgabe);
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("LSP definition inkl. #import/#lade & Live-Overlay-Änderungen"),
        lsp_prüfer_definition_inkl_import_und_lade_prüfen, ausgabe);
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("LSP completion (Schablone/, Modul/, #Direktiven, Schlüsselwörter)"),
        lsp_prüfer_completion_kontext_prüfen, ausgabe);
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("LSP #! Comptime-Sandbox (Fuel-Limit 10.000 & keine stdout-Ausgabe)"),
        lsp_prüfer_comptime_sandbox_fuel_prüfen, ausgabe);
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("LSP Namensverzeichnis (Überdeckung, Mitglieder, Vertragsgruppe, Abdeckung)"),
        lsp_prüfer_namensverzeichnis_prüfen, ausgabe);
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("LSP references (Arbeitsordner, #lade-Zusammenhang, Vertragsgruppe, versteckte Ordner)"),
        lsp_prüfer_referenzen_prüfen, ausgabe);
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("LSP rename (Vorschau, Konflikte, Bibliothek, C-Namen, unsichere Stellen)"),
        lsp_prüfer_umbenennen_prüfen, ausgabe);
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("LSP semanticTokens/full (Arten, Merkmale, UTF-16-Positionen)"),
        lsp_prüfer_hervorhebung_prüfen, ausgabe);
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("LSP codeAction (Zweige, .., ähnliche Namen, #lade; danach fehlerfrei)"),
        lsp_prüfer_korrekturen_prüfen, ausgabe);
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("LSP codeAction Umbauten (Ausdruck herausziehen, Variable einsetzen; nur wenn gleichwertig)"),
        lsp_prüfer_umbauten_prüfen, ausgabe);
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("LSP generische Typen mit #wenn (Felder und Einträge in beiden Zweigen, kein Absturz)"),
        lsp_prüfer_generik_wenn_prüfen, ausgabe);
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("LSP Dokumentationskommentare (Zuordnung, Block, Hover, Completion, Modul)"),
        lsp_prüfer_dokumentation_prüfen, ausgabe);
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("LSP inaktive #wenn-Zweige ausgrauen (Ketten, Schachtelung, Generik, #lade, Fehler)"),
        lsp_prüfer_inaktive_wenn_zweige_prüfen, ausgabe);
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("LSP mit-Block (Hover, Definition, Completion, Referenzen & Diagnose)"),
        lsp_prüfer_mit_block_prüfen, ausgabe);
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("LSP #einbetten (Standard-Asset, In-Memory-Overlay, Hover & fehlende Datei)"),
        lsp_prüfer_einbetten_prüfen, ausgabe);
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("LSP Modulparameter (Definition, Hover, Completion, Abdeckung)"),
        lsp_prüfer_modulparameter_prüfen, ausgabe);
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("LSP Vereinigung (Hover, DocumentSymbol, Completion & Diagnose)"),
        lsp_prüfer_vereinigung_prüfen, ausgabe);
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer,
        bis_text("LSP Typkonstanten (Completion & Hover für Zahltypen und impl-Konstanten)"),
        lsp_prüfer_typkonstanten_prüfen, ausgabe);
    lsp_prüfer_prüfung_ausführen(
        schöpfer, prüfer, bis_text("LSP Kreise globaler Variablen über Routinen (E0025)"),
        lsp_prüfer_globale_kreise_prüfen, ausgabe);
}

// Hilfsfunktion: extrahiert den JSON-Körper aus einem Content-Length-Frame
static BIS_json_wert_t*
qs_lsp_frame_parsen(BIS_speicher_t* sp, BIS_text_t roh)
{
    if (roh.daten == NULL || roh.größe <= 0)
    {
        return NULL;
    }

    const char* trenner = strstr(roh.daten, "\r\n\r\n");
    if (trenner == NULL)
    {
        return NULL;
    }

    const char* body = trenner + 4;
    g64 rest = roh.größe - (g64)(body - roh.daten);
    if (rest <= 0)
    {
        return NULL;
    }

    BIS_text_t body_t = { .daten = (char*)body, .größe = rest, .länge = 0 };
    w32 ok = false;
    return bis_json_parsen(sp, body_t, &ok);
}

static BIS_json_wert_t*
qs_lsp_senden(
    BIS_speicher_t* sp,
    SPF_lsp_server_t* server,
    const char* json_nachricht)
{
    BIS_json_schreiber_t ausgabe;
    bis_json_schreiber_init(&ausgabe, server->bs);
    spf_lsp_nachricht_verarbeiten(server, bis_text((char*)json_nachricht), &ausgabe);
    BIS_json_wert_t* erg = qs_lsp_frame_parsen(sp, bis_json_schreiber_text(&ausgabe));
    bis_json_schreiber_zerstören(&ausgabe);
    return erg;
}

static w32
qs_text_enthält(BIS_text_t heuhaufen, const char* nadel)
{
    if (heuhaufen.daten == NULL || nadel == NULL) return false;
    return strstr(heuhaufen.daten, nadel) != NULL;
}

Prüfung_Ergebnis
lsp_prüfer_lebenszyklus_und_uri_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    // 1. URI <-> Pfad Konvertierung (Windows, POSIX, Prozent-Encoding mit Umlaut)
    char pfad[512];
    TEST_ANNAHME(
        spf_lsp_uri_zu_pfad(bis_text("file:///C:/Entwicklung/pr%C3%BCfung%201.sss"), pfad, (g64)sizeof(pfad), NULL),
        "Windows-URI-Dekodierung fehlgeschlagen");
    TEST_ANNAHME(strcmp(pfad, "C:/Entwicklung/prüfung 1.sss") == 0, "Dekodierter Windows-Pfad falsch");

    char uri[512];
    TEST_ANNAHME(
        spf_lsp_pfad_zu_uri(bis_text("C:/Entwicklung/prüfung 1.sss"), uri, (g64)sizeof(uri), NULL),
        "Windows-URI-Enkodierung fehlgeschlagen");
    TEST_ANNAHME(strcmp(uri, "file:///C:/Entwicklung/pr%C3%BCfung%201.sss") == 0, "Enkodierte Windows-URI falsch");

    TEST_ANNAHME(
        spf_lsp_uri_zu_pfad(bis_text("file:///tmp/test.sss"), pfad, (g64)sizeof(pfad), NULL),
        "POSIX-URI-Dekodierung fehlgeschlagen");
    TEST_ANNAHME(strcmp(pfad, "/tmp/test.sss") == 0, "Dekodierter POSIX-Pfad falsch");

    // 2. LSP-Lebenszyklus: initialize -> initialized -> unbekannte Methode -> shutdown -> exit
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 2);

    BIS_json_wert_t* init_res = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"capabilities\":{}}}");
    TEST_ANNAHME_IST_NICHT_NULL(init_res, "initialize muss Antwort liefern");
    TEST_ANNAHME(server.initialisiert, "Server muss initialisiert sein");

    BIS_json_wert_t* caps = bis_json_objekt_feld(bis_json_objekt_feld(init_res, "result"), "capabilities");
    TEST_ANNAHME(bis_json_bool_wert(bis_json_objekt_feld(caps, "hoverProvider"), false), "hoverProvider fehlt");
    TEST_ANNAHME(bis_json_bool_wert(bis_json_objekt_feld(caps, "definitionProvider"), false), "definitionProvider fehlt");
    TEST_ANNAHME(bis_json_bool_wert(bis_json_objekt_feld(caps, "documentSymbolProvider"), false), "documentSymbolProvider fehlt");

    // Unbekannte Methode mit id -> -32601
    BIS_json_wert_t* unb = qs_lsp_senden(&sp, &server, "{\"jsonrpc\":\"2.0\",\"id\":99,\"method\":\"unbekannt/x\"}");
    TEST_ANNAHME_GL_G32(-32601, bis_json_ganz_wert(bis_json_objekt_feld(bis_json_objekt_feld(unb, "error"), "code"), 0), "MethodNotFound -32601 erwartet");

    // Defektes JSON -> -32700 ohne Absturz
    BIS_json_wert_t* err_json = qs_lsp_senden(&sp, &server, "{ungültig");
    TEST_ANNAHME_GL_G32(-32700, bis_json_ganz_wert(bis_json_objekt_feld(bis_json_objekt_feld(err_json, "error"), "code"), 0), "ParseError -32700 erwartet");

    // shutdown -> exit
    BIS_json_wert_t* shut = qs_lsp_senden(&sp, &server, "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"shutdown\"}");
    TEST_ANNAHME_IST_NICHT_NULL(shut, "shutdown muss Antwort liefern");
    TEST_ANNAHME(server.heruntergefahren, "heruntergefahren muss true sein");

    qs_lsp_senden(&sp, &server, "{\"jsonrpc\":\"2.0\",\"method\":\"exit\"}");
    TEST_ANNAHME(server.beenden, "exit muss Server beenden");
    TEST_ANNAHME_GL_G32(0, server.exit_code, "exit nach shutdown muss Code 0 liefern");

    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
lsp_prüfer_overlay_und_diagnosen_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 1);

    // 1. didOpen mit fehlerfreiem Dokument -> 0 Diagnosen
    BIS_json_wert_t* d1 = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\",\"params\":{\"textDocument\":{"
        "\"uri\":\"file:///tmp/demo.sss\",\"languageId\":\"sss\",\"version\":1,"
        "\"text\":\"Ausführen || () -> G32 { x | G32 = 10. ergo x. }\"}}}");
    TEST_ANNAHME_IST_NICHT_NULL(d1, "didOpen muss publishDiagnostics senden");
    TEST_ANNAHME(
        bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(d1, "method")), bis_text("textDocument/publishDiagnostics")),
        "Methode muss publishDiagnostics sein");
    BIS_json_wert_t* diags1 = bis_json_objekt_feld(bis_json_objekt_feld(d1, "params"), "diagnostics");
    TEST_ANNAHME_GL_G32(0, bis_json_feld_anzahl(diags1), "Fehlerfreies Dokument darf 0 Diagnosen haben");

    // 2. didChange (Volltext) mit Typfehler -> >= 1 Diagnose
    BIS_json_wert_t* d2 = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didChange\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///tmp/demo.sss\",\"version\":2},"
        "\"contentChanges\":[{\"text\":\"Ausführen || () -> G32 { x | G32 = \\\"text\\\". ergo x. }\"}]}}");
    BIS_json_wert_t* diags2 = bis_json_objekt_feld(bis_json_objekt_feld(d2, "params"), "diagnostics");
    TEST_ANNAHME(bis_json_feld_anzahl(diags2) >= 1, "Typfehler muss mindestens eine Diagnose erzeugen");

    // 3. didChange (inkrementeller Bereich): "\"text\"" (Spalte 35..41) durch "42" ersetzen -> 0 Diagnosen
    BIS_json_wert_t* d3 = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didChange\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///tmp/demo.sss\",\"version\":3},"
        "\"contentChanges\":[{\"range\":{\"start\":{\"line\":0,\"character\":35},\"end\":{\"line\":0,\"character\":41}},\"text\":\"42\"}]}}");
    BIS_json_wert_t* diags3 = bis_json_objekt_feld(bis_json_objekt_feld(d3, "params"), "diagnostics");
    TEST_ANNAHME_GL_G32(0, bis_json_feld_anzahl(diags3), "Inkrementelle Korrektur muss Diagnosen wieder auf 0 bringen");

    // 4. didSave & didClose
    BIS_json_wert_t* d4 = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didSave\",\"params\":{\"textDocument\":{\"uri\":\"file:///tmp/demo.sss\"}}}");
    TEST_ANNAHME_IST_NICHT_NULL(d4, "didSave muss Diagnosen aktualisieren");

    BIS_json_wert_t* d5 = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didClose\",\"params\":{\"textDocument\":{\"uri\":\"file:///tmp/demo.sss\"}}}");
    TEST_ANNAHME_GL_G32(0, bis_json_feld_anzahl(bis_json_objekt_feld(bis_json_objekt_feld(d5, "params"), "diagnostics")), "didClose muss Diagnosen leeren");
    TEST_ANNAHME(spf_lsp_dokument_suchen_uri(&server, bis_text("file:///tmp/demo.sss")) == NULL, "Geschlossenes Dokument muss entfernt sein");

    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
lsp_prüfer_hover_und_document_symbol_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 1);

    // Zeile 0: Punkt || schablone { x | g32. y | g32. }
    // Zeile 1: Farbe || variante { Rot. Grün. }
    // Zeile 2: Summe || (p | Punkt; faktor | g32) -> g32 {
    // Zeile 3:     erg | g32 = p/x + faktor.
    // Zeile 4:     ergo erg.
    // Zeile 5: }
    qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\",\"params\":{\"textDocument\":{"
        "\"uri\":\"file:///tmp/sym.sss\",\"languageId\":\"sss\",\"version\":1,"
        "\"text\":\"Punkt || schablone { x | G32. y | G32. }\\n"
        "Farbe || variante { Rot. Grün. }\\n"
        "Summe || (p | Punkt; faktor | G32) -> G32 {\\n"
        "    erg | G32 = p/x + faktor.\\n"
        "    ergo erg.\\n"
        "}\"}}}");

    // Hover auf Routine 'Summe' (Zeile 2, Zeichen 1)
    BIS_json_wert_t* h1 = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":10,\"method\":\"textDocument/hover\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///tmp/sym.sss\"},\"position\":{\"line\":2,\"character\":1}}}");
    BIS_text_t hv1 = bis_json_text_wert(bis_json_objekt_feld(bis_json_objekt_feld(bis_json_objekt_feld(h1, "result"), "contents"), "value"));
    TEST_ANNAHME(qs_text_enthält(hv1, "routine Summe"), "Hover auf Summe muss routine Summe enthalten");
    TEST_ANNAHME(qs_text_enthält(hv1, "-> G32"), "Hover auf Summe muss Rückgabetyp G32 enthalten");
    TEST_ANNAHME(qs_text_enthält(hv1, "(Punkt; G32)") && !qs_text_enthält(hv1, "ungültig"), "Hover auf Summe muss die Parametertypen zeigen");

    // Hover auf Feld 'x' in 'p/x' (Zeile 3, Zeichen 18)
    BIS_json_wert_t* h2 = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":11,\"method\":\"textDocument/hover\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///tmp/sym.sss\"},\"position\":{\"line\":3,\"character\":18}}}");
    BIS_text_t hv2 = bis_json_text_wert(bis_json_objekt_feld(bis_json_objekt_feld(bis_json_objekt_feld(h2, "result"), "contents"), "value"));
    TEST_ANNAHME(qs_text_enthält(hv2, "feld x | G32"), "Hover auf p/x muss feld x | G32 liefern");

    // Hover auf Parameter 'faktor' (Zeile 3, Zeichen 23) — Routine-Parameter sind standardmäßig konst
    BIS_json_wert_t* h3 = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":12,\"method\":\"textDocument/hover\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///tmp/sym.sss\"},\"position\":{\"line\":3,\"character\":23}}}");
    BIS_text_t hv3 = bis_json_text_wert(bis_json_objekt_feld(bis_json_objekt_feld(bis_json_objekt_feld(h3, "result"), "contents"), "value"));
    TEST_ANNAHME(qs_text_enthält(hv3, "parameter faktor") && qs_text_enthält(hv3, "G32"), "Hover auf Parameter faktor fehlgeschlagen");

    // documentSymbol muss Punkt (mit Kindern x, y), Farbe (mit Rot, Grün) und Summe liefern
    BIS_json_wert_t* ds = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":13,\"method\":\"textDocument/documentSymbol\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///tmp/sym.sss\"}}}");
    BIS_json_wert_t* syms = bis_json_objekt_feld(ds, "result");
    TEST_ANNAHME_GL_G32(3, bis_json_feld_anzahl(syms), "documentSymbol muss 3 Top-Level-Symbole liefern");

    BIS_json_wert_t* punkt_sym = bis_json_feld_element(syms, 0);
    TEST_ANNAHME(bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(punkt_sym, "name")), bis_text("Punkt")), "Erstes Symbol muss Punkt sein");
    TEST_ANNAHME_GL_G32(2, bis_json_feld_anzahl(bis_json_objekt_feld(punkt_sym, "children")), "Punkt muss 2 Feld-Kinder haben");

    BIS_json_wert_t* farbe_sym = bis_json_feld_element(syms, 1);
    TEST_ANNAHME_GL_G32(2, bis_json_feld_anzahl(bis_json_objekt_feld(farbe_sym, "children")), "Farbe muss 2 Varianten-Kinder haben");

    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
lsp_prüfer_definition_inkl_import_und_lade_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 1);

    // 1. Modul-Datei und Lade-Datei ausschließlich im In-Memory-Overlay öffnen (existieren nicht auf Festplatte!)
    qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\",\"params\":{\"textDocument\":{"
        "\"uri\":\"file:///virt/mathe.sss\",\"languageId\":\"sss\",\"version\":1,"
        "\"text\":\"Verdoppeln || (n | G32) -> G32 { ergo n * 2. }\"}}}");

    qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\",\"params\":{\"textDocument\":{"
        "\"uri\":\"file:///virt/teil.sss\",\"languageId\":\"sss\",\"version\":1,"
        "\"text\":\"KONST_WERT | G32 = 7.\"}}}");

    // Zeile 0: m || #import "mathe.sss".
    // Zeile 1: #lade "teil.sss"
    // Zeile 2: Ausführen || () -> g32 {
    // Zeile 3:     ergo m/Verdoppeln(KONST_WERT).
    // Zeile 4: }
    BIS_json_wert_t* d_haupt = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\",\"params\":{\"textDocument\":{"
        "\"uri\":\"file:///virt/haupt.sss\",\"languageId\":\"sss\",\"version\":1,"
        "\"text\":\"m || #import \\\"mathe.sss\\\".\\n"
        "#lade \\\"teil.sss\\\"\\n"
        "Ausführen || () -> G32 {\\n"
        "    ergo m/Verdoppeln(KONST_WERT).\\n"
        "}\"}}}");
    TEST_ANNAHME_GL_G32(
        0, bis_json_feld_anzahl(bis_json_objekt_feld(bis_json_objekt_feld(d_haupt, "params"), "diagnostics")),
        "#import und #lade aus In-Memory-Overlay müssen fehlerfrei auflösen");

    // Definition auf Dateipfad in #import "mathe.sss" (Zeile 0, Zeichen 16)
    BIS_json_wert_t* def_imp = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":20,\"method\":\"textDocument/definition\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///virt/haupt.sss\"},\"position\":{\"line\":0,\"character\":16}}}");
    BIS_text_t imp_uri = bis_json_text_wert(bis_json_objekt_feld(bis_json_objekt_feld(def_imp, "result"), "uri"));
    TEST_ANNAHME(qs_text_enthält(imp_uri, "/virt/mathe.sss"), "Definition auf #import-Pfad muss auf mathe.sss zeigen");

    // Definition auf Dateipfad in #lade "teil.sss" (Zeile 1, Zeichen 8)
    BIS_json_wert_t* def_lade = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":21,\"method\":\"textDocument/definition\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///virt/haupt.sss\"},\"position\":{\"line\":1,\"character\":8}}}");
    BIS_text_t lade_uri = bis_json_text_wert(bis_json_objekt_feld(bis_json_objekt_feld(def_lade, "result"), "uri"));
    TEST_ANNAHME(qs_text_enthält(lade_uri, "/virt/teil.sss"), "Definition auf #lade-Pfad muss auf teil.sss zeigen");

    // Definition auf Modul-Routine m/Verdoppeln (Zeile 3, Zeichen 13)
    BIS_json_wert_t* def_mod_fn = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":22,\"method\":\"textDocument/definition\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///virt/haupt.sss\"},\"position\":{\"line\":3,\"character\":13}}}");
    BIS_text_t fn_uri = bis_json_text_wert(bis_json_objekt_feld(bis_json_objekt_feld(def_mod_fn, "result"), "uri"));
    TEST_ANNAHME(qs_text_enthält(fn_uri, "/virt/mathe.sss"), "Definition auf m/Verdoppeln muss in mathe.sss springen");

    // Definition auf geladene Konstante KONST_WERT (Zeile 3, Zeichen 24)
    BIS_json_wert_t* def_konst = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":23,\"method\":\"textDocument/definition\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///virt/haupt.sss\"},\"position\":{\"line\":3,\"character\":24}}}");
    BIS_text_t konst_uri = bis_json_text_wert(bis_json_objekt_feld(bis_json_objekt_feld(def_konst, "result"), "uri"));
    TEST_ANNAHME(qs_text_enthält(konst_uri, "/virt/teil.sss"), "Definition auf KONST_WERT muss in teil.sss springen");

    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

static w32
qs_completion_hat_label(const BIS_json_wert_t* items, const char* label)
{
    g64 anz = bis_json_feld_anzahl(items);
    for (g64 i = 0; i < anz; ++i)
    {
        BIS_json_wert_t* it = bis_json_feld_element(items, i);
        if (bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(it, "label")), bis_text((char*)label)))
        {
            return true;
        }
    }
    return false;
}

Prüfung_Ergebnis
lsp_prüfer_completion_kontext_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 1);

    qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\",\"params\":{\"textDocument\":{"
        "\"uri\":\"file:///virt/mod.sss\",\"languageId\":\"sss\",\"version\":1,"
        "\"text\":\"Rechnen || (x | G32) -> G32 { ergo x + 1. }\"}}}");

    // Zeile 0: m || #import "mod.sss".
    // Zeile 1: Punkt || schablone { alpha | g32. beta | g32. }
    // Zeile 2: Test || (p | Punkt) -> g32 {
    // Zeile 3:     a | g32 = p/a
    // Zeile 4:     b | g32 = m/
    // Zeile 5:     #im
    // Zeile 6:     ergo 0.
    // Zeile 7: }
    qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\",\"params\":{\"textDocument\":{"
        "\"uri\":\"file:///virt/comp.sss\",\"languageId\":\"sss\",\"version\":1,"
        "\"text\":\"m || #import \\\"mod.sss\\\".\\n"
        "Punkt || schablone { alpha | G32. beta | G32. mit b | Basis. }\\n"
        "Test || (p | Punkt) -> G32 {\\n"
        "    a | G32 = p/a\\n"
        "    b | G32 = m/\\n"
        "    #im\\n"
        "    ergo 0.\\n"
        "}\\n"
        "Basis || schablone { art | G32. }\\n"
        "Mit || (p | Punkt) {\\n"
        "    mit p.\\n"
        "    al\\n"
        "}\"}}}");

    // 1. Schablonen-Feld-Completion nach "p/a" (Zeile 3, Zeichen 17)
    BIS_json_wert_t* c1 = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":30,\"method\":\"textDocument/completion\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///virt/comp.sss\"},\"position\":{\"line\":3,\"character\":17}}}");
    BIS_json_wert_t* items1 = bis_json_objekt_feld(bis_json_objekt_feld(c1, "result"), "items");
    TEST_ANNAHME(qs_completion_hat_label(items1, "alpha"), "Completion nach p/a muss alpha vorschlagen");
    TEST_ANNAHME(!qs_completion_hat_label(items1, "beta"), "Completion nach p/a darf beta nicht vorschlagen");
    TEST_ANNAHME(qs_completion_hat_label(items1, "art"), "Completion muss Felder eingebetteter Schablonen vorschlagen");

    // 1b. Durch »mit« sichtbare Namen nach "al" (Zeile 11, Zeichen 6)
    BIS_json_wert_t* cm = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":33,\"method\":\"textDocument/completion\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///virt/comp.sss\"},\"position\":{\"line\":11,\"character\":6}}}");
    BIS_json_wert_t* items_mit = bis_json_objekt_feld(bis_json_objekt_feld(cm, "result"), "items");
    TEST_ANNAHME(qs_completion_hat_label(items_mit, "alpha"), "Completion muss per mit sichtbare Namen vorschlagen");

    // 2. Modul-Completion nach "m/" (Zeile 4, Zeichen 16)
    BIS_json_wert_t* c2 = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":31,\"method\":\"textDocument/completion\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///virt/comp.sss\"},\"position\":{\"line\":4,\"character\":16}}}");
    BIS_json_wert_t* items2 = bis_json_objekt_feld(bis_json_objekt_feld(c2, "result"), "items");
    TEST_ANNAHME(qs_completion_hat_label(items2, "Rechnen"), "Completion nach m/ muss Modul-Routine Rechnen liefern");

    // 3. Direktiven-Completion nach "#im" (Zeile 5, Zeichen 7)
    BIS_json_wert_t* c3 = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":32,\"method\":\"textDocument/completion\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///virt/comp.sss\"},\"position\":{\"line\":5,\"character\":7}}}");
    BIS_json_wert_t* items3 = bis_json_objekt_feld(bis_json_objekt_feld(c3, "result"), "items");
    TEST_ANNAHME(qs_completion_hat_label(items3, "import"), "Completion nach #im muss import liefern");

    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
lsp_prüfer_comptime_sandbox_fuel_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 1);

    TEST_ANNAHME_GL_G32((g64)SPF_LSP_COMPTIME_FUEL, (g64)server.comptime_fuel, "LSP-Standard-Fuel muss 10.000 Schritte sein");

    // Endlosschleife in #! muss sauber am Fuel-Limit (10.000) abbrechen und Diagnose publizieren
    BIS_json_wert_t* d = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\",\"params\":{\"textDocument\":{"
        "\"uri\":\"file:///virt/endlos.sss\",\"languageId\":\"sss\",\"version\":1,"
        "\"text\":\"Endlos || () -> G32 { x | G32 = 0. solange wahr { x += 1. } ergo x. }\\n"
        "#! Endlos().\"}}}");
    TEST_ANNAHME_IST_NICHT_NULL(d, "publishDiagnostics nach Fuel-Abbruch erwartet");
    BIS_json_wert_t* diags = bis_json_objekt_feld(bis_json_objekt_feld(d, "params"), "diagnostics");
    TEST_ANNAHME(bis_json_feld_anzahl(diags) >= 1, "Fuel-Überschreitung im LSP-#! muss als Diagnose gemeldet werden");

    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Byte-Versatz des Namens, der `vor` Zeichen hinter dem Beginn des `nummer`-ten Vorkommens von `stelle` steht
static g32
qs_lsp_versatz(const char* quelle, const char* stelle, g32 nummer, g32 vor)
{
    const char* ab = quelle;
    for (g32 i = 0; i <= nummer; ++i)
    {
        ab = strstr(i == 0 ? ab : ab + 1, stelle);
        if (ab == NULL)
        {
            return -1;
        }
    }
    return (g32)(ab - quelle) + vor;
}

static SPF_lsp_dokument_t*
qs_lsp_dokument_öffnen(BIS_speicher_t* sp, SPF_lsp_server_t* server, const char* uri, BIS_text_t text)
{
    BIS_json_schreiber_t s;
    bis_json_schreiber_init(&s, server->bs);
    bis_json_schreiber_cstr(&s, "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\",\"params\":{"
        "\"textDocument\":{\"uri\":");
    bis_json_schreiber_str(&s, bis_text((char*)uri));
    bis_json_schreiber_cstr(&s, ",\"languageId\":\"sss\",\"version\":1,\"text\":");
    bis_json_schreiber_str(&s, text);
    bis_json_schreiber_cstr(&s, "}}}");
    qs_lsp_senden(sp, server, bis_json_schreiber_text(&s).daten);
    bis_json_schreiber_zerstören(&s);
    return spf_lsp_dokument_suchen_uri(server, bis_text((char*)uri));
}

static w32
qs_lsp_ist_schlüsselwort(BIS_text_t wort)
{
#define X(NAME, WORT, KATEGORIE, DIREKTIVE) \
    if (bis_text_ist_gleich(wort, bis_text(WORT))) return true;
    SPF_SCHLÜSSELWÖRTER(X)
#undef X
    return false;
}

// Anzahl der Bezeichner des Dokuments, zu denen das Verzeichnis nichts weiß
static g32
qs_lsp_ohne_eintrag(const SPF_lsp_dokument_t* dok)
{
    g32 offen = 0;
    for (g32 i = 0; i < bis_feld_anzahl(dok->glieder); ++i)
    {
        SPF_glied_t* g = bis_feld_zgr_element(dok->glieder, i);
        if (g->art != SPF_GLIED_BEZEICHNER || (!g->ist_eskapiert && qs_lsp_ist_schlüsselwort(g->text)))
        {
            continue;
        }
        if (i > 0 && ((SPF_glied_t*)bis_feld_zgr_element(dok->glieder, i - 1))->art == SPF_GLIED_RAUTE)
        {
            continue; // Direktive
        }
        if (spf_verzeichnis_stelle_bei(
                dok->verzeichnis, dok->quelle->name, g->spanne.bis.versatz - (g32)g->text.größe) == NULL)
        {
            offen += 1;
        }
    }
    return offen;
}

Prüfung_Ergebnis
lsp_prüfer_namensverzeichnis_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 1);

    static const char* quelle =
        "Messbar || vertrag { Maß || (*ego) -> G32. }\n"
        "Punkt || schablone { x | G32. y | G32. }\n"
        "impl Messbar für Punkt {\n"
        "    Maß || (*ego) -> G32 { ergo ego/x. }\n"
        "}\n"
        "Form || variante { Kreis | G32. Leer. }\n"
        "GRENZE || 10.\n"
        "Summe || (p | Punkt; x | G32) -> G32\n"
        "{\n"
        "    q | Punkt = { /x = x; /y = p/x }.\n"
        "    f | Form = /Kreis(q/x).\n"
        "    erg | G32 = weiche f { /Kreis(x) => x. /Leer => GRENZE. }.\n"
        "    für i | 0..2 { erg += i. }\n"
        "    h |= (w | G32) -> G32 { ergo w * GRENZE. }.\n"
        "    ergo erg + q/Maß() + q/y + h(1).\n"
        "}\n";

    SPF_lsp_dokument_t* dok = qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/verz.sss", bis_text((char*)quelle));
    TEST_ANNAHME(dok != NULL && dok->verzeichnis != NULL, "Dokument muss ein Namensverzeichnis haben");

    // Verwendung (Text, Nummer, Versatz zum Namen) -> Deklaration (Text, Nummer, Versatz zum Namen)
    static const struct
    {
        const char* stelle; g32 nummer; g32 vor;
        const char* ziel;   g32 ziel_nummer; g32 ziel_vor;
        g32 art;
        const char* meldung;
    } fälle[] = {
        { "/x = x", 0, 1, "x | G32. y", 0, 0, SPF_NAME_FELD, "Feldname im Kompositum meint das Feld" },
        { "/x = x", 0, 5, "x | G32) ->", 0, 0, SPF_NAME_PARAMETER, "Wert im Kompositum meint den Parameter" },
        { "p/x", 0, 2, "x | G32. y", 0, 0, SPF_NAME_FELD, "p/x meint das Feld" },
        { "=> x.", 0, 3, "/Kreis(x)", 0, 7, SPF_NAME_KONSTANTE, "Musterbindung überdeckt den Parameter" },
        { "q/Maß()", 0, 2, "Maß || (*ego) -> G32 {", 0, 0, SPF_NAME_METHODE, "Aufruf meint die Umsetzung" },
        { "/Kreis(q", 0, 1, "Kreis | G32. Leer", 0, 0, SPF_NAME_VARIANTENFALL, "Konstruktor meint den Fall" },
        { "/Leer =>", 0, 1, "Leer. }", 0, 0, SPF_NAME_VARIANTENFALL, "Muster meint den Fall" },
        { "GRENZE. }", 0, 0, "GRENZE || 10", 0, 0, SPF_NAME_KONSTANTE, "Konstante" },
        { "w * GRENZE", 0, 0, "w | G32) ->", 0, 0, SPF_NAME_PARAMETER, "Parameter eines Lambdas" },
        { "w * GRENZE", 0, 4, "GRENZE || 10", 0, 0, SPF_NAME_KONSTANTE, "Konstante im Lambda" },
        { "erg += i", 0, 7, "für i", 0, 5, SPF_NAME_VARIABLE, "Laufvariable" },
        { "für Punkt", 0, 5, "Punkt || schablone", 0, 0, SPF_NAME_TYP, "Zieltyp eines impl" },
        { "impl Messbar", 0, 5, "Messbar || vertrag", 0, 0, SPF_NAME_TYP, "Vertrag eines impl" },
    };

    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        g32 an = qs_lsp_versatz(quelle, fälle[i].stelle, fälle[i].nummer, fälle[i].vor);
        g32 ziel = qs_lsp_versatz(quelle, fälle[i].ziel, fälle[i].ziel_nummer, fälle[i].ziel_vor);
        const SPF_name_stelle_t* s = spf_verzeichnis_stelle_bei(dok->verzeichnis, dok->quelle->name, an);
        TEST_ANNAHME(an >= 0 && ziel >= 0 && s != NULL, (char*)fälle[i].meldung);
        TEST_ANNAHME(s->dekl_von == ziel && s->art == fälle[i].art, (char*)fälle[i].meldung);
    }

    // Die Umsetzung gehört zur Vertragsmethode, ein Aufruf damit auch
    const SPF_name_stelle_t* aufruf = spf_verzeichnis_stelle_bei(
        dok->verzeichnis, dok->quelle->name, qs_lsp_versatz(quelle, "q/Maß()", 0, 2));
    TEST_ANNAHME(aufruf != NULL && aufruf->gruppe_datei.daten != NULL &&
        aufruf->gruppe_von == qs_lsp_versatz(quelle, "Maß", 0, 0), "Vertragsmethode muss die Gruppe bilden");

    TEST_ANNAHME_GL_G32(0, qs_lsp_ohne_eintrag(dok), "Jeder Bezeichner braucht einen Eintrag");

    // Closures: `n` und `&s` meinen überall die Variable außen, ein benannter Ausdruck sich selbst
    static const char* closure =
        "Rechner || vertrag { Rechne || (*ego; x | G32) -> G32. }\n"
        "Rufe || (f | *dyn Rechner) -> G32 { ergo f/Rechne(1). }\n"
        "Summe || (n | G32) -> G32\n"
        "{\n"
        "    s |= 0.\n"
        "    ergo Rufe((x | G32) mit (n; &s; q = n * 2) { *s += n. ergo x + q. }) + s.\n"
        "}\n";
    SPF_lsp_dokument_t* cdok =
        qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/closure.sss", bis_text((char*)closure));
    TEST_ANNAHME(cdok != NULL && cdok->verzeichnis != NULL, "Closure: Namensverzeichnis");
    static const struct { const char* stelle; g32 vor; const char* ziel; g32 ziel_vor; } namen[] = {
        { "mit (n;", 5, "n | G32) -> G32\n", 0 }, { "+= n", 3, "n | G32) -> G32\n", 0 },
        { "&s;", 1, "s |= 0", 0 },                 { "*s +=", 1, "s |= 0", 0 },
        { "x + q", 4, "q = n", 0 },                { "x + q", 0, "x | G32) mit", 0 },
    };
    for (g32 i = 0; i < (g32)(sizeof(namen) / sizeof(namen[0])); ++i)
    {
        const SPF_name_stelle_t* s = spf_verzeichnis_stelle_bei(
            cdok->verzeichnis, cdok->quelle->name, qs_lsp_versatz(closure, namen[i].stelle, 0, namen[i].vor));
        TEST_ANNAHME(s != NULL && s->dekl_von == qs_lsp_versatz(closure, namen[i].ziel, 0, namen[i].ziel_vor),
            (char*)namen[i].stelle);
    }
    TEST_ANNAHME_GL_G32(0, qs_lsp_ohne_eintrag(cdok), "Closure: jeder Bezeichner braucht einen Eintrag");

    // Methoden mit eigenen `?`-Parametern, im Vertrag neben denen des Blocks (sss-eja)
    static const char* methoden =
        "Anzeige || vertrag { Breite || (*ego) -> G32. }\n"
        "Ziel[T] || vertrag { Nimm || (*ego; x | *?U | Anzeige; y | T; ?n | G32) -> U. }\n"
        "Bericht || schablone { zeilen | G32. }\n"
        "impl Ziel[G32] für Bericht {\n"
        "    Nimm || (*ego; x | *?W | Anzeige; y | G32; ?n | G32) -> W { ego/zeilen += n + y. ergo *x. }\n"
        "}\n";
    SPF_lsp_dokument_t* mdok =
        qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/methoden.sss", bis_text((char*)methoden));
    TEST_ANNAHME(mdok != NULL && mdok->verzeichnis != NULL, "Generische Methoden: Namensverzeichnis");
    static const struct { const char* stelle; g32 vor; const char* ziel; g32 ziel_vor; } eigene[] = {
        { "-> U.", 3, "?U", 0 }, { "y | T", 4, "[T]", 1 }, { "-> W {", 3, "?W", 0 }, { "+= n", 3, "?n | G32) -> W", 0 },
        { "?U | Anzeige", 5, "Anzeige ||", 0 },
    };
    for (g32 i = 0; i < (g32)(sizeof(eigene) / sizeof(eigene[0])); ++i)
    {
        g32 ziel = qs_lsp_versatz(methoden, eigene[i].ziel, 0, eigene[i].ziel_vor);
        const SPF_name_stelle_t* s = spf_verzeichnis_stelle_bei(
            mdok->verzeichnis, mdok->quelle->name, qs_lsp_versatz(methoden, eigene[i].stelle, 0, eigene[i].vor));
        // Die Spanne eines `?`-Parameters darf mit oder ohne das `?` beginnen
        TEST_ANNAHME(s != NULL && (s->dekl_von == ziel || (methoden[ziel] == '?' && s->dekl_von == ziel + 1)),
            (char*)eigene[i].stelle);
    }
    TEST_ANNAHME_GL_G32(0, qs_lsp_ohne_eintrag(mdok), "Generische Methoden: jeder Bezeichner braucht einen Eintrag");

    // Abdeckung an großen Dateien der Bibliothek
    static const char* const bibliothek[] = { "std/kern.sss", "std/ea.sss", "std/speicher.sss", "std/atomar.sss" };
    for (g32 i = 0; i < 4; ++i)
    {
        BIS_datei_t datei = {0};
        BIS_text_t pfad = {0};
        TEST_ANNAHME(spf_syn_aus_bibliothek_einlesen(schöpfer, bis_text((char*)bibliothek[i]), &datei, &pfad),
            "Bibliotheksdatei muss auffindbar sein");
        char uri[4096];
        g64 länge = 0;
        TEST_ANNAHME(spf_lsp_pfad_zu_uri(pfad, uri, (g64)sizeof(uri), &länge), "Pfad als URI");
        SPF_lsp_dokument_t* b = qs_lsp_dokument_öffnen(&sp, &server, uri, datei.inhalt);
        TEST_ANNAHME(b != NULL, "Bibliotheksdatei muss sich öffnen lassen");
        TEST_ANNAHME_GL_G32(0, qs_lsp_ohne_eintrag(b), "Bibliothek: jeder Bezeichner braucht einen Eintrag");
    }

    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Öffnet eine Datei des Prüf-Arbeitsbereichs und fragt die Verweise auf den Namen bei `stelle` an.
// Ergebnis: die Fundstellen als »datei:zeile«, durch Leerzeichen getrennt und sortiert wie geliefert.
static w32
qs_lsp_verweise(
    BIS_speicher_t* sp,
    SPF_lsp_server_t* server,
    const char* datei,
    const char* stelle,
    g32 vor,
    w32 mit_deklaration,
    char* erg,
    g64 erg_größe)
{
    char pfad[4096];
    snprintf(pfad, sizeof(pfad), "t/lsp_arbeitsbereich/%s", datei);
    char voll[4096];
    BIS_datei_t inhalt = {0};
    if (!bis_bs_vollständiger_pfad(pfad, voll, (g64)sizeof(voll)) ||
        !bis_speicher_datei_einlesen(sp, &server->bs, bis_text(voll), &inhalt))
    {
        return false;
    }
    char uri[4096];
    g64 uri_länge = 0;
    spf_lsp_pfad_zu_uri(bis_text(voll), uri, (g64)sizeof(uri), &uri_länge);
    qs_lsp_dokument_öffnen(sp, server, uri, inhalt.inhalt);

    g32 byte = qs_lsp_versatz(inhalt.inhalt.daten, stelle, 0, vor);
    if (byte < 0)
    {
        return false;
    }
    SPF_quelle_position_t pos = spf_quelle_position_aus_text(inhalt.inhalt, byte);
    char frage[8192];
    snprintf(frage, sizeof(frage),
        "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"textDocument/references\",\"params\":{"
        "\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":%d,\"character\":%d},"
        "\"context\":{\"includeDeclaration\":%s}}}",
        uri, (int)pos.zeile - 1, (int)pos.spalte_utf16 - 1, mit_deklaration ? "true" : "false");

    BIS_json_wert_t* antwort = qs_lsp_senden(sp, server, frage);
    BIS_json_wert_t* liste = bis_json_objekt_feld(antwort, "result");
    if (liste == NULL)
    {
        return false;
    }

    g64 n = 0;
    erg[0] = '\0';
    for (g64 i = 0; i < bis_json_feld_anzahl(liste); ++i)
    {
        BIS_json_wert_t* ort = bis_json_feld_element(liste, i);
        BIS_text_t u = bis_json_text_wert(bis_json_objekt_feld(ort, "uri"));
        BIS_json_wert_t* start = bis_json_objekt_feld(bis_json_objekt_feld(ort, "range"), "start");
        g64 ab = u.größe;
        while (ab > 0 && u.daten[ab - 1] != '/')
        {
            ab -= 1;
        }
        n += snprintf(erg + n, (size_t)(erg_größe - n), "%.*s:%d ", (int)(u.größe - ab), u.daten + ab,
            (int)bis_json_ganz_wert(bis_json_objekt_feld(start, "line"), -1) + 1);
        if (n >= erg_größe)
        {
            return false;
        }
    }
    return true;
}

// Genau die erwarteten Fundstellen, in beliebiger Reihenfolge
static w32
qs_lsp_genau(const char* erhalten, const char* const* erwartet, g32 anzahl)
{
    g32 gezählt = 0;
    for (const char* z = erhalten; *z != '\0'; ++z)
    {
        gezählt += *z == ' ';
    }
    for (g32 i = 0; i < anzahl; ++i)
    {
        g32 vorkommen = 0;
        g32 soll = 0;
        for (const char* z = strstr(erhalten, erwartet[i]); z != NULL; z = strstr(z + 1, erwartet[i]))
        {
            vorkommen += 1;
        }
        for (g32 k = 0; k < anzahl; ++k)
        {
            soll += strcmp(erwartet[i], erwartet[k]) == 0;
        }
        if (vorkommen != soll)
        {
            printf("\n  erwartet »%s« %dx, erhalten: %s\n", erwartet[i], (int)soll, erhalten);
            return false;
        }
    }
    if (gezählt != anzahl)
    {
        printf("\n  erwartet %d Fundstellen, erhalten: %s\n", (int)anzahl, erhalten);
    }
    return gezählt == anzahl;
}

Prüfung_Ergebnis
lsp_prüfer_referenzen_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 1);

    char voll[4096];
    char uri[4096];
    g64 uri_länge = 0;
    TEST_ANNAHME(bis_bs_vollständiger_pfad("t/lsp_arbeitsbereich", voll, (g64)sizeof(voll)), "Prüfordner fehlt");
    spf_lsp_pfad_zu_uri(bis_text(voll), uri, (g64)sizeof(uri), &uri_länge);
    char init[8192];
    snprintf(init, sizeof(init),
        "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"rootUri\":\"%s\"}}", uri);
    BIS_json_wert_t* antwort = qs_lsp_senden(&sp, &server, init);
    BIS_json_wert_t* fähigkeiten = bis_json_objekt_feld(bis_json_objekt_feld(antwort, "result"), "capabilities");
    TEST_ANNAHME(bis_json_bool_wert(bis_json_objekt_feld(fähigkeiten, "referencesProvider"), false),
        "referencesProvider muss gemeldet werden");

    char erg[4096];

    // Aus der eingebundenen Datei heraus: ihr Name »Punkt« steht in der einbindenden
    TEST_ANNAHME(qs_lsp_verweise(&sp, &server, "teil.sss", "p | Punkt", 4, true, erg, sizeof(erg)), "Anfrage Punkt");
    static const char* const punkt[] = { "haupt.sss:2 ", "haupt.sss:8 ", "teil.sss:2 " };
    TEST_ANNAHME(qs_lsp_genau(erg, punkt, 3), "Punkt: Deklaration und beide Verwendungen");

    TEST_ANNAHME(qs_lsp_verweise(&sp, &server, "haupt.sss", "x | G32", 0, true, erg, sizeof(erg)), "Anfrage x");
    static const char* const feld[] = { "haupt.sss:2 ", "haupt.sss:8 ", "haupt.sss:9 ", "teil.sss:2 " };
    TEST_ANNAHME(qs_lsp_genau(erg, feld, 4), "Feld x in beiden Dateien");

    TEST_ANNAHME(qs_lsp_verweise(&sp, &server, "haupt.sss", "p | Punkt =", 0, true, erg, sizeof(erg)), "Anfrage p");
    static const char* const lokal[] = { "haupt.sss:8 ", "haupt.sss:9 ", "haupt.sss:9 " };
    TEST_ANNAHME(qs_lsp_genau(erg, lokal, 3), "Lokale Variable p bleibt in ihrer Routine");

    TEST_ANNAHME(qs_lsp_verweise(&sp, &server, "unter/nutzer.sss", "s/Maß", 2, true, erg, sizeof(erg)), "Anfrage Maß");
    static const char* const methode[] = { "mod.sss:2 ", "mod.sss:8 ", "nutzer.sss:7 " };
    TEST_ANNAHME(qs_lsp_genau(erg, methode, 3), "Vertragsmethode: Vertrag, Umsetzung und Aufruf");

    TEST_ANNAHME(qs_lsp_verweise(&sp, &server, "mod.sss", "GRENZE", 0, true, erg, sizeof(erg)), "Anfrage GRENZE");
    static const char* const grenze[] = { "mod.sss:11 ", "nutzer.sss:7 " };
    TEST_ANNAHME(qs_lsp_genau(erg, grenze, 2), "GRENZE: ohne den versteckten Ordner");

    TEST_ANNAHME(qs_lsp_verweise(&sp, &server, "mod.sss", "GRENZE", 0, false, erg, sizeof(erg)), "Anfrage GRENZE");
    static const char* const ohne[] = { "nutzer.sss:7 " };
    TEST_ANNAHME(qs_lsp_genau(erg, ohne, 1), "Ohne Deklaration");

    // Eingebautes hat keine Deklaration und damit keine Verweise
    TEST_ANNAHME(qs_lsp_verweise(&sp, &server, "mod.sss", "G32", 0, true, erg, sizeof(erg)), "Anfrage G32");
    TEST_ANNAHME(erg[0] == '\0', "Eingebaute Namen liefern nichts");

    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Fragt `methode` bei `stelle` (`vor` Bytes dahinter) an und liefert die rohe Antwort des Servers
static BIS_text_t
qs_lsp_an_stelle(
    BIS_speicher_t* sp,
    SPF_lsp_server_t* server,
    const char* methode,
    const char* uri,
    const char* stelle,
    g32 vor,
    const char* neuer_name)
{
    SPF_lsp_dokument_t* dok = spf_lsp_dokument_suchen_uri(server, bis_text((char*)uri));
    if (dok == NULL || dok->quelle == NULL)
    {
        return bis_text("");
    }
    g32 byte = qs_lsp_versatz(dok->quelle->inhalt.daten, stelle, 0, vor);
    if (byte < 0)
    {
        return bis_text("");
    }
    SPF_quelle_position_t pos = spf_quelle_position(dok->quelle, byte);
    char frage[8192];
    snprintf(frage, sizeof(frage),
        "{\"jsonrpc\":\"2.0\",\"id\":9,\"method\":\"textDocument/%s\",\"params\":{"
        "\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":%d,\"character\":%d},\"newName\":\"%s\"}}",
        methode, uri, (int)pos.zeile - 1, (int)pos.spalte_utf16 - 1, neuer_name != NULL ? neuer_name : "");

    BIS_json_schreiber_t ausgabe;
    bis_json_schreiber_init(&ausgabe, server->bs);
    spf_lsp_nachricht_verarbeiten(server, bis_text(frage), &ausgabe);
    BIS_text_t roh = bis_json_schreiber_text(&ausgabe);
    char* kopie = sp->Anfordern(sp, roh.größe + 1);
    memcpy(kopie, roh.daten, (size_t)roh.größe);
    kopie[roh.größe] = '\0';
    bis_json_schreiber_zerstören(&ausgabe);
    return bis_text(kopie);
}

// Änderungen eines Umbenennens als »datei:zeile « bzw. »datei:zeile? « (zur Bestätigung)
static w32
qs_lsp_änderungen(BIS_speicher_t* sp, BIS_text_t roh, const char* neuer_name, char* erg, g64 erg_größe)
{
    BIS_json_wert_t* antwort = qs_lsp_frame_parsen(sp, roh);
    BIS_json_wert_t* ergebnis = bis_json_objekt_feld(antwort, "result");
    BIS_json_wert_t* liste = bis_json_objekt_feld(ergebnis, "documentChanges");
    if (liste == NULL)
    {
        return false;
    }

    g64 n = 0;
    erg[0] = '\0';
    for (g64 i = 0; i < bis_json_feld_anzahl(liste); ++i)
    {
        BIS_json_wert_t* eintrag = bis_json_feld_element(liste, i);
        BIS_text_t u = bis_json_text_wert(
            bis_json_objekt_feld(bis_json_objekt_feld(eintrag, "textDocument"), "uri"));
        g64 ab = u.größe;
        while (ab > 0 && u.daten[ab - 1] != '/')
        {
            ab -= 1;
        }
        BIS_json_wert_t* edits = bis_json_objekt_feld(eintrag, "edits");
        for (g64 k = 0; k < bis_json_feld_anzahl(edits); ++k)
        {
            BIS_json_wert_t* e = bis_json_feld_element(edits, k);
            BIS_json_wert_t* start = bis_json_objekt_feld(bis_json_objekt_feld(e, "range"), "start");
            if (!bis_text_ist_gleich(
                    bis_json_text_wert(bis_json_objekt_feld(e, "newText")), bis_text((char*)neuer_name)))
            {
                return false;
            }
            n += snprintf(erg + n, (size_t)(erg_größe - n), "%.*s:%d%s ", (int)(u.größe - ab), u.daten + ab,
                (int)bis_json_ganz_wert(bis_json_objekt_feld(start, "line"), -1) + 1,
                bis_json_objekt_feld(e, "annotationId") != NULL ? "?" : "");
            if (n >= erg_größe)
            {
                return false;
            }
        }
    }
    return true;
}

static void
qs_lsp_prüfdatei_öffnen(BIS_speicher_t* sp, SPF_lsp_server_t* server, const char* datei, char* uri, g64 uri_größe)
{
    char pfad[4096];
    snprintf(pfad, sizeof(pfad), "t/lsp_arbeitsbereich/%s", datei);
    char voll[4096];
    BIS_datei_t inhalt = {0};
    uri[0] = '\0';
    if (bis_bs_vollständiger_pfad(pfad, voll, (g64)sizeof(voll)) &&
        bis_speicher_datei_einlesen(sp, &server->bs, bis_text(voll), &inhalt))
    {
        g64 länge = 0;
        spf_lsp_pfad_zu_uri(bis_text(voll), uri, uri_größe, &länge);
        qs_lsp_dokument_öffnen(sp, server, uri, inhalt.inhalt);
    }
}

Prüfung_Ergebnis
lsp_prüfer_umbenennen_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 1);

    char voll[4096];
    char wurzel[4096];
    g64 länge = 0;
    TEST_ANNAHME(bis_bs_vollständiger_pfad("t/lsp_arbeitsbereich", voll, (g64)sizeof(voll)), "Prüfordner fehlt");
    spf_lsp_pfad_zu_uri(bis_text(voll), wurzel, (g64)sizeof(wurzel), &länge);
    char init[8192];
    snprintf(init, sizeof(init),
        "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"rootUri\":\"%s\",\"capabilities\":"
        "{\"workspace\":{\"workspaceEdit\":{\"documentChanges\":true,\"changeAnnotationSupport\":{}}}}}}", wurzel);
    BIS_json_wert_t* antwort = qs_lsp_senden(&sp, &server, init);
    BIS_json_wert_t* fähigkeiten = bis_json_objekt_feld(bis_json_objekt_feld(antwort, "result"), "capabilities");
    TEST_ANNAHME(bis_json_objekt_feld(fähigkeiten, "renameProvider") != NULL, "renameProvider muss gemeldet werden");

    char teil[4096], haupt[4096], nutzer[4096];
    qs_lsp_prüfdatei_öffnen(&sp, &server, "teil.sss", teil, sizeof(teil));
    qs_lsp_prüfdatei_öffnen(&sp, &server, "haupt.sss", haupt, sizeof(haupt));
    qs_lsp_prüfdatei_öffnen(&sp, &server, "unter/nutzer.sss", nutzer, sizeof(nutzer));

    char erg[4096];
    BIS_text_t roh;

#define UMBENENNEN(URI, STELLE, VOR, NEU) \
    roh = qs_lsp_an_stelle(&sp, &server, "rename", URI, STELLE, VOR, NEU)
#define ERWARTE(NEU, ...) \
    do { \
        static const char* const soll[] = { __VA_ARGS__ }; \
        TEST_ANNAHME(qs_lsp_änderungen(&sp, roh, NEU, erg, sizeof(erg)), "Antwort ohne Änderungen: " NEU); \
        TEST_ANNAHME(qs_lsp_genau(erg, soll, (g32)(sizeof(soll) / sizeof(soll[0]))), "Änderungen für " NEU); \
    } while (false)
#define ABGELEHNT(TEIL) \
    do { \
        if (!qs_text_enthält(roh, "\"error\"") || !qs_text_enthält(roh, TEIL)) \
        { \
            printf("\n  %s\n", roh.daten); \
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Ablehnung erwartet")); \
        } \
    } while (false)

    // Erlaubte Fälle, auch aus der eingebundenen Datei heraus und über Module
    UMBENENNEN(teil, "p | Punkt", 4, "Ort");
    ERWARTE("Ort", "haupt.sss:2 ", "haupt.sss:8 ", "teil.sss:2 ");
    UMBENENNEN(haupt, "x | G32", 0, "breite");
    ERWARTE("breite", "haupt.sss:2 ", "haupt.sss:8 ", "haupt.sss:9 ", "teil.sss:2 ");
    UMBENENNEN(haupt, "p | Punkt =", 0, "punkt");
    ERWARTE("punkt", "haupt.sss:8 ", "haupt.sss:9 ", "haupt.sss:9 ");
    UMBENENNEN(nutzer, "s/Maß", 2, "Umfang");
    ERWARTE("Umfang", "mod.sss:2 ", "mod.sss:8 ", "nutzer.sss:7 ");
    // Ein #umgebung-Feld des Moduls zieht beim Importeur mit
    UMBENENNEN(nutzer, "umgebung/tiefe", 10, "ebene");
    ERWARTE("ebene", "mod.sss:13 ", "nutzer.sss:10 ");

    roh = qs_lsp_an_stelle(&sp, &server, "prepareRename", haupt, "Doppelt(p)", 0, NULL);
    TEST_ANNAHME(qs_text_enthält(roh, "\"placeholder\":\"Doppelt\""), "prepareRename liefert den Namen");

    // Konflikte und ungültige Namen
    UMBENENNEN(haupt, "x | G32", 0, "y");
    ABGELEHNT("Fehler");
    UMBENENNEN(haupt, "p | Punkt =", 0, "Doppelt");
    ABGELEHNT("Doppelt");
    UMBENENNEN(haupt, "p | Punkt =", 0, "wenn");
    ABGELEHNT("Bezeichner");
    UMBENENNEN(haupt, "p | Punkt =", 0, "zwei worte");
    ABGELEHNT("Bezeichner");

    // Eingebautes
    roh = qs_lsp_an_stelle(&sp, &server, "prepareRename", haupt, "G32", 0, NULL);
    ABGELEHNT("Eingebaute");
    UMBENENNEN(haupt, "G32", 0, "Zahl");
    ABGELEHNT("keine Deklaration");

    // Mitgelieferte Bibliothek von außen
    const char* bib = "file:///virt/umbenennen_bib.sss";
    qs_lsp_dokument_öffnen(&sp, &server, bib, bis_text(
        "#import \"std/speicher.sss\". #import \"std/kern.sss\".\n"
        "Nimm || () { a | [16]N8. w | Arenawirt = Arenawirt/Neu(a). }\n"));
    UMBENENNEN(bib, "w | Arenawirt", 4, "Wirtin");
    ABGELEHNT("Bibliothek");

    // Nicht gewählter #wenn-Zweig: zur Bestätigung
    const char* zweig = "file:///virt/umbenennen_zweig.sss";
    qs_lsp_dokument_öffnen(&sp, &server, zweig, bis_text(
        "SCHWELLE || 1.\n"
        "#wenn BETRIEBSSYSTEM == /Nirgends { }\n"
        "#wenn SCHWELLE == 2\n"
        "{\n"
        "    A || () -> G32 { ergo SCHWELLE. }\n"
        "}\n"
        "B || () -> G32 { ergo SCHWELLE. }\n"));
    TEST_ANNAHME(spf_lsp_dokument_suchen_uri(&server, bis_text((char*)zweig)) != NULL, "Zweig-Dokument");
    UMBENENNEN(zweig, "SCHWELLE ||", 0, "GRENZWERT");
    ERWARTE("GRENZWERT", "umbenennen_zweig.sss:1 ", "umbenennen_zweig.sss:3 ", "umbenennen_zweig.sss:5? ",
        "umbenennen_zweig.sss:7 ");
    TEST_ANNAHME(qs_text_enthält(roh, "needsConfirmation"), "Unsichere Stellen verlangen Bestätigung");

    // Lokale Namen: Treffer anderer Deklarationen bleiben außen vor
    const char* lokal = "file:///virt/umbenennen_lokal.sss";
    qs_lsp_dokument_öffnen(&sp, &server, lokal, bis_text(
        "A || () -> G32\n{\n    zähler | G32 = 1.\n"
        "    #wenn ARCHITEKTUR != /X64 { zähler += 1. }\n    ergo zähler.\n}\n"
        "#wenn ARCHITEKTUR != /X64\n{\n    B || () -> G32 { zähler | G32 = 2. ergo zähler. }\n}\n"));
    UMBENENNEN(lokal, "zähler | G32 = 1", 0, "summe");
    ERWARTE("summe", "umbenennen_lokal.sss:3 ", "umbenennen_lokal.sss:4? ", "umbenennen_lokal.sss:5 ");

    // Ein Feld darf wie ein Schlüsselwort heißen und lässt sich umbenennen; die Anweisung selbst nicht (sss-696)
    const char* wort = "file:///virt/umbenennen_wort.sss";
    qs_lsp_dokument_öffnen(&sp, &server, wort, bis_text(
        "A || (k | Impl) -> G32 { ergo k/wert. }\nImpl || schablone { wert | G32. }\n"
        "impl Impl { B || (*ego) -> G32 { ergo ego/wert. } }\n"));
    roh = qs_lsp_an_stelle(&sp, &server, "prepareRename", wort, "wert |", 0, NULL);
    TEST_ANNAHME(qs_text_enthält(roh, "\"placeholder\":\"wert\""), "»wert« als Name ist umbenennbar");
    UMBENENNEN(wort, "wert |", 0, "zahl");
    ERWARTE("zahl", "umbenennen_wort.sss:1 ", "umbenennen_wort.sss:2 ", "umbenennen_wort.sss:3 ");
    roh = qs_lsp_an_stelle(&sp, &server, "prepareRename", wort, "ergo k", 0, NULL);
    ABGELEHNT("Schlüsselwörter");
    roh = qs_lsp_an_stelle(&sp, &server, "prepareRename", wort, "ego/wert", 0, NULL);
    ABGELEHNT("Schlüsselwörter");

    // Überladungen sind eine Routine: Umbenennen trifft alle Deklarationen und Aufrufe (sss-59j)
    const char* über = "file:///virt/umbenennen_ueberladung.sss";
    qs_lsp_dokument_öffnen(&sp, &server, über, bis_text(
        "Zeige || (x | G32) -> G32 { ergo x. }\n"
        "Zeige || (x | D64) -> D64 { ergo x. }\n"
        "Punkt || schablone { x | G32. }\n"
        "impl Punkt { Neu || (*ego; a | G32) { } Neu || (*ego; a | D64) { } }\n"
        "A || () { p | Punkt = { /x = 1 }. a |= Zeige(1). b |= Zeige(1,5). p/Neu(1). p/Neu(1,5). }\n"));
    UMBENENNEN(über, "Zeige(1,5)", 0, "Anzeige");
    ERWARTE("Anzeige", "umbenennen_ueberladung.sss:1 ", "umbenennen_ueberladung.sss:2 ",
        "umbenennen_ueberladung.sss:5 ", "umbenennen_ueberladung.sss:5 ");
    UMBENENNEN(über, "p/Neu(1,5)", 2, "Neues");
    ERWARTE("Neues", "umbenennen_ueberladung.sss:4 ", "umbenennen_ueberladung.sss:4 ",
        "umbenennen_ueberladung.sss:5 ", "umbenennen_ueberladung.sss:5 ");

    // `#prägen Ziel(name = wert)` nennt die Parameter und Typparameter des Ziels (sss-peev)
    const char* geprägt = "file:///virt/umbenennen_praegen.sss";
    qs_lsp_dokument_öffnen(&sp, &server, geprägt, bis_text(
        "Addiere || (links | G32; rechts | G32) -> G32 { ergo links + rechts. }\n"
        "Leer || (?Art | typ; a | Art) -> G32 { ergo 1. }\n"
        "Fünf || #prägen Addiere(links = 5).\n"
        "LeerG || #prägen Leer(Art = G32).\n"
        "B || () -> G32 { ergo Fünf(1) + LeerG(1). }\n"));
    UMBENENNEN(geprägt, "links | G32", 0, "erste");
    ERWARTE("erste", "umbenennen_praegen.sss:1 ", "umbenennen_praegen.sss:1 ", "umbenennen_praegen.sss:3 ");
    UMBENENNEN(geprägt, "Addiere(links", 0, "Plus");
    ERWARTE("Plus", "umbenennen_praegen.sss:1 ", "umbenennen_praegen.sss:3 ");
    UMBENENNEN(geprägt, "Fünf(1)", 0, "PlusFünf");
    ERWARTE("PlusFünf", "umbenennen_praegen.sss:3 ", "umbenennen_praegen.sss:5 ");
    UMBENENNEN(geprägt, "Art = G32", 0, "T");
    ERWARTE("T", "umbenennen_praegen.sss:2 ", "umbenennen_praegen.sss:2 ", "umbenennen_praegen.sss:4 ");

    // `a, b | T` in Parameterlisten: Der gemeinsame Typ zählt einmal (sss-u2x1)
    const char* namen = "file:///virt/umbenennen_namen.sss";
    qs_lsp_dokument_öffnen(&sp, &server, namen, bis_text(
        "Punkt || schablone { x, y | G32. }\n"
        "Summe || (a, b | Punkt) -> G32 { ergo a/x + b/x. }\n"
        "Ruf || (f | (x, y | Punkt) -> G32; p | Punkt) -> G32 { ergo f(p; p). }\n"));
    UMBENENNEN(namen, "b | Punkt", 0, "zweiter");
    ERWARTE("zweiter", "umbenennen_namen.sss:2 ", "umbenennen_namen.sss:2 ");
    UMBENENNEN(namen, "Punkt ||", 0, "Ort");
    ERWARTE("Ort", "umbenennen_namen.sss:1 ", "umbenennen_namen.sss:2 ", "umbenennen_namen.sss:3 ",
        "umbenennen_namen.sss:3 ");

    // Der Block von `#anpassen` läuft erst je Aufruf; seine Namen zählen auch ohne einen (sss-8ot)
    const char* angepasst = "file:///virt/umbenennen_anpassen.sss";
    qs_lsp_dokument_öffnen(&sp, &server, angepasst, bis_text(
        "Erlaubt || (n | N64) -> Bool { ergo n < 9. }\n"
        "Feld || (?Art | typ; ?länge | N64) -> N64\n"
        "#anpassen { #wenn Art == G8 { Art = G64. }\n"
        "  wenn ¬Erlaubt(länge) { länge = 9. } }\n"
        "{ f | [länge]Art = {}. ergo f/länge. }\n"));
    UMBENENNEN(angepasst, "?Art", 1, "T");
    ERWARTE("T", "umbenennen_anpassen.sss:2 ", "umbenennen_anpassen.sss:3 ", "umbenennen_anpassen.sss:3 ",
        "umbenennen_anpassen.sss:5 ");
    UMBENENNEN(angepasst, "?länge", 1, "n");
    ERWARTE("n", "umbenennen_anpassen.sss:2 ", "umbenennen_anpassen.sss:4 ", "umbenennen_anpassen.sss:4 ",
        "umbenennen_anpassen.sss:5 ");
    UMBENENNEN(angepasst, "Erlaubt ||", 0, "Geht");
    ERWARTE("Geht", "umbenennen_anpassen.sss:1 ", "umbenennen_anpassen.sss:4 ");

    // Dasselbe mit Aufruf: Die Namen des erzeugten Rahmens kommen nicht dazu
    const char* gerufen = "file:///virt/umbenennen_anpassen_ruf.sss";
    qs_lsp_dokument_öffnen(&sp, &server, gerufen, bis_text(
        "Größer || (x | ?Art) -> Art\n"
        "#anpassen { #wenn Art == G8 { Art = G64. } }\n"
        "{ ergo x. }\n"
        "R || (a | G8) -> G64 { ergo Größer(a). }\n"));
    UMBENENNEN(gerufen, "?Art", 1, "T");
    ERWARTE("T", "umbenennen_anpassen_ruf.sss:1 ", "umbenennen_anpassen_ruf.sss:1 ",
        "umbenennen_anpassen_ruf.sss:2 ", "umbenennen_anpassen_ruf.sss:2 ");

    // Syntaxfehler
    const char* kaputt = "file:///virt/umbenennen_kaputt.sss";
    qs_lsp_dokument_öffnen(&sp, &server, kaputt, bis_text("A || () -> G32 {\n    zahl | G32 = (1 .\n    ergo zahl.\n}\n"));
    UMBENENNEN(kaputt, "zahl | G32", 0, "neu");
    ABGELEHNT("Syntaxfehler");

    // Der SSS-Name ist zugleich der C-Name
    const char* fremd = "file:///virt/umbenennen_fremd.sss";
    qs_lsp_dokument_öffnen(&sp, &server, fremd, bis_text(
        "C || #bibliothek »c«.\n"
        "fremd C {\n    abs || (x | G32) -> G32.\n    Betrag || (x | G32) -> G32 = »labs«.\n}\n"
        "Plus || (a | G32) -> G32 #export { ergo a + abs(a) + Betrag(a). }\n"));
    UMBENENNEN(fremd, "abs ||", 0, "absolut");
    ABGELEHNT("C-Name");
    UMBENENNEN(fremd, "Plus ||", 0, "Summiere");
    ABGELEHNT("C-Name");
    UMBENENNEN(fremd, "Betrag ||", 0, "Wert");
    ERWARTE("Wert", "umbenennen_fremd.sss:4 ", "umbenennen_fremd.sss:6 ");

    // Ohne Bestätigungsmöglichkeit bleiben unsichere Stellen stehen und werden gemeldet
    server.kann_annotationen = false;
    UMBENENNEN(zweig, "SCHWELLE ||", 0, "GRENZWERT");
    TEST_ANNAHME(qs_text_enthält(roh, "\"changes\"") && !qs_text_enthält(roh, "annotationId"),
        "Ohne Fähigkeit schlichte Änderungen");
    TEST_ANNAHME(qs_text_enthält(roh, "window/showMessage") && qs_text_enthält(roh, "umbenennen_zweig.sss:5"),
        "Die ausgelassene Stelle muss gemeldet werden");

#undef UMBENENNEN
#undef ERWARTE
#undef ABGELEHNT

    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
lsp_prüfer_hervorhebung_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 1);

    BIS_json_wert_t* antwort = qs_lsp_senden(
        &sp, &server, "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}");
    BIS_json_wert_t* anbieter = bis_json_objekt_feld(
        bis_json_objekt_feld(bis_json_objekt_feld(antwort, "result"), "capabilities"), "semanticTokensProvider");
    BIS_json_wert_t* legende = bis_json_objekt_feld(anbieter, "legend");
    BIS_json_wert_t* arten = bis_json_objekt_feld(legende, "tokenTypes");
    BIS_json_wert_t* merkmale = bis_json_objekt_feld(legende, "tokenModifiers");
    TEST_ANNAHME(bis_json_feld_anzahl(arten) == 18 && bis_json_feld_anzahl(merkmale) == 3, "Legende fehlt");

    // Der Umlaut vor »wert« verschiebt Bytes gegenüber UTF-16-Spalten
    static const char* quelle =
        "Zeigbar || vertrag { Wert || (*ego) -> G32. }\n"
        "Zähler || schablone { stand | G32. }\n"
        "Farbe || variante { Rot. Blau. }\n"
        "GRENZE || 3.\n"
        "impl Zeigbar für Zähler { Wert || (*ego) -> G32 { ergo ego/stand. } }\n"
        "Gleich_Groß || (a | ?T; b | T) -> T { ergo a. }\n"
        "Summe || (zähl | Zähler; f | Farbe) -> G32\n"
        "{\n"
        "    werk | G32 = Gleich_Groß(GRENZE; zähl/Wert()).\n"
        "    für i | 0..2 { werk += i + es_gibt_nicht. }\n"
        "    wenn f == /Rot { werk += 1. }\n"
        "    ergo werk.\n"
        "}\n"
        "Kasten || schablone { wert | G32. }\n"
        "Nimm || (k | Kasten) -> G32 { ergo k/wert. }\n";
    qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/farben.sss", bis_text((char*)quelle));

    antwort = qs_lsp_senden(&sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"textDocument/semanticTokens/full\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///virt/farben.sss\"}}}");
    BIS_json_wert_t* daten = bis_json_objekt_feld(bis_json_objekt_feld(antwort, "result"), "data");
    g64 anzahl = bis_json_feld_anzahl(daten);
    TEST_ANNAHME(anzahl > 0 && anzahl % 5 == 0, "Daten in Fünfergruppen");

    // Zurückrechnen in »zeile:spalte art merkmale«
    static char alle[16384];
    g64 n = 0;
    g64 zeile = 0;
    g64 spalte = 0;
    for (g64 i = 0; i < anzahl; i += 5)
    {
        g64 w[5];
        for (g32 k = 0; k < 5; ++k)
        {
            w[k] = bis_json_ganz_wert(bis_json_feld_element(daten, i + k), -1);
        }
        TEST_ANNAHME(w[0] > 0 || w[1] > 0 || i == 0, "Einträge müssen aufsteigen, ohne Doppelte");
        zeile += w[0];
        spalte = w[0] > 0 ? w[1] : spalte + w[1];
        n += snprintf(alle + n, sizeof(alle) - (size_t)n, "[%d:%d+%d %s %d]",
            (int)zeile + 1, (int)spalte, (int)w[2],
            bis_json_text_wert(bis_json_feld_element(arten, w[3])).daten, (int)w[4]);
    }

    // Zeile (ab 1), Spalte in UTF-16, Länge, Art, Merkmale (1 Deklaration, 2 nur lesbar, 4 mitgeliefert)
    static const char* const soll[] = {
        "[1:0+7 interface 1]", "[1:21+4 method 1]", "[1:39+3 type 4]",
        "[2:0+6 struct 1]", "[2:22+5 property 1]",
        "[3:0+5 enum 1]", "[3:20+3 enumMember 1]",
        "[4:0+6 variable 3]",
        "[5:5+7 interface 0]", "[5:17+6 struct 0]", "[5:26+4 method 1]", "[5:59+5 property 0]",
        "[6:0+11 function 1]", "[6:16+1 parameter 1]", "[6:21+1 typeParameter 1]", "[6:28+1 typeParameter 0]",
        "[7:0+5 function 1]", "[7:10+4 parameter 1]",
        "[9:4+4 variable 1]", "[9:17+11 function 0]", "[9:29+6 variable 2]", "[9:42+4 method 0]",
        "[10:8+1 variable 1]", "[10:27+1 variable 0]",
        "[11:9+1 parameter 0]", "[11:15+3 enumMember 0]",
        // »werk« ist eine Variable
        "[10:19+4 variable 0]", "[12:9+4 variable 0]",
        // »wert« ist auch ein Schlüsselwort, hier aber ein Feld
        "[14:22+4 property 1]", "[15:37+4 property 0]",
    };
    for (g32 i = 0; i < (g32)(sizeof(soll) / sizeof(soll[0])); ++i)
    {
        if (strstr(alle, soll[i]) == NULL)
        {
            printf("\n  fehlt %s in %s\n", soll[i], alle);
            return prüfung_ergebnis_fehlschlag(__FILE__, __LINE__, bis_text("Erwarteter Eintrag fehlt"));
        }
    }
    TEST_ANNAHME(strstr(alle, "[5:36+3 ") == NULL && strstr(alle, "[5:50+3 ") == NULL, "»ego« bleibt als Schlüsselwort bei der Grammatik");

    // Unbekanntes Dokument: leere Daten statt Fehler
    antwort = qs_lsp_senden(&sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"textDocument/semanticTokens/full\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///virt/gibt_es_nicht.sss\"}}}");
    daten = bis_json_objekt_feld(bis_json_objekt_feld(antwort, "result"), "data");
    TEST_ANNAHME(daten != NULL && bis_json_feld_anzahl(daten) == 0, "Leere Daten erwartet");

    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Wendet die Änderungen einer Codeaktion auf den Text des Dokuments an
static BIS_text_t
qs_lsp_anwenden(BIS_speicher_t* sp, const SPF_lsp_dokument_t* dok, const BIS_json_wert_t* edits)
{
    const BIS_text_t inhalt = dok->quelle->inhalt;
    char* neu = sp->Anfordern(sp, inhalt.größe + 8192);
    memcpy(neu, inhalt.daten, (size_t)inhalt.größe);
    g64 größe = inhalt.größe;
    g32 grenze = INT32_MAX;
    for (g64 runde = 0; runde < bis_json_feld_anzahl(edits); ++runde)
    {
        g32 beste_von = -1;
        g32 beste_bis = 0;
        BIS_text_t ersatz = {0};
        for (g64 i = 0; i < bis_json_feld_anzahl(edits); ++i)
        {
            BIS_json_wert_t* e = bis_json_feld_element(edits, i);
            BIS_json_wert_t* r = bis_json_objekt_feld(e, "range");
            g32 stellen[2];
            for (g32 k = 0; k < 2; ++k)
            {
                BIS_json_wert_t* p = bis_json_objekt_feld(r, k == 0 ? "start" : "end");
                stellen[k] = spf_lsp_position_zu_byte(dok->quelle,
                    (g32)bis_json_ganz_wert(bis_json_objekt_feld(p, "line"), 0),
                    (g32)bis_json_ganz_wert(bis_json_objekt_feld(p, "character"), 0));
            }
            if (stellen[0] < grenze && stellen[0] > beste_von)
            {
                beste_von = stellen[0];
                beste_bis = stellen[1];
                ersatz = bis_json_text_wert(bis_json_objekt_feld(e, "newText"));
            }
        }
        if (beste_von < 0)
        {
            break;
        }
        memmove(neu + beste_von + ersatz.größe, neu + beste_bis, (size_t)(größe - beste_bis));
        memcpy(neu + beste_von, ersatz.daten, (size_t)ersatz.größe);
        größe += ersatz.größe - (beste_bis - beste_von);
        grenze = beste_von;
    }
    neu[größe] = '\0';
    return bis_text(neu);
}

typedef struct QS_korrektur_t
{
    BIS_text_t text; // Quelltext nach Anwenden der Korrektur
    g32 angebote;
} QS_korrektur_t;

// Fragt die Korrekturen für das ganze Dokument an und wendet die erste an, deren Titel `titel` enthält.
// Ohne passendes Angebot bleibt `text` leer; `titel_liste` erhält alle Angebote.
static QS_korrektur_t
qs_lsp_korrektur(
    BIS_speicher_t* sp,
    SPF_lsp_server_t* server,
    const char* uri,
    const char* titel,
    char* titel_liste,
    g64 liste_größe)
{
    QS_korrektur_t erg = {0};
    SPF_lsp_dokument_t* dok = spf_lsp_dokument_suchen_uri(server, bis_text((char*)uri));
    if (dok == NULL || dok->quelle == NULL)
    {
        return erg;
    }
    char frage[4096];
    snprintf(frage, sizeof(frage),
        "{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"textDocument/codeAction\",\"params\":{\"textDocument\":{"
        "\"uri\":\"%s\"},\"range\":{\"start\":{\"line\":0,\"character\":0},\"end\":{\"line\":999,"
        "\"character\":0}},\"context\":{\"diagnostics\":[]}}}", uri);
    BIS_json_wert_t* liste = bis_json_objekt_feld(qs_lsp_senden(sp, server, frage), "result");

    g64 n = 0;
    titel_liste[0] = '\0';
    erg.angebote = (g32)bis_json_feld_anzahl(liste);
    BIS_json_wert_t* edits = NULL;
    for (g64 i = 0; i < bis_json_feld_anzahl(liste); ++i)
    {
        BIS_json_wert_t* a = bis_json_feld_element(liste, i);
        BIS_text_t t = bis_json_text_wert(bis_json_objekt_feld(a, "title"));
        n += snprintf(titel_liste + n, (size_t)(liste_größe - n), "[%.*s]", (int)t.größe, t.daten);
        if (edits == NULL && strstr(t.daten, titel) != NULL)
        {
            edits = bis_json_objekt_feld(
                bis_json_objekt_feld(bis_json_objekt_feld(a, "edit"), "changes"), uri);
        }
    }
    if (edits == NULL)
    {
        return erg;
    }

    erg.text = qs_lsp_anwenden(sp, dok, edits);
    return erg;
}

static g32
qs_lsp_fehlerzahl(const SPF_lsp_dokument_t* dok)
{
    g32 erg = 0;
    for (g32 i = 0; dok != NULL && i < bis_feld_anzahl(dok->diagnostik->meldungen); ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(dok->diagnostik->meldungen, i);
        erg += m->fehler->schwere == SPF_DIAGNOSTIK_SCHWERE_FEHLER;
    }
    return erg;
}

// Öffnet `quelle`, wendet die Korrektur an und verlangt danach ein fehlerfreies Dokument
static w32
qs_lsp_behebt(
    BIS_speicher_t* sp, SPF_lsp_server_t* server, const char* uri, const char* quelle, const char* titel)
{
    SPF_lsp_dokument_t* dok = qs_lsp_dokument_öffnen(sp, server, uri, bis_text((char*)quelle));
    if (qs_lsp_fehlerzahl(dok) == 0)
    {
        printf("\n  Quelle hat keinen Fehler: %s\n", quelle);
        return false;
    }
    char liste[4096];
    QS_korrektur_t k = qs_lsp_korrektur(sp, server, uri, titel, liste, sizeof(liste));
    if (k.text.größe == 0)
    {
        printf("\n  »%s« nicht angeboten, nur: %s\n", titel, liste);
        return false;
    }
    dok = qs_lsp_dokument_öffnen(sp, server, uri, k.text);
    if (qs_lsp_fehlerzahl(dok) != 0)
    {
        printf("\n  Nach »%s« noch fehlerhaft:\n%s\n", titel, k.text.daten);
        return false;
    }
    return true;
}

Prüfung_Ergebnis
lsp_prüfer_korrekturen_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 1);

    BIS_json_wert_t* antwort = qs_lsp_senden(
        &sp, &server, "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}");
    TEST_ANNAHME(bis_json_objekt_feld(bis_json_objekt_feld(bis_json_objekt_feld(antwort, "result"),
        "capabilities"), "codeActionProvider") != NULL, "codeActionProvider muss gemeldet werden");

    const char* uri = "file:///virt/korrektur.sss";
#define BEHEBT(TITEL, QUELLE) \
    TEST_ANNAHME(qs_lsp_behebt(&sp, &server, uri, QUELLE, TITEL), "Korrektur " TITEL)

    // Fehlende Zweige: alle Arten von Nutzdaten, der letzte Zweig ohne Punkt
    BEHEBT("Fehlende Zweige",
        "F || variante { Leer. Kreis | G32. Paar | (G32; G32). Feld | { a | G32. b | G32. }. }\n"
        "A || (f | F) -> G32\n{\n    ergo weiche f\n    {\n        /Leer => 1\n    }.\n}\n");
    BEHEBT("Fehlende Zweige",
        "F || variante { Rot. Blau. }\nA || (f | F) { weiche f { /Rot => { } } }\n");
    BEHEBT("Fehlende Zweige", "A || (b | Bool) -> G32 { weiche b { wahr => ergo 1. } ergo 0. }\n");
    BEHEBT("Fehlende Zweige", "A || (n | G32) -> G32 { ergo weiche n { 1 => 2. }. }\n");
    BEHEBT("Fehlende Zweige", "A || (b | Bool) { weiche b {\n    } }\n");

    // `..` im Muster
    BEHEBT("..",
        "F || variante { Feld | { a | G32. b | G32. }. }\n"
        "A || (f | F) -> G32 { weiche f { /Feld { /a = x } => ergo x. } ergo 0. }\n");
    BEHEBT("..",
        "P || schablone { a | G32. b | G32. }\n"
        "A || (p | P) -> G32 { weiche p { { /a = x; } => ergo x. } ergo 0. }\n");

    // Ähnliche Namen: Variable, Datentyp, Feld, Methode, Modulmitglied
    BEHEBT("»zahler« durch »zähler«", "A || () -> G32 { zähler | G32 = 1. ergo zahler. }\n");
    BEHEBT("»Punk« durch »Punkt«", "Punkt || schablone { x | G32. }\nA || (p | Punk) { }\n");
    BEHEBT("»brete« durch »breite«",
        "P || schablone { breite | G32. }\nA || (p | P) -> G32 { ergo p/brete. }\n");
    BEHEBT("»Flache« durch »Fläche«",
        "P || schablone { b | G32. }\nimpl P { Fläche || (*ego) -> G32 { ergo ego/b. } }\n"
        "A || (p | P) -> G32 { ergo p/Flache(). }\n");
    BEHEBT("»Rott« durch »Rot«", "F || variante { Rot. Blau. }\nA || () { f | F = /Rott. }\n");
    // 4-Byte-UTF-8 (Emoji): darf beim Zerlegen keinen Vorzeichen-Überlauf auslösen (sss-tyk)
    BEHEBT("»🚀zähler« durch »🚀zähler1«", "A || () -> G32 { 🚀zähler1 | G32 = 1. ergo 🚀zähler. }\n");

    // Passendes #import: Bibliothek, auch über die einbindende Datei
    BEHEBT("#import \"std/speicher.sss\".",
        "## Kopf\n\nA || () { puffer | [64]N8. w | Arenawirt = Arenawirt/Neu(puffer). }\n");
    BEHEBT("#import \"std/c.sss\".", "A || (n | CGanz) -> CGanz { ergo n. }\n");
    // Generische Deklaration der Bibliothek
    BEHEBT("#import \"std/kern.sss\".", "A || (o | Option[G32]) { }\n");

    // Statt der Operatoren zum Schieben: Klammern genau um den Ausdruck oder eine Seite fallen weg
    static const struct { char* quelle; char* danach; } schieben[] =
    {
        { "A || (x | N32) -> N32 { ergo (x |> 8) % 256. }\n",
          "Bit || #import \"std/bit.sss\".\n\nA || (x | N32) -> N32 { ergo Bit/SchiebeRechts(x; 8) % 256. }\n" },
        { "B || #import \"std/bit.sss\".\nA || (x | N32) -> N32 { ergo N32(x <| (3 + 1)). }\n",
          "B || #import \"std/bit.sss\".\nA || (x | N32) -> N32 { ergo N32(B/SchiebeLinks(x; 3 + 1)). }\n" },
        { "#import \"std/bit.sss\".\nA || (x | N32) -> N32 { ergo (x + 1) <| 2. }\n",
          "#import \"std/bit.sss\".\nA || (x | N32) -> N32 { ergo SchiebeLinks(x + 1; 2). }\n" },
        // nicht in den Blockkommentar am Anfang und nicht in ein `#wenn`
        { "##(\n  Kopf\n##)\n\n#wenn wahr { C || #import \"std/c.sss\". }\nA || (x | N32) -> N32 { ergo x <| 1. }\n",
          "##(\n  Kopf\n##)\n\nBit || #import \"std/bit.sss\".\n\n#wenn wahr { C || #import \"std/c.sss\". }\n"
          "A || (x | N32) -> N32 { ergo Bit/SchiebeLinks(x; 1). }\n" },
    };
    char angebote[4096];
    for (g32 i = 0; i < (g32)(sizeof(schieben) / sizeof(schieben[0])); ++i)
    {
        TEST_ANNAHME(qs_lsp_behebt(&sp, &server, uri, schieben[i].quelle, "Schiebe"), schieben[i].quelle);
        qs_lsp_dokument_öffnen(&sp, &server, uri, bis_text(schieben[i].quelle));
        QS_korrektur_t s = qs_lsp_korrektur(&sp, &server, uri, "Schiebe", angebote, sizeof(angebote));
        TEST_ANNAHME(bis_text_ist_gleich(s.text, bis_text(schieben[i].danach)), s.text.daten);
    }

    // Die Zeile landet hinter vorhandenen Einbindungen
    qs_lsp_dokument_öffnen(&sp, &server, uri, bis_text(
        "## Kopf\n#import \"std/c.sss\".\n\nA || () { puffer | [64]N8. w | Arenawirt = Arenawirt/Neu(puffer). }\n"));
    char liste[4096];
    QS_korrektur_t k = qs_lsp_korrektur(&sp, &server, uri, "std/speicher.sss", liste, sizeof(liste));
    TEST_ANNAHME(k.text.größe > 0 && qs_text_enthält(k.text, "#import \"std/c.sss\".\n#import \"std/speicher.sss\".\n"),
        "Die Zeile gehört hinter die vorhandenen");

    // Nichts Ähnliches und nirgends deklariert: kein Angebot
    qs_lsp_dokument_öffnen(&sp, &server, uri, bis_text("A || () -> G32 { ergo völlig_unbekannt_xyz. }\n"));
    k = qs_lsp_korrektur(&sp, &server, uri, "x", liste, sizeof(liste));
    TEST_ANNAHME_GL_G32(0, k.angebote, "Ohne Kandidaten kein Angebot");

    // Aus dem Arbeitsordner: relativer Pfad; Programme werden nicht vorgeschlagen
    char voll[4096];
    char wurzel[4096];
    g64 länge = 0;
    TEST_ANNAHME(bis_bs_vollständiger_pfad("t/lsp_arbeitsbereich", voll, (g64)sizeof(voll)), "Prüfordner fehlt");
    spf_lsp_pfad_zu_uri(bis_text(voll), wurzel, (g64)sizeof(wurzel), &länge);
    char init[8192];
    snprintf(init, sizeof(init),
        "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"rootUri\":\"%s\"}}", wurzel);
    qs_lsp_senden(&sp, &server, init);

    char neu[4200];
    snprintf(neu, sizeof(neu), "%s/unter/neu.sss", wurzel);
    TEST_ANNAHME(qs_lsp_behebt(&sp, &server, neu, "A || () -> G32 { ergo GRENZE. }\n", "#lade \"../mod.sss\""),
        "Relativer Pfad aus dem Arbeitsordner");
    qs_lsp_dokument_öffnen(&sp, &server, neu, bis_text("A || (p | Punkt) { }\n"));
    k = qs_lsp_korrektur(&sp, &server, neu, "haupt.sss", liste, sizeof(liste));
    TEST_ANNAHME(k.text.größe == 0, "Ein Programm mit »Ausführen« wird nicht geladen");

#undef BEHEBT
    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Dokumentation zum ersten Vorkommen von `suche` (beginnt mit dem Namen)
static w32
qs_dok_ist(BIS_speicher_t* sp, const SPF_dok_datei_t* datei, const char* suche, const char* erwartet)
{
    const char* stelle = strstr(datei->inhalt.daten, suche);
    if (stelle == NULL) return false;
    BIS_text_t text = spf_dokumentation_zu(sp, datei, (g32)(stelle - datei->inhalt.daten));
    return bis_text_ist_gleich(text, bis_text((char*)erwartet));
}

Prüfung_Ergebnis
lsp_prüfer_dokumentation_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);

    // 1. Zuordnung der Kommentare zu Namen
    SPF_dok_datei_t datei;
    spf_dokumentation_lesen(&sp, &datei, bis_text(
        "##* eins\r\n"
        "##*\r\n"
        "##*   - zwei\r\n"
        "A || 1.\n"
        "##* lose\n"
        "\n"
        "B || 2.\n"
        "##* unterbrochen\n"
        "## gewöhnlich\n"
        "C || 3.\n"
        "D || 4.   ##* dahinter\n"
        "E || 5.\n"
        "##(* Kopf\n"
        "    erste\n"
        "      tiefer\n"
        "\n"
        "    ##( innen ##)\n"
        "##)\n"
        "F || 6.\n"
        "##(* kurz ##) G || 7.\n"
        "x, y | G32.   ##* beide\n"
        "R || (p | G32) { }   ##* Routine\n"
        "s |= »##* kein Kommentar«.\n"
        "H || 8.\n"
        "##(\n"
        "##* im Block\n"
        "##)\n"
        "I || 9.\n"
        "##*davor\n"
        "mit ort | Ort.   ##(* und dahinter ##)\n"));

    TEST_ANNAHME(qs_dok_ist(&sp, &datei, "A ||", "eins\n\n  - zwei"), "Zeilen davor gehören zusammen");
    TEST_ANNAHME(qs_dok_ist(&sp, &datei, "B ||", ""), "Leerzeile trennt");
    TEST_ANNAHME(qs_dok_ist(&sp, &datei, "C ||", ""), "Gewöhnlicher Kommentar trennt");
    TEST_ANNAHME(qs_dok_ist(&sp, &datei, "D ||", "dahinter"), "Kommentar am Zeilenende");
    TEST_ANNAHME(qs_dok_ist(&sp, &datei, "E ||", ""), "Kommentar am Zeilenende gilt nicht für die nächste Zeile");
    TEST_ANNAHME(qs_dok_ist(&sp, &datei, "F ||", "Kopf\nerste\n  tiefer\n\n##( innen ##)"), "Block ohne Einrückung");
    TEST_ANNAHME(qs_dok_ist(&sp, &datei, "G ||", "kurz"), "Block in derselben Zeile davor");
    TEST_ANNAHME(qs_dok_ist(&sp, &datei, "x, y", "beide"), "Erster Name einer Mehrfach-Deklaration");
    TEST_ANNAHME(qs_dok_ist(&sp, &datei, "y | G32", "beide"), "Zweiter Name einer Mehrfach-Deklaration");
    TEST_ANNAHME(qs_dok_ist(&sp, &datei, "p | G32", ""), "Parameter in der Zeile der Routine");
    TEST_ANNAHME(qs_dok_ist(&sp, &datei, "H ||", ""), "»##*« in einem Text");
    TEST_ANNAHME(qs_dok_ist(&sp, &datei, "I ||", ""), "»##*« in einem Blockkommentar");
    TEST_ANNAHME(qs_dok_ist(&sp, &datei, "ort |", "davor\nund dahinter"), "Davor und dahinter bei »mit«");

    // 2. Hover und Completion, auch für Namen aus einer anderen Datei
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 1);

    qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\",\"params\":{\"textDocument\":{"
        "\"uri\":\"file:///tmp/dok_modul.sss\",\"languageId\":\"sss\",\"version\":1,"
        "\"text\":\"##(* Ein Punkt\\n    der Ebene ##)\\n"
        "Punkt || schablone\\n{\\n"
        "    x | G32.   ##* nach rechts\\n"
        "}\\n"
        "Maß || vertrag\\n{\\n"
        "    ##* Länge in Punkten\\n"
        "    Länge || (ego) -> G32.\\n"
        "}\\n"
        "impl Maß für Punkt\\n{\\n"
        "    Länge || (ego) -> G32 { ergo ego/x. }\\n"
        "}\\n\"}}}");

    // Zeile 1: ##* Startet hier
    // Zeile 2: Ausführen || () -> G32 {
    // Zeile 3:     p | Punkt.
    // Zeile 4:     ergo p/x + p/Länge().
    BIS_json_wert_t* auf = qs_lsp_senden(
        &sp, &server,
        "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\",\"params\":{\"textDocument\":{"
        "\"uri\":\"file:///tmp/dok_haupt.sss\",\"languageId\":\"sss\",\"version\":1,"
        "\"text\":\"#lade \\\"dok_modul.sss\\\"\\n"
        "##* Startet hier\\n"
        "Ausführen || () -> G32 {\\n"
        "    p | Punkt.\\n"
        "    ergo p/x + p/Länge().\\n"
        "}\\n\"}}}");
    TEST_ANNAHME_GL_G32(
        0, bis_json_feld_anzahl(bis_json_objekt_feld(bis_json_objekt_feld(auf, "params"), "diagnostics")),
        "Dokument muss fehlerfrei sein");

    struct { g32 zeile, zeichen; const char* erwartet; } hover[] = {
        { 2, 1,  "Startet hier" },
        { 3, 9,  "Ein Punkt\nder Ebene" },
        { 4, 11, "nach rechts" },
        { 4, 17, "Länge in Punkten" }, // Umsetzung erbt von der Vertragsmethode
    };
    for (g32 i = 0; i < (g32)(sizeof(hover) / sizeof(hover[0])); ++i)
    {
        char anfrage[512];
        snprintf(
            anfrage, sizeof(anfrage),
            "{\"jsonrpc\":\"2.0\",\"id\":20,\"method\":\"textDocument/hover\",\"params\":{"
            "\"textDocument\":{\"uri\":\"file:///tmp/dok_haupt.sss\"},\"position\":{\"line\":%d,\"character\":%d}}}",
            hover[i].zeile, hover[i].zeichen);
        BIS_json_wert_t* h = qs_lsp_senden(&sp, &server, anfrage);
        BIS_text_t wert = bis_json_text_wert(bis_json_objekt_feld(bis_json_objekt_feld(bis_json_objekt_feld(h, "result"), "contents"), "value"));
        TEST_ANNAHME(qs_text_enthält(wert, hover[i].erwartet), (char*)hover[i].erwartet);
    }

    // Completion hinter »p/« und global
    struct { g32 zeile, zeichen; const char* name; const char* erwartet; } liste[] = {
        { 4, 11, "x", "nach rechts" },
        { 3, 4,  "Punkt", "Ein Punkt\nder Ebene" },
        { 3, 4,  "Ausführen", "Startet hier" },
    };
    for (g32 i = 0; i < (g32)(sizeof(liste) / sizeof(liste[0])); ++i)
    {
        char anfrage[512];
        snprintf(
            anfrage, sizeof(anfrage),
            "{\"jsonrpc\":\"2.0\",\"id\":21,\"method\":\"textDocument/completion\",\"params\":{"
            "\"textDocument\":{\"uri\":\"file:///tmp/dok_haupt.sss\"},\"position\":{\"line\":%d,\"character\":%d}}}",
            liste[i].zeile, liste[i].zeichen);
        BIS_json_wert_t* c = qs_lsp_senden(&sp, &server, anfrage);
        BIS_json_wert_t* items = bis_json_objekt_feld(bis_json_objekt_feld(c, "result"), "items");
        w32 gefunden = false;
        for (g32 k = 0; k < (g32)bis_json_feld_anzahl(items); ++k)
        {
            BIS_json_wert_t* e = bis_json_feld_element(items, k);
            if (bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(e, "label")), bis_text((char*)liste[i].name)))
            {
                BIS_text_t wert = bis_json_text_wert(bis_json_objekt_feld(bis_json_objekt_feld(e, "documentation"), "value"));
                gefunden = bis_text_ist_gleich(wert, bis_text((char*)liste[i].erwartet));
            }
        }
        TEST_ANNAHME(gefunden, (char*)liste[i].name);
    }

    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// --- Umbauten -----------------------------------------------------------------------------------

typedef struct QS_umbau_t
{
    const char* quelle; // `⟦…⟧` ist die Markierung (leer: der Cursor)
    const char* soll;   // erwarteter Text danach; NULL: nicht angeboten
    const char* titel;  // muss im Titel vorkommen; NULL: egal
} QS_umbau_t;

static w32
qs_lsp_umbau(BIS_speicher_t* sp, SPF_lsp_server_t* server, const char* art, const QS_umbau_t* fall)
{
    const char* auf = strstr(fall->quelle, "⟦");
    const char* zu = strstr(fall->quelle, "⟧");
    if (auf == NULL || zu == NULL)
    {
        return false;
    }
    g64 klammer = (g64)strlen("⟦");
    g32 von = (g32)(auf - fall->quelle);
    g32 bis = (g32)(zu - auf - klammer) + von;
    char* quelle = sp->Anfordern(sp, (g64)strlen(fall->quelle) + 1);
    snprintf(quelle, strlen(fall->quelle) + 1, "%.*s%.*s%s",
        (int)von, fall->quelle, (int)(bis - von), auf + klammer, zu + strlen("⟧"));

    const char* uri = "file:///virt/umbau.sss";
    SPF_lsp_dokument_t* dok = qs_lsp_dokument_öffnen(sp, server, uri, bis_text(quelle));
    // Nur der Fall »fehlerhafte Datei« darf Fehler haben
    if (qs_lsp_fehlerzahl(dok) != 0 && (fall->soll != NULL || strstr(quelle, "gibt_es_nicht") == NULL))
    {
        printf("\n  Quelle hat Fehler: %s\n", quelle);
        return false;
    }

    SPF_quelle_position_t a = spf_quelle_position(dok->quelle, von);
    SPF_quelle_position_t b = spf_quelle_position(dok->quelle, bis);
    char frage[1024];
    snprintf(frage, sizeof(frage),
        "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"textDocument/codeAction\",\"params\":{\"textDocument\":{"
        "\"uri\":\"%s\"},\"range\":{\"start\":{\"line\":%d,\"character\":%d},\"end\":{\"line\":%d,"
        "\"character\":%d}},\"context\":{\"diagnostics\":[],\"only\":[\"%s\"]}}}", uri,
        (int)a.zeile - 1, (int)a.spalte_utf16 - 1, (int)b.zeile - 1, (int)b.spalte_utf16 - 1, art);
    BIS_json_wert_t* liste = bis_json_objekt_feld(qs_lsp_senden(sp, server, frage), "result");

    const BIS_json_wert_t* angebot = NULL;
    BIS_text_t titel = bis_text("");
    for (g64 i = 0; i < bis_json_feld_anzahl(liste); ++i)
    {
        BIS_json_wert_t* eintrag = bis_json_feld_element(liste, i);
        if (strcmp(bis_json_text_wert(bis_json_objekt_feld(eintrag, "kind")).daten, art) == 0)
        {
            angebot = eintrag;
            titel = bis_json_text_wert(bis_json_objekt_feld(eintrag, "title"));
        }
    }
    if (fall->soll == NULL)
    {
        if (angebot != NULL)
        {
            printf("\n  Dürfte nicht angeboten werden: %s\n%s\n", titel.daten, quelle);
        }
        return angebot == NULL;
    }
    if (angebot == NULL)
    {
        printf("\n  Nicht angeboten:\n%s\n", fall->quelle);
        return false;
    }
    if (fall->titel != NULL && strstr(titel.daten, fall->titel) == NULL)
    {
        printf("\n  Titel »%s« ohne »%s«:\n%s\n", titel.daten, fall->titel, fall->quelle);
        return false;
    }
    BIS_text_t neu = qs_lsp_anwenden(sp, dok, bis_json_objekt_feld(
        bis_json_objekt_feld(bis_json_objekt_feld(angebot, "edit"), "changes"), uri));
    if (strcmp(neu.daten, fall->soll) != 0)
    {
        printf("\n  Erwartet:\n%s\n  Erhalten:\n%s\n", fall->soll, neu.daten);
        return false;
    }
    dok = qs_lsp_dokument_öffnen(sp, server, uri, neu);
    return qs_lsp_fehlerzahl(dok) == 0;
}

#define QS_F "F || (a | G32) -> G32 { ergo a. }\n"
#define QS_A(RUMPF) QS_F "A || (a | G32; b | G32) -> G32\n{\n" RUMPF "}\n"

Prüfung_Ergebnis
lsp_prüfer_umbauten_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 1);
    qs_lsp_senden(&sp, &server, "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}");

    static const QS_umbau_t ziehen[] = {
        // Klammern gehören dazu oder nicht
        { QS_A("    ergo ⟦(a + b)⟧ * 2.\n"), QS_A("    neu |= a + b.\n    ergo neu * 2.\n"), NULL },
        { QS_A("    ergo (⟦a + b⟧) * 2.\n"), QS_A("    neu |= a + b.\n    ergo neu * 2.\n"), NULL },
        // Der Typ wird ausgeschrieben, wenn er sonst ein anderer wäre
        { "A || (n | G64) -> G64\n{\n    summe | G64 = n + ⟦1000⟧.\n    ergo summe.\n}\n",
          "A || (n | G64) -> G64\n{\n    neu | G64 = 1000.\n    summe | G64 = n + neu.\n    ergo summe.\n}\n", NULL },
        // Ein Literal rechnet im Typ seiner Umgebung; `neu |= 0,1.` wäre ein D32
        { "A || (e | D64) -> D64\n{\n    ergo e + ⟦0,1⟧.\n}\n",
          "A || (e | D64) -> D64\n{\n    neu | D64 = 0,1.\n    ergo e + neu.\n}\n", NULL },
        { "A || () -> D64\n{\n    ergo ⟦0,1⟧.\n}\n", "A || () -> D64\n{\n    neu | D64 = 0,1.\n    ergo neu.\n}\n", NULL },
        { "A || () -> D64\n{\n    x | D64 = ⟦0,1⟧ * 3,0.\n    ergo x.\n}\n",
          "A || () -> D64\n{\n    neu | D64 = 0,1.\n    x | D64 = neu * 3,0.\n    ergo x.\n}\n", NULL },
        { "A || () -> D64\n{\n    ergo ⟦0,1 + 0,1⟧.\n}\n", "A || () -> D64\n{\n    neu | D64 = 0,1 + 0,1.\n    ergo neu.\n}\n", NULL },
        { "F || (a | D64) -> D64 { ergo a. }\nA || () -> D64\n{\n    ergo F(⟦0,1 + 0,1⟧).\n}\n", NULL, NULL },
        // Eine ganze Anweisung, ein Typname, eine Konstante ohne feste Umgebung
        { QS_A("    ⟦F(a)⟧.\n    ergo 0.\n"), NULL, NULL },
        { "S || variante { Gut. Schlecht. }\nA || () -> S\n{\n    ergo ⟦S⟧/Gut.\n}\n", NULL, NULL },
        { "PI || 3,14159.\nF || (a | D64) -> D64 { ergo a. }\nA || () -> D64\n{\n    ergo F(⟦PI⟧).\n}\n", NULL, NULL },
        // Zahlen unter sich rechnen in G32
        { "A || () -> N8\n{\n    x | N8 = ⟦250⟧ +% 10.\n    ergo x.\n}\n", NULL, NULL },
        { "A || (g | N8) -> Bool\n{\n    ergo ⟦g +% 10⟧ == 4.\n}\n", NULL, NULL },
        { "A || (g | N8) -> Bool\n{\n    ergo g +% ⟦10⟧ == 4.\n}\n", NULL, NULL },
        { "A || (g | N8) -> N8\n{\n    u | N8 = ⟦g +% 10⟧.\n    ergo u.\n}\n",
          "A || (g | N8) -> N8\n{\n    neu |= g +% 10.\n    u | N8 = neu.\n    ergo u.\n}\n", NULL },
        // Alle Vorkommen der Anweisung
        { QS_A("    ergo ⟦a * b⟧ + a*b.\n"), QS_A("    neu |= a * b.\n    ergo neu + neu.\n"), "(2 Vorkommen)" },
        // Die nächste Anweisung bleibt
        { QS_A("    c |= ⟦a * b⟧.\n    ergo c + a * b.\n"), QS_A("    neu |= a * b.\n    c |= neu.\n    ergo c + a * b.\n"), NULL },
        // Aufrufe werden nicht zusammengelegt
        { QS_A("    ergo ⟦F(a)⟧ + F(a).\n"), QS_A("    neu |= F(a).\n    ergo neu + F(a).\n"), "(1 von 2 Vorkommen)" },
        // Was nach einem Aufruf steht, liefe vor ihm
        { QS_A("    ergo F(a) + ⟦a * 2⟧.\n"), NULL, NULL },
        { QS_A("    ergo ⟦a + 1⟧ + F(a).\n"), QS_A("    neu |= a + 1.\n    ergo neu + F(a).\n"), NULL },
        // Ein vorgezogener Aufruf darf vorher Gelesenes nicht ändern können
        { QS_A("    ergo a + ⟦F(b)⟧.\n"), QS_A("    neu |= F(b).\n    ergo a + neu.\n"), NULL },
        { "z | G32 = 1.\nÄndere || () -> G32 { z = 2. ergo 1. }\nA || () -> G32\n{\n    ergo z + ⟦Ändere()⟧.\n}\n", NULL, NULL },
        { "Setze || (p | *G32) -> G32 { *p = 2. ergo 1. }\nA || () -> G32\n{\n    x | G32 = 1.\n    ergo x + ⟦Setze(&x)⟧.\n}\n", NULL, NULL },
        // Nur manchmal oder mehrfach ausgewertet
        { QS_A("    wenn b != 0 ∧ ⟦a : b⟧ > 1 { ergo 1. }\n    ergo 0.\n"), NULL, NULL },
        { QS_A("    i | G32 = 0.\n    solange i < ⟦a + b⟧ { i += 1. }\n    ergo i.\n"), NULL, NULL },
        { QS_A("    wenn a == 0 { ergo 1. } sonst wenn ⟦b : a⟧ == 1 { ergo 2. }\n    ergo 0.\n"), NULL, NULL },
        { QS_A("    wenn ⟦a + b⟧ == 0 { ergo 1. }\n    ergo 0.\n"),
          QS_A("    neu |= a + b.\n    wenn neu == 0 { ergo 1. }\n    ergo 0.\n"), NULL },
        // Orte sind keine Werte
        { "P || schablone { x | G32. }\nA || () -> G32\n{\n    p | P.\n    ⟦p/x⟧ = 1.\n    ergo p/x.\n}\n", NULL, NULL },
        { "Setze || (p | *G32) { *p = 2. }\nA || () -> G32\n{\n    x | G32 = 1.\n    Setze(&⟦x⟧).\n    ergo x.\n}\n", NULL, NULL },
        { "P || schablone { x | G32. }\nimpl P { Zähle || (*ego) { ego/x += 1. } }\nA || () -> G32\n{\n    p | P.\n    ⟦p⟧/Zähle().\n    ergo p/x.\n}\n", NULL, NULL },
        // Orte einer Mehrfachbindung stehen vor dem Aufruf fest und werden nicht gelesen (sss-kb6g)
        { "T || (a | G32) -> (G32; G32) { ergo a; a. }\nF || (n | G32) -> G32 { ergo n. }\nA || (a | G32) -> G32\n{\n    f | [9]G32.\n    x | G32 = 1.\n    (x); * = T(⟦F(a)⟧).\n    ergo x.\n}\n",
          "T || (a | G32) -> (G32; G32) { ergo a; a. }\nF || (n | G32) -> G32 { ergo n. }\nA || (a | G32) -> G32\n{\n    f | [9]G32.\n    x | G32 = 1.\n    neu |= F(a).\n    (x); * = T(neu).\n    ergo x.\n}\n", NULL },
        { "T || (a | G32) -> (G32; G32) { ergo a; a. }\nF || (n | G32) -> G32 { ergo n. }\nA || (a | G32) -> G32\n{\n    f | [9]G32.\n    x | G32 = 1.\n    f[⟦a + 1⟧]; y |= T(1).\n    ergo y.\n}\n",
          "T || (a | G32) -> (G32; G32) { ergo a; a. }\nF || (n | G32) -> G32 { ergo n. }\nA || (a | G32) -> G32\n{\n    f | [9]G32.\n    x | G32 = 1.\n    neu |= a + 1.\n    f[neu]; y |= T(1).\n    ergo y.\n}\n", NULL },
        { "T || (a | G32) -> (G32; G32) { ergo a; a. }\nF || (n | G32) -> G32 { ergo n. }\nA || (a | G32) -> G32\n{\n    f | [9]G32.\n    x | G32 = 1.\n    ⟦f[a]⟧; y |= T(1).\n    ergo y.\n}\n",
          NULL, NULL },
        // Kein Ausdruck, kein freier Name, fehlerhafte Datei
        { QS_A("    ergo ⟦a +⟧ b.\n"), NULL, NULL },
        { QS_A("    neu |= 1.\n    ergo ⟦a + b⟧ + neu.\n"), QS_A("    neu |= 1.\n    neu2 |= a + b.\n    ergo neu2 + neu.\n"), NULL },
        { QS_A("    ergo ⟦a + b⟧ + gibt_es_nicht.\n"), NULL, NULL },
        // In einer Zeile
        { "A || (a | G32) -> G32 { ergo ⟦a + 1⟧. }\n", "A || (a | G32) -> G32 { neu |= a + 1. ergo neu. }\n", NULL },
        // Mehrere Rückgaben
        { "T || (a | G32) -> (G32; G32) { ergo a; a. }\nA || () -> (G32; G32)\n{\n    ergo ⟦T(1)⟧.\n}\n", NULL, NULL },
    };
    for (size_t i = 0; i < sizeof(ziehen) / sizeof(ziehen[0]); ++i)
    {
        if (!qs_lsp_umbau(&sp, &server, "refactor.extract", &ziehen[i])) { printf("\n  ziehen %d\n", (int)i); TEST_ANNAHME(false, "Herausziehen"); }
    }

    static const QS_umbau_t setzen[] = {
        // Von der Deklaration oder einer Verwendung aus, mit Klammern
        { QS_A("    ⟦⟧x |= a + b.\n    ergo x * 2.\n"), QS_A("    ergo (a + b) * 2.\n"), "»x«" },
        { QS_A("    x |= a + b.\n    ergo ⟦⟧x * 2.\n"), QS_A("    ergo (a + b) * 2.\n"), NULL },
        { QS_A("    ⟦⟧x | G32 = 5.\n    ergo x + x.\n"), QS_A("    ergo 5 + 5.\n"), NULL },
        { QS_A("    ⟦⟧x |= a + b.    ## bleibt\n    ergo F(x).\n"), QS_A("    ## bleibt\n    ergo F(a + b).\n"), NULL },
        { "A || (a | G32) -> G32 { ⟦⟧x |= a + 1. ergo x. }\n", "A || (a | G32) -> G32 { ergo a + 1. }\n", NULL },
        // Geändert, Adresse genommen, Aufruf im Anfangswert, nie verwendet, Parameter
        { QS_A("    ⟦⟧x |= a.\n    x = 2.\n    ergo x.\n"), NULL, NULL },
        { "Setze || (p | *G32) { *p = 2. }\nA || () -> G32\n{\n    ⟦⟧x | G32 = 1.\n    Setze(&x).\n    ergo x.\n}\n", NULL, NULL },
        { QS_A("    ⟦⟧x |= F(a).\n    ergo x.\n"), NULL, NULL },
        { QS_A("    ⟦⟧x |= a.\n    ergo b.\n"), NULL, NULL },
        { QS_A("    ergo ⟦⟧a.\n"), NULL, NULL },
        // Als Ziel einer Mehrfachbindung neu belegt
        { "T || (a | G32) -> (G32; G32) { ergo a; a. }\nF || (n | G32) -> G32 { ergo n. }\nA || (a | G32) -> G32\n{\n    f | [9]G32.\n    x | G32 = 1.\n    ⟦⟧y |= x.\n    (x); f[0] = T(2).\n    ergo y.\n}\n",
          NULL, NULL },
        { "T || (a | G32) -> (G32; G32) { ergo a; a. }\nF || (n | G32) -> G32 { ergo n. }\nA || (a | G32) -> G32\n{\n    f | [9]G32.\n    x | G32 = 1.\n    ⟦⟧i |= a + 1.\n    f[i]; y |= T(2).\n    ergo y.\n}\n",
          "T || (a | G32) -> (G32; G32) { ergo a; a. }\nF || (n | G32) -> G32 { ergo n. }\nA || (a | G32) -> G32\n{\n    f | [9]G32.\n    x | G32 = 1.\n    f[a + 1]; y |= T(2).\n    ergo y.\n}\n", NULL },
        // Der Anfangswert liest, was sich danach ändert
        { QS_A("    y |= a.\n    ⟦⟧x |= y.\n    y = 2.\n    ergo x + y.\n"), NULL, NULL },
        { QS_A("    y |= a.\n    s |= b.\n    ⟦⟧x |= y.\n    für i | 0..3 { s += x. y += 1. }\n    ergo s.\n"), NULL, NULL },
        { "z | G32 = 1.\nÄndere || () { z = 2. }\nA || () -> G32\n{\n    ⟦⟧x |= z.\n    Ändere().\n    ergo x.\n}\n", NULL, NULL },
        { "z | G32 = 1.\nA || () -> G32\n{\n    ⟦⟧x |= z.\n    ergo x.\n}\n",
          "z | G32 = 1.\nA || () -> G32\n{\n    ergo z.\n}\n", NULL },
        // Die eingesetzte Dezimalzahl rechnete genauer als die Variable
        { "A || (e | D64) -> D64\n{\n    ⟦⟧x |= 0,1.\n    ergo e + x.\n}\n", NULL, NULL },
        { "A || () -> D64\n{\n    ⟦⟧x |= 0,1.\n    y | D64 = x + x.\n    ergo y.\n}\n", NULL, NULL },
        { "A || (e | D64) -> D64\n{\n    ⟦⟧x | D64 = 0,1.\n    ergo e + x.\n}\n", "A || (e | D64) -> D64\n{\n    ergo e + 0,1.\n}\n", NULL },
        { "A || () -> D64\n{\n    ⟦⟧x |= 0,1.\n    ergo x.\n}\n", NULL, NULL },
        { "A || () -> D64\n{\n    ⟦⟧x |= 0,1.\n    ergo x + x.\n}\n", NULL, NULL },
        { "A || (n | G64) -> G64\n{\n    ⟦⟧x | G64 = 1000.\n    ergo n + x.\n}\n",
          "A || (n | G64) -> G64\n{\n    ergo n + 1000.\n}\n", NULL },
        { QS_A("    ⟦⟧x |= 5.\n    ergo F(x).\n"), QS_A("    ergo F(5).\n"), NULL },
        { "A || () -> N8\n{\n    ⟦⟧x | N8 = 250.\n    y | N8 = x +% 10.\n    ergo y.\n}\n", NULL, NULL },
        { QS_A("    ⟦⟧x | G32 = 16bFF000000.\n    ergo F(x).\n"), NULL, NULL },
        { "A || (g | N8) -> Bool\n{\n    ⟦⟧u | N8 = g +% 10.\n    ergo u == 4.\n}\n", NULL, NULL },
        { "A || (g | N8) -> Bool\n{\n    ⟦⟧u | N8 = 250.\n    ergo u +% g == 4.\n}\n", NULL, NULL },
        // Ohne den Typ der Variable rechnete die Stelle anders
        { "A || () -> G64\n{\n    ⟦⟧x | G64 = 100000.\n    y |= x * x.\n    ergo y.\n}\n", NULL, NULL },
        // Was anhalten kann, muss weiterhin ausgewertet werden
        { QS_A("    ⟦⟧x |= a : b.\n    wenn a > 0 { ergo x. }\n    ergo 0.\n"), NULL, NULL },
        { QS_A("    ⟦⟧x |= a : b.\n    ergo x.\n"), QS_A("    ergo a : b.\n"), NULL },
    };
    for (size_t i = 0; i < sizeof(setzen) / sizeof(setzen[0]); ++i)
    {
        if (!qs_lsp_umbau(&sp, &server, "refactor.inline", &setzen[i])) { printf("\n  setzen %d\n", (int)i); TEST_ANNAHME(false, "Einsetzen"); }
    }

    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// --- Generische Typen mit `#wenn` ---------------------------------------------------------------

Prüfung_Ergebnis
lsp_prüfer_generik_wenn_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 1);
    qs_lsp_senden(&sp, &server, "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}");

    static const char* quelle =
        "Messwert || [T] schablone\n"
        "{\n"
        "    f_wert | T.\n"
        "    #wenn T == G32 { f_dann | G64. } sonst #wenn T == Text { f_sonst_wenn | T. } sonst { f_ander | T. }\n"
        "}\n"
        "Ding || [T] variante\n"
        "{\n"
        "    Eins | T.\n"
        "    #wenn T == G32 { FallDann. } sonst { FallSonst | { f_eintrag | T. #wenn T == Text { f_tief | T. } }. }\n"
        "}\n"
        "Ausführen || () {}\n";
    SPF_lsp_dokument_t* dok = qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/generik.sss", bis_text((char*)quelle));
    TEST_ANNAHME(dok != NULL && dok->verzeichnis != NULL && qs_lsp_fehlerzahl(dok) == 0, "Quelle muss fehlerfrei sein");

    static const char* namen[] = {
        "f_wert", "f_dann", "f_sonst_wenn", "f_ander", "Eins", "FallDann", "FallSonst", "f_eintrag", "f_tief",
    };
    for (size_t i = 0; i < sizeof(namen) / sizeof(namen[0]); ++i)
    {
        const char* ort = strstr(quelle, namen[i]);
        const SPF_name_stelle_t* s = ort != NULL
            ? spf_verzeichnis_stelle_bei(dok->verzeichnis, dok->quelle->name, (g32)(ort - quelle))
            : NULL;
        if (s == NULL || !s->ist_deklaration || !bis_text_ist_gleich(s->name, bis_text((char*)namen[i])))
        {
            printf("\n  Deklaration fehlt im Verzeichnis: %s\n", namen[i]);
            TEST_ANNAHME(false, "Name fehlt");
        }
    }

    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// --- Inaktive `#wenn`-Zweige ausgrauen ----------------------------------------------------------

static BIS_json_wert_t*
qs_lsp_öffnen_diagnosen(
    BIS_speicher_t* sp,
    SPF_lsp_server_t* server,
    const char* uri,
    const char* text)
{
    BIS_json_schreiber_t anfrage;
    bis_json_schreiber_init(&anfrage, server->bs);
    bis_json_schreiber_cstr(&anfrage,
        "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\",\"params\":{\"textDocument\":{\"uri\":");
    bis_json_schreiber_str(&anfrage, bis_text((char*)uri));
    bis_json_schreiber_cstr(&anfrage, ",\"languageId\":\"sss\",\"version\":1,\"text\":");
    bis_json_schreiber_str(&anfrage, bis_text((char*)text));
    bis_json_schreiber_cstr(&anfrage, "}}}");

    BIS_json_schreiber_t ausgabe;
    bis_json_schreiber_init(&ausgabe, server->bs);
    spf_lsp_nachricht_verarbeiten(server, bis_json_schreiber_text(&anfrage), &ausgabe);
    BIS_json_wert_t* erg = qs_lsp_frame_parsen(sp, bis_json_schreiber_text(&ausgabe));
    bis_json_schreiber_zerstören(&anfrage);
    bis_json_schreiber_zerstören(&ausgabe);
    return bis_json_objekt_feld(bis_json_objekt_feld(erg, "params"), "diagnostics");
}

static BIS_json_wert_t*
qs_lsp_ändern_diagnosen(
    BIS_speicher_t* sp,
    SPF_lsp_server_t* server,
    const char* uri,
    g64 version,
    const char* text)
{
    BIS_json_schreiber_t anfrage;
    bis_json_schreiber_init(&anfrage, server->bs);
    bis_json_schreiber_cstr(&anfrage,
        "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didChange\",\"params\":{\"textDocument\":{\"uri\":");
    bis_json_schreiber_str(&anfrage, bis_text((char*)uri));
    bis_json_schreiber_cstr(&anfrage, ",\"version\":");
    bis_json_schreiber_ganz(&anfrage, version);
    bis_json_schreiber_cstr(&anfrage, "},\"contentChanges\":[{\"text\":");
    bis_json_schreiber_str(&anfrage, bis_text((char*)text));
    bis_json_schreiber_cstr(&anfrage, "}]}}");

    BIS_json_schreiber_t ausgabe;
    bis_json_schreiber_init(&ausgabe, server->bs);
    spf_lsp_nachricht_verarbeiten(server, bis_json_schreiber_text(&anfrage), &ausgabe);
    BIS_json_wert_t* erg = qs_lsp_frame_parsen(sp, bis_json_schreiber_text(&ausgabe));
    bis_json_schreiber_zerstören(&anfrage);
    bis_json_schreiber_zerstören(&ausgabe);
    return bis_json_objekt_feld(bis_json_objekt_feld(erg, "params"), "diagnostics");
}

static w32
qs_diag_ist_inaktiv(const BIS_json_wert_t* d)
{
    if (d == NULL || bis_json_ganz_wert(bis_json_objekt_feld(d, "severity"), 0) != 4)
    {
        return false;
    }
    const BIS_json_wert_t* tags = bis_json_objekt_feld(d, "tags");
    if (tags == NULL || bis_json_feld_anzahl(tags) < 1 ||
        bis_json_ganz_wert(bis_json_feld_element(tags, 0), 0) != 1)
    {
        return false;
    }
    return bis_text_ist_gleich(bis_json_text_wert(bis_json_objekt_feld(d, "code")), bis_text("inaktiver-zweig"));
}

static g32
qs_inaktive_zählen(const BIS_json_wert_t* diags, g32* fehler_anz)
{
    g32 inaktiv = 0;
    g32 fehler = 0;
    g64 anz = bis_json_feld_anzahl(diags);
    for (g64 i = 0; i < anz; ++i)
    {
        const BIS_json_wert_t* d = bis_json_feld_element(diags, i);
        if (qs_diag_ist_inaktiv(d))
        {
            inaktiv += 1;
        }
        else if (bis_json_ganz_wert(bis_json_objekt_feld(d, "severity"), 0) == 1)
        {
            fehler += 1;
        }
    }
    if (fehler_anz != NULL) *fehler_anz = fehler;
    return inaktiv;
}

static w32
qs_hat_inaktiven_bereich(
    const BIS_json_wert_t* diags,
    g32 sz, g32 sc, g32 ez, g32 ec)
{
    g64 anz = bis_json_feld_anzahl(diags);
    for (g64 i = 0; i < anz; ++i)
    {
        const BIS_json_wert_t* d = bis_json_feld_element(diags, i);
        if (!qs_diag_ist_inaktiv(d))
        {
            continue;
        }
        const BIS_json_wert_t* r = bis_json_objekt_feld(d, "range");
        const BIS_json_wert_t* s = bis_json_objekt_feld(r, "start");
        const BIS_json_wert_t* e = bis_json_objekt_feld(r, "end");
        if (bis_json_ganz_wert(bis_json_objekt_feld(s, "line"), -1) == sz &&
            bis_json_ganz_wert(bis_json_objekt_feld(s, "character"), -1) == sc &&
            bis_json_ganz_wert(bis_json_objekt_feld(e, "line"), -1) == ez &&
            bis_json_ganz_wert(bis_json_objekt_feld(e, "character"), -1) == ec)
        {
            return true;
        }
    }
    return false;
}

Prüfung_Ergebnis
lsp_prüfer_inaktive_wenn_zweige_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 1);
    qs_lsp_senden(&sp, &server, "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"capabilities\":{}}}");

    // 1. Einfaches `#wenn unwahr { ... }` ohne `sonst` und `#wenn wahr { ... } sonst { ... }`
    {
        static const char* q =
            "#wenn unwahr\n"
            "{\n"
            "    a | G32 = 1.\n"
            "}\n"
            "#wenn wahr\n"
            "{\n"
            "    b | G32 = 2.\n"
            "}\n"
            "sonst\n"
            "{\n"
            "    b | G32 = 3.\n"
            "}\n";
        BIS_json_wert_t* d = qs_lsp_öffnen_diagnosen(&sp, &server, "file:///virt/inaktiv_einfach.sss", q);
        g32 fehler = 0;
        TEST_ANNAHME_GL_G32(2, qs_inaktive_zählen(d, &fehler), "Genau zwei inaktive Zweige erwartet");
        TEST_ANNAHME_GL_G32(0, fehler, "Keine Fehler erwartet");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d, 1, 0, 3, 1), "dann-Zweig Zeilen 1..3 muss ausgegraut sein");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d, 8, 0, 11, 1), "sonst-Zweig Zeilen 8..11 muss ausgegraut sein");
    }

    // 2. `sonst #wenn`-Ketten in allen drei Ausgängen (1. Zweig, 2. Zweig, letztes `sonst`)
    {
        // Erster Zweig aktiv -> kompletter `sonst #wenn ... sonst ...`-Rest ist EIN Bereich ohne Überlappung
        static const char* q1 =
            "#wenn wahr\n"
            "{\n"
            "    x | G32 = 1.\n"
            "}\n"
            "sonst #wenn wahr\n"
            "{\n"
            "    x | G32 = 2.\n"
            "}\n"
            "sonst\n"
            "{\n"
            "    x | G32 = 3.\n"
            "}\n";
        BIS_json_wert_t* d1 = qs_lsp_öffnen_diagnosen(&sp, &server, "file:///virt/inaktiv_kette1.sss", q1);
        g32 fehler = 0;
        TEST_ANNAHME_GL_G32(1, qs_inaktive_zählen(d1, &fehler), "Kette 1: genau ein zusammengefasster inaktiver Rest");
        TEST_ANNAHME_GL_G32(0, fehler, "Kette 1: keine Fehler");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d1, 4, 0, 11, 1), "Kette 1: sonst #wenn ... sonst { ... } ab Zeile 4");

        // Mittlerer Zweig aktiv -> erster `{ ... }` und abschließendes `sonst { ... }` ausgegraut
        static const char* q2 =
            "#wenn unwahr\n"
            "{\n"
            "    x | G32 = 1.\n"
            "}\n"
            "sonst #wenn wahr\n"
            "{\n"
            "    x | G32 = 2.\n"
            "}\n"
            "sonst\n"
            "{\n"
            "    x | G32 = 3.\n"
            "}\n";
        BIS_json_wert_t* d2 = qs_lsp_öffnen_diagnosen(&sp, &server, "file:///virt/inaktiv_kette2.sss", q2);
        TEST_ANNAHME_GL_G32(2, qs_inaktive_zählen(d2, &fehler), "Kette 2: zwei inaktive Zweige");
        TEST_ANNAHME_GL_G32(0, fehler, "Kette 2: keine Fehler");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d2, 1, 0, 3, 1), "Kette 2: erster Zweig ausgegraut");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d2, 8, 0, 11, 1), "Kette 2: letztes sonst ausgegraut");

        // Letztes `sonst` aktiv -> erster und zweiter `{ ... }` ausgegraut
        static const char* q3 =
            "#wenn unwahr\n"
            "{\n"
            "    x | G32 = 1.\n"
            "}\n"
            "sonst #wenn unwahr\n"
            "{\n"
            "    x | G32 = 2.\n"
            "}\n"
            "sonst\n"
            "{\n"
            "    x | G32 = 3.\n"
            "}\n";
        BIS_json_wert_t* d3 = qs_lsp_öffnen_diagnosen(&sp, &server, "file:///virt/inaktiv_kette3.sss", q3);
        TEST_ANNAHME_GL_G32(2, qs_inaktive_zählen(d3, &fehler), "Kette 3: zwei inaktive Zweige");
        TEST_ANNAHME_GL_G32(0, fehler, "Kette 3: keine Fehler");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d3, 1, 0, 3, 1), "Kette 3: erster Zweig ausgegraut");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d3, 5, 0, 7, 1), "Kette 3: zweiter Zweig ausgegraut");
    }

    // 3. Verschachtelte `#wenn`: im aktiven Zweig einzeln, im inaktiven nicht doppelt
    {
        static const char* q =
            "#wenn wahr\n"
            "{\n"
            "    #wenn unwahr { a | G32 = 1. }\n"
            "}\n"
            "sonst\n"
            "{\n"
            "    #wenn wahr { b | G32 = 2. } sonst { b | G32 = 3. }\n"
            "}\n";
        BIS_json_wert_t* d = qs_lsp_öffnen_diagnosen(&sp, &server, "file:///virt/inaktiv_schachtel.sss", q);
        g32 fehler = 0;
        TEST_ANNAHME_GL_G32(2, qs_inaktive_zählen(d, &fehler), "Schachtelung: genau zwei Bereiche (innen aktiv + außen inaktiv)");
        TEST_ANNAHME_GL_G32(0, fehler, "Schachtelung: keine Fehler");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d, 2, 17, 2, 33), "Innerer inaktiver Zweig ausgegraut");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d, 4, 0, 7, 1), "Äußerer sonst-Zweig ohne Doppeln ausgegraut");
    }

    // 4. Alle erlaubten Stellen: Routine, Schablone, Variante (samt Feldern), impl, fremd & Konstanten + didChange
    {
        static const char* q_eins =
            "STUFE || 1.\n"
            "S || schablone { #wenn STUFE == 1 { ok | G32. } sonst { weg | G32. } }\n"
            "V || variante { #wenn STUFE == 2 { Aus. } sonst { An | { #wenn unwahr { f | G32. } g | G32. }. } }\n"
            "impl S { #wenn unwahr { Alt || (*ego) -> G32 { ergo 0. } } }\n"
            "Bib || #bibliothek »c«.\n"
            "fremd Bib { #wenn unwahr { FremdAlt || () -> G32. } }\n"
            "R || () -> G32 { #wenn SICHERHEITSMODUS == /Debug { ergo 1. } sonst { ergo 2. } }\n";
        BIS_json_wert_t* d = qs_lsp_öffnen_diagnosen(&sp, &server, "file:///virt/inaktiv_orte.sss", q_eins);
        g32 fehler = 0;
        TEST_ANNAHME_GL_G32(6, qs_inaktive_zählen(d, &fehler), "Alle 6 inaktiven Zweige über alle Konstrukte erwartet");
        TEST_ANNAHME_GL_G32(0, fehler, "Orte: keine Fehler");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d, 1, 48, 1, 68), "schablone: sonst ausgegraut");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d, 2, 33, 2, 41), "variante: dann ausgegraut");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d, 2, 70, 2, 82), "variante-Felder: dann ausgegraut");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d, 3, 22, 3, 58), "impl: dann ausgegraut");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d, 5, 25, 5, 51), "fremd: dann ausgegraut");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d, 6, 62, 6, 79), "Routine: sonst ausgegraut");

        // Live-Änderung: STUFE von 1 auf 2 -> inaktiver Zweig in Schablone kippt um
        static const char* q_zwei =
            "STUFE || 2.\n"
            "S || schablone { #wenn STUFE == 1 { ok | G32. } sonst { weg | G32. } }\n";
        BIS_json_wert_t* d2 = qs_lsp_ändern_diagnosen(&sp, &server, "file:///virt/inaktiv_orte.sss", 2, q_zwei);
        TEST_ANNAHME_GL_G32(1, qs_inaktive_zählen(d2, &fehler), "Nach didChange genau ein inaktiver Zweig");
        TEST_ANNAHME_GL_G32(0, fehler, "Nach didChange keine Fehler");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d2, 1, 34, 1, 47), "Nach didChange ist nun der dann-Zweig ausgegraut");
    }

    // 5. Host-Plattform (`BETRIEBSSYSTEM`): genau der nicht zutreffende Zweig wird ausgegraut
    {
        static const char* q =
            "#wenn BETRIEBSSYSTEM == /Windows { p | G32 = 1. }\n"
            "sonst #wenn BETRIEBSSYSTEM == /Linux { p | G32 = 2. }\n"
            "sonst { #fehler »unbekannt« }\n";
        BIS_json_wert_t* d = qs_lsp_öffnen_diagnosen(&sp, &server, "file:///virt/inaktiv_bs.sss", q);
        g32 fehler = 0;
        g32 inaktiv = qs_inaktive_zählen(d, &fehler);
        TEST_ANNAHME_GL_G32(0, fehler, "BETRIEBSSYSTEM: keine Fehler");
#ifdef _WIN32
        TEST_ANNAHME_GL_G32(1, inaktiv, "Windows: gesamter sonst-Rest ausgegraut");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d, 1, 0, 2, 29), "Windows: Zeilen 1..2 ausgegraut");
#else
        TEST_ANNAHME_GL_G32(2, inaktiv, "Linux: Windows-Zweig und letztes sonst ausgegraut");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d, 0, 33, 0, 49), "Linux: Windows-Zweig ausgegraut");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d, 2, 0, 2, 29), "Linux: letztes sonst ausgegraut");
#endif
    }

    // 6. Abhängige `#wenn` in Generik werden NICHT ausgegraut (auch nach Ausprägung); unabhängige darin schon
    {
        static const char* q =
            "Kiste || [T] schablone\n"
            "{\n"
            "    wert | T.\n"
            "    #wenn T == G32 { ganz | G32. } sonst { ander | T. }\n"
            "    #wenn unwahr { nie | G32. }\n"
            "}\n"
            "Nutze || () -> G32 { k | Kiste[G32]. ergo k/ganz. }\n";
        BIS_json_wert_t* d = qs_lsp_öffnen_diagnosen(&sp, &server, "file:///virt/inaktiv_generik.sss", q);
        g32 fehler = 0;
        TEST_ANNAHME_GL_G32(1, qs_inaktive_zählen(d, &fehler), "Nur das unabhängige #wenn in der Generik wird ausgegraut");
        TEST_ANNAHME_GL_G32(0, fehler, "Generik: keine Fehler");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d, 4, 17, 4, 31), "Unabhängiger Zweig in Generik ausgegraut");
    }

    // 7. Fehlerhafte oder zyklische Bedingungen werden nicht fälschlich ausgegraut; gültige daneben schon
    {
        static const char* q =
            "#wenn GIBT_ES_NICHT { a | G32 = 1. }\n"
            "#wenn unwahr { b | G32 = 2. }\n";
        BIS_json_wert_t* d = qs_lsp_öffnen_diagnosen(&sp, &server, "file:///virt/inaktiv_fehler.sss", q);
        g32 fehler = 0;
        TEST_ANNAHME_GL_G32(1, qs_inaktive_zählen(d, &fehler), "Nur das fehlerfrei entschiedene #wenn wird ausgegraut");
        TEST_ANNAHME(fehler >= 1, "Unbekannte Bedingung muss Fehler melden");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d, 1, 13, 1, 29), "Gültiger inaktiver Zweig neben fehlerhaftem ausgegraut");

        static const char* zyklus =
            "#wenn A { B || wahr. }\n"
            "#wenn B { A || wahr. }\n";
        BIS_json_wert_t* dz = qs_lsp_öffnen_diagnosen(&sp, &server, "file:///virt/inaktiv_zyklus.sss", zyklus);
        TEST_ANNAHME_GL_G32(0, qs_inaktive_zählen(dz, &fehler), "Zyklische #wenn dürfen nicht ausgegraut werden");
        TEST_ANNAHME(fehler >= 1, "Zyklus muss Fehler melden");
    }

    // 8. `#lade`-Abgrenzung: inaktive Zweige einer geladenen Datei gehören nicht in die Hauptdatei
    {
        static const char* teil =
            "#wenn unwahr { geheim | G32 = 1. }\n"
            "WERT || 42.\n";
        BIS_json_wert_t* dt = qs_lsp_öffnen_diagnosen(&sp, &server, "file:///virt/inaktiv_teil.sss", teil);
        g32 fehler = 0;
        TEST_ANNAHME_GL_G32(1, qs_inaktive_zählen(dt, &fehler), "Geladene Datei selbst zeigt ihren inaktiven Zweig");
        TEST_ANNAHME_GL_G32(0, fehler, "Teil: keine Fehler");

        static const char* haupt =
            "#lade \"inaktiv_teil.sss\"\n"
            "Ausführen || () -> G32 { ergo WERT. }\n";
        BIS_json_wert_t* dh = qs_lsp_öffnen_diagnosen(&sp, &server, "file:///virt/inaktiv_haupt.sss", haupt);
        TEST_ANNAHME_GL_G32(0, qs_inaktive_zählen(dh, &fehler), "Hauptdatei darf keine inaktiven Zweige aus #lade enthalten");
        TEST_ANNAHME_GL_G32(0, fehler, "Haupt: keine Fehler");
    }

    // 9. UTF-16-Spalten mit Umlauten/Emoji und leerer inaktiver Zweig
    {
        static const char* q =
            "😀 || 1. #wenn unwahr { }\n";
        // "😀" = 2 UTF-16-Einheiten -> "😀 || 1. #wenn unwahr " = 2 + 20 = 22, "{ }" = 22..25
        BIS_json_wert_t* d = qs_lsp_öffnen_diagnosen(&sp, &server, "file:///virt/inaktiv_utf16.sss", q);
        g32 fehler = 0;
        TEST_ANNAHME_GL_G32(1, qs_inaktive_zählen(d, &fehler), "Leerer inaktiver Zweig nach Emoji");
        TEST_ANNAHME_GL_G32(0, fehler, "UTF-16: keine Fehler");
        TEST_ANNAHME(qs_hat_inaktiven_bereich(d, 0, 22, 0, 25), "UTF-16-Spalten hinter Emoji (22..25) müssen stimmen");
    }

    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
lsp_prüfer_mit_block_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 1);
    qs_lsp_senden(&sp, &server, "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}");

    // 1. Gebundener mit-Block mit Option[Teiler]: Hover, Definition, Completion & Referenzen
    {
        const char* uri = "file:///virt/mit_block_lsp.sss";
        static const char* q =
            "Kern || #import \"std/kern.sss\".\n"
            "mit Kern.\n"
            "Teiler || schablone { abschnitt | G32. }\n"
            "impl MitRahmen für Teiler { Beende || (*ego) { } }\n"
            "impl Teiler { Nächster || (*ego) { ego/abschnitt += 1. } }\n"
            "ÖffneTeiler || () -> Option[Teiler] { ergo /Etwas({ /abschnitt = 0 }). }\n"
            "Ausführen || ()\n"
            "{\n"
            "    mit teiler |= ÖffneTeiler()\n"
            "    {\n"
            "        teiler/Nächster().\n"
            "        x | G32 = teiler/abschnitt.\n"
            "    }\n"
            "}\n";
        BIS_json_wert_t* dliste = qs_lsp_öffnen_diagnosen(&sp, &server, uri, q);
        TEST_ANNAHME(dliste != NULL && dliste->art == BIS_JSON_FELD && bis_json_feld_anzahl(dliste) == 0,
            "Gültiger mit-Block darf keine LSP-Diagnosen erzeugen");

        // Hover auf `teiler` in Zeile 10 ("        teiler/Nächster().") -> Typ Teiler
        char req[1024];
        snprintf(req, sizeof(req),
            "{\"jsonrpc\":\"2.0\",\"id\":10,\"method\":\"textDocument/hover\","
            "\"params\":{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":10,\"character\":10}}}", uri);
        BIS_json_wert_t* hover = qs_lsp_senden(&sp, &server, req);
        BIS_text_t hover_val = bis_json_text_wert(
            bis_json_objekt_feld(bis_json_objekt_feld(bis_json_objekt_feld(hover, "result"), "contents"), "value"));
        TEST_ANNAHME(qs_text_enthält(hover_val, "Teiler"),
            "Hover auf gebundenem mit-Rahmen muss ausgepackten Typ 'Teiler' zeigen");

        // Definition von `teiler` in Zeile 10 -> Zeile 8 ("    mit teiler |= ...")
        snprintf(req, sizeof(req),
            "{\"jsonrpc\":\"2.0\",\"id\":11,\"method\":\"textDocument/definition\","
            "\"params\":{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":10,\"character\":10}}}", uri);
        BIS_json_wert_t* def = qs_lsp_senden(&sp, &server, req);
        BIS_json_wert_t* def_start = bis_json_objekt_feld(
            bis_json_objekt_feld(bis_json_objekt_feld(def, "result"), "range"), "start");
        TEST_ANNAHME_GL_G32(8, (g32)bis_json_ganz_wert(bis_json_objekt_feld(def_start, "line"), -1),
            "Definition von 'teiler' muss auf Zeile 8 (mit teiler |= ...) zeigen");

        // Member-Completion nach `teiler/`
        snprintf(req, sizeof(req),
            "{\"jsonrpc\":\"2.0\",\"id\":12,\"method\":\"textDocument/completion\","
            "\"params\":{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":10,\"character\":15}}}", uri);
        BIS_json_wert_t* comp_member = qs_lsp_senden(&sp, &server, req);
        BIS_json_wert_t* items_member = bis_json_objekt_feld(bis_json_objekt_feld(comp_member, "result"), "items");
        TEST_ANNAHME(qs_completion_hat_label(items_member, "Nächster"),
            "Completion nach 'teiler/' muss Methode 'Nächster' anbieten");
        TEST_ANNAHME(qs_completion_hat_label(items_member, "abschnitt"),
            "Completion nach 'teiler/' muss Feld 'abschnitt' anbieten");

        // Lokale Completion für `teiler` im Rumpf
        snprintf(req, sizeof(req),
            "{\"jsonrpc\":\"2.0\",\"id\":13,\"method\":\"textDocument/completion\","
            "\"params\":{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":10,\"character\":11}}}", uri);
        BIS_json_wert_t* comp_lokal = qs_lsp_senden(&sp, &server, req);
        BIS_json_wert_t* items_lokal = bis_json_objekt_feld(bis_json_objekt_feld(comp_lokal, "result"), "items");
        TEST_ANNAHME(qs_completion_hat_label(items_lokal, "teiler"),
            "Completion im Rumpf muss gebundene Variable 'teiler' anbieten");

        // Referenzen für `teiler` (Zeile 8, 10, 11 = 3 Stellen)
        snprintf(req, sizeof(req),
            "{\"jsonrpc\":\"2.0\",\"id\":14,\"method\":\"textDocument/references\","
            "\"params\":{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":10,\"character\":10},"
            "\"context\":{\"includeDeclaration\":true}}}", uri);
        BIS_json_wert_t* refs = qs_lsp_senden(&sp, &server, req);
        BIS_json_wert_t* ref_liste = bis_json_objekt_feld(refs, "result");
        TEST_ANNAHME(ref_liste != NULL && ref_liste->art == BIS_JSON_FELD && bis_json_feld_anzahl(ref_liste) == 3,
            "Referenzen auf 'teiler' müssen Deklaration und beide Verwendungen (3 Stellen) finden");
    }

    // 2. `mit Farbe.` und geerbte Felder im Muster: Verweise zeigen auf Fall und Feld, nicht auf Zwischenschritte
    {
        const char* uri = "file:///virt/mit_typ_lsp.sss";
        static const char* q =
            "Farbe || variante { Rot. Grün. }\n"
            "A || schablone { x | G32. }\n"
            "V || vertrag { F || (*ego) -> G32. }\n"
            "impl V für A { F || (*ego) -> G32 { ergo ego/x. } }\n"
            "S || schablone { mit a | A. }\n"
            "mit Farbe.\n"
            "G || (v | *dyn V) -> G32 { ergo v/F(). }\n"
            "R || (s | *S; f | Farbe = Rot) -> G32 {\n"
            "    g | Farbe = Rot.\n"
            "    ergo G(s) + weiche *s { { /x = 1 } => 1. _ => 2. }.\n"
            "}\n";
        BIS_json_wert_t* dliste = qs_lsp_öffnen_diagnosen(&sp, &server, uri, q);
        TEST_ANNAHME(dliste != NULL && dliste->art == BIS_JSON_FELD && bis_json_feld_anzahl(dliste) == 0,
            "»mit Farbe.« darf keine LSP-Diagnosen erzeugen");
        static const struct { g32 zeile, spalte, anzahl; const char* meldung; } stellen[] = {
            { 0, 20, 3, "Fall 'Rot': Deklaration und zwei Verwendungen" },
            { 1, 17, 3, "Feld 'x': Deklaration, Methode und Muster" },
            { 2, 15, 3, "Methode 'F': Vertrag, impl und Aufruf" },
            { 4, 21, 1, "Eingebettetes Feld 'a' steht nur in der Schablone" },
        };
        for (size_t i = 0; i < sizeof(stellen) / sizeof(stellen[0]); ++i)
        {
            char req[512];
            snprintf(req, sizeof(req),
                "{\"jsonrpc\":\"2.0\",\"id\":15,\"method\":\"textDocument/references\","
                "\"params\":{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":%d,\"character\":%d},"
                "\"context\":{\"includeDeclaration\":true}}}", uri, stellen[i].zeile, stellen[i].spalte);
            BIS_json_wert_t* liste = bis_json_objekt_feld(qs_lsp_senden(&sp, &server, req), "result");
            g32 anzahl = liste != NULL && liste->art == BIS_JSON_FELD ? (g32)bis_json_feld_anzahl(liste) : -1;
            TEST_ANNAHME_GL_G32(stellen[i].anzahl, anzahl, stellen[i].meldung);
        }
    }

    // 3. Diagnose bei fehlendem MitRahmen im LSP
    {
        const char* uri = "file:///virt/mit_block_fehler_lsp.sss";
        static const char* q =
            "Ausführen || ()\n"
            "{\n"
            "    mit 123 { }\n"
            "}\n";
        BIS_json_wert_t* dliste = qs_lsp_öffnen_diagnosen(&sp, &server, uri, q);
        TEST_ANNAHME(dliste != NULL && dliste->art == BIS_JSON_FELD && bis_json_feld_anzahl(dliste) >= 1,
            "mit-Block ohne MitRahmen muss im LSP eine Diagnose liefern");
    }

    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
lsp_prüfer_einbetten_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;

    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 1);
    qs_lsp_senden(&sp, &server, "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}");

    // 1. Gültiges #einbetten einer Wieland-Schrift + Hover auf Konstante ([]N8)
    {
        const char* uri = "file:///virt/einbetten_ok_lsp.sss";
        static const char* q =
            "SCHRIFT || #einbetten »std/wieland/daten/Inter-Regular.ttf«.\n"
            "Ausführen || () -> N64\n"
            "{\n"
            "    ergo SCHRIFT/länge.\n"
            "}\n";
        BIS_json_wert_t* dliste = qs_lsp_öffnen_diagnosen(&sp, &server, uri, q);
        TEST_ANNAHME(dliste != NULL && dliste->art == BIS_JSON_FELD && bis_json_feld_anzahl(dliste) == 0,
            "Gültiges #einbetten darf keine LSP-Diagnosen erzeugen");

        char req[1024];
        snprintf(req, sizeof(req),
            "{\"jsonrpc\":\"2.0\",\"id\":20,\"method\":\"textDocument/hover\","
            "\"params\":{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":3,\"character\":10}}}", uri);
        BIS_json_wert_t* hover = qs_lsp_senden(&sp, &server, req);
        BIS_text_t hover_val = bis_json_text_wert(
            bis_json_objekt_feld(bis_json_objekt_feld(bis_json_objekt_feld(hover, "result"), "contents"), "value"));
        TEST_ANNAHME(qs_text_enthält(hover_val, "[]N8"),
            "Hover auf #einbetten-Konstante muss Typ '[]N8' zeigen");
    }

    // 2. Relatives #einbetten über ein LSP-In-Memory-Overlay
    {
        qs_lsp_öffnen_diagnosen(&sp, &server, "file:///virt/overlay_daten.bin", "ABCD");
        const char* uri = "file:///virt/einbetten_overlay_lsp.sss";
        static const char* q =
            "DATEN || #einbetten »overlay_daten.bin«.\n"
            "Ausführen || () -> N64 { ergo DATEN/länge. }\n";
        BIS_json_wert_t* dliste = qs_lsp_öffnen_diagnosen(&sp, &server, uri, q);
        TEST_ANNAHME(dliste != NULL && dliste->art == BIS_JSON_FELD && bis_json_feld_anzahl(dliste) == 0,
            "#einbetten über LSP-Overlay muss fehlerfrei aufgelöst werden");
    }

    // 3. Fehlende Datei meldet saubere Diagnose im LSP
    {
        const char* uri = "file:///virt/einbetten_fehler_lsp.sss";
        static const char* q =
            "Ausführen || ()\n"
            "{\n"
            "    x |= #einbetten »fehlt_im_lsp.bin«.\n"
            "}\n";
        BIS_json_wert_t* dliste = qs_lsp_öffnen_diagnosen(&sp, &server, uri, q);
        TEST_ANNAHME(dliste != NULL && dliste->art == BIS_JSON_FELD && bis_json_feld_anzahl(dliste) >= 1,
            "Fehlende Datei bei #einbetten muss im LSP eine Diagnose liefern");
    }

    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
lsp_prüfer_modulparameter_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 1);
    qs_lsp_senden(&sp, &server, "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}");

    static const char* modul =
        "Stufe || variante { Still. Laut. }\n"
        "GRUND || 2.\n"
        "##* Wie tief\n"
        "#parameter (TIEFE | N64 = GRUND * 2; STUFE | Stufe = /Still).\n"
        "HILFE || TIEFE + 1.\n"
        "Wert || () -> N64 { ergo TIEFE. }\n";
    SPF_lsp_dokument_t* m = qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/par_mod.sss", bis_text((char*)modul));
    TEST_ANNAHME(m != NULL && m->verzeichnis != NULL, "Modul muss sich öffnen lassen");
    TEST_ANNAHME_GL_G32(0, qs_lsp_fehlerzahl(m), "Modul mit #parameter ist für sich fehlerfrei");
    TEST_ANNAHME_GL_G32(0, qs_lsp_ohne_eintrag(m), "Modul: jeder Bezeichner braucht einen Eintrag");

    static const char* quelle =
        "EIGEN || 6.\n"
        "M || #import »par_mod.sss« { /TIEFE = EIGEN; /STUFE = /Laut }.\n"
        "Ausführen || () -> G32 { #ausgabe M/TIEFE ergo 0. }\n";
    SPF_lsp_dokument_t* dok = qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/par.sss", bis_text((char*)quelle));
    TEST_ANNAHME(dok != NULL && dok->verzeichnis != NULL, "Importeur muss sich öffnen lassen");
    TEST_ANNAHME_GL_G32(0, qs_lsp_fehlerzahl(dok), "Importeur ist fehlerfrei");

    // Der Name im Argument und `M/TIEFE` meinen die Deklaration in der Liste
    static const char* const stellen[] = { "TIEFE = EIGEN", "TIEFE ergo" };
    for (g32 i = 0; i < 2; ++i)
    {
        const SPF_name_stelle_t* s = spf_verzeichnis_stelle_bei(
            dok->verzeichnis, dok->quelle->name, qs_lsp_versatz(quelle, stellen[i], 0, 0));
        TEST_ANNAHME(s != NULL && qs_text_enthält(s->dekl_datei, "par_mod.sss") &&
            s->dekl_von == qs_lsp_versatz(modul, "TIEFE", 0, 0), "Der Name muss den Parameter des Moduls meinen");
    }
    const SPF_name_stelle_t* eigen = spf_verzeichnis_stelle_bei(
        dok->verzeichnis, dok->quelle->name, qs_lsp_versatz(quelle, "EIGEN;", 0, 0));
    TEST_ANNAHME(eigen != NULL && eigen->dekl_von == 0, "Der Wert meint die Konstante des Importeurs");

    BIS_json_wert_t* hover = qs_lsp_senden(&sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"textDocument/hover\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///virt/par.sss\"},\"position\":{\"line\":1,\"character\":31}}}");
    BIS_text_t hover_val = bis_json_text_wert(
        bis_json_objekt_feld(bis_json_objekt_feld(bis_json_objekt_feld(hover, "result"), "contents"), "value"));
    TEST_ANNAHME(qs_text_enthält(hover_val, "N64"), "Hover auf ein Argument zeigt den Typ des Parameters");

    // Vervollständigung in der noch offenen Liste: nur Parameter, keine anderen Namen des Moduls
    qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/par2.sss",
        bis_text("M || #import »par_mod.sss« { /TIEFE = 3; /\n"));
    BIS_json_wert_t* c = qs_lsp_senden(&sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"textDocument/completion\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///virt/par2.sss\"},\"position\":{\"line\":0,\"character\":42}}}");
    BIS_json_wert_t* items = bis_json_objekt_feld(bis_json_objekt_feld(c, "result"), "items");
    TEST_ANNAHME(qs_completion_hat_label(items, "STUFE") && qs_completion_hat_label(items, "TIEFE"),
        "Completion muss die Parameter vorschlagen");
    TEST_ANNAHME(!qs_completion_hat_label(items, "HILFE") && !qs_completion_hat_label(items, "Wert"),
        "Completion darf nur Parameter vorschlagen");

    // Programmparameter: im selben Block, mit denselben Auskünften
    static const char* ppmodul = "#programmparameter (LAUT | Bool = unwahr).\n#parameter (N | N64 = 1).\n";
    SPF_lsp_dokument_t* pm = qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/pp_mod.sss", bis_text((char*)ppmodul));
    TEST_ANNAHME_GL_G32(0, qs_lsp_fehlerzahl(pm), "Modul mit #programmparameter ist für sich fehlerfrei");
    TEST_ANNAHME_GL_G32(0, qs_lsp_ohne_eintrag(pm), "Programmparameter: jeder Bezeichner braucht einen Eintrag");
    static const char* ppquelle =
        "M || #import »pp_mod.sss« { /LAUT = EIN; /N = 2 }.\nEIN || 1 < 2.\nAusführen || () -> G32 { #ausgabe M/LAUT ergo 0. }\n";
    SPF_lsp_dokument_t* pd = qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/pp.sss", bis_text((char*)ppquelle));
    TEST_ANNAHME_GL_G32(0, qs_lsp_fehlerzahl(pd), "Programmparameter setzen ist fehlerfrei");
    TEST_ANNAHME_GL_G32(0, qs_lsp_ohne_eintrag(pd), "Argumente: jeder Bezeichner braucht einen Eintrag");
    const SPF_name_stelle_t* laut = spf_verzeichnis_stelle_bei(
        pd->verzeichnis, pd->quelle->name, qs_lsp_versatz(ppquelle, "LAUT = EIN", 0, 0));
    TEST_ANNAHME(laut != NULL && qs_text_enthält(laut->dekl_datei, "pp_mod.sss")
        && laut->dekl_von == qs_lsp_versatz(ppmodul, "LAUT", 0, 0), "Der Name meint den Programmparameter des Moduls");

    // `#lokal`: Vervollständigung hinter `Modul/` ohne lokale Namen, die Meldung führt trotzdem zur Deklaration
    static const char* lkmodul =
        "##* Geheim\n#lokal PUFFER || 4.\n#lokal { Zählung || schablone { n | G32. } }\n"
        "#parameter (#lokal TIEFE | N64 = 1).\nPlätze || () -> G32 { z | Zählung = {}. ergo PUFFER + z/n + G32(TIEFE). }\n";
    SPF_lsp_dokument_t* lm = qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/lk_mod.sss", bis_text((char*)lkmodul));
    TEST_ANNAHME_GL_G32(0, qs_lsp_fehlerzahl(lm), "Modul mit #lokal ist für sich fehlerfrei");
    TEST_ANNAHME_GL_G32(0, qs_lsp_ohne_eintrag(lm), "#lokal: jeder Bezeichner braucht einen Eintrag");
    static const char* lkquelle = "M || #import »lk_mod.sss« { /TIEFE = 2 }.\nAusführen || () -> G32 { ergo M/PUFFER. }\n";
    SPF_lsp_dokument_t* ld = qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/lk.sss", bis_text((char*)lkquelle));
    TEST_ANNAHME_GL_G32(1, qs_lsp_fehlerzahl(ld), "Nur der Zugriff ist ein Fehler, nicht das Setzen des Parameters");
    const SPF_name_stelle_t* puffer = spf_verzeichnis_stelle_bei(
        ld->verzeichnis, ld->quelle->name, qs_lsp_versatz(lkquelle, "PUFFER", 0, 0));
    TEST_ANNAHME(puffer != NULL && qs_text_enthält(puffer->dekl_datei, "lk_mod.sss"), "Definition eines lokalen Namens");
    BIS_json_wert_t* lc = qs_lsp_senden(&sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"textDocument/completion\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///virt/lk.sss\"},\"position\":{\"line\":1,\"character\":32}}}");
    BIS_json_wert_t* litems = bis_json_objekt_feld(bis_json_objekt_feld(lc, "result"), "items");
    TEST_ANNAHME(qs_completion_hat_label(litems, "Plätze"), "Completion zeigt sichtbare Namen");
    TEST_ANNAHME(!qs_completion_hat_label(litems, "PUFFER") && !qs_completion_hat_label(litems, "Zählung")
        && !qs_completion_hat_label(litems, "TIEFE"), "Completion verschweigt lokale Namen");
    BIS_json_wert_t* lh = qs_lsp_senden(&sp, &server,
        "{\"jsonrpc\":\"2.0\",\"id\":6,\"method\":\"textDocument/hover\",\"params\":{"
        "\"textDocument\":{\"uri\":\"file:///virt/lk_mod.sss\"},\"position\":{\"line\":1,\"character\":8}}}");
    TEST_ANNAHME(qs_text_enthält(bis_json_text_wert(bis_json_objekt_feld(bis_json_objekt_feld(
        bis_json_objekt_feld(lh, "result"), "contents"), "value")), "Geheim"), "Doku-Kommentar vor #lokal");

    // Typparameter: Schranke, Standardtyp und Verwendung sind auflösbar, im Importeur auch der übergebene Typ
    static const char* typmodul =
        "Z || vertrag { W || (*ego) -> G32. }\n"
        "#parameter (Element | typ | Z = S; N | N64 = 1).\n"
        "S || schablone { }\n"
        "impl Z für S { W || (*ego) -> G32 { ergo 1. } }\n"
        "F || (e | Element) -> G32 { ergo e/W(). }\n";
    SPF_lsp_dokument_t* tm = qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/typ_mod.sss", bis_text((char*)typmodul));
    TEST_ANNAHME_GL_G32(0, qs_lsp_fehlerzahl(tm), "Modul mit Typparameter ist für sich fehlerfrei");
    TEST_ANNAHME_GL_G32(0, qs_lsp_ohne_eintrag(tm), "Typmodul: jeder Bezeichner braucht einen Eintrag");
    static const char* typquelle =
        "M || #import »typ_mod.sss« { /Element = Eigen; /N = 2 }.\n"
        "Eigen || schablone { w | G32. }\n"
        "impl M2/Z für Eigen { W || (*ego) -> G32 { ergo ego/w. } }\n"
        "M2 || #import »typ_mod.sss«.\n"
        "Ausführen || () -> G32 { ergo M/F({}). }\n";
    SPF_lsp_dokument_t* td = qs_lsp_dokument_öffnen(&sp, &server, "file:///virt/typ.sss", bis_text((char*)typquelle));
    TEST_ANNAHME(td != NULL && td->verzeichnis != NULL, "Importeur mit Typargument muss sich öffnen lassen");
    const SPF_name_stelle_t* typstelle = spf_verzeichnis_stelle_bei(
        td->verzeichnis, td->quelle->name, qs_lsp_versatz(typquelle, "Eigen; /N", 0, 0));
    TEST_ANNAHME(typstelle != NULL && typstelle->dekl_von == qs_lsp_versatz(typquelle, "Eigen ||", 0, 0),
        "Der übergebene Typ meint die Deklaration des Importeurs");
    const SPF_name_stelle_t* parameter = spf_verzeichnis_stelle_bei(
        td->verzeichnis, td->quelle->name, qs_lsp_versatz(typquelle, "Element =", 0, 0));
    TEST_ANNAHME(parameter != NULL && qs_text_enthält(parameter->dekl_datei, "typ_mod.sss") &&
        parameter->dekl_von == qs_lsp_versatz(typmodul, "Element", 0, 0), "Der Name meint den Typparameter des Moduls");

    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
lsp_prüfer_vereinigung_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 1);
    qs_lsp_senden(&sp, &server, "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}");

    const char* uri = "file:///virt/vereinigung_lsp.sss";
    static const char* q =
        "ZahlBits || vereinigung\n"
        "{\n"
        "    ganz  | N32.\n"
        "    komma | D32.\n"
        "}\n"
        "Ausführen || () -> N32\n"
        "{\n"
        "    z | ZahlBits = { /komma = 1,0 }.\n"
        "    ergo z/ganz.\n"
        "}\n";
    BIS_json_wert_t* dliste = qs_lsp_öffnen_diagnosen(&sp, &server, uri, q);
    TEST_ANNAHME(dliste != NULL && dliste->art == BIS_JSON_FELD && bis_json_feld_anzahl(dliste) == 0,
        "Gültige Vereinigung darf im LSP keine Diagnosen melden");

    char req[1024];
    // Hover auf ZahlBits (Zeile 7, Spalte 10)
    snprintf(req, sizeof(req),
        "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"textDocument/hover\","
        "\"params\":{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":7,\"character\":10}}}", uri);
    BIS_json_wert_t* hover = qs_lsp_senden(&sp, &server, req);
    BIS_text_t hover_val = bis_json_text_wert(
        bis_json_objekt_feld(bis_json_objekt_feld(bis_json_objekt_feld(hover, "result"), "contents"), "value"));
    TEST_ANNAHME(qs_text_enthält(hover_val, "vereinigung") && qs_text_enthält(hover_val, "ZahlBits"),
        "Hover auf Vereinigung muss 'vereinigung' und den Namen zeigen");

    // DocumentSymbol enthält ZahlBits mit Kindern ganz & komma
    snprintf(req, sizeof(req),
        "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"textDocument/documentSymbol\","
        "\"params\":{\"textDocument\":{\"uri\":\"%s\"}}}", uri);
    BIS_json_wert_t* syms = qs_lsp_senden(&sp, &server, req);
    BIS_json_wert_t* sym_res = bis_json_objekt_feld(syms, "result");
    TEST_ANNAHME(sym_res != NULL && sym_res->art == BIS_JSON_FELD && bis_json_feld_anzahl(sym_res) >= 2,
        "documentSymbol muss ZahlBits und Ausführen enthalten");

    // Completion nach z/ (Zeile 8, Spalte 11)
    snprintf(req, sizeof(req),
        "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"textDocument/completion\","
        "\"params\":{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":8,\"character\":11}}}", uri);
    BIS_json_wert_t* comp = qs_lsp_senden(&sp, &server, req);
    BIS_json_wert_t* items = bis_json_objekt_feld(bis_json_objekt_feld(comp, "result"), "items");
    TEST_ANNAHME(qs_completion_hat_label(items, "ganz") && qs_completion_hat_label(items, "komma"),
        "Completion auf Vereinigung muss beide Felder anbieten");

    // Fehlerdiagnose im LSP (zwei Felder im Literal)
    const char* err_uri = "file:///virt/vereinigung_err_lsp.sss";
    static const char* q_err =
        "U || vereinigung { a | N32. b | D32. }\n"
        "Ausführen || () { u | U = { /a = 1; /b = 2,0 }. }\n";
    BIS_json_wert_t* err_d = qs_lsp_öffnen_diagnosen(&sp, &server, err_uri, q_err);
    TEST_ANNAHME(err_d != NULL && err_d->art == BIS_JSON_FELD && bis_json_feld_anzahl(err_d) >= 1,
        "Ungültiges Vereinigungs-Literal muss im LSP eine Diagnose liefern");

    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
lsp_prüfer_typkonstanten_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 1);
    qs_lsp_senden(&sp, &server, "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}");

    const char* uri = "file:///virt/typkonstanten_lsp.sss";
    static const char* q =
        "Farbe || schablone { r, g, b, a | N8. }\n"
        "impl Farbe\n"
        "{\n"
        "    SCHWARZ | Farbe = { /r = 0; /g = 0; /b = 0; /a = N8/MAX }.\n"
        "    WEISS   | Farbe = { /r = N8/MAX; /g = N8/MAX; /b = N8/MAX; /a = N8/MAX }.\n"
        "}\n"
        "Ausführen || () -> G32\n"
        "{\n"
        "    a | G32 = G32/MAX.\n"
        "    b | D64 = D64/EPSILON.\n"
        "    f | Farbe = Farbe/SCHWARZ.\n"
        "    ergo a.\n"
        "}\n";
    BIS_json_wert_t* dliste = qs_lsp_öffnen_diagnosen(&sp, &server, uri, q);
    TEST_ANNAHME(dliste != NULL && dliste->art == BIS_JSON_FELD && bis_json_feld_anzahl(dliste) == 0,
        "Gültige Typkonstanten dürfen im LSP keine Diagnosen melden");

    char req[1024];
    // Completion nach G32/ (Zeile 8: "    a | G32 = G32/MAX.", Spalte 18 nach '/')
    snprintf(req, sizeof(req),
        "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"textDocument/completion\","
        "\"params\":{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":8,\"character\":18}}}", uri);
    BIS_json_wert_t* comp_g32 = qs_lsp_senden(&sp, &server, req);
    BIS_json_wert_t* items_g32 = bis_json_objekt_feld(bis_json_objekt_feld(comp_g32, "result"), "items");
    TEST_ANNAHME(qs_completion_hat_label(items_g32, "MIN") &&
                 qs_completion_hat_label(items_g32, "MAX") &&
                 qs_completion_hat_label(items_g32, "BITS"),
        "Completion nach 'G32/' muss MIN, MAX und BITS anbieten");

    // Completion nach D64/ (Zeile 9: "    b | D64 = D64/EPSILON.", Spalte 18 nach '/')
    snprintf(req, sizeof(req),
        "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"textDocument/completion\","
        "\"params\":{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":9,\"character\":18}}}", uri);
    BIS_json_wert_t* comp_d64 = qs_lsp_senden(&sp, &server, req);
    BIS_json_wert_t* items_d64 = bis_json_objekt_feld(bis_json_objekt_feld(comp_d64, "result"), "items");
    TEST_ANNAHME(qs_completion_hat_label(items_d64, "MIN") &&
                 qs_completion_hat_label(items_d64, "MAX") &&
                 qs_completion_hat_label(items_d64, "MIN_POSITIV") &&
                 qs_completion_hat_label(items_d64, "EPSILON") &&
                 qs_completion_hat_label(items_d64, "UNENDLICH") &&
                 qs_completion_hat_label(items_d64, "NEG_UNENDLICH") &&
                 qs_completion_hat_label(items_d64, "NAN") &&
                 qs_completion_hat_label(items_d64, "MANTISSE_BITS") &&
                 qs_completion_hat_label(items_d64, "STELLEN"),
        "Completion nach 'D64/' muss alle Dezimalzahl-Konstanten anbieten");

    // Completion nach Farbe/ (Zeile 10: "    f | Farbe = Farbe/SCHWARZ.", Spalte 22 nach '/')
    snprintf(req, sizeof(req),
        "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"textDocument/completion\","
        "\"params\":{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":10,\"character\":22}}}", uri);
    BIS_json_wert_t* comp_farbe = qs_lsp_senden(&sp, &server, req);
    BIS_json_wert_t* items_farbe = bis_json_objekt_feld(bis_json_objekt_feld(comp_farbe, "result"), "items");
    TEST_ANNAHME(qs_completion_hat_label(items_farbe, "SCHWARZ") &&
                 qs_completion_hat_label(items_farbe, "WEISS"),
        "Completion nach 'Farbe/' muss assoziierte Konstanten SCHWARZ und WEISS anbieten");

    // Hover auf MAX in Zeile 8 (Spalte 19)
    snprintf(req, sizeof(req),
        "{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"textDocument/hover\","
        "\"params\":{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":8,\"character\":19}}}", uri);
    BIS_json_wert_t* hover_max = qs_lsp_senden(&sp, &server, req);
    BIS_text_t hover_max_val = bis_json_text_wert(
        bis_json_objekt_feld(bis_json_objekt_feld(bis_json_objekt_feld(hover_max, "result"), "contents"), "value"));
    TEST_ANNAHME(qs_text_enthält(hover_max_val, "MAX") && qs_text_enthält(hover_max_val, "G32"),
        "Hover auf 'G32/MAX' muss Name und Typ G32 zeigen");

    // Hover auf SCHWARZ in Zeile 10 (Spalte 24)
    snprintf(req, sizeof(req),
        "{\"jsonrpc\":\"2.0\",\"id\":6,\"method\":\"textDocument/hover\","
        "\"params\":{\"textDocument\":{\"uri\":\"%s\"},\"position\":{\"line\":10,\"character\":24}}}", uri);
    BIS_json_wert_t* hover_sw = qs_lsp_senden(&sp, &server, req);
    BIS_text_t hover_sw_val = bis_json_text_wert(
        bis_json_objekt_feld(bis_json_objekt_feld(bis_json_objekt_feld(hover_sw, "result"), "contents"), "value"));
    TEST_ANNAHME(qs_text_enthält(hover_sw_val, "SCHWARZ") && qs_text_enthält(hover_sw_val, "Farbe"),
        "Hover auf 'Farbe/SCHWARZ' muss Name und Typ Farbe zeigen");

    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

// Dieselben Kreise wie beim Bauen (ir_vm_prüfer_globale_kreise_prüfen), jeder genau einmal (sss-qsj2)
Prüfung_Ergebnis
lsp_prüfer_globale_kreise_prüfen(SPF_schöpfer_t* schöpfer, LSP_Prüfer* prüfer)
{
    (void)prüfer;
    static const struct { char* quelle; g32 zeile; const char* weg; } fälle[] = {
        { "x |= L().\\nL || () -> G32 { ergo x. }", 0, "x → L → x." },
        { "L || () -> G32 { ergo x. }\\nx |= L().", 1, "x → L → x." },
        { "a |= F(). F || () -> G32 { ergo b. }\\nb |= H(). H || () -> G32 { ergo a. }", 0, "a → F → b → H → a." },
        { "p; q |= L().\\nL || () -> (G32; G32) { ergo 1; q. }", 0, "p → L → q." },
        { "a | G32 = b.\\nb |= L(). L || () -> G32 { ergo a. }", 0, "a → b → L → a." },
        { "K || schablone { n | G32. } impl K { Lies || (*ego) -> G32 { ergo ego/n + x. } }\\nk | K.\\nx |= k/Lies().",
          2, "Lies → x." },
        { "V || schablone { n | G32. } Addierbar || vertrag { Addiere || (*ego; andere | *Ego) -> Ego. }"
          " impl Addierbar für V { Addiere || (*ego; andere | *V) -> V { ergo { /n = ego/n + v/n }. } }"
          "\\na | V = { /n = 1 }.\\nv |= a + a.", 2, "Addiere → v." },
        // Kein Kreis aus Lesen
        { "x |= 5. L || () -> G32 { ergo x. } y |= L().", -1, NULL },
        { "x |= L(). L || () -> G32 { x = 5. ergo 1. }", -1, NULL },
        { "f | (G32) -> G32 = (n | G32) -> G32 { ergo f(n). }.", -1, NULL },
        { "y |= L(). x | *G32 = &y. L || () -> G32 { ergo *x. }", -1, NULL },
    };

    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_lsp_server_t server;
    spf_lsp_server_init(&server, schöpfer->bs, 1);
    for (g32 i = 0; i < (g32)(sizeof(fälle) / sizeof(fälle[0])); ++i)
    {
        char anfrage[1024];
        snprintf(anfrage, sizeof(anfrage),
            "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\",\"params\":{\"textDocument\":{"
            "\"uri\":\"file:///e/qs_kreis_%d.sss\",\"languageId\":\"sss\",\"version\":1,\"text\":\"%s\"}}}",
            i, fälle[i].quelle);
        BIS_json_wert_t* erg = qs_lsp_senden(&sp, &server, anfrage);
        BIS_json_wert_t* meldungen = bis_json_objekt_feld(bis_json_objekt_feld(erg, "params"), "diagnostics");
        TEST_ANNAHME_GL_G32(fälle[i].weg != NULL ? 1 : 0, (g32)bis_json_feld_anzahl(meldungen), fälle[i].quelle);
        if (fälle[i].weg == NULL)
        {
            continue;
        }
        BIS_json_wert_t* m = bis_json_feld_element(meldungen, 0);
        BIS_json_wert_t* start = bis_json_objekt_feld(bis_json_objekt_feld(m, "range"), "start");
        TEST_ANNAHME_GL_G32(SPF_FEHLER_KENNUNG_ZIRKULÄRE_ABHÄNGIGKEIT,
            (g32)bis_json_ganz_wert(bis_json_objekt_feld(m, "code"), -1), fälle[i].quelle);
        TEST_ANNAHME_GL_G32(fälle[i].zeile,
            (g32)bis_json_ganz_wert(bis_json_objekt_feld(start, "line"), -1), fälle[i].quelle);
        TEST_ANNAHME(qs_text_enthält(bis_json_text_wert(bis_json_objekt_feld(m, "message")), fälle[i].weg),
            fälle[i].quelle);
    }
    spf_lsp_server_zerstören(&server);
    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}
