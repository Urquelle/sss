#include "spf/syntaxdatei.h"
#include "spf/schlüsselwörter.h"
#include "spf/datentypen.h"

#include <string.h>

typedef struct SPF_syntaxwort_t
{
    const char* wort;
    SPF_wort_kategorie_e kategorie;
    w32 ist_direktive;
    w32 ist_system_datentyp;
} SPF_syntaxwort_t;

typedef struct SPF_syntax_kategorie_t
{
    SPF_wort_kategorie_e kategorie;
    const char* name;
} SPF_syntax_kategorie_t;

#define SPF_SYNTAXWORT(NAME, WORT, KATEGORIE, DIREKTIVE) { WORT, KATEGORIE, DIREKTIVE, 0 },
#define SPF_SYNTAXTYP(NAME, ART, MERKMALE, GRÖSSE)       { #NAME, SPF_WORT_DATENTYP, 0, 1 },
static const SPF_syntaxwort_t spf_syntaxwörter[] =
{
    SPF_SYSTEM_DATENTYPEN(SPF_SYNTAXTYP)
    SPF_SCHLÜSSELWÖRTER(SPF_SYNTAXWORT)
};
#undef SPF_SYNTAXWORT
#undef SPF_SYNTAXTYP

#define SPF_SYNTAXWORT_ANZAHL ((g32)(sizeof(spf_syntaxwörter) / sizeof(spf_syntaxwörter[0])))

static const SPF_syntax_kategorie_t spf_syntax_kategorien[] =
{
    { SPF_WORT_BEDINGUNG,      "bedingung" },
    { SPF_WORT_SCHLEIFE,       "schleife" },
    { SPF_WORT_SPRUNG,         "sprung" },
    { SPF_WORT_ANWEISUNG,      "anweisung" },
    { SPF_WORT_TYPDEKLARATION, "typdeklaration" },
    { SPF_WORT_DEKLARATION,    "deklaration" },
    { SPF_WORT_ZUSATZ,         "zusatz" },
    { SPF_WORT_SELBST,         "selbst" },
    { SPF_WORT_DATENTYP,       "datentyp" },
    { SPF_WORT_WAHRHEIT,       "wahrheit" },
    { SPF_WORT_KONSTANTE,      "konstante" },
};

#define SPF_SYNTAX_KATEGORIEN_ANZAHL ((g32)(sizeof(spf_syntax_kategorien) / sizeof(spf_syntax_kategorien[0])))

// INFO: Mehrzeichen-Operatoren stehen vor Einzelzeichen (nützlich für längste Übereinstimmung).
static const char* const spf_syntax_operatoren[] =
{
    "||", "|=", "->", "=>", "|>", "<|", "..=", "..", ":=", "==", "!=", "<=", ">=",
    "+%", "-%", "*%", "+=", "-=", "*=", "%=",
    "+", "-", "*", "%", "/", ":", "=", "<", ">", "!", "&", "~", "|", "?",
    "∧", "∨", "¬",
};

#define SPF_SYNTAX_OPERATOREN_ANZAHL ((g32)(sizeof(spf_syntax_operatoren) / sizeof(spf_syntax_operatoren[0])))

static void
spf_syntaxdatei_schreiben(BIS_json_schreiber_t* ziel, const char* text)
{
    bis_json_schreiber_roh(ziel, text, (g64)strlen(text));
}

// Schreibt die Wörter einer Kategorie, jeweils durch 'trenner' getrennt.
static void
spf_syntaxdatei_wörter(BIS_json_schreiber_t* ziel, SPF_wort_kategorie_e kategorie, const char* trenner)
{
    w32 erstes = true;
    for (g32 i = 0; i < SPF_SYNTAXWORT_ANZAHL; ++i)
    {
        if (spf_syntaxwörter[i].kategorie != kategorie)
        {
            continue;
        }
        if (!erstes)
        {
            spf_syntaxdatei_schreiben(ziel, trenner);
        }
        spf_syntaxdatei_schreiben(ziel, spf_syntaxwörter[i].wort);
        erstes = false;
    }
}

static void
spf_syntaxdatei_gruppe(
    BIS_json_schreiber_t* ziel,
    const char* gruppe,
    SPF_wort_kategorie_e kategorie,
    const char* zusatz)
{
    spf_syntaxdatei_schreiben(ziel, "syn keyword ");
    spf_syntaxdatei_schreiben(ziel, gruppe);
    spf_syntaxdatei_schreiben(ziel, " ");
    spf_syntaxdatei_wörter(ziel, kategorie, " ");
    spf_syntaxdatei_schreiben(ziel, zusatz);
    spf_syntaxdatei_schreiben(ziel, "\n");
}

static void
spf_syntaxdatei_direktiven(BIS_json_schreiber_t* ziel)
{
    spf_syntaxdatei_schreiben(ziel, "syn match sssDirektive \"#\\%(");
    w32 erste = true;
    for (g32 i = 0; i < SPF_SYNTAXWORT_ANZAHL; ++i)
    {
        if (!spf_syntaxwörter[i].ist_direktive)
        {
            continue;
        }
        if (!erste)
        {
            spf_syntaxdatei_schreiben(ziel, "\\|");
        }
        spf_syntaxdatei_schreiben(ziel, spf_syntaxwörter[i].wort);
        erste = false;
    }
    spf_syntaxdatei_schreiben(ziel, "\\)\\>\"\n");
}

void
spf_syntaxdatei_vim(BIS_json_schreiber_t* ziel)
{
    if (ziel == NULL)
    {
        return;
    }

    // INFO: Operatoren, Zahlen, Texte und Kommentare bilden die Regeln aus spf/lexer.c nach.
    spf_syntaxdatei_schreiben(ziel,
        "\" Syntaxhervorhebung für SSS\n"
        "\" Erzeugt mit 'sss --syntax vim' - nicht von Hand ändern.\n"
        "\n"
        "if exists(\"b:current_syntax\")\n"
        "    finish\n"
        "endif\n"
        "\n"
        "syn iskeyword @,48-57,_,192-255\n"
        "syn sync fromstart\n"
        "\n"
        "\" Operatoren\n"
        "syn match sssOperator \"[-+*%/=<>!&~|?]\"\n"
        "syn match sssOperator \"||\\|->\\|=>\\||>\\|<|\\|\\.\\.=\\|\\.\\.\\|:=\\|==\\|!=\\|<=\\|>=\"\n"
        "syn match sssOperator \"[-+*]%\\|[-+*%]=\"\n"
        "syn match sssOperator \"[∧∨¬]\"\n"
        "\n"
        "\" Zahlen: Dezimalkomma, Basis steht vorn (16bFF, 2b1010)\n"
        "syn match sssZahl     \"\\<\\d[0-9_]*\\>\"\n"
        "syn match sssZahl     \"\\<\\d[0-9_]*b[0-9A-Fa-f_]\\+\"\n"
        "syn match sssDezimal  \"\\<\\d[0-9_]*,\\d[0-9_]*\\>\"\n"
        "\n"
        "\" Routinen: Definition (Name || ...) und Aufruf (Name(...))\n"
        "syn match sssRoutine \"\\<\\K\\k*\\ze\\s*(\"\n"
        "syn match sssRoutine \"\\<\\K\\k*\\ze\\s*||\"\n"
        "\n"
        "\" Schlüsselwörter\n");

    spf_syntaxdatei_gruppe(ziel, "sssBedingung  ", SPF_WORT_BEDINGUNG, "");
    spf_syntaxdatei_gruppe(ziel, "sssSchleife   ", SPF_WORT_SCHLEIFE, "");
    spf_syntaxdatei_gruppe(ziel, "sssSprung     ", SPF_WORT_SPRUNG, "");
    spf_syntaxdatei_gruppe(ziel, "sssAnweisung  ", SPF_WORT_ANWEISUNG, "");
    spf_syntaxdatei_gruppe(ziel, "sssDeklaration", SPF_WORT_TYPDEKLARATION, " nextgroup=sssTypName skipwhite");
    spf_syntaxdatei_gruppe(ziel, "sssDeklaration", SPF_WORT_DEKLARATION, " nextgroup=sssTypName skipwhite");
    spf_syntaxdatei_gruppe(ziel, "sssZusatz     ", SPF_WORT_ZUSATZ, "");
    spf_syntaxdatei_gruppe(ziel, "sssSelbst     ", SPF_WORT_SELBST, "");
    spf_syntaxdatei_gruppe(ziel, "sssDatentyp   ", SPF_WORT_DATENTYP, "");
    spf_syntaxdatei_gruppe(ziel, "sssWahrheit   ", SPF_WORT_WAHRHEIT, "");
    spf_syntaxdatei_gruppe(ziel, "sssKonstante  ", SPF_WORT_KONSTANTE, "");

    spf_syntaxdatei_schreiben(ziel,
        "\n"
        "syn match sssTypName \"\\K\\k*\" contained\n"
        "\" Typdeklaration: Name || schablone, auch generisch: Name[T] || variante\n"
        "syn match sssTypName \"\\<\\K\\k*\\ze\\%(\\[[^]]*\\]\\)\\?\\s*||\\s*\\%(");
    spf_syntaxdatei_wörter(ziel, SPF_WORT_TYPDEKLARATION, "\\|");
    spf_syntaxdatei_schreiben(ziel,
        "\\)\\>\"\n"
        "\n"
        "\" @name hebt die Schlüsselwortbedeutung auf\n"
        "syn match sssEskapiert \"@\\K\\k*\"\n"
        "\n"
        "\" Direktiven und Comptime\n");
    spf_syntaxdatei_direktiven(ziel);

    spf_syntaxdatei_schreiben(ziel,
        "syn match sssComptime  \"#!\"\n"
        "\n"
        "\" Texte: »...« und \"...\"\n"
        "syn match  sssEscape \"\\\\.\" contained\n"
        "syn region sssText start=+»+ skip=+\\\\.+ end=+«+ contains=sssEscape,@Spell\n"
        "syn region sssText start=+\"+ skip=+\\\\.+ end=+\"+ contains=sssEscape,@Spell\n"
        "\n"
        "\" Kommentare: ## Zeile, ##( Block, verschachtelbar ##)\n"
        "\" Dokumentation: ##* Zeile, ##(* Block ##)\n"
        "\" Zeilen mit ##> innerhalb eines Blocks sind aktiver Code.\n"
        "syn keyword sssAufgabe AUFGABE INFO ACHTUNG FEHLER TODO contained\n"
        "syn match   sssKommentar \"##.*$\" contains=sssAufgabe,@Spell\n"
        "syn region  sssBlockKommentar start=\"##(\" end=\"##)\" contains=sssBlockKommentar,sssAktiveZeile,sssAufgabe,@Spell\n"
        "syn match   sssDokumentation \"##\\*.*$\" contains=sssAufgabe,@Spell\n"
        "syn region  sssDokumentation start=\"##(\\*\" end=\"##)\" contains=sssBlockKommentar,sssAktiveZeile,sssAufgabe,@Spell\n"
        "syn region  sssAktiveZeile matchgroup=sssAktivMarke start=\"##>\" end=\"$\" contained keepend contains=TOP\n"
        "\n"
        "hi def link sssOperator       Operator\n"
        "hi def link sssZahl           Number\n"
        "hi def link sssDezimal        Float\n"
        "hi def link sssRoutine        Function\n"
        "hi def link sssBedingung      Conditional\n"
        "hi def link sssSchleife       Repeat\n"
        "hi def link sssSprung         Statement\n"
        "hi def link sssAnweisung      Statement\n"
        "hi def link sssDeklaration    Structure\n"
        "hi def link sssZusatz         StorageClass\n"
        "hi def link sssSelbst         Special\n"
        "hi def link sssDatentyp       Type\n"
        "hi def link sssTypName        Type\n"
        "hi def link sssWahrheit       Boolean\n"
        "hi def link sssKonstante      Constant\n"
        "hi def link sssEskapiert      Identifier\n"
        "hi def link sssDirektive      PreProc\n"
        "hi def link sssComptime       PreProc\n"
        "hi def link sssEscape         SpecialChar\n"
        "hi def link sssText           String\n"
        "hi def link sssAufgabe        Todo\n"
        "hi def link sssKommentar      Comment\n"
        "hi def link sssBlockKommentar Comment\n"
        "hi def link sssAktivMarke     SpecialComment\n"
        "hi def link sssDokumentation  SpecialComment\n"
        "\n"
        "let b:current_syntax = \"sss\"\n");
}

static void
spf_syntaxdatei_json_schlüssel(BIS_json_schreiber_t* ziel, const char* einzug, const char* schlüssel)
{
    spf_syntaxdatei_schreiben(ziel, einzug);
    bis_json_schreiber_schlüssel(ziel, schlüssel);
    bis_json_schreiber_zeichen(ziel, ' ');
}

static void
spf_syntaxdatei_json_text_paar(
    BIS_json_schreiber_t* ziel,
    const char* einzug,
    const char* schlüssel,
    const char* wert,
    w32 komma)
{
    spf_syntaxdatei_json_schlüssel(ziel, einzug, schlüssel);
    bis_json_schreiber_str(ziel, bis_text((char*)wert));
    spf_syntaxdatei_schreiben(ziel, komma ? ",\n" : "\n");
}

static void
spf_syntaxdatei_json_kategorie_feld(
    BIS_json_schreiber_t* ziel,
    SPF_wort_kategorie_e kategorie)
{
    bis_json_schreiber_zeichen(ziel, '[');
    w32 erstes = true;
    for (g32 i = 0; i < SPF_SYNTAXWORT_ANZAHL; ++i)
    {
        if (spf_syntaxwörter[i].ist_system_datentyp || spf_syntaxwörter[i].kategorie != kategorie)
        {
            continue;
        }
        if (!erstes)
        {
            spf_syntaxdatei_schreiben(ziel, ", ");
        }
        bis_json_schreiber_str(ziel, bis_text((char*)spf_syntaxwörter[i].wort));
        erstes = false;
    }
    bis_json_schreiber_zeichen(ziel, ']');
}

void
spf_syntaxdatei_json(BIS_json_schreiber_t* ziel)
{
    if (ziel == NULL)
    {
        return;
    }

    spf_syntaxdatei_schreiben(ziel, "{\n");
    spf_syntaxdatei_json_text_paar(ziel, "  ", "sprache", "sss", true);

    // Schlüsselwörter gruppiert nach Kategorie (ohne eingebaute Datentypen und Nur-Direktiven)
    spf_syntaxdatei_json_schlüssel(ziel, "  ", "schlüsselwörter");
    spf_syntaxdatei_schreiben(ziel, "{\n");
    for (g32 k = 0; k < SPF_SYNTAX_KATEGORIEN_ANZAHL; ++k)
    {
        spf_syntaxdatei_json_schlüssel(ziel, "    ", spf_syntax_kategorien[k].name);
        spf_syntaxdatei_json_kategorie_feld(ziel, spf_syntax_kategorien[k].kategorie);
        spf_syntaxdatei_schreiben(ziel, (k + 1 < SPF_SYNTAX_KATEGORIEN_ANZAHL) ? ",\n" : "\n");
    }
    spf_syntaxdatei_schreiben(ziel, "  },\n");

    // Eingebaute Datentypen aus spf/datentypen.h
    spf_syntaxdatei_json_schlüssel(ziel, "  ", "datentypen");
    bis_json_schreiber_zeichen(ziel, '[');
    w32 erster_typ = true;
    for (g32 i = 0; i < SPF_SYNTAXWORT_ANZAHL; ++i)
    {
        if (!spf_syntaxwörter[i].ist_system_datentyp)
        {
            continue;
        }
        if (!erster_typ)
        {
            spf_syntaxdatei_schreiben(ziel, ", ");
        }
        bis_json_schreiber_str(ziel, bis_text((char*)spf_syntaxwörter[i].wort));
        erster_typ = false;
    }
    spf_syntaxdatei_schreiben(ziel, "],\n");

    // Direktiven (nach '#')
    spf_syntaxdatei_json_schlüssel(ziel, "  ", "direktiven");
    bis_json_schreiber_zeichen(ziel, '[');
    w32 erste_dir = true;
    for (g32 i = 0; i < SPF_SYNTAXWORT_ANZAHL; ++i)
    {
        if (!spf_syntaxwörter[i].ist_direktive)
        {
            continue;
        }
        if (!erste_dir)
        {
            spf_syntaxdatei_schreiben(ziel, ", ");
        }
        bis_json_schreiber_str(ziel, bis_text((char*)spf_syntaxwörter[i].wort));
        erste_dir = false;
    }
    spf_syntaxdatei_schreiben(ziel, "],\n");

    // Operatoren aus spf/lexer.c
    spf_syntaxdatei_json_schlüssel(ziel, "  ", "operatoren");
    bis_json_schreiber_zeichen(ziel, '[');
    for (g32 i = 0; i < SPF_SYNTAX_OPERATOREN_ANZAHL; ++i)
    {
        if (i > 0)
        {
            spf_syntaxdatei_schreiben(ziel, ", ");
        }
        bis_json_schreiber_str(ziel, bis_text((char*)spf_syntax_operatoren[i]));
    }
    spf_syntaxdatei_schreiben(ziel, "],\n");

    // Kommentare
    spf_syntaxdatei_json_schlüssel(ziel, "  ", "kommentare");
    spf_syntaxdatei_schreiben(ziel, "{\n");
    spf_syntaxdatei_json_text_paar(ziel, "    ", "zeile", "##", true);
    spf_syntaxdatei_json_text_paar(ziel, "    ", "block_anfang", "##(", true);
    spf_syntaxdatei_json_text_paar(ziel, "    ", "block_ende", "##)", true);
    spf_syntaxdatei_json_text_paar(ziel, "    ", "dokumentation_zeile", "##*", true);
    spf_syntaxdatei_json_text_paar(ziel, "    ", "dokumentation_block", "##(*", true);
    spf_syntaxdatei_json_schlüssel(ziel, "    ", "block_verschachtelbar");
    bis_json_schreiber_bool(ziel, true);
    spf_syntaxdatei_schreiben(ziel, ",\n");
    spf_syntaxdatei_json_text_paar(ziel, "    ", "aktive_zeile", "##>", false);
    spf_syntaxdatei_schreiben(ziel, "  },\n");

    // Texte (Guillemets und Anführungszeichen)
    spf_syntaxdatei_json_schlüssel(ziel, "  ", "texte");
    spf_syntaxdatei_schreiben(ziel, "[\n");
    spf_syntaxdatei_schreiben(ziel, "    { ");
    bis_json_schreiber_schlüssel(ziel, "anfang");
    bis_json_schreiber_zeichen(ziel, ' ');
    bis_json_schreiber_str(ziel, bis_text("»"));
    spf_syntaxdatei_schreiben(ziel, ", ");
    bis_json_schreiber_schlüssel(ziel, "ende");
    bis_json_schreiber_zeichen(ziel, ' ');
    bis_json_schreiber_str(ziel, bis_text("«"));
    spf_syntaxdatei_schreiben(ziel, ", ");
    bis_json_schreiber_schlüssel(ziel, "escape");
    bis_json_schreiber_zeichen(ziel, ' ');
    bis_json_schreiber_str(ziel, bis_text("\\"));
    spf_syntaxdatei_schreiben(ziel, " },\n");
    spf_syntaxdatei_schreiben(ziel, "    { ");
    bis_json_schreiber_schlüssel(ziel, "anfang");
    bis_json_schreiber_zeichen(ziel, ' ');
    bis_json_schreiber_str(ziel, bis_text("\""));
    spf_syntaxdatei_schreiben(ziel, ", ");
    bis_json_schreiber_schlüssel(ziel, "ende");
    bis_json_schreiber_zeichen(ziel, ' ');
    bis_json_schreiber_str(ziel, bis_text("\""));
    spf_syntaxdatei_schreiben(ziel, ", ");
    bis_json_schreiber_schlüssel(ziel, "escape");
    bis_json_schreiber_zeichen(ziel, ' ');
    bis_json_schreiber_str(ziel, bis_text("\\"));
    spf_syntaxdatei_schreiben(ziel, " }\n");
    spf_syntaxdatei_schreiben(ziel, "  ],\n");

    // Zahlen
    spf_syntaxdatei_json_schlüssel(ziel, "  ", "zahlen");
    spf_syntaxdatei_schreiben(ziel, "{\n");
    spf_syntaxdatei_json_text_paar(ziel, "    ", "dezimaltrenner", ",", true);
    spf_syntaxdatei_json_text_paar(ziel, "    ", "basistrenner", "b", true);
    spf_syntaxdatei_json_text_paar(ziel, "    ", "zifferntrenner", "_", false);
    spf_syntaxdatei_schreiben(ziel, "  },\n");

    // Präfixe
    spf_syntaxdatei_json_schlüssel(ziel, "  ", "präfixe");
    spf_syntaxdatei_schreiben(ziel, "{\n");
    spf_syntaxdatei_json_text_paar(ziel, "    ", "direktive", "#", true);
    spf_syntaxdatei_json_text_paar(ziel, "    ", "comptime", "#!", true);
    spf_syntaxdatei_json_text_paar(ziel, "    ", "escape", "@", false);
    spf_syntaxdatei_schreiben(ziel, "  }\n");

    spf_syntaxdatei_schreiben(ziel, "}\n");
}
