// Setzt `#code { … }` mit Lücken zusammen (k/code-generation.md, Abschnitt 3.2). Wird von vm.c eingebunden.
//
// Argumente des Rufs SPF_WERKBANK_CODE_BAUEN: ein Schema mit einem Zeichen je Lücke, je Lücke der Text davor, ihr Wert und
// ihr Quelltext, zuletzt der Text dahinter. Schema: 'n' Name, 'a' Ausdruck, 't' Typ, 'l' Liste, 'p' Liste mit einem '.'
// dahinter; groß, wenn der Wert `Code` ist. 'G': Der Code besteht nur aus dieser Lücke und ist ihr Wert. Wie Code als Text aussieht, steht in spf/syntax_code.c.

typedef struct VM_code_t
{
    n8* mem;
    n64 anfang;
    n64 ende;
    n64 grenze;
    w32 voll;
} VM_code_t;

static w32
vm_ist_wortzeichen(SPF_zeichen_t z)
{
    return spf_zeichen_ist_letter(z) || spf_zeichen_ist_emoji(z) || spf_zeichen_ist_ziffer(z) || spf_zeichen_ist_zwj(z) ||
        spf_zeichen_ist_kombo(z) || z.codepunkt == '_';
}

static SPF_zeichen_t
vm_zeichen_bei(BIS_text_t text, g64 ab)
{
    BIS_text_t rest = { .daten = text.daten + ab, .größe = text.größe - ab };
    return spf_zeichen_mit_daten(rest, (g32)ab, 0, NULL);
}

// Besteht `text` ganz aus Buchstaben, Ziffern und '_'? Ein '@' davor gehört zu einem Namen. Auch eine Zahl gilt: In
// `#(n) => …` steht der Parser an der Stelle eines Namens, wo eine Zahl ebenso passt
static w32
vm_ist_wort(BIS_text_t text)
{
    g64 i = text.größe > 1 && text.daten[0] == '@' ? 1 : 0;
    if (text.größe == 0)
    {
        return false;
    }
    while (i < text.größe)
    {
        SPF_zeichen_t z = vm_zeichen_bei(text, i);
        if (!vm_ist_wortzeichen(z))
        {
            return false;
        }
        i += z.byte_länge > 0 ? z.byte_länge : 1;
    }
    return true;
}

// Ist `text` ein einziges Textliteral? Es braucht keine Klammern, und als Formattext darf es keine haben
static w32
vm_ist_textliteral(BIS_text_t text)
{
    const char* zu = text.daten[0] == '"' ? "\"" : text.größe > 1 && memcmp(text.daten, "»", 2) == 0 ? "«" : NULL;
    g64 breite = zu != NULL ? (g64)strlen(zu) : 0;
    for (g64 i = breite; zu != NULL && i + breite <= text.größe; ++i)
    {
        if (memcmp(text.daten + i, zu, (size_t)breite) == 0)
        {
            return i + breite == text.größe;
        }
        i += text.daten[i] == '\\' ? 1 : 0;
    }
    return false;
}

// Beginnt `text` wie ein Typ und nie wie ein Ausdruck: `[]G32`, `*[4]T`? Als Argument vertrüge er keine Klammern
static w32
vm_ist_nur_typ(BIS_text_t text)
{
    g64 i = 0;
    while (i < text.größe && text.daten[i] == '*')
    {
        i += 1;
    }
    return i < text.größe && text.daten[i] == '[';
}

// Steht in `text` ein Kommentar? Er reicht bis zum Zeilenende und verschluckte, was dahinter kommt; ein '##' in einem
// Textliteral zählt mit, der Zeilenumbruch stört dann nur nicht
static w32
vm_hat_kommentar(BIS_text_t text)
{
    for (g64 i = 0; i + 1 < text.größe; ++i)
    {
        if (text.daten[i] == '#' && text.daten[i + 1] == '#')
        {
            return true;
        }
    }
    return false;
}

// Ist das letzte Glied von `text` ein '.'? Kommentare zählen nicht
static w32
vm_endet_mit_punkt(BIS_speicher_t* speicher, BIS_text_t text)
{
    SPF_lexer_t* lexer = spf_lexer(speicher, bis_text("<code>"), text);
    BIS_Feld(SPF_glied_t) glieder = bis_feld_zgr(speicher, sizeof(SPF_glied_t));
    do
    {
        spf_lexer_leerzeichen_einlesen(lexer);
    }
    while (spf_lexer_glied_einlesen(speicher, lexer, &glieder, spf_lexer_nächstes_zeichen(lexer, 0)));
    for (g32 i = bis_feld_anzahl(glieder) - 1; i >= 0; --i)
    {
        const SPF_glied_t* g = bis_feld_zgr_element(glieder, i);
        if (g->art != SPF_GLIED_ENDE)
        {
            return g->art == SPF_GLIED_PUNKT;
        }
    }
    return true; // nur Kommentare: Es fehlt auch kein Punkt
}

static void
vm_code_anhängen(VM_code_t* c, BIS_text_t text)
{
    // Zwei Wörter bleiben zwei: `wenn#(x)`. Bytes ab 0x80 gehören fast immer zu Buchstaben, ein Leerzeichen stört nie
    n8 vorher = c->ende > c->anfang ? c->mem[c->ende - 1] : 0;
    n8 danach = text.größe > 0 ? (n8)text.daten[0] : 0;
#define VM_IST_WORT(B) ((B) >= 0x80 || (B) == '_' || ((B) >= '0' && (B) <= '9') || (((B) | 32) >= 'a' && ((B) | 32) <= 'z'))
    w32 trennen = VM_IST_WORT(vorher) && VM_IST_WORT(danach);
#undef VM_IST_WORT
    if (c->voll || c->ende + (n64)text.größe + 2 > c->grenze)
    {
        c->voll = true;
        return;
    }
    if (trennen)
    {
        c->mem[c->ende++] = ' ';
    }
    if (text.größe > 0)
    {
        memcpy(c->mem + c->ende, text.daten, (size_t)text.größe);
    }
    c->ende += (n64)text.größe;
}

static BIS_text_t
vm_code_melden(BIS_speicher_t* speicher, const char* muster, BIS_text_t lücke, BIS_text_t wert)
{
    // Beide stehen in einer Zeile und werden gekürzt, ohne ein Zeichen zu zerteilen
    BIS_text_t* teile[2] = { &lücke, &wert };
    w32 gekürzt[2] = {0};
    for (g32 i = 0; i < 2; ++i)
    {
        g64 n = 0;
        while (n < teile[i]->größe && n < 40 && teile[i]->daten[n] != '\n')
        {
            n += 1;
        }
        while (n > 0 && n < teile[i]->größe && ((n8)teile[i]->daten[n] & 0xC0) == 0x80)
        {
            n -= 1;
        }
        gekürzt[i] = n < teile[i]->größe;
        teile[i]->größe = n;
    }
    char puffer[400];
    snprintf(puffer, sizeof(puffer), muster, (int)lücke.größe, lücke.daten, gekürzt[0] ? "…" : "",
        (int)wert.größe, wert.daten, gekürzt[1] ? "…" : "");
    char* kopie = speicher->Anfordern(speicher, (g64)strlen(puffer) + 1);
    strcpy(kopie, puffer);
    return bis_text(kopie);
}

// Hängt den Wert einer Lücke an; bei einem Fehler steht in `meldung`, welcher
static w32
vm_code_lücke_füllen(
    BIS_speicher_t* speicher, VM_code_t* c, char art, BIS_text_t wert, BIS_text_t quelltext, BIS_text_t* meldung)
{
    if (art == 'G')
    {
        vm_code_anhängen(c, wert);
        return true;
    }
    w32 ist_code = art >= 'A' && art <= 'Z';
    art = (char)(art | 32);
    w32 ist_liste = ist_code && wert.größe > 0 && wert.daten[wert.größe - 1] == '\n';
#define VM_LEERRAUM(Z) ((Z) == ' ' || (Z) == '\t' || (Z) == '\n' || (Z) == '\r')
    while (wert.größe > 0 && VM_LEERRAUM(wert.daten[wert.größe - 1]))
    {
        wert.größe -= 1;
    }
    while (wert.größe > 0 && VM_LEERRAUM(wert.daten[0]))
    {
        wert.daten += 1;
        wert.größe -= 1;
    }
#undef VM_LEERRAUM
    if (art == 'l' || art == 'p')
    {
        // `Code` mit einem einzelnen Ausdruck braucht immer einen Punkt, ein Text nur dort, wo einer hinter der Lücke steht
        w32 punkt = ist_code ? !ist_liste : art == 'p' && !vm_endet_mit_punkt(speicher, wert);
        vm_code_anhängen(c, wert);
        if (vm_hat_kommentar(wert))
        {
            vm_code_anhängen(c, bis_text("\n"));
        }
        if (punkt && wert.größe > 0)
        {
            vm_code_anhängen(c, bis_text("."));
        }
        return true;
    }
    if (wert.größe == 0)
    {
        *meldung = vm_code_melden(speicher, "Der Wert der Lücke %.*s%s ist leer%.*s%s", quelltext, bis_text("."));
        return false;
    }
    if (art == 'n' && !vm_ist_wort(wert))
    {
        *meldung = vm_code_melden(
            speicher, "Die Lücke %.*s%s steht für einen Namen, ihr Wert ist aber »%.*s%s«.", quelltext, wert);
        return false;
    }
    if (ist_liste && art != 'n')
    {
        *meldung = vm_code_melden(speicher, art == 't'
            ? "Die Lücke %.*s%s steht für einen Typ, ihr Code ist aber eine Liste von Anweisungen: »%.*s%s«."
            : "Die Lücke %.*s%s steht für einen Ausdruck, ihr Code ist aber eine Liste von Anweisungen: »%.*s%s«. "
              "Für eine Liste steht sie allein, mit einem Punkt dahinter.", quelltext, wert);
        return false;
    }
    w32 klammern = art == 'a' && !vm_ist_wort(wert) && !vm_ist_textliteral(wert) && !vm_ist_nur_typ(wert);
    vm_code_anhängen(c, bis_text(klammern ? "(" : ""));
    vm_code_anhängen(c, wert);
    vm_code_anhängen(c, bis_text(vm_hat_kommentar(wert) ? "\n" : ""));
    vm_code_anhängen(c, bis_text(klammern ? ")" : ""));
    return true;
}

// Code wächst im Textbereich nach oben, die Verbunde { daten; länge } dazu von dessen Ende nach unten. So kann ein Wert
// dort weiterwachsen, wo er liegt (vm_code_fortsetzen). Das letzte Wort zählt die Bytes der Verbunde (vm_text_grenze).

// Sammelt eine Schleife mit `erg = #code { #(erg) … }`, liegt `erg` meist ganz oben: Dann kommt nur das Neue dazu, sonst
// kostete jeder Durchlauf eine ganze Kopie. `erg` selbst bleibt, wie es ist
static w32
vm_code_fortsetzen(VM_code_t* c, n64 text_ende, char art, BIS_text_t davor, BIS_text_t wert, BIS_text_t dahinter)
{
    for (g64 i = 0; i < davor.größe; ++i)
    {
        if (davor.daten[i] != ' ' && davor.daten[i] != '\t' && davor.daten[i] != '\n' && davor.daten[i] != '\r')
        {
            return false;
        }
    }
    if ((art != 'L' && art != 'P') || wert.größe == 0 || wert.daten[wert.größe - 1] != '\n'
        || (const n8*)wert.daten + wert.größe + 1 != c->mem + text_ende)
    {
        return false;
    }
    c->ende = text_ende - 1;
    c->anfang = c->ende - (n64)wert.größe;
    if (dahinter.größe > 0 && dahinter.daten[0] == '\n')
    {
        c->ende -= 1; // derselbe Zeilenumbruch
    }
    return true;
}

// `werte` sind die Argumente; das Ergebnis ist die Adresse des Verbunds
static w32
vm_code_bauen(BIS_speicher_t* speicher, n8* mem, n64 bereich, n64 bereich_größe, const BIS_text_t* werte, g32 anzahl,
    n64* ergebnis, BIS_text_t* meldung)
{
    if (bereich_größe == 0)
    {
        *meldung = bis_text("VM: Code mit Lücken entsteht hier nicht; er gehört in eine Konstante oder hinter #einfügen");
        return false;
    }
    n64* text_ende = (n64*)(mem + bereich);
    if (*text_ende == 0)
    {
        *text_ende = bereich + 8;
    }
    n64 verbund = vm_text_grenze(mem, bereich, bereich_größe) - 16;
    VM_code_t c = { .mem = mem, .anfang = *text_ende, .ende = *text_ende, .grenze = verbund };
    for (g32 i = 0; i < (anzahl - 2) / 3; ++i)
    {
        const BIS_text_t* l = &werte[1 + 3 * i]; // davor, Wert, Quelltext; dahinter der nächste Text davor
        if (i == 0 && vm_code_fortsetzen(&c, *text_ende, werte[0].daten[0], l[0], l[1], l[3]))
        {
            continue;
        }
        vm_code_anhängen(&c, l[0]);
        if (!vm_code_lücke_füllen(speicher, &c, werte[0].daten[i], l[1], l[2], meldung))
        {
            return false;
        }
    }
    vm_code_anhängen(&c, werte[anzahl - 1]);
    if (c.voll || *text_ende + 1 >= verbund)
    {
        *meldung = bis_text("VM: Zu viel Code: Alle #code eines Laufs zusammen dürfen 8 MiB ergeben");
        return false;
    }
    n64 kopf[2] = { vm_adresse(mem, c.anfang), c.ende - c.anfang };
    memcpy(mem + verbund, kopf, sizeof(kopf));
    n64 verbunde = bereich + bereich_größe - 8 - verbund;
    memcpy(mem + bereich + bereich_größe - 8, &verbunde, 8);
    mem[c.ende] = 0;
    *text_ende = c.ende + 1;
    *ergebnis = vm_adresse(mem, verbund);
    return true;
}

// --- `code/Knoten()`: der Syntaxbaum von Code, nur zum Lesen (k/code-generation.md, Abschnitt 3.3) ---

// Eine Knotenkennung aus Code: dieses Bit, dann 30 Bit für den Text und 32 Bit für den Knoten. Beides hängt nur vom Text
// und von den Erweiterungen ab, mit denen er gelesen wird: Derselbe Code hat immer dieselben Knoten, auch in einem
// späteren Lauf, der die Kennung aus einer Konstante bekommt
#define VM_CODEKNOTEN (1ULL << 62)

typedef struct VM_codeknoten_t
{
    SYN_knoten_t* knoten; // NULL: die Wurzel einer Liste
    g32 eltern;           // Nummer ab 1, 0 bei der Wurzel
    SYN_kontext_e kontext;
    g32* kinder;
    g32 kinder_anzahl;
    // Adressen im Textbereich, beim ersten Lesen angelegt
    n64 texte[SPF_KNOTEN_TEXT_ANZAHL];
    n64 code;
    n64 kinder_adresse;
} VM_codeknoten_t;

typedef struct VM_codebaum_t
{
    struct VM_codebaum_t* nächster;
    n64 kennung;
    BIS_text_t datei; // »<code>«, bei einem Rumpf die der Routine
    g32 versatz;      // dort beginnt ihre Deklaration; -1 bei Code
    BIS_text_t text;  // darauf zeigen die Spannen: eine Kopie des Codes oder die Datei bis zum Ende der Routine
    n64 rumpf;        // Nummer seines Knotens, 0 bei Code
    BIS_SegmentFeld(VM_codeknoten_t) knoten;
} VM_codebaum_t;

// Die Nummer des Knotens; Kinder folgen in der Reihenfolge des Quelltexts
static g32
vm_codebaum_aufnehmen(BIS_speicher_t* speicher, VM_codebaum_t* baum, SYN_knoten_t* knoten, g32 eltern, SYN_kontext_e kontext,
    BIS_Feld(SYN_knoten_t) wurzeln)
{
    VM_codeknoten_t neu = { .knoten = knoten, .eltern = eltern, .kontext = kontext };
    bis_sf_hinzufügen(speicher, &baum->knoten, neu);
    g32 nummer = (g32)bis_sf_anzahl(&baum->knoten);
    BIS_Feld(SYN_platz_t) plätze = bis_feld_zgr(speicher, sizeof(SYN_platz_t));
    if (knoten == NULL)
    {
        syn_platz_liste(speicher, &plätze, &wurzeln, SYN_KONTEXT_ANWEISUNG_DATEI);
    }
    else
    {
        plätze = spf_syn_code_kinder(speicher, knoten);
    }
    g32 anzahl = bis_feld_anzahl(plätze);
    g32* kinder = anzahl > 0 ? speicher->Anfordern(speicher, anzahl * (g64)sizeof(g32)) : NULL;
    for (g32 i = 0; i < anzahl; ++i)
    {
        const SYN_platz_t* p = bis_feld_zgr_element(plätze, i);
        kinder[i] = vm_codebaum_aufnehmen(speicher, baum, p->kind, nummer, p->kontext, (BIS_feld_t){0});
    }
    VM_codeknoten_t* k = bis_sf_element(&baum->knoten, (n64)(nummer - 1));
    k->kinder = kinder;
    k->kinder_anzahl = anzahl;
    return nummer;
}

static n64
vm_code_streuen(n64 h, BIS_text_t text) // FNV-1a
{
    for (g64 i = 0; i < text.größe; ++i)
    {
        h = (h ^ (n8)text.daten[i]) * 1099511628211ULL;
    }
    return h;
}

// Die Erweiterung mit Nummer `index`, mit der dieser Lauf Code liest, sonst NULL
static const SPF_erweiterung_t*
vm_code_erweiterung(const SPF_backend_optionen_t* opt, g32 index)
{
    const SPF_datei_erweiterung_t* da = opt->code_schöpfer == NULL ? NULL
        : spf_erweiterung_der_datei(opt->code_schöpfer, spf_stelle_datei(&opt->code_stelle), opt->code_stelle.versatz, index);
    return da != NULL ? da->erweiterung : NULL;
}

// Hat das Programm eine Erweiterung, die für diesen Lauf nicht gilt?
static w32
vm_code_erweiterung_fehlt(const SPF_backend_optionen_t* opt)
{
    n64 anzahl = opt->code_schöpfer != NULL ? bis_sf_anzahl(&opt->code_schöpfer->datei_erweiterungen->liste) : 0;
    for (n64 i = 0; i < anzahl; ++i)
    {
        const SPF_datei_erweiterung_t* da = bis_sf_element(&opt->code_schöpfer->datei_erweiterungen->liste, i);
        w32 gilt = da->überholt || da->erweiterung == NULL;
        for (g32 k = 0; !gilt && vm_code_erweiterung(opt, k) != NULL; ++k)
        {
            gilt = vm_code_erweiterung(opt, k) == da->erweiterung;
        }
        if (!gilt)
        {
            return true;
        }
    }
    return false;
}

// Der Baum mit diesem Schlüssel, sonst NULL; dann steht in `kennung` eine freie
static VM_codebaum_t*
vm_codebaum_suchen(const SPF_vm_programm_t* prog, BIS_text_t datei, g32 versatz, BIS_text_t text, n64* kennung)
{
    n64 k = (*kennung ^ (*kennung >> 30)) & 0x3FFFFFFF;
    for (VM_codebaum_t* b = prog->code_bäume; b != NULL;)
    {
        if (b->kennung != k)
        {
            b = b->nächster;
        }
        else if (b->versatz == versatz && bis_text_ist_gleich(b->datei, datei) && bis_text_ist_gleich(b->text, text))
        {
            return b;
        }
        else
        {
            k = (k + 1) & 0x3FFFFFFF;
            b = prog->code_bäume;
        }
    }
    *kennung = k;
    return NULL;
}

static VM_codebaum_t*
vm_codebaum(BIS_speicher_t* speicher, SPF_vm_programm_t* prog, const SPF_backend_optionen_t* opt, BIS_text_t text,
    BIS_text_t* meldung)
{
    n64 kennung = vm_code_streuen(14695981039346656037ULL, text);
    for (g32 i = 0; vm_code_erweiterung(opt, i) != NULL; ++i)
    {
        kennung = vm_code_streuen(vm_code_streuen(kennung, bis_text("\n#")), vm_code_erweiterung(opt, i)->name);
    }
    BIS_text_t datei = bis_text("<code>");
    VM_codebaum_t* baum = vm_codebaum_suchen(prog, datei, -1, text, &kennung);
    if (baum != NULL)
    {
        return baum;
    }

    baum = speicher->Anfordern(speicher, sizeof(VM_codebaum_t));
    char* kopie = speicher->Anfordern(speicher, text.größe + 1);
    if (text.größe > 0)
    {
        memcpy(kopie, text.daten, (size_t)text.größe);
    }
    kopie[text.größe] = '\0';
    *baum = (VM_codebaum_t){ .nächster = prog->code_bäume, .kennung = kennung, .datei = datei, .versatz = -1,
        .text = { .daten = kopie, .größe = text.größe } };
    baum->text.länge = bis_text_länge(baum->text);
    bis_sf_init(&baum->knoten);

    // Ein eigener Schöpfer: Niemand hört zu, und nichts davon gehört zum Programm
    SPF_schöpfer_t* schöpfer = speicher->Anfordern(speicher, sizeof(SPF_schöpfer_t));
    *schöpfer = spf_schöpfer(speicher, speicher, bis_bs());
    BIS_Feld(SYN_knoten_t) gelesen = {0};
    w32 ist_liste = false;
    BIS_text_t grund = bis_text("");
    SPF_lexer_t* lexer = spf_lexer(speicher, datei, baum->text);
    if (opt->code_schöpfer != NULL)
    {
        spf_erweiterungen_ausleihen(schöpfer, lexer, opt->code_schöpfer, &opt->code_stelle);
    }
    if (!spf_syn_code_lesen(schöpfer, lexer, &gelesen, &ist_liste, &grund))
    {
        *meldung = vm_code_melden(speicher, "Dieser Code lässt sich nicht lesen: »%.*s%s«. %.*s%s", text, grund);
        if (vm_code_erweiterung_fehlt(opt))
        {
            *meldung = spf_diagnostik_formatieren(speicher,
                "%s%s Eigene Syntax gilt hier nur mit »#erweiterung« in dieser Datei.", meldung->daten,
                meldung->daten[meldung->größe - 1] == '.' ? "" : ".");
        }
        return NULL;
    }
    SYN_knoten_t* wurzel = ist_liste ? NULL : bis_feld_zgr_element(gelesen, 0);
    SYN_kontext_e kontext = wurzel == NULL ? SYN_KONTEXT_KEINER
        : wurzel->kategorie == AST_KNOTEN_KATEGORIE_AUSDRUCK ? SYN_KONTEXT_AUSDRUCK : SYN_KONTEXT_SPEZIFIZIERUNG;
    vm_codebaum_aufnehmen(speicher, baum, wurzel, 0, kontext, gelesen);
    prog->code_bäume = baum;
    return baum;
}

// Zeigt `adresse` auf ein `Selbst/Symbol` dieses Programms? Dann steht in `dekl` die Routine, die es beschreibt, sonst NULL
static w32
vm_symbol_deklaration(const SPF_vm_programm_t* prog, n8* mem, n64 adresse, const SYN_knoten_t** dekl)
{
    *dekl = NULL;
    prog = prog->symbole_aus != NULL ? prog->symbole_aus : prog;
    n64 anzahl = prog->modul != NULL ? bis_sf_anzahl(&prog->modul->globale) : 0;
    for (n64 i = 0; i < anzahl && i < bis_sf_anzahl(&prog->global_versätze); ++i)
    {
        const SPF_ir_global_t* g = bis_sf_element(&prog->modul->globale, i);
        if (g->ist_symbol && vm_adresse(mem, bis_sf_wert(&prog->global_versätze, i)) == adresse)
        {
            *dekl = g->symbol_deklaration;
            return true;
        }
    }
    return false;
}

// Beantwortet SPF_WERKBANK_SYMBOL_RUMPF für eine Routine dieses Programms. Der Baum des Programms ist schon geprüft und
// dabei verändert; darum wird die Deklaration hier noch einmal gelesen, an ihrer Stelle und mit ihren Erweiterungen
static w32
vm_routine_rumpf(BIS_speicher_t* speicher, SPF_vm_programm_t* prog, const SPF_backend_optionen_t* opt,
    const SYN_knoten_t* dekl, n64* ergebnis, BIS_text_t* meldung)
{
    if (opt->code_schöpfer == NULL)
    {
        *meldung = bis_text("VM: Den Rumpf eigener Routinen gibt es nur beim Erstellen: in einer Konstante, »#!« oder hinter #einfügen");
        return false;
    }
    *ergebnis = 0;
    const SYN_knoten_t* rumpf = spf_syn_routine_rumpf(dekl);
    if (rumpf == NULL || spf_stelle_text(&dekl->spanne.von).daten == NULL)
    {
        return true;
    }

    const SPF_stelle_t* von = &dekl->spanne.von;
    BIS_text_t text = spf_stelle_text(von); // die Datei bis zum Ende der Routine
    text.größe = rumpf->spanne.bis.versatz < text.größe ? rumpf->spanne.bis.versatz : text.größe;
    char stelle[32];
    snprintf(stelle, sizeof(stelle), "\n@%d", (int)von->versatz);
    n64 kennung = vm_code_streuen(vm_code_streuen(14695981039346656037ULL, spf_stelle_datei(von)), bis_text(stelle));
    VM_codebaum_t* baum = vm_codebaum_suchen(prog, spf_stelle_datei(von), von->versatz, text, &kennung);
    if (baum == NULL)
    {
        baum = speicher->Anfordern(speicher, sizeof(VM_codebaum_t));
        *baum = (VM_codebaum_t){ .nächster = prog->code_bäume, .kennung = kennung, .datei = spf_stelle_datei(von),
            .versatz = von->versatz, .text = text };
        bis_sf_init(&baum->knoten);
        SPF_schöpfer_t* schöpfer = speicher->Anfordern(speicher, sizeof(SPF_schöpfer_t));
        *schöpfer = spf_schöpfer(speicher, speicher, bis_bs());
        SPF_lexer_t* lexer = spf_lexer(speicher, spf_stelle_datei(von), text);
        spf_erweiterungen_ausleihen(schöpfer, lexer, opt->code_schöpfer, von);
        BIS_text_t grund = bis_text("");
        SYN_knoten_t* gelesen = spf_syn_deklaration_nachlesen(schöpfer, lexer, von->versatz, &grund);
        rumpf = spf_syn_routine_rumpf(gelesen);
        if (rumpf == NULL)
        {
            BIS_text_t zeile = { .daten = text.daten + von->versatz, .größe = text.größe - von->versatz };
            *meldung = vm_code_melden(speicher, "Der Rumpf dieser Routine lässt sich nicht lesen: »%.*s%s«. %.*s%s", zeile, grund);
            return false;
        }
        vm_codebaum_aufnehmen(speicher, baum, gelesen, 0, SYN_KONTEXT_ANWEISUNG_DATEI, (BIS_feld_t){0});
        for (n64 i = 0; i < bis_sf_anzahl(&baum->knoten) && baum->rumpf == 0; ++i)
        {
            baum->rumpf = bis_sf_element(&baum->knoten, i)->knoten == rumpf ? i + 1 : 0;
        }
        prog->code_bäume = baum;
    }
    *ergebnis = baum->rumpf != 0 ? VM_CODEKNOTEN | baum->kennung << 32 | baum->rumpf : 0;
    return true;
}

// Platz im Textbereich: `bytes` wachsen nach oben, `verbund` (Vielfaches von 8) nach unten. NULL: Er ist voll
static n8*
vm_code_platz(SPF_vm_programm_t* prog, n8* mem, n64 bytes, n64 verbund, n8** verbund_zgr)
{
    n64* text_ende = (n64*)(mem + prog->globale_bytes);
    n64 anfang = *text_ende == 0 ? prog->globale_bytes + 8 : *text_ende;
    n64 grenze = vm_text_grenze(mem, prog->globale_bytes, prog->text_bereich);
    if (verbund > grenze || bytes > grenze - verbund || anfang + bytes >= grenze - verbund)
    {
        return NULL;
    }
    *text_ende = anfang + bytes;
    n64 zähler = prog->globale_bytes + prog->text_bereich - 8;
    n64 verbunde = zähler - (grenze - verbund);
    memcpy(mem + zähler, &verbunde, 8);
    *verbund_zgr = mem + grenze - verbund;
    return mem + anfang;
}

static w32
vm_code_text_ablegen(SPF_vm_programm_t* prog, n8* mem, BIS_text_t text, n64* adresse)
{
    n8* verbund = NULL;
    n8* bytes = vm_code_platz(prog, mem, (n64)text.größe + 1, 16, &verbund);
    if (bytes == NULL)
    {
        return false;
    }
    if (text.größe > 0)
    {
        memcpy(bytes, text.daten, (size_t)text.größe);
    }
    bytes[text.größe] = 0;
    n64 kopf[2] = { (n64)(uintptr_t)bytes, (n64)text.größe };
    memcpy(verbund, kopf, sizeof(kopf));
    *adresse = (n64)(uintptr_t)verbund;
    return true;
}

// Beantwortet SPF_WERKBANK_CODE_KNOTEN für `code`, SPF_WERKBANK_SYMBOL_RUMPF für `dekl` und die übrigen Rufe für die Kennung
// `kennung`
static w32
vm_code_knoten_ruf(BIS_speicher_t* speicher, SPF_vm_programm_t* prog, const SPF_backend_optionen_t* opt, n8* mem, g32 ruf,
    BIS_text_t code, const SYN_knoten_t* dekl, n64 kennung, g64 feld, n64* ergebnis, BIS_text_t* meldung)
{
    if (prog->text_bereich != SPF_VM_CODEBEREICH_GRÖSSE)
    {
        *meldung = bis_text("VM: Knoten von Code gibt es hier nicht; sie gehören in eine Konstante, »#!« oder hinter #einfügen");
        return false;
    }
    if (ruf == SPF_WERKBANK_CODE_KNOTEN)
    {
        const VM_codebaum_t* neu = vm_codebaum(speicher, prog, opt, code, meldung);
        *ergebnis = neu != NULL ? VM_CODEKNOTEN | neu->kennung << 32 | 1 : 0;
        return neu != NULL;
    }
    if (ruf == SPF_WERKBANK_SYMBOL_RUMPF)
    {
        return vm_routine_rumpf(speicher, prog, opt, dekl, ergebnis, meldung);
    }

    VM_codebaum_t* baum = prog->code_bäume;
    while (baum != NULL && baum->kennung != (kennung >> 32 & 0x3FFFFFFF))
    {
        baum = baum->nächster;
    }
    n64 nummer = kennung & 0xFFFFFFFFULL;
    if (baum == NULL || nummer == 0 || nummer > bis_sf_anzahl(&baum->knoten))
    {
        *meldung = bis_text("VM: Dieser Knoten gehört zu Code aus einem anderen Lauf; hier zuerst »code/Knoten()« oder »Rumpf(symbol)« rufen");
        return false;
    }
    VM_codeknoten_t* k = bis_sf_element(&baum->knoten, nummer - 1);
    n64 baumteil = kennung & ~0xFFFFFFFFULL;
    n64* fach = NULL;
    BIS_text_t text = bis_text("");
    switch (ruf)
    {
        case SPF_WERKBANK_KNOTEN_ZAHL:
        {
            if (feld == SPF_KNOTEN_ZAHL_ELTERN)
            {
                *ergebnis = k->eltern != 0 ? baumteil | (n64)k->eltern : 0;
            }
            else if (feld == SPF_KNOTEN_ZAHL_ART)
            {
                *ergebnis = (n64)syn_knotenart_nummer(k->knoten != NULL ? k->knoten->art : AST_KNOTEN_DATEI);
            }
            else // Typ und Bezug hat er nicht: 0
            {
                SYN_ort_t ort = k->knoten != NULL ? syn_knoten_ort(k->knoten) : syn_text_ort(baum->datei, baum->text);
                *ergebnis = (n64)syn_ort_zahl(&ort, (g32)feld);
            }
            return true;
        }
        case SPF_WERKBANK_KNOTEN_TEXT:
            if (feld < 0 || feld >= SPF_KNOTEN_TEXT_ANZAHL)
            {
                *meldung = bis_text("VM: Unbekannter Syntaxbaum-Ruf in den Ersteller");
                return false;
            }
            fach = &k->texte[feld];
            text = feld == SPF_KNOTEN_TEXT_DATEI ? baum->datei
                : feld == SPF_KNOTEN_TEXT_ZEICHEN ? syn_knoten_zeichen(k->knoten)
                : k->knoten == NULL ? (feld == SPF_KNOTEN_TEXT_QUELLTEXT ? baum->text : bis_text(""))
                : feld == SPF_KNOTEN_TEXT_QUELLTEXT ? syn_knoten_quelltext(k->knoten) : syn_knoten_name(k->knoten);
            break;
        case SPF_WERKBANK_KNOTEN_CODE:
            fach = &k->code;
            if (*fach == 0)
            {
                const VM_codeknoten_t* eltern = k->eltern != 0 ? bis_sf_element(&baum->knoten, (n64)(k->eltern - 1)) : NULL;
                text = k->eltern == 0 && baum->rumpf == 0 ? baum->text
                    : spf_syn_knoten_code(speicher, k->knoten, eltern != NULL ? eltern->knoten : NULL, k->kontext);
            }
            break;
        case SPF_WERKBANK_KNOTEN_KINDER:
            if (k->kinder_adresse == 0)
            {
                n8* verbund = NULL;
                if (vm_code_platz(prog, mem, 0, 16 + 8 * (n64)k->kinder_anzahl, &verbund) == NULL)
                {
                    break;
                }
                n64 kopf[2] = { k->kinder_anzahl > 0 ? (n64)(uintptr_t)(verbund + 16) : 0, (n64)k->kinder_anzahl };
                memcpy(verbund, kopf, sizeof(kopf));
                for (g32 i = 0; i < k->kinder_anzahl; ++i)
                {
                    n64 kind = baumteil | (n64)k->kinder[i];
                    memcpy(verbund + 16 + 8 * i, &kind, 8);
                }
                k->kinder_adresse = (n64)(uintptr_t)verbund;
            }
            *ergebnis = k->kinder_adresse;
            return true;
        case SPF_WERKBANK_KNOTEN_SYMBOL:
            *meldung = bis_text("VM: Knoten von Code haben weder Typ noch Bezug: Er ist noch nirgends geprüft");
            return false;
        default:
            *meldung = bis_text("VM: Knoten von Code lassen sich nur lesen. Neuen Code baut »#code { … }« mit Lücken »#(…)«");
            return false;
    }
    if (fach == NULL || (*fach == 0 && !vm_code_text_ablegen(prog, mem, text, fach)))
    {
        *meldung = bis_text("VM: Zu viel Code: Alle Texte und Knoten von Code eines Laufs zusammen dürfen 8 MiB ergeben");
        return false;
    }
    *ergebnis = *fach;
    return true;
}
