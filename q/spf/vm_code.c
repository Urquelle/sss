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
    return spf_zeichen_mit_daten(rest, (g32)ab, 0, (BIS_text_t){0}, (BIS_text_t){0});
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
// dort weiterwachsen, wo er liegt (vm_code_fortsetzen). Das letzte Wort zählt die Bytes der Verbunde.
static n64
vm_text_grenze(const n8* mem, n64 bereich, n64 bereich_größe)
{
    n64 zähler = bereich + bereich_größe - 8;
    n64 verbunde = 0;
    memcpy(&verbunde, mem + zähler, 8);
    return zähler - verbunde;
}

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
