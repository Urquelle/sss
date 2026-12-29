// Setzt `#code { … }` mit Lücken zusammen (k/code-generation.md, Abschnitt 3.2). Wird von vm.c eingebunden.
//
// Argumente des Rufs SPF_WERKBANK_CODE_BAUEN: ein Schema mit einem Zeichen je Lücke, je Lücke der Text davor, ihr Wert und
// ihr Quelltext, zuletzt der Text dahinter. Schema: 'a' steht für einen Ausdruck, 'n' für einen Namen; groß, wenn der Wert
// `Code` ist. Wie Code als Text aussieht, steht in spf/syntax_code.c.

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
    char puffer[320];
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
    w32 ist_name = art == 'n' || art == 'N';
    w32 ist_liste = (art == 'A' || art == 'N') && wert.größe > 0 && wert.daten[wert.größe - 1] == '\n';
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
    if (wert.größe == 0)
    {
        *meldung = vm_code_melden(speicher, "Der Wert der Lücke %.*s%s ist leer%.*s%s", quelltext, bis_text("."));
        return false;
    }
    if (ist_name && !vm_ist_wort(wert))
    {
        *meldung = vm_code_melden(
            speicher, "Die Lücke %.*s%s steht für einen Namen, ihr Wert ist aber »%.*s%s«.", quelltext, wert);
        return false;
    }
    if (!ist_name && ist_liste)
    {
        *meldung = vm_code_melden(speicher,
            "Die Lücke %.*s%s steht für einen Ausdruck, ihr Code ist aber eine Liste von Anweisungen: »%.*s%s«.", quelltext,
            wert);
        return false;
    }
    if (ist_name || vm_ist_wort(wert) || vm_ist_textliteral(wert))
    {
        vm_code_anhängen(c, wert);
        return true;
    }
    w32 kommentar = false; // er reicht bis zum Zeilenende und verschluckte sonst die Klammer
    for (g64 i = 0; i + 1 < wert.größe && !kommentar; ++i)
    {
        kommentar = wert.daten[i] == '#' && wert.daten[i + 1] == '#';
    }
    vm_code_anhängen(c, bis_text("("));
    vm_code_anhängen(c, wert);
    vm_code_anhängen(c, bis_text(kommentar ? "\n)" : ")"));
    return true;
}

// `werte` sind die Argumente; das Ergebnis liegt wie die Texte einer Werkbank im Textbereich: { daten; länge; Bytes; 0 }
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
    n64 verbund = vm_ausrichten(*text_ende, 8);
    VM_code_t c = { .mem = mem, .anfang = verbund + 16, .ende = verbund + 16, .grenze = bereich + bereich_größe };
    for (g32 i = 0; i < (anzahl - 2) / 3; ++i)
    {
        const BIS_text_t* l = &werte[1 + 3 * i]; // davor, Wert, Quelltext
        vm_code_anhängen(&c, l[0]);
        if (!vm_code_lücke_füllen(speicher, &c, werte[0].daten[i], l[1], l[2], meldung))
        {
            return false;
        }
    }
    vm_code_anhängen(&c, werte[anzahl - 1]);
    if (c.voll)
    {
        *meldung = bis_text("VM: Zu viel Code: Alle #code eines Laufs zusammen dürfen 8 MiB ergeben");
        return false;
    }
    n64 kopf[2] = { vm_adresse(mem, c.anfang), c.ende - c.anfang };
    memcpy(mem + verbund, kopf, sizeof(kopf));
    mem[c.ende] = 0;
    *text_ende = c.ende + 1;
    *ergebnis = vm_adresse(mem, verbund);
    return true;
}
