// Prüfung von Formattexten zur Erstellungszeit (sss-0z5).
// Wird in semantik.c eingebunden. Die Grammatik muss zu `Formatiere...` in d/std/ea.sss passen:
//   '{' [Nummer] [':' [[Füllzeichen] '<' | '>' | '^'] ['+'] ['0'] [Breite] ['.' Stellen] ['x'|'X'|'b'|'o']] '}'
//   '{{' und '}}' stehen für die Klammern selbst.

// Ein `Text` direkt vor `..*dyn Formatierbar` ist ein Formattext
static w32
sem_ist_format_signatur(BIS_feld_t parameter)
{
    g32 anzahl = bis_feld_anzahl(parameter);
    if (anzahl < 2)
    {
        return false;
    }

    SYN_knoten_t* werte = bis_feld_zgr_element(parameter, anzahl - 1);
    SYN_knoten_t* format = bis_feld_zgr_element(parameter, anzahl - 2);
    if (!syn_parameter_ist_variadisch(werte) || format->deklaration == NULL ||
        bis_feld_anzahl(format->deklaration->namen) != 1)
    {
        return false;
    }

    SYN_knoten_t* f_spez = format->deklaration->spezifizierung;
    if (!Spezifizierung_Gültig(f_spez) || f_spez->art != AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER ||
        !bis_text_ist_gleich(f_spez->spezifizierung->bezeichner.name, bis_text("Text")))
    {
        return false;
    }

    SYN_knoten_t* element = werte->deklaration->spezifizierung->spezifizierung->feld.basis;
    if (element == NULL || element->art != AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER)
    {
        return false;
    }
    SYN_knoten_t* dyn = element->spezifizierung->zeiger.basis;
    if (dyn == NULL || dyn->art != AST_KNOTEN_SPEZIFIZIERUNG_DYN)
    {
        return false;
    }
    SYN_knoten_t* vertrag = dyn->spezifizierung->dyn.vertrag_spez;
    return vertrag != NULL && vertrag->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER &&
           bis_text_ist_gleich(vertrag->spezifizierung->bezeichner.name, bis_text("Formatierbar"));
}

typedef struct
{
    g64 nummer;      // -1: fortlaufend
    w32 vorzeichen;
    w32 nullen;
    w32 genauigkeit;
    char art;        // 0 oder x X b o
} SEM_platzhalter_t;

static g64
sem_format_zahl(const char* t, g64 länge, g64* i)
{
    g64 erg = -1;
    while (*i < länge && t[*i] >= '0' && t[*i] <= '9')
    {
        erg = (erg < 0 ? 0 : erg * 10) + (t[*i] - '0');
        if (erg > 1000000) erg = 1000000;
        *i += 1;
    }
    return erg;
}

// Liest den Platzhalter hinter '{'; *i steht danach hinter '}'
static w32
sem_format_platzhalter_lesen(const char* t, g64 länge, g64* i, SEM_platzhalter_t* p)
{
    *p = (SEM_platzhalter_t){ .nummer = -1 };
    p->nummer = sem_format_zahl(t, länge, i);

    if (*i < länge && t[*i] == ':')
    {
        *i += 1;

        // Füllzeichen darf ein beliebiges UTF-8-Zeichen sein, wenn eine Ausrichtung folgt
        g64 nach = *i + 1;
        while (nach < länge && ((unsigned char)t[nach] & 0xC0) == 0x80) ++nach;
        if (nach < länge && (t[nach] == '<' || t[nach] == '>' || t[nach] == '^'))
        {
            *i = nach + 1;
        }
        else if (*i < länge && (t[*i] == '<' || t[*i] == '>' || t[*i] == '^'))
        {
            *i += 1;
        }

        if (*i < länge && t[*i] == '+') { p->vorzeichen = true; *i += 1; }
        if (*i < länge && t[*i] == '0') { p->nullen = true; *i += 1; }
        sem_format_zahl(t, länge, i);
        if (*i < länge && t[*i] == '.')
        {
            *i += 1;
            if (sem_format_zahl(t, länge, i) < 0) return false;
            p->genauigkeit = true;
        }
        if (*i < länge && (t[*i] == 'x' || t[*i] == 'X' || t[*i] == 'b' || t[*i] == 'o'))
        {
            p->art = t[*i];
            *i += 1;
        }
    }

    if (*i >= länge || t[*i] != '}') return false;
    *i += 1;
    return true;
}

static const char*
sem_format_angabe_prüfen(SEM_platzhalter_t p, SEM_datentyp_t* dt)
{
    if (dt != NULL && dt->art == SPF_DATENTYP_ART_ZEIGER)
    {
        dt = dt->zeiger.basis;
    }
    // Eigene Typen werten die Angabe selbst aus; verpackte Werte sind unbekannt
    if (!Datentyp_Gültig(dt) ||
        (dt->art != SPF_DATENTYP_ART_GANZE_ZAHL && dt->art != SPF_DATENTYP_ART_DEZIMAL_ZAHL &&
         dt->art != SPF_DATENTYP_ART_TEXT && dt->art != SPF_DATENTYP_ART_BOOL))
    {
        return NULL;
    }

    w32 ganz = dt->art == SPF_DATENTYP_ART_GANZE_ZAHL;
    w32 dezimal = dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL;
    if (p.art != 0 && !ganz)
    {
        return "Die Angaben x, X, b und o sind nur für ganze Zahlen erlaubt.";
    }
    if (p.genauigkeit && !dezimal && dt->art != SPF_DATENTYP_ART_TEXT)
    {
        return "Eine Genauigkeit '.n' ist nur für Dezimalzahlen und Texte erlaubt.";
    }
    if ((p.vorzeichen || p.nullen) && !ganz && !dezimal)
    {
        return "Die Angaben '+' und '0' sind nur für Zahlen erlaubt.";
    }
    return NULL;
}

static void
sem_format_prüfen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* bündel)
{
    SYN_knoten_t* format = bündel->ausdruck->variadisch.format;
    BIS_feld_t elemente = bündel->ausdruck->variadisch.elemente;
    w32 spreizung = bündel->ausdruck->variadisch.ist_spreizung;
    g64 anzahl = bis_feld_anzahl(elemente);
    const char* fehler = NULL;

    if (format->art != AST_KNOTEN_AUSDRUCK_TEXT)
    {
        // Weiterreichen: eigener Formattext-Parameter zusammen mit den eigenen Werten
        SYN_knoten_t* folge = spreizung ? bis_feld_zgr_element(elemente, 0) : NULL;
        if (format->symbol != NULL && format->symbol->format_rolle == 1 &&
            folge != NULL && folge->symbol != NULL && folge->symbol->format_rolle == 2)
        {
            return;
        }
        fehler = "Der Formattext muss ein Textliteral sein (oder samt '..werte' weitergereicht werden).";
    }
    else if (spreizung)
    {
        fehler = "Mit '..folge' ist die Anzahl der Werte zur Erstellungszeit unbekannt.";
    }

    if (fehler != NULL)
    {
        spf_diagnostik_melden_fehler_variadisch(
            speicher, semantik->diagnostik, format->spanne, bis_text((char*)fehler));
        return;
    }

    const char* t = format->ausdruck->text.wert.daten;
    g64 länge = format->ausdruck->text.wert.größe;
    w32* benutzt = speicher->Anfordern(speicher, (anzahl + 1) * (g64)sizeof(w32));
    memset(benutzt, 0, (size_t)(anzahl + 1) * sizeof(w32));
    g64 fortlaufend = 0;

    for (g64 i = 0; i < länge && fehler == NULL;)
    {
        char z = t[i++];
        if (z != '{' && z != '}')
        {
            continue;
        }
        if (i < länge && t[i] == z)
        {
            ++i;
            continue;
        }
        SEM_platzhalter_t p;
        if (z == '}' || !sem_format_platzhalter_lesen(t, länge, &i, &p))
        {
            fehler = "Ungültiger Platzhalter im Formattext (Klammern werden als '{{' und '}}' geschrieben).";
            break;
        }
        g64 nummer = p.nummer >= 0 ? p.nummer : fortlaufend++;
        if (nummer >= anzahl)
        {
            fehler = "Der Formattext verlangt mehr Werte als angegeben.";
            break;
        }
        benutzt[nummer] = true;
        SYN_knoten_t* element = bis_feld_zgr_element(elemente, (g32)nummer);
        fehler = sem_format_angabe_prüfen(p, element->datentyp);
    }

    for (g64 i = 0; i < anzahl && fehler == NULL; ++i)
    {
        if (!benutzt[i])
        {
            fehler = "Ein angegebener Wert kommt im Formattext nicht vor.";
        }
    }

    if (fehler != NULL)
    {
        spf_diagnostik_melden_fehler_variadisch(
            speicher, semantik->diagnostik, format->spanne, bis_text((char*)fehler));
    }
}
