// Modulparameter (k/module-parameters.md): Argumente eines `#import` in die Parameter des Moduls
// einsetzen und Ausprägungen unterscheiden.
//
// Der Importeur wertet seine Argumente selbst aus (spf/bedingt.c). Hier wird aus jedem Wert wieder ein
// Literal, das anstelle des Standardwerts in der Deklaration steht. Typ und Bereich prüft danach die
// Auflösung des Moduls, genau wie beim Standardwert. Ein Typ bleibt dagegen derselbe `SEM_datentyp_t`
// wie beim Importeur (semantik_import.c).
//
// Wird von modul.c eingebunden.

static BIS_text_t sem_typ_kurzname(BIS_speicher_t* speicher, SEM_datentyp_t* dt);
static BIS_text_t sem_typ_identität(BIS_speicher_t* speicher, SEM_datentyp_t* dt);
static BIS_text_t sem_texte_verbinden(BIS_speicher_t* speicher, BIS_text_t erster, BIS_text_t zweiter);
static SYN_knoten_t* sem_ausdruck_als_typ(BIS_speicher_t* speicher, SYN_knoten_t* knoten);

static void
modul_parameter_melden(
    BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SPF_spanne_t spanne, const char* text,
    SPF_diagnostik_schwere_e schwere)
{
    char* kopie = speicher->Anfordern(speicher, (g64)strlen(text) + 1);
    strcpy(kopie, text);
    spf_diagnostik_melden_fehler(speicher, diagnostik, spanne,
        spf_fehler_mit_schwere(speicher, bis_text(kopie), SPF_FEHLER_KENNUNG_MODULPARAMETER, schwere));
}

static BIS_text_t
modul_parameter_name(const SYN_knoten_t* dekl)
{
    SYN_knoten_t* name = bis_feld_zgr_element(dekl->deklaration->namen, 0);
    return name->ausdruck->bezeichner.wert;
}

// Parameter stammen nur aus der importierten Datei selbst, nicht aus Dateien, die sie per `#lade` einbindet
static w32
modul_ist_parameter(const SYN_asb_t* asb, const SYN_knoten_t* dekl)
{
    return dekl->deklaration->ist_parameter && dekl->herkunft != NULL
        && bis_text_ist_gleich(dekl->herkunft->quelle, asb->dateiname);
}

static SYN_knoten_t*
modul_parameter_suchen(const SYN_asb_t* asb, BIS_text_t name)
{
    for (n64 i = 0; asb->auflösung != NULL && i < bis_sf_anzahl(&asb->auflösung->konstanten); ++i)
    {
        SYN_knoten_t* dekl = bis_sf_element(&asb->auflösung->konstanten, i)->knoten;
        if (modul_ist_parameter(asb, dekl) && bis_text_ist_gleich(modul_parameter_name(dekl), name))
        {
            return dekl;
        }
    }
    return NULL;
}

// Eintrag einer Variante ohne Nutzdaten zu ihrer Marke, sonst leer
static BIS_text_t
modul_variante_eintrag(const SEM_datentyp_t* typ, g64 marke)
{
    g64 breite = typ->variante.tag_typ != NULL ? typ->variante.tag_typ->größe : 4;
    n64 maske = breite >= 8 ? ~(n64)0 : ((n64)1 << (breite * 8)) - 1;
    for (g32 i = 0; i < bis_feld_anzahl(typ->variante.einträge); ++i)
    {
        SEM_datentyp_variante_eintrag_t* e = bis_feld_zgr_element(typ->variante.einträge, i);
        if (((n64)e->tag & maske) == ((n64)marke & maske))
        {
            return e->name;
        }
    }
    return bis_text("");
}

// Der ausgewertete Wert eines Arguments als Literal an derselben Stelle im Quelltext
static SYN_knoten_t*
modul_argument_literal(BIS_speicher_t* speicher, SYN_knoten_t* ausdruck)
{
    SPF_spanne_t spanne = ausdruck->spanne;
    if (ausdruck->wert == NULL)
    {
        return syn_knoten_klonen(speicher, ausdruck); // `/Eintrag`
    }
    BIS_wert_t* wert = ausdruck->wert;
    const SEM_datentyp_t* typ = ausdruck->datentyp;
    if (typ->art == SPF_DATENTYP_ART_VARIANTE)
    {
        return syn_ausdruck_variante_kurz(speicher, spanne, modul_variante_eintrag(typ, wert->wert_g64));
    }
    switch (wert->art)
    {
        case BIS_WERT_ART_WAHRHEITSWERT:
            return syn_ausdruck_bezeichner(
                speicher, spanne, bis_text(wert->wert_w32 ? SCHLÜSSELWORT_WAHR : SCHLÜSSELWORT_UNWAHR));
        case BIS_WERT_ART_TEXT:
            return syn_ausdruck_text(speicher, spanne, wert->wert_txt);
        case BIS_WERT_ART_DEZIMALZAHL:
        {
            w32 negativ = wert->wert_d64 < 0.0;
            SYN_knoten_t* erg = syn_ausdruck_dezimalzahl(speicher, spanne, negativ ? -wert->wert_d64 : wert->wert_d64);
            return negativ ? syn_ausdruck_unär(speicher, spanne, AST_AUSDRUCK_UNÄR_MINUS, erg) : erg;
        }
        default: break;
    }

    // Literale sind Beträge: ein negativer Wert bekommt sein Minus zurück
    n64 unten = (n64)wert->wert_128.unten;
    n64 oben = typ->größe == 16 ? (n64)wert->wert_128.oben : 0;
    w32 negativ = !sem_datentyp_ist_vorzeichenlos((SEM_datentyp_t*)typ)
        && (typ->größe == 16 ? (g64)oben < 0 : (g64)unten < 0);
    if (negativ)
    {
        unten = ~unten + 1;
        oben = typ->größe == 16 ? ~oben + (unten == 0 ? 1 : 0) : 0;
    }
    SYN_knoten_t* erg = syn_ausdruck_ganzzahl(speicher, spanne, (g64)unten);
    erg->ausdruck->ganzzahl.hoch = (g64)oben;
    return negativ ? syn_ausdruck_unär(speicher, spanne, AST_AUSDRUCK_UNÄR_MINUS, erg) : erg;
}

// --- Schlüssel ----------------------------------------------------------------------------------

typedef struct MODUL_wertangabe_t
{
    BIS_text_t name;
    const BIS_wert_t* wert; // NULL: `eintrag` gilt
    const SEM_datentyp_t* typ;
    BIS_text_t eintrag;
    w32 ist_typ; // `eintrag` benennt einen Typ
} MODUL_wertangabe_t;

typedef BIS_SegmentFeld(MODUL_wertangabe_t) MODUL_wertangaben_t;

static void
modul_wertangabe_einsortieren(BIS_speicher_t* speicher, MODUL_wertangaben_t* liste, MODUL_wertangabe_t neu)
{
    bis_sf_hinzufügen(speicher, liste, neu);
    for (n64 i = bis_sf_anzahl(liste) - 1; i > 0; --i)
    {
        MODUL_wertangabe_t* a = bis_sf_element(liste, i - 1);
        MODUL_wertangabe_t* b = bis_sf_element(liste, i);
        g32 kürzer = a->name.größe < b->name.größe ? (g32)a->name.größe : (g32)b->name.größe;
        int vergleich = memcmp(a->name.daten, b->name.daten, (size_t)kürzer);
        if (vergleich < 0 || (vergleich == 0 && a->name.größe <= b->name.größe))
        {
            break;
        }
        MODUL_wertangabe_t t = *a;
        *a = *b;
        *b = t;
    }
}

// `{TIEFE=64;ZIEL=»a«}`, nach Namen geordnet: gleiche Werte ergeben denselben Text. Ein langer Text steht
// verkürzt da, mit Länge und Streuwert
static BIS_text_t
modul_wertangaben_text(BIS_speicher_t* speicher, MODUL_wertangaben_t* liste)
{
    n64 platz = 8;
    for (n64 i = 0; i < bis_sf_anzahl(liste); ++i)
    {
        MODUL_wertangabe_t* a = bis_sf_element(liste, i);
        platz += (n64)a->name.größe + (n64)a->eintrag.größe + 128;
    }
    char* puffer = speicher->Anfordern(speicher, (g64)platz);
    n64 n = 0;
    puffer[n++] = '{';
    for (n64 i = 0; i < bis_sf_anzahl(liste); ++i)
    {
        MODUL_wertangabe_t* a = bis_sf_element(liste, i);
        n += (n64)snprintf(puffer + n, platz - n, "%s%.*s=", i > 0 ? ";" : "", (int)a->name.größe, a->name.daten);
        BIS_text_t eintrag = a->eintrag;
        if (a->wert != NULL && a->typ->art == SPF_DATENTYP_ART_VARIANTE)
        {
            eintrag = modul_variante_eintrag(a->typ, a->wert->wert_g64);
        }
        if (a->ist_typ)
        {
            n += (n64)snprintf(puffer + n, platz - n, "%.*s", (int)eintrag.größe, eintrag.daten);
        }
        else if (a->wert == NULL || a->typ->art == SPF_DATENTYP_ART_VARIANTE)
        {
            n += (n64)snprintf(puffer + n, platz - n, "/%.*s", (int)eintrag.größe, eintrag.daten);
        }
        else if (a->wert->art == BIS_WERT_ART_WAHRHEITSWERT)
        {
            n += (n64)snprintf(puffer + n, platz - n, "%s", a->wert->wert_w32 ? "wahr" : "unwahr");
        }
        else if (a->wert->art == BIS_WERT_ART_DEZIMALZAHL)
        {
            n += (n64)snprintf(puffer + n, platz - n, "%.17g", a->wert->wert_d64);
        }
        else if (a->wert->art == BIS_WERT_ART_TEXT)
        {
            BIS_text_t t = a->wert->wert_txt;
            if (t.größe <= 32)
            {
                n += (n64)snprintf(puffer + n, platz - n, "»%.*s«", (int)t.größe, t.größe > 0 ? t.daten : "");
            }
            else
            {
                n64 streuwert = 14695981039346656037ULL;
                for (g64 k = 0; k < (g64)t.größe; ++k)
                {
                    streuwert = (streuwert ^ (n8)t.daten[k]) * 1099511628211ULL;
                }
                n += (n64)snprintf(puffer + n, platz - n, "»…«%lld:%016llx",
                    (long long)t.größe, (unsigned long long)streuwert);
            }
        }
        else if (a->typ->größe == 16)
        {
            n += (n64)snprintf(puffer + n, platz - n, "0x%016llx%016llx",
                (unsigned long long)a->wert->wert_128.oben, (unsigned long long)a->wert->wert_128.unten);
        }
        else if (sem_datentyp_ist_vorzeichenlos((SEM_datentyp_t*)a->typ))
        {
            n += (n64)snprintf(puffer + n, platz - n, "%llu", (unsigned long long)a->wert->wert_g64);
        }
        else
        {
            n += (n64)snprintf(puffer + n, platz - n, "%lld", (long long)a->wert->wert_g64);
        }
    }
    puffer[n++] = '}';
    puffer[n] = 0;
    return bis_text(puffer);
}

// Die übergebenen Werte als Text; leer ohne Argumente. Ein nicht auswertbares Argument ist schon gemeldet
// und fehlt, das Modul bekommt dann den Standardwert
static BIS_text_t
modul_argumente_text(BIS_speicher_t* speicher, const SYN_knoten_t* argumente)
{
    if (argumente == NULL)
    {
        return bis_text("");
    }
    MODUL_wertangaben_t liste = {0};
    bis_sf_init(&liste);
    for (g32 i = 0; i < bis_feld_anzahl(argumente->ausdruck->kompositum.eigenschaften); ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e =
            bis_feld_zgr_element(argumente->ausdruck->kompositum.eigenschaften, i);
        w32 kurz = e->ausdruck->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ;
        if (e->ist_programmweit)
        {
            continue; // gilt für alle Ausprägungen
        }
        if (e->ist_typ)
        {
            if (e->typ != NULL)
            {
                MODUL_wertangabe_t neu = {
                    .name = e->name, .eintrag = sem_typ_kurzname(speicher, e->typ), .ist_typ = true };
                modul_wertangabe_einsortieren(speicher, &liste, neu);
            }
        }
        else if (kurz || e->ausdruck->wert != NULL)
        {
            MODUL_wertangabe_t neu = {
                .name = e->name,
                .wert = kurz ? NULL : e->ausdruck->wert,
                .typ = e->ausdruck->datentyp,
                .eintrag = kurz ? e->ausdruck->ausdruck->variante_kurz.name : bis_text(""),
            };
            modul_wertangabe_einsortieren(speicher, &liste, neu);
        }
    }
    return bis_sf_anzahl(&liste) > 0 ? modul_wertangaben_text(speicher, &liste) : bis_text("");
}

// Hält Ausprägungen auseinander, deren Typargumente gleich heißen; leer ohne Typargumente
static BIS_text_t
modul_typargumente_identität(BIS_speicher_t* speicher, const SYN_knoten_t* argumente)
{
    BIS_text_t erg = bis_text("");
    for (g32 i = 0; argumente != NULL && i < bis_feld_anzahl(argumente->ausdruck->kompositum.eigenschaften); ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e =
            bis_feld_zgr_element(argumente->ausdruck->kompositum.eigenschaften, i);
        if (e->ist_typ && e->typ != NULL)
        {
            // Geordnet wird nicht: in anderer Reihenfolge entsteht eine zweite, die `ersatz` ablöst
            erg = sem_texte_verbinden(speicher, erg, e->name);
            erg = sem_texte_verbinden(speicher, erg, bis_text("="));
            erg = sem_texte_verbinden(speicher, erg, sem_typ_identität(speicher, e->typ));
            erg = sem_texte_verbinden(speicher, erg, bis_text(";"));
        }
    }
    return erg;
}

// Alle Werte nach der Auflösung, auch die Standardwerte; leer ohne Parameter oder nach einem Fehler. Typen stehen
// mit ihrer Adresse darin, mit `dauerhaft` mit dem Ort ihrer Deklaration: der ist bei jedem Lauf derselbe
static BIS_text_t
modul_parameter_text(BIS_speicher_t* speicher, const SYN_asb_t* asb, w32 dauerhaft)
{
    MODUL_wertangaben_t liste = {0};
    bis_sf_init(&liste);
    for (n64 i = 0; asb->auflösung != NULL && i < bis_sf_anzahl(&asb->auflösung->konstanten); ++i)
    {
        SYN_knoten_t* dekl = bis_sf_element(&asb->auflösung->konstanten, i)->knoten;
        if (!modul_ist_parameter(asb, dekl) || dekl->deklaration->ist_programmweit)
        {
            continue;
        }
        if (dekl->art == AST_KNOTEN_DEKLARATION_TYP_ALIAS)
        {
            SEM_symbol_t* symbol = dekl->deklaration->symbol;
            if (symbol == NULL || !Datentyp_Gültig(symbol->datentyp))
            {
                return bis_text("");
            }
            MODUL_wertangabe_t typ = { .name = modul_parameter_name(dekl),
                .eintrag = dauerhaft ? sem_typ_text(speicher, symbol->datentyp, true, 0)
                    : sem_typ_identität(speicher, symbol->datentyp),
                .ist_typ = true };
            modul_wertangabe_einsortieren(speicher, &liste, typ);
            continue;
        }
        SYN_knoten_t* wert = dekl->deklaration->initialisierung;
        if (wert->wert == NULL || wert->datentyp == NULL)
        {
            return bis_text("");
        }
        MODUL_wertangabe_t neu = {
            .name = modul_parameter_name(dekl), .wert = wert->wert, .typ = wert->datentyp, .eintrag = bis_text("") };
        modul_wertangabe_einsortieren(speicher, &liste, neu);
    }
    return bis_sf_anzahl(&liste) > 0 ? modul_wertangaben_text(speicher, &liste) : bis_text("");
}

// --- Einsetzen ----------------------------------------------------------------------------------

static void
modul_unbekannten_parameter_melden(
    BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, const SYN_asb_t* asb,
    const SYN_ausdruck_kompositum_eigenschaft_t* argument)
{
    char puffer[512];
    int n = snprintf(puffer, sizeof(puffer), "Das Modul hat keinen Parameter »%.*s«",
        (int)argument->name.größe, argument->name.daten);
    g32 anzahl = 0;
    for (n64 i = 0; asb->auflösung != NULL && i < bis_sf_anzahl(&asb->auflösung->konstanten); ++i)
    {
        SYN_knoten_t* dekl = bis_sf_element(&asb->auflösung->konstanten, i)->knoten;
        if (!modul_ist_parameter(asb, dekl))
        {
            continue;
        }
        BIS_text_t name = modul_parameter_name(dekl);
        if (n < 0 || (size_t)n + (size_t)name.größe + 16 >= sizeof(puffer))
        {
            break;
        }
        n += snprintf(puffer + n, sizeof(puffer) - (size_t)n, "%s%.*s",
            anzahl == 0 ? "; es gibt: " : ", ", (int)name.größe, name.daten);
        anzahl += 1;
    }
    if (n > 0 && (size_t)n + 32 < sizeof(puffer))
    {
        snprintf(puffer + n, sizeof(puffer) - (size_t)n, "%s", anzahl == 0 ? "; es deklariert kein #parameter." : ".");
    }
    modul_parameter_melden(speicher, diagnostik, argument->spanne, puffer, SPF_DIAGNOSTIK_SCHWERE_FEHLER);
}

// Setzt die Argumente in die frisch eingelesenen Parameter ein; `unwahr` bei einem unbekannten Namen
static w32
modul_argumente_einsetzen(
    BIS_speicher_t* speicher, SPF_diagnostik_t* diagnostik, SYN_asb_t* asb, const SYN_knoten_t* argumente)
{
    w32 erg = true;
    for (g32 i = 0; argumente != NULL && i < bis_feld_anzahl(argumente->ausdruck->kompositum.eigenschaften); ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e =
            bis_feld_zgr_element(argumente->ausdruck->kompositum.eigenschaften, i);
        SYN_knoten_t* dekl = modul_parameter_suchen(asb, e->name);
        if (dekl == NULL)
        {
            modul_unbekannten_parameter_melden(speicher, diagnostik, asb, e);
            erg = false;
        }
        else if (dekl->deklaration->ist_programmweit)
        {
            continue; // holt sich den Wert selbst (modul_programmparameter_anwenden)
        }
        else if (dekl->art == AST_KNOTEN_DEKLARATION_TYP_ALIAS)
        {
            if (!e->ist_typ)
            {
                modul_parameter_melden(speicher, diagnostik, e->spanne,
                    "Dieser Parameter ist ein Typ: erwartet wird '/Name = Typ'.", SPF_DIAGNOSTIK_SCHWERE_FEHLER);
                erg = false;
            }
            else if (e->typ != NULL)
            {
                dekl->deklaration->parameter_typ = e->typ;
                dekl->deklaration->parameter_spanne = e->ausdruck->spanne;
                dekl->deklaration->parameter_gesetzt = true;
            }
        }
        else if (e->ausdruck->wert != NULL || e->ausdruck->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ)
        {
            SYN_knoten_t* literal = modul_argument_literal(speicher, e->ausdruck);
            // Ein Wert mit festem Typ (`G32(5)`, `#! f()`) muss wie bei einer Variablen passen; ein offenes
            // Literal nimmt den Typ des Parameters an
            if (e->ausdruck->wert != NULL && (e->ausdruck->datentyp->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) == 0)
            {
                literal->datentyp = e->ausdruck->datentyp;
            }
            dekl->deklaration->initialisierung = syn_ausdruck_ausführen(speicher, e->ausdruck->spanne, literal);
            dekl->deklaration->parameter_gesetzt = true;
        }
    }
    return erg;
}

// Könnte das Argument einen Typ nennen? Literale nicht
static w32
modul_argument_kann_typ_sein(const SYN_knoten_t* ausdruck)
{
    switch (ausdruck->art)
    {
        case AST_KNOTEN_AUSDRUCK_TYP:
        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        case AST_KNOTEN_AUSDRUCK_INDEX:
        case AST_KNOTEN_AUSDRUCK_GENERIK_INSTANZ: return true;
        case AST_KNOTEN_AUSDRUCK_KLAMMER: return modul_argument_kann_typ_sein(ausdruck->ausdruck->klammer.ausdruck);
        case AST_KNOTEN_AUSDRUCK_UNÄR: return ausdruck->ausdruck->unär.op == AST_AUSDRUCK_UNÄR_DEREF;
        default: return false;
    }
}

static w32
modul_glied_ist(BIS_Feld(SPF_glied_t*) glieder, g32 i, g32 art, const char* text)
{
    if (i >= bis_feld_anzahl(glieder))
    {
        return false;
    }
    SPF_glied_t* g = bis_feld_zgr_element(glieder, i);
    return (g32)g->art == art && (text == NULL || bis_text_ist_gleich(g->text, bis_text((char*)text)));
}

typedef struct MODUL_listeneintrag_t
{
    BIS_text_t name;
    w32 ist_typ;
    w32 programmweit;
} MODUL_listeneintrag_t;

typedef BIS_SegmentFeld(MODUL_listeneintrag_t) MODUL_parameterliste_t;

// Die Namen aus `#parameter` und `#programmparameter` einer Datei, ohne sie einzulesen
static void
modul_parameterliste_lesen(
    SPF_schöpfer_t* schöpfer, BIS_text_t pfad, BIS_text_t inhalt, MODUL_parameterliste_t* liste)
{
    BIS_speicher_t* speicher = schöpfer->pspeicher;
    BIS_kette_eintrag_t* empfänger = schöpfer->empfänger.stamm;
    schöpfer->empfänger.stamm = NULL;
    SPF_lexer_t* lexer = spf_lexer(speicher, pfad, inhalt);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);
    schöpfer->empfänger.stamm = empfänger;

    g32 anzahl = bis_feld_anzahl(glieder);
    for (g32 anfang = 0; anfang < anzahl; ++anfang)
    {
        w32 programmweit = modul_glied_ist(glieder, anfang + 1, SPF_GLIED_BEZEICHNER, SCHLÜSSELWORT_PROGRAMMPARAMETER);
        if (!modul_glied_ist(glieder, anfang, SPF_GLIED_RAUTE, NULL)
            || (!programmweit && !modul_glied_ist(glieder, anfang + 1, SPF_GLIED_BEZEICHNER, SCHLÜSSELWORT_PARAMETER))
            || !modul_glied_ist(glieder, anfang + 2, SPF_GLIED_RKLAMMER_AUF, NULL))
        {
            continue;
        }
        g32 tiefe = 0;
        g32 i = anfang + 2;
        for (; i < anzahl; ++i)
        {
            w32 auf = modul_glied_ist(glieder, i, SPF_GLIED_RKLAMMER_AUF, NULL);
            w32 zu = modul_glied_ist(glieder, i, SPF_GLIED_RKLAMMER_ZU, NULL);
            w32 trennt = tiefe == 1 ? modul_glied_ist(glieder, i, SPF_GLIED_STRICHPUNKT, NULL) : tiefe == 0 && auf;
            tiefe += auf ? 1 : zu ? -1 : 0;
            if (tiefe == 0)
            {
                break;
            }
            if (trennt && modul_glied_ist(glieder, i + 1, SPF_GLIED_RAUTE, NULL))
            {
                i += 2; // `#lokal` vor dem Namen
            }
            if (trennt && modul_glied_ist(glieder, i + 1, SPF_GLIED_BEZEICHNER, NULL)
                && modul_glied_ist(glieder, i + 2, SPF_GLIED_BALKEN, NULL))
            {
                SPF_glied_t* name = bis_feld_zgr_element(glieder, i + 1);
                MODUL_listeneintrag_t neu = {
                    .name = name->text,
                    .ist_typ = modul_glied_ist(glieder, i + 3, SPF_GLIED_BEZEICHNER, SCHLÜSSELWORT_TYP),
                    .programmweit = programmweit,
                };
                bis_sf_hinzufügen(speicher, liste, neu);
            }
        }
        anfang = i;
    }
}

BIS_text_t
spf_modul_argumente_kennzeichnen(
    SPF_schöpfer_t* schöpfer, BIS_text_t basis_datei, BIS_text_t dateiname, SYN_knoten_t* argumente)
{
    // Dieselbe Suche wie beim Import; fehlt die Datei, meldet er es
    BIS_speicher_t* speicher = schöpfer->pspeicher;
    BIS_datei_t datei = {0};
    BIS_text_t pfad = spf_modul_pfad_auflösen(schöpfer, basis_datei, dateiname);
    if (!spf_schöpfer_datei_einlesen(schöpfer, speicher, pfad, &datei))
    {
        if (spf_schöpfer_datei_einlesen(schöpfer, speicher, dateiname, &datei))
        {
            pfad = dateiname;
        }
        else if (!spf_syn_aus_bibliothek_einlesen(schöpfer, dateiname, &datei, &pfad))
        {
            return bis_text("");
        }
    }
    MODUL_parameterliste_t parameter = {0};
    bis_sf_init(&parameter);
    modul_parameterliste_lesen(schöpfer, pfad, datei.inhalt, &parameter);

    BIS_feld_t liste = argumente->ausdruck->kompositum.eigenschaften;
    for (g32 k = 0; k < bis_feld_anzahl(liste); ++k)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(liste, k);
        e->ist_unbekannt = true;
        for (n64 i = 0; i < bis_sf_anzahl(&parameter); ++i)
        {
            const MODUL_listeneintrag_t* p = bis_sf_element(&parameter, i);
            if (bis_text_ist_gleich(e->name, p->name))
            {
                e->ist_typ = e->ist_typ || (p->ist_typ && modul_argument_kann_typ_sein(e->ausdruck));
                e->ist_programmweit = p->programmweit;
                e->ist_unbekannt = false;
                break;
            }
        }
    }
    return spf_modul_pfad_kanonisieren(schöpfer, spf_modul_pfad_normalisieren(speicher, pfad));
}

// --- Programmparameter --------------------------------------------------------------------------

static SPF_programmparameter_t*
modul_programmparameter_suchen(SPF_schöpfer_t* schöpfer, BIS_text_t pfad, BIS_text_t name)
{
    for (n64 i = 0; i < bis_sf_anzahl(&schöpfer->programmparameter); ++i)
    {
        SPF_programmparameter_t* p = bis_sf_element(&schöpfer->programmparameter, i);
        if (bis_text_ist_gleich(p->name, name) && bis_text_ist_gleich(p->pfad, pfad))
        {
            return p;
        }
    }
    SPF_programmparameter_t neu = { .pfad = pfad, .name = name, .haupt_text = bis_text(""),
        .gelesen_angabe = bis_text(""), .gelesen_text = bis_text("") };
    bis_sf_hinzufügen(schöpfer->pspeicher, &schöpfer->programmparameter, neu);
    return bis_sf_element(&schöpfer->programmparameter, bis_sf_anzahl(&schöpfer->programmparameter) - 1);
}

static SPF_programmparameter_t*
modul_programmparameter_zu(SPF_schöpfer_t* schöpfer, const SYN_knoten_t* dekl)
{
    BIS_text_t pfad = spf_modul_pfad_normalisieren(schöpfer->pspeicher, dekl->herkunft->quelle);
    return modul_programmparameter_suchen(
        schöpfer, spf_modul_pfad_kanonisieren(schöpfer, pfad), modul_parameter_name(dekl));
}

// Nur der Wert, ohne Namen: zum Vergleichen und für Meldungen
static BIS_text_t
modul_wert_text(BIS_speicher_t* speicher, const SYN_knoten_t* ausdruck)
{
    w32 kurz = ausdruck->art == AST_KNOTEN_AUSDRUCK_VARIANTE_KURZ;
    MODUL_wertangabe_t angabe = {
        .name = bis_text(""),
        .wert = kurz ? NULL : ausdruck->wert,
        .typ = ausdruck->datentyp,
        .eintrag = kurz ? ausdruck->ausdruck->variante_kurz.name : bis_text(""),
    };
    MODUL_wertangaben_t liste = {0};
    bis_sf_init(&liste);
    bis_sf_hinzufügen(speicher, &liste, angabe);
    BIS_text_t erg = modul_wertangaben_text(speicher, &liste); // `{=Wert}`
    erg.daten += 2;
    erg.größe -= 3;
    erg.daten[erg.größe] = 0;
    return bis_text(erg.daten);
}

// Bevor die Deklaration ausgewertet wird: ein gesetzter Wert tritt an die Stelle des Standards
void
spf_programmparameter_anwenden(SPF_schöpfer_t* schöpfer, SYN_knoten_t* dekl)
{
    const SPF_programmparameter_t* p = modul_programmparameter_zu(schöpfer, dekl);
    const SYN_knoten_t* wert = p->außen != NULL ? p->außen : p->haupt;
    if (wert == NULL)
    {
        return;
    }
    BIS_speicher_t* speicher = schöpfer->pspeicher;
    SYN_knoten_t* kopie = syn_knoten_klonen(speicher, (SYN_knoten_t*)wert);
    kopie->datentyp = wert->datentyp;
    dekl->deklaration->initialisierung = syn_ausdruck_ausführen(speicher, wert->spanne, kopie);
    dekl->deklaration->parameter_gesetzt = true;
}

// Danach: mit diesem Wert rechnet das Programm jetzt
void
spf_programmparameter_gelesen(SPF_schöpfer_t* schöpfer, const SYN_knoten_t* dekl)
{
    SPF_programmparameter_t* p = modul_programmparameter_zu(schöpfer, dekl);
    if (!p->gelesen)
    {
        p->gelesen = true;
        p->gelesen_angabe = p->haupt_text;
        p->gelesen_text = modul_wert_text(schöpfer->pspeicher, dekl->deklaration->initialisierung);
    }
}

// Rechnet das Programm schon mit einem anderen Wert, als das Hauptprogramm setzt?
static w32
modul_programmparameter_überholt(const SPF_programmparameter_t* p)
{
    return p->gelesen && p->außen == NULL && p->haupt != NULL
        && !bis_text_ist_gleich(p->haupt_text, p->gelesen_text)
        && (p->gelesen_angabe.größe == 0 || !bis_text_ist_gleich(p->haupt_text, p->gelesen_angabe));
}

// Merkt den ausgewerteten Wert eines Arguments aus dem Hauptprogramm. `vorläufig`: im Vorlauf von
// spf/bedingt.c, der den Wert noch ändern kann. `unwahr`: gemeldet, dass ein anderer Wert gilt
w32
spf_programmparameter_setzen(
    SPF_schöpfer_t* schöpfer, SPF_diagnostik_t* diagnostik, BIS_text_t pfad,
    const SYN_ausdruck_kompositum_eigenschaft_t* argument, w32 vorläufig)
{
    BIS_speicher_t* speicher = schöpfer->pspeicher;
    SPF_programmparameter_t* p = modul_programmparameter_suchen(schöpfer, pfad, argument->name);
    BIS_text_t text = modul_wert_text(speicher, argument->ausdruck);
    w32 dieselbe_stelle = p->haupt != NULL && p->haupt_spanne.von.versatz == argument->spanne.von.versatz
        && bis_text_ist_gleich(spf_stelle_datei(&p->haupt_spanne.von), spf_stelle_datei(&argument->spanne.von));
    char puffer[512];
    if (p->haupt != NULL && !dieselbe_stelle)
    {
        if (bis_text_ist_gleich(p->haupt_text, text))
        {
            return true;
        }
        snprintf(puffer, sizeof(puffer),
            "Der Programmparameter »%.*s« bekommt zwei verschiedene Werte: hier %.100s, an anderer Stelle %.100s.",
            (int)p->name.größe, p->name.daten, text.daten, p->haupt_text.daten);
        modul_parameter_melden(speicher, diagnostik, argument->spanne, puffer, SPF_DIAGNOSTIK_SCHWERE_FEHLER);
        modul_parameter_melden(speicher, diagnostik, p->haupt_spanne, "Hier steht der andere Wert.",
            SPF_DIAGNOSTIK_SCHWERE_HINWEIS);
        return false;
    }

    SYN_knoten_t* literal = modul_argument_literal(speicher, argument->ausdruck);
    if (argument->ausdruck->wert != NULL
        && (argument->ausdruck->datentyp->merkmale & SPF_DATENTYP_MERKMAL_UNTYPISIERT) == 0)
    {
        literal->datentyp = argument->ausdruck->datentyp;
    }
    p->haupt = literal;
    p->haupt_text = text;
    p->haupt_spanne = argument->spanne;
    if (!vorläufig && modul_programmparameter_überholt(p))
    {
        snprintf(puffer, sizeof(puffer),
            "Zyklus: »%.*s« bekommt hier den Wert %.100s, aber davor hing schon etwas von %.100s ab.",
            (int)p->name.größe, p->name.daten, text.daten, p->gelesen_text.daten);
        modul_parameter_melden(speicher, diagnostik, argument->spanne, puffer, SPF_DIAGNOSTIK_SCHWERE_FEHLER);
        return false;
    }
    return true;
}

static BIS_text_t
modul_meldung(BIS_speicher_t* speicher, const char* format, ...)
{
    char puffer[1024];
    va_list liste;
    va_start(liste, format);
    vsnprintf(puffer, sizeof(puffer), format, liste);
    va_end(liste);
    char* kopie = speicher->Anfordern(speicher, (g64)strlen(puffer) + 1);
    strcpy(kopie, puffer);
    return bis_text(kopie);
}

BIS_text_t
spf_programmparameter_vorgeben(
    SPF_schöpfer_t* schöpfer, BIS_text_t hauptdatei, const SPF_programmparameter_angabe_t* angabe,
    SPF_diagnostik_t* diagnostik)
{
    BIS_speicher_t* speicher = schöpfer->pspeicher;
    BIS_text_t name = angabe->name;
    BIS_datei_t datei = {0};
    BIS_text_t pfad = spf_modul_pfad_auflösen(schöpfer, hauptdatei, angabe->datei);
    w32 gelesen = spf_schöpfer_datei_einlesen(schöpfer, speicher, pfad, &datei);
    if (!gelesen)
    {
        pfad = angabe->arbeitspfad;
        gelesen = spf_schöpfer_datei_einlesen(schöpfer, speicher, pfad, &datei)
            || spf_syn_aus_bibliothek_einlesen(schöpfer, angabe->datei, &datei, &pfad);
    }
    // Eine Datei, die es nur als Quelltext im Speicher gibt, prüft erst spf_programmparameter_vorgaben_prüfen
    if (gelesen)
    {
        MODUL_parameterliste_t liste = {0};
        bis_sf_init(&liste);
        modul_parameterliste_lesen(schöpfer, pfad, datei.inhalt, &liste);
        w32 bekannt = false;
        BIS_text_t namen = bis_text("");
        for (n64 i = 0; i < bis_sf_anzahl(&liste); ++i)
        {
            const MODUL_listeneintrag_t* p = bis_sf_element(&liste, i);
            if (p->programmweit)
            {
                bekannt = bekannt || bis_text_ist_gleich(p->name, name);
                namen = modul_meldung(speicher, "%s%s%.*s",
                    namen.daten, namen.größe > 0 ? ", " : "", (int)p->name.größe, p->name.daten);
            }
        }
        if (!bekannt)
        {
            return modul_meldung(speicher, "%.*s hat keinen Programmparameter »%.*s«; %s%s.",
                (int)angabe->datei.größe, angabe->datei.daten, (int)name.größe, name.daten,
                namen.größe > 0 ? "es gibt: " : "die Datei deklariert kein #programmparameter", namen.daten);
        }
    }

    BIS_kette_eintrag_t* empfänger = schöpfer->empfänger.stamm;
    schöpfer->empfänger.stamm = NULL;
    BIS_text_t quelle = modul_meldung(speicher, "<Programmparameter %.*s>", (int)name.größe, name.daten);
    BIS_text_t inhalt = modul_meldung(speicher, "%.*s", (int)angabe->wert.größe, angabe->wert.daten);
    SPF_lexer_t* lexer = spf_lexer(speicher, quelle, inhalt);
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(schöpfer, lexer, 0);
    SPF_syntax_t* syntax = spf_syntax(schöpfer, quelle, glieder);
    SYN_knoten_t* wert = spf_syn_dateiende(syntax) ? NULL : spf_syn_ausdruck_einlesen(speicher, syntax);
    schöpfer->empfänger.stamm = empfänger;
    if (wert == NULL || !spf_syn_dateiende(syntax) || spf_diagnostik_hat_fehler(lexer->diagnostik)
        || spf_diagnostik_hat_fehler(syntax->diagnostik))
    {
        spf_diagnostik_übernehmen(speicher, diagnostik, &lexer->diagnostik);
        spf_diagnostik_übernehmen(speicher, diagnostik, &syntax->diagnostik);
        return modul_meldung(speicher, "Der Wert für den Programmparameter »%.*s« ist kein Ausdruck: %.200s",
            (int)name.größe, name.daten, inhalt.größe > 0 ? inhalt.daten : "(leer)");
    }

    pfad = spf_modul_pfad_kanonisieren(schöpfer, spf_modul_pfad_normalisieren(speicher, pfad));
    modul_programmparameter_suchen(schöpfer, pfad, name)->außen = wert;
    return bis_text("");
}

BIS_text_t
spf_programmparameter_vorgaben_prüfen(SPF_schöpfer_t* schöpfer)
{
    for (n64 i = 0; i < bis_sf_anzahl(&schöpfer->programmparameter); ++i)
    {
        const SPF_programmparameter_t* p = bis_sf_element(&schöpfer->programmparameter, i);
        if (p->außen != NULL && !p->gelesen)
        {
            return modul_meldung(schöpfer->pspeicher,
                "Der Programmparameter »%.*s« aus %.*s lässt sich nicht setzen: die Datei gehört nicht zum Programm.",
                (int)p->name.größe, p->name.daten, (int)p->pfad.größe, p->pfad.daten);
        }
    }
    return bis_text("");
}

// Stehen alle Werte fest: gibt es diese Ausprägung schon? Dann gilt sie auch hier, und `unwahr` beendet die
// Analyse der zweiten.
w32
spf_modul_ausprägung_eintragen(SPF_schöpfer_t* schöpfer, SEM_t* semantik)
{
    SPF_modul_t* modul = semantik->modul;
    if (modul == NULL)
    {
        return true;
    }
    modul->parameterwerte = modul_parameter_text(schöpfer->pspeicher, semantik->asb, false);
    if (modul->parameterwerte.größe == 0)
    {
        return true;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&schöpfer->module->module); ++i)
    {
        SPF_modul_t* m = bis_sf_element(&schöpfer->module->module, i);
        if (m != modul && m->status == SPF_MODUL_STATUS_GELADEN && bis_text_ist_gleich(m->pfad, modul->pfad)
            && bis_text_ist_gleich(m->parameterwerte, modul->parameterwerte))
        {
            modul->ersatz = m;
            // Sie heißt nach dem kürzesten Import, sonst hinge der Name an der Reihenfolge
            if (modul->angaben.größe < m->angaben.größe)
            {
                m->angaben = modul->angaben;
            }
            return false;
        }
    }
    semantik->global->modulkennung = sem_texte_verbinden(schöpfer->pspeicher, semantik->global->modulkennung,
        modul_parameter_text(schöpfer->pspeicher, semantik->asb, true));
    return true;
}

// Fehler im Modul selbst entstehen erst durch diese Argumente: der Hinweis nennt den Import
static void
modul_ausprägung_hinweisen(
    BIS_speicher_t* speicher, SPF_diagnostik_t* ziel, g32 ab, SPF_spanne_t import, BIS_text_t dateiname,
    BIS_text_t argumente)
{
    for (g32 i = ab; argumente.größe > 0 && i < bis_feld_anzahl(ziel->meldungen); ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(ziel->meldungen, i);
        if (m->fehler == NULL || m->fehler->schwere != SPF_DIAGNOSTIK_SCHWERE_FEHLER
            || bis_text_ist_gleich(spf_stelle_datei(&m->spanne.von), spf_stelle_datei(&import.von)))
        {
            continue;
        }
        char puffer[512];
        snprintf(puffer, sizeof(puffer), "Hier entsteht die fehlerhafte Ausprägung %.*s%.*s.",
            (int)(dateiname.größe < 200 ? dateiname.größe : 200), dateiname.daten,
            (int)(argumente.größe < 200 ? argumente.größe : 200), argumente.daten);
        modul_parameter_melden(speicher, ziel, import, puffer, SPF_DIAGNOSTIK_SCHWERE_HINWEIS);
        return;
    }
}
