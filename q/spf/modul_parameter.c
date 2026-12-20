// Modulparameter (k/module-parameters.md): Argumente eines `#import` in die Parameter des Moduls
// einsetzen und Ausprägungen unterscheiden.
//
// Der Importeur wertet seine Argumente selbst aus (spf/bedingt.c). Hier wird aus jedem Wert wieder ein
// Literal, das anstelle des Standardwerts in der Deklaration steht. Typ und Bereich prüft danach die
// Auflösung des Moduls, genau wie beim Standardwert.
//
// Wird von modul.c eingebunden.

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
        if (a->wert == NULL || a->typ->art == SPF_DATENTYP_ART_VARIANTE)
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
        if (kurz || e->ausdruck->wert != NULL)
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

// Alle Werte nach der Auflösung, auch die Standardwerte; leer ohne Parameter oder nach einem Fehler
static BIS_text_t
modul_parameter_text(BIS_speicher_t* speicher, const SYN_asb_t* asb)
{
    MODUL_wertangaben_t liste = {0};
    bis_sf_init(&liste);
    for (n64 i = 0; asb->auflösung != NULL && i < bis_sf_anzahl(&asb->auflösung->konstanten); ++i)
    {
        SYN_knoten_t* dekl = bis_sf_element(&asb->auflösung->konstanten, i)->knoten;
        if (!modul_ist_parameter(asb, dekl))
        {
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
    modul->parameterwerte = modul_parameter_text(schöpfer->pspeicher, semantik->asb);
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
            return false;
        }
    }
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
            || bis_text_ist_gleich(m->spanne.von.quelldatei, import.von.quelldatei))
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
