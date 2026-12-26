// Werte des angehaltenen Programms: lesen, anzeigen, aufklappen und in Ausdrücken benutzen; eingebunden von
// inspektor.c.
//
// Gelesen wird nur über `bis_bs_speicher_lesen`: Ein Zeiger des Programms kann irgendwohin zeigen.

#define INS_TEXT_GRENZE     400  // Bytes eines Textes in der Anzeige
#define INS_ZEILE_GRENZE    160  // danach kürzt die Kurzform einer Schablone oder eines Feldes
#define INS_SEITE           1000 // so viele Elemente höchstens auf einmal
#define INS_PLÄTZE_GRENZE   (1 << 20)

typedef enum INS_wert_art_e
{
    INS_WERT_STELLE = 0, // liegt bei `adresse` im Speicher des Programms
    INS_WERT_GANZ,
    INS_WERT_DEZIMAL,
    INS_WERT_BOOL,
    INS_WERT_TEXT,       // Bytes im Speicher des Inspektors
    INS_WERT_ZEIGER,     // `&x`: Zeiger auf `datentyp`
    INS_WERT_NICHTS,     // Aufruf einer Routine ohne Rückgabe
} INS_wert_art_e;

typedef struct INS_wert_t
{
    INS_wert_art_e art;
    SEM_datentyp_t* datentyp; // bei STELLE der des Wertes, bei ZEIGER der des Ziels
    n64 adresse;
    g64 ganz;
    w32 vorzeichenlos;
    d64 dezimal;
    BIS_text_t text;
    w32 flüchtig;   // Ergebnis eines Aufrufs: eine Kopie beim Inspektor, im Programm hat es keine Adresse
    w32 mit_aufruf; // setzt `ins_auswerten`: Nochmal auswerten hieße nochmal rufen
} INS_wert_t;

typedef enum INS_sammlung_e
{
    INS_SAMMLUNG_KEINE = 0,
    INS_SAMMLUNG_LISTE,
    INS_SAMMLUNG_RING,
    INS_SAMMLUNG_TABELLE,
    INS_SAMMLUNG_MENGE,
} INS_sammlung_e;

static w32
ins_lesen(n64 adresse, void* ziel, g64 größe)
{
    return adresse >= SPF_VM_NULLSEITE && bis_bs_speicher_lesen((const void*)(uintptr_t)adresse, ziel, größe);
}

static w32
ins_zahl_lesen(n64 adresse, g64 größe, w32 vorzeichenlos, g64* erg)
{
    n64 roh = 0;
    if (größe < 1 || größe > 8 || !ins_lesen(adresse, &roh, größe))
    {
        return false;
    }
    if (!vorzeichenlos && größe < 8 && ((roh >> (größe * 8 - 1)) & 1) != 0)
    {
        roh |= ~0ULL << (größe * 8);
    }
    *erg = (g64)roh;
    return true;
}

// --- Schreiben ---

static void
ins_format(BIS_json_schreiber_t* z, const char* format, ...)
{
    char puffer[256];
    va_list argumente;
    va_start(argumente, format);
    int n = vsnprintf(puffer, sizeof(puffer), format, argumente);
    va_end(argumente);
    if (n > 0)
    {
        bis_json_schreiber_roh(z, puffer, n < (int)sizeof(puffer) ? n : (int)sizeof(puffer) - 1);
    }
}

// Kürzeste Schreibweise, die dieselbe Zahl ergibt, mit Dezimalkomma wie im Quelltext
static void
ins_dezimal_schreiben(BIS_json_schreiber_t* z, d64 wert, w32 ist_d32)
{
    char puffer[64];
    for (g32 stellen = 1; stellen <= 17; ++stellen)
    {
        snprintf(puffer, sizeof(puffer), "%.*g", stellen, wert);
        d64 zurück = strtod(puffer, NULL);
        if (ist_d32 ? (d32)zurück == (d32)wert : zurück == wert)
        {
            break;
        }
    }
    char* punkt = strchr(puffer, '.');
    if (punkt != NULL)
    {
        *punkt = ',';
    }
    bis_json_schreiber_cstr(z, puffer);
    if (strpbrk(puffer, ",enai") == NULL)
    {
        bis_json_schreiber_cstr(z, ",0");
    }
}

static void
ins_ganz_128_schreiben(BIS_json_schreiber_t* z, n64 unten, n64 oben, w32 vorzeichenlos)
{
    if (!vorzeichenlos && (oben >> 63) != 0)
    {
        bis_json_schreiber_zeichen(z, '-');
        unten = ~unten + 1;
        oben = ~oben + (unten == 0 ? 1 : 0);
    }
    char ziffern[40];
    g32 n = 0;
    do
    {
        // Schulmäßig durch 10, in vier Stellen zu 32 Bit
        n32 teile[4] = { (n32)(oben >> 32), (n32)oben, (n32)(unten >> 32), (n32)unten };
        n64 rest = 0;
        for (g32 i = 0; i < 4; ++i)
        {
            n64 wert = (rest << 32) | teile[i];
            teile[i] = (n32)(wert / 10);
            rest = wert % 10;
        }
        oben = ((n64)teile[0] << 32) | teile[1];
        unten = ((n64)teile[2] << 32) | teile[3];
        ziffern[n++] = (char)('0' + rest);
    } while ((unten | oben) != 0 && n < (g32)sizeof(ziffern));
    while (n > 0)
    {
        bis_json_schreiber_zeichen(z, ziffern[--n]);
    }
}

// Ein Text in »…«, höchstens INS_TEXT_GRENZE Bytes und nie mitten in einem Zeichen
static void
ins_text_schreiben(BIS_json_schreiber_t* z, const char* daten, g64 gelesen, g64 größe)
{
    g64 n = gelesen;
    while (n > 0 && n < größe && ((n8)daten[n] & 0xC0) == 0x80)
    {
        n -= 1;
    }
    bis_json_schreiber_cstr(z, "»");
    bis_json_schreiber_roh(z, daten, n);
    bis_json_schreiber_cstr(z, n < größe ? "…«" : "«");
}

static void
ins_datentyp_schreiben(BIS_json_schreiber_t* z, SEM_datentyp_t* dt)
{
    lsp_datentyp_formatieren(z, dt, 0);
}

// --- Aufbau der Typen ---

static SEM_datentyp_schablone_eigenschaft_t*
ins_feld_suchen(SEM_datentyp_t* dt, const char* name)
{
    BIS_text_t gesucht = bis_text((char*)name);
    for (g32 i = 0; i < bis_feld_anzahl(dt->schablone.eigenschaften); ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
        if (bis_text_ist_gleich(e->name, gesucht))
        {
            return e;
        }
    }
    return NULL;
}

// `name | Option[[*]T].` und `name | [*]T.`: T, sonst NULL
static SEM_datentyp_t*
ins_block_typ(SEM_datentyp_t* dt, const char* name, g64* versatz)
{
    SEM_datentyp_schablone_eigenschaft_t* e = ins_feld_suchen(dt, name);
    SEM_datentyp_t* zeiger = e != NULL ? sem_datentyp_voll(e->datentyp) : NULL;
    if (zeiger != NULL && zeiger->art == SPF_DATENTYP_ART_VARIANTE && zeiger->variante.ist_nische)
    {
        zeiger = zeiger->variante.nische_typ;
    }
    if (zeiger == NULL || zeiger->art != SPF_DATENTYP_ART_ZEIGER)
    {
        return NULL;
    }
    *versatz = e->versatz;
    return sem_datentyp_voll(zeiger->zeiger.basis);
}

static w32
ins_zahlfeld_lesen(SEM_datentyp_t* dt, n64 adresse, const char* name, g64* erg)
{
    SEM_datentyp_schablone_eigenschaft_t* e = ins_feld_suchen(dt, name);
    return e != NULL && ins_zahl_lesen(adresse + (n64)e->versatz, 8, true, erg) && *erg >= 0;
}

typedef struct INS_sammlung_t
{
    INS_sammlung_e art;
    SEM_datentyp_t* element; // bei Tabelle und Menge der Platz
    n64 daten;
    g64 länge;
    g64 anfang;     // Ring
    g64 kapazität;  // Ring, Tabelle, Menge
} INS_sammlung_t;

// Die Sammlungen der Standardbibliothek zeigen ihre Elemente statt ihres Aufbaus
static INS_sammlung_t
ins_sammlung(SEM_datentyp_t* dt, n64 adresse)
{
    INS_sammlung_t erg = {0};
    if (dt->art != SPF_DATENTYP_ART_SCHABLONE || dt->generik_vorlage == NULL || dt->generik_vorlage->symbol == NULL)
    {
        return erg;
    }
    BIS_text_t name = dt->generik_vorlage->symbol->name;
    static const char* namen[] = { NULL, "Liste", "Ring", "Tabelle", "Menge" };
    INS_sammlung_e art = INS_SAMMLUNG_KEINE;
    for (g32 i = 1; i <= INS_SAMMLUNG_MENGE; ++i)
    {
        if (bis_text_ist_gleich(name, bis_text((char*)namen[i])))
        {
            art = (INS_sammlung_e)i;
        }
    }
    if (art == INS_SAMMLUNG_MENGE)
    {
        SEM_datentyp_schablone_eigenschaft_t* e = ins_feld_suchen(dt, "tabelle");
        if (e != NULL)
        {
            erg = ins_sammlung(sem_datentyp_voll(e->datentyp), adresse + (n64)e->versatz);
            erg.art = erg.art == INS_SAMMLUNG_TABELLE ? INS_SAMMLUNG_MENGE : INS_SAMMLUNG_KEINE;
        }
        return erg;
    }
    if (art == INS_SAMMLUNG_KEINE)
    {
        return erg;
    }

    g64 versatz = 0;
    erg.element = ins_block_typ(dt, art == INS_SAMMLUNG_TABELLE ? "plätze" : "daten", &versatz);
    w32 gültig = erg.element != NULL && erg.element->größe > 0 &&
        ins_lesen(adresse + (n64)versatz, &erg.daten, 8) &&
        ins_zahlfeld_lesen(dt, adresse, "länge", &erg.länge) &&
        (art != INS_SAMMLUNG_TABELLE || ins_zahlfeld_lesen(dt, adresse, "anzahl_plätze", &erg.kapazität)) &&
        (art != INS_SAMMLUNG_RING || (ins_zahlfeld_lesen(dt, adresse, "kapazität", &erg.kapazität) &&
            ins_zahlfeld_lesen(dt, adresse, "anfang", &erg.anfang) &&
            (erg.länge == 0 || erg.kapazität > 0)));
    erg.art = gültig ? art : INS_SAMMLUNG_KEINE;
    return erg;
}

// Belegter Platz einer Tabelle ab `stelle`; -1: keiner mehr
static g64
ins_tabelle_nächster(const INS_sammlung_t* s, g64 stelle)
{
    SEM_datentyp_schablone_eigenschaft_t* abstand = ins_feld_suchen(s->element, "abstand");
    for (; abstand != NULL && stelle < s->kapazität && stelle < INS_PLÄTZE_GRENZE; ++stelle)
    {
        g64 wert = 0;
        if (!ins_zahl_lesen(s->daten + (n64)(stelle * s->element->größe + abstand->versatz), 8, true, &wert))
        {
            return -1;
        }
        if (wert != 0)
        {
            return stelle;
        }
    }
    return -1;
}

// Der Eintrag, den eine Variante gerade hat; NULL bei einer unbekannten Kennzahl
static SEM_datentyp_variante_eintrag_t*
ins_variante_eintrag(SEM_datentyp_t* dt, n64 adresse, g64* kennzahl)
{
    if (dt->variante.ist_nische)
    {
        n64 zeiger = 0;
        if (!ins_lesen(adresse, &zeiger, 8))
        {
            return NULL;
        }
        *kennzahl = zeiger == 0 ? dt->variante.nische_leer_tag : dt->variante.nische_voll_tag;
    }
    else
    {
        SEM_datentyp_t* tag = dt->variante.tag_typ;
        if (!ins_zahl_lesen(adresse, tag != NULL ? tag->größe : 4, tag != NULL && sem_datentyp_ist_vorzeichenlos(tag),
                kennzahl))
        {
            return NULL;
        }
    }
    for (g32 i = 0; i < bis_feld_anzahl(dt->variante.einträge); ++i)
    {
        SEM_datentyp_variante_eintrag_t* e = bis_feld_zgr_element(dt->variante.einträge, i);
        if (e->tag == *kennzahl)
        {
            return e;
        }
    }
    return NULL;
}

// Der Typ hinter `*dyn Vertrag` steht in der Methodentabelle
static SEM_datentyp_t*
ins_dyn_typ(const SPF_vm_ebene_t* ebene, n64 methodentabelle)
{
    const SPF_vm_programm_t* prog = ebene->prog;
    for (n64 i = 0; i < bis_sf_anzahl(&prog->vtable_versätze); ++i)
    {
        if (vm_adresse(ebene->mem, bis_sf_wert(&prog->vtable_versätze, i)) == methodentabelle)
        {
            SPF_ir_vtable_t* v = bis_sf_element(&prog->modul->vtables, i);
            return sem_datentyp_voll(v->typ);
        }
    }
    return NULL;
}

static w32
ins_ist_dyn(SEM_datentyp_t* dt)
{
    return dt->art == SPF_DATENTYP_ART_DYN || sem_datentyp_ist_dyn_zeiger(dt);
}

// Der Pfad vor `.sss::` sagt dem Leser nichts
static BIS_text_t
ins_routine_name(BIS_text_t name)
{
    for (g64 i = 0; i + 6 <= name.größe; ++i)
    {
        if (memcmp(name.daten + i, ".sss::", 6) == 0)
        {
            return (BIS_text_t){ .daten = name.daten + i + 6, .größe = name.größe - i - 6 };
        }
    }
    return name;
}

// --- Kurzform ---

static void ins_kurz_schreiben(
    const SPF_vm_ebene_t* ebene, BIS_json_schreiber_t* z, SEM_datentyp_t* dt, n64 adresse, g32 tiefe);

static void
ins_felder_schreiben(
    const SPF_vm_ebene_t* ebene, BIS_json_schreiber_t* z, SEM_datentyp_t* dt, n64 adresse, g32 tiefe)
{
    if (tiefe > 2)
    {
        bis_json_schreiber_cstr(z, "{ … }");
        return;
    }
    g64 anfang = z->größe;
    g32 anzahl = bis_feld_anzahl(dt->schablone.eigenschaften);
    bis_json_schreiber_cstr(z, "{ ");
    for (g32 i = 0; i < anzahl; ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
        if (i > 0) bis_json_schreiber_cstr(z, "; ");
        if (z->größe - anfang > INS_ZEILE_GRENZE)
        {
            bis_json_schreiber_cstr(z, "…");
            break;
        }
        bis_json_schreiber_zeichen(z, '/');
        bis_json_schreiber_roh(z, e->name.daten, e->name.größe);
        bis_json_schreiber_cstr(z, " = ");
        ins_kurz_schreiben(ebene, z, e->datentyp, adresse + (n64)e->versatz, tiefe + 1);
    }
    bis_json_schreiber_cstr(z, anzahl > 0 ? " }" : "}");
}

static void
ins_elemente_schreiben(
    const SPF_vm_ebene_t* ebene, BIS_json_schreiber_t* z, SEM_datentyp_t* element, n64 daten, g64 länge, g32 tiefe)
{
    if (tiefe > 2)
    {
        bis_json_schreiber_cstr(z, "{ … }");
        return;
    }
    g64 anfang = z->größe;
    bis_json_schreiber_cstr(z, "{ ");
    for (g64 i = 0; i < länge; ++i)
    {
        if (i > 0) bis_json_schreiber_cstr(z, "; ");
        if (z->größe - anfang > INS_ZEILE_GRENZE / 2)
        {
            bis_json_schreiber_cstr(z, "…");
            break;
        }
        ins_kurz_schreiben(ebene, z, element, daten + (n64)(i * element->größe), tiefe + 1);
    }
    bis_json_schreiber_cstr(z, länge > 0 ? " }" : "}");
}

static void
ins_variante_schreiben(
    const SPF_vm_ebene_t* ebene, BIS_json_schreiber_t* z, SEM_datentyp_t* dt, n64 adresse, g32 tiefe)
{
    g64 kennzahl = 0;
    SEM_datentyp_variante_eintrag_t* e = ins_variante_eintrag(dt, adresse, &kennzahl);
    if (e == NULL)
    {
        ins_format(z, "<unbekannter Eintrag %lld>", (long long)kennzahl);
        return;
    }
    bis_json_schreiber_zeichen(z, '/');
    bis_json_schreiber_roh(z, e->name.daten, e->name.größe);
    n64 daten = adresse + (n64)dt->variante.payload_versatz;
    if (e->art == SYN_VARIANTE_EINTRAG_EINZEL)
    {
        bis_json_schreiber_zeichen(z, '(');
        ins_kurz_schreiben(ebene, z, e->einzel_typ, daten, tiefe + 1);
        bis_json_schreiber_zeichen(z, ')');
    }
    else if (e->art == SYN_VARIANTE_EINTRAG_TUPEL)
    {
        bis_json_schreiber_zeichen(z, '(');
        for (g32 i = 0; i < bis_feld_anzahl(e->tupel_typen); ++i)
        {
            if (i > 0) bis_json_schreiber_cstr(z, "; ");
            ins_kurz_schreiben(ebene, z, *(SEM_datentyp_t**)bis_feld_zgr_element(e->tupel_typen, i),
                daten + (n64)*(g64*)bis_feld_zgr_element(e->tupel_versätze, i), tiefe + 1);
        }
        bis_json_schreiber_zeichen(z, ')');
    }
    else if (e->art == SYN_VARIANTE_EINTRAG_FELDER && e->felder_schablone != NULL)
    {
        bis_json_schreiber_zeichen(z, ' ');
        ins_felder_schreiben(ebene, z, e->felder_schablone, daten, tiefe + 1);
    }
}

// Eine Zeile, wie der Wert im Quelltext stünde
static void
ins_kurz_schreiben(const SPF_vm_ebene_t* ebene, BIS_json_schreiber_t* z, SEM_datentyp_t* dt, n64 adresse, g32 tiefe)
{
    dt = sem_datentyp_voll(dt);
    n64 roh[4] = {0}; // eine Maske füllt bis zu 32 Byte
    if (dt == NULL)
    {
        bis_json_schreiber_cstr(z, "?");
        return;
    }
    if (dt->art == SPF_DATENTYP_ART_EINHEIT)
    {
        bis_json_schreiber_cstr(z, "()");
        return;
    }
    w32 ist_dyn = ins_ist_dyn(dt);
    w32 paar = ist_dyn || dt->art == SPF_DATENTYP_ART_TEXT || (dt->art == SPF_DATENTYP_ART_FELD && dt->feld.anzahl < 0);
    g64 höchstens = dt->art == SPF_DATENTYP_ART_BÜNDEL ? 32 : 16;
    g64 breite = paar ? 16 : dt->größe < höchstens ? dt->größe : höchstens;
    if (breite > 0 && !ins_lesen(adresse, roh, breite))
    {
        bis_json_schreiber_cstr(z, adresse == 0 ? "<noch kein Speicher>" : "<nicht lesbar>");
        return;
    }
    if (ist_dyn)
    {
        SEM_datentyp_t* typ = roh[0] != 0 ? ins_dyn_typ(ebene, roh[1]) : NULL;
        ins_format(z, "0x%llx", (unsigned long long)roh[0]);
        if (typ != NULL)
        {
            bis_json_schreiber_cstr(z, " (");
            ins_datentyp_schreiben(z, typ);
            bis_json_schreiber_zeichen(z, ')');
        }
        return;
    }

    switch (dt->art)
    {
        case SPF_DATENTYP_ART_GANZE_ZAHL:
        {
            w32 vorzeichenlos = sem_datentyp_ist_vorzeichenlos(dt);
            g64 wert = 0;
            if (dt->größe == 16)
            {
                ins_ganz_128_schreiben(z, roh[0], roh[1], vorzeichenlos);
            }
            else if (ins_zahl_lesen(adresse, dt->größe, vorzeichenlos, &wert))
            {
                ins_format(z, vorzeichenlos ? "%llu" : "%lld", (unsigned long long)wert);
            }
        } break;
        case SPF_DATENTYP_ART_DEZIMAL_ZAHL:
            if (dt->größe == 4)
            {
                d32 kurz = 0;
                memcpy(&kurz, roh, sizeof(kurz));
                ins_dezimal_schreiben(z, (d64)kurz, true);
            }
            else
            {
                d64 lang = 0;
                memcpy(&lang, roh, sizeof(lang));
                ins_dezimal_schreiben(z, lang, false);
            }
            break;
        case SPF_DATENTYP_ART_BOOL:
            bis_json_schreiber_cstr(z, (roh[0] & 0xFF) != 0 ? "wahr" : "unwahr");
            break;
        case SPF_DATENTYP_ART_TEXT:
        {
            char puffer[INS_TEXT_GRENZE + 1];
            g64 größe = (g64)roh[1];
            g64 teil = größe > INS_TEXT_GRENZE ? INS_TEXT_GRENZE + 1 : größe;
            if (größe < 0 || (größe > 0 && !ins_lesen(roh[0], puffer, teil)))
            {
                bis_json_schreiber_cstr(z, "<Text nicht lesbar>");
                break;
            }
            ins_text_schreiben(z, puffer, teil > INS_TEXT_GRENZE ? INS_TEXT_GRENZE : teil, größe);
        } break;
        case SPF_DATENTYP_ART_ZEIGER:
            ins_format(z, "0x%llx", (unsigned long long)roh[0]);
            break;
        case SPF_DATENTYP_ART_ROUTINE:
        {
            n64 id = roh[0] & ~SPF_VM_ROUTINENWERT;
            if (roh[0] == 0)
            {
                bis_json_schreiber_cstr(z, "leer");
            }
            else if ((roh[0] & SPF_VM_ROUTINENWERT) != 0 && id < bis_sf_anzahl(&ebene->prog->routinen))
            {
                SPF_vm_routine_t* r = bis_sf_element(&ebene->prog->routinen, id);
                BIS_text_t name = ins_routine_name(r->name);
                bis_json_schreiber_roh(z, name.daten, name.größe);
            }
            else
            {
                ins_format(z, "0x%llx", (unsigned long long)roh[0]);
            }
        } break;
        case SPF_DATENTYP_ART_FELD:
        {
            SEM_datentyp_t* element = sem_datentyp_voll(dt->feld.basis);
            w32 sicht = dt->feld.anzahl < 0;
            if (sicht)
            {
                ins_format(z, "(%lld) ", (long long)roh[1]);
            }
            ins_elemente_schreiben(ebene, z, element, sicht ? roh[0] : adresse, sicht ? (g64)roh[1] : dt->feld.anzahl, tiefe);
        } break;
        case SPF_DATENTYP_ART_BÜNDEL:
            if (!dt->bündel.ist_maske)
            {
                ins_elemente_schreiben(ebene, z, sem_datentyp_voll(dt->bündel.basis), adresse, dt->bündel.anzahl, tiefe);
                break;
            }
            for (g64 n = 0; n < dt->bündel.anzahl; ++n)
            {
                bis_json_schreiber_cstr(z, n == 0 ? "{ " : "; ");
                bis_json_schreiber_cstr(z, ((const n8*)roh)[n * (dt->größe / dt->bündel.anzahl)] != 0 ? "wahr" : "unwahr");
            }
            bis_json_schreiber_cstr(z, " }");
            break;
        case SPF_DATENTYP_ART_VARIANTE:
            ins_variante_schreiben(ebene, z, dt, adresse, tiefe);
            break;
        case SPF_DATENTYP_ART_SCHABLONE:
        {
            INS_sammlung_t s = ins_sammlung(dt, adresse);
            if (s.art == INS_SAMMLUNG_KEINE)
            {
                ins_felder_schreiben(ebene, z, dt, adresse, tiefe);
                break;
            }
            ins_format(z, "(%lld)", (long long)s.länge);
            if (s.art == INS_SAMMLUNG_LISTE)
            {
                bis_json_schreiber_zeichen(z, ' ');
                ins_elemente_schreiben(ebene, z, s.element, s.daten, s.länge, tiefe);
            }
        } break;
        case SPF_DATENTYP_ART_VEREINIGUNG:
            ins_felder_schreiben(ebene, z, dt, adresse, tiefe);
            break;
        default:
            bis_json_schreiber_cstr(z, "?");
            break;
    }
}

// --- Aufklappen ---

// Was sich hinter einer Nummer (`variablesReference`) verbirgt; gilt, solange das Programm steht
typedef enum INS_verweis_art_e
{
    INS_VERWEIS_LOKALE = 0,
    INS_VERWEIS_GLOBALE,
    INS_VERWEIS_WERT,
    INS_VERWEIS_ROH, // die Felder einer Sammlung, wie sie deklariert sind
} INS_verweis_art_e;

typedef struct INS_verweis_t
{
    INS_verweis_art_e art;
    g32 rahmen; // Index in `rahmen` des Inspektors
    SEM_datentyp_t* datentyp;
    n64 adresse;
    BIS_text_t ausdruck; // wie man den Wert in einem Ausdruck schreibt; leer: gar nicht
} INS_verweis_t;

// Wie viele Elemente (nicht Felder) ein Wert hat; -1: er hat Felder oder nichts
static g64
ins_elemente_anzahl(SEM_datentyp_t* dt, n64 adresse)
{
    if (dt->art == SPF_DATENTYP_ART_FELD)
    {
        n64 roh[2] = {0};
        if (dt->feld.anzahl >= 0)
        {
            return dt->feld.anzahl;
        }
        return ins_lesen(adresse, roh, 16) && (g64)roh[1] >= 0 ? (g64)roh[1] : 0;
    }
    if (sem_datentyp_ist_bündel(dt))
    {
        return dt->bündel.anzahl;
    }
    INS_sammlung_t s = ins_sammlung(dt, adresse);
    return s.art != INS_SAMMLUNG_KEINE ? s.länge : -1;
}

static w32
ins_hat_kinder(SEM_datentyp_t* dt, n64 adresse)
{
    n64 zeiger = 0;
    if (dt == NULL || adresse == 0)
    {
        return false;
    }
    if (ins_ist_dyn(dt))
    {
        return ins_lesen(adresse, &zeiger, 8) && zeiger != 0;
    }
    switch (dt->art)
    {
        case SPF_DATENTYP_ART_ZEIGER:
        {
            SEM_datentyp_t* basis = sem_datentyp_voll(dt->zeiger.basis);
            return basis != NULL && basis->größe > 0 && ins_lesen(adresse, &zeiger, 8) && zeiger != 0;
        }
        case SPF_DATENTYP_ART_FELD:
        case SPF_DATENTYP_ART_BÜNDEL:
            return ins_elemente_anzahl(dt, adresse) > 0;
        case SPF_DATENTYP_ART_SCHABLONE:
        case SPF_DATENTYP_ART_VEREINIGUNG:
            return bis_feld_anzahl(dt->schablone.eigenschaften) > 0;
        case SPF_DATENTYP_ART_VARIANTE:
        {
            g64 kennzahl = 0;
            SEM_datentyp_variante_eintrag_t* e = ins_variante_eintrag(dt, adresse, &kennzahl);
            return e != NULL && (e->art == SYN_VARIANTE_EINTRAG_EINZEL || e->art == SYN_VARIANTE_EINTRAG_TUPEL ||
                (e->art == SYN_VARIANTE_EINTRAG_FELDER && e->felder_schablone != NULL));
        }
        default:
            return false;
    }
}
