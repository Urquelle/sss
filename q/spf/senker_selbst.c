// Tabellen der Selbstwahrnehmung (k/introspection.md): Je beschriebenem Symbol ein globaler
// `Selbst/Symbol`, den eine eigene Routine füllt. `__init` ruft sie vor allem anderen auf. So
// brauchen VM und natives Backend keine eigenen Konstantendaten, und es gibt nur Tabellen zu
// Symbolen, die ein `Info`, ein `Beliebig` oder ein `Dahinter` erreicht.

static BIS_text_t
senker_selbst_text(SPF_senker_t* s, const char* inhalt, g64 größe)
{
    char* kopie = s->speicher->Anfordern(s->speicher, größe + 1);
    memcpy(kopie, inhalt, (size_t)größe);
    kopie[größe] = '\0';
    return bis_text(kopie);
}

static BIS_text_t
senker_selbst_verbinden(SPF_senker_t* s, const char* anfang, BIS_text_t mitte, const char* ende, BIS_text_t rest)
{
    g64 größe = (g64)strlen(anfang) + mitte.größe + (g64)strlen(ende) + rest.größe;
    char* puffer = s->speicher->Anfordern(s->speicher, größe + 1);
    snprintf(puffer, (size_t)größe + 1, "%s%.*s%s%.*s", anfang, (int)mitte.größe,
        mitte.größe > 0 ? mitte.daten : "", ende, (int)rest.größe, rest.größe > 0 ? rest.daten : "");
    return bis_text(puffer);
}

static SEM_datentyp_t*
senker_selbst_voll(SEM_datentyp_t* dt)
{
    return sem_datentyp_voll(dt);
}

// Schreibweise eines Typs. Mit `schlüssel` unterscheidet sie auch gleichnamige Deklarationen, sodass
// derselbe Typ (auch aus verschiedenen Modulen) dieselbe Tabelle bekommt.
static BIS_text_t
senker_selbst_typ_text(SPF_senker_t* s, SEM_datentyp_t* dt, w32 schlüssel, g32 tiefe)
{
    char puffer[64];
    BIS_text_t leer = bis_text("");
    if (dt == NULL || tiefe > 32)
    {
        return bis_text("?");
    }
    switch (dt->art)
    {
        case SPF_DATENTYP_ART_GANZE_ZAHL:
        case SPF_DATENTYP_ART_DEZIMAL_ZAHL:
        {
            const char* art = dt->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL ? "D"
                : sem_datentyp_ist_vorzeichenlos(dt) ? "N" : "G";
            int n = snprintf(puffer, sizeof(puffer), "%s%lld", art, (long long)(dt->größe * 8));
            return senker_selbst_text(s, puffer, n);
        }
        case SPF_DATENTYP_ART_BOOL: return bis_text("Bool");
        case SPF_DATENTYP_ART_TEXT: return bis_text("Text");
        case SPF_DATENTYP_ART_CODE: return bis_text("Code");
        case SPF_DATENTYP_ART_EINHEIT: return bis_text("Einheit");
        case SPF_DATENTYP_ART_ZEIGER:
        case SPF_DATENTYP_ART_FELD:
        {
            w32 ist_zeiger = dt->art == SPF_DATENTYP_ART_ZEIGER;
            SEM_datentyp_t* basis = ist_zeiger ? dt->zeiger.basis : dt->feld.basis;
            if (ist_zeiger)
            {
                snprintf(puffer, sizeof(puffer), "%s", dt->zeiger.ist_mehrfach ? "[*]" : "*");
            }
            else if (dt->feld.anzahl >= 0)
            {
                snprintf(puffer, sizeof(puffer), "[%lld]", (long long)dt->feld.anzahl);
            }
            else
            {
                snprintf(puffer, sizeof(puffer), "[]");
            }
            BIS_text_t element = senker_selbst_typ_text(s, basis, schlüssel, tiefe + 1);
            return senker_selbst_verbinden(s, puffer, element, "", leer);
        }
        case SPF_DATENTYP_ART_ROUTINE:
        {
            BIS_text_t parameter = leer;
            for (g32 i = 0; i < bis_feld_anzahl(dt->routine.parameter); ++i)
            {
                SEM_datentyp_t* p = *(SEM_datentyp_t**)bis_feld_zgr_element(dt->routine.parameter, i);
                parameter = senker_selbst_verbinden(s, "", parameter, i > 0 ? "; " : "",
                    senker_selbst_typ_text(s, p, schlüssel, tiefe + 1));
            }
            BIS_text_t rückgabe = leer;
            g32 rückgaben = sem_routine_rückgaben_anzahl(dt);
            for (g32 i = 0; rückgaben > 1 && i < rückgaben; ++i)
            {
                rückgabe = senker_selbst_verbinden(s, i == 0 ? " -> (" : "", rückgabe, i > 0 ? "; " : "",
                    senker_selbst_typ_text(s, sem_routine_rückgabe(dt, i), schlüssel, tiefe + 1));
            }
            if (rückgaben > 1)
            {
                rückgabe = senker_selbst_verbinden(s, "", rückgabe, ")", leer);
            }
            else if (dt->routine.rückgabe != NULL && dt->routine.rückgabe->art != SPF_DATENTYP_ART_EINHEIT)
            {
                rückgabe = senker_selbst_verbinden(s, " -> ",
                    senker_selbst_typ_text(s, dt->routine.rückgabe, schlüssel, tiefe + 1), "", leer);
            }
            return senker_selbst_verbinden(s, dt->routine.ist_c ? "fremd (" : "(", parameter, ")", rückgabe);
        }
        case SPF_DATENTYP_ART_DYN:
            return senker_selbst_verbinden(
                s, "dyn ", senker_selbst_typ_text(s, dt->dyn.vertrag, schlüssel, tiefe + 1), "", leer);
        case SPF_DATENTYP_ART_GENERIK_PARAM: // Platzhalter in einer Vertragsmethode
            return schlüssel
                ? senker_selbst_verbinden(s, "Platzhalter:", dt->generik_param.name, "", leer)
                : dt->generik_param.name;
        default:
            break;
    }

    if (dt->ist_umgebung)
    {
        return bis_text("Umgebung"); // jedes Modul hat seine Sicht auf dieselbe Schablone
    }
    BIS_text_t name = dt->monomorph_name.größe > 0 ? dt->monomorph_name
        : dt->symbol != NULL ? dt->symbol->name : bis_text("?");
    if (!schlüssel)
    {
        return name;
    }
    // Der Ort der Deklaration, nicht ihr Knoten: Ein Teilprogramm liest dieselbe Deklaration erneut
    SEM_datentyp_t* vorlage = dt->generik_vorlage != NULL ? dt->generik_vorlage : dt;
    if (vorlage->deklaration == NULL)
    {
        int n = snprintf(puffer, sizeof(puffer), "%p:", (void*)vorlage);
        return senker_selbst_verbinden(s, "", senker_selbst_text(s, puffer, n), "", name);
    }
    int n = snprintf(puffer, sizeof(puffer), "@%lld:", (long long)vorlage->deklaration->spanne.von.versatz);
    BIS_text_t ort = senker_selbst_verbinden(
        s, "", vorlage->deklaration->spanne.von.quelldatei, "", senker_selbst_text(s, puffer, n));
    return senker_selbst_verbinden(s, "", ort, "", name);
}

static g32
senker_selbst_global(SPF_senker_t* s, g64 größe)
{
    char name[48];
    int n = snprintf(name, sizeof(name), "__selbst_daten_%llu",
        (unsigned long long)bis_sf_anzahl(&s->modul->globale));
    BIS_text_t dauerhaft = senker_wächst(s)
        ? senker_selbst_verbinden(s, "__selbst_daten_", s->selbst_eintrag, "", bis_text(""))
        : senker_selbst_text(s, name, n);
    SPF_ir_global_t* g = spf_ir_global_hinzufügen(s->speicher, s->modul, dauerhaft, SPF_IR_TYP_ZEIGER, größe, 16);
    return g->id;
}

// Der Schlüssel, aber ohne die Adressen darin: Die sind im nächsten Stück eines wachsenden Programms andere
static BIS_text_t
senker_selbst_dauerhaft(SPF_senker_t* s, const SPF_senker_selbst_t* e)
{
    if (e->typ != NULL)
    {
        return e->schlüssel;
    }
    if (e->modul != NULL)
    {
        return senker_selbst_verbinden(s, "M", e->modul->name, "", bis_text(""));
    }
    BIS_text_t signatur = e->signatur != NULL ? senker_selbst_typ_text(s, e->signatur, true, 0) : bis_text("");
    if (e->dekl == NULL || e->dekl->spanne.von.text.daten == NULL)
    {
        return senker_selbst_verbinden(s, "", e->name, " ", signatur);
    }
    char puffer[40];
    int n = snprintf(puffer, sizeof(puffer), "@%lld ", (long long)e->dekl->spanne.von.versatz);
    BIS_text_t ort = senker_selbst_verbinden(
        s, "", e->dekl->spanne.von.quelldatei, "", senker_selbst_text(s, puffer, n));
    return senker_selbst_verbinden(s, "", ort, "", senker_selbst_verbinden(s, "", e->name, " ", signatur));
}

// Tabelle mit diesem Schlüssel; gefüllt wird sie erst von senker_selbst_abschließen
static g32
senker_selbst_anlegen(SPF_senker_t* s, SPF_senker_selbst_t neu)
{
    n64 anzahl = bis_sf_anzahl(&s->selbst);
    for (n64 i = 0; i < anzahl; ++i)
    {
        SPF_senker_selbst_t* e = bis_sf_element(&s->selbst, i);
        if (bis_text_ist_gleich(e->schlüssel, neu.schlüssel))
        {
            return e->global_id;
        }
    }
    BIS_text_t außen = s->selbst_eintrag;
    s->selbst_eintrag = senker_wächst(s) ? senker_selbst_dauerhaft(s, &neu) : außen;
    neu.global_id = senker_selbst_global(s, s->selbst_symbol->größe);
    SPF_ir_global_t* global = bis_sf_element(&s->modul->globale, (n64)neu.global_id);
    global->ist_symbol = true;
    global->symbol_deklaration = neu.dekl;
    s->selbst_eintrag = außen;
    bis_sf_hinzufügen(s->speicher, &s->selbst, neu);
    return neu.global_id;
}

static BIS_text_t
senker_selbst_schlüssel(SPF_senker_t* s, const char* art, const void* was)
{
    char puffer[40];
    int n = snprintf(puffer, sizeof(puffer), "%s%p", art, was);
    return senker_selbst_text(s, puffer, n);
}

static g32
senker_selbst_typ_eintrag(SPF_senker_t* s, SEM_datentyp_t* typ)
{
    typ = senker_selbst_voll(typ);
    return senker_selbst_anlegen(s, (SPF_senker_selbst_t){
        .schlüssel = senker_selbst_typ_text(s, typ, true, 0), .typ = typ });
}

// Methode eines Vertrags; `was` unterscheidet sie
static g32
senker_selbst_routine_eintrag(
    SPF_senker_t* s, const void* was, BIS_text_t name, SEM_datentyp_t* signatur, SYN_knoten_t* dekl)
{
    return senker_selbst_anlegen(s, (SPF_senker_selbst_t){
        .schlüssel = senker_selbst_schlüssel(s, "R", was), .name = name, .signatur = signatur, .dekl = dekl });
}

// Noch ohne Typargumente: nur Name und Marken
static g32
senker_selbst_generisch_eintrag(SPF_senker_t* s, BIS_text_t name, SYN_knoten_t* dekl)
{
    return senker_selbst_anlegen(s, (SPF_senker_selbst_t){
        .schlüssel = senker_selbst_schlüssel(s, "G", dekl), .name = name, .dekl = dekl, .generisch = true });
}

// Wie `Info` sie sieht: Typ, Routine, Methode oder Modul
static g32
senker_selbst_eintrag(SPF_senker_t* s, SEM_datentyp_t* typ, SEM_symbol_t* symbol)
{
    if (symbol == NULL)
    {
        return senker_selbst_typ_eintrag(s, typ);
    }
    if (symbol->art == SYM_MODUL)
    {
        return senker_selbst_anlegen(s, (SPF_senker_selbst_t){
            .schlüssel = senker_selbst_schlüssel(s, "M", symbol->zone), .modul = symbol->zone });
    }
    // Methoden heißen intern `Typ::Name` bzw. `Typ::Vertrag::Name`
    BIS_text_t name = symbol->name;
    for (g64 i = name.größe; i >= 2; --i)
    {
        if (name.daten[i - 1] == ':' && name.daten[i - 2] == ':')
        {
            name = senker_selbst_text(s, name.daten + i, name.größe - i);
            break;
        }
    }
    return senker_selbst_anlegen(s, (SPF_senker_selbst_t){
        .schlüssel = senker_selbst_schlüssel(s, "R", symbol->knoten != NULL ? (void*)symbol->knoten : (void*)symbol),
        .name = name, .signatur = symbol->datentyp, .dekl = symbol->knoten, .routine = symbol });
}

// `zeiger` ist ein `*konst Selbst/Symbol`: Daraus kennt der Senker die Schablone `Symbol`
static void
senker_selbst_verwenden(SPF_senker_t* s, SEM_datentyp_t* zeiger, SPF_spanne_t spanne, const char* was)
{
    if (s->selbst_symbol == NULL)
    {
        s->selbst_symbol = senker_selbst_voll(zeiger->zeiger.basis);
    }
    SPF_senker_selbst_verwendung_t verwendung = {
        .routine_id = s->aktuelle_routine->id, .spanne = spanne, .was = was };
    bis_sf_hinzufügen(s->speicher, &s->selbst_verwendungen, verwendung);
}

static g32
senker_selbst_info(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    SEM_datentyp_t* ergebnis = knoten->datentyp;
    if (ergebnis == NULL || ergebnis->art != SPF_DATENTYP_ART_ZEIGER)
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }
    senker_selbst_verwenden(s, ergebnis, knoten->spanne, "»Info«");
    return senker_global_adresse(s, senker_selbst_eintrag(
        s, knoten->ausdruck->aufruf.info_datentyp, knoten->ausdruck->aufruf.info_symbol));
}

// Adresse des Feldes `name` einer Schablone an `adr`
static g32
senker_selbst_feld(SPF_senker_t* s, g32 adr, SEM_datentyp_t* dt, const char* name, SEM_datentyp_t** feld_dt)
{
    g64 versatz = senker_schablone_feld_versatz(dt, bis_text((char*)name), feld_dt);
    return senker_adresse_versetzen(s, adr, versatz);
}

static void
senker_selbst_ganz(SPF_senker_t* s, g32 adr, SEM_datentyp_t* dt, const char* name, g64 wert)
{
    SEM_datentyp_t* feld_dt = NULL;
    g32 ziel = senker_selbst_feld(s, adr, dt, name, &feld_dt);
    SPF_ir_typ_e typ = spf_ir_typ_von_datentyp(feld_dt);
    senker_emit_speichern(s, ziel, senker_konst_ganz(s, typ, wert), typ);
}

static void
senker_selbst_bool(SPF_senker_t* s, g32 adr, SEM_datentyp_t* dt, const char* name, w32 wert)
{
    if (!wert)
    {
        return; // die Tabelle beginnt genullt
    }
    g32 ziel = senker_selbst_feld(s, adr, dt, name, NULL);
    senker_emit_speichern(s, ziel, senker_konst_bool(s, true), SPF_IR_TYP_BOOL);
}

static void
senker_selbst_name(SPF_senker_t* s, g32 adr, SEM_datentyp_t* dt, const char* name, BIS_text_t wert)
{
    if (wert.größe == 0)
    {
        return;
    }
    g32 ziel = senker_selbst_feld(s, adr, dt, name, NULL);
    senker_emit_kopieren(s, ziel, senker_text_pool_adresse(s, wert), 16);
}

static g32 senker_selbst_sicht(SPF_senker_t* s, g32 adr, SEM_datentyp_t* element, g64 anzahl);
static SPF_ir_routine_t* senker_selbst_routine(SPF_senker_t* s, const char* name);

// `marken | []Text` aus den `#marke`-Namen einer Deklaration
static void
senker_selbst_marken(SPF_senker_t* s, g32 adr, SEM_datentyp_t* dt, BIS_feld_t marken)
{
    g32 anzahl = bis_feld_anzahl(marken);
    if (anzahl == 0)
    {
        return;
    }
    SEM_datentyp_t* sicht_dt = NULL;
    g32 sicht = senker_selbst_feld(s, adr, dt, "marken", &sicht_dt);
    SEM_datentyp_t* element = sicht_dt->feld.basis;
    g32 daten = senker_selbst_sicht(s, sicht, element, anzahl);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_marke_t* marke = bis_feld_zgr_element(marken, i);
        g32 ziel = senker_adresse_versetzen(s, daten, i * senker_datentyp_größe(element));
        senker_emit_kopieren(s, ziel, senker_text_pool_adresse(s, marke->wert), 16);
    }
}

static BIS_feld_t
senker_selbst_dekl_marken(SYN_knoten_t* dekl)
{
    return dekl != NULL && dekl->kategorie == AST_KNOTEN_KATEGORIE_DEKLARATION
        ? dekl->deklaration->marken
        : (BIS_feld_t){0};
}

// Feld `name` auf die Tabelle des Typs `typ` zeigen lassen
static void
senker_selbst_verweis(SPF_senker_t* s, g32 adr, SEM_datentyp_t* dt, const char* name, SEM_datentyp_t* typ)
{
    g32 ziel = senker_selbst_feld(s, adr, dt, name, NULL);
    g32 tabelle = senker_selbst_eintrag(s, typ, NULL);
    senker_emit_speichern(s, ziel, senker_global_adresse(s, tabelle), SPF_IR_TYP_ZEIGER);
}

// Sicht an `adr` auf eine neue Tabelle mit `anzahl` Elementen; liefert deren Anfang
static g32
senker_selbst_sicht(SPF_senker_t* s, g32 adr, SEM_datentyp_t* element, g64 anzahl)
{
    if (anzahl <= 0)
    {
        return SPF_IR_WERT_UNGÜLTIG;
    }
    g32 daten = senker_global_adresse(s, senker_selbst_global(s, anzahl * senker_datentyp_größe(element)));
    senker_emit_speichern(s, adr, daten, SPF_IR_TYP_ZEIGER);
    senker_emit_speichern(s, senker_adresse_versetzen(s, adr, 8),
        senker_konst_ganz(s, SPF_IR_TYP_N64, anzahl), SPF_IR_TYP_N64);
    return daten;
}

static void
senker_selbst_feldangabe(
    SPF_senker_t* s, g32 adr, SEM_datentyp_t* dt, BIS_text_t name, SEM_datentyp_t* typ, g64 versatz, w32 eingebettet,
    BIS_feld_t marken)
{
    senker_selbst_marken(s, adr, dt, marken);
    senker_selbst_name(s, adr, dt, "name", name);
    senker_selbst_verweis(s, adr, dt, "typ", typ);
    senker_selbst_ganz(s, adr, dt, "versatz", versatz);
    senker_selbst_bool(s, adr, dt, "eingebettet", eingebettet);
}

// Felder einer Schablone als `[]Feldangabe` an `adr`, Abstände um `ab` verschoben
static void
senker_selbst_felder(SPF_senker_t* s, g32 adr, SEM_datentyp_t* sicht, SEM_datentyp_t* quelle, g64 ab)
{
    SEM_datentyp_t* element = senker_selbst_voll(sicht->feld.basis);
    g64 schritt = senker_datentyp_größe(element);
    g32 anzahl = bis_feld_anzahl(quelle->schablone.eigenschaften);
    g32 daten = senker_selbst_sicht(s, adr, element, anzahl);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(quelle->schablone.eigenschaften, i);
        senker_selbst_feldangabe(s, senker_adresse_versetzen(s, daten, i * schritt), element,
            e->name, e->datentyp, ab + e->versatz, e->ist_eingebettet, e->marken);
    }
}

// Darf `SetzeEintrag` zu diesem Eintrag wechseln?
static w32
senker_selbst_eintrag_setzbar(SEM_datentyp_t* variante, SEM_datentyp_variante_eintrag_t* e)
{
    if (variante->variante.ist_nische)
    {
        return e->tag == variante->variante.nische_leer_tag;
    }
    if (e->art == SYN_VARIANTE_EINTRAG_EINZEL)
    {
        return sem_datentyp_nullbar(e->einzel_typ, true);
    }
    if (e->art == SYN_VARIANTE_EINTRAG_TUPEL)
    {
        for (g32 k = 0; k < bis_feld_anzahl(e->tupel_typen); ++k)
        {
            if (!sem_datentyp_nullbar(*(SEM_datentyp_t**)bis_feld_zgr_element(e->tupel_typen, k), true))
            {
                return false;
            }
        }
        return true;
    }
    return e->art != SYN_VARIANTE_EINTRAG_FELDER || e->felder_schablone == NULL ||
        sem_datentyp_nullbar(e->felder_schablone, true);
}

// `setzbar` und `anfang`: ein Abbild der Variante mit diesem Eintrag, das `SetzeEintrag` kopiert
static void
senker_selbst_anfang(SPF_senker_t* s, g32 adr, SEM_datentyp_t* element, SEM_datentyp_t* variante,
    SEM_datentyp_variante_eintrag_t* e)
{
    if (!senker_selbst_eintrag_setzbar(variante, e))
    {
        return;
    }
    senker_selbst_bool(s, adr, element, "setzbar", true);

    g64 größe = variante->größe > 0 ? variante->größe
        : spf_ir_typ_byte_größe(spf_ir_typ_von_datentyp(variante));
    SEM_datentyp_t* sicht_dt = NULL;
    g32 sicht = senker_selbst_feld(s, adr, element, "anfang", &sicht_dt);
    g32 bild = senker_selbst_sicht(s, sicht, sicht_dt->feld.basis, größe);
    if (variante->variante.ist_nische)
    {
        return; // die leere Variante ist der Nullzeiger
    }
    senker_variante_eintrag_schreiben(s, bild, variante, e);
}

static void
senker_selbst_einträge(SPF_senker_t* s, g32 adr, SEM_datentyp_t* sicht, SEM_datentyp_t* variante)
{
    SEM_datentyp_t* element = senker_selbst_voll(sicht->feld.basis);
    g64 schritt = senker_datentyp_größe(element);
    g32 anzahl = bis_feld_anzahl(variante->variante.einträge);
    g32 daten = senker_selbst_sicht(s, adr, element, anzahl);
    g64 ab = variante->variante.payload_versatz;
    for (g32 i = 0; i < anzahl; ++i)
    {
        SEM_datentyp_variante_eintrag_t* e = bis_feld_zgr_element(variante->variante.einträge, i);
        g32 ziel = senker_adresse_versetzen(s, daten, i * schritt);
        senker_selbst_name(s, ziel, element, "name", e->name);
        senker_selbst_ganz(s, ziel, element, "kennzahl", e->tag);
        senker_selbst_marken(s, ziel, element, e->marken);
        senker_selbst_anfang(s, ziel, element, variante, e);

        SEM_datentyp_t* felder_dt = NULL;
        g32 felder = senker_selbst_feld(s, ziel, element, "felder", &felder_dt);
        SEM_datentyp_t* angabe = senker_selbst_voll(felder_dt->feld.basis);
        if (e->art == SYN_VARIANTE_EINTRAG_EINZEL)
        {
            g32 eins = senker_selbst_sicht(s, felder, angabe, 1);
            senker_selbst_feldangabe(s, eins, angabe, bis_text(""), e->einzel_typ, ab, false, (BIS_feld_t){0});
        }
        else if (e->art == SYN_VARIANTE_EINTRAG_TUPEL)
        {
            g32 t_anz = bis_feld_anzahl(e->tupel_typen);
            g32 werte = senker_selbst_sicht(s, felder, angabe, t_anz);
            for (g32 k = 0; k < t_anz; ++k)
            {
                senker_selbst_feldangabe(s, senker_adresse_versetzen(s, werte, k * senker_datentyp_größe(angabe)),
                    angabe, bis_text(""), *(SEM_datentyp_t**)bis_feld_zgr_element(e->tupel_typen, k),
                    ab + *(g64*)bis_feld_zgr_element(e->tupel_versätze, k), false, (BIS_feld_t){0});
            }
        }
        else if (e->art == SYN_VARIANTE_EINTRAG_FELDER && e->felder_schablone != NULL)
        {
            senker_selbst_felder(s, felder, felder_dt, senker_selbst_voll(e->felder_schablone), ab);
        }
    }
}

// `Signatur` an `adr` aus einem Routinentyp; `dekl` (oder NULL) liefert die Namen der Parameter
static void
senker_selbst_signatur(SPF_senker_t* s, g32 adr, SEM_datentyp_t* signatur, SEM_datentyp_t* r_dt, SYN_knoten_t* dekl)
{
    SYN_knoten_t* routine = dekl != NULL && dekl->deklaration != NULL ? dekl->deklaration->routine.ausdruck : NULL;
    if (routine != NULL && routine->ausdruck == NULL)
    {
        routine = NULL;
    }

    SEM_datentyp_t* sicht_dt = NULL;
    g32 sicht = senker_selbst_feld(s, adr, signatur, "parameter", &sicht_dt);
    SEM_datentyp_t* element = senker_selbst_voll(sicht_dt->feld.basis);
    g32 anzahl = bis_feld_anzahl(r_dt->routine.parameter);
    g32 daten = senker_selbst_sicht(s, sicht, element, anzahl);
    w32 variadisch = r_dt->ist_c_variadisch;
    for (g32 i = 0; i < anzahl; ++i)
    {
        g32 ziel = senker_adresse_versetzen(s, daten, i * senker_datentyp_größe(element));
        SYN_knoten_t* p = routine != NULL && i < bis_feld_anzahl(routine->ausdruck->routine.parameter)
            ? bis_feld_zgr_element(routine->ausdruck->routine.parameter, i)
            : NULL;
        if (p != NULL && p->deklaration != NULL && bis_feld_anzahl(p->deklaration->namen) > 0)
        {
            SYN_knoten_t* name = bis_feld_zgr_element(p->deklaration->namen, 0);
            senker_selbst_name(s, ziel, element, "name", SynAusdr_Text(name).wert);
            senker_selbst_marken(s, ziel, element, p->deklaration->marken);
            variadisch = variadisch || syn_parameter_ist_variadisch(p);
        }
        senker_selbst_verweis(s, ziel, element, "typ",
            *(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.parameter, i));
    }

    sicht = senker_selbst_feld(s, adr, signatur, "ergebnisse", &sicht_dt);
    element = senker_selbst_voll(sicht_dt->feld.basis);
    g32 mehrere = bis_feld_anzahl(r_dt->routine.rückgaben);
    SEM_datentyp_t* einzige = r_dt->routine.rückgabe;
    g32 ergebnisse = mehrere > 0 ? mehrere
        : einzige != NULL && einzige->art != SPF_DATENTYP_ART_EINHEIT ? 1 : 0;
    daten = senker_selbst_sicht(s, sicht, element, ergebnisse);
    for (g32 i = 0; i < ergebnisse; ++i)
    {
        g32 ziel = senker_adresse_versetzen(s, daten, i * senker_datentyp_größe(element));
        if (i < bis_feld_anzahl(r_dt->routine.rückgabe_namen))
        {
            senker_selbst_name(s, ziel, element, "name",
                *(BIS_text_t*)bis_feld_zgr_element(r_dt->routine.rückgabe_namen, i));
        }
        senker_selbst_verweis(s, ziel, element, "typ",
            mehrere > 0 ? *(SEM_datentyp_t**)bis_feld_zgr_element(r_dt->routine.rückgaben, i) : einzige);
    }

    senker_selbst_bool(s, adr, signatur, "variadisch", variadisch);
    senker_selbst_bool(s, adr, signatur, "fremd",
        r_dt->routine.ist_c || (dekl != NULL && dekl->deklaration != NULL && dekl->deklaration->ist_fremd));
}

#include "spf/senker_selbst_aufruf.c"

// Eintrag der Variante `Art` an `adr` wählen; liefert die Adresse der Nutzdaten
static g32
senker_selbst_art(
    SPF_senker_t* s, g32 adr, SEM_datentyp_t* art, const char* name, SEM_datentyp_variante_eintrag_t** eintrag)
{
    g32 index = sem_datentyp_variante_suchen(art, bis_text((char*)name));
    *eintrag = bis_feld_zgr_element(art->variante.einträge, index);
    SPF_ir_typ_e tag = senker_variante_tag_ir_typ(art);
    senker_emit_speichern(s, adr, senker_konst_ganz(s, tag, (*eintrag)->tag), tag);
    return senker_adresse_versetzen(s, adr, art->variante.payload_versatz);
}

// Sicht auf `anzahl` Verweise `*konst Symbol` an `adr`
static void
senker_selbst_verweisliste(SPF_senker_t* s, g32 adr, BIS_feld_t tabellen)
{
    g32 anzahl = bis_feld_anzahl(tabellen);
    if (anzahl == 0)
    {
        return;
    }
    g32 daten = senker_global_adresse(s, senker_selbst_global(s, anzahl * 8));
    senker_emit_speichern(s, adr, daten, SPF_IR_TYP_ZEIGER);
    senker_emit_speichern(s, senker_adresse_versetzen(s, adr, 8),
        senker_konst_ganz(s, SPF_IR_TYP_N64, anzahl), SPF_IR_TYP_N64);
    for (g32 i = 0; i < anzahl; ++i)
    {
        g32 tabelle = *(g32*)bis_feld_zgr_element(tabellen, i);
        senker_emit_speichern(s, senker_adresse_versetzen(s, daten, i * 8),
            senker_global_adresse(s, tabelle), SPF_IR_TYP_ZEIGER);
    }
}

// Eine `Methode` an `adr`
static void
senker_selbst_methode(SPF_senker_t* s, g32 adr, SEM_datentyp_t* element, BIS_text_t name, g32 signatur,
    BIS_text_t vertrag, SYN_knoten_t* dekl)
{
    senker_selbst_name(s, adr, element, "name", name);
    g32 ziel = senker_selbst_feld(s, adr, element, "signatur", NULL);
    senker_emit_speichern(s, ziel, senker_global_adresse(s, signatur), SPF_IR_TYP_ZEIGER);
    senker_selbst_name(s, adr, element, "vertrag", vertrag);
    senker_selbst_marken(s, adr, element, senker_selbst_dekl_marken(dekl));
}

typedef struct SPF_senker_selbst_methode_t
{
    BIS_text_t name;
    BIS_text_t vertrag;
    g32 signatur;
    SYN_knoten_t* dekl;
} SPF_senker_selbst_methode_t;

// Typschlüssel des Ziels von `impl` Nummer `i`, einmal je Abschließen berechnet: Jeder Typ fragt alle ab
static BIS_text_t
senker_selbst_impl_schlüssel(SPF_senker_t* s, const SEM_impl_eintrag_t* imp, n64 i)
{
    while (bis_sf_anzahl(&s->selbst_impl_schlüssel) <= i)
    {
        BIS_text_t leer = {0};
        bis_sf_hinzufügen(s->speicher, &s->selbst_impl_schlüssel, leer);
    }
    BIS_text_t* schlüssel = bis_sf_element(&s->selbst_impl_schlüssel, i);
    if (schlüssel->daten == NULL)
    {
        *schlüssel = senker_selbst_typ_text(s, senker_selbst_voll(imp->ziel_typ), true, 0);
    }
    return *schlüssel;
}

// `methoden` und `verträge` eines Typs aus allen `impl`, deren Ziel er ist
static void
senker_selbst_methoden(SPF_senker_t* s, g32 adr, SEM_datentyp_t* symbol, BIS_text_t schlüssel)
{
    BIS_Feld(SPF_senker_selbst_methode_t) methoden = bis_feld_zgr(s->speicher, sizeof(SPF_senker_selbst_methode_t));
    BIS_Feld(g32) verträge = bis_feld_zgr(s->speicher, sizeof(g32));
    SEM_t* quelle = s->semantik->haupt != NULL ? s->semantik->haupt : s->semantik;
    for (n64 i = 0; i < bis_sf_anzahl(&quelle->impls); ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&quelle->impls, i);
        // Geerbte Verträge stehen bei der Basis; ob es hier einen Eintrag gibt, hinge davon ab, wer ihn brauchte
        if (imp->ist_generisch_vorlage || imp->verworfen || imp->ziel_typ == NULL || imp->geerbt_feld.größe > 0 ||
            !bis_text_ist_gleich(schlüssel, senker_selbst_impl_schlüssel(s, imp, i)))
        {
            continue;
        }
        BIS_text_t vertrag = bis_text("");
        if (imp->vertrag_typ != NULL && imp->vertrag_typ->art == SPF_DATENTYP_ART_VERTRAG)
        {
            vertrag = senker_selbst_typ_text(s, imp->vertrag_typ, false, 0);
            g32 tabelle = senker_selbst_typ_eintrag(s, imp->vertrag_typ);
            w32 neu = true;
            for (g32 v = 0; v < bis_feld_anzahl(verträge); ++v)
            {
                neu = neu && *(g32*)bis_feld_zgr_element(verträge, v) != tabelle;
            }
            if (neu)
            {
                bis_feld_zgr_hinzufügen(s->speicher, &verträge, &tabelle);
            }
        }
        for (n64 m = 0; m < bis_sf_anzahl(&imp->methoden); ++m)
        {
            SEM_impl_methode_t* me = bis_sf_element(&imp->methoden, m);
            SEM_datentyp_t* dt = me->symbol != NULL ? me->symbol->datentyp : NULL;
            SPF_senker_selbst_methode_t eintrag = {
                .name = me->name,
                .vertrag = vertrag,
                .signatur = dt == NULL || dt->ist_generisch_vorlage
                    ? senker_selbst_generisch_eintrag(s, me->name, me->deklaration)
                    : senker_selbst_eintrag(s, NULL, me->symbol),
                .dekl = me->deklaration,
            };
            bis_feld_zgr_hinzufügen(s->speicher, &methoden, &eintrag);
        }
    }

    if (bis_feld_anzahl(methoden) > 0)
    {
        SEM_datentyp_t* sicht_dt = NULL;
        g32 sicht = senker_selbst_feld(s, adr, symbol, "methoden", &sicht_dt);
        SEM_datentyp_t* element = senker_selbst_voll(sicht_dt->feld.basis);
        g32 daten = senker_selbst_sicht(s, sicht, element, bis_feld_anzahl(methoden));
        for (g32 i = 0; i < bis_feld_anzahl(methoden); ++i)
        {
            SPF_senker_selbst_methode_t* m = bis_feld_zgr_element(methoden, i);
            senker_selbst_methode(s, senker_adresse_versetzen(s, daten, i * senker_datentyp_größe(element)),
                element, m->name, m->signatur, m->vertrag, m->dekl);
        }
    }
    if (bis_feld_anzahl(verträge) > 0)
    {
        senker_selbst_verweisliste(s, senker_selbst_feld(s, adr, symbol, "verträge", NULL), verträge);
    }
}

// `Vertragsangaben` an `adr`
static void
senker_selbst_vertrag(SPF_senker_t* s, g32 adr, SEM_datentyp_t* angaben, SEM_datentyp_t* vertrag)
{
    BIS_text_t vertrag_name = senker_selbst_typ_text(s, vertrag, false, 0);
    SEM_datentyp_t* sicht_dt = NULL;

    g32 anzahl = bis_feld_anzahl(vertrag->vertrag.methoden);
    g32 sicht = senker_selbst_feld(s, adr, angaben, "methoden", &sicht_dt);
    SEM_datentyp_t* element = senker_selbst_voll(sicht_dt->feld.basis);
    g32 daten = senker_selbst_sicht(s, sicht, element, anzahl);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SEM_datentyp_vertrag_methode_t* vm = bis_feld_zgr_element(vertrag->vertrag.methoden, i);
        g32 signatur = vm->signatur != NULL
            ? senker_selbst_routine_eintrag(s, vm, vm->name, vm->signatur, vm->deklaration)
            : senker_selbst_generisch_eintrag(s, vm->name, vm->deklaration);
        senker_selbst_methode(s, senker_adresse_versetzen(s, daten, i * senker_datentyp_größe(element)),
            element, vm->name, signatur, vertrag_name, vm->deklaration);
    }

    anzahl = bis_feld_anzahl(vertrag->vertrag.assoziierte_typen);
    sicht = senker_selbst_feld(s, adr, angaben, "typen", &sicht_dt);
    daten = senker_selbst_sicht(s, sicht, sicht_dt->feld.basis, anzahl);
    for (g32 i = 0; i < anzahl; ++i)
    {
        SEM_datentyp_vertrag_typ_t* t = bis_feld_zgr_element(vertrag->vertrag.assoziierte_typen, i);
        senker_emit_kopieren(s,
            senker_adresse_versetzen(s, daten, i * senker_datentyp_größe(sicht_dt->feld.basis)),
            senker_text_pool_adresse(s, t->name), 16);
    }

    anzahl = bis_feld_anzahl(vertrag->vertrag.konstanten_typen);
    sicht = senker_selbst_feld(s, adr, angaben, "konstanten", &sicht_dt);
    element = senker_selbst_voll(sicht_dt->feld.basis);
    daten = senker_selbst_sicht(s, sicht, element, anzahl);
    for (g32 i = 0; i < anzahl; ++i)
    {
        g32 ziel = senker_adresse_versetzen(s, daten, i * senker_datentyp_größe(element));
        SYN_knoten_t* konstante = bis_feld_zgr_element(vertrag->vertrag.assoziierte_konstanten, i);
        SYN_knoten_t* name = bis_feld_zgr_element(konstante->deklaration->namen, 0);
        senker_selbst_name(s, ziel, element, "name", SynAusdr_Text(name).wert);
        senker_selbst_verweis(s, ziel, element, "typ",
            *(SEM_datentyp_t**)bis_feld_zgr_element(vertrag->vertrag.konstanten_typen, i));
    }

    BIS_Feld(g32) ober = bis_feld_zgr(s->speicher, sizeof(g32));
    for (g32 i = 0; i < bis_feld_anzahl(vertrag->vertrag.super_verträge); ++i)
    {
        g32 tabelle = senker_selbst_typ_eintrag(
            s, *(SEM_datentyp_t**)bis_feld_zgr_element(vertrag->vertrag.super_verträge, i));
        bis_feld_zgr_hinzufügen(s->speicher, &ober, &tabelle);
    }
    senker_selbst_verweisliste(s, senker_selbst_feld(s, adr, angaben, "oberverträge", NULL), ober);
}

// Dateiname ohne Verzeichnis und Endung
static BIS_text_t
senker_selbst_modul_name(SPF_senker_t* s, BIS_text_t datei)
{
    g64 anfang = datei.größe;
    while (anfang > 0 && datei.daten[anfang - 1] != '/' && datei.daten[anfang - 1] != '\\')
    {
        anfang -= 1;
    }
    g64 größe = datei.größe - anfang;
    if (größe > 4 && memcmp(datei.daten + datei.größe - 4, ".sss", 4) == 0)
    {
        größe -= 4;
    }
    return senker_selbst_text(s, datei.daten + anfang, größe);
}

// Typen, Routinen und Verträge der obersten Ebene in Quelltextreihenfolge
static void
senker_selbst_modul(SPF_senker_t* s, g32 adr, SEM_datentyp_t* symbol, g32 liste_adr, SEM_zone_t* zone)
{
    SYN_asb_t* asb = s->semantik->asb;
    SPF_modul_speicher_t* ms = s->schöpfer != NULL ? s->schöpfer->module : NULL;
    for (n64 m = 0; ms != NULL && zone != s->semantik->global && m < bis_sf_anzahl(&ms->module); ++m)
    {
        SPF_modul_t* modul = bis_sf_element(&ms->module, m);
        if (modul->zone == zone)
        {
            asb = modul->asb;
        }
    }
    senker_selbst_name(s, adr, symbol, "name", senker_selbst_modul_name(s, asb->dateiname));

    BIS_Feld(g32) tabellen = bis_feld_zgr(s->speicher, sizeof(g32));
    for (g32 i = 0; i < bis_feld_anzahl(asb->anweisungen); ++i)
    {
        SYN_knoten_t* k = sem_selbst_deklaration(bis_feld_zgr_element(asb->anweisungen, i));
        if (k == NULL || (k->art != AST_KNOTEN_DEKLARATION_SCHABLONE && k->art != AST_KNOTEN_DEKLARATION_VEREINIGUNG &&
            k->art != AST_KNOTEN_DEKLARATION_VARIANTE &&
            k->art != AST_KNOTEN_DEKLARATION_VERTRAG && k->art != AST_KNOTEN_DEKLARATION_ROUTINE))
        {
            continue;
        }
        SYN_knoten_t* r = k->art == AST_KNOTEN_DEKLARATION_ROUTINE ? k->deklaration->routine.ausdruck : NULL;
        if (r != NULL && r->ausdruck != NULL && r->ausdruck->routine.eingebaut != SYN_EINGEBAUT_KEINE)
        {
            continue; // eingebaute Routinen haben keine Signatur, die etwas aussagt
        }
        SYN_knoten_t* name = bis_feld_zgr_element(k->deklaration->namen, 0);
        // Unter dem Namen einer überladenen Routine steht in der Zone nur die erste
        SEM_symbol_t* sym = r != NULL && name->symbol != NULL && name->symbol->art == SYM_ROUTINE
            ? name->symbol : spf_sem_zone_symbol_suchen(zone, SynAusdr_Text(name).wert, false);
        if (sym == NULL || sym->datentyp == NULL)
        {
            continue;
        }
        g32 tabelle;
        if (sym->datentyp->ist_generisch_vorlage || bis_feld_anzahl(k->deklaration->generik_parameter) > 0)
        {
            tabelle = senker_selbst_generisch_eintrag(s, sym->name, k);
        }
        else
        {
            tabelle = senker_selbst_eintrag(s, sym->datentyp, sym->art == SYM_ROUTINE ? sym : NULL);
        }
        bis_feld_zgr_hinzufügen(s->speicher, &tabellen, &tabelle);
    }
    senker_selbst_verweisliste(s, liste_adr, tabellen);
}

// Rumpf der Füllroutine eines Eintrags
static void
senker_selbst_füllen(SPF_senker_t* s, SPF_senker_selbst_t eintrag)
{
    SEM_datentyp_t* symbol = s->selbst_symbol;
    g32 adr = senker_global_adresse(s, eintrag.global_id);
    SEM_datentyp_t* art = NULL;
    g32 art_adr = senker_selbst_feld(s, adr, symbol, "art", &art);
    art = senker_selbst_voll(art);
    SEM_datentyp_variante_eintrag_t* e = NULL;

    if (eintrag.signatur != NULL)
    {
        senker_selbst_name(s, adr, symbol, "name", eintrag.name);
        senker_selbst_marken(s, adr, symbol, senker_selbst_dekl_marken(eintrag.dekl));
        g32 daten = senker_selbst_art(s, art_adr, art, "Routine", &e);
        SEM_datentyp_t* signatur = senker_selbst_voll(e->einzel_typ);
        senker_selbst_signatur(s, daten, signatur, eintrag.signatur, eintrag.dekl);
        senker_selbst_aufrufstelle(s, daten, signatur, &eintrag);
        return;
    }
    if (eintrag.generisch)
    {
        senker_selbst_name(s, adr, symbol, "name", eintrag.name);
        senker_selbst_marken(s, adr, symbol, senker_selbst_dekl_marken(eintrag.dekl));
        senker_selbst_art(s, art_adr, art, "Generisch", &e);
        return;
    }
    if (eintrag.modul != NULL)
    {
        g32 daten = senker_selbst_art(s, art_adr, art, "Modul", &e);
        senker_selbst_modul(s, adr, symbol, daten, eintrag.modul);
        return;
    }

    SEM_datentyp_t* dt = eintrag.typ;
    senker_selbst_name(s, adr, symbol, "name", senker_selbst_typ_text(s, dt, false, 0));
    if (dt->art == SPF_DATENTYP_ART_GENERIK_PARAM)
    {
        senker_selbst_art(s, art_adr, art, "Platzhalter", &e);
        return;
    }
    if (dt->art == SPF_DATENTYP_ART_VERTRAG)
    {
        senker_selbst_marken(s, adr, symbol, senker_selbst_dekl_marken(dt->deklaration));
        g32 daten = senker_selbst_art(s, art_adr, art, "Vertrag", &e);
        senker_selbst_vertrag(s, daten, senker_selbst_voll(e->einzel_typ), dt);
        return;
    }
    senker_selbst_methoden(s, adr, symbol, eintrag.schlüssel);
    if (dt->art == SPF_DATENTYP_ART_SCHABLONE || dt->art == SPF_DATENTYP_ART_VEREINIGUNG ||
        dt->art == SPF_DATENTYP_ART_VARIANTE)
    {
        // Eine Ausprägung trägt die Marken ihrer Vorlage
        SEM_datentyp_t* vorlage = dt->generik_vorlage != NULL ? dt->generik_vorlage : dt;
        senker_selbst_marken(s, adr, symbol, senker_selbst_dekl_marken(vorlage->deklaration));
    }
    // Einheit, undurchsichtige und leere Schablonen/Vereinigungen belegen nichts
    g64 größe = dt->größe;
    if (größe <= 0 && dt->art != SPF_DATENTYP_ART_EINHEIT && dt->art != SPF_DATENTYP_ART_SCHABLONE &&
        dt->art != SPF_DATENTYP_ART_VEREINIGUNG && dt->art != SPF_DATENTYP_ART_FELD)
    {
        größe = spf_ir_typ_byte_größe(spf_ir_typ_von_datentyp(dt));
    }
    senker_selbst_ganz(s, adr, symbol, "größe", größe);
    senker_selbst_ganz(s, adr, symbol, "ausrichtung",
        dt->ausrichtung > 0 ? dt->ausrichtung : größe > 0 && größe <= 8 ? größe : 1);

    switch (dt->art)
    {
        case SPF_DATENTYP_ART_GANZE_ZAHL:
        {
            g32 daten = senker_selbst_art(s, art_adr, art, "Ganzzahl", &e);
            senker_selbst_bool(s, daten, e->felder_schablone, "vorzeichen", !sem_datentyp_ist_vorzeichenlos(dt));
        } break;
        case SPF_DATENTYP_ART_DEZIMAL_ZAHL: senker_selbst_art(s, art_adr, art, "Dezimalzahl", &e); break;
        case SPF_DATENTYP_ART_BOOL: senker_selbst_art(s, art_adr, art, "Wahrheitswert", &e); break;
        case SPF_DATENTYP_ART_TEXT: senker_selbst_art(s, art_adr, art, "Text", &e); break;
        case SPF_DATENTYP_ART_CODE: senker_selbst_art(s, art_adr, art, "Code", &e); break;
        case SPF_DATENTYP_ART_EINHEIT: senker_selbst_art(s, art_adr, art, "Einheit", &e); break;
        case SPF_DATENTYP_ART_ZEIGER:
        {
            g32 daten = senker_selbst_art(s, art_adr, art, "Zeiger", &e);
            senker_selbst_verweis(s, daten, e->felder_schablone, "ziel", dt->zeiger.basis);
            senker_selbst_bool(s, daten, e->felder_schablone, "mehrfach", dt->zeiger.ist_mehrfach);
        } break;
        case SPF_DATENTYP_ART_FELD:
        {
            w32 ist_sicht = dt->feld.anzahl < 0;
            g32 daten = senker_selbst_art(s, art_adr, art, ist_sicht ? "Sicht" : "Feld", &e);
            senker_selbst_verweis(s, daten, e->felder_schablone, "element", dt->feld.basis);
            if (!ist_sicht)
            {
                senker_selbst_ganz(s, daten, e->felder_schablone, "länge", dt->feld.anzahl);
            }
        } break;
        case SPF_DATENTYP_ART_BÜNDEL:
        {
            g32 daten = senker_selbst_art(s, art_adr, art, "Bündel", &e);
            senker_selbst_verweis(s, daten, e->felder_schablone, "element", dt->bündel.basis);
            senker_selbst_ganz(s, daten, e->felder_schablone, "länge", dt->bündel.anzahl);
            senker_selbst_bool(s, daten, e->felder_schablone, "maske", dt->bündel.ist_maske);
        } break;
        case SPF_DATENTYP_ART_SCHABLONE:
        {
            g32 daten = senker_selbst_art(s, art_adr, art, "Schablone", &e);
            senker_selbst_felder(s, daten, e->einzel_typ, dt, 0);
        } break;
        case SPF_DATENTYP_ART_VEREINIGUNG:
        {
            g32 daten = senker_selbst_art(s, art_adr, art, "Vereinigung", &e);
            senker_selbst_felder(s, daten, e->einzel_typ, dt, 0);
        } break;
        case SPF_DATENTYP_ART_VARIANTE:
        {
            // Für `AktiverEintrag`: Breite der Kennzahl; mit Nische gibt es keine
            if (!dt->variante.ist_nische)
            {
                SEM_datentyp_t* kennzahl = dt->variante.tag_typ;
                senker_selbst_ganz(s, adr, symbol, "kennzahl_größe",
                    spf_ir_typ_byte_größe(senker_variante_tag_ir_typ(dt)));
                senker_selbst_bool(s, adr, symbol, "kennzahl_vorzeichen",
                    kennzahl == NULL || !sem_datentyp_ist_vorzeichenlos(kennzahl));
            }
            g32 daten = senker_selbst_art(s, art_adr, art, "Variante", &e);
            senker_selbst_einträge(s, daten, e->einzel_typ, dt);
        } break;
        case SPF_DATENTYP_ART_ROUTINE:
        {
            g32 daten = senker_selbst_art(s, art_adr, art, "Routinentyp", &e);
            senker_selbst_signatur(s, daten, senker_selbst_voll(e->einzel_typ), dt, NULL);
        } break;
        case SPF_DATENTYP_ART_DYN:
        {
            g32 daten = senker_selbst_art(s, art_adr, art, "Dyn", &e);
            senker_selbst_verweis(s, daten, e->felder_schablone, "vertrag", dt->dyn.vertrag);
        } break;
        default:
            break;
    }
}

// `Beliebig` auf dem Stapel: Adresse, Beschreibung und ob geschrieben werden darf
static g32
senker_selbst_beliebig_füllen(
    SPF_senker_t* s, SEM_datentyp_t* beliebig_dt, g32 daten_zgr, g32 symbol_adr)
{
    g32 adr = senker_emit_alloka(s, beliebig_dt->größe);
    senker_emit_speichern(s, senker_selbst_feld(s, adr, beliebig_dt, "daten", NULL), daten_zgr, SPF_IR_TYP_ZEIGER);
    senker_emit_speichern(s, senker_selbst_feld(s, adr, beliebig_dt, "typ", NULL), symbol_adr, SPF_IR_TYP_ZEIGER);
    return adr;
}

// Der vollständige Typ `Beliebig`; vermerkt die Verwendung
static SEM_datentyp_t*
senker_selbst_beliebig_typ(SPF_senker_t* s, SEM_datentyp_t* dt, SPF_spanne_t spanne, const char* was)
{
    SEM_datentyp_t* voll = senker_selbst_voll(dt);
    SEM_datentyp_t* typ_feld = NULL;
    (void)senker_schablone_feld_versatz(voll, bis_text("typ"), &typ_feld);
    senker_selbst_verwenden(s, typ_feld, spanne, was);
    return voll;
}

static g32
senker_selbst_beliebig(
    SPF_senker_t* s, g32 daten_zgr, SEM_datentyp_t* basis_dt, SPF_spanne_t spanne, SEM_datentyp_t* beliebig_dt)
{
    SEM_datentyp_t* dt = senker_selbst_beliebig_typ(s, beliebig_dt, spanne, "»Beliebig«");
    g32 symbol = senker_global_adresse(s, senker_selbst_eintrag(s, basis_dt, NULL));
    return senker_selbst_beliebig_füllen(s, dt, daten_zgr, symbol);
}

// `Dahinter(d)`: Die Methodentabelle nennt den Typ. Je Ausprägung des Vertrags ein Vergleich.
static g32
senker_selbst_dahinter(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    SYN_knoten_t* arg = bis_feld_zgr_element(knoten->ausdruck->aufruf.argumente, 0);
    SEM_datentyp_t* dyn_dt = arg->datentyp->zeiger.basis;
    SEM_datentyp_t* vertrag = dyn_dt->dyn.vertrag;
    SEM_datentyp_t* dt = senker_selbst_beliebig_typ(s, knoten->datentyp, knoten->spanne, "»Dahinter«");

    g32 paar = senker_ausdruck_senken(s, arg); // { Daten, Methodentabelle }
    g32 daten = senker_emit_laden(s, paar, SPF_IR_TYP_ZEIGER);
    g32 tabelle = senker_emit_laden(s, senker_adresse_versetzen(s, paar, 8), SPF_IR_TYP_ZEIGER);

    g32 symbol_platz = senker_emit_alloka(s, 8);
    SPF_ir_block_t* b_ende = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("dahinter_ende"));
    g32 ende = b_ende->id;
    for (n64 i = 0; i < bis_sf_anzahl(&s->semantik->impls); ++i)
    {
        SEM_impl_eintrag_t* imp = bis_sf_element(&s->semantik->impls, i);
        if (imp->ist_generisch_vorlage || imp->verworfen || imp->vertrag_typ != vertrag || imp->ziel_typ == NULL)
        {
            continue;
        }
        SPF_ir_vtable_t* vt = senker_vtable_suchen(s, imp->ziel_typ, vertrag, NULL);
        if (vt == NULL)
        {
            continue;
        }
        SPF_ir_anweisung_t adresse = {
            .op = SPF_IR_OP_VTABLE_ADRESSE,
            .typ = SPF_IR_TYP_ZEIGER,
            .op1 = SPF_IR_WERT_UNGÜLTIG,
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ganz_wert = vt->id,
        };
        SPF_ir_anweisung_t vergleich = {
            .op = SPF_IR_OP_GLEICH,
            .typ = SPF_IR_TYP_BOOL,
            .op1 = tabelle,
            .op2 = senker_emit(s, adresse, true),
        };
        g32 gleich = senker_emit(s, vergleich, true);
        g32 ja = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("dahinter_ja"))->id;
        g32 weiter = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("dahinter_weiter"))->id;
        senker_emit_verzweigung(s, gleich, ja, weiter);
        s->aktueller_block = ja;
        senker_emit_speichern(s, symbol_platz,
            senker_global_adresse(s, senker_selbst_eintrag(s, imp->ziel_typ, NULL)), SPF_IR_TYP_ZEIGER);
        senker_emit_sprung(s, ende);
        s->aktueller_block = weiter;
    }
    senker_emit_sprung(s, ende);
    s->aktueller_block = ende;

    return senker_selbst_beliebig_füllen(s, dt, daten,
        senker_emit_laden(s, symbol_platz, SPF_IR_TYP_ZEIGER));
}

// `IstDahinter(T; d)` und `DahinterAls(T; d)`: Die Methodentabelle von `d` wird mit der von `impl V für T`
// verglichen. Das braucht keine Metadaten, also gilt `--ohne-sw` hier nicht. Gibt es die Tabelle nicht, kann
// kein `*dyn V` auf ein `T` zeigen.
static g32
senker_selbst_dahinter_als(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    SYN_ausdruck_t* aufruf = knoten->ausdruck;
    SYN_knoten_t* arg = bis_feld_zgr_element(aufruf->aufruf.argumente, 0);
    SEM_datentyp_t* vertrag = arg->datentyp->zeiger.basis->dyn.vertrag;

    g32 paar = senker_ausdruck_senken(s, arg); // { Daten, Methodentabelle }
    g32 daten = senker_emit_laden(s, paar, SPF_IR_TYP_ZEIGER);
    g32 tabelle = senker_emit_laden(s, senker_adresse_versetzen(s, paar, 8), SPF_IR_TYP_ZEIGER);

    SPF_ir_vtable_t* vt = senker_vtable_suchen(s, aufruf->aufruf.info_datentyp, vertrag, NULL);
    g32 gleich = SPF_IR_WERT_UNGÜLTIG;
    if (vt == NULL)
    {
        gleich = senker_konst_bool(s, false);
    }
    else
    {
        SPF_ir_anweisung_t adresse = {
            .op = SPF_IR_OP_VTABLE_ADRESSE,
            .typ = SPF_IR_TYP_ZEIGER,
            .op1 = SPF_IR_WERT_UNGÜLTIG,
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ganz_wert = vt->id,
        };
        SPF_ir_anweisung_t vergleich = {
            .op = SPF_IR_OP_GLEICH,
            .typ = SPF_IR_TYP_BOOL,
            .op1 = tabelle,
            .op2 = senker_emit(s, adresse, true),
        };
        gleich = senker_emit(s, vergleich, true);
    }
    if (aufruf->aufruf.dahinter_als == 1)
    {
        return gleich;
    }

    g32 ja = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("dahinter_als_ja"))->id;
    g32 nein = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("dahinter_als_nein"))->id;
    senker_emit_verzweigung(s, gleich, ja, nein);
    s->aktueller_block = nein;
    senker_emit_panik(s, "DahinterAls: Hinter dem '*dyn' steht ein anderer Typ.");
    s->aktueller_block = ja;
    return daten;
}

// Hängt an die offene Routine einen Aufruf von `ziel` an
static void
senker_selbst_aufruf(SPF_senker_t* s, g32 ziel)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_AUFRUF,
        .typ = SPF_IR_TYP_EINHEIT,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = ziel,
        .arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente),
    };
    senker_emit(s, a, false);
}

static SPF_ir_routine_t*
senker_selbst_routine(SPF_senker_t* s, const char* name)
{
    SPF_ir_routine_t* r = spf_ir_routine_hinzufügen(
        s->speicher, s->modul, senker_selbst_text(s, name, (g64)strlen(name)), SPF_IR_TYP_EINHEIT);
    SPF_ir_block_t* b = spf_ir_block_hinzufügen(s->speicher, r, bis_text("einstieg"));
    s->aktuelle_routine = r;
    s->aktuelle_routine_dt = NULL;
    s->aktueller_block = b->id;
    s->ort = (SPF_stelle_t){0};
    return r;
}

// `__init` ruft `__selbst_init` als Erstes auf: schon eine globale Variable kann eine Tabelle lesen
static void
senker_selbst_in_init(SPF_senker_t* s)
{
    if (s->selbst_init_id == SPF_IR_ROUTINE_UNGÜLTIG)
    {
        return; // keine Tabellen
    }
    SPF_ir_routine_t* anfang = bis_sf_element(&s->modul->routinen, (n64)s->modul->init_routine_id);
    SPF_ir_block_t* block = bis_sf_element(&anfang->blöcke, 0);
    SPF_ir_anweisung_t aufruf = {
        .op = SPF_IR_OP_AUFRUF,
        .typ = SPF_IR_TYP_EINHEIT,
        .ziel = SPF_IR_WERT_UNGÜLTIG,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = s->selbst_init_id,
        .arg_start = (g32)bis_sf_anzahl(&anfang->aufruf_argumente),
    };
    bis_sf_hinzufügen(s->speicher, &block->anweisungen, aufruf);
    for (n64 i = bis_sf_anzahl(&block->anweisungen) - 1; i > 0; --i)
    {
        *(SPF_ir_anweisung_t*)bis_sf_element(&block->anweisungen, i) =
            *(SPF_ir_anweisung_t*)bis_sf_element(&block->anweisungen, i - 1);
    }
    *(SPF_ir_anweisung_t*)bis_sf_element(&block->anweisungen, 0) = aufruf;
}

// Alle noch offenen Tabellen füllen. Beim ersten Mal entsteht `__selbst_init`; spätere Aufrufe (`#!`)
// ergänzen sie.
static void
senker_selbst_abschließen(SPF_senker_t* s)
{
    if (!s->selbst_aufrufbar && senker_selbst_wird_gerufen(s))
    {
        // Nachgereichter Code ruft als erster über Metadaten: Den fertigen Tabellen fehlen die Adressen
        s->selbst_aufrufbar = true;
        s->selbst_gefüllt = 0;
    }
    if (s->selbst_gefüllt == bis_sf_anzahl(&s->selbst))
    {
        return;
    }
    bis_sf_leeren(&s->lokale_symbole);
    bis_sf_leeren(&s->final_stapel);
    s->final_aktiv = false;

    SPF_ir_routine_t* init = NULL;
    if (s->selbst_init_id == SPF_IR_ROUTINE_UNGÜLTIG)
    {
        init = senker_selbst_routine(s, "__selbst_init");
        s->selbst_init_id = init->id;
    }
    else
    {
        init = bis_sf_element(&s->modul->routinen, (n64)s->selbst_init_id);
        SPF_ir_block_t* block = bis_sf_element(&init->blöcke, 0);
        bis_sf_entfernen_ende(&block->anweisungen); // die Rückgabe folgt unten neu
        block->abgeschlossen = false;
    }

    bis_sf_leeren(&s->selbst_impl_schlüssel);
    // Füllen kann weitere Symbole anfordern (Feldtypen usw.); die Schleife erfasst sie mit
    while (s->selbst_gefüllt < bis_sf_anzahl(&s->selbst))
    {
        SPF_senker_selbst_t eintrag = *(SPF_senker_selbst_t*)bis_sf_element(&s->selbst, s->selbst_gefüllt);
        char name[48];
        snprintf(name, sizeof(name), "__selbst_%llu", (unsigned long long)s->selbst_füller);
        s->selbst_füller += 1;
        s->selbst_gefüllt += 1;
        SPF_ir_routine_t* füller = senker_selbst_routine(s, name);
        s->selbst_eintrag = senker_wächst(s) ? senker_selbst_dauerhaft(s, &eintrag) : bis_text("");
        senker_selbst_füllen(s, eintrag);
        senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);

        s->aktuelle_routine = init;
        s->aktueller_block = 0;
        senker_selbst_aufruf(s, füller->id);
    }

    s->aktuelle_routine = init;
    s->aktueller_block = 0;
    senker_emit_rückgabe(s, SPF_IR_WERT_UNGÜLTIG);
}

w32
spf_senker_selbst_prüfen(SPF_senker_t* s, BIS_text_t start_name)
{
    if (s == NULL || s->modul == NULL || s->schöpfer == NULL || !s->schöpfer->ohne_sw ||
        bis_sf_anzahl(&s->selbst_verwendungen) == 0)
    {
        return true;
    }
    SPF_ir_routine_t* start = spf_ir_routine_suchen(s->modul, start_name);
    n8* erreicht = spf_ir_laufzeit_routinen(
        s->speicher, s->modul, start != NULL ? start->id : SPF_IR_ROUTINE_UNGÜLTIG);

    // Stellen in std/selbst (`Info` in `Als`) nur nennen, wenn das Programm selbst keine hat
    const SYN_knoten_t* modul = s->selbst_symbol != NULL ? s->selbst_symbol->deklaration : NULL;
    w32 ok = true;
    for (g32 durchgang = 0; durchgang < 2 && ok; ++durchgang)
    {
        for (n64 i = 0; erreicht != NULL && i < bis_sf_anzahl(&s->selbst_verwendungen); ++i)
        {
            SPF_senker_selbst_verwendung_t* v = bis_sf_element(&s->selbst_verwendungen, i);
            w32 im_modul = modul != NULL &&
                bis_text_ist_gleich(v->spanne.von.quelldatei, modul->spanne.von.quelldatei);
            if (!erreicht[v->routine_id] || im_modul != (durchgang == 1))
            {
                continue;
            }
            spf_diagnostik_melden_fehler_generik(s->speicher, s->diagnostik, v->spanne,
                senker_selbst_verbinden(s, v->was,
                    bis_text(" wird hier zur Laufzeit gebraucht, aber »--ohne-sw« schaltet die "
                             "Selbstwahrnehmung zur Laufzeit ab (abfangen mit »#wenn SELBSTWAHRNEHMUNG«)."),
                    "", bis_text("")));
            ok = false;
        }
    }
    return ok;
}

static SEM_datentyp_variante_eintrag_t*
senker_selbst_schema_eintrag(SEM_datentyp_t* art, const char* name)
{
    g32 index = sem_datentyp_variante_suchen(art, bis_text((char*)name));
    if (index < 0 || index >= bis_feld_anzahl(art->variante.einträge))
    {
        return NULL;
    }
    return bis_feld_zgr_element(art->variante.einträge, index);
}

static g64
senker_selbst_schema_tag(SEM_datentyp_t* art, const char* name)
{
    SEM_datentyp_variante_eintrag_t* e = senker_selbst_schema_eintrag(art, name);
    return e != NULL ? e->tag : 0;
}

// Liest die Byte-Versätze und Kennzahlen von std/selbst.sss aus den Typen des äußeren Programms
static void
senker_selbst_schema_erfassen(SPF_senker_t* s, SEM_datentyp_t* symbol_dt)
{
    if (s == NULL || s->modul == NULL || s->modul->selbst_schema != NULL || symbol_dt == NULL)
    {
        return;
    }
    symbol_dt = senker_selbst_voll(symbol_dt);
    if (symbol_dt == NULL || symbol_dt->art != SPF_DATENTYP_ART_SCHABLONE)
    {
        return;
    }

    SPF_selbst_schema_t* sc = s->speicher->Anfordern(s->speicher, sizeof(SPF_selbst_schema_t));
    memset(sc, 0, sizeof(*sc));

    sc->symbol_größe = senker_datentyp_größe(symbol_dt);
    sc->symbol_ausrichtung = symbol_dt->ausrichtung > 0 ? symbol_dt->ausrichtung : 8;
    sc->symbol_name = senker_schablone_feld_versatz(symbol_dt, bis_text("name"), NULL);
    sc->symbol_größe_feld = senker_schablone_feld_versatz(symbol_dt, bis_text("größe"), NULL);
    sc->symbol_ausrichtung_feld = senker_schablone_feld_versatz(symbol_dt, bis_text("ausrichtung"), NULL);
    sc->symbol_marken = senker_schablone_feld_versatz(symbol_dt, bis_text("marken"), NULL);
    sc->symbol_kennzahl_größe = senker_schablone_feld_versatz(symbol_dt, bis_text("kennzahl_größe"), NULL);
    sc->symbol_kennzahl_vorzeichen = senker_schablone_feld_versatz(symbol_dt, bis_text("kennzahl_vorzeichen"), NULL);

    SEM_datentyp_t* methoden_sicht = NULL;
    sc->symbol_methoden = senker_schablone_feld_versatz(symbol_dt, bis_text("methoden"), &methoden_sicht);
    sc->symbol_verträge = senker_schablone_feld_versatz(symbol_dt, bis_text("verträge"), NULL);

    SEM_datentyp_t* art_dt = NULL;
    sc->symbol_art = senker_schablone_feld_versatz(symbol_dt, bis_text("art"), &art_dt);
    art_dt = senker_selbst_voll(art_dt);
    if (art_dt == NULL || art_dt->art != SPF_DATENTYP_ART_VARIANTE)
    {
        return;
    }

    sc->art_größe = senker_datentyp_größe(art_dt);
    sc->art_tag_typ = (g32)senker_variante_tag_ir_typ(art_dt);
    sc->art_payload = art_dt->variante.payload_versatz;

    sc->tag_ganzzahl = senker_selbst_schema_tag(art_dt, "Ganzzahl");
    sc->tag_dezimalzahl = senker_selbst_schema_tag(art_dt, "Dezimalzahl");
    sc->tag_wahrheitswert = senker_selbst_schema_tag(art_dt, "Wahrheitswert");
    sc->tag_text = senker_selbst_schema_tag(art_dt, "Text");
    sc->tag_code = senker_selbst_schema_tag(art_dt, "Code");
    sc->tag_einheit = senker_selbst_schema_tag(art_dt, "Einheit");
    sc->tag_zeiger = senker_selbst_schema_tag(art_dt, "Zeiger");
    sc->tag_feld = senker_selbst_schema_tag(art_dt, "Feld");
    sc->tag_sicht = senker_selbst_schema_tag(art_dt, "Sicht");
    sc->tag_bündel = senker_selbst_schema_tag(art_dt, "Bündel");
    sc->tag_schablone = senker_selbst_schema_tag(art_dt, "Schablone");
    sc->tag_vereinigung = senker_selbst_schema_tag(art_dt, "Vereinigung");
    sc->tag_variante = senker_selbst_schema_tag(art_dt, "Variante");
    sc->tag_routinentyp = senker_selbst_schema_tag(art_dt, "Routinentyp");
    sc->tag_routine = senker_selbst_schema_tag(art_dt, "Routine");
    sc->tag_dyn = senker_selbst_schema_tag(art_dt, "Dyn");
    sc->tag_vertrag = senker_selbst_schema_tag(art_dt, "Vertrag");
    sc->tag_platzhalter = senker_selbst_schema_tag(art_dt, "Platzhalter");
    sc->tag_modul = senker_selbst_schema_tag(art_dt, "Modul");
    sc->tag_generisch = senker_selbst_schema_tag(art_dt, "Generisch");

    SEM_datentyp_variante_eintrag_t* e = NULL;
    e = senker_selbst_schema_eintrag(art_dt, "Ganzzahl");
    if (e != NULL && e->felder_schablone != NULL)
    {
        sc->art_ganzzahl_vorzeichen = senker_schablone_feld_versatz(e->felder_schablone, bis_text("vorzeichen"), NULL);
    }
    e = senker_selbst_schema_eintrag(art_dt, "Zeiger");
    if (e != NULL && e->felder_schablone != NULL)
    {
        sc->art_zeiger_ziel = senker_schablone_feld_versatz(e->felder_schablone, bis_text("ziel"), NULL);
        sc->art_zeiger_mehrfach = senker_schablone_feld_versatz(e->felder_schablone, bis_text("mehrfach"), NULL);
    }
    e = senker_selbst_schema_eintrag(art_dt, "Feld");
    if (e != NULL && e->felder_schablone != NULL)
    {
        sc->art_feld_element = senker_schablone_feld_versatz(e->felder_schablone, bis_text("element"), NULL);
        sc->art_feld_länge = senker_schablone_feld_versatz(e->felder_schablone, bis_text("länge"), NULL);
    }
    e = senker_selbst_schema_eintrag(art_dt, "Sicht");
    if (e != NULL && e->felder_schablone != NULL)
    {
        sc->art_sicht_element = senker_schablone_feld_versatz(e->felder_schablone, bis_text("element"), NULL);
    }
    e = senker_selbst_schema_eintrag(art_dt, "Bündel");
    if (e != NULL && e->felder_schablone != NULL)
    {
        sc->art_bündel_element = senker_schablone_feld_versatz(e->felder_schablone, bis_text("element"), NULL);
        sc->art_bündel_länge = senker_schablone_feld_versatz(e->felder_schablone, bis_text("länge"), NULL);
        sc->art_bündel_maske = senker_schablone_feld_versatz(e->felder_schablone, bis_text("maske"), NULL);
    }
    e = senker_selbst_schema_eintrag(art_dt, "Dyn");
    if (e != NULL && e->felder_schablone != NULL)
    {
        sc->art_dyn_vertrag = senker_schablone_feld_versatz(e->felder_schablone, bis_text("vertrag"), NULL);
    }

    if (methoden_sicht != NULL && methoden_sicht->art == SPF_DATENTYP_ART_FELD)
    {
        SEM_datentyp_t* m = senker_selbst_voll(methoden_sicht->feld.basis);
        sc->methode_größe = senker_datentyp_größe(m);
        sc->methode_ausrichtung = m->ausrichtung > 0 ? m->ausrichtung : 8;
        sc->methode_name = senker_schablone_feld_versatz(m, bis_text("name"), NULL);
        sc->methode_signatur = senker_schablone_feld_versatz(m, bis_text("signatur"), NULL);
        sc->methode_vertrag = senker_schablone_feld_versatz(m, bis_text("vertrag"), NULL);
        sc->methode_marken = senker_schablone_feld_versatz(m, bis_text("marken"), NULL);
    }

    e = senker_selbst_schema_eintrag(art_dt, "Vertrag");
    if (e != NULL && e->einzel_typ != NULL)
    {
        SEM_datentyp_t* v = senker_selbst_voll(e->einzel_typ);
        sc->vertrag_größe = senker_datentyp_größe(v);
        sc->vertrag_ausrichtung = v->ausrichtung > 0 ? v->ausrichtung : 8;
        sc->vertrag_methoden = senker_schablone_feld_versatz(v, bis_text("methoden"), NULL);
        sc->vertrag_typen = senker_schablone_feld_versatz(v, bis_text("typen"), NULL);
        sc->vertrag_konstanten = senker_schablone_feld_versatz(v, bis_text("konstanten"), NULL);
        sc->vertrag_oberverträge = senker_schablone_feld_versatz(v, bis_text("oberverträge"), NULL);
    }

    e = senker_selbst_schema_eintrag(art_dt, "Schablone");
    if (e != NULL && e->einzel_typ != NULL && e->einzel_typ->art == SPF_DATENTYP_ART_FELD)
    {
        SEM_datentyp_t* f = senker_selbst_voll(e->einzel_typ->feld.basis);
        sc->feld_größe = senker_datentyp_größe(f);
        sc->feld_ausrichtung = f->ausrichtung > 0 ? f->ausrichtung : 8;
        sc->feld_name = senker_schablone_feld_versatz(f, bis_text("name"), NULL);
        sc->feld_typ = senker_schablone_feld_versatz(f, bis_text("typ"), NULL);
        sc->feld_versatz = senker_schablone_feld_versatz(f, bis_text("versatz"), NULL);
        sc->feld_eingebettet = senker_schablone_feld_versatz(f, bis_text("eingebettet"), NULL);
        sc->feld_marken = senker_schablone_feld_versatz(f, bis_text("marken"), NULL);
    }

    e = senker_selbst_schema_eintrag(art_dt, "Variante");
    if (e != NULL && e->einzel_typ != NULL && e->einzel_typ->art == SPF_DATENTYP_ART_FELD)
    {
        SEM_datentyp_t* en = senker_selbst_voll(e->einzel_typ->feld.basis);
        sc->eintrag_größe = senker_datentyp_größe(en);
        sc->eintrag_ausrichtung = en->ausrichtung > 0 ? en->ausrichtung : 8;
        sc->eintrag_name = senker_schablone_feld_versatz(en, bis_text("name"), NULL);
        sc->eintrag_kennzahl = senker_schablone_feld_versatz(en, bis_text("kennzahl"), NULL);
        sc->eintrag_felder = senker_schablone_feld_versatz(en, bis_text("felder"), NULL);
        sc->eintrag_marken = senker_schablone_feld_versatz(en, bis_text("marken"), NULL);
        sc->eintrag_setzbar = senker_schablone_feld_versatz(en, bis_text("setzbar"), NULL);
        sc->eintrag_anfang = senker_schablone_feld_versatz(en, bis_text("anfang"), NULL);
    }

    e = senker_selbst_schema_eintrag(art_dt, "Routine");
    if (e != NULL && e->einzel_typ != NULL)
    {
        SEM_datentyp_t* sig = senker_selbst_voll(e->einzel_typ);
        sc->signatur_größe = senker_datentyp_größe(sig);
        sc->signatur_ausrichtung = sig->ausrichtung > 0 ? sig->ausrichtung : 8;
        SEM_datentyp_t* param_sicht = NULL;
        SEM_datentyp_t* erg_sicht = NULL;
        sc->signatur_parameter = senker_schablone_feld_versatz(sig, bis_text("parameter"), &param_sicht);
        sc->signatur_ergebnisse = senker_schablone_feld_versatz(sig, bis_text("ergebnisse"), &erg_sicht);
        sc->signatur_variadisch = senker_schablone_feld_versatz(sig, bis_text("variadisch"), NULL);
        sc->signatur_fremd = senker_schablone_feld_versatz(sig, bis_text("fremd"), NULL);
        if (param_sicht != NULL && param_sicht->art == SPF_DATENTYP_ART_FELD)
        {
            SEM_datentyp_t* p = senker_selbst_voll(param_sicht->feld.basis);
            sc->parameter_größe = senker_datentyp_größe(p);
            sc->parameter_ausrichtung = p->ausrichtung > 0 ? p->ausrichtung : 8;
            sc->parameter_name = senker_schablone_feld_versatz(p, bis_text("name"), NULL);
            sc->parameter_typ = senker_schablone_feld_versatz(p, bis_text("typ"), NULL);
            sc->parameter_marken = senker_schablone_feld_versatz(p, bis_text("marken"), NULL);
        }
        if (erg_sicht != NULL && erg_sicht->art == SPF_DATENTYP_ART_FELD)
        {
            SEM_datentyp_t* er = senker_selbst_voll(erg_sicht->feld.basis);
            sc->ergebnis_größe = senker_datentyp_größe(er);
            sc->ergebnis_ausrichtung = er->ausrichtung > 0 ? er->ausrichtung : 8;
            sc->ergebnis_name = senker_schablone_feld_versatz(er, bis_text("name"), NULL);
            sc->ergebnis_typ = senker_schablone_feld_versatz(er, bis_text("typ"), NULL);
        }
    }

    sc->gültig = true;
    s->modul->selbst_schema = sc;
}
