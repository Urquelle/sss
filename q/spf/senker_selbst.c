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

// Vor dem Abschluss erstellte `konst`-Sichten kennen die Felder noch nicht: den vollen Typ nehmen
static SEM_datentyp_t*
senker_selbst_voll(SEM_datentyp_t* dt)
{
    if (dt != NULL && !dt->ist_umgebung &&
        (dt->art == SPF_DATENTYP_ART_SCHABLONE || dt->art == SPF_DATENTYP_ART_VARIANTE) &&
        dt->symbol != NULL && dt->symbol->datentyp != NULL && dt->symbol->datentyp != dt &&
        dt->symbol->datentyp->art == dt->art && dt->symbol->datentyp->größe >= dt->größe)
    {
        return dt->symbol->datentyp;
    }
    return dt;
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
            if (sem_datentyp_ist_konst(basis))
            {
                element = senker_selbst_verbinden(s, "konst ", element, "", leer);
            }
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
            if (dt->routine.rückgabe != NULL && dt->routine.rückgabe->art != SPF_DATENTYP_ART_EINHEIT)
            {
                rückgabe = senker_selbst_verbinden(s, " -> ",
                    senker_selbst_typ_text(s, dt->routine.rückgabe, schlüssel, tiefe + 1), "", leer);
            }
            return senker_selbst_verbinden(s, "(", parameter, ")", rückgabe);
        }
        case SPF_DATENTYP_ART_DYN:
            return senker_selbst_verbinden(
                s, "dyn ", senker_selbst_typ_text(s, dt->dyn.vertrag, schlüssel, tiefe + 1), "", leer);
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
    SEM_datentyp_t* vorlage = dt->generik_vorlage != NULL ? dt->generik_vorlage : dt;
    int n = snprintf(puffer, sizeof(puffer), "%p:",
        vorlage->deklaration != NULL ? (void*)vorlage->deklaration : (void*)vorlage);
    return senker_selbst_verbinden(s, "", senker_selbst_text(s, puffer, n), "", name);
}

static g32
senker_selbst_global(SPF_senker_t* s, g64 größe)
{
    char name[48];
    int n = snprintf(name, sizeof(name), "__selbst_daten_%llu",
        (unsigned long long)bis_sf_anzahl(&s->modul->globale));
    SPF_ir_global_t* g = spf_ir_global_hinzufügen(
        s->speicher, s->modul, senker_selbst_text(s, name, n), SPF_IR_TYP_ZEIGER, größe, 16);
    return g->id;
}

// Tabelle zu einem Typ oder einer Routine; gefüllt wird sie erst von senker_selbst_abschließen
static g32
senker_selbst_eintrag(SPF_senker_t* s, SEM_datentyp_t* typ, SEM_symbol_t* routine)
{
    BIS_text_t schlüssel;
    if (routine != NULL)
    {
        char puffer[32];
        int n = snprintf(puffer, sizeof(puffer), "R%p",
            routine->knoten != NULL ? (void*)routine->knoten : (void*)routine);
        schlüssel = senker_selbst_text(s, puffer, n);
    }
    else
    {
        typ = senker_selbst_voll(sem_datentyp_ohne_konst(s->speicher, typ));
        schlüssel = senker_selbst_typ_text(s, typ, true, 0);
    }

    n64 anzahl = bis_sf_anzahl(&s->selbst);
    for (n64 i = 0; i < anzahl; ++i)
    {
        SPF_senker_selbst_t* e = bis_sf_element(&s->selbst, i);
        if (bis_text_ist_gleich(e->schlüssel, schlüssel))
        {
            return e->global_id;
        }
    }

    SPF_senker_selbst_t neu = {
        .schlüssel = schlüssel,
        .global_id = senker_selbst_global(s, s->selbst_symbol->größe),
        .typ = typ,
        .routine = routine,
    };
    bis_sf_hinzufügen(s->speicher, &s->selbst, neu);
    return neu.global_id;
}

// `zeiger` ist ein `*konst Selbst/Symbol`: Daraus kennt der Senker die Schablone `Symbol`
static void
senker_selbst_verwenden(SPF_senker_t* s, SEM_datentyp_t* zeiger, SPF_spanne_t spanne, const char* was)
{
    if (s->selbst_symbol == NULL)
    {
        s->selbst_symbol = senker_selbst_voll(sem_datentyp_ohne_konst(s->speicher, zeiger->zeiger.basis));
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
        s, knoten->ausdruck->aufruf.info_datentyp, knoten->ausdruck->aufruf.info_routine));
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
    senker_emit_speichern(s, ziel, senker_konst_text(s, wert), SPF_IR_TYP_TEXT);
}

static g32 senker_selbst_sicht(SPF_senker_t* s, g32 adr, SEM_datentyp_t* element, g64 anzahl);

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
        senker_emit_speichern(s, ziel, senker_konst_text(s, marke->wert), SPF_IR_TYP_TEXT);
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
    senker_selbst_bool(s, adr, dt, "konstant", sem_datentyp_ist_konst(typ));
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
        dekl != NULL && dekl->deklaration != NULL && dekl->deklaration->ist_fremd);
}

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

    if (eintrag.routine != NULL)
    {
        senker_selbst_name(s, adr, symbol, "name", eintrag.routine->name);
        senker_selbst_marken(s, adr, symbol, senker_selbst_dekl_marken(eintrag.routine->knoten));
        g32 daten = senker_selbst_art(s, art_adr, art, "Routine", &e);
        senker_selbst_signatur(s, daten, senker_selbst_voll(e->einzel_typ),
            eintrag.routine->datentyp, eintrag.routine->knoten);
        return;
    }

    SEM_datentyp_t* dt = eintrag.typ;
    senker_selbst_name(s, adr, symbol, "name", senker_selbst_typ_text(s, dt, false, 0));
    if (dt->art == SPF_DATENTYP_ART_VERTRAG)
    {
        senker_selbst_art(s, art_adr, art, "Vertrag", &e);
        return;
    }
    if (dt->art == SPF_DATENTYP_ART_SCHABLONE || dt->art == SPF_DATENTYP_ART_VARIANTE)
    {
        // Eine Ausprägung trägt die Marken ihrer Vorlage
        SEM_datentyp_t* vorlage = dt->generik_vorlage != NULL ? dt->generik_vorlage : dt;
        senker_selbst_marken(s, adr, symbol, senker_selbst_dekl_marken(vorlage->deklaration));
    }
    // Einheit, undurchsichtige und leere Schablonen belegen nichts
    g64 größe = dt->größe;
    if (größe <= 0 && dt->art != SPF_DATENTYP_ART_EINHEIT && dt->art != SPF_DATENTYP_ART_SCHABLONE &&
        dt->art != SPF_DATENTYP_ART_FELD)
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
        case SPF_DATENTYP_ART_EINHEIT: senker_selbst_art(s, art_adr, art, "Einheit", &e); break;
        case SPF_DATENTYP_ART_ZEIGER:
        {
            g32 daten = senker_selbst_art(s, art_adr, art, "Zeiger", &e);
            senker_selbst_verweis(s, daten, e->felder_schablone, "ziel", dt->zeiger.basis);
            senker_selbst_bool(s, daten, e->felder_schablone, "konstant", sem_datentyp_ist_konst(dt->zeiger.basis));
            senker_selbst_bool(s, daten, e->felder_schablone, "mehrfach", dt->zeiger.ist_mehrfach);
        } break;
        case SPF_DATENTYP_ART_FELD:
        {
            w32 ist_sicht = dt->feld.anzahl < 0;
            g32 daten = senker_selbst_art(s, art_adr, art, ist_sicht ? "Sicht" : "Feld", &e);
            senker_selbst_verweis(s, daten, e->felder_schablone, "element", dt->feld.basis);
            if (ist_sicht)
            {
                senker_selbst_bool(s, daten, e->felder_schablone, "konstant", sem_datentyp_ist_konst(dt->feld.basis));
            }
            else
            {
                senker_selbst_ganz(s, daten, e->felder_schablone, "länge", dt->feld.anzahl);
                senker_selbst_bool(s, daten, e->felder_schablone, "konstant", sem_datentyp_ist_konst(dt->feld.basis));
            }
        } break;
        case SPF_DATENTYP_ART_SCHABLONE:
        {
            g32 daten = senker_selbst_art(s, art_adr, art, "Schablone", &e);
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
    SPF_senker_t* s, SEM_datentyp_t* beliebig_dt, g32 daten_zgr, g32 symbol_adr, w32 veränderlich)
{
    g32 adr = senker_emit_alloka(s, beliebig_dt->größe);
    senker_emit_speichern(s, senker_selbst_feld(s, adr, beliebig_dt, "daten", NULL), daten_zgr, SPF_IR_TYP_ZEIGER);
    senker_emit_speichern(s, senker_selbst_feld(s, adr, beliebig_dt, "typ", NULL), symbol_adr, SPF_IR_TYP_ZEIGER);
    // Der Platz kann aus einem früheren Schleifendurchlauf belegt sein: immer schreiben
    senker_emit_speichern(s, senker_selbst_feld(s, adr, beliebig_dt, "veränderlich", NULL),
        senker_konst_bool(s, veränderlich), SPF_IR_TYP_BOOL);
    return adr;
}

// Der vollständige Typ `Beliebig`; vermerkt die Verwendung
static SEM_datentyp_t*
senker_selbst_beliebig_typ(SPF_senker_t* s, SEM_datentyp_t* dt, SPF_spanne_t spanne, const char* was)
{
    SEM_datentyp_t* voll = senker_selbst_voll(sem_datentyp_ohne_konst(s->speicher, dt));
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
    return senker_selbst_beliebig_füllen(s, dt, daten_zgr, symbol, !sem_datentyp_ist_konst(basis_dt));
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
        SPF_ir_vtable_t* vt = spf_ir_vtable_suchen(s->modul, senker_vtable_name(s->speicher, imp->ziel_typ, vertrag));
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
        senker_emit_laden(s, symbol_platz, SPF_IR_TYP_ZEIGER), !sem_datentyp_ist_konst(dyn_dt));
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
    return r;
}

// `__init` ruft `__selbst_init` als Erstes auf: schon eine globale Variable kann eine Tabelle lesen
static void
senker_selbst_in_init(SPF_senker_t* s)
{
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
        senker_selbst_in_init(s);
    }
    else
    {
        init = bis_sf_element(&s->modul->routinen, (n64)s->selbst_init_id);
        SPF_ir_block_t* block = bis_sf_element(&init->blöcke, 0);
        bis_sf_entfernen_ende(&block->anweisungen); // die Rückgabe folgt unten neu
        block->abgeschlossen = false;
    }

    // Füllen kann weitere Symbole anfordern (Feldtypen usw.); die Schleife erfasst sie mit
    while (s->selbst_gefüllt < bis_sf_anzahl(&s->selbst))
    {
        SPF_senker_selbst_t eintrag = *(SPF_senker_selbst_t*)bis_sf_element(&s->selbst, s->selbst_gefüllt);
        char name[48];
        snprintf(name, sizeof(name), "__selbst_%llu", (unsigned long long)s->selbst_gefüllt);
        s->selbst_gefüllt += 1;
        SPF_ir_routine_t* füller = senker_selbst_routine(s, name);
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
