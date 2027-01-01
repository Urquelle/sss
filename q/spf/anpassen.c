// `#anpassen { … }` zwischen Signatur und Rumpf einer generischen Routine (k/polymorphism.md 2.9).
//
// Der Block läuft vor jeder Ausprägung auf der VM, als Teilprogramm wie ein abhängiges `#wenn` (bedingt.c). Dafür wird
// er der Rumpf einer eigenen generischen Routine mit denselben Parametern: `T` ist darin ein Typ wie sonst auch. Der
// Parser hat `T = X.` schon in `__neu/T = __Setze_T(X).` umgeschrieben. Heraus kommen eine Meldung (leer: angenommen)
// und je Parameter ein Wert oder ein `*Selbst/Symbol`. Dessen Typ gehört dem Teilprogramm; im Hauptprogramm wird
// derselbe anhand seiner Deklaration gesucht.

typedef struct SEM_anpassung_ergebnis_t
{
    BIS_text_t grund; // leer: angenommen
    SEM_datentyp_t** typen;
    g64* konst;
    w32 zu_tief; // der Block ruft sich selbst auf; die übrigen Felder sind leer
} SEM_anpassung_ergebnis_t;

// --- Das Teilprogramm ---------------------------------------------------------------------------

static BIS_text_t
anpassen_anfügen(BIS_speicher_t* speicher, BIS_text_t text, const char* format, BIS_text_t name, BIS_text_t zweiter)
{
    const char* n1 = name.daten != NULL ? name.daten : "";
    const char* n2 = zweiter.daten != NULL ? zweiter.daten : "";
    int n = snprintf(NULL, 0, format, (int)name.größe, n1, (int)zweiter.größe, n2);
    char* puffer = speicher->Anfordern(speicher, (g64)n + 1);
    snprintf(puffer, (size_t)n + 1, format, (int)name.größe, n1, (int)zweiter.größe, n2);
    return sem_texte_verbinden(speicher, text, bis_text(puffer));
}

// Ist das Symbol ein Typ oder ein Wert, den ein `?`-Parameter aufnehmen kann?
static w32
anpassen_ist_parameter(const SEM_symbol_t* symbol)
{
    return Datentyp_Gültig(symbol->datentyp) &&
        (symbol->art == SYM_DATENTYP || (symbol->hat_konst_wert && symbol->art == SYM_KONSTANTE &&
            (symbol->datentyp->art == SPF_DATENTYP_ART_BOOL ||
                (symbol->datentyp->art == SPF_DATENTYP_ART_GANZE_ZAHL && symbol->datentyp->größe <= 8))));
}

// Der Rahmen um den Block. `bindungen`: die Parameter der Routine und eines umgebenden `impl[T]`
static BIS_text_t
anpassen_rahmen(
    BIS_speicher_t* sp, SEM_zone_t* bindungen, BIS_Feld(SYN_generik_param_t*) gparams, BIS_text_t* aufruf)
{
    BIS_text_t leer = bis_text("");
    BIS_text_t felder = leer;
    BIS_text_t setzer = leer;
    BIS_text_t anfang = leer;
    BIS_text_t parameter = leer;
    BIS_text_t argumente = leer;
    for (g32 i = 0; i < bis_feld_anzahl(bindungen->symbole); ++i)
    {
        const SEM_symbol_t* symbol = spf_sem_zone_symbol(bindungen, i);
        if (!anpassen_ist_parameter(symbol))
        {
            continue;
        }
        BIS_text_t typ = symbol->art == SYM_DATENTYP ? leer : sem_typ_kurzname(sp, symbol->datentyp);
        parameter = anpassen_anfügen(sp, parameter, typ.größe == 0 ? "?%.*s | typ; " : "?%.*s | %.*s; ", symbol->name, typ);
        argumente = anpassen_anfügen(sp, argumente, "%.*s; ", symbol->name, leer);
    }
    for (g32 i = 0; i < bis_feld_anzahl(gparams); ++i)
    {
        const SYN_generik_param_t* gp = bis_feld_zgr_element(gparams, i);
        if (!gp->ist_konst)
        {
            felder = anpassen_anfügen(sp, felder, "%.*s | *__Selbst/Symbol. ", gp->name, leer);
            anfang = anpassen_anfügen(sp, anfang, "/%.*s = __Selbst/Info(%.*s); ", gp->name, gp->name);
            setzer = anpassen_anfügen(sp, setzer,
                "__Setze_%.*s || (?T | typ) -> *__Selbst/Symbol { ergo __Selbst/Info(T). }\n", gp->name, leer);
            setzer = anpassen_anfügen(sp, setzer,
                "__Setze_%.*s || (s | *__Selbst/Symbol) -> *__Selbst/Symbol { ergo s. }\n", gp->name, leer);
            continue;
        }
        SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(bindungen, gp->name, false);
        BIS_text_t typ = sem_typ_kurzname(sp, symbol->datentyp);
        felder = anpassen_anfügen(sp, felder, "%.*s | %.*s. ", gp->name, typ);
        anfang = anpassen_anfügen(sp, anfang, "/%.*s = %.*s; ", gp->name, gp->name);
        setzer = anpassen_anfügen(sp, setzer, "__Setze_%.*s || (n | %.*s)", gp->name, typ);
        setzer = anpassen_anfügen(sp, setzer, " -> %.*s { ergo n. }\n", typ, leer);
    }
    // Hinter dem letzten Feld eines Werts darf kein Strichpunkt stehen
    anfang = (BIS_text_t){ .daten = anfang.daten, .größe = anfang.größe - 2, .länge = anfang.länge - 2 };

    BIS_text_t erg = bis_text("__Selbst || #import \"std/selbst.sss\".\n__Neu || schablone { ");
    erg = sem_texte_verbinden(sp, erg, felder);
    erg = sem_texte_verbinden(sp, erg, bis_text("}\n__Ergebnis || schablone { meldung | Text. neu | __Neu. }\n"));
    erg = sem_texte_verbinden(sp, erg, setzer);
    erg = sem_texte_verbinden(sp, erg, bis_text("__Block || ("));
    erg = sem_texte_verbinden(sp, erg, parameter);
    erg = sem_texte_verbinden(sp, erg, bis_text("__neu | *__Neu) -> Text { ergo »«. }\n__Anpassen || ("));
    erg = sem_texte_verbinden(sp, erg, parameter);
    erg = sem_texte_verbinden(sp, erg, bis_text("__start | G32) -> __Ergebnis\n{\n    __neu | __Neu = { "));
    erg = sem_texte_verbinden(sp, erg, anfang);
    erg = sem_texte_verbinden(sp, erg, bis_text(" }.\n    __meldung |= __Block("));
    erg = sem_texte_verbinden(sp, erg, argumente);
    erg = sem_texte_verbinden(sp, erg, bis_text(
        "&__neu).\n    ergo { /meldung = __meldung; /neu = __neu }.\n}\n"));

    *aufruf = sem_texte_verbinden(sp, bis_text("__Anpassen("), argumente);
    *aufruf = sem_texte_verbinden(sp, *aufruf, bis_text("0)"));
    return erg;
}

static SPF_syntax_t*
anpassen_syntax(SPF_schöpfer_t* schöpfer, BIS_text_t text)
{
    BIS_text_t quelle = bis_text(SPF_QUELLE_ANPASSEN);
    SPF_lexer_t* lexer = spf_lexer(schöpfer->pspeicher, quelle, text);
    return spf_syntax(schöpfer, quelle, spf_lexer_starten(schöpfer, lexer, 0));
}

// Legt Rahmen und Block an das Ende des Teilprogramms
static void
anpassen_deklarationen_einlesen(BED_t* b, BIS_Feld(SYN_knoten_t*)* anweisungen)
{
    BIS_speicher_t* sp = b->speicher;
    SPF_syntax_t* syntax = anpassen_syntax(b->schöpfer, b->anpassung->rahmen);
    while (!spf_syn_dateiende(syntax))
    {
        spf_syn_element_einlesen(sp, syntax, anweisungen, true);
    }
    for (g32 i = bis_feld_anzahl(*anweisungen) - 1; i >= 0; --i)
    {
        SYN_knoten_t* anweisung = bis_feld_zgr_element(*anweisungen, i);
        SYN_knoten_t* dekl = bed_deklaration(anweisung);
        if (dekl == NULL || dekl->art != AST_KNOTEN_DEKLARATION_ROUTINE ||
            !bed_deklariert(anweisung, bis_text("__Block")))
        {
            continue;
        }
        // Das Ende des Blocks nimmt an: das `ergo »«.` aus dem Rahmen kommt dahinter
        SYN_ausdruck_t* routine = dekl->deklaration->routine.ausdruck->ausdruck;
        SYN_knoten_t* block = syn_knoten_klonen(sp, b->anpassung->block);
        bis_feld_zgr_hinzufügen(sp, &block->anweisung->block.anweisungen,
            bis_feld_zgr_element(routine->routine.rumpf->anweisung->block.anweisungen, 0));
        routine->routine.rumpf = block;
        break;
    }
}

// --- Das Ergebnis übernehmen --------------------------------------------------------------------

// Gehört die Zone zum Teilprogramm oder zu einem Modul, das nur dieses geladen hat?
static w32
anpassen_zone_ist_eigene(const SPF_teilprogramm_t* t, const SEM_zone_t* zone)
{
    if (sem_selbst_liegt_in(zone, t->semantik->global))
    {
        return true;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&t->module->module); ++i)
    {
        const SPF_modul_t* m = bis_sf_element(&t->module->module, i);
        if (m->zone != NULL && sem_selbst_liegt_in(zone, m->zone))
        {
            return true;
        }
    }
    for (const SEM_t* s = t->semantik->typgeber; t->mit_typgebern && s != NULL; s = s->typgeber)
    {
        if (sem_selbst_liegt_in(zone, s->global))
        {
            return true;
        }
    }
    return false;
}

static SEM_datentyp_t* anpassen_typ_übernehmen(SEM_t* semantik, const SPF_teilprogramm_t* t, SEM_datentyp_t* dt);

// Dateiebene, die im Hauptprogramm dem Modul mit dieser Kennung entspricht; NULL: nur das Teilprogramm lädt es
static SEM_zone_t*
anpassen_modul_suchen(const SPF_teilprogramm_t* t, BIS_text_t kennung)
{
    if (bis_text_ist_gleich(spf_sem_zone_modulkennung(t->haupt->global), kennung))
    {
        return t->haupt->global;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&t->haupt_module->module); ++i)
    {
        const SPF_modul_t* m = bis_sf_element(&t->haupt_module->module, i);
        if (m->zone != NULL && bis_text_ist_gleich(m->zone->modulkennung, kennung))
        {
            return m->zone;
        }
    }
    // Der Aufrufer und die Importeure stehen nicht unter den Modulen, solange sie selbst noch entstehen
    const SEM_t* wurzeln[] = { t->haupt, t->aufrufer };
    for (g32 i = 0; i < 2; ++i)
    {
        for (const SEM_t* s = wurzeln[i]; s != NULL; s = s->typgeber)
        {
            if (bis_text_ist_gleich(spf_sem_zone_modulkennung(s->global), kennung))
            {
                return s->global;
            }
        }
    }
    return NULL;
}

// Eine Deklaration des Teilprogramms: dieselbe Stelle im Quelltext des Hauptprogramms
static SEM_datentyp_t*
anpassen_deklaration_suchen(SEM_t* semantik, const SPF_teilprogramm_t* t, SEM_datentyp_t* dt)
{
    const SEM_zone_t* zone = dt->modul_zone != NULL ? dt->modul_zone : dt->symbol != NULL ? dt->symbol->zone : NULL;
    if (zone == NULL || dt->deklaration == NULL || dt->symbol == NULL || !anpassen_zone_ist_eigene(t, zone))
    {
        return dt; // eingebaut, oder aus dem Hauptprogramm hineingereicht
    }
    SEM_zone_t* modul = anpassen_modul_suchen(t, spf_sem_zone_modulkennung(zone));
    if (modul == NULL)
    {
        return NULL;
    }
    SEM_zone_t* vorher = semantik->zone;
    semantik->zone = modul;
    SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(modul, dt->symbol->name, false) != NULL
        ? sem_bezeichner_analysieren(semantik->schöpfer->pspeicher, semantik, dt->symbol->name) : NULL;
    semantik->zone = vorher;
    return symbol != NULL && symbol->art == SYM_DATENTYP && symbol->datentyp != NULL &&
        sem_gleiche_deklaration(symbol->datentyp, dt) ? symbol->datentyp : NULL;
}

static w32
anpassen_typen_übernehmen(
    SEM_t* semantik, const SPF_teilprogramm_t* t, BIS_Feld(SEM_datentyp_t*) typen, BIS_Feld(SEM_datentyp_t*)* neu)
{
    BIS_speicher_t* sp = semantik->schöpfer->pspeicher;
    *neu = bis_feld_zgr(sp, sizeof(SEM_datentyp_t*));
    for (g32 i = 0; i < bis_feld_anzahl(typen); ++i)
    {
        SEM_datentyp_t* dt = anpassen_typ_übernehmen(semantik, t, *(SEM_datentyp_t**)bis_feld_zgr_element(typen, i));
        if (dt == NULL)
        {
            return false;
        }
        bis_feld_zgr_hinzufügen(sp, neu, &dt);
    }
    return true;
}

// Der Typ `dt` des Teilprogramms im Hauptprogramm; NULL, wenn es ihn dort nicht gibt
static SEM_datentyp_t*
anpassen_typ_übernehmen(SEM_t* semantik, const SPF_teilprogramm_t* t, SEM_datentyp_t* dt)
{
    BIS_speicher_t* sp = semantik->schöpfer->pspeicher;
    if (dt == NULL)
    {
        return NULL;
    }
    if (dt->generik_vorlage != NULL)
    {
        SEM_datentyp_t* vorlage = anpassen_deklaration_suchen(semantik, t, dt->generik_vorlage);
        BIS_Feld(SEM_datentyp_t*) typen;
        if (vorlage == NULL || !anpassen_typen_übernehmen(semantik, t, dt->generik_typ_args, &typen))
        {
            return NULL;
        }
        g32 anzahl = bis_feld_anzahl(typen);
        w32 gleich = vorlage == dt->generik_vorlage;
        SEM_datentyp_t** typ_args = sp->Anfordern(sp, (g64)(anzahl + 1) * (g64)sizeof(SEM_datentyp_t*));
        g64* konst_args = sp->Anfordern(sp, (g64)(anzahl + 1) * (g64)sizeof(g64));
        w32* ist_konst = sp->Anfordern(sp, (g64)(anzahl + 1) * (g64)sizeof(w32));
        BIS_Feld(SYN_generik_param_t*) gparams = vorlage->symbol->knoten->deklaration->generik_parameter;
        for (g32 i = 0; i < anzahl; ++i)
        {
            typ_args[i] = *(SEM_datentyp_t**)bis_feld_zgr_element(typen, i);
            konst_args[i] = *(g64*)bis_feld_zgr_element(dt->generik_konst_args, i);
            ist_konst[i] = ((SYN_generik_param_t*)bis_feld_zgr_element(gparams, i))->ist_konst;
            gleich = gleich && typ_args[i] == *(SEM_datentyp_t**)bis_feld_zgr_element(dt->generik_typ_args, i);
        }
        return gleich ? dt : sem_generik_typ_ausprägen(sp, semantik, vorlage->symbol, typ_args, konst_args, ist_konst,
            false, false, t->spanne);
    }
    switch (dt->art)
    {
        case SPF_DATENTYP_ART_ZEIGER:
        {
            SEM_datentyp_t* basis = anpassen_typ_übernehmen(semantik, t, dt->zeiger.basis);
            return basis == NULL || basis == dt->zeiger.basis ? (basis != NULL ? dt : NULL)
                : dt->zeiger.ist_mehrfach ? sem_datentyp_mehrfach_zeiger(sp, basis) : sem_datentyp_zeiger(sp, basis);
        }
        case SPF_DATENTYP_ART_FELD:
        {
            SEM_datentyp_t* basis = anpassen_typ_übernehmen(semantik, t, dt->feld.basis);
            if (basis == NULL || basis == dt->feld.basis)
            {
                return basis != NULL ? dt : NULL;
            }
            SEM_datentyp_t* erg = sp->Anfordern(sp, sizeof(SEM_datentyp_t));
            *erg = *dt; // Länge und Größe hängen nicht daran, welches Programm das Element deklariert
            erg->feld.basis = basis;
            return erg;
        }
        case SPF_DATENTYP_ART_DYN:
        {
            SEM_datentyp_t* vertrag = anpassen_typ_übernehmen(semantik, t, dt->dyn.vertrag);
            return vertrag == NULL || vertrag == dt->dyn.vertrag ? (vertrag != NULL ? dt : NULL)
                : sem_datentyp_dyn(sp, vertrag);
        }
        case SPF_DATENTYP_ART_ROUTINE:
        {
            BIS_Feld(SEM_datentyp_t*) parameter;
            BIS_Feld(SEM_datentyp_t*) rückgaben;
            SEM_datentyp_t* rückgabe = dt->routine.rückgabe != NULL
                ? anpassen_typ_übernehmen(semantik, t, dt->routine.rückgabe) : NULL;
            if ((rückgabe == NULL && dt->routine.rückgabe != NULL) ||
                !anpassen_typen_übernehmen(semantik, t, dt->routine.parameter, &parameter) ||
                !anpassen_typen_übernehmen(semantik, t, dt->routine.rückgaben, &rückgaben))
            {
                return NULL;
            }
            SEM_datentyp_t* erg = sp->Anfordern(sp, sizeof(SEM_datentyp_t));
            *erg = *dt;
            erg->routine.parameter = parameter;
            erg->routine.rückgaben = rückgaben;
            erg->routine.rückgabe = rückgabe;
            return erg;
        }
        case SPF_DATENTYP_ART_SCHABLONE:
        case SPF_DATENTYP_ART_VEREINIGUNG:
        case SPF_DATENTYP_ART_VARIANTE:
        case SPF_DATENTYP_ART_VERTRAG:
            return anpassen_deklaration_suchen(semantik, t, dt);
        case SPF_DATENTYP_ART_GENERIK_PARAM:
            return NULL; // Platzhalter aus der Beschreibung eines Vertrags
        default:
            return dt;
    }
}

// Fragt das Teilprogramm nach dem `impl` eines Typs, den es nicht selbst angelegt hat, antwortet das Hauptprogramm
static w32
sem_schranke_im_hauptprogramm(SEM_t* semantik, SEM_datentyp_t* typ, SEM_datentyp_t* vertrag)
{
    SPF_schöpfer_t* sch = semantik->schöpfer;
    const SPF_teilprogramm_t* t = sch != NULL && sch->module != NULL ? sch->module->teilprogramm : NULL;
    if (t == NULL)
    {
        return false;
    }
    sch->module = t->haupt_module;
    SEM_datentyp_t* v = anpassen_typ_übernehmen(t->haupt, t, vertrag);
    SEM_datentyp_t* z = v != NULL ? anpassen_typ_übernehmen(t->haupt, t, typ) : NULL;
    w32 erg = z != NULL && sem_schranke_erfüllt(sch->pspeicher, t->haupt, z, v);
    sch->module = t->module;
    return erg;
}

// --- Ausführen ----------------------------------------------------------------------------------

#define ANPASSEN_ZU_TIEF "Dieses '#anpassen' ruft sich selbst auf.%.*s"

static void
anpassen_melden(SEM_t* semantik, SPF_spanne_t spanne, const char* format, BIS_text_t name)
{
    BIS_text_t text = anpassen_anfügen(
        semantik->schöpfer->pspeicher, bis_text(""), format, name, bis_text(""));
    spf_diagnostik_melden_fehler_generik(semantik->schöpfer->pspeicher, semantik->diagnostik, spanne, text);
}

static w32
anpassen_enthält(BIS_text_t text, BIS_text_t gesucht)
{
    for (g64 i = 0; i + gesucht.größe <= text.größe; ++i)
    {
        if (memcmp(text.daten + i, gesucht.daten, (size_t)gesucht.größe) == 0)
        {
            return true;
        }
    }
    return false;
}

static w32
anpassen_ist_schon_gemeldet(const SPF_diagnostik_t* diagnostik, const SPF_meldung_t* m)
{
    for (g32 i = 0; i < bis_feld_anzahl(diagnostik->meldungen); ++i)
    {
        const SPF_meldung_t* alt = bis_feld_zgr_element(diagnostik->meldungen, i);
        if (alt->fehler != NULL && alt->spanne.von.versatz == m->spanne.von.versatz &&
            alt->spanne.bis.versatz == m->spanne.bis.versatz &&
            bis_text_ist_gleich(spf_stelle_datei(&alt->spanne.von), spf_stelle_datei(&m->spanne.von)) &&
            bis_text_ist_gleich(alt->fehler->text, m->fehler->text))
        {
            return true;
        }
    }
    return false;
}

// Die Meldungen ab `vorher` kommen aus dem Lauf des Blocks. Jeder Aufruf führt ihn neu aus, gemeldet wird einmal; die
// Namen des Rahmens kommen in keiner vor
static void
anpassen_meldungen_glätten(SEM_t* semantik, g32 vorher, const SYN_ausdruck_t* routine)
{
    BIS_speicher_t* sp = semantik->schöpfer->pspeicher;
    BIS_feld_t* meldungen = &semantik->diagnostik->meldungen;
    BIS_Feld(SPF_meldung_t*) neue = bis_feld_zgr(sp, sizeof(SPF_meldung_t));
    for (g32 i = vorher; i < bis_feld_anzahl(*meldungen); ++i)
    {
        bis_feld_zgr_hinzufügen(sp, &neue, bis_feld_zgr_element(*meldungen, i));
    }
    bis_feld_kürzen(meldungen, vorher);
    for (g32 i = 0; i < bis_feld_anzahl(neue); ++i)
    {
        SPF_meldung_t* m = bis_feld_zgr_element(neue, i);
        if (m->fehler != NULL && anpassen_enthält(m->fehler->text, bis_text("__Setze_")))
        {
            m->fehler->text = bis_text("Hier steht ein Typ oder ein »*Symbol« aus »std/selbst.sss«: T = G64.");
        }
        for (g32 k = 0; m->fehler != NULL && m->fehler->kennung == SPF_FEHLER_KENNUNG_UNBEKANNTER_BEZEICHNER &&
            k < bis_feld_anzahl(routine->routine.parameter); ++k)
        {
            const SYN_knoten_t* p = bis_feld_zgr_element(routine->routine.parameter, k);
            BIS_text_t name = ((SYN_knoten_t*)bis_feld_zgr_element(p->deklaration->namen, 0))->ausdruck->bezeichner.wert;
            if (anpassen_enthält(m->fehler->text, anpassen_anfügen(sp, bis_text(""), "'%.*s'%.*s", name, bis_text(""))))
            {
                m->fehler->text = anpassen_anfügen(sp, bis_text(""),
                    "»%.*s« hat hier noch keinen Wert: '#anpassen' läuft beim Erstellen und kennt nur die "
                    "'?'-Parameter.%.*s", name, bis_text(""));
                break;
            }
        }
        if (m->fehler == NULL || !anpassen_ist_schon_gemeldet(semantik->diagnostik, m))
        {
            bis_feld_zgr_hinzufügen(sp, meldungen, m);
        }
    }
}

// Ein Ergebnis, das in jedem Teilprogramm gilt: ruft der Block Methoden, deren Rumpf wieder ein `#anpassen` braucht,
// liefe er sonst mit jeder Stufe doppelt so oft. Die Tabelle teilen sich die Teilprogramme mit den Werten von `#wenn`
typedef struct SEM_anpassung_gemerkt_t
{
    BIS_text_t grund;
    g64* konst;
    SEM_datentyp_t** eingebaut;
    g32* parameter; // sonst der Typ, mit dem dieser `?`-Parameter gerufen wurde
} SEM_anpassung_gemerkt_t;

static SEM_datentyp_t*
anpassen_gebundener_typ(SEM_zone_t* bindungen, BIS_Feld(SYN_generik_param_t*) gparams, g32 i)
{
    const SYN_generik_param_t* gp = bis_feld_zgr_element(gparams, i);
    return gp->ist_konst ? NULL : spf_sem_zone_symbol_suchen(bindungen, gp->name, false)->datentyp;
}

static void
anpassen_ergebnis_merken(BED_t* b, BIS_text_t schlüssel, const SEM_anpassung_ergebnis_t* erg, SEM_zone_t* bindungen,
    BIS_Feld(SYN_generik_param_t*) gparams)
{
    BIS_speicher_t* sp = b->speicher;
    BIS_tabelle_t* werte = b->schöpfer->module->geber_werte;
    if (schlüssel.größe == 0 || werte == NULL)
    {
        return;
    }
    g32 anzahl = bis_feld_anzahl(gparams);
    SEM_anpassung_gemerkt_t* neu = sp->Anfordern(sp, sizeof(SEM_anpassung_gemerkt_t));
    *neu = (SEM_anpassung_gemerkt_t){ .grund = erg->grund, .konst = erg->konst,
        .eingebaut = sp->Anfordern(sp, (g64)(anzahl + 1) * (g64)sizeof(SEM_datentyp_t*)),
        .parameter = sp->Anfordern(sp, (g64)(anzahl + 1) * (g64)sizeof(g32)) };
    for (g32 i = 0; i < anzahl && erg->grund.größe == 0; ++i)
    {
        SEM_datentyp_t* typ = erg->typen[i];
        neu->eingebaut[i] = typ->art == SPF_DATENTYP_ART_GANZE_ZAHL || typ->art == SPF_DATENTYP_ART_DEZIMAL_ZAHL ||
            typ->art == SPF_DATENTYP_ART_BOOL ? typ : NULL;
        neu->parameter[i] = 0;
        while (neu->eingebaut[i] == NULL && neu->parameter[i] < anzahl &&
            anpassen_gebundener_typ(bindungen, gparams, neu->parameter[i]) != typ)
        {
            neu->parameter[i] += 1;
        }
        if (neu->parameter[i] == anzahl)
        {
            return; // ein anderer Typ gehört dem Programm, das ihn gewählt hat
        }
    }
    bis_tabelle_setzen(sp, werte, schlüssel, neu);
}

static SEM_anpassung_ergebnis_t*
anpassen_gemerktes_ergebnis(
    BED_t* b, BIS_text_t schlüssel, SEM_zone_t* bindungen, BIS_Feld(SYN_generik_param_t*) gparams)
{
    BIS_speicher_t* sp = b->speicher;
    BIS_tabelle_t* werte = b->schöpfer->module->geber_werte;
    const SEM_anpassung_gemerkt_t* alt =
        schlüssel.größe > 0 && werte != NULL ? bis_tabelle_suchen(werte, schlüssel) : NULL;
    if (alt == NULL)
    {
        return NULL;
    }
    g32 anzahl = bis_feld_anzahl(gparams);
    SEM_anpassung_ergebnis_t* erg = sp->Anfordern(sp, sizeof(SEM_anpassung_ergebnis_t));
    *erg = (SEM_anpassung_ergebnis_t){ .grund = alt->grund, .konst = alt->konst,
        .typen = sp->Anfordern(sp, (g64)(anzahl + 1) * (g64)sizeof(SEM_datentyp_t*)) };
    for (g32 i = 0; i < anzahl && erg->grund.größe == 0; ++i)
    {
        erg->typen[i] = alt->eingebaut[i] != NULL
            ? alt->eingebaut[i] : anpassen_gebundener_typ(bindungen, gparams, alt->parameter[i]);
    }
    return erg;
}

// Liest das Ergebnis des Blocks aus `ziel`; NULL nach einer Meldung
static SEM_anpassung_ergebnis_t*
anpassen_ergebnis_lesen(
    SEM_t* semantik, const SPF_teilprogramm_t* teil, const SYN_knoten_t* ziel, SEM_zone_t* bindungen,
    BIS_Feld(SYN_generik_param_t*) gparams, SPF_spanne_t spanne)
{
    BIS_speicher_t* sp = semantik->schöpfer->pspeicher;
    // Die Konstanten stehen in der Reihenfolge der Felder von `__Ergebnis`
    g32 anzahl = bis_feld_anzahl(gparams);
    SEM_anpassung_ergebnis_t* erg = sp->Anfordern(sp, sizeof(SEM_anpassung_ergebnis_t));
    erg->grund = ziel->konstanten[0].text;
    erg->typen = sp->Anfordern(sp, (g64)(anzahl + 1) * (g64)sizeof(SEM_datentyp_t*));
    erg->konst = sp->Anfordern(sp, (g64)(anzahl + 1) * (g64)sizeof(g64));
    for (g32 i = 0; i < anzahl && erg->grund.größe == 0; ++i)
    {
        const SYN_generik_param_t* gp = bis_feld_zgr_element(gparams, i);
        g64 wert = ziel->konstanten[i + 1].ganz;
        erg->konst[i] = wert;
        erg->typen[i] = semantik->typen.n64;
        if (gp->ist_konst)
        {
            SEM_datentyp_t* kdt = spf_sem_zone_symbol_suchen(bindungen, gp->name, false)->datentyp;
            if (kdt->größe < 8 && kdt->art == SPF_DATENTYP_ART_GANZE_ZAHL && !sem_datentyp_ist_vorzeichenlos(kdt))
            {
                g32 frei = 64 - (g32)kdt->größe * 8;
                erg->konst[i] = (g64)((n64)wert << frei) >> frei;
            }
            continue;
        }
        SEM_datentyp_t* gewählt = (SEM_datentyp_t*)(uintptr_t)wert;
        if (gewählt == NULL || gewählt->art == SPF_DATENTYP_ART_VERTRAG ||
            gewählt->art == SPF_DATENTYP_ART_GENERIK_PARAM)
        {
            anpassen_melden(semantik, spanne,
                "'#anpassen' setzt »%.*s« auf etwas, das kein Typ ist (eine Routine, ein Vertrag oder ein Modul).",
                gp->name);
            return NULL;
        }
        erg->typen[i] = anpassen_typ_übernehmen(semantik, teil, gewählt);
        if (!Datentyp_Gültig(erg->typen[i]))
        {
            anpassen_melden(semantik, spanne,
                "'#anpassen' setzt »%.*s« auf einen Typ, den es nur in einer Routine oder nur zur Erstellungszeit gibt.",
                gp->name);
            return NULL;
        }
    }
    return erg;
}

// `semantik->zone` ist die Zone der gebundenen Parameter. NULL: gemeldet
static SEM_anpassung_ergebnis_t*
anpassen_ausführen(SEM_t* semantik, const SYN_ausdruck_t* routine, BIS_Feld(SYN_generik_param_t*) gparams)
{
    SPF_schöpfer_t* sch = semantik->schöpfer;
    SYN_knoten_t* block = routine->routine.anpassen;
    if (semantik->bedingt_tiefe >= 8)
    {
        for (SEM_t* s = semantik; s != NULL; s = s->haupt)
        {
            s->anpassung_zu_tief = true;
        }
        return NULL;
    }
    BIS_speicher_t* sp = sch->pspeicher;

    SYN_asb_t* asb = NULL;
    SEM_zone_t* modul = NULL;
    sem_selbst_modul_zu_datei(semantik, &block->spanne.von, semantik->zone, &asb, &modul);
    SEM_t sicht = *semantik;
    sicht.asb = asb;
    sicht.global = modul;
    bed_sicht_des_moduls(semantik, &sicht);

    SPF_auflösung_t auflösung = {0};
    bis_sf_init(&auflösung.konstanten);
    bis_sf_init(&auflösung.bedingte);
    bis_sf_init(&auflösung.importe);
    BED_anpassung_t anpassung = { .block = block };
    BED_t b = { .schöpfer = sch, .speicher = sp, .semantik = &sicht, .auflösung = &auflösung, .anpassung = &anpassung,
        .aufrufer = semantik };
    bis_sf_init(&b.benutzt);

    BED_namen_t namen = {0};
    bis_sf_init(&namen);
    bed_lokale_vermerken(&b, block);
    bed_namen_sammeln(&b, &namen, block->herkunft, block->glied_anfang, block->glied_ende, true);

    SEM_zone_t* bindungen = spf_sem_zone(sp, bis_text("anpassen"), NULL);
    BED_texte_t lokale = {0};
    bis_sf_init(&lokale);
    if (!bed_parameter_binden(semantik, modul, bindungen, &namen, block, &lokale))
    {
        return NULL;
    }
    b.aufrufer = bed_aufrufer_wählen(&b, semantik, bindungen);
    BIS_text_t schlüssel = sem_texte_verbinden(sp, bis_text("<anpassen>"), bed_geber_schlüssel(&b, NULL, bindungen));
    schlüssel = schlüssel.größe > bis_text("<anpassen>").größe ? schlüssel : bis_text("");
    SEM_anpassung_ergebnis_t* bekannt = anpassen_gemerktes_ergebnis(&b, schlüssel, bindungen, gparams);
    if (bekannt != NULL)
    {
        return bekannt;
    }
    sem_selbst_verträge_im_baum(sp, semantik, asb, modul);

    BED_abschluss_t a = {0};
    bed_abschluss_ohne_lokale(&b, &a, &namen, &lokale, block);
    BIS_text_t aufruf;
    anpassung.rahmen = anpassen_rahmen(sp, bindungen, gparams, &aufruf);
    SYN_knoten_t* ziel = syn_ausdruck_ausführen(
        sp, block->spanne, spf_syn_ausdruck_einlesen(sp, anpassen_syntax(sch, aufruf)));

    SPF_auflösung_eintrag_t selbst = { .knoten = block };
    if (bed_abschluss_bilden(&b, &a, &selbst, NULL) != BED_OK ||
        bed_teilprogramm_ausführen(&b, &a, &selbst, NULL, ziel, NULL, bindungen) != BED_OK)
    {
        semantik->anpassung_zu_tief = sicht.anpassung_zu_tief;
        return NULL;
    }

    SEM_anpassung_ergebnis_t* erg = anpassen_ergebnis_lesen(semantik, anpassung.teil, ziel, bindungen, gparams, block->spanne);
    bed_vorratsstand_zurückgeben(anpassung.teil->module); // die Typen sind übernommen
    if (erg == NULL)
    {
        return NULL;
    }
    anpassen_ergebnis_merken(&b, schlüssel, erg, bindungen, gparams);
    return erg;
}

// Meldet dem Language-Server, was die Namen im Block meinen, auch wenn niemand die Routine ruft. `zone`: die der
// Definitionsprüfung, mit den Parametern
static void
anpassen_verweise_melden(SEM_t* semantik, SEM_zone_t* zone, SYN_knoten_t* block)
{
    if (block == NULL || semantik->verzeichnis == NULL)
    {
        return;
    }
    const SPF_syntax_t* datei = block->herkunft;
    bed_lokale_im_knoten(datei, block);
    for (g32 i = block->glied_anfang; i < block->glied_ende; ++i)
    {
        const SPF_glied_t* g = bed_glied(datei, i);
        g32 davor = bed_glied(datei, i - 1)->art;
        w32 ist_argumentname = (davor == SPF_GLIED_RKLAMMER_AUF || davor == SPF_GLIED_STRICHPUNKT) &&
            bed_glied(datei, i + 1)->art == SPF_GLIED_ZUWEISUNG;
        if (g->art == SPF_GLIED_BEZEICHNER && davor != SPF_GLIED_PISA && !ist_argumentname &&
            !bed_ist_lokal(datei, i, block->glied_anfang))
        {
            sem_verweis(semantik, g->spanne, spf_sem_zone_symbol_suchen(zone, g->text, true));
        }
    }
}

static w32
anpassen_ist_offen(SEM_t* semantik, SEM_datentyp_t** typen, const w32* ist_konst, g32 anzahl)
{
    for (g32 i = 0; i < anzahl; ++i)
    {
        if (ist_konst != NULL && ist_konst[i]
            ? semantik->in_definitionsprüfung > 0
            : sem_enthält_generik_param(typen[i], 0) || sem_enthält_vorläufige_closure(typen[i], 0))
        {
            return true;
        }
    }
    return false;
}

static SEM_anpassung_e
sem_anpassen(
    SEM_t* semantik, SEM_symbol_t* vorlage, SEM_datentyp_t** typen, g64* konst, w32* ist_konst, g32 anzahl)
{
    SYN_knoten_t* dekl = vorlage->knoten;
    SYN_knoten_t* knoten = dekl->art == AST_KNOTEN_DEKLARATION_ROUTINE ? dekl->deklaration->routine.ausdruck : NULL;
    if (knoten == NULL || knoten->ausdruck == NULL || knoten->ausdruck->routine.anpassen == NULL)
    {
        return SEM_ANPASSUNG_GILT;
    }
    sem_generik_arten_klären(semantik, vorlage, dekl->deklaration->generik_parameter);
    // In einer Definitionsprüfung steht der Typ noch nicht fest: Erst die Ausprägung prüft den Aufrufer
    const SEM_impl_eintrag_t* impl = vorlage->methoden_impl;
    if (anpassen_ist_offen(semantik, typen, ist_konst, anzahl) ||
        (impl != NULL && sem_enthält_generik_param(impl->ziel_typ, 0)))
    {
        semantik->unentschieden = true;
        return SEM_ANPASSUNG_GILT;
    }

    BIS_speicher_t* sp = semantik->schöpfer->pspeicher;
    BIS_text_t schlüssel = sem_ausprägung_schlüssel(sp, vorlage, typen, konst, ist_konst, anzahl);
    if (semantik->anpassungen == NULL)
    {
        semantik->anpassungen = bis_tabelle_erstellen(sp);
        bis_tabelle_init(sp, semantik->anpassungen, 16);
    }
    SEM_anpassung_ergebnis_t* erg = bis_tabelle_suchen(semantik->anpassungen, schlüssel);
    if (erg == NULL)
    {
        if (semantik->anpassung_zu_tief)
        {
            return SEM_ANPASSUNG_FEHLER; // schon gemeldet; sonst ginge jeder weitere Aufruf wieder bis zur Grenze
        }
        BIS_Feld(SYN_generik_param_t*) gparams = dekl->deklaration->generik_parameter;
        SEM_zone_t* vorher_zone = semantik->zone;
        SEM_zone_t* vorher_global = semantik->global;
        SYN_knoten_t* vorher_wenn = semantik->bedingt_wenn;
        g32 vorher_prüfung = semantik->in_definitionsprüfung;
        if (vorlage->zone != NULL && vorlage->zone->über != NULL)
        {
            semantik->global = vorlage->zone->über;
        }
        SEM_zone_t* zone = sem_generik_bindungs_zone_erstellen(sp, semantik, gparams, typen, konst, ist_konst, anzahl);
        semantik->global = vorher_global;
        semantik->zone = zone;
        semantik->bedingt_wenn = knoten->ausdruck->routine.anpassen;
        semantik->in_definitionsprüfung = 0; // die Argumente sind echt
        g32 gemeldet = bis_feld_anzahl(semantik->diagnostik->meldungen);
        erg = anpassen_ausführen(semantik, knoten->ausdruck, gparams);
        if (semantik->anpassung_zu_tief)
        {
            bis_feld_kürzen(&semantik->diagnostik->meldungen, gemeldet);
            anpassen_melden(semantik, semantik->bedingt_wenn->spanne, ANPASSEN_ZU_TIEF, bis_text(""));
            // Ein Teilprogramm ist damit gescheitert und läuft nicht weiter; im Hauptprogramm gilt es nur dieser
            // Ausprägung
            semantik->anpassung_zu_tief = semantik->haupt != NULL;
            erg = sp->Anfordern(sp, sizeof(SEM_anpassung_ergebnis_t));
            *erg = (SEM_anpassung_ergebnis_t){ .zu_tief = true };
            bis_tabelle_setzen(sp, semantik->anpassungen, schlüssel, erg);
        }
        anpassen_meldungen_glätten(semantik, gemeldet, knoten->ausdruck);
        semantik->in_definitionsprüfung = vorher_prüfung;
        semantik->bedingt_wenn = vorher_wenn;
        semantik->zone = vorher_zone;
        if (erg == NULL || erg->zu_tief)
        {
            return SEM_ANPASSUNG_FEHLER;
        }
        bis_tabelle_setzen(sp, semantik->anpassungen, schlüssel, erg);
    }
    if (erg->zu_tief)
    {
        // Noch einmal melden: Die erste Meldung kann aus einem verworfenen Versuch stammen
        g32 gemeldet = bis_feld_anzahl(semantik->diagnostik->meldungen);
        anpassen_melden(semantik, knoten->ausdruck->routine.anpassen->spanne, ANPASSEN_ZU_TIEF, bis_text(""));
        anpassen_meldungen_glätten(semantik, gemeldet, knoten->ausdruck);
        return SEM_ANPASSUNG_FEHLER;
    }
    if (erg->grund.größe > 0)
    {
        semantik->anpassung_grund = erg->grund;
        return SEM_ANPASSUNG_ABGELEHNT;
    }
    memcpy(typen, erg->typen, (size_t)anzahl * sizeof(SEM_datentyp_t*));
    memcpy(konst, erg->konst, (size_t)anzahl * sizeof(g64));
    return SEM_ANPASSUNG_GILT;
}
