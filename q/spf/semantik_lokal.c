// `#lokal` (k/module-parameters.md, Abschnitt 4): Namen, die ein Modul seinen Importeuren nicht zeigt.
//
// Lokale Namen stehen wie alle anderen in der Zone ihres Moduls, denn dort gelten sie auch in Rümpfen, die erst
// eine Ausprägung beim Importeur prüft. Wer mit `Modul/Name` fragt, sucht über `sem_modul_symbol`.
//
// Wird von semantik.c eingebunden.

#define SEM_LOKAL_MAX_TIEFE 32

static BIS_text_t sem_text_kopieren(BIS_speicher_t* speicher, const char* s, g64 len);

static void
sem_lokal_melden(
    BIS_speicher_t* speicher, SEM_t* semantik, SPF_spanne_t spanne, SPF_diagnostik_schwere_e schwere,
    const char* format, BIS_text_t name, BIS_text_t zweiter)
{
    // Manche Ausdrücke werden zweimal analysiert, etwa das Ziel eines Aufrufs
    for (g32 i = 0; i < bis_feld_anzahl(semantik->diagnostik->meldungen); ++i)
    {
        const SPF_meldung_t* m = bis_feld_zgr_element(semantik->diagnostik->meldungen, i);
        if (m->fehler->kennung == SPF_FEHLER_KENNUNG_LOKALER_NAME && m->fehler->schwere == schwere
            && m->spanne.von.versatz == spanne.von.versatz
            && bis_text_ist_gleich(spf_stelle_datei(&m->spanne.von), spf_stelle_datei(&spanne.von)))
        {
            return;
        }
    }
    char puffer[768];
    snprintf(puffer, sizeof(puffer), format, (int)name.größe, name.daten, (int)zweiter.größe, zweiter.daten);
    BIS_text_t text = sem_text_kopieren(speicher, puffer, (g64)strlen(puffer));
    spf_diagnostik_melden_fehler(speicher, semantik->diagnostik, spanne,
        spf_fehler_mit_schwere(speicher, text, SPF_FEHLER_KENNUNG_LOKALER_NAME, schwere));
}

// Das Symbol, das `Modul/name` von außen meint; NULL auch für lokale und für importierte Namen
static SEM_symbol_t*
sem_modul_symbol(SEM_zone_t* modul, BIS_text_t name)
{
    SEM_symbol_t* erg = spf_sem_symbol_eigenes(spf_sem_zone_symbol_suchen(modul, name, false));
    return erg != NULL && erg->ist_lokal ? NULL : erg;
}

// Die Datei, die ein Programm für den Namen importiert, den `quelle` selbst nur importiert hat: dieselbe wie dieses
// Modul. Die Datei der Deklaration kann ein per `#lade` eingebundener Teil sein
static BIS_text_t
sem_lokal_herkunft(SEM_t* quelle, const SEM_symbol_t* symbol)
{
    for (n64 i = 0; quelle != NULL && i < bis_sf_anzahl(&quelle->offene_importe); ++i)
    {
        const SEM_offener_import_t* import = bis_sf_element(&quelle->offene_importe, i);
        if (import->modul != NULL && import->modul->zone != NULL
            && sem_modul_symbol(import->modul->zone, symbol->name) != NULL)
        {
            return spf_syn_modulname(import->modul->pfad);
        }
    }
    return spf_syn_modulname(spf_stelle_datei(spf_stelle_ursprung(&symbol->spanne.von)));
}

// Ist `name` nicht unbekannt, sondern lokal in `modul` (NULL: in einem Modul, das ohne Namen importiert ist)?
// Dann wird das gemeldet
static w32
sem_lokalen_namen_melden(
    BIS_speicher_t* speicher, SEM_t* semantik, SEM_zone_t* modul, BIS_text_t name, SPF_spanne_t spanne)
{
    SEM_symbol_t* symbol = modul != NULL ? spf_sem_zone_symbol_suchen(modul, name, false) : NULL;
    SEM_t* quelle = NULL;
    for (n64 i = 0; modul == NULL && i < bis_sf_anzahl(&semantik->offene_importe); ++i)
    {
        const SEM_offener_import_t* import = bis_sf_element(&semantik->offene_importe, i);
        SEM_symbol_t* s = import->modul != NULL && import->modul->zone != NULL
            ? spf_sem_zone_symbol_suchen(import->modul->zone, name, false) : NULL;
        if (s != NULL && s->ist_lokal)
        {
            symbol = s;
            quelle = import->modul->semantik;
        }
    }
    if (symbol == NULL || !symbol->ist_lokal)
    {
        return false;
    }
    sem_verweis(semantik, spanne, symbol);
    if (symbol->ist_lokal_eingebunden && symbol->art == SYM_MODUL)
    {
        sem_lokal_melden(speicher, semantik, spanne, SPF_DIAGNOSTIK_SCHWERE_FEHLER,
            "»%.*s« ist hier nicht sichtbar, das importierte Modul importiert den Namen nur für sich. "
            "Abhilfe: dasselbe #import im eigenen Programm.%.*s", name, bis_text(""));
        sem_lokal_melden(speicher, semantik, symbol->spanne, SPF_DIAGNOSTIK_SCHWERE_HINWEIS,
            "Hier importiert das Modul »%.*s«.%.*s", name, bis_text(""));
        return true;
    }
    if (symbol->ist_lokal_eingebunden)
    {
        sem_lokal_melden(speicher, semantik, spanne, SPF_DIAGNOSTIK_SCHWERE_FEHLER,
            "»%.*s« ist hier nicht sichtbar, das importierte Modul importiert den Namen nur für sich. "
            "Abhilfe: #import \"%.*s\".", name, sem_lokal_herkunft(quelle, symbol));
        sem_korrektur_name(speicher, semantik, semantik->zone, name, false);
        return true;
    }
    sem_lokal_melden(speicher, semantik, spanne, SPF_DIAGNOSTIK_SCHWERE_FEHLER,
        "»%.*s« ist in seinem Modul #lokal und von außen nicht sichtbar (%.*s).", name, spf_stelle_datei(&symbol->spanne.von));
    sem_lokal_melden(speicher, semantik, symbol->spanne, SPF_DIAGNOSTIK_SCHWERE_HINWEIS,
        "Hier ist »%.*s« als lokal deklariert.%.*s", name, bis_text(""));
    return true;
}

// --- Lokale Typen in sichtbaren Signaturen (Abschnitt 4.1) ----------------------------------------
//
// Geprüft werden die Typangaben im Quelltext: so nennt die Meldung die genaue Stelle, und generische Deklarationen
// brauchen keine Ausprägung. Wo keine Angabe steht (`x |= …`, `Name || …`), zählt der ermittelte Typ.

typedef struct SEM_sichtbar_t
{
    BIS_speicher_t* speicher;
    SEM_t* semantik;
    BIS_text_t name;               // die sichtbare Deklaration
    const char* stelle;            // wo der Typ darin steht: »in der Signatur von«
    const BIS_feld_t* generik[4];  // ihre generischen Namen verdecken Typen der Datei
    g32 generik_anzahl;
    w32 still;                     // nur fragen
    w32 gefunden;
} SEM_sichtbar_t;

static void
sem_sichtbar_melden(SEM_sichtbar_t* s, SPF_spanne_t spanne, const SEM_symbol_t* typ)
{
    s->gefunden = true;
    if (s->still)
    {
        return;
    }
    char format[256];
    snprintf(format, sizeof(format),
        "»%%.*s« ist #lokal, steht aber %s »%%.*s« und wäre so für Importeure erreichbar.", s->stelle);
    sem_lokal_melden(s->speicher, s->semantik, spanne, SPF_DIAGNOSTIK_SCHWERE_FEHLER, format, typ->name, s->name);
    sem_lokal_melden(s->speicher, s->semantik, typ->spanne, SPF_DIAGNOSTIK_SCHWERE_HINWEIS,
        "Hier ist »%.*s« als lokal deklariert.%.*s", typ->name, bis_text(""));
}

static w32
sem_sichtbar_ist_generisch(const SEM_sichtbar_t* s, BIS_text_t name)
{
    for (g32 g = 0; g < s->generik_anzahl; ++g)
    {
        for (g32 i = 0; i < bis_feld_anzahl(*s->generik[g]); ++i)
        {
            const SYN_generik_param_t* gp = bis_feld_zgr_element(*s->generik[g], i);
            if (bis_text_ist_gleich(gp->name, name))
            {
                return true;
            }
        }
    }
    return false;
}

static void sem_sichtbar_spez(SEM_sichtbar_t* s, const SYN_knoten_t* spez, const SPF_spanne_t* ort, g32 tiefe);

static void
sem_sichtbar_spez_liste(SEM_sichtbar_t* s, BIS_feld_t liste, const SPF_spanne_t* ort, g32 tiefe)
{
    for (g32 i = 0; i < bis_feld_anzahl(liste); ++i)
    {
        sem_sichtbar_spez(s, bis_feld_zgr_element(liste, i), ort, tiefe);
    }
}

static void
sem_sichtbar_rückgaben(SEM_sichtbar_t* s, BIS_feld_t rückgaben, const SYN_knoten_t* einzeln, const SPF_spanne_t* ort, g32 tiefe)
{
    for (g32 i = 0; i < bis_feld_anzahl(rückgaben); ++i)
    {
        sem_sichtbar_spez(s, ((SYN_rückgabe_eintrag_t*)bis_feld_zgr_element(rückgaben, i))->spezifizierung, ort, tiefe);
    }
    if (bis_feld_anzahl(rückgaben) == 0)
    {
        sem_sichtbar_spez(s, einzeln, ort, tiefe);
    }
}

// Ein Name der Datei als Typ. Ein lokaler Alias ist nur ein anderer Name: es zählt sein Ziel
static void
sem_sichtbar_name(SEM_sichtbar_t* s, BIS_text_t name, const SPF_spanne_t* ort, g32 tiefe)
{
    if (sem_sichtbar_ist_generisch(s, name))
    {
        return;
    }
    const SEM_symbol_t* symbol = spf_sem_zone_symbol_suchen(s->semantik->global, name, false);
    if (symbol == NULL || !symbol->ist_lokal || symbol->ist_lokal_eingebunden || symbol->art != SYM_DATENTYP)
    {
        return;
    }
    if (symbol->knoten == NULL || symbol->knoten->art != AST_KNOTEN_DEKLARATION_TYP_ALIAS)
    {
        sem_sichtbar_melden(s, *ort, symbol);
        return;
    }
    if (!symbol->knoten->deklaration->ist_parameter)
    {
        SEM_sichtbar_t alias = *s;
        alias.generik[0] = &symbol->knoten->deklaration->generik_parameter;
        alias.generik_anzahl = 1;
        sem_sichtbar_spez(&alias, symbol->knoten->deklaration->typ_alias.ziel, ort, tiefe + 1);
        s->gefunden = alias.gefunden;
    }
}

// `ort`: Stelle für die Meldung, NULL für die des Namens selbst
static void
sem_sichtbar_spez(SEM_sichtbar_t* s, const SYN_knoten_t* spez, const SPF_spanne_t* ort, g32 tiefe)
{
    if (spez == NULL || tiefe > SEM_LOKAL_MAX_TIEFE || spez->kategorie != AST_KNOTEN_KATEGORIE_SPEZIFIZIERUNG
        || spez->spezifizierung == NULL)
    {
        return;
    }
    const SYN_spezifizierung_t* z = spez->spezifizierung;
    switch (spez->art)
    {
        case AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER:
            sem_sichtbar_name(s, z->bezeichner.name, ort != NULL ? ort : &spez->spanne, tiefe);
            sem_sichtbar_spez_liste(s, z->bezeichner.typ_argumente, ort, tiefe + 1);
            break;
        case AST_KNOTEN_SPEZIFIZIERUNG_FELD: sem_sichtbar_spez(s, z->feld.basis, ort, tiefe + 1); break;
        case AST_KNOTEN_SPEZIFIZIERUNG_ZEIGER: sem_sichtbar_spez(s, z->zeiger.basis, ort, tiefe + 1); break;
        case AST_KNOTEN_SPEZIFIZIERUNG_DYN: sem_sichtbar_spez(s, z->dyn.vertrag_spez, ort, tiefe + 1); break;
        case AST_KNOTEN_SPEZIFIZIERUNG_ASSOZIIERT:
            sem_sichtbar_spez(s, z->assoziiert.basis_spez, ort, tiefe + 1);
            sem_sichtbar_spez(s, z->assoziiert.vertrag_spez, ort, tiefe + 1);
            sem_sichtbar_spez_liste(s, z->assoziiert.typ_argumente, ort, tiefe + 1);
            break;
        case AST_KNOTEN_SPEZIFIZIERUNG_ROUTINE:
            sem_sichtbar_spez_liste(s, z->routine.parameter, ort, tiefe + 1);
            sem_sichtbar_rückgaben(s, z->routine.rückgaben, z->routine.rückgabe, ort, tiefe + 1);
            break;
        default: break;
    }
}

// Der ermittelte Typ, wo keine Angabe steht
static void
sem_sichtbar_typ(SEM_sichtbar_t* s, const SEM_datentyp_t* dt, SPF_spanne_t ort, g32 tiefe)
{
    if (dt == NULL || tiefe > SEM_LOKAL_MAX_TIEFE || s->gefunden)
    {
        return;
    }
    const SEM_datentyp_t* benannt = dt->generik_vorlage != NULL ? dt->generik_vorlage : dt;
    if (benannt->symbol != NULL && benannt->symbol->ist_lokal && benannt->symbol->art == SYM_DATENTYP)
    {
        sem_sichtbar_melden(s, ort, benannt->symbol);
        return;
    }
    for (g32 i = 0; dt->generik_vorlage != NULL && i < bis_feld_anzahl(dt->generik_typ_args); ++i)
    {
        sem_sichtbar_typ(s, *(SEM_datentyp_t**)bis_feld_zgr_element(dt->generik_typ_args, i), ort, tiefe + 1);
    }
    switch (dt->art)
    {
        case SPF_DATENTYP_ART_FELD: sem_sichtbar_typ(s, dt->feld.basis, ort, tiefe + 1); break;
        case SPF_DATENTYP_ART_ZEIGER: sem_sichtbar_typ(s, dt->zeiger.basis, ort, tiefe + 1); break;
        case SPF_DATENTYP_ART_DYN: sem_sichtbar_typ(s, dt->dyn.vertrag, ort, tiefe + 1); break;
        case SPF_DATENTYP_ART_ROUTINE:
            for (g32 i = 0; i < bis_feld_anzahl(dt->routine.parameter); ++i)
            {
                sem_sichtbar_typ(s, *(SEM_datentyp_t**)bis_feld_zgr_element(dt->routine.parameter, i), ort, tiefe + 1);
            }
            sem_sichtbar_typ(s, dt->routine.rückgabe, ort, tiefe + 1);
            for (g32 i = 0; i < bis_feld_anzahl(dt->routine.rückgaben); ++i)
            {
                sem_sichtbar_typ(s, *(SEM_datentyp_t**)bis_feld_zgr_element(dt->routine.rückgaben, i), ort, tiefe + 1);
            }
            break;
        default: break;
    }
}

static void
sem_sichtbar_schranken(SEM_sichtbar_t* s, const BIS_feld_t* generik, BIS_feld_t wobei)
{
    const char* stelle = s->stelle;
    s->stelle = "in einer Schranke von";
    s->generik[s->generik_anzahl++] = generik;
    for (g32 i = 0; i < bis_feld_anzahl(*generik); ++i)
    {
        const SYN_generik_param_t* gp = bis_feld_zgr_element(*generik, i);
        sem_sichtbar_spez_liste(s, gp->schranken, NULL, 0);
        sem_sichtbar_spez(s, gp->standard_typ, NULL, 0);
    }
    for (g32 i = 0; i < bis_feld_anzahl(wobei); ++i)
    {
        sem_sichtbar_spez_liste(s, ((SYN_wobei_schranke_t*)bis_feld_zgr_element(wobei, i))->schranken, NULL, 0);
    }
    s->stelle = stelle;
}

// Felder, Methoden und assoziierte Namen; bei einem abhängigen `#wenn` zählen beide Zweige
static void sem_sichtbar_deklaration(SEM_sichtbar_t s, SYN_knoten_t* dekl);

static void
sem_sichtbar_glieder(const SEM_sichtbar_t* s, BIS_feld_t glieder)
{
    for (g32 i = 0; i < bis_feld_anzahl(glieder); ++i)
    {
        SYN_knoten_t* k = bis_feld_zgr_element(glieder, i);
        if (k != NULL && k->art == AST_KNOTEN_ANWEISUNG_BEDINGT)
        {
            sem_sichtbar_glieder(s, k->anweisung->bedingt.dann);
            sem_sichtbar_glieder(s, k->anweisung->bedingt.sonst);
        }
        else if (k != NULL && k->kategorie == AST_KNOTEN_KATEGORIE_DEKLARATION && k->deklaration != NULL)
        {
            sem_sichtbar_deklaration(*s, k);
        }
    }
}

static void
sem_sichtbar_einträge(SEM_sichtbar_t* s, BIS_feld_t einträge)
{
    for (g32 i = 0; i < bis_feld_anzahl(einträge); ++i)
    {
        const SYN_variante_eintrag_t* e = bis_feld_zgr_element(einträge, i);
        if (e->art == SYN_VARIANTE_EINTRAG_BEDINGT)
        {
            if (e->bedingt != NULL && e->bedingt->art == AST_KNOTEN_ANWEISUNG_BEDINGT)
            {
                sem_sichtbar_einträge(s, e->bedingt->anweisung->bedingt.dann);
                sem_sichtbar_einträge(s, e->bedingt->anweisung->bedingt.sonst);
            }
            continue;
        }
        sem_sichtbar_spez(s, e->einzel_typ, NULL, 0);
        sem_sichtbar_spez_liste(s, e->tupel_typen, NULL, 0);
        sem_sichtbar_glieder(s, e->felder);
    }
}

static void
sem_sichtbar_routine(SEM_sichtbar_t* s, const SYN_knoten_t* dekl)
{
    const SYN_knoten_t* r = dekl->deklaration->routine.ausdruck;
    if (r == NULL || r->ausdruck == NULL)
    {
        return;
    }
    s->stelle = "in der Signatur von";
    if (r->ausdruck->routine.prägung_ziel != NULL)
    {
        // Die Typangaben stammen aus dem Ziel und gelten womöglich in einem anderen Modul
        sem_sichtbar_typ(s, dekl->datentyp, dekl->spanne, 0);
        return;
    }
    sem_sichtbar_schranken(s, &r->ausdruck->routine.generik_parameter, r->ausdruck->routine.wobei_schranken);
    for (g32 i = 0; i < bis_feld_anzahl(r->ausdruck->routine.parameter); ++i)
    {
        const SYN_knoten_t* p = bis_feld_zgr_element(r->ausdruck->routine.parameter, i);
        sem_sichtbar_spez(s, p->deklaration->spezifizierung, NULL, 0);
    }
    sem_sichtbar_rückgaben(s, r->ausdruck->routine.rückgaben, r->ausdruck->routine.rückgabe, NULL, 0);
}

// `s` als Kopie: jede Deklaration ergänzt ihre eigenen generischen Namen
static void
sem_sichtbar_deklaration(SEM_sichtbar_t s, SYN_knoten_t* dekl)
{
    SYN_deklaration_t* d = dekl->deklaration;
    const SYN_knoten_t* name = bis_feld_anzahl(d->namen) > 0 ? bis_feld_zgr_element(d->namen, 0) : NULL;
    if (s.name.größe == 0 && name != NULL)
    {
        s.name = SynAusdr_Text(name).wert;
    }
    if (dekl->art != AST_KNOTEN_DEKLARATION_ROUTINE)
    {
        sem_sichtbar_schranken(&s, &d->generik_parameter, d->wobei_schranken);
    }
    switch (dekl->art)
    {
        case AST_KNOTEN_DEKLARATION_ROUTINE: sem_sichtbar_routine(&s, dekl); break;
        case AST_KNOTEN_DEKLARATION_VARIABLE:
        case AST_KNOTEN_DEKLARATION_KONSTANTE:
        case AST_KNOTEN_DEKLARATION_UMGEBUNG_FELD:
            if (Spezifizierung_Gültig(d->spezifizierung))
            {
                sem_sichtbar_spez(&s, d->spezifizierung, NULL, 0);
            }
            else
            {
                sem_sichtbar_typ(&s, d->symbol != NULL ? d->symbol->datentyp : dekl->datentyp, dekl->spanne, 0);
            }
            break;
        case AST_KNOTEN_DEKLARATION_TYP_ALIAS:
            s.stelle = "als Ziel von";
            sem_sichtbar_spez(&s, d->typ_alias.ziel, NULL, 0);
            sem_sichtbar_spez_liste(&s, d->parameter_schranken, NULL, 0);
            break;
        case AST_KNOTEN_DEKLARATION_SCHABLONE:
            s.stelle = "in einem Feld von";
            sem_sichtbar_glieder(&s, d->schablone.eigenschaften);
            break;
        case AST_KNOTEN_DEKLARATION_VEREINIGUNG:
            s.stelle = "in einem Feld von";
            sem_sichtbar_glieder(&s, d->vereinigung.eigenschaften);
            break;
        case AST_KNOTEN_DEKLARATION_VARIANTE:
            s.stelle = "in einem Eintrag von";
            if (d->variante.ausdruck != NULL && d->variante.ausdruck->ausdruck != NULL)
            {
                sem_sichtbar_einträge(&s, d->variante.ausdruck->ausdruck->variante.einträge);
            }
            break;
        case AST_KNOTEN_DEKLARATION_VERTRAG:
        {
            const SYN_knoten_t* v = d->vertrag.ausdruck;
            if (v == NULL || v->ausdruck == NULL)
            {
                break;
            }
            s.stelle = "im Vertrag";
            sem_sichtbar_spez_liste(&s, v->ausdruck->vertrag.super_verträge, NULL, 0);
            sem_sichtbar_glieder(&s, v->ausdruck->vertrag.methoden);
            sem_sichtbar_glieder(&s, v->ausdruck->vertrag.assoziierte_konstanten);
            for (g32 i = 0; i < bis_feld_anzahl(v->ausdruck->vertrag.assoziierte_typen); ++i)
            {
                const SYN_vertrag_typ_t* t = bis_feld_zgr_element(v->ausdruck->vertrag.assoziierte_typen, i);
                sem_sichtbar_spez_liste(&s, t->schranken, NULL, 0);
            }
        } break;
        default: break;
    }
}

// Methoden sind so sichtbar wie ihr Typ, auch wenn sie aus einem lokalen Vertrag stammen
static void
sem_sichtbar_impl(SEM_sichtbar_t s, SYN_knoten_t* dekl)
{
    SYN_deklaration_t* d = dekl->deklaration;
    SEM_sichtbar_t ziel = s;
    ziel.still = true;
    ziel.generik[ziel.generik_anzahl++] = &d->generik_parameter;
    sem_sichtbar_spez(&ziel, d->impl.ziel_spez, NULL, 0);
    if (ziel.gefunden)
    {
        return;
    }
    s.name = d->impl.ziel_spez != NULL && d->impl.ziel_spez->art == AST_KNOTEN_SPEZIFIZIERUNG_BEZEICHNER
        ? d->impl.ziel_spez->spezifizierung->bezeichner.name : bis_text("impl");
    sem_sichtbar_schranken(&s, &d->generik_parameter, d->wobei_schranken);
    s.name = bis_text("");
    sem_sichtbar_glieder(&s, d->impl.methoden);
    sem_sichtbar_glieder(&s, d->impl.assoziierte_typen);
    s.stelle = "als Typ von";
    sem_sichtbar_glieder(&s, d->impl.assoziierte_konstanten);
}

static w32
sem_hat_lokalen_typ(const SEM_t* semantik)
{
    for (g32 i = 0; i < bis_feld_anzahl(semantik->global->symbole); ++i)
    {
        const SEM_symbol_t* s = bis_feld_zgr_element(semantik->global->symbole, i);
        if (s->ist_lokal && !s->ist_lokal_eingebunden && s->art == SYM_DATENTYP)
        {
            return true;
        }
    }
    return false;
}

static void
sem_lokale_typen_prüfen(BIS_speicher_t* speicher, SEM_t* semantik)
{
    if (semantik->ist_teilprogramm || !sem_hat_lokalen_typ(semantik))
    {
        return;
    }
    for (g32 i = 0; i < bis_feld_anzahl(semantik->asb->anweisungen); ++i)
    {
        const SYN_knoten_t* k = bis_feld_zgr_element(semantik->asb->anweisungen, i);
        SEM_sichtbar_t s = {
            .speicher = speicher, .semantik = semantik, .name = bis_text(""), .stelle = "als Typ von" };
        if (k->art == AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG && k->anweisung->mehrfach_bindung.ist_global
            && !k->anweisung->mehrfach_bindung.ist_lokal)
        {
            BIS_feld_t ziele = k->anweisung->mehrfach_bindung.ziele;
            for (g32 z = 0; z < bis_feld_anzahl(ziele); ++z)
            {
                const SYN_bindung_ziel_t* ziel = bis_feld_zgr_element(ziele, z);
                s.name = ziel->name;
                s.gefunden = false;
                if (ziel->symbol != NULL && ziel->name.daten[0] != '$')
                {
                    sem_sichtbar_typ(&s, ziel->symbol->datentyp, ziel->spanne, 0);
                }
            }
        }
        SYN_knoten_t* dekl = k->art == AST_KNOTEN_ANWEISUNG_DEKLARATION ? k->anweisung->deklaration.deklaration : NULL;
        if (dekl == NULL || dekl->deklaration == NULL || dekl->deklaration->ist_lokal)
        {
            continue;
        }
        if (dekl->art == AST_KNOTEN_DEKLARATION_IMPL)
        {
            sem_sichtbar_impl(s, dekl);
        }
        else
        {
            sem_sichtbar_deklaration(s, dekl);
        }
    }
}
